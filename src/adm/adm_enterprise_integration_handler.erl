-module(adm_enterprise_integration_handler).
-compile([nowarn_deprecated_catch]).

-behaviour(cowboy_rest).

%%%
% 第三方系统接入治理面 handler（BE01, RUN IMBOY_APP_DECOUPLING_20261203_RUN01；
% GI-01..GI-08；镜像 adm_enterprise_application_handler）。
%
% 路由绑定名与 imboy_router:enterprise_integration_governance_routes/0 的
% `:system_id` / `:key_id` 逐字一致（改一处必须同时改另一处）。
%
% 响应纪律（后端第二道闸）：明文 secret 只允许出现在 GI-02（POST 创建）/
% GI-06（POST 追加签发）/ GI-07（POST 轮换）三个写响应的 `secret_once` 键中；
% 其余响应绝不出现 secret_once / signing_secret_enc / secret_sha256 族键。
%
% 绑定族端点（GI-09..13）仅由 Admin 会话读写。
%%%

-export([init/2]).

-include("log.hrl").
-include("common.hrl").
-include("error_code.hrl").

-define(ACL_READ, <<"enterprise_business:read">>).
-define(ACL_WRITE, <<"enterprise_business:write">>).

%% ===================================================================
%% API
%% ===================================================================

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Method = cowboy_req:method(Req0),
    Req1 = dispatch(Action, Method, Req0, State),
    {ok, Req1, State}.

%% ===================================================================
%% 分发
%% ===================================================================

-spec dispatch(atom(), binary(), cowboy_req:req(), map()) -> cowboy_req:req().
dispatch(systems, Method, Req0, State) ->
    systems_action(Method, Req0, State);
dispatch(system_detail, Method, Req0, State) ->
    system_detail_action(Method, Req0, State);
dispatch(system_status, Method, Req0, State) ->
    system_status_action(Method, Req0, State);
dispatch(system_display_name, Method, Req0, State) ->
    system_display_name_action(Method, Req0, State);
dispatch(keys, Method, Req0, State) ->
    keys_action(Method, Req0, State);
dispatch(key_rotate, Method, Req0, State) ->
    key_rotate_action(Method, Req0, State);
dispatch(key_revoke, Method, Req0, State) ->
    key_revoke_action(Method, Req0, State);
dispatch(bindings, <<"GET">>, Req, State) ->
    with_read(Req, State, fun bindings_action/1);
dispatch(bindings, _, Req, _State) ->
    method_not_allowed(Req);
dispatch(binding_confirm, Method, Req, State) ->
    binding_action(confirm, Method, Req, State);
dispatch(binding_enable, Method, Req, State) ->
    binding_action(enable, Method, Req, State);
dispatch(binding_expires, Method, Req, State) ->
    binding_action(expires, Method, Req, State);
dispatch(binding_revoke, Method, Req, State) ->
    binding_action(revoke, Method, Req, State);
dispatch(_Unknown, _Method, Req0, _State) ->
    elib_response:error(Req0, <<"未知的集成系统治理动作"/utf8>>, ?ERR_NOT_FOUND).

%% ===================================================================
%% GI-01 列表（GET）/ GI-02 创建+首密钥（POST，唯一 secret_once 响应之一）
%% ===================================================================

-spec systems_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
systems_action(<<"GET">>, Req0, State) ->
    with_read(Req0, State, fun(Req1) ->
        {Page, Size} = elib_param:page(Req1),
        {ok, Status} = elib_param:binary(status, Req1, <<>>),
        {ok, Keyword} = elib_param:binary(q, Req1, <<>>),
        Opts = compact_opts([{status, Status}, {q, Keyword}]),
        case enterprise_integration_admin_logic:list_systems(Page, Size, Opts) of
            {ok, PageMap} -> elib_response:success(Req1, PageMap);
            {error, Reason} -> reply_error(Req1, Reason)
        end
    end);
systems_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case read_body_map(Req1) of
            {error, Msg} ->
                elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
            {ok, Body} ->
                Input = #{
                    name => bin_field(Body, <<"name">>),
                    display_name => bin_field(Body, <<"display_name">>),
                    expires_at => opt_bin_field(Body, <<"expires_at">>)
                },
                case enterprise_integration_admin_logic:create_system(Input, actor(State)) of
                    {ok, Result} -> elib_response:success(Req1, Result);
                    {error, Reason} -> reply_error(Req1, Reason)
                end
        end
    end);
systems_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% ===================================================================
%% GI-03 详情（GET）
%% ===================================================================

-spec system_detail_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
system_detail_action(<<"GET">>, Req0, State) ->
    with_read(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                case enterprise_integration_admin_logic:system_detail(SystemId) of
                    {ok, Detail} -> elib_response:success(Req1, Detail);
                    {error, Reason} -> reply_error(Req1, Reason)
                end
        end
    end);
system_detail_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% ===================================================================
%% GI-04 生命周期迁移（POST，CAS）
%% ===================================================================

-spec system_status_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
system_status_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                case read_body_map(Req1) of
                    {error, Msg} ->
                        elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
                    {ok, Body} ->
                        case
                            {bin_field(Body, <<"status">>), int_field(Body, <<"expected_version">>)}
                        of
                            {<<>>, _} ->
                                elib_response:error(Req1, <<"缺少 status"/utf8>>, ?ERR_BAD_REQUEST);
                            {_, undefined} ->
                                elib_response:error(
                                    Req1, <<"缺少 expected_version"/utf8>>, ?ERR_BAD_REQUEST
                                );
                            {Status, Version} ->
                                case
                                    enterprise_integration_admin_logic:set_system_status(
                                        SystemId, Version, Status, actor(State)
                                    )
                                of
                                    ok -> elib_response:success(Req1, #{<<"ok">> => true});
                                    {error, Reason} -> reply_error(Req1, Reason)
                                end
                        end
                end
        end
    end);
system_status_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% ===================================================================
%% BE08 GI-15 display_name 受控配置（POST，CAS expected_version 必填；
%% 落空/不符 → version_conflict 409；响应 {ok, configuration_version}）
%% ===================================================================

-spec system_display_name_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
system_display_name_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                case read_body_map(Req1) of
                    {error, Msg} ->
                        elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
                    {ok, Body} ->
                        case
                            {
                                bin_field(Body, <<"display_name">>),
                                int_field(Body, <<"expected_version">>)
                            }
                        of
                            {<<>>, _} ->
                                elib_response:error(
                                    Req1, <<"缺少 display_name"/utf8>>, ?ERR_BAD_REQUEST
                                );
                            {_, undefined} ->
                                elib_response:error(
                                    Req1, <<"缺少 expected_version"/utf8>>, ?ERR_BAD_REQUEST
                                );
                            {DisplayName, Version} ->
                                case
                                    enterprise_integration_admin_logic:set_display_name(
                                        SystemId, Version, DisplayName, actor(State)
                                    )
                                of
                                    {ok, NewVersion} ->
                                        elib_response:success(Req1, #{
                                            <<"ok">> => true,
                                            <<"configuration_version">> => NewVersion
                                        });
                                    {error, Reason} ->
                                        reply_error(Req1, Reason)
                                end
                        end
                end
        end
    end);
system_display_name_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% ===================================================================
%% GI-05 元数据列表（GET）/ GI-06 追加签发（POST，secret_once）
%% ===================================================================

-spec keys_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
keys_action(<<"GET">>, Req0, State) ->
    with_read(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                case enterprise_integration_admin_logic:list_keys(SystemId) of
                    {ok, Metas} -> elib_response:success(Req1, Metas);
                    {error, Reason} -> reply_error(Req1, Reason)
                end
        end
    end);
keys_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                case read_body_map(Req1) of
                    {error, Msg} ->
                        elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
                    {ok, Body} ->
                        ExpiresAt = opt_bin_field(Body, <<"expires_at">>),
                        case
                            enterprise_integration_admin_logic:issue_key(
                                SystemId, ExpiresAt, actor(State)
                            )
                        of
                            {ok, Once} -> elib_response:success(Req1, Once);
                            {error, Reason} -> reply_error(Req1, Reason)
                        end
                end
        end
    end);
keys_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% ===================================================================
%% GI-07 轮换（POST，secret_once）/ GI-08 撤销（DELETE）
%% ===================================================================

-spec key_rotate_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
key_rotate_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case key_ids(Req1) of
            error ->
                bad_id(Req1);
            {ok, SystemId, KeyId} ->
                case read_body_map(Req1) of
                    {error, Msg} ->
                        elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
                    {ok, Body} ->
                        ExpiresAt = opt_bin_field(Body, <<"expires_at">>),
                        case
                            enterprise_integration_admin_logic:rotate_key(
                                SystemId, KeyId, ExpiresAt, actor(State)
                            )
                        of
                            {ok, Once} -> elib_response:success(Req1, Once);
                            {error, Reason} -> reply_error(Req1, Reason)
                        end
                end
        end
    end);
key_rotate_action(_, Req0, _State) ->
    method_not_allowed(Req0).

-spec key_revoke_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
key_revoke_action(<<"DELETE">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case key_ids(Req1) of
            error ->
                bad_id(Req1);
            {ok, SystemId, KeyId} ->
                case
                    enterprise_integration_admin_logic:revoke_key(
                        SystemId, KeyId, actor(State)
                    )
                of
                    ok -> elib_response:success(Req1, #{<<"ok">> => true});
                    {error, Reason} -> reply_error(Req1, Reason)
                end
        end
    end);
key_revoke_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% ===================================================================
%% GI-09..GI-13 企业绑定
%% ===================================================================
bindings_action(Req) ->
    {Page, Size} = elib_param:page(Req),
    {ok, Sys} = elib_param:binary(system_id, Req, null),
    {ok, Org} = elib_param:binary(organization_id, Req, null),
    {ok, BindingState} = elib_param:binary(state, Req, null),
    case
        enterprise_integration_binding_logic:list(
            optional_binding_id(Sys),
            optional_binding_id(Org),
            BindingState,
            min(Page, 1000),
            min(Size, 100)
        )
    of
        {ok, Result} -> elib_response:success(Req, Result);
        {error, Reason} -> reply_error(Req, Reason)
    end.

optional_binding_id(null) -> null;
optional_binding_id(Value) -> int_field(#{<<"id">> => Value}, <<"id">>).

binding_action(revoke, <<"DELETE">>, Req, State) ->
    with_write(Req, State, fun(R) -> change_binding(revoke, R, State, #{}) end);
binding_action(Action, <<"POST">>, Req, State) when Action =/= revoke ->
    with_write(Req, State, fun(R) ->
        case read_body_map(R) of
            {ok, Body} -> change_binding(Action, R, State, Body);
            {error, Msg} -> elib_response:error(R, Msg, ?ERR_BAD_REQUEST)
        end
    end);
binding_action(_, _, Req, _) ->
    method_not_allowed(Req).

change_binding(Action, Req, State, Body) ->
    Ext = cowboy_req:binding(external_organization_id, Req),
    AdmId = maps:get(adm_user_id, State, 0),
    case parse_id(Req, system_id) of
        error ->
            bad_id(Req);
        {ok, Sys} ->
            case
                enterprise_integration_binding_logic:change(
                    Sys, Ext, Action, binding_input(Action, Body), AdmId
                )
            of
                {ok, _} -> elib_response:success(Req, #{<<"ok">> => true});
                {error, Reason} -> reply_error(Req, Reason)
            end
    end.

binding_input(confirm, Body) ->
    #{
        organization_id => int_field(Body, <<"organization_id">>),
        owner_user_id => int_field(Body, <<"owner_user_id">>),
        expected_version => int_field(Body, <<"expected_version">>)
    };
binding_input(enable, Body) ->
    #{
        enabled => maps:get(<<"enabled">>, Body, undefined),
        expected_version => int_field(Body, <<"expected_version">>)
    };
binding_input(expires, Body) ->
    #{
        authorization_expires_at => maps:get(<<"authorization_expires_at">>, Body, undefined),
        expected_version => int_field(Body, <<"expected_version">>)
    };
binding_input(revoke, _) ->
    #{}.

%% ===================================================================
%% 鉴权包裹（读 / 写）
%% ===================================================================

-spec with_read(cowboy_req:req(), map(), fun((cowboy_req:req()) -> cowboy_req:req())) ->
    cowboy_req:req().
with_read(Req0, State, Fun) ->
    case adm_acl:ensure_permission(State, ?ACL_READ, Req0) of
        {error, RespReq} -> RespReq;
        ok -> Fun(Req0)
    end.

-spec with_write(cowboy_req:req(), map(), fun((cowboy_req:req()) -> cowboy_req:req())) ->
    cowboy_req:req().
with_write(Req0, State, Fun) ->
    case adm_acl:ensure_permission(State, ?ACL_WRITE, Req0) of
        {error, RespReq} -> RespReq;
        ok -> Fun(Req0)
    end.

%% ===================================================================
%% 内部：ID / 参数 / body
%% ===================================================================

-spec parse_id(cowboy_req:req(), atom()) -> {ok, integer()} | error.
parse_id(Req, Key) ->
    case cowboy_req:binding(Key, Req) of
        V when is_integer(V), V > 0 -> {ok, V};
        V when is_binary(V) ->
            try binary_to_integer(string:trim(V)) of
                Id when Id > 0 -> {ok, Id};
                _ -> error
            catch
                _:_ -> error
            end;
        _ ->
            error
    end.

%% 路径绑定名与 imboy_router:enterprise_integration_governance_routes/0 的
%% `:system_id` / `:key_id` 逐字一致（改一处必须同时改另一处）。
-spec key_ids(cowboy_req:req()) -> {ok, integer(), integer()} | error.
key_ids(Req) ->
    case {parse_id(Req, system_id), parse_id(Req, key_id)} of
        {{ok, SystemId}, {ok, KeyId}} -> {ok, SystemId, KeyId};
        _ -> error
    end.

%% @doc 读 JSON body（空 body = #{}）；非 JSON 对象 → 400。
-spec read_body_map(cowboy_req:req()) -> {ok, map()} | {error, binary()}.
read_body_map(Req0) ->
    case cowboy_req:read_body(Req0, #{length => 1048576, period => 15000}) of
        {ok, <<>>, _Req} ->
            {ok, #{}};
        {ok, Body, _Req} when byte_size(Body) =< 1048576 ->
            decode_body_map(Body);
        {_, _, _Req} ->
            {error, <<"请求体超出允许大小"/utf8>>}
    end.

decode_body_map(Body) ->
    try jsone:decode(Body, [{object_format, map}]) of
        Data when is_map(Data) -> {ok, Data};
        _ -> {error, <<"请求体必须是 JSON 对象"/utf8>>}
    catch
        _:_ -> {error, <<"请求体必须是合法 JSON"/utf8>>}
    end.

-spec bin_field(map(), binary()) -> binary().
bin_field(Body, Key) ->
    case maps:get(Key, Body, <<>>) of
        V when is_binary(V) -> V;
        _ -> <<>>
    end.

%% 可选字符串字段：缺省/空串/非字符串 → undefined（镜像 expires_at 语义）。
-spec opt_bin_field(map(), binary()) -> undefined | binary().
opt_bin_field(Body, Key) ->
    case maps:get(Key, Body, undefined) of
        V when is_binary(V), V =/= <<>> -> V;
        _ -> undefined
    end.

-spec int_field(map(), binary()) -> integer() | undefined.
int_field(Body, Key) ->
    case maps:get(Key, Body, undefined) of
        V when is_integer(V), V > 0 -> V;
        V when is_binary(V) ->
            try binary_to_integer(string:trim(V)) of
                I when I > 0 -> I;
                _ -> undefined
            catch
                _:_ -> undefined
            end;
        _ ->
            undefined
    end.

-spec compact_opts([{atom(), binary()}]) -> map().
compact_opts(Pairs) ->
    maps:from_list([{K, V} || {K, V} <- Pairs, is_binary(V), V =/= <<>>]).

%% ===================================================================
%% 内部：执行者 / 错误
%% ===================================================================

%% @doc 审计执行者：平台管理员（**不是**租户 user）。
-spec actor(map()) -> map().
actor(State) ->
    AdmUserId = maps:get(adm_user_id, State, 0),
    #{adm_user_id => AdmUserId, account => adm_account(AdmUserId)}.

-spec adm_account(integer()) -> binary().
adm_account(AdmUserId) when is_integer(AdmUserId), AdmUserId > 0 ->
    Key = {adm_user_account, AdmUserId},
    try adm_user_logic:find(AdmUserId, <<"id,account">>, Key) of
        #{<<"account">> := Account} when is_binary(Account) -> Account;
        _ -> <<>>
    catch
        _:_ -> <<>>
    end;
adm_account(_) ->
    <<>>.

-spec bad_id(cowboy_req:req()) -> cowboy_req:req().
bad_id(Req0) ->
    elib_response:error(Req0, <<"ID 格式错误"/utf8>>, ?ERR_BAD_REQUEST).

-spec method_not_allowed(cowboy_req:req()) -> cowboy_req:req().
method_not_allowed(Req0) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

%% @doc 业务错误 → 稳定信封码。失败原因对治理 UI 可见（不塌成 500）。
-spec reply_error(cowboy_req:req(), term()) -> cowboy_req:req().
reply_error(Req0, Reason) ->
    {Code, Msg} = error_map(Reason),
    case Code of
        500 ->
            ok = ?ERROR_LOG([adm_enterprise_integration_error, Reason]);
        _ ->
            ok
    end,
    elib_response:error(Req0, Msg, Code).

-spec error_map(term()) -> {integer(), binary()}.
error_map(not_found) ->
    {?ERR_NOT_FOUND, <<"资源不存在"/utf8>>};
error_map(system_not_found) ->
    {?ERR_NOT_FOUND, <<"接入系统不存在"/utf8>>};
error_map(owner_verification_failed) ->
    {?ERR_FORBIDDEN, <<"无法确认指定企业的有效 Owner"/utf8>>};
error_map(binding_conflict) ->
    {?ERR_CONFLICT, <<"当前绑定状态或归属不允许此操作"/utf8>>};
error_map(version_conflict) ->
    {?ERR_CONFLICT, <<"版本冲突：资源已被他人更新，请刷新后重试"/utf8>>};
error_map(not_active) ->
    {?ERR_CONFLICT, <<"该密钥当前不是有效状态"/utf8>>};
error_map(name_conflict) ->
    {?ERR_CONFLICT, <<"同名接入系统已存在"/utf8>>};
error_map(invalid_status) ->
    {?ERR_BAD_REQUEST, <<"非法生命周期状态"/utf8>>};
error_map(invalid_request) ->
    {?ERR_BAD_REQUEST, <<"请求缺少可执行的变更"/utf8>>};
error_map(invalid_name) ->
    {?ERR_BAD_REQUEST, <<"name 须为 1..128 位 [a-z0-9][a-z0-9_-]*"/utf8>>};
error_map(invalid_display_name) ->
    {?ERR_BAD_REQUEST, <<"display_name 须为 1..256 字符且非空白"/utf8>>};
error_map(invalid_secret) ->
    {?ERR_BAD_REQUEST, <<"API Secret 非法"/utf8>>};
error_map(prefix_conflict) ->
    {?ERR_CONFLICT, <<"凭证前缀冲突，请重试"/utf8>>};
error_map({audit_failed, _Inner}) ->
    {500, <<"服务内部错误"/utf8>>};
error_map(Reason) ->
    {500, reason_msg(Reason)}.

-spec reason_msg(term()) -> binary().
reason_msg(_) ->
    <<"服务内部错误"/utf8>>.
