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

-ifdef(TEST).
-export([binding_aud/1]).
-endif.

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
dispatch(announcement_targets, Method, Req0, State) ->
    announcement_targets_action(Method, Req0, State);
dispatch(system_detail, Method, Req0, State) ->
    system_detail_action(Method, Req0, State);
dispatch(system_status, Method, Req0, State) ->
    system_status_action(Method, Req0, State);
dispatch(system_display_name, Method, Req0, State) ->
    system_display_name_action(Method, Req0, State);
dispatch(identity_links, Method, Req0, State) ->
    identity_links_action(Method, Req0, State);
dispatch(identity_link_confirm, Method, Req0, State) ->
    identity_link_confirm_action(Method, Req0, State);
dispatch(identity_link_revoke, Method, Req0, State) ->
    identity_link_revoke_action(Method, Req0, State);
dispatch(sso_audiences, Method, Req0, State) ->
    sso_audiences_action(Method, Req0, State);
dispatch(sso_audience_item, Method, Req0, State) ->
    sso_audience_item_action(Method, Req0, State);
%% BE11 GI-16..21 / GI-23（INT01-FROZEN）：
%% system 腿 Webhook 配置面 + Admin 人工重放（ACC-NEG-24 ⑤ 权限载体）。
dispatch(webhook_configs, Method, Req0, State) ->
    webhook_configs_action(Method, Req0, State);
dispatch(webhook_config_item, Method, Req0, State) ->
    webhook_config_item_action(Method, Req0, State);
dispatch(webhook_config_rotate, Method, Req0, State) ->
    webhook_config_rotate_action(Method, Req0, State);
dispatch(webhook_replay, Method, Req0, State) ->
    webhook_replay_action(Method, Req0, State);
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

announcement_targets_action(<<"GET">>, Req0, State) ->
    with_read(Req0, State, fun(Req1) ->
        Qs = maps:from_list(cowboy_req:parse_qs(Req1)),
        case maps:find(<<"candidate_type">>, Qs) of
            error ->
                with_announcement_scope(Req1, fun(SystemId, OrgId) ->
                    announcement_targets_reply(
                        Req1, enterprise_announcement_targets_admin_logic:get(SystemId, OrgId)
                    )
                end);
            {ok, Type} ->
                with_write(Req1, State, fun(Req2) -> announcement_candidates(Req2, Type, Qs) end)
        end
    end);
announcement_targets_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        with_announcement_scope(Req1, fun(SystemId, OrgId) ->
            case read_body_map(Req1) of
                {ok, Body} ->
                    Result = enterprise_announcement_targets_admin_logic:replace(
                        SystemId, OrgId, Body, actor(State)
                    ),
                    announcement_targets_reply(Req1, Result);
                {error, Message} ->
                    elib_response:error(Req1, Message, ?ERR_BAD_REQUEST)
            end
        end)
    end);
announcement_targets_action(_, Req, _) ->
    method_not_allowed(Req).

announcement_candidates(Req, Type, Qs) ->
    Page = int_field(Qs, <<"page">>),
    Size = int_field(Qs, <<"size">>),
    case {announcement_candidate_type(Type), Page, Size} of
        {Kind, P, S} when
            Kind =/= invalid,
            is_integer(P),
            P >= 1,
            P =< 100000,
            is_integer(S),
            S >= 1,
            S =< 100
        ->
            with_announcement_scope(Req, fun(SystemId, OrgId) ->
                announcement_targets_reply(
                    Req,
                    enterprise_announcement_targets_admin_logic:candidates(
                        SystemId, OrgId, Kind, P, S
                    )
                )
            end);
        _ ->
            reply_error(Req, invalid_request)
    end.

announcement_candidate_type(<<"group">>) -> group;
announcement_candidate_type(<<"channel">>) -> channel;
announcement_candidate_type(_) -> invalid.

with_announcement_scope(Req, Fun) ->
    case {parse_id(Req, system_id), parse_id(Req, organization_id)} of
        {{ok, SystemId}, {ok, OrgId}} when
            SystemId =< 9223372036854775807, OrgId =< 9223372036854775807
        ->
            Fun(SystemId, OrgId);
        _ ->
            bad_id(Req)
    end.

announcement_targets_reply(Req, {ok, Data}) ->
    elib_response:success(Req, Data);
announcement_targets_reply(Req, {error, version_conflict}) ->
    elib_response:error(Req, <<"version_conflict">>, ?ERR_CONFLICT);
announcement_targets_reply(Req, {error, Reason}) ->
    reply_error(Req, Reason).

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
%% BE10 GI-33（INT01-FROZEN）：每系统 SSO aud 注册清单
%% GET 列表 / POST 加 {aud} / DELETE .../:aud 移除——变更 bump
%% configuration_version（轮次标记）+ 审计 sso.audience_*
%% ===================================================================

-spec sso_audiences_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
sso_audiences_action(<<"GET">>, Req0, State) ->
    with_read(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                case enterprise_sso_logic:aud_list(SystemId) of
                    {ok, Auds} ->
                        elib_response:success(Req1, Auds);
                    {error, Reason} ->
                        reply_error(Req1, Reason)
                end
        end
    end);
sso_audiences_action(_, Req0, _State) ->
    method_not_allowed(Req0).

-spec sso_audience_item_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
sso_audience_item_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                case read_body_map(Req1) of
                    {error, Msg} ->
                        elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
                    {ok, Body} ->
                        case bin_field(Body, <<"aud">>) of
                            <<>> ->
                                elib_response:error(Req1, <<"缺少 aud"/utf8>>, ?ERR_BAD_REQUEST);
                            Aud ->
                                case enterprise_sso_logic:aud_add(SystemId, Aud, actor(State)) of
                                    {ok, Res, created} ->
                                        elib_response:success(
                                            Req1,
                                            #{
                                                <<"aud">> => Aud,
                                                <<"result">> => <<"created">>,
                                                <<"configuration_version">> => Res
                                            }
                                        );
                                    {ok, Res, exists} ->
                                        elib_response:success(
                                            Req1,
                                            #{
                                                <<"aud">> => Aud,
                                                <<"result">> => <<"exists">>,
                                                <<"configuration_version">> => Res
                                            }
                                        );
                                    {error, Reason} ->
                                        reply_error(Req1, Reason)
                                end
                        end
                end
        end
    end);
sso_audience_item_action(<<"DELETE">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case {parse_id(Req1, system_id), binding_aud(Req1)} of
            {{ok, SystemId}, Aud} when is_binary(Aud), Aud =/= <<>> ->
                case enterprise_sso_logic:aud_remove(SystemId, Aud, actor(State)) of
                    {ok, removed} ->
                        elib_response:success(Req1, #{<<"ok">> => true});
                    {error, Reason} ->
                        reply_error(Req1, Reason)
                end;
            _ ->
                bad_id(Req1)
        end
    end);
sso_audience_item_action(_, Req0, _State) ->
    method_not_allowed(Req0).

binding_aud(Req) ->
    case cowboy_req:binding(aud, Req) of
        V when is_binary(V) -> V;
        _ -> <<>>
    end.

%% ===================================================================
%% BE05 GI-29 关联清单（GET；org 查询参数）INT01-FROZEN
%% ===================================================================

%% BE05 GI-29/30 本地助手：actor map 中的 adm id（镜像 admin logic
%% adm_user_id_of 形态——adm_user 非租户 user，0/缺省=null）。
-spec actor_adm_id_of(map()) -> integer() | null.
actor_adm_id_of(Actor) when is_map(Actor) ->
    case maps:get(adm_user_id, Actor, 0) of
        N when is_integer(N), N > 0 -> N;
        _ -> null
    end;
actor_adm_id_of(_) ->
    null.

%% 查询串整数参数（GET 清单用）。
-spec int_qs(cowboy_req:req(), binary()) -> undefined | binary().
int_qs(Req, Key) ->
    Qs = cowboy_req:parse_qs(Req),
    case proplists:get_value(Key, Qs) of
        undefined -> undefined;
        V when is_binary(V) -> V;
        _ -> undefined
    end.

-spec identity_links_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
identity_links_action(<<"GET">>, Req0, State) ->
    with_read(Req0, State, fun(Req1) ->
        case int_qs(Req1, <<"organization_id">>) of
            undefined ->
                elib_response:error(Req1, <<"缺少 organization_id"/utf8>>, ?ERR_BAD_REQUEST);
            OrgIdBin ->
                case catch ec_cnv:to_integer(OrgIdBin) of
                    OrgId when is_integer(OrgId), OrgId > 0 ->
                        case enterprise_identity_link_logic:list_links_tx(undefined, OrgId) of
                            {ok, Links} ->
                                elib_response:success(Req1, Links);
                            {error, Reason} ->
                                reply_error(Req1, Reason)
                        end;
                    _ ->
                        elib_response:error(Req1, <<"organization_id 非法"/utf8>>, ?ERR_BAD_REQUEST)
                end
        end
    end);
identity_links_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% ===================================================================
%% BE05 GI-30 确认（POST {organization_id, left_integration_system_id,
%% left_external_user_id, right_integration_system_id,
%% right_external_user_id}）INT01-FROZEN
%% ===================================================================

-spec identity_link_confirm_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
identity_link_confirm_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case read_body_map(Req1) of
            {error, Msg} ->
                elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
            {ok, Body} ->
                case
                    {
                        int_field(Body, <<"organization_id">>),
                        int_field(Body, <<"left_integration_system_id">>),
                        bin_field(Body, <<"left_external_user_id">>),
                        int_field(Body, <<"right_integration_system_id">>),
                        bin_field(Body, <<"right_external_user_id">>)
                    }
                of
                    {OrgId, SysA, ExtA, SysB, ExtB} when
                        is_integer(OrgId),
                        is_integer(SysA),
                        is_binary(ExtA),
                        is_integer(SysB),
                        is_binary(ExtB)
                    ->
                        AdmUserId = actor_adm_id_of(actor(State)),
                        case
                            enterprise_identity_link_logic:confirm_link_tx(
                                undefined, OrgId, SysA, ExtA, SysB, ExtB, AdmUserId
                            )
                        of
                            {ok, Row, CreatedFlag} ->
                                elib_response:success(Req1, #{
                                    <<"link">> => Row,
                                    <<"result">> => atom_to_binary(CreatedFlag, utf8)
                                });
                            {error, one_way_non_rebuildable} ->
                                elib_response:error(
                                    Req1,
                                    <<"该关联对已撤销，不可原样重建（单向语义）"/utf8>>,
                                    409
                                );
                            {error, {Code, Detail}} ->
                                reply_error(Req1, {Code, Detail});
                            {error, Reason} ->
                                reply_error(Req1, Reason)
                        end;
                    _ ->
                        elib_response:error(Req1, <<"缺少必填字段"/utf8>>, ?ERR_BAD_REQUEST)
                end
        end
    end);
identity_link_confirm_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% ===================================================================
%% BE05 GI-30 撤销（POST；org 在 body）
%% ===================================================================

-spec identity_link_revoke_action(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
identity_link_revoke_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, link_id) of
            error ->
                bad_id(Req1);
            {ok, LinkId} ->
                case read_body_map(Req1) of
                    {error, Msg} ->
                        elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
                    {ok, Body} ->
                        case int_field(Body, <<"organization_id">>) of
                            OrgId when is_integer(OrgId) ->
                                AdmUserId = actor_adm_id_of(actor(State)),
                                case
                                    enterprise_identity_link_logic:revoke_link_tx(
                                        undefined, OrgId, LinkId, AdmUserId
                                    )
                                of
                                    {ok, Row} ->
                                        elib_response:success(Req1, #{<<"link">> => Row});
                                    {error, {Code, Detail}} ->
                                        reply_error(Req1, {Code, Detail});
                                    {error, Reason} ->
                                        reply_error(Req1, Reason)
                                end;
                            _ ->
                                elib_response:error(
                                    Req1, <<"缺少 organization_id"/utf8>>, ?ERR_BAD_REQUEST
                                )
                        end
                end
        end
    end);
identity_link_revoke_action(_, Req0, _State) ->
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
%% RESIDUAL-P1：GI-17 Input 契约键转换（binary→atom；镜像 App 域
%% enterprise_webhook_handler:params_to_input 的 binary_to_atom 先例）。
body_to_atom_input(Params) when is_map(Params) ->
    maps:fold(
        fun(K, V, Acc) ->
            Acc#{binary_to_atom(K, utf8) => V}
        end,
        #{},
        Params
    ).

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

%%%===================================================================
%%% BE11 GI-16..21 / GI-23（INT01-FROZEN）
%%% ===================================================================

%% GI-16 POST（创建，secret_once）/ GI-17 GET（列表）：
%% /api/adm/enterprise/integration/systems/:system_id/webhooks
webhook_configs_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                case read_body_map(Req1) of
                    {error, Msg} ->
                        elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
                    {ok, Body} ->
                        OrgId = int_field(Body, <<"organization_id">>),
                        %% RESIDUAL-P1（BE11-c1 receipt §4）：logic configure 族
                        %% 合同为 atom 键（configure_tx/configure_system_tx 同款
                        %% “Input（atom 键）”；App 域 handler 以 params_to_input
                        %% 做 binary→atom 转换）。BE11 落地时 adm 侧直接喂二进制
                        %% 键——url/events/status 三键恒 undefined，GI-17 恒 400。
                        Input = body_to_atom_input(
                            maps:with([<<"url">>, <<"events">>, <<"status">>], Body)
                        ),
                        case
                            elib_pg:with_tx(fun(Conn) ->
                                enterprise_webhook_logic:admin_create_webhook_tx(
                                    Conn, SystemId, OrgId, Input
                                )
                            end)
                        of
                            {ok, Result} ->
                                elib_response:success(Req1, Result);
                            {error, {Code, _Detail}} ->
                                webhook_reply_error(Req1, Code)
                        end
                end
        end
    end);
webhook_configs_action(<<"GET">>, Req0, State) ->
    with_read(Req0, State, fun(Req1) ->
        case parse_id(Req1, system_id) of
            error ->
                bad_id(Req1);
            {ok, SystemId} ->
                Qs = maps:from_list(cowboy_req:parse_qs(Req1)),
                StatusF =
                    case maps:get(<<"status">>, Qs, undefined) of
                        <<"enabled">> -> 1;
                        <<"disabled">> -> 0;
                        _ -> undefined
                    end,
                Page = qs_int(Qs, <<"page">>, 1),
                Size = qs_int(Qs, <<"size">>, 10),
                case
                    elib_pg:with_tx(fun(Conn) ->
                        enterprise_webhook_config_repo:list_by_system_tx(
                            Conn, SystemId, StatusF, Page, Size
                        )
                    end)
                of
                    {ok, Rows} -> elib_response:success(Req1, Rows);
                    {error, _Reason} -> elib_response:error(Req1, <<"internal_error">>, 500)
                end
        end
    end);
webhook_configs_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% GI-18 GET 详情 / GI-20 POST status（CAS）/ GI-21 DELETE（软删 CAS）：
%% /api/adm/enterprise/integration/systems/:system_id/webhooks/:webhook_id
webhook_config_item_action(<<"GET">>, Req0, State) ->
    with_read(Req0, State, fun(Req1) ->
        case parse_id(Req1, webhook_id) of
            error ->
                bad_id(Req1);
            {ok, WebhookId} ->
                case
                    elib_pg:with_tx(fun(Conn) ->
                        enterprise_webhook_config_repo:find_by_id_tx(Conn, WebhookId)
                    end)
                of
                    {ok, Row} -> elib_response:success(Req1, Row);
                    {error, not_found} -> webhook_reply_error(Req1, <<"resource_not_found">>);
                    {error, _} -> elib_response:error(Req1, <<"internal_error">>, 500)
                end
        end
    end);
webhook_config_item_action(<<"POST">>, Req0, State) ->
    %% GI-20 启停（CAS expected_version 必填）
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, webhook_id) of
            error ->
                bad_id(Req1);
            {ok, WebhookId} ->
                case read_body_map(Req1) of
                    {error, Msg} ->
                        elib_response:error(Req1, Msg, ?ERR_BAD_REQUEST);
                    {ok, Body} ->
                        Status =
                            case maps:get(<<"status">>, Body, undefined) of
                                <<"enabled">> -> 1;
                                <<"disabled">> -> 0;
                                _ -> undefined
                            end,
                        Expected = int_field(Body, <<"expected_version">>),
                        case is_integer(Status) andalso is_integer(Expected) of
                            false ->
                                elib_response:error(
                                    Req1, <<"invalid_request"/utf8>>, ?ERR_BAD_REQUEST
                                );
                            true ->
                                case
                                    elib_pg:with_tx(fun(Conn) ->
                                        R = enterprise_webhook_config_repo:set_status_tx(
                                            Conn, WebhookId, Status, Expected
                                        ),
                                        case R of
                                            {ok, _V} ->
                                                enterprise_audit_event_repo:append_tx(
                                                    Conn, null, #{
                                                        resource_type =>
                                                            <<"enterprise_webhook_config">>,
                                                        resource_id => WebhookId,
                                                        action =>
                                                            <<"integration_webhook_status_changed">>,
                                                        actor_user_id => null,
                                                        actor_role => <<"platform_admin">>,
                                                        detail => #{
                                                            <<"status">> => Status,
                                                            <<"expected_version">> => Expected
                                                        }
                                                    }
                                                ),
                                                R;
                                            Err ->
                                                Err
                                        end
                                    end)
                                of
                                    {ok, V} ->
                                        elib_response:success(Req1, #{
                                            <<"ok">> => true,
                                            <<"configuration_version">> => V
                                        });
                                    {error, version_conflict} ->
                                        webhook_reply_error(Req1, <<"version_conflict">>);
                                    {error, _} ->
                                        elib_response:error(Req1, <<"internal_error">>, 500)
                                end
                        end
                end
        end
    end);
webhook_config_item_action(<<"DELETE">>, Req0, State) ->
    %% GI-21 软删（CAS；expected_version 走 query 参数）
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, webhook_id) of
            error ->
                bad_id(Req1);
            {ok, WebhookId} ->
                Qs = maps:from_list(cowboy_req:parse_qs(Req1)),
                Expected = qs_int(Qs, <<"expected_version">>, undefined),
                case is_integer(Expected) of
                    false ->
                        elib_response:error(
                            Req1, <<"expected_version required"/utf8>>, ?ERR_BAD_REQUEST
                        );
                    true ->
                        case
                            elib_pg:with_tx(fun(Conn) ->
                                R = enterprise_webhook_config_repo:soft_delete_tx(
                                    Conn, WebhookId, Expected
                                ),
                                case R of
                                    {ok, _V} ->
                                        enterprise_audit_event_repo:append_tx(Conn, null, #{
                                            resource_type => <<"enterprise_webhook_config">>,
                                            resource_id => WebhookId,
                                            action => <<"integration_webhook_config_deleted">>,
                                            actor_user_id => null,
                                            actor_role => <<"platform_admin">>,
                                            detail => #{<<"soft_deleted">> => true}
                                        }),
                                        R;
                                    Err ->
                                        Err
                                end
                            end)
                        of
                            {ok, _V} ->
                                elib_response:success(Req1, #{<<"ok">> => true});
                            {error, version_conflict} ->
                                webhook_reply_error(Req1, <<"version_conflict">>);
                            {error, _} ->
                                elib_response:error(Req1, <<"internal_error">>, 500)
                        end
                end
        end
    end);
webhook_config_item_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% GI-19 POST rotate（secret_once）：
%% /api/adm/enterprise/integration/systems/:system_id/webhooks/:webhook_id/rotate
webhook_config_rotate_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        case parse_id(Req1, webhook_id) of
            error ->
                bad_id(Req1);
            {ok, WebhookId} ->
                case
                    elib_pg:with_tx(fun(Conn) ->
                        enterprise_webhook_logic:admin_rotate_webhook_tx(Conn, WebhookId)
                    end)
                of
                    {ok, Result} ->
                        elib_response:success(Req1, Result);
                    {error, {Code, _Detail}} ->
                        webhook_reply_error(Req1, Code)
                end
        end
    end);
webhook_config_rotate_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% GI-23 POST Admin 人工重放（ACC-NEG-24 ⑤ 权限载体；普通角色 403 由
%% required_permission=write 门在中间件层拒绝——与本动作无关）：
%% /api/adm/enterprise/integration/webhook-deliveries/:delivery_id/replay
webhook_replay_action(<<"POST">>, Req0, State) ->
    with_write(Req0, State, fun(Req1) ->
        DeliveryId = cowboy_req:binding(delivery_id, Req1, undefined),
        case
            elib_pg:with_tx(fun(Conn) ->
                enterprise_webhook_logic:admin_replay_tx(
                    Conn, webhook_to_bin(DeliveryId)
                )
            end)
        of
            {ok, Result} ->
                elib_response:success(Req1, Result);
            {error, {Code, _Detail}} ->
                webhook_reply_error(Req1, Code)
        end
    end);
webhook_replay_action(_, Req0, _State) ->
    method_not_allowed(Req0).

%% BE11 新码本地信封直构（BE10-b 先例；BE15 错误码总表归一）。
webhook_reply_error(Req0, <<"webhook_config_conflict">>) ->
    elib_response:error(Req0, <<"webhook_config_conflict"/utf8>>, 409);
webhook_reply_error(Req0, <<"system_not_found">>) ->
    elib_response:error(Req0, <<"system_not_found"/utf8>>, 404);
webhook_reply_error(Req0, <<"version_conflict">>) ->
    elib_response:error(Req0, <<"version_conflict"/utf8>>, 409);
webhook_reply_error(Req0, <<"resource_not_found">>) ->
    elib_response:error(Req0, <<"resource_not_found"/utf8>>, 404);
webhook_reply_error(Req0, <<"binding_disabled">>) ->
    elib_response:error(Req0, <<"binding_disabled"/utf8>>, 403);
webhook_reply_error(Req0, <<"binding_expired">>) ->
    elib_response:error(Req0, <<"binding_expired"/utf8>>, 403);
webhook_reply_error(Req0, <<"owner_confirmation_required">>) ->
    elib_response:error(Req0, <<"owner_confirmation_required"/utf8>>, 403);
webhook_reply_error(Req0, <<"invalid_request">>) ->
    elib_response:error(Req0, <<"invalid_request"/utf8>>, ?ERR_BAD_REQUEST);
webhook_reply_error(Req0, _Reason) ->
    elib_response:error(Req0, <<"internal_error">>, 500).

qs_int(Qs, Key, Default) ->
    case maps:get(Key, Qs, undefined) of
        undefined ->
            Default;
        Bin when is_binary(Bin) ->
            try
                binary_to_integer(Bin)
            catch
                _:_ -> Default
            end;
        Other ->
            Other
    end.

webhook_to_bin(B) when is_binary(B) -> B;
webhook_to_bin(I) when is_integer(I) -> integer_to_binary(I);
webhook_to_bin(_) -> <<>>.
