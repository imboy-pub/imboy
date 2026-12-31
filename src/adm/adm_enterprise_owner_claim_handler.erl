-module(adm_enterprise_owner_claim_handler).

-behaviour(cowboy_rest).

%%%
% Owner 认领治理面 handler（BE17, RUN IMBOY_APP_DECOUPLING_20261203_RUN01;
% GI-24 认领 / GI-25 变更 / GI-26 转移，INT01-FROZEN；
% 镜像 adm_enterprise_integration_handler 的会话/ACL/审计纪律）。
%
% 路由绑定名与 imboy_router:enterprise_owner_claim_routes/0 的
% `:organization_id` 逐字一致（改一处必须同时改另一处）。
%
% ADR-000-13 item 4 / F-5：本面只接受显式 Admin 会话调用；证据规则
% （目录来源 owner 标记映射）在 logic 层服务端裁决，请求体不携带任何
% 可替代证据的字段。
%%%

-export([init/2]).

-include("error_code.hrl").

-define(ACL_WRITE, <<"enterprise_business:write">>).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Req1 =
        case {Action, cowboy_req:method(Req0)} of
            {list, <<"GET">>} ->
                list_organizations(Req0, State);
            {Write, <<"POST">>} when Write =/= list ->
                with_write(Req0, State, fun(Req) -> action(Action, Req, State) end);
            _ ->
                cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0)
        end,
    {ok, Req1, State}.

%%%===================================================================
%%% Actions
%%%===================================================================

list_organizations(Req, State) ->
    case adm_acl:ensure_permission(State, <<"enterprise_business:read">>, Req) of
        {error, RespReq} ->
            RespReq;
        ok ->
            {Page, Size} = elib_param:page_qs(cowboy_req:parse_qs(Req), 10),
            {ok, Status} = elib_param:binary(owner_claim_status, Req, <<>>),
            {ok, Query} = elib_param:binary(q, Req, <<>>),
            case enterprise_owner_claim_logic:list_organizations(Page, Size, Status, Query) of
                {ok, Result} -> elib_response:success(Req, Result);
                {error, Reason} -> reply_error(Req, Reason)
            end
    end.

action(claim, Req0, State) ->
    run(Req0, State, claim);
action(change, Req0, State) ->
    run(Req0, State, change);
action(transfer, Req0, State) ->
    run(Req0, State, transfer);
action(_Unknown, Req0, _State) ->
    elib_response:error(Req0, <<"未知的 Owner 认领动作"/utf8>>, ?ERR_NOT_FOUND).

run(Req0, State, Action) ->
    case parse_id(Req0) of
        error ->
            elib_response:error(Req0, <<"ID 格式错误"/utf8>>, ?ERR_BAD_REQUEST);
        {ok, OrgId} ->
            case read_body_map(Req0) of
                {error, Msg} ->
                    elib_response:error(Req0, Msg, ?ERR_BAD_REQUEST);
                {ok, Body} ->
                    Uid = int_field(Body, <<"claimant_user_id">>),
                    Input = #{claimant_user_id => Uid, operator => actor(State)},
                    Reason0 = maps:get(<<"reason">>, Body, undefined),
                    case enterprise_owner_claim_logic:admin_action(Action, OrgId, Input, Reason0) of
                        {ok, Org} -> elib_response:success(Req0, Org);
                        {error, Reason} -> reply_error(Req0, Reason)
                    end
            end
    end.

%%%===================================================================
%%% 内部（镜像 adm_enterprise_integration_handler）
%%%===================================================================

with_write(Req0, State, Fun) ->
    case adm_acl:ensure_permission(State, ?ACL_WRITE, Req0) of
        {error, RespReq} -> RespReq;
        ok -> Fun(Req0)
    end.

parse_id(Req) ->
    try cowboy_req:binding(organization_id, Req) of
        V when is_binary(V) ->
            try binary_to_integer(string:trim(V)) of
                Id when Id > 0 -> {ok, Id};
                _ -> error
            catch
                _:_ -> error
            end;
        _ ->
            error
    catch
        _:_ -> error
    end.

read_body_map(Req0) ->
    case cowboy_req:read_body(Req0, #{length => 65536, period => 15000}) of
        {ok, <<>>, _Req} ->
            {ok, #{}};
        {ok, Body, _Req} when byte_size(Body) =< 65536 ->
            try jsone:decode(Body, [{object_format, map}]) of
                Data when is_map(Data) -> {ok, Data};
                _ -> {error, <<"请求体必须是 JSON 对象"/utf8>>}
            catch
                _:_ -> {error, <<"请求体必须是合法 JSON"/utf8>>}
            end;
        {_, _, _Req} ->
            {error, <<"请求体超出允许大小"/utf8>>}
    end.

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

-spec actor(map()) -> map().
actor(State) ->
    #{adm_user_id => maps:get(adm_user_id, State, 0)}.

reply_error(Req0, Reason) ->
    {Code, Msg} = error_map(Reason),
    elib_response:error(Req0, Msg, Code).

error_map(not_found) ->
    {?ERR_NOT_FOUND, <<"资源不存在"/utf8>>};
error_map(claim_evidence_required) ->
    {?ERR_FORBIDDEN, <<"缺少可信 Owner 认领证据：目录来源数据中没有可映射的 owner 标记"/utf8>>};
error_map(already_claimed) ->
    {?ERR_CONFLICT, <<"该企业已完成 Owner 认领"/utf8>>};
error_map(resource_conflict) ->
    {?ERR_CONFLICT, <<"仅可认领启用中的企业"/utf8>>};
error_map(initial_owner_conflict) ->
    {?ERR_CONFLICT, <<"指定用户已是当前 Owner"/utf8>>};
error_map(confirmed_human_owner_required) ->
    {?ERR_FORBIDDEN, <<"认领对象必须是启用状态的 Human 账号"/utf8>>};
error_map(previous_owner_member_missing) ->
    {500, <<"服务内部错误"/utf8>>};
error_map(owner_membership_not_created) ->
    {500, <<"服务内部错误"/utf8>>};
error_map(invalid_filter) ->
    {?ERR_BAD_REQUEST, <<"认领状态或分页参数无效"/utf8>>};
error_map(invalid_reason) ->
    {?ERR_BAD_REQUEST, <<"操作原因必填，长度为 1 至 512 个字符"/utf8>>};
error_map(invalid_request) ->
    {?ERR_BAD_REQUEST, <<"claimant_user_id 必填且须为正整数"/utf8>>};
error_map({audit_failed, _Inner}) ->
    {500, <<"服务内部错误"/utf8>>};
error_map(_) ->
    {500, <<"服务内部错误"/utf8>>}.
