-module(cs_human_link_app).

-moduledoc "BE13 Visitor→Human 安全关联（FROZEN ADR-06 / PREP-08 §B/C）。\n"
"\n"
"application 层只做响应组装与域错误翻译——零 SQL、零 elib_pg（铁律 5，\n"
"arch-check 落实）；单事务 SQL 面（4 FOR SHARE + 2 INSERT，零 UPDATE/\n"
"DELETE）在 infrastructure `cs_pg_human_link`，binding 写入经\n"
"`enterprise_business_facade:bind_contact_human_tx`（跨 Feature 只准引用\n"
"facade）。\n"
"\n"
"双侧控制权：Visitor=visit token 明文持有（digest 只存库，认证层 verify 后\n"
"tx 内 FOR SHARE 重取封死并发 revoke 窗）；Human=JWT current_uid（顾客不是\n"
"企业员工，绝不要求 member 事实——与 cs_seat 本质分界）+ 事务内账户活性\n"
"DB 复核（account_type=0 AND status=1，镜像 00000176:59-67）。\n"
"\n"
"contact_id 只来自 token 作用域（认证层），请求体永不接受标识字段；\n"
"幂等真源=DB 三元组唯一约束（uq_echb_org_contact_user），应用层零先查后插；\n"
"幂等重放不写第二条审计 event。".

-export([link_tx/4]).

-include("log.hrl").

%% @doc 单事务关联。Ctx = cs_auth 授权上下文
%% #{organization_id, contact_id, user_id}（contact_id 只来自 token 作用域）；
%% VisitTokenRaw = 明文 visit token（仅用于 tx 内 digest 重取行锁，不落库
%% 不入 ctx）；InstallationId = 可选设备证据快照（只进审计 detail）。
%% Conn=undefined → 基础设施自管事务；注入 pid（测试隔离）→ 语句并入
%% 调用方事务。
%% 返回 {ok, linked | already_linked, #{organization_id, contact_id, user_id,
%% binding_id, status, linked_at}} | {error, Reason}（Reason 由 cs_http
%% classify 翻译为 A.4 错误码表）。
-spec link_tx(any(), map(), binary(), undefined | integer()) ->
    {ok, linked | already_linked, map()} | {error, term()}.
link_tx(Conn, Ctx, VisitTokenRaw, InstallationId) when
    is_binary(VisitTokenRaw)
->
    OrgId = maps:get(organization_id, Ctx),
    ContactId = maps:get(contact_id, Ctx),
    UserId = maps:get(user_id, Ctx),
    case cs_pg_human_link:link_tx(Conn, Ctx, VisitTokenRaw, InstallationId) of
        {ok, {Binding, Kind}} ->
            {ok, Kind, reply(OrgId, ContactId, UserId, Binding, Kind)};
        {rollback, Reason} ->
            case is_domain_code(Reason) of
                true ->
                    {error, Reason};
                false ->
                    ?ERROR_LOG("[BE13] human link rollback: ~p~n", [Reason]),
                    {error, internal_error}
            end;
        {error, Reason} ->
            ?ERROR_LOG("[BE13] human link error: ~p~n", [Reason]),
            {error, internal_error}
    end;
link_tx(_Conn, _Ctx, _VisitTokenRaw, _InstallationId) ->
    {error, invalid_request}.

%% 域错误白名单（A.4 表；application 翻译层——infrastructure 只回报原因）。
is_domain_code(R) when is_atom(R) ->
    lists:member(
        R,
        [
            credential_invalid,
            token_expired,
            token_revoked,
            human_not_active,
            contact_archived,
            resource_not_found,
            organization_archived,
            contact_already_bound,
            human_contact_slot_conflict,
            contact_human_binding_retired,
            cross_contact
        ]
    );
is_domain_code(_) ->
    false.

reply(OrgId, ContactId, UserId, Binding, Status) ->
    #{
        <<"organization_id">> => OrgId,
        <<"contact_id">> => ContactId,
        <<"user_id">> => UserId,
        <<"binding_id">> => maps:get(<<"id">>, Binding),
        <<"status">> => atom_to_binary(Status, utf8),
        <<"linked_at">> => maps:get(<<"created_at">>, Binding, null)
    }.
