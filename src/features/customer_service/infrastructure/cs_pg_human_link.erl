-module(cs_pg_human_link).

-moduledoc "BE13 Visitor→Human 安全关联 SQL 面（infrastructure；PREP-08 §C.1\n"
"单事务：4 FOR SHARE + 2 INSERT，零 UPDATE/DELETE——历史连续性证明点 §E）。\n"
"binding 写入经 enterprise_business_facade:bind_contact_human_tx（铁律 5 跨\n"
"Feature 只准引用 facade）；审计经 cs_pg_store:append_event_in 同事务。".

-export([link_tx/4]).

-include("log.hrl").

%% @doc Conn=undefined → elib_pg:with_tx 自管；注入 pid（测试隔离/外层事务）
%% → Fun 直接执行（语句并入调用方事务）。
link_tx(Conn, Ctx, VisitTokenRaw, InstallationId) when is_binary(VisitTokenRaw) ->
    %% digest 与 cs_access_app:default_digest 同式（sha256 hex；确定性）。
    Digest = binary:encode_hex(crypto:hash(sha256, VisitTokenRaw)),
    Fun = fun(InnerConn) ->
        do_link(InnerConn, Ctx, Digest, InstallationId)
    end,
    case conn_exec(Conn, Fun) of
        {ok, Result} -> {ok, Result};
        {rollback, Reason} -> {rollback, Reason};
        {error, Reason} -> {error, Reason}
    end;
link_tx(_Conn, _Ctx, _VisitTokenRaw, _InstallationId) ->
    {error, invalid_request}.

conn_exec(Conn, Fun) ->
    case Conn of
        undefined -> elib_pg:with_tx(Fun);
        _ -> Fun(Conn)
    end.

do_link(Conn, Ctx, Digest, InstallationId) ->
    OrgId = maps:get(organization_id, Ctx),
    ContactId = maps:get(contact_id, Ctx),
    UserId = maps:get(user_id, Ctx),
    %% 步骤 0：org 归档门（稳定 denial F13：archived 拒新写入，历史保留）
    case org_writable(Conn, OrgId) of
        ok ->
            do_link_locked(Conn, Ctx, Digest, InstallationId, OrgId, ContactId, UserId);
        {error, Reason} ->
            {rollback, Reason}
    end.

do_link_locked(Conn, Ctx, Digest, InstallationId, OrgId, ContactId, UserId) ->
    %% 步骤 1：token 行 FOR SHARE（封死校验后并发 revoke 窗）
    case token_for_share(Conn, OrgId, Digest) of
        {ok, Token} ->
            %% 步骤 2：tx 内以行状态重判作用域（revoked/expires）
            case visitor_scope(Token) of
                ok ->
                    %% 步骤 2b：token↔ctx contact 交叉校验（ctx contact 只来自
                    %% 认证层 token 作用域——双源不一致即伪造/竞态，拒）
                    case
                        maps:get(<<"contact_id">>, Token) =:=
                            maps:get(contact_id, Ctx)
                    of
                        true ->
                            link_locked(
                                Conn,
                                Ctx,
                                InstallationId,
                                OrgId,
                                ContactId,
                                UserId,
                                maps:get(<<"id">>, Token)
                            );
                        false ->
                            {rollback, cross_contact}
                    end;
                {error, Reason} ->
                    {rollback, Reason}
            end;
        {error, Reason} ->
            {rollback, Reason}
    end.

%% 步骤 3-6（锁已齐）：账户活性 → contact 活性 → INSERT binding（DB 唯一
%% 裁决）→ append-only 审计恰一行（幂等重放不追加——重放前后 event 计数
%% 不变，PREP-08 §C.2）。
link_locked(Conn, Ctx, InstallationId, OrgId, ContactId, UserId, TokenId) ->
    case human_active(Conn, UserId) of
        ok ->
            case contact_active(Conn, OrgId, ContactId) of
                ok ->
                    case
                        enterprise_business_facade:bind_contact_human_tx(
                            Conn, OrgId, ContactId, UserId
                        )
                    of
                        {ok, inserted, Binding} ->
                            case
                                audit_linked(
                                    Conn, Ctx, Binding, TokenId, InstallationId
                                )
                            of
                                ok ->
                                    {ok, {Binding, linked}};
                                {error, Reason} ->
                                    {rollback, {audit, Reason}}
                            end;
                        {ok, already_linked, Binding} ->
                            {ok, {Binding, already_linked}};
                        {error, slot_retired} ->
                            {rollback, contact_human_binding_retired};
                        {error, contact_already_bound} ->
                            {rollback, contact_already_bound};
                        {error, human_contact_slot_conflict} ->
                            {rollback, human_contact_slot_conflict};
                        {error, Reason} ->
                            {rollback, {bind, Reason}}
                    end;
                {error, Reason} ->
                    {rollback, Reason}
            end;
        {error, Reason} ->
            {rollback, Reason}
    end.

%% 步骤 0：org 行 FOR SHARE（封死并发 archive）。
org_writable(Conn, OrgId) ->
    Sql =
        <<"SELECT status FROM organization WHERE id = $1 FOR SHARE">>,
    case elib_pg:query(Conn, Sql, [OrgId]) of
        {ok, [#{<<"status">> := <<"archived">>} | _]} ->
            {error, organization_archived};
        {ok, [_ | _]} ->
            ok;
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            {error, Reason}
    end.

%%%===================================================================
%%% tx 内 4 FOR SHARE（全只读；PREP-08 §C.1 步骤 1-4）
%%%===================================================================

%% 步骤 1：digest 同语句查找 + FOR SHARE（跨 Org token 物理命中不了行）。
token_for_share(Conn, OrgId, Digest) ->
    Sql =
        <<
            "SELECT id, contact_id, token_digest,"
            " extract(epoch from expires_at)::bigint AS expires_at,"
            " extract(epoch from revoked_at)::bigint AS revoked_at"
            " FROM customer_service_visit_token"
            " WHERE organization_id = $1 AND token_digest = $2"
            " FOR SHARE"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, Digest]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, credential_invalid};
        {error, Reason} -> {error, Reason}
    end.

%% 步骤 2：visitor 作用域（A05：未吊销 + 未过期；DB 行状态重判）。
visitor_scope(Token) ->
    Now = erlang:system_time(second),
    case maps:get(<<"revoked_at">>, Token, null) of
        null ->
            case maps:get(<<"expires_at">>, Token, 0) of
                Exp when is_integer(Exp), Exp > Now -> ok;
                _ -> {error, token_expired}
            end;
        _ ->
            {error, token_revoked}
    end.

%% 步骤 3：Human 账户活性（顾客不是员工——零 member/governance 判定）。
human_active(Conn, UserId) ->
    Sql =
        <<
            "SELECT id FROM \"user\" WHERE id = $1"
            " AND account_type = 0 AND status = 1 FOR SHARE"
        >>,
    case elib_pg:query(Conn, Sql, [UserId]) of
        {ok, [_ | _]} -> ok;
        {ok, []} -> {error, human_not_active};
        {error, Reason} -> {error, Reason}
    end.

%% 步骤 4：contact 活性行 FOR SHARE（封死并发 archive）。
contact_active(Conn, OrgId, ContactId) ->
    Sql =
        <<
            "SELECT id, status FROM enterprise_contact"
            " WHERE organization_id = $1 AND id = $2 FOR SHARE"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, ContactId]) of
        {ok, [#{<<"status">> := <<"archived">>} | _]} ->
            {error, contact_archived};
        {ok, [_ | _]} ->
            ok;
        {ok, []} ->
            {error, resource_not_found};
        {error, Reason} ->
            {error, Reason}
    end.

%%%===================================================================
%%% 审计（唯一审计行；append-only 表，F9）
%%%===================================================================

audit_linked(Conn, Ctx, Binding, TokenId, InstallationId) ->
    OrgId = maps:get(organization_id, Ctx),
    ContactId = maps:get(contact_id, Ctx),
    UserId = maps:get(user_id, Ctx),
    WorkspaceId = workspace_for_event(Conn, OrgId, ContactId),
    Detail0 = #{
        <<"contact_id">> => ContactId,
        <<"binding_id">> => maps:get(<<"id">>, Binding),
        <<"user_id">> => UserId,
        <<"visit_token_id">> => TokenId
    },
    Detail =
        case InstallationId of
            undefined -> Detail0;
            Iid when is_integer(Iid) -> Detail0#{<<"installation_id">> => Iid};
            _ -> Detail0
        end,
    Event = #{
        action => <<"contact.human_linked">>,
        actor_kind => <<"visitor">>,
        actor_user_id => UserId,
        session_id => null,
        workspace_id => WorkspaceId,
        detail => Detail
    },
    case cs_pg_store:append_event_in(Conn, OrgId, Event) of
        {ok, _EventId} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% workspace_id 解析（customer_service_event 该列 NOT NULL，迁移 135）：
%% 按 135 确定性回填链——contact 最新会话 workspace → org 默认 workspace →
%% 最小 active workspace（三段全部只读；零写回填）。
workspace_for_event(Conn, OrgId, ContactId) ->
    Sql =
        <<
            "SELECT s.workspace_id FROM customer_service_session s"
            " WHERE s.organization_id = $1 AND s.contact_id = $2"
            " ORDER BY s.created_at DESC, s.id DESC LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, ContactId]) of
        {ok, [#{<<"workspace_id">> := Ws} | _]} when is_integer(Ws) ->
            Ws;
        _ ->
            default_workspace(Conn, OrgId)
    end.

default_workspace(Conn, OrgId) ->
    Sql =
        <<
            "SELECT COALESCE("
            "  (SELECT d.workspace_id FROM organization_default_workspace d"
            "    WHERE d.organization_id = $1 LIMIT 1),"
            "  (SELECT MIN(w.id) FROM workspace w"
            "    WHERE w.organization_id = $1 AND w.status = 'active'))"
            " AS workspace_id"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId]) of
        {ok, [#{<<"workspace_id">> := Ws} | _]} when is_integer(Ws) -> Ws;
        _ -> null
    end.

%%%===================================================================
%%% 响应组装（PREP-08 §A.3 六键；首答/重放同形）
%%%===================================================================

reply(OrgId, ContactId, UserId, Binding, Status) ->
    #{
        <<"organization_id">> => OrgId,
        <<"contact_id">> => ContactId,
        <<"user_id">> => UserId,
        <<"binding_id">> => maps:get(<<"id">>, Binding),
        <<"status">> => atom_to_binary(Status, utf8),
        <<"linked_at">> => maps:get(<<"created_at">>, Binding, null)
    }.

%%%===================================================================
%%% 内部
%%%===================================================================

%% Conn=undefined（handler 默认路径）→ elib_pg:with_tx 自管；测试可注入
%% 既有 Conn（with_conn 语义：既有 conn 直接执行 Fun）。
with_conn(Conn, Fun) ->
    case Conn of
        undefined -> elib_pg:with_tx(Fun);
        _ -> Fun(Conn)
    end.
