%%% @doc 客服会话已读游标的 PG 语句与事务内辅助（CS-BE-04 / CS-DEC-02）：
%%% 候选游标收敛、CX-04 跨会话守卫、单调 upsert、读状态、transfer 边界，
%%% 以及 PG30 增补的 WAL 已读事实投影。对外入口（ack_session_read、
%%% project_accepted_read_in、fetch_session_read_state）仍由 cs_pg_session 导出；
%%% cs_pg_session 单向依赖本模块。铁律 6：全部语句同语句带
%%% `organization_id` + `workspace_id`，sql_statements/0 即该机械断言集。
-module(cs_pg_session_read).

-moduledoc "客服会话已读游标的 PG 语句与事务内辅助（收敛 / 跨会话守卫 / 单调 upsert / 读状态 / transfer 边界 / WAL 投影）。".
-export([
    project_accepted_read_in/4,
    fetch_session_read_state/4,
    transfer_cursor_boundary_in/7,
    effective_cursor_in/5,
    cross_conversation_guard_in/5,
    upsert_cursor_in/7,
    read_state_in/5,
    sql_statements/0
]).

%% CS-BE-04（CS-DEC-02）：ACK 的单调 upsert。DO UPDATE 带 WHERE
%% 「旧值 < 新值」：条件不满足即零行 no-op——重复/乱序后到的旧 ACK 不改
%% 任何列（updated_at 不被刷新），游标永不回退。冲突键是
%% uq_csrc_org_session_identity（游标绑定 org+session+经办 identity，
%% 不是全局 user）。时间由注入的 At（epoch 秒）落库，不读 now()。
-define(SQL_ACK_CURSOR_UPSERT, <<
    "INSERT INTO customer_service_read_cursor"
    " (id, organization_id, workspace_id, session_id, business_identity_id,"
    "  last_read_message_id, created_at, updated_at)"
    " VALUES ($1, $2, $3, $4, $5, $6, to_timestamp($7), to_timestamp($7))"
    " ON CONFLICT (organization_id, session_id, business_identity_id) DO UPDATE"
    "   SET last_read_message_id = EXCLUDED.last_read_message_id,"
    "       updated_at = EXCLUDED.updated_at"
    " WHERE customer_service_read_cursor.last_read_message_id"
    "       < EXCLUDED.last_read_message_id"
>>).

%% A verified WAL fact already resolved the effective cursor. Only check its
%% exact projected target and tenant here; never clamp against a later PG view.
-define(SQL_PROJECTED_READ_TARGET, <<
    "SELECT s.id FROM customer_service_session s"
    " WHERE (s.organization_id,s.workspace_id,s.id,s.conversation_id) = ($1,$2,$3,$4)"
    " AND ($5::bigint = 0 OR EXISTS (SELECT 1 FROM enterprise_message m"
    " WHERE (m.organization_id,m.workspace_id,m.conversation_id,m.id) = ($1,$2,$4,$5)))"
>>).

%% CS-BE-04：ACK 目标收敛——候选游标只能指向该会话 conversation 中已存在的
%% 消息 id（不存在的/未来的 id 不越过消息事实上界），无更早消息则 0。
-define(SQL_ACK_EFFECTIVE_CURSOR, <<
    "SELECT COALESCE(MAX(m.id), 0)::bigint AS effective"
    "  FROM enterprise_message m"
    " WHERE m.organization_id = $1 AND m.workspace_id = $2"
    "   AND m.conversation_id = $3 AND m.id <= $4"
>>).

%% CX-04：跨会话 ACK 拒绝判据——候选 id 是真实存在、但不属于本会话
%% conversation 的消息（TSID 全局唯一，id 等值即唯一定位；org/workspace/
%% conversation 三元组不等即「别人的消息」）⇒ crossed = 1。不存在任何消息
%% 的 id（未来/已 purge）不命中，仍走上面的 clamp 收敛——CS-DEC-02 的
%% clamp 与 CX-04 的 reject 按输入域正交共存：别人的真实消息拒绝，
%% 不存在的 id 收敛。
-define(SQL_ACK_CROSS_CONVERSATION, <<
    "SELECT count(*)::int AS crossed"
    "  FROM enterprise_message m"
    " WHERE m.id = $4"
    "   AND (m.organization_id, m.workspace_id, m.conversation_id)"
    "       IS DISTINCT FROM ($1, $2, $3)"
>>).

%% CS-BE-04：transfer 边界的取值——transfer 时刻会话内已存在的最大
%% message id（无消息为 0）。
-define(SQL_TRANSFER_BOUNDARY_MAX, <<
    "SELECT COALESCE(MAX(m.id), 0)::bigint AS boundary"
    "  FROM enterprise_message m"
    " WHERE m.organization_id = $1 AND m.workspace_id = $2"
    "   AND m.conversation_id = $3"
>>).

%% CS-BE-04：读状态单语句——游标（LEFT JOIN 本经办 identity 的游标行）
%% 与未读数（enterprise_message 事实现算：visible ∧ sender_type='contact'
%% ∧ id > cursor）。无冗余计数表；游标不存在（尚未读过）从 0 起算。
-define(SQL_SESSION_READ_STATE, <<
    "SELECT COALESCE(c.last_read_message_id, 0)::bigint AS last_read_message_id,"
    "       (SELECT count(*) FROM enterprise_message m"
    "         WHERE m.organization_id = s.organization_id"
    "           AND m.workspace_id = s.workspace_id"
    "           AND m.conversation_id = s.conversation_id"
    "           AND m.id > COALESCE(c.last_read_message_id, 0)"
    "           AND m.sender_type = 'contact'"
    "           AND m.visibility = 'visible') AS unread_count"
    "  FROM customer_service_session s"
    "  LEFT JOIN customer_service_read_cursor c"
    "    ON c.organization_id = s.organization_id"
    "   AND c.session_id = s.id"
    "   AND c.business_identity_id = $3"
    " WHERE s.organization_id = $1 AND s.workspace_id = $2 AND s.id = $4"
>>).

%% CS-BE-04：transfer 边界 upsert（同改绑事务执行）——受让人游标写入
%% 「transfer 时刻会话内已存在的最大 message id」（$6 = 已查得的边界值，
%% 无消息为 0）。无条件覆盖（DO UPDATE 不带 WHERE）：transfer 是新
%% assignment 边界的确立事件，不是 ACK——A→B→A 重受让时，前次游标被
%% 新边界取代（transfer 前的历史对受让人默认 0 unread，CS-DEC-02）。
-define(SQL_TRANSFER_CURSOR_BOUNDARY, <<
    "INSERT INTO customer_service_read_cursor"
    " (id, organization_id, workspace_id, session_id, business_identity_id,"
    "  last_read_message_id, created_at, updated_at)"
    " VALUES ($1, $2, $3, $4, $5, $6, to_timestamp($7), to_timestamp($7))"
    " ON CONFLICT (organization_id, session_id, business_identity_id) DO UPDATE"
    "   SET last_read_message_id = EXCLUDED.last_read_message_id,"
    "       updated_at = EXCLUDED.updated_at"
>>).

%% 游标语句集：与原 cs_pg_session:sql_statements/0 的游标段同顺序、同集合
%% （cs_pg_session:sql_statements/0 以 cons 并入，整体集合不变）。
-spec sql_statements() -> [binary()].
sql_statements() ->
    [
        ?SQL_ACK_CURSOR_UPSERT,
        ?SQL_PROJECTED_READ_TARGET,
        ?SQL_ACK_EFFECTIVE_CURSOR,
        ?SQL_ACK_CROSS_CONVERSATION,
        ?SQL_TRANSFER_BOUNDARY_MAX,
        ?SQL_SESSION_READ_STATE,
        ?SQL_TRANSFER_CURSOR_BOUNDARY
    ].

%% ===================================================================
%% 事务内辅助（调用方持有事务；失败以 throw({rollback, …}) 回滚）
%% ===================================================================

%% The verified caller owns Ra authority plus ordering against transfer and
%% must project the target message before this fact in its checkpoint transaction.
-spec project_accepted_read_in(term(), pos_integer(), pos_integer(), map()) -> ok.
project_accepted_read_in(Conn, Org, Workspace, #{
    session_id := Session,
    conversation_id := Conversation,
    business_identity_id := Identity,
    effective_message_id := Effective,
    accepted_at := At
}) when
    is_integer(Org),
    Org > 0,
    is_integer(Workspace),
    Workspace > 0,
    is_integer(Session),
    Session > 0,
    is_integer(Conversation),
    Conversation > 0,
    is_integer(Identity),
    Identity > 0,
    is_integer(Effective),
    Effective >= 0,
    is_integer(At),
    At > 0
->
    case
        elib_pg:query(Conn, ?SQL_PROJECTED_READ_TARGET, [
            Org, Workspace, Session, Conversation, Effective
        ])
    of
        {ok, [#{<<"id">> := Session}]} ->
            upsert_cursor_in(Conn, Org, Workspace, Session, Identity, Effective, At);
        {ok, []} ->
            elib_pg:abort({rollback, cs_read_projection_target_unavailable});
        {error, Reason} ->
            elib_pg:abort(
                {rollback, {cs_read_projection_failed, cs_pg_common:normalize_error(Reason)}}
            )
    end;
project_accepted_read_in(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_cs_accepted_read}).

%% @doc 会话读状态（游标 + 未读数；单语句租户裁决，只读零副作用）。
-spec fetch_session_read_state(integer(), integer(), integer(), integer()) ->
    {ok, cs_store_port:read_state()} | {error, term()}.
fetch_session_read_state(OrgId, WorkspaceId, SessionId, IdentityId) ->
    case
        cs_pg_common:fetch_one(
            ?SQL_SESSION_READ_STATE, [OrgId, WorkspaceId, IdentityId, SessionId], [
                last_read_message_id, unread_count
            ]
        )
    of
        {ok, #{last_read_message_id := Cursor, unread_count := Unread}} ->
            {ok, #{
                session_id => SessionId,
                business_identity_id => IdentityId,
                last_read_message_id => Cursor,
                unread_count => Unread
            }};
        {error, _} = Err ->
            Err
    end.

%% 候选游标收敛：只承认会话 conversation 内已存在的消息 id（<= 候选的最大
%% id）；候选之前无任何消息（或候选 <= 0）则 0。
effective_cursor_in(Conn, OrgId, WorkspaceId, ConversationId, Candidate) ->
    case
        elib_pg:query(Conn, ?SQL_ACK_EFFECTIVE_CURSOR, [
            OrgId, WorkspaceId, ConversationId, Candidate
        ])
    of
        {ok, [#{<<"effective">> := N}]} when is_integer(N), N >= 0 -> N;
        {ok, _} -> throw({rollback, {error, {cursor_effective_unavailable, Candidate}}});
        {error, Reason} -> throw({rollback, {error, cs_pg_common:normalize_error(Reason)}})
    end.

%% CX-04 跨会话守卫：候选 id 真实存在但属于别的 conversation ⇒ 拒绝整个
%% ACK（throw rollback，游标零变动）。不存在任何消息的 id（未来/已 purge）
%% 不命中本守卫，维持 CS-DEC-02 的 clamp 语义——两条合同的输入域正交：
%% 「别人的真实消息」拒绝，「不存在的 id」收敛。
cross_conversation_guard_in(_Conn, _OrgId, _WorkspaceId, _ConversationId, Candidate) when
    Candidate =< 0
->
    ok;
cross_conversation_guard_in(Conn, OrgId, WorkspaceId, ConversationId, Candidate) ->
    case
        elib_pg:query(Conn, ?SQL_ACK_CROSS_CONVERSATION, [
            OrgId, WorkspaceId, ConversationId, Candidate
        ])
    of
        {ok, [#{<<"crossed">> := 0}]} ->
            ok;
        {ok, [#{<<"crossed">> := N}]} when N > 0 ->
            throw({rollback, {error, {cross_conversation_message, Candidate}}});
        {ok, _} ->
            throw({rollback, {error, {cursor_cross_check_unavailable, Candidate}}});
        {error, Reason} ->
            throw({rollback, {error, cs_pg_common:normalize_error(Reason)}})
    end.

%% 单调 upsert：DO UPDATE 带 WHERE（旧值 < 新值），条件不满足即零行
%% no-op（幂等）；成功与否都以回读状态为准。
upsert_cursor_in(Conn, OrgId, WorkspaceId, SessionId, IdentityId, Effective, At) ->
    Params = [
        cs_tsid:new_id(cs_read_cursor), OrgId, WorkspaceId, SessionId, IdentityId, Effective, At
    ],
    case elib_pg:execute(Conn, ?SQL_ACK_CURSOR_UPSERT, Params) of
        {ok, _} ->
            ok;
        {error, Reason} ->
            throw({rollback, {error, cs_pg_common:normalize_error(Reason)}})
    end.

%% transfer 边界（在改绑事务内调用）：受让人游标 = transfer 时刻会话内
%% 已存在的最大 message id（无消息为 0）；无条件覆盖旧游标行。
transfer_cursor_boundary_in(Conn, OrgId, WorkspaceId, SessionId, ToIdentityId, ConversationId, At) ->
    case elib_pg:query(Conn, ?SQL_TRANSFER_BOUNDARY_MAX, [OrgId, WorkspaceId, ConversationId]) of
        {ok, [#{<<"boundary">> := N}]} when is_integer(N), N >= 0 ->
            Params = [
                cs_tsid:new_id(cs_read_cursor),
                OrgId,
                WorkspaceId,
                SessionId,
                ToIdentityId,
                N,
                At
            ],
            case elib_pg:execute(Conn, ?SQL_TRANSFER_CURSOR_BOUNDARY, Params) of
                {ok, _} ->
                    ok;
                {error, Reason} ->
                    throw({rollback, {error, cs_pg_common:normalize_error(Reason)}})
            end;
        {ok, _} ->
            throw({rollback, {error, cursor_boundary_unavailable}});
        {error, Reason} ->
            throw({rollback, {error, cs_pg_common:normalize_error(Reason)}})
    end.

read_state_in(Conn, OrgId, WorkspaceId, SessionId, IdentityId) ->
    case
        elib_pg:query(Conn, ?SQL_SESSION_READ_STATE, [OrgId, WorkspaceId, IdentityId, SessionId])
    of
        {ok, [Row]} ->
            Normalized = cs_pg_common:normalize_row(
                Row, [last_read_message_id, unread_count]
            ),
            {ok, #{
                session_id => SessionId,
                business_identity_id => IdentityId,
                last_read_message_id => maps:get(last_read_message_id, Normalized),
                unread_count => maps:get(unread_count, Normalized)
            }};
        {ok, []} ->
            throw({rollback, {error, not_found}});
        {error, Reason} ->
            throw({rollback, {error, cs_pg_common:normalize_error(Reason)}})
    end.
