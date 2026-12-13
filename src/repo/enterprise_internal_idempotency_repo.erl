-module(enterprise_internal_idempotency_repo).

-moduledoc "internal API 幂等记录仓储层。".
%%%
% enterprise_internal_idempotency_repo 是 internal API 幂等记录仓储层（迁移
% 00000136 建、00000144 V2.1 扩展：response_body text 快照 + completion 一致性
% CHECK；plan §11：同 key 同 body 精确重放完整响应，同 key 异 body 409
% idempotency_conflict，过期行同事务原子重置）。
%
% 表结构：enterprise_internal_idempotency(
%   PK (organization_id, application_id, idempotency_key),
%   request_digest 64hex, resource_type, resource_id 可空, response_code 可空,
%   response_body text 可空（字节保序快照，与 response_code 同空/同非空
%   ——ck_eii_completion；jsonb 会重排 JSON，破坏字节精确重放，故用 text）,
%   expires_at NOT NULL, created_at)。
%
% record_tx 的并发/过期语义（§11 Concurrent/TTL，两步同事务）：
%   1) INSERT ... ON CONFLICT DO NOTHING：键未被占用则首插（ xmax 语义不再
%      需要——DO NOTHING 未命中时零行返回）；与未提交的同键事务在唯一索引
%      上天然排队（后来者阻塞到首事务提交/回滚为止）；
%   2) 未首插则 SELECT ... FOR UPDATE 行锁读取（READ COMMITTED 下拿到的是
%      阻塞结束后已提交的最新行版本——「其余等待首事务完成后 replay」）：
%      - 行已过期（expires_at < CURRENT_TIMESTAMP）→ 原子重置 UPDATE
%        （digest/result/expiry/created_at 全量重置，response_* 清空）
%        → {ok, inserted, NewRow}（作为新请求执行）；
%      - digest 一致 → {ok, existing, Row}（是否已完成由 response_code 判定，
%        完成行携 response_body 快照精确重放）；
%      - digest 不一致 → {error, digest_conflict}（上层 409）。
%%%

-export([
    serialize_tx/4,
    tablename/0,
    record_tx/8,
    find_tx/5,
    claim_tx/8,
    delete_expired/0
]).

-define(COLUMNS, <<
    "organization_id, application_id, source_kind, source_id, idempotency_key, "
    "request_digest, resource_type, resource_id, response_code, response_body, "
    "expires_at, created_at"
>>).

%% ===================================================================
%% API functions
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_internal_idempotency">>).

%% @doc 事务内登记幂等键（全部 internal mutation 的前置步骤；两步语义见
%% moduledoc）。ExpiresAt 是二进制 RFC3339；RequestDigest 由上层按 §11 公式
%% 生成（64 hex，长度约束由 ck_eii_request_digest 强制）。
%% BE12（ADR-08）：作用域四元组 (org, source_kind, source_id, key)。
%% application 域的 SourceId 与 application_id 恒等（回填恒等，App 行为不变）；
%% integration_system 域 application_id 为 NULL，由 ck_eii_source_pair 双向钉。
-spec record_tx(
    any(),
    integer(),
    application | integration_system,
    integer(),
    binary(),
    binary(),
    binary(),
    binary()
) ->
    {ok, inserted | existing, map()} | {error, digest_conflict | term()}.
record_tx(
    Conn, OrgId, SourceKind, SourceId, IdempotencyKey, ResourceType, RequestDigest, ExpiresAt
) when
    is_integer(OrgId),
    SourceKind =:= application orelse SourceKind =:= integration_system,
    is_integer(SourceId),
    is_binary(IdempotencyKey),
    is_binary(ResourceType),
    is_binary(RequestDigest),
    is_binary(ExpiresAt)
->
    %% application 行的 application_id 列与 source_id 恒等（ck_eii_source_pair）；
    %% integration_system 行恒为 NULL（同钉）。
    ApplicationId =
        case SourceKind of
            application -> SourceId;
            integration_system -> null
        end,
    Tb = tablename(),
    Now = elib_dt:now(),
    InsertSql =
        <<"INSERT INTO ", Tb/binary,
            " (organization_id, application_id, source_kind, source_id, idempotency_key,",
            " request_digest, resource_type, expires_at, created_at)",
            " VALUES ($1, $2, $3, $4, $5, $6, $7, $8::timestamptz, $9)",
            " ON CONFLICT (organization_id, source_kind, source_id, idempotency_key)",
            " DO NOTHING RETURNING ", ?COLUMNS/binary>>,
    case
        elib_pg:query(Conn, InsertSql, [
            OrgId,
            ApplicationId,
            atom_to_binary(SourceKind, utf8),
            SourceId,
            IdempotencyKey,
            RequestDigest,
            ResourceType,
            ExpiresAt,
            Now
        ])
    of
        {ok, [Row | _]} ->
            {ok, inserted, Row};
        {ok, []} ->
            existing_or_reset_tx(
                Conn,
                OrgId,
                SourceKind,
                SourceId,
                IdempotencyKey,
                ResourceType,
                RequestDigest,
                ExpiresAt
            );
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 事务内按主键取幂等行（含同行 expired 布尔，避免 Erlang 侧解析时间）。
%% BE12：WHERE 换新 PK 四列（App 域 source_id==application_id，行为不变）。
-spec find_tx(any(), integer(), application | integration_system, integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_tx(Conn, OrgId, SourceKind, SourceId, IdempotencyKey) when
    is_binary(IdempotencyKey), is_integer(SourceId)
->
    Sql =
        <<"SELECT ", ?COLUMNS/binary,
            ", (expires_at < CURRENT_TIMESTAMP) AS expired, "
            "floor(extract(epoch FROM expires_at)*1000)::bigint AS expires_at_ms FROM ",
            (tablename())/binary, " WHERE organization_id = $1 AND source_kind = $2",
            " AND source_id = $3 AND idempotency_key = $4 LIMIT 1">>,
    case
        elib_pg:query(Conn, Sql, [OrgId, atom_to_binary(SourceKind, utf8), SourceId, IdempotencyKey])
    of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内回填执行结果快照（业务执行成功后：资源 ID、响应码与完整
%% JSON 响应体）。仅允许回填一次：response_code IS NULL 才更新；已回填行
%% 返回 {error, already_claimed}（并发竞争的第二个执行者拿到它即放弃重复
%% 执行）。ResponseBody 为 JSON binary（**text 原样字节**——jsonb 会重排
%% 键序/空白破坏 §11 字节精确重放，见迁移 00000144 文件头）；nil → NULL。
-spec claim_tx(
    any(),
    integer(),
    application | integration_system,
    integer(),
    binary(),
    integer() | null,
    integer(),
    binary() | null
) -> ok | {error, not_found | already_claimed | term()}.
claim_tx(Conn, OrgId, SourceKind, SourceId, IdempotencyKey, ResourceId, ResponseCode, ResponseBody) ->
    Sql =
        <<"UPDATE ", (tablename())/binary, " SET resource_id = $5, response_code = $6,",
            " response_body = $7", " WHERE organization_id = $1 AND source_kind = $2",
            " AND source_id = $3 AND idempotency_key = $4 AND response_code IS NULL">>,
    case
        elib_pg:execute(Conn, Sql, [
            OrgId,
            atom_to_binary(SourceKind, utf8),
            SourceId,
            IdempotencyKey,
            ResourceId,
            ResponseCode,
            ResponseBody
        ])
    of
        {ok, 1} ->
            ok;
        {ok, 0} ->
            case find_tx(Conn, OrgId, SourceKind, SourceId, IdempotencyKey) of
                {ok, _} -> {error, already_claimed};
                {error, not_found} -> {error, not_found};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 清理过期幂等行（i_eii_expires 索引路径；运维/定时任务调用——
%% 正确性不依赖它：过期行由 record_tx 同事务原子重置）。
-spec delete_expired() -> {ok, non_neg_integer()} | {error, term()}.
delete_expired() ->
    Sql =
        <<"DELETE FROM ", (tablename())/binary, " WHERE expires_at < CURRENT_TIMESTAMP">>,
    case elib_pg:execute(Sql, []) of
        {ok, Count} when is_integer(Count) -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

%% ===================================================================
%% Internal
%% ===================================================================

%% 首插未命中（键被占用或并发在途）：行锁读取后在锁内做过期重置/比对。
%% READ COMMITTED 下 FOR UPDATE 会阻塞到持锁事务提交，并返回其提交后的
%% 最新行版本——同 key 并发请求因此天然「等待首事务完成后重放」。
-spec existing_or_reset_tx(
    any(),
    integer(),
    application | integration_system,
    integer(),
    binary(),
    binary(),
    binary(),
    binary()
) -> {ok, inserted | existing, map()} | {error, digest_conflict | term()}.
existing_or_reset_tx(
    Conn, OrgId, SourceKind, SourceId, IdempotencyKey, ResourceType, RequestDigest, ExpiresAt
) ->
    SelectSql =
        <<"SELECT ", ?COLUMNS/binary, ", (expires_at < CURRENT_TIMESTAMP) AS expired FROM ",
            (tablename())/binary, " WHERE organization_id = $1 AND source_kind = $2",
            " AND source_id = $3 AND idempotency_key = $4 FOR UPDATE">>,
    case
        elib_pg:query(Conn, SelectSql, [
            OrgId, atom_to_binary(SourceKind, utf8), SourceId, IdempotencyKey
        ])
    of
        {ok, [Row]} ->
            case maps:get(<<"expired">>, Row) of
                true ->
                    reset_expired_tx(
                        Conn,
                        OrgId,
                        SourceKind,
                        SourceId,
                        IdempotencyKey,
                        ResourceType,
                        RequestDigest,
                        ExpiresAt
                    );
                false ->
                    case maps:get(<<"request_digest">>, Row) =:= RequestDigest of
                        true -> {ok, existing, maps:remove(<<"expired">>, Row)};
                        false -> {error, digest_conflict}
                    end
            end;
        {ok, []} ->
            %% 锁等待窗口内行消失（仅运维 DELETE 与首插事务回滚竞争可达；
            %% 正常链路不可达）。显式错误由上层重试，不静默当作新请求。
            {error, row_vanished};
        {error, Reason} ->
            {error, Reason}
    end.

%% 过期行原子重置（§11 TTL：同事务内重置 digest/result/expiry，作为新请求
%% 执行）。调用方已持该行的 FOR UPDATE 锁；WHERE 仍按 PK 精确命中。
-spec reset_expired_tx(
    any(),
    integer(),
    application | integration_system,
    integer(),
    binary(),
    binary(),
    binary(),
    binary()
) -> {ok, inserted, map()} | {error, term()}.
reset_expired_tx(
    Conn, OrgId, SourceKind, SourceId, IdempotencyKey, ResourceType, RequestDigest, ExpiresAt
) ->
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET request_digest = $5, resource_type = $6, resource_id = NULL,",
            " response_code = NULL, response_body = NULL, expires_at = $7::timestamptz,",
            " created_at = CURRENT_TIMESTAMP", " WHERE organization_id = $1 AND source_kind = $2",
            " AND source_id = $3 AND idempotency_key = $4 RETURNING ", ?COLUMNS/binary>>,
    case
        elib_pg:query(Conn, Sql, [
            OrgId,
            atom_to_binary(SourceKind, utf8),
            SourceId,
            IdempotencyKey,
            RequestDigest,
            ResourceType,
            ExpiresAt
        ])
    of
        {ok, [Row | _]} ->
            {ok, inserted, Row};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            {error, Reason}
    end.

%% Transaction-scoped request arbitration precedes FK, App, Org and resource locks.
%% App/key deliberately precedes organization resolution for directory bootstrap.
%% BE03 (PREP-03 latent finding): the lock key carries the source dimension —
%% application and integration_system ids come from two independent TSID
%% namespaces, so a bare numeric id could alias across domains. The lock key
%% string is ephemeral arbitration state (never persisted), so changing its
%% shape is behaviour-neutral for the App path.
serialize_tx(Conn, SourceKind, SourceId, Key) when
    is_atom(SourceKind), is_integer(SourceId), SourceId > 0, is_binary(Key)
->
    LockKey = <<
        "imboy:internal:",
        (atom_to_binary(SourceKind, utf8))/binary,
        ":",
        (integer_to_binary(SourceId))/binary,
        ":",
        Key/binary
    >>,
    case
        elib_pg:query(
            Conn,
            <<"SELECT pg_advisory_xact_lock(hashtextextended($1, 4096))">>,
            [LockKey]
        )
    of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.
