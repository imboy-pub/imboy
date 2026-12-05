-module(enterprise_source_identity_link_repo).

-moduledoc "跨来源可信关联最小记录仓储（FP-05-2；migration 00000308）。".
%%%
% 一行 = 一对 (org, system_A ext, system_B ext) 的治理/审计事实：
%   * 每对一次性（uq_esil_pair 覆盖 confirmed+revoked——撤销后同对不可
%     原样重建，FP-05-3 单向）；重复提交同对=幂等返回已有关联（逻辑层判）。
%   * 该表是治理/审计记录，resolve/bind 路径**永不读取**——映射保持来源内
%     独立不合并（ADR-04 / NEG-11）。
%   * 确认/撤销仅 adm 会话面（ADR-03/ADR-000-15；internal HMAC 不触）。
%%%

-export([
    tablename/0,
    next_id/0,
    insert_confirmed_tx/9,
    find_pair_tx/6,
    revoke_tx/3,
    list_by_org_tx/2,
    find_by_id_tx/2
]).

-include_lib("epgsql/include/epgsql.hrl").

-define(COLUMNS, <<
    "id, organization_id, left_integration_system_id, left_external_user_id,"
    " left_external_identity_id, right_integration_system_id, right_external_user_id,"
    " right_external_identity_id, status, confirmed_by_adm_user_id,"
    " revoked_by_adm_user_id, created_at, updated_at"
>>).

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_source_identity_link">>).

-spec next_id() -> pos_integer().
next_id() ->
    elib_tsid:generate(enterprise_source_identity_link).

%% @doc 确认落库（调用方先做对规范化+双侧映射行存在性甄别）。
%% 23505（uq_esil_pair）→ {error, pair_exists}（逻辑层区分幂等/单向拒绝）。
-spec insert_confirmed_tx(
    any(),
    integer(),
    integer(),
    binary(),
    integer(),
    integer(),
    binary(),
    integer(),
    integer() | null
) ->
    {ok, map()} | {error, pair_exists | term()}.
insert_confirmed_tx(
    Conn,
    OrgId,
    LeftSystemId,
    LeftExt,
    LeftEeiId,
    RightSystemId,
    RightExt,
    RightEeiId,
    AdmUserId
) ->
    Tb = tablename(),
    Id = next_id(),
    AdmParam =
        case AdmUserId of
            undefined -> null;
            null -> null;
            N when is_integer(N) -> N
        end,
    Sql =
        <<"INSERT INTO ", Tb/binary,
            " (id, organization_id, left_integration_system_id, left_external_user_id,"
            " left_external_identity_id, right_integration_system_id, right_external_user_id,"
            " right_external_identity_id, status, confirmed_by_adm_user_id)"
            " VALUES ($1,$2,$3,$4,$5,$6,$7,$8,'confirmed',$9)"
            " RETURNING ", ?COLUMNS/binary>>,
    case
        elib_pg:query(Conn, Sql, [
            Id,
            OrgId,
            LeftSystemId,
            LeftExt,
            LeftEeiId,
            RightSystemId,
            RightExt,
            RightEeiId,
            AdmParam
        ])
    of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, insert_empty_result};
        {error, #error{code = <<"23505">>}} ->
            {error, pair_exists};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 按规范化对取现 row（任意状态；幂等/单向判定在逻辑层）。
-spec find_pair_tx(any(), integer(), integer(), binary(), integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_pair_tx(Conn, OrgId, LeftSystemId, LeftExt, RightSystemId, RightExt) ->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id=$1 AND left_integration_system_id=$2"
            " AND left_external_user_id=$3 AND right_integration_system_id=$4"
            " AND right_external_user_id=$5 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [OrgId, LeftSystemId, LeftExt, RightSystemId, RightExt]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 撤销（软状态单向：confirmed→revoked；已 revoked 幂等返回 not_confirmed）。
-spec revoke_tx(any(), integer(), integer() | null) ->
    {ok, map()} | {error, not_found | not_confirmed | term()}.
revoke_tx(Conn, LinkId, AdmUserId) ->
    Now = elib_dt:now(),
    AdmParam =
        case AdmUserId of
            undefined -> null;
            null -> null;
            N when is_integer(N) -> N
        end,
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET status='revoked', revoked_by_adm_user_id=$1, updated_at=$2"
            " WHERE id=$3 AND status='confirmed' RETURNING ", ?COLUMNS/binary>>,
    case elib_pg:query(Conn, Sql, [AdmParam, Now, LinkId]) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            case find_by_id_tx(Conn, LinkId) of
                {ok, _} -> {error, not_confirmed};
                {error, not_found} -> {error, not_found};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc org 全量清单（治理面查询；上限 500 防误拉全量）。
-spec list_by_org_tx(any(), integer()) -> {ok, [map()]} | {error, term()}.
list_by_org_tx(Conn, OrgId) when is_integer(OrgId) ->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id=$1 ORDER BY created_at DESC LIMIT 500">>,
    elib_pg:query(Conn, Sql, [OrgId]);
list_by_org_tx(_Conn, _OrgId) ->
    {error, badarg}.

-spec find_by_id_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
find_by_id_tx(Conn, LinkId) when is_integer(LinkId) ->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary, " WHERE id=$1 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [LinkId]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end;
find_by_id_tx(_Conn, _LinkId) ->
    {error, not_found}.
