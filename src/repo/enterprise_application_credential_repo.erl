-module(enterprise_application_credential_repo).

-moduledoc "企业 Application 凭证历史表只读仓储（R10 起停止签发/轮换/认证；仅保留历史归属与测试/审计读取）。".

-export([
    tablename/0,
    next_id/0,
    authority_for_share_tx/4,
    find_tx/3,
    find_by_id_tx/2,
    lock_tx/3,
    expired_tx/2
]).

-define(COLUMNS, <<
    "id, organization_id, application_id, credential_prefix, "
    "status, expires_at, last_used_at, created_at, revoked_at, signing_secret_enc"
>>).

%% ===================================================================
%% API functions
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_application_credential">>).

-spec next_id() -> pos_integer().
next_id() ->
    elib_tsid:generate(enterprise_application_credential).

%% 已认证上下文的事务内事实；锁序为组织、应用、凭证，锁持有到提交。
authority_for_share_tx(Conn, null, AppId, CredId) ->
    Sql = <<
        "SELECT a.status AS application_status, c.status AS credential_status "
        "FROM enterprise_application a JOIN enterprise_application_credential c "
        "ON c.application_id=a.id WHERE a.organization_id IS NULL "
        "AND c.organization_id IS NULL AND a.id=$1 AND c.id=$2 FOR SHARE OF a,c"
    >>,
    case elib_pg:query(Conn, Sql, [AppId, CredId]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end;
authority_for_share_tx(Conn, OrgId, AppId, CredId) ->
    Sql = <<
        "SELECT o.status AS organization_status, a.status AS application_status,"
        " c.status AS credential_status FROM organization o"
        " JOIN enterprise_application a ON a.organization_id=o.id"
        " JOIN enterprise_application_credential c ON c.organization_id=o.id AND c.application_id=a.id"
        " WHERE o.id=$1 AND a.id=$2 AND c.id=$3 FOR SHARE OF o, a, c"
    >>,
    case elib_pg:query(Conn, Sql, [OrgId, AppId, CredId]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% 必须在取得权限行锁后调用，避免等锁前的投影/事务开始时间判断过期。
expired_tx(Conn, CredId) ->
    case
        elib_pg:query(
            Conn,
            <<
                "SELECT COALESCE(expires_at<=clock_timestamp(),"
                " false) AS expired FROM enterprise_application_credential WHERE id=$1"
            >>,
            [CredId]
        )
    of
        {ok, [#{<<"expired">> := Expired}]} -> {ok, Expired};
        _ -> {error, expiry_read_failed}
    end.

%% ===================================================================
%% Internal Functions
%% ===================================================================

%% Resolve AppId and actual credential attribution; callers must authorize and
%% lock the application before using this row for credential mutations.
-spec find_by_id_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
find_by_id_tx(Conn, Id) when is_integer(Id) ->
    Sql = <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary, " WHERE id = $1 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% 调用方先锁 Application，再锁 credential，避免轮换并发及逆序死锁。
-spec lock_tx(any(), integer() | null, integer()) -> {ok, map()} | {error, term()}.
lock_tx(Conn, OrgId, Id) when
    (is_integer(OrgId) orelse OrgId =:= null), is_integer(Id)
->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id IS NOT DISTINCT FROM $1 AND id = $2 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [OrgId, Id]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end;
lock_tx(_Conn, OrgId, _Arg3) when not is_integer(OrgId), OrgId =/= null ->
    {error, {invalid_organization_id, OrgId}}.

-spec find_tx(any(), integer() | null, integer()) -> {ok, map()} | {error, not_found | term()}.
find_tx(Conn, OrgId, Id) when
    (is_integer(OrgId) orelse OrgId =:= null), is_integer(Id)
->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id IS NOT DISTINCT FROM $1 AND id = $2 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [OrgId, Id]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end;
find_tx(_Conn, OrgId, _Arg3) when not is_integer(OrgId), OrgId =/= null ->
    {error, {invalid_organization_id, OrgId}}.
