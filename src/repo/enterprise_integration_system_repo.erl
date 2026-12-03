-module(enterprise_integration_system_repo).

-moduledoc "第三方系统接入配置（integration system）仓储层（BE01, ADR-01/02）。".

%% 平台级实体：org 归属在绑定层（BE02/00000299），本表无 organization_id 列。
%% 这是与 enterprise_application（00000174 归属列）的本质差异，也是
%% 「一系统绑多企业、多系统绑同一企业」的结构前提（PRD §3.2）。

-export([
    tablename/0,
    next_id/0,
    create_tx/4,
    find_by_id_tx/2,
    find_tx/2,
    lock_tx/2,
    list_page_tx/4,
    update_status_cas_tx/4,
    update_display_name_cas_tx/4,
    bump_configuration_version_tx/2
]).

-include_lib("epgsql/include/epgsql.hrl").

-define(COLUMNS, <<
    "id, name, display_name, status, configuration_version, "
    "created_by_adm_user_id, created_at, updated_at"
>>).

%% ===================================================================
%% API functions
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_integration_system">>).

-spec next_id() -> pos_integer().
next_id() ->
    elib_tsid:generate(enterprise_integration_system).

%% @doc 事务内创建系统（status 默认 draft；首把密钥由 ops 层同事务签发）。
%% name 全局唯一（uq_eis_name）；冲突归一 {error, name_conflict}。
-spec create_tx(any(), binary(), binary(), integer() | null) ->
    {ok, map()} | {error, name_conflict | term()}.
create_tx(Conn, Name, DisplayName, ActorAdmUserId) when
    is_binary(Name), Name =/= <<>>, is_binary(DisplayName), DisplayName =/= <<>>
->
    Tb = tablename(),
    Id = next_id(),
    ActorParam =
        case ActorAdmUserId of
            undefined -> null;
            null -> null;
            N when is_integer(N) -> N
        end,
    Sql =
        <<"INSERT INTO ", Tb/binary,
            " (id, name, display_name, status, created_by_adm_user_id)"
            " VALUES ($1, $2, $3, 'draft', $4) RETURNING ", ?COLUMNS/binary>>,
    case elib_pg:query(Conn, Sql, [Id, Name, DisplayName, ActorParam]) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, insert_empty_result};
        {error, #error{code = <<"23505">>}} ->
            {error, name_conflict};
        {error, Reason} ->
            {error, Reason}
    end;
create_tx(_Conn, _Name, _DisplayName, _ActorAdmUserId) ->
    {error, invalid_request}.

%% @doc 事务内按 id 定位系统行（任意状态）。
-spec find_by_id_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
find_by_id_tx(Conn, Id) when is_integer(Id) ->
    Sql = <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary, " WHERE id = $1 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc find_by_id_tx 的别名（镜像 App 域 repo 双名惯例，供调用方语义自选）。
-spec find_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
find_tx(Conn, Id) ->
    find_by_id_tx(Conn, Id).

%% @doc 事务内锁定系统行（FOR UPDATE；密钥签发/轮换/撤销与状态 CAS 前置锁，
%% 锁序恒为 system → access_key，避免轮换并发逆序死锁——镜像 cred_repo 锁序惯例）。
-spec lock_tx(any(), integer()) -> {ok, map()} | {error, not_found | term()}.
lock_tx(Conn, Id) when is_integer(Id) ->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary, " WHERE id = $1 FOR UPDATE">>,
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内分页浏览（治理面列表；Opts 键均可缺省：status/q）。
%% 返回 {ok, #{items => Rows, total => Total}}；越界分页夹紧（读面 fail-soft，
%% 与 enterprise_audit_event_repo 同口径）。
-spec list_page_tx(any(), pos_integer(), pos_integer(), map()) ->
    {ok, #{items := [map()], total := non_neg_integer()}} | {error, term()}.
list_page_tx(Conn, Page, Size, Opts) when
    is_integer(Page), Page > 0, is_integer(Size), Size > 0, is_map(Opts)
->
    Page1 = min(Page, 1000),
    Size1 = min(Size, 100),
    Offset = (Page1 - 1) * Size1,
    {Conds, Params0} = filters(Opts),
    Where =
        case Conds of
            [] -> <<>>;
            _ -> [" WHERE ", lists:join(<<" AND ">>, Conds)]
        end,
    Tb = tablename(),
    CountSql = iolist_to_binary([<<"SELECT count(*) AS total FROM ">>, Tb, Where]),
    SelectSql = iolist_to_binary([
        <<"SELECT ">>,
        ?COLUMNS,
        <<" FROM ">>,
        Tb,
        Where,
        <<" ORDER BY created_at DESC, id DESC LIMIT $">>,
        integer_to_binary(length(Params0) + 1),
        <<" OFFSET $">>,
        integer_to_binary(length(Params0) + 2)
    ]),
    Params1 = Params0 ++ [Size1, Offset],
    case elib_pg:query(Conn, CountSql, Params0) of
        {ok, [#{<<"total">> := Total}]} ->
            case elib_pg:query(Conn, SelectSql, Params1) of
                {ok, Rows} when is_list(Rows) ->
                    {ok, #{items => Rows, total => Total}};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end;
list_page_tx(_Conn, _Page, _Size, _Opts) ->
    {error, invalid_request}.

%% @doc 事务内状态迁移（CAS：expected_version 必须命中 configuration_version，
%% 成功后版本自增）。非法状态值由 DB CHECK 归一 23514 → invalid_status。
-spec update_status_cas_tx(any(), integer(), pos_integer(), binary()) ->
    ok | {error, invalid_status | not_found | version_conflict | term()}.
update_status_cas_tx(Conn, Id, ExpectedVersion, Status) when
    is_integer(Id), is_integer(ExpectedVersion), is_binary(Status)
->
    Now = elib_dt:now(),
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET status = $1, configuration_version = configuration_version + 1,"
            " updated_at = $2 WHERE id = $3 AND configuration_version = $4">>,
    case elib_pg:execute(Conn, Sql, [Status, Now, Id, ExpectedVersion]) of
        {ok, 1} ->
            ok;
        {ok, 0} ->
            cas_miss(Conn, Id);
        {error, #error{code = <<"23514">>}} ->
            {error, invalid_status};
        {error, Reason} ->
            {error, Reason}
    end;
update_status_cas_tx(_Conn, _Id, _ExpectedVersion, _Status) ->
    {error, invalid_request}.

%% BE08 GI-15：display_name 受控配置修改（CAS 乐观锁，configuration_version
%% 列已备零迁移——be01-be02-surgery.md DDL 纪律；镜像 GI-04 版本纪律：
%% expected_version 落空/不符 → version_conflict，调用方映射 409）。
%% 返回新 configuration_version 供响应体。
-spec update_display_name_cas_tx(any(), integer(), pos_integer(), binary()) ->
    {ok, pos_integer()} | {error, not_found | version_conflict | invalid_request | term()}.
update_display_name_cas_tx(Conn, Id, ExpectedVersion, DisplayName) when
    is_integer(Id), is_integer(ExpectedVersion), is_binary(DisplayName)
->
    case byte_size(DisplayName) >= 1 andalso byte_size(DisplayName) =< 256 of
        false ->
            {error, invalid_request};
        true ->
            Now = elib_dt:now(),
            Sql =
                <<"UPDATE ", (tablename())/binary,
                    " SET display_name = $1, configuration_version = configuration_version + 1,"
                    " updated_at = $2 WHERE id = $3 AND configuration_version = $4"
                    " RETURNING configuration_version">>,
            case elib_pg:query(Conn, Sql, [DisplayName, Now, Id, ExpectedVersion]) of
                {ok, [#{<<"configuration_version">> := NewV}]} ->
                    {ok, NewV};
                {ok, []} ->
                    cas_miss(Conn, Id);
                {error, Reason} ->
                    {error, Reason}
            end
    end;
update_display_name_cas_tx(_Conn, _Id, _ExpectedVersion, _DisplayName) ->
    {error, invalid_request}.

%% BE10 GI-33：aud 变更后 bump configuration_version（无 CAS——aud 操作
%% 幂等且经 adm 会话；版本仅作轮次标记）
-spec bump_configuration_version_tx(any(), integer()) ->
    {ok, pos_integer()} | {error, not_found | term()}.
bump_configuration_version_tx(Conn, Id) when is_integer(Id) ->
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET configuration_version = configuration_version + 1, updated_at=$2"
            " WHERE id = $1 RETURNING configuration_version">>,
    Now = elib_dt:now(),
    case elib_pg:query(Conn, Sql, [Now, Id]) of
        {ok, [#{<<"configuration_version">> := NewV}]} -> {ok, NewV};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end;
bump_configuration_version_tx(_Conn, _Id) ->
    {error, badarg}.

%% ===================================================================
%% Internal functions
%% ===================================================================

-spec filters(map()) -> {[iolist()], [term()]}.
filters(Opts) ->
    {StatusCond, Params1} =
        case maps:get(status, Opts, undefined) of
            S when is_binary(S), S =/= <<>> ->
                {["status = $1"], [S]};
            _ ->
                {[], []}
        end,
    {QCond, QParam} =
        case maps:get(q, Opts, undefined) of
            Q when is_binary(Q), Q =/= <<>> ->
                N = length(Params1) + 1,
                NP = integer_to_binary(N),
                {
                    [
                        [
                            "(name ILIKE $", NP, " OR display_name ILIKE $", NP, ")"
                        ]
                    ],
                    <<"%", Q/binary, "%">>
                };
            _ ->
                {[], undefined}
        end,
    Conds = [C || C <- [StatusCond, QCond], C =/= []],
    %% 占位符序：status 先于 q（组装顺序即参数序）
    Params =
        case QParam of
            undefined -> Params1;
            _ -> Params1 ++ [QParam]
        end,
    {Conds, Params}.

-spec cas_miss(any(), integer()) -> ok | {error, not_found | version_conflict}.
cas_miss(Conn, Id) ->
    case find_by_id_tx(Conn, Id) of
        {ok, _} -> {error, version_conflict};
        {error, not_found} -> {error, not_found};
        {error, _} -> {error, version_conflict}
    end.
