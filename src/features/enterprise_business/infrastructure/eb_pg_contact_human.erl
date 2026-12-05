-module(eb_pg_contact_human).

-moduledoc "BE13 Contact→Human 关联账本（ADR-06 / PREP-08 §C.1 模块边界）：\n"
"enterprise_contact_human_binding 的 SQL 面。insert-only：本模块无 UPDATE/\n"
"DELETE 语句（历史连续性证明点，PREP-08 §E）；唯一裁决点在 DB（三元组唯一 +\n"
"两个 active 部分唯一索引），应用层零先查后插。".

-export([bind_tx/4, find_active_tx/4, count_retired_slot_tx/3]).

-include_lib("epgsql/include/epgsql.hrl").
-include("log.hrl").

tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_contact_human_binding">>).

%% @doc 步骤 5（PREP-08 §C.1）：INSERT 关联行，唯一约束裁决并发。
%% 返回 {ok, inserted, Binding} | {ok, already_linked, Binding}
%%（23505 → 同事务回读既有行，active 才幂等；retired 行由触发器 23514 拒绝
%% —— 翻译为 retired 冲突）| {error, Reason}。
-spec bind_tx(any(), integer(), integer(), integer()) ->
    {ok, inserted | already_linked, map()}
    | {error, slot_retired | term()}.
bind_tx(Conn, OrgId, ContactId, UserId) when
    is_integer(OrgId), is_integer(ContactId), is_integer(UserId)
->
    Id = elib_tsid:generate(enterprise_contact_human_binding),
    Sql =
        <<
            "INSERT INTO ",
            (tablename())/binary,
            " (id, organization_id, contact_id, user_id) VALUES ($1,$2,$3,$4)"
        >>,
    %% 唯一裁决点的并发翻译需要失败后继续同 tx 回读（PREP-08 §C.2/C.3）——
    %% PG 违约后 tx 进入 aborted 态（25P02 连坐后续语句），故 INSERT 在
    %% SAVEPOINT 内执行、违约即 ROLLBACK TO（调用方事务不中止、其余语句存活）。
    ok = sp(Conn, <<"SAVEPOINT echb_bind">>),
    case elib_pg:execute_count(Conn, Sql, [Id, OrgId, ContactId, UserId]) of
        {ok, 1} ->
            ok = sp(Conn, <<"RELEASE SAVEPOINT echb_bind">>),
            {ok, inserted, binding_map(Id, OrgId, ContactId, UserId)};
        {ok, 0} ->
            %% 三元组唯一索引命中：同 (org, contact, user) 幂等重放。
            ok = sp(Conn, <<"ROLLBACK TO SAVEPOINT echb_bind">>),
            case find_active_tx(Conn, OrgId, ContactId, UserId) of
                {ok, Binding} -> {ok, already_linked, Binding};
                {error, Reason} -> {error, Reason}
            end;
        {error, #error{code = <<"23514">>, message = Msg}} ->
            ok = sp(Conn, <<"ROLLBACK TO SAVEPOINT echb_bind">>),
            case binary:match(Msg, <<"retired contact binding">>) =/= nomatch of
                true -> {error, slot_retired};
                false -> {error, {check_violation, Msg}}
            end;
        {error, #error{code = <<"23505">>}} ->
            %% 并发双升级竞态（C.3）：另一事务刚插入同 (org, contact) 或同
            %% (org, user) 的 active 行——按其键形状翻译。
            ok = sp(Conn, <<"ROLLBACK TO SAVEPOINT echb_bind">>),
            case find_active_tx(Conn, OrgId, ContactId, UserId) of
                {ok, Mine} ->
                    {ok, already_linked, Mine};
                {error, _} ->
                    case active_conflict_tx(Conn, OrgId, ContactId, UserId) of
                        {ok, <<"contact">>} -> {error, contact_already_bound};
                        {ok, <<"human">>} -> {error, human_contact_slot_conflict};
                        _ -> {error, conflict_unresolved}
                    end
            end;
        {error, Reason} ->
            ok = sp(Conn, <<"ROLLBACK TO SAVEPOINT echb_bind">>),
            ?ERROR_LOG("echb bind error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc 既有 active 行读取（幂等回放回读；tx 内调用）。
-spec find_active_tx(any(), integer(), integer(), integer()) ->
    {ok, map()} | {error, not_found}.
find_active_tx(Conn, OrgId, ContactId, UserId) ->
    Sql =
        <<
            "SELECT id, organization_id, contact_id, user_id, binding_retired,"
            " extract(epoch from created_at)::bigint AS created_at FROM ",
            (tablename())/binary,
            " WHERE organization_id = $1 AND contact_id = $2 AND user_id = $3"
            " LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, ContactId, UserId]) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            ?ERROR_LOG("echb find error ~p~n", [Reason]),
            {error, Reason}
    end.

%% @doc retired 槽位探测（N6 断言面/诊断读）。
-spec count_retired_slot_tx(any(), integer(), integer()) ->
    {ok, integer()} | {error, term()}.
count_retired_slot_tx(Conn, OrgId, ContactId) ->
    Sql =
        <<
            "SELECT count(*) AS n FROM ",
            (tablename())/binary,
            " WHERE organization_id = $1 AND contact_id = $2 AND binding_retired"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, ContactId]) of
        {ok, [#{<<"n">> := N} | _]} when is_integer(N) -> {ok, N};
        {ok, _} -> {ok, 0};
        {error, Reason} -> {error, Reason}
    end.

%% 并发冲突键形状判别：contact 侧 active 行（他 Human）→ contact_already_bound；
%% user 侧 active 行（他 contact）→ human_contact_slot_conflict。
active_conflict_tx(Conn, OrgId, ContactId, UserId) ->
    Sql =
        <<
            "SELECT (CASE WHEN contact_id = $2 THEN 'contact'"
            "            WHEN user_id = $3 THEN 'human' END) AS side"
            " FROM ",
            (tablename())/binary,
            " WHERE organization_id = $1 AND NOT binding_retired"
            "   AND (contact_id = $2 OR user_id = $3) LIMIT 1"
        >>,
    case elib_pg:query(Conn, Sql, [OrgId, ContactId, UserId]) of
        {ok, [#{<<"side">> := Side} | _]} when is_binary(Side) -> {ok, Side};
        _ -> {error, not_found}
    end.

sp(Conn, Sql) ->
    case elib_pg:execute(Conn, Sql, []) of
        {ok, _} -> ok;
        {ok, _, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

binding_map(Id, OrgId, ContactId, UserId) ->
    #{
        <<"id">> => Id,
        <<"organization_id">> => OrgId,
        <<"contact_id">> => ContactId,
        <<"user_id">> => UserId,
        <<"binding_retired">> => false
    }.
