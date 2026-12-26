-module(group_list_query_ds).
%% Read-only data access for personal group lists. The group_ds public facade
%% retains caller contracts for offset and cursor pagination.
-export([page_by_owner/3, page_by_owner/4, page_by_owner_keyset/4]).
-export([page_joined/3, page_joined/4, page_joined_keyset/4]).
-export([page_managed/3, page_managed/4, page_managed_keyset/4]).

%% @doc 分页查询我拥有的群（attr=owner）
%% W07.a（C2 个人群）：可带服务端 q（授权交集内 title ILIKE）；
%% 稳定排序 created_at DESC, id DESC（tie-break，防同刻创建翻页漏重）。
-spec page_by_owner(integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, any()}.
page_by_owner(OwnerUid, Page, Size) ->
    page_by_owner(OwnerUid, Page, Size, <<>>).

page_by_owner(OwnerUid, Page, Size, Q) ->
    Tb = group_repo:tablename(),
    Where = title_q_where(#{status => 1, owner_uid => OwnerUid}, Q),
    elib_pg:page_with_total(
        Tb, <<"*">>, Where, <<"created_at DESC, id DESC">>, Page, Size
    ).

%% @doc 分页查询我加入的群（attr=join，排除自己是群主的）
-spec page_joined(integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, any()}.
page_joined(Uid, Page, Size) ->
    page_joined(Uid, Page, Size, <<>>).

page_joined(Uid, Page, Size, Q) ->
    GTb = group_repo:tablename(),
    Tb = joined_groups_from_sql(GTb),
    Where0 = #{
        <<"g.status">> => 1,
        <<"m.status">> => 1,
        <<"m.user_id">> => Uid,
        <<"g.owner_uid">> => {op, <<"!=">>, Uid}
    },
    Where = title_q_where(Where0, Q, <<"g.title">>),
    %% W07.a（C2）：稳定 created_at,id tie-break（原 g.id desc 对同刻创建
    %% 的群翻页会漏/重）。
    elib_pg:page_with_total(Tb, <<"g.*">>, Where, <<"g.created_at DESC, g.id DESC">>, Page, Size).

%% @doc 分页查询我管理的群（attr=manager，群主/副群主/管理员）
-spec page_managed(integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, any()}.
page_managed(Uid, Page, Size) ->
    page_managed(Uid, Page, Size, <<>>).

page_managed(Uid, Page, Size, Q) ->
    GTb = group_repo:tablename(),
    Tb = joined_groups_from_sql(GTb),
    Where0 = #{
        <<"g.status">> => 1,
        <<"__or">> =>
            [
                #{<<"g.owner_uid">> => Uid},
                #{
                    <<"m.status">> => 1,
                    <<"m.user_id">> => Uid,
                    <<"m.role">> => {op, <<">=">>, 3}
                }
            ]
    },
    Where = title_q_where(Where0, Q, <<"g.title">>),
    elib_pg:page_with_total(Tb, <<"g.*">>, Where, <<"g.created_at DESC, g.id DESC">>, Page, Size).

%% W07.b（C2 个人群 cursor 协议）：id keyset 分页（id 唯一不可变 →
%% 全扫描无漏/重；展示排序仍 created_at DESC, id DESC）。游标协议的
%% 上界由签名游标（list_cursor）承载，DS 只接受已解析的数值上界。
%% WHERE 为常量片段（与 W07.a offset 页同一授权交集）+ 可选 q 片段，
%% 不走通用 Where-map 渲染（build_select 不支持 __or 组合）。
-spec page_by_owner_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
page_by_owner_keyset(Uid, BeforeId, Limit, Q) ->
    Tb = group_repo:tablename(),
    {QSql, Params} = q_clause(Q, 4),
    Sql =
        <<"SELECT g.* FROM ", Tb/binary, " g",
            " WHERE g.status = 1 AND g.owner_uid = $1 AND g.id < $2", QSql/binary,
            " ORDER BY g.created_at DESC, g.id DESC LIMIT $3">>,
    elib_pg:query(Sql, [Uid, BeforeId, Limit | Params]).

joined_groups_from_sql(GroupTable) ->
    MemberTable = group_member_repo:tablename(),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"m.group_id">>, <<"m.user_id">>),
    <<GroupTable/binary, " g LEFT JOIN ", MemberTable/binary, " m ON g.id = m.group_id AND ",
        Active/binary>>.

-spec page_joined_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
page_joined_keyset(Uid, BeforeId, Limit, Q) ->
    GTb = group_repo:tablename(),
    From = joined_groups_from_sql(GTb),
    {QSql, Params} = q_clause(Q, 4),
    Sql =
        <<"SELECT g.* FROM ", From/binary,
            " WHERE g.status = 1 AND m.status = 1 AND m.user_id = $1", " AND g.owner_uid <> $1",
            QSql/binary,
            " AND g.id < $2"
            " ORDER BY g.created_at DESC, g.id DESC LIMIT $3">>,
    elib_pg:query(Sql, [Uid, BeforeId, Limit | Params]).

-spec page_managed_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
page_managed_keyset(Uid, BeforeId, Limit, Q) ->
    GTb = group_repo:tablename(),
    From = joined_groups_from_sql(GTb),
    {QSql, Params} = q_clause(Q, 4),
    Sql =
        <<"SELECT g.* FROM ", From/binary,
            " WHERE g.status = 1 AND (g.owner_uid = $1 OR (m.status = 1",
            " AND m.user_id = $1 AND m.role >= 3))", QSql/binary,
            " AND g.id < $2"
            " ORDER BY g.created_at DESC, g.id DESC LIMIT $3">>,
    elib_pg:query(Sql, [Uid, BeforeId, Limit | Params]).

%% q 片段：空 q → {<<>>, []}；非空 → {" AND g.title ILIKE $N", [pattern]}
%% （trim/64 截断/escape_like 与 W07.a offset 页同一定义）。
-spec q_clause(binary(), pos_integer()) -> {binary(), [binary()]}.
q_clause(Q, _N) when is_binary(Q), Q =:= <<>> ->
    {<<>>, []};
q_clause(Q, N) when is_binary(Q) ->
    Q2 = elib_str:trunc(string:trim(Q), 64),
    case Q2 of
        <<>> ->
            {<<>>, []};
        _ ->
            Pattern = <<"%", (elib_pg:escape_like(Q2))/binary, "%">>,
            NBin = elib_cnv:safe_to_binary(N),
            {<<" AND g.title ILIKE $", NBin/binary>>, [Pattern]}
    end.

%% W07.a（C2 个人群）：可选服务端搜索词。q 为空原样返回；非空在**授权
%% 交集内**追加 title ILIKE（escape_like 防通配注入）。q 只会缩小结果，
%% 绝不放宽授权。
-spec title_q_where(map(), binary()) -> map().
title_q_where(Where, Q) -> title_q_where(Where, Q, <<"title">>).

-spec title_q_where(map(), binary(), binary()) -> map().
title_q_where(Where, Q, _Col) when is_binary(Q), Q =:= <<>> ->
    Where;
title_q_where(Where, Q, Col) when is_binary(Q) ->
    Q2 = elib_str:trunc(string:trim(Q), 64),
    case Q2 of
        <<>> ->
            Where;
        _ ->
            Pattern = <<"%", (elib_pg:escape_like(Q2))/binary, "%">>,
            Where#{Col => {op, <<"ILIKE">>, Pattern}}
    end.
