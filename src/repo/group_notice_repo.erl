-module(group_notice_repo).
%%%
% group_notice 相关操作都放到该模块，存储库模块
% group_notice related operations are put in this module, repository module
% 群公告数据仓库层，提供群公告信息的基础数据库操作
%%%

-export([tablename/0]).
-export([insert/1]).
-export([insert_tx/2, publication_members_tx/3, edit_members_tx/3]).
-export([update/2]).
-export([update_tx/3]).
-export([
    find_by_id/1, lock_publication_tx/3, stage_card_tx/6, pending_card/1, mark_card_delivered/1
]).
-export([list_by_group_id/3]).
-export([count_by_group_id/1]).
-export([soft_delete/1]).
-export([soft_delete_tx/2]).
-export([pin/1]).
-export([pin_tx/2]).
-export([unpin/1]).
-export([unpin_tx/2]).
-export([increment_read_count/1]).
-export([increment_read_count_tx/2]).
-export([get_pinned_notices/1]).

-include_lib("eunit/include/eunit.hrl").
-include("log.hrl").
-include_lib("kernel/include/logger.hrl").
-include("common.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 获取群公告表的表名
%% @return 返回群公告表的完整表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"group_notice">>).

%% @doc 插入群公告
%% @param Data 公告数据映射
%% @return {ok, NoticeId} | {error, Reason}
-spec insert(map()) -> {ok, integer()} | {error, term()}.
insert(Data) ->
    insert_run(fun(Sql, Params) -> elib_pg:execute_count(Sql, Params) end, Data).

%% @doc 事务内插入群公告（归档写守卫同事务，DS 层 write_tx 调用）
-spec insert_tx(any(), map()) -> {ok, integer()} | {error, term()}.
insert_tx(Conn, Data) ->
    insert_run(fun(Sql, Params) -> elib_pg:execute_count(Conn, Sql, Params) end, Data).

-spec insert_run(fun((iodata(), [term()]) -> {ok, non_neg_integer()} | {error, term()}), map()) ->
    {ok, integer()} | {error, term()}.
insert_run(Exec, Data) ->
    Tb = tablename(),
    % 验证必填字段
    case {maps:get(group_id, Data, undefined), maps:get(user_id, Data, undefined)} of
        {undefined, _} ->
            {error, {missing_field, group_id}};
        {_, undefined} ->
            {error, {missing_field, user_id}};
        {Gid, Uid} when is_integer(Gid), is_integer(Uid) ->
            % 设置默认值
            Now = elib_dt:now(),
            Data2 = Data#{
                created_at => maps:get(created_at, Data, Now),
                status => maps:get(status, Data, 0),
                pinned => maps:get(pinned, Data, false),
                read_count => maps:get(read_count, Data, 0),
                title => maps:get(title, Data, <<>>)
            },
            Id = elib_tsid:generate(group_notice),
            Data3 = Data2#{id => Id},
            {Sql, Params} = elib_pg_sql:insert(Tb, Data3),
            case Exec(Sql, Params) of
                {ok, _Count} -> {ok, Id};
                {error, _} = Err -> Err
            end;
        _ ->
            {error, invalid_param}
    end.

-spec stage_card_tx(pid(), integer(), integer(), integer(), binary(), binary()) ->
    {ok, integer()} | {error, term()}.
stage_card_tx(Conn, Id, Gid, Uid, Title, Body) ->
    elib_pg:execute_count(
        Conn,
        <<"INSERT INTO public.group_notice_card_outbox(notice_id,group_id,publisher_id,title,body) ",
            "VALUES ($1,$2,$3,$4,$5) ON CONFLICT (notice_id) DO NOTHING">>,
        [Id, Gid, Uid, Title, Body]
    ).

-spec pending_card(integer()) -> {ok, [map()]} | {error, term()}.
pending_card(Id) ->
    elib_pg:query(
        <<"SELECT o.group_id,o.publisher_id,o.title,o.body,",
            "floor(extract(epoch FROM o.created_at) * 1000)::bigint AS created_ms ",
            "FROM public.group_notice_card_outbox o JOIN public.group_notice n ON n.id=o.notice_id ",
            "AND n.group_id=o.group_id WHERE o.notice_id=$1 AND o.delivered_at IS NULL ",
            "AND n.status=1 AND n.deleted_at IS NULL AND (n.expired_at IS NULL OR n.expired_at > clock_timestamp())">>,
        [Id]
    ).

-spec mark_card_delivered(integer()) -> {ok, integer()} | {error, term()}.
mark_card_delivered(Id) ->
    elib_pg:execute_count(
        <<"UPDATE public.group_notice_card_outbox SET delivered_at=clock_timestamp() ",
            "WHERE notice_id=$1 AND delivered_at IS NULL">>,
        [Id]
    ).

-spec lock_publication_tx(pid(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
lock_publication_tx(Conn, Id, Gid) ->
    elib_pg:query(
        Conn,
        <<"SELECT status,title,body,expired_at,publication_notified FROM public.group_notice ",
            "WHERE id=$1 AND group_id=$2 AND deleted_at IS NULL FOR UPDATE">>,
        [Id, Gid]
    ).

-spec publication_members_tx(pid(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
publication_members_tx(Conn, Gid, Publisher) ->
    notice_members_tx(Conn, Gid, Publisher).

-spec edit_members_tx(pid(), pos_integer(), non_neg_integer()) -> {ok, [map()]} | {error, term()}.
edit_members_tx(Conn, Gid, Editor) ->
    notice_members_tx(Conn, Gid, Editor).

notice_members_tx(Conn, Gid, Publisher) ->
    {HistoryColumns, HistoryJoins, Active} = group_history_access_repo:history_window_sql(),
    Allowed = micro_community_access_repo:predicate_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    PublisherQuery =
        case Publisher of
            0 ->
                <<"SELECT NULL::smallint AS role">>;
            _ ->
                <<"SELECT role FROM public.group_member ",
                    "WHERE group_id=$1 AND user_id=$2 AND status=1 FOR SHARE">>
        end,
    elib_pg:query(
        Conn,
        <<"WITH publisher AS MATERIALIZED (", PublisherQuery/binary, ") ", "SELECT gm.user_id, ",
            HistoryColumns/binary, ", ",
            "CASE WHEN gm.user_id=$2::bigint THEN publisher.role ELSE gm.role END AS role, ",
            "(g.scope='personal' AND g.workspace_id IS NULL AND ",
            "NOT EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=g.id)) AS personal_unbound ",
            "FROM public.group_member gm JOIN public.\"group\" g ON g.id=gm.group_id ",
            "JOIN public.group_member_generation gmg ON gmg.group_id=gm.group_id ",
            "AND gmg.user_id=gm.user_id AND gmg.end_seq IS NULL ", HistoryJoins/binary,
            "CROSS JOIN publisher WHERE gm.group_id=$1 AND gm.status=1 AND g.status=1 AND ",
            Active/binary, " AND ", Allowed/binary>>,
        [Gid, Publisher]
    ).

%% @doc 更新群公告
%% @param NoticeId 公告ID
%% @param Data 要更新的数据
%% @return {ok, Count} | {error, Reason}
-spec update(integer(), map()) -> {ok, integer()} | {error, term()}.
update(NoticeId, Data) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    {Sql, Params} = elib_pg_sql:update(Tb, Data, Where, [NoticeId]),
    elib_pg:execute_count(Sql, Params);
update(_NoticeId, _Data) ->
    {error, invalid_notice_id}.

%% @doc 事务内更新群公告（归档写守卫同事务）
-spec update_tx(any(), integer(), map()) -> {ok, integer()} | {error, term()}.
update_tx(Conn, NoticeId, Data) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    {Sql, Params} = elib_pg_sql:update(Tb, Data, Where, [NoticeId]),
    elib_pg:execute_count(Conn, Sql, Params);
update_tx(_Conn, _NoticeId, _Data) ->
    {error, invalid_notice_id}.

%% @doc 根据ID查询群公告
%% @param NoticeId 公告ID
%% @return {ok, Notice} | {error, not_found}
-spec find_by_id(integer()) -> {ok, map()} | {error, not_found}.
find_by_id(NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Column =
        <<
            "id,group_id,user_id,edit_user_id,body,status,expired_at,updated_at,created_at,pinned,deleted_at,"
            "read_count,title"
        >>,
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    Sql = <<"SELECT ", Column/binary, " FROM ", Tb/binary, " WHERE ", Where/binary>>,
    case elib_pg:query(Sql, [NoticeId]) of
        {ok, []} ->
            {error, not_found};
        {ok, [Notice]} ->
            {ok, Notice};
        {error, Reason} ->
            {error, Reason}
    end;
find_by_id(_NoticeId) ->
    {error, invalid_notice_id}.

%% @doc 分页查询群公告列表
%% 置顶的公告排在前面，然后按创建时间倒序
%% @param GroupId 群组ID
%% @param Page 页码（从1开始）
%% @param Size 每页数量
%% @return {ok, [Notice]} | {error, Reason}
-spec list_by_group_id(integer(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
list_by_group_id(GroupId, Page, Size) when
    is_integer(GroupId),
    GroupId > 0,
    is_integer(Page),
    Page > 0,
    is_integer(Size),
    Size > 0,
    Size =< 100
->
    Tb = tablename(),
    Column =
        <<"id, group_id, user_id, edit_user_id, title, body, status, ",
            "pinned, read_count, expired_at, updated_at, created_at">>,
    Where = <<"group_id = $1 AND deleted_at IS NULL">>,
    % 置顶排在前面
    OrderBy = <<"pinned DESC, id DESC">>,
    Offset = (Page - 1) * Size,
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary, " WHERE ", Where/binary, " ORDER BY ",
            OrderBy/binary, " LIMIT ", (integer_to_binary(Size))/binary, " OFFSET ",
            (integer_to_binary(Offset))/binary>>,
    elib_pg:query(Sql, [GroupId]);
list_by_group_id(_GroupId, _Page, _Size) ->
    {error, invalid_param}.

%% @doc 统计群组的公告数量
%% @param GroupId 群组ID
%% @return {ok, Count} | {error, Reason}
-spec count_by_group_id(integer()) -> {ok, integer()} | {error, term()}.
count_by_group_id(GroupId) when is_integer(GroupId), GroupId > 0 ->
    Tb = tablename(),
    Where = <<"group_id = $1 AND deleted_at IS NULL">>,
    Sql = <<"SELECT COUNT(*) AS count FROM ", Tb/binary, " WHERE ", Where/binary>>,
    case elib_pg:query(Sql, [GroupId]) of
        {ok, [#{<<"count">> := Count}]} ->
            {ok, Count};
        {error, Reason} ->
            {error, Reason}
    end;
count_by_group_id(_GroupId) ->
    {error, invalid_param}.

%% @doc 软删除群公告
%% @param NoticeId 公告ID
%% @return {ok, Count} | {error, Reason}
-spec soft_delete(integer()) -> {ok, integer()} | {error, term()}.
soft_delete(NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Now = elib_dt:now(),
    Data = #{deleted_at => Now},
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    {Sql, Params} = elib_pg_sql:update(Tb, Data, Where, [NoticeId]),
    elib_pg:execute_count(Sql, Params);
soft_delete(_NoticeId) ->
    {error, invalid_notice_id}.

%% @doc 事务内软删群公告（归档写守卫同事务，DS 层 write_tx 调用）
-spec soft_delete_tx(any(), integer()) -> {ok, integer()} | {error, term()}.
soft_delete_tx(Conn, NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Now = elib_dt:now(),
    Data = #{deleted_at => Now},
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    {Sql, Params} = elib_pg_sql:update(Tb, Data, Where, [NoticeId]),
    elib_pg:execute_count(Conn, Sql, Params);
soft_delete_tx(_Conn, _NoticeId) ->
    {error, invalid_notice_id}.

%% @doc 置顶公告
%% @param NoticeId 公告ID
%% @return {ok, Count} | {error, Reason}
-spec pin(integer()) -> {ok, integer()} | {error, term()}.
pin(NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Data = #{pinned => true},
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    {Sql, Params} = elib_pg_sql:update(Tb, Data, Where, [NoticeId]),
    elib_pg:execute_count(Sql, Params);
pin(_NoticeId) ->
    {error, invalid_notice_id}.

%% @doc 事务内置顶公告（归档写守卫同事务）
-spec pin_tx(any(), integer()) -> {ok, integer()} | {error, term()}.
pin_tx(Conn, NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Data = #{pinned => true},
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    {Sql, Params} = elib_pg_sql:update(Tb, Data, Where, [NoticeId]),
    elib_pg:execute_count(Conn, Sql, Params);
pin_tx(_Conn, _NoticeId) ->
    {error, invalid_notice_id}.

%% @doc 取消置顶公告
%% @param NoticeId 公告ID
%% @return {ok, Count} | {error, Reason}
-spec unpin(integer()) -> {ok, integer()} | {error, term()}.
unpin(NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Data = #{pinned => false},
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    {Sql, Params} = elib_pg_sql:update(Tb, Data, Where, [NoticeId]),
    elib_pg:execute_count(Sql, Params);
unpin(_NoticeId) ->
    {error, invalid_notice_id}.

%% @doc 事务内取消置顶公告（归档写守卫同事务）
-spec unpin_tx(any(), integer()) -> {ok, integer()} | {error, term()}.
unpin_tx(Conn, NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Data = #{pinned => false},
    Where = <<"id = $1 AND deleted_at IS NULL">>,
    {Sql, Params} = elib_pg_sql:update(Tb, Data, Where, [NoticeId]),
    elib_pg:execute_count(Conn, Sql, Params);
unpin_tx(_Conn, _NoticeId) ->
    {error, invalid_notice_id}.

%% @doc 增加公告已读数
%% @param NoticeId 公告ID
%% @return {ok, Notice} | {error, Reason}
-spec increment_read_count(integer()) -> {ok, map()} | {error, term()}.
increment_read_count(NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET read_count = read_count + 1 ",
            " WHERE id = $1 AND deleted_at IS NULL ", " RETURNING *">>,
    case elib_pg:query(Sql, [NoticeId]) of
        {ok, []} ->
            {error, not_found};
        {ok, [Notice]} ->
            {ok, Notice};
        {error, Reason} ->
            {error, Reason}
    end;
increment_read_count(_NoticeId) ->
    {error, invalid_notice_id}.

-spec increment_read_count_tx(any(), integer()) -> {ok, map()} | {error, term()}.
increment_read_count_tx(Conn, NoticeId) when is_integer(NoticeId), NoticeId > 0 ->
    Tb = tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET read_count = read_count + 1 ",
            " WHERE id = $1 AND deleted_at IS NULL RETURNING *">>,
    case elib_pg:query(Conn, Sql, [NoticeId]) of
        {ok, []} -> {error, not_found};
        {ok, [Notice]} -> {ok, Notice};
        {error, Reason} -> {error, Reason}
    end;
increment_read_count_tx(_Conn, _NoticeId) ->
    {error, invalid_notice_id}.

%% @doc 获取群组的置顶公告列表
%% @param GroupId 群组ID
%% @return {ok, [Notice]} | {error, Reason}
-spec get_pinned_notices(integer()) -> {ok, [map()]} | {error, term()}.
get_pinned_notices(GroupId) when is_integer(GroupId), GroupId > 0 ->
    Tb = tablename(),
    Column =
        <<"id, group_id, user_id, edit_user_id, title, body, status, ",
            "pinned, read_count, expired_at, updated_at, created_at">>,
    Where = <<"group_id = $1 AND pinned = true AND deleted_at IS NULL">>,
    OrderBy = <<"id DESC">>,
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary, " WHERE ", Where/binary, " ORDER BY ",
            OrderBy/binary>>,
    elib_pg:query(Sql, [GroupId]);
get_pinned_notices(_GroupId) ->
    {error, invalid_param}.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% ===================================================================
%% EUnit tests.
%% ===================================================================
