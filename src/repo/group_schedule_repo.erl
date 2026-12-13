-module(group_schedule_repo).
%%%
% group_schedule_repo 是群组日程数据仓库层
% 提供群组日程、参与人、提醒的数据访问操作
%%%

-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

%% 日程表操作
-export([tablename/0]).
-export([insert/1]).
-export([insert_tx/2]).
-export([update/2]).
-export([update_tx/3]).
-export([find_by_id/1]).
-export([find_by_id/2]).
-export([find_by_schedule_id/1]).
-export([find_by_schedule_id/2]).
-export([list_by_group_id/3]).
-export([list_by_group_id/4]).
-export([list_by_group_id/5]).
-export([list_by_user_id/3]).
-export([list_by_user_id/4]).
-export([list_by_user_id/5]).
-export([update_status/2]).
-export([update_status_tx/3]).
-export([count_by_group_id/1]).
-export([count_by_group_id/3]).

%% 参与人表操作
-export([participant_tablename/0]).
-export([insert_participant/1]).
-export([insert_participant_tx/2]).
-export([update_participant_status/3]).
-export([update_participant_status_tx/4]).
-export([list_participants/1]).
-export([list_participants/2]).
-export([count_participants/1]).
-export([delete_participant/2]).
-export([delete_participant_tx/3]).

%% 提醒表操作
-export([remind_tablename/0]).
-export([insert_remind/1]).
-export([insert_remind_tx/2]).
-export([
    read_reminder_tx/3,
    list_reserved_reminders_tx/2,
    list_workspace_reserved_reminders_tx/2,
    list_unregistered_reminders/0, list_unregistered_reminders/1,
    mark_reminder_registered_tx/3
]).
-export([list_pending_reminds/0]).
-export([list_pending_reminds/1]).
-export([update_remind_sent/1]).
-export([update_remind_sent_tx/2]).
-export([cancel_pending_reminds/1]).
-export([claim_remind/1]).
-export([
    lock_schedule_tx/2, lock_schedule_by_id_tx/2, claim_remind_tx/4, cancel_pending_reminds_tx/2
]).
-export([list_participants_tx/2]).
-export([find_status_by_ids/1]).

%% ===================================================================
%% API functions - 日程表
%% ===================================================================

%% @doc 获取日程表的表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"group_schedule">>).

%% @doc 插入新日程
-spec insert(map()) -> {ok, integer(), map()} | {error, term()}.
insert(Data) ->
    insert_run(fun(Sql, Params) -> elib_pg:execute_count(Sql, Params) end, Data).

%% @doc 事务内插入新日程（归档写守卫同事务，DS 层 write_tx 调用）
-spec insert_tx(any(), map()) -> {ok, integer(), map()} | {error, term()}.
insert_tx(Conn, Data) ->
    insert_run(fun(Sql, Params) -> elib_pg:execute_count(Conn, Sql, Params) end, Data).

-spec insert_run(
    fun((iodata(), [term()]) -> {ok, non_neg_integer()} | {error, term()}), map()
) ->
    {ok, integer(), map()} | {error, term()}.
insert_run(Exec, Data) ->
    Tb = tablename(),
    % 验证必填字段
    case validate_schedule_data(Data) of
        ok ->
            Id = elib_tsid:generate(group_schedule),
            Data2 = Data#{<<"id">> => Id},
            {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
            case Exec(Sql, Params) of
                {ok, _Count} -> {ok, Id, Data2};
                {error, _} = Err -> Err
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 更新日程
-spec update(integer(), map()) -> {ok, non_neg_integer()} | {error, term()}.
update(Id, Data) ->
    Tb = tablename(),
    UpdateData = maps:without([<<"id">>], Data),
    UpdateData2 = UpdateData#{<<"updated_at">> => elib_dt:now()},
    elib_pg:update(Tb, UpdateData2, <<"id = $1">>, [Id]).

%% @doc 事务内更新日程（归档写守卫同事务）
-spec update_tx(any(), integer(), map()) -> {ok, non_neg_integer()} | {error, term()}.
update_tx(Conn, Id, Data) ->
    Tb = tablename(),
    UpdateData = maps:without([<<"id">>], Data),
    UpdateData2 = UpdateData#{<<"updated_at">> => elib_dt:now()},
    elib_pg:update(Conn, Tb, UpdateData2, <<"id = $1">>, [Id]).

%% @doc 根据ID查询日程（默认查询所有字段）
-spec find_by_id(integer()) -> map() | {error, term()}.
find_by_id(Id) ->
    % P1-7b: 显式安全列（group_schedule 全列，无敏感字段）
    find_by_id(
        Id,
        <<
            "id,group_id,schedule_id,title,description,location,creator_id,start_at,end_at,remind_before,status,"
            "created_at,updated_at"
        >>
    ).

%% @doc 根据ID查询日程
-spec find_by_id(integer(), binary()) -> map() | {error, term()}.
find_by_id(Id, Column) when is_list(Id); is_binary(Id) ->
    find_by_id(ec_cnv:to_integer(Id), Column);
find_by_id(Id, Column) when Id > 0 ->
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:build_select(Tb, Column, #{id => Id}, #{limit => 1}),
    case elib_pg:one(Sql, Params) of
        {ok, Row} -> Row;
        {error, Reason} -> {error, Reason}
    end;
find_by_id(_, _) ->
    {error, invalid_id}.

%% @doc 根据schedule_id查询日程（默认查询所有字段）
-spec find_by_schedule_id(binary()) -> map() | {error, term()}.
find_by_schedule_id(ScheduleId) ->
    % P1-7b: 显式安全列（group_schedule 全列，无敏感字段）
    find_by_schedule_id(
        ScheduleId,
        <<
            "id,group_id,schedule_id,title,description,location,creator_id,start_at,end_at,remind_before,status,"
            "created_at,updated_at"
        >>
    ).

%% @doc 根据schedule_id查询日程
-spec find_by_schedule_id(binary(), binary()) -> map() | {error, term()}.
find_by_schedule_id(ScheduleId, Column) ->
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:build_select(Tb, Column, #{schedule_id => ScheduleId}, #{limit => 1}),
    case elib_pg:one(Sql, Params) of
        {ok, Row} -> Row;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 查询群组的日程列表（默认字段）
-spec list_by_group_id(integer(), integer(), integer()) -> {ok, list(map())} | {error, term()}.
list_by_group_id(GroupId, Page, Size) ->
    list_by_group_id(
        GroupId,
        <<
            "id,schedule_id,group_id,title,description,location,creator_id,start_at,end_at,remind_before,status,"
            "created_at"
        >>,
        Page,
        Size
    ).

%% @doc 查询群组的日程列表
-spec list_by_group_id(integer(), binary(), integer(), integer()) ->
    {ok, list(map())} | {error, term()}.
list_by_group_id(GroupId, Column, Page, Size) when GroupId > 0 ->
    Tb = tablename(),
    Where = #{group_id => GroupId},
    OrderBy = [{start_at, asc}, {id, desc}],
    {Sql, Params} = elib_pg_sql:build_select(Tb, Column, Where, #{
        order_by => OrderBy, limit => Size, offset => (Page - 1) * Size
    }),
    elib_pg:query(Sql, Params);
list_by_group_id(_, _, _, _) ->
    {ok, []}.

%% @doc 查询群组的日程列表（支持时间窗口筛选）
%% 时间过滤语义：
%% - StartAt: 只返回结束时间 >= StartAt 的日程
%% - EndAt: 只返回开始时间 <= EndAt 的日程
%% 两者同时存在时表示与 [StartAt, EndAt] 时间窗有交集
-spec list_by_group_id(integer(), binary() | undefined, binary() | undefined, integer(), integer()) ->
    {ok, list(map())} | {error, term()}.
list_by_group_id(GroupId, StartAt, EndAt, Page, Size) when
    GroupId > 0, is_integer(Page), Page > 0, is_integer(Size), Size > 0
->
    Tb = tablename(),
    Column =
        <<
            "id,schedule_id,group_id,title,description,location,creator_id,start_at,end_at,remind_before,status,"
            "created_at"
        >>,
    OrderBy = <<"start_at ASC, id DESC">>,
    Offset = (Page - 1) * Size,
    {WhereSql, Params} = build_group_time_where(GroupId, StartAt, EndAt),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary, " WHERE ", WhereSql/binary, " ORDER BY ",
            OrderBy/binary, " LIMIT ", (integer_to_binary(Size))/binary, " OFFSET ",
            (integer_to_binary(Offset))/binary>>,
    elib_pg:query(Sql, Params);
list_by_group_id(_, _, _, _, _) ->
    {ok, []}.

%% @doc 查询用户参与的日程列表（默认字段）
-spec list_by_user_id(integer(), integer(), integer()) -> {ok, list(map())} | {error, term()}.
list_by_user_id(UserId, Page, Size) ->
    list_by_user_id(UserId, undefined, undefined, Page, Size).

%% @doc 查询用户参与的日程列表
-spec list_by_user_id(integer(), binary(), integer(), integer()) ->
    {ok, list(map())} | {error, term()}.
list_by_user_id(UserId, Column, Page, Size) when UserId > 0 ->
    list_by_user_id_with_column(UserId, Column, undefined, undefined, Page, Size);
list_by_user_id(_, _, _, _) ->
    {ok, []}.

%% @doc 查询用户参与的日程列表（支持时间窗口筛选）
%% 时间过滤语义：
%% - StartAt: 只返回结束时间 >= StartAt 的日程
%% - EndAt: 只返回开始时间 <= EndAt 的日程
%% 两者同时存在时表示与 [StartAt, EndAt] 时间窗有交集
-spec list_by_user_id(integer(), binary() | undefined, binary() | undefined, integer(), integer()) ->
    {ok, list(map())} | {error, term()}.
list_by_user_id(UserId, StartAt, EndAt, Page, Size) ->
    Column = <<"gs.id,gs.schedule_id,gs.group_id,gs.title,gs.start_at,gs.end_at,gs.status">>,
    list_by_user_id_with_column(UserId, Column, StartAt, EndAt, Page, Size).

-spec list_by_user_id_with_column(
    integer(), binary(), binary() | undefined, binary() | undefined, integer(), integer()
) ->
    {ok, list(map())} | {error, term()}.
list_by_user_id_with_column(UserId, Column, StartAt, EndAt, Page, Size) when
    UserId > 0, is_integer(Page), Page > 0, is_integer(Size), Size > 0
->
    Tb = <<(tablename())/binary, " gs">>,
    PTb = participant_tablename(),
    Offset = (Page - 1) * Size,
    {WhereSql, Params} = build_user_time_where(UserId, StartAt, EndAt),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary, " INNER JOIN ", PTb/binary,
            " p ON gs.schedule_id = p.schedule_id", " WHERE ", WhereSql/binary,
            " ORDER BY gs.start_at ASC", " LIMIT ", (integer_to_binary(Size))/binary, " OFFSET ",
            (integer_to_binary(Offset))/binary>>,
    elib_pg:query(Sql, Params);
list_by_user_id_with_column(_, _, _, _, _, _) ->
    {ok, []}.

%% @doc 更新日程状态
%% O5 白名单收口：业务只用 1（有效）与 4（已取消），2/3 无任何写入点且
%% App/Admin 语义均不识别——写入面收紧为 [1,4]，未知值显式拒绝。
%% （guard 用 ; or 组：elvis guard_operators 纪律，guard 内禁 orelse/andalso）
-spec update_status(integer(), integer()) -> {ok, non_neg_integer()} | {error, term()}.
update_status(Id, Status) when Status =:= 1; Status =:= 4 ->
    Tb = tablename(),
    Data = #{status => Status, updated_at => elib_dt:now()},
    elib_pg:update(Tb, Data, <<"id = $1">>, [Id]);
update_status(_, _) ->
    {error, invalid_status}.

%% @doc 事务内更新日程状态（归档写守卫同事务；用户 cancel 与 adm 治理共用）
%% O5 白名单同款收紧，见 update_status/2。
-spec update_status_tx(any(), integer(), integer()) -> {ok, non_neg_integer()} | {error, term()}.
update_status_tx(Conn, Id, Status) when Status =:= 1; Status =:= 4 ->
    Tb = tablename(),
    Data = #{status => Status, updated_at => elib_dt:now()},
    elib_pg:update(Conn, Tb, Data, <<"id = $1">>, [Id]);
update_status_tx(_Conn, _, _) ->
    {error, invalid_status}.

%% @doc 统计群组的日程数量
-spec count_by_group_id(integer()) -> {ok, non_neg_integer()} | {error, term()}.
count_by_group_id(GroupId) when GroupId > 0 ->
    count_by_group_id(GroupId, undefined, undefined);
count_by_group_id(_) ->
    {ok, 0}.

%% @doc 统计群组的日程数量（支持时间窗口筛选）
-spec count_by_group_id(integer(), binary() | undefined, binary() | undefined) ->
    {ok, non_neg_integer()} | {error, term()}.
count_by_group_id(GroupId, StartAt, EndAt) when GroupId > 0 ->
    Tb = tablename(),
    {WhereSql, Params} = build_group_time_where(GroupId, StartAt, EndAt),
    Sql =
        <<"SELECT COUNT(*) as count FROM ", Tb/binary, " WHERE ", WhereSql/binary,
            " AND status != 4">>,
    case elib_pg:one(Sql, Params) of
        {ok, #{<<"count">> := Count}} -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end;
count_by_group_id(_, _, _) ->
    {ok, 0}.

%% ===================================================================
%% API functions - 参与人表
%% ===================================================================

%% @doc 获取参与人表的表名
-spec participant_tablename() -> binary().
participant_tablename() ->
    elib_pg_sql:public_tablename(<<"group_schedule_participant">>).

%% @doc 插入参与人
-spec insert_participant(map()) -> {ok, integer(), map()} | {error, term()}.
insert_participant(Data) ->
    insert_participant_run(fun(Sql, Params) -> elib_pg:execute_count(Sql, Params) end, Data).

%% @doc 事务内插入参与人（归档写守卫同事务）
-spec insert_participant_tx(any(), map()) -> {ok, integer(), map()} | {error, term()}.
insert_participant_tx(Conn, Data) ->
    insert_participant_run(fun(Sql, Params) -> elib_pg:execute_count(Conn, Sql, Params) end, Data).

-spec insert_participant_run(
    fun((iodata(), [term()]) -> {ok, non_neg_integer()} | {error, term()}), map()
) ->
    {ok, integer(), map()} | {error, term()}.
insert_participant_run(Exec, Data) ->
    Tb = participant_tablename(),
    Id = elib_tsid:generate(group_schedule),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case Exec(Sql, Params) of
        {ok, _Count} -> {ok, Id, Data2};
        {error, _} = Err -> Err
    end.

%% @doc 更新参与人状态
-spec update_participant_status(binary(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
update_participant_status(ScheduleId, UserId, Status) when
    is_integer(Status), Status >= 0, Status =< 2
->
    Tb = participant_tablename(),
    Data = #{status => Status, updated_at => elib_dt:now()},
    elib_pg:update(Tb, Data, <<"schedule_id = $1 AND user_id = $2">>, [ScheduleId, UserId]);
update_participant_status(_, _, _) ->
    {error, invalid_status}.

%% @doc 事务内更新参与人状态（归档写守卫同事务）
-spec update_participant_status_tx(any(), binary(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
update_participant_status_tx(Conn, ScheduleId, UserId, Status) when
    is_integer(Status), Status >= 0, Status =< 2
->
    Tb = participant_tablename(),
    Data = #{status => Status, updated_at => elib_dt:now()},
    elib_pg:update(
        Conn, Tb, Data, <<"schedule_id = $1 AND user_id = $2">>, [ScheduleId, UserId]
    );
update_participant_status_tx(_Conn, _, _, _) ->
    {error, invalid_status}.

%% @doc 查询日程的参与人列表（默认字段）
-spec list_participants(binary()) -> {ok, list(map())} | {error, term()}.
list_participants(ScheduleId) ->
    list_participants(ScheduleId, <<"id,schedule_id,user_id,status,created_at">>).

%% @doc 查询日程的参与人列表
-spec list_participants(binary(), binary()) -> {ok, list(map())} | {error, term()}.
list_participants(ScheduleId, Column) ->
    Tb = participant_tablename(),
    {Sql, Params} = elib_pg_sql:build_select(Tb, Column, #{schedule_id => ScheduleId}, #{
        order_by => [{id, asc}]
    }),
    elib_pg:query(Sql, Params).

list_participants_tx(Conn, ScheduleId) ->
    Tb = participant_tablename(),
    elib_pg:query(Conn, <<"SELECT user_id FROM ", Tb/binary, " WHERE schedule_id = $1">>, [
        ScheduleId
    ]).

%% @doc 统计日程参与人数量
-spec count_participants(binary()) -> {ok, non_neg_integer()} | {error, term()}.
count_participants(ScheduleId) ->
    Tb = participant_tablename(),
    Sql = <<"SELECT COUNT(*) as count FROM ", Tb/binary, " WHERE schedule_id = $1">>,
    case elib_pg:one(Sql, [ScheduleId]) of
        {ok, #{<<"count">> := Count}} -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 删除参与人
-spec delete_participant(binary(), integer()) -> {ok, non_neg_integer()} | {error, term()}.
delete_participant(ScheduleId, UserId) ->
    Tb = participant_tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE schedule_id = $1 AND user_id = $2">>,
    elib_pg:execute_count(Sql, [ScheduleId, UserId]).

%% @doc 事务内删除参与人（归档写守卫同事务）
-spec delete_participant_tx(any(), binary(), integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
delete_participant_tx(Conn, ScheduleId, UserId) ->
    Tb = participant_tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE schedule_id = $1 AND user_id = $2">>,
    elib_pg:execute_count(Conn, Sql, [ScheduleId, UserId]).

%% ===================================================================
%% API functions - 提醒表
%% ===================================================================

%% @doc 获取提醒表的表名
-spec list_reserved_reminders_tx(pid(), binary()) -> {ok, [map()]} | {error, term()}.
list_reserved_reminders_tx(Conn, ScheduleId) ->
    Table = remind_tablename(),
    elib_pg:query(
        Conn,
        <<"SELECT id,user_id,journal_registered_at FROM ", Table/binary,
            " WHERE schedule_id=$1 AND NOT is_sent AND journal_reserved_at IS NOT NULL",
            " ORDER BY id">>,
        [ScheduleId]
    ).

-spec list_workspace_reserved_reminders_tx(pid(), pos_integer()) -> {ok, [map()]} | {error, term()}.
list_workspace_reserved_reminders_tx(Conn, WorkspaceId) ->
    elib_pg:query(
        Conn,
        <<
            "SELECT r.id,r.user_id,r.journal_registered_at FROM public.group_schedule_remind r ",
            "JOIN public.group_schedule s ON s.schedule_id=r.schedule_id ",
            "JOIN public.\"group\" g ON g.id=s.group_id ",
            "WHERE g.workspace_id=$1 AND NOT r.is_sent AND r.journal_reserved_at IS NOT NULL ",
            "ORDER BY r.id"
        >>,
        [WorkspaceId]
    ).

-spec list_unregistered_reminders() -> {ok, [map()]} | {error, term()}.
list_unregistered_reminders() ->
    Table = remind_tablename(),
    elib_pg:query(
        <<"SELECT r.id,r.user_id FROM ", Table/binary, " r ",
            "JOIN public.group_schedule s ON s.schedule_id=r.schedule_id ",
            "LEFT JOIN public.\"group\" g ON g.id=s.group_id ",
            "LEFT JOIN public.workspace w ON w.id=g.workspace_id ",
            "WHERE NOT r.is_sent AND r.journal_reserved_at IS NOT NULL ",
            "AND r.journal_registered_at IS NULL AND s.status<>4 ",
            "AND w.status IS DISTINCT FROM 'archived' ORDER BY r.remind_at,r.id LIMIT 64">>,
        []
    ).

-spec list_unregistered_reminders(binary()) -> {ok, [map()]} | {error, term()}.
list_unregistered_reminders(ScheduleId) ->
    Table = remind_tablename(),
    elib_pg:query(
        <<"SELECT id,user_id FROM ", Table/binary,
            " WHERE schedule_id=$1 AND NOT is_sent AND journal_reserved_at IS NOT NULL",
            " AND journal_registered_at IS NULL ORDER BY remind_at,id LIMIT 64">>,
        [ScheduleId]
    ).

-spec mark_reminder_registered_tx(pid(), pos_integer(), pos_integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
mark_reminder_registered_tx(Conn, RemindId, UserId) ->
    Table = remind_tablename(),
    elib_pg:execute_count(
        Conn,
        <<"UPDATE ", Table/binary,
            " SET journal_registered_at=GREATEST(journal_reserved_at,statement_timestamp())",
            " WHERE id=$1 AND user_id=$2 AND NOT is_sent AND journal_reserved_at IS NOT NULL",
            " AND journal_registered_at IS NULL">>,
        [RemindId, UserId]
    ).

-spec read_reminder_tx(pid(), pos_integer(), pos_integer()) -> {ok, [map()]} | {error, term()}.
read_reminder_tx(Conn, RemindId, UserId) ->
    Table = remind_tablename(),
    elib_pg:query(
        Conn,
        <<"SELECT id,user_id,schedule_id,is_sent,remind_at,journal_reserved_at,journal_registered_at FROM ",
            Table/binary, " WHERE id=$1 AND user_id=$2">>,
        [RemindId, UserId]
    ).

-spec remind_tablename() -> binary().
remind_tablename() ->
    elib_pg_sql:public_tablename(<<"group_schedule_remind">>).

%% @doc 插入提醒记录
-spec insert_remind(map()) -> {ok, integer(), map()} | {error, term()}.
insert_remind(Data) ->
    insert_remind_run(fun(Sql, Params) -> elib_pg:execute_count(Sql, Params) end, Data).

%% @doc 事务内插入提醒记录（归档写守卫同事务）
-spec insert_remind_tx(any(), map()) -> {ok, integer(), map()} | {error, term()}.
insert_remind_tx(Conn, Data) ->
    insert_remind_run(fun(Sql, Params) -> elib_pg:execute_count(Conn, Sql, Params) end, Data).

-spec insert_remind_run(
    fun((iodata(), [term()]) -> {ok, non_neg_integer()} | {error, term()}), map()
) ->
    {ok, integer(), map()} | {error, term()}.
insert_remind_run(Exec, Data) ->
    Tb = remind_tablename(),
    Id = elib_tsid:generate(group_schedule_reminder),
    Data2 = Data#{<<"id">> => Id, journal_reserved_at => elib_dt:now()},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case Exec(Sql, Params) of
        {ok, _Count} -> {ok, Id, Data2};
        {error, _} = Err -> Err
    end.

%% @doc 查询待发送的提醒列表（默认字段）
-spec list_pending_reminds() -> {ok, list(map())} | {error, term()}.
list_pending_reminds() ->
    list_pending_reminds(<<"id,schedule_id,user_id,remind_at,created_at">>).

%% @doc 查询待发送的提醒列表
-spec list_pending_reminds(binary()) -> {ok, list(map())} | {error, term()}.
list_pending_reminds(Column) ->
    Tb = remind_tablename(),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary,
            " WHERE is_sent=false AND journal_reserved_at IS NULL AND remind_at <= $1",
            " ORDER BY remind_at ASC, id ASC LIMIT 100">>,
    elib_pg:query(Sql, [elib_dt:now()]).

%% @doc 更新提醒为已发送
-spec update_remind_sent(integer()) -> {ok, non_neg_integer()} | {error, term()}.
update_remind_sent(Id) when Id > 0 ->
    Tb = remind_tablename(),
    Data = #{is_sent => true},
    elib_pg:update(Tb, Data, <<"id = $1">>, [Id]);
update_remind_sent(_) ->
    {error, invalid_id}.

%% @doc 事务内更新提醒为已发送（归档 freeze 语义，DS 层 write_tx_or_skip 调用）
-spec update_remind_sent_tx(any(), integer()) -> {ok, non_neg_integer()} | {error, term()}.
update_remind_sent_tx(Conn, Id) when Id > 0 ->
    Tb = remind_tablename(),
    Data = #{is_sent => true},
    elib_pg:update(Conn, Tb, Data, <<"id = $1">>, [Id]);
update_remind_sent_tx(_Conn, _) ->
    {error, invalid_id}.

%% R18：作废日程的待发提醒。is_sent=true 复用为「终态（已发送或已作废，
%% 不再发送）」标志——list_pending_reminds 只扫 is_sent=false，取消后
%% 天然不再派发。已发送（is_sent=true）的行不动（R18-5：不撤回已发通知）。
-spec cancel_pending_reminds(binary()) -> {ok, non_neg_integer()} | {error, term()}.
cancel_pending_reminds(ScheduleId) when is_binary(ScheduleId), ScheduleId =/= <<>> ->
    Tb = remind_tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET is_sent = true",
            " WHERE schedule_id = $1 AND is_sent = false">>,
    elib_pg:execute_count(Sql, [ScheduleId]);
cancel_pending_reminds(_) ->
    {error, invalid_id}.

%% R18：派发前原子认领（CAS）。UPDATE ... WHERE is_sent = false 竞态安全：
%% 返回 1 = 认领成功（本次调用方负责发送）；0 = 已被并发 worker 认领/已取消/
%% 已发送，跳过。认领先行保证「发送成功后崩溃不重发」（R18-4）：
%% 认领提交后扫描不再命中该行。
-spec claim_remind(integer()) -> {ok, non_neg_integer()} | {error, term()}.
claim_remind(Id) when Id > 0 ->
    Tb = remind_tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET is_sent = true",
            " WHERE id = $1 AND is_sent = false AND journal_reserved_at IS NULL",
            " AND remind_at <= statement_timestamp()">>,
    elib_pg:execute_count(Sql, [Id]);
claim_remind(_) ->
    {error, invalid_id}.

%% F：读时批量取日程实时状态（消息历史注入 schedule_status/end_time/
%% schedule_updated_at 用）。一次 IN 查询防 N+1；单页 <=100，上限 200，
%% 超出按 sublist 截断（fail-open 语义由上层 logic 兜底）。
-spec find_status_by_ids([integer()]) -> {ok, [map()]} | {error, term()}.
find_status_by_ids([]) ->
    {ok, []};
find_status_by_ids(Ids) when is_list(Ids), length(Ids) =< 200 ->
    Tb = tablename(),
    Placeholders = iolist_to_binary(
        lists:join(
            <<",">>,
            [<<"$", (integer_to_binary(I))/binary>> || I <- lists:seq(1, length(Ids))]
        )
    ),
    Sql =
        <<"SELECT id, status, end_at, updated_at FROM ", Tb/binary, " WHERE id IN (",
            Placeholders/binary, ")">>,
    elib_pg:query(Sql, Ids);
find_status_by_ids(Ids) when is_list(Ids) ->
    find_status_by_ids(lists:sublist(Ids, 200));
find_status_by_ids(_) ->
    {error, invalid_id}.

%% B′：锁查询形状保持不变（group_schedule_remind_pg_tests 的 pg_stat_activity
%% 等待面 LIKE 钉死本列清单，属既有回归不变式）；staging 身份改由
%% stage_schedule_invalidate_tx 的同事务跟随 SELECT 获取。
lock_schedule_tx(Conn, ScheduleId) ->
    Tb = tablename(),
    elib_pg:query(
        Conn,
        <<"SELECT id, status, title, start_at, remind_before FROM ", Tb/binary,
            " WHERE schedule_id = $1 FOR UPDATE">>,
        [ScheduleId]
    ).

lock_schedule_by_id_tx(Conn, Id) ->
    Tb = tablename(),
    elib_pg:query(
        Conn,
        <<"SELECT id, schedule_id, status FROM ", Tb/binary, " WHERE id = $1 FOR UPDATE">>,
        [Id]
    ).

claim_remind_tx(Conn, Id, ScheduleId, UserId) ->
    Tb = remind_tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET is_sent = true",
            " WHERE id = $1 AND schedule_id = $2 AND user_id = $3",
            " AND is_sent = false AND journal_reserved_at IS NULL AND remind_at <= statement_timestamp()">>,
    elib_pg:execute_count(Conn, Sql, [Id, ScheduleId, UserId]).

cancel_pending_reminds_tx(Conn, ScheduleId) ->
    Tb = remind_tablename(),
    Sql =
        <<"UPDATE ", Tb/binary, " SET is_sent = true",
            " WHERE schedule_id = $1 AND is_sent = false">>,
    elib_pg:execute_count(Conn, Sql, [ScheduleId]).

%% ===================================================================
%% Internal functions
%% ===================================================================

-spec build_group_time_where(integer(), binary() | undefined, binary() | undefined) ->
    {binary(), list()}.
build_group_time_where(GroupId, StartAt, EndAt) ->
    BaseSql = <<"group_id = $1">>,
    BaseParams = [GroupId],
    {Sql1, Params1} =
        case StartAt of
            StartValue when is_binary(StartValue), StartValue =/= <<>> ->
                {<<BaseSql/binary, " AND end_at >= $2">>, BaseParams ++ [StartValue]};
            _ ->
                {BaseSql, BaseParams}
        end,
    case EndAt of
        EndValue when is_binary(EndValue), EndValue =/= <<>> ->
            Index = length(Params1) + 1,
            {
                <<Sql1/binary, " AND start_at <= $", (integer_to_binary(Index))/binary>>,
                Params1 ++ [EndValue]
            };
        _ ->
            {Sql1, Params1}
    end.

-spec build_user_time_where(integer(), binary() | undefined, binary() | undefined) ->
    {binary(), list()}.
build_user_time_where(UserId, StartAt, EndAt) ->
    BaseSql = <<"p.user_id = $1">>,
    BaseParams = [UserId],
    {Sql1, Params1} =
        case StartAt of
            StartValue when is_binary(StartValue), StartValue =/= <<>> ->
                {<<BaseSql/binary, " AND gs.end_at >= $2">>, BaseParams ++ [StartValue]};
            _ ->
                {BaseSql, BaseParams}
        end,
    case EndAt of
        EndValue when is_binary(EndValue), EndValue =/= <<>> ->
            Index = length(Params1) + 1,
            {
                <<Sql1/binary, " AND gs.start_at <= $", (integer_to_binary(Index))/binary>>,
                Params1 ++ [EndValue]
            };
        _ ->
            {Sql1, Params1}
    end.

%% @doc 验证日程数据
-spec validate_schedule_data(map()) -> ok | {error, term()}.
validate_schedule_data(Data) ->
    case schedule_field(Data, <<"title">>, title, <<>>) of
        <<>> -> {error, {missing_field, title}};
        Title when byte_size(Title) > 200 -> {error, {field_too_long, title}};
        _ -> validate_time_range(Data)
    end.

%% @doc 验证时间范围
-spec validate_time_range(map()) -> ok | {error, term()}.
validate_time_range(Data) ->
    StartAt = normalize_datetime(schedule_field(Data, <<"start_at">>, start_at, undefined)),
    EndAt = normalize_datetime(schedule_field(Data, <<"end_at">>, end_at, undefined)),
    case {StartAt, EndAt} of
        {undefined, _} ->
            {error, {missing_field, start_at}};
        {_, undefined} ->
            {error, {missing_field, end_at}};
        {_, _} ->
            try
                StartTs = elib_dt:rfc3339_to(StartAt),
                EndTs = elib_dt:rfc3339_to(EndAt),
                case StartTs < EndTs of
                    true -> ok;
                    false -> {error, {invalid_time_range, start_at, end_at}}
                end
            catch
                _:_ -> {error, invalid_datetime_format}
            end
    end.

-spec schedule_field(map(), binary(), atom(), term()) -> term().
schedule_field(Data, BinKey, AtomKey, Default) ->
    case maps:find(BinKey, Data) of
        {ok, Value} ->
            Value;
        error ->
            maps:get(AtomKey, Data, Default)
    end.

-spec normalize_datetime(term()) -> binary() | undefined.
normalize_datetime(undefined) ->
    undefined;
normalize_datetime(<<>>) ->
    undefined;
normalize_datetime(Value) when is_integer(Value), Value > 0 ->
    elib_dt:to_rfc3339(Value);
normalize_datetime(Value) when is_list(Value) ->
    normalize_datetime(ec_cnv:to_binary(Value));
normalize_datetime(Value) when is_binary(Value) ->
    case Value of
        <<>> ->
            undefined;
        _ ->
            elib_dt:to_rfc3339(Value)
    end;
normalize_datetime(_Value) ->
    undefined.

%% ===================================================================
%% EUnit tests
%% ===================================================================
