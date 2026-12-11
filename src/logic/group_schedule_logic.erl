-module(group_schedule_logic).
%% Stable group_collab schedule domain boundary.
%% HTTP adapters should call this module instead of repo internals.

%%%
% group_schedule 业务逻辑模块
% 提供群组日程的业务逻辑功能
%%%

-include("log.hrl").
-include("error_code.hrl").

%% 日程管理
-export([create_schedule/9]).
-export([update_schedule/7]).
-export([cancel_schedule/2]).
-export([cancel_schedule_with_tip/2]).
-export([get_schedule_detail/1]).
-export([get_schedule_detail/2]).
-export([list_group_schedules/3]).
-export([list_group_schedules/5]).
-export([list_group_schedules/6]).
-export([list_my_schedules/3]).
-export([list_my_schedules/5]).

%% 参与人管理
-export([confirm_participation/3]).

%% 提醒管理
-export([process_reminders/0]).

%% 查询辅助
-export([get_schedule_id_by_pk/1]).

%% F：消息历史读时为 groupSchedule 卡片注入实时状态（messaging_logic 消费）
-export([status_map/1]).
-export([enrich_history_messages/1]).

%% 数据转换

-define(MAX_PARTICIPANTS, 100).
-define(DEFAULT_REMIND_BEFORE, 15).

%% ===================================================================
%% 日志管理 API
%% ===================================================================

%% @doc 创建群组日程
-spec create_schedule(
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    binary(),
    binary(),
    integer(),
    [integer()]
) ->
    {ok, map()} | {error, term()}.
create_schedule(
    GroupId,
    CreatorId,
    Title,
    Description,
    Location,
    StartAt,
    EndAt,
    RemindBefore,
    ParticipantIds
) ->
    % 验证发起人是否为该群成员，防止对任意群创建骚扰日程
    case group_ds:is_member(CreatorId, GroupId) of
        false ->
            {error, not_group_member};
        true ->
            case validate_schedule_participants(GroupId, ParticipantIds) of
                ok ->
                    do_create_schedule(
                        GroupId,
                        CreatorId,
                        Title,
                        Description,
                        Location,
                        StartAt,
                        EndAt,
                        RemindBefore,
                        ParticipantIds
                    );
                {error, _} = Error ->
                    Error
            end
    end.

%% @doc 内部创建日程实现
do_create_schedule(
    GroupId,
    CreatorId,
    Title,
    Description,
    Location,
    StartAt,
    EndAt,
    RemindBefore,
    ParticipantIds
) ->
    % 生成 schedule_id
    ScheduleId = generate_schedule_id(),
    Now = elib_dt:now(),

    % 构建日程数据
    ScheduleData = #{
        group_id => GroupId,
        schedule_id => ScheduleId,
        title => Title,
        description => Description,
        location => Location,
        creator_id => CreatorId,
        start_at => StartAt,
        end_at => EndAt,
        remind_before => RemindBefore,
        status => 1,
        created_at => Now,
        updated_at => Now
    },

    % 插入日程
    case normalize_write_result(group_schedule_ds:insert_schedule(ScheduleData)) of
        {ok, _ScheduleDbId, #{<<"id">> := ScheduleDbId}} ->
            finish_created_schedule(ScheduleData, ScheduleDbId, ParticipantIds);
        {error, Reason} ->
            {error, Reason}
    end.

finish_created_schedule(Data, ScheduleDbId, ParticipantIds) ->
    ScheduleId = maps:get(schedule_id, Data),
    CreatorId = maps:get(creator_id, Data),
    Now = maps:get(created_at, Data),
    CreatorParticipant = #{
        schedule_id => ScheduleId,
        user_id => CreatorId,
        status => 1,
        created_at => Now,
        updated_at => Now
    },
    _ = group_schedule_ds:insert_participant(CreatorParticipant),
    insert_participants(ScheduleId, ParticipantIds, Now),
    schedule_reminders(
        ScheduleId,
        maps:get(start_at, Data),
        maps:get(remind_before, Data),
        ParticipantIds ++ [CreatorId]
    ),
    publish_created_schedule(Data, ScheduleDbId).

publish_created_schedule(Data, ScheduleDbId) ->
    GroupId = maps:get(group_id, Data),
    CreatorId = maps:get(creator_id, Data),
    ScheduleId = maps:get(schedule_id, Data),
    Title = maps:get(title, Data),
    Result = #{schedule_id => ScheduleId, id => ScheduleDbId},
    Payload = #{
        <<"id">> => integer_to_binary(ScheduleDbId),
        <<"group_id">> => integer_to_binary(GroupId),
        <<"title">> => Title,
        <<"content">> => Title,
        <<"start_time">> => maps:get(start_at, Data),
        %% H：与 start_time 并列携带结束时间（RFC3339，handler 已归一），
        %% 老客户端可据此渲染「已结束」，历史消息由 F 读时补全兜底。
        <<"end_time">> => maps:get(end_at, Data)
    },
    case
        group_collab_message_logic:publish(
            GroupId,
            CreatorId,
            <<"groupSchedule">>,
            ScheduleId,
            Payload
        )
    of
        {ok, Message} -> {ok, Result#{chat_message => Message}};
        {error, _} -> {ok, Result#{message_status => <<"failed">>}}
    end.

%% @doc 更新群组日程
-spec update_schedule(
    binary(),
    integer(),
    binary(),
    binary(),
    binary(),
    binary(),
    binary()
) -> ok | {error, term()}.
update_schedule(
    ScheduleId,
    CreatorId,
    Title,
    Description,
    Location,
    StartAt,
    EndAt
) ->
    case group_schedule_ds:find_by_schedule_id(ScheduleId) of
        {error, not_found} ->
            {error, not_found};
        M when map_size(M) =:= 0 ->
            {error, not_found};
        Schedule ->
            #{<<"creator_id">> := ScheduleCreatorId, <<"status">> := Status} = Schedule,
            % 验证权限
            case ScheduleCreatorId =:= CreatorId of
                false ->
                    {error, unauthorized};
                true ->
                    % 验证状态
                    case Status of
                        4 ->
                            {error, already_cancelled};
                        _ ->
                            do_update_schedule(
                                ScheduleId, Title, Description, Location, StartAt, EndAt
                            )
                    end
            end
    end.

%% @doc 内部更新日程实现
do_update_schedule(ScheduleId, Title, Description, Location, StartAt, EndAt) ->
    UpdateData = #{
        title => Title,
        description => Description,
        location => Location,
        start_at => StartAt,
        end_at => EndAt
    },

    case group_schedule_ds:find_by_schedule_id(ScheduleId) of
        #{<<"id">> := ScheduleDbId} ->
            case
                normalize_write_result(
                    group_schedule_ds:update_with_reminders(
                        ScheduleId, ScheduleDbId, UpdateData, StartAt
                    )
                )
            of
                {ok, 1} ->
                    ok;
                {error, Reason} ->
                    {error, Reason}
            end;
        _ ->
            {error, not_found}
    end.

%% @doc 取消群组日程
-spec cancel_schedule(binary(), integer()) -> ok | {error, term()}.
cancel_schedule(ScheduleId, CreatorId) ->
    case group_schedule_ds:find_by_schedule_id(ScheduleId) of
        {error, not_found} ->
            {error, not_found};
        M when map_size(M) =:= 0 ->
            {error, not_found};
        Schedule ->
            #{
                <<"creator_id">> := ScheduleCreatorId,
                <<"status">> := Status,
                <<"id">> := ScheduleDbId
            } = Schedule,
            % 验证权限
            case ScheduleCreatorId =:= CreatorId of
                false ->
                    {error, unauthorized};
                true ->
                    % 验证状态
                    case Status of
                        4 ->
                            {error, already_cancelled};
                        _ ->
                            case
                                normalize_write_result(
                                    group_schedule_ds:cancel_with_reminders(
                                        ScheduleId, ScheduleDbId
                                    )
                                )
                            of
                                {ok, 1} ->
                                    ok;
                                {error, Reason} ->
                                    {error, Reason}
                            end
                    end
            end
    end.

%% @doc 取消群组日程并尽力发布系统提示（G 方案 A）。
%% 取消语义与错误契约同 cancel_schedule/2（含 980 归档门归一），成功后追加
%% chat_message：复用 text + payload.system_tip=true（不新增 msg_type）。
%% 提示失败 fail-open：取消不受影响、响应缺省 chat_message；journal 熔断群
%% 结构性发不出为已知限制（与 E2EE 限制并列披露于 ws-protocol-contract.md）。
-spec cancel_schedule_with_tip(binary(), integer()) -> {ok, map()} | {error, term()}.
cancel_schedule_with_tip(ScheduleId, CreatorId) ->
    case group_schedule_ds:find_by_schedule_id(ScheduleId) of
        {error, not_found} ->
            {error, not_found};
        M when map_size(M) =:= 0 ->
            {error, not_found};
        #{<<"creator_id">> := ScheduleCreatorId, <<"status">> := Status} = Schedule ->
            %% 验证权限（与 cancel_schedule/2 同款）
            case ScheduleCreatorId =:= CreatorId of
                false ->
                    {error, unauthorized};
                true ->
                    case Status of
                        4 ->
                            {error, already_cancelled};
                        _ ->
                            do_cancel_schedule_with_tip(ScheduleId, Schedule)
                    end
            end
    end.

do_cancel_schedule_with_tip(ScheduleId, Schedule) ->
    case
        normalize_write_result(
            group_schedule_ds:cancel_with_reminders(ScheduleId, maps:get(<<"id">>, Schedule))
        )
    of
        {ok, 1} ->
            %% id 必须是十进制字符串：TSID 超出 JS 安全整数（既有 create 响应
            %% 的裸 integer id 属历史形态，新字段不复刻）
            Base = #{
                schedule_id => ScheduleId,
                id => integer_to_binary(maps:get(<<"id">>, Schedule))
            },
            TipResult =
                try publish_cancel_tip(Schedule) of
                    Tip -> {tip_ok, Tip}
                catch
                    %% G fail-open：提示链路任何异常不得打断已提交的取消
                    Class:Reason -> {tip_crash, {Class, Reason}}
                end,
            case TipResult of
                {tip_ok, undefined} ->
                    {ok, Base};
                {tip_ok, Message} when is_map(Message) ->
                    {ok, Base#{chat_message => Message}};
                {tip_crash, CrashReason} ->
                    ?WARN_LOG(
                        {schedule_cancel_tip_crashed, maps:get(<<"group_id">>, Schedule, 0),
                            ScheduleId, CrashReason}
                    ),
                    {ok, Base}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% 系统提示：复用 group_collab_message_logic（持久化/去重/禁言/推送策略全沿用）。
%% msg id 必须每次取消唯一：restore→cancel 再取消不能撞 staging UNIQUE。
publish_cancel_tip(Schedule) ->
    Gid = maps:get(<<"group_id">>, Schedule, 0),
    case is_integer(Gid) andalso Gid > 0 of
        false ->
            undefined;
        true ->
            CreatorId = maps:get(<<"creator_id">>, Schedule, 0),
            ScheduleId = maps:get(<<"schedule_id">>, Schedule),
            Title = maps:get(<<"title">>, Schedule, <<>>),
            Nickname =
                case user_ds:find_by_id(CreatorId, <<"nickname">>) of
                    #{<<"nickname">> := N} when N =/= <<>> -> N;
                    _ -> <<"群成员"/utf8>>
                end,
            Text = <<Nickname/binary, " 取消了日程「"/utf8, Title/binary, "」"/utf8>>,
            Payload = #{
                <<"text">> => Text,
                <<"system_tip">> => true,
                <<"schedule_id">> => ScheduleId
            },
            ResourceId =
                <<ScheduleId/binary, ":cancel:",
                    (integer_to_binary(elib_dt:millisecond()))/binary>>,
            case
                group_collab_message_logic:publish(Gid, CreatorId, <<"text">>, ResourceId, Payload)
            of
                {ok, Message} ->
                    Message;
                {error, Reason} ->
                    %% G 方案 A（尽力而为）：提示失败不影响取消，仅告警留证
                    ?WARN_LOG({schedule_cancel_tip_failed, Gid, ScheduleId, Reason}),
                    undefined
            end
    end.

%% @doc 获取日程详情（内部/管理端原语，不做群成员校验，调用方需自行鉴权）
-spec get_schedule_detail(binary()) -> {ok, map()} | {error, term()}.
get_schedule_detail(ScheduleId) ->
    case group_schedule_ds:find_by_schedule_id(ScheduleId) of
        {error, not_found} ->
            {error, schedule_not_found};
        Schedule ->
            case group_schedule_ds:list_participants(ScheduleId) of
                {ok, Participants} ->
                    {ok, Count} = group_schedule_ds:count_participants(ScheduleId),
                    {ok, #{
                        schedule => schedule_transfer(Schedule),
                        participants => [participant_transfer(P) || P <- Participants],
                        participant_count => Count
                    }};
                {error, Reason} ->
                    {error, Reason}
            end
    end.

%% @doc 获取日程详情（用户侧入口）
%% IDOR 防御：ViewerUid 必须是该日程所属群的成员，否则任意登录用户传任意
%% schedule_id 都能读取标题/地点/时间/完整参与人名单等内容。管理端
%% get_schedule_detail/1 保持不做该校验（由 adm_acl 权限门控收口）。
%% @param ScheduleId 日程ID
%% @param ViewerUid 查看者用户ID
-spec get_schedule_detail(binary(), integer()) -> {ok, map()} | {error, term()}.
get_schedule_detail(ScheduleId, ViewerUid) ->
    case get_schedule_detail(ScheduleId) of
        {ok, #{schedule := Schedule}} = Ok ->
            GroupId = maps:get(<<"group_id">>, Schedule, 0),
            case group_ds:is_member(ViewerUid, GroupId) of
                true -> Ok;
                false -> {error, unauthorized}
            end;
        {error, _} = Err ->
            Err
    end.

%% @doc 查询群组日程列表
-spec list_group_schedules(integer(), integer(), integer()) ->
    {ok, map()} | {error, term()}.
list_group_schedules(GroupId, Page, Size) ->
    list_group_schedules(GroupId, undefined, undefined, Page, Size).

%% @doc 查询群组日程列表（支持时间窗口，内部/管理端原语，不做群成员校验）
-spec list_group_schedules(
    integer(), binary() | undefined, binary() | undefined, integer(), integer()
) ->
    {ok, map()} | {error, term()}.
list_group_schedules(GroupId, StartAt, EndAt, Page, Size) ->
    case group_schedule_ds:list_by_group_id(GroupId, StartAt, EndAt, Page, Size) of
        {ok, List} ->
            {ok, Count} = group_schedule_ds:count_by_group_id(GroupId, StartAt, EndAt),
            {ok, #{
                list => [schedule_transfer(S) || S <- List],
                total => Count,
                page => Page,
                size => Size
            }};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 查询群组日程列表（用户侧入口，支持时间窗口）
%% IDOR 防御：ViewerUid 必须是 GroupId 的成员，否则任意登录用户传任意
%% group_id 都能分页拉取该群全部日程（含地点/时间）。管理端
%% list_group_schedules/5 保持不做该校验（由 adm_acl 权限门控收口）。
-spec list_group_schedules(
    integer(), integer(), binary() | undefined, binary() | undefined, integer(), integer()
) ->
    {ok, map()} | {error, term()}.
list_group_schedules(GroupId, ViewerUid, StartAt, EndAt, Page, Size) ->
    case group_ds:is_member(ViewerUid, GroupId) of
        false ->
            {error, unauthorized};
        true ->
            list_group_schedules(GroupId, StartAt, EndAt, Page, Size)
    end.

%% @doc 查询我的日程列表
-spec list_my_schedules(integer(), integer(), integer()) ->
    {ok, list(map())} | {error, term()}.
list_my_schedules(UserId, Page, Size) ->
    list_my_schedules(UserId, undefined, undefined, Page, Size).

%% @doc 查询我的日程列表（支持时间窗口）
-spec list_my_schedules(
    integer(), binary() | undefined, binary() | undefined, integer(), integer()
) ->
    {ok, list(map())} | {error, term()}.
list_my_schedules(UserId, StartAt, EndAt, Page, Size) ->
    case group_schedule_ds:list_by_user_id(UserId, StartAt, EndAt, Page, Size) of
        {ok, List} ->
            {ok, [schedule_transfer(S) || S <- List]};
        {error, Reason} ->
            {error, Reason}
    end.

%% ===================================================================
%% 参与人管理 API
%% ===================================================================

%% @doc 确认参与日程
-spec confirm_participation(binary(), integer(), boolean()) -> ok | {error, term()}.
confirm_participation(ScheduleId, UserId, Accept) ->
    case group_schedule_ds:find_by_schedule_id(ScheduleId) of
        {error, not_found} ->
            {error, schedule_not_found};
        {error, Reason} ->
            {error, Reason};
        Schedule when is_map(Schedule) ->
            GroupId = maps:get(<<"group_id">>, Schedule, maps:get(group_id, Schedule, 0)),
            ScheduleStatus = maps:get(<<"status">>, Schedule, maps:get(status, Schedule, 0)),
            confirm_schedule_member(
                ScheduleId, UserId, Accept, GroupId, ScheduleStatus
            )
    end.

confirm_schedule_member(_ScheduleId, _UserId, _Accept, _GroupId, 4) ->
    {error, schedule_cancelled};
confirm_schedule_member(_ScheduleId, _UserId, _Accept, GroupId, _Status) when GroupId =< 0 ->
    {error, invalid_schedule};
confirm_schedule_member(ScheduleId, UserId, Accept, GroupId, _Status) ->
    case group_ds:is_member(UserId, GroupId) of
        false -> {error, not_group_member};
        true -> update_schedule_participation(ScheduleId, UserId, Accept)
    end.

update_schedule_participation(ScheduleId, UserId, Accept) ->
    Status =
        case Accept of
            true -> 1;
            false -> 2
        end,
    case
        normalize_write_result(
            group_schedule_ds:update_participant_status(ScheduleId, UserId, Status)
        )
    of
        {ok, 1} -> ok;
        {ok, 0} -> {error, participant_not_found};
        {error, Reason} -> {error, Reason}
    end.

-spec validate_schedule_participants(integer(), [integer()]) -> ok | {error, term()}.
%% Bound the request before one membership lookup per participant.
validate_schedule_participants(_GroupId, ParticipantIds) when
    length(ParticipantIds) > ?MAX_PARTICIPANTS
->
    {error, too_many_participants};
validate_schedule_participants(GroupId, ParticipantIds) ->
    case
        lists:all(
            fun(Uid) ->
                is_integer(Uid) andalso Uid > 0 andalso group_ds:is_member(Uid, GroupId)
            end,
            ParticipantIds
        )
    of
        true -> ok;
        false -> {error, participant_not_group_member}
    end.

%% ===================================================================
%% 提醒管理 API
%% ===================================================================

%% @doc 处理待发送的提醒
-spec process_reminders() -> {ok, non_neg_integer()}.
process_reminders() ->
    case group_schedule_ds:list_pending_reminds() of
        {ok, []} ->
            {ok, 0};
        {ok, Reminds} ->
            Count = process_remind_list(Reminds, 0),
            {ok, Count}
    end.

%% @doc 处理提醒列表
%% T7 归档副作用门控：发送提醒通知（msg_s2c 推送 = 对外副作用）之前先经
%% workspace_guard:write_tx_or_skip 判定归档状态（{group_schedule_remind, Id}
%% → schedule → group → workspace 行锁线性化）——归档后零提醒推送泄漏
%% （不发送、不标记，提醒保持待发，恢复工作区后续跑）；active/personal
%% 照常发送并标记。
process_remind_list([], Acc) ->
    Acc;
process_remind_list([Remind | Rest], Acc) ->
    #{
        <<"id">> := RemindId,
        <<"schedule_id">> := ScheduleId,
        <<"user_id">> := UserId
    } = Remind,

    case group_schedule_ds:dispatch_remind(RemindId, ScheduleId, UserId) of
        {written, sent} ->
            process_remind_list(Rest, Acc + 1);
        {error, {after_commit_failed, {written, sent}, Failures}} ->
            %% The durable row has committed; the worker can recover delivery.
            ?WARN_LOG({schedule_remind_after_commit_failed, Failures}),
            process_remind_list(Rest, Acc + 1);
        {error, Reason} ->
            ?WARN_LOG({schedule_remind_delivery_failed, Reason}),
            process_remind_list(Rest, Acc);
        _ ->
            process_remind_list(Rest, Acc)
    end.

%% @doc 安排提醒
-spec schedule_reminders(binary(), binary(), integer() | undefined, [integer()]) -> ok.
schedule_reminders(ScheduleId, StartAt, RemindBefore, UserIds) ->
    case RemindBefore of
        undefined ->
            ok;
        0 ->
            ok;
        _ ->
            NowTs = elib_dt:rfc3339_to(elib_dt:now()),
            StartTs = elib_dt:rfc3339_to(StartAt),
            RemindTs = StartTs - (RemindBefore * 60 * 1000),

            % 只为未来的日程创建提醒
            case is_integer(NowTs) andalso RemindTs > NowTs of
                true ->
                    RemindAt = elib_dt:to_rfc3339(RemindTs),
                    create_remind_records(ScheduleId, UserIds, RemindAt);
                false ->
                    ok
            end
    end.

%% @doc 创建提醒记录
create_remind_records(_ScheduleId, [], _RemindAt) ->
    ok;
create_remind_records(ScheduleId, [UserId | Rest], RemindAt) ->
    RemindData = #{
        schedule_id => ScheduleId,
        user_id => UserId,
        remind_at => RemindAt,
        is_sent => false
    },
    _ = group_schedule_ds:insert_remind(RemindData),
    create_remind_records(ScheduleId, Rest, RemindAt).

%% @doc 根据数据库主键 ID 查询日程的对外 schedule_id 字段
%% 用于将数字主键（客户端可能传入）转换为标准 schedule_id（sched_xxx 格式）
-spec get_schedule_id_by_pk(integer()) -> #{binary() => binary()} | undefined | {error, term()}.
get_schedule_id_by_pk(Id) ->
    group_schedule_ds:find_by_id(Id, <<"schedule_id">>).

%% ===================================================================
%% 内部辅助函数
%% ===================================================================

%% @doc T7 归档写守卫：DS 写事务返回的稳定错误 {error, {980, Msg}} 归一为
%% 既有契约 {error, ?ERR_WORKSPACE_ARCHIVED}（handler 按 980 识别），
%% 其余结果原样透传。
normalize_write_result({error, {?ERR_WORKSPACE_ARCHIVED, _Msg}}) ->
    {error, ?ERR_WORKSPACE_ARCHIVED};
normalize_write_result(Other) ->
    Other.

%% @doc 插入参与人列表
insert_participants(_ScheduleId, [], _Now) ->
    ok;
insert_participants(ScheduleId, [UserId | Rest], Now) ->
    ParticipantData = #{
        schedule_id => ScheduleId,
        user_id => UserId,
        % 待确认
        status => 0,
        created_at => Now,
        updated_at => Now
    },
    _ = group_schedule_ds:insert_participant(ParticipantData),
    insert_participants(ScheduleId, Rest, Now).

%% @doc 生成日程ID
generate_schedule_id() ->
    Timestamp = elib_dt:timestamp(),
    Random = crypto:strong_rand_bytes(8),
    Hash = crypto:hash(md5, <<Timestamp:64, Random/binary>>),
    <<"sched_", (binary:encode_hex(Hash))/binary>>.

%% @doc 转换日程数据
schedule_transfer(Schedule) ->
    maps:remove(<<"updated_at">>, Schedule).

%% ===================================================================
%% F：消息历史读时 groupSchedule 实时状态注入
%% ===================================================================

%% @doc 批量取日程实时状态：#{PK => #{schedule_status, end_time,
%% schedule_updated_at}}。DS 失败归一空表（fail-open：可选字段不得
%% 打断历史读取，历史快照语义仍由消息 payload 保留）。
-spec status_map([integer()]) -> #{integer() => map()}.
status_map([]) ->
    #{};
status_map(Ids) ->
    case group_schedule_ds:status_by_ids(lists:usort(Ids)) of
        {ok, Rows} ->
            maps:from_list([
                {maps:get(<<"id">>, R), #{
                    <<"schedule_status">> => maps:get(<<"status">>, R, 1),
                    <<"end_time">> => schedule_time_out(maps:get(<<"end_at">>, R, null)),
                    <<"schedule_updated_at">> =>
                        schedule_time_out(maps:get(<<"updated_at">>, R, null))
                }}
             || R <- Rows
            ]);
        {error, _} ->
            #{}
    end.

%% @doc 消息历史读时补全：对 msg_type=groupSchedule 的已编码消息按 payload.id
%% 合并实时 schedule_status/end_time/schedule_updated_at（读时值覆盖快照）。
%% 任何异常一律原样返回（fail-open）；硬约束：字段名必须是 schedule_status
%% ——payload 展开会覆盖 App metadata 的消息状态，禁用 status。
-spec enrich_history_messages([map()]) -> [map()].
enrich_history_messages(Messages) ->
    Ids = [
        Pk
     || #{<<"msg_type">> := <<"groupSchedule">>, <<"payload">> := P} <- Messages,
        is_map(P),
        {ok, Pk} <- [schedule_pk(P)]
    ],
    case Ids of
        [] ->
            Messages;
        _ ->
            try status_map(Ids) of
                Map when map_size(Map) =:= 0 -> Messages;
                Map -> [merge_schedule_status(M, Map) || M <- Messages]
            catch
                _:_ -> Messages
            end
    end.

%% 历史行 payload 形态有二（2026-12-11 动态冒烟实证）：
%%   1) msg_c2g 直读行：裸业务 payload（payload.id = 日程 PK 十进制字符串）；
%%   2) msg_store 归档行：chat_message 信封（外层 id = gc_ 消息 id、type=C2G，
%%      业务 payload 内嵌二级 payload）——App archiveRowToOfflineShape 会解
%%      信封取内嵌层，故 PK 定位与注入都必须落在业务 payload 所在层。
schedule_pk(P) when is_map(P) ->
    case schedule_locate(P) of
        {_, {ok, Pk}} -> {ok, Pk};
        _ -> error
    end;
schedule_pk(_) ->
    error.

%% 返回 {业务payload所在层, PK解析结果}：裸行=（自身, pk）；信封行=（内嵌层, pk）
schedule_locate(P) when is_map(P) ->
    case pk_of(P) of
        {ok, _} = Ok ->
            {P, Ok};
        error ->
            case maps:get(<<"payload">>, P, undefined) of
                Inner when is_map(Inner) ->
                    {Inner, pk_of(Inner)};
                _ ->
                    {undefined, error}
            end
    end;
schedule_locate(_) ->
    {undefined, error}.

pk_of(#{<<"id">> := Id}) when is_binary(Id) ->
    try
        {ok, binary_to_integer(Id)}
    catch
        _:_ -> error
    end;
pk_of(_) ->
    error.

merge_schedule_status(#{<<"msg_type">> := <<"groupSchedule">>, <<"payload">> := P} = M, Map) when
    is_map(P)
->
    case schedule_locate(P) of
        {Target, {ok, Pk}} when is_map(Target) ->
            case maps:get(Pk, Map, undefined) of
                undefined ->
                    M;
                Extra when Target =:= P ->
                    M#{<<"payload">> := maps:merge(P, Extra)};
                Extra ->
                    %% 信封行：注入内嵌业务 payload 层（与 App 解信封后一致）
                    M#{<<"payload">> := P#{<<"payload">> := maps:merge(Target, Extra)}}
            end;
        _ ->
            M
    end;
merge_schedule_status(M, _) ->
    M.

%% epgsql_codec_rfc3339_bin 在全部 config 下把 timestamptz 解码为 RFC3339
%% binary；null 透传；其余形态（元组等，测试/裸驱动）防御转换。
schedule_time_out(null) ->
    null;
schedule_time_out(V) when is_binary(V) ->
    V;
schedule_time_out(V) ->
    try
        elib_dt:to_rfc3339(elib_dt:rfc3339_to(V))
    catch
        _:_ -> null
    end.

%% @doc 转换参与人数据
participant_transfer(Participant) ->
    Participant.
