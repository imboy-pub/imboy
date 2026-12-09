-module(group_task_logic).
%% Stable group_collab task domain boundary.
%% HTTP adapters should call this module instead of repo internals.
%%%
% 群作业业务逻辑模块
% Group task business logic module
%%%

%% 创建作业
-export([create/4, finish_creation/5]).
%% 更新作业
-export([update/3]).
%% 分配作业
-export([assign/3]).
%% 提交作业
-export([submit/3]).
%% 批改作业
-export([review/3]).
-export([review_as_admin/3]).
%% 查询作业详情（内部/管理端原语，不做群成员校验，调用方需自行鉴权）
-export([detail/1]).
%% 查询作业详情（用户侧：额外校验 ViewerUid 为该作业所属群成员）
-export([detail/2]).
%% 查询群作业列表（内部/管理端原语，不做群成员校验）
-export([list/3]).
-export([list/5]).
%% 查询群作业列表（用户侧：额外校验 ViewerUid 为该群成员）
-export([list/6]).
%% 用户侧列表附带查看者提交概要（my_assignment）
-export([decorate_viewer_assignments/2]).
%% 查询我的作业
-export([my_tasks/3]).
-export([my_tasks/4]).
%% 查询待批改作业（内部/管理端原语，不做创建者校验）
-export([pending_review/3]).
%% 查询待批改作业（用户侧：额外校验 ReviewerId 为该作业创建者）
-export([pending_review/4]).
%% 按对外 task_uid（binary）验证并返回 task_uid
-export([task_uid_by_task_id/1]).
%% 按内部主键查询并返回 task_uid
-export([task_uid_by_id/1]).

-include_lib("eunit/include/eunit.hrl").
-include("log.hrl").
-include_lib("kernel/include/logger.hrl").
-include("error_code.hrl").
-include("common.hrl").

%% ===================================================================
%% API Functions
%% ===================================================================

%% @doc 创建群作业
%% @param GroupId 群组ID
%% @param CreatorId 创建者ID
%% @param Title 作业标题
%% @param Data 作业数据（description, deadline, attachment等）
%% @return {ok, TaskId} | {error, Reason}
-spec create(integer(), integer(), binary(), map()) -> {ok, integer()} | {error, binary()}.
create(GroupId, CreatorId, Title, Data) when
    is_integer(GroupId),
    GroupId > 0,
    is_integer(CreatorId),
    CreatorId > 0,
    is_binary(Title),
    byte_size(Title) > 0
->
    %% IDOR 防御：创建者必须是该群成员，防止对任意群创建作业
    case group_ds:is_member(CreatorId, GroupId) of
        false ->
            {error, imboy_error:error_msg(?ERR_TASK_PERMISSION_DENIED),
                ?ERR_TASK_PERMISSION_DENIED};
        true ->
            % 生成唯一的作业对外 ID（binary，对齐表列 task_id varchar(40)
            % 与 repo is_binary 校验契约）。此前用整数相加生成 → repo guard
            % 不匹配落 invalid_param，创建作业 100% 失败（2026-07-14 生产
            % 坐实，group_task 表 0 行）。
            TaskId = elib_id:gen(<<"task">>),
            TaskData = #{
                group_id => GroupId,
                task_id => TaskId,
                title => Title,
                creator_id => CreatorId
            },
            TaskData2 = maps:merge(TaskData, Data),
            case group_task_ds:insert_task(TaskData2) of
                {ok, Id, _} ->
                    {ok, Id};
                {error, {?ERR_WORKSPACE_ARCHIVED, _Msg}} ->
                    %% T7 归档写守卫：稳定错误码 980 透传（不吞成 500）
                    archived_error();
                {error, {missing_field, _Field}} ->
                    {error, imboy_error:error_msg(?ERR_TASK_TITLE_REQUIRED),
                        ?ERR_TASK_TITLE_REQUIRED};
                {error, Reason} ->
                    %% 原始内部错误（DB/约束 term）仅写服务端日志，不外泄给客户端
                    _ = ?ERROR_LOG({group_task_create_db_error, Reason}),
                    {error, imboy_error:error_msg(?ERR_INTERNAL_SERVER_ERROR),
                        ?ERR_INTERNAL_SERVER_ERROR}
            end
    end;
create(_GroupId, _CreatorId, Title, _Data) when is_binary(Title), byte_size(Title) =:= 0 ->
    {error, imboy_error:error_msg(?ERR_TASK_TITLE_REQUIRED), ?ERR_TASK_TITLE_REQUIRED};
create(_GroupId, _CreatorId, _Title, _Data) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 更新群作业
%% @param TaskId 作业ID
%% @param CreatorId 创建者ID
%% @param Data 要更新的数据
%% @return ok | {error, Reason}
-spec update(integer(), integer(), map()) -> ok | {error, binary()}.
update(TaskId, CreatorId, Data) when
    is_integer(TaskId),
    TaskId > 0,
    is_integer(CreatorId),
    CreatorId > 0
->
    case group_task_ds:find_by_id(TaskId) of
        {ok, Task} ->
            CreatorId2 = maps:get(<<"creator_id">>, Task, 0),
            Status = maps:get(<<"status">>, Task, 1),
            case CreatorId2 of
                CreatorId ->
                    case Status of
                        3 ->
                            {error, <<"作业已截止，无法修改"/utf8>>, ?ERR_TASK_DEADLINE_PASSED};
                        _ ->
                            UpdateData = normalize_update_data(Data),
                            case maps:size(UpdateData) of
                                0 ->
                                    {error, <<"没有要更新的字段"/utf8>>, ?ERR_BAD_REQUEST};
                                _ ->
                                    %% T7 归档写守卫：更新结果必须检查
                                    %%（原 `_ =` 吞错会把 980 吞成假成功）
                                    case group_task_ds:update_task(TaskId, UpdateData) of
                                        {ok, _} ->
                                            ok;
                                        {error, {?ERR_WORKSPACE_ARCHIVED, _Msg}} ->
                                            archived_error();
                                        {error, Reason} ->
                                            _ = ?ERROR_LOG({group_task_update_db_error, Reason}),
                                            {error,
                                                imboy_error:error_msg(?ERR_INTERNAL_SERVER_ERROR),
                                                ?ERR_INTERNAL_SERVER_ERROR}
                                    end
                            end
                    end;
                _ ->
                    {error, imboy_error:error_msg(?ERR_TASK_PERMISSION_DENIED),
                        ?ERR_TASK_PERMISSION_DENIED}
            end;
        {error, not_found} ->
            {error, imboy_error:error_msg(?ERR_TASK_NOT_FOUND), ?ERR_TASK_NOT_FOUND}
    end;
update(_TaskId, _CreatorId, _Data) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% 老版本未指定执行人时没有生成任何分配。仅空分配作业默认面向当前群成员；
%% 已有明确分配的作业不扩大范围，非群成员也不得借此领取作业。
submit_assignment(Task, TaskId, UserId) ->
    Gid = maps:get(<<"group_id">>, Task, 0),
    case group_ds:is_member(UserId, Gid) of
        false ->
            {error, not_found};
        true ->
            case group_task_ds:assignment_find_by_task_and_user(TaskId, UserId) of
                {error, not_found} -> default_assignment(Gid, TaskId, UserId);
                {error, _} -> assignment_failure();
                Result -> Result
            end
    end.

default_assignment(Gid, TaskId, UserId) ->
    case group_task_ds:assignment_list_by_task_id(TaskId, 1, 1) of
        {ok, []} ->
            case assign_users(TaskId, group_ds:member_uids(Gid)) of
                ok -> group_task_ds:assignment_find_by_task_and_user(TaskId, UserId);
                {error, Msg, Code} -> {error, Msg, Code}
            end;
        {ok, [_ | _]} ->
            {error, not_found};
        _ ->
            assignment_failure()
    end.

assignment_failure() ->
    {error, imboy_error:error_msg(?ERR_INTERNAL_SERVER_ERROR), ?ERR_INTERNAL_SERVER_ERROR}.

%% @doc 分配作业给成员
%% @param TaskId 作业ID
%% @param UserIds 用户ID列表
%% @return ok | {error, Reason}
-spec assign(integer(), [integer()], integer()) ->
    ok | {error, binary(), integer()}.
assign(TaskId, UserIds, CurrentUid) when
    is_integer(TaskId), TaskId > 0, is_list(UserIds), is_integer(CurrentUid), CurrentUid > 0
->
    case length(UserIds) of
        0 ->
            {error, <<"成员列表不能为空"/utf8>>, ?ERR_BAD_REQUEST};
        _ ->
            case group_task_ds:find_by_id(TaskId) of
                {ok, Task} ->
                    CreatorId = maps:get(<<"creator_id">>, Task, 0),
                    case CreatorId of
                        CurrentUid ->
                            GroupId = maps:get(<<"group_id">>, Task, 0),
                            case validate_assignees(GroupId, UserIds) of
                                ok ->
                                    TaskIdStr = maps:get(<<"task_id">>, Task, <<>>),
                                    % 批量插入作业分配（T7：逐条检查结果，归档 980 fail-fast）
                                    assign_users(TaskIdStr, UserIds);
                                {error, _} ->
                                    {error, imboy_error:error_msg(?ERR_TASK_PERMISSION_DENIED),
                                        ?ERR_TASK_PERMISSION_DENIED}
                            end;
                        _ ->
                            {error, imboy_error:error_msg(?ERR_TASK_PERMISSION_DENIED),
                                ?ERR_TASK_PERMISSION_DENIED}
                    end;
                {error, not_found} ->
                    {error, imboy_error:error_msg(?ERR_TASK_NOT_FOUND), ?ERR_TASK_NOT_FOUND}
            end
    end;
assign(_TaskId, _UserIds, _CurrentUid) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

-spec validate_assignees(integer(), [integer()]) -> ok | {error, term()}.
validate_assignees(GroupId, UserIds) when is_integer(GroupId), GroupId > 0 ->
    case lists:all(
        fun(Uid) -> is_integer(Uid) andalso Uid > 0 andalso group_ds:is_member(Uid, GroupId) end,
        UserIds
    ) of
        true -> ok;
        false -> {error, assignee_not_group_member}
    end;
validate_assignees(_GroupId, _UserIds) ->
    {error, invalid_group_id}.

%% @doc 提交作业
%% @param TaskId 作业唯一标识
%% @param UserId 用户ID
%% @param Data 提交数据（content, attachment）
%% @return ok | {error, Reason}
-spec submit(binary(), integer(), map()) -> ok | {error, binary()}.
submit(TaskId, UserId, Data) when
    is_binary(TaskId),
    byte_size(TaskId) > 0,
    is_integer(UserId),
    UserId > 0
->
    % 检查作业是否存在且未过期
    case group_task_ds:find_by_task_id(TaskId) of
        {ok, Task} ->
            Deadline = maps:get(<<"deadline">>, Task, undefined),
            case check_deadline(Deadline) of
                true ->
                    {error, imboy_error:error_msg(?ERR_TASK_DEADLINE_PASSED),
                        ?ERR_TASK_DEADLINE_PASSED};
                false ->
                    % 检查作业分配是否存在
                    case submit_assignment(Task, TaskId, UserId) of
                        {ok, Assignment} ->
                            Status = maps:get(<<"status">>, Assignment, 0),
                            case Status of
                                2 ->
                                    {error, imboy_error:error_msg(?ERR_TASK_ALREADY_SUBMITTED),
                                        ?ERR_TASK_ALREADY_SUBMITTED};
                                3 ->
                                    {error, imboy_error:error_msg(?ERR_TASK_ALREADY_REVIEWED),
                                        ?ERR_TASK_ALREADY_REVIEWED};
                                _ ->
                                    AssignmentId = maps:get(<<"id">>, Assignment),
                                    Now = elib_dt:now(),
                                    SubmitData = #{
                                        status => 2,
                                        submitted_at => Now
                                    },
                                    SubmitData2 = maps:merge(SubmitData, Data),
                                    %% T7 归档写守卫：提交结果必须检查
                                    %%（原 `_ =` 吞错会把 980 吞成假成功）
                                    case
                                        group_task_ds:assignment_update(
                                            AssignmentId, SubmitData2
                                        )
                                    of
                                        {ok, _} ->
                                            ok;
                                        {error, {?ERR_WORKSPACE_ARCHIVED, _Msg}} ->
                                            archived_error();
                                        {error, Reason} ->
                                            _ = ?ERROR_LOG({task_submit_db_error, Reason}),
                                            {error,
                                                imboy_error:error_msg(
                                                    ?ERR_INTERNAL_SERVER_ERROR
                                                ),
                                                ?ERR_INTERNAL_SERVER_ERROR}
                                    end
                            end;
                        {error, not_found} ->
                            {error, imboy_error:error_msg(?ERR_TASK_ASSIGNMENT_NOT_FOUND),
                                ?ERR_TASK_ASSIGNMENT_NOT_FOUND};
                        {error, Msg, Code} ->
                            {error, Msg, Code}
                    end
            end;
        {error, not_found} ->
            {error, imboy_error:error_msg(?ERR_TASK_NOT_FOUND), ?ERR_TASK_NOT_FOUND}
    end;
submit(_TaskId, _UserId, _Data) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 批改作业
%% @param AssignmentId 作业分配ID
%% @param ReviewerId 批改人ID
%% @param Data 批改数据（score, comment）
%% @return ok | {error, Reason}
-spec review(integer(), integer(), map()) -> ok | {error, binary()}.
review(AssignmentId, ReviewerId, Data) when
    is_integer(AssignmentId),
    AssignmentId > 0,
    is_integer(ReviewerId),
    ReviewerId > 0
->
    case group_task_ds:assignment_find_by_id(AssignmentId) of
        {ok, Assignment} ->
            TaskIdStr = maps:get(<<"task_id">>, Assignment, <<>>),
            case ensure_task_creator(TaskIdStr, ReviewerId) of
                {error, _Msg, _Code} = Err ->
                    Err;
                ok ->
                    Status = maps:get(<<"status">>, Assignment, 0),
                    case Status of
                        2 ->
                            Now = elib_dt:now(),
                            ReviewData = #{
                                status => 3,
                                reviewed_by => ReviewerId,
                                reviewed_at => Now
                            },
                            ReviewData2 = maps:merge(ReviewData, Data),
                            %% T7 归档写守卫：批改结果必须检查（原 `_ =` 吞错）
                            case group_task_ds:assignment_update(AssignmentId, ReviewData2) of
                                {ok, _} ->
                                    ok;
                                {error, {?ERR_WORKSPACE_ARCHIVED, _Msg}} ->
                                    archived_error();
                                {error, Reason} ->
                                    _ = ?ERROR_LOG({task_review_db_error, Reason}),
                                    {error, imboy_error:error_msg(?ERR_INTERNAL_SERVER_ERROR),
                                        ?ERR_INTERNAL_SERVER_ERROR}
                            end;
                        3 ->
                            {error, imboy_error:error_msg(?ERR_TASK_ALREADY_REVIEWED),
                                ?ERR_TASK_ALREADY_REVIEWED};
                        _ ->
                            {error, <<"作业未提交，无法批改"/utf8>>, ?ERR_BAD_REQUEST}
                    end
            end;
        {error, not_found} ->
            {error, imboy_error:error_msg(?ERR_TASK_ASSIGNMENT_NOT_FOUND),
                ?ERR_TASK_ASSIGNMENT_NOT_FOUND}
    end;
review(_AssignmentId, _ReviewerId, _Data) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 批改作业（管理端入口）
%% 权限由 adm 层 RBAC（groups:task:review）把关；管理员 adm_user_id 与
%% 用户侧 creator_id 分属两个 ID 空间，不做创建者归属校验。
%% @param AssignmentId 分配主键
%% @param ReviewerId 管理员 adm_user_id（记入 reviewed_by 审计字段）
%% @param Data 批改数据（score, comment）
%% @return ok | {error, Msg, Code}
-spec review_as_admin(integer(), integer(), map()) -> ok | {error, binary(), integer()}.
review_as_admin(AssignmentId, ReviewerId, Data) when
    is_integer(AssignmentId),
    AssignmentId > 0,
    is_integer(ReviewerId),
    ReviewerId > 0
->
    case group_task_ds:assignment_find_by_id(AssignmentId) of
        {ok, Assignment} ->
            Status = maps:get(<<"status">>, Assignment, 0),
            case Status of
                2 ->
                    Now = elib_dt:now(),
                    ReviewData = #{
                        status => 3,
                        reviewed_by => ReviewerId,
                        reviewed_at => Now
                    },
                    ReviewData2 = maps:merge(ReviewData, Data),
                    %% T7 归档写守卫：批改结果必须检查（原 `_ =` 吞错）
                    case group_task_ds:assignment_update(AssignmentId, ReviewData2) of
                        {ok, _} ->
                            ok;
                        {error, {?ERR_WORKSPACE_ARCHIVED, _Msg}} ->
                            archived_error();
                        {error, Reason} ->
                            _ = ?ERROR_LOG({task_review_as_admin_db_error, Reason}),
                            {error, imboy_error:error_msg(?ERR_INTERNAL_SERVER_ERROR),
                                ?ERR_INTERNAL_SERVER_ERROR}
                    end;
                3 ->
                    {error, imboy_error:error_msg(?ERR_TASK_ALREADY_REVIEWED),
                        ?ERR_TASK_ALREADY_REVIEWED};
                _ ->
                    {error, <<"作业未提交，无法批改"/utf8>>, ?ERR_BAD_REQUEST}
            end;
        {error, not_found} ->
            {error, imboy_error:error_msg(?ERR_TASK_ASSIGNMENT_NOT_FOUND),
                ?ERR_TASK_ASSIGNMENT_NOT_FOUND}
    end;
review_as_admin(_AssignmentId, _ReviewerId, _Data) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 查询作业详情
%% @param TaskId 作业ID
%% @return {ok, Task} | {error, Reason}
-spec detail(integer()) -> {ok, map()} | {error, binary(), integer()}.
detail(TaskId) when is_integer(TaskId), TaskId > 0 ->
    case group_task_ds:find_by_id(TaskId) of
        {ok, Task} ->
            {ok, Task};
        {error, not_found} ->
            {error, imboy_error:error_msg(?ERR_TASK_NOT_FOUND), ?ERR_TASK_NOT_FOUND}
    end;
detail(_TaskId) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 查询作业详情（用户侧入口）
%% IDOR 防御：ViewerUid 必须是该作业所属群的成员，否则任意登录用户传任意
%% task_id 都能读取跨群的作业标题/描述/附件等内容。
%% @param TaskId 作业ID
%% @param ViewerUid 查看者用户ID
%% @return {ok, Task} | {error, Reason}
-spec detail(integer(), integer()) -> {ok, map()} | {error, binary(), integer()}.
detail(TaskId, ViewerUid) when
    is_integer(TaskId), TaskId > 0, is_integer(ViewerUid), ViewerUid > 0
->
    case detail(TaskId) of
        {ok, Task} ->
            GroupId = maps:get(<<"group_id">>, Task, 0),
            case group_ds:is_member(ViewerUid, GroupId) of
                true ->
                    viewer_assignment(Task, ViewerUid);
                false ->
                    {error, imboy_error:error_msg(?ERR_TASK_PERMISSION_DENIED),
                        ?ERR_TASK_PERMISSION_DENIED}
            end;
        {error, _Msg, _Code} = Err ->
            Err
    end;
detail(_TaskId, _ViewerUid) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

viewer_assignment(Task, ViewerUid) ->
    TaskId = maps:get(<<"task_id">>, Task),
    case group_task_ds:assignment_find_by_task_and_user(TaskId, ViewerUid) of
        {ok, Assignment} ->
            {ok, Task#{<<"my_assignment">> => Assignment}};
        {error, not_found} ->
            {ok, Task#{<<"my_assignment">> => null}};
        {error, _} ->
            {error, imboy_error:error_msg(?ERR_INTERNAL_SERVER_ERROR), ?ERR_INTERNAL_SERVER_ERROR}
    end.

%% @doc 用户侧列表：为每个作业附带查看者的提交概要（my_assignment）。
%% 与 detail/2 的 my_assignment 同 key 同结构（完整 assignment 行或 null），
%% 前端列表/详情的归一化逻辑共用。页大小 ≤100，逐条点查走
%% assignment(task_id, user_id) 索引；列表页若成为瓶颈再升级为批量 IN 查询。
-spec decorate_viewer_assignments([map()], integer()) -> [map()].
decorate_viewer_assignments(Tasks, ViewerUid) when
    is_list(Tasks), is_integer(ViewerUid), ViewerUid > 0
->
    [decorate_viewer_assignment(Task, ViewerUid) || Task <- Tasks];
decorate_viewer_assignments(Tasks, _ViewerUid) when is_list(Tasks) ->
    Tasks.

decorate_viewer_assignment(Task, ViewerUid) ->
    case maps:get(<<"task_id">>, Task, undefined) of
        TaskUid when is_binary(TaskUid), byte_size(TaskUid) > 0 ->
            case group_task_ds:assignment_find_by_task_and_user(TaskUid, ViewerUid) of
                {ok, Assignment} ->
                    Task#{<<"my_assignment">> => Assignment};
                {error, not_found} ->
                    Task#{<<"my_assignment">> => null};
                {error, _Reason} ->
                    %% 单条概要查询失败不阻塞整个列表：降级为"未提交"
                    Task#{<<"my_assignment">> => null}
            end;
        _Other ->
            Task#{<<"my_assignment">> => null}
    end.

%% @doc 查询群作业列表
%% @param GroupId 群组ID
%% @param Page 页码
%% @param Size 每页数量
%% @return {ok, List} | {error, Reason}
-spec list(integer(), integer(), integer()) -> {ok, [map()]} | {error, binary()}.
list(GroupId, Page, Size) when
    is_integer(GroupId),
    GroupId > 0,
    is_integer(Page),
    Page > 0,
    is_integer(Size),
    Size > 0,
    Size =< 100
->
    list(GroupId, undefined, undefined, Page, Size);
list(_GroupId, _Page, _Size) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 查询群作业列表（支持状态与执行人筛选）
%% @param GroupId 群组ID
%% @param Status 状态（undefined/0/1/2/3）
%% @param AssigneeId 执行人ID（undefined 表示群全量视角）
%% @param Page 页码
%% @param Size 每页数量
%% @return {ok, List} | {error, Reason}
-spec list(integer(), integer() | undefined, integer() | undefined, integer(), integer()) ->
    {ok, [map()]} | {error, binary()}.
list(GroupId, Status, AssigneeId, Page, Size) when
    is_integer(GroupId),
    GroupId > 0,
    is_integer(Page),
    Page > 0,
    is_integer(Size),
    Size > 0,
    Size =< 100
->
    case AssigneeId of
        undefined ->
            case Status of
                undefined ->
                    group_task_ds:list_by_group_id(GroupId, Page, Size);
                S when is_integer(S), S >= 1, S =< 3 ->
                    group_task_ds:list_by_group_id(GroupId, S, Page, Size);
                _ ->
                    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}
            end;
        A when is_integer(A), A > 0 ->
            case Status of
                undefined ->
                    group_task_ds:list_by_group_and_user(GroupId, A, Page, Size);
                S when is_integer(S), S >= 0, S =< 3 ->
                    group_task_ds:list_by_group_and_user(GroupId, A, S, Page, Size);
                _ ->
                    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}
            end;
        _ ->
            {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}
    end;
list(_GroupId, _Status, _AssigneeId, _Page, _Size) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 查询群作业列表（用户侧入口，支持状态与执行人筛选）
%% IDOR 防御：ViewerUid 必须是 GroupId 的成员，否则任意登录用户传任意
%% group_id 都能分页拉取该群全部作业列表（含标题/描述/状态）。
%% @param GroupId 群组ID
%% @param ViewerUid 查看者用户ID
%% @param Status 状态（undefined/0/1/2/3）
%% @param AssigneeId 执行人ID（undefined 表示群全量视角）
%% @param Page 页码
%% @param Size 每页数量
-spec list(
    integer(), integer(), integer() | undefined, integer() | undefined, integer(), integer()
) ->
    {ok, [map()]} | {error, binary()}.
list(GroupId, ViewerUid, Status, AssigneeId, Page, Size) when
    is_integer(GroupId), GroupId > 0, is_integer(ViewerUid), ViewerUid > 0
->
    case group_ds:is_member(ViewerUid, GroupId) of
        false ->
            {error, imboy_error:error_msg(?ERR_TASK_PERMISSION_DENIED),
                ?ERR_TASK_PERMISSION_DENIED};
        true ->
            case list(GroupId, Status, AssigneeId, Page, Size) of
                {ok, Tasks} ->
                    {ok, decorate_viewer_assignments(Tasks, ViewerUid)};
                Error ->
                    Error
            end
    end;
list(_GroupId, _ViewerUid, _Status, _AssigneeId, _Page, _Size) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 查询我的作业
%% @param UserId 用户ID
%% @param Page 页码
%% @param Size 每页数量
%% @return {ok, List} | {error, Reason}
-spec my_tasks(integer(), integer(), integer()) -> {ok, [map()]} | {error, binary()}.
my_tasks(UserId, Page, Size) when
    is_integer(UserId),
    UserId > 0,
    is_integer(Page),
    Page > 0,
    is_integer(Size),
    Size > 0,
    Size =< 100
->
    my_tasks(UserId, undefined, Page, Size);
my_tasks(_UserId, _Page, _Size) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 查询我的作业（支持状态筛选）
%% @param Status 状态（undefined/0/1/2/3）
-spec my_tasks(integer(), integer() | undefined, integer(), integer()) ->
    {ok, [map()]} | {error, binary()}.
my_tasks(UserId, Status, Page, Size) when
    is_integer(UserId),
    UserId > 0,
    is_integer(Page),
    Page > 0,
    is_integer(Size),
    Size > 0,
    Size =< 100
->
    case Status of
        undefined ->
            group_task_ds:assignment_list_by_user_id(UserId, undefined, Page, Size);
        S when is_integer(S), S >= 0, S =< 3 ->
            group_task_ds:assignment_list_by_user_id(UserId, S, Page, Size);
        _ ->
            {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}
    end;
my_tasks(_UserId, _Status, _Page, _Size) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 查询待批改作业
%% @param TaskId 作业ID
%% @param Page 页码
%% @param Size 每页数量
%% @return {ok, List} | {error, Reason}
-spec pending_review(binary(), integer(), integer()) -> {ok, [map()]} | {error, binary()}.
pending_review(TaskId, Page, Size) when
    is_binary(TaskId),
    byte_size(TaskId) > 0,
    is_integer(Page),
    Page > 0,
    is_integer(Size),
    Size > 0,
    Size =< 100
->
    % 查询已提交但未批改的作业
    case group_task_ds:assignment_list_by_task_id(TaskId, Page, Size) of
        {ok, Assignments} ->
            % 过滤出状态为2（已提交）的作业
            Filtered = lists:filter(
                fun(A) ->
                    maps:get(<<"status">>, A, 0) =:= 2
                end,
                Assignments
            ),
            {ok, Filtered};
        {error, Reason} ->
            {error, Reason}
    end;
pending_review(_TaskId, _Page, _Size) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 查询待批改作业（用户侧入口）
%% CRITICAL IDOR 防御：ReviewerId 必须是该作业的创建者，否则任意登录用户传
%% 任意 task_id 都能读取其他学生已提交的作业内容（含文本与附件），无需是
%% 该群成员更无需是批改人。复用 review/3 已有的 ensure_task_creator/2。
%% @param TaskId 作业唯一标识
%% @param ReviewerId 批改人用户ID
%% @param Page 页码
%% @param Size 每页数量
%% @return {ok, List} | {error, Reason}
-spec pending_review(binary(), integer(), integer(), integer()) ->
    {ok, [map()]} | {error, binary()}.
pending_review(TaskId, ReviewerId, Page, Size) when
    is_binary(TaskId),
    byte_size(TaskId) > 0,
    is_integer(ReviewerId),
    ReviewerId > 0
->
    case ensure_task_creator(TaskId, ReviewerId) of
        {error, _Msg, _Code} = Err ->
            Err;
        ok ->
            pending_review(TaskId, Page, Size)
    end;
pending_review(_TaskId, _ReviewerId, _Page, _Size) ->
    {error, imboy_error:error_msg(?ERR_BAD_REQUEST), ?ERR_BAD_REQUEST}.

%% @doc 按对外 task_uid（binary 字符串）验证作业是否存在，存在则返回该 uid
%% Handler 用于 normalize_task_uid/1 中的存在性校验
-spec task_uid_by_task_id(binary()) -> {ok, map()} | {error, not_found}.
task_uid_by_task_id(TaskId) ->
    group_task_ds:find_by_task_id(TaskId).

%% @doc 按内部整型主键查询作业，返回完整记录（含 task_id/task_uid 字段）
%% Handler 用于 task_uid_by_pk/1 中提取 task_uid
-spec task_uid_by_id(integer()) -> {ok, map()} | {error, not_found}.
task_uid_by_id(Id) ->
    group_task_ds:find_by_id(Id).

%% ===================================================================
%% Internal Functions
%% ===================================================================

%% @doc T7 归档写守卫稳定错误（本模块既有 {error, Msg, Code} 三元组契约）
-spec archived_error() -> {error, binary(), integer()}.
archived_error() ->
    {error, imboy_error:error_msg(?ERR_WORKSPACE_ARCHIVED), ?ERR_WORKSPACE_ARCHIVED}.

%% @doc 批量分配：逐条检查写入结果，归档 980 fail-fast（不再静默丢弃错误）
-spec assign_users(binary(), [integer()]) -> ok | {error, binary(), integer()}.
assign_users(_TaskIdStr, []) ->
    ok;
assign_users(TaskIdStr, [UserId | Rest]) ->
    Insert = fun() ->
        group_task_ds:assignment_insert(#{
            task_id => TaskIdStr,
            user_id => UserId,
            status => 0
        })
    end,
    Result =
        case group_task_ds:assignment_find_by_task_and_user(TaskIdStr, UserId) of
            {error, not_found} ->
                Insert();
            _ ->
                {ok, skip}
        end,
    case Result of
        {ok, _} ->
            assign_users(TaskIdStr, Rest);
        %% 兼容 assignment repo 历史 3-tuple 返回形态 {ok, Id, Data}
        {ok, _, _} ->
            assign_users(TaskIdStr, Rest);
        {error, {?ERR_WORKSPACE_ARCHIVED, _Msg}} ->
            archived_error();
        {error, Reason} ->
            _ = ?ERROR_LOG({task_assign_db_error, Reason}),
            {error, imboy_error:error_msg(?ERR_INTERNAL_SERVER_ERROR), ?ERR_INTERNAL_SERVER_ERROR}
    end.

%% @doc 检查截止时间是否已过
%% @param Deadline 截止时间
%% @return true if expired, false otherwise
-spec check_deadline(binary() | undefined) -> boolean().
check_deadline(undefined) ->
    false;
check_deadline(Deadline) ->
    try
        DeadlineTs = elib_dt:rfc3339_to(Deadline),
        % ponytail: rfc3339_to returns integer(ms); use millisecond() for same type
        % ceiling: unit is pinned to elib_dt:rfc3339_to/1's ms default; an unparsable
        %   Deadline yields null, and atom > integer makes it read as "not expired"
        % upgrade: none (design constraint, not a deferral) — both sides must share one
        %   unit by definition; changing elib_dt's default would be a regression there,
        %   not an upgrade here
        NowTs = elib_dt:millisecond(),
        NowTs > DeadlineTs
    catch
        _:_ ->
            false
    end.

%% @doc 校验 ReviewerId 是否为该作业（task_id 为业务外部标识）的创建者
-spec ensure_task_creator(binary(), integer()) -> ok | {error, binary(), integer()}.
ensure_task_creator(TaskIdStr, ReviewerId) ->
    case group_task_ds:find_by_task_id(TaskIdStr) of
        {ok, Task} ->
            case maps:get(<<"creator_id">>, Task, 0) of
                ReviewerId ->
                    ok;
                _ ->
                    {error, imboy_error:error_msg(?ERR_TASK_PERMISSION_DENIED),
                        ?ERR_TASK_PERMISSION_DENIED}
            end;
        {error, not_found} ->
            {error, imboy_error:error_msg(?ERR_TASK_NOT_FOUND), ?ERR_TASK_NOT_FOUND}
    end.

-spec normalize_update_data(map()) -> map().
normalize_update_data(Data) ->
    Fields = [
        {title, <<"title">>},
        {description, <<"description">>},
        {deadline, <<"deadline">>},
        {attachment, <<"attachment">>},
        {status, <<"status">>}
    ],
    lists:foldl(
        fun({AtomKey, BinaryKey}, Acc) ->
            case update_field(Data, AtomKey, BinaryKey) of
                undefined ->
                    Acc;
                Value ->
                    Acc#{AtomKey => Value}
            end
        end,
        #{},
        Fields
    ).

-spec update_field(map(), atom(), binary()) -> term().
update_field(Data, AtomKey, BinaryKey) ->
    case maps:find(AtomKey, Data) of
        {ok, Value} ->
            Value;
        error ->
            maps:get(BinaryKey, Data, undefined)
    end.

%% ===================================================================
%% EUnit tests.
%% ===================================================================

%% 创建后的分配与群消息编排保持在业务层。
-spec finish_creation(integer(), integer(), integer(), binary(), undefined | [integer()]) ->
    {ok, map()} | {error, binary(), integer()}.
finish_creation(GroupId, CreatorId, TaskId, Title, Assignees) ->
    group_task_creation_logic:finish(GroupId, CreatorId, TaskId, Title, Assignees).
