-module(group_vote_logic).
-moduledoc "群协作投票域稳定边界 —— HTTP 适配层应经此模块而非直连 repo 内部。".
-dialyzer({nowarn_function, [do_create_vote/5, cancel_vote/2]}).
%% Stable group_collab vote domain boundary.
%% HTTP adapters should call this module instead of repo internals.

%%%
% group_vote 业务逻辑模块
%%%
%% @doc 群投票业务逻辑模块
% 提供群内投票创建、投票、查询、统计等功能

-include("log.hrl").
-include("error_code.hrl").

-export([create_vote/6]).
-export([cast_vote/3]).
-export([update_vote/3]).
-export([cancel_vote/2]).
-export([get_vote_detail/1]).
-export([get_vote_detail/2]).
-export([list_votes/3]).
-export([list_votes/4]).
-export([close_vote/2]).
-export([get_my_vote/2]).

%% ===================================================================
%% API
%% ===================================================================

%% @doc 创建群投票
%% @param Gid 群组ID
%% @param CreatorId 创建者ID
%% @param Title 投票标题
%% @param Options 投票选项列表 [#{option_text => ..., sort_order => ...}]
%% @param Extra 额外参数 #{vote_type, is_anonymous, end_at}
%% @param ExtConfig 扩展配置
%% @return {ok, VoteMap} | {error, Reason}
-spec create_vote(integer(), integer(), binary(), [map()], map(), map()) ->
    {ok, map()} | {error, term()}.
create_vote(Gid, CreatorId, Title, Options, Extra, _ExtConfig) ->
    % 验证必填参数
    case Title of
        <<>> ->
            {error, {missing_param, title}};
        _ when byte_size(Title) > 200 ->
            {error, {invalid_param, title_too_long}};
        _ ->
            case Options of
                [] ->
                    {error, {missing_param, options}};
                _ when length(Options) > 20 ->
                    {error, {invalid_param, too_many_options}};
                _ ->
                    %% IDOR 防御：创建者必须是该群成员，防止对任意群创建投票
                    case group_ds:is_member(CreatorId, Gid) of
                        false ->
                            {error, not_group_member};
                        true ->
                            do_create_vote(Gid, CreatorId, Title, Options, Extra)
                    end
            end
    end.

%% @doc 内部创建投票逻辑
do_create_vote(Gid, CreatorId, Title, Options, Extra) ->
    % 生成唯一的 vote_id
    VoteId = elib_id:gen(<<"vote">>),

    % 提取参数
    VoteType = maps:get(vote_type, Extra, 1),
    IsAnonymous = maps:get(is_anonymous, Extra, false),
    Description = maps:get(description, Extra, <<>>),
    EndAt = maps:get(end_at, Extra, undefined),

    % 准备投票数据
    VoteData = #{
        group_id => Gid,
        vote_id => VoteId,
        title => Title,
        description => Description,
        creator_id => CreatorId,
        vote_type => VoteType,
        is_anonymous => IsAnonymous,
        end_at => EndAt
    },

    OptionsData = vote_options(VoteId, Options),
    persist_vote(VoteData, OptionsData).

vote_options(VoteId, Options) ->
    %% BUG-009（API 验收 2026-12-19）：原实现对非 map 选项（裸字符串
    %% ["同意","反对"]——客户端自然形态）直接 maps:get → badmap 崩请求
    %% 进程 → 500 空 body。修复：双形态兼容，裸字符串按隐式 option_text
    %% + 列表序号 sort_order 归一；对象形态合同不变。
    {OptionsData, _, _} =
        lists:foldl(
            fun(Option, {Acc, Idx, _S}) ->
                Option1 =
                    case is_map(Option) of
                        true ->
                            %% JSON 二进制键和内部原子键均遵循同一选项合同。
                            #{
                                vote_id => VoteId,
                                option_id => elib_id:gen(<<"opt">>),
                                option_text => maps:get(
                                    <<"option_text">>, Option, maps:get(option_text, Option, <<>>)
                                ),
                                sort_order =>
                                    maps:get(
                                        <<"sort_order">>, Option, maps:get(sort_order, Option, Idx)
                                    )
                            };
                        false ->
                            #{
                                vote_id => VoteId,
                                option_id => elib_id:gen(<<"opt">>),
                                option_text => ec_cnv:to_binary(Option),
                                sort_order => Idx
                            }
                    end,
                {[Option1 | Acc], Idx + 1, ok}
            end,
            {[], 1, ok},
            Options
        ),
    lists:reverse(OptionsData).

persist_vote(VoteData, OptionsData) ->
    case normalize_write_result(group_vote_ds:insert_vote(VoteData)) of
        {ok, _VoteId, _} ->
            case normalize_write_result(group_vote_ds:insert_options_batch(OptionsData)) of
                {ok, _Count} -> publish_created_vote(VoteData);
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

publish_created_vote(Data) ->
    Vote = #{
        <<"vote_id">> => maps:get(vote_id, Data),
        <<"group_id">> => maps:get(group_id, Data),
        <<"creator_id">> => maps:get(creator_id, Data),
        <<"title">> => maps:get(title, Data),
        <<"vote_type">> => maps:get(vote_type, Data),
        <<"is_anonymous">> => maps:get(is_anonymous, Data)
    },
    case group_vote_message_logic:publish(Vote) of
        {ok, Message} -> {ok, Vote#{<<"chat_message">> => Message}};
        {error, _} -> {ok, Vote#{<<"message_status">> => <<"failed">>}}
    end.

%% @doc 投票
%% @param VoteId 投票ID (字符串)
%% @param UserId 用户ID (整数)
%% @param OptionIds 选项ID列表
%% @return {ok, VoteMap} | {error, Reason}
-spec cast_vote(binary(), integer(), [binary()]) -> {ok, map()} | {error, term()}.
cast_vote(VoteId, UserId, OptionIds) ->
    % 检查投票是否存在
    case group_vote_ds:find_by_vote_id(VoteId) of
        {error, not_found} ->
            {error, vote_not_found};
        {ok, Vote} ->
            %% IDOR 防御：投票人必须是该投票所属群的成员，防止跨群用户
            %% 污染他群的投票结果统计
            GroupId = maps:get(<<"group_id">>, Vote, 0),
            case group_ds:is_member(UserId, GroupId) of
                false ->
                    {error, not_group_member};
                true ->
                    validate_and_cast_vote(Vote, VoteId, UserId, OptionIds)
            end
    end.

%% @doc 验证并执行投票
validate_and_cast_vote(Vote, VoteId, UserId, OptionIds) ->
    case vote_write_state(Vote) of
        ok ->
            VoteType = maps:get(<<"vote_type">>, Vote),
            check_and_cast(VoteId, UserId, OptionIds, VoteType);
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 检查并执行投票
check_and_cast(VoteId, UserId, OptionIds, VoteType) ->
    % 检查是否已投票
    case group_vote_ds:find_record_by_vote_and_user(VoteId, UserId) of
        {ok, _Record} ->
            {error, already_voted};
        {error, not_found} ->
            % 验证选项
            case group_vote_ds:list_options_by_vote_id(VoteId) of
                {ok, Options} ->
                    ValidOptionIds = [maps:get(<<"option_id">>, O) || O <- Options],
                    validate_options(OptionIds, ValidOptionIds, VoteType, VoteId, UserId);
                {error, _Reason} ->
                    {error, options_not_found}
            end
    end.

%% @doc 验证选项有效性
validate_options(OptionIds, ValidOptionIds, VoteType, VoteId, UserId) ->
    % 检查选项是否有效
    case lists:all(fun(O) -> lists:member(O, ValidOptionIds) end, OptionIds) of
        false ->
            {error, invalid_option};
        true ->
            % 检查选项数量
            case VoteType of
                1 when length(OptionIds) =/= 1 ->
                    {error, single_choice_requires_one_option};
                2 when length(OptionIds) < 2 ->
                    {error, multiple_choice_requires_at_least_two_options};
                _ ->
                    do_cast_vote(VoteId, UserId, OptionIds)
            end
    end.

%% @doc 执行投票
do_cast_vote(VoteId, UserId, OptionIds) ->
    % 将选项ID列表转为JSON字符串
    OptionIdsJson = jsone:encode(OptionIds),
    RecordData = #{
        vote_id => VoteId,
        user_id => UserId,
        option_ids => OptionIdsJson
    },
    case normalize_write_result(group_vote_ds:insert_record(RecordData)) of
        {ok, _RecordId, _} ->
            {ok, #{<<"vote_id">> => VoteId}};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 修改投票
%% @param VoteId 投票ID (字符串)
%% @param UserId 用户ID (整数)
%% @param OptionIds 新的选项ID列表
%% @return {ok, VoteMap} | {error, Reason}
-spec update_vote(binary(), integer(), [binary()]) -> {ok, map()} | {error, term()}.
update_vote(VoteId, UserId, OptionIds) ->
    % 检查是否已投票
    case group_vote_ds:find_record_by_vote_and_user(VoteId, UserId) of
        {error, not_found} ->
            {error, not_voted_yet};
        {ok, Record} ->
            % 检查投票是否有效
            case group_vote_ds:find_by_vote_id(VoteId) of
                {error, not_found} ->
                    {error, vote_not_found};
                {ok, Vote} ->
                    %% IDOR 防御：改票人必须是该投票所属群的成员
                    GroupId = maps:get(<<"group_id">>, Vote, 0),
                    case group_ds:is_member(UserId, GroupId) of
                        false ->
                            {error, not_group_member};
                        true ->
                            validate_and_update_vote(Vote, Record, VoteId, UserId, OptionIds)
                    end
            end
    end.

%% @doc 验证并更新投票
validate_and_update_vote(Vote, Record, VoteId, UserId, OptionIds) ->
    case vote_write_state(Vote) of
        ok -> validate_update_options(Vote, Record, VoteId, UserId, OptionIds);
        {error, Reason} -> {error, Reason}
    end.

validate_update_options(Vote, Record, VoteId, UserId, OptionIds) ->
    case group_vote_ds:list_options_by_vote_id(VoteId) of
        {ok, Options} ->
            ValidOptionIds = [maps:get(<<"option_id">>, O) || O <- Options],
            case lists:all(fun(O) -> lists:member(O, ValidOptionIds) end, OptionIds) of
                true ->
                    VoteType = maps:get(<<"vote_type">>, Vote),
                    validate_update_choice(VoteType, Record, VoteId, UserId, OptionIds);
                false ->
                    {error, invalid_option}
            end;
        {error, _Reason} ->
            {error, options_not_found}
    end.

validate_update_choice(1, Record, VoteId, UserId, [OptionId]) ->
    do_update_vote(Record, VoteId, UserId, [OptionId]);
validate_update_choice(1, _Record, _VoteId, _UserId, _OptionIds) ->
    {error, single_choice_requires_one_option};
validate_update_choice(2, Record, VoteId, UserId, [_First, _Second | _] = OptionIds) ->
    do_update_vote(Record, VoteId, UserId, OptionIds);
validate_update_choice(2, _Record, _VoteId, _UserId, _OptionIds) ->
    {error, multiple_choice_requires_at_least_two_options};
validate_update_choice(_VoteType, Record, VoteId, UserId, OptionIds) ->
    do_update_vote(Record, VoteId, UserId, OptionIds).

-spec vote_write_state(map()) -> ok | {error, atom()}.
vote_write_state(Vote) ->
    case maps:get(<<"status">>, Vote, 0) of
        1 -> vote_deadline_state(maps:get(<<"end_at">>, Vote, null));
        2 -> {error, vote_is_closed};
        3 -> {error, vote_is_cancelled};
        _ -> {error, invalid_vote_status}
    end.

vote_deadline_state(null) ->
    ok;
vote_deadline_state(EndAt) ->
    try
        EndMs = elib_dt:rfc3339_to(EndAt),
        NowMs = elib_dt:rfc3339_to(elib_dt:now()),
        case {EndMs, NowMs} of
            {End, Now} when is_integer(End), is_integer(Now), End > Now -> ok;
            {End, Now} when is_integer(End), is_integer(Now) -> {error, vote_is_expired};
            _ -> {error, invalid_vote_end_at}
        end
    catch
        _:_ -> {error, invalid_vote_end_at}
    end.

%% @doc 执行更新投票
do_update_vote(Record, VoteId, _UserId, OptionIds) ->
    RecordId = maps:get(<<"id">>, Record),
    OptionIdsJson = jsone:encode(OptionIds),
    Data = #{option_ids => OptionIdsJson},
    case normalize_write_result(group_vote_ds:update_record(RecordId, Data)) of
        {ok, 1} ->
            {ok, #{<<"vote_id">> => VoteId}};
        {ok, 0} ->
            {error, vote_is_closed_or_expired};
        {ok, _Count} ->
            {error, vote_state_conflict};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 取消投票
%% @param VoteId 投票ID (字符串)
%% @param UserId 用户ID (整数)
%% @return ok | {error, Reason}
-spec cancel_vote(binary(), integer()) -> ok | {error, term()}.
cancel_vote(VoteId, UserId) ->
    case group_vote_ds:find_record_by_vote_and_user(VoteId, UserId) of
        {ok, Record} -> cancel_vote_record(VoteId, Record);
        {error, not_found} -> {error, not_voted_yet}
    end.

cancel_vote_record(VoteId, Record) ->
    case group_vote_ds:find_by_vote_id(VoteId) of
        {ok, Vote} ->
            case vote_write_state(Vote) of
                ok -> delete_vote_record(Record);
                {error, Reason} -> {error, Reason}
            end;
        {error, not_found} ->
            {error, vote_not_found}
    end.

delete_vote_record(Record) ->
    RecordId = maps:get(<<"id">>, Record),
    case normalize_write_result(group_vote_ds:delete_record(RecordId)) of
        {ok, 1} -> ok;
        {ok, 0} -> {error, vote_is_closed_or_expired};
        {ok, _Count} -> {error, vote_state_conflict};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 获取投票详情
%% @param VoteId 投票ID (字符串)
%% @return {ok, VoteDetail} | {error, Reason}
-spec get_vote_detail(binary()) -> {ok, map()} | {error, term()}.
get_vote_detail(VoteId) ->
    case group_vote_ds:find_by_vote_id(VoteId) of
        {error, not_found} ->
            {error, vote_not_found};
        {ok, Vote} ->
            build_vote_detail(Vote, VoteId)
    end.

%% @doc 获取投票详情（用户侧入口）
%% IDOR 防御：ViewerUid 必须是该投票所属群的成员，否则任意登录用户传任意
%% vote_id 都能读取标题/选项/得票数等内容。管理端 get_vote_detail/1
%% 保持不做该校验（由 adm_acl 权限门控收口）。
%% @param VoteId 投票ID (字符串)
%% @param ViewerUid 查看者用户ID
%% @return {ok, VoteDetail} | {error, Reason}
-spec get_vote_detail(binary(), integer()) -> {ok, map()} | {error, term()}.
get_vote_detail(VoteId, ViewerUid) ->
    case group_vote_ds:find_by_vote_id(VoteId) of
        {error, not_found} ->
            {error, vote_not_found};
        {ok, Vote} ->
            GroupId = maps:get(<<"group_id">>, Vote, 0),
            case group_ds:is_member(ViewerUid, GroupId) of
                false ->
                    {error, permission_denied};
                true ->
                    build_vote_detail(Vote, VoteId)
            end
    end.

%% @doc 构建投票详情
build_vote_detail(Vote, VoteId) ->
    % 获取选项列表
    case group_vote_ds:list_options_by_vote_id(VoteId) of
        {ok, Options} ->
            % 获取总投票人数
            {ok, TotalVotes} = group_vote_ds:count_total_votes_by_vote_id(VoteId),

            % 一次性查出所有选项的得票数（避免逐选项 N+1 查询）
            {ok, CountRows} = group_vote_ds:count_votes_grouped_by_vote_id(VoteId),
            CountByOptionId = maps:from_list([
                {maps:get(<<"option_id">>, Row), maps:get(<<"vote_count">>, Row)}
             || Row <- CountRows
            ]),

            % 为每个选项补上得票数
            OptionsWithCount = lists:map(
                fun(Option) ->
                    OptionId = maps:get(<<"option_id">>, Option),
                    Count = maps:get(OptionId, CountByOptionId, 0),
                    Option#{<<"vote_count">> => Count}
                end,
                Options
            ),

            % 编码ID字段
            {ok, Vote#{
                <<"options">> => OptionsWithCount,
                <<"total_votes">> => TotalVotes
            }};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 查询群投票列表
%% @param Gid 群组ID
%% @param Page 页码
%% @param Size 每页数量
%% @return {ok, VotesMap} | {error, Reason}
-spec list_votes(integer(), integer(), integer()) -> {ok, map()} | {error, term()}.
list_votes(Gid, Page, Size) ->
    case group_vote_ds:list_votes_by_group_id(Gid, Page, Size) of
        {ok, Votes} ->
            case group_vote_ds:count_votes_by_group_id(Gid) of
                {ok, Total} ->
                    % 编码ID字段
                    {ok, #{
                        <<"total">> => Total,
                        <<"page">> => Page,
                        <<"size">> => Size,
                        <<"list">> => Votes
                    }};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 查询群投票列表（用户侧入口）
%% IDOR 防御：ViewerUid 必须是 Gid 的成员，否则任意登录用户传任意 group_id
%% 都能分页拉取该群全部投票列表。管理端 list_votes/3 保持不做该校验
%% （由 adm_acl 权限门控收口）。
%% @param Gid 群组ID
%% @param ViewerUid 查看者用户ID
%% @param Page 页码
%% @param Size 每页数量
-spec list_votes(integer(), integer(), integer(), integer()) -> {ok, map()} | {error, term()}.
list_votes(Gid, ViewerUid, Page, Size) ->
    case group_ds:is_member(ViewerUid, Gid) of
        false ->
            {error, permission_denied};
        true ->
            list_votes(Gid, Page, Size)
    end.

%% @doc 结束投票（仅创建者或群主/管理员可操作）
%% @param VoteId 投票ID (字符串)
%% @param CurrentUid 当前用户ID
%% @return ok | {error, Reason}
-spec close_vote(binary(), integer()) -> ok | {error, term()}.
close_vote(VoteId, CurrentUid) ->
    case group_vote_ds:find_by_vote_id(VoteId) of
        {error, not_found} ->
            {error, vote_not_found};
        {ok, Vote} ->
            CreatorId = maps:get(<<"creator_id">>, Vote, 0),
            Gid = maps:get(<<"group_id">>, Vote, 0),
            case CurrentUid =:= CreatorId orelse group_member_ds:check_admin(CurrentUid, Gid) of
                false ->
                    {error, permission_denied};
                true ->
                    Status = maps:get(<<"status">>, Vote),
                    case Status of
                        2 ->
                            {error, vote_already_closed};
                        1 ->
                            do_close_vote(VoteId);
                        _ ->
                            {error, invalid_vote_status}
                    end
            end
    end.

do_close_vote(VoteId) ->
    case normalize_write_result(group_vote_ds:update_vote_status(VoteId, 2)) of
        {ok, 1} -> ok;
        {ok, 0} -> {error, vote_already_closed};
        {ok, _Count} -> {error, vote_state_conflict};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 获取我的投票记录
%% @param VoteId 投票ID (字符串)
%% @param UserId 用户ID (整数)
%% @return {ok, MyVote} | {error, Reason}
-spec get_my_vote(binary(), integer()) -> {ok, map()} | {error, term()}.
get_my_vote(VoteId, UserId) ->
    case group_vote_ds:find_record_by_vote_and_user(VoteId, UserId) of
        {error, not_found} ->
            {error, not_voted_yet};
        {ok, Record} ->
            OptionIdsJson = maps:get(<<"option_ids">>, Record),
            OptionIds = jsone:decode(OptionIdsJson),
            CreatedAt = maps:get(<<"created_at">>, Record),
            {ok, #{
                <<"vote_id">> => VoteId,
                <<"option_ids">> => OptionIds,
                <<"created_at">> => CreatedAt
            }}
    end.

%% ===================================================================
%% Internal Functions
%% ===================================================================

%% @doc T7 归档写守卫：DS 写事务返回的稳定错误 {error, {980, Msg}} 归一为
%% 既有契约 {error, ?ERR_WORKSPACE_ARCHIVED}（handler 按 980 识别），
%% 其余结果原样透传。
normalize_write_result({error, {?ERR_WORKSPACE_ARCHIVED, _Msg}}) ->
    {error, ?ERR_WORKSPACE_ARCHIVED};
normalize_write_result(Other) ->
    Other.

%% ===================================================================
%% EUnit tests.
%% ===================================================================
