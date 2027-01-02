-module(group_notice_logic).
-moduledoc "group_notice 业务逻辑模块 / business logic module。".
%%%
% group_notice 业务逻辑模块
% group_notice business logic module
%%%

%% API
-export([list/4]).
-export([detail/2]).
-export([pin/2]).
-export([unpin/2]).
-export([delete/2]).
-export([mark_as_read/2]).
-export([publish_notice/3, publish/3]).
-export([insert/2]).
-export([update/3]).
-export([page/4]).
-export([latest_published/2]).

-include_lib("eunit/include/eunit.hrl").
-include("log.hrl").
-include_lib("kernel/include/logger.hrl").
-include("common.hrl").
-include("error_code.hrl").
-include("imboy_const.hrl").
-include("group_role.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 查询群公告列表（分页）
%% @param CurrentUid 当前用户ID
%% @param Gid 群组ID
%% @param Page 页码
%% @param Size 每页数量
%% @return {ok, {Total, List}} | {error, Reason}
-spec list(integer(), integer(), integer(), integer()) ->
    {ok, {integer(), [map()]}} | {error, term()}.
list(CurrentUid, Gid, Page, Size) ->
    with_notice_read_authority(CurrentUid, Gid, fun() ->
        case group_notice_ds:list_by_group_id(Gid, Page, Size) of
            {ok, {Total, List}} ->
                {ok, {Total, [encode_notice_ids(Notice) || Notice <- List]}};
            {error, Reason} ->
                {error, Reason}
        end
    end).

%% @doc 查询公告详情
%% @param CurrentUid 当前用户ID
%% @param NoticeId 公告ID
%% @return {ok, Notice} | {error, Reason}
-spec detail(integer(), integer()) -> {ok, map()} | {error, term()}.
detail(CurrentUid, NoticeId) ->
    case group_notice_ds:find_by_id(NoticeId) of
        {ok, Notice} ->
            Gid = maps:get(<<"group_id">>, Notice),
            %% The notice ID determines Gid; disclose no retrieved content
            %% until the same current membership gate has been checked.
            with_notice_read_authority(CurrentUid, Gid, fun() ->
                {ok, encode_notice_ids(Notice)}
            end);
        {error, not_found} ->
            %% BUG-010（API 验收 2026-12-19）：repo/DS 层返回原子 not_found，
            %% handler 按 ?ERR_NOT_FOUND(=404) 整数宏匹配——原子落到兜底分支
            %% 变 500「服务器内部错误」。logic 边界归一为宏值。
            {error, ?ERR_NOT_FOUND};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 置顶公告（仅群主和管理员）
%% @param CurrentUid 当前用户ID
%% @param NoticeId 公告ID
%% @return ok | {error, Reason}
-spec pin(integer(), integer()) -> ok | {error, term()}.
pin(CurrentUid, NoticeId) ->
    case group_notice_ds:find_by_id(NoticeId) of
        {ok, Notice} ->
            Gid = maps:get(<<"group_id">>, Notice),
            % 验证权限（仅群主和管理员）
            case check_admin_permission(CurrentUid, Gid) of
                ok ->
                    %% T7 归档写守卫（R3 #17 收口）：守卫已下沉 group_notice_ds
                    %% 写事务（FOR UPDATE 同事务），此处不再前置检查。
                    normalize_write_result(group_notice_ds:pin(NoticeId));
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, _Reason} ->
            {error, ?ERR_NOT_FOUND}
    end.

%% @doc 取消置顶公告（仅群主和管理员）
%% @param CurrentUid 当前用户ID
%% @param NoticeId 公告ID
%% @return ok | {error, Reason}
-spec unpin(integer(), integer()) -> ok | {error, term()}.
unpin(CurrentUid, NoticeId) ->
    case group_notice_ds:find_by_id(NoticeId) of
        {ok, Notice} ->
            Gid = maps:get(<<"group_id">>, Notice),
            % 验证权限（仅群主和管理员）
            case check_admin_permission(CurrentUid, Gid) of
                ok ->
                    %% T7 归档写守卫（R3 #17 收口）：守卫在 DS 写事务内
                    normalize_write_result(group_notice_ds:unpin(NoticeId));
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, _Reason} ->
            {error, ?ERR_NOT_FOUND}
    end.

%% @doc 删除公告（仅群主和管理员）
%% @param CurrentUid 当前用户ID
%% @param NoticeId 公告ID
%% @return ok | {error, Reason}
-spec delete(integer(), integer()) -> ok | {error, term()}.
delete(CurrentUid, NoticeId) ->
    case group_notice_ds:find_by_id(NoticeId) of
        {ok, Notice} ->
            Gid = maps:get(<<"group_id">>, Notice),
            % 验证权限（仅群主和管理员）
            case check_admin_permission(CurrentUid, Gid) of
                ok ->
                    %% T7 归档写守卫（R3 #17 收口）：守卫在 DS 写事务内
                    normalize_write_result(group_notice_ds:soft_delete(NoticeId));
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, _Reason} ->
            {error, ?ERR_NOT_FOUND}
    end.

%% @doc 标记公告为已读
%% @param CurrentUid 当前用户ID
%% @param NoticeId 公告ID
%% @return {ok, Notice} | {error, Reason}
-spec mark_as_read(integer(), integer()) -> {ok, map()} | {error, term()}.
mark_as_read(CurrentUid, NoticeId) ->
    case group_notice_ds:find_by_id(NoticeId) of
        {ok, Notice} ->
            Gid = maps:get(<<"group_id">>, Notice),
            with_notice_read_authority(CurrentUid, Gid, fun() ->
                %% Derived count writes still use the same archive transaction.
                %% In an archived workspace, disclose only the authorized notice.
                case group_notice_ds:mark_as_read(NoticeId) of
                    skipped -> {ok, Notice};
                    Result -> Result
                end
            end);
        {error, not_found} ->
            %% BUG-010（API 验收 2026-12-19）：repo/DS 层返回原子 not_found，
            %% handler 按 ?ERR_NOT_FOUND(=404) 整数宏匹配——原子落到兜底分支
            %% 变 500「服务器内部错误」。logic 边界归一为宏值。
            {error, ?ERR_NOT_FOUND};
        {error, Reason} ->
            {error, Reason}
    end.

-spec publish(integer(), integer(), integer()) -> ok | {error, term()}.
publish(Uid, Gid, Id) ->
    Payload = publication_payload(Uid, Gid),
    case normalize_write_result(group_notice_ds:publish(Uid, Gid, Id, Payload)) of
        {ok, _} ->
            publish_committed_card(Id);
        {error, {after_commit_failed, {ok, _}, _}} ->
            logger:warning("Group notice live notification failed after commit"),
            publish_committed_card(Id);
        {error, _} = Error ->
            Error
    end.

publication_payload(Uid, Gid) ->
    Publisher = user_ds:find_by_id(Uid, <<"nickname">>),
    #{
        <<"gid">> => Gid,
        <<"publisher_id">> => Uid,
        <<"publisher_nickname">> => maps:get(<<"nickname">>, Publisher, <<>>),
        <<"published_at">> => elib_dt:millisecond()
    }.

publish_committed_card(Id) ->
    case group_notice_ds:pending_card(Id) of
        {ok, [
            #{
                <<"group_id">> := Gid,
                <<"publisher_id">> := Publisher,
                <<"title">> := Title,
                <<"body">> := Body,
                <<"created_ms">> := Created
            }
        ]} ->
            case check_admin_permission(Publisher, Gid) of
                ok ->
                    send_pending_card(Id, Gid, Publisher, Title, Body, Created);
                {error, _} ->
                    logger:warning("Group notice card publisher authorization unavailable")
            end;
        {ok, []} ->
            ok;
        {error, _} ->
            logger:warning("Group notice pending card read failed")
    end.

send_pending_card(Id, Gid, Publisher, Title, Body, Created) ->
    ResourceId = integer_to_binary(Id),
    Packet = #{
        <<"id">> => ResourceId,
        <<"group_id">> => integer_to_binary(Gid),
        <<"title">> => Title,
        <<"content">> => Body
    },
    case
        group_collab_message_logic:publish(
            Gid, Publisher, <<"groupNotice">>, ResourceId, Packet, Created
        )
    of
        {ok, _} ->
            case group_notice_ds:mark_card_delivered(Id) of
                {ok, _} -> ok;
                {error, _} -> logger:warning("Group notice card ACK marker update failed")
            end;
        {error, _} ->
            logger:warning("Group notice card remains pending")
    end.

%% @doc 公告发布成功后的两路通知：
%% 1) S2C `group_notice_published` 广播——对齐客户端
%%    `lib/service/group_notice_s2c.dart` 的解析契约（公告页/角标刷新用）：
%%   Payload = #{
%%     <<"gid">>                => Gid,           % int
%%     <<"notice_id">>          => NoticeId,      % int
%%     <<"publisher_id">>       => Uid,           % int
%%     <<"publisher_nickname">> => <<"Alice">>,   % binary
%%     <<"title">>              => <<"...">>,      % binary (or <<>>)
%%     <<"body">>               => <<"...">>,      % binary (or <<>>)
%%     <<"expired_at">>         => ExpiredAtMs,   % int ms or 0
%%     <<"published_at">>       => Now            % int ms
%%   }
%% 2) C2G `groupNotice` 群消息——聊天流卡片，与 groupVote/groupSchedule/
%%    groupTask 同走 group_collab_message_logic 通道（持久化、去重、禁言
%%    及加密策略统一；同公告重复发布经确定性 MsgId 幂等去重）。
%% 客户端侧：
%%   - expired_at = 0 / 缺失 → null（永不过期语义）
%%   - published_at 缺失 → 0（"未知"标记）
%% 公告持久化由 `group_notice_handler:publish/3` 调用 `group_notice_ds:update/2`
%% 在本函数之前完成。
-spec publish_notice(integer(), integer(), integer()) -> ok.
publish_notice(Uid, Gid, NoticeId) ->
    ToUidLi = group_ds:member_uids(Gid),
    Publisher = user_ds:find_by_id(Uid, <<"nickname">>),
    Now = elib_dt:millisecond(),
    {Title, Body, ExpiredAt} =
        case group_notice_ds:find_by_id(NoticeId) of
            {ok, Notice} ->
                T = maps:get(<<"title">>, Notice, <<>>),
                B = maps:get(<<"body">>, Notice, <<>>),
                Exp = maps:get(<<"expired_at">>, Notice, 0),
                {T, B, Exp};
            _ ->
                {<<>>, <<>>, 0}
        end,
    Payload = #{
        <<"gid">> => Gid,
        <<"notice_id">> => NoticeId,
        <<"publisher_id">> => Uid,
        <<"publisher_nickname">> => maps:get(<<"nickname">>, Publisher, <<>>),
        <<"title">> => Title,
        <<"body">> => Body,
        <<"expired_at">> => ExpiredAt,
        <<"published_at">> => Now
    },
    Action = <<"group_notice_published">>,
    _ = msg_s2c_ds:send(Uid, ToUidLi, Action, <<>>, null, Payload, save),
    publish_chat_message(Gid, Uid, NoticeId, Title, Body),
    ok.

%% @doc 公告落一条 C2G `groupNotice` 群消息（聊天流卡片）。
%% 标题正文均空（公告行读取失败/已删除）时不落空卡片；落库失败只记日志，
%% 不阻断公告发布主流程（与 group_task_creation_logic 同口径）。
-spec publish_chat_message(integer(), integer(), integer(), binary(), binary()) ->
    ok | skipped.
publish_chat_message(_Gid, _Uid, _NoticeId, <<>>, <<>>) ->
    skipped;
publish_chat_message(Gid, Uid, NoticeId, Title, Body) ->
    C2gPayload = #{
        <<"id">> => integer_to_binary(NoticeId),
        <<"group_id">> => integer_to_binary(Gid),
        <<"title">> => Title,
        <<"content">> => Body
    },
    case
        group_collab_message_logic:publish(
            Gid, Uid, <<"groupNotice">>, integer_to_binary(NoticeId), C2gPayload
        )
    of
        {ok, _Message} ->
            ok;
        {error, Reason} ->
            logger:warning(
                "Group notice chat message publish failed: gid=~p notice=~p reason=~p",
                [Gid, NoticeId, Reason]
            ),
            ok
    end.

%% @doc 插入新群公告（仅群主和管理员），委托 DS 层持久化
%% @param CurrentUid 当前用户ID
%% @param Data 公告数据 Map（须含 group_id）
%% @return {ok, NoticeId} | {error, Reason}
-spec insert(integer(), map()) -> {ok, integer()} | {error, term()}.
insert(CurrentUid, Data) ->
    Gid = maps:get(group_id, Data, 0),
    case check_admin_permission(CurrentUid, Gid) of
        ok ->
            %% T7 归档写守卫（R3 #17 收口）：守卫已下沉 group_notice_ds 写事务
            normalize_write_result(insert_notice(CurrentUid, Gid, Data));
        {error, Reason} ->
            {error, Reason}
    end.

insert_notice(Uid, Gid, #{status := 1} = Data) ->
    Publisher = user_ds:find_by_id(Uid, <<"nickname">>),
    Payload = #{
        <<"gid">> => Gid,
        <<"publisher_id">> => Uid,
        <<"publisher_nickname">> => maps:get(<<"nickname">>, Publisher, <<>>),
        <<"title">> => maps:get(title, Data, <<>>),
        <<"body">> => maps:get(body, Data, <<>>),
        <<"expired_at">> => elib_dt:rfc3339_to(maps:get(expired_at, Data, 0)),
        <<"published_at">> => elib_dt:millisecond()
    },
    case group_notice_ds:insert_published(Uid, Data, Payload) of
        {error, {after_commit_failed, {ok, _} = Inserted, _}} ->
            logger:warning("Group notice live notification failed after commit"),
            Inserted;
        Result ->
            Result
    end;
insert_notice(_Uid, _Gid, Data) ->
    group_notice_ds:insert(Data).

%% @doc 更新群公告字段（仅群主和管理员），委托 DS 层持久化
%% @param CurrentUid 当前用户ID
%% @param NoticeId 公告ID
%% @param Data 待更新字段 Map
%% @return {ok, integer()} | {error, Reason}
-spec update(integer(), integer(), map()) -> {ok, integer()} | {error, term()}.
update(CurrentUid, NoticeId, Data) ->
    case group_notice_ds:find_by_id(NoticeId) of
        {ok, Notice} ->
            Gid = maps:get(<<"group_id">>, Notice),
            case check_admin_permission(CurrentUid, Gid) of
                ok ->
                    %% T7 归档写守卫（R3 #17 收口）：守卫在 DS 写事务内
                    normalize_write_result(update_notice(CurrentUid, Gid, NoticeId, Data));
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, _Reason} ->
            {error, not_found}
    end.

update_notice(Uid, Gid, Id, #{status := 1} = Data) ->
    case group_notice_ds:edit_published(Uid, Gid, Id, Data, publication_payload(Uid, Gid)) of
        {ok, _} ->
            {ok, Id};
        {error, {after_commit_failed, {ok, _}, _}} ->
            logger:warning("Group notice live notification failed after commit"),
            {ok, Id};
        {error, _} = Error ->
            Error
    end;
update_notice(_Uid, _Gid, Id, Data) ->
    group_notice_ds:update(Id, Data).

%% @doc 分页查询群公告列表，同时校验当前用户是否为群成员
%% @param CurrentUid 当前用户ID
%% @param Gid 群组ID
%% @param Column 查询字段
%% @param Order 排序表达式
%% @param Page 页码
%% @param Size 每页数量
%% @return {ok, Payload} | {error, Reason}
-spec page(integer(), integer(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page(CurrentUid, Gid, Page, Size) ->
    with_notice_read_authority(CurrentUid, Gid, fun() ->
        Column =
            <<
                "id as notice_id, user_id, edit_user_id, body, status, expired_at, "
                "updated_at, created_at"
            >>,
        group_notice_ds:page(Gid, Column, <<"expired_at desc">>, Page, Size)
    end).

%% @doc 查询群最新已发布公告，同时校验当前用户是否为群成员
%% @param CurrentUid 当前用户ID
%% @param Gid 群组ID
%% @return {ok, [map()]} | {error, Reason}
-spec latest_published(integer(), integer()) -> {ok, [map()]} | {error, term()}.
latest_published(CurrentUid, Gid) ->
    with_notice_read_authority(CurrentUid, Gid, fun() ->
        Column =
            <<
                "id as notice_id, user_id, edit_user_id, body, status, expired_at, "
                "updated_at, created_at"
            >>,
        group_notice_ds:latest_published(Gid, Column)
    end).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% Retained historical rows cannot authorize reads after the live group is
%% retired. Preserve the existing raw membership policy (including its
%% rejoin restrictions), then also require current resource authority.
-spec notice_read_allowed(integer(), integer()) -> boolean().
notice_read_allowed(CurrentUid, Gid) ->
    case group_member_ds:find_by_gid_and_uid(Gid, CurrentUid, <<"id">>) of
        GM when map_size(GM) > 0 -> group_member_ds:is_receipt_member(Gid, CurrentUid);
        _ -> false
    end.

-spec with_notice_read_authority(integer(), integer(), fun(() -> {ok, T} | {error, term()})) ->
    {ok, T} | {error, term()}.
with_notice_read_authority(CurrentUid, Gid, Read) ->
    case notice_read_allowed(CurrentUid, Gid) of
        true ->
            case Read() of
                {ok, _} = Result ->
                    case notice_read_allowed(CurrentUid, Gid) of
                        true -> Result;
                        false -> {error, ?ERR_NOT_GROUP_MEMBER}
                    end;
                {error, _} = Error -> Error
            end;
        false -> {error, ?ERR_NOT_GROUP_MEMBER}
    end.

%% @doc T7 归档写守卫（R3 #17 收口）：DS 写事务返回的稳定错误
%% {error, {980, Msg}} 归一为既有契约 {error, ?ERR_WORKSPACE_ARCHIVED}
%% （handler/测试按 980 识别），其余结果原样透传。
normalize_write_result({error, {?ERR_WORKSPACE_ARCHIVED, _Msg}}) ->
    {error, ?ERR_WORKSPACE_ARCHIVED};
normalize_write_result(Other) ->
    Other.

%% @doc 检查管理员权限（群主或管理员）
%% @param CurrentUid 当前用户ID
%% @param Gid 群组ID
%% @return ok | {error, Reason}
-spec check_admin_permission(integer(), integer()) -> ok | {error, term()}.
check_admin_permission(CurrentUid, Gid) ->
    case group_member_ds:get_member_info(Gid, CurrentUid, <<"role">>) of
        {ok, MemberInfo} ->
            Role = maps:get(<<"role">>, MemberInfo, null),
            case ?IS_ADMIN_ROLE(Role) andalso group_member_ds:is_receipt_member(Gid, CurrentUid) of
                true -> ok;
                false -> {error, ?ERR_GROUP_PERMISSION_DENIED}
            end;
        {error, _} ->
            {error, ?ERR_NOT_GROUP_MEMBER}
    end.

%% @doc 编码公告中的用户ID
%% @param Notice 公告数据
%% @return 编码后的公告数据
-spec encode_notice_ids(map()) -> map().
encode_notice_ids(Notice) ->
    Notice.

%% ===================================================================
%% EUnit tests.
%% ===================================================================
