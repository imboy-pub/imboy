-module(group_notice_ds).
%%%
% group_notice 数据服务模块
% group_notice data service module
% 提供群公告相关的数据服务，封装 Repo 层操作
%
% T7 归档写守卫（R3 #17 收口）：全部内容写路径（insert/update/soft_delete/
% pin/unpin）经 workspace_guard:write_tx 与守卫同事务提交（group/group_notice
% → workspace 行锁），消除原 logic 层前置检查的"检查-写窗口"；
% mark_as_read（派生已读计数，R3 #18）保持 logic 层 skip 语义不在此收口。
%%%

%% API
-export([insert/1, insert_published/3]).
-export([update/2, publish/4, edit_published/5, pending_card/1, mark_card_delivered/1]).
-export([find_by_id/1]).
-export([list_by_group_id/3]).
-export([count_by_group_id/1]).
-export([soft_delete/1]).
-export([pin/1]).
-export([unpin/1]).
-export([mark_as_read/1]).
-export([page/5]).
-export([latest_published/2]).

-include_lib("eunit/include/eunit.hrl").
-include("log.hrl").
-include_lib("kernel/include/logger.hrl").
-include("common.hrl").
-include("imboy_const.hrl").
-include("group_role.hrl").
-include("error_code.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 插入群公告
%% @param Data 公告数据映射
%% @return {ok, NoticeId} | {error, Reason}
-spec insert(map()) -> {ok, integer()} | {error, term()}.
insert(Data) ->
    insert_with(Data, fun group_notice_repo:insert_tx/2).

-spec insert_published(integer(), map(), map()) -> {ok, integer()} | {error, term()}.
insert_published(Uid, Data, Payload) ->
    insert_with(Data, fun(Conn, Notice) -> insert_published_tx(Conn, Uid, Notice, Payload) end).

insert_with(Data, Insert) ->
    % 参数验证
    case validate_notice_data(Data) of
        {error, Reason} ->
            {error, Reason};
        ok ->
            % 检查标题和内容长度
            Title = maps:get(title, Data, <<>>),
            Body = maps:get(body, Data, <<>>),
            case validate_length(Title, 200) andalso validate_length(Body, 2000) of
                false ->
                    {error, {string_too_long, field}};
                true ->
                    %% T7 归档写守卫（R3 #17 收口）：{group, Gid} 行锁与写入同事务
                    Gid = maps:get(group_id, Data),
                    workspace_guard:write_tx({group, Gid}, fun(Conn) ->
                        Insert(Conn, Data)
                    end)
            end
    end.

insert_published_tx(Conn, Uid, #{group_id := Gid} = Notice, Payload) ->
    with_publication_members(Conn, Gid, Uid, fun(Members) ->
        case group_notice_repo:insert_tx(Conn, Notice#{publication_notified => true}) of
            {ok, Id} = Inserted ->
                Key = <<"group_notice_published:", (integer_to_binary(Id))/binary>>,
                ok = stage_card_tx(Conn, Id, Gid, Uid, Payload),
                ok = stage_notice_tx(Conn, Id, Uid, Members, Payload, Key),
                Inserted;
            {error, _} = Error ->
                Error
        end
    end).

with_publication_members(Conn, Gid, Uid, Write) ->
    ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
    case group_notice_repo:publication_members_tx(Conn, Gid, Uid) of
        {ok, Members} ->
            case
                [
                    {Epoch, Version}
                 || #{
                        <<"user_id">> := Member,
                        <<"role">> := Role,
                        <<"journal_epoch">> := Epoch,
                        <<"journal_member_version">> := Version
                    } <- Members,
                    Member =:= Uid,
                    ?IS_ADMIN_ROLE(Role)
                ]
            of
                [{Epoch, Version}] ->
                    case msg_journal_c2g_cutover_repo:current_member(Gid, Uid, Epoch, Version) of
                        ok -> Write(Members);
                        {error, _} = Error -> Error
                    end;
                _ ->
                    {error, ?ERR_GROUP_PERMISSION_DENIED}
            end;
        {error, _} = Error ->
            Error
    end.

stage_notice_tx(Conn, Id, Uid, Members, Payload, Key) ->
    Recipients = lists:usort(
        lists:map(
            fun(#{<<"user_id">> := Member, <<"generation_no">> := Generation} = Row) ->
                Fields = #{<<"notice_member_generation">> => Generation},
                case Row of
                    #{
                        <<"journal_epoch">> := Epoch,
                        <<"journal_member_version">> := Version,
                        <<"personal_unbound">> := Personal
                    } when
                        is_integer(Epoch),
                        Epoch > 0,
                        is_integer(Version),
                        Version > 0,
                        is_boolean(Personal)
                    ->
                        Scope =
                            case Personal of
                                true -> <<"personal">>;
                                false -> <<"parent">>
                            end,
                        {Member, Fields#{
                            <<"notice_ra_epoch">> => Epoch,
                            <<"notice_ra_version">> => Version,
                            <<"notice_ra_scope">> => Scope
                        }};
                    #{<<"journal_epoch">> := Epoch, <<"personal_unbound">> := true} when
                        is_integer(Epoch), Epoch > 0, Generation =:= 1
                    ->
                        {Member, Fields#{<<"notice_personal_epoch">> => Epoch}};
                    _ ->
                        {Member, Fields}
                end
            end,
            Members
        )
    ),
    case
        msg_s2c_ds:send_tx(
            Conn,
            Uid,
            Recipients,
            <<"group_notice_published">>,
            Payload#{<<"notice_id">> => Id},
            Key
        )
    of
        ok -> ok;
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

pending_card(Id) ->
    group_notice_repo:pending_card(Id).

mark_card_delivered(Id) ->
    group_notice_repo:mark_card_delivered(Id).

-spec publish(integer(), integer(), integer(), map()) ->
    {ok, #{binary() => term()}} | {error, term()}.
publish(Uid, Gid, Id, Payload) ->
    publish_with(Uid, Gid, Id, Payload, #{}).

-spec edit_published(integer(), integer(), integer(), map(), map()) ->
    {ok, #{binary() => term()}} | {error, term()}.
edit_published(Uid, Gid, Id, Data, Payload) ->
    case
        validate_length(maps:get(title, Data, <<>>), 200) andalso
            validate_length(maps:get(body, Data, <<>>), 2000)
    of
        true -> publish_with(Uid, Gid, Id, Payload, Data);
        false -> {error, {string_too_long, field}}
    end.

publish_with(Uid, Gid, Id, Payload, Changes) ->
    workspace_guard:write_tx({group_notice, Id}, fun(Conn) ->
        with_publication_members(Conn, Gid, Uid, fun(Members) ->
            publish_locked(Conn, Uid, Gid, Id, Payload, Members, Changes)
        end)
    end).

publish_locked(Conn, Uid, Gid, Id, Payload, Members, Changes) ->
    case group_notice_repo:lock_publication_tx(Conn, Id, Gid) of
        {ok, [#{<<"status">> := 1, <<"publication_notified">> := true} = Notice]} ->
            case map_size(Changes) of
                0 -> {ok, notice_card_fields(Notice)};
                _ -> write_publication(Conn, Id, Changes, notice_card_fields(Notice))
            end;
        {ok, [Notice]} ->
            Data = Changes#{
                status => 1,
                publication_notified => true,
                edit_user_id => Uid,
                updated_at => elib_dt:now()
            },
            Published = maps:merge(
                Notice,
                maps:from_list([
                    {atom_to_binary(Key), Value}
                 || {Key, Value} <- maps:to_list(Changes)
                ])
            ),
            Fields = notice_card_fields(Published),
            case write_publication(Conn, Id, Data, Fields) of
                {ok, _} = Result ->
                    PublicationId = integer_to_binary(elib_tsid:generate(group_notice)),
                    Key =
                        <<"group_notice_published:", (integer_to_binary(Id))/binary, ":",
                            PublicationId/binary>>,
                    Expiry = elib_dt:rfc3339_to(maps:get(<<"expired_at">>, Published, 0)),
                    Packet = (maps:merge(Payload, Fields))#{<<"expired_at">> => Expiry},
                    ok = stage_card_tx(Conn, Id, Gid, Uid, Fields),
                    ok = stage_notice_tx(Conn, Id, Uid, Members, Packet, Key),
                    Result;
                {error, _} = Error ->
                    Error
            end;
        {ok, []} ->
            {error, not_found};
        {error, _} = Error ->
            Error
    end.

stage_card_tx(Conn, Id, Gid, Uid, Fields) ->
    Title = card_text(maps:get(<<"title">>, Fields, <<>>)),
    Body = card_text(maps:get(<<"body">>, Fields, <<>>)),
    case {Title, Body} of
        {<<>>, <<>>} ->
            ok;
        _ ->
            case group_notice_repo:stage_card_tx(Conn, Id, Gid, Uid, Title, Body) of
                {ok, _} -> ok;
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end
    end.

card_text(Text) when is_binary(Text) -> Text;
card_text(Text) when is_list(Text) -> unicode:characters_to_binary(Text);
card_text(_) -> <<>>.

notice_card_fields(Notice) ->
    maps:with([<<"title">>, <<"body">>], Notice).

write_publication(Conn, Id, Data, Fields) ->
    case group_notice_repo:update_tx(Conn, Id, Data) of
        {ok, 1} -> {ok, Fields};
        {ok, 0} -> {error, not_found};
        {error, _} = Error -> Error
    end.

%% @doc 更新群公告
%% @param NoticeId 公告ID
%% @param Data 要更新的数据
%% @return {ok, NoticeId} | {error, Reason}
-spec update(integer(), map()) -> {ok, integer()} | {error, term()}.
update(NoticeId, Data) when is_integer(NoticeId), NoticeId > 0 ->
    % 验证数据
    case maps:is_key(title, Data) orelse maps:is_key(body, Data) of
        true ->
            Title = maps:get(title, Data, <<>>),
            Body = maps:get(body, Data, <<>>),
            case validate_length(Title, 200) andalso validate_length(Body, 2000) of
                false ->
                    {error, {string_too_long, field}};
                true ->
                    %% T7 归档写守卫（R3 #17 收口）：{group_notice, Id} → workspace
                    %% 行锁（FOR UPDATE）与写入同事务；{ok,1}/{ok,0} 语义保持。
                    case
                        workspace_guard:write_tx({group_notice, NoticeId}, fun(Conn) ->
                            group_notice_repo:update_tx(Conn, NoticeId, Data)
                        end)
                    of
                        {ok, 1} ->
                            {ok, NoticeId};
                        {ok, 0} ->
                            {error, not_found};
                        {error, Reason} ->
                            {error, Reason}
                    end
            end;
        false ->
            %% 无 title/body 字段的更新（publish 置状态等）：守卫同事务，结果原样
            workspace_guard:write_tx({group_notice, NoticeId}, fun(Conn) ->
                group_notice_repo:update_tx(Conn, NoticeId, Data)
            end)
    end;
update(_NoticeId, _Data) ->
    {error, invalid_notice_id}.

%% @doc 根据ID查询群公告
%% @param NoticeId 公告ID
%% @return {ok, Notice} | {error, not_found}
-spec find_by_id(integer()) -> {ok, map()} | {error, not_found}.
find_by_id(NoticeId) ->
    group_notice_repo:find_by_id(NoticeId).

%% @doc 分页查询群公告列表
%% @param GroupId 群组ID
%% @param Page 页码（从1开始）
%% @param Size 每页数量
%% @return {ok, {Total, List}} | {error, Reason}
-spec list_by_group_id(integer(), integer(), integer()) ->
    {ok, {integer(), [map()]}} | {error, term()}.
list_by_group_id(GroupId, Page, Size) ->
    case group_notice_repo:list_by_group_id(GroupId, Page, Size) of
        {ok, List} ->
            case group_notice_repo:count_by_group_id(GroupId) of
                {ok, Total} ->
                    {ok, {Total, List}};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 统计群组的公告数量
%% @param GroupId 群组ID
%% @return {ok, Count} | {error, Reason}
-spec count_by_group_id(integer()) -> {ok, integer()} | {error, term()}.
count_by_group_id(GroupId) ->
    group_notice_repo:count_by_group_id(GroupId).

%% @doc 软删除群公告
%% @param NoticeId 公告ID
%% @return ok | {error, Reason}
-spec soft_delete(integer()) -> ok | {error, term()}.
soft_delete(NoticeId) ->
    %% T7 归档写守卫（R3 #17 收口）：守卫与写入同事务
    notice_write_tx(NoticeId, fun(Conn) ->
        group_notice_repo:soft_delete_tx(Conn, NoticeId)
    end).

%% @doc 置顶公告
%% @param NoticeId 公告ID
%% @return ok | {error, Reason}
-spec pin(integer()) -> ok | {error, term()}.
pin(NoticeId) ->
    %% T7 归档写守卫（R3 #17 收口）：守卫与写入同事务
    notice_write_tx(NoticeId, fun(Conn) ->
        group_notice_repo:pin_tx(Conn, NoticeId)
    end).

%% @doc 取消置顶公告
%% @param NoticeId 公告ID
%% @return ok | {error, Reason}
-spec unpin(integer()) -> ok | {error, term()}.
unpin(NoticeId) ->
    %% T7 归档写守卫（R3 #17 收口）：守卫与写入同事务
    notice_write_tx(NoticeId, fun(Conn) ->
        group_notice_repo:unpin_tx(Conn, NoticeId)
    end).

%% @doc 标记公告为已读
%% @param NoticeId 公告ID
%% @return {ok, Notice} | {error, Reason}
-spec mark_as_read(integer()) -> {ok, map()} | skipped | {error, term()}.
mark_as_read(NoticeId) ->
    case
        workspace_guard:write_tx_or_skip({group_notice, NoticeId}, fun(Conn) ->
            group_notice_repo:increment_read_count_tx(Conn, NoticeId)
        end)
    of
        {written, Result} -> Result;
        skipped -> skipped;
        {error, _} = Error -> Error
    end.

%% @doc 分页查询群公告列表
%% @param Gid 群组ID
%% @param Column 查询列
%% @param Order 排序
%% @param Page 页码
%% @param Size 每页大小
%% @return {ok, map()} | {error, term()}
-spec page(integer(), binary(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page(Gid, Column, Order, Page, Size) ->
    Tb = group_notice_repo:tablename(),
    elib_pg:page_with_total(Tb, Column, #{group_id => Gid}, Order, Page, Size).

%% @doc 查询最新已发布公告
%% @param Gid 群组ID
%% @param Column 查询列
%% @return {ok, [map()]} | {error, term()}
-spec latest_published(integer(), binary()) -> {ok, [map()]} | {error, term()}.
latest_published(Gid, Column) ->
    Tb = group_notice_repo:tablename(),
    Sql =
        <<"SELECT ", Column/binary, " FROM ", Tb/binary,
            " WHERE status = 1 AND group_id = $1"
            " ORDER BY id desc">>,
    elib_pg:query(Sql, [Gid]).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 按公告 ID 的守卫事务写（pin/unpin/soft_delete 共用）：
%% {group_notice, NoticeId} 解析 → workspace 行锁（FOR UPDATE）→ WriteFun(Conn)，
%% 与归档事务线性化；{ok,_}/{ok,0} 语义与原自动提交版一致，
%% 稳定错误码（980）原样透传。
-spec notice_write_tx(integer(), fun((any()) -> {ok, integer()} | {error, term()})) ->
    ok | {error, term()}.
notice_write_tx(NoticeId, WriteFun) ->
    case workspace_guard:write_tx({group_notice, NoticeId}, WriteFun) of
        {ok, 0} -> {error, not_found};
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc 验证公告数据
%% @param Data 公告数据
%% @return ok | {error, Reason}
-spec validate_notice_data(map()) -> ok | {error, term()}.
validate_notice_data(Data) ->
    GroupId = maps:get(group_id, Data, undefined),
    UserId = maps:get(user_id, Data, undefined),
    case {GroupId, UserId} of
        {undefined, _} ->
            {error, {missing_field, group_id}};
        {_, undefined} ->
            {error, {missing_field, user_id}};
        {G, U} when is_integer(G), G > 0, is_integer(U), U > 0 ->
            ok;
        _ ->
            {error, invalid_param}
    end.

%% @doc 验证字符串长度
%% @param String 字符串
%% @param MaxLen 最大长度
%% @return true | false
-spec validate_length(binary(), integer()) -> boolean().
validate_length(String, MaxLen) when is_binary(String) ->
    byte_size(String) =< MaxLen;
validate_length(_, _) ->
    true.

%% ===================================================================
%% EUnit tests.
%% ===================================================================
