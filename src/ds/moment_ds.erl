-module(moment_ds).
-dialyzer({nowarn_function, [normalize_uid_list/1, encode_json/2]}).
%%%
% moment domain service
%%%
%% Internal domain service for moment_social. External callers should prefer moment_logic.

-export([create_post/2]).
-export([get_post/1, get_post_any/1]).
-export([delete_post/2]).
-export([delete_post_by_admin/1, delete_post_by_admin/2]).
-export([list_feed_candidates/2]).
-export([list_user_candidates/3]).
-export([can_view_post/2]).
-export([like_post/2, unlike_post/2]).
-export([add_comment/4, list_comments/3, delete_comment/3]).
-export([report_post/4]).
-export([list_post_acl/1, mention_visible/3]).
-export([has_liked/2]).
-export([liked_post_ids/2]).
-export([recent_likers_by_posts/2]).
-export([recent_comments_by_posts/2]).
-export([find_comment_by_id/1]).
-export([page_admin_posts/5]).
-export([list_reports_by_post/2]).
-export([page_admin_reports/3]).
-export([find_report_by_id/1]).
-export([resolve_report/4]).

-include("log.hrl").

-spec create_post(integer(), map()) -> {ok, integer()} | {error, any()}.
create_post(AuthorUid, Data) ->
    Content = maps:get(content, Data, <<>>),
    Media = maps:get(media, Data, []),
    Visibility = maps:get(visibility, Data, 1),
    AllowComment = maps:get(allow_comment, Data, true),
    AllowUids = maps:get(allow_uids, Data, []),
    DenyUids = maps:get(deny_uids, Data, []),
    AtUids = maps:get(at_uids, Data, []),
    Location = maps:get(location, Data, undefined),
    MediaJson = encode_json(Media, <<"[]">>),
    AtUidsJson = encode_json(AtUids, <<"[]">>),
    Now = elib_dt:now(),
    %% 2026-11-13（F4，门二十三 textguard business/shadow 两根实证）：时间线收件人
    %% 解析原先在 with_tx 体内求值，其归属读经 friend_ds:list_by_uid →
    %% friend_repo:list_by_uid（elib_pg 自动提交 SELECT）与
    %% user_denylist_repo:in_denylist（elib_pg:pluck 自动提交）——R1
    %% nested-connection 守卫（elib_pg:with_conn/2 在任意事务作用域内拒绝第二
    %% 连接）下必抛 {abort_tx, nested_connection_unsupported}，create_post 经
    %% normalize_error 归一为 {error,<<"发布动态失败">>}。解析仅依赖发帖者
    %% 好友/黑名单快照，与业务写行无锁序交互，提至事务体前语义等价（快照点
    %% 从写后提前到写前，收件人集合不受本事务影响），且事务体内不再有
    %% 自动提交读。visibility=2 时 Friends 虽不消费仍被严格求值的问题一并
    %% 消除（结果不变，失败面收窄）。
    Recipients = resolve_timeline_recipients(AuthorUid, Visibility, AllowUids, DenyUids),
    Mentions = [Uid || Uid <- normalize_uid_list(AtUids), Uid =/= AuthorUid],
    case
        elib_pg:with_tx(fun(Conn) ->
            PostData0 = #{
                author_uid => AuthorUid,
                content => Content,
                media => MediaJson,
                visibility => Visibility,
                allow_comment => AllowComment,
                at_uids => AtUidsJson,
                like_count => 0,
                comment_count => 0,
                status => 1,
                created_at => Now,
                updated_at => Now
            },
            %% location 无值时省略该列，落库走 DEFAULT NULL（向后兼容旧帖）
            PostData = maybe_put_location(PostData0, Location),
            case moment_post_repo:add(Conn, PostData) of
                {ok, PostId} ->
                    case
                        attachment_ds:bind_moment_scope_ref(
                            Conn, AuthorUid, media_object_keys(Media), PostId
                        )
                    of
                        ok -> ok;
                        {error, BindReason} -> throw({abort_tx, BindReason})
                    end,
                    case moment_post_acl_repo:replace_for_post(Conn, PostId, AllowUids, DenyUids) of
                        ok ->
                            case
                                moment_timeline_repo:upsert_batch(
                                    Conn, Recipients, PostId, AuthorUid, Now
                                )
                            of
                                {ok, _} ->
                                    ok = stage_mentions(
                                        Conn, PostId, AuthorUid, Visibility, Mentions
                                    ),
                                    ok = stage_timeline(
                                        Conn,
                                        PostId,
                                        AuthorUid,
                                        Visibility,
                                        Recipients,
                                        <<"moment_new">>,
                                        #{}
                                    ),
                                    ok = elib_pg:after_commit(
                                        Conn,
                                        {moment_acl, PostId},
                                        %% 缓存失效尽力而为：sync 不可用时
                                        %% invalidate 返回 {error,_} 不判提交后失败。
                                        fun() ->
                                            _ = imboy_cache:invalidate({moment_acl, PostId}),
                                            ok
                                        end
                                    ),
                                    {ok, PostId};
                                {error, Reason2} ->
                                    throw({abort_tx, Reason2})
                            end;
                        {error, Reason1} ->
                            throw({abort_tx, Reason1})
                    end;
                {error, Reason0} ->
                    throw({abort_tx, Reason0})
            end
        end)
    of
        {ok, PostId} ->
            {ok, PostId};
        {error, Reason} ->
            {error, Reason}
    end.

-spec get_post(integer()) -> map() | {error, any()}.
get_post(PostId) ->
    moment_post_repo:find_by_id(PostId).

-spec get_post_any(integer()) -> map() | {error, any()}.
get_post_any(PostId) ->
    moment_post_repo:find_any_by_id(PostId).

-spec delete_post(integer(), integer()) -> ok | {error, any()}.
delete_post(AuthorUid, PostId) when is_integer(AuthorUid), AuthorUid > 0 ->
    delete_with_notice(AuthorUid, AuthorUid, PostId).

%% System moderation does not carry a human operator.
-spec delete_post_by_admin(integer()) -> ok | {error, any()}.
delete_post_by_admin(PostId) ->
    delete_with_notice(admin, 0, PostId).

-spec delete_post_by_admin(integer(), pos_integer()) -> ok | {error, any()}.
delete_post_by_admin(PostId, AdminUid) when is_integer(AdminUid), AdminUid > 0 ->
    delete_with_notice(admin, AdminUid, PostId).

delete_with_notice(Actor, DeletedBy, PostId) ->
    elib_pg:with_tx(fun(Conn) ->
        ok = moment_notice_revision:prepare_delete_tx(Conn, PostId, Actor),
        %% Certify the original audience while the locked post is still live.
        case moment_timeline_repo:deletion_audience_tx(Conn, PostId) of
            {ok, Author, Visibility, Recipients} ->
                ok = stage_timeline(
                    Conn,
                    PostId,
                    Author,
                    Visibility,
                    Recipients,
                    <<"moment_deleted">>,
                    #{<<"deleted_by">> => DeletedBy}
                );
            {error, Error} ->
                throw({abort_tx, Error})
        end,
        Delete =
            case Actor of
                admin -> moment_post_repo:soft_delete_by_admin(Conn, PostId);
                _ -> moment_post_repo:soft_delete(Conn, PostId, Actor)
            end,
        case Delete of
            {ok, 1} ->
                case moment_timeline_repo:hide_by_post(Conn, PostId) of
                    {ok, _} -> ok;
                    {error, Reason} -> throw({abort_tx, Reason})
                end;
            {ok, _} when Actor =:= admin -> throw({abort_tx, not_found});
            {ok, _} ->
                throw({abort_tx, no_permission});
            {error, Reason} ->
                throw({abort_tx, Reason})
        end
    end).

stage_timeline(Conn, Post, Author, Visibility, Recipients, Action, Extra) ->
    Targets = lists:filtermap(
        fun(Uid) ->
            Certificate =
                case Uid =:= Author of
                    true -> {ok, <<"self">>};
                    false -> moment_notice_revision:certify_tx(Conn, Post, Author, Uid, Visibility)
                end,
            case Certificate of
                {ok, Witness} ->
                    {true,
                        {Uid, #{
                            <<"timeline_recipient">> => Uid, <<"visibility_witness">> => Witness
                        }}};
                hidden ->
                    false;
                {error, Reason} ->
                    throw({abort_tx, Reason})
            end
        end,
        Recipients
    ),
    Effect = <<Action/binary, ":", (integer_to_binary(Post))/binary>>,
    Payload = Extra#{<<"moment_id">> => Post, <<"author_uid">> => Author},
    case msg_s2c_ds:send_tx(Conn, 0, Targets, Action, Payload, Effect) of
        ok -> ok;
        {error, Error} -> throw({abort_tx, Error})
    end.

-spec list_feed_candidates(integer(), integer()) -> {ok, [map()]} | {error, any()}.
list_feed_candidates(Cursor, Limit) ->
    moment_post_repo:page_feed_candidates(Cursor, Limit).

-spec list_user_candidates(integer(), integer(), integer()) -> {ok, [map()]} | {error, any()}.
list_user_candidates(AuthorUid, Cursor, Limit) ->
    moment_post_repo:page_by_author(AuthorUid, Cursor, Limit).

-spec can_view_post(integer(), map()) -> boolean().
can_view_post(ViewerUid, Post) ->
    Status = maps:get(<<"status">>, Post, 0),
    AuthorUid = maps:get(<<"author_uid">>, Post, 0),
    Visibility = maps:get(<<"visibility">>, Post, 1),
    case Status =:= 1 andalso is_integer(AuthorUid) andalso AuthorUid > 0 of
        false ->
            false;
        true when ViewerUid =:= AuthorUid ->
            true;
        true ->
            case is_denied_between(ViewerUid, AuthorUid) of
                true ->
                    false;
                false ->
                    can_view_by_visibility(ViewerUid, AuthorUid, Visibility, Post)
            end
    end.

-spec like_post(integer(), integer()) -> {ok, changed | noop} | {error, any()}.
like_post(UserId, PostId) ->
    case moment_post_repo:find_by_id(PostId) of
        Post when is_map(Post), map_size(Post) > 0 ->
            case can_view_post(UserId, Post) of
                true ->
                    case
                        elib_pg:with_tx(fun(Conn) ->
                            case moment_like_repo:add(Conn, PostId, UserId) of
                                {ok, true} ->
                                    case moment_post_repo:increment_like_count(Conn, PostId, 1) of
                                        {ok, _} -> changed;
                                        {error, Reason1} -> throw({abort_tx, Reason1})
                                    end;
                                {ok, false} ->
                                    noop;
                                {error, Reason0} ->
                                    throw({abort_tx, Reason0})
                            end
                        end)
                    of
                        changed -> {ok, changed};
                        noop -> {ok, noop};
                        {error, Reason2} -> {error, Reason2}
                    end;
                false ->
                    {error, forbidden}
            end;
        _ ->
            {error, not_found}
    end.

-spec unlike_post(integer(), integer()) -> {ok, changed | noop} | {error, any()}.
unlike_post(UserId, PostId) ->
    case moment_post_repo:find_by_id(PostId) of
        Post when is_map(Post), map_size(Post) > 0 ->
            case can_view_post(UserId, Post) of
                true ->
                    case
                        elib_pg:with_tx(fun(Conn) ->
                            case moment_like_repo:remove(Conn, PostId, UserId) of
                                {ok, true} ->
                                    case moment_post_repo:increment_like_count(Conn, PostId, -1) of
                                        {ok, _} -> changed;
                                        {error, Reason1} -> throw({abort_tx, Reason1})
                                    end;
                                {ok, false} ->
                                    noop;
                                {error, Reason0} ->
                                    throw({abort_tx, Reason0})
                            end
                        end)
                    of
                        changed -> {ok, changed};
                        noop -> {ok, noop};
                        {error, Reason2} -> {error, Reason2}
                    end;
                false ->
                    {error, forbidden}
            end;
        _ ->
            {error, not_found}
    end.

-spec add_comment(integer(), integer(), binary(), integer()) -> {ok, integer()} | {error, any()}.
add_comment(UserId, PostId, Content, ReplyToUid0) ->
    case moment_post_repo:find_by_id(PostId) of
        #{<<"author_uid">> := AuthorUid} = Post ->
            AllowComment = maps:get(<<"allow_comment">>, Post, true),
            case AllowComment of
                false ->
                    {error, comment_closed};
                true ->
                    case can_view_post(UserId, Post) of
                        false ->
                            {error, forbidden};
                        true ->
                            ReplyToUid = normalize_optional_uid(ReplyToUid0),
                            Now = elib_dt:now(),
                            case
                                elib_pg:with_tx(fun(Conn) ->
                                    Data = #{
                                        post_id => PostId,
                                        user_id => UserId,
                                        reply_to_uid => ReplyToUid,
                                        content => Content,
                                        status => 1,
                                        created_at => Now,
                                        updated_at => Now
                                    },
                                    case moment_comment_repo:add(Conn, Data) of
                                        {ok, CommentId} ->
                                            case
                                                moment_post_repo:increment_comment_count(
                                                    Conn, PostId, 1
                                                )
                                            of
                                                {ok, 1} ->
                                                    ok = stage_comment_notice(
                                                        Conn, UserId, PostId, CommentId, AuthorUid
                                                    ),
                                                    {ok, CommentId};
                                                {ok, 0} ->
                                                    throw({abort_tx, not_found});
                                                {error, Reason1} ->
                                                    throw({abort_tx, Reason1})
                                            end;
                                        {error, Reason0} ->
                                            throw({abort_tx, Reason0})
                                    end
                                end)
                            of
                                {ok, CommentId} ->
                                    {ok, CommentId};
                                {error, {after_commit_failed, {ok, CommentId}, _Failures}} ->
                                    %% The comment and durable staging row already committed.
                                    {ok, CommentId};
                                {error, Reason2} ->
                                    {error, Reason2}
                            end
                    end
            end;
        _ ->
            {error, not_found}
    end.

stage_comment_notice(_Conn, Author, _Post, _Comment, Author) ->
    ok;
stage_comment_notice(Conn, Actor, Post, Comment, Author) ->
    Payload = #{
        <<"moment_id">> => Post,
        <<"comment_id">> => Comment,
        <<"from_uid">> => Actor,
        <<"author_uid">> => Author
    },
    Source = <<"moment-comment:", (integer_to_binary(Comment))/binary>>,
    case msg_s2c_ds:send_tx(Conn, 0, [Author], <<"moment_comment">>, Payload, Source) of
        ok -> ok;
        {error, Reason} -> throw({abort_tx, Reason})
    end.

-spec list_comments(integer(), integer(), integer()) -> {ok, [map()]} | {error, any()}.
list_comments(PostId, Cursor, Limit) ->
    moment_comment_repo:page_by_post(PostId, Cursor, Limit).

-spec delete_comment(integer(), integer(), integer()) -> ok | {error, any()}.
delete_comment(UserId, PostId, CommentId) ->
    Comment = moment_comment_repo:find_any_by_id(CommentId),
    Post = moment_post_repo:find_any_by_id(PostId),
    case {Comment, Post} of
        {CMap, PMap} when is_map(CMap), is_map(PMap), map_size(CMap) > 0, map_size(PMap) > 0 ->
            CommentPostId = maps:get(<<"post_id">>, CMap, 0),
            CommentOwner = maps:get(<<"user_id">>, CMap, 0),
            PostOwner = maps:get(<<"author_uid">>, PMap, 0),
            CommentStatus = maps:get(<<"status">>, CMap, 0),
            case CommentPostId =:= PostId andalso CommentStatus =:= 1 of
                false ->
                    {error, not_found};
                true ->
                    case UserId =:= CommentOwner orelse UserId =:= PostOwner of
                        false ->
                            {error, no_permission};
                        true ->
                            case
                                elib_pg:with_tx(fun(Conn) ->
                                    case moment_comment_repo:soft_delete(Conn, CommentId) of
                                        {ok, Count} when Count > 0 ->
                                            case
                                                moment_post_repo:increment_comment_count(
                                                    Conn, PostId, -1
                                                )
                                            of
                                                {ok, _} -> ok;
                                                {error, Reason1} -> throw({abort_tx, Reason1})
                                            end;
                                        {ok, _} ->
                                            ok;
                                        {error, Reason0} ->
                                            throw({abort_tx, Reason0})
                                    end
                                end)
                            of
                                ok ->
                                    ok;
                                {error, Reason2} ->
                                    {error, Reason2}
                            end
                    end
            end;
        _ ->
            {error, not_found}
    end.

-spec report_post(integer(), integer(), binary(), binary()) ->
    {ok, integer()} | {error, any()}.
report_post(UserId, PostId, Reason, Desc) ->
    case moment_post_repo:find_by_id(PostId) of
        Post when is_map(Post), map_size(Post) > 0 ->
            AuthorUid = maps:get(<<"author_uid">>, Post, 0),
            case UserId =:= AuthorUid of
                true ->
                    {error, invalid_reporter};
                false ->
                    moment_report_repo:upsert(PostId, UserId, Reason, Desc)
            end;
        _ ->
            {error, not_found}
    end.

-spec list_post_acl(integer()) -> {[integer()], [integer()]} | {error, term()}.
list_post_acl(PostId) ->
    Key = {moment_acl, PostId},
    Fun = fun() ->
        case moment_post_acl_repo:list_for_post(PostId) of
            {ok, Acl} -> Acl;
            {error, _} = Error -> imboy_cache:uncached(Error)
        end
    end,
    imboy_cache:memo(Fun, Key, 300).

-spec can_view_by_visibility(integer(), integer(), integer(), map()) -> boolean().
can_view_by_visibility(ViewerUid, AuthorUid, 0, _Post) ->
    ViewerUid > 0 andalso AuthorUid > 0;
can_view_by_visibility(ViewerUid, AuthorUid, 1, _Post) ->
    friend_ds:is_friend(AuthorUid, ViewerUid);
can_view_by_visibility(_ViewerUid, _AuthorUid, 2, _Post) ->
    false;
can_view_by_visibility(ViewerUid, _AuthorUid, 3, Post) ->
    PostId = maps:get(<<"id">>, Post, 0),
    case list_post_acl(PostId) of
        {AllowUids, _} when is_list(AllowUids) -> lists:member(ViewerUid, AllowUids);
        {error, _} -> false
    end;
can_view_by_visibility(ViewerUid, AuthorUid, 4, Post) ->
    case friend_ds:is_friend(AuthorUid, ViewerUid) of
        false ->
            false;
        true ->
            PostId = maps:get(<<"id">>, Post, 0),
            case list_post_acl(PostId) of
                {_, DenyUids} when is_list(DenyUids) -> not lists:member(ViewerUid, DenyUids);
                {error, _} -> false
            end
    end;
can_view_by_visibility(_ViewerUid, _AuthorUid, _Visibility, _Post) ->
    false.

-spec mention_visible(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, boolean()} | {error, term()}.
mention_visible(PostId, Author, Viewer) ->
    moment_post_repo:mention_visible(PostId, Author, Viewer).

stage_mentions(Conn, PostId, Author, Visibility, Recipients) ->
    Effect = <<"moment-at:", (integer_to_binary(PostId))/binary>>,
    lists:foreach(
        fun(Uid) ->
            case moment_notice_revision:certify_tx(Conn, PostId, Author, Uid, Visibility) of
                {ok, Witness} ->
                    Payload = #{
                        <<"moment_id">> => PostId,
                        <<"author_uid">> => Author,
                        <<"visibility_witness">> => Witness
                    },
                    case msg_s2c_ds:send_tx(Conn, 0, [Uid], <<"moment_at">>, Payload, Effect) of
                        ok -> ok;
                        {error, StageError} -> throw({abort_tx, StageError})
                    end;
                hidden ->
                    ok;
                {error, Reason} ->
                    throw({abort_tx, Reason})
            end
        end,
        Recipients
    ).

-spec resolve_timeline_recipients(integer(), integer(), [integer()], [integer()]) -> [integer()].
resolve_timeline_recipients(AuthorUid, Visibility, AllowUids0, DenyUids0) ->
    Friends = normalize_uid_list(friend_ds:list_by_uid(AuthorUid)),
    AllowUids = normalize_uid_list(AllowUids0),
    DenyUids = normalize_uid_list(DenyUids0),
    Base =
        case Visibility of
            2 -> [AuthorUid];
            3 -> [AuthorUid | AllowUids];
            4 -> [AuthorUid | [Uid || Uid <- Friends, not lists:member(Uid, DenyUids)]];
            _ -> [AuthorUid | Friends]
        end,
    lists:usort([Uid || Uid <- Base, Uid > 0, not is_denied_between(AuthorUid, Uid)]).

-spec normalize_uid_list(term()) -> [integer()].
normalize_uid_list(Uids) when is_list(Uids) ->
    lists:usort([Uid || Uid <- Uids, is_integer(Uid), Uid > 0]);
normalize_uid_list(_) ->
    [].

-spec normalize_optional_uid(term()) -> integer() | undefined.
normalize_optional_uid(undefined) ->
    undefined;
normalize_optional_uid(0) ->
    undefined;
normalize_optional_uid(Uid) when is_integer(Uid), Uid > 0 ->
    Uid;
normalize_optional_uid(_) ->
    undefined.

-spec is_denied_between(integer(), integer()) -> boolean().
is_denied_between(UidA, UidB) when UidA =< 0; UidB =< 0 ->
    true;
is_denied_between(UidA, UidB) ->
    try
        user_denylist_repo:in_denylist(UidA, UidB) > 0 orelse
            user_denylist_repo:in_denylist(UidB, UidA) > 0
    catch
        error:denylist_read_unavailable -> true
    end.

-spec maybe_put_location(map(), term()) -> map().
maybe_put_location(Data, Location) when is_map(Location), map_size(Location) > 0 ->
    Data#{location => encode_json(Location, <<"null">>)};
maybe_put_location(Data, _Location) ->
    Data.

-spec encode_json(term(), binary()) -> binary().
encode_json(Value, Default) ->
    try jsone:encode(Value, [native_utf8]) of
        Bin when is_binary(Bin) -> Bin;
        _ -> Default
    catch
        _:_ ->
            Default
    end.

%% G3: moment_logic 不应直调 moment_*_repo / thin DS wrappers

-spec has_liked(integer(), integer()) -> boolean().
has_liked(PostId, Uid) -> moment_like_repo:has_liked(PostId, Uid).

-spec liked_post_ids([integer()], integer()) -> {ok, [integer()]} | {error, any()}.
liked_post_ids(PostIds, Uid) -> moment_like_repo:liked_post_ids(PostIds, Uid).

%% @doc 批量查询多个动态各自最近 PerPostLimit 个点赞人。
%% 返回 {ok, [#{post_id, user_id, created_at}]}（薄封装，用户信息富化由 logic 负责）。
-spec recent_likers_by_posts([integer()], integer()) ->
    {ok, [map()]} | {error, any()}.
recent_likers_by_posts(PostIds, PerPostLimit) ->
    moment_like_repo:recent_likers_by_posts(PostIds, PerPostLimit).

%% @doc 批量查询多个动态各自最新 PerPostLimit 条评论。
%% 返回 {ok, [#{id, post_id, user_id, reply_to_uid, content, created_at}]}
%% （薄封装，昵称富化由 logic 负责）。
-spec recent_comments_by_posts([integer()], integer()) ->
    {ok, [map()]} | {error, any()}.
recent_comments_by_posts(PostIds, PerPostLimit) ->
    moment_comment_repo:recent_comments_by_posts(PostIds, PerPostLimit).

-spec find_comment_by_id(integer()) -> map() | {error, any()}.
find_comment_by_id(CommentId) -> moment_comment_repo:find_by_id(CommentId).

-spec page_admin_posts(binary() | undefined, integer(), integer(), integer(), integer()) ->
    {ok, map()} | {error, any()}.
page_admin_posts(Keyword, Uid, Status, Page, Size) ->
    moment_post_repo:page_admin(Keyword, Uid, Status, Page, Size).

-spec list_reports_by_post(integer(), integer()) -> {ok, [map()]} | {error, any()}.
list_reports_by_post(PostId, Limit) -> moment_report_repo:list_by_post(PostId, Limit).

-spec page_admin_reports(integer(), integer(), integer()) -> {ok, map()} | {error, any()}.
page_admin_reports(Status, Page, Size) -> moment_report_repo:page_admin(Status, Page, Size).

-spec find_report_by_id(integer()) -> map() | {error, any()}.
find_report_by_id(ReportId) -> moment_report_repo:find_by_id(ReportId).

-spec resolve_report(integer(), integer(), binary() | undefined, integer()) ->
    {ok, non_neg_integer()} | {error, any()}.
resolve_report(ReportId, Result, Note, AdmUid) ->
    moment_report_repo:resolve(ReportId, Result, Note, AdmUid).

%% @doc 从媒体列表提取所有 object_key（图片 url、视频 url + cover_url），
%% 用于同一发帖事务中的附件绑定。过滤空值并去重。
-spec media_object_keys(list()) -> [binary()].
media_object_keys(Media) when is_list(Media) ->
    Keys = lists:flatmap(
        fun
            (M) when is_map(M) ->
                [maps:get(<<"url">>, M, <<>>), maps:get(<<"cover_url">>, M, <<>>)];
            (_) ->
                []
        end,
        Media
    ),
    lists:usort([K || K <- Keys, is_binary(K), K =/= <<>>]);
media_object_keys(_) ->
    [].
