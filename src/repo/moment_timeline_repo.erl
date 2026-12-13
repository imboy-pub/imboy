-module(moment_timeline_repo).
%%%
% moment_timeline repository
%%%
%% Internal persistence detail for the moment_social domain.

-export([upsert_batch/5, deletion_audience_tx/2]).
-export([hide_by_post/1, hide_by_post/2]).

-include("log.hrl").

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"moment_timeline">>).

-spec upsert_batch(any(), [integer()], integer(), integer(), binary()) ->
    {ok, non_neg_integer()} | {error, any()}.
upsert_batch(_Conn, [], _PostId, _AuthorUid, _RankAt) ->
    {ok, 0};
upsert_batch(Conn, RecipientUids0, PostId, AuthorUid, RankAt) ->
    RecipientUids = lists:usort([Uid || Uid <- RecipientUids0, is_integer(Uid), Uid > 0]),
    Rows = [
        [elib_tsid:generate(moment_timeline), Uid, PostId, AuthorUid, RankAt, 1, RankAt]
     || Uid <- RecipientUids
    ],
    Tb = tablename(),
    {Sql0, Params} = elib_pg_sql:insert_batch(
        Tb,
        [id, recipient_uid, post_id, author_uid, rank_at, status, created_at],
        Rows
    ),
    Sql = [
        Sql0,
        <<
            " ON CONFLICT (recipient_uid, post_id) DO UPDATE SET "
            "author_uid = EXCLUDED.author_uid, "
            "rank_at = EXCLUDED.rank_at, "
            "status = 1"
        >>
    ],
    elib_pg:execute_count(Conn, Sql, Params).

-spec hide_by_post(integer()) -> {ok, non_neg_integer()} | {error, any()}.
hide_by_post(PostId) ->
    Tb = tablename(),
    Data = #{status => 0},
    elib_pg:update(Tb, Data, <<"post_id = $1">>, [PostId]).

-spec hide_by_post(any(), integer()) -> {ok, non_neg_integer()} | {error, any()}.
hide_by_post(Conn, PostId) ->
    Tb = tablename(),
    Data = #{status => 0},
    elib_pg:update(Conn, Tb, Data, <<"post_id = $1">>, [PostId]).

%% The caller holds the post lock. Never infer prior visibility from today's friend list.
-spec deletion_audience_tx(pid(), pos_integer()) ->
    {ok, pos_integer(), integer(), [pos_integer()]} | {error, term()}.
deletion_audience_tx(Conn, Post) ->
    Sql =
        <<"SELECT p.author_uid,p.visibility,t.recipient_uid FROM public.moment_post p ",
            "LEFT JOIN public.moment_timeline t ON t.post_id=p.id AND t.status=1 ",
            "AND t.author_uid=p.author_uid WHERE p.id=$1 AND p.status<>-1">>,
    case elib_pg:query(Conn, Sql, [Post]) of
        {ok, [#{<<"author_uid">> := Author, <<"visibility">> := Visibility} | _] = Rows} ->
            Uids = [U || #{<<"recipient_uid">> := U} <- Rows, is_integer(U), U > 0],
            {ok, Author, Visibility, lists:usort([Author | Uids])};
        {ok, []} ->
            {error, not_found};
        {error, _} = Error ->
            Error
    end.
