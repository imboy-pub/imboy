-module(moment_notice_revision).
-moduledoc "Fence moment deletion before publishing or replaying a mention.".
-export([
    prepare_author_delete_tx/2, certify_tx/5, visible/4, timeline_visible/3, timeline_payload/3
]).
-export([prepare_delete_tx/3, prepare_deny_tx/3, prepare_unfriend_tx/3, lock_deny_pair_tx/3]).

-spec prepare_delete_tx(pid(), pos_integer(), pos_integer() | admin) -> ok.
prepare_delete_tx(Conn, PostId, Actor) ->
    case moment_post_repo:lock_deletable_tx(Conn, PostId, Actor) of
        {ok, true} ->
            maybe_prepare_tx(Conn, post_key(PostId), fun(C) -> snapshot(C, PostId) end),
            ok;
        {ok, false} when Actor =:= admin -> throw({abort_tx, not_found});
        {ok, false} ->
            throw({abort_tx, no_permission});
        {error, Reason} ->
            throw({abort_tx, Reason})
    end.

snapshot(Conn, PostId) ->
    case moment_post_repo:notice_live_tx(Conn, PostId) of
        {ok, true} -> {ok, <<1>>};
        {ok, false} -> {ok, <<0>>};
        {error, _} = Error -> Error
    end.

-spec prepare_deny_tx(pid(), pos_integer(), pos_integer()) -> ok.
prepare_deny_tx(Conn, A, B) ->
    maybe_prepare_tx(Conn, deny_key(A, B), deny_snapshot(A, B)),
    ok.

%% Same advisory transaction lock as prepare_deny_tx/3. A Bot grant holds it
%% through the final DB check and publishing the frozen Ra proof versions.
-spec lock_deny_pair_tx(pid(), pos_integer(), pos_integer()) -> ok | {error, term()}.
lock_deny_pair_tx(Conn, A, B) ->
    journal_revision_repo:lock_tx(Conn, deny_key(A, B)).

deny_key(A, B) ->
    <<"moment-deny:", (integer_to_binary(min(A, B)))/binary, ":",
        (integer_to_binary(max(A, B)))/binary>>.

deny_snapshot(A, B) ->
    fun(Conn) ->
        case user_denylist_repo:pair_denied_tx(Conn, A, B) of
            {ok, true} -> {ok, <<1>>};
            {ok, false} -> {ok, <<0>>};
            {error, _} = Error -> Error
        end
    end.

%% A relationship removal invalidates previous friend-only witnesses. A later
%% friendship must be observed afresh by PostgreSQL before certifying a notice.
-spec prepare_unfriend_tx(pid(), pos_integer(), pos_integer()) -> ok.
prepare_unfriend_tx(Conn, A, B) ->
    maybe_prepare_tx(Conn, friendship_key(A, B), fun friendship_snapshot/1),
    ok.

-spec friendship_revision(pos_integer(), pos_integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
friendship_revision(A, B) ->
    case journal_revision_guard:tenant_opt() of
        %% #295 Route A: without a bound lease tenant there is no fence to
        %% observe; the relationship revision degrades to 0.
        none ->
            {ok, 0};
        {ok, _Tenant} ->
            case journal_revision_guard:read(friendship_key(A, B), fun friendship_snapshot/1) of
                {resolved, Revision, <<>>} -> {ok, Revision};
                missing -> {ok, 0};
                {error, _} = Error -> Error;
                _ -> {error, invalid_friendship_revision}
            end
    end.

friendship_snapshot(_Conn) -> {ok, <<>>}.

friendship_key(A, B) ->
    <<"moment-friend:", (integer_to_binary(min(A, B)))/binary, ":",
        (integer_to_binary(max(A, B)))/binary>>.

-spec prepare_author_delete_tx(pid(), pos_integer()) -> ok.
prepare_author_delete_tx(Conn, Author) ->
    case moment_post_repo:author_has_posts_tx(Conn, Author) of
        {ok, true} ->
            maybe_prepare_tx(Conn, author_key(Author), author_snapshot(Author)),
            ok;
        {ok, false} ->
            ok;
        {error, Reason} ->
            throw({abort_tx, Reason})
    end.

author_snapshot(Author) ->
    fun(Conn) ->
        case moment_post_repo:author_exists_tx(Conn, Author) of
            {ok, true} -> {ok, <<1>>};
            {ok, false} -> {ok, <<0>>};
            {error, _} = Error -> Error
        end
    end.

author_key(Author) -> <<"moment-author:", (integer_to_binary(Author))/binary>>.

-spec certify_tx(pid(), pos_integer(), pos_integer(), pos_integer(), integer()) ->
    {ok, binary()} | hidden | {error, term()}.
certify_tx(Conn, Post, Author, Viewer, Visibility) ->
    %% Sample the revocation epoch before the SQL visibility read. A removal
    %% racing either side of that read invalidates the resulting witness.
    case witness(Visibility, Author, Viewer) of
        {ok, Witness} ->
            case moment_post_repo:mention_visible_tx(Conn, Post, Author, Viewer) of
                {ok, true} -> {ok, Witness};
                {ok, false} -> hidden;
                {error, _} = Error -> Error
            end;
        Other ->
            Other
    end.

witness(Visibility, _, _) when Visibility =:= 0; Visibility =:= 3 ->
    {ok, <<"post">>};
witness(Visibility, Author, Viewer) when Visibility =:= 1; Visibility =:= 4 ->
    case friendship_revision(Author, Viewer) of
        {ok, Revision} -> {ok, <<"friend:", (integer_to_binary(Revision))/binary>>};
        {error, _} = Error -> Error
    end;
witness(_, _, _) ->
    hidden.

-spec visible(pos_integer(), pos_integer(), pos_integer(), binary()) ->
    {ok, boolean()} | {error, term()}.
visible(Post, Author, Viewer, Witness) ->
    visible(Post, Author, Viewer, Witness, mention).

-spec timeline_payload(binary(), map(), pos_integer()) -> {ok, map() | false} | {error, term()}.
timeline_payload(Action, Payload, Viewer) ->
    case timeline_visible(Action, Payload, Viewer) of
        {ok, true} ->
            Field =
                case Action of
                    <<"moment_new">> -> <<"author_uid">>;
                    <<"moment_deleted">> -> <<"deleted_by">>
                end,
            %% Decimal wire IDs preserve TSID precision on Web.
            Fields = maps:with([<<"moment_id">>, Field], Payload),
            {ok, maps:map(fun(_, Id) -> integer_to_binary(Id) end, Fields)};
        Other ->
            Other
    end.

-spec timeline_visible(binary(), map(), pos_integer()) -> {ok, boolean()} | {error, term()}.
timeline_visible(
    Action,
    #{
        <<"moment_id">> := Post,
        <<"author_uid">> := Author,
        <<"timeline_recipient">> := Viewer,
        <<"visibility_witness">> := Witness
    } = Payload,
    Viewer
) when
    is_integer(Post),
    Post > 0,
    is_integer(Author),
    Author > 0,
    is_integer(Viewer),
    Viewer > 0,
    is_binary(Witness)
->
    Actor = maps:get(<<"deleted_by">>, Payload, undefined),
    case Action of
        <<"moment_new">> when Actor =:= undefined ->
            visible(Post, Author, Viewer, Witness, created);
        <<"moment_deleted">> when is_integer(Actor), Actor >= 0 ->
            visible(Post, Author, Viewer, Witness, deleted);
        _ ->
            {error, invalid_moment_event}
    end;
timeline_visible(_, _, _) ->
    {error, invalid_moment_recipient}.

visible(Post, Author, Viewer, Witness, Mode) ->
    AuthorKey = author_key(Author),
    PostKey = post_key(Post),
    DenyKey = deny_key(Author, Viewer),
    FriendKey = friendship_key(Author, Viewer),
    Facts = [
        {AuthorKey, author_snapshot(Author)},
        {PostKey, fun(Conn) -> snapshot(Conn, Post) end},
        {DenyKey, deny_snapshot(Author, Viewer)}
    ],
    Required =
        case Witness of
            <<"self">> -> Facts;
            <<"post">> -> Facts;
            _ -> [{FriendKey, fun friendship_snapshot/1} | Facts]
        end,
    case fence_states(Required) of
        {ok, #{AuthorKey := AuthorState, PostKey := PostState, DenyKey := DenyState} = States} ->
            PublicFacts = [
                live_state(AuthorState), post_matches(Mode, PostState), not_denied(DenyState)
            ],
            case lists:member(invalid, PublicFacts) of
                true ->
                    {error, invalid_moment_visibility_snapshot};
                false ->
                    case lists:all(fun(X) -> X end, PublicFacts) of
                        true ->
                            check_recipient(
                                Mode,
                                Post,
                                Author,
                                Viewer,
                                Witness,
                                maps:get(FriendKey, States, missing)
                            );
                        false ->
                            {ok, false}
                    end
            end;
        {error, _} = Error ->
            Error
    end.

%% #295 Route A: a bound tenant reconciles the fence states through the
%% Journal lease; without a lease tenant the same authoritative PostgreSQL
%% snapshots decide directly (fence revisions read as 0).
fence_states(Required) ->
    case journal_revision_guard:tenant_opt() of
        {ok, _Tenant} -> journal_revision_guard:read_many(Required);
        none -> pg_states(Required)
    end.

pg_states(Required) ->
    try
        elib_pg:with_tx(fun(Conn) ->
            maps:from_list([{Key, pg_state(Snapshot, Conn)} || {Key, Snapshot} <- Required])
        end)
    of
        States when is_map(States) -> {ok, States};
        {error, Reason} -> {error, Reason}
    catch
        throw:{abort_tx, Reason} -> {error, Reason}
    end.

pg_state(Snapshot, Conn) ->
    case Snapshot(Conn) of
        {ok, Value} -> {resolved, 0, Value};
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

%% Ordinary product-core fences run without the Journal on instances that
%% bind no lease tenant; enterprise slices must keep the fail-closed guard
%% contract and never route through this helper.
maybe_prepare_tx(Conn, Key, Snapshot) ->
    case journal_revision_guard:tenant_opt() of
        {ok, _Tenant} ->
            _ = journal_revision_guard:prepare_tx(Conn, Key, Snapshot),
            ok;
        none ->
            ok
    end.

%% A missing fact means no known deletion, never a tombstone.
post_matches(deleted, {resolved, _, <<0>>}) -> true;
post_matches(deleted, {resolved, _, <<1>>}) -> false;
post_matches(deleted, _) -> invalid;
post_matches(_, State) -> live_state(State).

live_state(missing) -> true;
live_state({resolved, _, <<1>>}) -> true;
live_state({resolved, _, <<0>>}) -> false;
live_state(_) -> invalid.

not_denied(missing) -> true;
not_denied({resolved, _, <<0>>}) -> true;
not_denied({resolved, _, <<1>>}) -> false;
not_denied(_) -> invalid.

check_recipient(Mode, _, Author, Author, <<"self">>, _) when Mode =/= mention -> {ok, true};
check_recipient(_, _, Author, Author, _, _) ->
    {ok, false};
check_recipient(_, _, _, _, <<"post">>, _) ->
    {ok, true};
check_recipient(Mode, Post, Author, Viewer, <<"friend:", Text/binary>>, State) when
    byte_size(Text) =< 19
->
    Revision =
        case State of
            missing -> 0;
            {resolved, Value, <<>>} -> Value;
            _ -> invalid
        end,
    case is_integer(Revision) of
        false ->
            {error, invalid_friendship_revision};
        true ->
            case integer_to_binary(Revision) of
                Text -> {ok, true};
                _ when Mode =:= mention -> moment_post_repo:mention_visible(Post, Author, Viewer);
                _ -> {ok, false}
            end
    end;
check_recipient(_, _, _, _, _, _) ->
    {error, invalid_moment_visibility_witness}.

post_key(Post) -> <<"moment-post:", (integer_to_binary(Post))/binary>>.
