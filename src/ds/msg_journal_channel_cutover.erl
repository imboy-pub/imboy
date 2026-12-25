-module(msg_journal_channel_cutover).
-moduledoc "Coordinate the channel PostgreSQL write fence with a Journal revision.".
-export([
    prepare_tx/2,
    ownership_precondition/1,
    prepare_status_change_tx/2,
    status_precondition/1,
    personal_status_precondition/1
]).
-export([prepare_publication_info_tx/2, publication_info/1, backfill_publication_info/2]).
-export([
    personal_moderation_precondition/1,
    publish_moderation_precondition/1,
    replay_status_precondition/1,
    mutation_status_precondition/1,
    publish_parent_preconditions/2,
    verify_publish_receipt/2
]).
-export([
    prepare_workspace_status_tx/2,
    prepare_audience_change_tx/2,
    audience_precondition/2,
    audience_for_write/1,
    replicate_audience/2
]).

-spec prepare_tx(pid(), pos_integer()) -> ok.
prepare_tx(Conn, Channel) when is_integer(Channel), Channel > 0 ->
    case channel_repo:lock_feed_parent_tx(Conn, Channel) of
        {ok, Parent} -> prepare_locked_tx(Conn, Channel, Parent);
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

prepare_locked_tx(Conn, Channel, Parent) ->
    case channel_repo:feed_owner_tx(Conn, Channel, lock) of
        {ok, [#{<<"journal_feed_owned">> := false}]} ->
            _ = journal_revision_guard:prepare_tx(
                Conn, ownership_key(Channel), ownership_snapshot(Channel)
            ),
            ok = prepare_status_tx(Conn, Channel),
            ok = channel_admin_revision:prepare_posting_baseline_tx(Conn, Channel),
            ok = msg_journal_workspace_member_revision:prepare_channel_baseline_tx(Conn, Channel),
            ok = prepare_organization_baseline_tx(Conn, Channel, Parent),
            ok = prepare_audience_tx(Conn, Channel),
            ok = prepare_publication_info(Conn, Channel),
            mark_owned_tx(Conn, Channel);
        {ok, [#{<<"journal_feed_owned">> := true}]} ->
            Key = ownership_key(Channel),
            Snapshot = ownership_snapshot(Channel),
            ok = prepare_status_tx(Conn, Channel),
            ok = channel_admin_revision:prepare_posting_baseline_tx(Conn, Channel),
            ok = msg_journal_workspace_member_revision:prepare_channel_baseline_tx(Conn, Channel),
            ok = prepare_organization_baseline_tx(Conn, Channel, Parent),
            ok = prepare_audience_tx(Conn, Channel),
            ok = prepare_publication_info(Conn, Channel),
            elib_pg:after_commit(Conn, {journal_revision_guard, Key}, fun() ->
                journal_revision_guard:reconcile(Key, Snapshot)
            end);
        {ok, []} ->
            elib_pg:abort({abort_tx, channel_not_found});
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

%% The projection bootstrap carries only display data. Current access is
%% independently checked before any message or display data leaves Backend.
-spec prepare_publication_info_tx(pid(), pos_integer()) -> ok.
prepare_publication_info_tx(Conn, Channel) ->
    case channel_repo:feed_owner_tx(Conn, Channel, lock) of
        {ok, [#{<<"journal_feed_owned">> := true}]} -> prepare_publication_info(Conn, Channel);
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

prepare_publication_info(Conn, Channel) ->
    _ = journal_revision_guard:prepare_tx(
        Conn, publication_info_key(Channel), publication_snapshot(Channel)
    ),
    ok.

publication_snapshot(Channel) ->
    fun(Conn) ->
        case channel_repo:find_by_id_tx(Conn, Channel, <<"name,creator_uid">>) of
            #{<<"name">> := Name, <<"creator_uid">> := Creator} when
                is_binary(Name), byte_size(Name) > 0, is_integer(Creator), Creator > 0
            ->
                {ok, <<Creator:64/unsigned, (display_name(Name))/binary>>};
            {error, _} = Error ->
                Error;
            _ ->
                {error, channel_publication_info_missing}
        end
    end.

-spec backfill_publication_info(non_neg_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
backfill_publication_info(After, Limit) when
    is_integer(After), After >= 0, is_integer(Limit), Limit > 0, Limit =< 100
->
    case channel_repo:owned_feed_ids_after(After, Limit) of
        {ok, Rows} -> backfill_publication_rows(Rows, After, 0, length(Rows) < Limit);
        {error, _} = Error -> Error
    end;
backfill_publication_info(_, _) ->
    {error, invalid_page}.

backfill_publication_rows([], Cursor, Count, Done) ->
    {ok, #{cursor => Cursor, verified => Count, done => Done}};
backfill_publication_rows([#{<<"id">> := Channel} | Rest], Cursor, Count, Done) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        case channel_repo:feed_owner_tx(Conn, Channel, lock) of
            {ok, [#{<<"journal_feed_owned">> := true}]} ->
                journal_revision_guard:verified_revision_tx(
                    Conn,
                    publication_info_key(Channel),
                    publication_snapshot(Channel)
                );
            {ok, _} ->
                {error, channel_feed_not_owned};
            {error, _} = Error ->
                Error
        end
    end),
    case Result of
        {ok, _, _} -> backfill_publication_rows(Rest, Channel, Count + 1, Done);
        _ -> {error, #{cursor => Cursor, channel => Channel, reason => Result}}
    end.

display_name(Name) when byte_size(Name) =< 248 -> Name;
display_name(<<Prefix:248/binary, _/binary>>) ->
    case unicode:characters_to_binary(Prefix) of
        Complete when is_binary(Complete) -> Complete;
        {incomplete, Complete, _} -> Complete
    end.

-spec publication_info(pos_integer()) -> map().
publication_info(Channel) ->
    Key = publication_info_key(Channel),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {resolved, _, <<Creator:64/unsigned, Name/binary>>}}} when
            Creator > 0, byte_size(Name) > 0
        ->
            #{
                <<"id">> => integer_to_binary(Channel),
                <<"creator_id">> => integer_to_binary(Creator),
                <<"name">> => Name
            };
        _ ->
            #{}
    end.

publication_info_key(Channel) ->
    <<"channel-feed-publication-info:", (integer_to_binary(Channel))/binary>>.

prepare_organization_baseline_tx(Conn, Channel, [#{<<"organization_id">> := Organization}]) when
    is_integer(Organization), Organization > 0
->
    _ = msg_journal_organization_lifecycle_revision:prepare_tx(Conn, Organization),
    case organization_member_repo:active_channel_users_tx(Conn, Organization, Channel) of
        {ok, Users} ->
            lists:foreach(
                fun(#{<<"user_id">> := User}) ->
                    _ = msg_journal_organization_member_revision:prepare_tx(
                        Conn, Organization, User
                    )
                end,
                Users
            );
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end;
prepare_organization_baseline_tx(_, _, _) ->
    ok.

-spec ownership_precondition(pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
ownership_precondition(Channel) when is_integer(Channel), Channel > 0 ->
    Key = ownership_key(Channel),
    case journal_revision_guard:read(Key, ownership_snapshot(Channel)) of
        {resolved, Revision, <<"owned">>} -> {ok, {Key, Revision, <<"owned">>}};
        {error, _} = Error -> Error;
        _ -> {error, channel_feed_not_owned}
    end.

-spec prepare_status_change_tx(pid(), pos_integer()) -> ok.
prepare_status_change_tx(Conn, Channel) ->
    case channel_repo:feed_owner_tx(Conn, Channel, lock) of
        {ok, [#{<<"journal_feed_owned">> := true}]} ->
            ok = prepare_status_tx(Conn, Channel),
            case channel_repo:set_feed_status_context_tx(Conn, Channel) of
                ok -> ok;
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end;
        {ok, _} ->
            ok;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

-spec prepare_workspace_status_tx(pid(), pos_integer()) -> ok.
prepare_workspace_status_tx(Conn, Workspace) ->
    case channel_repo:workspace_owned_feeds_tx(Conn, Workspace) of
        {ok, []} ->
            ok;
        {ok, Feeds} ->
            lists:foreach(
                fun(#{<<"id">> := Channel}) -> ok = prepare_status_tx(Conn, Channel) end, Feeds
            ),
            case channel_repo:set_workspace_feed_status_context_tx(Conn, Workspace) of
                ok -> ok;
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

-spec prepare_status_tx(pid(), pos_integer()) -> ok.
prepare_status_tx(Conn, Channel) ->
    _ = journal_revision_guard:prepare_tx(Conn, status_key(Channel), status_snapshot(Channel)),
    ok.

-spec prepare_audience_change_tx(pid(), pos_integer()) -> ok.
prepare_audience_change_tx(Conn, Channel) ->
    case channel_repo:feed_owner_tx(Conn, Channel, lock) of
        {ok, [#{<<"journal_feed_owned">> := true}]} ->
            case channel_subscription_repo:audience_context_present_tx(Conn, Channel) of
                {ok, true} ->
                    ok;
                {ok, false} ->
                    ok = prepare_audience_tx(Conn, Channel),
                    case channel_subscription_repo:set_audience_context_tx(Conn, Channel) of
                        ok -> ok;
                        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
                    end;
                {error, Reason} ->
                    elib_pg:abort({abort_tx, Reason})
            end;
        {ok, _} ->
            ok;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

-spec prepare_audience_tx(pid(), pos_integer()) -> ok.
prepare_audience_tx(Conn, Channel) ->
    _ = journal_revision_guard:prepare_tx(
        Conn,
        audience_key(Channel),
        audience_snapshot(Channel),
        fun() -> replicate_after_audience_change(Channel) end
    ),
    ok.

replicate_after_audience_change(Channel) ->
    case ownership_precondition(Channel) of
        {ok, _} ->
            case replicate_audience(Channel, msg_journal_projector:timeout_ms()) of
                {error, unsupported_command} -> ok;
                Result -> Result
            end;
        {error, channel_feed_not_owned} ->
            ok;
        {error, _} = Error ->
            Error
    end.

-spec audience_for_write(pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}, [map()]} | {error, term()}.
audience_for_write(Channel) ->
    Cache = {local_cache, journal_channel_audience, Channel},
    case imboy_cache:get(Cache) of
        {ok, Rows} ->
            case audience_precondition(Channel, Rows) of
                {ok, Fence} -> {ok, Fence, Rows};
                {error, channel_feed_audience_changed} -> restore_audience(Channel, Cache);
                {error, _} = Error -> Error
            end;
        undefined ->
            restore_audience(Channel, Cache)
    end.

%% A different node can recover the last committed audience without trusting
%% stale membership. The current Ra fence remains authoritative for the digest.
restore_audience(Channel, Cache) ->
    Timeout = msg_journal_projector:timeout_ms(),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            case audience_command(Tenant, {read, Channel}, audience_time_left(Deadline)) of
                {ok, {ok, Fence, Rows}, _} ->
                    cache_audience(Cache, Fence, Rows);
                _ ->
                    Scope = <<"channel:", (integer_to_binary(Channel))/binary>>,
                    Partition = imboy_journal:fenced_event_partition(Tenant, Scope),
                    case recover_audience(Channel, Partition, Deadline) of
                        {ok, Fence, Rows} -> cache_audience(Cache, Fence, Rows);
                        {error, _} -> load_audience(Channel, Cache)
                    end
            end;
        _ ->
            load_audience(Channel, Cache)
    end.

-spec replicate_audience(pos_integer(), pos_integer()) -> ok | {error, term()}.
replicate_audience(Channel, Timeout) when is_integer(Timeout), Timeout > 0 ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            case audience_for_write(Channel) of
                {ok, {_, Revision, _}, Rows} ->
                    case
                        audience_command(
                            Tenant, {put, Channel, Revision, Rows}, audience_time_left(Deadline)
                        )
                    of
                        {ok, ok, _} -> ok;
                        {ok, {error, Reason}, _} -> {error, Reason};
                        {error, Reason} -> {error, Reason};
                        _ -> {error, channel_feed_audience_unavailable}
                    end;
                {error, _} = Error ->
                    Error
            end;
        _ ->
            {error, channel_feed_audience_unavailable}
    end.

audience_command(Tenant, Operation, Timeout) ->
    try
        msg_journal_route_ops:channel_audience(Tenant, Operation, Timeout)
    catch
        error:undef -> {error, unsupported_command}
    end.

recover_audience(Channel, Partition, Deadline) ->
    case msg_journal_route_lease:partition_head(Partition, audience_time_left(Deadline)) of
        {ok, {{_, _}, Head}, _} when is_integer(Head), Head > 0 ->
            case
                msg_journal_route_ops:read_partition_page(
                    Partition, Head, 1, audience_time_left(Deadline)
                )
            of
                {ok, {ok, [#{partition_key := Partition, partition_seq := Head} = Event]}, _} ->
                    verify_audience_event(Channel, Event, Deadline);
                _ ->
                    {error, channel_feed_audience_unavailable}
            end;
        _ ->
            {error, channel_feed_audience_unavailable}
    end.

verify_audience_event(Channel, #{payload := Payload} = Event, Deadline) when is_binary(Payload) ->
    case msg_journal_route_lease:verify_fenced_event(Event, audience_time_left(Deadline)) of
        {ok, ok, _} ->
            try json:decode(Payload) of
                #{
                    <<"domain">> := <<"channel_feed">>,
                    <<"channel_id">> := Channel,
                    <<"recipients">> := Rows
                } ->
                    case audience_precondition(Channel, Rows) of
                        {ok, Fence} -> {ok, Fence, Rows};
                        {error, _} = Error -> Error
                    end;
                _ ->
                    {error, invalid_channel_feed_audience}
            catch
                error:_ -> {error, invalid_channel_feed_audience}
            end;
        _ ->
            {error, channel_feed_audience_unavailable}
    end;
verify_audience_event(_, _, _) ->
    {error, invalid_channel_feed_audience}.

audience_time_left(Deadline) ->
    max(1, Deadline - erlang:monotonic_time(millisecond)).

load_audience(Channel, Cache) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            channel_subscription_repo:active_generations_tx(Conn, Channel)
        end)
    of
        {ok, Rows} ->
            case audience_precondition(Channel, Rows) of
                {ok, Fence} -> cache_audience(Cache, Fence, Rows);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

cache_audience(Cache, Fence, Rows) ->
    Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
    ok = imboy_cache:set(Cache, Rows, Ttl),
    {ok, Fence, Rows}.

-spec audience_precondition(pos_integer(), [map()]) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
audience_precondition(Channel, Rows) ->
    Key = audience_key(Channel),
    case audience_digest(Rows) of
        {ok, Digest} ->
            case journal_revision_guard:read(Key, audience_snapshot(Channel)) of
                {resolved, Revision, Digest} -> {ok, {Key, Revision, Digest}};
                {resolved, _, _} -> {error, channel_feed_audience_changed};
                {error, _} = Error -> Error;
                _ -> {error, channel_feed_audience_unavailable}
            end;
        {error, _} = Error ->
            Error
    end.

audience_key(Channel) ->
    <<"channel-feed-audience:", (integer_to_binary(Channel))/binary>>.

audience_snapshot(Channel) ->
    fun(Conn) ->
        case channel_subscription_repo:active_generations_tx(Conn, Channel) of
            {ok, Rows} -> audience_digest(Rows);
            {error, _} = Error -> Error
        end
    end.

audience_digest(Rows) when is_list(Rows) ->
    Entries = [
        {User, Generation, Until}
     || #{
            <<"user_id">> := User,
            <<"activation_version">> := Generation,
            <<"valid_until_ms">> := Until
        } = Row <- Rows,
        map_size(Row) =:= 3,
        is_integer(User),
        User > 0,
        is_integer(Generation),
        Generation >= 0,
        Until =:= null orelse (is_integer(Until) andalso Until >= 0)
    ],
    Unique = lists:ukeysort(1, Entries),
    case length(Unique) =:= length(Rows) of
        true ->
            {ok, crypto:hash(sha256, term_to_binary(Unique, [deterministic, {minor_version, 2}]))};
        false ->
            {error, invalid_channel_feed_audience}
    end;
audience_digest(_) ->
    {error, invalid_channel_feed_audience}.

-spec status_precondition(pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
status_precondition(Channel) ->
    Key = status_key(Channel),
    case journal_revision_guard:read(Key, status_snapshot(Channel)) of
        {resolved, Revision, Value} when
            Value =:= <<"active">>;
            Value =:= <<"active:personal">>;
            Value =:= <<"active:personal:public">>;
            Value =:= <<"active:personal:restricted">>;
            Value =:= <<"active:workspace:standalone">>
        ->
            {ok, {Key, Revision, Value}};
        {resolved, Revision, <<"active:workspace:standalone:", Id:64/unsigned>> = Value} when
            Id > 0
        ->
            {ok, {Key, Revision, Value}};
        {resolved, Revision,
            <<"active:workspace:organization:", Org:64/unsigned, Workspace:64/unsigned>> = Value} when
            Org > 0, Workspace > 0
        ->
            {ok, {Key, Revision, Value}};
        {resolved, _, <<"inactive">>} ->
            {error, channel_feed_inactive};
        {error, _} = Error ->
            Error;
        _ ->
            {error, channel_feed_status_unavailable}
    end.

-spec personal_status_precondition(pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
personal_status_precondition(Channel) ->
    case status_precondition(Channel) of
        {ok, {_, _, Value} = Fence} when
            Value =:= <<"active:personal">>;
            Value =:= <<"active:personal:public">>;
            Value =:= <<"active:personal:restricted">>
        ->
            {ok, Fence};
        {ok, _} ->
            {error, channel_parent_authority_required};
        {error, _} = Error ->
            Error
    end.

-spec replay_status_precondition(pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
replay_status_precondition(Channel) ->
    case status_precondition(Channel) of
        {ok, {_, _, <<"active:workspace:standalone">>} = Fence} ->
            {ok, Fence};
        {ok, {_, _, <<"active:workspace:standalone:", _:64>>} = Fence} ->
            {ok, Fence};
        {ok, {_, _, Value} = Fence} when
            Value =:= <<"active:personal">>;
            Value =:= <<"active:personal:public">>;
            Value =:= <<"active:personal:restricted">>
        ->
            {ok, Fence};
        {ok, _} ->
            {error, channel_parent_authority_required};
        {error, _} = Error ->
            Error
    end.

-spec mutation_status_precondition(pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
mutation_status_precondition(Channel) ->
    case status_precondition(Channel) of
        {ok, {_, _, Value} = Fence} when
            Value =:= <<"active:personal">>;
            Value =:= <<"active:personal:public">>;
            Value =:= <<"active:personal:restricted">>;
            Value =:= <<"active:workspace:standalone">>
        ->
            {ok, Fence};
        {ok, {_, _, <<"active:workspace:standalone:", _:64>>} = Fence} ->
            {ok, Fence};
        {ok, _} ->
            {error, channel_parent_authority_required};
        {error, _} = Error ->
            Error
    end.

-spec personal_moderation_precondition(pos_integer()) ->
    {ok, boolean(), {binary(), pos_integer(), binary()}} | {error, term()}.
personal_moderation_precondition(Channel) ->
    case personal_status_precondition(Channel) of
        {ok, {_, _, <<"active:personal:public">>} = Fence} -> {ok, true, Fence};
        {ok, {_, _, <<"active:personal:restricted">>} = Fence} -> {ok, false, Fence};
        {ok, _} -> {error, channel_moderation_scope_unavailable};
        {error, _} = Error -> Error
    end.

-spec publish_moderation_precondition(pos_integer()) ->
    {ok, boolean(), {binary(), pos_integer(), binary()}} | {error, term()}.
publish_moderation_precondition(Channel) ->
    case status_precondition(Channel) of
        {ok, {_, _, <<"active:personal:public">>} = Fence} ->
            {ok, true, Fence};
        {ok, {_, _, Value} = Fence} when
            Value =:= <<"active:personal">>;
            Value =:= <<"active:personal:restricted">>;
            Value =:= <<"active:workspace:standalone">>
        ->
            {ok, false, Fence};
        {ok, {_, _, <<"active:workspace:standalone:", _:64>>} = Fence} ->
            {ok, false, Fence};
        {ok, {_, _, <<"active:workspace:organization:", _:64, _:64>>} = Fence} ->
            {ok, false, Fence};
        {ok, _} ->
            {error, channel_parent_authority_required};
        {error, _} = Error ->
            Error
    end.

-spec publish_parent_preconditions(tuple(), pos_integer()) -> {ok, list()} | {error, term()}.
publish_parent_preconditions(
    {_, _, <<"active:workspace:organization:", Org:64/unsigned, Workspace:64/unsigned>>}, Actor
) ->
    msg_journal_organization_member_revision:workspace_preconditions(Org, Workspace, Actor);
publish_parent_preconditions({_, _, _}, _) ->
    {ok, []}.

-spec verify_publish_receipt(pos_integer(), pos_integer()) -> ok | {error, term()}.
verify_publish_receipt(Channel, Actor) ->
    case publish_moderation_precondition(Channel) of
        {ok, _, {_, _, <<"active:workspace:organization:", _:64, _:64>>} = Status} ->
            case
                {
                    ownership_precondition(Channel),
                    publish_parent_preconditions(Status, Actor),
                    channel_admin_revision:posting_precondition(Channel, Actor)
                }
            of
                {{ok, _}, {ok, [_ | _]}, {ok, _}} -> ok;
                {_, {error, Reason}, _} -> {error, Reason};
                {_, _, {error, Reason}} -> {error, Reason};
                _ -> {error, channel_feed_not_owned}
            end;
        {ok, _, _} ->
            ok;
        {error, _} = Error ->
            Error
    end.

status_snapshot(Channel) ->
    fun(Conn) ->
        case channel_repo:feed_status_tx(Conn, Channel) of
            {ok, [
                #{
                    <<"status">> := 1,
                    <<"scope">> := <<"personal">>,
                    <<"visibility">> := 0,
                    <<"access_type">> := 0
                }
            ]} ->
                {ok, <<"active:personal:public">>};
            {ok, [
                #{
                    <<"status">> := 1,
                    <<"scope">> := <<"personal">>,
                    <<"visibility">> := Visibility,
                    <<"access_type">> := Access
                }
            ]} when
                (Visibility =:= 0 orelse Visibility =:= 1),
                (Access =:= 0 orelse Access =:= 1)
            ->
                {ok, <<"active:personal:restricted">>};
            {ok, [
                #{
                    <<"status">> := 1,
                    <<"scope">> := <<"workspace">>,
                    <<"organization_id">> := null,
                    <<"workspace_id">> := Workspace
                }
            ]} ->
                {ok, <<"active:workspace:standalone:", Workspace:64/unsigned>>};
            {ok, [
                #{
                    <<"status">> := 1,
                    <<"scope">> := <<"workspace">>,
                    <<"organization_id">> := Org,
                    <<"workspace_id">> := Workspace
                }
            ]} when is_integer(Org) ->
                {ok, <<"active:workspace:organization:", Org:64/unsigned, Workspace:64/unsigned>>};
            {ok, [#{<<"status">> := 1}]} ->
                {ok, <<"active">>};
            {ok, [#{<<"status">> := Status}]} when Status =:= 0; Status =:= -1 ->
                {ok, <<"inactive">>};
            {ok, []} ->
                {ok, <<"inactive">>};
            {error, _} = Error ->
                Error;
            _ ->
                {error, invalid_channel_feed_status}
        end
    end.

status_key(Channel) ->
    <<"channel-feed-status:", (integer_to_binary(Channel))/binary>>.

mark_owned_tx(Conn, Channel) ->
    case channel_repo:mark_feed_owned_tx(Conn, Channel) of
        {ok, 1} -> ok;
        {error, Reason} -> elib_pg:abort({abort_tx, Reason});
        _ -> elib_pg:abort({abort_tx, channel_feed_ownership_changed})
    end.

ownership_snapshot(Channel) ->
    fun(Conn) ->
        case channel_repo:feed_owner_tx(Conn, Channel, read) of
            {ok, [#{<<"journal_feed_owned">> := true}]} -> {ok, <<"owned">>};
            {ok, [#{<<"journal_feed_owned">> := false}]} -> {ok, <<"unowned">>};
            {ok, []} -> {ok, <<"unowned">>};
            {error, _} = Error -> Error
        end
    end.

ownership_key(Channel) ->
    <<"channel-feed-owner:", (integer_to_binary(Channel))/binary>>.
