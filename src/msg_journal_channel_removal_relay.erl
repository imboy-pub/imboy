-module(msg_journal_channel_removal_relay).
-moduledoc "Replay committed channel feed notices without contacting PostgreSQL.".
-export([poll/2, relay/2]).

-define(PAGE_SIZE, 8).

%% The source projector checkpoint is a safe restart position: everything before
%% it already has a durable notification intent. In-memory progress only avoids
%% rereading ahead of that checkpoint while the database is unavailable.
poll(Consumer, #{partition := Last, positions := Positions} = State) ->
    case query_value(msg_journal_route_ops:list_partitions()) of
        {ok, Partitions} ->
            Feeds = lists:sort([
                {P, High}
             || {<<"fenced:", _/binary>> = P, High} <- Partitions, is_integer(High)
            ]),
            case next_partition(Feeds, Last) of
                none ->
                    State#{partition := undefined, positions := #{}, pending => #{}};
                {Partition, High} ->
                    Keys = [P || {P, _} <- Feeds],
                    Kept = maps:with(Keys, Positions),
                    Pending = maps:with(Keys, maps:get(pending, State, #{})),
                    {Position, Retry} = resume(
                        Consumer,
                        Partition,
                        High,
                        maps:get(Partition, Kept, 0),
                        maps:get(Partition, Pending, none)
                    ),
                    State#{
                        partition := Partition,
                        positions := Kept#{Partition => Position},
                        pending => retain_retry(Partition, Retry, Pending)
                    }
            end;
        _ ->
            State
    end.

next_partition([], _) ->
    none;
next_partition([First | _] = Feeds, Last) ->
    case lists:dropwhile(fun({P, _}) -> P =< Last end, Feeds) of
        [Next | _] -> Next;
        [] -> First
    end.

retain_retry(Partition, none, Pending) -> maps:remove(Partition, Pending);
retain_retry(Partition, Retry, Pending) -> Pending#{Partition => Retry}.

resume(Consumer, Partition, High, Local, Retry) ->
    case query_value(msg_journal_route_lease:checkpoint_position(Consumer, Partition)) of
        {ok, Position} when is_integer(Position), Position >= 0 ->
            Current = max(Position, Local),
            case Current < High of
                true -> read_page(Partition, Current, next_retry(Current, Retry));
                false -> {Current, none}
            end;
        _ ->
            {Local, Retry}
    end.

next_retry(Position, {Sequence, _} = Retry) when Sequence =:= Position + 1 -> Retry;
next_retry(_, _) -> none.

read_page(Partition, Current, Retry) ->
    Timeout = msg_journal_projector:timeout_ms(),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    PageSize = min(?PAGE_SIZE, application:get_env(imboy_journal, max_read_page_size, ?PAGE_SIZE)),
    case msg_journal_route_ops:read_partition_page(Partition, Current + 1, PageSize, Timeout) of
        {ok, {ok, Events}, _} when is_list(Events) ->
            replay_page(Events, Partition, Current, Deadline, Retry);
        _ ->
            {Current, Retry}
    end.

replay_page([], _, Position, _, Retry) ->
    {Position, Retry};
replay_page(
    [#{partition_key := Partition, partition_seq := Next} = Event | Rest],
    Partition,
    Position,
    Deadline,
    Retry
) when
    Next =:= Position + 1
->
    Offset =
        case Retry of
            {Next, Count} -> Count;
            _ -> 0
        end,
    case relay(Event, Deadline, Offset) of
        ok -> replay_page(Rest, Partition, Next, Deadline, none);
        {error, _, Completed} -> {Position, {Next, Completed}}
    end;
replay_page(_, _, Position, _, Retry) ->
    {Position, Retry}.

-spec relay(map(), integer()) -> ok | {error, term()}.
relay(Event, Deadline) ->
    case relay(Event, Deadline, 0) of
        ok -> ok;
        {error, Reason, _} -> {error, Reason}
    end.

relay(
    #{
        event_type := <<"event.fenced.v1">>,
        schema_version := 1,
        partition_key := Partition,
        producer_id := Producer,
        accepted_at_ms := Accepted,
        payload := Stored
    } = Event,
    Deadline,
    Offset
) when
    is_integer(Accepted), Accepted > 0, is_binary(Stored)
->
    case json:decode(Stored) of
        #{<<"domain">> := <<"channel_feed">>, <<"kind">> := Kind} = Body when
            Kind =:= <<"delete">>;
            Kind =:= <<"revoke">>;
            Kind =:= <<"publish">>;
            Kind =:= <<"edit">>
        ->
            relay_feed(Partition, Producer, Accepted, Body, Event, Deadline, Offset);
        #{} ->
            ok;
        _ ->
            {error, invalid_channel_feed_event, Offset}
    end;
relay(_, _, Offset) ->
    {error, invalid_channel_feed_event, Offset}.

relay_feed(
    Partition,
    Producer,
    Accepted,
    #{
        <<"channel_id">> := Channel,
        <<"message_id">> := Message,
        <<"actor_id">> := Actor
    } = Body,
    Event,
    Deadline,
    Offset
) when
    is_integer(Channel), Channel > 0, is_integer(Message), Message > 0, is_integer(Actor), Actor > 0
->
    case
        {
            application:get_env(imboy, journal_lease_tenant),
            remaining(Deadline),
            integer_to_binary(Actor)
        }
    of
        {{ok, {dedicated, Tenant}}, Time, Producer} when Time > 0 ->
            Scope = <<"channel:", (integer_to_binary(Channel))/binary>>,
            case imboy_journal:fenced_event_partition(Tenant, Scope) of
                Partition ->
                    case msg_journal_route_lease:verify_fenced_event(Event, Time) of
                        {ok, ok, _} ->
                            Notices = channel_message_ds:feed_notices(
                                Channel, Message, Accepted, Body
                            ),
                            relay_notices(lists:nthtail(Offset, Notices), Deadline, Offset);
                        _ ->
                            {error, unverified_channel_feed_event, Offset}
                    end;
                _ ->
                    {error, invalid_channel_feed_partition, Offset}
            end;
        _ ->
            {error, channel_feed_relay_unavailable, Offset}
    end;
relay_feed(_, _, _, _, _, _, Offset) ->
    {error, invalid_channel_feed_event, Offset}.

relay_notices([], _, _) ->
    ok;
relay_notices([Notice | Rest], Deadline, Offset) ->
    case remaining(Deadline) of
        0 ->
            {error, channel_feed_relay_timeout, Offset};
        Time ->
            case msg_journal_s2c_notice:append_staged(Notice, Time) of
                {ok, _} -> relay_notices(Rest, Deadline, Offset + 1);
                {error, Reason} -> {error, Reason, Offset}
            end
    end.

remaining(Deadline) ->
    max(0, Deadline - erlang:monotonic_time(millisecond)).

query_value({ok, {{Index, Term}, Value}, _}) when is_integer(Index), is_integer(Term) ->
    {ok, Value};
query_value({ok, Value, _}) ->
    {ok, Value};
query_value(Other) ->
    Other.
