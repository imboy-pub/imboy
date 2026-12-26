-module(msg_journal_c2c_offline).
-moduledoc "Replay retained incoming C2C messages still pending for this device.".

-export([page/3]).

-define(PAGE_MAX, 64).
-define(SCAN_MAX, 512).
-define(START, <<"wal:start">>).

-spec page(map(), undefined | binary(), pos_integer()) ->
    {ok, map()} | {error, invalid_cursor | unavailable}.
page(Auth, Token, Limit) ->
    case cursor(Token) of
        {ok, Mode, After} ->
            try
                Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
                {ok, Proof} = msg_journal_ws_session:proof(Auth),
                State = #{
                    proof => Proof,
                    deadline => Deadline,
                    mappings => #{},
                    rows => [],
                    skipped => #{}
                },
                %% Confirmed references need no body read or HTTP round trip.
                {Rows, Last, More, Skipped} = scan(After, min(Limit, ?PAGE_MAX), ?SCAN_MAX, State),
                warn_skipped(maps:get(actor, Proof, undefined), Skipped),
                {ok, FreshProof} = msg_journal_ws_session:proof(Auth),
                true = msg_journal_ws_session:same_authority(Proof, FreshProof),
                {ok, ok, _} = msg_journal_route_ops:check_session_lease(
                    FreshProof, remaining(Deadline)
                ),
                response(Mode, Rows, Last, More)
            catch
                _:_ -> {error, unavailable}
            end;
        error ->
            {error, invalid_cursor}
    end.

cursor(undefined) ->
    {ok, legacy, 0};
cursor(?START) ->
    {ok, wal, 0};
cursor(<<"wal:", Value/binary>>) when byte_size(Value) > 0, byte_size(Value) =< 20 ->
    try binary_to_integer(Value) of
        N when N > 0, N =< 16#ffffffffffffffff -> {ok, wal, N};
        _ -> error
    catch
        error:badarg -> error
    end;
cursor(_) ->
    error.

response(legacy, [], _After, true) ->
    %% A timestamp-only client cannot continue an all-filtered page. A 503
    %% leaves it pending instead of reporting a silently complete pull.
    {error, unavailable};
response(Mode, Rows, After, More) ->
    Base = #{<<"list">> => Rows, <<"total">> => length(Rows), <<"has_more">> => More},
    case Mode of
        legacy ->
            {ok, Base};
        wal ->
            Next =
                case More of
                    true -> <<"wal:", (integer_to_binary(After))/binary>>;
                    false -> ?START
                end,
            {ok, Base#{<<"next_cursor">> => Next}}
    end.

scan(After, Limit, Budget, #{rows := Rows, skipped := Skipped}) when Limit =:= 0; Budget =:= 0 ->
    {lists:reverse(Rows), After, true, Skipped};
scan(After, Limit, Budget, #{proof := Proof, deadline := Deadline} = State) ->
    Count = min(min(Limit, Budget), ?PAGE_MAX),
    {ok, {ok, Refs, More}, _} = msg_journal_route_c2c:c2c_replay_refs(
        Proof, After, Count, remaining(Deadline)
    ),
    {Last, NextLimit, NextState} = lists:foldl(fun read_ref/2, {After, Limit, State}, Refs),
    case More of
        true ->
            scan(Last, NextLimit, Budget - length(Refs), NextState);
        false ->
            {lists:reverse(maps:get(rows, NextState)), Last, false, maps:get(skipped, NextState)}
    end.

read_ref(#{cursor := Cursor, acknowledged := true}, {_, Limit, State}) ->
    {Cursor, Limit, State};
read_ref(
    #{
        cursor := Cursor,
        acknowledged := false,
        event_id := Id,
        partition_key := Partition,
        partition_seq := Seq
    },
    {_, Limit,
        #{
            proof := #{actor := Actor, tenant := Tenant},
            deadline := Deadline,
            mappings := Mappings,
            rows := Rows
        } = State}
) ->
    {ok,
        {ok,
            #{
                event_id := Id,
                partition_key := Partition,
                partition_seq := Seq,
                event_type := <<"message.c2c.accepted">>
            } = Event},
        _} =
        msg_journal_route_ops:get_event(Id, remaining(Deadline)),
    {Mapping, NextMappings} = mapping(Partition, Tenant, Deadline, Mappings),
    #{journal_start_seq := Start, conv_start_seq := Base} = Mapping,
    {ok, ConvSeq} = msg_journal_c2c_sequence:map(Seq, Start, Base),
    case msg_journal_c2c_delivery:replay_envelope(Actor, Event, ConvSeq) of
        {ok, Envelope} ->
            {Cursor, Limit - 1, State#{mappings => NextMappings, rows => [Envelope | Rows]}};
        expired ->
            {Cursor, Limit, State#{mappings => NextMappings}};
        {error, Reason} ->
            %% 一条投递面不受理的留存事件不能拖垮整页：该引用保持未确认，
            %% 后面的消息照常下发。原因在页级汇总告警（见 warn_skipped/2）。
            {Cursor, Limit, skip(Reason, State#{mappings => NextMappings})}
    end.

skip(Reason, #{skipped := Skipped} = State) ->
    State#{skipped => maps:update_with(Reason, fun(Count) -> Count + 1 end, 1, Skipped)}.

warn_skipped(Actor, Skipped) when map_size(Skipped) =:= 0 ->
    _ = Actor,
    ok;
warn_skipped(Actor, Skipped) ->
    Count = lists:sum(maps:values(Skipped)),
    logger:warning(
        "Journal C2C offline replay left ~p retained reference(s) undeliverable: user=~p reasons=~p",
        [Count, Actor, maps:to_list(Skipped)]
    ).

mapping(Partition, Tenant, Deadline, Mappings) ->
    case maps:find(Partition, Mappings) of
        {ok, Mapping} ->
            {Mapping, Mappings};
        error ->
            {ok, {ok, #{tenant := Tenant} = Mapping}, _} =
                msg_journal_route_lease:partition_cutover(Partition, remaining(Deadline)),
            {Mapping, Mappings#{Partition => Mapping}}
    end.

remaining(Deadline) ->
    Timeout = Deadline - erlang:monotonic_time(millisecond),
    true = Timeout > 0,
    Timeout.
