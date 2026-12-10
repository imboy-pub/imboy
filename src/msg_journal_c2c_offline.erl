-module(msg_journal_c2c_offline).
-moduledoc "Replay retained incoming C2C messages still pending for this device.".

-export([page/3]).

-define(PAGE_MAX, 64).
-define(LEGACY_SCAN_MAX, 512).
-define(START, <<"wal:start">>).

-spec page(map(), undefined | binary(), pos_integer()) ->
    {ok, map()} | {error, invalid_cursor | unavailable}.
page(Auth, Token, Limit) ->
    case cursor(Token) of
        {ok, Mode, After} ->
            try
                Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
                {ok, Proof} = msg_journal_ws_session:proof(Auth),
                State = #{proof => Proof, deadline => Deadline, mappings => #{}, rows => []},
                Budget =
                    case Mode of
                        legacy -> ?LEGACY_SCAN_MAX;
                        wal -> ?PAGE_MAX
                    end,
                {Rows, Last, More} = scan(After, min(Limit, ?PAGE_MAX), Budget, State),
                {ok, FreshProof} = msg_journal_ws_session:proof(Auth),
                true = msg_journal_ws_session:same_authority(Proof, FreshProof),
                {ok, ok, _} = imboy_journal:check_session_lease(FreshProof, remaining(Deadline)),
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

scan(After, Limit, Budget, #{rows := Rows}) when Limit =:= 0; Budget =:= 0 ->
    {lists:reverse(Rows), After, true};
scan(After, Limit, Budget, #{proof := Proof, deadline := Deadline} = State) ->
    Count = min(min(Limit, Budget), ?PAGE_MAX),
    {ok, {ok, Refs, More}, _} = imboy_journal:c2c_replay_refs(
        Proof, After, Count, remaining(Deadline)
    ),
    {Last, NextLimit, NextState} = lists:foldl(fun read_ref/2, {After, Limit, State}, Refs),
    case More of
        true -> scan(Last, NextLimit, Budget - length(Refs), NextState);
        false -> {lists:reverse(maps:get(rows, NextState)), Last, false}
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
        imboy_journal:get_event(Id, remaining(Deadline)),
    {Mapping, NextMappings} = mapping(Partition, Tenant, Deadline, Mappings),
    #{journal_start_seq := Start, conv_start_seq := Base} = Mapping,
    {ok, ConvSeq} = msg_journal_c2c_sequence:map(Seq, Start, Base),
    case msg_journal_c2c_delivery:replay_envelope(Actor, Event, ConvSeq) of
        {ok, Envelope} ->
            {Cursor, Limit - 1, State#{mappings => NextMappings, rows => [Envelope | Rows]}};
        expired ->
            {Cursor, Limit, State#{mappings => NextMappings}}
    end.

mapping(Partition, Tenant, Deadline, Mappings) ->
    case maps:find(Partition, Mappings) of
        {ok, Mapping} ->
            {Mapping, Mappings};
        error ->
            {ok, {ok, #{tenant := Tenant} = Mapping}, _} =
                imboy_journal:partition_cutover(Partition, remaining(Deadline)),
            {Mapping, Mappings#{Partition => Mapping}}
    end.

remaining(Deadline) ->
    Timeout = Deadline - erlang:monotonic_time(millisecond),
    true = Timeout > 0,
    Timeout.
