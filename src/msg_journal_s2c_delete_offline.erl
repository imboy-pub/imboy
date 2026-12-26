-module(msg_journal_s2c_delete_offline).
-moduledoc "Page retained S2C WAL events without consulting PostgreSQL.".

-export([page/3, page/4, c2c_mutations/3]).

-define(START, <<"wal:start">>).
-define(PAGE_MAX, 64).

-spec page(map(), binary(), pos_integer()) -> {ok, map()} | {error, invalid_cursor | unavailable}.
page(Auth, Token, Limit) ->
    page(Auth, Token, Limit, true).

-spec page(map(), binary(), pos_integer(), boolean()) ->
    {ok, map()} | {error, invalid_cursor | unavailable}.
page(Auth, Token, Limit, PgAvailable) ->
    page_for(Auth, Token, Limit, PgAvailable, s2c_replay_refs).

c2c_mutations(Auth, Token, Limit) ->
    page_for(Auth, Token, Limit, false, c2c_mutation_replay_refs).

page_for(Auth, Token, Limit, PgAvailable, References) ->
    case cursor(Token) of
        {ok, After} -> replay(Auth, After, min(Limit, ?PAGE_MAX), PgAvailable, References);
        error -> {error, invalid_cursor}
    end.

cursor(?START) ->
    {ok, 0};
cursor(<<"wal:", Value/binary>>) when byte_size(Value) > 0, byte_size(Value) =< 20 ->
    try binary_to_integer(Value) of
        N when N > 0, N =< 16#ffffffffffffffff -> {ok, N};
        _ -> error
    catch
        error:badarg -> error
    end;
cursor(_) ->
    error.

replay(#{current_uid := Uid, auth_did := Did} = Auth, After, Limit, PgAvailable, References) ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    try
        {ok, #{actor := Uid, device := Did} = Proof} = msg_journal_ws_session:proof(Auth),
        {ok, {ok, Refs, Last, More}, _Leader} =
            case References of
                s2c_replay_refs ->
                    msg_journal_route_s2c:s2c_replay_refs(Proof, After, Limit, remaining(Deadline));
                c2c_mutation_replay_refs ->
                    msg_journal_route_c2c:c2c_mutation_replay_refs(
                        Proof, After, Limit, remaining(Deadline)
                    )
            end,
        {Rows, Deferred} = collect_rows(Refs, Uid, Proof, Deadline, PgAvailable),
        {ok, FreshProof} = msg_journal_ws_session:proof(Auth),
        true = msg_journal_ws_session:same_authority(Proof, FreshProof),
        {ok, ok, _} = msg_journal_route_ops:check_session_lease(FreshProof, remaining(Deadline)),
        Next =
            case More of
                true when Last > After -> <<"wal:", (integer_to_binary(Last))/binary>>;
                false -> ?START
            end,
        {ok, #{
            <<"list">> => Rows,
            <<"total">> => length(Rows),
            <<"has_more">> => More,
            <<"next_cursor">> => Next,
            <<"retry_required">> => Deferred
        }}
    catch
        _:_ -> {error, unavailable}
    end;
replay(_, _, _, _, _) ->
    {error, unavailable}.

collect_rows(Refs, Uid, Proof, Deadline, PgAvailable) ->
    {Rows, Deferred} = lists:foldl(
        fun(Ref, {Acc, Retry}) ->
            case pending_row(Ref, Uid, Proof, Deadline, {Retry, PgAvailable}) of
                {row, Row} -> {[Row | Acc], Retry};
                skip -> {Acc, Retry};
                deferred -> {Acc, true}
            end
        end,
        {[], false},
        Refs
    ),
    {lists:reverse(Rows), Deferred}.

pending_row(#{acknowledged := true}, _, _, _, _) ->
    skip;
pending_row(#{acknowledged := false} = Ref, Uid, Proof, Deadline, Retry) ->
    read(Ref, Uid, Proof, Deadline, Retry).

read(
    #{event_id := Id, partition_key := Partition, partition_seq := Seq}, Uid, Proof, Deadline, Retry
) ->
    {ok, {ok, #{event_id := Id, partition_key := Partition, partition_seq := Seq} = Event}, _} =
        msg_journal_route_ops:get_event(Id, remaining(Deadline)),
    event_row(Id, Seq, Event, Uid, Proof, Deadline, Retry).

event_row(<<"c2cmut:", _/binary>> = Id, _, Event, Uid, #{tenant := Tenant}, Deadline, _) ->
    {ok, ok, _} = msg_journal_route_ops:verify_c2c_mutation(Event, remaining(Deadline)),
    #{payload := Encoded, accepted_at_ms := Accepted} = Event,
    {{Tenant, _, Actor, Peer, Kind, Target, Request}, Content} = binary_to_term(Encoded, [safe]),
    true = Uid =:= Actor orelse Uid =:= Peer,
    Payload = mutation_payload(Kind, Target, Content, #{
        <<"request_id">> => Request,
        <<"accepted_at_ms">> => Accepted,
        <<"actor">> => integer_to_binary(Actor),
        <<"peer">> => integer_to_binary(Peer)
    }),
    ReplayPayload = mutation_source_payload(Kind, Uid, Actor, Peer, Event, Payload, Deadline),
    Frame = message_ds:assemble_msg(
        <<"S2C">>,
        integer_to_binary(Actor),
        integer_to_binary(Uid),
        ReplayPayload,
        Id,
        <<>>,
        <<"c2c_mutation_committed">>,
        null
    ),
    {row, Frame#{<<"msg_id">> => Id}};
event_row(<<"s2cnotice:", _/binary>> = Id, _, Event, Uid, #{tenant := Tenant}, Deadline, Retry) ->
    {ok, {ok, {Tenant, Uid}}, _} = msg_journal_route_recipient:verify_recipient(
        Event, remaining(Deadline)
    ),
    #{payload := Encoded} = Event,
    #{<<"from_id">> := Sender, <<"action">> := Action, <<"payload">> := Payload} = json:decode(
        Encoded
    ),
    case visibility(Id, Action, Payload, Uid, Retry) of
        {ok, Authorized} when is_map(Authorized) ->
            Frame = message_ds:assemble_msg(
                <<"S2C">>,
                integer_to_binary(Sender),
                integer_to_binary(Uid),
                Authorized,
                Id,
                <<>>,
                Action,
                null
            ),
            {row, Frame#{<<"msg_id">> => Id}};
        {ok, false} ->
            skip;
        {error, _} ->
            deferred
    end;
event_row(Id, Seq, Event, Uid, Proof, Deadline, _Retry) ->
    {ok, Body} = msg_journal_s2c_delete:decode_event(Seq, Event),
    ok = msg_journal_s2c_delete:authorize_delivery(Uid, Body, Proof, remaining(Deadline)),
    Frame = msg_journal_s2c_delete:envelope(Uid, Body#{event_id => Id}),
    {row, Frame#{
        <<"msg_id">> => Id,
        <<"from">> => integer_to_binary(maps:get(actor, Body)),
        <<"to">> => integer_to_binary(Uid)
    }}.

mutation_source_payload(read, Sender, Reader, Sender, Event, Payload, Deadline) ->
    {ok, {ok, Partition, Positions}, _} =
        msg_journal_route_c2c:c2c_read_source_positions(Event, remaining(Deadline)),
    {ok, {ok, #{journal_start_seq := Start, conv_start_seq := Base}}, _} =
        msg_journal_route_lease:partition_cutover(Partition, remaining(Deadline)),
    Sources = lists:filtermap(
        fun
            ({MsgId, Seq}) when is_integer(Seq) ->
                read_mutation_source(Sender, Reader, MsgId, Partition, Seq, Start, Base, Deadline);
            ({_, unavailable}) ->
                false
        end,
        Positions
    ),
    Payload#{<<"source_messages">> => Sources};
mutation_source_payload(_, _, _, _, _, Payload, _) ->
    Payload.

read_mutation_source(Sender, Reader, MsgId, Partition, Seq, Start, Base, Deadline) ->
    case msg_journal_route_ops:read_partition_page(Partition, Seq, 1, remaining(Deadline)) of
        {ok,
            {ok, [
                #{
                    partition_seq := Seq,
                    partition_key := Partition,
                    event_type := <<"message.c2c.accepted">>
                } = Source
            ]},
            _} ->
            {ok, ConvSeq} = msg_journal_c2c_sequence:map(Seq, Start, Base),
            case
                msg_journal_c2c_delivery:replay_read_source(Sender, Reader, MsgId, Source, ConvSeq)
            of
                {ok, Row} -> {true, Row};
                expired -> false
            end;
        %% The verified receipt survives retention of its optional source.
        %% Only a watermark covering this exact position proves reclamation.
        {ok, {error, {sequence_reclaimed, Through}}, _} when
            is_integer(Through), Seq > 0, Through >= Seq
        ->
            false;
        {ok, {ok, []}, _} ->
            false;
        {ok, {ok, [#{partition_seq := Later}]}, _} when Later > Seq -> false
    end.

mutation_payload(read, Targets, _Device, Base) ->
    Base#{<<"kind">> => <<"read">>, <<"msg_ids">> => Targets};
mutation_payload(edit, Target, Content, Base) ->
    Base#{<<"kind">> => <<"edit">>, <<"original_msg_id">> => Target, <<"content">> => Content};
mutation_payload(revoke, Target, _Content, Base) ->
    Base#{<<"kind">> => <<"revoke">>, <<"original_msg_id">> => Target}.

%% A standalone group can prove scope and recipient tenure in Ra.
visibility(_, <<"channel_message_edited">>, Payload, Uid, {_, false}) ->
    msg_journal_channel_feed_replay:edit_payload(Payload, Uid);
visibility(_, <<"channel_message">>, Payload, Uid, {_, PgAvailable}) ->
    msg_journal_s2c_notice:channel_publication_payload(Payload, Uid, PgAvailable);
visibility(_, <<"group_edit">>, Payload, Uid, {_, false}) ->
    msg_journal_s2c_notice:group_edit_offline_payload(Payload, Uid);
%% After a transient failure, defer subsequent mentions without another PG
%% round trip. The client still acknowledges other WAL events in this page.
visibility(_, <<"group_notice_published">>, Payload, Uid, {_, false}) ->
    msg_journal_s2c_notice:personal_notice_refresh(Payload, Uid);
visibility(_, <<"moment_at">>, _, _, {true, _}) ->
    {error, deferred};
visibility(Id, Action, Payload, Uid, _) ->
    msg_journal_s2c_notice:delivery_payload(Id, Action, Payload, Uid).

remaining(Deadline) ->
    Left = Deadline - erlang:monotonic_time(millisecond),
    true = Left > 0,
    Left.
