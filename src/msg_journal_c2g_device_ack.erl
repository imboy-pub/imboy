-module(msg_journal_c2g_device_ack).
-moduledoc "Accept a C2G device receipt through the ordered Journal authority.".

-export([device_ack/3, client_ack/3, batch_ack/2, message_event_id/1]).

-spec device_ack(binary(), pos_integer(), map()) -> {reply, map()}.
device_ack(Id, Uid, #{
    journal_auth_context := #{current_uid := Uid} = Auth,
    <<"to">> := Group,
    <<"payload">> := #{<<"journal_event_id">> := TargetId}
}) when
    is_binary(Group), is_binary(TargetId), byte_size(TargetId) > 0, byte_size(TargetId) =< 256
->
    case accept(ec_cnv:to_integer(Group), TargetId, Auth) of
        {ok, ReceiptId} ->
            Reply = message_ds:assemble_s2c(Id, <<"group_device_ack_confirm">>, Uid),
            {reply, Reply#{<<"payload">> => #{<<"receipt_event_id">> => ReceiptId}}};
        _ ->
            unavailable(Id, Uid)
    end;
device_ack(Id, Uid, _) ->
    unavailable(Id, Uid).

%% The existing CLIENT_ACK wire only contains the globally scoped message ID.
-spec client_ack(binary(), pos_integer(), map()) -> ok | {error, unavailable}.
client_ack(Id, Uid, #{current_uid := Uid} = Auth) when
    is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 40
->
    case accept(undefined, message_event_id(Id), Auth) of
        {ok, _} -> ok;
        Error -> Error
    end;
client_ack(_, _, _) ->
    {error, unavailable}.

%% A partially committed batch is safe to retry: every device receipt has a
%% deterministic key. Confirm only after all IDs are committed or duplicates.
-spec batch_ack(term(), map()) -> {ok, non_neg_integer()} | {error, invalid_batch | unavailable}.
batch_ack(Ids, #{journal_session_lease := _} = Auth) when is_list(Ids), length(Ids) =< 200 ->
    Targets = lists:map(fun batch_target/1, Ids),
    case lists:member(invalid, Targets) of
        true -> {error, invalid_batch};
        false -> batch_accept(lists:usort(Targets), Auth, deadline(), 0)
    end;
batch_ack(_, _) ->
    {error, invalid_batch}.

batch_target(<<"group-action:", Digest:64/binary>> = Id) ->
    try binary:decode_hex(Digest) of
        _ -> Id
    catch
        error:badarg -> invalid
    end;
batch_target(Id) when is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 40 ->
    message_event_id(Id);
batch_target(_) ->
    invalid.

batch_accept([], _Auth, _Deadline, Count) ->
    {ok, Count};
batch_accept([Id | Rest], Auth, Deadline, Count) ->
    case accept(undefined, Id, Auth, Deadline) of
        {ok, _} -> batch_accept(Rest, Auth, Deadline, Count + 1);
        Error -> Error
    end.

-spec message_event_id(binary()) -> binary().
message_event_id(Id) ->
    <<"c2g:", (binary:encode_hex(crypto:hash(sha256, Id)))/binary>>.

accept(ExpectedGroup, TargetId, Auth) ->
    accept(ExpectedGroup, TargetId, Auth, deadline()).

deadline() ->
    erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms().

remaining(Deadline) ->
    Timeout = Deadline - erlang:monotonic_time(millisecond),
    true = Timeout > 0,
    Timeout.

accept(ExpectedGroup, TargetId, Auth, Deadline) ->
    try
        {ok, Proof} = msg_journal_ws_session:proof(Auth),
        {ok, {ok, #{partition_key := PartitionKey} = Target}, _} =
            msg_journal_route_ops:get_event(TargetId, remaining(Deadline)),
        %% A device confirms a message and an action through the same receipt, so
        %% both group partitions are acceptable targets. Anything else is not a
        %% confirmable fact.
        Group = target_group(PartitionKey),
        true = Group > 0 andalso (ExpectedGroup =:= undefined orelse ExpectedGroup =:= Group),
        Partition = <<"c2g:", (integer_to_binary(Group))/binary>>,
        {ok, {ok, #{cutover_epoch := Epoch}}, _} = msg_journal_route_lease:partition_cutover(
            Partition, remaining(Deadline)
        ),
        {ok, CurrentProof} = msg_journal_ws_session:proof(Auth),
        true = msg_journal_ws_session:same_authority(Proof, CurrentProof),
        {ok, {ok, Kind, ReceiptId, _, _}, _} =
            msg_journal_route_group_write:append_group_device_ack(
                Group, Epoch, Target, CurrentProof, remaining(Deadline)
            ),
        true = Kind =:= committed orelse Kind =:= duplicate,
        {ok, ReceiptId}
    catch
        _:_ -> {error, unavailable}
    end.

target_group(<<"c2g:", Gid/binary>>) -> binary_to_integer(Gid);
target_group(<<"c2gact:", Gid/binary>>) -> binary_to_integer(Gid);
target_group(_) -> error(not_a_group_fact).

unavailable(Id, Uid) ->
    {reply, message_ds:assemble_s2c(Id, <<"service_unavailable">>, Uid)}.
