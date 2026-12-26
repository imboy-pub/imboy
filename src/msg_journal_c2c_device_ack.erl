-module(msg_journal_c2c_device_ack).
-moduledoc "Persist exact C2C receipts from the existing client ACK channels.".

-export([client_ack/3, batch_ack/2]).

-spec client_ack(binary(), pos_integer(), map()) -> ok | {error, ambiguous | unavailable}.
client_ack(Id, Uid, #{current_uid := Uid} = Auth) ->
    accept([Id], Auth);
client_ack(_, _, _) ->
    {error, unavailable}.

-spec batch_ack(term(), map()) -> {ok, non_neg_integer()} | {error, invalid_batch | unavailable}.
batch_ack(Ids, Auth) when is_list(Ids), length(Ids) =< 200 ->
    case lists:all(fun valid_id/1, Ids) of
        true ->
            Unique = lists:usort(Ids),
            case accept(Unique, Auth) of
                ok -> {ok, length(Unique)};
                {error, _} -> {error, unavailable}
            end;
        false ->
            {error, invalid_batch}
    end;
batch_ack(_, _) ->
    {error, invalid_batch}.

valid_id(Id) ->
    is_binary(Id) andalso byte_size(Id) > 0 andalso byte_size(Id) =< 40.

accept(Ids, Auth) ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    try
        {ok, Proof} = msg_journal_ws_session:proof(Auth),
        accept_ids(Ids, Proof, Deadline)
    catch
        _:_ -> {error, unavailable}
    end.

accept_ids([], _Proof, _Deadline) ->
    ok;
accept_ids([Id | Rest], Proof, Deadline) ->
    Remaining = Deadline - erlang:monotonic_time(millisecond),
    true = Remaining > 0,
    case msg_journal_route:request(append_c2c_message_ack, [Id, Proof, Remaining]) of
        {ok, {ok, Kind, _, _, _}, _} when Kind =:= committed; Kind =:= duplicate ->
            accept_ids(Rest, Proof, Deadline);
        {ok, {error, ambiguous_c2c_ack_target}, _} ->
            {error, ambiguous};
        _ ->
            {error, unavailable}
    end.
