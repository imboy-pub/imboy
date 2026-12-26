-module(msg_journal_s2c_device_ack).
-moduledoc "Persist exact S2C WAL receipts with the authenticated device lease.".

-export([projected_delete/1, http_recheck_required/2, reserved/1, client_ack/3, batch_ack/2]).

-spec projected_delete(term()) -> boolean().
projected_delete(#{<<"id">> := <<"s2c-", _:32/binary>>, <<"action">> := Action}) ->
    lists:member(Action, [<<"C2C_DEL_EVERYONE">>, <<"C2G_DEL_EVERYONE">>, <<"C2G_DEL_FOR_ME">>]);
projected_delete(_) ->
    false.

%% HTTP rechecks the device receipt checkpoint before returning PG deletes:
%% only for an authenticated device whose page holds a projected delete.
-spec http_recheck_required(binary(), [term()]) -> boolean().
http_recheck_required(<<>>, _Rows) ->
    false;
http_recheck_required(_Did, Rows) ->
    lists:any(fun projected_delete/1, Rows).

-spec reserved(term()) -> boolean().
reserved(<<"s2cdel:", _/binary>>) -> true;
reserved(<<"s2cnotice:", _/binary>>) -> true;
reserved(<<"c2cmut:", _/binary>>) -> true;
reserved(_) -> false.

-spec client_ack(binary(), pos_integer(), map()) -> ok | {error, term()}.
client_ack(Id, Uid, #{current_uid := Uid} = Auth) ->
    case batch_ack([Id], Auth) of
        {ok, 1} -> ok;
        Error -> Error
    end;
client_ack(_, _, _) ->
    {error, unavailable}.

-spec batch_ack(term(), map()) -> {ok, non_neg_integer()} | {error, term()}.
batch_ack(Ids, #{current_uid := Uid, auth_did := Did} = Auth) when
    is_list(Ids), length(Ids) =< 200
->
    case lists:all(fun valid_id/1, Ids) of
        true ->
            Unique = lists:usort(Ids),
            Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
            try
                {ok, #{actor := Uid, device := Did} = Proof} = msg_journal_ws_session:proof(Auth),
                case accept(Unique, Proof, Deadline) of
                    ok -> {ok, length(Unique)};
                    Error -> Error
                end
            catch
                _:_ -> {error, unavailable}
            end;
        false ->
            {error, invalid_batch}
    end;
batch_ack(Ids, _) when is_list(Ids), length(Ids) =< 200 ->
    {error, unavailable};
batch_ack(_, _) ->
    {error, invalid_batch}.

valid_id(<<"s2cdel:", Digest:64/binary>>) ->
    valid_digest(Digest);
valid_id(<<"s2cnotice:", Digest:64/binary>>) ->
    valid_digest(Digest);
valid_id(<<"c2cmut:", Digest:64/binary>>) ->
    valid_digest(Digest);
valid_id(_) ->
    false.

valid_digest(Digest) ->
    re:run(Digest, <<"^[0-9A-F]{64}$">>, [{capture, none}]) =:= match.

accept([], _, _) ->
    ok;
accept([Id | Rest], Proof, Deadline) ->
    Remaining = Deadline - erlang:monotonic_time(millisecond),
    true = Remaining > 0,
    case msg_journal_route:request(append_s2c_device_ack, [Id, Proof, Remaining]) of
        {ok, {ok, Status, _, _, _}, _} when Status =:= committed; Status =:= duplicate ->
            accept(Rest, Proof, Deadline);
        {ok, {error, s2c_delivery_denied}, _} ->
            {error, denied};
        _ ->
            {error, unavailable}
    end.
