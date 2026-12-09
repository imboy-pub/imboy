-module(msg_journal_s2c_delete).
-moduledoc """
Delete admission uses the source conversation's cutover and authorization proof.
Only the guarded Journal command can issue the positive operator reply. The
existing PostgreSQL consumer applies the committed effect asynchronously.
""".
-export([route/4]).

route(Action, Id, Actor, #{<<"to">> := To, <<"payload">> := #{<<"old_msg_id">> := Target},
                           journal_auth_context := #{current_uid := Actor} = Auth} = Data)
  when is_integer(Actor), Actor > 0, is_binary(Target), byte_size(Target) > 0,
       byte_size(Target) =< 40 ->
    Scope = decimal(To),
    case Scope > 0 of
        true ->
            Timeout = timeout(),
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            Proof = proof(Action, Auth, Scope, maps:get(journal_only, Data, false), Timeout),
            Result = authorize(Proof, Action, Actor, Scope, Target, Deadline),
            reply(Result, Action, Id, Actor, Scope, Target);
        false -> denied(Id, To)
    end;
route(_, Id, _, _) ->
    denied(Id, <<>>).

decimal(N) when is_integer(N), N > 0, N =< 16#7fffffffffffffff -> N;
decimal(B) when is_binary(B), byte_size(B) > 0, byte_size(B) =< 19 ->
    try binary_to_integer(B) of
        N -> case integer_to_binary(N) =:= B of true -> decimal(N); false -> 0 end
    catch error:badarg -> 0 end;
decimal(_) -> 0.

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        N when is_integer(N), N > 0 -> N;
        _ -> 5000
    end.

proof(<<"C2C_DEL_EVERYONE">>, Auth, Peer, true, _) ->
    peer_proof(msg_journal_c2c_lease_cache:cached(Auth, Peer));
proof(<<"C2C_DEL_EVERYONE">>, Auth, Peer, false, Timeout) ->
    peer_proof(msg_journal_c2c_lease_cache:get(Auth, Peer, Timeout));
proof(Action, Auth, _, _, _) when Action =:= <<"C2G_DEL_EVERYONE">>;
                                  Action =:= <<"C2G_DEL_FOR_ME">> ->
    msg_journal_ws_session:group_text_proof(Auth).

peer_proof({ok, _Lease, Proof}) -> {ok, Proof};
peer_proof(Error) -> Error.

authorize({ok, #{actor := Actor} = Proof}, Action, Actor, Scope, Target, Deadline) ->
    Type = case Action of <<"C2C_DEL_EVERYONE">> -> <<"c2c">>; _ -> <<"c2g">> end,
    Source = msg_archive_repo:conv_key(Type, Actor, Scope),
    case remaining(Deadline) of
        0 -> unavailable;
        Budget ->
            case imboy_journal:partition_cutover(Source, Budget) of
                {ok, {ok, #{cutover_epoch := Epoch}}, _} ->
                    submit(Action, Scope, Target, Epoch, Proof, Source, remaining(Deadline));
                _ -> unavailable
            end
    end;
authorize(_, _, _, _, _, _) -> unavailable.

remaining(Deadline) -> max(0, Deadline - erlang:monotonic_time(millisecond)).

submit(_, _, _, _, _, _, 0) -> unavailable;
submit(Action, Scope, Target, Epoch, Proof, Source, Budget) ->
    %% partition_cutover/2 above loaded the dependency. Rolling upgrades may
    %% briefly run with the older Journal client that has no delete command.
    case erlang:function_exported(imboy_journal, append_s2c_delete, 6) of
        true -> append(Action, Scope, Target, Epoch, Proof, Source, Budget);
        false -> unavailable
    end.

append(Action, Scope, Target, Epoch, Proof, Source, Budget) ->
    Partition = <<"s2cdel:", Source/binary>>,
    case imboy_journal:append_s2c_delete(Action, Scope, Target, Epoch, Proof, Budget) of
        {ok, {ok, Kind, EventId, Partition, Seq}, _}
          when (Kind =:= committed orelse Kind =:= duplicate) andalso
               is_binary(EventId) andalso byte_size(EventId) > 0 andalso
               is_integer(Seq) andalso Seq > 0 ->
            {accepted, #{<<"event_id">> => EventId, <<"partition">> => Partition, <<"seq">> => Seq}};
        {ok, {error, Reason}, _} -> rejected(Reason);
        _ -> unknown
    end.

%% Transport/capacity and a changing membership snapshot allow a later retry.
%% Only a conclusive authorization or target failure becomes a permission reply.
rejected(Reason) when Reason =:= not_owner; Reason =:= delete_unauthorized;
                      Reason =:= ambiguous_delete_target; Reason =:= delete_source_witness_unavailable;
                      Reason =:= delete_scope_mismatch; Reason =:= group_delivery_denied;
                      Reason =:= lease_fence_mismatch; Reason =:= lease_expired -> denied;
rejected(_) -> unavailable.

reply({accepted, Receipt}, Action, Id, Actor, Scope, Target) ->
    Payload = msg_s2c_delete_projection:payload(Action, Target, Scope),
    {reply, message_ds:assemble_msg(<<"S2C">>, Actor, Scope,
                Payload#{<<"wal">> => Receipt}, Id, <<>>, Action, null)};
reply(denied, _, Id, _, Scope, _) -> denied(Id, Scope);
reply(unknown, _, Id, _, Scope, _) ->
    %% Transport loss can follow quorum commit. A retry has the same business identity.
    {reply, message_ds:assemble_msg(<<"S2C">>, <<>>, Scope,
                #{<<"outcome">> => <<"unknown">>}, Id, <<>>, <<"service_unavailable">>, null)};
reply(unavailable, _, Id, _, Scope, _) ->
    {reply, message_ds:assemble_s2c(Id, <<"service_unavailable">>, Scope)}.

denied(Id, To) -> {reply, message_ds:assemble_s2c(Id, <<"permission_denied">>, To)}.
