-module(msg_journal_c2c_mutation_ingress).
-moduledoc "WebSocket entry for WAL-owned direct message edits, revokes and reads.".
-export([edit/3, revoke/3, read/3]).

edit(Id, Uid, Frame) -> route(edit, Id, Uid, Frame).
revoke(Id, Uid, Frame) -> route(revoke, Id, Uid, Frame).
read(Id, Uid, Frame) -> route(read, Id, Uid, Frame).

route(Kind, Id, Uid, Frame) ->
    To = maps:get(<<"to">>, Frame, <<>>),
    Auth = maps:get(journal_auth_context, Frame, #{}),
    case parse(Kind, Id, Uid, To, Auth, Frame) of
        {ok, Peer, Request} ->
            submit(Kind, Id, Uid, To, Peer, Request, Auth);
        {error, Reason} ->
            reject(Kind, Id, To, Reason, false)
    end.

parse(read, Id, Uid, To, #{current_uid := Uid, auth_did := Did}, #{<<"payload">> := Payload}) when
    is_integer(Uid),
    Uid > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    byte_size(Did) =< 64,
    is_binary(Id),
    byte_size(Id) > 0,
    byte_size(Id) =< 40,
    is_map(Payload)
->
    Peer = peer(To),
    Targets = maps:get(<<"msg_ids">>, Payload, [Id]),
    case
        Peer > 0 andalso Peer =/= Uid andalso is_list(Targets) andalso
            Targets =/= [] andalso length(Targets) =< 64 andalso
            lists:all(
                fun(T) -> is_binary(T) andalso byte_size(T) > 0 andalso byte_size(T) =< 40 end,
                Targets
            )
    of
        true -> {ok, Peer, #{kind => read, target => Targets, request_id => Id, content => <<>>}};
        false -> {error, invalid_frame}
    end;
parse(
    Kind,
    Id,
    Uid,
    To,
    #{current_uid := Uid, auth_did := Did},
    #{<<"payload">> := #{<<"original_msg_id">> := Target} = Payload} = Frame
) when
    Kind =/= read,
    is_integer(Uid),
    Uid > 0,
    is_binary(Did),
    byte_size(Did) > 0,
    is_binary(Id),
    byte_size(Id) > 0,
    byte_size(Id) =< 40,
    is_binary(Target),
    byte_size(Target) > 0,
    byte_size(Target) =< 40
->
    Peer = peer(To),
    Content =
        case Kind of
            revoke -> <<>>;
            edit -> maps:get(<<"content">>, Payload, undefined)
        end,
    E2EE = maps:get(<<"e2ee">>, Frame, null),
    case
        {
            Peer > 0 andalso Peer =/= Uid,
            E2EE =:= null orelse E2EE =:= <<>>,
            is_binary(Content) andalso byte_size(Content) =< 16384 andalso
                (Kind =:= revoke orelse byte_size(Content) > 0)
        }
    of
        {true, true, true} ->
            {ok, Peer, #{kind => Kind, target => Target, request_id => Id, content => Content}};
        {_, false, _} ->
            {error, unsupported_encrypted_action};
        _ ->
            {error, invalid_frame}
    end;
parse(_, _, _, _, _, _) ->
    {error, invalid_frame}.

peer(Value) when is_integer(Value), Value =< 16#7fffffffffffffff -> Value;
peer(Value) when is_binary(Value), byte_size(Value) =< 19 ->
    try
        peer(binary_to_integer(Value))
    catch
        error:badarg -> 0
    end;
peer(_) ->
    0.

submit(Kind, Id, Uid, To, Peer, Request, Auth) ->
    Timeout = msg_journal_projector:timeout_ms(),
    case msg_c2c_logic:journal_cutover_route(Uid, Peer) of
        {journal, #{cutover_epoch := Epoch}} ->
            case msg_journal_c2c_lease_cache:get(Auth, Peer, Timeout) of
                {ok, _, #{actor := Uid, subject := Peer} = Proof} ->
                    append(Kind, Id, To, Epoch, Request, Proof, Auth, Peer, Timeout);
                _ ->
                    reject(Kind, Id, To, lease_unavailable, true)
            end;
        %% `unowned` is an explicit quorum answer: the pair has no WAL generation,
        %% so nothing this ingress admits can be verified there and a retry cannot
        %% succeed. Answer final; the client drops the request instead of resending
        %% it every flush. Only an unknown owner (`unavailable`) is transient.
        unowned ->
            reject(Kind, Id, To, c2c_mutation_unowned, false);
        _ ->
            reject(Kind, Id, To, journal_unavailable, true)
    end.

append(Kind, Id, To, Epoch, Request, Proof, Auth, Peer, Timeout) ->
    case msg_journal_route:request(append_c2c_mutation, [Epoch, Request, Proof, Timeout]) of
        {ok, {ok, Outcome, EventId, Partition, Seq}, _} when
            Outcome =:= committed; Outcome =:= duplicate
        ->
            notify_devices(maps:get(actor, Proof), Peer),
            accepted(Kind, Id, To, Request, EventId, Partition, Seq, Timeout);
        {ok, {error, lease_fence_mismatch}, _} ->
            msg_journal_c2c_lease_cache:clear(Auth, Peer),
            reject(Kind, Id, To, lease_fence_mismatch, true);
        {ok, {error, Reason}, _} ->
            reject(Kind, Id, To, Reason, retryable(Reason));
        _ ->
            reject(Kind, Id, To, journal_unavailable, true)
    end.

notify_devices(Actor, Peer) ->
    lists:foreach(
        fun(Uid) ->
            case imboy_syn:notify_offline_pull(Uid, notify_wal_offline_pull) of
                ok ->
                    ok;
                {error, Reason} ->
                    logger:warning("C2C mutation wakeup unavailable uid=~B reason=~p", [Uid, Reason])
            end
        end,
        [Actor, Peer]
    ).

accepted(Kind, Id, To, Request, EventId, Partition, Seq, Timeout) ->
    case msg_journal_route:request(c2c_mutation_accepted_at, [EventId, Timeout]) of
        {ok, {ok, AcceptedAt}, _} ->
            Base = receipt(Kind, Id, To, <<"journal_action_accepted">>),
            Committed = Base#{
                <<"status">> => <<"accepted">>,
                <<"judged_at">> => AcceptedAt,
                <<"partition_key">> => Partition,
                <<"correlation">> => EventId,
                <<"partition_seq">> => Seq
            },
            {reply, accepted_fields(Kind, Request, Committed)};
        _ ->
            reject(Kind, Id, To, journal_unavailable, true)
    end.

accepted_fields(read, _, Receipt) ->
    Receipt;
accepted_fields(_, #{target := Target, content := Content}, Receipt) ->
    Receipt#{<<"target_msg_id">> => Target, <<"content">> => Content}.

retryable(window_expired) -> false;
retryable(c2c_mutation_unauthorized) -> false;
retryable(c2c_mutation_source_unverified) -> false;
retryable(c2c_mutation_identity_conflict) -> false;
retryable(idempotency_conflict) -> false;
retryable(invalid_c2c_mutation) -> false;
retryable(_) -> true.

reject(Kind, Id, To, Reason, Retryable) ->
    Base = receipt(Kind, Id, To, <<"journal_action_rejected">>),
    ReasonText =
        case is_atom(Reason) of
            true -> atom_to_binary(Reason, utf8);
            false -> <<"journal_unavailable">>
        end,
    {reply, Base#{
        <<"status">> => <<"rejected">>, <<"reason">> => ReasonText, <<"retryable">> => Retryable
    }}.

receipt(Kind, Id, To, Action) ->
    Base = message_ds:assemble_s2c(Id, Action, To),
    Base#{<<"message_type">> => <<"C2C">>, <<"action_kind">> => atom_to_binary(Kind, utf8)}.
