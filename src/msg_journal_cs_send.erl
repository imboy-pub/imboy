-module(msg_journal_cs_send).
-moduledoc "Append a human customer-service message to its owned Journal conversation.".

-export([send/5, send/6]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
-define(MAX_ID, 16#7fffffffffffffff).
-define(ID(V), (is_integer(V) andalso V > 0 andalso V =< ?MAX_ID)).

-type scope() :: msg_journal_cs_conversation_revision:scope().
-type materializer() :: fun(
    (scope(), pos_integer(), map(), map(), non_neg_integer()) ->
        {ok, map(), map()} | {error, term()}
).

%% The route will supply authenticated State and a server-owned materializer.
%% The materializer receives the Ra response state and head from the same read.
-spec send(scope(), map(), map(), materializer(), pos_integer()) -> {ok, map()} | {error, term()}.
send(Scope, Auth, Input, Materialize, Timeout) ->
    send(Scope, Auth, Input, undefined, Materialize, Timeout).

-spec send(scope(), map(), map(), undefined | pos_integer(), materializer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
send(
    {Org, Workspace, Conversation} = Scope, Auth, Input, ExpectedIdentity, Materialize, Timeout
) when
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    is_map(Auth),
    is_function(Materialize, 5),
    (ExpectedIdentity =:= undefined orelse ?ID(ExpectedIdentity)),
    is_integer(Timeout),
    Timeout > 0
->
    case normalize(Input) of
        {ok, Normalized} ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            send_authenticated(Scope, Auth, Normalized, ExpectedIdentity, Materialize, Deadline);
        {error, _} = Error ->
            Error
    end;
send(_, _, _, _, _, _) ->
    {error, invalid_cs_send}.

normalize(#{client_msg_id := Client, body := Body} = Input) when
    is_binary(Client),
    byte_size(Client) > 0,
    byte_size(Client) =< 256,
    is_binary(Body),
    byte_size(Body) > 0
->
    case maps:get(asset_ids, Input, []) of
        [] when map_size(Input) =:= 2; map_size(Input) =:= 3 andalso is_map_key(asset_ids, Input) ->
            case validate_body(Body) of
                ok -> {ok, #{client_msg_id => Client, body => Body, asset_ids => []}};
                {error, _} = Error -> Error
            end;
        [_ | _] when map_size(Input) =:= 3, is_map_key(asset_ids, Input) ->
            {error, cs_journal_asset_reservation_unavailable};
        _ ->
            {error, invalid_cs_send}
    end;
normalize(_) ->
    {error, invalid_cs_send}.

-ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE).
validate_body(Body) ->
    cs_seat_message_body:validate(#{sender_type => <<"business_identity">>, body => Body}).
-else.
validate_body(_) ->
    {error, feature_disabled}.
-endif.

send_authenticated(Scope, Auth, Input, ExpectedIdentity, Materialize, Deadline) ->
    case msg_journal_ws_session:proof(Auth) of
        {ok, #{aud := session, tenant := Tenant, actor := Actor} = Proof} when ?ID(Actor) ->
            case application:get_env(imboy, journal_lease_tenant) of
                {ok, {dedicated, Tenant}} ->
                    send_authorized(Scope, Proof, Input, ExpectedIdentity, Materialize, Deadline);
                _ ->
                    {error, cs_journal_tenant_mismatch}
            end;
        {error, _} = Error ->
            Error;
        _ ->
            {error, invalid_cs_session_proof}
    end.

send_authorized(Scope, #{actor := Actor} = Proof, Input, ExpectedIdentity, Materialize, Deadline) ->
    case msg_journal_cs_send_authority:resolve(Scope, Actor) of
        {ok, #{identity := Identity} = Admission} when
            ExpectedIdentity =:= undefined; ExpectedIdentity =:= Identity
        ->
            send_bound(Scope, Proof, Input, Admission, Materialize, Deadline);
        {ok, _} ->
            {error, cs_conversation_seat_mismatch};
        {error, _} = Error ->
            Error
    end.

send_bound(
    Scope,
    #{actor := Actor, tenant := Tenant} = Proof,
    Input,
    #{session_id := Session, expected_revisions := Fences} = Admission,
    Materialize,
    Deadline
) ->
    ScopeKey = msg_journal_cs_conversation_revision:scope_key(Scope),
    Request = #{
        scope => ScopeKey,
        session_id => Session,
        idempotency_profile => cs_conversation_v1,
        request_id => msg_journal_cs_accepted_event:request_key(maps:get(client_msg_id, Input)),
        expected_revisions => Fences,
        request_sha256 => digest(Scope, Actor, Admission, Input)
    },
    Partition = imboy_journal:fenced_event_partition(Tenant, ScopeKey),
    case imboy_journal:fenced_event_id_for_request(Request, Proof) of
        {ok, EventId} ->
            Context = #{
                scope => Scope,
                proof => Proof,
                admission => Admission,
                request => Request,
                partition => Partition,
                event_id => EventId,
                deadline => Deadline
            },
            case receipt(Context) of
                missing -> materialize_after_response(Context, Input, Materialize);
                Result -> Result
            end;
        {error, _} = Error ->
            Error
    end.

digest(Scope, Actor, #{identity := Identity, session_id := Session}, Input) ->
    crypto:hash(
        sha256,
        term_to_binary(
            {cs_send_v1, Scope, Actor, Identity, Session, Input}, [
                deterministic, {minor_version, 2}
            ]
        )
    ).

receipt(#{
    request := #{request_sha256 := Digest} = Request,
    proof := Proof,
    event_id := EventId,
    partition := Partition,
    deadline := Deadline,
    admission := #{identity := Identity}
}) ->
    case
        within(Deadline, fun(Time) ->
            msg_journal_route:request(fenced_event_receipt, [Request, Proof, Time])
        end)
    of
        {ok,
            {ok, #{
                request_sha256 := Digest,
                value := <<1, MessageId:64>>,
                event_id := EventId,
                partition_key := Partition,
                partition_seq := Seq,
                accepted_at_ms := Stamp
            }},
            _} when
            ?ID(MessageId), ?ID(Seq), ?ID(Stamp), Stamp >= 1000
        ->
            {ok, #{
                message_id => MessageId,
                event_id => EventId,
                partition_key => Partition,
                partition_seq => Seq,
                accepted_at_ms => Stamp,
                identity => Identity,
                actor => maps:get(actor, Proof)
            }};
        {ok, missing, _} ->
            missing;
        Reply ->
            journal_error(Reply)
    end.

materialize_after_response(
    #{
        request := Request,
        proof := Proof,
        admission := #{session_id := Session} = Admission,
        deadline := Deadline
    } = Context,
    Input,
    Materialize
) ->
    Query = (maps:with([scope, expected_revisions], Request))#{session_id => Session},
    case
        within(Deadline, fun(Time) ->
            msg_journal_route:request(cs_conversation_response, [Query, Proof, Time])
        end)
    of
        {ok, {ok, #{session_id := Session, head := Head, state := State}}, _} when
            is_integer(Head), Head >= 0, Head =< ?MAX_ID
        ->
            Response = #{head => Head, session_id => Session, state => State},
            materialize(
                Context#{admission := Admission#{response_state => Response}},
                Input,
                Materialize,
                Head
            );
        Reply ->
            journal_error(Reply)
    end.

materialize(
    #{scope := Scope, admission := Admission, proof := #{actor := Actor}, deadline := Deadline} =
        Context,
    Input,
    Materialize,
    Head
) ->
    within(Deadline, fun(_) ->
        case Materialize(Scope, Actor, Admission, Input, Head) of
            {ok, Message, Effects} -> encode_and_append(Context, Input, Head, Message, Effects);
            {error, _} = Error -> Error
        end
    end).

encode_and_append(
    #{
        scope := {Org, Workspace, Conversation},
        proof := #{actor := Actor} = Proof,
        admission := #{
            identity := Identity,
            session_id := Session,
            policy_id := Policy,
            policy_version := PolicyVersion,
            retention_days := Days,
            key_version := KeyVersion
        },
        request := #{request_sha256 := Digest} = Request,
        event_id := EventId,
        partition := Partition,
        deadline := Deadline
    } = Context,
    #{client_msg_id := Client, asset_ids := Assets},
    Head,
    #{
        id := MessageId,
        actor_user_id := Actor,
        sender_business_identity_id := Identity,
        conversation_id := Conversation,
        client_msg_id := Client,
        policy_id := Policy,
        policy_version := PolicyVersion,
        retention_days := Days,
        key_version := KeyVersion,
        body_cipher := Cipher
    } = Message,
    #{session_id := Session, asset_ids := Assets} = Effects
) when
    ?ID(MessageId), is_binary(Cipher), byte_size(Cipher) =< 131072
->
    Aad = #{
        organization_id => Org,
        workspace_id => Workspace,
        conversation_id => Conversation,
        message_id => MessageId
    },
    case encode_material(Aad, Message, Effects) of
        {ok, Payload, MinimumAcceptedAt} ->
            Append = Request#{
                payload => Payload,
                expected_head => Head,
                minimum_accepted_at_ms => MinimumAcceptedAt,
                receipt => #{request_sha256 => Digest, value => <<1, MessageId:64>>}
            },
            case
                within(Deadline, fun(Time) ->
                    msg_journal_route:append_fenced_event(Append, Proof, Time)
                end)
            of
                {ok, {ok, Kind, EventId, Partition, Seq}, _} when
                    (Kind =:= committed orelse Kind =:= duplicate), ?ID(Seq)
                ->
                    case receipt(Context) of
                        missing -> {error, cs_journal_receipt_unavailable};
                        Result -> Result
                    end;
                Reply ->
                    journal_error(Reply)
            end;
        {error, _} = Error ->
            Error
    end;
encode_and_append(_, _, _, _, _) ->
    {error, invalid_cs_material}.

encode_material(
    #{organization_id := Org, workspace_id := Workspace} = Aad,
    #{aad_hash := AadHash, body_cipher := Cipher, content_hash := ContentHash} = Message,
    #{response_effect := Effect} = Effects
) ->
    case
        eb_managed_crypto:aad_hash(Aad) =:= {ok, AadHash} andalso
            binary:encode_hex(crypto:hash(sha256, Cipher), lowercase) =:= ContentHash
    of
        false ->
            {error, invalid_cs_material};
        true ->
            case
                {
                    minimum_accepted_at(Effect),
                    msg_journal_cs_accepted_event:encode(Org, Workspace, Message, Effects)
                }
            of
                {{ok, Minimum}, {ok, Payload}} -> {ok, Payload, Minimum};
                _ -> {error, invalid_cs_material}
            end
    end;
encode_material(_, _, _) ->
    {error, invalid_cs_material}.

minimum_accepted_at(none) ->
    {ok, 0};
minimum_accepted_at({first_human, Visitor, VisitorAt}) when
    ?ID(Visitor), ?ID(VisitorAt), VisitorAt =< ?MAX_ID div 1000
->
    {ok, VisitorAt * 1000};
minimum_accepted_at(_) ->
    {error, invalid_cs_material}.

within(Deadline, Call) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Remaining when Remaining > 0 -> Call(Remaining);
        _ -> {error, cs_journal_timeout}
    end.

journal_error({ok, {error, Reason}, _}) -> {error, Reason};
journal_error({error, _} = Error) -> Error;
journal_error({timeout, _}) -> {error, cs_journal_timeout};
journal_error(_) -> {error, cs_journal_unavailable}.

-else.
send(_, _, _, _, _) -> {error, feature_disabled}.
send(_, _, _, _, _, _) -> {error, feature_disabled}.
-endif.
