-module(msg_journal_cs_device_ack_projection).
-include("generated/imboy_product_features.hrl").
-moduledoc "Project verified native customer-service device acknowledgments.".
-export([project/4]).

-define(ID(N), (is_integer(N) andalso N > 0 andalso N =< 16#7fffffffffffffff)).

-spec project(term(), binary(), pos_integer(), map()) -> ok.
project(
    Conn,
    <<"csack:", Suffix/binary>> = Partition,
    Seq,
    #{
        event_id := <<"cs-device-ack:", _:64/binary>> = Id,
        idempotency_key := Id,
        partition_key := Partition,
        partition_seq := Seq,
        event_type := <<"sync.cs_device_ack.v1">>,
        schema_version := 1,
        producer_id := Producer,
        payload := Payload,
        accepted_at_ms := At
    } = Event
) when
    ?ID(Seq), ?ID(At), is_binary(Payload), byte_size(Payload) =< 2048
->
    case decode(Payload) of
        {ok,
            {cs_device_ack_v1, Tenant, Scope, Session, Actor, Device,
                <<"fenced-event:", _:64/binary>>, TargetSeq, Message,
                Identity}} when
            ?ID(Session),
            ?ID(Actor),
            ?ID(TargetSeq),
            ?ID(Message),
            ?ID(Identity),
            is_binary(Tenant),
            is_binary(Device),
            byte_size(Device) > 0,
            byte_size(Device) =< 256
        ->
            case {application:get_env(imboy, journal_lease_tenant), integer_to_binary(Actor)} of
                {{ok, {dedicated, Tenant}}, Producer} ->
                    project_verified(
                        Conn,
                        Scope,
                        Suffix,
                        Tenant,
                        Event,
                        #{
                            message_id => Message,
                            recipient => {identity, Identity},
                            device_id => Device,
                            accepted_at_ms => At
                        }
                    );
                _ ->
                    abort(cs_ack_producer_mismatch)
            end;
        _ ->
            abort(invalid_cs_ack_payload)
    end;
project(_, _, _, _) ->
    abort(invalid_cs_ack_event).

project_verified(Conn, <<"cs-conversation:", Rest/binary>> = Scope, Suffix, Tenant, Event, Ack) ->
    case {scope_ids(Rest), imboy_journal:fenced_event_partition(Tenant, Scope)} of
        {{ok, Org, Workspace, Conversation}, <<"fenced:", Suffix/binary>>} ->
            case
                msg_journal_route:request(verify_cs_device_ack, [
                    Event, msg_journal_projector:timeout_ms()
                ])
            of
                {ok, ok, _} ->
                    project_delivery_ack(Conn, Org, Workspace, Conversation, Ack);
                _ ->
                    abort(cs_ack_provenance_unverified)
            end;
        _ ->
            abort(cs_ack_scope_mismatch)
    end;
project_verified(_, _, _, _, _, _) ->
    abort(cs_ack_scope_mismatch).

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
project_delivery_ack(Conn, Org, Workspace, Conversation, Ack) ->
    eb_pg_store:project_delivery_ack_in(
        Conn,
        Org,
        Workspace,
        Ack#{id => eb_tsid:new_id(enterprise_message_delivery), conversation_id => Conversation}
    ).
-else.
project_delivery_ack(_, _, _, _, _) -> abort(feature_disabled).
-endif.

scope_ids(Bytes) ->
    try [binary_to_integer(Id) || Id <- binary:split(Bytes, <<":">>, [global])] of
        [Org, Workspace, Conversation] when ?ID(Org), ?ID(Workspace), ?ID(Conversation) ->
            case msg_journal_cs_conversation_revision:scope_key({Org, Workspace, Conversation}) of
                <<"cs-conversation:", Bytes/binary>> -> {ok, Org, Workspace, Conversation};
                _ -> error
            end;
        _ ->
            error
    catch
        error:badarg -> error
    end.

decode(Payload) ->
    try binary_to_term(Payload, [safe, used]) of
        {Term, Used} when Used =:= byte_size(Payload) -> {ok, Term};
        _ -> error
    catch
        error:badarg -> error
    end.

-spec abort(term()) -> no_return().
abort(Reason) -> elib_pg:abort({rollback, {cs_device_ack_projection_failed, Reason}}).
