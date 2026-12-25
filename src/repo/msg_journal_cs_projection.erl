-module(msg_journal_cs_projection).
-moduledoc "Verify and atomically project fenced enterprise direct admissions.".
-export([project/4]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
-spec project(term(), binary(), pos_integer(), map()) -> ok.
project(
    Conn,
    Partition,
    Seq,
    #{
        event_id := Id,
        idempotency_key := Id,
        partition_key := Partition,
        partition_seq := Seq,
        event_type := <<"event.fenced.v1">>,
        schema_version := 1,
        producer_id := Producer,
        accepted_at_ms := Stamp,
        payload := Payload
    } = Event
) when is_integer(Stamp), Stamp >= 1000, is_integer(Seq), Seq > 0 ->
    case msg_journal_cs_accepted_event:decode(Payload, Stamp div 1000) of
        {ok, #{
            scope := Scope,
            material := #{message := Message} = Material,
            effects := Effects,
            cs := Cs
        }} ->
            verify_and_project(
                Conn, Partition, Id, Producer, Event, Scope, Message, Material, Effects, Cs
            );
        {error, Reason} ->
            abort(Reason)
    end;
project(_, _, _, _) ->
    abort(invalid_cs_fenced_event).

verify_and_project(
    Conn,
    Partition,
    Id,
    Producer,
    Event,
    {Org, Workspace, _} = Scope,
    #{id := MessageId, client_msg_id := Client} = Message,
    Material,
    Effects,
    Cs
) ->
    case {application:get_env(imboy, journal_lease_tenant), producer_identity(Message)} of
        {{ok, {dedicated, Tenant}}, {Producer, Actor}} ->
            ScopeKey = msg_journal_cs_conversation_revision:scope_key(Scope),
            Request = #{
                scope => ScopeKey,
                request_id => msg_journal_cs_accepted_event:request_key(Client),
                idempotency_profile => cs_conversation_v1
            },
            %% Both producer classes share the same conversation request key.
            case
                {
                    imboy_journal:fenced_event_partition(Tenant, ScopeKey),
                    imboy_journal:fenced_event_id_for_request(Request, #{
                        tenant => Tenant, actor => Actor
                    })
                }
            of
                {Partition, {ok, Id}} ->
                    case
                        msg_journal_route_lease:verify_fenced_event(
                            Event, msg_journal_projector:timeout_ms()
                        )
                    of
                        {ok, ok, _} ->
                            ok = cs_pg_journal_legacy_inventory:with_verified_projection_tx(
                                Conn, Scope, MessageId, Client, fun() ->
                                    eb_pg_canonical_tx:project_accepted_in(
                                        Conn, Org, Workspace, Material, Effects
                                    )
                                end
                            ),
                            cs_pg_journal_message_projection:project_accepted_in(
                                Conn, Org, Workspace, Cs
                            ),
                            cs_pg_journal_message_projection:record_position_in(
                                Conn, Scope, Cs, Event
                            );
                        _ ->
                            abort(cs_event_provenance_unverified)
                    end;
                _ ->
                    abort(cs_event_scope_mismatch)
            end;
        _ ->
            abort(cs_event_producer_mismatch)
    end.

producer_identity(#{sender_type := business_identity, actor_user_id := Actor}) ->
    {integer_to_binary(Actor), Actor};
producer_identity(#{sender_type := contact, sender_contact_id := Contact}) ->
    {<<"cs-contact:", (integer_to_binary(Contact))/binary>>, Contact}.

-spec abort(term()) -> no_return().
abort(Reason) ->
    elib_pg:abort({rollback, {cs_fenced_projection_failed, Reason}}).

-else.
project(_, _, _, _) ->
    elib_pg:abort({rollback, {cs_fenced_projection_failed, feature_disabled}}).
-endif.
