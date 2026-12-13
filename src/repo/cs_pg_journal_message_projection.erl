-module(cs_pg_journal_message_projection).
-moduledoc "Project an already accepted human CS message in its canonical PG transaction.".
-export([project_accepted_in/4, record_position_in/4]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE).

%% The caller must verify Journal provenance and project the canonical message
%% on Conn first. This seam does not authorize a send or advance an SSE cursor.
-spec project_accepted_in(term(), pos_integer(), pos_integer(), map()) -> ok.
project_accepted_in(Conn, Org, Workspace, #{
    event_id := EventId,
    session_id := Session,
    conversation_id := Conversation,
    message_id := Message,
    accepted_at := At,
    actor_kind := Kind,
    business_identity_id := Identity,
    actor_user_id := Actor,
    response_effect := Effect
}) when
    is_integer(Org),
    Org > 0,
    is_integer(Workspace),
    Workspace > 0,
    is_integer(EventId),
    EventId > 0,
    is_integer(Session),
    Session > 0,
    is_integer(Conversation),
    Conversation > 0,
    is_integer(Message),
    Message > 0,
    is_integer(At),
    At > 0
->
    case valid_effect(Kind, Identity, Actor, Effect) of
        true ->
            Params = [
                EventId,
                Org,
                Workspace,
                Session,
                Conversation,
                Message,
                At,
                atom_to_binary(Kind),
                cs_pg_common:nullify(Identity),
                cs_pg_common:nullify(Actor),
                details(Message, Effect)
            ],
            ensure_projected(insert_event(Conn, Params, Effect));
        false ->
            abort_projection(invalid_cs_accepted_message)
    end;
project_accepted_in(_, _, _, _) ->
    abort_projection(invalid_cs_accepted_message).

%% Called only after exact Journal provenance and the canonical message/audit
%% rows have been verified in this same transaction.
-spec record_position_in(term(), {pos_integer(), pos_integer(), pos_integer()}, map(), map()) -> ok.
record_position_in(
    Conn,
    {Org, Workspace, Conversation},
    #{
        conversation_id := Conversation,
        session_id := Session,
        message_id := Message,
        event_id := CsEvent
    },
    #{
        partition_key := <<"fenced:", _:64/binary>> = Partition,
        partition_seq := Seq,
        event_id := <<"fenced-event:", _:64/binary>> = JournalEvent
    }
) when
    is_integer(Seq), Seq > 0
->
    Params = [
        Org, Workspace, Conversation, Session, Message, CsEvent, Partition, Seq, JournalEvent
    ],
    ensure_projected(insert_position(Conn, Params));
record_position_in(_, _, _, _) ->
    abort_projection(invalid_cs_journal_position).

insert_position(Conn, Params) ->
    Sql = <<
        "INSERT INTO public.cs_journal_message_position"
        " (organization_id,workspace_id,conversation_id,session_id,message_id,cs_event_id,"
        "  partition_key,partition_seq,journal_event_id)"
        " SELECT $1,$2,$3,$4,$5,$6,$7,$8,$9"
        " FROM public.customer_service_event e JOIN public.customer_service_session s"
        " ON (s.organization_id,s.workspace_id,s.id)=(e.organization_id,e.workspace_id,e.session_id)"
        " WHERE (e.organization_id,e.workspace_id,e.session_id,e.id)=($1,$2,$4,$6)"
        " AND s.conversation_id=$3 AND e.action='message.appended'"
        " AND e.detail->'message_id'=to_jsonb($5::bigint)"
        " ON CONFLICT DO NOTHING RETURNING partition_seq"
    >>,
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1, _} -> ok;
        {ok, 0} -> verify_position(Conn, Params);
        {ok, 0, []} -> verify_position(Conn, Params);
        {error, Reason} -> {error, cs_pg_common:normalize_error(Reason)};
        _ -> {error, invalid_cs_position_projection_result}
    end.

verify_position(Conn, Params) ->
    Sql = <<
        "SELECT partition_seq FROM public.cs_journal_message_position"
        " WHERE (organization_id,workspace_id,conversation_id,session_id,message_id,cs_event_id,"
        "        partition_key,partition_seq,journal_event_id)=($1,$2,$3,$4,$5,$6,$7,$8,$9)"
    >>,
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [_]} -> ok;
        {ok, []} -> {error, cs_journal_position_projection_conflict};
        {error, Reason} -> {error, cs_pg_common:normalize_error(Reason)};
        _ -> {error, invalid_cs_position_projection_result}
    end.

valid_effect(visitor, Identity, undefined, Effect) when
    Identity =:= undefined; is_integer(Identity), Identity > 0
->
    Effect =:= none orelse Effect =:= first_visitor;
valid_effect(seat, Identity, Actor, Effect) when
    is_integer(Identity), Identity > 0, is_integer(Actor), Actor > 0
->
    case Effect of
        none ->
            true;
        {first_human, Visitor, VisitorAt} ->
            is_integer(Visitor) andalso Visitor > 0 andalso is_integer(VisitorAt) andalso
                VisitorAt > 0;
        _ ->
            false
    end;
valid_effect(_, _, _, _) ->
    false.

details(Message, Effect) ->
    %% The frozen response effect is part of exact replay identity. Keep the
    %% SSE resource hint unchanged and omit message bodies and credentials.
    Digest = crypto:hash(sha256, term_to_binary({cs_response_effect_v1, Effect}, [deterministic])),
    jsone:encode(#{
        <<"message_id">> => Message,
        <<"wal_response_effect_sha256">> => binary:encode_hex(Digest, lowercase)
    }).

-define(ACCEPTED_MESSAGE_SCOPE,
    " FROM customer_service_session s"
    " JOIN enterprise_message m ON (m.organization_id,m.workspace_id,m.conversation_id)"
    "     = (s.organization_id,s.workspace_id,s.conversation_id)"
    " WHERE (s.organization_id,s.workspace_id,s.id,s.conversation_id) = ($2,$3,$4,$5)"
    " AND m.id = $6 AND m.created_at = to_timestamp($7::bigint)"
    " AND (($8::text = 'visitor' AND m.sender_type = 'contact' AND m.sender_contact_id = s.contact_id)"
    "   OR ($8::text = 'seat' AND m.sender_type = 'business_identity'"
    "       AND m.sender_business_identity_id = $9 AND m.actor_user_id = $10))"
).

insert_event(
    Conn, [EventId, Org, Workspace, Session, _Conversation, Message, At | _] = Params, Effect
) ->
    Sql = <<
        "INSERT INTO customer_service_event"
        " (id,organization_id,workspace_id,session_id,business_identity_id,actor_user_id,actor_kind,action,detail,created_at)"
        " SELECT $1,$2,$3,$4,$9,$10,$8,'message.appended',$11::jsonb,to_timestamp($7::bigint)"
        ?ACCEPTED_MESSAGE_SCOPE
        " ON CONFLICT (id) DO NOTHING RETURNING id"
    >>,
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1, Result} when Result =:= [{EventId}]; Result =:= {EventId} ->
            apply_response_effect(Conn, [Org, Workspace, Session, Message, At], Effect);
        {ok, 0, []} ->
            verify_event(Conn, Params);
        {ok, 0} ->
            verify_event(Conn, Params);
        {error, Reason} ->
            {error, cs_pg_common:normalize_error(Reason)};
        _ ->
            {error, invalid_cs_projection_result}
    end.

verify_event(Conn, [EventId | _] = Params) ->
    Sql = <<
        "SELECT s.id"
        ?ACCEPTED_MESSAGE_SCOPE
        " AND EXISTS (SELECT 1 FROM customer_service_event e"
        " WHERE (e.id,e.organization_id,e.workspace_id,e.session_id) = ($1,$2,$3,$4)"
        " AND e.business_identity_id IS NOT DISTINCT FROM $9::bigint"
        " AND e.actor_user_id IS NOT DISTINCT FROM $10::bigint"
        " AND e.actor_kind = $8 AND e.action = 'message.appended'"
        " AND e.detail = $11::jsonb AND e.created_at = to_timestamp($7::bigint))"
    >>,
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [_]} -> ok;
        {ok, []} -> {error, {cs_accepted_message_projection_conflict, EventId}};
        {error, Reason} -> {error, cs_pg_common:normalize_error(Reason)}
    end.

-define(UPDATE_OPEN_RESPONSE,
    " WHERE (organization_id,workspace_id,id) = ($1,$2,$3)"
    " AND status <> 'closed' AND response_measurement_version = 1"
).

apply_response_effect(_Conn, _Params, none) ->
    ok;
apply_response_effect(Conn, Params, first_visitor) ->
    Sql = <<
        "UPDATE customer_service_session"
        " SET first_visitor_message_id=$4,first_visitor_message_at=to_timestamp($5::bigint)"
        ?UPDATE_OPEN_RESPONSE
        " AND first_visitor_message_id IS NULL AND first_visitor_message_at IS NULL"
    >>,
    write_response(Conn, Sql, Params);
apply_response_effect(Conn, [_, _, _, _, At] = Params, {first_human, Visitor, VisitorAt}) when
    At >= VisitorAt
->
    Sql = <<
        "UPDATE customer_service_session"
        " SET first_human_reply_id=$4,first_human_reply_at=to_timestamp($5::bigint)"
        ?UPDATE_OPEN_RESPONSE
        " AND first_human_reply_id IS NULL AND first_human_reply_at IS NULL"
        " AND first_visitor_message_id=$6 AND first_visitor_message_at=to_timestamp($7::bigint)"
    >>,
    write_response(Conn, Sql, Params ++ [Visitor, VisitorAt]);
apply_response_effect(_, _, _) ->
    {error, invalid_cs_response_order}.

write_response(Conn, Sql, Params) ->
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1} -> ok;
        {ok, 0} -> {error, cs_response_projection_out_of_order};
        {error, Reason} -> {error, cs_pg_common:normalize_error(Reason)}
    end.

-spec ensure_projected(ok | {error, term()}) -> ok.
ensure_projected(ok) ->
    ok;
ensure_projected({error, Reason}) ->
    abort_projection(Reason).

-spec abort_projection(term()) -> no_return().
abort_projection(Reason) ->
    elib_pg:abort({rollback, {cs_accepted_message_projection_failed, Reason}}).

-else.
project_accepted_in(_, _, _, _) -> elib_pg:abort({rollback, feature_disabled}).
record_position_in(_, _, _, _) -> elib_pg:abort({rollback, feature_disabled}).
-endif.
