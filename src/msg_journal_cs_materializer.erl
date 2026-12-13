-module(msg_journal_cs_materializer).
-moduledoc "Prepare sealed human customer-service text and provable response effects.".

-export([prepare/5, prepare_visitor/5]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
-define(MAX_ID, 16#7fffffffffffffff).
-define(MAX_SMALL, 16#7fffffff).
-define(ID(N), (is_integer(N) andalso N > 0 andalso N =< ?MAX_ID)).
-define(POS32(N), (is_integer(N) andalso N > 0 andalso N =< ?MAX_SMALL)).

-spec prepare(
    msg_journal_cs_conversation_revision:scope(), pos_integer(), map(), map(), non_neg_integer()
) ->
    {ok, map(), map()} | {error, term()}.
prepare(
    {Org, Workspace, Conversation} = Scope,
    Actor,
    #{
        identity := Identity,
        session_id := Session,
        policy_id := Policy,
        policy_version := PolicyVersion,
        retention_days := Days,
        key_version := Version
    } = Admission,
    #{body := Body, client_msg_id := Client, asset_ids := []},
    Head
) when
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    ?ID(Actor),
    ?ID(Identity),
    ?ID(Session),
    ?ID(Policy),
    ?POS32(PolicyVersion),
    ?POS32(Days),
    ?POS32(Version),
    is_integer(Head),
    Head >= 0,
    Head =< ?MAX_ID,
    is_binary(Body),
    byte_size(Body) > 0,
    byte_size(Body) =< 16000,
    is_binary(Client),
    byte_size(Client) > 0,
    byte_size(Client) =< 256
->
    Sender = #{
        sender_type => business_identity,
        sender_contact_id => undefined,
        sender_business_identity_id => Identity,
        actor_user_id => Actor
    },
    prepare_response(Scope, Sender, Admission, Body, Client, Head, fun effect/1);
prepare(_, _, _, #{asset_ids := [_ | _]}, _) ->
    {error, cs_journal_asset_reservation_unavailable};
prepare(_, _, _, _, _) ->
    {error, invalid_cs_material}.

-spec prepare_visitor(
    msg_journal_cs_conversation_revision:scope(), pos_integer(), map(), map(), non_neg_integer()
) ->
    {ok, map(), map()} | {error, term()}.
prepare_visitor(
    {Org, Workspace, Conversation} = Scope,
    Contact,
    #{
        session_id := Session,
        policy_id := Policy,
        policy_version := PolicyVersion,
        retention_days := Days,
        key_version := Version
    } = Admission,
    #{body := Body, client_msg_id := Client, asset_ids := []},
    Head
) when
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    ?ID(Contact),
    ?ID(Session),
    ?ID(Policy),
    ?POS32(PolicyVersion),
    ?POS32(Days),
    ?POS32(Version),
    is_integer(Head),
    Head >= 0,
    Head =< ?MAX_ID,
    is_binary(Body),
    byte_size(Body) > 0,
    byte_size(Body) =< 16000,
    is_binary(Client),
    byte_size(Client) > 0,
    byte_size(Client) =< 256
->
    Sender = #{
        sender_type => contact,
        sender_contact_id => Contact,
        sender_business_identity_id => undefined,
        actor_user_id => undefined
    },
    prepare_response(Scope, Sender, Admission, Body, Client, Head, fun visitor_effect/1);
prepare_visitor(_, _, _, #{asset_ids := [_ | _]}, _) ->
    {error, cs_journal_asset_reservation_unavailable};
prepare_visitor(_, _, _, _, _) ->
    {error, invalid_cs_material}.

prepare_response(Scope, Sender, Admission, Body, Client, Head, ResponseEffect) ->
    case response_state(Admission, Head) of
        {ok, State} ->
            case ResponseEffect(State) of
                {ok, Effect} -> prepare_sealed(Scope, Sender, Admission, Body, Client, Effect);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

%% Durable state and expected head came from the same authorized Ra read.
%% The append rechecks the head and exact effect in that conversation.
response_state(
    #{
        session_id := Session,
        response_state := #{head := Head, session_id := Session, state := State}
    },
    Head
) ->
    {ok, State};
response_state(_, _) ->
    {error, cs_response_state_unavailable}.

effect(measurement_disabled) ->
    {ok, none};
effect(completed) ->
    {ok, none};
effect(no_visitor) ->
    {ok, none};
effect({awaiting_first_human, Visitor, VisitorAt}) when ?ID(Visitor), ?ID(VisitorAt) ->
    {ok, {first_human, Visitor, VisitorAt}};
effect(_) ->
    {error, cs_response_state_unavailable}.

visitor_effect(no_visitor) ->
    {ok, first_visitor};
visitor_effect(State) ->
    case effect(State) of
        {ok, _} -> {ok, none};
        {error, _} = Error -> Error
    end.

prepare_sealed(Scope, Sender, #{key_version := Version} = Admission, Body, Client, Effect) ->
    case eb_env_keyring:key_ref() of
        {ok, #{key_version := Version} = KeyRef} ->
            seal_with_ids(Scope, Sender, Admission, Body, Client, Effect, KeyRef);
        {ok, _} ->
            {error, cs_key_version_not_active};
        {error, _} ->
            {error, cs_keyring_unavailable}
    end.

seal_with_ids({Org, Workspace, Conversation}, Sender, Admission, Body, Client, Effect, KeyRef) ->
    case ids() of
        {ok, MessageId, EventId, AuditId} ->
            Aad = #{
                organization_id => Org,
                workspace_id => Workspace,
                conversation_id => Conversation,
                message_id => MessageId
            },
            case eb_managed_crypto:seal(Aad, Body, KeyRef) of
                {ok, Sealed} ->
                    build(
                        Conversation,
                        Sender,
                        Admission,
                        Client,
                        Effect,
                        {MessageId, EventId, AuditId},
                        Sealed
                    );
                {error, _} ->
                    {error, cs_message_seal_failed}
            end;
        {error, _} = Error ->
            Error
    end.

ids() ->
    try
        Message = elib_tsid:generate(enterprise_message),
        Event = elib_tsid:generate(cs_event),
        Audit = elib_tsid:generate(enterprise_audit),
        case ?ID(Message) andalso ?ID(Event) andalso ?ID(Audit) of
            true -> {ok, Message, Event, Audit};
            false -> {error, cs_message_ids_unavailable}
        end
    catch
        error:_ -> {error, cs_message_ids_unavailable}
    end.

build(
    Conversation,
    Sender,
    #{
        session_id := Session,
        policy_id := Policy,
        policy_version := PolicyVersion,
        retention_days := Days,
        key_version := Version
    },
    Client,
    Effect,
    {Message, Event, Audit},
    #{cipher := Cipher, key_version := Version, aad_hash := AadHash}
) ->
    {ok,
        Sender#{
            id => Message,
            conversation_id => Conversation,
            client_msg_id => Client,
            body_cipher => Cipher,
            aad_hash => AadHash,
            key_version => Version,
            content_hash => binary:encode_hex(crypto:hash(sha256, Cipher), lowercase),
            policy_id => Policy,
            policy_version => PolicyVersion,
            retention_days => Days
        },
        #{
            session_id => Session,
            event_id => Event,
            audit_id => Audit,
            asset_ids => [],
            response_effect => Effect
        }};
build(_, _, _, _, _, _, _) ->
    {error, cs_message_seal_failed}.

-else.
prepare(_, _, _, _, _) -> {error, feature_disabled}.
prepare_visitor(_, _, _, _, _) -> {error, feature_disabled}.
-endif.
