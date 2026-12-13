-module(msg_journal_cs_accepted_event).
-moduledoc "Wire contract for sealed customer-service message admissions.".
-export([is_payload/1, encode/4, decode/2, request_key/1]).

-define(PREFIX, "imboy-cs-accepted:").
-define(MAX_ID, 16#7fffffffffffffff).
-define(MAX_SMALL_INT, 16#7fffffff).
-define(MAX_CIPHER, 131072).
-define(MAX_CLIENT_ID, 256).
-define(MAX_ASSETS, 64).
-define(ID(Value), (is_integer(Value) andalso Value > 0 andalso Value =< ?MAX_ID)).
-define(POS32(Value), (is_integer(Value) andalso Value > 0 andalso Value =< ?MAX_SMALL_INT)).

%% The reserved prefix also claims future versions, which must fail closed
%% instead of being handed to the existing channel decoder.
-spec is_payload(term()) -> boolean().
is_payload(<<?PREFIX, _/binary>>) -> true;
is_payload(_) -> false.

%% The producer supplies trusted scope, actor, already sealed material and
%% immutable side effects from admission. The WAL timestamp becomes accepted_at
%% during decode. No plaintext, key reference or executable term is serialized.
-spec encode(pos_integer(), pos_integer(), map(), map()) ->
    {ok, binary()} | {error, invalid_cs_accepted_payload}.
encode(
    Org,
    Workspace,
    #{
        id := Message,
        conversation_id := Conversation,
        sender_type := business_identity,
        sender_contact_id := undefined,
        sender_business_identity_id := Identity,
        actor_user_id := Actor,
        client_msg_id := Client,
        body_cipher := Cipher,
        key_version := KeyVersion,
        aad_hash := Aad,
        content_hash := Hash,
        policy_id := Policy,
        policy_version := PolicyVersion,
        retention_days := Days
    },
    #{
        session_id := Session,
        event_id := Event,
        audit_id := Audit,
        asset_ids := Assets,
        response_effect := Effect
    }
) when
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    ?ID(Session),
    ?ID(Message),
    ?ID(Actor),
    ?ID(Identity),
    ?ID(Event),
    ?ID(Audit),
    ?ID(Policy),
    ?POS32(PolicyVersion),
    ?POS32(Days),
    ?POS32(KeyVersion),
    is_binary(Client),
    byte_size(Client) > 0,
    byte_size(Client) =< ?MAX_CLIENT_ID,
    is_binary(Cipher),
    byte_size(Cipher) > 0,
    byte_size(Cipher) =< ?MAX_CIPHER,
    is_binary(Aad),
    byte_size(Aad) =:= 64,
    is_binary(Hash),
    byte_size(Hash) =:= 64,
    is_list(Assets),
    length(Assets) =< ?MAX_ASSETS
->
    case {encode_effect(Effect), valid_assets(Assets)} of
        {{ok, Tag, Visitor, VisitorAt}, true} ->
            AssetBytes = <<<<Id:64>> || Id <- Assets>>,
            {ok,
                <<?PREFIX, 1, Org:64, Workspace:64, Conversation:64, Session:64, Message:64,
                    Actor:64, Identity:64, Event:64, Audit:64, Policy:64, PolicyVersion:32, Days:32,
                    KeyVersion:32, Aad:64/binary, Hash:64/binary, Tag:8, Visitor:64, VisitorAt:64,
                    (byte_size(Client)):16, (byte_size(Cipher)):32, (length(Assets)):8,
                    Client/binary, Cipher/binary, AssetBytes/binary>>};
        _ ->
            {error, invalid_cs_accepted_payload}
    end;
encode(
    Org,
    Workspace,
    #{
        id := Message,
        conversation_id := Conversation,
        sender_type := contact,
        sender_contact_id := Contact,
        sender_business_identity_id := undefined,
        actor_user_id := undefined,
        client_msg_id := Client,
        body_cipher := Cipher,
        key_version := KeyVersion,
        aad_hash := Aad,
        content_hash := Hash,
        policy_id := Policy,
        policy_version := PolicyVersion,
        retention_days := Days
    },
    #{
        session_id := Session,
        event_id := Event,
        audit_id := Audit,
        asset_ids := [],
        response_effect := Effect
    }
) when
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    ?ID(Session),
    ?ID(Message),
    ?ID(Contact),
    ?ID(Event),
    ?ID(Audit),
    ?ID(Policy),
    ?POS32(PolicyVersion),
    ?POS32(Days),
    ?POS32(KeyVersion),
    is_binary(Client),
    byte_size(Client) > 0,
    byte_size(Client) =< ?MAX_CLIENT_ID,
    is_binary(Cipher),
    byte_size(Cipher) > 0,
    byte_size(Cipher) =< ?MAX_CIPHER,
    is_binary(Aad),
    byte_size(Aad) =:= 64,
    is_binary(Hash),
    byte_size(Hash) =:= 64,
    (Effect =:= none orelse Effect =:= first_visitor)
->
    Tag =
        case Effect of
            none -> 0;
            first_visitor -> 1
        end,
    {ok,
        <<?PREFIX, 3, Org:64, Workspace:64, Conversation:64, Session:64, Message:64, Contact:64,
            Event:64, Audit:64, Policy:64, PolicyVersion:32, Days:32, KeyVersion:32, Aad:64/binary,
            Hash:64/binary, Tag:8, (byte_size(Client)):16, (byte_size(Cipher)):32, Client/binary,
            Cipher/binary>>};
encode(_, _, _, _) ->
    {error, invalid_cs_accepted_payload}.

-spec decode(binary(), pos_integer()) -> {ok, map()} | {error, invalid_cs_accepted_payload}.
decode(
    <<?PREFIX, 1, Org:64, Workspace:64, Conversation:64, Session:64, Message:64, Actor:64,
        Identity:64, Event:64, Audit:64, Policy:64, PolicyVersion:32, Days:32, KeyVersion:32,
        Aad:64/binary, Hash:64/binary, Tag:8, Visitor:64, VisitorAt:64, ClientSize:16,
        CipherSize:32, AssetCount:8, Rest/binary>>,
    AcceptedAt
) when
    ?ID(AcceptedAt),
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    ?ID(Session),
    ?ID(Message),
    ?ID(Actor),
    ?ID(Identity),
    ?ID(Event),
    ?ID(Audit),
    ?ID(Policy),
    ?POS32(PolicyVersion),
    ?POS32(Days),
    ?POS32(KeyVersion),
    ClientSize > 0,
    ClientSize =< ?MAX_CLIENT_ID,
    CipherSize > 0,
    CipherSize =< ?MAX_CIPHER,
    AssetCount =< ?MAX_ASSETS,
    byte_size(Rest) =:= ClientSize + CipherSize + AssetCount * 8
->
    <<Client:ClientSize/binary, Cipher:CipherSize/binary, AssetBytes/binary>> = Rest,
    Assets = [Id || <<Id:64>> <= AssetBytes],
    case {decode_effect(Tag, Visitor, VisitorAt, AcceptedAt), valid_assets(Assets)} of
        {{ok, Effect}, true} ->
            Canonical = #{
                id => Message,
                conversation_id => Conversation,
                sender_type => business_identity,
                sender_contact_id => undefined,
                sender_business_identity_id => Identity,
                actor_user_id => Actor,
                client_msg_id => Client,
                body_cipher => Cipher,
                key_version => KeyVersion,
                aad_hash => Aad,
                content_hash => Hash,
                policy_id => Policy,
                policy_version => PolicyVersion,
                retention_days => Days,
                retain_until => AcceptedAt + Days * 86400
            },
            Cs = #{
                event_id => Event,
                session_id => Session,
                conversation_id => Conversation,
                message_id => Message,
                accepted_at => AcceptedAt,
                actor_kind => seat,
                business_identity_id => Identity,
                actor_user_id => Actor,
                response_effect => Effect
            },
            {ok, #{
                scope => {Org, Workspace, Conversation},
                material => #{message => Canonical, accepted_at => AcceptedAt},
                cs => Cs,
                effects => #{audit_id => Audit, asset_ids => Assets, actor_role => <<"seat">>}
            }};
        _ ->
            {error, invalid_cs_accepted_payload}
    end;
decode(
    <<?PREFIX, 3, Org:64, Workspace:64, Conversation:64, Session:64, Message:64, Contact:64,
        Event:64, Audit:64, Policy:64, PolicyVersion:32, Days:32, KeyVersion:32, Aad:64/binary,
        Hash:64/binary, Tag:8, ClientSize:16, CipherSize:32, Rest/binary>>,
    AcceptedAt
) when
    ?ID(AcceptedAt),
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    ?ID(Session),
    ?ID(Message),
    ?ID(Contact),
    ?ID(Event),
    ?ID(Audit),
    ?ID(Policy),
    ?POS32(PolicyVersion),
    ?POS32(Days),
    ?POS32(KeyVersion),
    (Tag =:= 0 orelse Tag =:= 1),
    ClientSize > 0,
    ClientSize =< ?MAX_CLIENT_ID,
    CipherSize > 0,
    CipherSize =< ?MAX_CIPHER,
    byte_size(Rest) =:= ClientSize + CipherSize
->
    <<Client:ClientSize/binary, Cipher:CipherSize/binary>> = Rest,
    Effect =
        case Tag of
            0 -> none;
            1 -> first_visitor
        end,
    Canonical = #{
        id => Message,
        conversation_id => Conversation,
        sender_type => contact,
        sender_contact_id => Contact,
        sender_business_identity_id => undefined,
        actor_user_id => undefined,
        client_msg_id => Client,
        body_cipher => Cipher,
        key_version => KeyVersion,
        aad_hash => Aad,
        content_hash => Hash,
        policy_id => Policy,
        policy_version => PolicyVersion,
        retention_days => Days,
        retain_until => AcceptedAt + Days * 86400
    },
    Cs = #{
        event_id => Event,
        session_id => Session,
        conversation_id => Conversation,
        message_id => Message,
        accepted_at => AcceptedAt,
        actor_kind => visitor,
        business_identity_id => undefined,
        actor_user_id => undefined,
        response_effect => Effect
    },
    {ok, #{
        scope => {Org, Workspace, Conversation},
        material => #{message => Canonical, accepted_at => AcceptedAt},
        cs => Cs,
        effects => #{audit_id => Audit, asset_ids => [], actor_role => <<"visitor">>}
    }};
decode(_, _) ->
    {error, invalid_cs_accepted_payload}.

%% Bound the original client key in the guarded event ID without disclosing it.
-spec request_key(binary()) -> binary().
request_key(Client) when
    is_binary(Client), byte_size(Client) > 0, byte_size(Client) =< ?MAX_CLIENT_ID
->
    <<"cs-msg:", (crypto:hash(sha256, Client))/binary>>.

valid_assets(Assets) ->
    lists:all(fun(Id) -> ?ID(Id) end, Assets) andalso
        length(lists:usort(Assets)) =:= length(Assets).

encode_effect(none) -> {ok, 0, 0, 0};
encode_effect({first_human, Visitor, At}) when ?ID(Visitor), ?ID(At) -> {ok, 1, Visitor, At};
encode_effect(_) -> error.

decode_effect(0, 0, 0, _) ->
    {ok, none};
decode_effect(1, Visitor, At, AcceptedAt) when ?ID(Visitor), ?ID(At), At =< AcceptedAt ->
    {ok, {first_human, Visitor, At}};
decode_effect(_, _, _, _) ->
    error.
