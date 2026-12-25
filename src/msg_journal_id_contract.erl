-module(msg_journal_id_contract).

-moduledoc """
journal_c2c_text manifest contract supply (M08 / GAP-2) and the lenient
client msg_id shape contract (M08 / GAP-6).

Contract map (consumed verbatim by the Flutter `JournalMessageContract`):

    #{
        <<"journal_c2c_text">>   => 1,                 %% version, exactly 1
        <<"instance_id">>        => binary(),          %% 1..128 bytes
        <<"message_id_prefix">>  => binary()           %% ^j[0-9a-f]{8}_$ (10 bytes)
    }

The manifest endpoint merges this map under `<<"message_contracts">>` while
`supply/0` succeeds; on any identity failure the key is withheld entirely so
clients fall back to the bare 20-char xid (never a 500, never a malformed
contract).

== instance_id derivation (deterministic, restart-stable) ==

`instance_id/0` renders the Journal's Ra server identity as
`"<cluster_name>@<node_name>"`:

* In local (embedded) mode it uses `imboy_journal:server_id/0`
  = `{ClusterName, node()}`, where `node()` is the local Journal node.
* In remote (dedicated) Journal mode the Backend node never hosts the Ra
  server, so `imboy_journal:server_id/0` locally is always `not_started`.
  Instead it reads `msg_journal_route_ops:health()` (the narrow transport's
  `ra:members` result) and renders the lexicographically smallest member
  server identity `{ClusterName, JournalNode}`. This identity belongs to the
  dedicated Journal (not the rotating Backend node name), is deterministic
  across members/leader elections and stays unchanged across Backend
  releases and rollbacks.

`{ok, ServerId}` / a non-empty `ra:members` list is only returned when a Ra
leader is reachable, so a half-started or revoked Journal degrades to no
contract instead of advertising an identity that cannot accept appends yet.

== message_id_prefix derivation ==

`message_id_prefix/1` = `"j" ++ first 8 hex chars of SHA-256(instance_id) ++ "_"`
(exactly 10 bytes, lowercase, matching `^j[0-9a-f]{8}_$`). The derivation is
pure and deterministic: same instance id, same prefix; rotating the instance
rotates the prefix.

== instance rotation rules (GAP-6) ==

Rotation triggers: BEAM node rename, `cluster_name` change, or journal
re-provisioning on a differently named node. Consequences:

1. The manifest prefix changes; NEW client messages bind the new prefix
   (30-char msg_id). In-flight retries keep their original full msg_id
   (client contract: `journal_message_contract.dart` — retry preserves the
   original identity across manifest changes).
2. The backend NEVER hard-rejects a foreign-instance prefix. Retries issued
   under an older instance legitimately carry the old prefix, so
   `valid_namespaced_id/1` accepts any well-formed 8-hex tag, not just this
   deployment's current prefix.
3. Idempotency is unaffected by rotation: `msg_journal_writer:c2c_idempotency_key/3`
   and `msg_journal_c2c_event:event_id/1` derive from the client msg_id string
   itself; the same retry id maps to the same key before and after rotation.
4. Legacy 20-char xid remain valid forever (pre-contract clients and the
   client-side fallback when the contract is withheld).
5. Length budget: both accepted client forms fit every persistence lane
   (msg_c2c/msg_c2g/msg_s2c/msg_delivery are varchar(40); 30 <= 40). The WS
   C2C admission gate mirrors the C2G gate and rejects only ids longer than
   40 bytes, which no accepted form can reach.
""".

-export([
    supply/0,
    instance_id/0,
    contract_for_instance/1,
    message_id_prefix/1,
    msg_id_form/1,
    valid_legacy_xid/1,
    valid_namespaced_id/1
]).

-define(CONTRACT_VERSION, 1).
-define(INSTANCE_ID_MAX_BYTES, 128).

%% ===================================================================
%% API
%% ===================================================================

-spec supply() -> {ok, Contract :: map()} | {error, Reason :: term()}.
supply() ->
    case instance_id() of
        {ok, InstanceId} ->
            {ok, contract_for_instance(InstanceId)};
        {error, _Reason} = Error ->
            Error
    end.

%% @doc Render the journal Ra server identity as a 1..128 byte binary.
%% Degrades with `{error, _}` when the journal is not started or its Ra
%% member is not admission-ready; never throws.
%% @end
-spec instance_id() -> {ok, binary()} | {error, Reason :: term()}.
instance_id() ->
    case msg_journal_route_dispatch:mode() of
        remote -> remote_instance_id();
        _ -> local_instance_id()
    end.

local_instance_id() ->
    try imboy_journal:server_id() of
        {ok, {ClusterName, Node}} when is_atom(ClusterName), is_atom(Node) ->
            validate_instance_id(render_server_id(ClusterName, Node));
        {error, _Reason} = Error ->
            Error
    catch
        _Class:_Reason ->
            {error, instance_unavailable}
    end.

remote_instance_id() ->
    try msg_journal_route_ops:health() of
        {ok, Members, Leader} when is_list(Members), Members =/= [], Leader =/= undefined ->
            remote_instance_from_members(Members);
        {error, _Reason} = Error ->
            Error;
        _ ->
            {error, journal_not_ready}
    catch
        _Class:_Reason ->
            {error, instance_unavailable}
    end.

remote_instance_from_members(Members) ->
    try
        Rendered = lists:sort([
            render_server_id(ClusterName, Node)
         || {ClusterName, Node} <- Members, is_atom(ClusterName), is_atom(Node)
        ]),
        case length(Rendered) =:= length(Members) andalso Rendered =/= [] of
            true -> validate_instance_id(lists:nth(1, Rendered));
            false -> {error, invalid_member}
        end
    catch
        _Class:_Reason ->
            {error, invalid_member}
    end.

render_server_id(ClusterName, Node) ->
    iolist_to_binary([
        atom_to_binary(ClusterName, utf8),
        <<"@">>,
        atom_to_binary(Node, utf8)
    ]).

validate_instance_id(InstanceId) ->
    case byte_size(InstanceId) > 0 andalso byte_size(InstanceId) =< ?INSTANCE_ID_MAX_BYTES of
        true -> {ok, InstanceId};
        false -> {error, instance_id_out_of_budget}
    end.

%% @doc Build the journal_c2c_text contract map for a stable instance id.
%% @end
-spec contract_for_instance(InstanceId :: binary()) -> map().
contract_for_instance(InstanceId) when
    is_binary(InstanceId),
    byte_size(InstanceId) > 0,
    byte_size(InstanceId) =< ?INSTANCE_ID_MAX_BYTES
->
    #{
        <<"journal_c2c_text">> => ?CONTRACT_VERSION,
        <<"instance_id">> => InstanceId,
        <<"message_id_prefix">> => message_id_prefix(InstanceId)
    }.

%% @doc Deterministic 10-byte prefix: "j" ++ 8 lowercase hex of the first
%% 32 bits of SHA-256(instance_id) ++ "_". Same instance, same prefix.
%% @end
-spec message_id_prefix(InstanceId :: binary()) -> binary().
message_id_prefix(InstanceId) when is_binary(InstanceId), byte_size(InstanceId) > 0 ->
    <<Top:32/big-unsigned-integer, _Rest/binary>> = crypto:hash(sha256, InstanceId),
    iolist_to_binary([$j, io_lib:format("~8.16.0b", [Top]), $_]).

%% @doc Classify a client msg_id into the shapes this deployment accepts.
%% `other` covers UUIDv7 ids produced by server-side senders (bot/forward/
%% ai_agent_reply) and any legacy numeric id; those keep flowing unchanged.
%% @end
-spec msg_id_form(binary()) -> legacy_xid | namespaced | other.
msg_id_form(Id) when is_binary(Id) ->
    case valid_legacy_xid(Id) of
        true ->
            legacy_xid;
        false ->
            case valid_namespaced_id(Id) of
                true -> namespaced;
                false -> other
            end
    end;
msg_id_form(_Id) ->
    other.

%% @doc Legacy bare 20-char xid (pre-contract clients and the fallback shape
%% used when the contract is withheld from the manifest).
%% @end
-spec valid_legacy_xid(binary()) -> boolean().
valid_legacy_xid(Id) when is_binary(Id) ->
    byte_size(Id) =:= 20 andalso
        re:run(Id, <<"^[0-9a-v]{20}$">>, [{capture, none}]) =:= match;
valid_legacy_xid(_Id) ->
    false.

%% @doc journal namespaced form: 10-byte instance prefix + 20-char candidate
%% (30 bytes total). The 8-hex tag is NOT pinned to this deployment's current
%% instance — a well-formed foreign-instance prefix is accepted because
%% retries legitimately keep their original identity across rotation
%% (GAP-6: never hard-reject a foreign prefix).
%% @end
-spec valid_namespaced_id(binary()) -> boolean().
valid_namespaced_id(Id) when is_binary(Id) ->
    byte_size(Id) =:= 30 andalso
        re:run(Id, <<"^j[0-9a-f]{8}_[0-9a-zA-Z]{20}$">>, [{capture, none}]) =:= match;
valid_namespaced_id(_Id) ->
    false.
