-module(msg_journal_s2c_delete).
-moduledoc """
Admit a terminal S2C delete through the ordered Journal while PostgreSQL is down.

PostgreSQL used to be the only authority here: the handler deleted the row and
then staged one `s2c` notice per recipient. Both steps are gone once the
database stops. The Journal already decides who may delete what, which
generation the actor belongs to and which recipients share that generation, so
the handler submits one guarded intent and fans the committed event out from the
ordered log instead.

A device only learns about the delete after the event commits, and every frame
carries its own `journal_event_id` so a reconnect can reconcile it. Deliberate
refusals (no witnessed source, ambiguous source, wrong owner) are terminal: the
caller must not retry them.
""".

-export([handle/4, decode_event/2, envelope/2, frame/3, authorize_delivery/4, rejection_action/1]).

-define(EVENT_TYPE, <<"message.s2c.delete.v1">>).
-define(MAX_TARGET, 40).

%% ===================================================================
%% WS entry
%% ===================================================================

-spec handle(binary(), binary(), integer() | binary(), map()) -> ok | {reply, map()}.
handle(Action, MsgId, CurrentUid, Data) when is_map(Data) ->
    case lists:member(Action, actions()) of
        false ->
            {reply, reject(MsgId, Action, unsupported_action, invalid)};
        true ->
            Auth = maps:get(journal_auth_context, Data, #{}),
            case session_gate(Auth, CurrentUid) of
                {ok, Uid} -> admit(Action, MsgId, Uid, Auth, Data);
                {error, Reason} -> {reply, reject(MsgId, Action, Reason, transient)}
            end
    end;
handle(Action, MsgId, _CurrentUid, _Data) ->
    {reply, reject(MsgId, Action, invalid_frame, invalid)}.

actions() ->
    [<<"C2C_DEL_EVERYONE">>, <<"C2G_DEL_FOR_ME">>, <<"C2G_DEL_EVERYONE">>].

%% The connection authenticated the uid; the stamped context must agree and
%% carry the device that owns the lease. Anything else fails closed.
session_gate(#{current_uid := AuthUid, auth_did := Did}, CurrentUid) when
    is_integer(AuthUid),
    AuthUid > 0,
    AuthUid =:= CurrentUid,
    is_binary(Did),
    byte_size(Did) > 0
->
    {ok, AuthUid};
session_gate(#{current_uid := AuthUid, auth_did := Did}, _CurrentUid) when
    is_integer(AuthUid), is_binary(Did), byte_size(Did) > 0
->
    {error, auth_context_mismatch};
session_gate(#{}, _CurrentUid) ->
    {error, missing_auth_context};
session_gate(_, _CurrentUid) ->
    {error, auth_context_mismatch}.

admit(Action, MsgId, Uid, Auth, Data) ->
    case parse(Action, Data) of
        {ok, Scope, Target} ->
            case prepare(Action, Uid, Scope, Auth) of
                {ok, Epoch, Proof} ->
                    append(Action, MsgId, Uid, Scope, Target, Epoch, Proof);
                {error, Reason} ->
                    {reply, reject(MsgId, Action, Reason, transient)}
            end;
        {error, Reason} ->
            {reply, reject(MsgId, Action, Reason, invalid)}
    end.

parse(_Action, Data) ->
    Scope = ec_cnv:to_integer(maps:get(<<"to">>, Data, 0)),
    Payload = maps:get(<<"payload">>, Data, #{}),
    Target = maps:get(<<"old_msg_id">>, Payload, <<>>),
    Valid =
        is_map(Payload) andalso is_integer(Scope) andalso Scope > 0 andalso
            is_binary(Target) andalso byte_size(Target) > 0 andalso
            byte_size(Target) =< ?MAX_TARGET andalso e2ee_absent(Data),
    case {Valid, Scope =< 16#7fffffffffffffff} of
        {false, _} -> {error, invalid_frame};
        {true, false} -> {error, invalid_scope};
        {true, true} -> {ok, Scope, Target}
    end.

%% An end-to-end encrypted message has no server-side identity the Journal can
%% vouch for, so a delete intent against one is refused before it is ordered.
e2ee_absent(Data) ->
    maps:get(<<"e2ee">>, Data, null) =:= null.

%% The epoch never comes from the frame. A C2C intent is anchored to the
%% conversation's own cutover; a C2G intent to the group's. The machine then
%% re-checks membership in that exact generation.
prepare(<<"C2C_DEL_EVERYONE">>, Uid, Peer, Auth) when Peer =/= Uid ->
    Timeout = journal_timeout(),
    Partition = c2c_partition(Uid, Peer),
    case {partition_epoch(Partition, Timeout), c2c_proof(Auth, Peer, Timeout)} of
        {{ok, Epoch}, {ok, Proof}} -> {ok, Epoch, Proof};
        {{error, Reason}, _} -> {error, Reason};
        {_, {error, Reason}} -> {error, Reason}
    end;
prepare(<<"C2C_DEL_EVERYONE">>, _Uid, _Peer, _Auth) ->
    {error, invalid_scope};
prepare(_Action, _Uid, Group, Auth) ->
    Timeout = journal_timeout(),
    Partition = <<"c2g:", (integer_to_binary(Group))/binary>>,
    case {partition_epoch(Partition, Timeout), session_proof(Auth)} of
        {{ok, Epoch}, {ok, Proof}} -> {ok, Epoch, Proof};
        {{error, Reason}, _} -> {error, Reason};
        {_, {error, Reason}} -> {error, Reason}
    end.

c2c_partition(A, B) ->
    iolist_to_binary([
        <<"c2c:">>,
        integer_to_binary(min(A, B)),
        $:,
        integer_to_binary(max(A, B))
    ]).

partition_epoch(Partition, Timeout) ->
    case msg_journal_route:partition_cutover(Partition, Timeout) of
        {ok, {ok, #{cutover_epoch := Epoch}}, _} when is_integer(Epoch), Epoch > 0 ->
            {ok, Epoch};
        _ ->
            {error, conversation_unavailable}
    end.

%% The C2C intent is authorised for one peer, so it needs the per-peer lease
%% rather than the plain session proof.
c2c_proof(Auth, Peer, Timeout) ->
    case msg_journal_c2c_lease_cache:get(Auth, Peer, Timeout) of
        {ok, _Lease, Proof} -> {ok, Proof};
        {error, Reason} -> {error, Reason}
    end.

%% A group delete is a send: like the per-peer C2C lease above, the session
%% lease is renewed from PG-backed facts when it has outlived its grant.
session_proof(Auth) ->
    msg_journal_ws_session:send_proof(Auth).

append(Action, MsgId, _Uid, Scope, Target, Epoch, Proof) ->
    Timeout = journal_timeout(),
    case
        msg_journal_route:request(append_s2c_delete, [Action, Scope, Target, Epoch, Proof, Timeout])
    of
        {ok, {ok, Outcome, EventId, Partition, Seq}, _Leader} when
            Outcome =:= committed; Outcome =:= duplicate
        ->
            notify(Action, EventId, Timeout),
            {reply, accepted(MsgId, Action, Scope, Target, EventId, Partition, Seq)};
        {ok, {error, Reason}, _Leader} ->
            {reply, reject(MsgId, Action, Reason, class(Reason))};
        _ ->
            {reply, reject(MsgId, Action, service_unavailable, transient)}
    end.

%% The requesting socket receives the synchronous receipt. For a personal
%% delete, send the committed event only to the actor's other sockets.
notify(Action, EventId, Timeout) ->
    Requester = self(),
    _ = elib_async:async(fun() -> fan_out(Action, EventId, Timeout, Requester) end),
    ok.

fan_out(Action, EventId, Timeout, Requester) ->
    case msg_journal_route:get_event(EventId, Timeout) of
        {ok, {ok, #{partition_seq := Seq} = Event}, _} ->
            case decode_event(Seq, Event) of
                {ok, #{action := Action, actor := Actor, recipients := Recipients} = Body} ->
                    Delivery = Body#{event_id => EventId},
                    case Action of
                        <<"C2G_DEL_FOR_ME">> ->
                            case Recipients of
                                [Actor] -> notify_user(Actor, Delivery, [Requester]);
                                _ -> ok
                            end;
                        _ ->
                            lists:foreach(
                                fun(Uid) -> notify_user(Uid, Delivery, []) end, Recipients
                            )
                    end;
                _ ->
                    ok
            end;
        _ ->
            ok
    end.

notify_user(Uid, Body, Excluded) ->
    lists:foreach(
        fun({Pid, _}) -> Pid ! {journal_s2c_delete, Uid, Body} end,
        [{Pid, Meta} || {Pid, Meta} <- imboy_syn:list_by_uid(Uid), not lists:member(Pid, Excluded)]
    ).

journal_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Ms when is_integer(Ms), Ms > 0 -> Ms;
        _ -> 5000
    end.

%% ===================================================================
%% Committed event
%% ===================================================================

%% The Journal stores this body as an Erlang term: the recipient list, source
%% position and tenant are decided inside the machine and never travel through
%% the client frame.
-spec decode_event(pos_integer(), map()) -> {ok, map()} | {error, invalid_event}.
decode_event(Seq, #{event_type := ?EVENT_TYPE, payload := Payload}) when is_integer(Seq) ->
    try
        Body = binary_to_term(Payload, [safe]),
        case Body of
            #{
                action := Action,
                actor := Actor,
                scope := Scope,
                target := Target,
                recipients := Recipients,
                source_partition := SourcePartition,
                source_seq := SourceSeq,
                source_epoch := Epoch,
                source_index := Index,
                tenant := Tenant
            } when
                is_binary(Action),
                is_integer(Actor),
                is_integer(Scope),
                is_binary(Target),
                is_list(Recipients),
                is_binary(SourcePartition),
                is_integer(SourceSeq),
                is_integer(Epoch),
                Epoch > 0,
                is_integer(Index),
                Index > 0,
                is_binary(Tenant)
            ->
                {ok, #{
                    action => Action,
                    actor => Actor,
                    scope => Scope,
                    target => Target,
                    recipients => Recipients,
                    source_partition => SourcePartition,
                    source_seq => SourceSeq,
                    source_epoch => Epoch,
                    source_index => Index,
                    tenant => Tenant,
                    partition_seq => Seq
                }};
            _ ->
                {error, invalid_event}
        end
    catch
        _:_ -> {error, invalid_event}
    end;
decode_event(_, _) ->
    {error, invalid_event}.

%% The wire shape stays the legacy one: `type=s2c`, the delete action at the top
%% level and `old_msg_id` in the payload. `to` is the receiving device's own uid,
%% exactly like the staged notice it replaces.
-spec envelope(integer(), map()) -> map().
envelope(Uid, #{action := Action, actor := Actor, scope := Scope, target := Target} = Body) ->
    Payload =
        case Action of
            <<"C2C_DEL_EVERYONE">> ->
                Peer =
                    case Uid =:= Actor of
                        true -> Scope;
                        false -> Actor
                    end,
                #{<<"old_msg_id">> => Target, <<"peer_id">> => integer_to_binary(Peer)};
            _ ->
                #{<<"old_msg_id">> => Target, <<"gid">> => integer_to_binary(Scope)}
        end,
    Base = message_ds:assemble_msg(
        <<"S2C">>,
        Actor,
        Uid,
        Payload,
        maps:get(event_id, Body, <<>>),
        <<>>,
        Action,
        null
    ),
    Base#{
        <<"journal_event_id">> => maps:get(event_id, Body, <<>>),
        <<"s2c_seq">> => maps:get(partition_seq, Body, 0)
    }.

%% Ra rechecks the receiving session and, for group deletes, the source
%% membership generation before a committed notice reaches the socket.
-spec frame(integer(), map(), map()) -> {ok, binary()} | {error, unavailable}.
frame(Uid, Body, #{current_uid := Uid} = State) ->
    try
        {ok, Proof} = msg_journal_ws_session:proof(State),
        ok = authorize_delivery(Uid, Body, Proof, journal_timeout()),
        {ok, CurrentProof} = msg_journal_ws_session:proof(State),
        true = msg_journal_ws_session:same_authority(Proof, CurrentProof),
        {ok, imboy_message_helper:encode_json(envelope(Uid, Body))}
    catch
        _:_ -> {error, unavailable}
    end;
frame(_, _, _) ->
    {error, unavailable}.

-spec authorize_delivery(pos_integer(), map(), map(), timeout()) -> ok | {error, unavailable}.
authorize_delivery(
    Uid,
    #{tenant := Tenant, recipients := Recipients} = Body,
    #{actor := Uid, tenant := Tenant} = Proof,
    Timeout
) ->
    case lists:member(Uid, Recipients) andalso delivery_authority(Body, Proof, Timeout) of
        {ok, ok, _Leader} -> ok;
        _ -> {error, unavailable}
    end;
authorize_delivery(_, _, _, _) ->
    {error, unavailable}.

delivery_authority(#{action := <<"C2C_DEL_EVERYONE">>}, Proof, Timeout) ->
    msg_journal_route:check_session_lease(Proof, Timeout);
delivery_authority(#{scope := Group, source_epoch := Epoch, source_index := Index}, Proof, Timeout) ->
    msg_journal_route:request(check_s2c_group_recipient, [Group, Epoch, Index, Proof, Timeout]).

%% ===================================================================
%% Replies
%% ===================================================================

%% The receipt keeps the client's own action at the top level, exactly like the
%% staged notice it replaces; `status` carries the outcome.
accepted(MsgId, Action, Scope, Target, EventId, Partition, Seq) ->
    Base = message_ds:assemble_s2c(MsgId, Action, Scope),
    Base#{
        <<"partition_key">> => Partition,
        <<"target_msg_id">> => Target,
        <<"status">> => <<"accepted">>,
        <<"journal_event_id">> => EventId,
        <<"s2c_seq">> => Seq
    }.

reject(MsgId, Action, Reason, Class) ->
    Base = message_ds:assemble_s2c(MsgId, Action, <<>>),
    Base#{
        <<"status">> => <<"rejected">>,
        <<"reason">> => rejection_action(Reason),
        <<"retryable">> => Class =:= transient
    }.

%% Deliberate refusals keep their own name so the client can say "this message
%% cannot be deleted" instead of retrying forever.
-spec rejection_action(term()) -> binary().
rejection_action(delete_source_witness_unavailable) -> <<"not_deletable">>;
rejection_action(ambiguous_delete_target) -> <<"not_deletable">>;
rejection_action(delete_legacy_partition_pending) -> <<"not_deletable">>;
rejection_action(delete_unauthorized) -> <<"permission_denied">>;
rejection_action(group_delivery_denied) -> <<"permission_denied">>;
rejection_action(partition_owner_mismatch) -> <<"permission_denied">>;
rejection_action(delete_scope_mismatch) -> <<"invalid_scope">>;
rejection_action(delete_identity_conflict) -> <<"conflict">>;
rejection_action(delete_audience_changed) -> <<"audience_changed">>;
rejection_action(invalid_frame) -> <<"invalid_frame">>;
rejection_action(invalid_scope) -> <<"invalid_scope">>;
rejection_action(unsupported_action) -> <<"unsupported_action">>;
rejection_action(auth_context_mismatch) -> <<"auth_context_mismatch">>;
rejection_action(missing_auth_context) -> <<"missing_auth_context">>;
rejection_action(Reason) -> atom_or_default(Reason).

atom_or_default(Reason) when is_atom(Reason) -> atom_to_binary(Reason, utf8);
atom_or_default(_) -> <<"service_unavailable">>.

%% Only an unavailable dependency is worth retrying. Everything the machine
%% decided is final.
class(delete_audience_changed) -> transient;
class(delete_legacy_partition_pending) -> transient;
class(service_unavailable) -> transient;
class(_) -> invalid.
