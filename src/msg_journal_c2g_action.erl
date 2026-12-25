-module(msg_journal_c2g_action).
-moduledoc """
C2G read/edit/revoke action entry over the Journal WAL (PG30 closeout).

While PostgreSQL is stopped, the authenticated group member submits a read
cursor, an edit or a revoke through the ordered Journal instead of the legacy
PG read model:

  1. session gate — the stamped `journal_auth_context` must agree with the
     routed uid and carry a non-empty device id (never copied from client JSON);
  2. frame validation — the group coordinate comes from `to`, the target from
     `payload.original_msg_id` (read also accepts `payload.msg_ids`, whose last
     element is the cursor), and edit content is non-empty plaintext;
  3. generation binding — the epoch is read from the group's own cutover
     mapping, never from the frame, so an action can only land in the current
     generation of the group it names;
  4. durable append — `imboy_journal:append_group_action/5` decides authority,
     author identity, revoke precedence, generation floor and the action window
     inside the Ra state machine, then assigns the `c2gact:{group}` sequence;
  5. CONFIRM receipt — `{accepted}` echoes the deterministic event id; applying
     the action to the PG read model is an asynchronous fact.

Window policy is passed in and judged against the trusted acceptance time of
the target recorded by the WAL, never against a client-claimed timestamp:

  - read   0        — only membership and the target still being retained;
  - revoke 120000   — 120 s from acceptance;
  - edit   86400000 — 24 h from acceptance, independent of the 60-minute body
                      retention because the compact target facts survive
                      body reclamation.

A target that the WAL no longer holds, or that predates this lane, has no
trusted metadata and is rejected explicitly (`target_not_found`) instead of
being admitted on a client claim. Fail closed: any Journal unreachability or
timeout answers a TRANSIENT rejection so client retry queues back off, while
shape and authority violations answer INVALID because retrying cannot succeed.
""".

-export([read_action/3, revoke_action/3, edit_action/3]).
-export([decode_event/2, target_event_id/1, rejection_reason/1]).

-define(EVENT_TYPE, <<"message.c2g.action.v1">>).
-define(SCHEMA_VERSION, 1).
-define(READ_WINDOW_MS, 0).
-define(REVOKE_WINDOW_MS, 120000).
-define(EDIT_WINDOW_MS, 86400000).
-define(MAX_CONTENT, 65535).
-define(MAX_REQUEST_ID, 40).

%% ===================================================================
%% WS entries (registered in imboy_ws_action_registry)
%% ===================================================================

-spec read_action(binary(), integer(), map()) -> ok | {reply, map()}.
read_action(MsgId, CurrentUid, Data) ->
    route(read, MsgId, CurrentUid, Data).

-spec revoke_action(binary(), integer(), map()) -> ok | {reply, map()}.
revoke_action(MsgId, CurrentUid, Data) ->
    route(revoke, MsgId, CurrentUid, Data).

-spec edit_action(binary(), integer(), map()) -> ok | {reply, map()}.
edit_action(MsgId, CurrentUid, Data) ->
    route(edit, MsgId, CurrentUid, Data).

route(Kind, MsgId, CurrentUid, Data) when is_map(Data) ->
    Auth = maps:get(journal_auth_context, Data, #{}),
    case session_gate(Auth, CurrentUid) of
        {ok, Uid} ->
            case parse_frame(Kind, MsgId, Data) of
                {ok, Group, Target, Content} ->
                    accept(Kind, MsgId, Uid, Auth, Group, Target, Content);
                {error, Reason} ->
                    {reply, reject(MsgId, Kind, Reason, invalid)}
            end;
        {error, Reason} ->
            {reply, reject(MsgId, Kind, Reason, transient)}
    end;
route(Kind, MsgId, _CurrentUid, _Data) ->
    {reply, reject(MsgId, Kind, invalid_frame, invalid)}.

%% The connection already authenticated the uid; the stamped context must agree
%% and carry the device that owns the lease. Anything else fails closed.
session_gate(#{current_uid := AuthUid, auth_did := Did}, CurrentUid) when
    is_integer(AuthUid),
    AuthUid > 0,
    AuthUid =:= CurrentUid,
    is_binary(Did),
    byte_size(Did) > 0
->
    {ok, AuthUid};
%% A well-formed stamp that disagrees with the routed uid is a mismatch, not a
%% missing context: the caller authenticated as somebody else.
session_gate(#{current_uid := AuthUid, auth_did := Did}, _CurrentUid) when
    is_integer(AuthUid), is_binary(Did), byte_size(Did) > 0
->
    {error, auth_context_mismatch};
session_gate(#{}, _CurrentUid) ->
    {error, missing_auth_context};
session_gate(_, _CurrentUid) ->
    {error, auth_context_mismatch}.

parse_frame(Kind, MsgId, Data) ->
    Group = ec_cnv:to_integer(maps:get(<<"to">>, Data, 0)),
    Payload = maps:get(<<"payload">>, Data, #{}),
    case {Group > 0, is_map(Payload), maps:get(<<"e2ee">>, Data, null)} of
        {true, true, E2EE} when E2EE =:= null; E2EE =:= <<>> ->
            case {target_id(Kind, MsgId, Payload), content(Kind, Payload)} of
                {error, _} ->
                    {error, missing_target};
                {_, error} ->
                    {error, invalid_edit_content};
                {{ok, Target}, {ok, Content}} ->
                    {ok, Group, Target, Content}
            end;
        {false, _, _} ->
            {error, invalid_group};
        {_, false, _} ->
            {error, invalid_frame};
        {_, _, _} ->
            %% This action contract accepts only plaintext. Reject encrypted
            %% frames before admission so they cannot be staged as plaintext.
            {error, unsupported_encrypted_edit}
    end.

%% Read takes the cursor position: the last id of a batch, or the explicit
%% target. Revoke/edit address exactly one original message.
target_id(read, MsgId, Payload) ->
    case maps:get(<<"msg_ids">>, Payload, undefined) of
        [_ | _] = Ids ->
            last_target(Ids);
        _ ->
            single_target(MsgId, Payload)
    end;
target_id(_, MsgId, Payload) ->
    single_target(MsgId, Payload).

single_target(_MsgId, #{<<"original_msg_id">> := Target}) when
    is_binary(Target), byte_size(Target) > 0, byte_size(Target) =< 40
->
    {ok, Target};
single_target(_, _) ->
    error.

last_target(Ids) when length(Ids) =< 100 ->
    case
        lists:all(
            fun(Id) ->
                is_binary(Id) andalso byte_size(Id) > 0 andalso byte_size(Id) =< ?MAX_REQUEST_ID
            end,
            Ids
        )
    of
        true -> {ok, lists:last(Ids)};
        false -> error
    end;
last_target(_) ->
    error.

content(edit, #{<<"content">> := Text}) when
    is_binary(Text), byte_size(Text) > 0, byte_size(Text) =< ?MAX_CONTENT
->
    {ok, Text};
content(edit, _) ->
    error;
content(read, #{<<"msg_ids">> := [_ | _] = Ids}) ->
    {ok, Ids};
content(read, _) ->
    {ok, []};
content(_, _) ->
    {ok, <<>>}.

%% ===================================================================
%% Admission
%% ===================================================================

accept(Kind, MsgId, Uid, Auth, Group, TargetMsgId, Content) ->
    Timeout = journal_timeout(),
    case group_epoch(Group, Timeout) of
        {ok, Epoch} ->
            append(Kind, MsgId, Uid, Auth, Group, Epoch, TargetMsgId, Content, Timeout);
        {error, Reason} ->
            {reply, reject(MsgId, Kind, Reason, transient)}
    end.

group_epoch(Group, Timeout) ->
    Partition = <<"c2g:", (integer_to_binary(Group))/binary>>,
    case msg_journal_route_lease:partition_cutover(Partition, Timeout) of
        {ok, {ok, #{cutover_epoch := Epoch}}, _} when is_integer(Epoch), Epoch > 0 ->
            {ok, Epoch};
        _ ->
            {error, group_unavailable}
    end.

append(Kind, MsgId, Uid, Auth, Group, Epoch, TargetMsgId, Content, Timeout) ->
    case msg_journal_ws_session:group_text_proof(Auth) of
        {ok, #{actor := Uid} = Proof} ->
            case action_request(Kind, MsgId, TargetMsgId, Content, Group, Epoch, Proof, Timeout) of
                {ok, Request} ->
                    commit_action(Kind, MsgId, Group, Epoch, TargetMsgId, Request, Proof, Timeout);
                {error, Reason} ->
                    {reply, reject(MsgId, Kind, Reason, rejection_class(Reason))}
            end;
        {ok, _OtherActor} ->
            {reply, reject(MsgId, Kind, actor_mismatch, invalid)};
        {error, Reason} ->
            {reply, reject(MsgId, Kind, Reason, transient)}
    end.

action_request(read, Id, Target, Ids, Group, Epoch, #{tenant := Tenant, actor := Actor}, Timeout) ->
    case msg_journal_route_group_read:group_member_status(Group, Tenant, Epoch, Actor, Timeout) of
        {ok, {ok, active, Version}, _} ->
            Request = base_request(read, Id, Target, <<>>),
            %% Keep the cursor target last, even if the input repeats it.
            Targets = lists:usort(Ids) -- [Target],
            {ok, Request#{member_version => Version, read_msg_ids => Targets ++ [Target]}};
        {ok, {ok, revoked, _}, _} ->
            {error, group_action_denied};
        _ ->
            {error, group_unavailable}
    end;
action_request(read, _, _, _, _, _, _, _) ->
    {error, invalid_group_action};
action_request(Kind, Id, Target, Content, _, _, _, _) ->
    {ok, base_request(Kind, Id, Target, Content)}.

base_request(Kind, Id, Target, Content) ->
    #{
        id => Id,
        kind => Kind,
        target => target_event_id(Target),
        target_msg_id => Target,
        content => Content,
        window_ms => window_ms(Kind)
    }.

commit_action(Kind, MsgId, Group, Epoch, TargetMsgId, Request, Proof, Timeout) ->
    case msg_journal_route_group_write:append_group_action(Group, Epoch, Request, Proof, Timeout) of
        {ok, {ok, Outcome, EventId, Partition, Seq}, _Leader} when
            Outcome =:= committed; Outcome =:= duplicate
        ->
            notify(Proof, Group, Epoch, EventId, Timeout),
            {reply,
                accepted(
                    MsgId, Kind, Group, TargetMsgId, Partition, EventId, Seq
                )};
        {ok, {error, Reason}, _Leader} ->
            {reply, reject(MsgId, Kind, Reason, rejection_class(Reason))};
        _ ->
            ok = logger:warning(
                "[msg_journal_c2g_action] append failed kind=~p group=~p reason=unavailable",
                [Kind, Group]
            ),
            {reply, reject(MsgId, Kind, journal_unavailable, transient)}
    end.

window_ms(read) -> ?READ_WINDOW_MS;
window_ms(revoke) -> ?REVOKE_WINDOW_MS;
window_ms(edit) -> ?EDIT_WINDOW_MS.

%% The WAL message event id is the global C2G message namespace; the action
%% addresses that same id so the machine can prove the target is a committed
%% message of this group.
-spec target_event_id(binary()) -> binary().
target_event_id(MsgId) ->
    msg_journal_c2g_device_ack:message_event_id(MsgId).

%% Machine verdicts are split by whether a retry could ever succeed.
rejection_class(Reason) when
    Reason =:= group_action_window_expired;
    Reason =:= group_action_target_unavailable;
    Reason =:= group_action_denied;
    Reason =:= invalid_group_action
->
    invalid;
rejection_class(_) ->
    transient.

-spec rejection_reason(term()) -> binary().
rejection_reason(group_action_window_expired) -> <<"window_expired">>;
rejection_reason(group_action_target_unavailable) -> <<"target_not_found">>;
rejection_reason(group_action_denied) -> <<"actor_denied">>;
rejection_reason(group_member_muted) -> <<"actor_muted">>;
rejection_reason(group_member_version_mismatch) -> <<"member_generation_mismatch">>;
rejection_reason(group_owner_mismatch) -> <<"group_generation_mismatch">>;
rejection_reason(lease_expired) -> <<"lease_expired">>;
rejection_reason(lease_fence_mismatch) -> <<"lease_revoked">>;
rejection_reason(invalid_group_action) -> <<"invalid_action">>;
rejection_reason(Reason) when is_atom(Reason) -> atom_to_binary(Reason, utf8);
rejection_reason(_) -> <<"unavailable">>.

%% ===================================================================
%% Delivery fan-out
%% ===================================================================

%% Online members get the committed action immediately; an offline device picks
%% it up from the bounded action replay page. Failure to fan out never fails the
%% admission — the action is already durable.
notify(Proof, Group, Epoch, EventId, Timeout) ->
    _ = elib_async:async(fun() -> notify_members(Proof, Group, Epoch, EventId, Timeout) end),
    ok.

notify_members(Proof, Group, Epoch, EventId, Timeout) ->
    case msg_journal_route_ops:get_event(EventId, Timeout) of
        {ok, {ok, #{schema_version := 2, partition_seq := Seq} = Event}, _} ->
            notify_user(maps:get(actor, Proof), {journal_c2g_action, Group, Epoch, Seq, Event});
        {ok, {ok, #{partition_seq := Seq} = Event}, _} ->
            case
                msg_journal_route_group_read:group_action_recipients(Group, Epoch, Proof, Timeout)
            of
                {ok, {ok, Recipients}, _} ->
                    Delivery = {journal_c2g_action, Group, Epoch, Seq, Event},
                    lists:foreach(fun(Uid) -> notify_user(Uid, Delivery) end, Recipients);
                _ ->
                    ok
            end;
        _ ->
            ok
    end.

notify_user(Uid, Delivery) ->
    lists:foreach(fun({Pid, _}) -> Pid ! Delivery end, imboy_syn:list_by_uid(Uid)).

%% ===================================================================
%% Envelopes
%% ===================================================================

%% `action` is the receipt name the client dispatches on; the business verdict
%% kind rides in `action_kind`. Overwriting `action` with the kind (read/edit/
%% revoke) made every receipt land in the client's default branch, which is
%% indistinguishable from an unknown forward-compatible event.
accepted(MsgId, Kind, Group, TargetMsgId, Partition, EventId, Seq) ->
    Base = message_ds:assemble_s2c(MsgId, <<"journal_action_accepted">>, Group),
    Base#{
        <<"partition_key">> => Partition,
        <<"action_kind">> => atom_to_binary(Kind, utf8),
        <<"target_msg_id">> => TargetMsgId,
        <<"status">> => <<"accepted">>,
        <<"journal_event_id">> => EventId,
        <<"group_seq">> => Seq
    }.

reject(MsgId, Kind, Reason, Class) ->
    Base = message_ds:assemble_s2c(MsgId, <<"journal_action_rejected">>, <<>>),
    Code =
        case Class of
            transient -> <<"C2G_ACTION_REJECTED_TRANSIENT">>;
            invalid -> <<"C2G_ACTION_REJECTED_INVALID">>
        end,
    Base#{
        <<"action_kind">> => atom_to_binary(Kind, utf8),
        <<"status">> => <<"rejected">>,
        <<"reason">> => rejection_reason(Reason),
        <<"code">> => Code,
        %% A transient rejection is retryable by the existing client queue; an
        %% invalid one is not, so the two must never be conflated.
        <<"retryable">> => Class =:= transient
    }.

%% ===================================================================
%% Decoding (delivery + projection)
%% ===================================================================

%% Action events carry `{Group, Epoch, Actor, Request}` as the trusted payload.
-spec decode_event(pos_integer(), binary()) -> {ok, map()} | {error, invalid_c2g_action_event}.
decode_event(Seq, Payload) when is_integer(Seq), Seq > 0, is_binary(Payload) ->
    case byte_size(Payload) =< 66560 of
        true ->
            try binary_to_term(Payload, [safe, used]) of
                {{Group, Epoch, Actor, Request}, Used} when
                    Used =:= byte_size(Payload),
                    is_integer(Group),
                    Group > 0,
                    is_integer(Epoch),
                    Epoch > 0,
                    is_integer(Actor),
                    Actor > 0,
                    is_map(Request)
                ->
                    decode_request(Seq, Group, Epoch, Actor, Request);
                _ ->
                    {error, invalid_c2g_action_event}
            catch
                error:badarg -> {error, invalid_c2g_action_event}
            end;
        false ->
            {error, invalid_c2g_action_event}
    end;
decode_event(_, _) ->
    {error, invalid_c2g_action_event}.

decode_request(
    Seq,
    Group,
    Epoch,
    Actor,
    #{
        read_msg_ids := Ids,
        member_version := Version,
        id := Id,
        target := Target,
        target_msg_id := TargetMsgId
    } = Request
) ->
    case imboy_journal_group_auth:action_event(Group, Epoch, Request, #{actor => Actor}) of
        {ok, #{schema_version := 2}} ->
            Frame = frame(Seq, Group, Epoch, Actor, read, Id, Target, TargetMsgId, <<>>),
            {ok, Frame#{read_msg_ids => Ids, member_version => Version}};
        _ ->
            {error, invalid_c2g_action_event}
    end;
decode_request(Seq, Group, Epoch, Actor, #{
    kind := Kind,
    id := RequestId,
    target := Target,
    target_msg_id := TargetMsgId,
    content := Content,
    window_ms := Window
}) when
    is_binary(RequestId),
    byte_size(RequestId) > 0,
    byte_size(RequestId) =< ?MAX_REQUEST_ID,
    is_binary(Target),
    byte_size(Target) > 0,
    is_binary(TargetMsgId),
    byte_size(TargetMsgId) > 0,
    byte_size(TargetMsgId) =< ?MAX_REQUEST_ID,
    is_binary(Content),
    byte_size(Content) =< ?MAX_CONTENT,
    is_integer(Window),
    Window >= 0
->
    case Kind of
        read when Content =:= <<>>, Window =:= 0 ->
            {ok, frame(Seq, Group, Epoch, Actor, read, RequestId, Target, TargetMsgId, Content)};
        revoke when Content =:= <<>>, Window =:= ?REVOKE_WINDOW_MS ->
            {ok, frame(Seq, Group, Epoch, Actor, revoke, RequestId, Target, TargetMsgId, Content)};
        edit when byte_size(Content) > 0, Window =:= ?EDIT_WINDOW_MS ->
            {ok, frame(Seq, Group, Epoch, Actor, edit, RequestId, Target, TargetMsgId, Content)};
        _ ->
            {error, invalid_c2g_action_event}
    end;
decode_request(_, _, _, _, _) ->
    {error, invalid_c2g_action_event}.

frame(Seq, Group, Epoch, Actor, Kind, RequestId, Target, TargetMsgId, Content) ->
    #{
        group_id => Group,
        epoch => Epoch,
        actor => Actor,
        kind => Kind,
        request_id => RequestId,
        target_event_id => Target,
        target_msg_id => TargetMsgId,
        content => Content,
        partition_seq => Seq
    }.

journal_timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Ms when is_integer(Ms), Ms > 0 -> Ms;
        _ -> 5000
    end.
