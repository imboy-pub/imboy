-module(msg_journal_cs_conversation_revision).
-moduledoc "Fence customer-service conversation writes to the current human seat.".

-export([scope_key/1, lock_tx/2, prepare_tx/3, reconcile/2, verified_tx/5, precondition/3]).
-export_type([scope/0, snapshot/0]).

-define(MAX_ID, 16#7FFFFFFFFFFFFFFF).
-define(IS_ID(Id), (is_integer(Id) andalso Id > 0 andalso Id =< ?MAX_ID)).

-type scope() :: {pos_integer(), pos_integer(), pos_integer()}.
-type authority() :: closed | {active, pos_integer(), pos_integer()}.
-type snapshot() :: fun((pid(), scope()) -> {ok, authority()} | {error, term()}).
-type fence() :: {binary(), pos_integer(), binary()}.

-spec lock_tx(pid(), scope()) -> ok | {error, term()}.
lock_tx(Conn, Scope) ->
    journal_revision_repo:lock_tx(Conn, scope_key(Scope)).

-spec prepare_tx(pid(), scope(), snapshot()) -> pos_integer().
prepare_tx(Conn, Scope, Snapshot) ->
    journal_revision_guard:prepare_tx(Conn, scope_key(Scope), encode_snapshot(Scope, Snapshot)).

-spec reconcile(scope(), snapshot()) -> ok | {error, term()}.
reconcile(Scope, Snapshot) ->
    journal_revision_guard:reconcile(scope_key(Scope), encode_snapshot(Scope, Snapshot)).

%% Baseline and policy changes must use the same source transaction and key.
-spec verified_tx(pid(), scope(), pos_integer(), pos_integer(), snapshot()) ->
    {ok, fence()} | {error, term()}.
verified_tx(Conn, Scope, Actor, Identity, Snapshot) when ?IS_ID(Actor), ?IS_ID(Identity) ->
    Key = scope_key(Scope),
    case journal_revision_guard:verified_revision_tx(Conn, Key, encode_snapshot(Scope, Snapshot)) of
        {ok, Revision, Value} -> authorize(Key, Revision, Value, Actor, Identity);
        {error, _} = Error -> Error
    end;
verified_tx(_, _, _, _, _) ->
    {error, invalid_cs_seat_identity}.

%% The resulting fence must be supplied to the same Ra command as the write.
-spec precondition(scope(), pos_integer(), pos_integer()) -> {ok, fence()} | {error, term()}.
precondition(Scope, Actor, Identity) when ?IS_ID(Actor), ?IS_ID(Identity) ->
    Key = scope_key(Scope),
    case journal_revision_guard:read_states([Key]) of
        {ok, #{Key := {resolved, Revision, Value}}} ->
            authorize(Key, Revision, Value, Actor, Identity);
        {ok, #{Key := {pending, _}}} ->
            {error, revision_guard_pending};
        {ok, _} ->
            {error, cs_conversation_authority_unavailable};
        {error, _} = Error ->
            Error
    end;
precondition(_, _, _) ->
    {error, invalid_cs_seat_identity}.

-spec scope_key(scope()) -> binary().
scope_key({Org, Workspace, Conversation}) when
    ?IS_ID(Org), ?IS_ID(Workspace), ?IS_ID(Conversation)
->
    <<"cs-conversation:", (integer_to_binary(Org))/binary, $:,
        (integer_to_binary(Workspace))/binary, $:, (integer_to_binary(Conversation))/binary>>.

encode_snapshot(Scope, Snapshot) ->
    fun(Conn) -> encode(Snapshot(Conn, Scope)) end.

encode({ok, closed}) ->
    {ok, <<1, 0>>};
encode({ok, {active, Actor, Identity}}) when ?IS_ID(Actor), ?IS_ID(Identity) ->
    {ok, <<1, 1, Actor:64, Identity:64>>};
encode({error, _} = Error) ->
    Error;
encode(_) ->
    {error, invalid_cs_conversation_authority}.

authorize(Key, Revision, <<1, 1, Actor:64, Identity:64>> = Value, Actor, Identity) when
    is_integer(Revision), Revision > 0
->
    {ok, {Key, Revision, Value}};
authorize(_, _, <<1, 0>>, _, _) ->
    {error, cs_conversation_closed};
authorize(_, _, <<1, 1, AssignedActor:64, AssignedIdentity:64>>, _, _) when
    ?IS_ID(AssignedActor), ?IS_ID(AssignedIdentity)
->
    {error, cs_conversation_seat_mismatch};
authorize(_, _, _, _, _) ->
    {error, invalid_cs_conversation_authority}.
