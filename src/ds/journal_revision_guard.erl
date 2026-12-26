-module(journal_revision_guard).
-moduledoc "Coordinate committed PostgreSQL facts with tenant-scoped Journal revisions.".
-export([
    prepare_tx/3, prepare_tx/4,
    reconcile/2,
    read/2,
    read_many/1,
    read_states/1,
    tenant_opt/0,
    verified_revision_tx/3
]).

-spec prepare_tx(pid(), binary(), fun((pid()) -> {ok, binary()} | {error, term()})) ->
    pos_integer().
prepare_tx(Conn, Key, Snapshot) ->
    prepare_tx(Conn, Key, Snapshot, fun() -> ok end).

-spec prepare_tx(
    pid(),
    binary(),
    fun((pid()) -> {ok, binary()} | {error, term()}),
    fun(() -> ok | {error, term()})
) -> pos_integer().
prepare_tx(Conn, Key, Snapshot, AfterResolve) when is_function(AfterResolve, 0) ->
    Tenant = lock(Conn, Key),
    ok = resolve_pending(Conn, Tenant, Key, Snapshot),
    Revision = require(journal_revision_repo:next_tx(Conn)),
    ok = request(Tenant, {prepare, Key, Revision, <<>>}),
    ok = elib_pg:after_commit(Conn, {journal_revision_guard, Key}, fun() ->
        case reconcile(Key, Snapshot) of
            ok -> AfterResolve();
            {error, _} = Error -> Error
        end
    end),
    Revision.

%% Read or initialize a fence from the authoritative PG row while holding
%% the same advisory lock used by the mutation path. The caller must keep
%% the authority transaction open until the grant has been issued.
-spec verified_revision_tx(pid(), binary(), fun((pid()) -> {ok, binary()} | {error, term()})) ->
    {ok, pos_integer(), binary()} | {error, term()}.
verified_revision_tx(Conn, Key, Snapshot) ->
    try
        Tx = require_read_committed(Conn),
        Tenant = lock(Conn, Key),
        ok = require_same_tx(Conn, Tx),
        ok = resolve_pending(Conn, Tenant, Key, Snapshot),
        Value = require(Snapshot(Conn)),
        case request(Tenant, {read, Key}) of
            {resolved, Revision, Value} ->
                {ok, Revision, Value};
            missing ->
                Revision = require(journal_revision_repo:next_tx(Conn)),
                ok = request(Tenant, {prepare, Key, Revision, <<>>}),
                ok = request(Tenant, {resolve, Key, Revision, Value}),
                {ok, Revision, Value};
            _ ->
                {error, revision_fence_conflict}
        end
    catch
        throw:{abort_tx, Reason} -> {error, Reason}
    end.

require_read_committed(Conn) ->
    Sql = <<
        "SELECT current_setting('transaction_isolation') AS isolation,"
        " pg_current_xact_id()::text AS transaction_id"
    >>,
    case elib_pg:query(Conn, Sql, []) of
        {ok, [#{<<"isolation">> := <<"read committed">>, <<"transaction_id">> := Tx}]} when
            is_binary(Tx), byte_size(Tx) > 0
        ->
            Tx;
        _ ->
            throw({abort_tx, revision_snapshot_isolation})
    end.

require_same_tx(Conn, Tx) ->
    Sql = <<"SELECT pg_current_xact_id_if_assigned()::text AS transaction_id">>,
    case elib_pg:query(Conn, Sql, []) of
        {ok, [#{<<"transaction_id">> := Tx}]} -> ok;
        _ -> throw({abort_tx, revision_snapshot_transaction})
    end.

-spec reconcile(binary(), fun((pid()) -> {ok, binary()} | {error, term()})) -> ok | {error, term()}.
reconcile(Key, Snapshot) ->
    elib_pg:with_tx(fun(Conn) ->
        Tenant = lock(Conn, Key),
        resolve_pending(Conn, Tenant, Key, Snapshot)
    end).

-spec read(binary(), fun((pid()) -> {ok, binary()} | {error, term()})) ->
    {resolved, pos_integer(), binary()} | missing | {error, term()}.
read(Key, Snapshot) ->
    try
        Tenant = tenant(),
        case request(Tenant, {read, Key}) of
            {pending, _} ->
                case reconcile(Key, Snapshot) of
                    ok -> terminal(request(Tenant, {read, Key}));
                    {error, _} = Error -> Error
                end;
            State ->
                terminal(State)
        end
    catch
        throw:{abort_tx, Reason} -> {error, Reason}
    end.

-spec read_many([{binary(), fun((pid()) -> {ok, binary()} | {error, term()})}]) ->
    {ok, map()} | {error, term()}.
read_many(Snapshots) ->
    Keys = [Key || {Key, _} <- Snapshots],
    try
        Tenant = tenant(),
        {ok, Initial} = request(Tenant, {read_many, Keys}),
        Pending = [
            {Key, Snapshot}
         || {Key, Snapshot} <- Snapshots,
            is_pending(maps:get(Key, Initial))
        ],
        case Pending of
            [] ->
                {ok, Initial};
            [_ | _] ->
                lists:foreach(
                    fun({Key, Snapshot}) ->
                        case reconcile(Key, Snapshot) of
                            ok -> ok;
                            {error, Reason} -> throw({abort_tx, Reason})
                        end
                    end,
                    Pending
                ),
                {ok, Fresh} = request(Tenant, {read_many, Keys}),
                case lists:any(fun is_pending/1, maps:values(Fresh)) of
                    true -> {error, revision_guard_pending};
                    false -> {ok, Fresh}
                end
        end
    catch
        throw:{abort_tx, Failure} -> {error, Failure}
    end.

is_pending({pending, _}) -> true;
is_pending(_) -> false.

%% Callers already holding the source transaction must reconcile pending values
%% in that transaction, never by acquiring a second PostgreSQL connection.
-spec read_states([binary()]) -> {ok, map()} | {error, term()}.
read_states(Keys) ->
    try
        request(tenant(), {read_many, Keys})
    catch
        throw:{abort_tx, Reason} -> {error, Reason}
    end.

terminal({pending, _}) -> {error, revision_guard_pending};
terminal(State) -> State.

lock(Conn, Key) ->
    Tenant = tenant(),
    case journal_revision_repo:lock_tx(Conn, Key) of
        ok -> Tenant;
        {error, Reason} -> throw({abort_tx, Reason})
    end.

tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} -> Tenant;
        _ -> throw({abort_tx, journal_tenant_unavailable})
    end.

%% Optional-fence callers (product-core slices, e.g. moment_notice_revision)
%% ask this instead of tenant(): without a bound lease tenant their fences
%% skip instead of failing. Enterprise identity/binding revision callers keep
%% the fail-closed tenant()/0 contract and must never use this function.
-spec tenant_opt() -> {ok, binary()} | none.
tenant_opt() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} -> {ok, Tenant};
        _ -> none
    end.

resolve_pending(Conn, Tenant, Key, Snapshot) ->
    case request(Tenant, {read, Key}) of
        {pending, Revision} ->
            Value = require(Snapshot(Conn)),
            request(Tenant, {resolve, Key, Revision, Value});
        missing ->
            ok;
        {resolved, _, _} ->
            ok
    end.

request(Tenant, Operation) ->
    case msg_journal_route_ops:revision_fence(Tenant, Operation, 2000) of
        {ok, {error, Reason}, _} -> throw({abort_tx, Reason});
        {ok, Reply, _} -> Reply;
        {error, Reason} -> throw({abort_tx, Reason});
        {timeout, _} -> throw({abort_tx, revision_fence_timeout})
    end.

require({ok, Value}) -> Value;
require({error, Reason}) -> throw({abort_tx, Reason}).
