-module(msg_journal_lease_revoke).
-moduledoc """
Best-effort Journal lease fence rotation on authorization revocation entries.

Rotating a scope's fence version invalidates every in-flight proof bound
to an older version: the Ra admission re-check (`append_if_owner_and_lease`)
and the replicated `check_lease` fail with `lease_fence_mismatch`, so a
cached or PG-revoked-but-still-leased session cannot send during a
PostgreSQL outage. Future issuance stays possible because
`ensure_lease_versions` returns the new version once the authoritative
PG facts pass again.

Rotation is two-phase (publish/4 treats an identical `{Version, Status}`
as an idempotent no-op, so an `active`-only escalation would always land
on the current version and silently do nothing):

1. escalate `set_lease_fence(Key, V, revoked)` from V=1: a version match
   with a different status is always `stale_lease_fence`, so the first
   `ok` proves the pre-rotation version and lands `{Seen+1, revoked}`;
2. immediately publish `{Seen+2, active}` so future issuance can re-bind.

The revoked window is two back-to-back Ra commands; issuance inside it
fails closed via ensure. Permanent blacklisting remains an issuance-time
PG facts decision (`msg_journal_lease_repo`); the fence only carries the
in-flight invalidation.

Semantics: best-effort. Callers never block and never fail — the PG
revocation record and the local session teardown (kick / heartbeat
close) proceed regardless. If the Journal is unavailable the rotation
retries in the background until the lease TTL upper bound (600 minutes)
expires; past that every in-flight lease has expired anyway.

Retry policy table (`set_lease_fence` error shapes, M04J §9):
- `stale_lease_fence`: expected CAS contention (another rotation won) —
  escalate the version and retry, bounded by ?MAX_CAS_ATTEMPTS.
- `lease_capacity_exceeded` / `invalid_lease_fence`: terminal — drop,
  warn (ops signal), never retry.
- `{error, {journal_unavailable, _}}` / `not_started` /
  `member_not_ready` / `{timeout, _}`: unknown-outcome — retry with
  backoff; republishing the same `{Version, Status}` is idempotent
  (publish/4 returns ok for an identical fence), so timeouts are safe.
""".
-export([rotate_user/1, rotate_device/2, rotate_relation/2]).
-export([rotate_user_after_commit/2]).
-export([rotate_key_sync/2, rotate_scopes_sync/1]).
-export_type([scope/0, rotate_result/0]).

-define(MAX_CAS_ATTEMPTS, 16).
%% = max lease TTL; past it in-flight leases expired anyway
-define(RETRY_DEADLINE_MS, 36000000).
-define(RETRY_BACKOFF_MS, 1000).
-define(RETRY_BACKOFF_CAP_MS, 30000).

-type scope() ::
    {user, Uid :: pos_integer()}
    | {device, Uid :: pos_integer(), Did :: binary()}
    | {relation, Uid :: pos_integer(), Peer :: pos_integer()}.

-type rotate_result() :: ok | {error, term()}.

%% Fire-and-forget entry points for the revocation call sites. Each spawns
%% an isolated worker: revocation must never block or fail on Journal
%% unavailability, and a crashed worker must not take the caller down.
-spec rotate_user(pos_integer()) -> ok.
rotate_user(Uid) when is_integer(Uid), Uid > 0 ->
    async([{user, Uid}]).

-spec rotate_device(pos_integer(), binary()) -> ok.
rotate_device(Uid, Did) when is_integer(Uid), Uid > 0, is_binary(Did), byte_size(Did) > 0 ->
    async([{device, Uid, Did}]).

-spec rotate_relation(pos_integer(), pos_integer()) -> ok.
rotate_relation(Uid, Peer) when is_integer(Uid), Uid > 0, is_integer(Peer), Peer > 0 ->
    async([{relation, Uid, Peer}]).

%% Transaction-bound hand-off for account authority loss (ban, approved
%% deletion, hard delete). The rotation is queued on the open transaction and
%% runs only once that transaction has committed, so a rolled-back status
%% change never rotates the fence. Rotating the user fence also rejects every
%% c2c proof that targets the account: `subject` is bound to {user, Tenant, Uid}.
-spec rotate_user_after_commit(pid(), pos_integer()) -> ok.
rotate_user_after_commit(Conn, Uid) when is_integer(Uid), Uid > 0 ->
    elib_pg:after_commit(Conn, {journal_lease_revoke, Uid}, fun() -> rotate_user(Uid) end).

%% Synchronous core for tests: bounded escalation, no background retry.
%% Returns the last error when the Journal stays unavailable — callers in
%% production use the async entry points instead.
-spec rotate_key_sync(scope(), pos_integer()) -> rotate_result().
rotate_key_sync(Scope, Timeout) when is_integer(Timeout), Timeout > 0 ->
    case tenant() of
        {ok, Tenant} ->
            rotate_sync(scope_key(Scope, Tenant), deadline(Timeout));
        error ->
            %% No lease tenant configured: no lease infrastructure to rotate.
            {error, tenant_unavailable}
    end.

%% Background worker body: escalation first, then the patient retry loop
%% for unknown-outcome failures. Always returns ok (errors are only
%% logged); runs inside an isolated spawned process.
-spec rotate_scopes_sync([scope()]) -> ok.
rotate_scopes_sync(Scopes) when is_list(Scopes) ->
    case tenant() of
        {ok, Tenant} ->
            lists:foreach(
                fun(Scope) -> rotate_async(scope_key(Scope, Tenant)) end,
                Scopes
            );
        error ->
            ok
    end.

%% ------------------------------------------------------------------
%% Internal
%% ------------------------------------------------------------------

async(Scopes) ->
    case tenant() of
        {ok, _Tenant} ->
            spawn(fun() ->
                try
                    rotate_scopes_sync(Scopes)
                catch
                    Class:Reason ->
                        logger:warning("Journal lease rotation crashed: ~p:~p", [Class, Reason])
                end
            end),
            ok;
        error ->
            ok
    end.

%% {user,T,U} / {device,T,U,D} / {relation,T,U,Peer} — exact shapes accepted
%% by imboy_journal_lease:valid_key/1 (M04J §9 set_lease_fence).
scope_key({user, Uid}, Tenant) -> {user, Tenant, Uid};
scope_key({device, Uid, Did}, Tenant) -> {device, Tenant, Uid, Did};
scope_key({relation, Uid, Peer}, Tenant) -> {relation, Tenant, Uid, Peer}.

tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, T}} when is_binary(T), byte_size(T) > 0, byte_size(T) =< 128 ->
            {ok, T};
        _ ->
            error
    end.

deadline(TimeoutMs) ->
    erlang:monotonic_time(millisecond) + TimeoutMs.

rotate_sync(Key, Deadline) ->
    case escalate(Key, 1, Deadline) of
        {ok, LandedVersion} -> restore(Key, LandedVersion, Deadline);
        {error, _} = Error -> Error;
        %% Sync path has no background retry: surface the unknown-outcome
        %% error to the caller (production uses the async entry points).
        {retry, _Version, Reason} -> {error, error_tag(Reason)}
    end.

rotate_async(Key) ->
    case escalate(Key, 1, deadline(?RETRY_DEADLINE_MS)) of
        {ok, LandedVersion} ->
            restore(Key, LandedVersion, deadline(?RETRY_DEADLINE_MS));
        {error, Reason} ->
            terminal(Key, Reason);
        {retry, Version, Reason} ->
            retry_loop(Key, Version, revoked, Reason)
    end.

%% Phase 1: escalate the revoked probe from version 1 (see moduledoc).
%% Returns {ok, LandedVersion} — the fence now sits at {LandedVersion, revoked}.
escalate(_Key, Version, _Deadline) when Version > ?MAX_CAS_ATTEMPTS ->
    {error, cas_attempts_exhausted};
escalate(Key, Version, Deadline) ->
    Budget = Deadline - erlang:monotonic_time(millisecond),
    case Budget =< 0 of
        true ->
            {retry, Version, rotation_deadline};
        false ->
            case imboy_journal:set_lease_fence(Key, Version, revoked, min(Budget, timeout())) of
                {ok, ok, _Leader} ->
                    {ok, Version};
                {ok, {error, stale_lease_fence}, _Leader} ->
                    escalate(Key, Version + 1, Deadline);
                {ok, {error, Reason}, _Leader} when
                    Reason =:= lease_capacity_exceeded; Reason =:= invalid_lease_fence
                ->
                    %% Terminal: capacity needs ops intervention; invalid is a
                    %% caller bug. Never retried (see module retry table).
                    {error, Reason};
                Unknown ->
                    %% {error, {journal_unavailable, _}} | not_started |
                    %% member_not_ready | {timeout, _} — unknown outcome,
                    %% republish is idempotent: hand over to the retry loop.
                    {retry, Version, Unknown}
            end
    end.

%% Phase 2: one version past the landed revoked fence, back to active so
%% ensure_lease_versions can hand out the new version to future issuance.
restore(Key, LandedVersion, Deadline) ->
    Budget = Deadline - erlang:monotonic_time(millisecond),
    case Budget =< 0 of
        true ->
            {error, rotation_deadline};
        false ->
            case
                imboy_journal:set_lease_fence(
                    Key, LandedVersion + 1, active, min(Budget, timeout())
                )
            of
                {ok, ok, _Leader} ->
                    ok;
                {ok, {error, Reason}, _Leader} when
                    Reason =:= lease_capacity_exceeded; Reason =:= invalid_lease_fence
                ->
                    {error, Reason};
                {ok, {error, stale_lease_fence}, _Leader} ->
                    %% Another rotation raced us past LandedVersion+1: our
                    %% invalidation already happened (we landed revoked at
                    %% LandedVersion, and any later fence is newer), so the
                    %% in-flight invalidation goal is met either way.
                    ok;
                Unknown ->
                    %% The invalidation (phase 1) already committed. Phase 2
                    %% only restores issuance; retry it in the background.
                    restore_retry_loop(Key, LandedVersion + 1, Unknown)
            end
    end.

%% Patient background retry loop: exponential backoff until the retry
%% deadline (lease TTL upper bound). Runs inside the isolated worker.
retry_loop(Key, Version, Status, LastError) ->
    Deadline = deadline(?RETRY_DEADLINE_MS),
    retry_loop(Key, Version, Status, LastError, Deadline, ?RETRY_BACKOFF_MS).

retry_loop(Key, Version, Status, LastError, Deadline, Backoff) ->
    Budget = Deadline - erlang:monotonic_time(millisecond),
    case Budget =< 0 of
        true ->
            logger:warning(
                "Journal lease rotation gave up (lease TTL elapsed): key=~p error=~p",
                [Key, error_tag(LastError)]
            ),
            ok;
        false ->
            case imboy_journal:set_lease_fence(Key, Version, Status, min(Budget, timeout())) of
                {ok, ok, _Leader} when Status =:= revoked ->
                    restore(Key, Version, Deadline);
                {ok, ok, _Leader} ->
                    ok;
                {ok, {error, stale_lease_fence}, _Leader} when Status =:= revoked ->
                    retry_loop(Key, Version + 1, revoked, stale_lease_fence, Deadline, Backoff);
                {ok, {error, stale_lease_fence}, _Leader} ->
                    %% Restore raced past our version: invalidation (phase 1)
                    %% already committed by whoever advanced the fence.
                    ok;
                {ok, {error, Reason}, _Leader} when
                    Reason =:= lease_capacity_exceeded; Reason =:= invalid_lease_fence
                ->
                    terminal(Key, Reason);
                Unknown ->
                    logger:warning(
                        "Journal lease rotation deferred: key=~p error=~p backoff=~pms",
                        [Key, error_tag(Unknown), Backoff]
                    ),
                    timer:sleep(Backoff),
                    retry_loop(
                        Key,
                        Version,
                        Status,
                        Unknown,
                        Deadline,
                        min(Backoff * 2, ?RETRY_BACKOFF_CAP_MS)
                    )
            end
    end.

restore_retry_loop(Key, Version, Unknown) ->
    retry_loop(Key, Version, active, Unknown).

terminal(Key, Reason) ->
    logger:warning(
        "Journal lease rotation terminal failure: key=~p error=~p",
        [Key, Reason]
    ),
    ok.

error_tag({error, Reason}) -> Reason;
error_tag({timeout, _ServerId}) -> journal_timeout;
error_tag(Other) -> Other.

timeout() ->
    case application:get_env(imboy_journal, default_timeout, 5000) of
        Millis when is_integer(Millis), Millis > 0 -> Millis;
        _ -> 5000
    end.
