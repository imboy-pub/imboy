-module(msg_journal_lease_revoke).
-moduledoc """
Journal lease fence rotation for authorization revocation entries.

Rotating a scope's fence version invalidates every in-flight proof bound
to an older version: the Ra admission re-check (`append_if_owner_and_lease`)
and the replicated `check_lease` fail with `lease_fence_mismatch`, so a
cached or PG-revoked-but-still-leased session cannot keep using what was
issued before the revocation.

Account authority (ban, approved deletion, hard delete, unban) moves the
fence synchronously, inside the PostgreSQL transaction that writes the
status and under the account row lock (`revoke_user_tx/1`,
`release_user_tx/1`). A ban lands `{Seen+1, revoked}` and keeps it: from
the moment the transaction is visible no in-flight proof passes admission,
and nothing has to run after the commit that could be lost. Unban is the
only transition that puts the fence back to active, one version higher. A
fence that does not land aborts the transaction. With no lease tenant
configured there is nothing in the Journal to revoke: `ok`.

Transient revocations (logout, password change, device deletion, denylist,
unfriend) keep the best-effort two-phase rotation (`rotate_user/1`,
`rotate_device/2`, `rotate_relation/2`): phase 1 lands `{Seen+1, revoked}`,
phase 2 republishes `{Seen+2, active}` so future issuance can re-bind.
Callers never block and never fail; an unknown outcome is retried in the
background until the lease TTL upper bound (600 minutes) has passed. The
second phase of an account fence only runs while the account is active in
PostgreSQL, read under the account row lock inside the transaction that
publishes: a ban lands its own revoked fence inside that lock, so a
transient rotation that races or follows a ban cannot undo it.
(`rotate_key_sync/2` is that rotation for drills which run without
PostgreSQL: bounded, and the restore is published without the account
check.)

Version selection: the pinned Journal has no single-key read of a fence, so
a landing is found by publishing upwards from version 1 —
`stale_lease_fence` means the fence sits at or above the probed version and
the first `ok` is the landing. There is no attempt cap (a cap of 16 used to
drop the ninth rotation of an account silently); the deadline is the only
bound. The transaction entries probe one version at a time up to 32 and
then in steps of 32: a landing may sit up to 31 above the exact next
version (the version is opaque to every check), and an account with k
earlier versions costs about 32 + k/32 Ra commands under the account row
lock. The transient entries probe one version at a time and land exactly.

Retry policy table (`set_lease_fence` error shapes, M04J §9):
- `stale_lease_fence`: probe one version higher.
- `lease_capacity_exceeded` / `invalid_lease_fence`: terminal — drop,
  warn (ops signal), never retry.
- `{error, {journal_unavailable, _}}` / `not_started` /
  `member_not_ready` / `{timeout, _}`: unknown outcome — the transaction
  entries retry the same version until their deadline and then fail the
  transaction; the fire-and-forget entries retry in the background.
  Republishing the same `{Version, Status}` is idempotent (publish/4
  returns ok for an identical fence), so timeouts are safe.
""".
-export([revoke_user_tx/1, release_user_tx/1]).
-export([rotate_user/1, rotate_device/2, rotate_relation/2]).
-export([revoke_user_sync/2, release_user_sync/2]).
-export([rotate_key_sync/2, rotate_scopes_sync/1]).
-export_type([scope/0, rotate_result/0, land_result/0]).

%% Total budget of a transaction-bound landing. The account row is locked
%% for at most that long; a probe costs a fraction of a millisecond.
-define(FENCE_TIMEOUT_MS, 5000).
%% = max lease TTL; past it in-flight leases expired anyway
-define(RETRY_DEADLINE_MS, 36000000).
-define(RETRY_BACKOFF_MS, 1000).
-define(RETRY_BACKOFF_CAP_MS, 30000).
%% Transaction-bound landings probe linearly up to this version, then in
%% steps of this size: every probe is one Ra command inside the account row
%% lock, and the exact next version cannot be read back. A probe never runs
%% past the Journal's own version bound in practice: the landed version is
%% at most one step above a version the Journal accepted before.
-define(PROBE_LINEAR_UNTIL, 32).
-define(PROBE_STEP, 32).

-type scope() ::
    {user, Uid :: pos_integer()}
    | {device, Uid :: pos_integer(), Did :: binary()}
    | {relation, Uid :: pos_integer(), Peer :: pos_integer()}.

-type rotate_result() :: ok | {error, term()}.
%% {ok, Version} landed the fence at Version; {ok, undefined} had nothing to
%% revoke (no lease tenant configured).
-type land_result() :: {ok, pos_integer() | undefined} | {error, term()}.

%% ------------------------------------------------------------------
%% Account authority: synchronous, inside the status transaction
%% ------------------------------------------------------------------

%% Ban (status =< 0), approved deletion, hard delete. Call with the account
%% row already locked and before COMMIT: the fence is revoked when this
%% returns, and the transaction is aborted when it could not be.
-spec revoke_user_tx(pos_integer()) -> ok.
revoke_user_tx(Uid) when is_integer(Uid), Uid > 0 ->
    account_tx(Uid, fun revoke_user_sync/2).

%% Unban. The only transition that may put a banned account's fence back to
%% active; same placement rules as revoke_user_tx/1.
-spec release_user_tx(pos_integer()) -> ok.
release_user_tx(Uid) when is_integer(Uid), Uid > 0 ->
    account_tx(Uid, fun release_user_sync/2).

account_tx(Uid, Fence) ->
    case Fence(Uid, ?FENCE_TIMEOUT_MS) of
        {ok, _} ->
            ok;
        {error, Reason} ->
            logger:error("Journal account lease revocation did not land: user=~p error=~p", [
                Uid, error_tag(Reason)
            ]),
            elib_pg:abort({abort_tx, {journal_revocation_unavailable, error_tag(Reason)}})
    end.

%% Tuple-returning cores of the two entries above.
-spec revoke_user_sync(pos_integer(), timeout()) -> land_result().
revoke_user_sync(Uid, Timeout) when is_integer(Uid), Uid > 0, is_integer(Timeout), Timeout > 0 ->
    user_fence(Uid, revoked, Timeout).

-spec release_user_sync(pos_integer(), timeout()) -> land_result().
release_user_sync(Uid, Timeout) when is_integer(Uid), Uid > 0, is_integer(Timeout), Timeout > 0 ->
    user_fence(Uid, active, Timeout).

user_fence(Uid, Status, Timeout) ->
    case tenant() of
        {ok, Tenant} ->
            land(scope_key({user, Uid}, Tenant), Status, deadline(Timeout));
        error ->
            %% No lease tenant configured: no lease infrastructure to rotate.
            {ok, undefined}
    end.

%% ------------------------------------------------------------------
%% Fire-and-forget entries (transient revocations)
%% ------------------------------------------------------------------

%% Each spawns an isolated worker: revocation must never block or fail on
%% Journal unavailability, and a crashed worker must not take the caller
%% down.
-spec rotate_user(pos_integer()) -> ok.
rotate_user(Uid) when is_integer(Uid), Uid > 0 ->
    async([{user, Uid}]).

-spec rotate_device(pos_integer(), binary()) -> ok.
rotate_device(Uid, Did) when is_integer(Uid), Uid > 0, is_binary(Did), byte_size(Did) > 0 ->
    async([{device, Uid, Did}]).

-spec rotate_relation(pos_integer(), pos_integer()) -> ok.
rotate_relation(Uid, Peer) when is_integer(Uid), Uid > 0, is_integer(Peer), Peer > 0 ->
    async([{relation, Uid, Peer}]).

%% Synchronous two-phase rotation for drills that run without PostgreSQL:
%% bounded, no background retry, and the restore is published without the
%% account check (rotate_scopes_sync/1, the worker body, has all three).
-spec rotate_key_sync(scope(), pos_integer()) -> rotate_result().
rotate_key_sync(Scope, Timeout) when is_integer(Timeout), Timeout > 0 ->
    case tenant() of
        {ok, Tenant} ->
            rotate_sync(scope_key(Scope, Tenant), deadline(Timeout));
        error ->
            %% No lease tenant configured: no lease infrastructure to rotate.
            {error, tenant_unavailable}
    end.

%% Background worker body: phase 1, then the patient retry loop for
%% unknown-outcome failures. Always returns ok (errors are only logged);
%% runs inside the isolated spawned process.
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

remaining(Deadline) ->
    Deadline - erlang:monotonic_time(millisecond).

%% Transaction-bound landing: an unknown outcome is retried on the same
%% version (idempotent) with backoff until the deadline; the deadline error
%% carries the last Journal error with it.
land(Key, Status, Deadline) ->
    land(Key, 1, Status, Deadline, ?RETRY_BACKOFF_MS, none).

land(Key, Version, Status, Deadline, Backoff, Last) ->
    case publish(Key, Version, Status, Deadline, fun stepped_next/1) of
        {ok, _} = Ok ->
            Ok;
        {error, _} = Error ->
            Error;
        {retry, _, rotation_deadline} when Last =:= none ->
            {error, rotation_deadline};
        {retry, _, rotation_deadline} ->
            {error, {rotation_deadline, error_tag(Last)}};
        {retry, Version, Unknown} ->
            timer:sleep(min(Backoff, max(remaining(Deadline), 0))),
            land(
                Key,
                Version,
                Status,
                Deadline,
                min(Backoff * 2, ?RETRY_BACKOFF_CAP_MS),
                Unknown
            )
    end.

rotate_sync(Key, Deadline) ->
    %% No retry here: an unknown outcome is surfaced to the caller as is.
    case publish(Key, 1, revoked, Deadline) of
        {ok, LandedVersion} -> restore_unguarded(Key, LandedVersion, Deadline);
        {error, _} = Error -> Error;
        {retry, _Version, Reason} -> {error, error_tag(Reason)}
    end.

rotate_async(Key) ->
    case publish(Key, 1, revoked, deadline(?RETRY_DEADLINE_MS)) of
        {ok, LandedVersion} ->
            restore(Key, LandedVersion, deadline(?RETRY_DEADLINE_MS));
        {error, Reason} ->
            terminal(Key, Reason);
        {retry, Version, Reason} ->
            retry_loop(Key, Version, revoked, Reason)
    end.

%% Phase 1: probe upwards from Version (see moduledoc). `stale` moves on to
%% the next probe; terminal reasons come back as {error, Reason}; an unknown
%% outcome comes back as {retry, Version, Reason} for the caller's policy.
publish(Key, Version, Status, Deadline) ->
    publish(Key, Version, Status, Deadline, fun(V) -> V + 1 end).

publish(Key, Version, Status, Deadline, Next) ->
    Budget = remaining(Deadline),
    case Budget =< 0 of
        true ->
            {retry, Version, rotation_deadline};
        false ->
            case
                msg_journal_route_lease:set_lease_fence(
                    Key, Version, Status, min(Budget, timeout())
                )
            of
                {ok, ok, _Leader} ->
                    {ok, Version};
                {ok, {error, stale_lease_fence}, _Leader} ->
                    publish(Key, Next(Version), Status, Deadline, Next);
                {ok, {error, Reason}, _Leader} when
                    Reason =:= lease_capacity_exceeded; Reason =:= invalid_lease_fence
                ->
                    %% Terminal: capacity needs ops intervention; invalid is a
                    %% caller bug. Never retried (see module retry table).
                    {error, Reason};
                Unknown ->
                    %% {error, {journal_unavailable, _}} | not_started |
                    %% member_not_ready | {timeout, _} — unknown outcome,
                    %% republish is idempotent.
                    {retry, Version, Unknown}
            end
    end.

stepped_next(Version) when Version >= ?PROBE_LINEAR_UNTIL ->
    Version + ?PROBE_STEP;
stepped_next(Version) ->
    Version + 1.

%% Phase 2: one version past the landed revoked fence, back to active so
%% ensure_lease_versions can hand out the new version to future issuance.
restore({user, _Tenant, Uid} = Key, LandedVersion, Deadline) ->
    %% Only an account that is active in PostgreSQL gets its fence back. The
    %% publish runs inside the transaction that holds the account row lock,
    %% which a ban needs as well: the ban is ordered either before the
    %% status read (fence stays revoked) or after the publish (ban lands last).
    %% with_tx/1 returns the body's value as is, so {fence_error, _} keeps a
    %% terminal Journal error apart from a PostgreSQL {error, _}; anything
    %% else means the check or the publish did not complete.
    Restore =
        fun(Conn) ->
            case user_repo:locked_status_tx(Conn, Uid) of
                {ok, Status} when Status > 0 ->
                    case restore_publish(Key, LandedVersion, Deadline) of
                        {error, Reason} -> {fence_error, Reason};
                        Published -> Published
                    end;
                {ok, _Status} ->
                    inactive;
                {error, not_found} ->
                    inactive;
                {error, Reason} ->
                    elib_pg:abort({abort_tx, Reason})
            end
        end,
    case elib_pg:with_tx(Restore) of
        ok ->
            ok;
        inactive ->
            ok;
        {fence_error, Reason} ->
            {error, Reason};
        Unchecked ->
            %% PostgreSQL unavailable, or the publish outcome is unknown: the
            %% account stays revoked meanwhile (issuance fails closed).
            restore_user_retry(Key, LandedVersion, Deadline, ?RETRY_BACKOFF_MS, Unchecked)
    end;
restore(Key, LandedVersion, Deadline) ->
    restore_unguarded(Key, LandedVersion, Deadline).

%% The restore of every other scope (and of the drill entry): one publish,
%% the retry loop on an unknown outcome.
restore_unguarded(Key, LandedVersion, Deadline) ->
    case restore_publish(Key, LandedVersion, Deadline) of
        ok -> ok;
        {error, _} = Error -> Error;
        {retry, Unknown} -> restore_retry_loop(Key, LandedVersion + 1, Unknown)
    end.

%% One publish of the active restore; {retry, Reason} on an unknown outcome.
restore_publish(Key, LandedVersion, Deadline) ->
    Budget = remaining(Deadline),
    case Budget =< 0 of
        true ->
            {error, rotation_deadline};
        false ->
            case
                msg_journal_route_lease:set_lease_fence(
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
                    %% only restores issuance.
                    {retry, Unknown}
            end
    end.

%% The account fence stays revoked while its restore cannot be checked or
%% published: back off and enter the guarded restore again until the deadline.
restore_user_retry(Key, LandedVersion, Deadline, Backoff, Unchecked) ->
    Remaining = remaining(Deadline),
    case Remaining =< 0 of
        true ->
            logger:warning("Journal account fence restore gave up: key=~p result=~p", [
                Key, Unchecked
            ]),
            {error, rotation_deadline};
        false ->
            logger:warning(
                "Journal account fence restore deferred: key=~p backoff=~pms result=~p", [
                    Key, Backoff, Unchecked
                ]
            ),
            timer:sleep(min(Backoff, Remaining)),
            restore(Key, LandedVersion, Deadline)
    end.

%% Patient background retry loop: exponential backoff until the retry
%% deadline (lease TTL upper bound). Runs inside the isolated worker.
retry_loop(Key, Version, Status, LastError) ->
    Deadline = deadline(?RETRY_DEADLINE_MS),
    retry_loop(Key, Version, Status, LastError, Deadline, ?RETRY_BACKOFF_MS).

retry_loop(Key, Version, Status, LastError, Deadline, Backoff) ->
    Budget = remaining(Deadline),
    case Budget =< 0 of
        true ->
            logger:warning(
                "Journal lease rotation gave up (lease TTL elapsed): key=~p error=~p",
                [Key, error_tag(LastError)]
            ),
            ok;
        false ->
            case
                msg_journal_route_lease:set_lease_fence(
                    Key, Version, Status, min(Budget, timeout())
                )
            of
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
