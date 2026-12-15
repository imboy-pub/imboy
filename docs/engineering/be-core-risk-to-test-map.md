# BE-CORE-RELIABILITY risk-to-test map

Umbrella: [imboy#188](https://github.com/imboy-pub/imboy/issues/188)
(BE-01/04/05/06/07). Normative requirements:
[Engineering Rules V2 PRD](../design/engineering-rules-v2/PRD.md)
(BE-01 @ PRD.md:255, BE-04 @ :319, BE-05 @ :326, BE-06 @ :332, BE-07 @ :338).

Boundary: BE-02 (four-direction message contracts) and BE-03 (message state
machines) belong to BE-MSG-RELIABILITY (#221–#224, closed 2026-12-13/14 with
the PG30 closeout) and are intentionally out of this map.

Candidate binding: Backend main `3c8712082` (2026-12-15, PR #298 merged; earlier
bindings were `9ceac174d`, then `c7b846a99`, after the map merge #280 at
`9a6548ea4`). Evidence keys cited below live in `docs/engineering/pg30-status.json`.
Incremental evidence inheritance after the 2026-12-13 windows is recorded in
`pg30_incremental_evidence_inheritance_20261215` (frozen `9ceac174d`); the post-#298
state is recorded in `pg30_post_298_main_evidence_20261215`: the historical windows
remain bound to `b0ce7e51c`, the scenario-A 1800.424 s window is bound to
`cb72e2833` + Journal `d8a3e771` and inherits to `3c8712082` only at path level
(behaviour-preserving delta), and unified layer 5 is NOT_RUN at `3c8712082`.
Statuses are honest per the PRD: `EVIDENCED` (implementation + blocking CI +
negative cases), `PARTIAL` (real coverage with named gaps), `NOT_RUN`,
`BLOCKED`. Nothing on this map may be promoted to `EVIDENCED` by lane prose
alone.

| Rule | Status | Blocking gap (summary) |
|---|---|---|
| BE-01 OTP lifecycle | PARTIAL | per-process restart-intensity / shutdown-timeout / duplicate / dependency-unavailable matrix now exists and runs in per-PR CI on real supervisors; not yet EVIDENCED because the matrix does not span every production child (PG/app-env-bound workers exercised only via injectable synthetic children) and the real-node SIGTERM anchor stays env-gated |
| BE-04 PG outage/degraded | PARTIAL | real-stop drills are lane evidence (manual/native), no PR-path CI job |
| BE-05 multi-node | PARTIAL | no imboy-repo CI multi-node job; strongest quorum evidence lives in imboy-journal and is `FINAL_PENDING` |
| BE-06 authorization fail-closed | PARTIAL | unified six-class negative matrix (missing identity / expired / malformed / revoked / authority-down / mismatch) over the native HTTP middleware, WS handshake, WS journal actions and membership gates now runs in per-PR CI with zero-side-effect assertions; not yet EVIDENCED because adm (`adm_auth_middleware`) and enterprise (`enterprise_internal_middleware`) credential chains are still covered only by their own suites, not by this matrix |
| BE-07 migration upgrade/recovery | PARTIAL | production timing and post-activation rollback not asserted; interruption drills not in CI |

---

## BE-01 — OTP process/supervision lifecycle and resource cleanup

**Requirement (PRD.md:255).** Applies to OTP processes/behaviours only:
normal start/stop and child restart strategy; abnormal exits and restart
intensity; terminate/cleanup and resource release; state recovery or declared
state loss; shutdown timeout vs in-flight work; duplicate registration and
dependency-unavailable behaviour. Never assert `terminate/2` runs after a
brutal kill — assert supervisor guarantees and externally observable cleanup.

**Test entrypoints.**

| Risk | Entry point | Kind |
|---|---|---|
| child spec / restart strategy | `test/ds/msg_store_sup_tests.erl` (`init_returns_expected_child_specs_test_`: one_for_one intensity 10 period 60, two children) | EUnit |
| supervision isolation | `test/lib/imboy_plugin_sup_tests.erl` (kill channel_sup, moment_sup unaffected; permanent-child preemption) | EUnit |
| restart intensity (dynamic) | `test/lib/be01_supervision_lifecycle_tests.erl` (`restart_intensity_exceeded_sup_gives_up_test_`: 5 abnormal deaths survive on real `imboy_plugin_generic_sup` intensity=5/period=10, 6th death → supervisor exits with `shutdown`; negative control `restart_intensity_within_limit_sup_survives_test_`) | EUnit (per-PR CI, no PG) |
| shutdown timeout & in-flight work | `test/lib/be01_supervision_shutdown_tests.erl` (`shutdown_timeout_kills_stalling_child_test_`: terminate/2 stalls 2000 ms under shutdown=100 ms → supervisor completes the stop in <1500 ms and stays serviceable; `shutdown_aborts_in_flight_work_test_`: in-flight work never lands its ETS marker) | EUnit (per-PR CI, no PG) |
| terminate/cleanup & resource release | `test/lib/be01_supervision_shutdown_tests.erl` (`normal_shutdown_releases_resources_test_`, `shutdown_leaves_no_rebuild_conflict_test_`: named ETS + local registration released, no rebuild conflict) and the brutal-kill owner-death guarantee `brutal_kill_releases_owned_ets_test_` (VM reclaim, explicitly **not** a terminate/2 assertion) | EUnit (per-PR CI, no PG) |
| duplicate registration | `test/lib/be01_supervision_lifecycle_tests.erl` (`duplicate_sup_start_is_rejected_test_` on real `imboy_plugin_generic_sup`; `duplicate_child_start_is_rejected_test_`: same-id, different-id and direct gen_server double-start all return explicit `{error, {already_started, _}}`/`already_present`, no silent duplicate process) | EUnit (per-PR CI, no PG) |
| dependency unavailable | `test/lib/be01_supervision_lifecycle_tests.erl` (`dependency_unavailable_child_start_is_rejected_test_`, `dependency_unavailable_leaves_no_registered_orphan_test_`: injectable init failure; `msg_store_sup_dependency_failure_rejects_start_test_`: real `msg_store_sup` + mocked `msg_store_repo:ensure_table_exists` → start_link `{error, _}`, no half-started orphan) | EUnit (per-PR CI, no PG) |
| state semantics after restart | `test/lib/be01_supervision_shutdown_tests.erl` (`child_restart_declares_state_loss_test_`: in-memory state lost on restart, fresh init — explicit state-loss semantics) | EUnit (per-PR CI, no PG) |
| real supervisor start/stop + permanent restart | `test/lib/be01_supervision_lifecycle_tests.erl` (`real_msg_store_sup_children_restart_policy_test_`: real `msg_store_sup` with the `msg_store_staging_verify` test bit; worker killed → restarted one_for_one, second start_link rejected) | EUnit (per-PR CI, no PG) |
| real node lifecycle (strongest anchor) | `test/lib/imboy_real_lifecycle_tests.erl` (peer BEAM + real migrations + real SERVER_ACK + OS SIGTERM; no process/port residue; no re-consume after restart) — skips without `T02_REAL_PG_*` | EUnit (env-gated) |
| worker contract | `test/lib/qr_login_cleanup_worker_tests.erl` | EUnit |
| CI | `backend-ci.yml` jobs `compile` (OTP 29.2+28 dual build gate), `debian-core` (`scripts/ci/core-eunit.sh` now includes the BE-01/BE-06 matrix modules per PR); `nightly.yml` `full-eunit` | blocking CI |

**Evidence and status.** The anchors above are merged and run in CI
(PARTIAL positive). The dynamic supervision matrix
(`be01_supervision_*_tests`) closes the previously missing per-process
restart-intensity / shutdown-timeout / duplicate-registration /
dependency-unavailable rows: it drives **real supervisor modules**
(`imboy_plugin_generic_sup` intensity=5/period=10, `msg_store_sup`) with
injectable synthetic children, asserts supervisor guarantees and externally
observable state only (never terminate/2 after brutal kill), and ships both
positive and negative sides per case (intensity within/over limit, normal
shutdown vs brutal kill, restart vs no-restart policy per
transient/permanent). OTP 29.2 upgrade lane
(`docs/plans/2026-12-10-imboy-otp-29-2-upgrade-v1.md`, §14) adds host-level
upgrade evidence: production node untouched during cutover, dual compile
gates — that is runtime observation, **not** BE-01 lifecycle testing.

**Gaps (updated 2026-12-14).** The former "no unified per-process matrix"
gap is closed for the matrix dimensions above (blocking per-PR CI, negative
cases included). Still open, which keeps BE-01 at PARTIAL rather than
EVIDENCED: (a) the matrix proves the supervision *semantics* on
representative real supervisors + synthetic children; production-only
children that need PG/app env (billing_invoice_worker,
olm_otk_cleanup_worker, credential_retention_worker, …) are not
individually exercised in the no-PG track; (b) the strongest real-node
SIGTERM/restore anchor remains env-gated (`T02_REAL_PG_*`); (c)
late-write/session-generation guards are client-side.

## BE-04 — PostgreSQL unavailable/degraded behavior and recovery

**Requirement (PRD.md:319).** Per capability: what continues / degrades /
fails closed during PG unavailability; outage duration and recovery; bounded
queues, backpressure, replay, dedup, reconciliation; authorization-dependent
operations fail closed when authority or bounded lease is unavailable; do not
generalize the C2C Journal target to every message class.

**Test entrypoints.**

| Risk | Entry point | Kind |
|---|---|---|
| real-stop drill driver (C2C) | `test/acceptance/delivery/c2c_pg_outage.py` | manual/native drill |
| drill probe-protocol regression | `test/scripts/test_c2c_pg_outage.py` (≥1800s evidence contract: online/offline probes, stop/start logs, journal quorum, lease, candidate SHA) | CI (`backend-ci.yml` compile job, OTP-29 arm) |
| real-stop drill driver (S2C) | `test/acceptance/delivery/s2c/s2c_pg30.py` + runbook `docs/guides/operations/s2c-pg30.md`; regression `test/scripts/test_s2c_pg30.py` | manual/native drill + CI protocol test |
| storage-failure negatives | `test/logic/msg_c2g_read_failure_tests.erl`, `test/logic/msg_journal_auth_lease_tests.erl`, `test/api/offline_pull_retry_tests.erl`, `test/api/client_ack_persistence_tests.erl`, `test/api/websocket_drain_window_tests.erl` | EUnit |
| write failure aborts before cache invalidation | `test/ds/cache_authority_error_tests.erl` (11 cases; the denylist cases drive the real deny-fence transaction body on a fake connection and inject the failure at `elib_pg:execute/3` or at `elib_pg:with_tx/1`). It ran only in the nightly full track until `f2e20b715` moved the denylist write into a transaction and left three cases calling the real pool | EUnit (per-PR CI: `scripts/ci/core-eunit.sh`) |
| refused relationship mutation is reported | `test/api/friend_delete_refused_tests.erl` (5 cases; real `friend_handler` → `friend_logic` → `friend_ds:delete/2`). The friend delete transaction aborts when the revision-fence authority is unavailable; until #295 the handler discarded that result and answered success while the relationship stayed | EUnit (per-PR CI: `scripts/ci/core-eunit.sh`) |
| PG behavior harnesses | `nightly.yml` job `pg-behavior-harnesses` (real PG18 + `drill_migrate` to head + `make pg-harness-check`) | nightly CI |
| lane evidence | ledger keys `pg30_final_candidate_window_20261213` (real stop 1817.1s, outage 82 rounds × 8 legs, C2S negative leg `storage_unavailable` retryable, fail-closed), `pg30_joint_window_20261213` (1816.7s, 3-leg incl. Flutter real device, post-recovery same-ID replay `replay_rows=1`, R4/R5/R6/R6b/R7/R8 PASS), `pg30_t6_closure_20261213` (lease-wall closure: stop length ≤ remaining lease, pre-aged ≥1200s) | candidate-bound receipts |

**Status.** PARTIAL (strong). The fail-closed semantics and reconciliation
invariants (R-series) are proven by three independent ≥1800s real-stop
windows bound to `44c5df68e`-lineage candidates. **Gap:** the real-stop drill
itself is not a PR-path CI job — protocol regressions run in CI, the stop
windows remain manual/native lane evidence.

## BE-05 — Multi-node routing/failover

**Requirement (PRD.md:326).** Cross-node routing, dedup, ordering scope,
ownership/failover, membership change, node loss, partition. Tests must use
independent nodes/processes; single-node tests do not satisfy this rule.
Single-node features must declare scope and must not claim cluster-safe.

**Test entrypoints.**

| Risk | Entry point | Kind |
|---|---|---|
| config-level cluster env | `test/lib/imboy_cluster_tests.erl` (env precedence, empty init) — **config only, not cross-node proof** | EUnit |
| Ra single-member checks | `test/acceptance/delivery/s2c/cross/s2c_backend_ra_checks.erl` (self-described single-member) | EUnit |
| three-node Ra quorum failover | imboy-journal repo `imboy_journal_cluster_mode_tests` (leader moved, hard-stop remote leader, re-election, exact rev1 recovery; stale put prevented) — ledger key `pg30_channel_audience_three_node_failover_20261212`, status `REAL_RA_QUORUM_PASS_FINAL_PENDING` | Journal-repo lane test |
| shared cluster readiness | ledger keys `pg30_shared_cluster_readiness_and_rtc_retest_20261213` (staged 3-node cold boot 200 `/readyz`, cross-WS RTC switch during stop, ≥2.158s floor), `pg30_rtc_remote_issuer_during_outage_20261213` (remote-issuer RPC during outage) | candidate-bound receipts |

**Status.** PARTIAL (weakest of the five). **Gaps:** no imboy-repo CI job
exercises multi-node behaviour; the strongest quorum evidence lives in
imboy-journal and is self-marked `FINAL_PENDING`; concurrent all-node cold
bootstrap is explicitly `not proven`
(ledger `pg30_shared_ra_readiness_recheck_20261213`).

## BE-06 — Authorization fail-closed negatives

**Requirement (PRD.md:332).** Missing identity, expired/revoked permissions,
authorization backend failure, malformed scope, tenant/org mismatch, policy
version mismatch must deny sensitive operations; HTTP and WebSocket/action
entry points both; rejected requests produce no side effects; fail-open
requires an explicit narrow product/security decision, default deny.

**Test entrypoints.**

| Risk | Entry point | Kind |
|---|---|---|
| unified six-class negative matrix | `test/api/be06_authorization_negative_matrix_tests.erl` — table-driven rows over {HTTP middleware `auth_middleware_api_v1:execute/2` → real `auth_ds:condition/do_authorization/verify_token`; WS handshake `websocket_ds:auth/4`; WS journal actions `msg_journal_c2g_action` (session gate + lease proof + Journal authority); WS c2g membership/ownership gates `msg_c2g_logic`; e2ee membership gates `e2ee_logic`} × states {missing identity, expired 705, malformed 706, wrong purpose 901, device/session revoked 401, member revoked → `actor_denied`, auth-context uid mismatch, actor mismatch, member-version mismatch → `member_generation_mismatch`, authority backend down → 503 fail-closed, non-member, ownership mismatch}; every row asserts the deny **and** zero write side effects via mocked DS/Repo (`meck:num_calls == 0`); a coverage-guard test fails the build on any missing (entry, state) row | EUnit (per-PR CI, no PG) |
| broad negative corpus | 157 test files match unauthorized/forbidden (`git grep -il` on main); representative: `test/api/group_send_permission_tests.erl`, `test/api/e2ee_claimant_scope_drift_tests.erl`, `test/adm/adm_acl_tests.erl`, `test/api/enterprise_channel_write_http_checks.erl` | EUnit |
| authorization under outage | `test/logic/msg_journal_auth_lease_tests.erl` (lease expiry, stop-DB denial) | EUnit |
| lane negatives | ledger keys `pg30_rtc_reconnect_revocation_expiry_negatives_20261213` (`PASS_RTC_RECONNECT_REVOKED_AND_EXPIRED_DENIED`), `pg30_cs_real_native_identity_unowned_denial_20261213` (`SCOPED_REAL_AUTH_PASS`), RTC cold-call fail-closed | candidate-bound receipts |
| E2EE gate | `Makefile` `e2ee-verify` target + `backend-ci.yml` job `e2ee-verify` (blocking; cancelled test = failure, skip demotion forbidden) | blocking CI |

**Status.** PARTIAL (strong). **Honest notes:** R1–R8 in the PG30 windows are
data-reconciliation checks, not authorization checks
(`t10_formal_window_r4_result.reconcile_R1_R8`). A documented
evidence-backed fallback path exists (rbac profile error + sidebar role
template hit → allow, marked "fail-open" in imboyadmin
`useAdminPermission.rbac404.test.tsx`) — it is a deliberate narrow
carve-out, not an unconditional fail-open, but it must stay listed.
**Gap (updated 2026-12-14):** the former "no unified matrix over the six
PRD negative classes" gap is closed for the native human lanes: missing
identity / expired / malformed-scope (706 shape) / revoked (device,
session, member) / authorization backend failure (503 fail-closed) /
tenant-user mismatch (auth-context mismatch, non-member, ownership) /
policy-version mismatch (`member_generation_mismatch`) are each mapped to
executable rows in `be06_authorization_negative_matrix_tests.erl`, both
HTTP and WebSocket entry points, with zero-side-effect assertions, in
per-PR blocking CI. BE-06 stays PARTIAL (not EVIDENCED) because the
matrix does not yet span the adm (`adm_auth_middleware`) and enterprise
(`enterprise_internal_middleware`, HMAC credential) chains — those keep
their dedicated suites but are outside this unified matrix; the admin
console's rbac fail-open carve-out remains a deliberate, listed
exception.

## BE-07 — SQL migration upgrade/recovery

**Requirement (PRD.md:338).** Clean install, supported historical upgrade,
repeated application/idempotency, lock contention, interrupted transaction,
post-failure recovery on real PostgreSQL; down migrations only when rollback
is safe; irreversible migrations need explicit recovery contract + operator
preflight; no fabricated reversible down scripts; mocks/static checks are
auxiliary only.

**Test entrypoints.**

| Risk | Entry point | Kind |
|---|---|---|
| static file gate (ADR-0002) | `scripts/checks/operations/check_migrations.sh`; `quality.yml` job `migrations` (blocking) | blocking CI |
| real-DB apply-to-head | `scripts/ops/migration/drill_migrate.escript`; used by `backend-ci.yml` `e2ee-verify`, `nightly.yml` `full-eunit` + `pg-behavior-harnesses` | CI on real PG18 |
| strict roundtrip receipts | ledger keys `pg30_strict_migrations_329_373_20261213` (329→332→373→373→332→373, dirty=false each step, 44 history rows), `pg30_strict_migrations_321_332` (321↔332 roundtrip incl. 322), `pg30_migration_373_collision_and_widget_qualification_20261213` (54 up/down pairs 320–373, no duplicates) | candidate-bound receipts |
| rollback fencing | ledger keys `pg30_migration_329_rollback_guard` (down locks both durable rejoin relations; active intents block before drops), `pg30_cs_366_owned_downgrade_denied_20261213` (real psql downgrade denied with owned sessions) | candidate-bound receipts |
| PG image upgrade runbook | `scripts/ops/database/pg18_directory_swap_upgrade.sh` (Pro01-proven; ~2min stop; 7-day rollback anchor) | ops runbook |

**Status.** PARTIAL (strong). **Gaps (self-recorded in the receipts):**
"production migration timing and post-activation rollback not asserted";
historical-upgrade and interrupted-transaction drills are lane receipts, not
CI jobs; operator preflight rehearsed read-only, no actual cutback drill.

---

## How this map stays truthful

- Every receipt citation is a ledger key in `docs/engineering/pg30-status.json`
  at the bound candidate — re-verify against `origin/main` before quoting.
- Statuses may only move forward with a new candidate-bound receipt plus a
  CI entrypoint that runs without manual steps; lane prose alone never
  promotes a rule (mirrors the reliability-contract gate's PASS requirements).
- The umbrella (#188) remains open until BE-01/05 close their matrix gaps and
  BE-04/BE-07 close their CI-entrypoint gaps.
