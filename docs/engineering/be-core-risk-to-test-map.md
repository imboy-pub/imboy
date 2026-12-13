# BE-CORE-RELIABILITY risk-to-test map

Umbrella: [imboy#188](https://github.com/imboy-pub/imboy/issues/188)
(BE-01/04/05/06/07). Normative requirements:
[Engineering Rules V2 PRD](../design/engineering-rules-v2/PRD.md)
(BE-01 @ PRD.md:255, BE-04 @ :319, BE-05 @ :326, BE-06 @ :332, BE-07 @ :338).

Boundary: BE-02 (four-direction message contracts) and BE-03 (message state
machines) belong to BE-MSG-RELIABILITY (#221–#224, closed 2026-12-13/14 with
the PG30 closeout) and are intentionally out of this map.

Candidate binding: Backend `origin/main = 44c5df68e` (2026-12-14). Evidence
keys cited below live in `docs/engineering/pg30-status.json` on that SHA.
Statuses are honest per the PRD: `EVIDENCED` (implementation + blocking CI +
negative cases), `PARTIAL` (real coverage with named gaps), `NOT_RUN`,
`BLOCKED`. Nothing on this map may be promoted to `EVIDENCED` by lane prose
alone.

| Rule | Status | Blocking gap (summary) |
|---|---|---|
| BE-01 OTP lifecycle | PARTIAL | no per-process restart-intensity / shutdown-timeout / dependency-unavailable matrix |
| BE-04 PG outage/degraded | PARTIAL | real-stop drills are lane evidence (manual/native), no PR-path CI job |
| BE-05 multi-node | PARTIAL | no imboy-repo CI multi-node job; strongest quorum evidence lives in imboy-journal and is `FINAL_PENDING` |
| BE-06 authorization fail-closed | PARTIAL | no unified negative-class matrix; R1–R8 are reconciliation checks, not authorization checks |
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
| real node lifecycle (strongest anchor) | `test/lib/imboy_real_lifecycle_tests.erl` (peer BEAM + real migrations + real SERVER_ACK + OS SIGTERM; no process/port residue; no re-consume after restart) — skips without `T02_REAL_PG_*` | EUnit (env-gated) |
| worker contract | `test/lib/qr_login_cleanup_worker_tests.erl` | EUnit |
| CI | `backend-ci.yml` jobs `compile` (OTP 29.2+28 dual build gate), `debian-core`; `nightly.yml` `full-eunit` | blocking CI |

**Evidence and status.** The anchors above are merged and run in CI
(PARTIAL positive). OTP 29.2 upgrade lane
(`docs/plans/2026-12-10-imboy-otp-29-2-upgrade-v1.md`, §14) adds host-level
upgrade evidence: production node untouched during cutover, dual compile
gates — that is runtime observation, **not** BE-01 lifecycle testing.

**Gaps.** No unified per-process matrix for restart intensity values,
shutdown timeout vs in-flight work, duplicate registration, and
dependency-unavailable behaviour (`NO_EVIDENCE_FOUND` for a BE-01 supervision
matrix). Late-write/session-generation guards exist on the client side but
not as a server-side per-process assertion set.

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
| broad negative corpus | 157 test files match unauthorized/forbidden (`git grep -il` on main); representative: `test/api/group_send_permission_tests.erl`, `test/api/e2ee_claimant_scope_drift_tests.erl`, `test/adm/adm_acl_tests.erl`, `test/api/enterprise_channel_write_http_checks.erl` | EUnit |
| authorization under outage | `test/logic/msg_journal_auth_lease_tests.erl` (lease expiry, stop-DB denial) | EUnit |
| lane negatives | ledger keys `pg30_rtc_reconnect_revocation_expiry_negatives_20261213` (`PASS_RTC_RECONNECT_REVOKED_AND_EXPIRED_DENIED`), `pg30_cs_real_native_identity_unowned_denial_20261213` (`SCOPED_REAL_AUTH_PASS`), RTC cold-call fail-closed | candidate-bound receipts |
| E2EE gate | `Makefile` `e2ee-verify` target + `backend-ci.yml` job `e2ee-verify` (blocking; cancelled test = failure, skip demotion forbidden) | blocking CI |

**Status.** PARTIAL. **Honest notes:** R1–R8 in the PG30 windows are
data-reconciliation checks, not authorization checks
(`t10_formal_window_r4_result.reconcile_R1_R8`). A documented
evidence-backed fallback path exists (rbac profile error + sidebar role
template hit → allow, marked "fail-open" in imboyadmin
`useAdminPermission.rbac404.test.tsx`) — it is a deliberate narrow
carve-out, not an unconditional fail-open, but it must stay listed.
**Gap:** no unified matrix over the six PRD negative classes (missing
identity / malformed scope / tenant mismatch / policy-version mismatch have
no per-class mapping).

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
