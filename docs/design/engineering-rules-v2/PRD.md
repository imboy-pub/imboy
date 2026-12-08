# IMBoy Engineering Rules V2 — PRD

- Status: Proposed; documentation and execution plan only
- Date: 2026-12-08
- Owner: IMBoy engineering governance
- Repositories: `imboy`, `imboy-flutter`, `imboy-admin-frontend`
- Related baseline: three-repository 1200 production / 2000 test changed-file ratchet; Backend Rule Registry; Admin module-boundary gate

## 1. Executive decision

Engineering Rules V2 turns the current collection of repository conventions and CI checks into a traceable engineering control system.

The goal is not to maximize rule count or make every recommendation a blocking CI job. The goal is that each important rule has:
1. one authoritative source;
2. an explicit owner, scope, priority and rationale;
3. a truthful enforcement status;
4. a deterministic validation entrypoint where automation is practical;
5. positive and negative evidence;
6. an exception lifecycle that cannot silently become permanent;
7. a clear relationship to existing checks, avoiding duplicate gates.

This PRD is a plan, not evidence that every listed rule is already implemented. Existing checks are reused. No production behavior, thresholds, test coverage, dependency or security policy is changed by this document alone.

## 2. Non-goals and guardrails

- Do not copy the same normative rule into three repositories. Cross-repository policy has one canonical definition; each repository owns its implementation adapter and local detail.
- Do not convert every guideline into a blocking check. Use `ci_blocking`, `review_required`, `local_advisory`, `planned`, or `retired` honestly.
- Do not lower coverage, relax a gate, regenerate a baseline, suppress a security finding, or broaden an exception merely to obtain green CI.
- Do not require every Erlang module to have a process lifecycle test; apply lifecycle requirements to OTP processes/behaviours and their supervision contracts.
- Do not require a down migration to reverse an inherently destructive operation when reversal is impossible. Require an explicit irreversible-migration contract, backup/recovery plan and fail-safe deployment procedure instead.
- Do not claim the Journal design contract is runtime implementation. Journal-backed acceptance, projection, delivery and outage behavior remain gated by executable integration evidence.
- Do not treat CI path existence or a green unrelated job as proof of semantic coverage.
- Preserve the shared file-size policy: production 1200 lines, tests 2000 lines; changed-file ratchet semantics remain unchanged.

## 3. Rule record schema

Every rule record must contain:

| Field | Requirement |
|---|---|
| Rule ID | Stable unique ID, never reused after retirement |
| Title | Short normative statement |
| Priority | P0 / P1 / P2 |
| Owner | One accountable role/team |
| Authority | One canonical source document or manifest |
| Scope | Repositories, paths, components, events or workflows covered |
| Problem/value | Risk addressed and why the rule is worth its cost |
| Enforcement | Exact status and whether blocking |
| Entry point | Actual command and workflow/job/step, if automated |
| Tests | Positive and negative cases |
| Evidence | Current run/receipt or explicit NOT RUN |
| Exceptions | Exact scope, reason, compensating control, owner and expiry/review trigger |
| Review trigger | Conditions requiring re-audit |

The Backend Rule Registry remains the cross-repository index and governance catalogue. It must not become a second copy of each technical specification. Repository-specific technical contracts remain in their owning repositories and are linked by the registry.

## 4. NEW-01 to NEW-12 — cross-repository governance

### NEW-01 — One authoritative source per rule (P0)

Problem/value: prevent duplicate, contradictory normative definitions.

Requirements:
- Every rule ID maps to exactly one authority.
- Other documents link to the authority and may describe local implementation, not redefine the normative contract.
- Registry entries include owner, scope, priority, status and implementation evidence.
- Duplicate IDs, missing sources and conflicting duplicate thresholds fail registry validation.

Reuse: `docs/reference/engineering/rule-registry.yml`, `rule-governance.md`, `check_rule_registry.py`.

Acceptance:
- Registry validator tests duplicate IDs, missing source, duplicate authority and conflicting threshold fixtures.
- Cross-repository source references are checked against pinned/current repository SHAs.
- Human-readable rule inventory links to one source for every ID.

### NEW-02 — Document automation truthfully (P0)

Problem/value: stop manual recommendations being misrepresented as CI-enforced gates.

Requirements:
- Every rule states one of `ci_blocking`, `review_required`, `local_advisory`, `planned`, `retired`.
- `ci_blocking` must map to a real workflow/job/step and command or an explicitly documented platform-native check.
- `planned` cannot be described as active; `review_required` cannot be called an automated gate.
- Evidence must identify the checked commit SHA and run.

Acceptance:
- Registry schema rejects unknown/missing enforcement levels.
- Validator rejects a blocking rule with no valid enforcement mapping.
- Quarterly audit compares registry mapping with live workflows and recent runs.

### NEW-03 — New rules justify value and scope (P0)

Problem/value: prevent rule sprawl and costly low-signal checks.

Requirements:
- Proposal states failure mode, expected risk reduction, applicability, false-positive risk, execution cost, owner and alternative existing checks.
- State whether it duplicates or extends an existing rule.
- New blocking checks require an explicit rollout and rollback plan.

Acceptance:
- PR template/checklist requires the fields for rule additions.
- Rule registry schema stores a short rationale and scope reference.
- Review rejects a rule whose value cannot be distinguished from an existing gate.

### NEW-04 — Rule and checker change together (P0)

Problem/value: prevent documentation/CI drift.

Requirements:
- A normative change to an automatable rule updates its checker, positive/negative tests, workflow mapping and registry in the same logical PR or a clearly linked atomic PR set.
- Threshold changes show before/after impact and changed-file inventory.
- If the checker cannot be updated in the same change, status must be downgraded to `review_required` or `planned` until implementation lands; do not leave a false blocking claim.

Acceptance:
- Registry tests validate referenced checker and workflow existence.
- Checker tests prove both rejection and acceptance.
- A review checklist verifies semantic behavior, not only path existence.

### NEW-05 — Exceptions have lifecycle (P0)

Problem/value: prevent permanent broad exemptions.

Requirements:
- Exception fields: exact file/module/API/event scope, rule ID, reason, compensating control, approver/owner, creation date, expiry date or objective review trigger, issue/PR.
- Wildcard repository-wide or broad-domain exceptions are prohibited unless separately approved as a temporary migration boundary.
- Expired exceptions fail CI; stale exceptions fail CI; exception removal is required when the violation disappears.

Reuse: `convention-exceptions.md`, Admin module-boundary manifest's exact importer/specifier/kind exceptions.

Acceptance:
- Schema and negative tests for missing owner, reason, expiry/review trigger, broad scope and stale exception.
- Every existing exception is audited and migrated to the schema before the gate is blocking.

### NEW-06 — No silent bypass of mandatory quality gates (P0)

Problem/value: prevent false green.

Requirements:
- A required check may be skipped only for a declared, test-covered condition (e.g. path filter or non-applicable platform) and the skip reason must be visible.
- Missing workflow, missing job, cancelled, timed-out, neutral, skipped unexpectedly, empty scan or incomplete scan must not be interpreted as PASS.
- Do not use `continue-on-error`, `|| true`, broad `if: always()` masking, or shell fallbacks to hide mandatory gate failure.
- Manual rerun and approved emergency bypass must leave auditable actor/reason/expiry evidence and must not silently change branch protection.
- The policy does not prohibit legitimate non-blocking diagnostics; it requires explicit classification.

Acceptance:
- Static workflow audit catches common bypass patterns in required-gate jobs.
- Fixture tests cover skipped/cancelled/missing/failed/incomplete outcomes.
- A synthetic negative workflow proves required-check aggregation fails closed.
- Branch protection/ruleset required-check configuration is periodically exported and compared with the registry.

### NEW-07 — Do not reduce test assurance to pass CI (P0)

Problem/value: prevent test deletion, weakening assertions or lowering coverage thresholds to manufacture green builds.

Requirements:
- No removal/skip/weakening of a test or coverage threshold solely to pass CI.
- Test changes must preserve or strengthen the business assertion; replacement tests must be equivalent or stronger.
- Coverage thresholds are not automatically increased for unrelated changes, but cannot be reduced without an approved risk decision and recorded rationale.
- For touched critical code, use changed-code coverage or explicit risk-based test evidence where supported; do not impose a noisy whole-repository percentage gate without validating its stability.
- Intentional test quarantine requires issue, owner, reason, expiry and a visible CI report; expired quarantine fails.

Acceptance:
- Coverage gate records baseline/threshold and blocks unapproved decreases.
- Test quarantine registry is machine-validated.
- PR review checklist requires reason and replacement/equivalent evidence for deleted or skipped tests.
- Negative tests prove threshold reduction and expired quarantine are rejected.

### NEW-08 — Ratchet baselines require evidence and approval (P0)

Problem/value: stop technical debt being silently accepted as the new normal.

Requirements:
- Baseline update requires before/after diff, affected fingerprints/files, reason, linked issue, owner and explicit reviewer approval. The record binds the PR base commit SHA plus each exact baseline file's Git blob SHA at base and head; it must not self-reference the PR head commit because the record is stored in that commit.
- Baseline generation must be deterministic and use pinned toolchain/command.
- A baseline update cannot be bundled with unrelated feature changes.
- CI must reject unexplained mass baseline growth, empty/missing baseline, malformed fingerprints or a baseline regenerated from an incomplete scan.
- Existing ratchets retain their own source-specific semantics; do not merge unlike analyzer/file-size/security baselines into one generic file.

Acceptance:
- Each baseline updater has a dry-run/diff mode and machine-readable summary.
- Negative tests cover missing evidence, increased debt, incomplete scan and toolchain drift.
- Protected CODEOWNERS/review policy is considered for baseline files.

### NEW-09 — Shared API contract changes require cross-repository validation (P0)

Problem/value: prevent Backend/App/Admin contract drift.

Requirements:
- Changes to OpenAPI, Proto, error codes, message envelope, identifiers, timestamps, pagination, auth and shared event schemas trigger impacted repository checks.
- Contract changes identify producers, consumers, compatibility direction and rollout order.
- Generated clients/schemas are regenerated from their declared source; consumer compatibility tests run against the same candidate contract.
- If a consumer is intentionally not built in the PR, record a linked compatibility receipt and exact source SHA; never infer compatibility from source file existence.

Reuse: existing Backend API Contract Gate, Flutter contract checks, Admin contract/quality checks and cross-repository CI source-lock mechanism.

Acceptance:
- Change-impact map is machine-readable.
- Positive and negative compatibility fixtures cover old/new producer-consumer combinations.
- Required impacted checks are visible on the originating PR.

### NEW-10 — Generated code has provenance and drift checks (P1)

Problem/value: prevent hand-edited generated files and stale generated artifacts.

Requirements:
- Every generated output identifies its source schema/template/generator and regeneration command.
- CI regenerates or runs deterministic `--check` and fails on drift.
- Generated files are edited only through their source inputs except for documented emergency/vendor cases.
- Generator version and inputs are pinned or recorded.

Reuse: Flutter SQLite migration generated outputs, Proto/API generated contracts, Backend generated feature artifacts, Admin generated feature composition and license inventory where applicable.

Acceptance:
- Inventory of generated file families and source-of-truth pairs.
- CI drift checks for each high-risk family.
- Tests prove deliberate generated-output mutation is detected.

### NEW-11 — New dependencies justify necessity and license (P1)

Problem/value: prevent dependency bloat, license incompatibility and supply-chain risk.

Requirements:
- New direct/transitive dependency changes state purpose, why existing platform capability is insufficient, maintenance health, license/SPDX, runtime/build scope, security impact and bundle/size impact where relevant.
- License policy is explicit per repository and supports approved, review-required and prohibited licenses.
- Security scanning and lockfile integrity remain independent mandatory controls.
- Dependency removal/upgrade is not exempt from compatibility and license inventory checks.

Acceptance:
- PR dependency-change summary is generated from lockfile diff.
- License inventory check is deterministic and blocks unknown/unapproved licenses according to the approved policy.
- New dependency review metadata is recorded in PR or machine-readable inventory.
- No dependency is accepted solely because a scanner reports no CVE.

### NEW-12 — Agents use approved validation entrypoints and resource classes (P1)

Problem/value: prevent unsafe commands, shared database collisions and misleading test results in multi-agent execution.

Requirements:
- Each repository documents canonical validation entrypoints, required prerequisites, resource class, concurrency policy and cleanup contract.
- Agents must not invent substitute commands or use a weaker command while reporting the canonical gate as passed.
- Shared resources (PostgreSQL schemas, BEAM node names/cookies, ports, SQLite files, simulator/device, build directories, browser profiles) must be isolated or serialized.
- Test results record exact command, exit code, commit SHA, environment/toolchain and evidence path.
- Destructive tests require explicit target identity, safe fixture, cleanup and dry-run where applicable.

Reuse: Backend `AGENTS.md` test cadence/resource rules; Flutter CI/test ownership and SQLite gate; Admin `bun test --isolate` and Playwright entrypoints.

Acceptance:
- A versioned validation-entrypoint manifest is introduced per repository or a shared schema with per-repository files.
- CI validates every declared command exists.
- Negative tests reject unknown entrypoints and unsafe resource concurrency declarations.
- Agent task plans cite the manifest entrypoint and resource class.

## 5. Backend-specific rules

### BE-01 — OTP process lifecycle and supervision (P0)

Applies only to OTP processes/behaviours (gen_server, gen_statem, supervisors, workers, listeners), not pure Erlang modules.

Required tests, as applicable:
- normal start/stop and child restart policy;
- abnormal exit and restart intensity;
- terminate/cleanup and resource release;
- state recovery or explicit state loss semantics;
- shutdown timeout and in-flight work behavior;
- duplicate registration/worker startup and dependency unavailable behavior.

Do not assert terminate/2 is called for brutal kill. Test supervisor guarantees and externally observable cleanup.

### BE-02 — Four message-direction reliability contracts (P0, independent quality gate)

The four contracts are separate because producer, authority, acknowledgement and retry semantics differ. Do not assume every C2S/S2C event is a durable chat message; classify each action by server-side durability policy.

| Contract | Direction | Required assertions |
|---|---|---|
| MSG-C2C | Client → Client | stable message/idempotency key; durable acceptance ACK; duplicate retry returns original identity/sequence; recipient/device delivery dedup; ordered conversation sequence; offline replay |
| MSG-C2G | Client → Group | authenticated membership/permission at acceptance; stable dedup key; one logical group event; per-conversation/group ordering contract; fan-out retry idempotency; offline/device replay |
| MSG-S2C | Server → Client | server-origin identity and allowlisted action; durable vs ephemeral classification; stable event/delivery key where durable; ACK/retry semantics; device targeting; replay/expiry semantics |
| MSG-C2S | Client → Server | authenticated sender/device; action allowlist and authorization; request idempotency for side-effecting actions; explicit response/ACK semantics; duplicate request must not repeat side effects |

Every contract must define:
- identity/idempotency key and deduplication scope;
- authoritative acceptance point and what ACK proves;
- sequence/order scope (global, conversation, group, per-device, or none);
- retry policy, max attempts/backoff and unknown-outcome behavior;
- persistence and offline replay behavior;
- authorization point and revocation semantics;
- terminal states and legal transitions;
- crash/restart and duplicate/replay behavior;
- metrics/logging that do not expose plaintext or secrets.

Mandatory fault matrix per applicable contract:
1. normal path;
2. same request/message repeated;
3. ACK lost after acceptance;
4. timeout with unknown commit outcome;
5. process crash before/after durable commit;
6. recipient offline and reconnect;
7. concurrent sends and deterministic ordering assertion;
8. storage unavailable / recovery;
9. authorization revoked or stale;
10. multi-device and multi-node where supported.

Independent quality gate:
- named workflow job, separate from generic unit-test pass;
- test manifest maps each contract assertion to an executable test;
- missing/blocked prerequisites report BLOCKED, never PASS;
- tests run against real PostgreSQL/Journal/cluster infrastructure where the claim requires it;
- feature remains disabled/not production-claimed until required evidence is complete.

Important boundary: current Journal integration documents are design contracts unless a runnable implementation and real fault evidence prove otherwise. Do not use Journal design text as evidence that PG-outage acceptance is implemented.

### BE-03 — Message state machine tests (P0)

- Define state graph and legal transitions per message/delivery/action state.
- Test every legal transition, rejected illegal transition, duplicate transition, timeout and recovery.
- Assert persisted state and externally observable effects, not only helper return values.
- Keep C2C/C2G/S2C/C2S state machines separate where semantics differ.

### BE-04 — Database unavailable/degraded behavior (P0)

- For each core capability, specify which operations continue, degrade or fail closed when PostgreSQL is unavailable.
- Test outage duration and recovery, bounded queues, backpressure, replay, duplicate suppression and data reconciliation.
- Authorization-dependent operations fail closed when authoritative authorization or a valid bounded lease is unavailable.
- Do not generalize C2C Journal goals to all message classes without a separate contract.

### BE-05 — Multi-node behavior (P0 for features claiming cluster support)

- Cross-node routing, duplicate suppression, ordering scope, ownership/failover, membership changes, node loss and network partition.
- Tests must use separate nodes/processes and prove cross-node execution; a single-node test cannot satisfy this rule.
- Features explicitly single-node must declare that scope and must not be described as cluster-safe.

### BE-06 — Authorization fail-closed (P0)

- Missing identity, stale/revoked permission, authorization backend failure, malformed scope, tenant/org mismatch and policy version mismatch must deny sensitive operations.
- Test both HTTP and WebSocket/action entrypoints and ensure denied requests cause no side effect.
- Fail-open behavior requires an explicit narrowly scoped product/security decision; default is deny.

### BE-07 — SQL migration upgrade/recovery (P0)

- Test clean install, supported historical upgrade, repeated application/idempotency, lock contention, interrupted transaction and post-failure recovery.
- Test down migration when reversal is safe and supported.
- For irreversible/data-loss migrations, require explicit irreversible marker, backup/restore plan, preflight invariant, operator confirmation and recovery rehearsal; do not fabricate a reversible down script.
- Use real PostgreSQL for database semantics; mocks/static SQL inspection are supplementary only.

## 6. Flutter-specific rules

### APP-01 — Provider lifecycle and resource release (P1)

- Provider/notifier lifecycle tests for subscriptions, timers, streams, controllers, sockets, DB handles and account/session-scoped resources.
- Assert dispose/close/cancel behavior and no late writes after account/session generation changes.
- Reuse Riverpod lifecycle analyzer and current fingerprint ratchet; add runtime tests for resource-bearing providers.

### APP-02 — WebSocket reconnect idempotency (P0 for messaging path)

- Reconnect must not duplicate listeners/subscriptions or create parallel active sessions.
- Test disconnect/reconnect, auth refresh, account switch, stale callback, pending ACK and in-flight retry.
- Assert one logical subscription and one logical side effect after repeated reconnect attempts.

### APP-03 — Local DB migration compatibility (P0)

- Keep typed migration manifest as sole source.
- Test supported old-version snapshots, upgrade, failure rollback, reopen, data preservation and downgrade/unsupported-version explicit failure.
- Generated SQL/embedded outputs must pass drift check.

### APP-04 — E2EE cross-device compatibility (P0 security)

- Real protocol interoperability across supported device/platform combinations.
- Test key identity, session establishment, rotation, replay, duplicate, device removal/revocation, backup/recovery and malformed ciphertext.
- No plaintext logging or test fixture secrets.
- Separate cryptographic correctness from UI success.

### APP-05 — Attachment URL reauthorization (P1 security)

- Cache hit must not bypass current authorization, expiry or account ownership.
- Test URL expiry/refresh, token refresh, permission revocation, account switch, environment/endpoint change and offline cache behavior.
- Cache bytes may persist only within documented ownership policy; access URLs/tokens must be revalidated before use.

### APP-06 — Page/state recovery (P1)

- Test loading/error/empty/partial states, route re-entry, app background/foreground, stale async response, account switch and retry.
- No unhandled async exception may leave an unrecoverable blank page.
- Recovery must preserve or intentionally discard state according to an explicit contract.

### APP-07 — Interactive UI Semantics (P1)

- Interactive controls expose role, label, value/state and action semantics.
- Tap targets and keyboard/focus behavior are tested for critical workflows.
- Add semantics tests for shared controls and critical screens; do not require every decorative widget to expose a semantic node.
- Accessibility automation claims must use a real accessibility bridge, not Flutter Key alone.

### APP-08 — Offline message recovery (P0 for messaging)

- Test local pending/outbox persistence, cursor advancement only after durable local commit, duplicate replay, pagination gaps, process kill/restart, reconnect and multi-account isolation.
- Assert no cursor skip and no duplicate logical message after recovery.

## 7. Admin-specific rules

### ADM-01 — Module public API boundaries (P0)

Status: implemented on current main by TypeScript Compiler API audit, machine-readable manifest, exact exceptions, negative tests and Quality Gate. Maintain the existing gate; do not recreate it.

Required ongoing checks:
- new modules must register public entrypoints;
- same-module internal imports remain legal;
- cross-module deep imports fail unless exact, current exception;
- unresolved imports/incomplete scans fail closed;
- stale exceptions/baselines fail.

### ADM-02 — Unified form validation (P1)

- Define schema/type and server validation relationship; client validation is usability, never authorization.
- Required/optional, format, length, range, cross-field and async validation behavior must be tested.
- Server remains authoritative; mismatch returns actionable field/form error.
- Reuse existing schema library and form components; do not introduce a second validation framework without justification.

### ADM-03 — Authorization fail-closed (P0)

- Unknown permission, loading permission state, failed permission fetch, expired session and missing resource scope deny sensitive UI actions.
- Hiding UI is not sufficient; server authorization remains authoritative.
- Test direct route navigation, forged client state, stale cache, batch actions and failure paths.
- No sensitive mutation is sent before authorization is resolved.

### ADM-04 — Destructive action confirmation (P1)

- Delete, revoke, ban, archive, dissolve, force-offline, credential rotation and bulk destructive operations require explicit confirmation appropriate to risk.
- Confirmation identifies target and consequence; destructive variant and in-flight duplicate-submit protection are required.
- Document exceptions for reversible/low-risk operations.
- Add static or component tests for shared destructive action patterns.

### ADM-05 — API request state completeness (P1)

- Async data surfaces represent loading, error, empty and success; stale-data/refetch behavior is explicit.
- Mutations expose pending, success and failure; duplicate submissions are prevented where unsafe.
- Reuse existing shared components/hooks; no universal wrapper that hides domain-specific states.

### ADM-06 — Big integer / TSID safe handling (P0)

- Never round-trip 64-bit identifiers through JS Number if outside safe integer range.
- Parse wire values losslessly, preserve canonical string/BigInt semantics, validate before route/query/mutation use.
- Test boundary values above Number.MAX_SAFE_INTEGER, malformed input, leading zeros/canonical form and serialization round-trip.
- Existing `safeParseBigIntJson` and TSID tests are reused and extended where gaps exist.

### ADM-07 — Table pagination/filter/sort contract (P1)

- Use shared DataTablePagination; filter/sort changes reset page to 1.
- Test empty result, last page shrink, page size change, stable sort, query race and URL/state synchronization where applicable.
- Prevent stale response overwriting newer filter state.

### ADM-08 — Critical E2E business-flow coverage (P0 for release-critical flows)

- Maintain a business-flow inventory with owner, risk, setup, oracle and E2E entrypoint.
- Prioritize authentication/authorization, organization/workspace access, user/role administration, message/customer-service operations, integration credentials/webhooks and destructive actions.
- E2E must assert user-visible outcome and backend state where feasible, not only page render.
- Missing external environment reports BLOCKED, not PASS; do not silently skip required production-like scenarios.

## 8. Implementation plan and sequencing

### Phase 0 — Inventory and mapping (no behavior changes)

- Export current rules from Backend Rule Registry, Flutter CLAUDE/quality docs, Admin AGENTS/DESIGN/manifest.
- Assign stable IDs and owners.
- Map existing CI jobs, commands, tests, baselines, exceptions and resource classes.
- Mark evidence as PASS / FAIL / BLOCKED / NOT RUN with commit SHA.
- Identify duplicates and authority conflicts before editing.

Exit: no claim of new enforcement; inventory reviewed and linked.

### Phase 1 — Governance foundation (P0)

Implement NEW-01..NEW-08 in Backend Rule Registry/governance and repository adapters:
- schema and validator upgrades;
- rule proposal template/checklist;
- exception lifecycle validation;
- required-gate skip/bypass audit;
- coverage/quarantine governance;
- baseline update evidence and approval;
- negative tests and CI integration.

NEW-09 reuses and extends existing cross-repository contract gates. NEW-10..NEW-12 are P1 follow-up work packages, with inventory and command/resource manifest design in this phase.

Exit: governance rules have executable validator tests and CI evidence; no existing gate is weakened.

### Phase 2 — Backend reliability (P0)

- BE-02 first: define C2C/C2G/S2C/C2S message contracts and action/durability inventory.
- BE-03 state machines.
- BE-01 OTP process lifecycle.
- BE-06 authorization.
- BE-04 PostgreSQL outage/degraded behavior.
- BE-05 multi-node.
- BE-07 migrations.

Dependency: do not claim outage or cluster reliability until actual runtime integration and fault tests exist. Keep Journal design/implementation status explicit.

Exit: each message contract has an independent evidence matrix and required CI gate; any unsupported contract is explicitly BLOCKED/NOT IMPLEMENTED, not green by omission.

### Phase 3 — Flutter reliability (P1 except messaging/E2EE P0)

- APP-03 migration and APP-04 E2EE first.
- APP-02 WebSocket reconnect and APP-08 offline recovery next.
- APP-01 provider lifecycle and APP-05 attachment reauthorization.
- APP-06 page recovery and APP-07 semantics.

Exit: tests are mapped to critical user journeys and actual platform capabilities.

### Phase 4 — Admin business safety (P1 except auth/TSID/release E2E P0)

- Preserve ADM-01 existing boundary gate.
- ADM-03 authorization and ADM-06 TSID safety first.
- ADM-02 form validation, ADM-04 destructive confirmation, ADM-05 API state, ADM-07 table behavior.
- ADM-08 critical E2E matrix.

Exit: security-sensitive flows and release-critical workflows have negative-path evidence.

### Phase 5 — Continuous health review

- Quarterly rule health report.
- Expired exceptions/quarantines fail.
- Revalidate workflow mappings, branch protection, owners and tool versions.
- Retire rules that no longer address a real risk.

## 9. Work packages / independent deliverables

| Package | Scope | Priority | Deliverable |
|---|---|---|---|
| GOV-V2 | NEW-01..NEW-08, extend NEW-09, plan NEW-10..NEW-12 | P0 | Governance schema/checkers/tests/registry PR |
| BE-MSG-RELIABILITY | BE-02/03 and four direction contracts | P0 | Message reliability contracts + independent quality gate |
| BE-CORE-RELIABILITY | BE-01/04/05/06/07 | P0 | OTP/auth/DB/cluster/migration evidence gates |
| APP-RELIABILITY | APP-01..08 | P0/P1 | Flutter reliability test matrix and targeted gates |
| ADMIN-SAFETY | ADM-02..08; preserve ADM-01 | P0/P1 | Admin safety and business-flow test matrix |

Each package is a separate PR or a clearly linked small PR series. No automatic merge. Avoid a single giant cross-repository PR.

## 10. Required delivery report

Every package reports:
- PR and commit SHA;
- changed rule IDs;
- authoritative source and registry entries;
- exact checker/test commands and exit codes;
- workflow/job links and conclusions;
- tests added, tests reused and assertions covered;
- PASS / FAIL / BLOCKED / NOT RUN per acceptance item;
- baseline/coverage/exception changes with before/after evidence;
- remaining risks and explicit non-claims.

## 11. Initial evidence inventory (2026-12-08)

Evidence found on current main during the initial audit:
- Backend: `docs/reference/engineering/rule-governance.md`, `rule-registry.yml`, `convention-exceptions.md`, `scripts/checks/docs/check_rule_registry.py`, Backend Quality Gate, API Contract Gate, migration testing guide and Journal integration contracts.
- Flutter: `CLAUDE.md`, `lib/service/CLAUDE.md`, `scripts/quality/README.md`, analyzer/file-size/Riverpod lifecycle ratchets, SQLite migration gate, offline recovery and message delivery tests, E2EE interoperability tests.
- Admin: `AGENTS.md`, `DESIGN.md`, bilingual CONTRIBUTING, module-boundary audit/manifest/checker/negative tests, Quality Gate, license inventory and Security Scan.
- Admin module-boundary issue #177 is implemented on main: `check:module-boundary` is part of `bun run check`; Quality Gate runs both the boundary checker and negative tests. Preserve it as an existing gate.

Known evidence gaps:
- NEW-06/07/08 are not yet uniformly machine-enforced across all three repositories.
- Four separate Backend message-direction contracts and their independent gate are not yet demonstrated as complete.
- Journal outage design is not proof of Journal runtime integration.
- Flutter and Admin domain-specific rules have mixed levels of existing implementation; each must be tested against the detailed acceptance criteria above before promotion to `ci_blocking`.

## 12. Approval and rollout

This PRD does not itself approve a blanket rollout of every P0/P1 rule as a blocking check. Each package must demonstrate deterministic semantics, valid negative tests, runtime cost and compatibility before promotion. Existing required checks remain unchanged unless a separately reviewed implementation PR updates them.
