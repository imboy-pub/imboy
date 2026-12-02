# IMBoy scripts/test layout governance execution plan

- Baseline: main at a9fe9a1c058490ac168c6295022f84816b1626a7 (2026-12-02)
- Execution branch: refactor/scripts-test-layout-20261202
- Scope: scripts inventory, test layout, callers, docs, CI and guardrails.
- This is a plan and audit record; it does not claim that files have already been moved or tests passed.

## Confirmed baseline facts

- Git tree is not truncated.
- scripts/ contains 461 tracked files, 146 directly under its root.
- scripts/INVENTORY.yml contains 460 entries: core=120, acceptance=258, optional=34, archived=48.
- Inventory dispositions currently contain keep=412 and archive=48; no move/merge/delete decisions have yet been encoded.
- The inventory omits at least one tracked file: scripts/test/fixtures/compose_manifest.json.
- scripts/smoke/ contains 10 tracked files.
- Root bench/ contains 6 tracked files.
- test/ already contains 1,609 tracked files and includes test/performance/ and test/stress/.

## Target ownership

- scripts/ops/: operational tooling, deployment, DB maintenance, backup/restore, diagnostics, scheduled tasks and production verification.
- scripts/dev/: local development setup, seed data, mocks and developer helpers.
- scripts/checks/: reusable static, architecture, contract, security, repository and release checks.
- scripts/ci/: CI-only orchestration.
- scripts/release/: release, delivery, SBOM and evidence tooling.
- scripts/lib/: internal shared implementation.
- scripts/registry/: inventory and registry schema.
- scripts/archive/: retired historical tooling, excluded from default flows.
- test/scripts/: tests for scripts and test harnesses.
- test/smoke/: local/development/integration smoke tests.
- test/bench/: manually invoked performance benchmarks and experiments.
- test/acceptance/: domain-oriented business, integration and E2E acceptance.
- test/performance/: framework-discovered performance regression suites.
- test/stress/: concurrency, endurance and stress suites.
- test/fixtures/: shared fixtures only; suite-specific fixtures stay with the suite.

## Explicit decisions

1. Move scripts/smoke/ to test/smoke/, classifying each file by domain.
2. Move root bench/ and manually invoked benchmark tools to test/bench/.
3. Keep EUnit performance regression suites in test/performance/; move only standalone benchmark runners out.
4. Keep stress suites in test/stress/.
5. Move scripts/test/ into the existing test/ hierarchy; eliminate duplicate test roots.
6. Production post-release verification that requires production credentials/network belongs in scripts/ops/verify/, not smoke.
7. Keep stable public operational entrypoints at scripts/ root only when compatibility or usability requires them; enforce a machine-checked allowlist.
8. Do not delete one-off migration, database, release or acceptance tooling solely because it has no static caller. Archive only after lifecycle and evidence review.

## Execution phases

1. Freeze baseline and produce per-file disposition inventory.
2. Map every script caller: Makefile, include/*.mk, workflows, Docker/Compose, deploy, cron, docs, shell sourcing, Python imports, Erlang/escript and fixture references.
3. Move files with Git history preserved and update every caller in the same change.
4. Update registry, scripts/test READMEs, root and nested AGENTS, CONTRIBUTING and active operational/testing docs.
5. Add dynamic root allowlist, registry completeness/path existence, archive isolation and active-reference checks.
6. Run syntax, formatter, targeted tests, smoke/acceptance, Make targets and full CI. Report PASS/FAIL/NOT RUN truthfully.
7. Open PR against main; do not merge.

## Safety constraints

- No business logic, schema, migration semantics, production defaults or operational behavior changes.
- No production DB/service execution and no real credentials.
- Preserve public entrypoints or add thin compatibility wrappers with removal criteria.
- Preserve historical evidence; do not rewrite historical docs as current instructions.
- Every deletion requires caller audit, replacement or explicit no-replacement rationale, risk and recovery note.
- No unexecuted test may be reported as PASS.


## Execution status (2026-12-02)

- [x] Confirmed the latest main baseline and full Git tree.
- [x] Created branch refactor/scripts-test-layout-20261202 from a9fe9a1c058490ac168c6295022f84816b1626a7.
- [x] Extended root AGENTS.md with mandatory script/test ownership, migration, deletion and validation rules.
- [x] Added scripts/AGENTS.md and test/AGENTS.md for nearest-scope Agent instructions.
- [x] Recorded this plan on the execution branch.
- [ ] Produce and review the complete per-file move/keep/archive/delete manifest.
- [ ] Move script/test assets and update all callers.
- [ ] Update registry, READMEs, active docs, CI and build/deploy references.
- [ ] Implement and execute the strengthened registry guardrails.
- [ ] Run targeted tests and complete CI in a real repository runtime.
- [ ] Open the final PR against main (do not merge).

### Current execution limitation

The GitHub connector can read and commit repository files, but this session does not provide a checked-out working tree or an executable shell/build runtime. The structural migration and its required test/CI verification must not be simulated with untested Git tree edits. No script files have been moved or deleted, and no test result is claimed. Continue this branch in a repository workspace with Erlang/OTP, GNU Make, Python, Bash and the project's required PostgreSQL test setup.
