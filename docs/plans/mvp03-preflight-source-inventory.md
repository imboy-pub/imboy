# MVP 0.3 Preflight Source Inventory

Generated: 2026-12-05
Target branch: integration/mvp03-preflight-20261205
Base main: 489f4573397ace883f179d00d315259b3325e496

## Scope: six source PRs

| PR | Head branch | Head SHA | Base branch | Commits | Changed files | Current CI / merge state |
|---|---|---|---|---:|---:|---|
| #128 | feat/message-journal-mvp-02 | ba9ce805a4628bbcd576577808fdaffd3d9474fe | main | 155 | 66 | mergeable=false; no current PR workflow runs |
| #140 | feat/mvp03-projector-supervision-v7 | 6a82b156ceecc54fb168c0d44baa9b6cc919a412 | feat/message-journal-mvp-02 | 3 | 5 | Widget + Quality pass; Backend CI fails |
| #161 | feat/mvp03-journal-projector-c2c-lease | 2dd327b68aafdfd2b8c779c0a06fd90eb1eced1f | main | 6 | 56 | mergeable=false; no current PR workflow runs |
| #162 | feat/mvp03-journal-c2c-cutover | 6ee1498a08595988608c2009552b9ad55f8d163d | feat/mvp03-c2c-lease-prefetch-v2 | 10 | 7 | mergeable=false; no current PR workflow runs |
| #164 | feat/mvp03-journal-mainline-integration | 37422eea8a8a213913a5dff9cee67219b14da102 | main (PR base SHA 805a8fcedbd91e267528b4a2af09096b87014e32) | 3 | 56 | API Contract, Quality, Backend CI fail |
| #165 | feat/mvp03-journal-c2c-route-mainline | d2d14d22be61b2d04134d3ff1d0d4a11a5977912 | feat/mvp03-journal-mainline-integration | 3 | 5 | mergeable=false; no current PR workflow runs |

## Integration decisions

1. Do not merge any of the six PRs wholesale.
2. #164 is the Foundation source candidate; #165 is the C2C source candidate layered on #164.
3. #161 overlaps #164's 56-file footprint. Extract only independently verified deltas; do not merge both complete PRs.
4. #162 overlaps the #164/#165 C2C work. Review its unique tests/behavior and prefer the newer #165 implementation where semantically equivalent.
5. #140 overlaps four of #164's five changed paths. Review its distinct test/common/eunit_runner.erl change and port only if still required.
6. #128 is a 155-commit historical source, not a wholesale integration candidate. Its changes must be compared against current main and the newer Foundation/C2C candidates; already-present changes are not re-applied.
7. Current main changed after #164's recorded base, including .github/workflows/backend-ci.yml. Preserve current-main changes when reconciling workflow files.
8. No feature flags are to be introduced. Resolve old feature-flag designs in favor of the agreed zero-feature-flag, OTP lifecycle, explicit per-conversation ownership architecture.

## CI blockers requiring source-level fixes

- #164: API Contract Gate failure.
- #164: Quality Gate Elvis findings in src/msg_journal_writer.erl and src/repo/organization_resource_access_repo.erl.
- #164: Backend CI EUnit runner cannot load msg_journal_ws_session_tests; 97 tests passed before cancellation.
- #164: DCO missing Signed-off-by on three commits. Only original commit authors may provide valid attestations; do not forge DCO.
- #140: Backend CI failure must be inspected separately.

## Branch cleanup policy

Do not delete source branches until every needed commit has been represented in the integration branch or main and verified. Preserve source HEAD SHAs in this inventory. Final desired remote branches: main and integration/mvp03-preflight-20261205 only.

## Execution limitation

This inventory records the verified remote state; it does not claim the PR code has already been integrated or that CI has passed. Full compile/EUnit/Dialyzer and multi-file conflict resolution require a local Git worktree.
