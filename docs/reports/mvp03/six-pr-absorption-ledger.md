# Six-PR absorption ledger

Target: `integration/mvp03-preflight-20261205` / PR #167
Base: Backend `main` at `489f4573397ace883f179d00d315259b3325e496`
Latest audited integration commit: `82196efe8859c98bd3bd1a8281f497583739da17`

## Scope

Source PRs: #128, #140, #161, #162, #164, #165.

The goal is to retain all useful behavior while preserving newer mainline CI/Release work and removing the retired Journal multi-feature-flag rollout design. A source commit is not required to remain in Git ancestry if its behavior is included by a later canonical implementation, already exists in main, or is intentionally superseded with a recorded reason.

## Source inventory

| Source PR | Commit count | Changed paths | Canonical treatment |
|---|---:|---:|---|
| #128 | 155 | 66 | Historical feature stream; retain useful Journal, projector, C2C, recovery, offline catch-up, session lease and tests; do not import its entire history wholesale |
| #140 | 3 | 5 | Projector supervision and EUnit setup deltas |
| #161 | 6 | 56 | PG18 projector recovery, lease preflight, contract and test deltas |
| #162 | 10 | 7 | C2C Owner routing, lease-validated append, event identity and route tests |
| #164 | 3 | 56 | Canonical Foundation source |
| #165 | 3 | 5 | Canonical C2C route source |

## Verified path coverage

Compared source PR changed-file inventories with PR #167:

- #140: 5/5 paths represented.
- #161: 56/56 paths represented.
- #162: 7/7 paths represented.
- #164: 56/56 paths represented.
- #165: 5/5 paths represented.
- #128: 58/66 paths represented in the integration diff. Seven omitted application/test paths were compared with the #128 head and found blob-identical on current main. The remaining omitted path, `.github/workflows/quality.yml`, only adds an obsolete feature-branch trigger and is intentionally not copied.

Path coverage is a locator, not semantic proof. The same-path divergent implementation review below is required for acceptance.

## Explicitly reviewed high-value #128 commits

| Commit | Behavior | Target evidence | Disposition |
|---|---|---|---|
| `f0ecdf0d29895ff01a38e0e4e5b55cf112ef2870` | Recover retained C2C event after lost ACK; compare original request | `msg_journal_c2c_event:same_request/2`, `msg_journal_writer:recover_retry/2` | ABSORBED |
| `16ee4abbab64f8bb03ef9918bcb7087c361ae8fe` | Bound PG projector transaction and lock waits | `msg_journal_projector:timeout_ms/0`, `msg_journal_c2c_projector_callback:set_batch_deadline/2` | ABSORBED |
| `571e2cb7da0e638aea55deeddc86a998ea3efaae` | Resume projection from confirmed PG commits | Target `src/msg_journal_projector.erl` blob matches #128 final branch | ABSORBED |
| `17155365e3cc7aa970ea9d30fc9b68ba5d41f9cc` | Repair missing legacy reply/device bindings during claimed materialization | Target `src/repo/personal_message_order_repo.erl` blob matches #128 final branch | ABSORBED |
| `6577a9ac50e38079d8a0ea0b1dc2b2d6d9c9fa70` | Ordered offline-device catch-up and correlated WS rejection acceptance | Target `test/acceptance/delivery/c2c_pg_outage.py`, `test/scripts/test_c2c_pg_outage.py` and `test/README.md` blobs match #128 final branch | ABSORBED |
| `248b8ac4a1246f9aaa42dc686d43932071495ffa` | Run real worker claims and archive replay in PG18 CI | Target worker PG EUnit and backend CI selection | ABSORBED |
| `ad73b79bcb5fb115bfccef4a8c9f2995a1643a08` | Ra member crash recovery and post-commit crash window test | Target recovery test and dependency pin need final exact-head verification | PRESENT; VERIFY |
| `f0f548f8e49b990c5a2d92c522d3c057050ace3f` | Keep authorized native sessions alive during PG outage | Newly ported into `src/api/websocket_handler.erl` in commit `82196efe8859c98bd3bd1a8281f497583739da17` | ABSORBED; CI PENDING |

## Session lifecycle correction

The #128 native-session commit was a real semantic omission even though the supporting lease modules already existed. PR #167 previously did not call `msg_journal_ws_session:attach/1` from the live Cowboy WebSocket initialization path and did not route v1/v2 heartbeats through the lease verifier.

Commit `82196efe8859c98bd3bd1a8281f497583739da17` adds:
- lease attachment after capacity admission and before online registration;
- common lease/quorum heartbeat validation for text and v2 heartbeat;
- retryable 1013 on unavailable authorization proof;
- restricted behavior for Journal-authorized sockets and suppression of unverified legacy queued deliveries.

The retired `journal_native_session_enabled` flag is not reintroduced. The target design uses the trusted dedicated-tenant binding and Journal ownership. Web-human sessions retain their PG/session checks.

## Zero-feature-flag and OTP design

Checked target files:
- `config/sys.config.example` has no `journal_enabled`, `journal_projector_enabled`, `journal_c2c_online_delivery_enabled` or `journal_native_session_enabled`.
- `src/imboy_app.erl` and `src/imboy_sup.erl` use OTP lifecycle integration.
- `src/msg_journal_c2c_delivery.erl` does not use the retired online-delivery flag.
- `src/msg_journal_ws_session.erl` selects native lease eligibility using trusted dedicated-tenant binding, not a feature toggle.
- `relx.config` no longer describes a Journal feature-flag subtree.

## Remaining proof obligations — do not mark 100% yet

1. Complete semantic review of every commit in the full #128 (155), #140 (3), #161 (6), #162 (10), #164 (3), #165 (3) source inventories. Intermediate commits that are fully superseded may be classified SUPERSEDED, but every source SHA must have a recorded disposition.
2. Complete the semantic hunk review for divergent same-path changes in #161/#162 vs #164/#165, especially `src/logic/msg_c2c_logic.erl`, `src/msg_journal_writer.erl`, `src/msg_journal_c2c_delivery.erl`, `src/repo/msg_journal_c2c_projector_callback.erl`, and the C2C cutover tests.
3. The new WebSocket lifecycle integration must pass exact-head Backend CI and dedicated tests; current Backend CI has a DCO failure on commit `82196efe8859...` because GitHub reports the author lacks a matching Signed-off-by. The actual author must attest; do not fabricate DCO.
4. Complete independent review and PG18 outage/recovery acceptance before merging PR #167.

## Current decision

The integration contains the canonical Foundation/C2C implementation and the high-value deltas listed above, including the newly discovered native WebSocket lease wiring. This ledger deliberately does **not** claim 100% semantic absorption until every source commit has an explicit disposition and all acceptance gates pass.
