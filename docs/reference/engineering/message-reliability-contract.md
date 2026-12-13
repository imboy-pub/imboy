# Four-direction message reliability contracts

This document defines independent acceptance contracts for C2C, C2G, C2S and S2C. The machine-readable source is [message-reliability-contracts.yml](./message-reliability-contracts.yml); its test manifest and runtime status are validated by the independent Message Reliability Contract Gate.

## Reuse, not re-inventory

The starting inventory is [T0 message entrypoint and PostgreSQL-outage inventory](https://github.com/imboy-pub/imboy/blob/main/docs/engineering/pg30-t0-inventory.md). It remains the source for the historical action families, known PG dependencies and unverified paths. Existing EUnit, Common Test, PostgreSQL and WebSocket outage tests are mapped in the YAML manifest rather than duplicated.

The protocol-level retry and envelope rules remain in [WebSocket protocol contract](../ws-protocol-contract.md). In particular:
- client send retries and server delivery retries are separate policies;
- C2G server delivery retry remains `[0]`, not an assumed retry loop;
- C2S `sync` is a read-only query, distinct from the internal side-effecting `c2s_to_external/5` helper; on current main the helper has zero production call sites and `test/logic/msg_c2s_entrypoint_guard_tests.erl` (assertion `C2S-EXTERNAL-NO-PUBLIC-ENTRY`) fails the gate if any is added without first satisfying the idempotency/outbox requirements;
- S2C durable events and ephemeral online-only events are not interchangeable.

## Four independent contracts

| Contract | Acceptance identity | ACK meaning | Ordering scope | Persistence boundary |
|---|---|---|---|---|
| MSG-C2C | opaque message ID / idempotency key | C2C_SERVER_ACK = server acceptance; CLIENT_ACK = per-device receipt | conversation `conv_seq` | PG stage transaction or active Journal append |
| MSG-C2G | stable message/request ID + committed recipient snapshot | C2G_SERVER_ACK = acceptance, not complete fan-out | group conversation sequence | one authority binds authorization, sequence and recipients |
| MSG-C2S | request ID for correlation; idempotency key for side effects | sync_resp is query result; C2S_SERVER_ACK only proves staging | cursor-controlled read order; provider-specific side-effect order | sync is read-only; external work stages before provider call |
| MSG-S2C | stable server event ID + recipient/device identity | CLIENT_ACK is device receipt, not business-state application | per aggregate/conversation, not global | durable events persist; ephemeral events declare expiry/drop semantics |

## Evidence interpretation

The historical M09 and M10 receipts are bound to Backend commit `0712bf7ad0a12624f47280f7ff7ab58058d07fe1`, Journal `7c9b4c4`, a specific test topology and dedicated clients. They are not transferable to another candidate without input-fingerprint and candidate-equivalence review.

M10 is `PASS_WITH_FINDINGS`, not unconditional PASS. Finding F-M10-01 records that under overload a class of accepted messages was not visible through online delivery or offline pull. This finding blocks promotion of the C2C runtime acceptance claim until reconciled and re-drilled.

## Current acceptance status

All four runtime contracts are deliberately `BLOCKED` in the machine-readable manifest. Existing mocked EUnit tests prove only their stated unit assertions; PostgreSQL tests prove only their covered DB semantics; a historical outage receipt proves only its bound candidate and topology. No direction inherits the C2C ordinary-text outage result.

The independent CI gate validates contract structure, action classification and test-to-source mappings. Its `definition_gate: PASS` means the contract package is internally consistent; its separate `runtime_acceptance: BLOCKED` means the product reliability claim is not yet accepted. A missing prerequisite must never be converted to runtime PASS.

## Promotion requirements

A direction can move from BLOCKED to PASS only when:
1. its action/durability inventory is complete for the claimed scope;
2. every required assertion maps to an executable test and exact CI entrypoint;
3. real PostgreSQL, Journal, WebSocket, multi-device and multi-node tests are used where the claim requires them;
4. lost ACK, unknown commit outcome, duplicate retry, crash/restart, offline replay and authorization revocation are covered;
5. the evidence receipt binds the exact Backend/Journal/client candidate SHAs and topology;
6. every finding is closed or explicitly excluded from the claimed scope with an approved rationale.

A contract's scope may be narrowed, but unsupported actions must remain explicitly BLOCKED; they cannot disappear from the manifest to obtain green CI.
