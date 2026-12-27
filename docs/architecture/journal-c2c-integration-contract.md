# IMBoy Journal C2C Integration Contract (MVP 0.3)

Status: design contract for implementation; **not yet wired into the Backend runtime**.

Repositories:
- Backend branch: `feat/message-journal-mvp-02`
- Journal branch: `feat/journal-mvp-01`
- Ra version target: `3.3.0`

## 1. Current Backend behavior and migration boundary

The current `msg_c2c_logic:stage_and_send_c2c/11` path:

1. Validates friend/denylist and message policy.
2. Normalizes payload and trusted timestamps.
3. Calls `msg_store_ds:stage_with_sequence` in PostgreSQL.
4. Receives `{ok, new | duplicate, ConvSeq}`.
5. Sends SERVER_ACK containing `conv_seq`.
6. Enqueues the staging row and performs realtime delivery asynchronously.

The Journal migration must replace the durable acceptance/sequence allocation boundary, not bypass business validation, policy checks, reply-reference validation, sender-device binding, E2EE enforcement, or delivery semantics.

## 2. Versioned event envelope

Use one Journal partition per conversation. The partition key must be canonical and stable for both directions of the same conversation; do not use the sender or recipient alone.

Suggested event fields:

| Field | Meaning |
|---|---|
| `event_id` | Stable message ID from the existing client message ID |
| `idempotency_key` | Stable producer-scoped key, derived from authenticated sender/device and message ID |
| `partition_key` | Canonical C2C conversation key |
| `schema_version` | Integer, initially 1 |
| `event_type` | `message.c2c.accepted` |
| `payload` | Versioned JSON/binary envelope containing the immutable message facts |
| `producer_id` | Authenticated sender identity, not client-supplied free text |

The immutable payload envelope must preserve:
- message ID, conversation key, sender UID, recipient UID;
- message type, action, E2EE envelope and encoded payload;
- client-created timestamp and trusted server accepted timestamp;
- trusted expiry deadline calculated from accepted time;
- server-verified sender device ID;
- validated reply/reference message ID and any reply snippet snapshot required by current semantics;
- any existing fields required to reproduce the PostgreSQL message/staging rows.

Do not persist transient WebSocket process state, connection PIDs, delivery attempt counters, or client ACK state as part of the immutable message event.

## 3. Acceptance and ACK semantics

1. Perform authorization/policy validation using a valid local authorization lease (see section 7) or live PG when available.
2. Normalize and validate the message exactly once; calculate trusted accepted/expiry timestamps.
3. Append the immutable event to Journal with the stable idempotency key.
4. Only after Journal returns a durable committed result, send SERVER_ACK with the Journal partition sequence as `conv_seq`.
5. For an idempotent duplicate, return the original sequence and ACK; do not enqueue a second business event or trigger duplicate side effects.
6. If the Journal result is timeout/unknown, do not claim rejection and do not allocate a new message ID/key. Return a retryable/unknown outcome and require retry with the same ID/key.
7. If Journal has no quorum or capacity is exhausted, do not ACK durable acceptance. Return a controlled retryable overload/unavailable response.
8. Realtime delivery is a separate at-least-once side effect. It must not be part of the Ra command apply callback and must not determine durable acceptance.

The Journal partition sequence becomes the conversation sequence. It must be allocated exactly once by the Journal state machine, be monotonic per conversation, and be returned consistently for retries.

## 4. PostgreSQL Projector transaction contract

Projector consumer identity: `pg_projector`.

For each bounded page, ordered by partition sequence:

1. Begin one PostgreSQL transaction.
2. Insert/upsert the message business row and all required projection rows using stable unique keys.
3. Update the PostgreSQL-owned projector cursor for that partition to the highest contiguous sequence included in the same transaction.
4. Commit the transaction.
5. Only after commit succeeds, submit the corresponding Journal consumer checkpoint.

Required invariants:
- Business rows and PG projector cursor are atomic in one PG transaction.
- Journal checkpoint must never advance before the PG transaction commits.
- A PG rollback leaves both business rows and PG cursor unchanged.
- If PG commits but the process crashes before Journal checkpoint, replay is expected and must be idempotent.
- If the same page is replayed, it must not create duplicate messages, increment sequence, or repeat non-idempotent side effects.
- Cursor advancement is contiguous per partition; never skip a failed event.
- A poison event blocks only its partition (or a clearly bounded failure policy), is retained for diagnosis, and must not be silently checkpointed.
- The projector is independently supervised and rate-limited so catch-up cannot starve live Journal appends or realtime delivery.

The Journal retention checkpoint is not a client delivery ACK. Keep these progress domains separate:
- Journal append commit;
- PostgreSQL projection checkpoint;
- recipient/device delivery ACK;
- offline sync/read cursor.

## 5. Realtime delivery and offline replay

After Journal commit, Backend may dispatch realtime delivery from the committed event. Delivery retries must use a stable delivery key and must be idempotent at the recipient/device layer.

Offline history must be readable from Journal while PG is unavailable. The implementation must not rely on the PostgreSQL projection having completed before the receiver can fetch an accepted event.

Do not advance the Journal retention checkpoint based on realtime socket send success or client delivery ACK unless that consumer is explicitly registered as retention-critical. The initial MVP retention-critical consumer is the PostgreSQL Projector; any offline-history consumer requiring independent replay must be included in the retention design.

## 6. Migration and compatibility

- Keep the current PostgreSQL staging path only for partitions explicitly owned by the legacy PostgreSQL path; do not introduce a Journal feature flag.
- Do not dual-write PG and Journal as independent acceptance authorities. If shadow comparison is required, Journal remains non-authoritative until a cutover decision.
- Define a one-way cutover boundary and a rollback procedure. After Journal has accepted events during PG outage, rollback must replay/project those events before returning to PG-only acceptance.
- Existing messages retain their existing IDs and conversation sequence. Backfill/reconciliation must not renumber historical rows.
- Release must include `ra` and `imboy_journal` as actual runtime dependencies; a version pin in `include/deps.mk` alone does not include them in Makefile `DEPS` or the release.

## 7. Authorization lease requirement during PG outage

The current C2C path queries friend/denylist and recipient account/agent state. Those checks cannot simply be skipped when PG is down.

Before outage, Backend must maintain a signed/versioned local authorization lease for the relevant sender-recipient relationship and policy state, including:
- subject/recipient identity and tenant/organization scope;
- allowed operation and message class;
- policy version and source revision;
- issue time, expiry time, and maximum offline validity;
- revocation epoch/version and issuer signature.

During PG outage:
- Accept only requests covered by an unexpired lease.
- Fail closed for unknown, expired, revoked, or policy-incompatible relationships.
- Do not let a lease authorize administrative changes or irreversible operations outside its scope.
- Monitor lease expiry and report the number of blocked requests.
- This is an explicit availability/security trade-off and needs product/security approval before production.

### Native lease issuer

`msg_journal_auth_lease:issue(State, Purpose, TtlSeconds, TimeoutMs)` warms an opaque local lease. Its tenant comes from the trusted deployment setting `{journal_lease_tenant,{dedicated,<<"tenant-id">>}}`. The operator must own the whole instance for that tenant. The default and shared instances have no resolver. The native WebSocket handshake supplies a signed access-token device ID, a SHA-256 session identifier and the existing epoch and access expiry. Legacy and Web credentials cannot obtain a lease.

`ordinary_session` is specific to one native session. `{ordinary_c2c_text, PeerUid}` additionally requires active human endpoints, both friendship directions, neither deny direction, and an effective policy permitting plaintext. The issuer reads these facts, the server time and encrypted deployment settings from one snapshot on a PostgreSQL primary. Independent Journal checks require every scope and version to be active before issuing. The issuer never creates or revives scopes. A control authority must order the relevant version changes, including revocations and deployment policy changes, on all affected scopes.

The lease is signed under a dedicated HMAC purpose derived from the existing authentication key. Its lifetime is capped by the configured 1–36000 seconds (default 1800) and the original access-token expiry. Issuance rejects local/DB wall clocks differing by more than five seconds. Verification requires both the signed wall interval and a nonrenewable monotonic deadline from the issuing BEAM. An old handle cannot be reopened after VM restart or transferred to another VM. A different VM can obtain a distinct lease while the authorities are reachable. Runtime encryption restrictions are also rechecked locally.

`verify(Lease, State, Purpose)` returns an authenticated proof. Consumption requires the matching ordered Journal check, followed by a final expiry check before the operation. Durable message acceptance additionally requires an expiry- and revocation-safe append contract. The issuer alone supplies neither a send acknowledgment nor online delivery.

### Confirmed personal images and files

A single unencrypted personal image requires both the normal peer-bound plaintext send lease and a live Direct V1 upload confirmed for that sender and conversation. The payload carries the logical object key in `uri` and its byte count in `size`. The server verifies the winning upload, message purpose, ownership, exact C2C scope, byte count and image MIME type before cutover or append. PostgreSQL must be available for this additional check. The message itself uses Journal ordering, online delivery and per-device replay. Attachment downloads still require authorization at read time.

A personal file uses the same lease, owner, conversation, size, live state and Direct V1 winner checks. It requires upload purpose `attachment`, stored MIME `application/octet-stream` and an exact match between `file_hash256` and the stored SHA-256. The display name can differ from the generated object name. The payload MIME is a display hint only. Playback checks the committed shape without opening another database transaction.

Both paths exclude quotes, expiry, forwarded metadata, sealed content and organization or bot sends. The controlled CT fixture needs the owned loopback Garage endpoint and bucket supplied by `scripts/ci/eunit_owned_pg.sh run`.

### Native session heartbeat during a PostgreSQL outage

On an instance explicitly bound to a dedicated tenant through `journal_lease_tenant`, native WebSocket sessions use Journal leases for outage liveness; the `web_human` surface is excluded. Without that tenant binding, existing PostgreSQL-backed authentication and session liveness remain unchanged. Set `journal_lease_tenant` only on an instance exclusively bound to that tenant. The trusted controller must register the user, device and token-specific session versions. A missing version, a committed revocation, an unhealthy authority or an ineligible token prevents enrollment. The application does not create or re-enable control records during handshake or heartbeat.

A healthy PostgreSQL heartbeat can renew a grant from fresh authority. When PostgreSQL cannot confirm the native device or session, the socket needs both an unexpired local signature and a live Journal quorum confirmation. It verifies the wall and monotonic deadlines a second time after the quorum response. A surviving socket accepts application heartbeats and explicitly authorized committed-event notifications. Unchecked queued deliveries are discarded and other client operations receive a temporary refusal. Default PostgreSQL-owned sessions still close on uncertain state, with retryable close code 1013. A confirmed device deactivation or old session epoch keeps code 4001.

The pinned Journal refuses all ordinary writes on lease-protected partitions. Read-only authorization checks do not issue a durable message ACK. Cutover still needs message identity coordination with legacy PG writers, atomic authorization for durable acceptance, reliable device replay and production revocation publishing.

## 8. MVP 0.3 acceptance tests

1. Journal quorum unavailable: no durable SERVER_ACK is emitted.
2. Journal append commits, Backend crashes before ACK: retry with same ID returns same sequence and one event.
3. PostgreSQL stopped for 30 minutes: leased C2C messages continue to be durably accepted and realtime/offline delivered.
4. During outage, PG projector is unavailable but Journal append and delivery remain healthy.
5. Restore PG: projector replays every accepted event in bounded pages; PG business rows and PG cursor commit atomically.
6. Crash after PG commit but before Journal checkpoint: replay creates no duplicates.
7. Crash before PG commit: replay eventually projects the event.
8. Disk capacity threshold reached: Journal backpressures/rejects before disk exhaustion; no uncheckpointed WAL is reclaimed.
9. Reconcile Journal accepted IDs/sequences against PG projected IDs/sequences; no missing, duplicate, or reordered per-conversation events.
10. Verify unleased/expired authorization is rejected during outage.

## 9. Current implementation status

This document specifies the integration contract only. As of this commit:
- Backend Makefile `DEPS` now includes `ra` and `imboy_journal`; `dep_imboy_journal` is pinned to the CI-verified Journal commit `08e024ad644d79d6cdc37e241f4f43561b0d8e68`, and `relx.config` packages the Journal application.
- `imboy_app:maybe_start_journal/0` starts Journal as part of the normal OTP application lifecycle. Startup is gated by `{imboy_journal, enabled}` (default `false`; opt-in) and requires `mode=single|cluster` plus an absolute persistent `data_dir`; invalid config or Journal startup failure is fail-fast. WAL is the only storage architecture (no engine selection key). Application readiness becomes `degraded` when Journal's Ra membership/leader health is unavailable.
- `msg_c2c_logic:stage_and_send_c2c/11` still calls PostgreSQL `msg_store_ds:stage_with_sequence`.
- No PostgreSQL Projector implementing the transaction/checkpoint contract is wired.
- No authorization lease implementation is wired.
- No end-to-end PostgreSQL outage drill has been executed.

Do not mark MVP 0.3 complete until the acceptance tests above are executed against the integrated Backend release.

 
## 10. Runtime dependency integration progress (2026-12-04)

The Backend feature branch now:
- Adds `ra` and `imboy_journal` to the Makefile `DEPS` list.
- Pins `dep_imboy_journal` to the Journal commit `08e024ad644d79d6cdc37e241f4f43561b0d8e68`, whose OTP 28/29 Compile, EUnit and Xref jobs passed.
- Adds `imboy_journal` to `relx.config`.
- Adds `imboy_app:maybe_start_journal/0`; Journal is started as a normal OTP-managed subsystem without a feature flag.
- Journal starts as a normal OTP application. Startup is gated by `{imboy_journal, enabled}` (default `false`) and requires `mode=single|cluster` plus an absolute `data_dir`; Journal startup/configuration errors fail fast. WAL is the only storage architecture.
- Application readiness checks `imboy_journal:health/0`; missing Ra membership/leader health changes readiness to `degraded`.
- Adds an example `{imboy_journal, [...]}` config for persistent single-node storage and commented three-node topology.

These changes only make the runtime dependency available behind a disabled-by-default gate. They do **not** change the C2C acceptance authority: `msg_c2c_logic:stage_and_send_c2c/11` still calls PostgreSQL `msg_store_ds:stage_with_sequence`.

Backend branch commits include `3668e13`, `e918ddd`, `055896a`, `69bb40c`, `937f813`, `d47884f`, `03fd9dc`, `afe0d7b`, `c5e1890`, and `4d2ca50`. No GitHub Actions runs/check-runs were returned for the current Backend branch during this validation, so its build/release changes are **not yet CI-verified**.

The next implementation slice is the C2C Journal writer + idempotent retry semantics, followed by a PostgreSQL projector that writes the existing message projections and its per-partition cursor in one transaction. Production traffic must not be assigned Journal ownership until both exist and the outage drill passes.

## 10. C2C Writer adapter progress / C2C Writer 适配器进度

Backend now contains `src/msg_journal_writer.erl` as a narrow durable-append adapter. It maps Journal's committed and duplicate responses to an outcome containing the original partition sequence, and maps append timeout to `outcome_unknown` (never a definite rejection). It also exposes:
- `c2c_partition_key/2`, delegating to the existing symmetric `msg_archive_ds:conv_key_c2c/2`;
- `c2c_idempotency_key/3`, scoped by authenticated sender UID, sender device ID, and message ID.

Unit tests cover committed/duplicate/unknown outcomes, invalid events, symmetric partition keys, and device-scoped stable idempotency keys.

**This adapter is not yet called by `msg_c2c_logic:stage_and_send_c2c/11`.** The existing C2C path still stages to PostgreSQL and performs its current post-commit enqueue/delivery flow. It is unsafe to switch the path until a PG-independent committed-event delivery reader and the PostgreSQL Projector are implemented. In particular, simply ACKing a Journal event and then invoking `c2c_delivery_snapshot/5` would still query PostgreSQL and fail during the requested outage.

Backend branch CI is not currently reporting any Actions runs or Check Runs for HEAD `2966d2e0b7642528bb443326c75fc0a9cdfbfc76`; the new Erlang module and tests therefore remain unverified by CI.
