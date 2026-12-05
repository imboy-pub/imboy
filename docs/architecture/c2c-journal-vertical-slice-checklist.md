# C2C Journal 垂直切片实施清单 / C2C Journal Vertical Slice Checklist

- Status: implementation plan and source audit; no production cutover performed.
- Branch: `feat/message-journal-mvp-02`.

## 1. Current PostgreSQL coupling / 当前 PostgreSQL 耦合

Current `msg_c2c_logic:stage_and_send_c2c/11` calls `msg_store_ds:stage_with_sequence/13` (or `/14` when reply-reference metadata is included). That repository transaction currently provides several semantics that must not be lost:

- Unique-message/idempotency handling and conversation sequence allocation.
- Persisted sender/recipient IDs, message type/action, E2EE metadata, payload, created/server/accepted timestamps, sender device ID, and burn-message expiry.
- Optional reply-source validation and reply snippet capture in the same staging transaction.
- A staging row that `msg_store_worker` can turn into the canonical message archive.
- `msg_store_ds:enqueue/3` and worker retry/unstage lifecycle.
- Later delivery snapshot, public reply-source lookup, device fan-out, per-device delivery ACK/retry, and offline push.

## 2. Required canonical C2C event / 规范化 C2C 事件

Before calling `msg_journal_writer:append/1`, the domain layer must construct an immutable, server-validated envelope containing at least:

| Field | Required meaning |
|---|---|
| `event_id` | Existing stable `MsgId` or a server ID with a permanent mapping |
| `idempotency_key` | Stable authenticated sender + sender device + client message ID; stable across reconnect/retry |
| `partition_key` | Existing symmetric `msg_archive_ds:conv_key_c2c(FromUid, ToUid)` |
| `producer_id` | Authenticated sender identity and tenant scope, not client-supplied |
| `from_id`, `to_id` | Authenticated sender and validated recipient |
| `msg_type`, `action`, `e2ee` | Canonical validated message metadata |
| `payload` | Exact canonical payload bytes, E2EE ciphertext remains opaque |
| `created_at`, `accepted_at` | Client creation time plus trusted server acceptance time |
| `expire_at` | Server-calculated burn expiry, if applicable |
| `sender_did` | Server-stamped authenticated sender device ID |
| `reply_reference` | Validated referenced message identity and any immutable reply snapshot needed by delivery |
| `schema_version` | Explicit version for replay and projection compatibility |

Do not trust tenant, sender, device, sequence, accepted time, expiry, or durability metadata from the client. Journal allocates `partition_seq`; the caller must not supply it.

## 3. Safe vertical cutover order / 安全切换顺序

1. Add a feature-gated C2C acceptance adapter; keep the flag OFF by default.
2. Complete all current pre-acceptance checks first: rate limit, relationship/denylist, AI-agent policy, message encryption policy, reply-reference validation, sender-device stamping, accepted time, and burn expiry.
3. Append the canonical event to Journal. Return durable acceptance only after Ra quorum commit. A timeout is `outcome_unknown`; retry with the exact same event and idempotency key.
4. A Journal-backed delivery consumer reads committed events and records retryable delivery state independent of PostgreSQL. It must be safe under at-least-once replay and must not re-trigger billing/AI/webhook side effects on duplicate delivery.
5. A PostgreSQL projector writes the existing staging/archive schema idempotently and advances its per-partition checkpoint in the same PostgreSQL transaction.
6. Make offline history/backfill read Journal retained events while PostgreSQL is unavailable, with a deterministic merge/cutover boundary against historical PostgreSQL rows.
7. Introduce signed, bounded-TTL authorization leases with explicit revocation/version semantics; fail closed for lease expiry or security-sensitive permission changes.
8. Only after the above tests pass, enable the feature flag for a canary tenant/conversation, then gradually expand.

## 4. Mandatory fault tests / 必须通过的故障测试

- PG unavailable before append: authorized C2C still commits to Journal and receives ACK only after quorum commit.
- PG unavailable during projector transaction: no checkpoint advances; retry after recovery creates no duplicate archive row.
- Journal timeout with unknown outcome: same idempotency key resolves to original event and sequence.
- Leader loss immediately after append: client retry resolves duplicate; no duplicate delivery side effects.
- Delivery consumer crash before send, after send but before delivery state update, and after recipient ACK: no message loss; duplicates are suppressed or safely deduplicated.
- Receiver offline throughout PG outage: Journal backfill returns the event in conversation sequence order after reconnect.
- Sender device sync and receiver device fan-out preserve existing E2EE sender-device binding.
- Reply reference, message expiry, revoke/edit/read, and AI-agent side effects preserve current semantics or are explicitly excluded from the first C2C vertical slice.
- Permission lease expiry/revocation during PG outage rejects unauthorized sends.
- Restore PG after 30 minutes: projector catches up with bounded concurrency; all checkpoints and row counts reconcile; no duplicate logical messages.

## 5. Rollout / 回滚

- Keep the PostgreSQL path as the default until canary acceptance tests pass.
- Never dual-ack two independent writes. The Journal commit is the sole durable-acceptance boundary after cutover.
- Rollback must not discard Journal-committed events. Rollback means routing reads/projectors through a compatible replay path, not deleting Journal data or switching to PG-only writes while unprojected events exist.
- Record feature-flag state, last Journal partition sequence, PG projection checkpoint, and schema version for each canary.

## 6. Current decision / 当前结论

`msg_journal_writer:append/1` is an adapter only. It is not yet called from `msg_c2c_logic`; `msg_store_ds:stage_with_sequence` remains the actual C2C durable acceptance path. Do not enable the feature flag or claim PostgreSQL outage autonomy until the mandatory fault tests above pass.