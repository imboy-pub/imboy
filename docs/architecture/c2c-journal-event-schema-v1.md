# C2C Journal Event Schema v1 / C2C Journal 事件 Schema v1

- Status: proposed immutable contract; not yet emitted by `msg_c2c_logic`.
- Compatibility rule: once accepted by Journal, fields and meaning are immutable. Additive fields require a schema version decision; breaking changes require a new `schema_version`.

## 1. Envelope / 事件信封

| Field | Type | Source / rule |
|---|---|---|
| `event_id` | binary | Existing client `MsgId`, namespaced by authenticated sender where global uniqueness is not guaranteed |
| `idempotency_key` | binary | `msg_journal_writer:c2c_idempotency_key(FromUid, SenderDid, MsgId)`; stable across retries |
| `partition_key` | binary | `msg_journal_writer:c2c_partition_key(FromUid, ToUid)`; symmetric conversation key |
| `producer_id` | binary | Server-derived authenticated user ID; never client supplied |
| `schema_version` | positive integer | `1` for this schema |
| `event_type` | binary | `message.c2c.accepted` |
| `payload` | binary | Versioned deterministic serialization of the canonical C2C payload below; preserve E2EE ciphertext bytes exactly |

## 2. Canonical C2C payload / 规范业务载荷

| Field | Type | Rule |
|---|---|---|
| `from_id`, `to_id` | positive integer | Authenticated sender and validated recipient |
| `msg_id` | binary | Same stable identity as `event_id` |
| `msg_type`, `action` | binary | Values after current message-policy validation |
| `e2ee` | map or null | Validated E2EE metadata; never decrypt or rewrite ciphertext |
| `payload_json` | binary | Exact JSON bytes currently passed to `msg_store_ds:stage_with_sequence` |
| `sender_did` | binary | Server-stamped connection device ID; empty means absent, not a client assertion |
| `created_at` | RFC3339 binary | Client creation time after current validation/normalization |
| `server_ts` | RFC3339 binary | Server receipt timestamp |
| `accepted_at` | RFC3339 binary | Trusted server acceptance timestamp, fixed before append and reused on retry |
| `expire_at` | RFC3339 binary or null | Server-calculated burn deadline from accepted_at; never client-calculated |
| `reply_to_msg_id` | binary or null | Validated reply target |
| `reply_to_from_id` | positive integer or null | Trusted author resolved from source message |
| `reply_snippet` | binary or null | Immutable validated snapshot needed by current delivery semantics |

Journal owns `partition_seq`; it is not present in client input and must not be serialized as a caller-controlled field. Projector maps Journal `partition_seq` to PostgreSQL `conv_seq` without allocating a new sequence.

## 3. Projection invariants / 投影不变量

1. PG projection identity is `(chat_type='c2c', msg_id)` / `event_id`; duplicates must resolve to the existing row and existing `conv_seq`.
2. `conv_seq` is copied from Journal `partition_seq`; never call `personal_message_order_repo:stage_c2c_ordered/3` from the projector because that allocates a new PostgreSQL sequence.
3. Projection row(s), reply snapshot, accepted/expiry metadata, and PG projector checkpoint must commit in one PostgreSQL transaction.
4. The callback returns `ok` only after COMMIT acknowledgement. Unknown COMMIT outcome is retryable; all writes must be idempotent.
5. Existing `msg_store_worker` staging/archive lifecycle and offline history readers must be explicitly adapted or bypassed. A direct insert into `msg_store_staging` is not sufficient unless it preserves every worker invariant.
6. Realtime delivery and push are not projector side effects. They require a separate Journal consumer with per-recipient/device retry and dedup state.

## 4. Current code gap / 当前代码差距

`msg_journal_writer:append/1` currently accepts only `event_id`, `idempotency_key`, `partition_key`, `payload`, `producer_id`, and `schema_version`; it wraps these into a Journal event but does not encode the canonical payload above. `msg_c2c_logic:stage_and_send_c2c/11` still uses PostgreSQL `stage_with_sequence/13` or `/14`, then PostgreSQL enqueue and DB-backed delivery snapshot. Therefore this schema is not yet live and no PostgreSQL outage autonomy is delivered.

## 5. Required tests / 必须测试

- Round-trip schema v1 serialization without changing payload/E2EE bytes.
- Stable idempotency key across client retry and Journal timeout/outcome-unknown.
- Duplicate event returns the original Journal `partition_seq` and projected PostgreSQL `conv_seq`.
- PG transaction rollback leaves PG checkpoint unchanged; replay commits exactly one logical row.
- Crash after PG COMMIT but before Journal checkpoint replays without duplicate row or sequence allocation.
- Reply source revoke/expiry race preserves existing `stage_reply` locking and snapshot semantics.
- Existing history, offline pull, burn expiry, revoke/edit, sender-device binding, and multi-device sync tests remain green.
## 6. Encoder implementation / 编码器实现

- Added `src/msg_journal_c2c_event.erl` with `encode/1` and `decode/1` for schema v1.
- `encode/1` accepts a server-validated context map, validates required identity/timestamp/payload fields, preserves the exact `payload_json` bytes as a binary field, carries opaque E2EE metadata, and creates stable partition/idempotency keys through `msg_journal_writer` helpers.
- `decode/1` rejects unknown schema versions rather than interpreting them as v1.
- Added `msg_journal_writer:append_context/1` as a safe adapter from validated context to encoded Journal event.
- Added EUnit cases for payload/E2EE metadata round-trip, missing accepted timestamp, invalid sender, and unsupported schema version.

**Limitations / 限制：** This encoder is not wired into `msg_c2c_logic:stage_and_send_c2c/11`; no caller currently supplies this complete server-validated context. The PostgreSQL projection transaction, delivery consumer, and offline reader are still missing. Do not switch the C2C ACK boundary to Journal yet.
## 7. Encoder validation hardening / 编码器校验加固

- `msg_journal_c2c_event:encode/1` now validates non-empty message ID, positive distinct sender/recipient IDs, required binary message/timestamp/payload fields, binary sender device ID, E2EE metadata as map or null, expiry as binary or null, reply ID as non-empty binary or null, reply author as positive integer or null, and reply snippet as binary or null.
- Added tests for empty message ID and malformed E2EE, expiry, and reply-author values.
- `msg_journal_writer:append_context/1` now has writer-level tests proving a validated context is encoded before `imboy_journal:append/1`, and missing trusted acceptance time is rejected without a Journal call.
- Backend push workflow lookup for the latest feature-branch HEAD returned no runs. These tests are committed but not CI-verified.
## 8. Global event identity / 全局事件标识

`event_id` is now deterministically namespaced as `c2c:<sender_uid>:<sender_did_length>:<sender_did>:<msg_id_length>:<msg_id>`. The original client `msg_id` remains inside the canonical payload for PostgreSQL/business projection. This avoids global event-ID collisions when different users/devices legitimately submit the same client message ID, while the idempotency key remains stable for retries from the same sender device.

现在 `event_id` 按发送者 UID、发送设备 ID 和原始消息 ID 确定性命名空间化；原始客户端 `msg_id` 仍保留在事件 payload 中供 PG/业务投影使用。这样不同用户或设备合法使用相同客户端消息 ID 时不会发生 Journal 全局 event_id 冲突，同一设备重试仍保持幂等键稳定。

Tests cover same client msg ID across different sender IDs and devices. Backend CI has not yet run for the latest commits.