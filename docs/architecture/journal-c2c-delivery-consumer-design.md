# C2C Journal delivery consumer and PG-independent offline replay contract

**Status: proposed design; no runtime implementation or production guarantee is claimed.**

This document refines #221 against the current Backend and Journal mainline. It deliberately reuses the existing Journal sender, device-ACK lane, WAL page-read API and PostgreSQL projector. It does not introduce a second acceptance authority or change message semantics.

## 1. Current verified baseline

The current Backend main already has:
- `msg_c2c_logic:journal_cutover_route/2` and the narrow Journal-owned ordinary-text sender.
- `msg_journal_writer:append_context_with_lease/4`, which performs owner/lease validation and append in one Ra command.
- SERVER_ACK only after a new/duplicate Journal receipt and conversation-sequence mapping.
- `msg_journal_c2c_delivery:after_append/3` as an immediate online fast path. It reads the immutable event from WAL and offers to currently online devices; its own module contract says this is neither a device receipt nor a durable consumer checkpoint.
- `msg_journal_device_ack` appending `sync.device_ack.v1` to per-device `devack:{uid}:{did}` partitions. The Backend projector materializes ACK state to PostgreSQL `device_sync_cursor` with monotonic CAS.
- `messaging_logic:offline/7` still uses PG-backed C2C page/count queries and `msg_c2c_read_model_ds:pg_committed_seq/1`.

Journal main exposes bounded `read_partition_page/4,5`, `list_partitions/0`, `checkpoint_position/2`, and monotonic `checkpoint/3,4`. Pages are inclusive at `FromSeq`; returned events include server-assigned `partition_seq`; reclaimed reads fail explicitly with `sequence_reclaimed`.

## 2. Retention decision: do not add a consumer to an existing store in place

Current Backend configuration sets Journal `required_consumers` to exactly `[<<"postgres-projector-v1">>]`. Journal persists the required-consumer set as part of its Ra store retention policy and rejects startup if an existing data directory is restarted with a different retention policy. Its checkpoint API also rejects consumer IDs that are not in this configured set.

Therefore:
- Do **not** add `c2c-delivery-v1` to `required_consumers` on an existing production Journal data directory as an ordinary config edit.
- Do **not** claim that a new consumer checkpoint is available until Journal implements and validates an explicit retention-policy migration or an offline export/import procedure.
- For the first implementation, keep `postgres-projector-v1` as the sole required retention consumer. The projector checkpoint remains the WAL retention barrier: while PostgreSQL is unavailable, it cannot commit its PG transaction and must not advance its Journal checkpoint, so the unprojected C2C events remain in WAL.
- The C2C delivery replay reader is a non-advancing WAL reader coordinated with the projector; it must never call `checkpoint` under an unregistered consumer ID.

A future independent delivery checkpoint can be considered only after a versioned Journal retention-policy migration has explicit upgrade, rollback, three-member recovery and physical-reclamation tests.

## 3. Delivery replay and projector coordination

Keep the immediate post-append online offer as a latency optimization. Add a supervised replay path that starts from each C2C partition's `postgres-projector-v1` checkpoint + 1 and reads bounded WAL pages.

The delivery replay reader:
1. Uses `list_partitions` to discover candidate C2C partitions and `checkpoint_position(<<"postgres-projector-v1">>, Partition)` as a safe replay floor.
2. Reads `read_partition_page(Partition, FromSeq, Limit, Timeout)`; validates event type/schema, partition identity, sequence continuity and payload identity before routing.
3. Maps each Journal sequence to conversation sequence using the immutable cutover mapping:
   `conv_seq = conv_start_seq + (journal_seq - journal_start_seq)`.
4. Revalidates the recipient's authenticated native session lease and the conversation-scoped authorization/relationship proof. A device registry entry is only a routing hint; it is not authorization.
5. Offers at-least-once to eligible online devices using a stable delivery identity derived from `event_id + recipient_uid + recipient_did`. Socket send success is not a device ACK. Duplicate offers must be harmless at the client/message-ID layer.
6. Does not advance a Journal checkpoint. It may keep bounded volatile attempt/backoff state, but losing that state must only cause safe replay, never message loss.

The replay reader and PG projector must be coordinated so the projector cannot reclaim a C2C source event before the delivery pass for that page has had an opportunity to run. The first implementation should serialize the C2C page's delivery pass with the existing `postgres-projector-v1` page processing, or use an equivalent explicit in-process barrier. Do not create a second unregistered checkpoint as a hidden substitute.

When PG is down:
- The projector callback must attempt the online delivery pass before its PG projection transaction.
- The PG transaction fails/backs off; no Journal checkpoint advances.
- The WAL page remains replayable. Repeated attempts are at-least-once and must be bounded/backed off.
- Offline recipients are not considered delivered merely because no socket was present; they remain eligible for WAL offline replay while the PG projector checkpoint is behind.

When PG is healthy:
- The same page is delivered/reconciled and projected.
- The PG business rows and PG per-partition cursor commit atomically.
- Only after PG commit does `postgres-projector-v1` advance the Journal checkpoint.
- Once PG has projected an event, normal offline fallback can use the PG read model. A failed online socket offer must not make the accepted message disappear.

If delivery is transiently unavailable while PG is healthy, the design must preserve the PG offline fallback and emit an explicit delivery-failure metric. If the product requires guaranteed online retry independent of offline pull, that requires a separately durable delivery ledger and a separately approved retention-policy migration; do not silently claim the first implementation provides it.

## 4. PG-independent C2C offline pull

The current all-conversations `/msg/offline` query cannot become PG-independent by merely replacing `pg_committed_seq` with a Journal high-water. It currently relies on PG for message rows, pending counts, conversation enumeration and device ACK projection.

The first outage-capable API should be an explicit native-device C2C page request over the conversations already known to the client:
- Request contains a bounded list of peer IDs and per-conversation opaque cursor tokens. The server derives the canonical partition key with `msg_journal_writer:c2c_partition_key(CurrentUid, PeerUid)`; never accept an arbitrary client-supplied partition key.
- Authenticate the current UID/DID from the WebSocket/HTTP session. Require the native session lease plus the current conversation-scoped relationship/access proof. Unknown, expired or revoked access fails closed.
- Each cursor token is server-signed and bound to UID, DID, peer/conversation partition, cutover epoch, and last applied conversation sequence. A stale token causes safe redelivery; a client cannot forge a cursor ahead of the committed head to suppress messages.
- If no token exists for a newly cut-over conversation, start at its `journal_start_seq` / `conv_start_seq` boundary. Do not claim pre-cutover legacy history is available from Journal.
- Convert cursor sequence to Journal sequence using the active cutover mapping, then read the next bounded page from WAL. Filter by authenticated recipient and existing per-device envelope eligibility. Preserve ciphertext byte-for-byte; the Backend must not decrypt.
- Obtain the committed conversation high-water from Journal's partition head and cutover mapping, not PostgreSQL. Return `has_more`, next signed cursor and mapped `committed_seq` from that same bounded-read snapshot/high-water.
- After the client applies a page, it sends the existing `device_ack` with the applied conversation sequence. Only a committed Journal ACK receipt may produce the next signed cursor/confirmation. ACK remains per device and monotonic.

Conversation enumeration is an explicit boundary: during PG outage the server must not attempt a PG query to discover every conversation. The client-supplied peer list is bounded and locally cached; the server derives/validates each partition against authenticated identity and live Journal-backed authorization. If the product requires server-side complete conversation enumeration during outage, that is a separate Journal index/authorization design and must be approved before implementation.

Legacy clients and non-native sessions retain the current PG-backed offline path. Do not silently reinterpret old timestamp cursors as Journal sequence cursors.

## 5. ACK, delivery, projection and offline cursor are separate

| Progress | Authority | Meaning |
|---|---|---|
| Journal append receipt | Ra quorum commit | Durable event accepted; SERVER_ACK may be sent |
| Online socket offer | Backend route attempt | Notification attempt only; not delivery receipt |
| Device ACK event | Journal `devack:{uid}:{did}` partition | Device reports applied conversation sequence |
| PG projector cursor | PostgreSQL transaction + Journal checkpoint | Business projection durable; permits WAL retention progress |
| Offline cursor token | Backend signature over device/conversation sequence | Client's safe resume position; never a PG projector checkpoint |

The existing `device_sync_cursor` PG projection is not available during a PG outage. The outage read path must therefore use a verifiable cursor minted only after the Journal device-ACK append commits, not trust a raw client-supplied `applied_seq`.

## 6. Failure and overload semantics

- Journal quorum loss, read timeout, unknown owner, expired lease or authorization uncertainty: fail closed/retry; never fall back to PG for a Journal-owned partition.
- `sequence_reclaimed` on an unprojected required range is fatal evidence corruption/retention misconfiguration; never return an empty page.
- Worker crash before offer: replay from projector checkpoint.
- Worker crash after offer but before PG commit/checkpoint: replay may offer duplicates; stable delivery identity and client MsgId dedupe make this safe.
- PG commit before Journal checkpoint: replay projection is idempotent by event ID, then checkpoint again.
- ACK timeout/unknown: retry the same ACK identity; never mint a cursor from an unconfirmed append.
- Backpressure: bounded page size, concurrency, in-flight pages and retry state. Never load an entire partition into memory.
- M10 F-M10-01: under overload, reconcile the set of Journal-accepted IDs against online offers, per-device ACKs and offline pages. Every accepted message must remain visible by at least one valid recovery path.

## 7. Required tests before implementation is considered complete

1. Replay reader starts from projector checkpoint + 1 and detects sequence gaps/reclaimed ranges.
2. Immediate offer fails; replay worker restarts and offers the same accepted event.
3. Recipient offline during PG outage, then reconnects and fetches the message from WAL.
4. Duplicate offer, duplicate ACK and ACK timeout/outcome-unknown.
5. Backend/worker crash before offer, after offer, after PG commit and before Journal checkpoint.
6. PG unavailable for at least 1,800 seconds while append, online delivery and offline WAL pull continue.
7. PG recovery projects every accepted event and ACK event; projector checkpoint catches up without duplicates.
8. Lease expiry/revocation during outage; old session cannot fetch or receive after the defined bound.
9. Multi-node recipient reconnect and leader change during page reads.
10. M10 overload reconciliation: accepted IDs = delivered/ACKed IDs ∪ still-recoverable offline IDs; no missing, duplicate logical messages or sequence reordering.
11. Capacity test proves pending WAL bytes/events remain within configured hard limits and appends reject honestly before disk exhaustion.

Every result must bind exact Backend, Journal and Flutter SHAs, OTP/Ra versions, selectors, raw logs, and SHA-256 artifact manifest.

## 8. Rollout boundary

Phase 0: review this design and resolve the conversation-enumeration/cursor-token contract.

Phase 1: implement bounded WAL replay and PG-independent native C2C page reads, reusing the current sender and device-ACK event lane.

Phase 2: add fault-injection tests and M10 overload reconciliation.

Phase 3: execute the real 1,800-second PostgreSQL outage on the exact three-repository candidate and prove recovery/projector catch-up.

No Journal rollout flag or production default is enabled by this document. No existing required-consumer set is changed. The C2C runtime remains BLOCKED until the end-to-end evidence passes.

---

# 中文说明 / Chinese acceptance summary

本设计不重写 Journal Sender，不重复建设设备 ACK。第一阶段复用当前唯一必要消费者 `postgres-projector-v1` 作为 WAL 保留屏障：PG 停机时投影事务失败、checkpoint 不前进，已接受 C2C 事件继续留在 WAL；在线重放和离线读取均从保留的 WAL 页读取。PG 恢复后，业务行与 PG 游标原子提交，再推进 Journal checkpoint。

当前 Journal 把 `required_consumers` 绑定到已有 Ra 存储的 retention policy，不能直接给现有数据目录追加 `c2c-delivery-v1`。因此本设计明确禁止未经迁移方案就修改该配置。未来若要独立持久化 delivery checkpoint，必须先在 Journal 层完成版本化 retention-policy migration 及恢复/回滚/物理回收验收。

PG 无关离线拉取需要新客户端协议：客户端提交已知 peer 列表和设备/会话/会话分区绑定的服务端签名游标；Backend 自行派生 canonical C2C partition、校验授权、映射 cutover 序号、从 WAL 分页读取。旧 timestamp cursor 不转换为 Journal sequence；非 native 客户端继续使用 PG 路径。若要求 PG 停机时服务端仍能枚举用户所有会话，需要单独设计 Journal 会话索引，不能暗中依赖 PG。

本 PR 只提交设计，不修改生产代码、配置、消息 ACK 语义或 Journal retention policy。