# IMBoy Journal 集成合同 / IMBoy Journal Integration Contract

- **状态 / Status：** 设计基线；未实现 / Design baseline; not implemented
- **Backend 分支 / Backend branch：** feat/message-journal-mvp-02
- **Journal 分支 / Journal branch：** feat/journal-mvp-01
- **关联 / Related：** imboy-journal ADR-0001, ADR-0002, ADR-0003

## 1. 目标 / Goal

**中文：** 本文定义 Backend 与独立 imboy_journal 的集成边界，目标是 Journal durable commit 后立即允许实时投递；PostgreSQL 只负责异步投影和查询，不再是新消息可靠接受的同步前置条件。

**English:** This document defines the integration boundary between Backend and the independent imboy_journal. After Journal durable commit, realtime delivery may proceed immediately. PostgreSQL becomes an asynchronous projection and query store, not a synchronous prerequisite for accepting new reliable messages.

## 2. 当前观察 / Current observations

- websocket_handler 解码并验证消息，随后调用 message_router_logic:route/5。
- message_router_logic 按 C2C、C2G、C2S、S2C、webrtc_* 路由。
- imboy_ws_action_registry 注册 C2C/C2G 的 revoke、edit、read、input、e2ee_room_key 等 action。
- msg_c2c_logic、msg_c2g_logic、msg_c2s_logic 和 msg_s2c_logic 目前包含业务规则及数据访问。
- message_ds 负责实时投递、设备过滤、ACK 重试和离线通知。
- Backend `include/deps.mk` 与 Journal `rebar.config` 目前都 pin Ra 3.3.0；但 Backend Release 依赖图尚未加入 `ra` 或 `imboy_journal`，因此实际打包版本和运行时兼容性仍未验证。

- websocket_handler decodes and validates frames before calling message_router_logic:route/5.
- message_router_logic routes C2C, C2G, C2S, S2C, and webrtc_*.
- imboy_ws_action_registry registers C2C/C2G actions such as revoke, edit, read, input, and e2ee_room_key.
- msg_c2c_logic, msg_c2g_logic, msg_c2s_logic, and msg_s2c_logic currently contain business rules and data access.
- message_ds handles realtime delivery, device filtering, ACK retries, and offline notifications.
- Backend include/deps.mk currently declares Ra v2.15.4 while Journal rebar.config declares Ra 3.3.0. Compatibility is not yet verified.

## 3. 建议的集成结构 / Proposed integration structure

```text
websocket_handler
  -> decode / validate / authenticate
  -> message_router_logic
  -> domain logic: authorize + construct canonical event
  -> imboy_journal_client:append_durable(Event, IdempotencyKey)
  -> on COMMITTED: realtime delivery + asynchronous projectors
```

**中文：** 不要在 websocket_handler 中直接构造 Journal Ra 命令。业务 Logic 负责完成权限校验、业务约束和规范化事件；Journal Client 负责稳定传输、deadline、幂等键和 unknown outcome 处理。Journal 不直接调用 PostgreSQL。

**English:** Do not construct Ra commands directly in websocket_handler. Domain Logic performs authorization, business validation, and canonical event construction. The Journal Client handles stable transport, deadlines, idempotency keys, and unknown-outcome resolution. Journal does not call PostgreSQL directly.

## 4. 统一事件信封 / Canonical event envelope

必需字段 / Required fields:

| 字段 / Field | 语义 / Meaning |
|---|---|
| event_id | 服务端生成的稳定事件 ID / Stable server-generated event ID |
| idempotency_key | 稳定生产者重试键 / Stable producer retry key |
| schema_version | 事件 Schema 版本 / Event schema version |
| event_type | 服务端 allowlist 中的事件类型 / Server-allowlisted event type |
| tenant_id | 租户边界 / Tenant boundary |
| actor_id | 已认证操作者 / Authenticated actor |
| authorization_version | 授权租约版本 / Authorization lease version |
| partition_key | 会话或业务聚合分片键 / Conversation or aggregate partition key |
| durability | 服务端策略确定，不接受客户端覆盖 / Server policy; never client-overridable |
| occurred_at | 业务事件时间，仅用于审计，不用于排序 / Event time for audit only, not ordering |
| payload | 不透明、大小受限的事件数据 / Opaque, size-bounded event payload |

事件持久化等级由服务端 action registry/schema policy 决定。客户端不能通过字段把 durable 降为 ephemeral。E2EE payload 对 Journal 保持不透明，不记录明文日志。

Durability class is selected by server-side action registry/schema policy. Clients cannot downgrade durable events by setting a field. E2EE payload remains opaque to Journal and must not be logged in plaintext.

## 5. 确认与错误语义 / Acknowledgement and error semantics

| Journal result | Backend behaviour |
|---|---|
| committed | 返回 durable accepted；启动实时投递 / Return durable accepted; start realtime delivery |
| duplicate | 返回原 event_id / Return the original event_id |
| no_quorum | 不确认成功；可提示稍后重试 / Do not acknowledge success; advise retry later |
| capacity_exceeded | 明确拒绝 durable 写入 / Explicitly reject durable write |
| unavailable | 明确服务不可用，不回退到 PG-only 写入 / Report unavailable; do not silently fall back to PG-only write |
| timeout_unknown | 使用同一幂等键查询/重试，不生成新事件 / Resolve with same idempotency key; do not create a new event |

只有 Journal durable commit 后才能对客户端确认可靠接受。实时投递失败不撤销已提交事件；投递消费者必须能够重试或由离线补拉恢复。

Only Journal durable commit may be acknowledged as reliable acceptance. Realtime delivery failure does not roll back a committed event; the delivery consumer must retry or allow offline backfill.

## 6. PostgreSQL 投影合同 / PostgreSQL projection contract

- Projector 按 Journal partition 顺序读取 committed events。
- 每个 Projector consumer/partition 有独立 checkpoint。
- PG 业务写入与 checkpoint 更新必须在同一 PG transaction。
- 重放至少一次，按 event_id 幂等。
- PG 不可用时停止或有界退避，不允许内存无限积压。
- PG 恢复后限速追平，并优先保障实时聊天查询资源。
- 不得在未审计所有消费者之前回收 Ra 日志。

- Projectors read committed events in Journal partition order.
- Each consumer/partition has an independent checkpoint.
- PostgreSQL business writes and checkpoint updates commit in one PG transaction.
- Replay is at-least-once and idempotent by event_id.
- When PG is unavailable, pause or back off within bounds; never accumulate unbounded in-memory work.
- After recovery, catch up at a controlled rate while reserving database capacity for realtime chat queries.
- Do not reclaim Ra logs before all consumers have been audited.

## 7. 迁移策略 / Migration strategy

1. 保留现有 PostgreSQL 历史消息查询路径。
2. 选择一个低风险 durable action 做垂直切片，先实现 Journal append、投递、PG projection 和离线补拉。
3. 完成双写禁止策略：同一业务事件不能由 Backend 分别独立写 PG 和 Journal 并各自确认。
4. 验证新旧消息 ID、会话序号、历史查询合并和重复投递。
5. 逐个迁移 action registry 中的 action，并为每项补充故障测试。
6. 完成全部目标 WebSocket 业务事件清单后，才可宣称全量 Journal 接入。

1. Preserve the existing PostgreSQL historical-message query path.
2. Select one low-risk durable action as a vertical slice covering Journal append, delivery, PG projection, and offline backfill.
3. Prohibit independent dual-write acknowledgements: one business event must not be independently written and acknowledged by both Backend PG and Journal.
4. Verify new/legacy message IDs, conversation sequences, merged history reads, and duplicate delivery.
5. Migrate actions from the registry one by one, adding fault tests for each.
6. Claim full WebSocket business-event integration only after the complete target inventory is covered.

## 8. 阻塞项 / Blockers

- Ra 版本 pin 已统一到 3.3.0；Backend 干净 Release 纳入 Journal 后的依赖解析和实际运行时集成尚未验证。
- Journal Ra Server/Cluster 生命周期、真实磁盘持久化和 Snapshot 恢复尚未完成证明。
- 需要逐 action 完成 PostgreSQL 调用链与授权依赖审计。
- 权限租约的签发、签名、TTL、撤权传播和时钟偏差合同尚未实现。
- PostgreSQL Projector 和 realtime consumer 尚未形成可运行链路。

- Ra version pins are aligned at 3.3.0; clean Backend Release resolution and runtime integration with Journal remain unverified.
- Journal Ra server/cluster lifecycle, real disk durability, and snapshot recovery are not yet proven.
- PostgreSQL call chains and authorization dependencies require per-action audit.
- Authorization lease issuance, signatures, TTL, revocation propagation, and clock-skew contracts are not implemented.
- PostgreSQL Projector and realtime consumer are not yet an executable end-to-end path.
## 9. Ra 版本对齐进展 / Ra version alignment status

**中文：** Backend `include/deps.mk` 的 `dep_ra` 已更新为官方上游 `rabbitmq/ra` tag `v3.3.0`，与 Journal `rebar.config` 的 Ra `3.3.0` 对齐。注意 Backend 当前 Makefile 显式 `DEPS` 列表尚未包含 `ra` 或 `imboy_journal`，所以目前是版本 pin 对齐，不代表 Backend Release 已实际打包 Ra 3.3.0。Journal 纳入 Release 依赖图后必须执行干净构建并验证最终应用版本。

**English:** Backend `include/deps.mk` now pins `dep_ra` to the official upstream `rabbitmq/ra` tag `v3.3.0`, matching Ra `3.3.0` in Journal `rebar.config`. Note that Backend's current explicit Makefile `DEPS` list does not yet include `ra` or `imboy_journal`; this is version-pin alignment, not proof that the Backend release already packages Ra 3.3.0. After Journal is added to the release dependency graph, perform a clean build and verify the resolved application version.

当前未完成的门禁 / Remaining gates:
- Journal OTP 28/29 compile, EUnit, xref CI 尚未运行 / Journal OTP 28/29 compile, EUnit, and xref CI has not run yet.
- Backend 干净 Release 依赖解析未验证 / Backend clean Release dependency resolution is unverified.
- Ra 单节点磁盘恢复、三节点 quorum 和故障测试未完成 / Ra single-node disk recovery, three-member quorum, and fault tests are incomplete.
## 10. 双层 checkpoint 与事务边界 / Two-level checkpoints and transaction boundary

**中文：** PostgreSQL 投影必须使用两层进度，不能把 Journal Ra checkpoint 当成 PostgreSQL 事务内的原子 checkpoint：

1. **PG projector cursor（权威投影进度）**：在同一个 PostgreSQL transaction 中写入业务投影（消息/会话/离线索引等）和 projector cursor。事务提交表示这些事件已在 PG 中可靠投影。
2. **Journal retention checkpoint（日志保留确认）**：PG transaction 成功提交后，再调用 Journal `checkpoint(ConsumerId, Partition, ThroughSeq)`。这只是通知 Journal 可以考虑回收相应 WAL，不是 PG 业务事务的一部分。

故障语义：
- PG transaction 提交前崩溃：PG 业务数据和 PG cursor 一起回滚；Journal checkpoint 不前进，恢复后重放。
- PG transaction 提交后、Journal checkpoint 前崩溃：PG 数据和 PG cursor 已提交；恢复后按 PG cursor 继续，或重复投影时按 event_id 幂等，然后补交 Journal checkpoint。
- Journal checkpoint 成功后崩溃：PG 已先提交，因此可安全回收对应 WAL。
- **禁止**先推进 Journal checkpoint，再提交 PG 业务数据；否则 PG 失败可能导致 Journal 回收唯一可重放的消息正文。

**English:** PostgreSQL projection must use two progress records. A Journal Ra checkpoint cannot be an atomic participant in a PostgreSQL transaction:

1. **PG projector cursor (authoritative projection progress):** update the business projection (messages/conversations/offline indexes, etc.) and the projector cursor in the same PostgreSQL transaction. Commit means the events are durably projected in PG.
2. **Journal retention checkpoint:** only after the PG transaction commits, call Journal `checkpoint(ConsumerId, Partition, ThroughSeq)`. This tells Journal that the corresponding WAL may become eligible for reclamation; it is not part of the PG business transaction.

Failure semantics:
- Crash before PG commit: both PG projection and PG cursor roll back; Journal checkpoint does not advance, so events are replayed.
- Crash after PG commit but before Journal checkpoint: PG data and cursor are committed; resume from the PG cursor, or safely replay idempotently by event_id, then submit the Journal checkpoint.
- Crash after Journal checkpoint: PG was committed first, so the corresponding WAL can safely be reclaimed.
- **Never** advance the Journal checkpoint before committing PG projection; otherwise a PG failure could cause Journal to reclaim the only replayable message payload.


## 10. C2C 当前调用链复核 / C2C call-path re-audit

**Observed current behaviour / 当前观察：**

- `msg_journal_writer:append/1` exists and maps Ra committed/duplicate/timeout-unknown outcomes, but no call site in `msg_c2c_logic` invokes it.
- `msg_c2c_logic:stage_and_send_c2c/11` still invokes `msg_store_ds:stage_with_sequence/13` (with a reply-reference overload), sends SERVER_ACK using the returned PostgreSQL conversation sequence, then calls `msg_store_ds:enqueue/3`.
- Async delivery still loads `c2c_delivery_snapshot/5`, reply-source data, assembles the delivery envelope, sends to recipient devices, syncs sender devices, and triggers offline push.
- This means Journal is not yet the source of truth for C2C acceptance, sequence assignment, realtime delivery, or offline replay.

**Cutover rule / 切换规则：** Do not replace the PostgreSQL staging call with Journal append in isolation. The first production vertical slice must include a committed-event delivery consumer, durable delivery retry state, idempotent PostgreSQL projection and checkpoint in one transaction, Journal-backed offline backfill/history path, and authorization lease. Only then may SERVER_ACK move to the Journal quorum-commit boundary.

**中文：** 不允许只把 PostgreSQL staging 调用替换成 Journal append。第一条生产垂直链路必须同时具备 committed-event 投递消费者、可靠投递重试状态、同一事务内幂等 PG 投影与 checkpoint、Journal 离线补拉/历史读取路径，以及权限租约。全部验证后才能将 SERVER_ACK 移到 Journal quorum commit 边界。
## PostgreSQL projector consumer identity / PostgreSQL Projector 消费者标识

The canonical WAL consumer ID is `postgres-projector-v1`. It must be identical in Backend `imboy.consumer_id` and Journal `imboy_journal.required_consumers`. The Backend example config and Journal application default now use this same value. A mismatch prevents Projector startup or prevents the WAL retention gate from recognizing the intended required consumer.

规范 WAL 消费者 ID 为 `postgres-projector-v1`。Backend 的 `imboy.consumer_id` 与 Journal 的 `imboy_journal.required_consumers` 必须使用同一个值。Backend 示例配置与 Journal Application 默认值现已统一；不一致会导致 Projector 启动门禁失败，或 WAL 保留门禁无法识别预期消费者。