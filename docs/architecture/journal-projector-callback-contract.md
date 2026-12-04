# Journal Projector Callback Contract / Journal 投影回调合同

- Status: framework scaffold only; no production PostgreSQL projection is wired.
- Module: `msg_journal_projector`.

## Callback contract / 回调合同

Configure `application:get_env(imboy, projector_callback)` to a module exporting:

```erlang
-callback project_batch(binary(), binary(), [map()]) -> ok | {error, term()}.
```

Arguments are `ConsumerId`, `PartitionKey`, and a bounded ordered list of Journal events. The callback must:

1. Validate the event schema version and event type; reject unknown durable schemas without advancing either checkpoint.
2. Apply all event rows idempotently using `event_id` as the projection identity.
3. Update a PostgreSQL-side checkpoint for `(consumer_id, partition_key)` in the **same PostgreSQL transaction** as all projection writes.
4. Return `ok` only after PostgreSQL COMMIT is confirmed. If COMMIT outcome is unknown, return an error and allow the same page to replay.
5. Avoid non-transactional side effects (push, billing, webhooks) in the projector. Those require their own outbox/consumer and idempotency.

The runner advances the Journal checkpoint only after callback `ok`. If the process crashes after PG COMMIT but before Journal checkpoint, the page is replayed; callback idempotency and the PG checkpoint make replay safe.

## Backpressure and operation / 背压与运维

- The runner reads at most `batch_size` events per partition per poll.
- Projector callback failure leaves the Journal checkpoint unchanged and records `last_error`; the next poll retries.
- PostgreSQL unavailable means projection pauses; this worker must not be on the synchronous C2C acceptance path.
- Keep `projector_callback` unset and do not start the worker until a concrete schema-aware callback has been implemented and tested.
- Journal checkpoints are not a substitute for the PostgreSQL-side transaction checkpoint; both are required to close the crash window.

## Not yet delivered / 尚未交付

- No concrete PostgreSQL callback module exists.
- No schema mapping from Journal C2C envelope to `msg_store_staging` / `msg_c2c` exists.
- No migration/read merge or offline Journal backfill exists.
- No authorization lease exists.
- No 30-minute PostgreSQL outage acceptance test exists.

Do not enable this scaffold in production or claim PostgreSQL maintenance autonomy.
## 2.1 Runner hardening / Runner 可靠性加固

- The runner now refuses to start when `projector_callback` is `undefined`, the module cannot be loaded, or `project_batch/3` is not exported. This prevents a placeholder configuration from appearing healthy.
- `run_partition_once/1` now has a bounded caller wait of `timeout_ms + 1000` instead of an infinite `gen_server:call`.
- Journal WAL page reads return a nested effect result (`{ok, {ok, Events}, ServerId}`), while legacy leader queries return `{ok, Events, ServerId}`. The runner normalizes both forms and rejects unexpected shapes instead of silently treating them as empty.
- Unit tests cover missing/invalid callback, invalid batch size, bounded manual call timeout, and both WAL/legacy result shapes.

- Runner 在 `projector_callback` 为 `undefined`、模块无法加载或未导出 `project_batch/3` 时拒绝启动，避免占位配置伪装成健康状态。
- `run_partition_once/1` 的调用等待时间改为 `timeout_ms + 1000`，不再无限等待。
- Journal WAL 分页读取返回嵌套 effect 结果 `{ok, {ok, Events}, ServerId}`，legacy leader query 则返回 `{ok, Events, ServerId}`。Runner 现在兼容两种结果，并对未知形状明确报错，不会误当成空结果。
- 单元测试覆盖 callback 缺失/无效、batch size 无效、有界调用超时，以及 WAL/legacy 两种结果形状。
## 3. Current implementation note / 当前实现说明

The runner currently has no concrete callback module. The C2C event produced by the existing `msg_journal_writer` also does not yet carry the full canonical staging envelope needed by `msg_store_repo` and `personal_message_order_repo` (trusted sender/device, message type/action, E2EE metadata, accepted/expiry timestamps, reply snapshot, and schema mapping). Therefore a production PG callback cannot safely be added by simply calling `msg_store_ds:stage_with_sequence`: that function allocates a PostgreSQL conversation sequence and starts its own acceptance transaction, while a projector must preserve the Journal-assigned sequence and atomically commit projection rows with the PG-side projector checkpoint.

当前 runner 尚无具体 Callback。现有 `msg_journal_writer` 产生的 C2C 事件也尚未携带 `msg_store_repo` / `personal_message_order_repo` 所需的完整规范 staging envelope（可信发送者/设备、消息类型/动作、E2EE 元数据、接受/过期时间、回复快照和 schema 映射）。因此不能简单调用 `msg_store_ds:stage_with_sequence` 来冒充生产 PG Callback：该函数会在自己的接受事务中分配 PostgreSQL 会话序号，而 Projector 必须保留 Journal 已分配的序号，并将投影行与 PG 侧 Projector checkpoint 原子提交。

Before implementing the concrete callback, first freeze a versioned C2C event schema and add a repository-layer function that accepts the Journal `partition_seq` as authoritative, writes the canonical message/staging representation idempotently by `event_id`, and updates the projector checkpoint on the same supplied PostgreSQL connection/transaction. It must not allocate a second conversation sequence.

实现具体 Callback 前，必须先冻结版本化 C2C 事件 Schema，并在 Repository 层增加专用事务函数：以 Journal `partition_seq` 为权威序号，按 `event_id` 幂等写入现有 canonical message/staging 表，并在同一个 PostgreSQL connection/transaction 更新 Projector checkpoint。不得再次分配会话序号。
## 4. WAL consumer registration gate / WAL 消费者注册门禁

The runner now validates the Journal runtime contract before starting its polling loop:

- `imboy_journal:storage_engine()` must be `wal`; legacy mode is rejected because its checkpoint APIs return `unsupported_storage_engine`.
- The configured `consumer_id` must be non-empty and must appear in `imboy_journal.required_consumers`. This ensures the Projector is included in the WAL machine's retention-critical minimum checkpoint calculation; otherwise its checkpoint would not protect unprojected payload entries.
- Missing required-consumer registration fails startup rather than running a projector whose progress does not protect the WAL.

Runner 启动轮询前会校验 Journal 运行合同：
- `imboy_journal:storage_engine()` 必须为 `wal`；legacy 模式因 checkpoint API 不支持而拒绝启动。
- 配置的 `consumer_id` 必须非空，且必须登记在 `imboy_journal.required_consumers` 中，确保 Projector 参与 WAL 状态机的最小必要消费者 checkpoint 计算；否则其 checkpoint 无法保护尚未投影的正文日志。
- 未登记的消费者会导致启动失败，不允许出现投影器看似运行、实际却不保护 WAL 正文的情况。
## 5. Page integrity before checkpoint / Checkpoint 前的分页完整性校验

The Projector validates every non-empty page before invoking the PostgreSQL callback. Starting at the requested `FromSeq`, each event must be a map whose `partition_key` equals the requested partition and whose `partition_seq` equals the next expected sequence. A gap, duplicate/out-of-order sequence, wrong partition, or malformed item rejects the page. Neither the PG callback nor the Journal checkpoint is advanced for a rejected page. The same gate applies to both checkpoint API result shapes.

Projector 在调用 PostgreSQL callback 前校验每个非空分页：从请求的 `FromSeq` 开始，每条事件必须是 map，`partition_key` 必须等于请求分区，`partition_seq` 必须严格等于下一期望序号。出现缺口、重复/乱序序号、错误分区或非法元素时拒绝整页，不调用 PG callback，也不推进 Journal checkpoint。两种 checkpoint API 返回形态都经过该门禁。

Tests cover a valid contiguous page, sequence gap, wrong partition, and malformed item. This is a guardrail; it does not replace integration tests against the real WAL API and PostgreSQL transaction.
## 6. First concrete C2C callback / 首个具体 C2C Callback

Backend adds `msg_journal_c2c_projector_callback:project_batch/3` and migration `00000298_msg_journal_projector_checkpoint`.

The callback runs one PostgreSQL transaction per batch:

1. Insert the `(consumer_id, partition_key)` PG checkpoint row if absent and lock it `FOR UPDATE`.
2. Decode and validate every Schema v1 event.
3. Load the active immutable cutover mapping inside the same transaction.
4. Map Journal `partition_seq` to legacy `conv_seq` using the stored mapping.
5. Check all existing staging/formal/archive copies by `msg_id`; an existing row is accepted only if sender, recipient and `conv_seq` match. A missing row for a sequence already covered by the PG checkpoint is treated as corruption.
6. Insert new events into `msg_store_staging` with the existing worker contract fields (E2EE, payload JSONB, sender device, accepted/expiry timestamps, reply snapshot, mapped `conv_seq`).
7. Advance `msg_journal_projector_checkpoint.last_partition_seq` in the same transaction.

Only after this callback returns `ok` does the generic Projector advance the Journal checkpoint. A crash after PG commit replays the same page; the PG checkpoint and identity verification make replay idempotent.

Backend 新增 `msg_journal_c2c_projector_callback:project_batch/3` 和迁移 `00000298_msg_journal_projector_checkpoint`。每批在一个 PG 事务内锁定 PG checkpoint、解码事件、读取 active mapping、映射 `conv_seq`、按现有 staging/formal/archive 身份检查幂等性、写入 `msg_store_staging`，最后更新 PG checkpoint。只有 Callback 返回 `ok` 后，通用 Projector 才推进 Journal checkpoint。

**Not yet production-ready / 尚不能生产启用：** this callback has not been run in Backend CI or a live PostgreSQL integration environment. It is not configured in `application` env and the Projector is not added to the default supervisor. Required next tests: fresh install migration, duplicate replay, conflicting identity, PG rollback, crash-after-PG-commit-before-Journal-checkpoint, and worker consumption of projected staging rows.
## 7. C2C callback validation hardening / C2C Callback 校验加强

- MVP 0.3 cutover preparation now requires `journal_start_seq = 1`. The generic Projector and PG checkpoint both start at zero; non-one origins require an explicit Journal-consumer checkpoint seeding protocol and are rejected rather than silently creating a sequence gap.
- Added a real PostgreSQL integration case to `personal_order_delivery_pg_tests`: insert an active mapping, project a valid Schema v1 event, assert the staging row and PG checkpoint commit, replay the same event and assert no duplicate row, then replay the same `msg_id` with altered payload and assert an identity conflict.
- Replay identity verification now compares sender, recipient, mapped `conv_seq`, message type, action, decoded payload, E2EE metadata, and sender device across staging/formal/archive copies. A matching `msg_id` alone is no longer sufficient.
- The integration case is committed but has not run in CI. This callback remains opt-in and must not be enabled in production until PostgreSQL CI passes.