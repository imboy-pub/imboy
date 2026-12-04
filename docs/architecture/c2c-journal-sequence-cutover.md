# C2C Journal Sequence Cutover Mapping / C2C Journal 序号切换映射

Status: implementation primitive only; not production-wired.

## Why direct sequence reuse is unsafe / 为什么不能直接复用序号

Existing C2C conversations already have PostgreSQL-owned `conv_seq` values allocated by `personal_message_order_repo`. A new Journal partition starts its own `partition_seq` domain. These counters do not necessarily share an origin. Writing Journal `partition_seq` directly into `conv_seq` can move the conversation sequence backwards or collide with legacy messages.

现有 C2C 会话已经由 PostgreSQL 的 `personal_message_order_repo` 分配 `conv_seq`。新 Journal 分区有独立的 `partition_seq` 起点。二者不保证同源，直接赋值可能导致会话序号倒退或与历史消息冲突。

## Mapping / 映射规则

For each conversation, persist an immutable cutover tuple:

- `journal_start_seq`: first Journal sequence accepted under Journal authority.
- `conv_start_seq`: next conversation sequence after the legacy PostgreSQL high-water mark at the cutover barrier.

For every Journal event at or after the barrier:

```
conv_seq = conv_start_seq + (partition_seq - journal_start_seq)
```

The Backend primitive is `msg_journal_c2c_sequence:map/3`. It rejects invalid inputs and any Journal sequence before the cutover barrier.

每个会话必须持久化不可变切换元组。切换屏障先冻结/排空旧 PG 接受入口，读取该会话所有 staging、formal、archive 副本中的最大有效 `conv_seq`，并确定 Journal 新写入起点。映射记录必须先持久化，之后才能接受 Journal 消息。

## Required cutover transaction / 必须具备的切换屏障

1. Stop new legacy C2C accepts for the conversation (or use a per-conversation fenced ownership epoch).
2. Drain/resolve all in-flight PG acceptance transactions.
3. Compute the legacy high-water mark across `msg_store_staging`, `msg_c2c`, and `msg_store` using the same canonical conversation key and identity rules as the existing repository.
4. Record `journal_start_seq`, `conv_start_seq = legacy_high_water + 1`, conversation key, schema version, and cutover epoch in a durable mapping table.
5. Only after that record commits, switch the conversation's acceptance owner to Journal.
6. The projector maps every Journal sequence using that stored tuple; it must never allocate a second sequence.
7. Rollback to legacy writing is not a blind flag flip. It requires a new fenced epoch and reconciliation of all Journal-accepted events first.

## Not implemented / 尚未实现

- Durable mapping table and migration.
- Per-conversation cutover fencing/ownership epoch.
- Legacy in-flight transaction drain.
- Real PostgreSQL projection callback and atomic PG projector checkpoint.
- Reconciliation and rollback procedure automation.
- Integration tests against PostgreSQL and the actual Journal WAL API.

Therefore this module is a pure mapping primitive and its unit tests, not a production projector or proof of PostgreSQL outage autonomy. Do not enable Journal C2C acceptance based on this change alone.

## 2.1 Durable mapping schema / 持久化映射表

Migration `00000297_msg_journal_c2c_cutover` adds `public.msg_journal_c2c_cutover`. The primary key is `(partition_key, cutover_epoch)`; each row records `journal_start_seq`, `legacy_high_water_seq`, and `conv_start_seq`, with a database constraint requiring `conv_start_seq = legacy_high_water_seq + 1`.

The mapping origin fields are immutable at the database layer. Only `prepared -> active -> retired` state transitions are allowed; only one active epoch can exist for a partition. The down migration is intended only before production cutover rows exist.

迁移 `00000297_msg_journal_c2c_cutover` 新增 `public.msg_journal_c2c_cutover`。主键为 `(partition_key, cutover_epoch)`，记录 Journal 起始序号、旧 PostgreSQL 最大会话序号和新会话起始序号，并由数据库约束保证 `conv_start_seq = legacy_high_water_seq + 1`。

映射起点字段由数据库触发器保护为不可变，只允许 `prepared -> active -> retired` 状态迁移；同一分区最多存在一个 active epoch。down 迁移仅适用于尚未产生生产切换记录的环境。

## 2.2 Remaining implementation / 剩余实现

- Repository transaction to lock the conversation, compute the high-water mark across staging/formal/archive rows, and insert the prepared mapping idempotently.
- Fenced activation that drains legacy in-flight writes and changes the per-conversation owner epoch atomically.
- Projector callback that reads the active mapping, applies `msg_journal_c2c_sequence:map/3`, and commits message projection plus PG checkpoint in one transaction.
- Real PostgreSQL integration tests for concurrent prepare, epoch fencing, duplicate projection, rollback, and crash-after-commit replay.

- 尚未实现 Repository 事务来锁定会话、跨 staging/formal/archive 计算历史最大序号并幂等插入 prepared 映射。
- 尚未实现排空旧事务并原子切换会话 owner epoch 的 fencing 激活流程。
- 尚未实现 Projector Callback 在同一事务读取映射、转换序号、写消息并提交 PG checkpoint。
- 尚未完成真实 PostgreSQL 并发 prepare、epoch fencing、重复投影、回滚和提交后崩溃重放测试。
## 2.3 Repository preparation and legacy writer fence / Repository 准备与旧写入入口 fencing

Backend now adds `msg_journal_c2c_cutover_repo:prepare/4`, `activate/2`, and `active_mapping/1`.

- `prepare/4` obtains the same `c2c_order:<conv_key>` transaction advisory lock used by `personal_message_order_repo`, computes the legacy high-water mark across `msg_store_seq`, `msg_store`, `msg_store_staging`, and `msg_c2c`, and inserts/verifies an immutable `prepared` mapping.
- `activate/2` obtains the same lock, thereby waiting for in-flight legacy acceptance transactions to finish, then transitions exactly one prepared mapping to active.
- `personal_message_order_repo:stage_tx/5` now checks for an active Journal mapping under that same conversation lock. If active, the legacy PostgreSQL C2C writer fails closed with `journal_owns_c2c_conversation`.
- This serializes preparation/activation against the existing C2C sequence allocator and prevents old PostgreSQL acceptance from continuing after activation.

Backend 现在新增 `msg_journal_c2c_cutover_repo:prepare/4`、`activate/2` 和 `active_mapping/1`：
- `prepare/4` 使用与现有 C2C 序号分配相同的 `c2c_order:<conv_key>` 事务 advisory lock，跨 `msg_store_seq`、`msg_store`、`msg_store_staging`、`msg_c2c` 计算历史最大序号，并幂等写入/核验 prepared 映射。
- `activate/2` 获取同一把锁，因此会等待在途旧接受事务完成，再将 prepared 映射原子切换为 active。
- `personal_message_order_repo:stage_tx/5` 在同一会话锁下检查 active 映射；激活后旧 PostgreSQL C2C 写入会以 `journal_owns_c2c_conversation` 拒绝。
- 这使切换准备/激活与既有 C2C 序号分配串行化，避免激活后旧 PostgreSQL 接受入口继续写入。

**Not yet complete / 尚未完成：** the Journal-side acceptance path does not yet require/validate the active mapping epoch, and the Projector Callback does not yet read the mapping and atomically insert the message plus PostgreSQL checkpoint. No live PostgreSQL integration test has run for prepare/activate/fencing; this code must remain behind the feature branch until those tests pass.
## 2.4 Reject stale prepared mappings / 拒绝过期 prepared 映射

A prepared mapping is not a reservation: legacy PostgreSQL C2C writes remain allowed while the row is `prepared`. Therefore `activate/3` now reacquires the same conversation advisory lock, reloads the prepared row, recomputes the current high-water mark across all legacy copies, and activates only if it exactly equals the recorded `legacy_high_water_seq`. If a legacy message was accepted after preparation, activation fails with `legacy_high_water_changed_since_prepare`; prepare a new epoch and mapping instead.

prepared 映射不是写入预约：状态仍为 `prepared` 时旧 PostgreSQL C2C 写入继续允许。因此 `activate/3` 会重新获取同一会话 advisory lock、读取 prepared 行、重新计算所有旧消息副本的当前最大序号，只有它与记录的 `legacy_high_water_seq` 完全一致才激活。如果准备后又接受了旧 PG 消息，激活会以 `legacy_high_water_changed_since_prepare` 失败，必须使用新 epoch 重新准备。

Pure validation is covered by `msg_journal_c2c_cutover_repo_tests`. Live PostgreSQL race/fencing integration tests are still required.
## 2.5 Fence every legacy C2C writer / 覆盖全部旧 C2C 写入入口

The ownership fence is applied after the shared conversation advisory lock in both `stage_tx/5` and `formal_tx/5`. This covers staging acceptance and direct formal-table C2C writes; protecting staging alone would leave a bypass around Journal ownership.

旧写入 fencing 已在 `stage_tx/5` 和 `formal_tx/5` 中、共享会话 advisory lock 之后执行。这样同时覆盖 staging 接受路径和直接写正式表的 C2C 路径；只保护 staging 会留下绕过 Journal ownership 的入口。

Added a real PostgreSQL integration case to `personal_order_delivery_pg_tests`: create an active cutover row, assert both staging and direct formal writers fail with `journal_owns_c2c_conversation`, assert neither message row is inserted, then retire (not delete) the immutable mapping fixture.

**Validation pending:** this integration test has been committed but has not yet run against the repository's PostgreSQL CI environment.
## 2.6 PostgreSQL integration coverage for prepare/activate race / prepare/activate 竞态的 PG 集成测试

`personal_order_delivery_pg_tests` now exercises the real repository path: accept sequence 1, prepare epoch A, accept another legacy message at sequence 2, verify activation of epoch A is rejected with the stale high-water error, prepare epoch B against the new high-water, activate epoch B, and verify the legacy staging writer is fenced.

`personal_order_delivery_pg_tests` 现在通过真实 Repository 路径验证：先接受序号 1，准备 epoch A，再由旧 PG 接受序号 2；确认 epoch A 因历史水位过期而激活失败；随后以新水位准备 epoch B 并成功激活，最后验证旧 staging 写入被 fencing。

The test is committed but has not yet run in Backend CI. The direct formal writer fence is also covered by a separate integration case.