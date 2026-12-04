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
