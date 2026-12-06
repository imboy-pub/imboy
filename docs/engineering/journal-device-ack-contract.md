# Journal 设备 ACK 事件通道契约（backend 实施版）

> 冻结真源：`_task_packages/IMBoy_MVP03_SYNC25_WAL_ONLY_20261206/reports/m08a/C04-A-contract-freeze.md`。
> 本文是该冻结稿 backend（S2）侧的落地契约文档；冲突时以冻结稿为准。

## 1. 事件与分区

| 项 | 值 |
|---|---|
| event_type | `sync.device_ack.v1`（schema_version=1，producer_id=`device_ack_service`） |
| Journal 分区 | `devack:{uid}:{did}`（一设备一分区；单写入者→事件序=分区序；纯 append，无 cutover/lease 语义） |
| event_id = idempotency_key | `devack:{uid}:{didlen}:{did}:{partition_key}:{applied_seq}`（确定性同值→重发=机器幂等去重） |
| payload | `{env, uid, did, partition_key, applied_seq, last_event_id, protocol_version:1, committed_observed}`（uid/did=服务端连接上下文盖戳；committed_observed=审计字段，不参与 CAS） |
| PG 投影 | `device_sync_cursor`（迁移 316），CAS UPSERT：`WHERE device_sync_cursor.acked_seq < $applied_seq`，重放=0 行幂等 |

`partition_key`（payload 内）= C2C 计数域游标键 `c2c:{min_uid}:{max_uid}`（ADR §7），范围仅 `["c2c"]`；设备只能 ack 自己参与会话（uid ∈ 键内两 uid，入口校验）。

## 2. committed_seq 来源（GAP-4）

- **Journal 侧（主，PG 停机可用）**：`list_partitions/0` 高水位 + `partition_cutover/2` 映射 → `conv = conv_start + (HighSeq - journal_start)`；HighSeq=0 时 committed=conv_start-1；unowned/查询失败=无权威观测。进程缓存 ≤1s（`imboy.device_ack_committed_ttl_ms`，0 关闭）。
- **PG 侧（offline 响应）**：`msg_store` 该 uid 会话域 `max(conv_seq)`（L3 owner；路径依赖 PG）。
- **下行**：在线投递信封 `committed_seq` 与 `conv_seq` 同级并入（投递时观测，`message_ds:offline_envelope/2`，无观测值不补键）；`/msg/offline` C2C 响应节新增响应级 `committed_seq`（行不加列）。

## 3. WS 帧契约（v2 JSON 第一载体，帧类=默认 FRAME_TYPE_MSG_S2C，禁 0x03）

上行（flutter→server，标准 v2 限流业务路径）：`{"id":xid,"type":"C2C","action":"device_ack","payload":{env,uid,did,partition_key,applied_seq(十进制字符串),last_event_id,protocol_version}}`

下行 CONFIRM：`{"action":"device_ack_confirm","partition_key":..,"acked_seq":"..","correlation":last_event_id}`——`acked_seq` 恒=已接受的 applied_seq（投影收敛是异步事实）。

下行 REJECT：`{"action":"device_ack_rejected","partition_key":..,"reason":"...","correlation":last_event_id}`；reason ∈ `ACK_REJECTED_AHEAD` | `ACK_REJECTED_TRANSIENT`（`ACK_REJECTED_NON_MONOTONIC` 为保留协议位，本后端不发出）。

## 4. 服务端处理顺序（T04 §6）

① 会话/租约门（WS 认证 + journal_auth_context 一致性，fail-closed）→ ② uid/did 连接上下文盖戳（不采信帧值）→ ③ committed 查询→AHEAD 校验（applied_seq > committed → AHEAD 拒）→ ④ `imboy_journal:append/2`（Ra 持久）→ ⑤ CONFIRM。duplicate → CONFIRM 同形（幂等）。journal 不可达/超时/committed 不可建立 → `ACK_REJECTED_TRANSIENT`（fail-closed，flutter 重试队列退避）。

## 5. 幂等/重放/停机边界

- 幂等双保险：机器 idempotency（同 event_id → duplicate CONFIRM）+ 投影 CAS（stale applied → 0 行）。
- devack 分区投影 checkpoint=`(postgres-projector-v1, devack:{uid}:{did})`；设备游标表不是 checkpoint（ADR-4/C-02：设备 ACK 不推进 L5/L6）。重建=checkpoint 归零+清表全量重投影（确定性 fold）。
- 分型隔离：devack 事件 decode 失败 → WARN+skip+checkpoint 越过该位，**绝不** halt 消息投影；c2c 分区事件损坏仍 fail-closed halt（F-M09-02 不变）。
- PG 停机+journal 可用：ACK 照常 CONFIRM，投影恢复后追平；撤权会话帧到不了 append（入口第一道门），已入库 ACK 不回滚。

## 6. manifest 契约

`message_contracts.journal_device_cursor = {"version":1,"partitions":["c2c"]}`；`app_manifest_handler:message_contracts/0` 逐契约 supply-合并（失败只丢自己 key）。供给时序=部署合同：迁移 316 先于 release 启动（expand-then-contract），零 Feature Flag——契约出现即全链已在，缺键=flutter 休眠机零接触。

## 7. 边界声明（不重做）

不改 journal 仓（零代码改动，pin 7c9b4c4d 不动）；不动 msg_delivery 消息级账本；不动 legacy 毫秒游标权威；不动 checkpoint 语义；不动 C2G/S2C（授权流重编号+skip 另卡）。NON_MONOTONIC 同步校验不做（PG 停机期无权威 acked 可查——冻结稿 §4 显式偏差声明，权威 CAS 在投影事务）。
