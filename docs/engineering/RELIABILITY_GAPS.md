# RELIABILITY_GAPS.md — PG30 WAL-only 遗留缺口清单

> 状态口径：本清单只收「**当前代码已验证存在**、且未在本轮车道实施」的缺口。
> 已修复项见 [RELIABILITY_FIX_PLAN.md](./RELIABILITY_FIX_PLAN.md) §1；
> 验收矩阵见 [RELIABILITY_ACCEPTANCE.md](./RELIABILITY_ACCEPTANCE.md)。

## G1（P0·结构性，属主已裁决延后）：E2EE room-key 停库断路

- **现象**：E2EE 会话的 room-key 分发链路依赖 PG 侧存储/查找；停库期间新
  room-key 无法入 WAL-only 路径，端上收不到房间钥匙（消息本体可用、
  加密会话不可开）。AUDIT Phase 3 判 **FAIL**。
- **属主记录**：pg30-status.json「按属主决定延后另立卡 E2EE-in-WAL」、
  Issue #238。本车道不跨属主决定实施。
- **最小修法设计**（供立卡参考，未实施）：
  1. 短期：journal 增独立事件类型 `e2ee.room_key.relayed`（区分
     `policy_violation` 拒绝与普通 relay），复用现有 admit/幂等/租据面；
  2. 正解：room-key 信封（端到端密文）作为 WAL 事件体透传——journal 全程
     不可见明文，无安全性降低；key 查找表 PG 恢复后由 WAL 事件回填。
- **红线**：任何「明文过 journal」或「E2EE 会话降级明文」的方案一律不接受。

## G2（P1★窗口 4 新发现）：冷节点停库窗 WS attach 不可用（W-1）

- **实测**（window-bc-20261214T144925Z）：停库窗内 VM 重启（boot ok、listener
  在）后，三角色重连全部被 HTTP 503 拒（`websocket_handler` attach/auth 链
  `{error, unavailable}` 分支）；而**重启前已 attach 的会话在停库窗内持续
  收发正常**（SERVER_ACK/投递证据连续）。
- **根因**：attach 的设备权威校验（did→user_device/会话权威）依赖 PG；
  #283 的停库 attach 修法走节点本地缓存（授权剩余有效期），VM 重启清空
  node-local 缓存 → 冷节点 attach 只能回源 PG → 不可用。属「停机中节点
  重启」子场景的第二层缺陷（第一层=msg_store boot 崩树，已修 26d34a6e0）。
- **影响**：停库窗内发生节点重启时，断线客户端在 PG 恢复前无法重新上线
  （fail-closed，无假成功；存量在线会话不受影响）。s2c_pg30.py 场景 A
  单连接贯穿设计不受此影响。
- **修法方向**（未实施）：设备/会话权威入 journal（WAL 事件承载
  session/device 注册，Ra 重放后冷节点可离线校验）；或 attach 允许以
  journal 内存活的设备注册证据完成校验。

## G3（P1）：AI agent 家族未接 journal

- D1 修复后 agent reply/proactive/observer 在停库期 **fail-closed 不假成功**
  （可见错误、不丢账），但仍不可用——持久化走 msg_store staging，需 PG。
- 中期方案：复用 bot journal-only 链路（`msg_journal_bot_lease` 模式），
  三处发送点切换 journal 事件类型。工作量：中；依赖租据面复核（bot 通道
  已实证同形状可用）。

## G3（P1）：`journal_lease_tenant` 安装器缺口（I-P1-3）

- 全部安装形态（compose/helm/native-shell/源码 example）均不渲染
  `{journal_lease_tenant, {dedicated, …}}`；缺省装完 → cutover/租据/企业路径
  全部拒答 → WS attach 阶段 1013。读侧 ~20 处依赖该键。
- 演练栈以 sys.config 补丁注入验证形状可用（AUDIT 6.1）。修法：三安装形态
  渲染该键（tenant 名取部署标识），并加入安装后冒烟门。

## G5（P1）：`sys.config.example` 幽灵 cluster_nodes（I-P1-4）

- `sys.config.example:224` 的 `cluster_nodes` 指向不可达节点 → cache_sync
  永卡 `recovering` → readyz 永 503（演练栈实测：`IMBOY_CLUSTER_NODES="[]"`
  显式单节点后恢复）。修法：example 注释化或空表；启动时非空列表强制可达
  校验（fail-fast）。

## G6（P2）：disk_guard 全形态零接线（I-P2-3）

- `imboy_journal` 的 disk_guard（WAL 盘满保护）无任何安装形态启用，默认关。
  长窗停库+高流量下 WAL 无上限增长是理论风险面。修法：渲染启用 + 显式
  `disk_max_bytes`/`min_free_bytes` 预算键（**缺预算即 fail-closed 拒启是
  现行合同，勿绕过**）；readiness 聚合其 status；prometheus 专项告警。

## G7（P2）：蓝绿 sys.pro.config journal 段漂移门（I-P2-5）

- 生产蓝绿部署对 sys.pro.config 的反向覆盖不含 journal 段校验；data_dir
  可漂移到容器临时层。修法：构建期校验 journal data_dir 为宿主绝对路径。

## G8（过程）：可靠性验收套件未入 CI 门禁

- run-pg.sh / device/run.sh / cross/run.sh 在 main 上静默腐烂（本轮修复五层
  陈旧才恢复绿）；CI 仅跑 python oracle 与 inventory check
  （backend-ci.yml:271-273）。建议：三 runner 加入 nightly（或 PR 触发的
  快照轨道），防再腐烂。

## G9（NOT RUN——如实记录，非缺陷）

s2c_pg30.py 引擎自身标注的未覆盖面（引用其 protocol_probe_pass 输出）：
raw_raft_quorum_audit / raft_consumer_checkpoint / leave_before_delivery /
all_durable_s2c_actions / deployment_sha_attestation=NOT_RUN；
issue_223_release_acceptance=BLOCKED；host_flutter_sqlite 与
physical_device_ui 未在本车道执行（无 Flutter 候选检出/真机）。
另有既有车道遗留（见项目记忆）：端上渲染、真机补拉、INT-10/50 在线实证。
