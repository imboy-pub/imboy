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

## G4（P1）：`journal_lease_tenant` 安装器缺口（I-P1-3）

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

场景 A 新增 NOT RUN：引擎 `check_devices`（逐 DID 离线补拉、重复设备 ACK）
未执行——引擎在租约墙处被服务端关闭（G13），post-restore 段没有运行；PG 侧
对账已由 `s2c/scenario_a_reconcile.py` 用引擎同名函数补做（6/6 PASS）。

## G10（P1·设计裁决，待属主拍板）：授权租约墙——30 分钟连续停库内必然出现拒绝窗口

- **机制**（代码 + 实测，证据见 `receipts/pg30acc-scenario-a-receipt.json`）：
  1. WAL-only 面每个动作都要带授权租约（`msg_journal_auth_lease`）。租约只能在
     PG 可读时签发（签发要读用户/设备/会话/关系/策略权威事实），寿命
     `journal_lease_ttl_seconds=1800s`；Journal 侧 `imboy_journal_lease` 的
     `MAX_LEASE_MS=1800000` 是同一上限（窗口更长的 proof 直接非法）。校验同时
     看墙钟与单调钟（`check_time`），**没有提前量**：探针按真实签发路径签
     120s 租约，+110s 仍 ok、+120s 即 `expired`。
  2. **会话租约**（接收、C2G 发送等 session proof 面）锚在最后一次 PG 背书的
     签发：attach 及每次应用层心跳（`renew_heartbeat`）。停库期心跳无法续签。
  3. **C2C 每 peer 租约**锚在该 `(token, peer)` 上一次 PG 背书的签发：首次
     发送、过期后惰性重签、围栏失配清除后重签、或客户端 `journal_c2c_lease`
     预热帧（`msg_c2c_logic:prepare_journal_lease/3` 无条件重签，Flutter 打开
     会话时发）；**不随心跳刷新**。L2 节点级缓存按
     `Sid = sha256(access token)` 作用域，同 token 的新连接直接复用剩余寿命
     ——重连不刷新墙（压缩诊断：新连接首发后 L2 的 `issued_at` 纹丝不动）。
- **实测**（场景 A，停库 1800.2s，PG 于 16:12:08.99Z 恢复可达）：

  | 连接 | 锚点 | 墙 | 实测首个被拒 |
  |---|---|---|---|
  | 侧车三角色（连接即发预热帧；无应用层心跳） | 15:41:47.9Z | 16:11:47.9Z | 16:11:48.8Z（停库 T+1782.5s，PG 可达前 20.2s） |
  | 引擎 alice 的 C2C 删除（不发预热帧，复用被杀的首跑在 15:35:52.97Z 签发的旧租约） | 15:35:52.97Z | 16:05:52.97Z | 第三波 T+1710（16:10:36Z 发送） |
  | 引擎 alice 的会话（attach 15:41:56Z；C2G 删除/心跳） | 15:41:56Z | 16:11:56Z | C2G 第三波仍接受；16:12:06Z 心跳被服务端关闭 **1013 `session_check_unavailable`** |

  - 墙后行为（压缩诊断逐帧实证）：C2C 文本被拒 `S2C/service_unavailable`，
    C2C 删除被拒 `status=rejected reason=lease_storage_unavailable
    retryable=true`，每次约 5s（签发读 PG 超时后才拒）；同一 socket 的 C2G
    删除在其会话租约到期前仍 15ms 接受。
  - 时间完整性：引擎 1790 个停库采样最大间隔 <3s，墙钟与单调钟 1800s 累计
    偏差 +11.6ms、无跳变——拒绝不是时钟问题。
- **结论**：TTL 恰等于要保障的停机时长。即使所有租约都在停库起点签发，PG
  恢复延迟也保证存在拒绝窗口；而 C2C 每 peer 租约的锚点往往更早，**对某个
  peer 的 C2C 可能在停库开始后任意时刻失效**（剩余寿命在 (0,1800s] 内分布）。
  验收目标 (1)「停机 30 分钟内核心聊天持续可靠运行」在当前常量下不可能达成。
- **可选处置（本车道未实施：跨仓协议常量 + 安全姿态变更，须属主裁决）**：
  1. **接受并写入 SLO**：WAL-only 连续性保障 =「距最后一次 PG 背书签发
     ≤1800s」；部署文档明示；客户端对 `lease_storage_unavailable` /
     `service_unavailable`（retryable）退避重试，1013 后重连。
  2. **抬高上限并重锚**：`journal_lease_ttl_seconds` ≥ 1800 + 心跳间隔(60s)
     + 恢复余量（建议 ≥1920s），**同时**抬 Journal `MAX_LEASE_MS`（协议
     常量，须走版本化机变更、两仓同步）；并让 C2C 每 peer 租约随心跳重锚
     （或心跳时对活跃 peer 预热），否则 C2C 仍会提前失效。代价：停库期授权
     陈旧上界从 30 分钟升到约 32 分钟以上（停库期撤销本就无法生效）。
  3. **停库期滑动续租**：以 Journal 围栏为权威延长仍有效的租约并设硬上限。
     改动最大、安全模型变化最大。
- **红线**：不接受任何「跳过租约校验」的运行时开关。

## G11（P3）：非心跳连接的恢复不对称

- 实测：PG 恢复后，C2C 在下一次发送即惰性重签自愈（侧车 alice/bob/carol
  恢复后分别 104/52/54 次发送被接受）；会话租约只在应用层心跳时续签，从不
  发心跳的连接其 C2G 持续被拒（侧车 bob 连拒 56 次至运行结束 16:16:46Z，
  零恢复）。真实客户端 60s 心跳 → 最多一个心跳间隔内自愈，无需人工。
- 修法方向（未实施）：C2G 发送路径在 session proof 过期且 PG 可读时惰性
  续签并重试（对齐 C2C 路径）。未实施原因：触及授权路径末段，收益仅限
  不发心跳的非标准客户端。

## G12（P2·可观测性）：租约墙事件零日志

- 墙路径（`c2c_proof` 失败、`check_lease_authority` 判过期、1013 关闭、
  `prepare` 失败）除 PG 连接池 `econnrefused` 洪水外没有任何业务日志或
  指标；lager 在停库期对超过 50 条/秒的日志限速丢弃 → 事后无法从服务端
  日志归因拒绝原因（本轮只能靠客户端帧 + 受控实验）。
- 修法：拒绝与关闭路径打结构化日志/计数器（reason、租约年龄、peer 维度，
  不带 PII），并对 PG 池崩溃日志做限流聚合。

## G13（harness）：引擎在墙处终止，恢复后对账段不执行

- `s2c_pg30.py` 引擎单 socket 贯穿、固定波次 0/900/1710。会话墙一到即
  `ConnectionClosed` → post-restore 对账段没有运行（本跑由
  `s2c/scenario_a_reconcile.py` 以引擎同名函数补做 PG 侧对账 6/6；设备侧腿
  NOT RUN）。只要租约锚点早于停库起点 1710s 以上，第三波就会落在墙后。
- 本次已补留痕：拒绝帧 `status/reason/retryable` 进 `sender_reply`、
  `heartbeat_closed` 关闭码、`probe_incomplete_leaf` 叶子异常类型。
- 建议：把恢复后对账放进 `finally`，墙后重连完成设备侧腿。
