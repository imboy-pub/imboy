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

场景 A 的 NOT RUN（第二跑，候选 967d271d6）：引擎内 `check_devices` 与
`post_restore_complete` 未执行——引擎的恢复段被旧式离线补拉 503 阻断（G15）。
PG 侧由引擎 post-restore 段完成（5/5 墓碑投影 + 负向收件箱 4 设备）；设备侧腿
已用 `s2c/scenario_a_device_legs.py` 在恢复后状态独立跑通（5 设备全 PASS，
`device-legs-20261214T205125Z`，恢复后 529s 执行，非恢复时延测量）；首跑
（引擎在墙处被关闭，G13）的 PG 对账仍由 `s2c/scenario_a_reconcile.py` 补做
（6/6 PASS）。`host_flutter_sqlite`、`physical_device_ui` 仍 NOT RUN。

## G10（P1·已修复，FIX_PLAN R3-12）：授权租约墙——30 分钟连续停库内必然出现拒绝窗口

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
  - 第二跑（候选 967d271d6，停库 1800.216s，PG 于 20:42:36.684Z = T+1802.153s
    可达；数字取自收据 `candidate_run`）：预置的 C2C 每 peer 租约（20:02:51.338Z
    签发，TTL=1800s）墙在 **T+1216.8s**（20:32:51.338Z）；第三波（T+1710 发送）
    C2C 删除 6.0s 后于 20:41:10.535Z 被拒 `status=rejected
    reason=lease_storage_unavailable retryable=true`（重放 20:41:15.545Z 再拒），
    同 socket 的 C2G 删除 20:41:15.553Z 仍 accepted（seq 10）；连接即签发租约的
    侧车墙在 20:42:26.948Z（T+1792.4s），首个被拒应答 20:42:27.5Z（T+1793.0s）
    → 死尾 ≥9.2s；引擎心跳 20:42:35.529Z 被关闭 `1013 session_check_unavailable`
    （T+1801.0s）；停库期心跳仍得 pong 但每次 ~1.0s（签发读 PG 超时，未续签）。
    1791 个采样最大间隔 1.012s、墙钟偏差 −4.5ms。两跑（1800.178s / 1800.216s）
    给出同一结论：TTL 与窗口等长，停库 30 分钟内必然出现拒绝窗口。
- **结论**：TTL 恰等于要保障的停机时长。即使所有租约都在停库起点签发，PG
  恢复延迟也保证存在拒绝窗口；而 C2C 每 peer 租约的锚点往往更早，**对某个
  peer 的 C2C 可能在停库开始后任意时刻失效**（剩余寿命在 (0,1800s] 内分布）。
  验收目标 (1)「停机 30 分钟内核心聊天持续可靠运行」在当前常量下不可能达成。
- **可选处置（属主已批准 Option 2，由 R3-12 实施；原选项备查）**：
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
- **已实施（R3-12，2026-12-15；属主批准 Option 2）**：
  1. **Journal 机器 v59（`imboy-journal` @ `d8a3e771`）**：普通租约上限
     `MAX_LEASE_MS_V2=2040000`（`MAX_LEASE_MS_V2_VERSION=59`）；
     `valid_for_command/3` 按 `Meta.machine_version` 门控——v59+ 命令用 2040000ms，
     v58 及更早命令保留 1800000ms（确定性重放/混合版本窗口）；`wal_machine`
     版本 59，RTC 发送/信号路径改用 `valid_for_command/3`。2040s 口径 = 30 分钟
     停机 + 4×60s 客户端心跳间隔：最坏情况下停库起点租约已老化近 1 个心跳间隔，
     再覆盖下一心跳、允许丢 1 次心跳与恢复余量（原拟 1980=1800+3×60，实施时按
     最坏租约年龄修正为 2040）。
  2. **imboy 侧（`36eee52a3`）**：`RA_PROOF_MS=2040000`；13 处
     `journal_lease_ttl_seconds` 默认值 2040（sys.config.example、native-shell
     render、各签发/缓存调用点）；C2C 每 peer 租约新增
     `msg_journal_c2c_lease_cache:reanchor/3`——仅在剩余寿命 ≤ TTL−60s 时用同一批
     PG 权威事实重签（预算 1s），附在 attach / heartbeat 签发成功路径之后
     （签发失败不调用、不阻塞心跳、不复活已撤权围栏）；新增每会话 peer 索引
     （L2）与 `clear/2` 清理。运行节点实签验证：`seed` 预热帧 L2 lifetime=2040.0s，
     Journal v59 受理 2040s proof。
- **第三跑实测（候选 `cb72e2833` / journal `d8a3e771`，
  `window-a-20261214T224946Z`）**：停库 **1800.424s**（1791 采样，最大间隔
  1.020s，墙钟偏差 −1.7ms）；删除 **6/6 accepted、0 refused**；引擎
  `failed_sender_checks=0`、`socket_lost=None`、无 1013 关闭；侧车 1960 次发送
  = **1960 ACK + 0 拒绝 + 0 无应答**；预置种子租约原墙 T+1456.3s（早于第三波
  T+1711.0s），因 attach/心跳重锚续期而第三波 accepted；恢复后 6/6 墓碑投影
  18.664–21.871s 首次观测到；引擎内 `check_devices` 五设备 PASS，
  `post_restore_complete` 置位。单测：journal `rebar3 eunit` 142/0（lease 17 例：
  v59 接受 2040000、v58 拒、2040001 拒、Ra 到期、撤权）；imboy 聚焦 19/19；
  `make dialyze-check` GREEN（177 基线，0 新增）。详见 ACCEPTANCE §3.1 与收据
  `candidate_run`。
- **残余权衡（如实记录）**：停库期授权陈旧上界由 30 分钟升至 34 分钟（2040s）；
  停库期撤权本就无法生效（依赖 PG 权威事实），签发前 PG 事实读取与 Journal
  围栏校验均未放宽；未引入任何跳过租约校验的运行时开关。

## G11（P3，发送侧已修）：非心跳连接的恢复不对称

- **实测（首跑，imboy=18b56791f，无应用层心跳的侧车）**：PG 恢复后 C2C
  在下一次发送即惰性重签自愈（alice/bob/carol 恢复后分别 104/52/54 次
  发送被接受）；会话租约只在应用层心跳时续签，从不发心跳的连接其 C2G
  持续被拒（bob 连拒 52 次至运行结束 16:16:46Z，零恢复）。真实客户端 60s
  心跳 → 最多一个心跳间隔内自愈，无需人工。
- **已修（发送侧，commit `3a47136b1`，FIX_PLAN R3-8）**：C2G 文本/动作与
  群删除的会话证明在本地租约校验为 `expired` 时，按心跳同款路径重签一次
  再复核（必须读到 PG 权威事实，从不复活已吊销的围栏）。第二跑实测：不发
  心跳的 bob2 恢复后 C2G **55 次全接受、0 拒绝**（首 ACK 20:42:36.793Z；首跑
  同角色恢复后 52 次全拒至结束）；压缩 g11 腿（TTL=120s）墙后仍拒
  （1006/1005ms 显式拒绝、未被绕过）→ PG 恢复后同 socket 零心跳首发即续签
  （34ms ACK / 5ms accepted）。带 60s 心跳的侧车 alice2/carol2 在恢复后到
  下一次心跳（20:42:56.1Z，since_connect 1829.2s，3–4ms）前仍被拒 8/4 次，
  随后恢复（首 ACK 20:42:59.960Z / 20:42:58.959Z）。
- **残余（未修）**：接收侧（投递、离线补拉用的 `proof/1` 复核）仍只认
  handler 上存的那张租约——不发心跳的 socket 恢复后能发不能收，直到下一次
  心跳或重连。不修的原因：接收路径在一次 Ra 等待前后复核同一张租约，另签
  会改变投递语义，并给扇出路径在停库期加上 PG 读。
- **客户端侧建议**：把「60s 应用层心跳」写入第三方接入文档（属主 12-10
  已裁决大小写 PING 都必须续租，同一动机）。

## G12（P2·可观测性）：租约墙事件零日志

- 墙路径（`c2c_proof` 失败、`check_lease_authority` 判过期、1013 关闭、
  `prepare` 失败）除 PG 连接池 `econnrefused` 洪水外没有任何业务日志或
  指标；lager 在停库期对超过 50 条/秒的日志限速丢弃 → 事后无法从服务端
  日志归因拒绝原因（本轮只能靠客户端帧 + 受控实验）。
- 修法：拒绝与关闭路径打结构化日志/计数器（reason、租约年龄、peer 维度，
  不带 PII），并对 PG 池崩溃日志做限流聚合。

## G13（harness，已关闭）：引擎在墙处终止，恢复后对账段不执行

- 首跑：`s2c_pg30.py` 引擎单 socket 贯穿、固定波次 0/900/1710，会话墙一到
  即 `ConnectionClosed` → post-restore 对账段没有运行（由
  `s2c/scenario_a_reconcile.py` 以引擎同名函数补做 PG 侧对账 6/6；设备侧腿
  NOT RUN）。
- 已修（commit `29bddc8f3`，FIX_PLAN R3-9）：波次循环抽成 `outage_waves/6`，
  socket 错误作为返回值——采样继续到 1800s、未发出的阶段记 `not_attempted`、
  恢复后对账与设备侧腿照常执行；判定仍因丢失 socket 而失败。第二跑结果见
  ACCEPTANCE §3/§5。

## G14（P2·可诊断性）：WS 兜底把内部崩溃回成 `invalid_json`

- `websocket_handler` 的帧处理兜底对任何异常都回
  `S2C/invalid_json`（「消息格式错误」），崩溃原因只进服务端日志
  （`json_message_error`）。本轮定位侧车配置缺陷时，客户端看到的是
  「消息格式错误」，真实原因是服务端在 `ec_cnv:to_integer("bob")` 抛
  `badarg`——客户端与排障都被引向错误方向。
- 修法：兜底按错误类别区分「客户端校验错误」与「内部错误」（后者
  retryable、不带消息体），并带可关联的请求 id；`to` 等字段的类型校验前移。

## G15（P1·可用性，第二跑恢复段抓获）：旧式（无游标）离线补拉持续 503

- **现象**：引擎 `s2c_pg30.py` 的离线拉取只带 `did`+`limit`，ALICE2（did
  88021）得到 HTTP 503，同设备的游标拉取（`c2c_cursor=wal:start`）200 且
  5 条待补 C2C 全在（2 页，第 1 页 0 行、第 2 页 5 行）。只读/对照探针
  `legacy_offline_pull_probe.py`（`legacy-pull-probe-20261214T205456Z`）在
  同批 5 设备实测：ALICE2 旧式 503 vs 游标 200；其余 4 设备旧式 200
  （ALICE 819 行、BOB 400、BOB2 50、CAROL 402）。用公开 `offline_ack` 把
  ALICE2 的 5 条待补确认掉（processed_count=5）后，旧式**仍然 503**，
  游标 200/0 行。
- **根因**（`src/msg_journal_c2c_offline.erl`）：`scan/4` 的扫描预算
  `SCAN_MAX=512` 按留存引用条数扣减（`acknowledged=true` 的引用也占预算）；
  无游标请求的游标固定为 0（`cursor(undefined) -> {ok, legacy, 0}`）。设备
  最早的未确认引用之前若已有 ≥512 条已确认引用，整页被过滤 →
  `response(legacy, [], _After, true) -> {error, unavailable}` → 503：刻意
  fail-closed（时间戳客户端无法从全过滤页续扫，宁可拒答也不报「拉完了」），
  但每次重试从 0 重扫，而引用要等 Journal 重放窗 `C2C_REPLAY_WINDOW_MS`
  （1 小时）过期才回收 → 活跃设备在这 1 小时内持续 503；`journal_message_pages`
  先取 C2C 再取 C2G，C2C 的 503 同时带走 S2C/C2G 段（`offline_unavailable`
  → handler 503）。
- **影响**：时间戳式客户端（不带 `c2c_cursor` 的旧客户端/集成）对活跃设备的
  离线补拉与 S2C 通知持续 503（fail-closed：不丢账、不假成功）；Flutter
  客户端（`lib/service/message_offline.dart:511` 恒带 `c2c_cursor`，初始
  `wal:start`）不受影响。引擎已改为受支持客户端合同（带
  `c2c_cursor=wal:start`，commit `6882bcafb`）；旧式子句无单测覆盖。
- **修法方向（未实施，需设计）**：(a) 弃用无游标形态并写文档；(b) 让已确认
  引用不占扫描预算（须有界，防大窗退化为全表扫描）；(c) 在 journal 侧为旧式
  客户端记「上次扫描位置」以跨请求续扫。

## G16（P2·延迟/可观测性）：停库期 webhook 入站 503 约 24s 才返回

- **实测**（`webhook-outage-probe-20261214T221042Z`，候选 `b75ce1c7e`，
  PG 短停 24s）：未知 token 在 PG 运行时 **404 not_found**（13ms）；PG 停库
  时 **503 storage_unavailable** 耗时 **24028ms**（两次复跑 24017/24028ms）；
  PG 恢复后 **404 not_found**（25ms）。首版探针的 20s HTTP 超时先被客户端
  切断（`webhook-outage-probe-20261214T220752Z`）。
- **根因（未深挖）**：`channel_webhook_ds` → `elib_pg:one/2` → `query_ro` →
  `with_conn`（本栈 `dependency_guards=undefined` → 无调用方时限的
  `with_conn_legacy(pgsql, Fun, 3, 1000)`：`pooler:take_member` 默认无限等 +
  重试退避）；停库期连接池成员反复 `econnrefused` 重启，请求要等完整重试链
  才拿到 `{error, no_connection}` → 503。调用方（webhook 发送方）通常超时
  远短于 24s 会当作超时重试（未发布任何消息，幂等）。
- **修法方向（未实施）**：给入站读路径加显式读取预算（类似 journal 租约
  签发的 1s 预算或 dependency_guard 的 timeout_ms），超时即回 503；或启用
  `dependency_guards` 的 pgsql 策略；文档写明客户端超时建议。
