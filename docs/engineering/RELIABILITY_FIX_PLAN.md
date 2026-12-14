# RELIABILITY_FIX_PLAN.md — PG30 WAL-only 可靠性修复计划与实施记录

> 仓库：`imboy`（branch `work/pg30-prod-acceptance`，基线 main `8c3a429bb`）与
> `imboy-journal`（@`44816b9e`，未改动）。
> 配套：[RELIABILITY_AUDIT.md](./RELIABILITY_AUDIT.md)（发现与证据）、
> [RELIABILITY_ACCEPTANCE.md](./RELIABILITY_ACCEPTANCE.md)（验收矩阵）、
> [RELIABILITY_GAPS.md](./RELIABILITY_GAPS.md)（遗留缺口）。

## 0. 原则（任务书约束的实现口径）

1. **WAL only**：修复不得给消息主路径增加任何 PG 依赖或开关。
2. **零开关**：不引入 feature flag / 降级开关；行为按部署形态无条件成立。
3. **fail-closed 与自愈并重**：持久化失败必须显式可见（不静默吞、不假 ACK）；
   暂态失败（连接类）必须自愈（重探/重试），不崩不依赖 PG 的面。
4. **最小修复**：每个缺陷先亲读根因（file:line），修最小面，测试钉住合同。

## 1. 已实施修复（全绿回归）

### R1（commit `caaacd159`）Phase 7 首批：agent 族 + webhook + 安装器

| # | 级别 | 缺陷（根因锚点） | 修复 | 回归 |
|---|---|---|---|---|
| D1 | P0 | `ai_agent_reply.erl:174` / `ai_agent_proactive.erl:62` / `ai_agent_group_reply.erl:265` / `agent_task_observer.erl:187`：`_ = msg_store_ds:stage(...)` 吞持久化错误 → 停库期静默丢 + 在线端假成功 | stage 结果显式 case：`{ok,_}` 才 enqueue 推送；失败 `ERROR_LOG` 跳过在线推送（fail-closed，不假 ACK） | ai_agent_reply 12/12、proactive 13/13、group_reply 17/17、observer 13/13 |
| D2 | P1 | `channel_webhook_ds.erl` `find_by_token` 把 `{storage_error,_}` 当「无此 token」→ 停库期 webhook 入站被误拒 401 | 短路 `{error, storage_unavailable}`；logic 层 passthrough；handler 映射 **503**。⚠️ **首版（caaacd159）是假修复**：Repo 把查询失败折叠成空行，该分支不可达，单测用 meck 假合同才过；真修复见 **R3-10（7164b9d49）** | channel_webhook_logic 8/8 + R3-10 的 DS 真故障注入 6 例 |
| I-P1-1 | P1 | native-shell `ReadWritePaths` 缺 journal 数据目录 → systemd 沙箱内 WAL 写失败 | `install -d -m 700` journal 目录 + `ReadWritePaths=$DATA_DIR/backend $DATA_DIR/journal` | native-shell service_templates PASS（套件回到 macOS 既有基线 19 PASS/10 BSD-FAIL） |
| I-P1-2 | P1 | helm deployment 无 journal PVC/mount → Ra log 落容器临时层，重启即丢 | `values.yaml` `persistence.journal 20Gi` + PVC 挂载 + `fsGroup: 10001` | helm template 静态校验 5/5 |
| I-P2-4 | P2 | compose prod service 无 healthcheck（readiness 不含 journal 门） | 复用 dev readiness 形态 | compose config 解析 + healthcheck present |

### R3-1（commit `26d34a6e0`）★P0：停库窗 VM 重启 → boot 崩整树（场景 C 实测抓获）

- **根因**：`msg_store_ds:init` → `msg_store_repo:ensure_table_exists` 在 PG
  不可达时 `{error, no_connection}` → `error({msg_store_init_failed,…})` →
  `msg_store_sup` 崩 → `imboy_sup` 崩 → **imboy 应用拒启**（heart boot 重试
  循环至 PG 恢复）。journal/WS 会话面（零 PG 依赖）被连坐拉倒——违背 WAL-only
  核心目标（验收目标 1「核心聊天持续可靠运行」在「停机中节点重启」子场景破）。
- **修复**：`staging_check/1` 分类——`no_connection`（连接暂态）延后 5s 重探
  自愈（`retry_ensure_table`）；迁移产物缺失（表不存在/权限）维持原 fail-fast
  拒启（「迁移未跑透就拒绝启动」合同不变）；重探期间确认缺表只记 fatal 并停
  止重试，不 crash 已带在线会话的树。readiness 经 `cache_sync`/`journal` 门
  如实降级（无需新增开关，零开关约束保持）。
- **回归**：be01 新增 `msg_store_sup_no_connection_defers_boot_test_`
  （sup 启动成功 + pending 探测态 + 重探翻转 pending）；既有
  `…dependency_failure_rejects_start…`（`staging_schema_unavailable`）保持绿。
  be01 + msg_store_ds_tests + msg_store_sup_tests = 57/57 PASS。
- **实证**：场景 B+C 第 3 跑 T+240 VM 重启 180s 内恢复（见 ACCEPTANCE §窗口）。

### R3-2/R3-3（commit `997611d2e`）验收 harness 修复（非产品代码）

- `run-pg.sh` 五层陈旧（main 基线即红；CI 未门禁此套件=过程发现）：
  缺 `msg_c2g_recipient_snapshot` 表、send_next 期望为 WAL-delivery 前旧合同
  （改为 assertNot：s2cdel 事件 Ra commit 已扇出，PG 投影必须零二次投递）、
  编译清单缺 4 repo 模块、meck 集缺 `current_member_sql/2` 与 `current_member/4`
  （无 passthrough 时未 expect 的原生导出=undef，独立探针实证）、缺
  `msg_journal_c2g_member_rejoin` 表且读者位置须更新到新窗口 floor
  （`pg_high_water+rejoin+1`；Expected 两列表在新 floor=10 下重算不变）。
  终态 rc=0，五里程碑行全过。
- pg30acc 窗口 harness：bootstrap `$HERE` 未定义（token_for 炸）、
  run_window_bc 用系统 python3（无 websockets → 流量零发）、`PG_USER/PG_DB`
  未落 acc.env 被 `set -u` 杀。
- 归因澄清（stash 基线对照）：`msg_store_worker_tests` 裸 VM 6 挂（undef via
  pure_mock_fixture）= 既有轨道不匹配（eunit_runner 轨道套件），与本轮无关。

### R3-4（commit `18b56791f`）s2c_pg30 oracle 合同迁移

场景 A 首跑实测：S2C 删除**受理成功**（停库中 WAL-only 路径工作正常）但
回执被引擎判 `invalid_receipt`——#281/#283 已把回执从 `payload.wal{}` 嵌套
迁到帧顶层 `journal_event_id/partition_key/s2c_seq + status=accepted/
rejected+reason`（`msg_journal_s2c_delete:accepted/7` 与 `reject/4` 现行
合同）。分类器与 oracle 夹具同步迁移：event_id 正则
`s2cdel:[0-9A-F]{64}`（大写 hex，`binary:encode_hex` 实证）、partition
绑定、seq>0、`target_msg_id`/`to` 绑定全保留；`status=rejected` 族为
explicit refusal。断言强度不降（新增 target/status 缺失负例）。
oracle 19/19 绿。

### R3-5（commit `8d4b732a4`）pg30acc 场景 A driver 与窗口门

run_window_a.sh（场景 A 编排+REPO_ROOT 层级修正）、window 门改为
listener 有响应即 boot 成功（停库窗 cache_sync=recovering → readyz=503
是如实状态）、ws_load 补 `--did`、journal_restart.escript 补 `-name`。
窗口 5 实证：ACK 闭环全程闭合、场景 B WAL 重放执行成功。

### R3-6（commit `fe4218cbe`）s2c 引擎留痕：拒绝原因、关闭码、叶子异常

场景 A 终跑的引擎以裸 `ExceptionGroup` 终止，拒绝回执不带原因，墙的归因
只能靠客户端帧与时序推定。只加证据、不动判据：`sender_reply` 增
`reply_status / reply_reason / reply_retryable`；`heartbeat_until` 在服务端
关闭时记 `heartbeat_closed{code, reason}`；`main` 对 ExceptionGroup 逐叶
记录 `probe_incomplete_leaf{error}`（只记类型名、不记消息，避免凭据外泄）。
oracle 单测 19 → 22（新增 3 例），全绿。

### R3-7（commit `96472f4d5`）租约墙机制诊断与场景 A 对账脚本（非产品代码）

- `pg30acc/lease_wall_rpc.escript`：节点 RPC 辅助（读/设 TTL 环境、按
  token 哈希读 L2 租约时间字段、缓存占用），不打印 token 与签名。
- `pg30acc/lease_wall_diag.py`：压缩 TTL（运行时环境变量，不动系统时钟）
  复现「同 token 新连接复用旧租约 → C2C 被拒而同 socket 的 C2G 仍接受 →
  心跳被关 1013 → 恢复后惰性重签」。**先发预热帧并校验租约寿命**：实测
  发现改 TTL 后新连接仍会复用此前实验残留的 1800s 租约（TTL 只在下一次
  签发生效），不设前置校验会产出「看似通过」的腿。
- `l2_survival_diag.py` / `shared_token_diag.py`：L2 在 PG 停启前后是否
  存活、同 token 并发第二连接是否淘汰共享条目——两项对照均「不」。
- `s2c/scenario_a_reconcile.py`：用引擎同名函数对已结束/中断的引擎跑做
  只读 PG 对账（本跑 6/6 PASS）。
- `run_lease_wall_diag.sh` 编排 + INVENTORY 登记；同时补登此前漏登的
  `mint_token.escript` 与 `run_window_a.sh`（`check_scripts_registry.py`
  在补登前报 2 个未登记资产）。
- 诊断只解释机制，不替代真实 1800s 停库证据。

### R3-8（commit `3a47136b1`）G11：发送侧会话租约惰性续签（产品代码）

- **根因**：C2G 文本与动作（`msg_journal_c2g_send` / `msg_journal_c2g_action`
  → `msg_journal_ws_session:group_text_proof/1`）和群删除
  （`msg_journal_s2c_delete:session_proof/1` → `proof/1`）只校验 socket 上
  存的那张会话租约，而这张租约只在 attach 与应用层心跳时更换。停库超过
  租约寿命后，不发心跳的连接在 PG 恢复后仍被持续拒绝，直到重连。
- **修复**：新增 `renewing_proof/2`——仅当本地租约校验返回 `expired` 时，
  按心跳同款路径（`msg_journal_auth_lease:issue_heartbeat/3`）重签一次再
  复核。签发必须读到 PG 权威事实、从不复活已吊销的围栏；调用方仍对返回
  的 proof 跑有序 Journal 检查。租约有效时不产生任何额外读；签发方在别的
  节点上的租约与其它校验失败都不重试。`group_text_proof/1` 改走该路径，
  新增 `send_proof/1` 供群删除使用。**接收侧保持 `proof/1`**：它在一次
  法定人数等待前后复核同一张租约，不应另签。
- **不放宽任何校验**：没有心跳的连接恢复后能重新发送，但仍要等下一次
  心跳或重连才恢复接收（GAPS G11 残余）。真实客户端 60s 心跳，两种路径
  都在一个心跳间隔内自愈。
- **回归**：`msg_journal_ws_session_tests` 新增续签合同（只在过期时续签；
  PG 不可达与 denied 都不回落到旧租约；不动 handler 的那张租约；接收侧
  proof 与 issuer-bound 租约不续签）；`msg_journal_s2c_delete_tests` 钉住
  接线。聚焦套件 53/53、纯 mock 依赖方 165/165。39 个相关套件的宽口径
  裸轨跑 362 过 16 败，与不含本改动的基线逐模块对照：其中 6 个在基线上
  同样失败（裸 `make eunit` 轨道既有红），另 10 个是合并跑的取消/超时
  假红（逐个单跑全绿）。
- **实证**：真实窗口第二跑里不发心跳的侧车 bob2（ACCEPTANCE §3）与压缩
  诊断 g11 腿（ACCEPTANCE §3 归因表）。

### R3-9（commit `29bddc8f3`…`967d271d6`）验收 harness：挺过租约墙、真实客户端侧车、可复现编排（非产品代码）

- **引擎挺过租约墙（G13）**：固定波次抽成 `outage_waves/6`，把 socket
  错误作为返回值而不是异常抛出——PG 采样继续到 1800s，未发出的每个阶段
  记为 `not_attempted`（不推断），恢复后的对账与设备侧腿照常执行；判定
  仍因丢失 socket 或任何未受理的尝试而失败。首次墓碑观测附带「恢复后
  多少秒观测到」的上界。oracle 22 → 27（新增 5 例墙存活合同）。
- **真实客户端侧车**：`ws_load.py --heartbeat N`（文本 ping、pong 20s 超时，
  与 Flutter 客户端一致），关闭码与重连原因进 jsonl。场景 A 侧车拆成两个
  进程：alice2/carol2 发 60s 心跳，bob2 不发心跳（G11 的观测点）。
- **可复现编排**：`run_window_a.sh` 新增 `reset-inbox`（引擎要求三个合成
  用户 S2C 收件箱为空，否则验收不可重跑）、`seed`（预热帧签发一个 C2C 每
  peer 租约，其墙 = 签发 + TTL，确定落在停库窗口内）、`schedule`（种子 →
  575s → 侧车 → 引擎 → 等全部结束，一条命令）。
- **redeploy**：`bootstrap_stack.sh redeploy` 用当前 `make rel` 产物按校验和
  更新 release 副本的应用 beam 并重启 backend，不动 PG 容器、WAL 目录、
  vm.args/sys.config 补丁与已签发 token；带 TEST 导出守卫、干净工作树守卫、
  「运行节点确为本次启动」的 uptime 守卫，beam 变化清单与候选 SHA 入证据。
- **桩干跑与冒烟抓到并修掉的 harness 缺陷**（均发生在停库之前，不影响任何
  真实窗口证据）：
  1. release 脚本没有 `get_pid` 命令（只有 `pid`/`ping`）——它打印用法并
     返回 1，使「已在运行」恒为假：`up` 每次都重复启动，`redeploy` 整段
     跳过停节点并拿旧节点的 readyz 冒充成功。**靠 RPC 核对运行节点里已
     加载的模块才发现**（部署的 beam 文件已更新，运行中的节点还是旧的）。
  2. `vm.args` 带 `-heart`：`imboy stop` 是 halt 语义，节点 2 秒后被 heart
     拉起，stop 脚本则一直等旧 pid 而挂死。改用 `rpc init stop`（退出码 0，
     heart 不重启）；`down` 同改，否则清理后会留下一个被 heart 拉起的 VM。
  3. 侧车拆成两进程后各自只带了自己的 `--uid`，`ws_load` 把对端名字原样
     发成 C2C 的 `to`，服务端 `list_to_float("bob")` badarg，WS 兜底回
     `invalid_json`（25s 冒烟发现）。
  4. `schedule` 的三处 shell 错误：`case` 分支里用 `local`；`wait` 放进管道
     （子壳里等不到本壳的子进程）；函数体内重开 `set -e` 让引擎的非零退出
     直接终止整个脚本。桩引擎干跑（不碰 PG）逐一暴露。
- 服务端对内部崩溃一律回 `invalid_json`（「消息格式错误」）属既有行为，
  记入 GAPS G14。

### R3-10（commit `7164b9d49`）★D2 真修复：webhook token 查找把存储失败与未知 token 分开（产品代码）

- **根因**：R1 的 D2 只在 DS 加了 `storage_unavailable` 分支，但
  `channel_webhook_repo:find_by_digest/1`、`find_by_grace_digest/1`、
  `find_by_token/1` 对 `elib_pg:one/2` 的任何非真行结果（含
  `{error, econnrefused}`）都回落 `#{}`。DS 的 `storage_error` 分支永远走不
  到；停库期 webhook 入站仍被当「无此 token」回 404，调用方会误判 token 失效
  而轮换。原单测因 meck 让 Repo 返回 `{storage_error, _}` 才通过——夹具与真
  Repo 合同不符。
- **发现方式**：工作树复跑 dialyzer 基线门（`make dialyze-check`；此前
  pre-commit 因缺 `.imboy.plt` 降级放行）报 6 条新告警——DS/Logic/Handler 的
  不可达模式，正是「假修复」的直接证据。
- **修复**：三个 Repo 查找函数改为 `{ok, map()} | not_found | {error, term()}`
  （`lookup/2` 把 `elib_pg:one/2` 的零行 `{ok, #{}}` 与查询错误分开）；DS
  三级查找（digest → grace → 旧明文）任一层失败即经 `storage_error` 短路为
  `{error, storage_unavailable}` 且不再下探（不再多耗停库期超时）；`not_found`
  只在三次干净未命中后返回；旧明文命中回填失败不阻断认证。Handler/Logic 的
  503/透传保持不变。
- **测试**：`test/ds/channel_webhook_ds_tests.erl` 新增 6 例——**真 Repo**、
  只在 `elib_pg:one/2` 注入：digest/grace/legacy 三层各自失败 →
  `storage_unavailable` 且调用次数 1/2/3（短路）；三次干净未命中 → `not_found`；
  摘要命中 touch `last_used_at`；旧明文命中回填 digest/prefix 且随后 touch。
  反证：把 Repo 换回旧吞错版，6 例全红（6/6），原有 6 例真库用例仍绿。
  `test/repo/channel_webhook_repo_tests.erl` 真库断言改为 `{ok, Row}` /
  `not_found`（宽限过期、未知摘要、未知明文）。
- **实证**（隔离栈，短停 PG 24s，三步）：`webhook-outage-probe-20261214T221042Z`
  ——PG 运行中未知 token **404 `not_found`**（13ms）；PG 停库中未知 token
  **503 `storage_unavailable`**（24028ms）；PG 恢复后 **404**（25ms）。候选
  `b75ce1c7e`（`bootstrap_stack.sh redeploy`，3 个 beam 变化，uptime 守卫通过）。
  停库期 503 返回延迟 ~24s 单列 GAPS G16。

### R3-11（commit `4b719dc39`）msg_store_ds 不可达子句清理（产品代码，无行为变化）

- `staging_check/1` 与 `staging_check_re/1` 的 `true` / `{ok, _}` 子句在
  `msg_store_repo:ensure_table_exists/0` 合同（`ok | {error, _}`）下不可达，
  dialyzer 对 R3-1 引入的这两处报 2 条新告警。删除并按合同注释；
  be01 32/32、msg_store_ds_tests 23/23、msg_store_sup_tests 2/2 绿。
- **回归门**：`make dialyze-check`（工作树用自己的 deps 重建 `.imboy.plt` 后）
  **GREEN**——177 条告警全在基线内、无新增；8 条新告警全部靠真修复消除，未
  放宽基线。

### R3-12（commits `36eee52a3` + journal `d8a3e771`）★G10 租约墙：v59 2040s 上限 + attach/心跳每 peer 重锚

- **设计**（属主批准 Option 2）：Journal 机器 v59 抬普通租约上限，imboy TTL
  与 `RA_PROOF_MS` 同步，C2C 每 peer 租约随 attach/心跳从同一批 PG 权威事实
  重锚；不改任何围栏/撤权/签发前 PG 事实校验，不引入跳过租约校验的开关。
  上限口径 **2040s = 1800s 停机 + 4×60s 客户端心跳间隔**（最坏情况下停库起点
  租约已老化近 1 个心跳间隔，再覆盖下一心跳、允许丢 1 次心跳与恢复余量；
  原拟 1980=1800+3×60，实施时按最坏租约年龄修正为 2040）。
- **产品改动**：
  - `imboy-journal`（`d8a3e771`，分支 `work/pg30-lease-ceiling-v59`，尚未推送）：
    `imboy_journal_lease` `MAX_LEASE_MS_V2=2040000` / `MAX_LEASE_MS_V2_VERSION=59`；
    `valid_for_command/3` 按 `Meta.machine_version` 门控（v59+ 用 2040000ms，
    v58 及更早保留 1800000ms 以确定性重放/混合版本窗口）；
    `imboy_journal_wal_machine` `MACHINE_VERSION=59`，RTC 路径改用
    `valid_for_command/3`；版本兼容文档补 v59 节。
  - `imboy`（`36eee52a3`）：`msg_journal_auth_lease:RA_PROOF_MS=2040000`；
    13 处 `journal_lease_ttl_seconds` 默认 1800→2040（`sys.config.example`、
    native-shell render/测试、WS/企业/频道/RTC 调用点）；
    `msg_journal_c2c_lease_cache` 新增 `reanchor/3`（只在剩余寿命 ≤ TTL−60s 时
    用同一批 PG 事实重签，预算 ≤1s、失败保留旧值、不复活已撤权围栏；新增每会话
    peer 索引与 `clear/2` 清理）；`msg_journal_ws_session` 在 attach 与
    heartbeat/renew_heartbeat 签发成功后调用重锚；`include/deps.mk` 钉
    `d8a3e771`。
- **测试**：journal `rebar3 eunit` **142 tests / 0 failures**（lease 17 例：
  v59 接受 2040000、v58 拒、2040001 拒、Ra 时间到期、撤权；wal_machine 版本
  门控）；`rebar3 xref` rc=0；imboy 聚焦 **19/19**（lease 5 + c2c cache 4 +
  ws session 10，含重锚阈值/失败保留/预算 0/clear 清理断言）；变基 `9ceac174d`
  后 `make dialyze-check` **GREEN**（177 基线，0 新增）。
- **真实 1800s 窗口实证**（第三跑，`window-a-20261214T224946Z`，候选
  `cb72e2833` / journal `d8a3e771`）：停库 **1800.424s**（1791 采样，最大间隔
  1.020s，墙钟偏差 −1.7ms）；删除 **6/6 accepted、0 refused**（修复前两跑均
  5 accepted + 1 refused）；引擎 `failed_sender_checks=0`、`socket_lost=None`、
  无 1013（修复前第二跑 1013 `session_check_unavailable`）；侧车 1960 次发送
  = **1960 ACK + 0 拒绝 + 0 无应答**（修复前 1940/20/0 与 1894/66/0）；预置种子
  租约原墙 T+1456.3s（早于第三波 T+1711.0s）因心跳重锚续期而通过；恢复后
  6/6 墓碑投影 18.664–21.871s 首次观测到，引擎内 `check_devices` 五设备 PASS，
  `post_restore_complete` 置位。收据 `candidate_run`。

## 2. 计划中修复（需属主拍板或另立卡，未实施）

| # | 级别 | 缺口 | 最小修法（已设计，未实施） |
|---|---|---|---|
| E2EE-in-WAL | **P0（结构性）** | E2EE room-key 分发停库期断路（AUDIT Phase 3 FAIL；属主已记录延后，Issue #238） | 短期：journal 增独立 `e2ee.room_key.relayed` 事件类型 + `policy_violation` 与普通 relay 区分；正解：room-key 信封入 WAL 事件体（端到端密文，journal 不可见明文，不降安全性） |
| agent 接 journal | P1 | agent 族修复后仍走 msg_store staging（PG 恢复后补投），停库期不可用 | 中期：复用 bot journal-only 链路（`msg_journal_bot_lease` 模式），reply/proactive/observer 三处切换事件类型 |
| I-P1-3 | P1 | `journal_lease_tenant` 无任何安装形态渲染（~20 读侧），装完即 1013 | native-shell/helm/compose 渲染 `{dedicated, <tenant>}`；演练栈已用补丁验证形状 |
| I-P1-4 | P1 | `sys.config.example:224` 幽灵 `cluster_nodes` → cache_sync 永卡 recovering → readyz 永 503 | example 改注释化或空表；启动校验非空即要求可达 |
| I-P2-3 | P2 | disk_guard 全形态零接线零默认 | 渲染 `disk_guard_enabled=true` + `disk_max_bytes/min_free_bytes` 显式预算（缺预算 fail-closed 拒启是现行为，勿绕）；readiness 聚合 `imboy_journal_disk_guard:status/0` |
| I-P2-5 | P2 | 蓝绿 sys.pro.config 反向覆盖无 journal 段漂移校验 | 构建期校验 journal data_dir 绝对路径存在且非容器临时层 |
| G12 | P2 | 租约墙事件零日志零指标，停库期被 PG 连接池日志洪水淹没，事后无法从服务端归因 | 拒绝与关闭路径打结构化日志/计数器（reason、租约年龄，不带 PII）；连接池崩溃日志限流聚合 |
| G14 | P2（可诊断性） | WS 帧处理兜底把任何内部崩溃回成 `invalid_json`（「消息格式错误」），客户端与排障被引向错误方向（GAPS G14） | 兜底按错误类别区分客户端校验错误与内部错误（后者 retryable、无消息体泄露），并带可关联的请求 id |
| G15 | P1（可用性） | 旧式（无游标）离线补拉在设备留存引用 ≥512（已确认也占 `SCAN_MAX` 预算）时持续 503，连同 S2C/C2G 段；1 小时重放窗内不恢复（GAPS G15） | 弃用无游标形态并写文档 / 已确认引用不占扫描预算（须有界） / journal 侧为旧式记扫描位置；旧式子句补单测 |
| G16 | P2（延迟） | 停库期 webhook 入站 503 约 24s 才返回（`elib_pg:with_conn_legacy` 无调用方时限的取连接+重试链；GAPS G16） | 入站读路径加显式读取预算（超时即 503）或启用 dependency_guards pgsql 策略；文档写明客户端超时建议 |

已实施并移出本表：G11（发送侧，R3-8；接收侧残余见 GAPS G11）、G13（R3-9）、
D2 真修复（R3-10）、G10 租约墙（R3-12，属主批准 Option 2，第三跑实测通过）。

## 3. 明确不改（有意决策，防回归误判）

- **租约上限按属主裁决变更（R3-12）**：`journal_lease_ttl_seconds` 与 Journal
  普通租约上限由 1800 / 1800000 调整为 2040 / 2040000（机器 v59 门控；v58
  及更早命令仍按 1800000 重放），C2C 每 peer 租约随 attach/心跳重锚；仍不引入
  任何跳过租约校验的开关，围栏与签发前 PG 事实校验保持原样。停库期授权陈旧
  上界 30→34 分钟的权衡记录在 GAPS G10。
- journal 仓除 R3-12 v59 上限变更外无其他改动——Phase 2 审计未发现其核心路径
  （Ra append/checkpoint/lease verify/capacity）需修缺陷；E2EE room-key 属
  端到端协议层，单改 journal 不成立（见 GAPS）。
- `imboy_app.erl` readiness 门不放宽：停库窗内 readyz=degraded 是如实状态
  （cache_sync/journal 门），验收引擎（s2c_pg30.py）在停库窗内不消费 readyz。
- E2EE 不降安全换可用：任何「明文过 journal」的捷径一律拒绝（任务书红线）。
