# RELIABILITY_ACCEPTANCE.md — PG30 WAL-only 生产验收矩阵与时间线

> 候选（场景 A 第二跑，本文件的主证据）：`imboy` @ `967d271d6`
> （branch `work/pg30-prod-acceptance`，基线 main `8c3a429bb`；相对首跑
> 18b56791f 的产品改动= R3-8 `3a47136b1`，其余为验收 harness）。其后
> `7164b9d49`（R3-10 webhook D2 真修复）与探针在候选 `b75ce1c7e` 上单独
> 实测（§5）。`imboy-journal` @ `44816b9e`（原样）。
> 隔离栈：一次性 PG18 容器（`--restart no`，全 id 钉死）+ release 副本
> （19381/18499 隔离端口）+ 合成身份；与共享 dev 栈零共享。
> 证据根：`/private/tmp/imboy-rel30-acc/evidence/`；场景 A 收据：
> [pg30acc-scenario-a-receipt.json](./receipts/pg30acc-scenario-a-receipt.json)
> （数字由原始日志推导，不手抄）。
> 首跑（18b56791f）的证据保留在收据 `first_run_18b56791f` 与 §3 对照；
> 其时间线仅作 G11 修复前后对照使用。

## 0. 最终结论（YES/NO）

**NO。** 按任务书口径，任何一项未过即不得宣布整体达标。未过的三项：

1. **授权租约墙（本轮两跑实测坐实，GAPS G10，待属主裁决）**
   WAL-only 面的每个动作都要带授权租约；租约只能在 PG 可读时签发，寿命
   `journal_lease_ttl_seconds=1800s`，Journal 侧上限 `MAX_LEASE_MS=1800000`
   相同，且校验无提前量。连续停库 30 分钟时每个连接都必然在 PG 返回前撞墙：
   - 会话租约（接收、C2G 发送）锚在最后一次 PG 背书的签发（attach / 心跳）；
   - C2C 每 peer 租约锚在该 `(token, peer)` 上一次 PG 背书的签发，**不随心跳
     刷新**，并按 `sha256(token)` 的节点级缓存被同 token 的新连接复用——
     重连不刷新墙；
   - 第二跑实测（停库 1800.216s，PG 于 T+1802.153s 可达）：预置的 C2C
     每 peer 租约（签发 20:02:51.338Z，TTL=1800s → 墙 20:32:51.338Z =
     **T+1216.8s**）使第三波（T+1710 发送）C2C 删除 6.0s 后于
     20:41:10.535Z 被拒 `status=rejected reason=lease_storage_unavailable
     retryable=true`（同 id 重放再拒）；**同 socket 的 C2G 删除
     20:41:15.553Z 仍 accepted**（seq 10）；引擎心跳 20:42:35.529Z 被
     服务端关闭 **1013 `session_check_unavailable`**（T+1801.0s）；
     连接即签发租约的侧车墙在 20:42:26.948Z（T+1792.4s），首个被拒应答
     20:42:27.5Z（T+1793.0s）→ **拒绝窗口 ≥9.2s**；停库期心跳仍 pong
     但每次 ~1.0s（签发读 PG 超时预算，未续签）。
   - 第一跑（1800.178s）同样：侧车墙 T+1781.7s、拒绝窗口 ≥21s、引擎复用
     旧 C2C 租约第三波被拒（5 成 1 败）、心跳连接被关 1013。

   → 验收目标 (1) 不成立。
2. **E2EE room-key 停库断路（G1）**：**FAIL**（结构性，属主已裁决延后另立卡
   E2EE-in-WAL，Issue #238）——仅此一项即足以回答 NO：当前 IMBoy 不能在 PG
   停机 30 分钟内「可靠处理**全部**核心聊天消息」。
3. **W-1 冷节点停库 attach 503（G2）**：停库窗内 VM 重启后，未缓存设备权威的
   冷节点拒绝 WS attach（fail-closed，存量会话不受影响）。

成立的：目标 (2)(3)(4) 在租约寿命内 PASS——WAL-only 接收/持久化/ACK/投递、
零丢失零重复；第二跑 6 次删除 5 accepted + 1 refused（拒绝原因与租约墙一致），
恢复后 5/5 墓碑投影在 21.2s 内观测到，被拒动作原消息在、无墓碑、无设备通知；
(5) PG 侧 PASS，设备侧腿以独立跑补做 PASS（恢复后 529s，非恢复时延测量；
引擎内原定 check_devices 被 G15 阻断——见 §5）；(6) 运行期零人工开关 PASS，
但连续性在租约墙处中断。G11 发送侧修复（R3-8）在第二跑实测生效（§5）。

## 1. 验收目标 → 状态映射（矩阵）

| # | 验收目标（任务书） | 状态 | 证据锚 |
|---|---|---|---|
| 1 | 停机 30 分钟内核心聊天持续可靠运行 | **FAIL**（租约寿命内 PASS；租约墙后 C2C/C2G 被拒、心跳连接被关；E2EE room-key FAIL；agent 族 PARTIAL） | §3；GAPS G10/G1/G3 |
| 2 | 持久化消息/业务动作由 Journal WAL-only 保障 | PASS（C2C/C2G 文本 + S2C 删除三动作 WAL 幂等实测；停库 1800s 内 Ra commit 回执） | §3/§4 |
| 3 | 不依赖 PG 完成接收/持久化/ACK/投递 | PASS（租约寿命内 prepare→SERVER_ACK 仅在 Ra commit 后；墙后路径在 5–6s 签发超时后显式拒绝，不假成功） | §3/§4 |
| 4 | 不丢消息、不重复执行、ACK 与持久化一致 | PASS（第二跑侧车 1960 次发送 = 1940 ACK + 20 显式拒绝、0 次无应答；同 id 重放同收据；6 次删除判定 5 accepted + 1 refused） | §3/§5 |
| 5 | PG 恢复后自动补积压 | PASS（PG 侧：5/5 墓碑投影在恢复后 ≤21.2s 观测到；设备侧腿独立跑 PASS——引擎内 check_devices 被 G15 阻断；非恢复时延测量） | §5 |
| 6 | 无需人工开关/降级/重启 | PASS（运行期零人工；墙后自愈：C2C 下一次发送即惰性重签；不发心跳的 socket 恢复后首个 C2G 发送即续签（R3-8 生效）；会话租约在下一次心跳续签——真实客户端 60s） | §3/§5；GAPS G11 |

## 2. 短时故障 suite（契约门）

| suite | 结果 |
|---|---|
| oracle `test_s2c_pg30.py` | 30/30 PASS（27 + 3 例游标拉取合同：拉取带 `c2c_cursor=wal:start`、ACK 不带、503 仍判失败） |
| `channel_webhook_ds_tests`（真库） | 12/12 PASS（6 个新用例：真 Repo + 仅在 `elib_pg:one/2` 注入故障；对旧吞错 Repo 反证 6/6 红） |
| `channel_webhook_repo_tests`（真库） | 2/2 PASS（命中 `{ok, Row}`、零行 `not_found`） |
| `channel_webhook_logic_tests` / `channel_webhook_handler_tests` | 8/8、6/6 PASS |
| `be01_supervision_lifecycle_tests` / `msg_store_ds_tests` / `msg_store_sup_tests` | 32/32、23/23、2/2 PASS |
| `workspace_archive_closure_tests` | 41/41 PASS |
| `make dialyze-check`（工作树重建 PLT 后） | **GREEN**：177 条告警全在基线内，无新增（此前 8 条新增全部靠真修复消掉，未动基线） |
| run-pg.sh / device/run.sh / cross/run.sh | 首轮已修：rc=0 / 3/3 / rc=0（本轮未回归跑） |

## 3. 场景 A：真实 1800s 连续停库（第二跑，候选 `967d271d6`）

证据：`window-a-20261214T200250Z/`（种子 `seed.jsonl`、引擎 `engine.jsonl`、
侧车 `sidecar-hb.jsonl` / `sidecar-nohb.jsonl`、编排 `schedule.log`）。

- **引擎** `s2c_pg30.py`（alice 五设备，alice 每 20s 应用层心跳，固定波次
  0/900/1710）。
- **侧车** `ws_load.py` 两进程：alice2/carol2 发 60s 应用层心跳（真实客户端
  节奏），bob2 **不发心跳**（G11 观测点）；每 5s 发送；连接即发
  `journal_c2c_lease` 预热帧。
- **种子**：`lease_wall_diag.py seed` 于 20:02:51.338Z 经预热帧为 alice1→bob
  签发一个 1800s C2C 每 peer 租约（L2 实证 lifetime=1800.0s），其墙
  20:32:51.338Z 落在第二波（+900s）之后、第三波（+1710s）之前。
- 系统时钟未被修改。

| T+ (s) | UTC | 事件 |
|---|---|---|
| — | 20:02:51.338 | 种子租约签发（C2C alice1→bob，L2 lifetime 1800.0s；墙 20:32:51.338） |
| — | 20:12:26.948 | 侧车三角色连接：会话租约与 C2C 租约此刻签发（墙 20:42:26.948 = T+1792.4s） |
| — | 20:12:32.305 | 引擎启动，五设备连接（会话墙 ≈ 20:42:32.3） |
| 0 | 20:12:34.530 | **PG STOP**（docker stop，唯一授权容器）；首个 `pg_no_response` |
| 0.001–0.009 | 20:12:34.532–.540 | 第一波：C2C 删除 accepted（seq 5）、C2G 删除 accepted（seq 8）；同 id 重放均同一收据 |
| 901.0 | 20:27:35.535–.545 | 第二波：C2C seq 6、C2G seq 9 accepted；重放同收据 |
| 1216.8 | 20:32:51.338 | **种子 C2C 租约墙到期**（此后 alice1→bob 的 C2C 发送被拒） |
| 1710 发送 | 20:41:04.5（推定） | 第三波：C2C 删除发送（复用同一旧租约） |
| +1716.005 | 20:41:10.535 | 第三波 C2C 删除 **refused**（6.0s）：`status=rejected reason=lease_storage_unavailable retryable=true` |
| +1721.014 | 20:41:15.545 | 同 id 重放：**再拒**（5.0s） |
| +1721.022 | 20:41:15.553 | 同 socket 第三波 C2G 删除 **accepted**（seq 10，会话租约仍有效）；重放同收据 |
| 1792.4 | 20:42:26.948 | 侧车会话/C2C 租约墙到期；20:42:27.5 起逐帧 `service_unavailable` 拒绝应答（首帧 20:42:27.521 alice / 20:42:27.732 carol） |
| 1801.0 | 20:42:35.529 | 引擎在会话墙后的心跳被服务端关闭：**1013 `session_check_unavailable`**；`outage_socket_lost` elapsed 1801.007s |
| 1800.216 | 20:42:34.739 | 最后一个停库采样（共 1791 个，最大间隔 1.012s；`outage_complete` seconds=1800.216） |
| — | 20:42:35.529 | 引擎 `outage_complete`：failed_sender_checks=3，socket_lost=ConnectionClosedError |
| 1802.153 | 20:42:36.684 | **PG 可达**（ping OK） |
| 1802.18–1802.28 | 20:42:36.709–.809 | post-restore 首次观测：5 accepted / 1 refused（原消息均在） |
| — | 20:42:55.784–20:42:57.907 | 5 个墓碑投影观测到（恢复后 19.101–21.223s，上界） |
| — | 20:42:57.975–20:42:58.055 | 负向收件箱：BOB/BOB2/CAROL/ALICE 各查 1 条被拒动作的通知，均无 |
| — | 20:42:58.059 | 引擎在 ALICE2 的负向拉取处终止：`probe_incomplete ValueError offline API HTTP 503`（GAPS G15） |

**结果账**

- **停库时长**：采样 elapsed 1800.216s；PG 不可达从 20:12:34.530 持续到
  20:42:36.684（T+1802.153s）。
- **时间完整性**：1791 个采样最大间隔 1.012s；墙钟与单调钟 1800s 累计偏差
  −4.5ms、0 次 >0.5s 跳变——拒绝不是时钟问题。
- **删除动作**：6 次尝试（3 C2C + 3 C2G，每次含同 id 重放）= **5 accepted
  + 1 refused**。每个 accepted 的重放返回同一收据（幂等）；5 个 WAL 标识互
  不相同。
- **侧车（按服务端应答时刻分桶）**：1960 次发送 = **1940 SERVER_ACK + 20 显式
  拒绝**，**0 次无应答**、零重连、零错误：

  | 角色 | 心跳 | 类型 | 发送 | ACK | 拒绝 | 停库期内 ACK/拒 | 恢复后 ACK/拒 |
  |---|---|---|---|---|---|---|---|
  | alice2 | 60s（34 次） | C2C | 778 | 766 | 12 | 662 / 4 | 100 / 8 |
  | carol2 | 60s（34 次） | C2C | 404 | 398 | 6 | 344 / 2 | 52 / 4 |
  | bob2 | 无 | C2C | 389 | 388 | 1 | 331 / 1 | 55 / 0 |
  | bob2 | 无 | C2G | 389 | 388 | 1 | 331 / 1 | 55 / 0 |

  - 心跳侧车在墙后（20:42:27.5–20:42:33.1）被拒，PG 恢复后（20:42:36.684）
    仍被拒到下一次心跳（20:42:56.1，since_connect=1829.2s，latency 3–4ms）；
    随后 ACK 恢复：carol 20:42:58.959Z、alice 20:42:59.960Z。
  - 不发心跳的 bob2：停库期墙后 C2C 20:42:32.524Z 与 C2G 20:42:33.527Z 各被拒
    1 次；PG 恢复后 **0 次拒绝**，C2C 首 ACK 20:42:36.773Z、C2G 首 ACK
    20:42:36.793Z（R3-8 发送侧续签生效；首跑同角色 C2G 恢复后连拒 52 次，
    从未恢复）。
  - 停库期心跳仍得 pong 但每次 **1002–1006ms**（签发读 PG 的超时预算；未续签）。

**首跑（18b56791f，`window-a-20261214T154155Z`）与第二跑对照**

| 项 | 首跑 18b56791f | 第二跑 967d271d6 |
|---|---|---|
| 停库实测 | 1800.178s（1790 采样，最大间隔 1.026s，偏 +11.6ms） | 1800.216s（1791 采样，最大间隔 1.012s，偏 −4.5ms） |
| 删除判定 | 5 accepted + 1 refused | 5 accepted + 1 refused |
| 侧车墙（连接即签发） | T+1781.7s → 首个拒绝应答 T+1782.5s | T+1792.4s → 首个拒绝应答 T+1793.0s |
| 引擎 socket 结局 | `ExceptionGroup`（关闭码未记录） | `heartbeat_closed 1013 session_check_unavailable`，elapsed 1801.007s |
| 恢复后 C2C（无心跳 bob2） | 52 次全接受（惰性重签） | 55 次全接受，0 拒绝 |
| 恢复后 C2G（无心跳 bob2） | **52 次全被拒至结束**（G11） | **55 次全接受，0 拒绝**（R3-8） |
| 恢复后 post-restore | 未执行（`scenario_a_reconcile.py` 补 PG 对账 6/6） | 运行至 ALICE2 负向拉取：5/5 墓碑 + 负向收件箱 4 设备；随后 G15 503 |
| 引擎 check_devices | NOT RUN | 引擎内在 G15 处未执行 → 独立跑 PASS（§5） |

**拒绝归因（受控实验，压缩 TTL=120s，运行时环境变量，不改系统时钟；只解释
原因，不替代真实 1800s 证据）**——证据目录见收据 `lease_wall_mechanism`：

| 实验 | 结果 |
|---|---|
| 租约时间语义探针（真实签发路径） | 会话租约与 C2C 租约均 +110s ok、**+120s `expired`**——校验无提前量 |
| 压缩 TTL | A 在 t=0.03s 经预热帧签发（L2 寿命 120.0s）；同 token 新连接 B（t=40.0s）首发后 L2 的 `issued_at` **不变**（复用）；PG 停于 t=50.3s；**t=135s C2C 文本被拒**（5004ms，`S2C/service_unavailable`）；**t=140s C2C 删除被拒**（5004ms，`status=rejected reason=lease_storage_unavailable retryable=true`）；**同 socket 的 C2G 删除 6ms 接受**（会话租约到 t=160s）；t=168s 心跳 → **关闭 1013 `session_check_unavailable`**；PG 恢复后同 token 新连接 C2C 接受且 L2 **重签** |
| L2 存活对照 | 两个 peer 的 L2 条目在 PG 停→恢复前后都在；恢复后的新连接继续复用（`issued_at` 不变） |
| 同 token 并发对照 | 同 token 第二个连接并发在线、突然断开，均不淘汰共享 L2；之后的新连接仍复用 |
| 残留租约观察 | 把 TTL 改为 120 后，新连接的首发 C2C 仍复用 43 秒前签发的 1800s 租约——**TTL 只在下一次签发生效**；因此压缩诊断改为先发预热帧并校验寿命 |
| **G11 发送侧续签腿**（`lease-wall-g11-20261214T205517Z`，TTL=120s，单 socket 全程不发心跳） | 基线 C2G 10ms ACK；PG 停于 t≈40s；墙后（PG 仍停）C2G 文本 1006ms `service_unavailable`、C2G 删除 1005ms `rejected lease_storage_unavailable retryable=true`（墙未被绕过）；PG 恢复（t≈131s）后**同一 socket 零心跳**：C2G 文本 34ms `C2G_SERVER_ACK`，C2G 删除 5ms **accepted**（`s2cdel:37242958…` seq 11）；TTL 复位 1800 实证 |

侧车与引擎的差异由此闭合：侧车连接即发预热帧（服务端无条件重签，锚在连接
时刻）；引擎不发预热帧，首发 C2C 走缓存查找，第二跑经种子预置了一个已知墙
时刻的陈旧租约（20:02:51 签发 → 墙 T+1216.8s），所以它的 C2C 墙在第三波之前
而不受会话墙影响。

## 4. 场景 B+C：停库中 VM 重启 + journal 重启

时间线（第 4 跑，`window-bc-20261214T144925Z`，imboy=997611d2e）：

| T+ | UTC | 事件 |
|---|---|---|
| 0 | 14:49:25 | ws_load 三角色起流（C2C 互发 + C2G 群发 + CLIENT_ACK 链） |
| 60 | 14:50:25 | **PG STOP**（docker stop，唯一授权容器） |
| 240 | 14:53:25 | **场景 C：VM 重启开始**（修复前第 2 跑在此 FATAL） |
| 334 | 14:54:59 | **backend boot ok（94s）**——`[msg_store_init_deferred,…,no_connection]` 延后路径日志实证；新 beam 零 start_error/failed_to_start_child |
| 634 | 14:59:59 | 场景 B 定时点（escript 缺 `-name` 未执行，已修，窗口 5 补证） |
| 955 | 15:07:00 | **PG START——停库实测 994s** |
| 995..1260 | 15:07..15:12 | 排水窗：ws_load 重连恢复收发 |
| 1260 | 15:12:00 | 结束 + 对账 |

**对账（精确口径）**：真实消息 sent=418、`true_missing_delivery=0`、
C2G 三成员扇出 **83/83 全达**；`true_duplicate_same_role=137` 全部可归因
为本跑 harness 缺陷（CLIENT_ACK 带假 did 被 `did_mismatch` 拒 → 服务端设备
ACK 位不前进 → 重连 catch-up 按**未确认 at-least-once 重投**——产品行为
正确、非重复缺陷；窗口 5 以真实 did 重跑验证零真重复）。

**缺陷抓获记录**：第 2 跑（902c14bd6）同点位 VM 重启 → `msg_store_ds:init`
`{msg_store_init_failed,no_connection}` → `imboy_sup` 整树崩 → heart boot
重试循环至 PG 恢复（`window-bc-20261214T141240Z` + error.log 三轮 CRASH）。
**修复 26d34a6e0 后第 4 跑同点位 94s 恢复**——P0 关闭。

**附带发现 W-1**：停库窗内 VM 重启后 WS 重连 503（冷节点 attach 缺设备
权威）→ GAPS G2（fail-closed，存量会话不受影响）。

第 5 跑（最终干净版，`window-bc-20261214T151230Z`，--did/escript 已修）：

| T+ | UTC | 事件 |
|---|---|---|
| 0 | 15:12:30 | 三角色起流（真实 did，ACK 链全通） |
| 60 | 15:13:30 | **PG STOP** |
| 240 | 15:16:30 | 场景 C VM 重启 → **boot ok（15:18:04Z，94s，与第 4 跑一致）** |
| 634 | 15:23:04 | **场景 B 执行成功**：journal 应用级重启，WAL 重放后 leader 健康 |
| 958 | 15:30:08 | **PG START——停库实测 998s** |
| 1358 | 15:35:08 | 结束 + 对账 |

**对账（精确口径）**：sent=418、`msg_server_acked=418（100%）`、
**true_missing=0**、**true_duplicate_same_role=0**（第 4 跑的 137 重复实锤
为「未确认 at-least-once 重投」：CLIENT_ACK 被拒→ACK 位不前进→重连补投，
产品行为正确）、C2G 三成员扇出 **83/83**、三角色 `ack_confirmed=received`
（252/166/166，ACK 闭环贯穿全程停库窗）。停库中段采样（15:24Z，停库
~10.5min）：C2C 续发 368 帧、SERVER_ACK 231、CLIENT_ACK_CONFIRM 317——
**发送→Ra commit→SERVER_ACK→CLIENT_ACK→CONFIRM 全链在无 PG 下持续运转**。

**场景 B+C 判定：PASS**（994s/998s 两次实测：核心聊天链路贯穿停库窗、
VM 重启与 journal 重启均自动恢复、零丢失零重复、ACK 与 WAL 一致；
W-1 冷节点重连为已记录缺口，存量会话不受影响）。

## 5. PG 恢复后积压补充与一致性

**场景 B+C**：见 §4 对账（恢复后 ws_load 重连收发、ACK 闭环、零丢失零重复）。

**场景 A 第二跑**（PG 于 20:42:36.684Z 可达，候选 967d271d6）：

- **PG 侧（引擎 post-restore 段，实际执行到 G15 处）**：
  - 6 个动作分类与停库期判定一致（5 accepted + 1 refused）；
  - 5 个 accepted 删除的墓碑行在恢复后 **19.101–21.223s** 内被首次观测到
    （`delete_projection_observed.observed_after_recovery_s`，是「恢复后首次
    观测」的上界，不是投影器完成时刻）：`event_id`、原 `conv_seq`
    （C2C 1491/1492，C2G 689/690/691）、`hidden_for_uid=0`、`pg_checkpoint`
    与 WAL seq 匹配；原消息行已消失；
  - 1 个 refused 删除：原消息仍在、无墓碑、无设备通知；
  - 负向收件箱已查 4 个设备（BOB/BOB2/CAROL/ALICE）；
  - 引擎在 ALICE2 的拉取处遇 `offline API HTTP 503` 终止（20:42:58.059Z，
    `probe_incomplete`）——根因是旧式（无游标）离线补拉在扫描预算被已确认
    引用占满时回 503（**GAPS G15**，独立复现见下）；`post_restore_complete`
    与引擎内 `check_devices` 未执行。**首跑**（引擎在墙处关闭）由
    `s2c/scenario_a_reconcile.py` 补的 PG 对账仍保留在收据
    `first_run_18b56791f.reconcile`（6/6 PASS）。
- **设备侧腿（独立跑，`device-legs-20261214T205125Z`）**：在第二跑的真实
  恢复后状态上，`s2c/scenario_a_device_legs.py` 原样调用引擎的
  `check_devices`（逐 DID 离线补拉两次——第一次 ACK 丢失后同 DID 再拉得到
  同一通知身份——再清除；BOB 首设备经 WS `CLIENT_ACK`）：
  **completed，accepted=5 refused=1 uncertain=0**，5 个设备全部 PASS：

  | 设备 | role | did | 拉两次（身份不变） | 排除项 | WS ACK 确认 | 清除 |
  |---|---|---|---|---|---|---|
  | ALICE 首设备 | ALICE | 88011 | 5 | 0 | 0 | 5 |
  | BOB 首设备 | BOB | 88012 | 5 | 0 | 10（5 条×2 次尝试） | 5 |
  | BOB2 | BOB2 | 88022 | 5 | 0 | 0 | 5 |
  | CAROL | CAROL | 88013 | 3 | 2（C2C 通知） | 0 | 3 |
  | ALICE2 | ALICE2 | 88021 | 5 | 0 | 0 | 5 |

  计时说明：该脚本在恢复后 **529.0s** 执行（20:51:25.647Z；记录文件无事件
  时间戳，取文件 birth time）。它证明「恢复后可补拉、重复拉身份一致、
  设备 ACK 清除」，**不提供**「恢复后多少秒内完成补拉」的时延证据；
  `post_restore_complete` 仍未因它而置位。
- **旧式 vs 游标离线补拉探针（`legacy-pull-probe-20261214T205456Z`，
  GAPS G15）**：同批 5 设备，旧式（无游标）与游标两种拉取对照：
  ALICE2 旧式 **503**、游标 200（2 页，5 行；第一页全被已确认引用过滤，
  第 2 页才出行）；其余 4 设备旧式 200（ALICE 819 行、BOB 400、BOB2 50、
  CAROL 402），游标 200。随后用公开 `offline_ack` 把 ALICE2 的 5 条待补
  C2C 确认掉（processed_count=5），旧式拉取**仍然 503**，游标 200/0 行。
  即：设备留存引用超过一个扫描预算（512）后，时间戳式客户端在其 1 小时
  重放窗内持续 503（连同 S2C 段）；Flutter 客户端恒带 `c2c_cursor`，不受影响。
- **自愈与 G11 修复对照**：
  - 不发心跳的 bob2：恢复后 C2G **0 次拒绝**，首 ACK 20:42:36.793Z（首跑
    同角色 52 次全拒至运行结束）；
  - 发 60s 心跳的 alice2/carol2：恢复后至下一次心跳（20:42:56.1Z）前仍有
    8 / 4 次拒绝，心跳 3–4ms 续签后 ACK 恢复（20:42:59.960Z / 20:42:58.959Z）；
  - 压缩诊断 g11 腿（TTL=120s）独立复现「墙后仍拒（未被绕过）→ 恢复后同
    socket 零心跳首发即续签」，见 §3 归因表。
- **R3-10 webhook 入站停库语义（候选 `b75ce1c7e`，`webhook-outage-probe-20261214T221042Z`）**：
  redeploy 更新 3 个 beam（`bootstrap_stack.sh redeploy`，候选
  `b75ce1c7e`，uptime 守卫确认运行节点即本次启动），短停 PG 24.0s：
  - PG 运行中未知 token → **404** `not_found`（13ms）；
  - PG 停库中未知 token → **503** `storage_unavailable`（24028ms；此前
    R1 的 D2 修复因 Repo 吞错而不可达，停库期实际回 404/401）；
  - PG 恢复后未知 token → **404** `not_found`（25ms，无人工动作）。
  完整过程与两次重跑见 `webhook-outage-probe-20261214T220752Z`（首次探针
  HTTP 超时 20s 被客户端切断，Node 于 22:08:13Z 被一次误发的 halt 意外
  重启，heart 于 22:08:34Z 拉起；该次不计入结论）与
  `webhook-outage-probe-20261214T220923Z`（503，24.0s）；最终计入收据的
  是 `webhook-outage-probe-20261214T221042Z`。停库期 503 返回较慢（~24s）
  单列为 GAPS G16。

## 6. 有意边界（非缺陷）

- 停库窗内 readyz=503 degraded 是**如实状态**（cache_sync 权威不可达），
  不作为「服务不可用」判据；本验收以 WS 消息链路与 WAL 接收/ACK 为准。
- 压缩 TTL / 短停库诊断只用于解释机制，不替代真实 1800s 停库证据；诊断
  期间系统时钟未被修改。
- 租约过期后的拒绝与 1013 关闭本身是正确的 fail-closed 行为（不假成功、
  不丢账）；**未达标的不是这个行为，而是「30 分钟连续停机」这一验收目标
  与 1800s 租约上限不相容**——处置选项见 GAPS G10，需属主裁决。
- 旧式（无游标）离线补拉的 503（G15）与 webhook 入站 503 的 ~24s 延迟
  （G16）是已记录缺口，不改判定口径；`post_restore_complete` 未置位，
  §5 中的设备侧腿以「独立跑 PASS」口径记录，不冒充引擎内执行。
