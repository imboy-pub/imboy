# RELIABILITY_ACCEPTANCE.md — PG30 WAL-only 生产验收矩阵与时间线

> 候选（场景 A 第三跑，本文件的主证据）：`imboy` @ `cb72e2833`
> （branch `work/pg30-prod-acceptance`，基线 main `9ceac174d`；相对第二跑
> 967d271d6 的产品改动= R3-12 `36eee52a3` Journal v59  Lease 上限 2040s +
> C2C 每 peer 租约 attach/心跳重锚，其余为验收 harness 与 main `#297`）。
> `imboy-journal` @ `d8a3e771`（v59；`include/deps.mk` 同钉；分支
> `work/pg30-lease-ceiling-v59`，尚未推送）。
> 隔离栈：一次性 PG18 容器（`--restart no`，全 id 钉死）+ release 副本
> （19381/18499 隔离端口）+ 合成身份；与共享 dev 栈零共享。
> 证据根：`/private/tmp/imboy-rel30-acc/evidence/`；场景 A 收据：
> [pg30acc-scenario-a-receipt.json](./receipts/pg30acc-scenario-a-receipt.json)
> （数字由原始日志推导，不手抄）。
> 首跑（18b56791f）的证据保留在收据 `first_run_18b56791f`；第二跑
> （967d271d6）时间线保留在 §3.2，仅作修复前后对照。

## 0. 最终结论（YES/NO）

**NO。** 按任务书口径，任何一项未过即不得宣布整体达标。未过的两项：

1. **E2EE room-key 停库断路（G1）**：**FAIL**（结构性，属主已裁决延后另立卡
   E2EE-in-WAL，Issue #238）——仅此一项即足以回答 NO：当前 IMBoy 不能在 PG
   停机 30 分钟内「可靠处理**全部**核心聊天消息」。
2. **W-1 冷节点停库 attach 503（G2）**：停库窗内 VM 重启后，未缓存设备权威的
   冷节点拒绝 WS attach（fail-closed，存量会话不受影响）。

**已修复并实测：授权租约墙（原第 1 项阻塞，GAPS G10 → FIX_PLAN R3-12）**。
按属主批准方案（Option 2）：Journal 机器 v59 将普通租约上限抬至
`MAX_LEASE_MS_V2=2040000`（= 1800s 停机 + 4×60s 客户端心跳间隔；v58 及更早
命令保留 1800000ms 以确定性重放），imboy TTL/`RA_PROOF_MS` 同步为 2040s，
并在 attach / 心跳签发成功时从同一批 PG 权威事实重锚缓存中的每 peer C2C
租约（≤1s 预算；失败保留旧租约；签发仍过围栏，不复活已撤权）。第三跑实测
（候选 `cb72e2833` / journal `d8a3e771`，停库 **1800.424s**，1791 采样、
最大间隔 1.020s、墙钟偏差 −1.7ms）：删除 **6/6 accepted、0 refused**；引擎
`failed_sender_checks=0`、`socket_lost=None`、无 1013 关闭；侧车 1960 次发送
**1960 ACK、0 拒绝、0 无应答**；预置种子租约原墙 T+1456.3s（早于第三波
T+1711.0s），仍被心跳重锚续期并在第三波 accepted——修复前两跑同场景为
5 accepted + 1 refused、9.2–21s 拒绝窗口、1013 关闭。

成立的：目标 (2)(3)(4) PASS——WAL-only 接收/持久化/ACK/投递、零丢失零重复；
第三跑 6 次删除全部 accepted，恢复后 6/6 墓碑投影在 21.871s 内首次观测到，
设备侧腿（引擎内 `check_devices`，5 设备 27 次重拉同身份 + ACK 清除）PASS；
(5) PASS；(6) 运行期零人工开关 PASS。G11 发送侧修复（R3-8）继续成立
（第三跑无心跳 bob2 恢复后 0 拒绝）。

## 1. 验收目标 → 状态映射（矩阵）

| # | 验收目标（任务书） | 状态 | 证据锚 |
|---|---|---|---|
| 1 | 停机 30 分钟内核心聊天持续可靠运行 | **FAIL**（仅剩 E2EE room-key FAIL (G1) 与 W-1 冷节点 attach (G2)；agent 族 G3 PARTIAL。租约墙 G10 已由 R3-12 修复并在第三跑 1800.424s 实测 6/6 accepted、0 拒绝、无 1013） | §3；GAPS G1/G2/G3 |
| 2 | 持久化消息/业务动作由 Journal WAL-only 保障 | PASS（C2C/C2G 文本 + S2C 删除三动作 WAL 幂等实测；停库 1800.424s 内 Ra commit 回执） | §3/§4 |
| 3 | 不依赖 PG 完成接收/持久化/ACK/投递 | PASS（第三跑停库 1800.424s 内 prepare→SERVER_ACK 仅在 Ra commit 后；6 次删除全 accepted；侧车 1960/1960 ACK；无拒绝窗口） | §3/§4 |
| 4 | 不丢消息、不重复执行、ACK 与持久化一致 | PASS（第三跑侧车 1960 次发送 = 1960 ACK + 0 显式拒绝 + 0 无应答；同 id 重放同收据；6 次删除 6 accepted） | §3/§5 |
| 5 | PG 恢复后自动补积压 | PASS（第三跑引擎内 post-restore：PG 侧 6/6 墓碑投影在恢复后 ≤21.871s 观测到；`check_devices` 五设备 PASS：27 次重拉同身份、ACK 清除；`post_restore_complete` 置位） | §5 |
| 6 | 无需人工开关/降级/重启 | PASS（运行期零人工开关；第三跑租约未过期无需自愈；R3-8 发送侧续签在第二跑与 g11 压缩腿验证） | §3/§5；GAPS G11 |

## 2. 短时故障 suite（契约门）

| suite | 结果 |
|---|---|
| oracle `test_s2c_pg30.py` | 30/30 PASS（27 + 3 例游标拉取合同：拉取带 `c2c_cursor=wal:start`、ACK 不带、503 仍判失败） |
| `imboy-journal` `rebar3 eunit`（v59） | 142 tests / 0 failures（含 lease 17 例：v59 接受 2040000ms、v58 拒、2040001 拒、Ra 到期、撤权）；`rebar3 xref` rc=0 |
| imboy 聚焦 EUnit（变基 `9ceac174d` 后） | `msg_journal_auth_lease_tests` 5 + `msg_journal_c2c_lease_cache_tests` 4 + `msg_journal_ws_session_tests` 10 = **19/19 PASS** |
| `channel_webhook_ds_tests`（真库） | 12/12 PASS（6 个新用例：真 Repo + 仅在 `elib_pg:one/2` 注入故障；对旧吞错 Repo 反证 6/6 红） |
| `channel_webhook_repo_tests`（真库） | 2/2 PASS（命中 `{ok, Row}`、零行 `not_found`） |
| `channel_webhook_logic_tests` / `channel_webhook_handler_tests` | 8/8、6/6 PASS |
| `be01_supervision_lifecycle_tests` / `msg_store_ds_tests` / `msg_store_sup_tests` | 32/32、23/23、2/2 PASS |
| `workspace_archive_closure_tests` | 41/41 PASS |
| `make dialyze-check`（工作树重建 PLT 后） | **GREEN**：177 条告警全在基线内，无新增（变基后复跑仍 GREEN） |
| run-pg.sh / device/run.sh / cross/run.sh | 首轮已修：rc=0 / 3/3 / rc=0（本轮未回归跑） |

## 3. 场景 A：真实 1800s 连续停库

### 3.1 第三跑（当前候选：`cb72e2833` / journal `d8a3e771`，2040s 租约上限）

证据：`window-a-20261214T224946Z/`（种子 `seed.jsonl`、引擎 `engine.jsonl`、
侧车 `sidecar-hb.jsonl` / `sidecar-nohb.jsonl`、编排 `schedule.log`）。

- **引擎** `s2c_pg30.py`（alice 五设备，alice 每 20s 应用层心跳，固定波次
  0/900/1710）。
- **侧车** `ws_load.py` 两进程：alice2/carol2 发 60s 应用层心跳（真实客户端
  节奏），bob2 **不发心跳**（G11 观测点）；每 5s 发送；连接即发
  `journal_c2c_lease` 预热帧。
- **种子**：`lease_wall_diag.py seed` 于 22:49:47.403Z 为 alice1→bob 签发
  C2C 每 peer 租约，L2 实证 `lifetime_s=2040.0`，原墙 23:23:47.403Z
  （T+1456.3s，落在第二波与第三波之间）。engine 连接后每 20s 心跳；
  attach/心跳重锚按 `TTL−60s` lead 阈值续签该缓存租约，因此第三波可用。
- 系统时钟未被修改。

| T+ (s) | UTC | 事件 |
|---|---|---|
| — | 22:49:47.403 | 种子租约签发（C2C alice1→bob，TTL 2040s；原墙 23:23:47.403 = T+1456.3s） |
| — | 22:59:23.011 | 侧车三角色连接：会话/C2C 租约签发（TTL 2040s；墙 ≈ T+2031.9s） |
| — | 22:59:28.368 | 引擎启动，五设备连接（20s 应用层心跳） |
| 0 | 22:59:31.101 | **PG STOP**（docker stop，唯一授权容器）；首个 `pg_no_response` |
| 0.001–0.007 | 22:59:31.102–.108 | 第一波：C2C 删除 accepted（seq 7）、C2G 删除 accepted（seq 12）；同 id 重放均同一收据 |
| 901.0 | 23:14:32.100–.107 | 第二波：C2C seq 8、C2G seq 13 accepted；重放同收据 |
| 1456.3 | 23:23:47.403 | 种子租约**原墙**；此前已被心跳重锚续期，本时刻不拒绝 |
| 1711.0 | 23:28:02.108–.122 | 第三波：C2C seq 9、C2G seq 14 accepted；重放同收据 |
| 1800.424 | 23:29:31.521 | 最后一个停库采样（共 1791 个，最大间隔 1.020s；墙钟偏差 −1.7ms、0 次 >0.5s 跳变） |
| 1800.424 | 23:29:32.103 | `outage_complete` seconds=1800.424，failed_sender_checks=0，socket_lost=None；无 `heartbeat_closed`（无 1013） |
| 1802.682 | 23:29:33.784 | **PG 可达**（ping OK） |
| — | 23:29:33–34 | post-restore 首次观测：6 accepted / 0 refused（原消息均在；attempts 均 accepted/accepted） |
| — | 恢复后 18.664–21.871s | 6 个墓碑投影首次观测到（上界；`hidden_for_uid=0`，pg_checkpoint 与 WAL seq 匹配，原消息行消失） |
| — | post-restore 段 | `check_devices` 五设备 PASS（BOB/BOB2/CAROL/ALICE/ALICE2；27 次重复拉取身份不变、12 次 WS 设备 ACK 确认、3 条排除项）；`post_restore_complete` accepted=6 refused=0 uncertain=0 failed_sender_checks=0 socket_lost=None；`protocol_probe_pass` |

**结果账**

- **停库时长**：采样 elapsed 1800.424s；PG 不可达从 22:59:31.101 持续到
  23:29:33.784（T+1802.682s）。
- **时间完整性**：1791 个采样最大间隔 1.020s；墙钟与单调钟累计偏差
  −1.7ms、0 次 >0.5s 跳变。
- **删除动作**：6 次尝试（3 C2C + 3 C2G，每次含同 id 重放）= **6 accepted
  + 0 refused**。每个 accepted 的重放返回同一收据（幂等）；6 个 WAL 标识
  互不相同（C2C seq 7/8/9，C2G seq 12/13/14）。
- **侧车（按服务端应答时刻分桶）**：1960 次发送 = **1960 SERVER_ACK + 0 显式
  拒绝 + 0 次无应答**，零重连、零错误：

  | 角色 | 心跳 | 类型 | 发送 | ACK | 拒绝 | 无应答 |
  |---|---|---|---|---|---|---|
  | alice2 | 60s（34 次，0 失败） | C2C | 778 | 778 | 0 | 0 |
  | carol2 | 60s（34 次，0 失败） | C2C | 404 | 404 | 0 | 0 |
  | bob2 | 无 | C2C | 389 | 389 | 0 | 0 |
  | bob2 | 无 | C2G | 389 | 389 | 0 | 0 |

  - 停库期无 1013 / 无会话关闭；心跳侧车 34 次心跳全部有应答。
  - 不发心跳的 bob2 恢复后 0 拒绝（C2C 首 ACK 23:29:34.629Z；继续验证 G11）。
- **与修复前两跑对照**：

  | 项 | 第一跑 18b56791f | 第二跑 967d271d6 | 第三跑 cb72e2833 |
  |---|---|---|---|
  | 租约 TTL / Journal 上限 | 1800s / 1800000ms | 1800s / 1800000ms | **2040s / 2040000ms（v59）** |
  | 停库实测 | 1800.178s | 1800.216s | **1800.424s** |
  | 删除判定 | 5 accepted + 1 refused | 5 accepted + 1 refused | **6 accepted + 0 refused** |
  | 侧车发送（ACK/拒绝/无应答） | 1960（1894/66/0） | 1960（1940/20/0） | **1960（1960/0/0）** |
  | 引擎 socket 结局 | ExceptionGroup（关闭码未记录） | 1013 `session_check_unavailable` | **无关闭；socket_lost=None** |
  | post-restore / check_devices | 未执行；reconcile 6/6 | G15 503 处中止；独立腿 PASS | **引擎内完成 6/6；五设备 PASS** |

### 3.2 第二跑历史（候选 `967d271d6`，1800s 无裕量租约墙）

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

**场景 A 第三跑**（PG 于 23:29:33.784Z 可达，候选 `cb72e2833`）：

- **PG 侧（引擎 post-restore 段完整执行）**：
  - 6 个动作全部 accepted、0 refused、0 uncertain；首次观测时 6 个动作原消息
    均在、`attempts` 均为 `["accepted","accepted"]`；
  - 6 个 accepted 删除的墓碑行在恢复后 **18.664–21.871s** 内被首次观测到
    （`delete_projection_observed.observed_after_recovery_s`，是「恢复后首次
    观测」的上界，不是投影器完成时刻）：WAL seq 7/8/9（C2C）与 12/13/14
    （C2G）全部匹配，`hidden_for_uid=0`、`pg_checkpoint` 一致、原消息行消失；
  - 无 refused，故无需负向收件箱断言（0 条）；
  - `post_restore_complete`：accepted=6 refused=0 uncertain=0
    failed_sender_checks=0 socket_lost=None；
    `protocol_probe_pass` duration=1800.424s action_count=6。
- **设备侧腿（引擎内 `check_devices`）**：五设备全部 PASS——
  `device_read_twice` 27 次（首次 ACK 丢失后同 DID 重拉得到同一通知身份）、
  `ws_device_ack_confirm` 12 次（BOB 首设备经 WS `CLIENT_ACK` 两次尝试）、
  `device_ack_and_repeat` 5 行（BOB/BOB2/CAROL/ALICE/ALICE2）、
  `device_excluded` 3 条；无需独立补跑脚本，设备侧结果已在第三跑引擎收据中。
- **旧式离线补拉**：引擎已按支持客户端合同带 `c2c_cursor=wal:start`
  （R3-9 修复），第三跑 post-restore 拉取不再被 G15 503 阻断
  （G15 旧式子句本身仍未修，见 GAPS G15）。
- **G11 与自愈**：无心跳 bob2 恢复后 0 拒绝（C2C 首 ACK 23:29:34.629Z），
  侧车与引擎全程零拒绝、零 1013。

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
  不丢账）；R3-12 已按属主批准把上限抬到 2040s 并重锚每 peer C2C 租约，
  第三跑实测 6/6 accepted、无拒绝窗口、无 1013；**未过项不再是租约墙**，
  而是 G1（E2EE room-key）与 G2（W-1 冷节点 attach）。
- 旧式（无游标）离线补拉的 503（G15）与 webhook 入站 503 的 ~24s 延迟
  （G16）是已记录缺口，不改判定口径；第三跑 `post_restore_complete` 已在
  引擎内置位并完成 `check_devices`（第二跑的独立腿记录保留为历史）。
