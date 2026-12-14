# RELIABILITY_ACCEPTANCE.md — PG30 WAL-only 生产验收矩阵与时间线

> 候选：`imboy` @ `18b56791f`（branch `work/pg30-prod-acceptance`，基线 main
> `8c3a429bb`）——场景 A / B+C 的实测候选；其后提交只增加验收证据字段、诊断
> 脚本与文档，不改产品运行时行为。`imboy-journal` @ `44816b9e`（原样）。
> 隔离栈：一次性 PG18 容器（`--restart no`，全 id 钉死）+ release 副本
> （19381/18499 隔离端口）+ 合成身份；与共享 dev 栈零共享。
> 证据根：`/private/tmp/imboy-rel30-acc/evidence/`；场景 A 收据：
> [pg30acc-scenario-a-receipt.json](./receipts/pg30acc-scenario-a-receipt.json)
> （数字由原始日志推导，不手抄）。

## 0. 最终结论（YES/NO）

**NO。** 按任务书口径，任何一项未过即不得宣布整体达标。未过的三项：

1. **授权租约墙（本轮实测坐实，GAPS G10，待属主裁决）**
   WAL-only 面的每个动作都要带授权租约；租约只能在 PG 可读时签发，寿命
   `journal_lease_ttl_seconds=1800s`，Journal 侧上限 `MAX_LEASE_MS=1800000`
   相同，且校验无提前量。连续停库 30 分钟时每个连接都必然在 PG 返回前撞墙：
   - 会话租约（接收、C2G 发送）锚在最后一次 PG 背书的签发（attach / 心跳）；
   - C2C 每 peer 租约锚在该 `(token, peer)` 上一次 PG 背书的签发，**不随心跳
     刷新**，并按 `sha256(token)` 的节点级缓存被同 token 的新连接复用——
     重连不刷新墙；
   - 实测（停库 1800.2s）：连接即签发的侧车，租约墙落在 **T+1781.7s**、首个
     被拒发送在 **T+1782.5s**，PG 于 **T+1802.7s** 才可达——**拒绝窗口
     ≥21s**；引擎复用 6 分钟前签发的旧 C2C 租约，第三波 C2C 删除（T+1710）
     被拒，6 次删除 **5 成 1 败**；带心跳的连接在会话墙被服务端关闭
     `1013 session_check_unavailable`。

   → 验收目标 (1) 不成立。
2. **E2EE room-key 停库断路（G1）**：**FAIL**（结构性，属主已裁决延后另立卡
   E2EE-in-WAL，Issue #238）——仅此一项即足以回答 NO：当前 IMBoy 不能在 PG
   停机 30 分钟内「可靠处理**全部**核心聊天消息」。
3. **W-1 冷节点停库 attach 503（G2）**：停库窗内 VM 重启后，未缓存设备权威的
   冷节点拒绝 WS attach（fail-closed，存量会话不受影响）。

成立的：目标 (2)(3)(4) 在租约寿命内 PASS——WAL-only 接收/持久化/ACK/投递、
零丢失零重复、恢复后墓碑投影 6/6；(5) PG 侧 PASS，设备侧腿 NOT RUN；
(6) 运行期零人工开关 PASS，但连续性在租约墙处中断。

## 1. 验收目标 → 状态映射（矩阵）

| # | 验收目标（任务书） | 状态 | 证据锚 |
|---|---|---|---|
| 1 | 停机 30 分钟内核心聊天持续可靠运行 | **FAIL**（租约寿命内 PASS；租约墙后 C2C/C2G 被拒、心跳连接被关；E2EE room-key FAIL；agent 族 PARTIAL） | §3；GAPS G10/G1/G3 |
| 2 | 持久化消息/业务动作由 Journal WAL-only 保障 | PASS（C2C/C2G 文本 + S2C 删除三动作 WAL 幂等实测；停库 1800s 内 Ra commit 回执） | §3/§4 |
| 3 | 不依赖 PG 完成接收/持久化/ACK/投递 | PASS（租约寿命内 prepare→SERVER_ACK 仅在 Ra commit 后；墙后路径在 5s 签发超时后显式拒绝，不假成功） | §3/§4 |
| 4 | 不丢消息、不重复执行、ACK 与持久化一致 | PASS（侧车 1960 次发送 1894 ACK + 66 显式拒绝、0 次无应答；同 id 重放同收据；墓碑投影 6/6） | §3/§5 |
| 5 | PG 恢复后自动补积压 | PASS（PG 侧：墓碑投影与投影游标；本跑投影时延未测）；设备侧 NOT RUN | §5 |
| 6 | 无需人工开关/降级/重启 | PASS（运行期零人工；墙后自愈：C2C 下一次发送即惰性重签；会话租约在下一次心跳续签——真实客户端 60s） | §3/§5；GAPS G11 |

## 2. 短时故障 suite（契约门）

| suite | 结果 |
|---|---|
| oracle `test_s2c_pg30.py` | 22/22 PASS（19 判据 + 3 留痕用例） |
| run-pg.sh（修复后） | rc=0 PASS（五里程碑行） |
| device/run.sh | 3/3 PASS |
| cross/run.sh | rc=0 PASS |

## 3. 场景 A：真实 1800s 连续停库（`window-a-20261214T154155Z` 引擎 +
`window-a-20261214T154147Z` 侧车，imboy=18b56791f）

引擎 `s2c_pg30.py`（alice 五设备，alice 每 20s 应用层心跳，固定波次
0/900/1710）+ `ws_load.py` 侧车（alice2/bob2/carol2，每 5s C2C+C2G，连接即发
`journal_c2c_lease` 预热帧，无应用层心跳）。系统时钟未被修改。

| T+ (s) | UTC | 事件 |
|---|---|---|
| — | 15:41:47.89 | 侧车三角色连接：会话租约与 C2C 租约此刻签发（墙 = 16:11:47.89） |
| — | 15:41:56.10 | 引擎启动，五设备连接（引擎 socket 的会话墙 ≈ 16:11:56） |
| 0 | 15:42:06.24 | **PG STOP**（docker stop，唯一授权容器）；首个 `pg_no_response` |
| 0.006 | 15:42:06.25 | 第一波：C2C 删除 accepted（`s2cdel:c2c:81001:81002` seq 2）、C2G 删除 accepted（`s2cdel:c2g:…` seq 2）；同 id 重放均返回同一收据 |
| 901 | 15:57:07.25 | 第二波：C2C seq 3、C2G seq 3 accepted；重放同收据 |
| ≈1427 | ≈16:05:53 | 引擎 alice 的 C2C 租约墙（复用被杀的首跑在 15:35:52.97 签发的租约） |
| 1710 | 16:10:36.24 | 第三波 C2C 删除发送 → **16:10:42.26 refused**（6.0s）；重放 16:10:47.27 refused（5.0s） |
| 1715 | 16:10:47.28 | 第三波 C2G 删除 **accepted**（seq 4）；重放同收据（会话租约仍有效） |
| 1781.7 | 16:11:47.89 | 侧车会话租约与 C2C 租约到期（连接 + 1800s） |
| 1782.5 | 16:11:48.7 | 侧车首个被拒发送：三角色 C2C 与 bob 的 C2G 此后逐帧 `service_unavailable`（每帧约 5s 后应答，socket 保持打开） |
| 1800.2 | 16:12:06.43 | 最后一个停库采样（共 1790 个，最大间隔 1.026s） |
| — | 16:12:06.24 | 引擎在 start+1800 发心跳，落在会话墙后 → 服务端关闭连接（由代码与时序推定，18b56791f 未记录叶子；同一关闭码由压缩诊断复现） |
| 1802.7 | 16:12:08.99 | **PG 可达**（ping OK） |
| — | 16:12:08.99 | 引擎 `probe_incomplete / ExceptionGroup`——post-restore 段未执行 |

**结果账**

- **删除动作**：6 次尝试（3 C2C + 3 C2G，每次含同 id 重放）= **5 accepted
  + 1 refused**。每个 accepted 的重放返回同一收据（幂等），5 个 WAL 标识互不
  相同。
- **停库时长**：采样 elapsed 1800.178s；PG 不可达从 15:42:06.24 持续到
  16:12:08.99（T+1802.75s）。
- **时间完整性**：1790 个采样无缺口；墙钟与单调钟 1800s 累计偏差 +11.6ms、
  无跳变——拒绝不是时钟问题。
- **侧车**：全程 1960 次发送 = 1894 次 SERVER_ACK + 66 次显式拒绝，
  **0 次无应答**。停库期内（按服务端应答时刻）1664 次 ACK、14 次拒绝，拒绝
  全部在墙后；零重连、零错误。被接受的 5 个删除事件均以 S2C 通知送达侧车
  设备（C2C 删除 8 帧/2 个事件、C2G 删除 18 帧/3 个事件）。
- **判定**：目标 (1) **FAIL**（租约墙）；目标 (2)(3)(4) 在租约寿命内 PASS。

**拒绝归因（受控实验，压缩 TTL=120s，运行时环境变量，不改系统时钟；只解释
原因，不替代上面的真实 1800s 证据）**——证据目录见收据 `lease_wall_mechanism`：

| 实验 | 结果 |
|---|---|
| 租约时间语义探针（真实签发路径） | 会话租约与 C2C 租约均 +110s ok、**+120s `expired`**——校验无提前量 |
| 压缩 TTL | A 在 t=0.03s 经预热帧签发（L2 寿命 120.0s）；同 token 新连接 B（t=40.0s）首发后 L2 的 `issued_at` **不变**（复用）；PG 停于 t=50.3s；**t=135s C2C 文本被拒**（5004ms，`S2C/service_unavailable`）；**t=140s C2C 删除被拒**（5004ms，`status=rejected reason=lease_storage_unavailable retryable=true`）；**同 socket 的 C2G 删除 6ms 接受**（会话租约到 t=160s）；t=168s 心跳 → **关闭 1013 `session_check_unavailable`**；PG 恢复后同 token 新连接 C2C 接受且 L2 **重签** |
| L2 存活对照 | 两个 peer 的 L2 条目在 PG 停→恢复前后都在；恢复后的新连接继续复用（`issued_at` 不变） |
| 同 token 并发对照 | 同 token 第二个连接并发在线、突然断开，均不淘汰共享 L2；之后的新连接仍复用 |
| 残留租约观察 | 把 TTL 改为 120 后，新连接的首发 C2C 仍复用 43 秒前签发的 1800s 租约——**TTL 只在下一次签发生效**；因此压缩诊断改为先发预热帧并校验寿命 |

侧车与引擎的差异由此闭合：侧车连接即发预热帧（服务端无条件重签，锚在连接
时刻）；引擎不发预热帧，首发 C2C 走缓存查找，复用了被杀首跑（同一 token）
留下的租约，所以它的 C2C 墙比自己的会话墙早约 6 分钟。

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

**场景 A**（PG 于 16:12:08.99Z 可达）：

- **PG 侧对账 6/6 PASS**（`s2c/scenario_a_reconcile.py` 复用引擎同名函数
  `targets_exist / projection_rows / source_position / projected /
  compare_attempts`，只读）：5 个被接受的删除均有墓碑行，`event_id` 与收据
  一致、`conv_seq` 与原消息一致（C2C 659/660/661，C2G 331/332/333）、
  `hidden_for_uid=0`、投影游标 ≥ WAL seq（C2C 分区 3 ≥ 2/3，C2G 分区 5 ≥
  2/3/4）、原消息行已消失；1 个被拒的删除原消息仍在、无墓碑。
- **自愈**：C2C 在 PG 恢复后的下一次发送即惰性重签（侧车 alice/bob/carol
  恢复后 104/52/54 次发送全部接受，零拒绝）；会话租约只在应用层心跳续签，
  不发心跳的侧车 bob 其 C2G 在恢复后仍被拒 52 次直到运行结束（16:16:46Z）
  ——GAPS G11（真实客户端 60s 心跳，最多一个心跳间隔自愈，无需人工）。
- **NOT RUN**：引擎 `check_devices`（逐 DID 离线补拉、重复设备 ACK）与
  「墓碑投影在恢复后多少秒内完成」的时延测量——引擎在租约墙处被关闭，
  post-restore 段没有执行（GAPS G13）。不以代码存在或单测通过代替。

## 6. 有意边界（非缺陷）

- 停库窗内 readyz=503 degraded 是**如实状态**（cache_sync 权威不可达），
  不作为「服务不可用」判据；本验收以 WS 消息链路与 WAL 接收/ACK 为准。
- 压缩 TTL / 短停库诊断只用于解释机制，不替代真实 1800s 停库证据；诊断
  期间系统时钟未被修改。
- 租约过期后的拒绝与 1013 关闭本身是正确的 fail-closed 行为（不假成功、
  不丢账）；**未达标的不是这个行为，而是「30 分钟连续停机」这一验收目标
  与 1800s 租约上限不相容**——处置选项见 GAPS G10，需属主裁决。
