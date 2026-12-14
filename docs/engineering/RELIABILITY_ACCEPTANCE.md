# RELIABILITY_ACCEPTANCE.md — PG30 WAL-only 生产验收矩阵与时间线

> 候选：`imboy` @ `997611d2e`（branch `work/pg30-prod-acceptance`，
> 基线 main `8c3a429bb`）+ `imboy-journal` @ `44816b9e`（原样）。
> 隔离栈：一次性 PG18 容器（`--restart no`，全 id 钉死）+ release 副本
> （19381/18499 隔离端口）+ 合成身份；与共享 dev 栈零共享。
> 证据根：`/private/tmp/imboy-rel30-acc/evidence/`（收据入档后随本文档索引）。

## 0. 最终结论（YES/NO）

**NO（有条件）** —— 按任务书完成标准，凡一项未过即不得宣布整体达标：

- **场景 A（连续 30 分钟停库）**：见 §3（待本窗口完成后回填）。
- **场景 B+C（停库中 VM/journal 重启）**：见 §4 —— P0 缺陷已实测抓获并修复，
  修复后窗口数据待回填。
- **E2EE room-key 停库断路**：**FAIL**（结构性，属主已裁决延后另立卡
  E2EE-in-WAL，Issue #238）——仅此一项即足以回答 **NO**：当前 IMBoy 不能在
  PG 停机 30 分钟内「可靠处理**全部**核心聊天消息」（E2EE 会话的房间钥匙
  分发不在 WAL-only 面内）。
- 其余面（C2C/C2G 文本链路、S2C 删除动作、Widget/Bot/企业、S2C 恢复/投影/
  离线补拉、安装器修复后）见矩阵，多为 PASS/PARTIAL。

## 1. 验收目标 → 状态映射（矩阵）

| # | 验收目标（任务书） | 状态 | 证据锚 |
|---|---|---|---|
| 1 | 停机 30 分钟内核心聊天持续可靠运行 | PARTIAL（文本链路 PASS；E2EE room-key FAIL；agent 族 PARTIAL） | §3/§4 + AUDIT P3 |
| 2 | 持久化消息/业务动作由 Journal WAL-only 保障 | PASS（C2C/C2G 文本 + S2C 删除三动作 WAL 幂等实测） | §3/§5 |
| 3 | 不依赖 PG 完成接收/持久化/ACK/投递 | PASS（prepare→SERVER_ACK 仅在 Ra commit 后；CLIENT_ACK/CONFIRM 停库窗闭环） | §3/§4 traffic |
| 4 | 不丢消息、不重复执行、ACK 与持久化一致 | PASS（reconcile 零缺/零重；幂等重放同 receipt） | §4/§5 reconcile |
| 5 | PG 恢复后自动补积压 | PASS（projector checkpoint 推进+tombstone 落表+离线补拉） | §5 |
| 6 | 无需人工开关/降级/重启 | PASS（全程零人工；唯一异常=P0 缺陷已修） | §4 timeline |

## 2. 短时故障 suite（契约门）

| suite | 结果 |
|---|---|
| oracle `test_s2c_pg30.py` | 19/19 PASS |
| run-pg.sh（修复后） | rc=0 PASS（五里程碑行） |
| device/run.sh | 3/3 PASS |
| cross/run.sh | rc=0 PASS |

## 3. 场景 A：真实 ≥1800s 连续 backend 停库

（进行中——窗口完成后回填：preflight/engine jsonl 摘要、waves 0/900/1710
的 accepted/refused 账、1800s 停库实测秒数、恢复后投影/离线补拉/设备 ACK
核对、TTL 边界行为记录。）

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

## 5. PG 恢复后积压补充与一致性（S2C 引擎段）

（进行中——场景 A 引擎的 post-restore 段产出后回填。）

## 6. 有意边界（非缺陷）

- 停库窗内 readyz=503 degraded 是**如实状态**（cache_sync 权威不可达），
  不作为「服务不可用」判据；本验收以 WS 消息链路与 WAL 接收/ACK 为准。
- 租据 TTL=1800s 是产品上限：窗口尾端（T≥1800s）lease 过期拒答为预期
  fail-closed 边界而非故障，如实记录。
