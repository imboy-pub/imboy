# RELIABILITY_AUDIT.md — PostgreSQL 停机 30 分钟 WAL-only 可靠性审计

> 任务：IMBoy PostgreSQL 停机 30 分钟可靠运行能力探测、修复与投产验收
> 交付分支：`work/pg30-prod-acceptance`（imboy）/ 同名分支（imboy-journal）
> 本文随各 Phase 推进持续更新。状态词汇：PASS / PARTIAL / FAIL / BLOCKED / NOT TESTED。

---

## Phase 0：本地环境与代码基线（2026-12-14 实测）

### 0.1 仓库与版本

| 项 | imboy | imboy-journal |
|---|---|---|
| 本地主检出 | `/Users/leeyi/project/imboy.pub/imboy` | `/Users/leeyi/project/imboy.pub/imboy-journal` |
| 本地 main HEAD | `2fc08f693`（干净） | `44816b9e9b`（干净） |
| 任务参考基线 | `ba168648c` | `44816b9e9b` |
| 关系 | `ba168648c` 是本地 HEAD 与远程 main 的祖先 | 与参考基线完全一致 |
| 远程 main（github） | `8c3a429bb`（领先本地 5 个提交） | `44816b9e9b`（一致） |
| 远程 main（gitcode/origin） | gitcode=`2fc08f693`、origin(gitee)=`8c3a429bb` | github 唯一 remote |

**工作 worktree（本任务全部写入发生地）**：
- `/private/tmp/imboy-rel30` @ `8c3a429bb`，分支 `work/pg30-prod-acceptance`
- `/private/tmp/imboy-journal-rel30` @ `44816b9e`，分支 `work/pg30-prod-acceptance`
- 用户主检出未被切换/未更新（遵循任务保护令）。

**本地落后于远程的差异分析**（任务预案触发：imboy 本地落后远程 5 提交，不覆盖、先分析）：
- `8c3a429bb` #296 Rules V2 注册表+rollout ledger（治理车道）
- `1ad3474fe` #294 恢复 cache_authority 拒绝名单用例（测试）
- `03e97a5c4` #293 validation entrypoints 清单（治理）
- `56167a440` #292 license policy（合规治理）
- `100baa284` #291 generated-code provenance（治理）
- 结论：5 个提交全部属治理/CI/测试域，**不触碰消息可靠性路径**；基于远程 main `8c3a429bb` 工作在可靠性域与参考基线 `ba168648c` 等价且更新。
- `ba168648c..8c3a429bb` 之间含 `c7b846a99`（#283，企业 WAL 路径四项缺陷修复，12-14 合并，**属可靠性域**，已包含在候选中）。

**跨仓依赖**：`imboy/include/deps.mk:49`
`dep_imboy_journal = git https://github.com/imboy-pub/imboy-journal.git 44816b9e9b...`
→ 候选 imboy `8c3a429bb` 精确钉住候选 journal `44816b9e`（== journal main）。

### 0.2 其他 worktree（并行车道，禁触）

`/private/tmp/imboy-be188-tests`、`imboy-cache-auth-test`、`imboy-fix-exec-bit`、
`imboy-gov-ledger`、`imboy-gov-new09-s3`、`imboy-new10/11/12` 属并行治理车道，本任务不读写、不清理。
运行中的共享容器（`imboy_pg18` dev 库 4323、`oa-sandbox-pg18`、`frosty_archimedes`、`moya-garage-dev`、livekit）非本任务所有，停库演练使用**一次性自建容器**，严禁停共享容器。

### 0.3 工具链

- OTP 29（erts 17.1.2）、rebar3 3.28.0、Docker 29.9.3；磁盘余 72Gi（83% 已用）。
- 既有测试基础设施：`test/acceptance/delivery/c2c_pg_outage.py`（C2C 停库演练）、
  `test/acceptance/delivery/s2c/s2c_pg30.py`（S2C 真实 1800s 停库演练，#223）、
  `test/acceptance/delivery/s2c/{run-pg,device/run,cross/run}.sh`（短时故障 suite，端口 18143-18145）。

### 0.4 既有证据盘点（收据均绑定旧候选，按契约不可转移）

| 收据（docs/engineering/receipts/） | 绑定候选 | 结论 |
|---|---|---|
| m09-drill-receipt-v2 / m10-1800s-drill | backend `0712bf7ad` / journal `7c9b4c4` | 1815s，15123 确认；M10=PASS_WITH_FINDINGS（F-M10-01 超载静默漏收） |
| t10-all-type-window | backend pg30-closeout 树 / journal `bda68e9`（pin c091f7efb） | run2 ≥1800s 全类型 PASS_WITH_DOCUMENTED_BOUNDARIES |
| c2g-outage-drill | （旧候选） | PASS，590s 窗 |
| pg30-actions-window | work/pg30-actions 集成树 @14225bd6e | PASS 短停库（read/ack/revoke/edit 经 WAL） |
| v08-fault-injection | （旧候选） | PASS |
| s2c-pg30.md（#223 指南） | Journal v18 配套候选 | **真实 1800s + 真机可见性 NOT_RUN，发布验收 BLOCKED**（文档在册口径） |

**推论**：本任务的核心增量 = 在**当前候选**（imboy `8c3a429bb` + journal `44816b9e`）上重做
真实 ≥1800s 停库窗口取证 + 补齐五 Phase 审计矩阵 + 四份交付文档。历史收据仅作链路理解输入。

### 0.5 #283（c7b846a99）可靠性域变更摘要（12-14，已含于候选）

1. 企业凭证授权过期后全部 503 → `read_admitted/2`：Journal 优先、缺失时单 PG 事务复核并发布授权，授权有效期内不碰 PG。
2. 身份映射写入使缓存路由失效 → `send_prepared/3` stale 重备路由+同一签名请求重试一次（发送 nonce 未消费，不重复投递）。
3. 应用类消息不投递在线端+离线补拉 503 → 投递面放行 application/system 归属（origin 键校验）；离线回放跳过不受理引用并保持未确认。
4. 既有红夹具 `identity_lookup_failure_tests` 修复（69/69）。
未覆盖（#283 自述）：应用类/系统类端上渲染、真机断线离线补拉、INT-10/INT-50 在线实证。

---

## Phase 1：可靠性链路地图（2026-12-14，agent 全图 + 本人矛盾裁决与关键点亲核）

### 1.1 总体判定（本人亲核确认）

1. **用户消息受理面已完全 Journal 化**：C2C/C2G 用户发送不存在可达的 legacy PG 写路径；`msg_store_ds:stage` 现存调用者仅剩 S2C 后台通知、AI 回复（P0 缺陷 D1-D3）与死代码。T0 文档「未切换会话/群仍按 PG 写链路」的描述在当前候选**不再成立**。
2. **ACK 语义全链一致：先 Ra quorum 提交、后回执**。未发现「WAL 确认前发成功 ACK」路径；超时统一归一 `{error, outcome_unknown}` → `service_unavailable`（`msg_journal_writer.erl:382-383`）。
3. C2C 支持懒激活（`send_with_new_cutover` → cutover:ensure，需 PG 建 fence）；**C2G 无懒激活**：unowned → 直接 `unavailable`，激活唯一入口=控制面 `imboy_ctl db c2g-backfill`（内部 RPC `msg_journal_c2g_cutover_logic:activate/3`；建群事务只写 PG fence `group_repo.erl:210`，不激活 Ra）。
4. 停库容忍结构上限=租约 TTL 1800s（签发/续期硬依赖 PG；Ra 校验无 PG）。**TTL=1800s 与 30 分钟窗口零裕量**（F5/D6 同源）。

### 1.2 两 agent 矛盾裁决（本人亲读源码）

Phase 4 agent 称「Bot 群消息未属群走 legacy staging」，Phase 1 agent 称 C2G 无 legacy 回退。**裁决：两者都对，但描述对象不同**——`msg_c2g_logic:c2g/3` 普通文本唯一出口=`msg_journal_c2g_send:route`（`msg_c2g_logic.erl:102`，unowned→unavailable，无 legacy 回退）；`stage_and_deliver_group_action`（`:362,:413,:596-604`）是群**动作**（edit/revoke）的 legacy 路径，仅特定流程可达。普通群消息 fail-closed 判定以本人亲读为准。

### 1.3 逐入口归类（完整表由 agent 产出，此处录判定；file:line 证据在审计过程记录）

| 入口族 | 归类 | 停库 30min 预期 |
|---|---|---|
| C2C text/quote/burn（已切换会话） | journal-wal-only | 可发送（租约有效期内）；同 ID 重试回原 conv_seq 不重投 |
| C2C 未切换会话 | mixed（懒激活需 PG） | 显式 `service_unavailable`，无假成功 |
| C2C mutation（revoke/edit/read） | journal-wal-only | 可受理（限 WAL witnessed 目标，F4）；投影恢复后落 PG |
| C2C read_action/ack_action | journal-wal-only | 全程可用 |
| C2C device_ack / CLIENT_ACK | journal-wal-only | 可用（AHEAD 检查走 Ra 非 PG） |
| C2C typing/input | ephemeral（正确排除 WAL） | 静默丢弃（设计明确） |
| C2G 普通文本（已激活群） | journal-wal-only | 可发送；收件人快照冻结进 WAL |
| C2G 普通文本（未激活群） | **NOT-WIRED fail-closed（F1）** | 拒绝——PG 健康时同样拒绝（激活是运维前置） |
| C2G 群动作/群 device_ack | journal-wal-only | 可用（成员权威在 Ra） |
| S2C 三类删除（C2C_DEL_EVERYONE 等） | journal-wal-only | 可用；确定性 per-recipient 通知 ID |
| S2C 无前缀 CLIENT_ACK（journal 租约会话） | 拒绝 `ack_persistence_failed` | fail-closed 正确 |
| C2S to=sync | PG-only（只读） | 显式 `{error:storage_unavailable,retryable}`，不伪装空页 |
| WebRTC 信令 | mixed（WAL 短窗 + call 租约） | 已建 call 可继续；新 call 不可建立 |
| 群系统通知 send(save) 族 | mixed/PG-bound | 部分失败无确定性重放身份（F6） |
| S2C reaction/pinned/conversation_*/channel_logic_notify | **契约标 durable、实现 nosave（F7a 错位）** | 帧丢失，靠重连后 sync 兜底 |
| logged_another_device | **security_control 但 push-only（F7b）** | 离线设备永不感知 |
| AI agent 回复族 | **无 WAL + fire-and-forget（Phase 4 D1-D3）** | 静默丢 + 在线误报 |

### 1.4 发现清单（合并 Phase 1 agent 产出 + 本人裁决）

- **F1（P1）C2G 未激活群 fail-closed 且无懒激活**：`msg_journal_c2g_send.erl:15-19` 唯一出口对 unowned 一律 unavailable；激活=控制面 `db c2g-backfill`；`db c2g-cutover-check` 为部署验证门。新群在两次 backfill 之间不可发 C2G（PG 健康时亦然）。与 C2C 懒激活不对称。修法建议（不本轮实施）：route 对已提交 fence 的群做 C2C 同构懒激活，或建群提交后异步激活。本轮演练按生产 runbook 显式 backfill。
- F2/F3（P0，与 Phase 3 E-P0-1/E-P0-2 同源）：e2ee_room_key 与附件/加密正文 fail-closed 拒绝。
- F4（P1）C2C mutation 仅受理 WAL witnessed 目标；cutover 前历史消息 revoke/edit → terminal 拒绝；批量 read 含未 witnessed 目标整批拒绝。
- F5（P1）租约 TTL 1800s=窗口上限；停库期无法新建/续期租约；到期连接关闭后重连需 PG。**场景 A 实测修正（见 6.5 / GAPS G10）**：墙不一定落在窗口末端——C2C 每 peer 租约锚在该 peer 上一次签发，可能早于停库起点任意时刻；最好情形（连接即签发）实测死尾仍 ≥21s。
- F6（P1）`msg_s2c_ds:send(save)` 家族无确定性通知身份、单成员失败继续循环。
- F7（P2）契约-实现错位三件（durable 标 vs nosave 实现 / logged_another_device push-only / key_changed_ack 无持久化）。
- F8（P2）死代码与过时模块文档（msg_s2c_logic 旧 delete 子句「先删后 stage」仅靠路由拦截保持不可达；act: revoke_edit 通道无注册表接线）。
- F9（P2）mutation 已提交-回执倒挂（accepted_at 查询失败回 rejected{retryable}，重试得 duplicate，语义安全但体验倒挂）。

**专项核查 a-e 结论**：a) 活跃链路无「不可逆修改→WAL staging 失败仍成功」（死代码中存在该形态，靠路由拦截隔离）；b) WAL 群消息/动作 ID 确定性+收件人集合受理时冻结+投影单事务全收件人，无部分成员误报成功；c) 补拉面=C2C/C2G 消息与动作（1h 窗）+三类删除+device_ack；只在线=typing/RTC 信令/nosave 族；d) typing 正确排除 WAL；e) 错位见 F7。

**Phase 1 判定：核心消息链路（C2C/C2G 已激活/动作/ACK/删除）= journal-wal-only PASS（设计）；缺口=F2/F3（P0，属主延后）、F1/F4/F5/F6（P1）、F7/F8/F9（P2）。**

## Phase 2：Journal WAL-only 核心能力审计（本人亲审，2026-12-14）

审计对象：imboy-journal @ `44816b9e`（machine v58）。全仓 src 10,473 行；核心 `imboy_journal_wal_machine.erl` 4,440 行。

### 2.1 架构判定

- Journal = **Ra 3.3.0 单 Ra 组共识状态机**（ra_machine，`imboy_journal_wal_machine.erl`）。Backend 通过 `ra:process_command` 同步提交命令：返回 `{ok, committed, EventId, Partition, Seq}` 仅在多数派复制 + Ra 自身 log 落盘之后（`imboy_journal.erl:143-175`，admitted_command：先 `ra:consistent_aux({admit,Bytes})` 准入门，后 process_command）。
- **Journal 自身 deps 仅 `ra 3.3.0`**（rebar.config）——零 PG 依赖。PG 停机期间 Journal 的可靠写入路径完全独立（Ra log = 本地磁盘 WAL）。
- 状态机内存态只存**索引/指纹/游标**（`init/1`：events 元数据不含 payload、event_ids、idempotency、partition_seq/index、checkpoints、partition_cutovers、group_conv_seq）；事件载荷只存 Ra log，读取经 `{log, [RaIndex]}` effect 回读（`wal_machine.erl:2883-2908` read_event）。**内存队列不承担持久化职责**。
- 启动：`imboy_journal_sup.erl`——`mode` env（默认 `single`；`disabled` 为显式退出）；DiskGuard 子进程仅 `disk_guard_enabled=true` 时启动（默认 **false**）。

### 2.2 逐项审计结论

Journal 自带 28 个测试套件（recovery_tests / single_recovery_tests / storage_tests / wal_machine_tests / cluster_quorum_tests / disk_guard_tests / m02_leader_change_tests / m02_capacity_caps_tests 等），Phase 6 场景 B 复跑其恢复套件。

| # | 检查项 | 结论 | 证据 |
|---|---|---|---|
| 1 | WAL 追加写入 | PASS（设计） | `append_with_owner→append_event→append_within_global_capacity`（wal_machine:2826-3362）；返回 committed 仅在 Ra 多数派落盘后 |
| 2 | fsync/持久化边界 | PASS（设计） | 持久化边界=Rá log（Ra 默认 fsync 策略）；Journal 未覆盖 Ra fsync 配置 → Ra 默认生效；无内存队列谎报持久 |
| 3 | 事件唯一 ID + 幂等键 | PASS | event_id 唯一（event_id_conflict）+ idempotency_key→canonical ETF sha256 指纹（2973-3024）；同 key 同内容→duplicate(原 seq)；同 key 异内容→idempotency_conflict |
| 4 | 重复写入处理 | PASS | tombstone 回收后保指纹（2991-3021）；legacy 指纹不可验证时 `verify_historical_retry` WAL 回读复核（imboy_journal.erl:160-175） |
| 5 | 消费确认 | PASS | `checkpoint` 仅 required_consumers 白名单（3967-3995）；单调、≤head；`unknown_consumer` 拒绝 |
| 6 | 回收/轮转 | PASS | 回收=min(required consumers)+replay window 释放（4012-4018, 4020-4050）；release_cursor 回收 Ra log（3249, 3987-3989）；RTC 预算隔离（3152-3177） |
| 7 | 崩溃恢复 | PASS（设计） | Ra 自身 WAL+快照；apply 确定性；machine_version 协商 v58+迁移逻辑（93-109）；recovery_tests 套件在库 |
| 8 | 显式拒绝 vs 谎报成功 | PASS | 容量/租约/授权全部显式 error 返回：capacity_exceeded / dedup_capacity_exceeded / partition_capacity_exceeded / authorization_required / partition_owner_mismatch（3297-3307, 2826-2853）；**无谎报成功路径** |
| 9 | 磁盘守卫 | PARTIAL | `disk_guard.erl`：启用时 fail-closed（guard 死→unavailable；快照缺→measurement_unavailable；陈旧→stale）；但 `disk_guard_enabled` **默认 false** → 磁盘满防护退化为「写失败报错」而非预防性拒绝；部署面是否默认启用待 Phase 5 核定（潜在 P2 配置项） |
| 10 | 版本兼容 | PASS | machine v58 + machine_version 协商迁移（93-109）；保留字事件族 v>=N 门控；`mode=disabled` 显式退出；T0/契约文档与 v58 对齐 |

### 2.3 对任务核心问题的回答

1. PG 停机时 Journal 可独立完成可靠事件写入？**设计上 YES**——零 PG 依赖、Ra 本地 WAL；30 分钟实证待 Phase 6。
2. 核心路径 WAL 前访问 PG？**Journal 侧无**。Backend 侧待 Phase 1 报告核定。
3. 内存队列承担 WAL 职责？**Journal 侧无**（内存仅索引+指纹）；Backend 侧待 Phase 1/4。
4. 恢复后重放幂等？**YES**——apply 确定性 + 双键去重 + tombstone 指纹 + WAL 回读复核。
5. Journal 重启后从 WAL 恢复全部未完成工作？**YES（设计）**——Ra log 重放+快照；recovery 套件在库，Phase 6 场景 B 实证。
6. 磁盘满明确拒绝？**YES（guard 启用时预防性拒绝；未启用时写失败显式报错，不谎报成功）**；默认关为 P2 配置观察项。

### 2.4 边界与观察项（如实记录）

- **租约上限 1800s**（`imboy_journal_lease.erl:9` MAX_LEASE_MS=1,800,000ms）：停库前签发的会话/对端租约最长覆盖 1800s；停库期间无法续期（续期依赖 PG 权威）。冷登录（首次授权）在停库期间不可用——**已知设计边界**，30min 窗口内热会话存活的验收以此为前提；超窗或冷登录需求=BLOCKED 项。
  - **实测修正（6.5）**：这个前提在真实 1800s 停库下不成立——TTL 与窗口等长，没有裕量；且「停库前签发的租约最长覆盖 1800s」只是上界，C2C 每 peer 租约的实际剩余寿命取决于该 peer 上一次签发时刻（不随心跳刷新、重连不刷新）。验收目标 (1) 因此判 FAIL，处置选项见 GAPS G10。**已由 R3-12 修复**：v59 上限 2040s / 2040000ms 且 C2C 每 peer 租约随 attach/心跳重锚，第三跑 1800.424s 全通过（见 Phase 7 R3-12 与 ACCEPTANCE §3.1）。
- `disk_guard_enabled` 默认 false：若原生安装器不启用 → 磁盘满时依赖 Ra 写失败显式报错（不谎报成功，但不预防性拒绝）。待 Phase 5 核定部署默认值。
- 事件元数据含 payload_sha256 但不含 payload——WAL 事件**载荷明文仅存于 Ra log**（加密责任在 Backend 信封层，Phase 3 核定）。

**Phase 2 判定：PASS（设计层）+ 2 个待 Phase 5/6 核定项**（disk_guard 部署默认值、30 分钟实证）。

## Phase 3：E2EE room-key 全链路（2026-12-14，agent 审计 + 调用链核验）

### 3.1 核心判定

**room-key 中继在本候选上结构性断路（非停库降级）**：`e2ee_room_key` 帧已注册（`imboy_ws_action_registry.erl:101-102`），但 journal 化后的受理白名单要求 `action=:=<<>> 且 e2ee=:=null`（`msg_journal_c2g_send.erl:77-79`；`msg_c2c_logic.erl:330-334`）→ room-key 帧与加密正文（e2ee≠null）在**正常与受限两种模式下都被立即拒绝 service_unavailable**，拒绝发生在任何 PG 访问之前（fail-closed，不产生假成功，但能力整体不可用）。

journal 侧文档自证（`docs/engineering/pg30-status.json`「e2ee_room_key_relay：按属主决定延后另立卡（E2EE-in-WAL）…本车道不实施」；Issue #238；journal 仓 `WEBSOCKET-EVENT-INVENTORY.md:38,85`「房间密钥转发未含（随 E2EE TODO）」）→ **这是属主已记录在案的延后项，非未知缺陷**。

### 3.2 逐环节判定（摘要）

| 环节 | 状态 | 停库行为 |
|---|---|---|
| room-key 帧受理（C2C/C2G） | **断路**（白名单拒） | 拒绝，无 PG 访问 |
| 目标设备集合/分发 | 无 journal 事件类型 | 新设备停库期拿不到密钥（HTTP key 面 100% PG 依赖→5xx） |
| 轮换/加入/退出 attestation | 旧 PG 链 register 分支已死代码 | 停库期世代变更不可投影 |
| e2ee_key_changed_ack | 纯临时回显（无持久化） | 受限模式被拒；丢失无补拉 |
| e2ee_device_key_changed | PG-only，`_ = send` 吞广播失败（e2ee_logic.erl:182） | 上报 500；通知瞬断→对端陈旧公钥不可解 |
| e2ee_trust_changed | PG-only + TTL 5min + 无补拉 API | 停库期撤销无法提交；提交成功广播失败仅记日志→被撤销方不知情（安全缺口） |
| 密钥材料安全 | 服务端零密码学设计 + CI 守护（check_server_zero_crypto.sh）；日志仅 key_id/byte_size | P2 残余：DEBUG_LOG 全帧 dump 受 LOG_LEVEL 过滤（msg_c2g_logic.erl:439） |

### 3.3 缺陷清单

- **E-P0-1 room-key 中继结构性断路**（属主已延后另立卡 E2EE-in-WAL / Issue #238）——验收矩阵记 FAIL，缺口文档给最小修法：(a) 短期独立 handler + 显式 `policy_violation` 区分类别不支持与服务不可用；(b) 正解 journal 增加 `e2ee.room_key.relayed` 事件类型（不透明密文 payload + Ra 成员快照 + msg_id 幂等，对齐 `msg_journal_writer.erl:24-31` 模式）。
- **E-P0-2 加密正文（e2ee≠null）被 journal 车道拒绝**（同根因）。
- E-P1-1 key_changed_ack 无持久化；E-P1-2 device_key_changed 广播失败被吞；E-P1-3 信任撤销知情单向缺口；E-P2-1 DEBUG_LOG 暴露残余；E-P2-2 历史 room-key 密文行留存策略。

**Phase 3 判定：FAIL（E-P0-1/E-P0-2，属主已记录延后项；普通消息可靠不推定 E2EE 可靠）**。本轮不跨过属主决定实施 E2EE-in-WAL（见 RELIABILITY_GAPS.md 首位缺口）。

## Phase 4：Widget / Bot / Agent 全覆盖（2026-12-14，agent 审计 + 本人亲核 P0 证据）

### 4.1 入口覆盖判定（摘要）

| 入口 | journal 接入 | 停库行为 | 判定 |
|---|---|---|---|
| 客服 widget 访客消息 | WAL：`append_cs_widget_event`（journal 仓 imboy_journal_cs_widget.erl:14-78） | 已属会话全程零 PG；新会话/换 token 需 PG → 显式失败 | 覆盖 |
| 客服坐席回复 | WAL：`msg_journal_cs_send` → `append_fenced_event`（request_sha256 幂等） | wal 路由持续；route 判定不可用 → 503 | 覆盖 |
| Bot 单聊直发 | WAL：`msg_c2c_logic:68-156` journal-only（无 PG 回落）+ `msg_journal_bot_lease` | 活租约（TTL≤1800s）内持续；签发需 PG → 显式 503，nonce 不消耗 | 覆盖 |
| Bot 群消息 | wal 群→journal；legacy 群→staging | 按群归属分叉 | 覆盖 |
| 企业应用直发 | WAL：`msg_journal_enterprise_direct_send`（nonce 单次消费 + Idempotency-Key + #283 read_admitted） | 活 grant 内持续；冷启动显式拒绝、nonce 未消费可重试 | 覆盖 |
| **AI agent 单聊回复** | **无**——`_ = msg_store_ds:stage(...)`（ai_agent_reply.erl:174，本人亲核） | stage 失败静默→回复永久丢失；`send_next` 照推在线设备→**在线可见但历史无（误报成功）** | **未接入（P0）** |
| **AI agent 群回复** | wal 群有 WAL；legacy 群 `_ = msg_c2g_logic:c2g(...)`（ai_agent_group_reply.erl:275，亲核） | legacy 群 staging 失败静默丢（LLM 费用已花） | **部分（legacy 群 P0）** |
| **AI agent 主动/周报** | 无——同款 `_ = stage(...)`（ai_agent_proactive.erl:62，亲核） | 停库期静默跳过 | **未接入（P0）** |
| **Agent 任务终态卡** | emit 全吞异常恒 ok（agent_task_observer.erl:39-45，亲核）+ durable 投递结果丢弃 | 终态卡停库期永久丢失，恢复后无补投 | **未接入（P0/P1）** |
| 频道 incoming webhook | 无（PG 插入面） | PG 错误误映射 404；无幂等键 | 未接入（P1/P2） |
| moment 点赞通知 | ephemeral（no_save，设计明确） | 不适用 | 覆盖 |
| 系统通知 send_tx 族 | staging 并入调用方事务 + WAL 名册门控（msg_journal_s2c_notice） | 事务失败=业务整体显式失败 | 覆盖 |

### 4.2 缺陷清单（已亲核证据的标 ★）

- **D1（P0★）AI agent 单聊/主动回复绕过 journal 且忽略持久化失败**：`ai_agent_reply.erl:174`、`ai_agent_proactive.erl:62` 的 `_ = msg_store_ds:stage(...)` 吞掉 PG staging 错误后照常 enqueue+`message_ds:send_next` → 停库期静默丢 + 在线端误报成功。最小修法：stage 失败显式错误处理（不得照常推送）；中期接 journal（复用 bot/journal-only 链路，Phase 7 设计）。
- **D2（P0★）agent 群回复对 legacy 群静默丢**：`ai_agent_group_reply.erl:275`。
- **D3（P0/P1★）agent 任务终态卡停库期静默丢**：`agent_task_observer.erl:39-45` 全吞异常 + durable 投递无重试无补偿。
- **D4（P1）频道 webhook 停库期 404 误报**：`channel_webhook_logic.erl:117-126` PG 错误与无效 token 同映射。
- **D5（P2）webhook 入站无幂等键**：`channel_logic_message.erl:699` 无 RequestId 版本被调用。
- **D6（P2）授权 TTL 1800s 与 30min 窗口零裕量**（全局 journal_lease_ttl_seconds 默认 1800）：窗口末端 grant 到期→fail-closed 显式拒绝（正确但可用性归零）；运维预案=停库前预热。**实测修正（6.5）**：「预热」只对计划内停库可行，且预热后仍是零裕量（实测死尾 ≥21s）；C2C 每 peer 租约不随心跳刷新，非计划停库下对某 peer 的 C2C 可在停库开始后任意时刻失效。升级为设计裁决项 → GAPS G10；**已由 R3-12 修复（2040s v59 上限 + 每 peer 重锚）**。
- **架构观察（P2）**：journal 通用原语（fenced 协议）已可复用，但机器命令/授权模块按业务硬编码于 journal 仓（`imboy_journal_wal_machine.erl:152-244` + machine_version 门槛）→ 新增消息业务需跨仓发布。与任务「新业务不改 journal」原则存在张力，登记为发布约束，非本次重构范围。

### 4.3 未确认项（移交 Phase 6 实证或后续）

U1 journal-owned pair 上 agent 回复（legacy 表）在 WAL 读路径可见性；U2 widget 附件 WAL 拒绝面；U3 策略缓存 miss 概率；U4 msg_store_worker 恢复排水延迟与 backlog_delivery 覆盖面；U5/U6 群 WAL 路径成员 fence 与企业群/频道分支零 PG 推断；U7 bot 群消息停库授权。

**Phase 4 判定：Widget/Bot/企业直发=PASS（协议闭环完整）；AI agent 全家族=FAIL（D1-D3，P0，Phase 7 修复）**。

## Phase 5：原生安装器与部署配置（2026-12-14，agent 审计 + P1 证据亲核）

### 5.1 架构基线（全形态共用）

Journal 与 imboy 同 BEAM 内嵌运行：release 含 `{ra, load}, {imboy_journal, load}`（relx.config:26）；`imboy_app.erl:110-121` 显式 `ensure_all_started(imboy_journal)` 失败即拒启，且先于 cowboy 监听器（journal 未就绪不可能接流量）；`/readyz` 聚合 `journal_ready()`（leader 在位）。零开关护栏：`scripts/checks/reliability/check_wal_only_switches.py` 禁止 WAL-only 旁路开关（ALLOW 空），`mode=disabled` 被代码拒绝（imboy_app.erl:126-129）——**代码层无法通过配置关掉 journal**。

### 5.2 安装方式 × 检查项矩阵

| # | 检查项 | 源码 | compose dev/test | compose prod | helm | native-shell |
|---|---|---|---|---|---|---|
| 1 | 自动安装 Journal | PASS | PASS | PASS | PASS | PASS |
| 2 | WAL 持久卷/权限 | PARTIAL | PASS | PASS | **FAIL**（无 journal 卷，容器临时层） | **FAIL**（沙箱未授权 journal 目录） |
| 3 | 启动顺序 | PASS | PASS | PASS | PASS | PASS* |
| 4 | 健康探针 | N/A | PASS（readiness 聚合 journal） | PARTIAL（prod service 无 healthcheck） | PASS | PARTIAL（无周期探针） |
| 5 | 崩溃自动恢复 | PASS | PASS | PASS | PARTIAL | FAIL*（EROFS 崩溃循环 3 次后 unit 永久 failed） |
| 6 | WAL 容量告警 | **FAIL** | **FAIL** | **FAIL** | **FAIL** | **FAIL**（disk_guard 默认 false+零接线零指标） |
| 7 | PG 恢复自动同步 | PASS | PASS | PASS | PASS | PASS（projector 轮询+checkpoint 不推进不回收） |
| 8 | 升级保留 WAL | PASS | PASS | PASS | FAIL（Recreate 丢容器层 WAL） | PASS*（阶段目录+current symlink） |
| 9 | 零开关判定 | PASS | PASS | PASS | FAIL(卷) | FAIL(沙箱) |

关键证据（本人亲核）：`deploy/native-shell/lib/services.sh:10-14`（prepare_accounts 只建 backend/postgres/garage，**无 journal 目录**）+ `:171-172`（`ProtectSystem=strict` + `ReadWritePaths=$DATA_DIR/backend` 不含 journal）→ ra ensure_dir EROFS → 节点崩溃循环；`deploy/helm/values.yaml:77-88`（仅 log/priv PVC）+ `deployment-backend.yaml:237-260`（仅两处挂载）→ journal WAL 落容器层。

### 5.3 缺陷清单（Phase 7 实施范围）

- **I-P1-1（亲核）native-shell journal 目录被 systemd 沙箱阻断**：最小修法三处——prepare_accounts 增 `install -d -m 700 -o imboy -g imboy "$DATA_DIR/journal"`；unit `ReadWritePaths` 追加 journal；tests/run.sh 补断言。
- **I-P1-3（亲核，bootstrap 实测发现）`journal_lease_tenant` 未被任何安装形态渲染**：`{imboy, journal_lease_tenant}` 为 C2C cutover ensure、群控制投影、企业直发、CS 鉴权、reminder 等 ~20 处的必需键（grep src/ 全部为读侧），但 sys.config.example / render.sh / release sys.config 均无此键——**全新默认安装无法建立任何新会话 cutover（PG 健康时同样失败，`journal_cutover_tenant_unavailable`）**。生产现役靠服务器本地 sys.pro.config 手工补（漂移面）。最小修法：渲染层增加该键（专属单实例部署可给部署级默认值），sys.config.example 补注释示例；演练栈经 bootstrap 补丁注入 `{journal_lease_tenant, {dedicated, <<"rel30acc">>}}`。
- **I-P1-4（亲核，bootstrap 实测发现）示例配置默认幽灵集群节点**：sys.config.example:224 `{cluster_nodes, ['node1@127.0.0.1','node2@127.0.0.1']}` → 单机源码安装/Docker 构建（Dockerfile cp example→sys.config）在未设 `IMBOY_CLUSTER_NODES` 时节点尝试加入幽灵 peer（日志「加入集群失败: no_nodes_connected」），`imboy_cache_sync` 永等权威（status=recovering）→ readiness 永 degraded、`/readyz` 503。零开关原则下单机默认应为显式 `[]`。演练栈以 `IMBOY_CLUSTER_NODES="[]"` 显式单节点。
- I-P2-3 **全形态 disk_guard 零接线零默认**（与 Phase 2 §2.2#9 呼应）：渲染配置启用 `disk_guard_enabled=true` + 显式预算键；readiness 聚合 `imboy_journal_disk_guard:status/0`；prometheus 专项告警。（注：属运维开关，非 WAL-only 写路径开关，不违反 check_wal_only_switches 门禁。）
- I-P2-4 compose prod service 无 healthcheck（镜像 HEALTHCHECK 不含 journal readiness）→ 复用 dev 形态 healthcheck。
- I-P2-5 蓝绿 sys.pro.config 反向覆盖无 journal 段漂移校验 → 构建期 fail-fast 校验 data_dir 绝对路径。

**Phase 5 判定：compose（dev/test/prod）与源码安装=PASS（零开关成立）；helm=FAIL（I-P1-2）；native-shell=FAIL（I-P1-1）→ 修复后复评。**

## Phase 6：故障注入与真实验收

### 6.1 隔离栈（bootstrap_stack.sh up）

一次性 PG18 容器 `imboy-rel30-acc-pg18`（image imboy/pg18:3.7.0-1 @18499，
`--restart no`，container id `dca4e84c71d2ce45…` 全程钉死为唯一停库授权目标）
+ release 副本（http 19381 / 节点 imboy-acc@127.0.0.1 / WAL 数据目录
`$ACC/wal` / 显式注入 `{journal_lease_tenant, {dedicated, <<"rel30acc">>}}`
—— I-P1-3 的安装器缺口在演练栈以补丁方式绕过）。`IMBOYENV=local` + 测试密钥
（仅 `$ACC/acc.env` 0600，不入收据）+ `IMBOY_CLUSTER_NODES="[]"`（单节点显式
声明；幽灵 cluster_nodes 会使 cache_sync 永卡 recovering—— I-P1-4 实测）。
种子：alice/bob/carol（81001/81002/81003）× 双设备（did 88011/88021、88012/
88022、88013/88023，did 绑定 token + user_device 行——journal 会话面要求非空
auth_did 与设备权威行）。cutover：`c2c:81001:81002` / `c2c:81001:81003` /
`c2c:81002:81003` 均 epoch 1 active；群 `129113656362534912` c2g cutover active。

### 6.2 全链路 WS 冒烟（正常基线）

`ws_load.py` 三角色互发（C2C 白名单 payload 单键 `{"content": …}` + C2G 单键
+ prepare `journal_c2c_lease`（须带 msg_type）+ CLIENT_ACK 链）：46+ 帧零错
零重连，SERVER_ACK 仅在 Ra commit 后返回，CONFIRM 全闭环。
证据：`$ACC/evidence/ws-smoke.jsonl`、`ws-resmoke.jsonl`（恢复后三角色
18/18/10 sent，errors 0，reconnects 0）。

### 6.3 短时故障 suite（s2c README 契约门）

| suite | 结果 | 备注 |
|---|---|---|
| `python3 -m unittest test_s2c_pg30.py`（oracle） | **19/19 PASS** | |
| `run-pg.sh` | **rc=0 PASS（修复后）** | main 基线即红：五层陈旧（见 Phase 7 R3-2）；CI 未门禁此套件=过程发现 |
| `device/run.sh` | **3/3 PASS**（补 ERL_LIBS 后） | epgsql undef=code path 缺 deps，非产品缺陷 |
| `cross/run.sh` | **rc=0 PASS**（补 ERL_LIBS 后） | |

### 6.4 场景 B+C 窗口（停库 15 分钟 + 停库中 VM 重启 + journal 重启）

- 第 1 跑：harness 缺陷（系统 python3 缺 websockets → 流量零发；
  `PG_USER` 未落 acc.env 被 set -u 杀于 T+240）——修复入 997611d2e。
- 第 2 跑（2026-12-14 14:12:40Z，imboy=902c14bd6）：**T+240 场景 C 抓获真
  P0 缺陷**——停库期间 backend VM 重启后 180s readyz 不通，`error.log`
  三轮 crash 循环（14:27:32 / 14:28:52 / 14:30:13Z）：`msg_store_ds:init`
  → `ensure_table_exists` → `{msg_store_init_failed,no_connection}` →
  `msg_store_sup` → `imboy_sup` 整树崩 → imboy 应用拒启直至 PG 恢复。
  **停库窗内 IM 全面（含不依赖 PG 的 journal/WS 面）不可用**。
  证据：`$ACC/evidence/window-bc-20261214T141240Z/{timeline.txt,journal-restart.out}`、
  `$ACC/rel/imboy/log/error.log`。
- 第 3 跑（14:46:57Z）：P0 修复后的 release 首次上场，但窗口门仍用全量
  readyz——停库窗内 cache_sync 卡 `recovering` → readiness=degraded →
  readyz=503 属实状态，门误杀；T+94 主动停跑，门改为「listener 有响应
  （200/503 皆算 boot 成功）」（degraded≠不可用，见 ACCEPTANCE §6）。
- 第 4 跑（14:49:25Z）：**T+240 场景 C 实证 P0 修复**——VM 重启开始
  （14:53:25Z）→ `backend boot ok`（14:54:59Z，94s，修复前 >180s FATAL）；
  新 beam 日志零 `start_error/failed_to_start_child`（仅 PG 池 worker 暂态
  econnrefused）。同跑捕获 **W-1 新缺陷**：boot 后停库窗内三角色 WS 重连
  全被 503 拒（冷节点 attach 无法离线完成设备权威校验；重启前已 attach
  会话持续收发正常）→ GAPS G2。次要 harness 缺陷：CLIENT_ACK 未带真实
  did（`did_mismatch` 拒，ACK 闭环证据以第 5 跑为准）；
  `journal_restart.escript` 缺 `-name` 分布参数（场景 B 未执行，已修，
  第 5 跑补证）。收据：`receipts/pg30acc-bc-window-receipt.json`。

### 6.5 场景 A：真实 1800s 连续停库（s2c_pg30.py 引擎 + ws_load 侧车）

- 首跑（15:35:50Z，imboy=997611d2e）：oracle 仍按旧回执合同判
  `invalid_receipt`（服务端实际已受理），主动终止、PG 复位；合同迁移见
  R3-4。
- 第一轮终跑（`window-a-20261214T154155Z` 引擎 + `…T154147Z` 侧车，
  imboy=18b56791f）：停库实测 1800.178s（1790 采样、最大间隔 1.026s、
  墙钟无跳变）。删除动作 5/6 accepted；第三波（T+1710）C2C 删除被拒；
  引擎在会话墙被服务端关闭后以 `ExceptionGroup` 终止，post-restore 段未
  执行（PG 侧对账后补 6/6）。侧车 1960 次发送 = 1894 ACK + 66 显式拒绝、
  0 次无应答；墙 = 连接 + 1800s。完整时间线、结果账与判定见
  ACCEPTANCE §3；数字收据 `receipts/pg30acc-scenario-a-receipt.json`。
- 第二轮（`window-a-20261214T200250Z`，候选 **967d271d6** = 产品 3a47136b1
  R3-8 + harness）：停库实测 **1800.216s**（1791 采样、最大间隔 1.012s、
  墙钟偏差 −4.5ms）。预置 C2C 每 peer 租约墙 T+1216.8s；第三波 C2C 删除拒
  `lease_storage_unavailable retryable=true`，同 socket C2G 删除 accepted
  （seq 10）；心跳被关 **1013**（T+1801.0s）；删除 5 accepted + 1 refused。
  PG 恢复后 5/5 墓碑投影 ≤21.223s 观测到、负向收件箱 4 设备；引擎在 ALICE2
  旧式离线拉取 503 处终止（**G15 新发现**）→ `post_restore_complete` 未置位；
  设备侧腿以独立脚本在恢复后 529s 补跑 PASS（非恢复时延测量）。侧车
  1960 次发送 = 1940 ACK + 20 显式拒绝、0 次无应答；G11 修复生效（无心跳
  bob2 恢复后 C2G 55 次全接受 0 拒绝；首跑同角色 52 次全拒）。心跳侧车恢复后
  到下一次心跳（20:42:56.1Z）前仍拒 8/4 次后恢复。收据同文件
  `candidate_run`；时间线 ACCEPTANCE §3。
- **第三轮（`window-a-20261214T224946Z`，候选 `cb72e2833` / journal `d8a3e771`
  = R3-12 v59 2040s 上限 + 每 peer 重锚）：停库实测 **1800.424s**（1791 采样、
  最大间隔 1.020s、墙钟偏差 −1.7ms）。删除 **6/6 accepted、0 refused**；侧车
  1960 次发送 = **1960 ACK + 0 拒绝 + 0 无应答**；引擎 `failed_sender_checks=0`、
  `socket_lost=None`、无 1013。预置种子租约原墙 T+1456.3s（早于第三波
  T+1711.0s）被 attach/心跳重锚续期而通过第三波。恢复后 6/6 墓碑投影
  18.664–21.871s 首次观测到，引擎内 `check_devices` 五设备 PASS，
  `post_restore_complete` 置位，`protocol_probe_pass`。修复前两跑同场景为
  5 accepted + 1 refused、9.2–21s 拒绝窗口与 1013 关闭。时间线 ACCEPTANCE §3.1。
- 新增发现与更正（第二轮）：**G15** 旧式（无游标）离线补拉 503（扫描预算被
  已确认引用占满，1 小时重放窗内持续；游标拉取不受影响，Flutter 恒带游标）；
  **G16** 停库期 webhook 入站 503 约 24s 才返回；**D2 假修复更正**——R1 的
  webhook storage_unavailable 分支因 Repo 吞错不可达，dialyzer 基线门在
  R3-10（7164b9d49）后真修复并实测 404→503（PG 停）→404；R3-1 引入的
  msg_store_ds 不可达子句在 R3-11（4b719dc39）清理。`make dialyze-check`
  工作树重建 PLT 后 GREEN（177 条全在基线，0 新增）。
- **根因（受控实验：压缩 TTL / 短停库，运行时环境变量，系统时钟未改）**：
  授权租约只能在 PG 可读时签发，TTL=1800s 与 Journal 上限相同；会话租约
  锚在最后一次心跳/attach，C2C 每 peer 租约锚在上一次签发（首发/过期/
  围栏失配/预热帧）且被同 token 新连接经 L2（`Sid=sha256(token)`）复用；
  校验无提前量（+110s ok、+120s expired）。排除项：depcache 内存淘汰
  （5.7–10.5KB / 1024MB）、签名键（`config_ds:env` 即
  `application:get_env`）、墙钟跳变（1800s 偏差 +11.6ms）、hibernate/GC
  丢进程字典（微测 200/200）。→ GAPS G10（原设计裁决；已由 R3-12 按属主批准的
  Option 2 修复并由第三跑实测通过，见 Phase 7 R3-12 与 ACCEPTANCE §3.1）。
- 附带：L2 在 PG 停启前后存活；同 token 并发第二连接不淘汰共享条目；
  改 TTL 后新连接仍复用残留租约（诊断脚本因此加前置校验，R3-7）。

## Phase 7：修复记录

### R3（本轮 Phase 6/7 追加，branch work/pg30-prod-acceptance）

| # | 级别 | 缺陷 | 修复 | 回归 |
|---|---|---|---|---|
| R3-1 | **P0★** | 停库窗 VM 重启 → `msg_store_ds:init` 连接暂态崩整树（6.4 第 2 跑实测） | `staging_check/1` 分类：`no_connection` 延后 5s 重探自愈；迁移缺失维持 fail-fast 拒启；重探期缺表只记 fatal 不 crash | be01 新增 deferred-boot 用例；57/57 绿（be01+msg_store_ds_tests+msg_store_sup_tests）；commit 26d34a6e0 |
| R3-2 | P2 | run-pg.sh 五层陈旧（缺 snapshot/rejoin 表、send_next 旧合同、编译清单缺 4 模块、meck 集缺 current_member_sql/2 与 /4、读者位置未随窗口语义更新） | 全部按产品现合同修复；Expected 两条列表在新 floor=10 下重算不变 | rc=0 五里程碑行全过；commit 997611d2e |
| R3-3 | P2 | pg30acc 窗口 harness 三缺陷（`$HERE` 未定义/系统 python3 无 websockets/PG_USER 未落 acc.env） | bootstrap+run_window_bc 修复 | 第 2 跑流量真实发射（三角色零错）；commit 997611d2e |
| R3-4 | P2（harness） | s2c_pg30 oracle 仍按 #281/#283 之前的嵌套 `payload.wal` 回执判受理（场景 A 首跑把已受理判成 `invalid_receipt`） | 分类器与夹具迁到顶层 `journal_event_id/partition_key/s2c_seq + status/reason`；绑定不降、负例新增 | oracle 19/19；场景 A 终跑 5/6 accepted；commit 18b56791f |
| R3-5 | P2（harness） | 场景 A driver 缺失、窗口门误杀、ws_load 假 did、escript 缺 `-name` | run_window_a.sh + 门/参数修正 | preflight 全绿；commit 8d4b732a4 |
| R3-6 | P3（harness） | 引擎以裸 `ExceptionGroup` 终止、拒绝回执无原因 | `sender_reply` 记 `reply_status/reason/retryable`、`heartbeat_closed` 关闭码、`probe_incomplete_leaf` | oracle 22/22；commit fe4218cbe |
| R3-7 | —（诊断） | 租约墙归因工具缺失、两脚本未登记 | 压缩 TTL/L2 存活/同 token 并发三诊断 + 场景 A 只读对账脚本 + INVENTORY 登记 | 仓内版本实跑复现全部现象；commit 96472f4d5 |
| R3-8 | P3（产品·G11） | 不发心跳的连接在会话租约过期后恢复发送仍被持续拒绝（只有心跳续签） | `msg_journal_ws_session:renewing_proof/2`：仅在本地租约校验 `expired` 时按心跳同款路径重签一次再复核（PG 权威事实、从不复活已吊销围栏）；`group_text_proof/1` 与新增 `send_proof/1`（群删除）走该路径；接收侧保持 `proof/1` | ws_session 续签合同新用例 + s2c_delete 接线断言；聚焦 53/53、纯 mock 依赖方 165/165；第二跑 bob2 恢复后 C2G 0 拒绝 + g11 压缩腿；commit 3a47136b1 |
| R3-9 | P2（harness） | 引擎在墙处终止（G13）、侧车合成缺陷（缺 uid → invalid_json）、redeploy 假成功（无 get_pid / heart 复活 / eval 无句点）与 schedule 三处 shell 错误、旧式拉取 503 阻断恢复段 | 波次 loop 改返回值 + `not_attempted`；侧车加 `--heartbeat` 双进程；redeploy 用 `init:stop` + uptime 守卫 + TEST 导出守卫；`reset-inbox`/`seed`/`schedule` 编排；引擎拉取改带 `c2c_cursor=wal:start`；新增 `legacy_offline_pull_probe.py` / `scenario_a_device_legs.py` / `build_window_a_receipt.py` / `webhook_outage_probe.py` 并登记 | oracle 22→30/30；第二跑完整 1800s + 设备侧腿独立跑 + 收据由日志推导；commits 29bddc8f3…967d271d6、6882bcafb、b75ce1c7e |
| R3-10 | **P1（产品·D2 真修复）** | webhook token 查找把 PG 查询失败折叠成空行 → 停库期入站回 404（调用方误判 token 失效而轮换）；R1 的 D2 分支不可达，dialyzer 报 6 条新告警 | Repo 三查找改 `{ok, map()} | not_found | {error, term()}`；DS 三级查找任一层失败短路 `storage_unavailable`，`not_found` 仅三次干净未命中；handler 503 不变 | DS 新 6 例真 Repo + `elib_pg:one/2` 注入（对旧 Repo 反证 6/6 红）；repo 真库 2/2；logic 8/8、handler 6/6；实停 PG 404→503(24.0s)→404；commit 7164b9d49 |
| R3-11 | P3（产品·清理） | `msg_store_ds` staging 校验的 `true`/`{ok,_}` 子句与 repo 合同不符（dialyzer 2 条新告警） | 删除不可达子句并注释合同 | be01 32/32、msg_store_ds 23/23、sup 2/2；dialyze-check GREEN；commit 4b719dc39 |
| R3-12 | **P1（产品·G10）** | 普通授权租约上限 1800s=30min 停机窗，停库期无续签/重锚 → 拒绝窗口与 1013；C2C 每 peer 租约不随心跳刷新（首/二跑 5/6 accepted） | Journal 机器 v59：`MAX_LEASE_MS_V2=2040000`（v59+ 门控，v58 及更早保持 1800000）；imboy `RA_PROOF_MS`/TTL 默认 2040；attach/心跳签发成功后按 ≤1s 预算重锚缓存每 peer C2C 租约（仅在剩余 ≤TTL−60s 时，失败保留旧值，不复活撤销围栏）；`include/deps.mk` 钉 `d8a3e771` | journal eunit 142/0（lease 17 例）、xref rc=0；imboy 聚焦 19/19；dialyze-check GREEN（177/0 新）；第三跑 1800.424s：6/6 accepted、0 refused、0 1013、侧车 1960/1960 ACK；恢复后 6/6 墓碑 ≤21.871s + 五设备 check_devices PASS；commits 36eee52a3 + journal d8a3e771 |

归因注：`msg_store_worker_tests` 裸 VM 6 挂（undef via pure_mock_fixture）
经 stash 基线对照确认=既有轨道不匹配（该套件属 eunit_runner 轨道），
与本轮修复无关；`device/run.sh`、`cross/run.sh` 首跑 undef=ERL_LIBS 缺
backend deps，runner 侧使用方式问题。

## Phase 8：最终验收矩阵

见 RELIABILITY_ACCEPTANCE.md。
