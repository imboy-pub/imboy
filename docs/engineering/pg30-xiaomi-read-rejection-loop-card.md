# 小米 read-rejection 重试循环根因卡

- 卡 ID: PG30-XIAOMI-READ-REJECTION-01
- 状态: ROOT_CAUSED_FIXED（服务端修复已入候选并经真机验证；余项见文末，待属主裁定）
- 提出 / 关闭: 2026-12-13，IMBOY_PG30_CLOSEOUT_20261207（fc57 冻结候选窗收窗后立卡，
  终局联合窗 `finaljoint200635` 后闭环）
- 关联状态键: `pg30_xiaomi_read_rejection_card_20261213`、`pg30_joint_window_20261213`
- 关联历史: v47 r4 / fc57 / fc58 同位现象（跨候选存在，非某一候选的回归）

## 现象

真停机窗的 outage 相与恢复后，小米真机侧 C2C 已读回执被服务端以「可重试」拒绝后进入
重试循环；fc57 窗（限流夹具收紧值）连锁打满 WS 业务限流桶触发 `msg_rate_limited`
392 次，并伴随对账项 R3b「小米 devack 分区 seq=NONE」。

## 根因（已实证，原「限流共桶」假设不成立）

1. **限流不是原因**：限流放宽（5e50e1b12）后的 fc58 窗与终局联合窗
   `finaljoint200635` 服务端日志 `msg_rate_limited` / `rate_limited` 均为 0 次，循环照旧。
   fc57 的 392 次只是收紧夹具下被本循环放大的可见症状。
2. **服务端把确定性结果报成可重试**：`msg_journal_c2c_mutation_ingress:submit/7` 对路由
   判定的一切非 `{journal, _}` 结果统一回 `journal_action_rejected
   reason=journal_unavailable retryable=true`，其中包括显式仲裁结果 `unowned`。
   `unowned` 表示该会话对没有 Journal 代次（WAL 里没有这对会话的任何消息），入口受理的
   read / revoke / edit 都不可能在那里得到验证，重试不可能成功。**PG 健康时同样如此**：
   QA 节点实测（PG 正常）uid 998804 对未切换对端 998805、995002 回
   `journal_unavailable retryable=true`，对已切换对端 995003 回 `lease_unavailable`。
3. **客户端固定节拍全量重发**：可重试拒绝的待发项被保留（`_handleJournalActionReceipt`），
   `_flushChatPending` 固定 5 秒一轮把**全部** N 个待发项重发，无退避、无上限，速率 = N/5s；
   待发项遇可重试拒绝不出队，随每次新已读累积。fc58 logcat（PG 已恢复 12 分钟后）：
   12:18:04 / :09 / :14 / :19 / :24 / :29 每轮 ≥20 条（logcat 折叠同行，此为下界），6 轮
   120 条 `journal_action_rejected`，全部 kind=read、对端 998805（未切换）。
4. **群已读 HTTP 路径同构**：`POST /api/v1/groups/:id/read` 停库期间挂到连接池超时
   ~6.0s 才回 503，待发项保留；每轮串行重发全部 N 项。联合窗实测 N=5，周期
   ≈ 5×6.05s + 5s ≈ 35s，3.5 分钟 27 次 POST。
5. **R3b 归因更正**：小米 devack 分区 NONE 与本循环无关。小米客户端的原生 `CLIENT_ACK`
   落 `c2c_device_receipt` / `c2g_device_receipt`（`c2cack` / `c2gack` 分区），`devack:`
   分区只由驱动端的 `device_ack` 动作写入。实证：联合窗后 `c2g_device_receipt`
   （998804，设备 QKQ1.190828.002）最大 `target_partition_seq` = 1092 = 对账值
   `c2gact:999952=1092`，即小米设备回执已覆盖到窗口末尾的群动作序号。属对账口径问题
   （非产品缺陷），对账脚本需按客户端类型选择 devack 检查点。
6. **两条悬挂 S2C 行（另一独立现象）**：`s2c-82a04a0b…`、`s2c-762e25aa…`（uid 998804，
   群 999251，`C2G_DEL_EVERYONE`）带 `s2c_tenant=pg30-strict-v43`，而该群在 Journal 里的
   代次租户是 `pg30-xiaomi-v45-local` → `delete_recipient_authority` 回
   `group_owner_mismatch`，行永久处于「不确定」并每 ~4 分钟重查、PG 恢复瞬间 7 条。
   成因是测试库转储跨 Journal 租户身份复用（测试数据），产品侧缺口是 Journal
   `recipient_status/6` 对这类行返回原始错误而非终局拒绝。

## 修复（本车道，服务端）

- `submit/7`：`unowned` 改回**终局拒绝** `reason=c2c_mutation_unowned retryable=false`；
  `unavailable`（owner 未知 / 超时）仍为可重试 `journal_unavailable`。与入口自身声明的
  合同一致（权威类违规回 INVALID，因为重试不可能成功；只有 Journal 不可达是 TRANSIENT）。
  回执形状不变，`journal_action_rejected` 动作登记不变。
- 客户端无需改动：既有逻辑对不可重试的 read 拒绝直接出队（`settleC2cRead`）。
- 验证：
  - 单测 `msg_journal_c2c_mutation_ingress_tests`：edit / read / revoke 三类 `unowned`
    终局拒绝、`unavailable` 仍可重试、两者都不触发租约查询与 WAL 追加；
  - QA 节点热载修复后的模块（导出表与原模块逐项一致）：未切换对端回
    `c2c_mutation_unowned retryable=false`，已切换对端仍回 `lease_unavailable retryable=true`；
  - 小米真机（最终客户端 2f2c70e02 构建，QA 包）：打开未切换 C2C 会话，发出 3 条
    `message_read`，各收到 1 次终局拒绝，其后停留 35 秒零重发、零「可重试拒绝」日志。
- 窗口证据不受影响：改动只在 `unowned` 分支；已切换路由与 `unavailable` 分支的行为不变。

## 余项（不阻塞本车道合并；待属主裁定或另立卡）

1. **未切换会话的已读语义（产品决策）**：WAL-only 合同下，未切换会话的 read / revoke /
   edit 现在是显式终局拒绝——对端收不到这类会话的已读回执。main 上 `message_read` 走
   PG 读模型（`msg_c2c_logic:c2c_read/3` 仍在树内，只是不再被路由）。可选方向：
   (a) 维持现状，与 C2G「早于本车道的目标显式拒绝」的合同一致；
   (b) 未切换会话的 read 回落到 PG 读模型；(c) read 触发惰性切换（与 text 发送对称）。
   (b)(c) 改变授权与写路径，需属主裁定后另立卡，不在冻结候选内实施。
2. **客户端待发已读的退避**：真瞬态（停库 / Ra 不可达）下仍是固定 5 秒全量重发，建议
   指数退避并封顶。本修复后待发项遇终局拒绝即出队、N 不再累积；已过停机窗的客户端头
   不在本次改动。
3. **群已读 HTTP 路径**：停库期间每个待发项占用一次 ~6s 的连接池等待；建议服务端对
   停库态快速失败或客户端 HTTP 层退避。
4. **Journal `recipient_status/6`**：对外来租户 / 被取代代次的行应回终局拒绝而非原始
   错误（Journal 仓改动，需新版本与重新钉版）。
5. **观察项**：停库期间停在聊天页时离线补拉约 2 次/秒（`has_more=true, fetched=0`）持续
   轮询，有界、离页即停。

## 边界

- 不覆盖 Widget 自动恢复 ACK（门禁②，见 `pg30_widget_gate2_20261213`）。
- 不纳入 Bot/Agent/Application 专属 22 条范围。
