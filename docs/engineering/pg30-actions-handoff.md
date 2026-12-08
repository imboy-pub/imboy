# PG30-ACTIONS-24H 任务计划 / 24h Action-Faces Plan

> **期限 / Deadline**: 2026-12-09 13:00+08（24 小时）
> **来源**: PG30 收口后属主令——WS 清单剩余 BLOCKED 行（除 E2EE 标记 TODO 外）24 小时内全部 PASS
> **基线**: work/pg30-closeout @ e859e114（含 main 集成）

## 目标（Definition of Done）

四条 BLOCKED 行 → **PASS**：每行在真实短停库探针（PG down ≥5min）中证明——
动作经 journal WAL 提交（受理时点判定）、恢复后投影落 PG 读模型、设备可见语义成立。
E2EE（加密正文进 WAL 信封）= **TODO**（属主标记，密码学设计另立项，不在本期）。

## 设计契约（freeze v1，各轨道必须遵守）

1. **动作事件**：`event_type = <<"message.c2c.action.v1">>`；分区 `<<"act:", Uid/integer, ":", Peer>>`；
   event_id 确定性派生 `<<"act:", Uid, ":", Peer, ":", ActionBin, ":", TargetMsgId>>`；
   走**通用 ingest 面**（无租据 proof，与 devack 同构：handler 侧 session_gate 承担认证）。
2. **动作集**：`<<"read">>`（已读游标/批量 msg_ids）、`<<"ack">>`（操作确认）、
   `<<"revoke">>`（撤回：target msg_id + 原 created_at）、`<<"edit">>`（编辑：target + 新 payload）。
3. **窗口判定在受理时点**（handler 内，服务器时钟——BEAM 停机期间运行中）：
   revoke: Now − target.created_at ≤ 120_000ms；edit: ≤ 86_400_000ms。
   判定失败 → 拒绝回执；判定通过 → WAL 提交回执 `{accepted, judged_at}`。
   恢复后投影用**融合守卫**（`commit_action_tx/9`，judged_at 锚）复核窗口——独立复核步已删，
   单次行查询同时判窗口/所有权/歧义/expiry/终态。
   **三层时间锚（wedge 修正 round-2 收口）**：① 受理回扫——目标诞生时戳验自 journal
   `message.c2c.accepted` 事件服务器时戳（PG 行 `accepted_at` 的上游权威源头；窗口自定界
   回扫，页粒度停止+10s 偏斜裕量+10 页帽）；扫描确证窗口界内无目标 → 入口即拒
   `TARGET_NOT_FOUND`（伪造 claim 永不进 WAL）；journal 读败/页帽 → 降级 claim 判定
   （事件标 `birth_source=client_claim`，融合守卫兜底）。② 融合复核——投影传真窗口 +
   judged_at 锚 vs PG 行权威时戳（`resolve_accepted_ms`：trusted accepted_at），拒绝 =
   `window_violation_authoritative` 无 PG 写入；守卫前置（只读判卫先于 accept_tx 插回执行），
   投影 tx 内 catch 拒绝不留部分写入。③ 排空判据——迁移到效果路径 not_found 唯一出口：
   `c2c:` 分区 journal 头 ≤ checkpoint → 拒绝跳过；头领先 → `act_target_pending` 重试；
   判据不可得退化到重试、绝不退化到跳过。附带修复：E2EE 目标编辑
   （`encrypted_target` throw 无 catch → 批重试 wedge 隐患 #2）补拦为尽力拒绝。
   stub 插目标降级为测试库应急手法。
4. **typing 不进 WAL**：`message_router_logic` journal 分支放行 `<<"input">>` ephemeral 中继
   （imboy_syn 转发对端在线会话，coalesce+TTL 丢弃，离线静默）。
5. **quote/burn 白名单**：`msg_c2c_logic:journal_text_context` 与 `msg_journal_c2g_send:plain_text`
   允许 `reply_to`（校验引用目标属于同会话，引用信息入 payload）与 `expire_secs`
   （payload 透传，投影端以**原 created_at + duration** 计算 expire_at——时点保真）。
6. **投影**：`msg_journal_projector` 消费域追加 `act:` 前缀 → 新回调
   `msg_journal_c2c_action_projection`：折叠确定性 id → 既有 PG 动作逻辑 → checkpoint `act:` 分区。
7. **前端兼容**：payload 键与既有 PG 动作 wire 形状一致，投影复用既有逻辑不改契约。

## 卡与工作树

| 卡 | 分支/工作树 | 范围 |
|---|---|---|
| T-A+D | work/act-typing-quote (wt-typing-quote) | typing 中继 + quote/burn 白名单 |
| T-B | work/act-readack (wt-readack) | read/ack 动作通道（handler+投影+读模型） |
| T-C | work/act-revoke-edit (wt-revoke-edit) | revoke/edit 动作通道（受理时点窗口判定） |
| T-INT | work/pg30-actions (wt-actions) | 整合 + 计划文档 + 验收窗 |
| T-V | — | 短停库探针（≥5min）全轨实证 + 收据 |

## 验收门

- 每卡：make compile 绿 + 聚焦测试绿（新增模块自带测试）
- T-V：`docker stop` PG ≥300s → typing 实时到对端 / read+revoke+quote 经 WAL 提交回执 accepted → 恢复 → 投影落 PG（read 游标、revoke/edit 动作、quote/burn 透传）→ 收据 `pg30-actions-window-receipt.json`
- 24h 期限：2026-12-09 13:00+08 前四行全部改 PASS 并回填 WS 清单
