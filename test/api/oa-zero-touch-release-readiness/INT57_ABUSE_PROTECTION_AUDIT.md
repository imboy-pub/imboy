# INT-57 手机号存在性探测防护审计（P02 · Final-Closeout）

- RUN：`IMBOY-OA-ZERO-TOUCH-FINAL-CLOSEOUT`
- 日期：2026-12-09（UTC+8）
- 对象：INT-57 `POST /api/internal/v1/directory/persons/provision` 及其认证/限流/监控链
- 代码基线：main `9ad0c96a8`（本 RUN 在 `docs/oa-zero-touch-final-closeout` 分支补强）
- 属主决策锚：SEC-10 **保留 `link_required.user_id`** + 每来源配额 + 异常告警 +
  合同/隐私告知（DECISIONS RR-D07 RR-DEC-01 / RR-D08）
- 纪律：**未改限流策略、未改 HTTP 合同、未连接生产**；所有代码修改先有缺口实证。

---

## 0. 结论摘要

1. **每来源限流已存在且有效**（缺口 #1 判定 ✅）：INT-57 走 `internal_write` 桶，
   键 = `(integration_system, system_id, org_id)` 双维、每分钟窗口、fail-closed
   （配置缺失 → 503 `security_gate_closed`，绝不 fail-open）。
2. **`link_required` / `mobile_ambiguous` 专项监控原先缺失**（#2/#3 ❌→已补）：
   原监控只有 INT-02 映射爆发与 admin 提权类，INT-57 结局零统计。本 RUN 以
   `provision_outcomes/5` 补齐（ETS 爆发计数 + Prometheus 计数器 + 审计分解）。
3. **审计中发现一个 P1 级监控缺陷并已修复**：爆发表 `enterprise_security_monitor_burst`
   原由首个请求进程就地建表，cowboy 请求进程退出即删表 → **计数无法跨请求累积**，
   INT-02 爆发告警实际永不触发（PARAM-023 badarg 实证）。修复 = boot 期建表（`imboy_sup:init/1`，归属
   supervisor 长命进程）+ 请求路径兜底保留。
4. **限流数值不调整**（RR-D11-02）：误报/误封/分布式一致性评估未完成前不动策略；
   多节点语义如实记录（见 §2.6），调参移交运维。
5. 结论：**满足属主决策的「每来源配额 + 异常告警」要求**；告警部署为
   模板/仓库内规则（见 `OA_ZERO_TOUCH_MONITORING.md`），生产未安装。

---

## 1. 威胁模型（为什么这是探测面）

INT-57 逐人结局泄露手机号存在性信息（oracle）：

| 结局 | 泄露信息 |
|---|---|
| `linked`（A/B） | 该手机号（新）账号存在且已绑定（B 态即建号，本身不泄露他人信息） |
| `link_required`（C 态） | **该手机号已有 IMBoy 账号**，且响应含 `user_id`（SEC-10 拍板保留） |
| `conflict/mobile_mismatch` | 该 external_user_id 绑定账号存在且手机号不同 |
| `conflict/mobile_ambiguous` | 该手机号对应 **≥2 个账号** |
| `conflict/account_unavailable` | 存在命中账号但停用/非 Human |

前提：攻击者必须持有效 `ibs_` Access Key（HMAC 签名 + 绑定组织）。因此这是
「持有合法集成凭据的一方越权探测全局手机号」风险，不是匿名探测面。
SEC-10 属主已决策接受该信息面，防护手段 = 配额（限流）+ 监控（本审计）+
合同/隐私告知（`OA_ZERO_TOUCH_PRODUCTION_RUNBOOK.md` §21.2）。

---

## 2. 九项核查结果（逐项证据）

### 2.1 INT-57 是否有按 Integration System 隔离的请求限流？——✅ 有

- 路由注册：`src/api/enterprise_internal_routes.erl` INT-57 = `rate_bucket => internal_write,
  idempotency => required, domain => integration_system, org_policy => binding`。
- 桶键（BE12/ADR-08）：`src/logic/enterprise_internal_auth.erl integration_rate_key/3`
  → `{internal_write, <<"integration_system:<sys_id>:<org_id>">>}`。
  键全部派生自**服务端认证产物 Ctx**，请求可控字段进不了键空间。
- fail-closed（INV-9）：`src/api/enterprise_internal_rate.erl` 配置缺失/非正整数/
  scope 未注册 → `{error, rate_not_configured}` → 503 `security_gate_closed`。
- 超限 → 429 + `Retry-After`（向上取整 ≥1s）。
- 数值来自 `{imboy, enterprise_internal_rate_limits}` 配置（每分钟），boot 期装配
  （`imboy_app.erl` `enterprise_internal_rate:boot_install()`）。

### 2.2 `link_required` 是否有单独统计？——❌ 原缺 → ✅ 已补

原状：审计事件 `directory.persons_provisioned` detail 只有 `linked`/`total` 聚合；
监控模块只有 int02/admin 类事件。

本 RUN 补强（两处持久化统计）：
- 审计 detail 追加 `link_required`、`mobile_ambiguous` 逐批计数（可回溯逐批分解）；
- `/metrics` 新增无标签计数器 `enterprise_int57_link_required_total`（逐批累加）。

### 2.3 `mobile_ambiguous` 是否有单独统计？——❌ 原缺 → ✅ 已补

同上：审计 detail + `enterprise_int57_mobile_ambiguous_total`。

### 2.4 能否识别同一来源短时间大量查询不同手机号？——❌ 原缺 → ✅ 已补

`enterprise_security_monitor:provision_outcomes/5`（本 RUN 新增）：
- 复用 int02 同款 5 分钟桶 ETS（同表，键 `{int57, Outcome, SourceId, OrgId, Bucket}`）；
- 每 `(integration_system, org)` 的 `link_required` / `mobile_ambiguous` 各自计数；
- 超阈值（env `enterprise_int57_probe_threshold`，默认 50）发结构化事件
  `enterprise_security_alert int57_link_required_burst` /
  `int57_mobile_ambiguous_burst`，同时递增
  `enterprise_alert_*_burst_total` 计数器供 Prometheus 规则。
- 批次粒度上限：≤100 人/批（信封级校验），探测吞吐天然被 `internal_write`
  每分钟桶 × 100/批双重封顶。

### 2.5 能否识别异常高比例的 `link_required`？——⚠️ 间接可识别 → ✅ 足够

- 逐批比例：审计 detail 现含 `link_required`/`total`，可离线计算任意批次比例；
- 在线告警采用**绝对量 + 持续量**双规则而非比例阈值，理由：
  大型存量企业首次接入的合法批量入职（如 3000 员工 80% 已有账号）会打出
  极高 link_required 比例，比例阈值误报率高；绝对量爆发（5min ≥50）+
  持续量（30min >500，见 `OA_ZERO_TOUCH_MONITORING.md`）组合已覆盖
  「高比例 + 高量」探测形态，且阈值语义对运维可解释。
- 该取舍记录于 RR-D11-04；如属主要求在线比例规则，属增量配置项非结构缺口。

### 2.6 多节点部署时限额是否仍然有效？——⚠️ 有效但按节点分桶（如实记录）

- `throttle` scope 为节点本地 ETS（`enterprise_internal_auth.erl` 注释明示
  「窗口过期回收」形态）；`enterprise_security_monitor` 爆发计数同为节点本地
  ETS（int02 既有语义，注释明示「多节点各自计数」）。
- 影响口径：**限额语义不变，绝对数值按节点数放大**（N 节点均分流量时每源
  全局上限 ≈ N × 配置值；突发集中单节点时 ≈ 配置值）。
- 本 RUN 处置：不改策略（RR-D11-02），在监控文档标注多节点观察口径；
  若需全局精确限额，需要 Redis/PG 计数或 sticky 路由——属架构决策，
  留属主/运维评估，不在「最小补强」范围内引入新基础设施。
- `/metrics` 为节点级暴露，Prometheus 多实例抓取后 `sum by ()` 可得全局量；
  告警规则按单节点实例触发（爆发事件本身就是按源聚合的，节点分片只是
  把同一源的计数摊到多个实例——监控文档给出 `sum by (instance)` 说明）。

### 2.7 现有 middleware 限流是否足以保护全局手机号查询？——✅ 足够（有界）+ 监控兜底

- 探测吞吐硬上界 = `internal_write` 每分钟桶值 × 100 人/批；
- 幂等键机制（INV-7）使**同 key 同 body 重放不再产生新判定**——探测必须
  换新 key，产生持久审计批次，可追溯；
- 单批内不同手机号 ≤100，任意探测速率下「每分钟被查询的不同手机号数」
  ≤ 桶值 × 100，攻击者无法超界；
- 整批单事务（D-07）：批次失败整体回滚，不会留下半批副作用放大 oracle。
- 结论：限流把探测压到「有界且可审计」，监控把「有界但可疑」的形态显性化。

### 2.8 日志是否避免输出完整手机号、验证码、Secret？——✅

- 审计 detail（`enterprise_directory_provision_logic.erl apply_provision/6`）：
  仅 `linked/total/link_required/mobile_ambiguous` 计数 + 认证上下文
  （`audit_detail/1`：system/org/actor），**无手机号**；
- 逐人响应 item 构造器（`item/item_code/item_linked/item_link_required`）：
  仅 `external_user_id/status/code/user_id`，**无手机号回显**；
- 监控事件（`enterprise_security_monitor`）：载荷仅 org/source/outcome/
  window/count，**无手机号、无 Secret**；
- 失败路径：`fail/1` 走 `elib_pg:abort`（tx abort），逻辑层不 logger 打参数；
  handler 层零 logger 调用（grep 实证）；
- `mobile_canonical` 仅落 PG `enterprise_directory_pending_link` 行（业务数据，
  非日志）。
- 本 RUN 新增代码遵循同一纪律（注释/日志/审计均不含手机号）。

### 2.9 告警是否有明确阈值和恢复条件？——✅（模板层，未部署）

见 `OA_ZERO_TOUCH_MONITORING.md`：7 条 Prometheus 规则逐条给出阈值、窗口、
severity、runbook 与恢复条件（increase 窗口无新事件自动 RESOLVED；
`mapping_then_escalation` 处置期间以人工关闭为准）。**生产未安装**，
属 BLOCKED_RELEASE 的部署侧待办。

---

## 3. 最小补强实现（全部复用既有设施，零新增基础设施）

| 改动 | 文件 | 形态 |
|---|---|---|
| INT-57 结局监控 | `src/logic/enterprise_security_monitor.erl` | 新增 `provision_outcomes/5`（int02 同款 ETS 爆发 + metric + 日志）、`boot_install/0` |
| **P1 修复：爆发表归属** | `src/logic/enterprise_security_monitor.erl` + `src/imboy_sup.erl` | boot 期建表（supervisor 长命进程所有）；请求路径 ensure 兜底保留（`imboy_app` 超 1200 行 ratchet 上限，故落 sup） |
| 批次接线 | `src/logic/enterprise_directory_provision_logic.erl` | `apply_provision/6` 计算结局计数 → 调监控；审计 detail 追加两键 |
| 既有 4 事件计数器 | `enterprise_security_monitor.erl` | 每个告警事件同步递增 `enterprise_alert_<event>_total`（此前只有日志，Prometheus 无法告警） |
| 部署规则 | `deploy/prometheus/rules/imboy-alerts.yml` | 新组 `imboy.enterprise_security`（7 条）；`imboy-alerts-test.yml` 补 promtool 用例 |
| 回归 | `test/api/enterprise_directory_provision_param_http_tests.erl` | PARAM-023（阈值=1 强制越限 → 断言 HTTP 结局不变 + ETS 标记 + 3 计数器增量）、PARAM-024（ambiguous 计数 + ETS） |

**HTTP 合同零变化**；限流策略/数值零变化；认证链零变化。

### 3.1 P1 缺陷取证（表随请求进程消亡）

- 复现：修复前 PARAM-023 在 `ets:lookup(enterprise_security_monitor_burst, ...)`
  报 **badarg**——请求进程（cowboy per-request process）在 `ensure_burst_table/0`
  建表后退出，named ETS 随 owner 进程删除。
- 影响：int02_mapping_burst（P10 交付）的计数器在单请求内不可能越过
  默认阈值 50（int02_mapped 每次映射调一次，单请求内重复映射场景几乎不存在）
  → **该告警在生产实际永不触发**。
- 修复：`imboy_sup:init/1`（紧随既有 `elib_tsid:init`）追加 `enterprise_security_monitor:boot_install()`
  （表归属 boot 长命进程）；请求路径 ensure 保留（热升级兜底）。
- 该发现同时使既有 INT-02 监控从「形式存在」变为「实际可用」。

### 3.2 测试证据

```
IMBOYENV=test INTBE02_INTTEST_PG_USER=sandbox INTBE02_INTTEST_PG_PASSWORD=… \
INTBE02_INTTEST_PG_HOST=127.0.0.1 INTBE02_INTTEST_PG_PORT=15432 \
make eunit t=enterprise_directory_provision_param_http_tests
=> All 24 tests passed.   （22 既有 + PARAM-023/024 新增）
```

- 真实 HTTP（HMAC 签名 sys_http）+ 真实 PG（一次性 marker 库，`oa-sandbox-pg18` @15432，PG18）。
- PARAM-023 断言链：threshold env=1 → 单次 link_required 必越限 →
  ① HTTP 结局仍 `link_required`（监控不阻塞业务）② ETS `{alerted,int57,...}` 标记在位
  ③ `enterprise_int57_link_required_total` 与
  `enterprise_alert_int57_link_required_burst_total` 计数增量 ≥1。
- PARAM-024 断言链：双形同号种子 → `mobile_ambiguous` 结局 →
  `enterprise_int57_mobile_ambiguous_total` 增量 ≥1 + ETS 计数在位。
- promtool：`check rules` SUCCESS（67 rules）；`test rules` SUCCESS
  （新组 7 条不触发空断言 + 2 条表达式级触发断言，含 `increase()` 外推值）。

### 3.3 已知边界（如实声明）

- ETS 计数在事务回滚时会留下少量多计（先计数后回滚）——监控方向宁可误报，
  注释已声明；
- 多节点语义见 §2.6；
- 阈值默认 50/5min/(source,org) 为防漏报取向，误报调参（下调阈值观察期、
  上调豁免计划内批量入职）由运维在部署时定；
- `note_alert` 计数器在 `elib_metric` gen_server 未运行的环境中静默跳过
  （try/catch），监控不阻断业务（PARAM-023 在裸 eunit 环境实证该兜底）；
- **爆发表无清扫路径**（独立安全审查 WARN-1，非阻塞）：boot 建表激活长命表后，
  键随时间累积（最坏 ≈3×活跃 (source,org) 对/5min 窗口，现实间歇开通远低于此）；
  建议后续加 Bucket 过期 sweeper（丢弃 `Bucket < current-2` 及对应 alerted 标记）。
  按「不为监控新增基础设施」边界本 RUN 不实现，留属主/运维立项。

### 3.4 独立安全审查结论（2026-12-09）

- 审查对象：提交 `6c51924ba`（监控代码 + P1 修复 + 回归），独立 security-reviewer
  Agent 只读审查，逐项 a-g 全 PASS。
- **Verdict：APPROVE_WITH_NOTES，无新增 P0/P1**。
- 采纳并已修复（跟进提交）：WARN-2——`provision_outcomes/5` 原直用
  `ets:update_counter` 缺 `ensure_burst_table()` 兜底（与 int02 `burst/4` 不一致，
  运行期表被删后 int57 计数将静默停摆）；已补一行兜底并对齐。
- 记录不采纳为本次范围：WARN-1 表清扫（见 §3.3）；测试桶边界重算
  （~0.01% 跨 5 分钟边界的响亮失败 flake，审查判定可接受）。

---

## 4. 遗留与移交

| 项 | 状态 | 归属 |
|---|---|---|
| 部署侧规则实际安装（Prometheus reload / Loki 可选） | NOT_DEPLOYED | 生产部署阶段 |
| `enterprise_int57_probe_threshold` 生产取值 | 默认 50 | 部署时运维定 |
| 全局精确分布式限额（跨节点） | 评估中（不改现状） | 属主/运维 |
| 合同/员工告知条款落地 | 模板见 Runbook §21.2 | 商务/交付 |
| elvis/dialyzer/file-size 门禁复跑 | 提交前在本 RUN worktree 复跑 | 本 RUN |
