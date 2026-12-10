# OA 管理员授权过期与撤权策略（P02）

- RUN：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS` / P02
- 基线：`ebd4b61fb`
- 范围：只分析与方案；**不修改生产权限行为**，不新增迁移，不实现 worker。
- 相关冻结决策：D-05（角色来源与撤权）、D-17（pending-link 消费）。本文件不重开这些决策，只补齐「授权过期」这一未覆盖分支。

---

## 0. 结论摘要

1. 当前实现把 8 类状态**部分**区分开了：Access Key 过期、Binding 过期、System disabled/archived、Binding disable/revoke、人员离职、OA 降级、本地治理撤权、Owner 保护均有独立代码路径；但 **Organization Binding / Directory Source 的 `authorization_expires_at` 到期只阻断新操作，不撤销已授予的 admin grant**。
2. 因此当前生产语义 = **方案 A**（过期即拒绝新目录操作，已授 admin 保留）。
3. 安全上存在**权限残留**：OA 授权到期后，员工仍是 IMBoy admin，直到有人显式 disable/revoke binding 或本地治理撤权。FINAL_REPORT §8 已记录此残余。
4. **推荐方案 B**：到期后**幂等重算撤权**（定时扫描 + 懒触发兜底），但**不是**简单 `UPDATE ... revoked_at=now()` 的批量 SQL；必须复用 `organization_member_role_repo:revoke_source_tx/5`，保留多来源转移、local 归属与 Owner 隔离。
5. 方案 B 需要属主确认后才实施；本轮只交付设计。

---

## 1. 八类状态与现行行为（代码实证）

| # | 状态 | 判定位置 | 是否阻断新目录操作 | 是否撤销已授 admin | 备注 |
|---|---|---|---|---|---|
| 1 | Access Key 过期 | `enterprise_internal_access_repo` 的 `c.expires_at IS NULL OR c.expires_at>clock_timestamp()`（`?APP_ORGANIZATION_SQL` L9-10 / `?INTEGRATION_SYSTEM_ORGANIZATION_SQL` L22）；App 凭据另见 `enterprise_directory_source_repo:lock_source_tx/2` L55 | **是** | 否（本来就不该撤角色） | 只影响凭证可用性；角色是另一维度 |
| 2 | **Organization Binding 授权过期** | 同一 `?INTEGRATION_SYSTEM_ORGANIZATION_SQL` L20：`b.authorization_expires_at IS NULL OR > now()` | **是**（ibs_ 全部目录操作 fail-closed） | **否（当前缺口）** | `authorize_tx → enterprise_internal_access_repo:organization_tx/2` |
| 3 | Integration System disabled | `enterprise_integration_admin_logic:set_system_status/…` L182-200 | 是 | **是** | `revoke_source_roles_if_inactive` 遍历绑定组织，`revoke_source_tx(..., system_disabled)` |
| 4 | Integration System archived | 同上 | 是 | **是** | 同 `system_disabled` 分支 |
| 5 | Binding disabled | `enterprise_integration_binding_logic:maybe_revoke_source_roles/5` L247-254 | 是 | **是** | 动作 `enable=false` → `revoke_source_tx(..., binding_disabled)` |
| 6 | Binding revoked | 同上（`revoke` 分支） | 是 | **是** | 动作 `revoke` → `binding_revoked` |
| 7 | Directory Source 过期/停用（`enterprise_directory_organization_source`） | App 域 SQL L10-12；pending-link `live_for_person_tx`（`enterprise_directory_pending_link_repo` L138-139） | App 域：**是**；ibs_ 新操作由 #2 的 binding 过期决定；pending-link 消费：**是** | **否（当前缺口）** | 该表是 binding 的投影（`sync_binding_projection_tx`），但过期不触发撤权 |
| 8 | 人员离职 | `enterprise_directory_source_repo:project_member_tx/8 → apply_source_role/6`（L583-604） | — | **是**（该来源 grant） | `role=member`/`status=removed` → `revoke_tx` |
| 9 | OA 管理员被降级 | 同上（来源 role 回落 `member`） | — | **是**（该来源 grant） | `revoke_tx` → 多来源转移/降级 |
| 10 | 本地治理撤销 admin | `organization_member_role_repo:demote`/本地入口写 `role_source_kind='local'`；`promote` 仅允许 NULL/来源形 | — | 本地决定优先，OA 不再复活 | D-05 防复活不变量 |
| 11 | Owner | `demote_or_transfer` 对 `role='owner'` 返回 noop；DB 触发器禁止移除/降级主 Owner | — | **完全隔离** | 任何来源均不可触碰 Owner |

**结论**：#2 与 #7 是同一缺口的两个投影：**到期只做 fail-closed 鉴权，不做授权回收**。

---

## 2. 关键代码路径（缺口细节）

1. 设置过期时间：`enterprise_integration_binding_logic:apply_change(expires, …)` → `?REPO:set_expires_tx/…`，**不调用** `maybe_revoke_source_roles`（`maybe_revoke_source_roles` 只匹配 `revoke` / `enable=false`）。
2. 鉴权：`enterprise_directory_source_repo:authorize_tx/2` → `enterprise_internal_access_repo:organization_tx/2`；过期后返回 `{error, organization_boundary_violation}`（fail-closed），但不会写 grant。
3. 角色投影：`organization_member_role_grant` 只由 INT-43 `role=admin` / `revoke` 驱动；没有「时间」维度。
4. pending-link：`live_for_person_tx` 已检查 `os.enabled` 与 `os.authorization_expires_at`，过期后不再消费；但已有 admin 仍保留。
5. System disabled/archived 与 Binding disable/revoke 已有撤权实现（D-05），说明「状态结束 → 撤权」在架构上已被接受；过期只是尚未接入同一语义。

---

## 3. 方案 A / 方案 B 对比

### 方案 A：过期只禁止新操作，不自动撤销已授 admin（现状）

| 维度 | 评价 |
|---|---|
| 安全原则 | 弱：授权到期后仍保留 admin（最小权限不满足）；离职/合同结束场景可能长期残留 |
| 客户预期 | 取决于合同。若客户把 `authorization_expires_at` 理解为「OA 授权有效期」，则 A 违背预期 |
| 可运维性 | 最好：无定时任务、无批量事务、无时钟/恢复复杂度；延期后权限立即连续 |
| 故障恢复 | 简单：无新增失败面 |
| 权限残留风险 | **高**：必须依赖人工 disable/revoke 或本地治理兜底；审计上会出现「授权已过期但 admin 仍活跃」 |
| 适用 | 仅当合同/客户明确接受「过期只停新操作」，且有定期人工复核 SOP |

### 方案 B：过期自动撤销该来源授予的 admin

| 维度 | 评价 |
|---|---|
| 安全原则 | 强：与 disable/revoke/system-disabled 对齐，满足最小权限 |
| 客户预期 | 符合「授权到期 = 权限结束」的直觉；与 #3-#6 的行为一致 |
| 可运维性 | 中：需要调度/幂等/审计/告警；但不需要新表（grant 已有 `revoked_at/reason`） |
| 故障恢复 | 中：撤权失败不影响鉴权（过期已 fail-closed），下轮重试；不得在鉴权路径内写库 |
| 权限残留风险 | 低（最终一致，取决于扫描周期）；可通过缩短周期/懒触发兜底 |
| 适用 | 推荐用于正式投产（GA） |

### 推荐

**B（定时幂等重算 + 懒触发兜底）**，理由：
- 与既有 D-05「来源结束 → 撤本源 grant」语义一致；
- 不新增 schema，复用已验证的 `revoke_source_tx/5`（多来源转移、local 保护、Owner 豁免都在该函数内）；
- 失败面与鉴权解耦：过期鉴权已 fail-closed，撤权只是收敛，不阻塞任何请求。

**明确不采用**「简单定时 `UPDATE organization_member_role_grant SET revoked_at=now()`」：
- 会绕过 `revoke_source_tx` 的逐成员转移/降级逻辑，导致多来源 admin 被误降级；
- 会漏掉 `organization_member.role` 投影收敛（有效角色仍 admin）；
- 不会写审计，也无法保证 local/Owner 不被触碰。

---

## 4. 方案 B 最小实施设计（本轮不实现）

### 4.1 触发

1. **定时扫描（主）**：ecron 每 1-5 分钟；单实例 advisory lock（`pg_try_advisory_lock`）防并发。
2. **懒触发（兜底，可选）**：`authorize_tx` 返回过期错误时，异步投递一次「该 binding 过期收敛」任务；只投递、不写库，避免鉴权路径变重。
3. **不使用**「到期事件调度」：进程重启/时钟漂移/延期操作会丢事件；DB 扫描天然可重放。

### 4.2 扫描查询（候选）

```sql
SELECT b.system_id, b.organization_id
  FROM enterprise_integration_org_binding b
 WHERE b.revoked_at IS NULL
   AND b.enabled
   AND b.authorization_expires_at IS NOT NULL
   AND b.authorization_expires_at <= clock_timestamp()
   AND EXISTS (
       SELECT 1 FROM organization_member_role_grant g
        WHERE g.organization_id = b.organization_id
          AND g.source_kind = 'integration_system'
          AND g.source_id = b.system_id
          AND g.revoked_at IS NULL
   );
```

- 只扫「仍有活跃 grant」的绑定，避免每轮重复处理已收敛行。
- 用 DB 时钟 `clock_timestamp()`，不用应用时钟。

### 4.3 单绑定收敛事务

```text
BEGIN
  -- 重新校验（可能在扫描与执行之间被延期/撤销）
  SELECT ... FROM enterprise_integration_org_binding
   WHERE system_id=$1 AND organization_id=$2
     AND revoked_at IS NULL AND enabled
     AND authorization_expires_at <= clock_timestamp()
   FOR UPDATE;
  -- 若不再过期/已撤销：直接提交 no-op
  organization_member_role_repo:revoke_source_tx(
      Conn, OrgId, <<"integration_system">>, SystemId, <<"authorization_expired">>);
  -- 审计 directory.authorization_expired_revoked（含撤销/转移/降级计数）
COMMIT
```

- **必须**复用 `revoke_source_tx/5`：
  - 逐成员 `demote_or_transfer`：多来源按 `(granted_at, source_kind, source_id)` 转移到最早的活跃 grant；
  - 无剩余 grant → `member/NULL`；
  - `local` 归属与 Owner 行不动；
  - 批量撤销 + `rederive`。
- 一个组织一个事务；大组织可再按 `user_id` 分片（每片独立事务、整体最终一致），避免超长事务。

### 4.4 幂等与恢复

- 幂等：`revoke_source_tx` 对已撤销 grant 返回 `{ok,0}`/noop；重跑安全。
- 失败：单绑定失败只记录告警并继续其他绑定；下轮重试。
- 延期竞态：执行前 `FOR UPDATE` 重校验；若已被延期，no-op。
- 权限恢复：过期后**不自动重新授予**；延期后需 OA 下一次 INT-43 `role=admin` 同步重新 upsert grant（`granted_at` 新值）并 promote。文档必须写明「延期 ≠ 立即恢复 admin」。
- 审计：每次实际收敛写 `enterprise_audit_event`（resource_type=`enterprise_integration_org_binding`，action=`directory.authorization_expired_revoked`，detail 计数）；dry-run 只记录候选数。

### 4.5 性能与隔离

| 关注点 | 设计 |
|---|---|
| 大组织 | 每组织一事务；必要时按 user_id 分片；避免一次锁全表 |
| 多来源 | 依赖 `revoke_source_tx` 的转移顺序，不自行实现 |
| local 角色 | `demote_or_transfer` 仅在归属匹配本源时动作；local 行 noop |
| Owner | `role='owner'` noop；DB 触发器双重保护 |
| 与 OA 同步并发 | 每 binding 取 advisory lock（或以 binding 行 `FOR UPDATE` 串行）；同步侧 grant/revoke 与该行锁互斥 |
| 观测 | 每轮输出：候选绑定数、收敛组织数、撤销 grant 数、转移/降级数、失败数；失败告警 |

### 4.6 测试计划（实施时）

1. 到期 → worker → 该来源 grant 撤销、有效角色降级/转移；审计一条。
2. 双来源 admin：撤销到期来源 → 转移到另一来源，仍 admin。
3. 到期 + local 归属：local 行不动。
4. 到期 + Owner：owner 行不动。
5. 延期竞态：扫描后、执行前延期 → no-op。
6. 重跑幂等：第二轮 0 收敛。
7. 延期后 OA 同步：重新授予并 promote。
8. 大组织分片：计数正确、无长事务超时。
9. worker 崩溃/DB 错误：鉴权不受影响、下轮重试、告警。

---

## 5. 方案 A 的适用条件（若属主选择 A）

必须同时满足：
1. 合同/客户明确约定「`authorization_expires_at` 只停止新操作，不回收既有角色」；
2. 有周期性人工复核 SOP（例如每月导出「授权已过期但仍有活跃 grant」清单）；
3. Binding disable/revoke 作为紧急撤权手段已演练；
4. FINAL_REPORT §8 的残余风险由属主书面接受。

---

## 6. 需属主决策

| ID | 决策 | 选项 | 建议 |
|---|---|---|---|
| P02-D1 | 到期是否自动撤权 | A（现状）/ B（定时+懒触发） | **B** |
| P02-D2 | 若选 B：扫描周期 | 1 / 5 / 15 分钟 | 5 分钟（兼顾时效与负载） |
| P02-D3 | 若选 B：延期后是否自动重授 | 否（等 OA 下次同步）/ 是（worker 重放） | **否**（保持单一授权真源=OA 同步） |
| P02-D4 | 若选 A：人工复核周期与责任人 | 待定 | 需书面 SOP |

> 本 RUN 不实施 B；P08 将把该决策列为「投产前需属主拍板」项。若选 B，实施需另立任务卡（含迁移无关的 worker + 测试），不在本轮文档任务内展开。

**属主决策（2026-12-09）：P02-D1 选 A（保持现状）。**
- 后果：`authorization_expires_at` 到期后只拒绝新目录操作，已授 admin 保留到显式 disable/revoke 或本地撤权。
- 必须配套 SOP：定期（建议每月）导出「绑定/来源已过期但仍有活跃 grant」清单，由运营/安全复核并处置；绑定 disable/revoke 作为紧急撤权手段需演练。
- 若后续客户要求“到期即撤权”，再按 §4 方案 B 另立任务卡实施。

---

## 附录 A · 代码位置索引

- 鉴权 SQL：`src/repo/enterprise_internal_access_repo.erl` L5-24
- 鉴权入口：`src/repo/enterprise_directory_source_repo.erl:authorize_tx/2`（L165-176）
- Binding 动作/撤权：`src/logic/enterprise_integration_binding_logic.erl` L231-254
- System 状态撤权：`src/logic/enterprise_integration_admin_logic.erl` L182-200
- 角色账本/转移：`src/repo/organization_member_role_repo.erl` L200-290
- 投影撤权：`src/repo/enterprise_directory_source_repo.erl` L583-604
- pending-link 存活检查：`src/repo/enterprise_directory_pending_link_repo.erl` L120-145
- 本地防复活：`src/lib/organization/infrastructure/organization_owner_store.erl`、`organization_member_role_repo:promote/5`
