# OA Zero-Touch 客户 UAT 测试矩阵（P06）

- RUN：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS` / P06
- 基线：`ebd4b61fb`；后端 `1.0.0-alpha.86`
- 状态口径：
  - **NOT_TESTED**：未在客户 UAT 环境执行（本 RUN 不接真实客户 OA、不发真实短信）；
  - **local: PASS**：本仓真实 HTTP+PG 自动化测试有等价覆盖（仅作研发证据，**不等于客户 UAT 通过**）。
- 所有「数据库验证/审计验证」均为建议查询；客户 UAT 时按实际组织 id/外部 id 替换。

---

## 0. 矩阵总表

| # | 场景 | 前置条件 | 关键步骤 | 预期结果 | 数据库验证 | 审计验证 | 责任方 | 状态 |
|---|---|---|---|---|---|---|---|---|
| 1 | 全新企业首次接入 | staging 部署 1.0.0-alpha.86+320；平台管理员已建系统/key | 建 system → 交 key → OA 首同步 | 系统 active；首同步 200；org 创建 | `enterprise_integration_system` active；`organization` 新行 | `integration_system_created`/`integration_key_issued`/`directory.integration_bootstrapped` | 双方 | NOT_TESTED（local: PASS） |
| 2 | 首次组织自举 | 无 binding、无 source | INT-43 首同步（org+dept+persons） | org `pending_claim`、owner_id NULL；auto binding enabled；source enabled | `organization.owner_claim_status='pending_claim'`；`enterprise_integration_org_binding.enabled=true`；`enterprise_directory_organization_source` 1 行 | `directory.integration_bootstrapped` | IMBoy 验证 / OA 提供数据 | NOT_TESTED（local: PASS） |
| 3 | 部门树同步 | 组织已存在 | INT-43 同步多级部门（parent_external_id） | 部门树正确；重复同步幂等 | `organization_department`/`enterprise_directory_department_source` 行数与层级 | `directory.synced` | 双方 | NOT_TESTED（local: PASS） |
| 4 | 新员工批量同步 | 部门已存在 | INT-43 推 10-100 人（source_version=1） | 人员/成员投影成功；`projection_pending=false` | `enterprise_source_person`、`enterprise_directory_membership_source`、`organization_member` | `directory.synced` | 双方 | NOT_TESTED（local: PASS） |
| 5 | 新员工自动建号 | 人员已同步 | INT-57 提交新员工手机号 | `linked` + `outcome=created`；建 Human 账号；成员 active | `user`（source=directory_provision）、`organization_member`、`enterprise_source_person.user_id` | `directory.persons_provisioned` | 双方 | NOT_TESTED（local: PASS） |
| 6 | OA 普通员工手机号登录 | 员工已建号/关联；短信通道可用 | APP 手机号 → 发码 → 登录 | 登录成功；企业上下文出现；member 角色 | `user.last_login`（如有）、`organization_member` | 登录日志（非企业审计） | 双方（真实短信） | NOT_TESTED |
| 7 | OA 管理员手机号登录 | 管理员 role=admin 已同步 | 同上 | 登录成功；企业内 admin 能力可见 | `organization_member.role='admin'`；`role_grant` active | 登录日志 + 账本 | 双方 | NOT_TESTED |
| 8 | OA admin 权限 | #7 完成 | 管理员访问企业 admin 功能 | 允许；非 admin 拒绝 | `organization_member` 投影 + 账本 | 账本/审计 | 双方 | NOT_TESTED |
| 9 | 已有 IMBoy 账号关联 | 目标手机号已有账号；person 已同步 | INT-57 → `link_required` → 员工短信登录 | 登录后 claim + 投影；状态 consumed | `enterprise_directory_pending_link` consumed；`enterprise_source_person.user_id` | `directory.pending_link_consumed` | 双方 | NOT_TESTED（local: PASS） |
| 10 | 员工短信验证失败 | 员工未登录/验证码错误 | 错误验证码多次 | 登录失败/锁定策略生效；pending 不消费 | `enterprise_directory_pending_link.consumed_at IS NULL` | 登录失败日志；无 consume 审计 | 双方 | NOT_TESTED |
| 11 | 员工重复关联 | 已关联员工再次 INT-57 | 同人同号再次提交（新 key） | A 幂等 `linked`；不建第二账号、不重复 consume | `user` 单行；`pending_link` 不新增 | 审计计数不增（同 key 重放） | 双方 | NOT_TESTED（local: PASS） |
| 12 | 员工手机号变更 | 已绑定账号；OA 有新手机号 | INT-57 提交新手机号 | `mobile_mismatch`；不改绑/不改手机号 | `user.mobile` 不变；`pending_link` 不变 | 审计记录冲突项 | 双方 | NOT_TESTED（local: PASS） |
| 13 | 员工离职 | person 已同步 | INT-43 source_status=removed / membership removed，版本+1 | 成员 removed；grant 撤销；pending 不消费 | `organization_member.status='removed'`；`role_grant.revoked_at` 非空 | `directory.synced`；账本 | 双方 | NOT_TESTED（local: PASS） |
| 14 | 员工恢复 | 员工 removed；同 external id | INT-43 active，版本+1；INT-57 重新开通 | 成员恢复；admin 需 role=admin 重新同步 | `organization_member.status='active'`；账本新 grant | `directory.synced` | 双方 | NOT_TESTED（local: PASS） |
| 15 | 管理员降级 | 管理员由 OA 授予 | INT-43 role=member，版本+1 | admin 撤销；降级 member；多来源则转移 | `role_grant.revoked_at`；`organization_member.role` | `directory.synced`；账本 | 双方 | NOT_TESTED（local: PASS） |
| 16 | 多来源 admin | 同一用户有两个来源 admin | 撤其中一个来源 | 转移到另一来源，仍 admin；账本两条历史 | `role_grant`（1 revoked + 1 active）；`role_source_*` 指向剩余来源 | 账本/审计 | 双方 | NOT_TESTED（local: PASS） |
| 17 | Access Key 过期 | key 设短期/已过期 | 用过期 key 调 INT-45 | 401 fail-closed；不影响已登录用户 | `enterprise_integration_access_key.expires_at` | 无业务审计（认证失败） | 双方 | NOT_TESTED |
| 18 | Binding revoke | binding confirmed | ADM revoke | 该来源 grant 撤销；后续调用 403/404 | `binding.revoked_at` 非空；`role_grant.revoked_at` | `integration_binding_revoked` | IMBoy | NOT_TESTED（local: PASS） |
| 19 | Integration System disabled | 系统 active | ADM status=disabled | 所有绑定组织 grant 撤销；调用失败 | `system.status='disabled'`；`role_grant.revoked_at` | `integration_system_status_changed` | IMBoy | NOT_TESTED（local: PASS） |
| 20 | Owner 认领 | org pending_claim | ADM owner-claims/claim（指定 claimant） | Owner 行建立；owner_id 设置；OA 不能自动认领 | `organization.owner_id`；`organization_member.role='owner'` | `organization_owner_claimed` | IMBoy | NOT_TESTED（local: PASS） |
| 21 | 幂等重试 | 已发 INT-57/43 | 同 key 同 body 重放；同 key 异 body | replay 字节一致 + 头；异 body 409 | `enterprise_internal_idempotency` 1 行；无重复 user/审计 | 审计不重复 | 双方 | NOT_TESTED（local: PASS） |
| 22 | 批量部分人员校验失败 | 批次含非法手机号/未同步 person | INT-57 混合批次 | 逐人结局（invalid/not_synced/conflict）；合法人正常；整批提交 | 合法人建立；非法人不建 | `directory.persons_provisioned` 计数 | 双方 | NOT_TESTED（local: PASS） |
| 23 | 批量数据库异常 | 注入 DB 错误（测试环境） | INT-57 触发异常 | 整批 500 + 全回滚零残留；原 key 重试全量重执行 | 无部分写入；idempotency 可重试 | 无完成审计 | IMBoy | NOT_TESTED（local: PASS） |
| 24 | 组织停用 | 组织 active | 停用组织（业务/ADM 流程） | 访问门 fail-closed；登录后企业上下文不可用；角色保留（临时停用语义） | `organization.status`；grant 保留 | 组织状态审计（按现有实现） | 双方 | NOT_TESTED |

---

## 1. 关键用例细化（供 UAT 执行）

### #9 已有账号关联（C 态）

1. 前置：目标手机号在 IMBoy 已有 Human 账号；OA person 已 INT-43 同步（active）。
2. OA 调 INT-57（该 person + 目标手机号）→ 期望 200，item `status=link_required`。
3. DB：`enterprise_directory_pending_link` 1 行 active（`consumed_at NULL`）；`enterprise_source_person.user_id IS NULL`。
4. 员工用该手机号完成一次短信验证码登录（真实短信需授权）。
5. DB：pending 行 `consume_status='consumed'`；`enterprise_source_person.user_id` 已填；`organization_member` 投影 active。
6. 审计：`directory.pending_link_consumed` 1 条；同 key 重放不重复。

### #10 短信验证失败

- 错误验证码/锁定不应消费 pending 行；`consumed_at` 仍 NULL；无 `pending_link_consumed` 审计。
- 登录失败计数/锁定按现有 Limiter 语义；不能用失败登录推进关联。

### #12 手机号变更

- 已绑定账号提交不同手机号 → `conflict/mobile_mismatch`；`user.mobile` 不变；不新建 pending。
- 正确流程：员工在 APP 内完成 Human 手机号变更（验证新号），OA 后续只更新其外部记录；不由 OA 直接改绑。

### #13/#14 离职与复职

- 离职：`membership.status=removed` + 版本+1 → 成员 removed、grant 撤销；pending 不消费。
- 复职：同 external id active + 版本+1 → 成员恢复；若需 admin，OA 必须重新发 `role=admin`（版本+1），不会因恢复自动重授。

### #16 多来源 admin

- 账本应保留两条历史：到期/撤销来源 `revoked_at` 非空，另一来源 active；`organization_member.role_source_*` 指向剩余来源。
- 全撤后降级 member/NULL；Owner 行不变。

### #20 Owner 认领

- OA 同步只写 `owner_claim_status=pending_claim`，不写 `owner_id`/`confirmed_owner_user_id`。
- 认领走 ADM `owner-claims/claim`；认领后 Owner 行受 DB 触发器保护，OA 撤权/降级均 noop。

### #23 批量数据库异常

- 测试环境注入：约束冲突/触发器拒绝/审计写失败。
- 期望：整批 500，零残留；原 key 重试重新全量执行（不 replay 半成品）。
- 对应本地 `enterprise_oa_provision_idempotency_pg_tests` 的审计拒绝/DB 错误用例。

---

## 2. 本地等价证据映射（不是客户 UAT）

| 用例 | 本地套件 | 结果 |
|---|---|---|
| #1/#2/#4/#5/#9/#11/#13/#15/#16/#18/#19/#20/#21/#22/#23 | `enterprise_oa_zero_touch_e2e_http_tests`（16 步） | 7/7 PASS |
| #5/#10/#12/#22 | `enterprise_directory_provision_param_http_tests`（22） | PASS |
| #21/#23 | `enterprise_oa_provision_idempotency_pg_tests`（5） | PASS |
| #8/#15/#16/#20 | `enterprise_oa_role_source_pg_tests`（10） | PASS |
| #18/#19 | `enterprise_integration_binding_http_pg_tests`（6） | PASS |
| #6/#7 登录链 | `passport_handler_tests`（10）+ E2E 真实 HTTP 登录 | PASS |
| #3 | `enterprise_directory_sync_param_http_tests`（15） | PASS |
| #17 | 绑定/访问门测试 + 代码审计 | 部分覆盖（过期 key 负例） |

---

## 3. 执行与判定

- 执行环境：客户 UAT 专用 staging；合成数据优先；真实数据需授权/脱敏。
- 每项记录：时间、版本、组织 id、external id、请求 id、结果、证据截图/SQL。
- PASS 判定：预期结果 + DB 验证 + 审计验证三者一致；仅接口 200 不算 PASS。
- 失败处理：记录 FAIL + 复现步骤 + 日志；P0/P1 必须修复后重跑；不允许用「本地已通过」替代。
- 签署：双方技术负责人 + 安全负责人；附本矩阵勾选表。

> 当前全部 24 项均为 **NOT_TESTED（客户 UAT）**；本地自动化通过仅证明研发交付，不构成客户验收。

---

## 4. Final-Closeout 状态校准（2026-12-09）

- 状态五态对齐：**IMBoy 已验证** = 本表「local: PASS」；**OA 待确认** =
  `GUANGZHOU_OA_UAT_CHECKLIST.md` §2（OA-01..27）；**双方联调待验证** =
  该清单 JT-01..18；**真实数据待验证** = 该清单 §4 RD-01..08 + 本表真实短信腿；
  **已通过客户 UAT** = 目前为零（不存在任何客户执行证据，禁止提前标记）。
- 本地证据更新（Final-Closeout RUN）：
  - `enterprise_directory_provision_param_http_tests` 22 → **24**（追加
    PARAM-023 link_required 探测爆发监控、PARAM-024 mobile_ambiguous 计数，
    真实 HTTP+PG，All 24 tests passed）；
  - 用例 #9 关联链增量观察点：登录响应 `enterprise_notices`（P10 additive 字段，
    E2E 套件已覆盖通知投递 7/7）；APP 登录后弹窗真机未验证（UAT 时补验）；
  - 24 项矩阵本体不变，无新增/删减项。
