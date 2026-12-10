# 安全残余风险专项审计（P03）

- RUN：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS` / P03
- 基线：`ebd4b61fb`（含 P00 本地修复树 `cba129057` 的等价验证）
- 方法：只读代码审计 + 既有真实 HTTP/PG 测试证据；**未做生产渗透、未接触真实客户数据**。
- 结论口径：每项给出「严重程度 / 是否影响投产 / 推荐处理 / 是否需属主决策」；未验证项明确标注。

---

## 0. 总览

| ID | 风险 | 严重度 | 影响投产 | 需属主决策 |
|---|---|---|---|---|
| SEC-10 | `link_required` 返回 `user_id` + 全局手机号存在性探测 | **Medium-High** | 是（可接受但需书面口径） | **是** |
| SEC-10b | C 态配对“登录即静默关联/入企”语义 | **Medium-High** | 是（产品语义） | **是** |
| SEC-11 | 00000320 迁移短时 ACCESS EXCLUSIVE 锁表窗口 | Medium | 是（维护窗口/改写二选一） | **是**（见 P01 §10） |
| SEC-12 | 同一 Integration System 多组织投影/寻址 | Low（按架构接受） | 否 | 否 |
| SEC-13 | 既有 INT-02 活跃成员跨来源 claim 例外 | Medium（既有行为） | 是（需监控/书面接受） | **是** |
| SEC-R1 | 授权过期不主动撤权（与 P02 同源） | Medium | 是 | **是** |
| SEC-R2 | disable 后同版本 replay 不自动恢复 grant | Low | 否（fail-safe） | 否 |
| SEC-R3 | 系统停用 vs pending-link 消费的窄竞态 | Low-Medium | 否（建议后续加固） | 否 |
| SEC-R4 | pending-link 已消费行无清理/保留策略 | Low | 否（运营项） | 否 |
| SEC-R5 | 手机号变更/复用与 C 态配对 | Medium | 是（UAT 必测） | 否（流程约束） |
| SEC-R6 | INT-43 NUL external id 与 INT-57 400 语义不一致 | Low | 否 | 否 |
| SEC-R7 | 角色变更审计粒度（账本 vs 事件） | Low | 否 | 否 |
| SEC-R8 | Owner pending_claim 边界 | Low（已验证隔离） | 否 | 否 |

---

## 1. SEC-10 · `link_required` 返回 `user_id` 与全局手机号探测

### 风险描述

INT-57 C 态（已有 IMBoy 账号、但 OA 尚未绑定）返回：

```json
{"external_user_id":"...","status":"link_required","user_id":12345}
```

（`src/logic/enterprise_directory_provision_logic.erl:item_link_required/2` L499-504）

同时，C 态判定调用 `distinct_users_by_mobile/4` 在**全局 `user` 表**按手机号查找（不限于本组织），命中唯一账号即写 pending-link 并返回其 `user_id`（`distinct_users_by_mobile` L231-261，`user_repo:lookup_tx(mobile, …)`）。

### 调用面（只读核验）

- 路由：`INT-57` 仅 `domain => integration_system`、`org_policy => binding`、`rate_bucket => internal_write`、`idempotency => required`（`src/api/enterprise_internal_routes.erl` L622-634）。
- 鉴权：`authorize_tx → enterprise_internal_access_repo:organization_tx/2`，要求 system active、key active、binding enabled/未过期、org active（`?INTEGRATION_SYSTEM_ORGANIZATION_SQL` L14-23）。
- 结论：**只有持有 `ibs_` Access Key + HMAC Secret、且被该组织 Owner 确认绑定**的集成系统可以调用；App（`ib_int_`）域不可达。

### 残余风险

1. **跨企业存在性探测（核心）**：一个合法的 `ibs_` 系统，只要先为自己同步一条 active person（external_user_id 任意），就可以用任意手机号调用 INT-57：
   - 命中 0 → `linked`/建号路径；
   - 命中 1 → `link_required` + `user_id`；
   - 命中多 → `mobile_ambiguous`。
   这构成「手机号 → 是否 IMBoy 用户 + 账号 id」的探测 oracle，**不限于本组织/本企业**。速率限制（internal_write）只能降低枚举速度，不能消除。
2. **`user_id` 非业务必需**：OA 侧真正需要的是 `external_user_id` 与「待本人验证」状态；`user_id` 是内部主键，返回它扩大了信息面。
3. **不透明凭证替代**：可返回 `link_ticket`（随机不可枚举，服务端与 pending_link 行绑定）或直接不返回 id；OA 无需知道数字 id。
4. **兼容性**：INT-57 是 V2.1 新增合同；若尚未有客户接入，现在收紧成本最低；若已有接入，删除字段属破坏性变更，应走版本化/兼容期。

### 复现证据（只读/测试）

- `test/api/enterprise_directory_provision_param_http_tests.erl` PARAM-016/017 覆盖同号多账号/账号不可用等分支；测试构造的用户不限于单一组织，证明查找是全局的。
- 代码级：`distinct_users_by_mobile` 无 `organization_id` 过滤；`item_link_required` 直接回填 `user_id`。
- 本 RUN **未**对生产做探测；上述为代码与测试证据，不涉及真实手机号。

### 推荐处理

| 选项 | 说明 | 兼容性 |
|---|---|---|
| A（推荐） | 返回 `link_required` 但不返回 `user_id`；OA 用 `external_user_id` 关联 | 新合同，成本低 |
| B | 返回不透明 `link_ticket`（随机/签名），服务端可换 pending_link | 需新增列/签名逻辑 |
| C | 保留现状 + 对 INT-57 增加**每来源/每时间窗**的严格配额与异常告警，并在合同/隐私政策中披露 | 不改代码，但风险仍在 |

**是否影响投产**：是。建议在 GA 前由属主选择 A/B；若选 C，需书面接受并配置更严配额。

**属主决策（2026-12-09）：保留返回 `user_id`（C 方向）。** 需配套每来源配额/异常告警（大量 `link_required`/`mobile_ambiguous`），并把该信息面写入客户合同/隐私告知。

---

## 2. SEC-10b · C 态“登录即静默关联/入企”语义

### 风险描述

C 态配对（D-17）在员工**本人短信验证码登录成功后**被静默消费：claim external identity → 投影该来源的全部 pending 成员关系（含 role）→ 用户成为该 OA 组织成员（若来源 role=admin，则成为 admin）。用户登录时**不会看到**「是否加入某企业/绑定某 OA 身份」的确认。

（`passport_logic:do_code_login_lookup` → `enterprise_directory_pending_link_logic:consume_on_login/3`；`consume_for_user/1`；投影走 `project_pending/4`。）

### 风险

- 一个合法但**恶意/被攻陷**的 `ibs_` 系统可以：为自己同步任意 external_user_id → 用目标手机号 INT-57 → 写 pending-link → 等目标用户下次登录 → 目标用户被静默纳入该系统绑定的组织（甚至 admin）。
- 组织 Owner 已确认 binding（组织侧同意 OA 管理成员），但**被关联的个人**没有明确同意；「登录」只证明手机号占有，不等于同意加入某企业。
- 影响面：企业成员关系/企业频道权限；个人 C2C 消息不受直接影响。

### 现有控制

- 只有 owner 确认的 binding + 有效 `ibs_` 密钥可写 pending-link；
- 消费只发生在**本人** mobile 验证码登录成功之后（`consume_on_login` 仅 `<<"mobile">>` + 非 web + `{ok,_}`）；
- 消费失败不阻塞登录；有 `directory.pending_link_consumed` 审计；
- 来源停用/绑定撤销后不再消费（`live_for_person_tx`）。

### 推荐处理

- 产品口径决策：是否需要在登录后展示「你已被 X 企业关联」通知/确认；或限制 C 态只允许 `member` 角色、admin 需本地确认；
- 至少：在 APP 登录后增加一次性通知（非阻塞）与「退出企业」入口；
- 监控：对同一 `ibs_` 系统短时间大量 `link_required`/消费告警。

**属主决策（2026-12-09）：保持现状（静默消费）+ 登录后通知。**
- 已实现（P10）：迁移 321 `enterprise_user_notice`；pending-link 消费写 `enterprise_linked`；登录成功投递 `enterprise_notices`；APP 登录后弹窗（`imboyapp` 分支 `feat/oa-enterprise-notice-20261209`，`e0b8ad0bc`）。
- 后端映射/消费语义不变；Flutter 运行时未真机验证。

---

## 3. SEC-11 · 迁移锁表窗口

- 详见 `MIGRATION_000320_DEPLOYMENT_PLAN.md`：`organization_member` 与 `enterprise_directory_membership_source` 在单文件事务内被 ACCESS EXCLUSIVE 锁定至 COMMIT；空表 43ms、合成 1M 行 ~0.65s 持锁代理；生产规模未验证。
- 影响投产：是；处置选项 A（维护窗口直接跑）/ B（首次生产前改写为 NOT VALID + 分批回填 + VALIDATE）需属主拍板。
- 复现：P01 §4（55P03、dirty、force 恢复、合成计时）。

---

## 4. SEC-12 · 同一 Integration System 的多组织投影

### 审计结论

- `X-Imboy-Organization` 是**业务寻址**，不是租户边界；真正的隔离靠 `source_id` 维度：
  - 所有目录仓储查询以 `(source_kind, source_id)` 为作用域（`enterprise_source_scope:parts/1`）；
  - 角色账本按 `(organization_id, user_id, source_kind, source_id)` 唯一；
  - `revoke_source_tx` 只撤本来源，不触碰其他来源；
  - 访问门要求 `(system_id, organization_id)` 绑定存在且 enabled/未过期（`?INTEGRATION_SYSTEM_ORGANIZATION_SQL`）。
- **未发现**跨系统读取/写入路径：A 系统不能用 B 的 source_id（Ctx 由认证链产生，请求不可指定）；A 的 grant 不会被 B 的 revoke 命中。
- 同一系统跨组织复用 `external_user_id` 是允许的：person 按 source 全局，membership 按 org 投影；同一人跨组织是业务预期。若 OA 把同一 external id 用于两个**不同人**，会出现 `identity_conflict`/`mobile_mismatch`，属 OA 数据质量问题（P05 联调项）。

### 残余

- `pending_link` 的唯一键是 `(source, external_user_id)` 与 `(source, user_id)`，**不含 org**：同一人在同系统多组织只会有一条配对，消费后投影全部 pending 组织。符合 D-17「同一人」语义，但要求 OA 保证 external id 在系统内唯一。
- 严重度：Low；按架构接受；无需属主决策。

---

## 5. SEC-13 · 既有 INT-02 跨来源 claim 例外

### 现状

INT-02（`enterprise_identity_logic:bind_mapping_tx/4`）允许 `ibs_` 把 `external_user_id` 绑定到**已是本组织 active Human 成员**的账号：

- `classify_target/3` 要求 `member_status='active'`、`account_type=0`、`user_status=1`；非本组织成员 → `organization_boundary_violation`（L243-260）。
- 该行为**先于本 RUN**，属于既有 INT-02 面；不涉及非成员接管。
- 绑定本身不改变登录凭据/手机号；但结合 INT-43 `role=admin` 可把该成员提升为 admin（组织侧已授权 OA）。

### 残余风险

- 集成系统可在**未取得成员本人确认**的情况下建立外部身份映射；若系统恶意/被攻陷，可把现有成员纳入其身份体系并授予 admin。
- 控制：绑定需组织 Owner 确认、系统 active、key active、org active；写路径有审计（identity mapping 事件）；映射不提供登录能力。
- 结论：**既有例外，按合同/架构接受**；需在客户 UAT 中验证「非成员不可绑定」与审计可见。
- **属主决策（2026-12-09）：A + 通知 + 特权补偿。** 映射保持自动（不做逐人确认）；对“存量账号被 OA 授予 admin”增加本人/Owner 通知、审计与监控；可选策略 C（存量账号 admin 需本地确认）默认关闭，高安全客户按配置开启。
- 已实现（P10，`5af9f0768`）：存量账号判定 `user.source != 'directory_provision'`；admin 提权写本人/Owner 通知 + `directory.existing_account_admin_granted` 审计 + `enterprise_security_alert`；可选 C 由 `enterprise_existing_account_admin_requires_approval` 控制（默认 false）；INT-02 映射爆发/映射后提权监控日志。详见 `DECISIONS.md` RR-D08/RR-D10。

### 复现证据

- 代码：`src/logic/enterprise_identity_logic.erl` L41-60、L243-260。
- 测试：`enterprise_identity_bind_param_http_tests` / `enterprise_identity_revoke_directory_param_http_tests`（既有套件；本 RUN 未新增）。

---

## 6. 其他残余风险

### SEC-R1 · 授权过期不主动撤权

- 与 P02 同源；当前 = 方案 A；推荐 B。详见 `ADMIN_GRANT_EXPIRY_POLICY.md`。
- 严重度 Medium；影响投产：是（需属主选择）。

### SEC-R2 · disable 后同版本 replay 不自动恢复 grant

- Binding disable/revoke、system disable 会撤 grant；之后仅把 `enabled=true` 或同版本 replay **不会**自动重授；需 OA 推进 `source_version` 或本地改角色。
- fail-safe 设计，符合 D-05；运营文档需写明「恢复 = 下一次有效同步，不是开关回拨」。
- 严重度 Low；无需属主决策。

### SEC-R3 · 系统停用 vs pending-link 消费的窄竞态

- `consume_tx` 先做 `live_for_person_tx`（检查 system active、org source enabled/未过期），再 claim/投影；两步之间系统可能被停用并提交。
- 若发生：消费可能基于旧快照完成 claim/投影，甚至重新 grant；disable 的撤权与该消费的 grant 存在竞态。
- 窗口毫秒级；需要并发时序才能触发。建议后续在 `live_for_person_tx` 对 system 行取 `FOR SHARE`，或 claim 后复查来源存活并回滚；统一 grant/member 锁序。
- 严重度 Low-Medium；本 RUN 不改代码（避免在文档任务中扩大变更）；建议后续任务卡。

### SEC-R4 · pending-link 保留/清理

- 已消费行（`consumed_at` 非空）永久保留；无清理 worker；活跃过期行会被同键 refresh 复用，不会按人累积；但已消费行会随「关联次数」增长。
- 表含 `mobile_canonical`（PII）；需保留策略与访问控制。
- 建议：按 `consumed_at < now()-interval '180 days'` 归档/删除（需新索引与任务卡）；当前不影响投产。
- 严重度 Low。

### SEC-R5 · 手机号变更/复用与 C 态

- 已绑定账号提交不同 mobile → `mobile_mismatch`（不换绑、不改手机号），需本人走 Human 手机号变更流程（PARAM 用例覆盖）。
- 手机号被运营商回收后分配给新员工：新员工的 external id 会匹配到旧账号 → `mobile_mismatch`/`link_required` 指向旧人；OA 必须提供稳定 external id + 离职事件 + 手机号变更事件，IMBoy 不以手机号作为主键。
- 严重度 Medium；影响投产：是（UAT 必测，见 P06 #12）。

### SEC-R6 · INT-43 NUL external id 语义

- INT-57 对 NUL/非法 UTF-8 的 `external_user_id` 返回 400（`valid_external_id/1`）；INT-43 sync 以干净失败处理（不崩溃）但非统一 400。
- 建议后续统一信封语义；当前不影响安全。
- 严重度 Low。

### SEC-R7 · 角色变更审计粒度

- `organization_member_role_grant` 本身是 append-only 事实账本（granted_at/revoked_at/granted_by/reason），可追溯；
- 但目录驱动的 grant/revoke **没有逐条 `enterprise_audit_event`**（只有 INT-43/INT-57 批次审计与账本行）；`granted_by` 对目录来源为 null。
- 需要时可按账本重建；建议后续在 sync 审计 detail 中增加 role 变更计数（非阻塞）。
- 严重度 Low。

### SEC-R8 · Owner pending_claim 边界

- Owner 认领保持独立（`confirmed_owner_user_id`/`organization.owner_id` 不被目录写）；Owner 行在 `demote_or_transfer`/账本中显式豁免，DB 触发器双重保护。
- 既有测试覆盖（ROLE-09/10、E2E-07 的 owner 行断言）。
- 严重度 Low；无需处理。

---

## 7. 审计方法与限制

- 只读代码 + 既有测试证据；**未**对生产/真实客户 OA 做任何探测或写操作。
- 未验证项：真实 `ibs_` 密钥泄露场景下的速率限制效果、生产 WAF/网关是否额外限流、APP 登录后通知能力（跨仓）。
- 本文件不修改任何生产行为；SEC-10/10b/13 与 SEC-R1 需属主书面决策。
