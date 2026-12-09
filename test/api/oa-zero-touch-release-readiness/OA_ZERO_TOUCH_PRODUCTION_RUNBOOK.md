# OA Zero-Touch 生产部署与升级 Runbook（P04）

- RUN：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS` / P04
- 基线：`ebd4b61fb`；后端版本 `1.0.0-alpha.86`
- 适用：全新企业接入、或已有企业首次启用 OA Zero-Touch
- **本文所有 ID/手机号/外部组织号均为合成示例**；禁止把真实 Access Key、HMAC Secret、短信验证码、手机号或客户数据写入文档、Git、日志。
- 与 P01/P02/P03 的关系：迁移执行细节见 `MIGRATION_000320_DEPLOYMENT_PLAN.md`；过期撤权见 `ADMIN_GRANT_EXPIRY_POLICY.md`；残余风险见 `SECURITY_RESIDUAL_RISKS.md`。

---

## 1. 生产前置条件

| 项 | 要求 | 检查方式 |
|---|---|---|
| IMBoy 后端 | `1.0.0-alpha.86` 或更高，含 INT-57 与迁移 320 | `cat VERSION`；部署清单 |
| PostgreSQL | 18+；扩展齐全；迁移可执行 | `SELECT version();`；迁移文件门禁 |
| 迁移状态 | `schema_migrations` = 319,false（执行 320 前） | P01 §8.1 |
| 时间同步 | 服务器 NTP 正常（HMAC 时间窗 ±300s） | `timedatectl`/NTP 监控 |
| TLS | OA → IMBoy 走 HTTPS；证书有效 | 网关证书检查 |
| 监控 | 5xx/延迟/DB 锁等待/审计写入告警 | Prometheus/Grafana |
| 权限 | 平台管理员可创建 Integration System/Binding；企业 Owner 可确认 | ADM 账号与角色 |
| 安全交付通道 | 能一次性交付 `ibs_` 密钥（Vault/密封信封） | 流程演练 |

---

## 2. IMBoy 后端版本与发布物

- 版本文件：`VERSION` = `1.0.0-alpha.86`。
- 必需内容：INT-57、迁移 320、`quality.yml` 覆盖率门禁（P00 已确认在 main）。
- 发布前检查：
  ```bash
  IMBOYENV=local make compile
  python3 scripts/release/validation/check_enterprise_release_manifest.py   # 14/14
  python3 scripts/checks/check_intapi_param_coverage.py                     # 499/58/492
  ```
- 健康检查：沿用现有 `/api/v1/...` 健康端点与部署脚本；本 Runbook 不新增探针。

---

## 3. Migration 执行顺序

1. **必须先迁移、后启动新代码**（P01 §6：新代码在 319 会缺列/缺表）。
2. 迁移链：按 `schema_migrations` 顺序应用到 **321**（320→321；321 为 P10 通知表，见 `MIGRATION_000320_DEPLOYMENT_PLAN.md` §11）。
3. 执行窗口与前置检查严格按 `MIGRATION_000320_DEPLOYMENT_PLAN.md` §8：
   - `schema_migrations` 319,false；history 一致；
   - 无长事务/无并发迁移；
   - 记录 admin 基线数；
   - 备份 + 演练恢复；
   - 维护窗口内执行，冻结 OA 写入。
4. 后置校验（同 P01 §8.3 / §12 检查表）：版本 **321,false**；`schema_migrations_history`
   同时含 320 与 321 且无乱序；`role='admin' AND role_source_kind IS NULL` = 0；
   320/321 关键表、索引、约束齐备；`enterprise_user_notice` 的 GRANT 正确；
   320 admin 回填完成（`role_source_kind='local'` 行数 = 迁移前 admin 基线）。

> 【状态更正 2026-12-09 收口】本节后置校验曾写「版本 320,false」，系 P10 追加
> 迁移 321 之前的历史文本；最终验收以 **321,false** 为准（迁移链 320→321）。
> 若生产规模超阈值暂停决策时，321 不受 320 阈值约束（仅锁新表，见迁移方案 §11）。

> 若生产 `organization_member` > 5M 行或 > 2GB，暂停并按 P01 §10 由属主选择「改写 320 为 NOT VALID+分批回填」或「更长窗口」。

---

## 4. 创建 Integration System（平台管理员）

ADM 会话接口（非 `ibs_` HMAC 面）：

```http
POST /api/adm/enterprise/integration/systems
Content-Type: application/json

{"name":"gz-oa-demo","display_name":"广州 OA 演示","expires_at":"2027-12-31T23:59:59+08:00"}
```

- `name`：系统唯一名（小写/短横线，按 ADM 校验）。
- `display_name`：人类可读名。
- `expires_at`：可空；建议设置并纳入到期巡检。
- 响应（**仅此一次**返回明文密钥）：

```json
{
  "system": {"id": 900001, "name": "gz-oa-demo", "display_name": "广州 OA 演示", "status": "active", "...": "..."},
  "secret_once": {
    "key_id": 700001,
    "credential_prefix": "ibs_700001",
    "credential": "ibs_700001.<SECRET>",
    "expires_at": "2027-12-31T23:59:59+08:00",
    "mode": "create",
    "rotated_from_prefix": null
  }
}
```

- `secret_once.credential` 是完整串（`ibs_<id>.<secret>`）；**服务端不再提供第二次明文**。
- 审计：`integration_system_created` + `integration_key_issued`。

---

## 5. `ibs_` Access Key 安全交付

1. 只通过一次性安全通道交付（Vault/密封信封/受控工单），**禁止** IM/邮件/文档/截图。
2. 交付内容：
   - `credential_prefix`（`ibs_<key_id>`）：放入 `X-Imboy-Credential`；
   - `credential` 中点号后的 `<secret>`：仅用于 HMAC 计算，不入请求头原文。
3. 接收方写入密钥管理系统；应用启动时从环境/Secret Manager 读取，不落仓库。
4. 轮换：`POST /api/adm/enterprise/integration/systems/:system_id/keys/:key_id/rotate`；新旧 key 可并存到旧 key 过期；轮换后更新 OA 配置并验证。
5. 吊销：`DELETE /api/adm/enterprise/integration/systems/:system_id/keys/:key_id`；吊销后该 key 立即 fail-closed。
6. 泄露处置：立即吊销 + 轮换 + 审计导出 + 评估该 key 期间的调用。

---

## 6. HMAC 签名验证（OA 侧必须逐字节一致）

请求头（全部小写头名，值按原样参与签名）：

| Header | 值 |
|---|---|
| `x-imboy-credential` | `ibs_<key_id>`（1..24 位数字 id） |
| `x-imboy-timestamp` | Unix 秒（±300s 窗口） |
| `x-imboy-nonce` | 16..128 位 `[A-Za-z0-9_-]`，**单次使用** |
| `x-imboy-signature` | `sha256=<64 位小写 hex>` |
| `x-imboy-organization` | 目标组织 id（绑定解析用；可空仅限 org-less 路由） |
| `content-type` | 实际发送值（通常 `application/json`） |
| `idempotency-key` | 写操作必填，原样参与签名 |

Canonical 字符串（换行分隔，**不排序 query、不解码**）：

```text
IMBOY-INTERNAL-V1
sha256
<credential_prefix>
<x-imboy-organization 原值，缺省空串>
<METHOD 大写>
<path 原样>
<query 原样，无 ?；空则空串>
<content-type 原值，缺省空串>
<idempotency-key 原值，缺省空串>
<sha256(body) 的 64 位小写 hex>
<timestamp>
<nonce>
```

签名：`HMAC-SHA256(secret, canonical)`，输出 64 位小写 hex，头值 `sha256=<hex>`。

排错要点：
- body 必须与签名时逐字节一致（不要二次 JSON 序列化）；
- query 不要重排/URL 解码；
- 时间偏差 >300s 直接 401；
- nonce 重放会被数据库拒绝；
- 先确认 `credential_prefix` 与 secret 属于同一把 key（轮换期间常见）。

---

## 7. `X-Imboy-Organization` 的使用

- 值 = IMBoy **内部组织 id**（数字，字符串形式）。
- 仅用于**业务寻址**：认证链用 `(system_id, organization_id)` 查绑定；不是租户边界。
- 绑定必须存在、`enabled`、未撤销、未过期；否则 `organization_boundary_violation`（fail-closed）。
- org-less 路由（如 INT-51 绑定发起）不需要该头；首次 INT-43 同步可由 bootstrap 策略解析未绑定组织。
- 禁止把外部组织号直接填入该头；外部组织号放在 body/query 的 `external_organization_id`。

---

## 8. 首次组织自举（Zero-Touch 路径）

两条路径任选；推荐 A（最少人工）：

### 路径 A：INT-43 首同步自举（推荐）

1. 无需预先创建 binding；OA 直接调用 INT-43，`X-Imboy-Organization` 可省略或使用占位（bootstrap 策略）。
2. 服务端在同一事务内：
   - 创建 `organization`（`status=active`、`owner_claim_status=pending_claim`、`owner_id=NULL`）；
   - 创建 **auto binding**（`enabled=true`、`confirmed_at=NULL`、`confirmed_owner_user_id=NULL`）；
   - 创建 directory source（`enabled=true`、`authorization_expires_at=NULL`）；
   - 写入组织/部门/人员。
3. 该 binding **立即可用**（authorize 只要求 enabled/未撤销/未过期），这是 ADR-000-13「绑定与 Owner 独立」的既定语义。
4. Owner 仍为 `pending_claim`；后续由平台管理员通过 ADM Owner Claim 流程认领（§14），**OA 不能自动认领**。

### 路径 B：先建绑定再同步

1. OA 调 `POST /api/internal/v1/integration/bindings`（INT-51，ibs_ 域，body `{"external_organization_id":"gz-oa-demo"}`，Idempotency-Key）→ binding `pending`。
2. 平台管理员在 ADM 确认：`POST /api/adm/enterprise/integration/bindings/:system_id/:external_organization_id/confirm`，body 含 `organization_id`、`owner_user_id`、`expected_version`。
3. 再执行 INT-43 同步。
4. 确认后 `sync_binding_projection_tx` 把 binding 投影到 directory source（confirmed_owner + enabled/expiry）。

> 注意：路径 A 的 auto binding 没有 `confirmed_owner_user_id`；若客户治理要求「必须有 Owner 确认才可用」，应走路径 B，或把 auto binding 立即 disable 再走确认流程（会阻断 OA）。

---

## 9. INT-43 组织/部门/人员同步

```http
POST /api/internal/v1/directory/sync
X-Imboy-Organization: 900001
Idempotency-Key: gz-sync-20261209-001
Content-Type: application/json
```

```json
{
  "organization": {
    "external_id": "gz-oa-demo",
    "name": "广州 OA 演示公司",
    "version": 1,
    "owner_external_user_id": "emp-0001"
  },
  "departments": [
    {"external_id": "dept-root", "name": "总部", "parent_external_id": null,
     "version": 1, "status": "active"}
  ],
  "persons": [
    {"external_user_id": "emp-0001", "display_name": "张三",
     "source_status": "active", "source_version": 1,
     "membership": {"version": 1, "status": "active",
       "department_external_ids": ["dept-root"], "role": "admin"}},
    {"external_user_id": "emp-0002", "display_name": "李四",
     "source_status": "active", "source_version": 1,
     "membership": {"version": 1, "status": "active",
       "department_external_ids": ["dept-root"], "role": "member"}}
  ]
}
```

要点：
- `version`/`source_version` 必须**单调递增**；回退版本会 `stale_source_version`。
- `role` 仅 `ibs_` 域可提交 `admin`；`application` 域 `admin` → 400；`owner` 两域均 400。
- `owner_external_user_id` 只记录为 pending claim 标记，**不创建 Owner**。
- 写操作必须带 `Idempotency-Key`；同 key 同 body 重放返回字节一致 + `Idempotent-Replayed` 头。
- 响应：`{"synced":true,...}`；审计 `directory.synced`（批次）。

---

## 10. INT-45/46/47 目录读取

| API | 方法/路径 | 参数 |
|---|---|---|
| INT-45 | `GET /api/internal/v1/directory/organizations` | `cursor`、`page_size` |
| INT-46 | `GET /api/internal/v1/directory/departments` | `external_organization_id`（必填）、`external_department_id`、`status`、`cursor`、`page_size` |
| INT-47 | `GET /api/internal/v1/directory/persons` | `external_organization_id`（必填）、`external_user_id`、`source_status`、`membership_status`、`projection_status`、`cursor`、`page_size` |

- 只读、`idempotency=not_required`。
- 游标是签名的不透明串；不要解析/拼接；翻页原样回传。
- 无 Owner 确认也可读（zero-touch 验证点）。

---

## 11. INT-57 人员自动开通

```http
POST /api/internal/v1/directory/persons/provision
X-Imboy-Organization: 900001
Idempotency-Key: gz-prov-20261209-001
Content-Type: application/json
```

```json
{"persons":[
  {"external_user_id":"emp-0001","mobile":"13800000001"},
  {"external_user_id":"emp-0002","mobile":"+8613800000002"}
]}
```

- 仅 `ibs_` 域；最多 100 人/批；整批单事务。
- 手机号接受裸 `1XXXXXXXXXX` 或 `+861XXXXXXXXXX`，统一存 `+86` 规范形。
- 逐人结局：

| status | code | 含义 | OA 动作 |
|---|---|---|---|
| `linked` | — | A 幂等 / B 新建并绑定 | 完成 |
| `link_required` | — | C 态：已有账号，待本人短信登录 | 通知员工用该手机号登录 APP |
| `conflict` | `mobile_mismatch` | 已绑定账号手机号不一致 | 不改绑；员工走 Human 手机号变更 |
| `conflict` | `mobile_ambiguous` | 同号多账号 | 人工核对账号 |
| `conflict` | `account_unavailable` | 账号停用/非 Human | 人工处理 |
| `conflict` | `identity_taken_in_source` | 该 user 已被同源其他 ext 绑定 | 核对 external id |
| `conflict` | `identity_conflict` | 跨键配对歧义 | 人工核对 |
| `conflict` | `person_unavailable` | person 离职/退役 | 先同步 |
| `not_synced` | — | person 不存在 | 先 INT-43 同步 |
| `invalid` | `invalid_mobile` | 手机号格式非法 | 修正 |

- 同 key 重放：字节一致 + `Idempotent-Replayed`；新 key 同人同号：A 幂等；绝不建第二个账号。

---

## 12. 新账号创建与 link_required 处理

- **B 态（无 IMBoy 账号）**：创建 Human 账号（随机不可登录初始密码、source=`directory_provision`），claim 外部身份，投影成员/部门/角色；员工用手机号短信登录即可。
- **C 态（已有账号，未绑定）**：只写 pending-link 配对（零授权效力）；员工**本人**用该手机号完成一次短信验证码登录后，服务端自动 claim + 投影（独立短事务，失败不阻塞登录）。
- **不在 provision 中修改任何已有账号的手机号**。
- ~~**不要依赖 `link_required.user_id`**（SEC-10 待决）~~【状态更正 2026-12-09：SEC-10
  已拍板**保留** `user_id`（RR-D07 RR-DEC-01）；OA 侧仍建议以 `external_user_id`
  为业务关联主键，`user_id` 仅作展示/排错用途】。
- 已绑定账号提交不同 mobile → `mobile_mismatch`；员工必须走 APP 内 Human 手机号变更流程。

---

## 13. OA 管理员权限验证

同步 `membership.role=admin` 后：

```sql
-- 账本
SELECT source_kind, source_id, granted_at, revoked_at
  FROM organization_member_role_grant
 WHERE organization_id=$1 AND user_id=$2 AND revoked_at IS NULL;
-- 投影
SELECT role, role_source_kind, role_source_id, status
  FROM organization_member
 WHERE organization_id=$1 AND user_id=$2;
```

期望：账本 1 条 `integration_system/<system_id>`；成员行 `role=admin`、`role_source_kind='integration_system'`、`role_source_id=<system_id>`。

- 多来源：转移排序 `(granted_at, source_kind, source_id)`；撤一个来源会转移到下一个活跃 grant。
- 本地治理：`role_source_kind='local'` 的行 OA 不能复活；Owner 行任何来源不可触碰。
- 应用侧：管理员登录后企业上下文应显示 admin 能力（APP/Admin 联调见 P07）。

---

## 14. Owner `pending_claim` 的处理边界

- OA 首次同步后：`organization.owner_claim_status='pending_claim'`、`owner_id=NULL`、binding `confirmed_owner_user_id=NULL`。
- **OA 不能自动认领 Owner**；`owner_external_user_id` 仅是标记。
- 认领/变更/转移只能走 ADM：
  - `POST /api/adm/enterprise/organizations/:organization_id/owner-claims/claim`
  - `.../change`
  - `.../transfer`
- 认领后 DB 触发器保证 Owner 行不被移除/降级；OA 同步/撤权均豁免 Owner。
- 治理建议：接入完成后 24h 内完成 Owner 认领，避免长期 pending_claim。

---

## 15. 手机号登录闭环

1. 员工下载 IMBoy APP；用 OA 登记的手机号进入登录页。
2. 发送短信验证码（真实短信通道）。
3. 验证码登录成功：
   - 已有账号 → 直接登录；
   - C 态配对 → 登录成功后自动 claim + 投影（失败不影响登录）；
   - B 态新账号 → 首次登录成功。
4. 登录后加载企业上下文：应看到对应组织/部门/角色。
5. **登录后企业通知**：若本次登录消费了 pending-link 或账号收到存量 admin 授予，登录响应带 `enterprise_notices`，APP 弹窗展示；用户可“查看企业”进入组织选择器（退出企业在组织详情中操作）。
6. 管理员账号应看到 admin 能力。
7. 排错：收不到码→短信通道/号码规范；登录后无企业→检查 claim/投影/绑定状态；无通知→查 `enterprise_user_notice` 未读行与登录响应。

---

## 16. 失败重试

| 场景 | 重试策略 |
|---|---|
| 连接超时 / 502/503/504 | **同 Idempotency-Key 同 body** 指数退避重试（最多 N 次）；服务端幂等 |
| 200 + `Idempotent-Replayed` | 上一次已成功，直接采用响应 |
| 400 `invalid_request` | 不重试；修 body/签名 |
| 401 `invalid_credential` | 不重试；检查 key/时间/nonce/签名 |
| 403/404 `organization_boundary_violation` | 不重试；检查绑定/enabled/expiry/org id |
| 409 `idempotency_conflict` | 同 key 不同 body；换 key 或修正 body |
| 409 `identity_conflict` / `mobile_mismatch` | 不重试；人工核对 |
| 500 | 同 key 重试；持续失败升级 |

**重试必须复用同一 key 与同一 body 字节**；不要每次重试换 key（会产生重复批次/审计）。

---

## 17. Idempotency Key 管理

- 作用域：`(organization_id, source_kind, source_id, idempotency_key)`。
- 格式：建议 `{场景}-{日期}-{序号}`，长度按接口校验；仅安全字符。
- TTL：**24h**（`enterprise_internal_idempotency_ttl_seconds` 可覆写）；过期后同 key 视为新请求。
- 规则：
  - 同 key 同 body → replay（字节一致 + 头）；
  - 同 key 不同 body → `idempotency_conflict`；
  - 并发同 key → advisory 串行化，一次执行一次 replay；
  - 每笔业务操作一个 key；不要跨业务复用。
- 客户端应持久化「已发送 key + body 摘要 + 结果」，崩溃恢复后先查结果/重放。

---

## 18. 离职与权限撤销

| 触发 | OA 动作 | IMBoy 行为 |
|---|---|---|
| 员工离职 | INT-43 该 person `source_status=removed` / membership `status=removed`，版本 +1 | 成员 removed；该来源 grant 撤销；多来源转移/降级；pending 配对不消费 |
| 管理员降级 | INT-43 `membership.role=member`，版本 +1 | 撤该来源 admin grant；转移/降级 |
| 绑定停用 | ADM `enable=false` | 撤该来源全部 grant（`binding_disabled`）；新操作拒绝 |
| 绑定撤销 | ADM `DELETE /bindings/...` | 撤 grant（`binding_revoked`）；不可用 |
| 系统停用/归档 | ADM `POST /systems/:id/status` | 遍历所有绑定组织撤 grant（`system_disabled`） |
| 授权过期 | **不自动撤权**（P02 已拍板方案 A，RR-D07 RR-DEC-04）；新操作拒绝 | 按期执行定期复核 SOP（`ADMIN_GRANT_EXPIRY_POLICY.md`）；如未来改自动撤权需重开属主决策 |
| 恢复 | OA 推进版本重新同步；开关回拨不自动重授 | 需下一次有效同步/本地改角色 |

- 撤销后**不要**依赖「把 enabled 改回 true」恢复权限；必须让 OA 重新提交 role=admin（新 `source_version`/grant）。
- 大系统停用撤权是 O(members) 同事务；执行前评估 `statement_timeout` 与大组织规模（P03 SEC-R1/R3）。

---

## 19. 故障排查

| 现象 | 可能原因 | 处理 |
|---|---|---|
| 401 `invalid_credential` | key 错/过期/时间偏差/nonce 重放/签名串不一致 | 核对 §6；同步 NTP；换新 nonce |
| 404 `resource_not_found` | 路径/域不匹配（App 调 ibs_ 路由） | 检查 credential 前缀与路由 domain |
| 403 `organization_boundary_violation` | 绑定不存在/disabled/过期/org 不匹配 | 查 binding 状态；确认 `X-Imboy-Organization` |
| 400 `invalid_request` | 信封键/类型/批界/role 非法 | 对照 §9/§11；owner/application admin 必 400 |
| 409 `idempotency_conflict` | 同 key 不同 body | 换 key 或还原 body |
| 409 `identity_conflict` | 跨键配对歧义/并发 claim | 查 pending_link/account；人工核对 |
| `link_required` 长期不消费 | 员工未用该手机号登录/来源停用/配对过期 | 核对 person active、source enabled、登录记录 |
| 管理员未生效 | role 未提交/被本地 local 覆盖/多来源转移 | 查账本/投影/本地归属 |
| 同步 `stale_source_version` | 版本回退 | 递增版本重发 |
| 迁移失败 | 锁超时/长事务/约束 | 按 P01 §7 恢复（勿盲目重试） |

排查命令（只读）：

```sql
SELECT * FROM enterprise_integration_system WHERE id=$1;
SELECT * FROM enterprise_integration_access_key WHERE integration_system_id=$1 ORDER BY id;
SELECT system_id,external_organization_id,organization_id,enabled,confirmed_at,revoked_at,authorization_expires_at
  FROM enterprise_integration_org_binding WHERE system_id=$1;
SELECT * FROM organization_member_role_grant WHERE organization_id=$1 AND user_id=$2 ORDER BY granted_at;
SELECT * FROM enterprise_directory_pending_link WHERE source_id=$1 AND external_user_id=$2;
```

审计检索：`enterprise_audit_event` 中 `directory.synced`、`directory.persons_provisioned`、`directory.pending_link_consumed`、`integration_binding_*`、`integration_system_status_changed`。

---

## 20. 回滚与应急

### 20.1 立即止血（不改 schema）

1. **停用系统**：ADM `POST /api/adm/enterprise/integration/systems/:id/status` → `disabled`（遍历绑定撤 grant）。
2. **或撤销单个绑定**：`DELETE /api/adm/enterprise/integration/bindings/:system_id/:external_org`（撤该组织来源 grant）。
3. **吊销泄露 key**：`DELETE .../keys/:key_id`。
4. 以上均 fail-closed，OA 后续调用被拒；IMBoy 用户登录不受影响。

### 20.2 代码回滚

- 回滚到旧代码前必须确认 schema 仍为 **321**（【状态更正 2026-12-09：原文本写
  320，迁移链现为 320→321】）：旧代码可忽略新列/表（含 321 通知表）；但新代码写入的 grant/pending-link/notice 数据会滞留。
- **不要**在旧代码运行时执行 down（新表数据/归属会丢，且旧代码不知道这些表）。
- 回滚后重新启用 OA 时，需重新验证/同步。

### 20.3 Schema 回滚（down 320）

- 仅在**代码已回滚/停机**且明确接受数据丢失时执行；down 会 DROP grant/pending-link 与归属列（P01 §7.3）。
- down 同样 ACCESS EXCLUSIVE、单事务；失败留 dirty，按 P01 §7.2 恢复。
- 优先选择 PITR/备份恢复而非 down。

### 20.4 数据恢复

- 迁移前备份/PITR 是唯一无损回滚；
- 恢复后在演练库验证 `schema_migrations`、成员/账本/配对行数，再切生产。

### 20.5 HARD_STOP 条件

- `schema_migrations` dirty；
- history 乱序/缺行；
- 生产表规模超阈值且未获 owner 决策；
- 备份未验证；
- 发现真实密钥/客户数据进入日志或仓库。

---

## 21. 监控与告知（P10）

### 21.1 结构化告警事件

应用只产生日志事件，不内置告警后端；部署侧（Loki/Prometheus）按事件名配置规则：

| 事件 | 触发 | 建议级别 |
|---|---|---|
| `int02_mapping_burst` | 同一 OA/来源 5 分钟窗口映射量 ≥ 阈值（默认 50，`enterprise_int02_burst_threshold`，本节点 ETS 计数） | Warning |
| `existing_account_admin_granted` | 存量账号被 OA 授予 admin | Warning |
| `mapping_then_escalation` | 上述提权发生在最近 10 分钟映射之后 | Critical |
| `admin_approval_required` | 可选 C 拦截存量账号 admin | Info/Warning |

Loki 示例（按实际 label 调整）：

```logql
{app="imboy"} |= "enterprise_security_alert" |= "mapping_then_escalation"
{app="imboy"} |= "enterprise_security_alert" |= "int02_mapping_burst"
```

### 21.2 合同/员工告知建议

在客户合同与员工告知中写明：

> 企业通过 OA/企业身份源同步组织、部门、员工身份与管理员角色；员工可在 IMBoy APP 查看已关联企业，并可在企业设置中退出企业。企业管理员权限变更会通知本人与企业 Owner。

**不要**写入真实密钥、手机号或客户 PII；示例使用合成数据。

---

## 附录 · 合成示例清单

- 系统 id `900001`、key id `700001`、org id `900001`、外部组织 `gz-oa-demo`、员工 `emp-0001/0002`、手机号 `13800000001/0002` 均为**合成占位**，与任何真实客户无关。
- 本文不含任何真实 `ibs_` 凭据、HMAC Secret、验证码、真实手机号或客户 PII。
