# Internal API ibs_ Root 契约冻结 / Internal API ibs_ Root Contract Freeze

- **状态 / Status：** 已冻结（R01，任务包 IMBOY_Internal_API_ROOT）
- **基线 / Baseline：** imboy main 92e5eeaa5（worktree feat/internal-api-root-main）
- **取代 / Supersedes：** 前期车道遗留 OPEN-01、OPEN-03（被本契约整体取代，不再跟踪）
- **机器真源 / Machine truth：** `src/api/enterprise_internal_routes.erl`（62 op 冻结路由表）、
  `api/internal/v1/manifest.yaml`、`api/openapi-internal.yaml` + `api/paths/internal/v1/`
  （四方集合相等，见任务包 run/main/R00_baseline.md）

## 1. 适用范围 / Scope

仅 `/api/internal/v1/` 下的**已注册操作**（61 INT + GI-31，共 62 op）。
不适用于 Human `/api/v1/*`（JWT 边界不变）、管理端 `/api/adm/*`（Admin Cookie 边界不变）、
以及任何未注册路径（表外一律 `resource_not_found`，INV-2 fail-closed）。

## 2. 五主体模型 / Subject model

| 主体 | 载体 | 语义 |
|---|---|---|
| 调用系统 | 新签发 `ibs_` 系统级凭证（HMAC） | 唯一认证主体；可独立轮换、停用、吊销、过期 |
| 目标定位 | 组织 / 工作区 / 资源 ID 与外部来源绑定 | 目标定位与一致性约束；`X-Imboy-Organization`（ibs_ 域必填）经绑定解析（SD-01）；`org_policy=none` 路由仅做形态校验 |
| 外部身份来源 | identity-mapping 的 source 维度 | 跨来源消歧；重名不可猜测；游标/查询绑定来源，不混来源 |
| 操作者 | 调用系统自身（系统身份） | 审计与 Journal 记账主体；Human 代发面（sender_mode=human）另行携带真实主体 |
| 可选应用 | `application_id` | **仅可选业务归属**；提供时校验存在性与归属；不充当凭据、不充当默认身份、不可伪造占位；缺省即无应用归属，不报错、不计量 |

## 3. 认证终态 / Target auth state（R04 验收口径）

1. **仅新签发 `ibs_`**：已注册操作只接受新签发的系统级 Root 凭证；旧签发路径与回退分支全部移除。
2. **旧 `ibs_` 不自动提权**：既有 ibs_ 行不因本契约获得 Root 或额外路由权限；权限只由
   `enterprise_integration_access_key` 生命周期 + 路由 domain 门决定。
3. **`ib_int_` 无兼容、无回退**：internal 面删除 application 凭证认证分支后不保留任何
   ib_int_ 接受路径（含探测、静默降级、双读）。ib_int_ 凭证调 internal 面 = 401/403。
4. **保留不变量**：HMAC-SHA256 规范串签名、timestamp 窗口、单次 nonce
   （(credential_domain, credential_id, nonce) 三元组）、幂等（INV-7）、限流桶、审计、
   普通用户与管理端隔离（INV-2/3）全部保留，逐域语义不变。
5. **无双域、无静默升级**：任一注册操作不存在"双域都可过"或"旧凭证静默升级为新权限"状态；
   由 R04 静态检查 + EUnit 断言、R10 升级重放、R13 集合相等、R14 真实 HTTP 矩阵四道门验证。

## 4. 逐接口冻结口径 / Per-interface freeze

机器真源优先，本文不复制 62 行明细表；取值规则如下（与现有实现一致，冻结为契约）：

- **必填目标 / Required targets**：路由表 `domain` + `org_policy` 字段冻结认证目标；
  path/body 中的目标资源 ID（group_id、workspace_id、channel_id 等）为必填定位，
  缺失/不存在/跨域一律 `resource_not_found` 或对应 4xx，永不跨归属回退。
- **空值语义 / Null semantics**：可空业务归属字段（application_id、来源过滤器）缺省 =
  "无归属过滤"，不是通配全部来源；`scope=workspace` 是归属字段不是授权枚举；
  分页 `next_cursor=null` 表示末页（`has_more=false`）。
- **错误码 / Error codes**：统一由 `enterprise_internal_error` 映射（fail-closed，
  域不匹配伪装为 `resource_not_found`，无 oracle）；错误码集合与语义以
  `docs/reference/error-codes.md` + handler 实现为准，本契约不新增、不重定义。
- **幂等 / Idempotency**：路由表 `idempotency` 字段为准（写操作 required，
  INT-14 单次 code 豁免，读操作 not_required）。
- **sender_mode**：路由表冻结（none/application/human/application_human）；
  Human 代发必须携带真实主体字段（INV-5：仅 `sender_user_id`，拒绝 actor_user_id/as_user_id）。
- **OA 消息加密约束**：OA 来源消息为 enterprise-hosted、永久非 E2EE（INV-6）；
  Human-Human E2EE 路径不受本契约影响，加密协议不变。

## 5. 删除项清单 / Deletions（R04/R06/R09/R10/R11 责任）

| 删除项 | 位置 | 责任卡 |
|---|---|---|
| ib_int_ internal 认证分支 + 应用凭证签发/回退路径 | enterprise_internal_auth/signature、internal_ops | R04 |
| 群显式授权依赖（enterprise_group_source_grant_repo 及判断） | group logic/guard | R06 |
| 重复 webhook 配置语义（PUT /webhook 旧应用域配置与 integration 域并存） | webhook handler/logic | R09 |
| 应用凭据旧数据活性（升级重放后 401/403） | 迁移与清理 | R10 |
| 管理端应用凭据入口 | imboyadmin enterprise_integration 模块 | R11 |

允许保留：必要拒绝测试（断言 ib_int_ 被拒）、不可变历史（审计/回执原文）、迁移清理证据。

## 6. 换发顺序与回滚边界 / Rotation order & rollback boundary

**换发顺序（唯一合法序列）**：
1. Admin 创建/启用 integration system（draft→active CAS）；
2. 签发新 ibs_ key（明文仅展示一次；可与新 key 重叠轮换窗口）；
3. 调用方切换至新 key 并验证；
4. 停用/吊销旧 key（CAS，审计入账）。
不存在"先删旧后签新"或"密钥外可推"的合法顺序。

**回滚边界**：凭证状态变更（rotate/revoke/disable）一旦落库即不可静默复活；
回滚 = 重新签发新 key，永不恢复旧 key 的 active 状态。
系统级 draft→active→disabled→archived 四态 CAS 单向收敛，archived 为终态。

## 7. 验证门映射 / Verification gates

| 门 | 内容 | 任务 |
|---|---|---|
| G-1 | 静态：internal 面无 ib_int_ 认证分支（grep + 行为测试） | R04 |
| G-2 | 生命周期：新签/轮换/停用/过期/吊销 EUnit 全绿 | R03 |
| G-3 | 升级重放：空库+旧库迁移后业务数据、审计保留，旧凭据失效 | R10 |
| G-4 | 集合相等：manifest == OpenAPI == 注册表 == 工具派生集 | R13 |
| G-5 | 真实 HTTP 矩阵：62 op 逐条行为断言 | R14 |

## 8. 第二轮收口修订（2026-12-17，IMBOY_Internal_API_ROOT_R2）

用户再次确认：`/api/internal/v1/*` 是**实例级系统 Root API**，多个独立系统凭据权限等级统一，
调用方负责业务权限管理；不建设 Scope、应用授权矩阵、群显式授权体系。据本轮源码与真实库核查，
将以下边界明确为现行有效口径（不改写历史记录）：

1. **权限只由凭据生命周期 + 路由域门决定**：系统 active + access key active/未过期 + HMAC/防重放/
   限流/幂等/审计链完整。`X-Imboy-Organization` 经 `(system, external_organization_id) ->
   organization_id` 绑定行**仅作标识映射**；绑定的 `enabled`、`revoked_at`、
   `authorization_expires_at` 不再作为 Root 访问门（admin 绑定页面仍可维护/巡检这些字段，但
   管理后台已明确标注：启停/解绑绑定或修改绑定有效期只影响目标定位与业务映射，**不撤销系统 Root 凭据**；
   撤销系统访问应停用系统或撤销凭据）。无映射或映射未钉住组织仍 fail-closed
   `organization_boundary_violation`（403，无 oracle）。
2. **目标/归属/生命周期/一致性仍保留**：目标组织必须存在且处于业务可操作状态；workspace/group/
   channel 等资源仍按组织归属与生命周期 fail-closed；跨来源同名外部 ID 不串用（source-scoped
   唯一键、查询与游标绑定来源）。
3. **目录来源**：系统域目录读取/同步按 `integration_system_id` 作用域与源行存在性定位；
   旧 `enterprise_directory_organization_source.enabled` / `authorization_expires_at` 不再作为
   Root 访问门。应用域历史查询仍保留既有语义（Application 业务实体保留不变）。
4. **旧前缀**：`enterprise_internal_signature:parse/2` 不再解析 `ib_int_`（`invalid_credential`，
   无兼容解析入口）；Journal 凭据读取/预热的 application 域接受路径删除（历史 grant 编解码
   仅作只读历史证据，永不授权）。
5. **旧 ibs_ 不静默升级**：迁移 `00000394` 一次性退役升级前创建的 active `ibs_` 访问密钥
   （cutover 标记保证后续 up/down 幂等，不误伤新签发密钥）；升级后需重新签发新 `ibs_` 密钥。
6. **验证**：第二轮行为矩阵与回归证据见 `_task_packages/IMBOY_Internal_API_ROOT/run/round2/`。
7. **管理后台操作语义（F02）**：绑定面板顶部固定提示“组织绑定仅用于资源定位与业务映射；停用、解绑或
   修改绑定有效期不会撤销系统 Root 凭据”；停用确认标题为“停用绑定（非撤销凭据）”，解绑/停用/有效期
   确认均说明不改变系统凭据生命周期。撤销访问操作应从接入系统/密钥生命周期入口执行。
