# Internal API v1 — 端点参考（62 个已注册操作）

> 本文列出 62 个已注册操作：61 个编号 INT 操作（INT-01..57、INT-64..67）+ 1 个 GI-31，与代码冻结表（`src/api/enterprise_internal_routes.erl`）逐条一致，为 46 paths / 62 operations（Human 侧对照 HUMAN-SSO-01 不在本面）。
>
> **认证**：仅新签发 `ibs_` 系统级凭证（HMAC-SHA256）；`ib_int_` 应用凭证已退役（无兼容、无回退，按 `invalid_credential` 拒绝）；Human JWT 不可调用本面。
>
> 字段级机器契约见 `../../openapi-internal.yaml`（编辑真源，
> `../../paths/internal/v1/`）与 `../../openapi-internal.bundle.yaml`（bundle 单文件）。
> 认证、限流桶、幂等、`sender_mode` 语义见 [README.md](./README.md)。

图例：幂等 `—`=不需要 / `K`=必须带 `Idempotency-Key` / `code`=一次性 code。

## 资源覆盖范围

运营后台使用 Admin Cookie 与 `/api/adm/*`；Internal 使用 HMAC 签名和
`/api/internal/v1/*`。Admin 的菜单与 CRUD 不自动构成集成能力。

| 资源 | 当前操作 | 范围 |
|---|---|---|
| 来源目录 | INT-43、45..49、57 | 可信来源显式增量、核对、成员离职检查及停用/恢复、批量人员开通；无任意组织治理 |
| Workspace | INT-24/25、37..39 | 分页、详情、创建、修改、软归档 |
| 客服坐席 | INT-33..36 | 分页、详情、开通和配置调整；停用使用 PATCH enabled=false |
| 企业频道 | INT-30/31、40..42、50 | 仅 Workspace 频道；分页、详情、创建、修改、软归档及消息发送 |
| 企业群 | INT-04..06、18..21、26/27 | 创建、成员与角色管理、资料修改、解散、分页与详情 |
| 企业项目 | INT-28/29 | 只读分页与详情；当前不提供创建、修改或归档接口 |

列表使用不透明 `cursor`，不提供无界导出。页大小参数统一为 `page_size`
（Webhook 投递默认 20、上限 50，其余默认 50、范围 1..100）；历史参数
`limit`（Workspace、群、群成员、项目、频道、客服坐席）仍接受但已弃用，
与 `page_size` 同时出现即 400 `invalid_request`。

超界拒绝，不静默截断；`has_more=false` 时 `next_cursor=null`。
写请求按端点的幂等要求调用，资源版本、来源与业务归属由平台复核。
集成系统与 `ibs_` 密钥生命周期（新建/轮换/停用/吊销/过期）通过 Admin 集成系统管理面处理；旧应用凭据管理入口已移除。

`scope=workspace` 是资源业务归属字段，不是授权枚举。

## 应用与凭证

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-01 | `GET /api/internal/v1/application` | read | — |

读本应用信息（名称、组织、认证方式、状态）。健康检查与联调首选。

## 外部身份映射（OA 用户 ↔ 平台用户）

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-02 | `PUT /api/internal/v1/identity-mappings` | write | K |
| INT-03 | `POST /api/internal/v1/identity-mappings/resolve` | read | — |
| INT-15 | `DELETE /api/internal/v1/identity-mappings` | write | K |
| INT-16 | `POST /api/internal/v1/identity-mappings/directory` | read | — |
| INT-17 | `POST /api/internal/v1/directory/users` | read | — |

- **绑定（INT-02）/ 解绑（INT-15）**：把 OA 侧用户标识绑定到平台用户；解绑后
  该用户对你的消息/群操作立即不可达（`identity_not_mapped`）。
- **解析（INT-03）**：OA 标识 → 平台用户；只返回命中的 active 映射，未映射项省略，不使整个请求失败。最多 100 个外部标识。
- **目录（INT-16/17）**：查询本组织已映射/可映射用户（分页，只回元数据）。
  游标为 CURSOR-V2 签名形态（HMAC-SHA256、24h 有效，绑定页族
  identity_mappings / directory_users 与 organization / application /
  workspace 过滤）：篡改、垃圾串、跨页族、换过滤、过期（>24h）及旧版
  未签名形态一律 `invalid_request`（400）；签名密钥不可用
  `security_gate_closed`（503）。page_size 1..100（缺省 50），越界拒绝。

## 企业群组

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-04 | `POST /api/internal/v1/groups` | write | K |
| INT-26 | `GET /api/internal/v1/groups` | read | — |
| INT-05 | `PUT /api/internal/v1/groups/{group_id}/members` | write | K |
| INT-27 | `GET /api/internal/v1/groups/{group_id}/members` | read | — |
| INT-06 | `DELETE /api/internal/v1/groups/{group_id}/members` | write | K |
| INT-18 | `GET /api/internal/v1/groups/{group_id}` | read | — |
| INT-19 | `PATCH /api/internal/v1/groups/{group_id}` | write | K |
| INT-20 | `PUT /api/internal/v1/groups/{group_id}/members/roles` | write | K |
| INT-21 | `DELETE /api/internal/v1/groups/{group_id}` | write | K |

添加/移除成员使用 `external_user_ids` 数组；角色修改使用
`roles: [{external_user_id, role}]`，role 为整数 1/2/3/5（普通成员/嘉宾/管理员/副群主）。
标识须映射到本组织有效用户；群主角色不由该接口调整。跨组织 `group_id`
一律 `resource_not_found`（平台侧不区分「不存在」与「不归你」）。
集成系统凭证（ibs_）读群列表/详情/成员（INT-26/18/27）= org 绑定定位
+ 目标一致性（R06 契约 §5 显式授权依赖删除；跨组织 `group_id` 在定位层
与不存在同响应 `resource_not_found` 404，不泄露存在性）；INT-26 行集=
绑定组织全量 active workspace 内 scope=workspace 的群（org 域行集，与
INT-28 projects 同判），列表与详情 item 均含 `status` 键（1=active）。
（R06 IMBOY_Internal_API_ROOT）

## Workspace

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-24 | `GET /api/internal/v1/workspaces` | read | — |
| INT-25 | `GET /api/internal/v1/workspaces/{workspace_id}` | read | — |

Workspace keyset 列表与详情；签名请求按目标业务组织收窄行集，已归档 Workspace 不可见。仅接受 `ibs_` 系统凭证（经 SD-01 绑定解析组织），响应纯追加 `status`（恒 `"active"`）与 `is_default`（默认工作区标识，无需调用方提供 workspace_id）；只读链路，无懒创建写副作用。写操作 INT-37..39 已实现。

## 企业项目（只读）

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-28 | `GET /api/internal/v1/projects` | read | — |
| INT-29 | `GET /api/internal/v1/projects/{project_id}` | read | — |

企业项目 keyset 列表与详情（V2.1 新增）；按目标 Workspace 业务归属校验。
当前合同只提供读取，写操作不属于已实现的 v1 接口面。

## 企业频道（读取与写管理）

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-30 | `GET /api/internal/v1/channels` | read | — |
| INT-31 | `GET /api/internal/v1/channels/{channel_id}` | read | — |

工作区企业频道 keyset 列表与详情（V2.1 新增）；**仅 `scope=workspace` 的
频道**（`status=1` 启用中），个人频道永久排除。写管理 INT-40..42 与消息发送 INT-50 已实现，详见下文。

## 企业文件（直传）

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-07 | `POST /api/internal/v1/files/presign` | write | K |
| INT-08 | `POST /api/internal/v1/files/confirm` | write | K |
| INT-22 | `POST /api/internal/v1/files/governance` | write | K |

两段式直传：`presign` 取对象存储预签名 → 你方直传文件 → `confirm` 确认入库；
`governance` 为治理动作（如生命周期/元数据管理）。

## 消息（`sender_mode` 见 README §6）

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-09 | `POST /api/internal/v1/messages/direct` | write | K |
| INT-10 | `POST /api/internal/v1/groups/{group_id}/messages` | write | K |
| INT-50 | `POST /api/internal/v1/channels/{channel_id}/messages` | write | K |

- INT-09 单聊直发；INT-10 群发到企业群；INT-50 发送到有效 Workspace 企业频道。
- 请求显式声明 `sender_mode=human | system`（`application` 在 `ibs_` 根下无 principal，返回 400 `invalid_request`）：
  两种模式均使用 `ibs_` HMAC；`human` 还必须指定本组织已映射、已启用的发送者
  （不接受别名参数，平台侧强制校验），不另设逐接口 scope 权限。
- INT-10/50 另支持 `sender_mode=system`。有效的集成系统须绑定当前组织并定位目标群/频道（R06 已删除显式授权依赖），系统展示名取服务端快照。
- 消息为**企业托管、固定非端到端加密**；幂等窗口内相同请求重放首次结果。
- 响应 `msg_id` 为 UUID v7 字符串，`webhook_resource_id` 为 JSON int64 行 ID；
  `accepted_at` 为 Unix 毫秒。三者不能互换。

### INT-50 企业频道消息字段与身份

`channel_id` 为频道 TSID。频道须业务归属匹配、`scope=workspace`、`status=1`，
所属 Workspace 也须有效。个人频道、归属不匹配或已归档资源统一返回
`resource_not_found`。`application` 模式在 `ibs_` 根下无 principal，返回 400 `invalid_request`；
`human` 的 `sender_user_id` 必须是本来源有效映射的 **OA 外部标识字符串**，
映射用户须为有效 Human/企业成员且具有该频道 `status=1` 的订阅。
`system` 要求目标组织经来源标识映射解析且频道位于该组织内（R06 已删除显式授权依赖；绑定字段不作为 Root 访问门），且不会触发群聊推送。
INT-10/50 的系统链接卡片接受带主机且无用户信息的 HTTP/HTTPS OA 链接。
`as_user_id`、`actor_user_id` 出现即 400，即使值为 null。

| msg_type | 必填字段 | 可选字段及校验 |
|---|---|---|
| `text` | `content`：UTF-8 1..4000 字节 | — |
| `file` | 非空 `object_key`，当前组织与应用已 confirm 的附件 | — |
| `image` | 同 `file` | `width`、`height` 仅正整数被保留，其他值忽略 |
| `link_card` | `title`：UTF-8 1..200 字节；`url`：有效 http(s) 地址 | `description`、`thumb` 见下文；当前处理器未给必填 `url` 设置 2048 字节上限 |
| `business_action_card` | `title`：UTF-8 1..200 字节；`action_type`：UTF-8 1..100 字节 | `url` 出现时须有效且不超过 2048 UTF-8 字节；`action_params` 出现时须为 JSON 对象，编码后不超过 4000 字节 |

两种卡片的可选 `description` 仅保留 UTF-8 1..2000 字节的字符串，`thumb`
仅保留有效且不超过 2048 UTF-8 字节的 http(s) 地址；无效值忽略。
地址检查要求 `http://` 或 `https://` 后、第一个 `/` 前的部分非空。
除明确禁止的别名外，未知字段及不适用于当前消息类型的字段由当前处理器忽略。
OpenAPI 的字符数上界不能代替服务端 UTF-8/JSON 字节数检查。

HTTP 200 为裸对象，包含 `msg_id`、`webhook_resource_id`、`sender_kind`、
`sender_user_id`、`origin_kind`、`origin_application_id`、`accepted_at` 七个字段
（system 模式另含 `integration_system_id`）。
响应 `sender_user_id` 在 human 模式为映射后平台用户 ID（非 null JSON int64），
在 system 模式为 null；与请求的外部标识字符串不同。
`origin_kind` 在 human/system 模式为 `integration_system`、`origin_application_id` 为 null。
`webhook_resource_id` 是 `msg_channel` 行 ID；
OA JavaScript 调用方须无损解析数值 ID，不能经由 `Number` 丢失精度。

消息、origin、受理审计及幂等结果共用事务。相同 key、方法、具体频道路径与
规范化正文重放原 HTTP 状态和正文，附带 `Idempotent-Replayed: true`。
当前响应确认服务端已受理并持久化，不包含订阅端送达或展示确认。
此入口不触发单聊/群聊离线推送。

English: INT-50 supports text, file, image, link cards and business action cards.
Human senders need an active source mapping, membership and channel subscription;
system senders use the authenticated integration system (origin_kind=integration_system,
sender_user_id=null). Acceptance does not confirm subscriber delivery or display.

## 好友申请（只发起，平台不自动通过）

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-11 | `POST /api/internal/v1/friend-requests` | write | K |

仅可对**同组织已映射用户**发起，发送者形态固定为 `human`（代 OA 用户）。
平台**没有**自动通过/确认、删除好友、批量加好友的 API。

## Webhook（出站回调）

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-12 | `PUT /api/internal/v1/webhook` | write | K |
| INT-13 | `POST /api/internal/v1/webhook/deliveries/{delivery_id}/replay` | write | K |
| INT-23 | `GET /api/internal/v1/webhook/deliveries` | read | — |
| INT-32 | `POST /api/internal/v1/webhook/test-delivery` | write | K |

登记/更新回调地址；投递状态分页查询；失败投递可按 `delivery_id` 重放；
测试投递（INT-32，v1.1.1）发出合成 `webhook.ping` 事件验证回调链路（该事件
类型**不可订阅**，仅本端点产生）。
你方回调端将收到 `x-imboy-delivery / x-imboy-event / x-imboy-timestamp /
x-imboy-signature` 四个签名头；可订阅事件白名单（8 值）、回调正文信封
结构与 5/30/300s 重试节奏见 [README §8](./README.md#8-webhook-出站你方系统将收到的回调)。

INT-23 分页为 CURSOR-V2 签名游标（`cursor` / `page_size`，缺省 20 上限 50；
排序 `created_at DESC, delivery_id DESC`）。**旧 offset 参数 `page`/`size`
任一出现即 400 `cursor_required_v1`**（versioned 迁移错误，DEC-INT23-COMPAT）；
游标篡改/跨页族/换过滤/过期（>24h）一律 400 `invalid_request`。

## 集成系统自服务与系统通知（INT-51..56）

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-51 | `POST /api/internal/v1/integration/bindings` | write | K |
| INT-52 | `PUT /api/internal/v1/integration/webhook` | write | K |
| INT-53 | `GET /api/internal/v1/integration/webhook/deliveries` | read | — |
| INT-54 | `POST /api/internal/v1/integration/webhook/deliveries/{delivery_id}/replay` | write | K |
| INT-55 | `POST /api/internal/v1/integration/webhook/test-delivery` | write | K |
| INT-56 | `POST /api/internal/v1/conversations/{conversation_id}/notifications` | write | K |

- 全部仅接受 `ibs_` 系统级凭证。INT-51 为系统自服务绑定重放（org_policy=none，
  首次绑定无既有组织绑定可解析）；其余按绑定组织解析（SD-01）。
- INT-52..55 为集成系统自服务 webhook 配置/投递查询/重放/连通性测试；
  INT-12/13/23/32 旧路径族与这四条统一绑定同一 system 实现（R09），
  响应均为系统信封（items/page_size/has_more/next_cursor，无 summary）。
  INT-53 的 `status` 过滤为严格枚举（pending/retry/success/dead，未知值 400）。
  旧 offset 参数 `page`/`size` 返回 400 `cursor_required_v1`。
- INT-56 为系统自动通知写入顾客服务会话（ADR-07 门：会话非 closed），
  请求零身份字段（INV-5：body 携带身份别名即 400）。

## OA SSO

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-14 | `POST /api/internal/v1/oa/sso/exchange` | sso | `code` 一次性 |

一次性 code 原子交换登录态；code 重放返回失败（不存在「二次成功」）。
独立限流桶，不与业务读写互抢配额。

## 企业客服坐席 / Customer service seats

| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-33 | `GET /api/internal/v1/customer-service/seats` | read | — |
| INT-34 | `GET /api/internal/v1/customer-service/seats/{business_identity_id}` | read | — |
| INT-35 | `POST /api/internal/v1/customer-service/seats` | write | K |
| INT-36 | `PATCH /api/internal/v1/customer-service/seats/{business_identity_id}` | write | K |
| INT-37 | `POST /api/internal/v1/workspaces` | write | K |
| INT-38 | `PATCH /api/internal/v1/workspaces/{workspace_id}` | write | K |
| INT-39 | `DELETE /api/internal/v1/workspaces/{workspace_id}` | write | K |
| INT-65 | `POST /api/internal/v1/workspaces/{workspace_id}/members/governance` | write | K |

INT-65 仅接受绑定当前组织的 `ibs_` 签名。请求包含 `action` 与来源人员标识 `external_user_id`。支持纳入、暂停、移出和显式恢复，禁止修改工作区主 Owner。暂停和移出撤销工作区访问。显式恢复重验组织资格，只恢复工作区成员关系。


## 企业频道写管理（INT-40..42）

| ID | 方法与路径 | 归属边界 | 幂等 |
|---|---|---|---|
| INT-40 | POST /api/internal/v1/channels | workspace_id 指定的工作空间 | 必需 |
| INT-41 | PATCH /api/internal/v1/channels/{channel_id} | 频道所属工作空间 | 必需 |
| INT-42 | DELETE /api/internal/v1/channels/{channel_id} | 频道所属工作空间 | 必需 |

POST 必需 workspace_id、creator_user_id、name，可选 description、avatar。企业 Owner 或有效在册企业成员且是工作空间 Owner/Member 才可作为创建者；Guest、离职、停用账号被拒绝。不隐式增加企业或空间成员，不签发 Human 身份。频道始终是企业非公开频道（visibility=1、access_type=0、join_policy=1），复用现有管理频道配额。

PATCH 必需 expected_version，并至少修改 name/description/avatar 一项；DELETE 必需 expected_version，为 status=0 软归档。scope、workspace_id、creator_user_id、策略与未知字段拒绝；旧版本 409 version_conflict。GET 返回治理 version，旧用户/Admin 入口的资料与状态变更也受版本触发器保护，订阅计数变化不增加治理版本。归档保留历史消息、订阅及管理员关系。

资源变更、审计（actor_role/detail 经统一来源归因）以及幂等结果共用事务。资源实际归属仍为工作空间所在企业。重试必须复用同业务 key、方法、路径及相同规范化 JSON 内容；重放前验证当前凭证与业务归属，停用后拒绝。幂等键为 1..128 个可打印 ASCII 字符，有效期默认 24 小时且可配置，统一规则见 README §5。

English summary: Three channel write operations are implemented with HMAC authentication and Workspace business attribution, eligible Human creator membership, non-public visibility, quota, optimistic governance versions, atomic application audit and authorized idempotent replay. Soft archive preserves channel history and identity relations.

## 来源目录与 OA 入站 / Source directory and inbound login

| ID | 方法与路径（前缀 /api/internal/v1） | 限流 | 幂等 |
|---|---|---|---|
| INT-43 | POST /directory/sync | internal_write | K |
| INT-44 | POST /oa/login/tickets | internal_sso | 不要求；票据单次消费 |
| INT-45 | GET /directory/organizations | internal_read | — |
| INT-46 | GET /directory/departments | internal_read | — |
| INT-47 | GET /directory/persons | internal_read | — |
| INT-57 | POST /directory/persons/provision | internal_write | 必需 |
| INT-64 | GET /directory/department-admins | internal_read | — |

INT-43 可由 `ibs_` 签名请求追加 `department_admin_changes`。每项包含 `department_external_id`、`external_user_id` 和布尔值 `is_admin`。同键重放返回原回执，整批任撤与目录同步同事务。

INT-64 使用 `ibs_` 签名和 `X-IMBoy-Organization`，仅能核对本来源已映射的部门。必传 `external_department_id`，默认 `view=admins`，可切换 `view=audit`。游标绑定系统、组织、部门和视图。

INT-46/47 必传 external_organization_id；分页 page_size=1..100（默认 50）、cursor。
INT-46 可按 external_department_id/status 过滤；INT-47 可按 external_user_id、source_status、
membership_status、projection_status 精确过滤。未知或重复参数拒绝，游标绑定完整过滤条件。
读取只返回有效授权覆盖的已建立组织，不显示未引导配置，亦不要求目录写权限。
INT-57 仅 system（ibs_）域可用：按已同步 person 的 external_user_id 匹配手机号，命中同号历史账号则绑定、无账号则建号（随机不可登录初始密码），并自动投影企业/部门成员。手机号接受裸 `1XXXXXXXXXX` 或 `+861XXXXXXXXXX`，统一归一存 `+86` 规范形；已绑定账号再提交不同手机号不会修改账号或换绑。逐人结局：`linked`（新建/命中）、`link_required`（他源或未绑定账号，员工本人短信验证码登录后自动完成关联）、`not_synced`、`invalid`、`conflict`（mobile_mismatch/mobile_ambiguous/account_unavailable/identity_taken_in_source/person_unavailable/identity_conflict）。整批 ≤100 人单事务原子；崩溃零残留，同 Idempotency-Key 重试按空集全量重执行。不写 `organization.owner_id`、不写 `confirmed_owner_user_id`——Owner 恒 pending_claim。
字段、状态与双方向 OA 流程以 README 和 ../../paths/internal/v1/directory/ 的 schema 为准。

English: INT-43/44 are implemented source-sync and login-ticket operations. INT-45..47 add read-only
source reconciliation. Human login exchange/link/register remain outside the Internal credential surface.


| ID | 方法与路径 | 限流桶 | 幂等 |
|---|---|---|---|
| INT-48 | GET /directory/memberships | internal_read | — |
| INT-49 | PATCH /directory/memberships | internal_write | K |

INT-48 必传 external_organization_id、external_user_id，返回成员版本及离职阻塞计数。
INT-49 使用相同外部标识、status=active/suspended、expected_member_version；仅来源托管普通成员，
恢复必须匹配来源暂停标记。离职先暂停、人工交接，再由 INT-43 显式移除任职。详见 README 的 OA 企业与成员生命周期。


### 公告逐目标投递

| 编号 | 接口 | 限流 | 幂等 |
|---|---|---|---|
| INT-66 | `POST /api/internal/v1/announcements/{announcement_id}` | write | K |
| INT-67 | `GET /api/internal/v1/announcements/{announcement_id}` | read | — |

投递按组织、集成系统、业务 ID 和目标记录。相同正文重放成功结果，异体返回该目标冲突。失败目标可以单独重试，不影响已完成目标。状态查询仅返回当前来源和组织的结果。
