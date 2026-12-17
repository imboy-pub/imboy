# IMBoy Internal API v1 — Postman 接口目录与使用指南

> 本文是 `IMBoy-Internal-API-v1.postman_collection.json` 的功能导航，面向 OA / 第三方系统开发人员。
> **按业务功能模块组织接口表**，帮助读者快速判断“某项业务操作应该调用哪个 API”。
> 它不替代字段级合同：请求参数、响应 Schema、错误码以 [OpenAPI 真源](../../openapi-internal.yaml)、
> [端点参考](./endpoints.md)和服务端实现为准。

## 1. 文档与集合

| 项目 | 说明 |
|---|---|
| Postman 集合 | [IMBoy-Internal-API-v1.postman_collection.json](./IMBoy-Internal-API-v1.postman_collection.json) |
| 集合格式 | Postman Collection v2.1 |
| API Base Path | `/api/internal/v1` |
| Base URL | 由部署方提供；集合中的 `http://127.0.0.1:9800` 仅为本地示例 |
| Internal API 认证 | 集成凭证 + HMAC-SHA256；不是 Bearer Token |
| 字段级合同 | [openapi-internal.yaml](../../openapi-internal.yaml) |
| 详细端点说明 | [endpoints.md](./endpoints.md) |

**认证面不要混用：**

- `/api/internal/v1/*`：Internal 集成 API，使用相应集成凭证和 HMAC 签名。
- `/api/v1/*`：Human 用户 API；集合中的 OA login exchange/link/register 是入站登录流程的 Human 侧伴随请求，不使用 Internal Credential。
- `/api/adm/*`：管理后台 API，使用 Admin 会话；不属于本 Postman Internal API 集合。

## 2. 按功能模块查找 API

### 2.0 资源 CRUD 能力矩阵

这张表用于判断 Internal API 对各资源实际支持哪些管理动作。这里的 Delete 包含显式移除或软归档，不等于物理删除。

| 资源 | Create | Read | Update | Delete / Archive |
|---|---|---|---|---|
| 企业组织 | INT-43（可信来源首次初始化） | INT-45 | INT-43（组织版本同步） | 不提供企业删除 API |
| 部门 | INT-43 | INT-46 | INT-43（部门版本同步） | INT-43（`status=removed` 显式移除） |
| 来源人员 | INT-43 | INT-47 | INT-43（来源人员版本同步） | INT-43（`source_status=removed`，来源账号退役语义） |
| 企业任职 | INT-43 | INT-47 / INT-48 | INT-49（暂停/恢复） | INT-43（`membership.status=removed`） |
| 外部身份映射 | INT-02 | INT-03 / INT-16 / INT-17 | 通过受控绑定流程 | INT-15（撤销映射） |
| 企业群组 | INT-04 | INT-18 / INT-26 | INT-19 | INT-21（解散） |
| 群成员 | INT-05 | INT-27 | INT-20（角色） | INT-06 |
| Workspace | INT-37 | INT-24 / INT-25 | INT-38 | INT-39（软归档） |
| 企业项目 | 不支持 | INT-28 / INT-29 | 不支持 | 不支持 |
| 企业频道 | INT-40 | INT-30 / INT-31 | INT-41 | INT-42（软归档） |
| 客服坐席 | INT-35 | INT-33 / INT-34 | INT-36 | 不物理删除；通过 `enabled=false` 停用 |

**三个容易混淆的状态：**

- 部门 `status=removed`：移除来源部门记录，不代表删除企业。
- 人员 `source_status=removed`：退役 OA 来源人员身份；与某一家企业的任职移除不同。
- 任职 `membership.status=removed`：只移除该员工在指定企业的任职；保留 IMBoy Human 账号及其他企业任职。

表格中的“操作”描述业务意图，不代表每个资源都提供完整 CRUD。**以接口实际支持的动作和说明为准**。路径均省略部署域名；除特别注明外，完整前缀为 `/api/internal/v1`。

### 2.1 应用信息与身份映射

| 操作 | API | 说明 |
|---|---|---|
| 查询当前应用 | INT-01 · `GET /application` | 读取当前凭证对应的应用名称、组织、认证方式和状态；建议作为首次连通性检查 |
| 绑定 OA 身份 | INT-02 · `PUT /identity-mappings` | 建立 OA 外部用户标识与 IMBoy Human 用户的映射 |
| 解析 OA 身份 | INT-03 · `POST /identity-mappings/resolve` | 批量将 OA 外部用户标识解析为已绑定的 IMBoy 用户 |
| 解绑 OA 身份 | INT-15 · `DELETE /identity-mappings` | 撤销外部身份映射；解绑后该映射不再可用于消息/群操作 |
| 查询已映射用户目录 | INT-16 · `POST /identity-mappings/directory` | 分页查询本组织已映射用户的元数据 |
| 查询可映射用户目录 | INT-17 · `POST /directory/users` | 分页查询可用于身份映射的用户目录元数据 |

### 2.2 企业组织、部门与来源人员目录

本组是**来源目录同步**，不是任意企业管理 CRUD。组织首次建立受平台管理员配置的可信来源、外部组织 ID、Owner 和首次建企策略约束。

| 操作 | API | 前置条件 | 说明 |
|---|---|---|---|
| 创建/初始化企业 | INT-43 · `POST /directory/sync` | 平台管理员已配置可信来源、外部企业 ID、Owner 和首次建企策略 | 首次同步时按可信来源配置初始化企业；OA 不能自行指定任意 Owner |
| 查询来源企业 | INT-45 · `GET /directory/organizations` | 系统凭证/应用凭证有效，来源配置当前有效 | 查询当前有效来源下已建立的企业；未 bootstrap 的来源不在列表中 |
| 创建/修改部门 | INT-43 · `POST /directory/sync` | 企业已建立；每个部门提供稳定外部 ID、父部门和递增版本 | 按外部部门稳定 ID 和部门版本增量同步 |
| 查询部门 | INT-46 · `GET /directory/departments` | 必须提供外部企业 ID，且该企业属于当前有效来源 | 按外部企业 ID 查询来源部门，可按外部部门 ID / 状态过滤 |
| 归档部门 | INT-43 · `POST /directory/sync` | 提交部门的更高版本及显式 `status=removed` | 不发送某部门不代表删除 |
| 同步/更新来源人员 | INT-43 · `POST /directory/sync` | 企业已建立；提供稳定外部人员 ID、来源版本和任职对象 | 按来源人员版本同步人员资料；来源人员状态与企业任职状态独立 |
| 查询来源人员 | INT-47 · `GET /directory/persons` | 必须指定外部企业 ID | 查询来源人员及身份绑定、成员投影状态 |
| 删除企业 | 无独立 API | — | 当前 Internal API 不提供目录同步直接删除企业的操作 |

### 2.3 企业成员与任职生命周期

这里的“企业成员”是**员工在某一家企业中的任职关系**，不是 IMBoy 全局用户账号，也不是 OA 身份映射。

| 操作 | API | 前置条件 | 说明 |
|---|---|---|---|
| 创建成员/任职 | INT-43 · `POST /directory/sync` | 企业已初始化；人员外部 ID、来源版本、任职版本均有效 | 同步来源人员及其在指定企业的任职关系 |
| 查询来源人员 | INT-47 · `GET /directory/persons` | 提供外部企业 ID | 查询人员来源状态、身份绑定状态和成员投影状态 |
| 检查企业任职 | INT-48 · `GET /directory/memberships` | 提供外部企业 ID 和外部人员 ID | 查询指定员工在指定企业的任职状态、版本和离职阻塞信息 |
| 暂停成员 | INT-49 · `PATCH /directory/memberships` | INT-48 检查通过；仅来源托管、已关联投影的普通成员 | 设置 `suspended`；须携带检查返回的成员版本 |
| 恢复成员 | INT-49 · `PATCH /directory/memberships` | 确认为本来源暂停，且版本未被人工修改 | 设置 `active`；使用新版本和新幂等键 |
| 移除企业任职 | INT-43 · `POST /directory/sync` | 完成业务交接；使用更高任职版本 | 显式设置 `membership.status=removed`；遗漏记录不会自动删除 |
| 删除 IMBoy 用户账号 | 不属于本组 API | — | 暂停/移除某企业任职不会删除 Human 账号，也不应影响其在其他企业的任职 |

**成员离职顺序：** 先 INT-48 检查 → 完成工作区、项目、群组、频道等业务交接 → 按业务需要 INT-49 暂停 → 最终通过 INT-43 显式移除任职。Owner/Admin 等特殊成员不能通过 INT-49 直接暂停。

### 2.3.1 中央 OA 目录同步流程

```mermaid
flowchart TD
    A["平台管理员配置可信来源"] --> B["中央 OA 发送 INT-43"]
    B --> C["首次初始化企业 + 来源绑定"]
    C --> D["同步部门、来源人员和企业任职"]
    D --> E["INT-45 查询企业"]
    D --> F["INT-46 查询部门"]
    D --> G["INT-47 查询人员"]
    E --> H["核对外部 ID、版本和投影状态"]
    F --> H
    G --> H
```

首次同步的关键约束：

- `X-Imboy-Organization` 必须是 OA 外部企业 ID，并参与 HMAC 签名。
- INT-43 正文中的 `organization.external_id` 必须与该请求头的外部企业 ID 一致。
- 首次建企是否允许、可信来源和 Human Owner 由平台管理员配置；OA 不能在请求中指定 Owner。
- INT-43 每批最多 100 个部门和 100 个人员；单批事务原子，不同批次之间不保证整体原子性。
- 未出现的部门/人员不会自动删除；部门、来源人员和企业任职必须分别显式表达移除状态。

**INT-43 请求示例**

```http
POST /api/internal/v1/directory/sync
Content-Type: application/json
X-Imboy-Credential: ibs_<locator>
X-Imboy-Organization: gz-oa-company-001
X-Imboy-Timestamp: <unix-seconds>
X-Imboy-Nonce: <single-use-random-value>
X-Imboy-Signature: sha256=<hmac-sha256>
Idempotency-Key: gz-directory-batch-001
```

```json
{
  "organization": {
    "external_id": "gz-oa-company-001",
    "name": "广州示例企业",
    "version": 1
  },
  "departments": [
    {
      "external_id": "dept-root",
      "parent_external_id": null,
      "name": "总部",
      "version": 1,
      "status": "active"
    },
    {
      "external_id": "dept-rd",
      "parent_external_id": "dept-root",
      "name": "研发部",
      "version": 1,
      "status": "active"
    }
  ],
  "persons": [
    {
      "external_user_id": "oa-employee-1001",
      "display_name": "测试员工",
      "source_status": "active",
      "source_version": 1,
      "membership": {
        "version": 1,
        "status": "active",
        "department_external_ids": ["dept-rd"]
      }
    }
  ]
}
```

成功响应为裸 JSON（不是 `{code,msg,payload}` 信封）：

```json
{
  "organization_id": 9100000000000000001,
  "synced": true
}
```

以上 ID 和人员数据均为合成示例。实际调用须使用真实可信来源标识、有效版本和新幂等键。

### 2.3.2 成员离职与恢复流程

```mermaid
flowchart TD
    A["OA 员工离职事件"] --> B["INT-48 检查指定企业任职"]
    B --> C{"can_suspend / blockers"}
    C -->|可暂停| D["完成工作区、项目、群组、频道交接"]
    C -->|有阻塞| E["先处理 blockers"]
    E --> B
    D --> F["INT-49 status=suspended"]
    F --> G["完成最终离职确认"]
    G --> H["INT-43 membership.status=removed"]
    H --> I["保留 IMBoy 账号及其他企业任职"]
```

**INT-48 检查请求示例**

```http
GET /api/internal/v1/directory/memberships?external_organization_id=gz-oa-company-001&external_user_id=oa-employee-1001
```

响应重点字段：

```json
{
  "external_user_id": "oa-employee-1001",
  "member_status": "active",
  "member_version": 7,
  "blocker_counts": {
    "owned_workspaces": 0,
    "owned_projects": 0,
    "unfinished_tasks": 0,
    "owned_groups": 0,
    "owned_channels": 0,
    "active_assignments": 0
  },
  "blockers": [],
  "can_suspend": true,
  "can_restore": false,
  "can_remove": true
}
```

**INT-49 暂停请求示例**

```http
PATCH /api/internal/v1/directory/memberships
Content-Type: application/json
X-Imboy-Organization: gz-oa-company-001
Idempotency-Key: placeholder
```

```json
{
  "external_organization_id": "gz-oa-company-001",
  "external_user_id": "oa-employee-1001",
  "status": "suspended",
  "expected_member_version": 7
}
```

恢复时将 `status` 改为 `active`，使用 INT-48/当前响应确认的最新版本及新的幂等键。Owner/Admin、人工暂停冲突或版本过期不能通过 INT-49 强行处理；收到 409 时重新 INT-48 检查，不要盲目重试。

INT-49 成功响应示例：

```json
{
  "external_user_id": "oa-employee-1001",
  "member_status": "suspended",
  "member_version": 8
}
```

若使用旧版本，服务端返回稳定错误信封，例如：

```json
{
  "error": {
    "code": "version_conflict",
    "message": "Resource version has changed"
  }
}
```

错误消息文案可能变化；集成逻辑应按稳定的 `error.code` 处理。

### 2.3.3 OA 双方向 SSO 流程

```mermaid
flowchart LR
    subgraph A["IMBoy → OA"]
      A1["Human JWT 获取一次性 code"] --> A2["OA 服务端调用 INT-14"]
      A2 --> A3["校验 state / redirect_uri / nonce"]
      A3 --> A4["建立 OA 自己的会话"]
    end
    subgraph B["OA → IMBoy"]
      B1["OA 认证员工并生成 PKCE challenge"] --> B2["INT-44 签发短时票据"]
      B2 --> B3["客户端 exchange"]
      B3 --> B4{"已关联？"}
      B4 -->|是| B5["登录原 IMBoy 账号"]
      B4 -->|否| B6["用户确认 link 或显式 register"]
    end
```

INT-14 与 INT-44 是两个方向不同的协议，不能互换。客户端的 `/api/v1/oa/login/*` 伴随请求使用 Human 认证，不使用 Internal Credential。


### 2.4 企业群组与群成员

| 操作 | API | 前置条件 | 说明 |
|---|---|---|---|
| 创建群组 | INT-04 · `POST /groups` | 初始成员必须是本组织已映射且有效的用户 | 创建企业群并设置初始成员 |
| 查询群组列表 | INT-26 · `GET /groups` | 当前凭证对目标业务组织有效 | 分页查询来源作用域内的企业群（仅 ibs_ 系统凭证：绑定组织全量 active workspace 内 scope=workspace 的群，R06 已删除显式授权依赖；item 含 status） |
| 查询群组详情 | INT-18 · `GET /groups/{group_id}` | 群必须属于当前绑定组织（目标一致性校验；R06 已删除显式授权依赖，跨组织与不存在同响应 404） | 读取群资料等元数据（含 status 键） |
| 修改群资料 | INT-19 · `PATCH /groups/{group_id}` | 群归属校验通过；提供允许修改的字段 | 修改群标题、介绍等允许字段 |
| 解散群组 | INT-21 · `DELETE /groups/{group_id}` | 确认目标群及业务影响；必须幂等 | 解散企业群，属于破坏性操作 |
| 添加群成员 | INT-05 · `PUT /groups/{group_id}/members` | 成员必须是本组织已映射且有效的用户 | 将已映射且有效的企业用户加入群组 |
| 查询群成员 | INT-27 · `GET /groups/{group_id}/members` | 群必须属于当前绑定组织（目标一致性校验；R06 已删除显式授权依赖） | 分页查询指定群成员 |
| 移除群成员 | INT-06 · `DELETE /groups/{group_id}/members` | 成员标识必须属于目标群及本组织 | 从指定群移除成员 |
| 修改群成员角色 | INT-20 · `PUT /groups/{group_id}/members/roles` | 成员必须有效；群主角色不可修改 | 设置普通成员、嘉宾、管理员或副群主角色 |

### 2.5 Workspace（工作空间）

| 操作 | API | 前置条件 | 说明 |
|---|---|---|---|
| 查询 Workspace 列表 | INT-24 · `GET /workspaces` | 当前凭证业务归属有效 | 分页查询当前业务归属下可见的工作空间 |
| 查询 Workspace 详情 | INT-25 · `GET /workspaces/{workspace_id}` | 目标 ID 必须属于当前业务组织 | 查询指定工作空间 |
| 创建 Workspace | INT-37 · `POST /workspaces` | `owner_user_id` 必须是本企业有效 Owner/Admin | 创建工作空间并指定本企业 Owner/Admin |
| 修改 Workspace | INT-38 · `PATCH /workspaces/{workspace_id}` | 提供详情返回的最新 `expected_version` | 按版本修改允许字段 |
| 归档 Workspace | INT-39 · `DELETE /workspaces/{workspace_id}` | 提供最新版本；默认 Workspace 还须指定同企业有效替代项 | 软归档并保留历史资料 |

### 2.6 企业项目（只读）

| 操作 | API | 说明 |
|---|---|---|
| 查询项目列表 | INT-28 · `GET /projects` | 分页查询已授权 Workspace 下的企业项目 |
| 查询项目详情 | INT-29 · `GET /projects/{project_id}` | 查询指定企业项目 |
| 创建/修改/删除项目 | 当前无 API | Internal API v1 目前只提供企业项目读取能力 |

### 2.7 企业频道

| 操作 | API | 前置条件 | 说明 |
|---|---|---|---|
| 查询频道列表 | INT-30 · `GET /channels` | 指定有效 Workspace；只返回启用中的 Workspace 频道 | 不包含个人频道 |
| 查询频道详情 | INT-31 · `GET /channels/{channel_id}` | 频道必须属于当前业务组织且处于启用状态 | 查询指定企业频道 |
| 创建频道 | INT-40 · `POST /channels` | 创建者须为有效企业成员及 Workspace Owner/Member；Guest 不可创建 | 在指定 Workspace 创建企业非公开频道 |
| 修改频道 | INT-41 · `PATCH /channels/{channel_id}` | 携带最新 `expected_version`；只能修改允许的资料字段 | 修改频道资料 |
| 归档频道 | INT-42 · `DELETE /channels/{channel_id}` | 携带最新 `expected_version`；须确认业务交接 | 软归档并保留历史消息、订阅和管理关系 |

### 2.8 企业消息与好友申请

| 操作 | API | 说明 |
|---|---|---|
| 发送单聊消息 | INT-09 · `POST /messages/direct` | 支持以应用身份发送，或以有效 Human 身份代发 |
| 发送群聊消息 | INT-10 · `POST /groups/{group_id}/messages` | 向企业群发送企业托管消息 |
| 发送频道消息 | INT-50 · `POST /channels/{channel_id}/messages` | 向有效 Workspace 企业频道发送消息 |
| 发起好友申请 | INT-11 · `POST /friend-requests` | 仅能以 human 形态代同组织已映射用户发起；平台不自动通过 |
| 自动通过/删除好友 | 当前无 API | 不提供自动通过、删除好友或批量加好友能力 |

企业托管消息固定非端到端加密。发送请求须显式声明 `sender_mode=application` 或 `sender_mode=human`；human 模式必须对应本组织已映射、已启用的成员。

### 2.9 企业文件

| 操作 | API | 说明 |
|---|---|---|
| 获取上传预签名 | INT-07 · `POST /files/presign` | 请求对象存储上传能力 |
| 确认文件入库 | INT-08 · `POST /files/confirm` | 上传完成后确认文件并取得可引用标识 |
| 文件治理 | INT-22 · `POST /files/governance` | 执行文件生命周期或元数据治理动作 |

### 2.10 Webhook 出站回调

| 操作 | API | 说明 |
|---|---|---|
| 登记/更新 Webhook | INT-12 · `PUT /webhook` | 配置接收 URL、事件订阅及签名密钥轮换 |
| 查询投递记录 | INT-23 · `GET /webhook/deliveries` | 通过签名 cursor 分页查询投递元数据 |
| 重放失败投递 | INT-13 · `POST /webhook/deliveries/{delivery_id}/replay` | 按投递 ID 请求重放 |
| 测试回调 | INT-32 · `POST /webhook/test-delivery` | 发送合成 `webhook.ping` 验证回调链路；不代表真实业务事件已送达 |

### 2.11 OA 单点登录（SSO）

| 操作 | API | 认证/调用方 | 说明 |
|---|---|---|---|
| IMBoy → OA：交换一次性 code | INT-14 · `POST /oa/sso/exchange` | Internal Credential | OA 服务端用应用凭证交换 Human 客户端签发的一次性 code |
| OA → IMBoy：签发登录票据 | INT-44 · `POST /oa/login/tickets` | Internal Credential | OA 后端提交外部人员身份和 PKCE challenge，签发短时单次票据 |
| OA → IMBoy：登录交换 | `POST /api/v1/oa/login/exchange` | Human 客户端 | 集合中的 Human 侧伴随请求，不属于 Internal API |
| OA → IMBoy：关联账号 | `POST /api/v1/oa/login/link` | 已登录 Human | 用户确认将 OA 身份关联到当前 IMBoy 账号 |
| OA → IMBoy：显式注册 | `POST /api/v1/oa/login/register` | Human 客户端 | 用户明确确认新建账号；不是静默自动合并 |

集合中另有 GI-31 provisional 请求示例。它不是 INT-44 的别名；使用前必须核对当前 OpenAPI、路由和对应版本合同。

### 2.12 企业客服坐席

| 操作 | API | 说明 |
|---|---|---|
| 查询坐席列表 | INT-33 · `GET /customer-service/seats` | 分页查询企业坐席配置 |
| 查询坐席详情 | INT-34 · `GET /customer-service/seats/{business_identity_id}` | 查询指定业务身份的坐席配置 |
| 创建坐席 | INT-35 · `POST /customer-service/seats` | 为本企业有效客服业务身份开通坐席 |
| 修改坐席 | INT-36 · `PATCH /customer-service/seats/{business_identity_id}` | 按版本调整 enabled / max_concurrent；停用使用 enabled=false，不删除历史 |

### 2.13 系统集成（ibs_ 密钥域）

| 操作 | API | 说明 |
|---|---|---|
| 绑定回执重放 | INT-51 · `POST /integration/bindings` | 系统绑定 intake 的幂等重放面 |
| 配置系统 Webhook | INT-52 · `PUT /integration/webhook` | 系统自服务 upsert；secret_once 仅首建/rotate 时返回一次 |
| 查询系统投递 | INT-53 · `GET /integration/webhook/deliveries` | CURSOR-V2 分页查询投递元数据，不返回 payload |
| 重放系统投递 | INT-54 · `POST /integration/webhook/deliveries/{delivery_id}/replay` | 重放系统级失败投递 |
| 测试系统 Webhook | INT-55 · `POST /integration/webhook/test-delivery` | 发送合成 webhook.ping 测试投递 |
| 会话自动通知 | INT-56 · `POST /conversations/{conversation_id}/notifications` | 受开放客服会话安全门约束；无开放会话返回 cs_session_required 且零副作用 |

> 系统集成请求使用的凭证域和签名要求必须以对应接口合同为准。当前 Postman 集合中的 INT-51～56 尚未配齐可直接运行的通用签名脚本，不能仅凭路径表判断可直接发送。

## 3. 导入 Postman 与环境变量

1. 在 Postman 选择 **Import**，导入上方 JSON Collection。
2. 创建仅本机使用的 Environment；不要将真实凭证写入共享 Collection 或提交到 Git。
3. 配置常用变量：

| 变量 | 用途 |
|---|---|
| `base_url` | IMBoy 部署地址，不包含 `/api/internal/v1` |
| `credential` | 平台签发的完整集成凭证；仅存于服务端或私有 Environment |
| `idempotency_key` | 写请求幂等键；同一业务操作重试复用，新操作使用新 key |
| `target_organization_id` | 可选业务目标组织 ID；不是租户或权限范围 |
| `group_id`、`workspace_id`、`project_id`、`channel_id` | 对应资源请求的真实平台 ID |
| `delivery_id` | Webhook 投递查询/重放使用 |
| `directory_external_organization_id` | OA 来源侧稳定企业 ID |
| `directory_external_user_id` | OA 来源侧稳定人员 ID |
| `directory_idempotency_key` | 目录批次幂等键 |
| `directory_member_version` | 使用 INT-48 返回的真实成员版本，不使用示例占位值 |

集合中的域名、ID、外部企业/人员标识和版本值均为合成示例。正式联调前必须替换为当前测试环境中真实存在且属于当前可信来源的数据。

## 4. 调用约定速查

| 项目 | 规则 |
|---|---|
| 签名 | Internal 请求使用 HMAC-SHA256；签名覆盖方法、原始 path/query、Content-Type、幂等键、正文摘要、时间戳和 nonce |
| Nonce | 每次请求生成新 nonce；不能重用 |
| 幂等 | 端点标记为 required 时必须提供 `Idempotency-Key`；同一业务重试保持相同 key、方法、路径和规范化正文 |
| 分页 | 使用 `page_size` 与不透明签名 `cursor`；不要自行构造 cursor |
| 资源归属 | 平台仍校验应用、凭证、来源、组织、Workspace 和成员的实时归属 |
| 64 位 ID | 按 int64 无损处理；JavaScript 不要用普通 Number 保存可能超过安全整数范围的 ID |
| 凭证保护 | 完整凭证含 secret，不放入浏览器、Flutter 客户端、日志、截图或公共仓库 |

**凭证注意：** Internal API 仅接受 `ibs_` 系统级凭证（旧 `ib_int_` 应用凭证已退役，internal 面按无效凭证拒绝，无兼容、无回退）。Postman 预请求脚本按 `ibs_` 凭证生成 HMAC，并强制从 `directory_external_organization_id` 读取并签名 `X-Imboy-Organization`；业务授权仍由调用方与目标绑定决定，不能只因签名成功就认为业务授权通过。

## 5. Postman 集合状态与验收边界

当前集合已补齐请求 URL，并为 62 个 Internal 路径请求配置 `ibs_` HMAC 预请求脚本；脚本强制从 `directory_external_organization_id` 读取并签名 `X-Imboy-Organization`。集合含 61 个编号 INT 操作（INT-01..57、INT-64..67）、1 个 GI-31 和 3 个 Human 侧伴随请求。

这代表集合结构和脚本已完成静态修复，不代表已使用真实广州系统凭证对所有端点完成 HTTP 实测。当前真实请求、权限负例和环境联调证据由内部 [Postman QA 记录](./POSTMAN_COLLECTION_QA.md) 跟踪；对外联调前，应先用 INT-01 或对应系统自服务端点验证实际环境的凭证、来源绑定和网络配置。GI-31 仍为 provisional，不应与已冻结的 INT-44 入站票据流程混用。

## 6. 相关文档

- [README.md](./README.md)：认证、业务边界、错误模型、Webhook、SSO 和企业成员生命周期规则。
- [endpoints.md](./endpoints.md)：完整端点参考，含限流、幂等和行为说明。
- [OpenAPI 真源](../../openapi-internal.yaml)：机器可读字段级请求/响应合同。
- [OpenAPI Bundle](../../openapi-internal.bundle.yaml)：可导入 Apifox / Postman / 代码生成工具的单文件合同。
- [Postman Collection](./IMBoy-Internal-API-v1.postman_collection.json)：请求示例集合。

## 7. 文档组织说明

本指南采用 API 参考文档常见的**按资源/业务模块分组、每个操作一行**的组织方式：先用目录和摘要表定位资源，再通过独立 OpenAPI Schema / 端点参考查看字段、请求体、响应和错误细节。它刻意不把全部 JSON Schema 填进总表，以免接口数量增长后目录难以扫描。

此组织方式与资源导向的 API 设计和常见 API Reference 结构一致；具体可参考 [Microsoft Azure API Design：按资源组织 API](https://learn.microsoft.com/azure/architecture/best-practices/api-design#organize-the-api-around-resources)、[Twilio Studio REST API resources](https://www.twilio.com/docs/studio/rest-api)。
