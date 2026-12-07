# IMBoy Internal API v1 — Postman 集合使用指南

> 本文专门说明 `IMBoy-Internal-API-v1.postman_collection.json` 的目录结构、变量、接口用途和联调顺序。
> 它是 Postman 集合的导航与使用说明，不替代字段级 API 合同；请求/响应字段以
> [OpenAPI 真源](../../openapi-internal.yaml)、[端点参考](./endpoints.md)及实际 Handler 为准。

## 1. 文件与适用范围

| 项目 | 内容 |
|---|---|
| 集合名称 | `IMBoy Internal API v1` |
| 文件 | [IMBoy-Internal-API-v1.postman_collection.json](./IMBoy-Internal-API-v1.postman_collection.json) |
| 格式 | Postman Collection v2.1 |
| Base URL | 由 IMBoy 部署方提供；集合默认值 `http://127.0.0.1:9800` 仅为本地示例 |
| 主要认证 | Internal API 使用 HMAC-SHA256；不是 Bearer Token |
| 主要用途 | OA/第三方系统联调：目录同步、身份映射、群组、消息、Webhook、SSO 等 |

集合里同时包含两类请求，不能混为一谈：

- `/api/internal/v1/*`：Internal 集成接口，使用对应集成凭证和 HMAC 签名。
- `/api/v1/*`：少量 Human 用户侧伴随请求，使用 Human JWT 或客户端流程，不使用 Internal Credential。

## 2. Postman 文件夹导航

以下按集合当前文件夹组织说明。接口字段和完整约束请点击对应的 [端点参考](./endpoints.md)。

| Postman 文件夹 | 接口 / 能力 | 用途 |
|---|---|---|
| OA 入站登录 | INT-44；另含 OA login exchange/link/register（Human 侧） | OA 后端提交身份断言取得一次性票据；客户端再完成登录、关联或明确新建 |
| 应用与凭证 | INT-01 | 读取当前集成应用信息，适合首次连通性检查 |
| 外部身份映射 | INT-02、03、15、16、17 | 绑定、解析、解绑 OA 外部用户与 IMBoy 用户；查询可映射目录 |
| 企业群组 | INT-04、05、06、18、19、20、21、26、27 | 建群、增删群成员、读写群资料、设置成员角色、解散群、查询群和群成员 |
| Workspace（只读） | INT-24、25 | 查询工作空间列表和详情 |
| 企业项目（只读） | INT-28、29 | 查询企业项目列表和详情 |
| 企业频道（只读） | INT-30、31 | 查询 Workspace 企业频道列表和详情 |
| 企业文件（两段式直传） | INT-07、08、22 | 获取上传预签名、确认文件入库、执行文件治理动作 |
| 消息 | INT-09、10、50 | 企业单聊、群聊和频道消息发送 |
| 好友申请 | INT-11 | 代已映射 Human 发起好友申请；平台不自动通过 |
| Webhook（出站回调） | INT-12、13、23、32 | 配置回调、查询投递、重放失败投递、测试回调链路 |
| OA SSO（一次性 code 交换） | INT-14；另含 GI-31 provisional | IMBoy 用户免登 OA 的 code 交换；GI-31 为独立的入站签票草案/接口 |
| 企业客服坐席 | INT-33～36 | 查询、创建和调整企业客服坐席配置 |
| 工作空间写管理 | INT-37～39 | 创建、修改和软归档 Workspace |
| 企业频道写管理 | INT-40～42（集合中显示为 Channel Create/Update/Archive） | 创建、修改和软归档企业频道 |
| 来源目录同步与核对 / Source directory | INT-43、45～49 | 同步组织/部门/人员及任职；核对目录和成员状态；检查离职、暂停或恢复成员 |
| 系统集成（ibs_ 密钥域） | INT-51～56 | 系统级绑定回执、Webhook 自服务、投递管理和会话自动通知 |

### 与广州 OA 对接最相关的接口

| 业务操作 | API | HTTP 方法与路径 | 说明 |
|---|---|---|---|
| 首次同步/创建企业 | INT-43 | `POST /api/internal/v1/directory/sync` | 按可信来源配置初始化企业，并同步部门、人员和任职 |
| 查询来源企业 | INT-45 | `GET /api/internal/v1/directory/organizations` | 查询当前来源已建立的企业 |
| 查询部门 | INT-46 | `GET /api/internal/v1/directory/departments` | 必须指定外部企业 ID |
| 查询来源人员 | INT-47 | `GET /api/internal/v1/directory/persons` | 查询来源人员及身份映射/投影状态 |
| 检查企业任职 | INT-48 | `GET /api/internal/v1/directory/memberships` | 查询指定外部员工在指定企业的任职状态和版本 |
| 暂停/恢复任职 | INT-49 | `PATCH /api/internal/v1/directory/memberships` | 只允许来源托管的普通成员按版本暂停或恢复 |
| 显式移除任职 | INT-43 | `POST /api/internal/v1/directory/sync` | 在同步正文中显式设置 `membership.status=removed`；遗漏记录不会自动删除 |

**目录同步不是任意 CRUD。** INT-43 是批量增量同步入口；INT-45～47 是只读核对；INT-48 是成员状态预检查；INT-49 是受限的暂停/恢复。企业删除没有独立 Internal API。部门归档需按同步合同显式表达，不能通过不再发送该部门来推断删除。

INT-43 每批最多 100 个部门和 100 个人员，单批次事务原子提交；不同批次之间不保证整体原子性。组织、来源人员和企业任职有各自的外部稳定 ID / 版本语义，不能用名称匹配或盲目覆盖版本。

## 3. 导入与环境变量

1. 在 Postman 选择 **Import**，导入本目录的 `IMBoy-Internal-API-v1.postman_collection.json`。
2. 建立一个仅本机使用的 Environment，不要把真实凭证写进共享 Collection 或提交到 Git。
3. 设置以下变量：

| 变量 | 必填 | 用途 |
|---|---:|---|
| `base_url` | 是 | IMBoy 部署地址，例如 `https://im.example.com`；不要在末尾额外拼接 API 路径 |
| `credential` | 是（Internal 请求） | 平台签发的完整凭证；secret 只保存在 OA 服务端/私有 Postman Environment |
| `idempotency_key` | 写请求 | 同一业务操作重试时复用同一个 key；新业务操作使用新 key |
| `target_organization_id` | 按需 | 可选业务目标组织 ID；留空由平台按凭证业务归属定位 |
| `group_id` | 按需 | 群组请求的目标群 ID |
| `workspace_id` | 按需 | Workspace / 项目 / 频道请求使用的工作空间 ID |
| `project_id` | 按需 | 项目详情请求使用 |
| `channel_id` | 按需 | 频道请求使用 |
| `delivery_id` | 按需 | Webhook 投递查询/重放使用 |
| `business_identity_id`、`seat_version` | 按需 | 客服坐席查询/修改使用 |
| `directory_external_organization_id` | 目录同步 | OA 来源侧稳定企业 ID |
| `directory_external_user_id` | 目录核对 | OA 来源侧稳定人员 ID |
| `directory_idempotency_key` | 目录同步 | 目录批次幂等键；相同批次重试时保持不变 |
| `directory_member_version` | 成员状态修改 | 填写 INT-48 返回的当前成员版本，不要使用示例占位值 |
| `oa_application_key`、`oa_code_verifier`、`oa_code_challenge`、`oa_did` 等 | OA 入站登录 | 仅用于对应 PKCE/票据流程；按请求说明生成和填写 |

集合中的 ID、域名、外部企业/人员标识和版本值均为合成示例。正式联调前必须替换为测试环境中真实存在且属于当前可信来源的数据。

## 4. 推荐联调顺序

### A. 普通 Internal API 连通性

| 顺序 | 请求 | 预期目的 |
|---:|---|---|
| 1 | INT-01 读取应用信息 | 确认 Base URL、凭证和 HMAC 基础链路 |
| 2 | INT-45 查询来源企业 | 确认当前来源授权和企业范围 |
| 3 | INT-46 / INT-47 查询部门和人员 | 核对目录投影状态 |
| 4 | 按业务需要调用身份映射、群组、消息等接口 | 进入具体业务联调 |

### B. 广州中央 OA 目录同步

| 顺序 | 请求 | 验收重点 |
|---:|---|---|
| 1 | 平台管理员预先配置可信来源 | 绑定广州系统身份、外部企业 ID、授权有效期和首次建企策略 |
| 2 | INT-43 首次同步企业、部门、人员及任职 | 新企业是否按已确认策略初始化；重复提交不得重复建企 |
| 3 | INT-45 查询企业 | 返回广州来源已建立的企业 |
| 4 | INT-46 查询部门 | 外部部门 ID、父子关系和状态一致 |
| 5 | INT-47 查询人员 | 外部人员 ID、映射状态、投影状态符合预期 |
| 6 | INT-48 检查某员工在某企业的任职 | 记录 `member_version` 和离职阻塞信息 |
| 7 | INT-49 暂停/恢复，或 INT-43 显式移除任职 | 验证只影响目标企业任职，不误伤其他企业关系 |

离职建议先 INT-48 检查，再完成工作区/项目/群组/频道等业务交接，之后按合同暂停或显式移除任职。Owner/Admin 等特殊成员不属于 INT-49 可直接暂停的普通成员范围。

## 5. HMAC、幂等和敏感数据

- Internal API 使用 HMAC-SHA256；签名覆盖 HTTP 方法、原始路径/query、Content-Type、Idempotency-Key、正文 SHA-256、时间戳和 nonce。
- 每次请求必须生成新时间戳、nonce 和签名；nonce 不能重用。
- 写请求若端点标记为幂等必需，必须提供 `Idempotency-Key`。同一业务操作重试复用 key 和相同业务正文；不要把新操作复用旧 key。
- 完整 Credential 含 secret。不要放入浏览器、Flutter 客户端、共享 Collection、截图、日志或提交记录。
- `/api/internal/v1/*`、`/api/v1/*` 和 Admin `/api/adm/*` 是不同 API 面；不能混用认证方式。
- 64 位 ID / version 必须无损处理；不要在 JavaScript 中用可能丢精度的普通 Number 保存大整数。

## 6. 当前集合的使用限制（导入前必读）

本指南按仓库当前 Collection 文件核对。**目前集合还不能视为所有请求均可直接运行的完整联调包**，发现以下可核实问题：

1. 当前集合共 60 个请求项：其中 41 个请求具有完整的 `/api/internal/v1/*` URL，3 个是 `/api/v1/*` Human 伴随请求；另有 16 个请求项缺少 URL（客服坐席 4、Workspace 写管理 3、频道写管理 3、来源目录 6）。这些请求需先补齐 URL，不能直接发送。
2. 现有带 HMAC 的 Postman 预请求脚本把凭证格式校验写死为 `ib_int_...`。广州中央系统目录同步使用的系统凭证属于 `ibs_...` 凭证域，当前集合脚本不能据此直接完成系统凭证请求；需要先修正签名脚本，按请求所属凭证域处理，不能简单把凭证字符串改成另一前缀。
3. `系统集成（ibs_ 密钥域）` 文件夹中的 INT-51～56 请求当前未附通用 HMAC 预请求脚本。完成凭证域脚本修正前，不应把该文件夹当成可直接运行的示例。
4. 集合内还包含 GI-31 provisional 示例；它不等同于已冻结的普通目录同步流程。是否使用应以当前 OpenAPI、后端路由和对应版本合同为准。

因此，**广州首轮联调应以 INT-43～49 的字段级合同和后端实际实现为准**；本集合适合做请求目录和示例载体，但在上述缺口修复并实跑前，不要把“Postman 请求能点发送”当作接口已验收。

## 7. 相关文档

- [Internal API README](./README.md)：认证、业务边界、错误模型、Webhook、SSO 和生命周期规则。
- [端点参考 endpoints.md](./endpoints.md)：按 API ID 查找方法、路径、限流、幂等和行为。
- [OpenAPI 真源](../../openapi-internal.yaml)：机器可读字段级合同。
- [OpenAPI Bundle](../../openapi-internal.bundle.yaml)：导入 Apifox / Postman / 代码生成工具的单文件合同。
- [Postman Collection](./IMBoy-Internal-API-v1.postman_collection.json)：请求示例集合。
