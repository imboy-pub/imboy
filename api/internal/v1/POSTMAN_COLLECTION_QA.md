# Internal API v1 Postman Collection — 内部 QA 记录

> 本文件供 IMBoy 维护者使用，不是发给 OA 对接方的操作手册。
> 对外使用说明见 [POSTMAN_COLLECTION_GUIDE.md](./POSTMAN_COLLECTION_GUIDE.md)。

## 1. 当前检查基线

| 项目 | 当前值 | 说明 |
|---|---:|---|
| Collection 请求项 | 60 | Postman Collection v2.1 |
| Internal 路径请求 | 58 | 57 个编号 INT 操作 + 1 个 provisional GI-31 |
| Human 伴随请求 | 3 | `/api/v1/oa/login/*`；使用 Human 侧认证，不使用 Internal HMAC |
| 缺失 URL | 0（静态检查） | 所有 60 个请求项均有 URL；此前缺失的 16 项已补齐 |
| Internal HMAC 预请求脚本 | 57/57（静态检查） | 所有 Internal 请求均配置预请求脚本 |
| 双凭证域脚本 | 57/57（静态检查） | 接受 `ib_int_` 和 `ibs_`，按前缀选择组织头语义 |
| 真实环境 HTTP 验证 | 未完成 | 需要有效测试环境、凭证、可信来源和业务资源 |

## 2. 本轮已修复

### 2.1 请求 URL

此前缺少 URL 的 16 个请求项已按 OpenAPI path 真源补齐：

- 客服坐席：INT-33～36。
- Workspace 写管理：INT-37～39。
- 企业频道写管理：INT-40～42。
- 来源目录：INT-43、INT-45～49。

目录查询请求已带上必需的外部企业 ID 查询参数；INT-48 同时带外部人员 ID。游标参数仍由调用者在翻页时填入真实 `next_cursor`，不伪造 cursor。

### 2.2 双凭证域 HMAC

Internal 预请求脚本现在共用同一套 HMAC-SHA256 规范化和签名逻辑，并按凭证前缀区分：

| 凭证前缀 | 认证域 | `X-Imboy-Organization` |
|---|---|---|
| `ib_int_` | Application Credential | 可选内部业务组织 ID；留空按应用凭证规则定位 |
| `ibs_` | Integration System Access Key | 必填 OA 来源侧外部企业 ID，来自 `directory_external_organization_id` |

脚本会拒绝缺失的系统外部企业 ID，不会将系统凭证请求静默签成空组织头。HMAC canonical 中的组织头原值与线上发送值一致。

INT-51～56 及 provisional GI-31 也已配置该预请求脚本。它们仍须以各自的 OpenAPI / 路由 / handler 合同为准，不能仅凭脚本存在就视为已验收。

### 2.3 示例变量

以下变量的默认值已改为可解析的合成数字，避免 JSON 请求体中的未替换变量导致 JSON 语法错误：

- `owner_user_id`
- `creator_user_id`
- `replacement_workspace_id`
- `directory_member_version`
- `conversation_id`

这些值只用于合成示例。真实联调必须替换为当前环境中真实存在、且符合组织/工作空间/成员归属约束的 ID 和版本。

## 3. 自动化结构守卫

新增测试：

`test/scripts/imboy/test_api_internal_postman_collection.py`

覆盖：

1. 每个 Postman 请求项都必须有非空 URL；本轮补齐的 16 个 URL 必须与预期方法和路径一致。
2. 所有 raw JSON 请求体在 Postman 变量替换后仍须能解析为合法 JSON。
3. 所有 `/api/internal/v1/*` 请求都必须带双凭证域 HMAC 预请求脚本。
4. 三个 Human 侧伴随请求不得误用 Internal HMAC。
5. 目录同步请求必须具有外部企业 ID 变量及对应 Header / query / body 参数。

运行命令：

```bash
python3 -m unittest discover -s test/scripts -p 'test_api_*.py'
```

该测试只证明 Collection 结构和脚本内容符合静态约束，不会向真实服务发送请求，也不会证明 HMAC 签名一定与运行环境的凭证和绑定状态匹配。

## 4. 契约文档待跟进差异

- 运行时 `enterprise_internal_signature` 明确支持 `ib_int_`（Application）与 `ibs_`（Integration System）双前缀分派；但当前 OpenAPI 共享 security scheme 的描述仍只写 `ib_int_`。README 已解释两种凭证域，Postman 脚本也已支持双域。
- `api/openapi-internal.bundle.yaml` 与 `api/openapi.yaml` 是生成文件，不应手工编辑。应在可运行完整仓库生成器的环境中更新 `api/openapi-internal.yaml` security scheme 描述，然后运行 `python3 api/flatten_internal.py`、`python3 api/gen_aggregate.py` 及对应 `--check`，确保 source 与生成产物一致。
- 在生成器更新合并前，集成方应以 README §3～4 和本指南的凭证域说明为准，不要从共享 OpenAPI security scheme 的示例前缀推断系统凭证不受支持。

## 5. 真实环境验收待办

| ID | 验收项 | 通过条件 | 状态 |
|---|---|---|---|
| QA-01 | Application Credential | 使用真实 `ib_int_` 凭证成功调用 INT-01；错误签名/重放 nonce 被拒绝 | 待实测 |
| QA-02 | System Credential | 使用真实 `ibs_` 凭证及外部企业 ID 完成系统域请求；缺少组织头、错误外部企业 ID 被拒绝 | 待实测 |
| QA-03 | 首次建企 | INT-43 首次同步按可信来源策略 A 建立企业；重复同幂等请求不重复建企 | 待实测 |
| QA-04 | 目录读取 | INT-45～47 返回的组织、部门、人员和投影状态与 OA 测试数据一致 | 待实测 |
| QA-05 | 成员生命周期 | INT-48 检查、INT-49 暂停/恢复、INT-43 显式移除按预期工作；其他企业任职不受影响 | 待实测 |
| QA-06 | 其他 System 操作 | INT-51～56 按各自合同执行，含正向与权限负例 | 待实测 |
| QA-07 | GI-31 provisional | 只有在产品/协议决策明确启用后才单独验收；不得与 INT-44 混用 | 暂不作为正式验收 |

## 6. 维护规则

- 新增或修改 Postman 请求时，必须同步维护 URL、方法、请求体、变量和认证脚本。
- 新增 Internal 路径必须使用正确的凭证域；不能只把 `ib_int_` 文本替换成 `ibs_`。
- `ibs_` 的外部企业 ID 必须进入 `X-Imboy-Organization` 并参与 HMAC 签名；目录请求正文/query 中的外部企业 ID 也必须按端点合同保持一致。
- 任何请求若不能安全提供可运行示例，应明确标为 provisional / manual，不得伪装成完整 Postman 自动化请求。
- OpenAPI 是方法、路径、参数和 Schema 的合同真源；本 QA 文件记录集合执行载体的结构与实测状态，不反向定义 API 行为。
