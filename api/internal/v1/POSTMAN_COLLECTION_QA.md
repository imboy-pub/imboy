# Internal API v1 Postman Collection — 内部 QA 记录

> 本文件供 IMBoy 维护者使用，不是发给 OA 对接方的操作手册。
> 对外使用说明见 [POSTMAN_COLLECTION_GUIDE.md](./POSTMAN_COLLECTION_GUIDE.md)。

## 1. 当前检查基线

| 项目 | 当前值 | 说明 |
|---|---:|---|
| Collection 请求项 | 65 | Postman Collection v2.1 |
| Internal 路径请求 | 62 | 61 个编号 INT 操作（INT-01..57、INT-64..67）+ 1 个 GI-31 |
| Human 伴随请求 | 3 | `/api/v1/oa/login/*`；使用 Human 侧认证，不使用 Internal HMAC |
| 缺失 URL | 0（静态检查） | 所有 65 个请求项均有 URL |
| Internal HMAC 预请求脚本 | 62/62（静态检查） | 所有 Internal 请求均配置预请求脚本 |
| `ibs_` 单域脚本 | 62/62（静态检查） | 仅接受 `ibs_`；强制 `directory_external_organization_id` 并签名 `X-Imboy-Organization`（旧 `ib_int_` 已退役） |
| 真实环境 HTTP 验证 | 见 run/main 证据 | 逐 op 真实 HTTP 由 R14 统一候选矩阵验收 |

## 2. 本轮已修复

### 2.1 请求 URL

此前缺少 URL 的 16 个请求项已按 OpenAPI path 真源补齐：

- 客服坐席：INT-33～36。
- Workspace 写管理：INT-37～39。
- 企业频道写管理：INT-40～42。
- 来源目录：INT-43、INT-45～49。

目录查询请求已带上必需的外部企业 ID 查询参数；INT-48 同时带外部人员 ID。游标参数仍由调用者在翻页时填入真实 `next_cursor`，不伪造 cursor。

### 2.2 `ibs_` 单域 HMAC

Internal 预请求脚本仅接受 `ibs_` 系统级凭证（旧 `ib_int_` 应用凭证已退役，internal 面按无效凭证拒绝，无兼容、无回退）：

| 凭证前缀 | 认证域 | `X-Imboy-Organization` |
|---|---|---|
| `ibs_` | Integration System Access Key | 必填 OA 来源侧外部企业 ID，来自 `directory_external_organization_id` |

脚本会拒绝缺失的系统外部企业 ID，不会将系统凭证请求静默签成空组织头。HMAC canonical 中的组织头原值与线上发送值一致。

INT-51～56、INT-64～67 及 GI-31 也已配置该预请求脚本。它们仍须以各自的 OpenAPI / 路由 / handler 合同为准，不能仅凭脚本存在就视为已验收。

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
3. 所有 `/api/internal/v1/*` 请求都必须带 `ibs_` HMAC 预请求脚本（脚本内不得出现 `ib_int_`）。
4. 三个 Human 侧伴随请求不得误用 Internal HMAC。
5. 目录同步请求必须具有外部企业 ID 变量及对应 Header / query / body 参数。

运行命令：

```bash
python3 -m unittest discover -s test/scripts -p 'test_api_*.py'
```

该测试只证明 Collection 结构和脚本内容符合静态约束，不会向真实服务发送请求，也不会证明 HMAC 签名一定与运行环境的凭证和绑定状态匹配。

## 4. 契约文档一致性（R13 已收敛）

- R04 起运行时 `enterprise_internal_signature` 对 `ib_int_` 接前缀但在认证层 fail-closed（`invalid_credential`，无回退）；Internal 面唯一凭证域 = `ibs_` 系统级凭证。
- OpenAPI 编辑真源 `api/openapi-internal.yaml` 的 security scheme 描述已同步为 `ibs_`；`api/openapi-internal.bundle.yaml` 与 `api/openapi.yaml` 由生成器（`python3 api/flatten_internal.py`、`python3 api/gen_aggregate.py`）再生并 `--check` 通过。
- 文档（README / endpoints / 本指南 / QA / manifest）已同步；历史回执（`test/api/internal-api-coverage/` 旧 RUN 记录与旧 ADR）按原貌保留。

## 5. 真实环境验收待办

| ID | 验收项 | 通过条件 | 状态 |
|---|---|---|---|
| QA-01 | 退役凭证拒绝 | 使用旧 `ib_int_` 凭证调用 INT-01 等 internal 端点得到 401 `invalid_credential`；错误签名/重放 nonce 被拒绝 | 待实测 |
| QA-02 | System Credential | 使用真实 `ibs_` 凭证及外部企业 ID 完成系统域请求；缺少组织头、错误外部企业 ID 被拒绝 | 待实测 |
| QA-03 | 首次建企 | INT-43 首次同步按可信来源策略 A 建立企业；重复同幂等请求不重复建企 | 待实测 |
| QA-04 | 目录读取 | INT-45～47 返回的组织、部门、人员和投影状态与 OA 测试数据一致 | 待实测 |
| QA-05 | 成员生命周期 | INT-48 检查、INT-49 暂停/恢复、INT-43 显式移除按预期工作；其他企业任职不受影响 | 待实测 |
| QA-06 | 其他 System 操作 | INT-51～56 按各自合同执行，含正向与权限负例 | 待实测 |
| QA-07 | GI-31 provisional | 只有在产品/协议决策明确启用后才单独验收；不得与 INT-44 混用 | 暂不作为正式验收 |

## 6. 维护规则

- 新增或修改 Postman 请求时，必须同步维护 URL、方法、请求体、变量和认证脚本。
- 新增 Internal 路径仅接受 `ibs_` 系统凭证；不得引入 `ib_int_` 兼容或回退路径。
- `ibs_` 的外部企业 ID 必须进入 `X-Imboy-Organization` 并参与 HMAC 签名；目录请求正文/query 中的外部企业 ID 也必须按端点合同保持一致。
- 任何请求若不能安全提供可运行示例，应明确标为 provisional / manual，不得伪装成完整 Postman 自动化请求。
- OpenAPI 是方法、路径、参数和 Schema 的合同真源；本 QA 文件记录集合执行载体的结构与实测状态，不反向定义 API 行为。
