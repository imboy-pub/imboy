# INVENTORY — Internal API 全量盘点（RUN intapi-cov-20261208T1250Z）

> 基线：imboy @ cc76d61e4（+本 RUN 台账提交）。所有计数来自最新代码，非历史统计。

## 1. 数量真值（三方核对一致）

| 来源 | 计数 | 证据 |
|---|---|---|
| `api/internal/v1/manifest.yaml` | 57 内部 op（+1 人类面 HUMAN-SSO-01） | grep id 计数 58−1 |
| `src/api/enterprise_internal_routes.erl:routes/0`（beam 直读） | 57 | /tmp 导出 57 行 |
| `api/openapi-internal.bundle.yaml` | 42 path / 57 operationId | grep 计数 |
| `src/imboy_router.erl` 接线块 | 42 cowboy path，0 条 WIRING_NOT_FOUND | ENDPOINT_MATRIX 生成器输出 |

## 2. 语义分段

- **单次工件/单次码**：INT-44（oa login ticket, not_required=自幂等）、GI-31（sso login ticket, not_required=自幂等）、INT-14（oa sso exchange, single_use_code）
- **system 腿**（domain=integration_system）：INT-51、52、53、54、55、56（BE03/BE11）
- **单域**（integration_system）：全部 62 条 INT 路由 + GI-31（R04 起统一；历史曾按双域标注 GI-31、INT-02..06、09、10、15、16、20、43、45..50，现役冻结表已全部 integration_system）
- **org_policy 特例**：INT-51=none（绑定发起 org-less）、INT-43=bootstrap（首绑引导）；其余 binding
- **sender_mode=application_human**：INT-09、INT-10、INT-50（INV-5：sender 字段恰为 sender_user_id）

## 3. 认证与信封合同（OpenAPI 编辑真源声明，待 handler 逐条印证）

- HMAC-SHA256：`X-Imboy-Credential/Timestamp/Nonce/Signature` + 可选 `X-Imboy-Organization`（参与签名）；canonical 12 行 `IMBOY-INTERNAL-V1`；窗口 300s
- 成功响应：裸 payload（OA login tickets 用 `{code,msg,sv_ts,payload}` 信封）；错误统一 `{"error":{"code","message"}}`
- 稳定错误码 16 个（manifest:582-587；README 文档面称 15 通用 + 端点例外如 INT-23 `cursor_required_v1`——**文档内 15 vs manifest 16 计数差异待 A1 印证是否 drift**）
- Idempotency-Key：1..128 可打印 ASCII；幂等窗口默认 24h；同 org/app/key+method+path+规范化 body 重放首次结果
- 三桶限流 internal_read/write/sso，INV-9 缺配置 fail-closed

## 4. 盘点入口文件与漂移记录

| 提示词/文档入口 | 实际状态 |
|---|---|
| `api/internal/v1/manifest.yaml` / endpoints.md / POSTMAN_* | 存在 ✓ |
| `api/openapi-internal.yaml`（180 行编辑真源）+ bundle（23k 行） | 存在 ✓，数量一致 |
| `src/api/enterprise_internal_boundary.erl` | **实际在 `src/logic/enterprise_internal_boundary.erl`** |
| `enterprise_internal_auth.erl` | `src/logic/`（非 src/api/） |
| `enterprise_internal_rate.erl` | `src/api/` ✓ |
| `test/api/enterprise_internal_wiring_http_tests.erl` 等 | 存在 ✓ |
| Makefile `eunit-local` 目标（A1-d 引用） | **不存在**；实际聚焦入口 `make eunit t=<module>` + `IMBOYENV=test`（intbe02 基架硬断言 :347） |

## 5. Handler 接线总表

见 [ENDPOINT_MATRIX.md](./ENDPOINT_MATRIX.md)（57 op × handler/action/domain/org_policy/idempotency/rate/sender_mode，beam 直读导出）。

## 6. 参数级清单

- 场景适用性层：[PARAMETER_MATRIX.md](./PARAMETER_MATRIX.md)（57 op × 场景集 × Case ID 段 × 执行状态账）
- 逐参数明细：[params/params-a.md](params/params-a.md)（INT-01..14+44+GI-31）、[params/params-b.md](params/params-b.md)（INT-15..32）、[params/params-c.md](params/params-c.md)（INT-33..56）
- Case ID 台账：[CASE_CATALOG.tsv](./CASE_CATALOG.tsv)（由 `scripts/checks/contracts/gen_intapi_case_catalog.py` 从真实测试模块生成，禁止手工虚登）

## 7. 既有覆盖基线（A1-d 摘要）

- IMPLEMENTED 51 / PARTIAL 6（GI-31、INT-52..56）/ NOT_IMPLEMENTED 0（严格=有 401 腿）
- 全 57 op × 5 凭证态 auth 矩阵已有（`enterprise_internal_authorization_http_checks`）
- 审计 DEVIATION 九条白名单：`enterprise_internal_audit_policy_pg_tests.erl:88-101`
- 详情：/tmp/intapi-cov-a1/coverage-baseline.md（收据 EVD-002）
