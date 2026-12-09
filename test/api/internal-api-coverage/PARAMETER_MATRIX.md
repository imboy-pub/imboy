# PARAMETER_MATRIX — 58 正式内部 API 场景适用性层（RUN intapi-cov-20261208T1250Z）

> 两层结构：本文=每 op 场景适用性 + Case ID 段 + 执行状态；逐参数明细（类型/必填/枚举/长度界/null 语义/file:line 证据）= [params/params-a.md](params/params-a.md)（INT-01..14+44+GI-31）、[params-b.md](params/params-b.md)（INT-15..32）、[params-c.md](params/params-c.md)（INT-33..56）。

## 场景词表（任务书 §四 15 场景 + 本 RUN 增补）

VALID/MISSING/NULL/EMPTY/WRONG_TYPE/MIN/MAX/BELOW_MIN/ABOVE_MAX/INVALID_ENUM/DUPLICATE/UNKNOWN_FIELD/UNICODE/FORMAT/SECURITY +
IDEMPOTENT（幂等族：同 key 同 body 重放 / 异 body 409 / 并发 / 授权失效后重放）、DB-SIDE-EFFECT（写接口落表断言）、
CURSOR-TTL / ALIAS / LEGACY（分页方言）、TIME窗 / AUD / jti REPLAY / G-6映射（GI-31 专用）、INV-5禁字段（sender 族）。

## 适用性判例（NOT_APPLICABLE 依据，任务书 §四）

- 整数 TSID path 参数不做字符串长度类场景；只读 op 不设 Idempotency-Key 场景；
- optional 字段不强制 MISSING 负例（其缺省即合法路径）；null 与缺失语义按 handler 真值分档（如 INT-19 额外键静默丢弃 CD-015）；
- 通用 AUTH/SECURITY 矩阵已由既有套件覆盖（57 op × 5 凭证态，`enterprise_internal_authorization_http_checks`）——本 RUN 不重建，只在缺口处加腿。

## 逐 op 矩阵

| Op | Method | Path | path/query/body 参数数 | 场景集 | Case ID 段 | 参数明细 |
|---|---|---|---|---|---|---|
| INT-01 | GET | `/application` | 0/0/0 | VALID,PATH(WRONG_TYPE/UNKNOWN/CROSS-ORG),AUTH | — | params-a |
| INT-02 | PUT | `/identity-mappings` | 0/0/2 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-a |
| INT-03 | POST | `/identity-mappings/resolve` | 0/0/1 | VALID,MISSING,WRONG_TYPE,UNKNOWN_FIELD,SEC | — | params-a |
| INT-04 | POST | `/groups` | 0/0/5 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-a |
| INT-05 | PUT | `/groups/{group_id}/members` | 1/0/1 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-a |
| INT-06 | DELETE | `/groups/{group_id}/members` | 1/0/1 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-a |
| INT-07 | POST | `/files/presign` | 0/0/6 | VALID×3态(anyOf 条件必填),MISSING(条件),WRONG_TYPE,IDEMPOTENT,DB | — | params-a |
| INT-08 | POST | `/files/confirm` | 0/0/2 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-a |
| INT-09 | POST | `/messages/direct` | 0/0/18 | VALID,MISSING(条件必填),INVALID_ENUM(msg_type 5值),WRONG_TYPE,LENGTH,INV-5禁字段族(11键),sender_mode 3态依赖,IDEMPOTENT,DB | — | params-a |
| INT-10 | POST | `/groups/{group_id}/messages` | 1/0/17 | VALID,MISSING(条件必填),INVALID_ENUM(msg_type 5值),WRONG_TYPE,LENGTH,INV-5禁字段族(11键),sender_mode 3态依赖,IDEMPOTENT,DB | — | params-a |
| INT-11 | POST | `/friend-requests` | 0/0/3 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-a |
| INT-12 | PUT | `/webhook` | 0/0/4 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-a |
| INT-13 | POST | `/webhook/deliveries/{delivery_id}/replay` | 1/0/0 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-a |
| INT-14 | POST | `/oa/sso/exchange` | 0/0/3 | VALID,MISSING,FORMAT(oa_sso_前缀 8..128/https≤2048/nonce 16..128),SINGLE-USE(重放拒绝≠重放响应),DB | — | params-a |
| INT-44 | POST | `/oa/login/tickets` | 0/0/4 | VALID,MISSING,FORMAT,UNICODE,DB | — | params-a |
| GI-31 | POST | `/sso/login/tickets` | 0/0/4 | VALID,MISSING×4,NULL,WRONG_TYPE,MIN/MAX(challenge==43B),INVALID_ENUM(CCM),FORMAT(9行),SEC(签名域/tamper),TIME窗,AUD,jti REPLAY,ORG绑定,G-6映射,UNKNOWN_FIELD,DB×3 — 已实现见 GI-31 卡 | PARAM-001..023 | params-a |
| INT-15 | DELETE | `/identity-mappings` | 0/0/1 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-b |
| INT-16 | POST | `/identity-mappings/directory` | 0/0/3 | VALID,MISSING,ABOVE_MAX(>100),PAGE_SIZE(默认50) | — | params-b |
| INT-17 | POST | `/directory/users` | 0/0/3 | VALID,MISSING,ABOVE_MAX(>100),PAGE_SIZE(默认50) | — | params-b |
| INT-18 | GET | `/groups/{group_id}` | 1/0/0 | VALID,PATH(WRONG_TYPE/UNKNOWN/CROSS-ORG),AUTH | — | params-b |
| INT-19 | PATCH | `/groups/{group_id}` | 1/0/2 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-b |
| INT-20 | PUT | `/groups/{group_id}/members/roles` | 1/0/1 | VALID,MIN(arr),MAX(arr≤200),ELEMENT(嵌套字段),INVALID_ENUM(role),IDEMPOTENT,DB,SEC | — | params-b |
| INT-21 | DELETE | `/groups/{group_id}` | 1/0/0 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-b |
| INT-22 | POST | `/files/governance` | 0/0/4 | VALID×2态(op/retention/hold/purge 条件必填),MISSING,INVALID_ENUM,IDEMPOTENT,DB | — | params-b |
| INT-23 | GET | `/webhook/deliveries` | 0/3/0 | VALID,ABOVE_MAX(>50),LEGACY(page/size 任一→cursor_required_v1),INVALID_ENUM(status 静默不过滤 CD-013) | — | params-b |
| INT-24 | GET | `/workspaces` | 0/3/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-b |
| INT-25 | GET | `/workspaces/{workspace_id}` | 1/0/0 | VALID,PATH(WRONG_TYPE/UNKNOWN/CROSS-ORG),AUTH | — | params-b |
| INT-26 | GET | `/groups` | 0/3/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-b |
| INT-27 | GET | `/groups/{group_id}/members` | 1/3/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-b |
| INT-28 | GET | `/projects` | 0/4/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-b |
| INT-29 | GET | `/projects/{project_id}` | 1/0/0 | VALID,PATH(WRONG_TYPE/UNKNOWN/CROSS-ORG),AUTH | — | params-b |
| INT-30 | GET | `/channels` | 0/4/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-b |
| INT-31 | GET | `/channels/{channel_id}` | 1/0/0 | VALID,PATH(WRONG_TYPE/UNKNOWN/CROSS-ORG),AUTH | — | params-b |
| INT-32 | POST | `/webhook/test-delivery` | 0/0/0 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-b |
| INT-33 | GET | `/customer-service/seats` | 0/3/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-c |
| INT-34 | GET | `/customer-service/seats/{business_identity_id}` | 1/3/0 | VALID,PATH,QUERY(校验但忽略),AUTH | — | params-c |
| INT-35 | POST | `/customer-service/seats` | 0/0/4 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-c |
| INT-36 | PATCH | `/customer-service/seats/{business_identity_id}` | 1/0/4 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-c |
| INT-37 | POST | `/workspaces` | 0/0/2 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-c |
| INT-38 | PATCH | `/workspaces/{workspace_id}` | 1/0/4 | VALID,MISSING,NULL,WRONG_TYPE(嵌套 branding 键),IDEMPOTENT,DB,SEC | — | params-c |
| INT-39 | DELETE | `/workspaces/{workspace_id}` | 1/0/2 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-c |
| INT-40 | POST | `/channels` | 0/0/5 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-c |
| INT-41 | PATCH | `/channels/{channel_id}` | 1/0/4 | VALID,MISSING,NULL,WRONG_TYPE(嵌套 branding 键),IDEMPOTENT,DB,SEC | — | params-c |
| INT-42 | DELETE | `/channels/{channel_id}` | 1/0/1 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-c |
| INT-43 | POST | `/directory/sync` | 0/0/3 | VALID(org/dept/person/membership 四族),MISSING(键精确匹配),IDEMPOTENT(bootstrap 语义 INT-43),DB | — | params-c |
| INT-45 | GET | `/directory/organizations` | 0/2/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-c |
| INT-46 | GET | `/directory/departments` | 0/5/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-c |
| INT-47 | GET | `/directory/persons` | 0/7/0 | VALID,MISSING(cursor),ABOVE_MAX(page_size>100),ALIAS(page_size+limit 同传→400),CURSOR-TTL | — | params-c |
| INT-48 | GET | `/directory/memberships` | 0/2/0 | VALID,MISSING(两键均必填),ABOVE_MAX | — | params-c |
| INT-49 | PATCH | `/directory/memberships` | 0/0/4 | VALID,MISSING,NULL,WRONG_TYPE,MIN/MAX(长度),IDEMPOTENT(同key同body重放/异body→409),DB-SIDE-EFFECT,SEC(cross-org) | — | params-c |
| INT-50 | POST | `/channels/{channel_id}/messages` | 1/0/13 | VALID,MISSING(条件必填),INVALID_ENUM(msg_type 5值),WRONG_TYPE,LENGTH,INV-5禁字段族(11键),sender_mode 3态依赖,IDEMPOTENT,DB | — | params-c |
| INT-51 | POST | `/integration/bindings` | 0/0/1 | VALID,MISSING,BYTE-EQUAL(头vs body),REPLAY(独立存证表),DB | — | params-c |
| INT-52 | PUT | `/integration/webhook` | 0/0/4 | VALID,MISSING,INVALID_ENUM(status★IDEFC-003),IDEMPOTENT,DB | — | params-c |
| INT-53 | GET | `/integration/webhook/deliveries` | 0/3/0 | VALID,ABOVE_MAX(>50),LEGACY拒绝,DB | — | params-c |
| INT-54 | POST | `/integration/webhook/deliveries/{delivery_id}/replay` | 1/0/0 | VALID,MISSING,INVALID_ENUM(status★IDEFC-003),IDEMPOTENT,DB | — | params-c |
| INT-55 | POST | `/integration/webhook/test-delivery` | 0/0/0 | VALID,MISSING,INVALID_ENUM(status★IDEFC-003),IDEMPOTENT,DB | — | params-c |
| INT-56 | POST | `/conversations/{conversation_id}/notifications` | 1/0/open+13禁键 | VALID,INV-5(13禁键黑名单→400),PATH(WRONG_TYPE/上界),STATUS门(closed→拒绝),IDEMPOTENT,DB | — | params-c |
| INT-57 | POST | `/directory/persons/provision` | 0/0/1(批 1..100) | VALID,INVALID_ENUM(status),MISSING,FORMAT(mobile 裸/+86),DUPLICATE,ABOVE_MAX(>100),IDEMPOTENT(同key同body重放/异body→409/并发),DB-SIDE-EFFECT(8表),SEC(App 域→404),AMBIGUOUS(双形同号),LIFECYCLE(禁用账号),IDENTITY(同源他 claim),MIXED(逐人结局),PENDING(重复刷新单行) | PARAM-001..020 | params-c（P06 addendum） |

## 执行状态账（只认真实收据；EXECUTED_PASS 必须附 EVIDENCE_INDEX 编号）

| 段 | 覆盖 op | 状态 | 收据 |
|---|---|---|---|
| GI-31 PARAM-001..023 | GI-31 | EXECUTING（T-12a 卡） | EVD-005 待落 |
| 其余 55 op 参数负例补齐 | INT-01..56（除 INT-57） | NOT_IMPLEMENTED（基线 IMPLEMENTED 面=A1-d 审计；参数级新负例待 T-07..12 卡） | — |
| INT-57 批量人员开通（P06/P09 追加） | INT-57 | EXECUTED_PASS（20/20，真实 HTTP+PG） | EVD-034/EVD-035 |