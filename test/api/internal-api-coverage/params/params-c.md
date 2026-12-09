# IMBoy Internal API 参数盘点 A1-c（INT-33..56）

- 仓库基线: `/Users/leeyi/project/imboy.pub/_task_worktrees/imboy-intapi-cov` @ cc76d61e4（只读分析）
- 证据缩写: `routes` = `src/api/enterprise_internal_routes.erl`；`router` = `src/imboy_router.erl`；`mw` = `src/api/enterprise_internal_middleware.erl`；`auth` = `src/logic/enterprise_internal_auth.erl`；`idem` = `src/logic/enterprise_internal_idempotency.erl`；`err` = `src/api/enterprise_internal_error.erl`；`boundary` = `src/logic/enterprise_internal_boundary.erl`；`bundle` = `api/openapi-internal.bundle.yaml`；`manifest` = `api/internal/v1/manifest.yaml`
- 通用门（全部 24 op 共享）:
  - 路由注册: router:2949 之前整段 `enterprise_internal_routes()`（router:2832-2949），不进 `open()/option()`（router:2816-2820），匿名不可达；method+path 精确匹配冻结表（routes:617-627 fail-closed not_found）。
  - HMAC 头: `X-Imboy-Credential / X-Imboy-Timestamp(±300s) / X-Imboy-Nonce / X-Imboy-Signature`（bundle:23300-23324 securitySchemes；auth:55-73 中间件验签）。**ibs_ 域所有路由额外强制 `X-Imboy-Organization`**：1..255 字节、无控制字符、空/缺失/超长=400 invalid_request（auth:189-203 organization_target）。
  - body 预读: 中间件整读 ≤1048576 字节（mw:57-58，超限 400）；写 handler 再查 ≤65536（`enterprise_internal_write_handler.erl:11-12`、`enterprise_cs_seat_handler.erl:48-49`）。
  - 幂等门: 冻结表 `idempotency=required` 的路由在认证链强制 `Idempotency-Key` 头 1..128 可打印 ASCII（auth:462-477 idempotency_gate；idem:173-176 valid_key），缺失/非法=400；幂等行 PK `(organization_id, source_kind, source_id, key)`（idem:100-116），TTL 24h（idem:48），replay 字节精确回放 + `idempotent-replayed: true` 头（idem:181-183）。
  - 错误信封: `{"error":{"code","message"}}`，stable 码→HTTP 映射 401/403/404/409/422/429/400/500/503（err:37-76）；未知码 fail-safe 500（err:109-113）。429 附 `Retry-After`（mw:95-107）。
  - 限流: 桶键=（来源身份, org）双维（auth:393-435）；ibs_ org_policy=none/bootstrap 时单维 system 键（auth:442-457）。
  - org_policy 语义（auth:212-254）: `binding`=头外部 org id 经绑定解析为内部 org（默认）；`none`=只做头形状校验、Ctx 无 organization_id（INT-51）；`bootstrap`=可用绑定照常解析、真未绑 `(system, ext org)` 放行带 raw external id 供首同步 bootstrap（INT-43）。

---

### INT-33 — GET /api/internal/v1/customer-service/seats
- handler: `enterprise_cs_seat_handler`（action=seats，router:2930-2931；method 分派 handler:9-10）
- path 参数: 无
- query 参数:
  - `page_size` — integer 字符串 1..100，缺省 50；与 `limit` 同传即 400（`src/api/enterprise_internal_read_page.erl:44-58` parse_limit）
  - `limit` — 同上兼容别名（deprecated，bundle:21514-21522）
  - `cursor` — CURSOR-V2 签名串；本族 pivot 形态 `{EPOCH, business_identity_id}`（`src/logic/enterprise_cs_seat_logic.erl:10-20`，family=`customer_service_seats`）；未知 query 键即 400（handler:28 `maps:keys(Qs) -- [...]`）
- body 参数表: 无（GET）
- 条件/互斥: page_size 与 limit 互斥；列表无 org/workspace 过滤（游标绑定 org+来源，bundle:21506-21509 描述一致）
- 成功响应: 200 `items[]`（每项 `organization_id, business_identity_id, enabled, max_concurrent, version`，logic:170 view + `cs_pg_seat_governance.erl:6` ?KEYS）、`limit`、`has_more`、`next_cursor|null`（logic:42-47）
- 失败→错误码: 未知 query 键/limit 非法/游标坏=400 invalid_request（handler:38-39, read_page:57）；游标验签密钥缺失=503 security_gate_closed（read_page:96）；跨 org/未授权=403 organization_boundary_violation（boundary:138-139 kind=org）；feature `IMBOY_FEATURE_CUSTOMER_SERVICE` 关闭=503 security_gate_closed（logic:154-156）
- DB 副作用: **读也计数** `enterprise_application_usage_repo:bump_tx(...,"seat.read")`（logic:41, 158-169）；`customer_service_seat` SELECT（`cs_pg_seat_governance.erl:20-31`）；边界 organization_tx（boundary:218-221）
- 幂等: not_required（routes:383-390）
- 备注: response 内 `limit` 是实际生效页大小；lookahead limit+1（logic:21），app 层 valid(list) 上界 101（`cs_seat_governance_app.erl:20-24`）

### INT-34 — GET /api/internal/v1/customer-service/seats/{business_identity_id}
- handler: 同上（action=seat，router:2931-2932；handler:11-14）
- path 参数: `business_identity_id` — 十进制 TSID 整数 1..2^63-1；中间件 `normalize_binding` 白名单收敛为整数、非法=invalid_tsid→400（mw:168-186）；handler 层再兜底（`enterprise_workspace_handler.erl` 同款 binding_tsid 模式）
- query 参数: `page_size`/`limit`/`cursor` — **被校验但被忽略**（复用 read/4，handler:24-40；opts 里 limit/cursor 传入但 detail 分支不使用，logic:48-52）
- body 参数表: 无
- 成功响应: 200 单个 seat 对象（同 INT-33 items 元素，logic:48-52）
- 失败: 同 INT-33；坐席不存在=`{not_found,_}`→404 resource_not_found（logic:172-173；`cs_pg_seat_governance.erl:106-115` seat fetch）
- DB 副作用: bump "seat.read"（logic:51）
- 幂等: not_required（routes:391-397）
- 备注/CONTRACT_DRIFT 候选: bundle:22356-22384 该 path 未声明任何 query 参数，但实现会拒绝未知 query 键并校验分页参数——行为面比契约窄（严格 400），建议契约补「无 query 参数、未知参数 400」

### INT-35 — POST /api/internal/v1/customer-service/seats
- handler: `enterprise_cs_seat_handler` write/4（router:2930；handler:15-16, 42-73）
- path 参数: 无
- query 参数: 无（写路径不读 qs）
- body 参数表（≤65536 字节，JSON object）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| workspace_id | 是 | integer | — | 1..2^63-1（TSID，须为本 org active workspace，仅审计定位不改归属） | — | 非法→400 | logic:103-127 params 白名单；`cs_seat_governance_app.erl:38-43` mutation；`cs_pg_seat_governance.erl:88-95` FOR SHARE 校验 |
| business_identity_id | 是 | integer | — | 1..2^63-1；须为本 org `function_key='customer_service'` 且 status='active' 业务身份 | — | — | 同上 mutation；`cs_pg_seat_governance.erl:96-104` |
| enabled | 否 | boolean | — | — | true | — | app:28 `is_boolean(maps:get(enabled,P,true))` |
| max_concurrent | 否 | integer | — | 1..2147483647 | 1 | — | app:29, 51 positive_int32；创建时受 org 席位 entitlement 校验（`cs_pg_store.erl:137-152` create_seat_limit_checked→seat_limit_exceeded） |

- 条件/依赖: 未知键拒绝（logic:116-119 keys 白名单）；坐席身份非 active →404（resource_not_found）；org 席位额度满=409 seat_limit_exceeded（logic:175）
- 成功响应: 200 创建后的 seat 对象（logic:75-88；幂等快照存 view JSON）
- 失败→错误码: workspace/identity 不存在=404；23505=409 resource_conflict（logic:176）；额度=409 seat_limit_exceeded；org 边界=403
- DB 副作用: `customer_service_seat` INSERT（create_seat_limit_tx）；审计事件 `application.seat.created`（`cs_pg_seat_governance.erl:47, 124-140` insert_event_in）；幂等行 `customer_service_seat_create`
- 幂等: required；digest=SHA256(method+path+"\n"+canonical_json)（idem:60-79）；同 key 异 digest=409 idempotency_conflict（logic:97-98）
- 备注: manifest actor=application（manifest:386-393）；routes:399-405 sender_mode=none

### INT-36 — PATCH /api/internal/v1/customer-service/seats/{business_identity_id}
- handler: 同上 write/4（handler:17-18；path 绑定 business_identity_id）
- path 参数: `business_identity_id` — 同 INT-34
- body 参数表:

| 字段 | 必填 | 类型 | 枚举 | 界 | 默认 | null | 证据 |
|---|---|---|---|---|---|---|---|
| workspace_id | 是 | integer | — | 1..2^63-1 active workspace（审计位置） | — | — | logic:114 update keys；app:38-43 mutation |
| expected_version | 是 | integer | — | 1..2147483647（positive_int32） | — | 不匹配=409 | app:31 positive_int32；`cs_pg_seat_governance.erl:54-57` version 比对 |
| enabled | 与 max_concurrent 二选一至少其一 | boolean | — | — | 保持现值 | — | app:32-34 `(is_key(enabled) orelse is_key(max_concurrent))`；bundle:23192-23250 anyOf |
| max_concurrent | 同上 | integer | — | 1..2147483647 | 保持现值 | — | app:33-34 |

- 条件/互斥: 未知键拒绝；`enabled=false` 时允许非 active 身份（AllowInactive，`cs_pg_seat_governance.erl:50, 96-104` $3::boolean）；**更新路径不做席位额度复核**（仅 create 查 entitlement）——实现语义点
- 成功响应: 200 更新后 seat 对象
- 失败: 版本不符=409 version_conflict（`cs_pg_seat_governance.erl:55-57`→logic:174 conflict）；坐席行不存在=404；身份不存在=404
- DB 副作用: org 级 `pg_advisory_xact_lock`（:52）→ seat FOR UPDATE（:54）→ set_enabled_limit_tx + max_concurrent UPDATE（:59-82）；审计 `application.seat.updated` 含 before/after（:84）；幂等行 `customer_service_seat_update`
- 幂等: required（routes:407-413）
- 备注: manifest:395-402 与冻结表一致

### INT-37 — POST /api/internal/v1/workspaces
- handler: `enterprise_workspace_handler`（action=workspaces，router:2933；handler:22-29）→ `enterprise_internal_write_handler:write/5` → `enterprise_workspace_write_logic`
- path 参数: 无
- body 参数表（≤65536 字节）:

| 字段 | 必填 | 类型 | 枚举 | 界 | 默认 | null | 证据 |
|---|---|---|---|---|---|---|---|
| owner_user_id | 是 | integer | — | 1..2^63-1 | — | — | write_logic:211-214 validate(create)；id/1 :243-244 |
| name | 是 | string（UTF-8） | — | 字符数 1..200 且字节 ≤800；非空白；无 NUL | — | — | write_logic:245-256 name/1 |

- 条件: 未知键拒绝（keys/2 :236-242）；owner 建企上限=409 resource_conflict（owner_workspace_limit，write_logic:288）；org 禁建=403 organization_boundary_violation（:287）
- 成功响应: 200 workspace view：`workspace_id, name, logo, owner_id, status, version, created_at, updated_at, branding{}`（write_logic:189-207）
- DB 副作用: `workspace_ds:create_template_tx` 建 workspace（模板+owner 成员链）；请求标记 `internal-<appid|sys-<sysid>>-<sha256hex>`（write_logic:81-103, 183-187）；审计行 `workspace.create`（enterprise_audit_event_repo，:153-165）；幂等行 `workspace_create`
- 幂等: required；底层 create_template_tx 另有 `idempotent_hit` 幂等命中吞并（:100-101）
- 备注: 边界 kind=org（boundary:146-147）

### INT-38 — PATCH /api/internal/v1/workspaces/{workspace_id}
- handler: 同 handler（action=workspace，router:2934-2935；handler:30-37）
- path 参数: `workspace_id` — TSID 1..2^63-1（mw:168-186；handler binding_tsid :118-127）
- body 参数表:

| 字段 | 必填 | 类型 | 界 | 默认 | 证据 |
|---|---|---|---|---|---|
| expected_version | 是 | integer | 1..2^63-1 | — | write_logic:218, 222；不匹配=409 version_conflict :64-72 |
| name | 否 | string | 同 INT-37 name | 保持 | :260-262 |
| logo | 否 | string（binary） | ≤2048 字节 | 保持 | :262 |
| branding | 否 | object | minProperties 1；键 ⊆ {name, logo, primaryColor}；name 同上；logo ≤2048B；primaryColor `^#[0-9a-fA-F]{6}$` 且恰好 7 字节 | merge 现值 | :263-279, 105-116 |

- 条件: 未知键拒绝；**body 除 expected_version 外至少 1 个字段**（map_size>1，:225-228）；非 active workspace=404（:70-72）
- 成功响应: 200 workspace view（同 INT-37）
- DB 副作用: workspace FOR UPDATE 锁（lock :140-145）→ update_profile_tx；审计 `workspace.update`；幂等行 `workspace_update`
- 幂等: required
- 备注: bundle:16830-16866 与实现一致（minProperties:2 = expected_version+至少一改动字段）

### INT-39 — DELETE /api/internal/v1/workspaces/{workspace_id}
- handler: 同 handler（handler:38-45，op=archive）
- path 参数: `workspace_id` — 同 INT-38
- body 参数表:

| 字段 | 必填 | 类型 | 界 | 证据 |
|---|---|---|---|---|
| expected_version | 是 | integer | 1..2^63-1 | write_logic:219, 222 |
| replacement_workspace_id | 否 | integer | 1..2^63-1；须同 org（INT-38 边界复核+锁 :128-132） | :230-234, 122-133 |

- 条件: 默认空间归档必须给出有效 replacement（`{default_workspace_handover_required,_}`→409 resource_conflict :289-290）；已归档=404（already_archived :291）
- 成功响应: 200 workspace view（归档后状态）
- DB 副作用: workspace_ds:archive_tx 软归档；审计 `workspace.archive`；幂等行 `workspace_archive`
- 幂等: required
- 备注: bundle:17343-17363 一致

### INT-40 — POST /api/internal/v1/channels
- handler: `enterprise_channel_handler`（action=channels，router:2941；handler:22-29）→ `enterprise_internal_write_handler` → `enterprise_channel_write_logic`
- body 参数表:

| 字段 | 必填 | 类型 | 界 | 默认 | 证据 |
|---|---|---|---|---|---|
| workspace_id | 是 | integer | 1..2^63-1；本 org active workspace | — | cw_logic:203-227 validate(create) |
| creator_user_id | 是 | integer | 1..2^63-1；须为本 org 成员（`internal_creator_org_tx`+`internal_creator_tx`，:48-58, 88-94） | — | 同上 |
| name | 是 | string（UTF-8） | 字符 ≤200、字节 ≤800（text/3: 4*limit 字节）、非空白、无 NUL | — | :227 text(V,200,true)；:249-260 |
| description | 否 | string | 字符 ≤2000、字节 ≤8000、无 NUL | <<>> | :101-102, :238 |
| avatar | 否 | string | 字符 ≤320、字节 ≤1280、无 NUL | <<>> | :102-103, :239 |

- 条件: 未知键拒绝；workspace 非 active=409 resource_conflict（:62-68）；creator 非 org 内=403 organization_boundary_violation（:55-57, 90-94）；频道创建配额 `channel_creation_limit`/错误码 980=409 resource_conflict（:107-108）；创建选项固定 scope=workspace, visibility=1, access_type=0, join_policy=1（:95-103）
- 成功响应: 200 channel view：`workspace_id, name, description, avatar, creator_uid, visibility, access_type, join_policy, status, subscriber_count, version, created_at, updated_at, channel_id`（:181-201）
- DB 副作用: channel_ds:create_channel_tx 建 channel+creator 订阅；审计 `channel.create`（:153-165）；幂等行 `channel_create`
- 幂等: required；replay 也持 workspace 锁（:24-29）
- 备注: 边界 kind=workspace（body workspace_id，boundary:152-153）

### INT-41 — PATCH /api/internal/v1/channels/{channel_id}
- handler: 同 handler（handler:30-37）
- path 参数: `channel_id` — TSID 1..2^63-1
- body 参数表:

| 字段 | 必填 | 类型 | 界 | 证据 |
|---|---|---|---|---|
| expected_version | 是 | integer | 1..2^63-1；不符=409 | cw_logic:118-121, 229 |
| name | 与 description/avatar 至少其一 | string | 同 INT-40 name | :231-233（map_size≥2）, :237 |
| description | 同上 | string | ≤2000 字符 | :238 |
| avatar | 同上 | string | ≤320 字符 | :239 |

- 条件: 频道必须 status=1 且 workspace 匹配否则 404（:112-117）；未知键拒绝
- 成功响应: 200 channel view
- DB 副作用: channel_repo:update_tx（name/description/avatar+updated_at，:124-131）；审计 `channel.update`；幂等行 `channel_update`
- 幂等: required

### INT-42 — DELETE /api/internal/v1/channels/{channel_id}
- handler: 同 handler（handler:38-45，op=archive）
- path 参数: `channel_id` — 同上
- body 参数表: `expected_version` — 必填，integer 1..2^63-1（唯一允许键，cw_logic:217, 228-229）
- 条件: 同 INT-41 状态门（status=1 + 同 ws，:112-117）
- 成功响应: 200 channel view（归档后）
- DB 副作用: channel_repo:archive_tx（:132-134）；审计 `channel.archive`；幂等行 `channel_archive`
- 幂等: required
- 备注: bundle:20012-20027 一致

### INT-43 — POST /api/internal/v1/directory/sync
- handler: `enterprise_directory_handler`（action=sync，router:2999 附近 :2899-2900；handler:75-93）→ `enterprise_directory_sync_logic`
- path 参数: 无
- query 参数: 无
- body 参数表（JSON object；≤1MiB，middleware 预读；无 64KiB 二次 cap）:

| 字段（嵌套路径） | 必填 | 类型 | 枚举 | 界 | 证据 |
|---|---|---|---|---|---|
| organization | 是 | object | — | 键精确集合 | sync_logic:584-600 validate；:641-660 |
| organization.external_id | 是 | string（UTF-8） | — | 1..256 字节 | :647 text(_,256) |
| organization.name | 是 | string | — | 1..200 字节 | :648 |
| organization.version | 是 | integer | — | 1..2^63-1 | :649 positive/1 |
| organization.owner_external_user_id | 否 | string | — | 1..256 字节；**必须出现在本 payload persons[].external_user_id 中** | :643-646, 650-659（BE17 F-4） |
| departments | 是 | array | — | ≤100 项 | :589, 668 bounded |
| departments[].external_id | 是 | string | — | 1..256B | :602-613 |
| departments[].parent_external_id | 是 | string/null | — | null=根；否则 1..256B；父须存在且 active | :610-612, 414-422 parent/4 |
| departments[].name | 是 | string | — | 1..128B | :607 |
| departments[].version | 是 | integer | — | 1..2^63-1 | :608 |
| departments[].status | 是 | string | active / removed | — | :609, 667 |
| persons | 是 | array | — | ≤100 项；external_user_id 全局唯一 | :590, 596 |
| persons[].external_user_id | 是 | string | — | 1..256B | :615-635 |
| persons[].display_name | 是 | string | — | 1..128B | :624 |
| persons[].source_status | 是 | string | active / removed | — | :626 |
| persons[].source_version | 是 | integer | — | 1..2^63-1 | :625 |
| persons[].membership | 是 | object | — | 键精确 {version, status, department_external_ids} | :627-635 |
| persons[].membership.version | 是 | integer | — | 1..2^63-1 | :629 |
| persons[].membership.status | 是 | string | active / removed | — | :630 |
| persons[].membership.department_external_ids | 是 | array | — | ≤100、去重、每项 1..256B；**status=active 才可非空**（removed 必须 []） | :631-635 |

- 条件必填/依赖/上插语义:
  - **键精确匹配**（多/少键即 400 invalid_request，keys/2 :662）
  - 任职 version 比较语义（:570-582）: incoming>current=advance（upsert 覆盖）；<current=409 version_conflict（stale_source_version）；=current 且 payload digest 相同=幂等 replay；=current digest 异=409 source_version_conflict
  - active 部门先按拓扑序建/更（:239-245, 303-316 环检测 fail(cycle)→400）；removed 部门逆序归档（:253-262）
  - person source_status=removed ⇒ membership.status 必须 removed（:429-437 invalid_source_membership_status→400）
  - **ibs_ 域（org_policy=bootstrap）**: X-Imboy-Organization 头必须与 body organization.external_id **逐字节相等**，否则 403（:165-188 admit；auth:229-244 bootstrap 放行未绑定三元组）；真未绑定→单事务 bootstrap 建 org(pending_claim)+binding+directory source（:192-213，审计 `directory.integration_bootstrapped`）；ibs_ 分支不覆盖本地 org 名（:281-284）
  - App 域: body digest 参与幂等；bootstrap 走 `bootstrap_tx`（:139-155，审计 `directory.bootstrapped`）
- 成功响应: 200 `{organization_id, synced:true}`（:263, 274-279；replay 返回存证快照 + `idempotent-replayed` 头，handler:82-85）
- 失败→错误码（handler sync_error/1 :95-129 摘要）: invalid_request/环/状态非法=400；组织边界/源未启用/未授权 bootstrap=403 organization_boundary_violation；各类冲突（membership/name/department/initial_owner/confirmed_owner）=409 resource_conflict；stale/version_conflict=409 version_conflict；digest/pending=409 idempotency_conflict；department/person/parent 不存在=404；security_gate_closed=503
- DB 副作用: org 行 upsert、`enterprise_directory_source_*`（organization/department/membership/offboarding）、org_department 建/改/归档、成员投影（project_member_tx + directory_remove_tx）、审计 `directory.synced`（actor=directory_source 或 enterprise_integration_system，:264-272, 289-290）、幂等行 `directory_sync`
- 幂等: required（routes:463-476）；Key 缺失/空=400（:98-101）；digest=canonical(body)
- 备注: manifest:456-464 actor=application；routes:467 `domain => application_and_integration`, `org_policy => bootstrap`（**manifest 未标注双域/ibs_ —见 DRIFT 清单**）

### INT-45 — GET /api/internal/v1/directory/organizations
- handler: `enterprise_directory_handler`（action=organizations，router:2901-2903；handler:23, 34-73）→ `enterprise_directory_source_read_logic:page/3`
- path 参数: 无
- query 参数（重复同名参数=400，handler:63-73；未知键=400，read_logic:19）:

| 参数 | 必填 | 类型 | 界 | 证据 |
|---|---|---|---|---|
| page_size | 否 | 十进制字符串 | `^[1-9][0-9]*$`，1..100，缺省 "50"（**字符串形态校验**，非 parse_limit 整数路径） | read_logic:22, 86-90 |
| cursor | 否 | string | ≤8192 字节；CURSOR-V2 验签 + family=`source_organizations` + 来源（app/或 system id）+ org + filter={} 整 map 绑定 | :24-27, 109-137, 211 |

- body: 无
- 成功响应: 200 `{items[], page_size, has_more, next_cursor|null}` + `Cache-Control: no-store` 头（handler:46-54；read_logic:157-170）；items 字段含 external_organization_id/organization_id/source_version/enabled 等（bundle:2020-2030）
- 条件: App 域列 0 号 org 语义的全量（context→organization_id=0，read_logic:100-101）；ibs_ 域按绑定 org（:98-99）
- 失败: 400 invalid_request（键/游标/filter 非法）；503 security_gate_closed（游标密钥缺失，:12）；org 边界=403
- DB 副作用: 只读分页（repo page_tx）；boundary kind=list（organization_tx，boundary:161-162）
- 幂等: not_required（routes:478-485）
- 备注: routes:486-492 domain=application_and_integration

### INT-46 — GET /api/internal/v1/directory/departments
- handler: 同 INT-45（action=departments，router:2904-2906）
- query 参数:

| 参数 | 必填 | 类型 | 界/枚举 | 证据 |
|---|---|---|---|---|
| external_organization_id | **是** | string | 1..256B（缺失即 400，text(undefined) 失败） | read_logic:58, 36-43 |
| external_department_id | 否 | string | 1..256B | :63-64 |
| status | 否 | string | active / removed | :76 |
| page_size / cursor | 否 | 同 INT-45 | — | 同上 |

- 成功/失败/副作用/幂等: 同 INT-45（family=`source_departments`，id 字段 external_department_id，:212, 216）

### INT-47 — GET /api/internal/v1/directory/persons
- handler: 同 INT-45（action=persons，router:2907）
- query 参数:

| 参数 | 必填 | 类型 | 界/枚举 | 证据 |
|---|---|---|---|---|
| external_organization_id | **是** | string | 1..256B | read_logic:58 |
| external_user_id | 否 | string | 1..256B | :65-66 |
| source_status | 否 | string | active / removed | :76 |
| membership_status | 否 | string | active / removed | :76 |
| projection_status | 否 | string | unlinked / pending / projected / removed / retired | :67-74 |
| page_size / cursor | 否 | 同 INT-45 | — | — |

- 其余同 INT-45（family=`source_persons`，:213, 217）

### INT-48 — GET /api/internal/v1/directory/memberships
- handler: `enterprise_directory_member_handler`（router:2900 `{}` opts；handler:6-31）→ `enterprise_directory_member_logic:read_tx/3`
- path 参数: 无
- query 参数（重复参数=400，handler:33-46）:

| 参数 | 必填 | 类型 | 界 | 证据 |
|---|---|---|---|---|
| external_organization_id | 是 | string（UTF-8） | 1..256B；须为**本来源**外部 org id | member_logic:255-271 validate(read) 键精确集合 |
| external_user_id | 是 | string | 1..256B；任职中的外部人员 | 同上 |

- 成功响应: 200 `{external_user_id, member_status(active|suspended|removed|null), member_version, blocker_counts{owned_workspaces,owned_projects,unfinished_tasks,owned_groups,owned_channels,active_assignments}, blockers[], can_suspend, can_restore, can_remove}` + `Cache-Control: no-store`（member_logic:161-206；handler:48-54）
- 条件: ibs_ 域读后复核 `organization_tx`（:12-19 recheck_read_scope）
- 失败: 键缺失/多键=400；目标不存在=404 resource_not_found（:289）
- DB 副作用: 只读（target_tx + blockers_tx）；boundary kind=list（boundary:167-168）
- 幂等: not_required（routes:505-511）

### INT-49 — PATCH /api/internal/v1/directory/memberships
- handler: 同 handler（PATCH → `enterprise_internal_write_handler`，handler:9-16）→ `enterprise_directory_member_logic:write_tx/7`
- body 参数表（≤65536 字节）:

| 字段 | 必填 | 类型 | 枚举 | 界 | 证据 |
|---|---|---|---|---|---|
| external_organization_id | 是 | string | — | 1..256B | member_logic:258-262 write keys 精确集合 |
| external_user_id | 是 | string | — | 1..256B | 同上 |
| status | 是 | string | active / suspended | — | :276 |
| expected_member_version | 是 | integer | — | 1..2^63-1 | :277-278 |

- 条件/依赖: **仅 source-managed 普通成员可改**（managed/1 :151-159 六重谓词；否则 409 resource_conflict）；转移规则 active→suspended 恒可、suspended→active 须 suspension_member_version==current（:136-149）；版本不符=409 version_conflict
- 成功响应: 200 `{external_user_id, member_status, member_version}`（:117-134）
- 失败→错误码: 400/403（org 边界）/404 not_found/409 conflict|version_conflict|idempotency_conflict
- DB 副作用: ensure_unshared → status_tx(active<->suspended) → suspension marker remember_tx → 审计 `directory.member_status_changed`（:223-237）→ **App 域同事务 emit `user.mapping.changed` webhook**（:103-105, 239-253；ibs_ 域 skip 归 BE11）→ 事务末复核活授权（:106-114）；幂等行 `directory_member_status`
- 幂等: required（routes:514-519）
- 备注: manifest:501-508 actor=application；routes:520-525 domain=application_and_integration（双域，manifest 未标注 —DRIFT）

### INT-50 — POST /api/internal/v1/channels/{channel_id}/messages
- handler: `enterprise_message_handler`（action=channel，router:2946-2948；handler:100-140）→ `enterprise_channel_message_logic:channel_tx/4`（复用 `enterprise_message_logic` sender/payload 骨架）
- path 参数: `channel_id` — TSID 十进制 1..2^63-1（mw:174）；目标频道须同 org + scope=workspace + status=1 + ws active，否则 404 不泄露存在性（channel_message_logic:16-19, 47-58）
- body 参数表（additionalProperties: true；键转 atom 后判定）:

| 字段 | 必填 | 类型 | 枚举/界 | 条件 | 证据 |
|---|---|---|---|---|---|
| sender_mode | 是 | string | application / human / **system**（实现额外接受） | — | msg_logic:189-226 resolve_sender_mode；bundle:20539-20545 只列 application|human —DRIFT |
| sender_user_id | human 必填；application/system **出现即拒** | string | 1..N 字节非空 | human→解析 active 映射/在职/成员（BE07 四重校验，:206-221；失败 422 identity_not_mapped 或 403） | :195-199, 272-277 forbidden |
| msg_type | 是 | string | text / file / image / link_card / business_action_card | — | :428-456 |
| content | msg_type=text 必填 | string | 1..4000 字节 | 其余类型忽略 | :430-445, 17 |
| object_key | file/image 必填 | string | 非空；须本 org+来源已 confirm 附件（ibs_ 按 (org,system) 作用域） | — | :461-528 |
| width / height | image 可选 | integer | >0 才透传，非法静默忽略 | 仅 image | :494-517 |
| title | 两种卡片必填 | string | 1..200 字节 | — | :601-606 |
| url | link_card 必填；business_action_card 可选 | string | `http(s)://` 且 host 非空；**必填形态无 2048 字节上限**（valid_url 只查 scheme+host）；可选形态 ≤2048B | — | :530-549, 618-627, 673-682 |
| description | 卡片可选 | string | 1..2000B 才保留，否则静默忽略 | — | :608-616 |
| thumb | 卡片可选 | string | ≤2048B 有效 url 才保留 | — | :629-638 |
| action_type | business_action_card 必填 | string | 1..100B | — | :553-559 |
| action_params | business_action_card 可选 | object | 编码后 ≤4000B；出现但非法=400 | — | :653-676 |
| （黑名单）sender_display_name / sender_name / system_name / display_name / system_display_name / as_user_id / actor_user_id | 禁止 | — | 出现即 400 forbidden_field（INV-5 + 五别名族） | — | :152-187 |

- 条件/互斥: application 态带 sender_user_id=400（:195-199）；system 态仅 ibs_ Ctx 可用（:264-270 system_source_required）；human 态须为目标频道 active 订阅者（channel_subscription status=1，channel_message_logic:105-118，否则 403）；system sender 对频道目标 fail-closed 403（:103-104 BE08-OPEN-2 白名单空）
- 成功响应: 200 `{msg_id, sender_kind, sender_user_id, origin_kind, origin_application_id, accepted_at}`（channel_message_logic:39-41 moduledoc；finish_accept 产物）
- 失败→错误码: 400 invalid_request（形状/黑名单/attachment 未 confirm→404 file_not_confirmed）；404 channel_not_found；403 organization_boundary_violation（非订阅者/system sender）；422 identity_not_mapped；409 idempotency_conflict；业务失败另发 `message.enterprise.failed` webhook（handler:197-204）
- DB 副作用: `msg_channel` 行插入（:73-81）；`enterprise_message_origin` 账本行 kind=channel（finish_accept，msg_logic:749-810）；审计 `message.enterprise.accepted`；App 域 webhook emit + usage bump（system/human-system 跳过，:757-777 注释）；**无离线推送**（push_after_commit_tx 无 msg_channel 子句=no-op，msg_logic:1064-1088；与 channel_message_logic:24-26 注释一致）；幂等行 `enterprise_channel_message`
- 幂等: required（routes:526-533）；digest=POST /channels/{id}/messages + canonical body（handler:106-110）；**不做 serialize_tx 预锁**（begin_tx 内部自旋，handler:173-190）
- 备注: routes:534-535 `sender_mode => application_human`、`domain => application_and_integration`（BE08 双域）

### INT-51 — POST /api/internal/v1/integration/bindings
- handler: `enterprise_internal_integration_handler`（router:2949；handler:6-34）→ `enterprise_integration_binding_logic:request/4`
- path 参数: 无
- header 参数: `X-Imboy-Organization` — **认证层强制**（1..255B 无控制字符，auth:189-203）；`Idempotency-Key` required（auth idempotency_gate）
- body 参数表（≤1MiB；键精确 1 个）:

| 字段 | 必填 | 类型 | 界 | 语义 | 证据 |
|---|---|---|---|---|---|
| external_organization_id | 是 | string | 1..255B、无控制字符；**必须与 X-Imboy-Organization 头逐字节相等**；map_size(Params)==1 否则 400 | 绑定申请目标 | binding_logic:12-43（模式匹配 `#{<<"external_organization_id">> := Header} = Params` + map_size==1）；valid_external_id :290-293 |

- 条件: 仅 ibs_ 凭证可达（routes:536-542 domain=integration_system；App 凭证 404 resource_not_found，auth:340-351）；org_policy=none——Ctx 无 org（auth:172-175, 223-228）；活凭证锁 `lock_live_credential_tx`（:56）；已有非 pending 状态行→409 resource_conflict（ensure_pending :75-76）
- 成功响应: 200 `{binding:{system_id(字符串化), external_organization_id, binding_state:"pending", requested_at}}`（:64-72）；已存在 pending → `existing` 分支零审计幂等回执（:91-92）
- 失败→错误码: 400 invalid_request（形状/key 非法）；401 invalid_credential；409 resource_conflict / idempotency_conflict；500 兜底（handler:24-33）
- DB 副作用: `enterprise_integration_org_binding` pending 行（request_tx）；审计 `integration_binding_requested`（actor=enterprise_integration_system，org=null，:78-92）；**独立 replay 存证** `reserve_replay_tx/finish_replay_tx`（:57-72，(system,key,digest) 作用域，不走通用 idem 表）
- 幂等: required（routes:543-547）
- 备注: **DRIFT 候选**——bundle:21180-21205 未声明 requestBody（实现要求 body 恰含 external_organization_id 且与头相等），也未声明 X-Imboy-Organization header 参数（对照 bundle:21330-21340 SSO 路径有声明）

### INT-52 — PUT /api/internal/v1/integration/webhook
- handler: `enterprise_webhook_system_handler`（action=configure，router:2864-2865；handler:45-58）→ `enterprise_webhook_logic:configure_system_tx/3`
- path/query: 无
- body 参数表（键→atom；值保持 JSON binary）:

| 字段 | 必填 | 类型 | 枚举/界 | 默认 | 证据 |
|---|---|---|---|---|---|
| url | 是 | string | ≤2048 字节（valid_url 仅查大小，协议/主机/IP 交 SSRF guard `bot_webhook_guard:validate_and_pin`） | — | wh_logic:2046-2073；:1829-1832 |
| events | 是 | array 非空 | ⊆ 8 值白名单 `EVENTS_WHITELIST`（wh_logic:77-88: message.enterprise.accepted/failed/delivered/read, group.member.changed, user.mapping.changed, cs.session.changed, file.confirmed）；≤8 且全命中；**空列表非法**（与 App INT-12 有意不同） | — | :2228-2232 valid_events_system |
| status | 否 | string | enabled / disabled（bundle:21232-21248 enum） | enabled | :2050 `status_of(maps:get(status, Input, enabled))` —**见 DRIFT** |
| rotate | 否 | boolean | true 才轮换密钥（E-2 立即失效） | false | :2051, 2082-2088 |

- 条件: Ctx 须含 organization_id + integration_system_id（ibs_ org_policy=binding 解析，routes:554-566）；仅本 (org, system) 一条活配置：首建=INSERT（config_conflict→409 webhook_config_conflict 提示 rotate；system_not_found→404）；更新=rotate→update_endpoint_tx（乐观 configuration_version→409 version_conflict）
- 成功响应: 200 `{url, events, status, rotated, endpoint_generation, configuration_version[, secret_once{webhook_id, mode, secret("whsec_..."), generated_at}]}`（:2183-2210 system_configure_result；secret_once 仅首建/rotate 出现一次）
- 失败→错误码（handler 本地信封直构 :299-343）: 400 invalid_request（url/events/status 非法、SSRF 拒绝）；404 system_not_found；409 webhook_config_conflict / version_conflict / idempotency_conflict
- DB 副作用: `enterprise_webhook_config` 行 upsert（独立 (org, system) 配置表，非 App bot 行）；审计 `webhook.configured`（REQUIRED，失败回滚，:2212-2230）；幂等行 `enterprise_webhook_config`
- 幂等: required（routes:552-566）
- 备注/DRIFT 候选: **status 值形态缺陷**——`status_of/1`（:1840-1842）仅匹配原子 `enabled/disabled`，HTTP JSON 解出的必是 binary `<<"enabled">>`→命中 `status_of(_) -> invalid`→400 invalid_webhook_config。即 HTTP 面显式传 status（含合法枚举值）会被拒；仅缺省（=enabled）与 logic 直调原子入参可行。openapi:21238-21242 声明 enum enabled|disabled 与实现行为冲突（需运行时复验；INT-12 同构同风险）

### INT-53 — GET /api/internal/v1/integration/webhook/deliveries
- handler: `enterprise_webhook_system_handler`（action=deliveries，router:2866-2868；handler:256-289）→ `delivery_ctx_tx` + `deliveries_system_tx`
- path 参数: 无
- query 参数:

| 参数 | 必填 | 类型 | 界/枚举 | 默认 | 证据 |
|---|---|---|---|---|---|
| cursor | 否 | string | CURSOR-V2；family=`webhook_deliveries_system`；绑定 (org, system(存于 payload application_id 槽), filter(status)) | — | wh_logic:2345-2374 |
| page_size | 否 | integer | 1..50（?MAX_PAGE_SIZE）；越界/非整数=400 | **20**（handler 传 DefaultSize=20；bundle 未标 default） | handler:261, 385-397；wh_logic:1597-1611 |
| status | 否 | string | pending / retry / success / dead；**未知值静默按无过滤处理**（status_filter→undefined，不报错） | 无 | wh_logic:1787-1795 |
| （拒绝）page / size | — | — | 任一出现=400 `cursor_required_v1`（legacy offset 门） | — | :1591-1595, 2304-2307 |

- 成功响应: 200 `{items[], page_size, has_more, next_cursor|null}`（system 族**无 summary**——对照 App 族 reply_deliveries_page 带 summary，:2376-2392）；items 为投递元数据（无 payload/secret）
- 条件: 活配置行必须存在（delivery_ctx_tx :1996-2009，无行=404 resource_not_found）；双列 (org, system) 归因过滤（repo page_deliveries_system_tx）
- 失败: 400 invalid_request（cursor/page_size/legacy）；404；503 security_gate_closed（游标密钥缺失）
- DB 副作用: 只读；boundary kind=none（boundary:183-184）
- 幂等: not_required（routes:567-581）

### INT-54 — POST /api/internal/v1/integration/webhook/deliveries/{delivery_id}/replay
- handler: 同 handler（action=replay，router:2870-2872；handler:116-133）→ `enterprise_webhook_logic:replay_tx/3`
- path 参数: `delivery_id` — 字符串（形如 `ewd-<int>-<hex>`，:1211-1226 new_delivery_id）；**非 TSID 白名单**（mw:168-177 保持 binary）
- body: 无内容（digest 对 #{} 计算；body 忽略）
- 条件: ownership 三重证——行 `ewh_owner_organization_id`+`ewh_owner_integration_system_id` 匹配 Ctx 且 bot_id 前缀反查同 system，且 (org,system) 活配置 status=1（wh_logic:1092-1110 replay_owner_ok）；仅终态 success/dead 可重放（pending/retry=400 delivery_in_flight；其他=400 delivery_not_replayable，:1143-1158）；新行沿用原 payload（改 delivery_id）、ewh_replay_of 指向原行；DB `uq_ewh_delivery_replay_inflight` 同原行并发唯一（:1056-1061 注释→23505=409 idempotency_conflict）
- 成功响应: 200 `{delivery_id(新), replay_of, enqueued...}`（replay_insert_system :1160+；属投递元数据回执）
- 失败→错误码: 400 invalid_request（in_flight/not_replayable/空 id）；404 resource_not_found（非本 system 行）；409 idempotency_conflict；500 兜底
- DB 副作用: 新 `enterprise_webhook_delivery` 行（system 腿 esys bot_id）；幂等行 `enterprise_webhook_replay`
- 幂等: required（routes:582-591）

### INT-55 — POST /api/internal/v1/integration/webhook/test-delivery
- handler: 同 handler（action=test_delivery，router:2872-2874；handler:190-202）→ `enterprise_webhook_logic:emit_ping_tx/2`
- path/query: 无；body: 无内容（digest 对 #{}；实现忽略任何 body）
- 条件: is_system_ctx→读 (org,system) 配置 url；url 空=400 endpoint_not_configured（wh_logic:901-926）；SSRF 即时 pin（:930-985）；事件 `webhook.ping`（?EVENT_PING，**不在订阅白名单**，:97-101）；幂等键 `evt-<event_id>` 同 ping 去重（duplicate→200 enqueued:false）
- 成功响应: 200 `{delivery_id, event_type:"webhook.ping", enqueued: true|false, endpoint_generation}`（:962-980）
- 失败→错误码: 400（endpoint_not_configured / ssrf_or_invalid_url）；409 idempotency_conflict
- DB 副作用: `enterprise_webhook_delivery` 行（owner_integration_system_id）；审计 `webhook.test_delivery`（audit_test_delivery 同事务 REQUIRED，:1019-1031 同构）；信封 v2（ENVELOPE_V2_KEYS 含 source{kind,id,display}，:113-121）；幂等行 `enterprise_webhook_ping`
- 幂等: required（routes:592-600）

### INT-56 — POST /api/internal/v1/conversations/{conversation_id}/notifications
- handler: `enterprise_notification_handler`（router:2877-2879；handler:45-84）→ `enterprise_notification_gate:assert_tx/3`
- path 参数: `conversation_id` — 十进制整数串；handler `binary_to_integer`（**无 TSID 上界/正数门**，负/超大值落到 gate=404，handler:163-174；非数字=0→404）
- body 参数表: **开放形状**（骨架期：无必填字段、载荷不持久化）；黑名单 13 键任一出现即拒（INV-5 fail-loud）:

| 禁止字段（出现即 400 invalid_request） | 证据 |
|---|---|
| sender_mode, sender_user_id, sender_display_name, sender_name, system_name, display_name, system_display_name, as_user_id, actor_user_id, application_id, contact_id, organization_id, workspace_id | handler:28-43 ?FORBIDDEN_BODY_KEYS；:65-82, 176-181 |

- 条件: 仅 ibs_（domain=integration_system，org_policy=binding，routes:606-621）；ADR-07 门=同事务**首条只读 SELECT**：conversation 不存在/跨 org=404 resource_not_found（O-07 同码）；无开放会话（`status <> 'closed'` 逐字，queued/active 均开放）=409 cs_session_required（gate:22-50；err:54-55, 75）；已关闭会话视为无、不隐式重开；O-01 门拒**零** `message.enterprise.failed` webhook；O-10 门拒零审计行；O-08 幂等 replay 直接回存证响应、不再过门（handler:146-149）
- 成功响应: 200 `{accepted:true, conversation_id, notification:"accepted"}`（受理回执即骨架合同面，handler:103-121）
- 失败→错误码: 400 invalid_request（黑名单/幂等 key 缺失）；404；409 cs_session_required / idempotency_conflict
- DB 副作用: 受理路径仅幂等行 `enterprise_notification`（受理后载荷持久化映射归 INT01 O-06，暂无消息/投递写入）；拒绝路径事务内零写（gate 纯只读谓词在任何写之前）
- 幂等: required（routes:610-621）；digest=POST path(conversation_id) + canonical body
- 备注/DRIFT 候选: handler moduledoc（:6）称禁字段「出现即 422」——实现走 `enterprise_internal_error:reply(<<"invalid_request">>)`=**HTTP 400**（err:70）；422 档位描述与实现不一致（O-04 档位注明归 INT01 冻结，暂以 400 实装）

---

## CONTRACT_DRIFT 候选汇总

1. **INT-51 openapi 缺 requestBody 与 X-Imboy-Organization 头声明**（bundle:21180-21205）：实现要求 body 恰为 `{external_organization_id}` 且与头逐字节相等（binding_logic:12-43），头为 ibs_ 认证层强制（auth:189-203）；对照 SSO 路径（bundle:21330-21340）两处声明齐全。
2. **INT-52 `status` 字段 HTTP 形态缺陷**：`status_of/1` 只匹配原子 enabled/disabled（wh_logic:1840-1842），HTTP JSON 值为 binary→任何显式 status（含合法枚举）400 invalid_webhook_config；openapi:21238-21242 声明 enum enabled|disabled。INT-12 同构（:310）。
3. **INT-50 sender_mode 枚举漂移**：openapi:20539-20545 仅 application|human；实现接受 `system`（msg_logic:222-223）供 ibs_ system 代发。
4. **INT-50 `sender_user_id` application 态语义漂移**：openapi:20546-20548 写「application 模式忽略此字段」；实现为**出现即拒** forbidden_field（BE08 R1-b-B 收紧，msg_logic:190-205）。
5. **manifest actor 单值未更新双域路由**：INT-43/45/46/47/48/49/50 manifest actor=application（manifest:456-520），冻结表 `domain => application_and_integration`（routes:467, 476, 485, 494, 503, 512, 531-533）——ibs_ 凭证可进但 manifest/契约面未标注。
6. **INT-43 `organization.owner_external_user_id` 未入 openapi**：实现允许可选键并校验须命中 persons（sync_logic:641-660，BE17 F-4）；bundle organization schema `additionalProperties:false` 只列 external_id/name/version（bundle:4339-4360）。
7. **INT-34 详情端点对分页 query 参数「校验但忽略」**：实现拒绝未知 query 键并校验 page_size/limit/cursor（cs_seat_handler:24-40 复用 read/4）；bundle:22356+ 未声明 query 参数。
8. **INT-56 禁字段档位**：moduledoc 称 422（handler:6），实装 400 invalid_request（handler:81 + err:70）；O-04 档位冻结待 INT01 收口。
9. **INT-56 conversation_id 校验弱于契约**：openapi:21453-21459 int64 1..2^63-1；handler `binary_to_integer` 无上界/正数门（handler:163-174），异常值下游落 404（行为可用但验证面窄于契约）。
10. **INT-53 page_size 缺省 20 未在 openapi 标注 default**（bundle:21262-21268 只有 minimum/maximum；handler:261 DefaultSize=20）。另 status 非法值静默按无过滤（wh_logic:1787-1795），openapi 未声明该宽容语义。
11. **INT-50 link_card url 必填形态无 2048 上限**（openapi description 已如实自述；`required_url`→valid_url 仅 scheme+host，msg_logic:618-627, 673-682）——记录为已确认实现语义，非缺陷。

## ibs_ 域路由 org_policy 差异要点

| 路由族 | org_policy | 语义（auth:212-254） |
|---|---|---|
| INT-51 integration/bindings | `none` | 头仅形状校验；Ctx 无 organization_id；头/body 字节相等校验移交 handler（REV-SD01 ii）；限流单维 system 键（auth:442-457） |
| INT-43 directory/sync | `bootstrap` | 可用绑定照 binding 解析；真未绑定 (system, ext org) 放行 Ctx 带 raw `external_organization_id` 供单事务首同步 bootstrap；已存在但不可用（pending/disabled/revoked/expired）绑定维持拒绝不复活（auth:229-244 + sync_logic:157-190） |
| INT-52/53/54/55/56 webhook+notifications | `binding`（默认） | X-Imboy-Organization 必填→绑定解析为内部 org_id 注入 Ctx；无绑定=拒绝（业务面表现 403/404 档） |
| INT-45..49 directory 读/成员 | domain=application_and_integration | 双域；App 域 organizations 列表走 organization_id=0 全量语义（read_logic:100-101）；ibs_ 域一律绑定 org |
| INT-50 | domain=application_and_integration | 双域 + sender_mode=application_human；system 态 sender 仅 ibs_ Ctx 可用（msg_logic:264-270） |

（其余本批 24 op 中 INT-33..42 为 App 单域：routes 无 domain 字段=application，ibs_ 凭证访问返回 404 resource_not_found，auth:340-351 无 oracle 同码。）
