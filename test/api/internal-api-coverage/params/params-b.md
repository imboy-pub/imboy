# IMBoy Internal API 参数盘点 B 组（INT-15..INT-32）

- 基线仓库: `/Users/leeyi/project/imboy.pub/_task_worktrees/imboy-intapi-cov`（cc76d61e4，只读分析）
- 路由真源: `src/api/enterprise_internal_routes.erl`（method+path+rate+idempotency+domain 冻结表）；`src/imboy_router.erl:2828-2950` 仅把它映射成 cowboy 三元组（同 path 多方法在 handler 内分派）。
- 认证/中间件: `src/api/enterprise_internal_middleware.erl`（HMAC 认证、body 预读 ≤1MiB :57-58、路径绑定 TSID 收敛 :168-186、ctx 注入 :126-141）；幂等 gate 在 `src/logic/enterprise_internal_auth.erl:472-486`（idempotency=required 路由缺 Key/非法 Key → 400 invalid_request）。
- 通用分页骨架（INT-24/26/27/28/30 等 CURSOR-V2 list family）: `src/api/enterprise_internal_read_page.erl`。
- 免责: 所有断言只覆盖本基线；行号为当前 worktree 行号。

公共背景（适用于所有 18 条）:
- 错误信封: `{"error":{"code","message"}}`，13 个 stable 码（`src/api/enterprise_internal_error.erl`）；INT-23 另有 versioned 迁移码 `cursor_required_v1`（不在 13 码内）。
- path 绑定: cowboy `:group_id` 等段由 middleware 收敛为 TSID 整数（`enterprise_internal_middleware.erl:168-186`），非法段 → 400 invalid_request（:82-84）。
- body 预读: 认证中间件一次性读 ≤1MiB（:57-58），`enterprise_internal_request:params/1`（`src/api/enterprise_internal_request.erl:10-20`）把 JSON object 解码为 map，非 object/非法 JSON → `#{}`（空 body 等价）。

---

### INT-15 — DELETE /api/internal/v1/identity-mappings（body 指定 external_user_id）
- handler: `enterprise_identity_handler`（`src/imboy_router.erl:2889` action=mappings；方法分派 `src/api/enterprise_identity_handler.erl:40-46` DELETE→revoke；冻结表 `enterprise_internal_routes.erl:204-214`，rate internal_write，idempotency required，domain application_and_integration）
- path 参数: 无
- query 参数: 无
- body 参数表:
  | 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
  |---|---|---|---|---|---|---|---|
  | external_user_id | 是（openapi required；handler 读不到则 undefined→invalid_request） | string | — | 1..?MAX_EXTERNAL_ID_LEN（logic `validate_external_id`，`enterprise_identity_logic.erl:206-212`） | — | 非 binary 值被 `to_bin/1` 折叠为 undefined → invalid_request（`enterprise_identity_handler.erl:170,275-276`） | `enterprise_identity_handler.erl:170`；`enterprise_identity_logic.erl:113-114` |
- 条件必填/互斥: 无。注意 body 是对象（非 JSON 数组）；幂等 digest=method+path+规范化 body（`enterprise_identity_handler.erl:153`）。
- 成功响应: 200 `{"external_user_id", "status":"removed", "revoked":true}`（`enterprise_identity_logic.erl:157-161`；openapi `/api/internal/v1/identity-mappings` delete 200 :829-895）；重放附 `Idempotent-Replayed: true` 头（:292-306）。
- 失败模式→错误码: invalid_request（external_user_id 缺失/非 binary/超长 :175-176；body 不可规范化 :155-156）；resource_not_found（无 active 映射，不区分不存在/已撤销 :168-171）；idempotency_conflict（pending :207-208 / digest_conflict :209-210）；internal_error（回滚 :202-204）。
- DB 副作用: `enterprise_external_identity` 软删（unbind_tx/unbind_system_tx status→removed，行保留审计）；App 域 usage bump `identity.revoked`（`enterprise_identity_logic.erl:118-130`）；同事务审计 `identity.mapping.revoked`（:146-153，audit policy `enterprise_internal_audit_policy.erl:179-185` REQUIRED_AUDIT）；旁路 webhook `user.mapping.changed`（resource.id=null，:156,352-361，不阻断主链）。
- 幂等: Header `Idempotency-Key`（1..128 可打印 ASCII，auth gate `enterprise_internal_auth.erl:472-486`）；资源类型 `identity_mapping_revoke`，digest 冲突→409 idempotency_conflict（`enterprise_identity_handler.erl:209-210`），重放按存储快照字节精确回放（:205-206）。
- 备注: ibs_ 域可用（domain 双域，:211-213）；`enterprise_identity_handler.erl:216-228` 的 directory 分支为死代码（该 path 由 enterprise_directory_handler 承接）。

### INT-16 — POST /api/internal/v1/identity-mappings/directory
- handler: `enterprise_directory_handler`（`src/imboy_router.erl:2895-2897` action=mappings；`enterprise_directory_handler.erl:133-141`；冻结表 :216-226，rate internal_read，idempotency not_required，domain application_and_integration）
- path 参数: 无
- query 参数: 无（分页走 POST body，非 query）
- body 参数表:
  | 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
  |---|---|---|---|---|---|---|---|
  | cursor | 否 | string | — | CURSOR-V2 签名串，TTL 24h（`src/lib/enterprise_cursor_v2.erl:69`） | undefined（首页） | 垃圾串/篡改/过期/异族绑定 → 400 invalid_request（不回显原因，`enterprise_directory_logic.erl:199-214`） | `enterprise_directory_handler.erl:185-189` |
  | page_size | 否 | integer | — | 1..100，越界拒绝不截断（`enterprise_directory_logic.erl:176-185`） | 50 | 非整数 → invalid_request | 同上 |
  | workspace_id | 否 | integer | — | >0（`parse_workspace_id` :284-289） | — | 非正整数 → invalid_request | `enterprise_directory_handler.erl:190-193` |
- 条件必填/依赖: 无互斥；workspace_id 进 cursor filter 绑定（`ws_filter` :278-282，换 W 的旧游标必拒）。
- 成功响应: 200 `{"items":[{external_user_id,user_id}], "page_size", "has_more", "next_cursor"}`（`enterprise_directory_logic.erl:40-46,157-162`；openapi `/identity-mappings/directory` :1623+ required items/page_size/has_more/next_cursor）。
- 失败模式: invalid_request（page_size 越界/workspace 非法/cursor invalid）；security_gate_closed（签名密钥缺失 :268-269）；internal_error。
- DB 副作用: 只读 + usage bump `directory.page`（App 域专属，`reply_page` :151-154）。
- 幂等: not_required（无 Idempotency-Key 消费）。
- 备注/CONTRACT_DRIFT 候选（高价值）:
  1. **workspace_id 过滤是"假的"**：`enterprise_directory_repo:page_mappings_tx/5`（`src/repo/enterprise_directory_repo.erl:50-76`）SQL 只按 (organization_id, application_id, status=active) 过滤，**根本不接收 workspace_id**；logic 只把它用于 cursor filter 绑定（:31-49），行集并未按 W 收窄——openapi 描述"按 workspace 过滤（参与业务归属校验与游标绑定）"（bundle :1623 段 workspace_id description），实际不过滤行集。
  2. **无 per-workspace 边界**：同文件 INT-17 的 page_users_tx 有 `workspace_boundary/3`（:60-65），INT-16 的 page_mappings_tx 没有；INT-16 边界仅 org（`enterprise_internal_boundary.erl:92-93`）。跨 W 语义与文档不符。
  3. **ibs_ 域必崩**：路由声明 domain=application_and_integration（routes :223-225），但 `page_mappings_tx`/`reply_page` 硬取 `application_id`（:36,152-154 `app_id/1`），ibs_ Ctx 无该键（`enterprise_internal_auth.erl:617-625` 注释明确 "no application_id key"）→ badarg 500。INT-17 无此问题（路由默认 App-only）。

### INT-17 — POST /api/internal/v1/directory/users
- handler: `enterprise_directory_handler`（`src/imboy_router.erl:2908-2910` action=users；`enterprise_directory_handler.erl:144-152`；冻结表 :227-235，rate internal_read，idempotency not_required，无 domain 键=App-only）
- path 参数: 无
- query 参数: 无（分页走 POST body）
- body 参数表:
  | 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
  |---|---|---|---|---|---|---|---|
  | cursor | 否 | string | — | CURSOR-V2 family `directory_users`，pivot=[正整数 user_id]（:14-15,236-244） | undefined | 非法 → 400 invalid_request | `enterprise_directory_handler.erl:184-193` |
  | page_size | 否 | integer | — | 1..100（`enterprise_directory_logic.erl:176-185`） | 50 | 非整数 → 400 | 同上 |
  | workspace_id | 否 | integer | — | >0；给定时另做 workspace 业务归属校验（`workspace_boundary/3` :292-300 → `enterprise_internal_access_repo:workspace_tx/4` FOR SHARE read 锁 :70-89） | — | — | `enterprise_directory_logic.erl:59-71` |
- 条件必填/依赖: workspace_id 参与游标 filter 绑定（`ws_filter` :278-282）。
- 成功响应: 200 `{"items":[{user_id, external_user_id(null 可), member_role(null 可), member_status(null 可)}], "page_size", "has_more", "next_cursor"}`（logic `user_view` :101-108、repo 投影 :83-107 LEFT JOIN 未映射 external_user_id=NULL；openapi `/directory/users` :4884+）。
- 失败模式: invalid_request / organization_boundary_violation（W 归属不符）/ security_gate_closed / internal_error（`enterprise_directory_handler.erl:170-180`）。
- DB 副作用: 只读 + usage bump `directory.page`（App-only :151-154）。
- 幂等: not_required。
- 备注: 响应只回元数据，不泄露其他 App 的映射（LEFT JOIN 限定本 (org,app) :90-98）。审计政策=REGISTERED_DEVIATION（`enterprise_internal_audit_policy.erl:283-289`）。

### INT-18 — GET /api/internal/v1/groups/{group_id}
- handler: `enterprise_group_handler`（`src/imboy_router.erl:2913` action=group；`enterprise_group_handler.erl:123-125` GET→read_group；冻结表 :237-244，rate internal_read，idempotency not_required）
- path 参数:
  | name | 类型/约束 | 证据 |
  |---|---|---|
  | group_id | TSID 十进制串 → 整数（middleware 白名单收敛 :171-186；非法段 400） | `enterprise_internal_middleware.erl:171,181-186`；openapi minimum 1 / maximum int64 |
- query 参数: 无
- body 参数表: 无（GET 只读）
- 边界: 先 `boundary_workspace_tx` 定位群→workspace_id，再 enforce INT-18 kind=workspace（`enterprise_group_handler.erl:290-298`；`enterprise_internal_boundary.erl:97-98`）。
- 成功响应: 200 `{"group_id","workspace_id","title","owner_user_id","member_count","members":[{user_id,role,status}],"origin"(null 或 {application_id,workspace_id,status,mine})}`（`enterprise_group_logic.erl:209-217,433-439,446-464`；openapi required 含 owner_user_id/members/origin，members item user_id/role/status，bundle :6153 段）；成员行上限 200（?MAX_DETAIL_MEMBERS :50，超限 → invalid_request members_over_limit :221-224）。
- 失败模式: resource_not_found（跨 org/不存在/已归档 :228-229）；invalid_request（成员超上限）；organization_boundary_violation（边界拒绝）；security_gate_closed。
- DB 副作用: 只读。
- 幂等: not_required（无幂等键）。
- 备注: ibs_（系统）调用方 origin 恒 null（不可区分性特性，:443-449）。响应无 `introduction` 字段（openapi 亦未列）——详情不回简介，仅 title。

### INT-19 — PATCH /api/internal/v1/groups/{group_id}
- handler: `enterprise_group_handler`（同 path 方法分派 :126-127；冻结表 :245-253，rate internal_write，idempotency required）
- path 参数: group_id — 同 INT-18
- query 参数: 无
- body 参数表:
  | 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
  |---|---|---|---|---|---|---|---|
  | title | 否（与 introduction 至少一项） | string | — | 1..200 byte（?MAX_TITLE_LEN :39；`valid_title` :500-506） | 缺省保持原值 | null/非 binary → invalid_group_meta 400 | `enterprise_group_logic.erl:237-249,485-498` |
  | introduction | 否（同上） | string | — | 0..2000 byte（?MAX_INTRODUCTION_LEN :40） | 缺省保持原值 | 同上 | :508-514 |
- 条件必填: `{title,introduction}` 双缺 → invalid_request empty_update（:490-492）；handler 只透传 allowlist 键 title/introduction（`known_key` :444-449），**body 里出现 workspace_id/members/owner_external_user_id 等其余已知键被静默丢弃**（unknown key 丢弃 :430-442）。
- 成功响应: 200 `{"group_id","title","introduction","updated":true}`（:264-269；openapi patch 200 同形）。
- 失败模式: invalid_request（空更新/超长/非 binary）；resource_not_found（update_group_meta_tx not_found :273-274）；idempotency_conflict / digest_conflict（handler :374-377）；internal_error。
- DB 副作用: `group` 元数据更新（update_group_meta_tx）；同事务审计 `group.updated`（detail.title_changed，:253-261；audit policy :188-194 REQUIRED_AUDIT）。
- 幂等: Header `Idempotency-Key`（auth gate）；资源类型 `group`；digest 用具体 path（含真实 group_id，换群同 key → 409，`group_path` :318-326 注释）。
- 备注: openapi PATCH requestBody required=true 但 title/introduction 均非必须（至少一项语义在 logic）。openapi 只声明 title/introduction 两键，与 handler allowlist（5 键）不完全一致——多余键静默忽略，无 CONTRACT 冲突但值得 A2 关注。

### INT-20 — PUT /api/internal/v1/groups/{group_id}/members/roles
- handler: `enterprise_group_handler`（`src/imboy_router.erl:2915-2917` action=member_roles；:136-139；冻结表 :254-264，rate internal_write，idempotency required，domain application_and_integration）
- path 参数: group_id — 同 INT-18
- query 参数: 无
- body 参数表:
  | 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
  |---|---|---|---|---|---|---|---|
  | roles | 是 | array<object> | — | minItems 1, maxItems 200（?MAX_MEMBERS :41；`parse_roles_input` :522-534） | — | 非 list → invalid_request roles_not_list | `enterprise_group_handler.erl:262-279` |
  | roles[].external_user_id | 是 | string | — | 非空 binary | — | 缺失/非 binary → invalid_role_entry | `enterprise_group_logic.erl:536-548` |
  | roles[].role | 是 | integer | 1,2,3,5（4=群主不可分配） | — | — | 越枚举 → invalid_request role_not_assignable | :536-548 + ?ASSIGNABLE_ROLES :47 |
- 条件必填/依赖: 目标必须已由本来源映射（active）且为本群 active 成员；目标=群主 → invalid_request cannot_change_owner_role；未映射 → identity_not_mapped；非成员 → invalid_request not_member（:553-573、模块注释 :366-373）。
- 成功响应: 200 `{"group_id","updated":N,"unchanged":M,"members":[{external_user_id,user_id,role,previous_role}]}`（:590-596,601-606；openapi 200 同形，role/previous_role 枚举同 1/2/3/5）。
- 失败模式: invalid_request（roles 空/超 200/形态/枚举/群主/非成员）；resource_not_found（群定位）；identity_not_mapped；idempotency_conflict/digest_conflict；internal_error。
- DB 副作用: `group_member.role` 逐行更新（set_member_role_tx）；同事务审计 `group.member_roles.set`（detail updated/unchanged，:394-406；audit policy :197-203）。
- 幂等: Header `Idempotency-Key`；资源类型 `group_member_roles`；digest path 含真实 group_id（`group_path` set_roles 分支 :319-322）。
- 备注: ibs_ 双域路由但成员解析按来源作用域（resolve_all_mapped/4，:376-387）。重复设置同角色计入 unchanged，业务幂等。

### INT-21 — DELETE /api/internal/v1/groups/{group_id}（归档语义）
- handler: `enterprise_group_handler`（:128-129 DELETE→write_group archive；冻结表 :265-273，rate internal_write，idempotency required）
- path 参数: group_id — 同 INT-18
- query 参数: 无
- body 参数表: 无（handler 对 DELETE body 不读取、不参与 digest? —— digest 仍含 body params：`write_group` :242 `Params = enterprise_internal_request:params(Req0)` 并进 digest，但 logic `archive_group_tx` 忽略 body）
- 条件必填/依赖: **只能归档本 Application 建立的企业群**（origin 归属行 application_id=本 app；系统来源/人类自建群 → invalid_request not_group_owner_application，`own_origin` :466-483）；边界 INT-21 kind=workspace（群所属 W）。
- 成功响应: 200 `{"group_id","archived":true,"already":bool}`（:342-346,356-360；openapi delete 200 同形）。
- 失败模式: invalid_request（非本 app 群）；resource_not_found（find_group_in_org_any_tx not_found :328-329）；idempotency_conflict/digest_conflict；internal_error。
- DB 副作用: `group.status→0`（set_group_status_tx）+ `enterprise_group_origin.archive_tx`（归属行 archived）；归档后 internal 全路径不可见（status=1 过滤，模块注释 :287-293）；同事务审计 `group.archived`（detail.already_archived，:310-317；audit policy :206-212）；无恢复端点（终态）。
- 幂等: Header `Idempotency-Key`；资源类型 `group_archive`；重复归档天然幂等（already=true）。
- 备注: DELETE body 被忽略但进幂等 digest——同 key 不同 body → digest_conflict。

### INT-22 — POST /api/internal/v1/files/governance
- handler: `enterprise_asset_handler`（`src/imboy_router.erl:2919` action=governance；`enterprise_asset_handler.erl:87-118`；冻结表 :274-282，rate internal_write，idempotency required）
- path 参数: 无
- query 参数: 无
- body 参数表（handler `params_to_input` :405-412 对**全部键** `binary_to_atom` 转换，无 allowlist——与 group handler 白名单风格不同）:
  | 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
  |---|---|---|---|---|---|---|---|
  | op | 是 | string | set_retention / hold / release_hold / purge | — | — | 未知 op → invalid_request invalid_op（:195-196） | `enterprise_asset_retention_logic.erl:186-196`；openapi op enum :11616 段 |
  | object_key | 是 | string | — | 非空 binary；必须本 (org,app) 已 confirm | — | 缺失/非 binary → invalid_request object_key_required | :168-180 |
  | retention_days | op=set_retention 时必填 | integer | — | 1..3650（?MAX_RETENTION_DAYS :41） | — | 缺失/越界 → invalid_request invalid_retention_days | :218-236 |
  | reason | op=hold 时必填 | string | — | 1..200 byte（?MAX_HOLD_REASON_LEN :42） | — | → invalid_request hold_reason_required | :238-255 |
- 条件必填/互斥: op 决定其余字段；release_hold/purge 仅需 object_key。lifecycle_state≠live → invalid_request already_deleting（:126-142）。
- 成功响应: 200 治理行回执 `{"file_id","object_key","purged":bool,"purged_at"(null 可),"retention_days"/"held"/"retention_until","hold_state","purge_state","extended_until"(null 可)}`（`row_reply`/`base_reply` :315-343；时间字段经 `public_result` 归一 RFC3339，handler :218-239；openapi 200 required file_id/object_key/purged）。purge 分支回 `{file_id, object_key, purged:true, held:false, purged_at}`（:293-294）。
- 失败模式: invalid_request（invalid_op/object_key_required/invalid_retention_days/hold_reason_required/already_deleting/retention_not_extended/purge_terminal_or_missing/hold_not_active/purge_precondition_failed/already_purged）；resource_not_found（file_not_confirmed，跨 org/app 不泄存在性 :170-178）；idempotency_conflict/digest_conflict；internal_error。
- DB 副作用: `enterprise_attachment_retention` 治理行 upsert/extend/hold/release/purge（:200-309）；purge → 治理终态 + `attachment` 删除意图（intent_purged_delete_tx :282-286）+ usage bump `file.confirmed`（**指标名复用** :287-291）；同事务审计 `file.governance.op`（detail.op，:349-371；audit policy :215-227 REQUIRED_AUDIT）；W3-02 行锁 fn_v5_lock_ordinary_upload（:154-164）。
- 幂等: Header `Idempotency-Key`；资源类型 `enterprise_asset_governance`；**op=purge 走 `with_deadlock_retry_tx`，其余 ordinary**（handler `governance_tx_mode` :144-145,199-201）。
- 备注: purge 不在事务内做网络 DELETE，字节由 Worker 删（:268-312 注释）。回执字段名与 openapi 完全对齐。

### INT-23 — GET /api/internal/v1/webhook/deliveries
- handler: `enterprise_webhook_handler`（`src/imboy_router.erl:2921-2923` action=deliveries；`enterprise_webhook_handler.erl:266-307`；冻结表 :285-292，rate internal_read，idempotency not_required；边界 INT-23 kind=none `enterprise_internal_boundary.erl:80-81`）
- path 参数: 无
- query 参数（**注意：INT-23 不用 enterprise_internal_read_page 骨架，是自家方言**）:
  | name | 类型 | 约束 | 默认 | 证据 |
  |---|---|---|---|---|
  | cursor | string | CURSOR-V2 family `webhook_deliveries`（logic ?CURSOR_FAMILY :149），pivot=[created_at,delivery_id] 双 binary，绑定 org/app/status filter | undefined | `enterprise_webhook_logic.erl:1653-1704` |
  | page_size | integer(query 串转整数) | 1..50（?MAX_PAGE_SIZE :150），越界/非整数 400 invalid_request 不截断 | **20** | handler `page_size_of` :316-329；logic `page_size_opts` :1594-1605 |
  | status | string | pending/retry/success/dead | 不过滤 | `status_filter` :1787-1795 |
  | page / size | **禁止** | 任一出现 → 400 `cursor_required_v1`（versioned 迁移码，非 13 stable 码；handler+logic 双侧守门） | — | handler :309-312,344-363；logic :1590-1592,1548-1550 |
- **status 值不在枚举内的行为**: `status_filter` 对未知值**静默折成 undefined（不过滤）**（:1789-1793），而 openapi status 声明 enum pending/retry/success/dead——未声明 400 行为，属轻微 drift 候选。
- body 参数表: 无
- 成功响应: 200 `{"items":[{delivery_id,event_type,status,attempt_count,webhook_host,ewh_replay_of,ewh_ledger_version,ewh_claimed_at,created_at,updated_at}], "page_size", "has_more", "next_cursor", "summary":{status_counts,attempt_count,retry_count,attempt_rows,dead_letter_count}}`（repo 投影 `enterprise_webhook_repo.erl:488-498`；summary `stats_of` :612-624；logic :1623-1635；无 payload/secret）。
- 失败模式: invalid_request（cursor 五类拒绝/page_size 越界）；`cursor_required_v1` 400（旧 offset 参数）；resource_not_found（delivery_ctx_tx 未配置 principal :2010-2025）；security_gate_closed（签名密钥缺失）；internal_error。
- DB 副作用: 只读（delivery_ctx_tx 只读 application 校验 principal）。
- 幂等: not_required。
- 备注: 与 INT-16/17 的分页参数同名（page_size）但默认值不同（20 vs 50）且上限不同（50 vs 100）；响应信封用 `page_size`（与 INT-24/26/27/28/30 的 `limit` 不同）。

### INT-24 — GET /api/internal/v1/workspaces
- handler: `enterprise_workspace_handler`（`src/imboy_router.erl:2933` action=workspaces；`enterprise_workspace_handler.erl:59-80`；冻结表 :300-308，rate internal_read，idempotency not_required）
- path 参数: 无
- query 参数（CURSOR-V2 标准骨架 `enterprise_internal_read_page`）:
  | name | 类型 | 约束 | 默认 | 证据 |
  |---|---|---|---|---|
  | page_size | string→int | 1..100，越界 400 不截断；与 limit 同传 → 400（不比较值） | 50 | `enterprise_internal_read_page.erl:48-66` |
  | limit | string→int | 同上（v1 兼容别名，已弃用） | 50 | 同上 |
  | cursor | string | family `workspaces`（`enterprise_workspace_logic.erl:9`），pivot={created_at,id}，filter=#{}, 绑定 org/source | undefined | :21 resolve；`enterprise_internal_read_page.erl:87-108` |
- body 参数表: 无
- 边界: INT-24 kind=list → organization_tx（Grant/绑定级 org 检查，`enterprise_internal_boundary.erl:113-114,213-221`）。
- 成功响应: 200 `{"items":[{workspace_id,name,owner_id,version,created_at}], "limit", "has_more", "next_cursor"}`（`enterprise_workspace_logic.erl:75-106`；openapi required items/limit/has_more/next_cursor :15104 段）。已归档不可见（SQL status='active'，`workspace_repo.erl:261-281`）。
- 失败模式: invalid_request（page_size/cursor）；organization_boundary_violation（list 行集 org 检查失败，logic :29-32 映射 `enterprise_group_logic` 同款）；security_gate_closed；internal_error。
- DB 副作用: 只读（handler 结构化访问日志 O/App/route/count :129-152）。
- 幂等: not_required。
- 备注: 冻结表注释称"行集被 Grant 覆盖 W 收窄"（routes :300），实际 SQL 只有 org 过滤（organization_tx 是凭证-组织绑定检查，无逐 W grant 谓词，`workspace_repo.erl:261-281`）——注释口径与实现有出入（检查项，非必然缺陷）。

### INT-25 — GET /api/internal/v1/workspaces/{workspace_id}
- handler: `enterprise_workspace_handler`（`src/imboy_router.erl:2934-2936` action=workspace；:83-100；冻结表 :309-317，rate internal_read，idempotency not_required）
- path 参数:
  | name | 类型/约束 | 证据 |
  |---|---|---|
  | workspace_id | TSID 十进制串→整数；非法 → middleware 400 invalid_request | `enterprise_internal_middleware.erl:172,181-186`；handler `binding_tsid` :118-127 |
- query 参数: 无
- body 参数表: 无
- 边界: **deny precedence 404 先于 403**：先 `locate_active_tx`（org+status='active' 定位，`enterprise_workspace_logic.erl:48-61`；SQL `workspace_repo.erl:226-242`），再 enforce INT-25 workspace 边界（handler :87-97）。
- 成功响应: 200 `{"workspace_id","name","owner_id","version","created_at"}`（`workspace_view` :75-83；openapi :15967 段 required workspace_id/name/...）。
- 失败模式: invalid_request（W≤0）；resource_not_found（跨 org/不存在/已归档同码）；organization_boundary_violation（W 归属不符）；security_gate_closed；internal_error。
- DB 副作用: 只读。
- 幂等: not_required。

### INT-26 — GET /api/internal/v1/groups
- handler: `enterprise_group_handler`（与 INT-04 POST 同 path 单注册，`src/imboy_router.erl:2840` + 方法分派 :36-40；冻结表 INT-26 :318-326，rate internal_read，idempotency not_required）
- path 参数: 无
- query 参数（CURSOR-V2 标准骨架）:
  | name | 类型 | 约束 | 默认 | 证据 |
  |---|---|---|---|---|
  | page_size / limit | string→int | 二选一，1..100，同传 400 | 50 | `enterprise_internal_read_page.erl:48-66` |
  | cursor | string | family `groups`（`enterprise_group_logic.erl:1090`），pivot={created_at,id}，filter=#{} | undefined | :1086-1098 |
- body 参数表: 无
- 边界: INT-26 kind=list → organization_tx（handler `with_boundary` :157；boundary :119-120）。
- 成功响应: 200 `{"items":[{group_id,workspace_id,title,member_count,created_at}], "limit", "has_more", "next_cursor"}`（`group_view` :1142-1150、`group_page_reply` :1160-1182；openapi :5266 段）。
- 失败模式: invalid_request / organization_boundary_violation / security_gate_closed / internal_error（logic :1099-1109）。
- DB 副作用: 只读 + handler 结构化访问日志（:190-201）。
- 幂等: not_required。
- 备注: 行集**定义=本 App 归属群**（inner join enterprise_group_origin o.application_id=$2，`enterprise_group_repo.erl:472-505` BE06 N-5）；ibs_ 分支定义空集（fail-closed :472-476）——但 INT-26 路由无 domain 键，ibs_ 在认证层即拒，该分支为防御死路径。

### INT-27 — GET /api/internal/v1/groups/{group_id}/members
- handler: `enterprise_group_handler`（与 INT-05/06 同 path，`src/imboy_router.erl:2842-2844` + GET 分派 :71-74；冻结表 :327-335，rate internal_read，idempotency not_required）
- path 参数: group_id — 同 INT-18
- query 参数（CURSOR-V2 标准骨架）:
  | name | 类型 | 约束 | 默认 | 证据 |
  |---|---|---|---|---|
  | page_size / limit | string→int | 二选一，1..100 | 50 | `enterprise_internal_read_page.erl:48-66` |
  | cursor | string | family `group_members`（`enterprise_group_logic.erl:1122`），pivot={created_at,id}，**filter=#{group_id}**（跨群游标必拒） | undefined | :1119-1124 |
- body 参数表: 无
- 边界: `boundary_workspace_tx` 群→W，enforce INT-27 workspace（handler :177-183；boundary :122-123）。
- 成功响应: 200 `{"items":[{user_id,role,created_at}], "limit", "has_more", "next_cursor"}`（`member_view_page` :1152-1158、`member_page_reply` :1184-1211；SQL keyset ASC 升序 `enterprise_group_repo.erl:440-466` status=1 only；openapi :7453 段）。
- 失败模式: invalid_request（GroupId≤0/非整数，logic :1139-1140）/ 边界码同 INT-18 / internal_error。
- DB 副作用: 只读。
- 幂等: not_required。
- 备注: 升序家族（created_at ASC, id ASC）——INT-26/24/28/30 均为 DESC，翻页方向不同是冻结口径（repo 注释 :446-452）。

### INT-28 — GET /api/internal/v1/projects
- handler: `enterprise_project_handler`（`src/imboy_router.erl:2937` action=projects；`enterprise_project_handler.erl:35-52`；冻结表 :336-344，rate internal_read，idempotency not_required）
- path 参数: 无
- query 参数:
  | name | 类型 | 约束 | 默认 | 证据 |
  |---|---|---|---|---|
  | workspace_id | string→TSID int | **必填**，非整数/缺失 → 400 invalid_request（handler `list_opts` :83-108 `elib_tsid:from_binary`，纯十进制 1..MAX_ID `src/lib/elib_tsid.erl:782-795`） | — | handler :84-89 |
  | status | string | active / done / all | all | handler :90-97；logic `valid_status` :113-117 |
  | page_size / limit | string→int | 二选一，1..100 | 50 | `enterprise_internal_read_page.erl:48-66` |
  | cursor | string | family `projects`（`enterprise_project_logic.erl:25`），pivot={created_at,id}，**filter=#{workspace_id,status}** | undefined | :47,63-80 |
- body 参数表: 无
- 边界: INT-28 kind=workspace，**W 取自必填 query workspace_id**（handler :45；boundary :125-126,222-227）。
- 成功响应: 200 `{"items":[{project_id,name,owner_id,status,created_at}], "limit", "has_more", "next_cursor"}`（`item_view` :119-127、`page_reply` :137-157；SQL `project_repo.erl:184+` all=不过滤，无 archive 语义）。
- 失败模式: invalid_request（W 缺失/非法/status 非法/cursor invalid/page_size 越界）；organization_boundary_violation（W 归属）；security_gate_closed；internal_error。
- DB 副作用: 只读。
- 幂等: not_required。
- 备注: status=all 时 filter 绑定值为 <<"all">>（:39-44）——游标与 status 绑定一致才可翻页。

### INT-29 — GET /api/internal/v1/projects/{project_id}
- handler: `enterprise_project_handler`（`src/imboy_router.erl:2938-2940` action=project；:57-75；冻结表 :345-353，rate internal_read，idempotency not_required）
- path 参数:
  | name | 类型/约束 | 证据 |
  |---|---|---|
  | project_id | TSID 十进制串→整数；非法 → middleware 400 | `enterprise_internal_middleware.erl:173`；handler `binding_tsid` :120+（同 workspace handler 形态） |
- query 参数: 无
- body 参数表: 无
- 边界: deny precedence 404 先于 403：`locate_tx`（org+workspace active 定位，`enterprise_project_logic.erl:86-99`；SQL join workspace w.status='active'，`project_repo.erl:167-181`）→ 取行内 workspace_id → enforce INT-29 workspace（handler :62-72）。
- 成功响应: 200 `{"project_id","name","owner_id","status","created_at","workspace_id","description"}`（`detail_view` :129-135；openapi :17761 段）。
- 失败模式: invalid_request（ProjectId≤0）；resource_not_found（跨 org/不存在/workspace 非活跃）；organization_boundary_violation；security_gate_closed；internal_error。
- DB 副作用: 只读。
- 幂等: not_required。

### INT-30 — GET /api/internal/v1/channels
- handler: `enterprise_channel_handler`（`src/imboy_router.erl:2941` action=channels；`enterprise_channel_handler.erl:62-79`；冻结表 :354-362，rate internal_read，idempotency not_required）
- path 参数: 无
- query 参数:
  | name | 类型 | 约束 | 默认 | 证据 |
  |---|---|---|---|---|
  | workspace_id | string→TSID int | **必填**，非整数/缺失 → 400 invalid_request（`list_opts` :107-123） | — | handler :109-113 |
  | page_size / limit | string→int | 二选一，1..100 | 50 | `enterprise_internal_read_page.erl:48-66` |
  | cursor | string | family `channels`（`enterprise_channel_logic.erl:25`），pivot={created_at,id}，**filter=#{workspace_id}** | undefined | :37-46,51-70 |
- body 参数表: 无
- 边界: INT-30 kind=workspace，W=必填 query（handler :70；boundary :131-132）。
- 成功响应: 200 `{"items":[{channel_id,workspace_id,name,version,subscriber_count,created_at}], "limit", "has_more", "next_cursor"}`（`item_view` :103-112、`page_reply` :119-139；SQL 强制 scope='workspace' AND status=1，`channel_repo.erl:739-763`）。
- 失败模式: invalid_request（W 缺失/非法/cursor/page_size）；organization_boundary_violation；security_gate_closed；internal_error。
- DB 副作用: 只读。
- 幂等: not_required。

### INT-31 — GET /api/internal/v1/channels/{channel_id}
- handler: `enterprise_channel_handler`（`src/imboy_router.erl:2942-2944` action=channel；:83-98；冻结表 :363-371，rate internal_read，idempotency not_required）
- path 参数:
  | name | 类型/约束 | 证据 |
  |---|---|---|
  | channel_id | TSID 十进制串→整数；非法 → middleware 400 | `enterprise_internal_middleware.erl:174`；handler `binding_tsid` :135-144 |
- query 参数: 无
- body 参数表: 无
- 边界: deny precedence 404 先于 403：`locate_tx`（`enterprise_channel_logic.erl:76-89`；SQL join workspace w.status='active' AND c.scope='workspace' AND c.status=1，`channel_repo.erl:721-737`）→ 行内 workspace_id → enforce INT-31 workspace（handler :87-97）。
- 成功响应: 200 `{"channel_id","workspace_id","name","version","subscriber_count","created_at","description"}`（`detail_view` :114-117；openapi :19063 段）。
- 失败模式: invalid_request（ChannelId≤0）；resource_not_found（跨 org/非 workspace 频道/非活跃）；organization_boundary_violation；security_gate_closed；internal_error。
- DB 副作用: 只读。
- 幂等: not_required。

### INT-32 — POST /api/internal/v1/webhook/test-delivery
- handler: `enterprise_webhook_handler`（`src/imboy_router.erl:2925-2927` action=test_delivery；`enterprise_webhook_handler.erl:195-258`；冻结表 :372-381，rate internal_write，idempotency required）
- path 参数: 无
- query 参数: 无
- body 参数表: 无（"无请求体" handler 注释 :190-194；digest 恒对 `#{}` 计算 :199-203，body 内容不影响幂等；openapi 该 path 未声明 requestBody）
- 条件必填/依赖: 当前 endpoint 必须已配置且 enabled（App 域：principal_user_id>0 + bot config url 非空；未配置 → 400 invalid_request endpoint_not_configured；无 principal → invalid_request no_principal，`enterprise_webhook_logic.erl:901-926`）。
- 成功响应: 200 `{"delivery_id","event_type":"webhook.ping","enqueued":bool,"endpoint_generation"}`（App 域 `ping_emit` :988-1015+，ibs_ 分支 :930-986；openapi :13882 段 required 四键）。enqueued=true 仅表示入箱，不代表对方已接收。
- 失败模式: invalid_request（endpoint 未配置/no principal/SSRF guard 拒绝）；idempotency_conflict（pending）/digest_conflict；internal_error；resource_not_found（ibs_ 无配置行，delivery_ctx 语义）。
- DB 副作用: `bot_delivery` insert（event webhook.ping，idempotency_key=`evt-<event_id>`，SSRF pin host/ip 落行 :991-1014）；同事务审计 `webhook.test_delivered`（App 分支 :1016-1030；audit policy :228-234 REQUIRED_AUDIT resource_type bot_delivery）；metrics emit。
- 幂等: Header `Idempotency-Key`（auth gate required）；资源类型 `enterprise_webhook_ping`；**业务内层另有 `evt-<event_id>` 天然唯一键**，insert duplicate → enqueued=false 返回 :973-980。
- 备注: 边界 INT-32 kind=none（`enterprise_internal_boundary.erl:136-137`）；INT-52..55 system 腿走独立路径族 `/integration/webhook/*`（F-4 冻结，双 actor 不同路径）。

---

## 附：分页方言速查

| API | 输入位置 | 分页键 | 默认/上限 | cursor family | 响应信封键 |
|---|---|---|---|---|---|
| INT-16 | POST body | cursor / page_size | 50 / 100 | identity_mappings（pivot=[external_user_id]） | page_size |
| INT-17 | POST body | cursor / page_size | 50 / 100 | directory_users（pivot=[user_id]） | page_size |
| INT-23 | query | cursor / page_size / status；page+size 禁用 | **20 / 50** | webhook_deliveries（pivot=[created_at,delivery_id]） | page_size |
| INT-24 | query | cursor / page_size+limit(别名,同传400) | 50 / 100 | workspaces（{created_at,id} DESC） | limit |
| INT-26 | query | 同上 | 50 / 100 | groups（DESC） | limit |
| INT-27 | query | 同上 | 50 / 100 | group_members（**ASC**，filter={group_id}） | limit |
| INT-28 | query | cursor / page_size+limit / workspace_id(必填) / status | 50 / 100 | projects（filter={workspace_id,status}） | limit |
| INT-30 | query | cursor / page_size+limit / workspace_id(必填) | 50 / 100 | channels（filter={workspace_id}） | limit |

CURSOR-V2 公共语义：base64url(canonical_json)+"."+base64url(HMAC-SHA256)（`enterprise_cursor_v2.erl`），TTL 24h 冻结（:69）；verify 失败（malformed/tampered/expired/异族 family/org/来源/filter）一律 400 invalid_request 不回显原因；签名密钥缺失 → 503 security_gate_closed（`enterprise_internal_read_page.erl:95-108`）。INT-16/17/23 未走 read_page 骨架，各自实现同语义（logic 内 resolve/binds）。

## 附：CONTRACT_DRIFT 候选清单（按严重度）

1. **INT-16 workspace_id 不生效**（中高）：body workspace_id 只进游标绑定，repo SQL（`enterprise_directory_repo.erl:50-76`）不过滤行集；openapi/manifest 均宣称"按 workspace 过滤"。且与 INT-17 不同，无 per-workspace 业务归属校验。
2. **INT-16 ibs_ 域 500**（高）：路由 domain=application_and_integration（routes :223-225）但 logic 硬取 application_id（`enterprise_directory_logic.erl:36,152-154`；ibs_ Ctx 无该键，auth :617-625）→ badarg。ibs_ 走 INT-16 即 500 internal_error（或直接崩溃回滚），与双域声明矛盾。
3. **INT-23 status 非法值静默忽略**（低）：query status 不在 pending/retry/success/dead 内时折成不过滤（`enterprise_webhook_logic.erl:1787-1795`），openapi 声明 enum 未定义该行为；期望 400 的客户端会拿到全量页。
4. **INT-24 行集收窄口径**（低）：routes 注释"行集被 Grant 覆盖 W 收窄"（`enterprise_internal_routes.erl:300`），实现为 org 级 organization_tx + 全量 active workspaces SQL（`workspace_repo.erl:261-281`），无逐 W grant 谓词；若产品语义=Grant 收窄则文档/注释先行。
5. **响应信封键不一致**（信息）：INT-16/17/23 用 `page_size`，INT-24/26/27/28/30 用 `limit`；openapi 两侧各自一致，但同一 API 面内两种方言并存（每处均有合同背书，非漂移，留意客户端实现）。
6. **INT-19 PATCH 额外键静默丢弃**（信息）：handler allowlist 接收 workspace_id/members/owner_external_user_id 但 logic 只用 title/introduction（`enterprise_group_handler.erl:444-449`、`enterprise_group_logic.erl:485-498`）；openapi requestBody 未列这些键——发送方无从得知被忽略。
7. **INT-22 purge 成功后 usage bump 指标名为 `file.confirmed`**（信息）：`enterprise_asset_retention_logic.erl:287-291`，语义上是额度回收但复用 confirm 计量名；若 usage 报表按指标名解读会重复计数。
8. **INT-21 DELETE body 参与 digest 但被忽略**（信息）：`enterprise_group_handler.erl:242` 把 body 计入幂等 digest，`archive_group_tx` 不读 body——同 key 携带不同 body 会 409 digest_conflict，符合 §11 但对"DELETE 无 body"的直觉客户端是暗坑。
