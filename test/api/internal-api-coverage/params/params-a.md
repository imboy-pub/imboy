# IMBoy Internal API 参数盘点 A1-a（params-a）

- 仓库基线: `_task_worktrees/imboy-intapi-cov`（imboy Erlang 仓, cc76d61e4）
- 只读分析; 所有行号以该工作树为准。路径简写: 全部相对仓库根。
- 公共链路（所有 16 个 operation 共享）:
  - 路由真源冻结表: `src/api/enterprise_internal_routes.erl`（method+path+rate_bucket+idempotency+sender_mode+domain+org_policy）
  - cowboy 接线: `src/imboy_router.erl:2828-2950`（`enterprise_internal_routes()` → cowboy 三元组; scope/rate 不在此重抄）
  - 中间件: `src/api/enterprise_internal_middleware.erl`
    - body 读取上限 **1 MiB**（`middleware:57-58`, 超限/读取失败 → `invalid_request`）
    - 路径绑定 TSID 收敛: `middleware:168-186`（group_id/workspace_id/project_id/channel_id/business_identity_id → `elib_tsid:from_binary`, 失败=`invalid_tsid` → `invalid_request`, `middleware:82-84`）; **delivery_id 不在白名单, 保持 binary**
    - correlation_id = Idempotency-Key（缺失时随机 128-bit hex）, `middleware:144-153`, 仅进审计 detail
  - HMAC 签名（全部 operation）: `src/api/enterprise_internal_signature.erl`
    - 必带 header: `X-Imboy-Credential`（`ib_int_`/`ibs_` + 1..24 数字, `:59-60`）、`X-Imboy-Timestamp`（1..12 位数字, |now|≤300s, `:34-38`）、`X-Imboy-Nonce`（16..128, `[0-9a-zA-Z_-]`, `:39-40`）、`X-Imboy-Signature`（`sha256=`+64 小写 hex, `:99-101`）
    - canonical 参与签名的可选业务 header: `X-Imboy-Organization`、`Content-Type`、`Idempotency-Key`（`:64-80`）
    - `X-Imboy-Organization`: ibs_ 域**必带**（1..255 字节、无控制字符, `src/logic/enterprise_internal_auth.erl:189-203`）; ib_int_ 域可选（缺失时服务端绑定解析, `auth:146-156`）
  - Idempotency-Key gate（INV-7）: idempotency=required 的路由必带, 1..128 可打印 ASCII, 违例 400 `invalid_request`（`src/logic/enterprise_internal_auth.erl:472-487`; `src/logic/enterprise_internal_idempotency.erl:175-181`）
  - body JSON 解析: `src/api/enterprise_internal_request.erl:10-20`（jsone:decode; 非法/非 map → `#{}` 空参 → 各 handler 的 required 校验拒绝）
  - 幂等 digest 公式: SHA-256(method ++ 具体路径 ++ "\n" ++ canonical_json(body))，同 key 异 body → `idempotency_conflict`(409)（`enterprise_internal_idempotency.erl:55-74,166-168`; replay 附 `Idempotent-Replayed` 头, 各 handler `replay_json_body`）
  - 统一错误信封: `src/api/enterprise_internal_error.erl:37-76`（17 个 stable 码→HTTP 映射; 信封 `{"error":{"code","message"}}`）

---

### INT-01 — GET /api/internal/v1/application
- handler: `enterprise_application_handler`（接线证据 `src/imboy_router.erl:2832`; 冻结表 `src/api/enterprise_internal_routes.erl:54-60`: GET, rate=internal_read, idempotency=not_required, sender_mode=none）
- path 参数: 无
- query 参数: 无
- header 参数: 无业务 header（仅公共 HMAC 4 头; idempotency 不要求）
- body 参数表: 无 body（GET）
- 条件必填/互斥/依赖: 无（读自身凭证上下文）
- 成功响应: 200 + 顶层 7 字段 `organization_id, application_id, credential_id, application_key, application, authentication(="hmac"), credentials[]`（`enterprise_application_handler.erl:57-68` self_payload; OpenAPI 同字段 `api/openapi-internal.bundle.yaml:93-134`）
- 失败模式→错误码映射:
  - ctx 缺失（中间件未注入）→ `internal_error`(500)（handler `:49-52`）
  - ops 查询失败 → `internal_error`（`:46-47`）
  - 非 GET → 405 裸文本（`:53-54`）
- DB 副作用: 无写; 只读 `enterprise_internal_ops:application_status`（handler `:38-42`）
- 幂等: not_required; 无 Idempotency-Key 消费
- 备注/CONTRACT_DRIFT 候选: 无（OpenAPI 与 handler 逐字段一致）

### INT-02 — PUT /api/internal/v1/identity-mappings
- handler: `enterprise_identity_handler`（接线证据 `src/imboy_router.erl:2889`; 方法分派 `enterprise_identity_handler.erl:40-46` PUT→bind; 冻结表 `routes.erl:74-84`: PUT, rate=internal_write, idempotency=required, domain=application_and_integration）
- path 参数: 无
- query 参数: 无
- header 参数: `Idempotency-Key` 必带（gate `auth:472-487`; OpenAPI 声明 `openapi:375+` put 分支 required, 1..128 可打印 ASCII）
- body 参数表（OpenAPI `api/openapi-internal.bundle.yaml` internalIdentityBind）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| external_user_id | 是 | string | — | 1..256 字节 | — | `to_bin` 非 binary → undefined → invalid_request | handler `:75`, `:275-276`; logic `validate_external_id` `enterprise_identity_logic.erl:206-212`（?MAX_EXTERNAL_ID_LEN=256 `:34`） |
| user_id | 是 | integer | — | 1..9223372036854775807 | — | 非 integer → invalid_request | logic `validate_user_id` `:214-218` |

- 条件必填/互斥/依赖: user_id 必须是本 Org 成员且 active Human（member_status=active ∧ account_type=0 ∧ user_status=1, `classify_target` `:245-258`）
- 成功响应: 200 + `{external_user_id, user_id, status}`（`mapping_view` `:363-369`）
- 失败模式→错误码映射:
  - external_user_id 空超长/非 binary → `invalid_request`(400)（`:63-64`）
  - user_id 非法 → `invalid_request`（`:60-61`）
  - 非 Org 成员 → `organization_boundary_violation`(403)（`:254-255`）
  - 成员但非 active Human → `identity_not_mapped`(422)（`:252-253`; 竞态分支 `:313-315`）
  - 该 user 已被本 app 其他 external 绑定 → `invalid_request`（`:316-317`）
  - 该 external 已绑其他 user（换绑）→ `resource_conflict`(409)（`:318-319`）
  - body 含 float/不可规范化 JSON → `invalid_request`（handler `:56-58`）
  - 同 key 异 body / pending → `idempotency_conflict`(409)（handler `:113-116`）
- DB 副作用: `enterprise_external_identity_repo:bind_tx/bind_system_tx` upsert（`:266-276`）; `enterprise_application_usage_repo:bump_tx("identity.bound")`（仅 App 域, `:282-290`）; 审计 `enterprise_audit_event_repo:append_tx(action=identity.mapping.bound)` 同事务 REQUIRED_AUDIT（`:293-308`）; webhook `user.mapping.changed` 同事务 emit（`:352-361`）
- 幂等: required; 资源类型 `identity_mapping`; replay 按存储快照字节精确重放（handler `:63-64`, `:111-112`; `enterprise_internal_idempotency.erl:87-137`）
- 备注/CONTRACT_DRIFT 候选:
  - **DRIFT-02a**: OpenAPI `external_user_id`（PUT 分支）未声明 minLength/maxLength，handler 硬限 1..256 字节（`logic:206-212`）

### INT-03 — POST /api/internal/v1/identity-mappings/resolve
- handler: `enterprise_identity_handler`（接线证据 `src/imboy_router.erl:2836-2838`; 冻结表 `routes.erl:85-95`: POST, rate=internal_read, idempotency=not_required, domain=application_and_integration）
- path 参数: 无
- query 参数: 无
- header 参数: 无业务 header（幂等不要求——纯查询）
- body 参数表:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| external_user_ids | 是 | string[] | — | 数组 1..100 项; 每项 1..256 字节 | — | 非 list（含缺失/null）→ invalid_request | handler `:126`; logic `resolve_mappings_tx` `:70-97`; `validate_resolve_batch` `:220-229`（?MAX_RESOLVE_BATCH=100 `:35`）; 每项 `validate_each_external` `:231-240` |

- 条件必填/互斥/依赖: 无
- 成功响应: 200 + `{"mappings": [{"external_user_id","user_id"}, ...]}`——只返回命中项, 未映射项静默缺席（handler `:133-135`; `rows_to_pairs` `:371-379`）
- 失败模式→错误码映射:
  - 空数组 → `invalid_request`（`:222-224`）; 超 100 项 → `invalid_request`（`:225-226`）; 元素非法 → `invalid_request`（`:93-94`）; 非 list → `invalid_request`（`:96-97`）
  - 注意顺序: repo 查询先于批量校验执行（logic `:76-85`——只读查询, 校验失败时结果被丢弃, 无副作用, 但属代码序瑕疵）
- DB 副作用: 无写; 只读 `resolve_tx/resolve_system_tx`（`:76-84`, 按 (org, source_kind, source_id) 作用域）
- 幂等: not_required
- 备注/CONTRACT_DRIFT 候选: OpenAPI 与 handler 一致（`openapi` internalIdentityResolve: minItems 1 / maxItems 100 / item 1..256）

### INT-04 — POST /api/internal/v1/groups
- handler: `enterprise_group_handler`（接线证据 `src/imboy_router.erl:2840`; 冻结表 `routes.erl:96-106`: POST, rate=internal_write, idempotency=required, domain=application_and_integration; 边界=workspace（boundary spec `src/logic/enterprise_internal_boundary.erl:60-61`））
- path 参数: 无
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表（白名单键转 atom, 其余键丢弃: handler `params_to_input/known_key` `:432-449`）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| workspace_id | 是 | integer | — | >0（TSID） | — | 非 int/≤0 → invalid_request | logic `parse_create_input` `enterprise_group_logic.erl:938,943-945` |
| title | 是 | string | — | 1..200 字节 | — | 非 binary/空/超长 → invalid_request | `:39`(?MAX_TITLE_LEN=200), `:947-953` |
| members | 是 | string[] | — | 1..200 项; 每项 1..256 字节 | — | 空数组→invalid_request（F3 F-05 曾炸 500 已修） | `validate_member_batch` `:1006-1014`（?MAX_MEMBERS=200 `:41`; 每项 `:1019-1030`） |
| owner_external_user_id | 否 | string | — | 须 ∈ members | 缺省=hd(members) | 缺省取首个成员; 指定但不在 members → invalid_request | `:941,956-961,975-977` |
| introduction | 否 | string | — | ≤2000 字节 | <<>>（空串） | 非 binary → invalid_request | `:40`(?MAX_INTRODUCTION_LEN=2000), `:942,979-989` |

- 条件必填/互斥/依赖: owner_external_user_id（如给）必须出现在 members 内（`:975-977`）; 未指定时取 members 首个（`:957-960`）
- 成功响应: 200 + `{group_id, workspace_id, owner_user_id, member_count}`（moduledoc `:63`; handler `resource_id_of` 取 `group_id` `:410-414`）
- 失败模式→错误码映射:
  - 任一字段非法 → `invalid_request`（`create_group_tx` `:96-97`; members 空列表曾 case_clause 500, 现 stable invalid_request, 注释 `:963-965`）
  - owner 不在 members → `invalid_request`（owner_not_in_members `:975-977`）
  - workspace 不存在/非本 Org → boundary enforce 拒绝（handler `:55-57` + `enterprise_internal_boundary` workspace kind）
  - 幂等冲突 → `idempotency_conflict`（handler `:374-377`）
- DB 副作用: 建群 + 成员插入（`create_in_workspace`, `:75`）; App 域写 App 归属行, ibs_ 域 origin NULL（`enterprise_source_scope:from_context` `:69-71` 注释 `:68-70`）; 审计 `group.created` 同事务 REQUIRED_AUDIT（`:74-92`）
- 幂等: required; 资源类型 `group`; digest 用固定路径 `/api/internal/v1/groups`（handler `:45`）
- 备注/CONTRACT_DRIFT 候选: OpenAPI（internalGroupCreate）与 handler 一致（title 1..200 / members 1..200 / introduction ≤2000）

### INT-05 — PUT /api/internal/v1/groups/{group_id}/members
- handler: `enterprise_group_handler`（接线证据 `src/imboy_router.erl:2842-2844`; 方法分派 `:75-80`; 冻结表 `routes.erl:107-116`: PUT, rate=internal_write, idempotency=required, domain=application_and_integration; 边界=workspace, 经 `boundary_workspace_tx` 定位群所属 ws（handler `:290-298`））
- path 参数: group_id — TSID; cowboy 注入 binary → 中间件收敛为 integer（`enterprise_internal_middleware.erl:169-171,181-186`）; 非法 TSID → `invalid_request`（`middleware:82-84`）; handler 缺省 0 → logic `locate_group` `invalid_request invalid_group_id`（`enterprise_group_logic.erl:896-908` 中 `_ ->` 分支）
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| external_user_ids | 是 | string[] | — | 1..200 项; 每项 1..256 字节 | — | 缺失/非 list → invalid_request; 空数组 → invalid_request | handler `:98`; logic `parse_member_list` `:993-1004`; `validate_member_batch` `:1006-1014`; 元素 `:1019-1030` |

- 条件必填/互斥/依赖: 全部 external_user_ids 必须已映射（任一未映射 → `identity_not_mapped` 列出全部缺失, `:1033-1037` 注释）且为 workspace active 成员（`precheck add` → `non_ws_member_uids_tx`, `:843-857`; 否则 `invalid_request {not_workspace_members, BadExt}` `:848-850`）
- 成功响应: 200 + `{added, removed, already_member, already_absent, ...}` 聚合（`member_audit_detail` `:181-184`——add 分支 removed/already_absent 为 0 值形态）
- 失败模式→错误码映射:
  - 群不存在/跨 Org/personal/disabled/ws 非.active → `resource_not_found`(404)（`locate_group` `:795-808`——统一不泄露存在性）
  - group_id 非法 → `invalid_request`（`:896-908` 末分支）
  - 未映射 → `identity_not_mapped`(422); 非 ws 成员 → `invalid_request`
  - body 不可规范化 → `invalid_request`（handler `:113-114`）
- DB 副作用: 逐成员 `fold_one_by_one` upsert（`:860+`）; 审计 `group.members.added` 同事务（`:107-127`）; webhook `group.member.changed` 仅 added+removed>0 时 emit（`:161-177`）
- 幂等: required; 资源类型 `group_members`; digest 用**具体群路径**（`members_path` `:313-316`——同 key 换 group_id 必须 digest_conflict）
- 备注/CONTRACT_DRIFT 候选: 无（OpenAPI internalGroupAddMembers 一致: 1..200 项）

### INT-06 — DELETE /api/internal/v1/groups/{group_id}/members
- handler: 同 INT-05（分派 `enterprise_group_handler.erl:77-78`; 冻结表 `routes.erl:117-126`: DELETE, rate=internal_write, idempotency=required, domain=application_and_integration）
- path 参数: group_id — 同 INT-05
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表: 同 INT-05（`external_user_ids` 1..200 项, 每项 1..256 字节; DELETE 带 body 语义, handler `:98`）
- 条件必填/互斥/依赖: **owner invariant**——群 owner（owner_uid）不可移除, 移除后必须仍剩 active 群主（`precheck remove` → `owner_invariant`, `:858-841` 附近; 定义 `:895+`; moduledoc `:129-131`）; remove 不要求仍是 workspace 成员（`:131-132` 注释）
- 成功响应: 200 + `{added, removed, already_member, already_absent}`（同 INT-05 聚合; 已不在群计 already_absent, 幂等重复调用同结果, moduledoc `:131`）
- 失败模式→错误码映射: 同 INT-05; owner invariant 破坏 → stable 拒绝（owner_invariant 分支）
- DB 副作用: 软移除（status≠1）; 审计 `group.members.removed` 同事务（`:135-155`）; webhook `group.member.changed` 同 INT-05 条件 emit
- 幂等: required; 同 INT-05 机制
- 备注/CONTRACT_DRIFT 候选: 无

### INT-07 — POST /api/internal/v1/files/presign
- handler: `enterprise_asset_handler`（接线证据 `src/imboy_router.erl:2846`; 冻结表 `routes.erl:127-134`: POST, rate=internal_write, idempotency=required; 边界=org（boundary spec `enterprise_internal_boundary.erl:66-67`））
- path 参数: 无
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表（handler `params_to_input` 全键 `binary_to_atom` 无白名单, `enterprise_asset_handler.erl:405-412`; logic 按 atom 读取）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| operation | 否 | string | register(缺省)/status/renew | — | register | 非 enum 值落 register 分支 | logic `presign_tx` `enterprise_asset_logic.erl:36-50`（status/renew 分支 `:38-42`） |
| file_name | register 时必填 | string | — | 1..256 字节 | — | 非法 → invalid_request | `valid_name` `:875-878`; register 链 `:88-92` |
| mime_type | register 时必填 | string | 白名单 | 白名单内 | — | 不在白名单 → invalid_request | `mime_allowed(Policy,...)` `:90`（`enterprise_asset_retention_logic`） |
| size_bytes | 否 | integer | — | >0 且 ≤ min(全局, 应用策略) | — | undefined 视为不预检 | `valid_size_hint` `:881-886`; `effective_max_bytes` `:87` |
| client_upload_id | 否 | string | — | 36 字节含 `-`（UUID 形态） | 服务端 gen_v7 | 缺失/空 → 服务端补 UUID | `:37,46-49`; `valid_client_upload_id` `:406-409` |
| object_key | status/renew 备选必填 | string | — | — | — | client_upload_id 与 object_key 均缺 → invalid_request(missing_session_identity) | `id_or_key` `:401-405`; `:130-135,152-155` |

- 条件必填/互斥/依赖: operation=status/renew 时须给 client_upload_id **或** object_key（二者其一）; register 时 file_name+mime_type 必填（OpenAPI anyOf `openapi:10573+` 同构）
- 成功响应: 200（`cache-control: no-store`）+ 稳定登记字段 `{object_key, bucket, mime_type, session_state, client_upload_id, session_deadline, expires_at}` + COMMIT 后追签 `put_url` 与 `upload{transport:"s3_put", method:"PUT", url, required_headers:["Content-Type"]}`（logic `stable_registration` `:355-364`; handler `signed_s3_direct` `:297-325`）; status 操作回只读视图 `{client_upload_id, object_key, session_state, session_deadline, upload_expires_at, can_resume, retry_action}`（`status_view` `:366-383`）
- 失败模式→错误码映射:
  - register 入参非法 → `invalid_request`（`:120-123`）
  - 登记失败 → `service_unavailable`→信封 fail-safe（`:116-120`; 非稳定码落 `enterprise_internal_error` 500 收敛）
  - status/renew 无定位键 → `invalid_request`（`:133-134`）; 非本人 app 会话 → `not_found`→`resource_not_found`（`:140-141`）; 会话过期 → `gone`→handler 410+`resource_conflict`+retry_action=reupload_required（handler `:330-340`）; 终态 → `conflict`/409
  - 签名失败/位置漂移 → `security_gate_closed`(503)+retry_action=retry_same_id（handler `:273,321-325,330-340`）
- DB 副作用: `attach_pending_repo:register_v5_tx` 插入 V5 会话行（`:97-107`）; renew 更新 `renew_capability_tx`（`:170-175`）
- 幂等: required; 资源类型 `enterprise_asset_presign`; **幂等事务只存稳定登记结果（无能力）**, 签名能力在 COMMIT 后（含 replay）由 `post_commit_presign` 重签（handler `:42-57,352-372`——URL 随时钟变, 稳定字段由缓存体保证逐字一致）; 物理重试事务模式 `physical_retry`（`:57,199-201`）
- 备注/CONTRACT_DRIFT 候选: OpenAPI（internalFilePresign）与 handler 一致（operation enum + anyOf 条件必填同构; client_upload_id format uuid≈36 字节含 `-` 略宽, 不计 drift）

### INT-08 — POST /api/internal/v1/files/confirm
- handler: `enterprise_asset_handler`（接线证据 `src/imboy_router.erl:2847`; 冻结表 `routes.erl:135-142`: POST, rate=internal_write, idempotency=required; 边界=org）
- path 参数: 无
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| object_key | 是 | string | — | 须本 (org,app) `eoa/` 域 well-formed | — | 空/非 binary → invalid_request | logic `confirm_tx` `enterprise_asset_logic.erl:429-431`; `well_formed_key` `:437-441` |
| file_hash256 | 否 | string | — | 64 字符 hex（大小写均可） | — | undefined 允许（true 直通） | `valid_hash` `:888-896` |

- 条件必填/互斥/依赖: object_key 必须已 presign 登记（pending 或已 confirm 兼容回读）
- 成功响应: 200 + `{file_id, object_key, size, mime_type}`（moduledoc `:33-35`）
- 失败模式→错误码映射:
  - object_key 域格式坏 → `invalid_request`（`invalid_confirm_input` `:443-445`）
  - 格式好但不属本 (org,app) → `resource_not_found`（`key_not_visible`, `:447-450`——两级裁决不泄露存在性, 注释 `:432-436`）
  - 从未登记 → `not_presigned` 稳定拒绝 + 重传指引, 不静默删对象（`:456-470` 注释）
- DB 副作用: attachment 行转正 + pending 销账 + webhook `file.confirmed` 事件**同事务**（moduledoc `:10-12`; HEAD 核实在事务内, 网络 IO 上限 10s, `:414-421` 注释取舍）
- 幂等: required; 资源类型 `attachment`; replay 按快照重放
- 备注/CONTRACT_DRIFT 候选: 无（OpenAPI internalFileConfirm 一致: pattern 64 hex）

### INT-09 — POST /api/internal/v1/messages/direct
- handler: `enterprise_message_handler`（接线证据 `src/imboy_router.erl:2849`; 冻结表 `routes.erl:143-156`: POST, rate=internal_write, idempotency=required, sender_mode=application_human, domain=application_and_integration; 边界=org（boundary spec `enterprise_internal_boundary.erl:70-71`））
- path 参数: 无
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表（handler `params_to_input` 全键 `binary_to_atom` 无白名单, `enterprise_message_handler.erl:279-286`）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| sender_mode | 是 | string | application/human/**system**（ibs_ 域实际可用） | — | — | 非 enum → invalid_request | logic `resolve_sender_mode` `enterprise_message_logic.erl:189-226`（system 分支 `:222-223`） |
| sender_user_id | sender_mode=human 时必填 | string | — | 1..256 字节（external 语义） | — | application/system 态**出现即拒**（INV-5 收紧） | human `:206-221`; application 拒 `:195-199`; system 拒 `:270-277` |
| recipient_user_id | 是 | string | — | 1..256 字节 | — | 非法 → invalid_request; 未映射 → identity_not_mapped | `resolve_active_identity` `:382-404`; `resolve_active_human` `:361-380` |
| msg_type | 是 | string | text/file/**image/link_card/business_action_card** | — | — | 其他 → invalid_request | `build_payload` `:426-454` |
| content | msg_type=text 时必填 | string | — | 1..4000 字节 | — | 越界 → invalid_request | `?MAX_CONTENT_BYTES=4000` `:17`; `:429-444` |
| object_key | msg_type=file/image 时必填 | string | — | 本 (org,app) 已 confirm 附件 | — | 缺 → invalid_request(object_key_required); 未 confirm → resource_not_found(file_not_confirmed) | `with_confirmed_attachment` `:457-516` |
| title | link_card/business_action_card 必填 | string | — | 1..200 字节 | — | 越界 → invalid_request | `card_text` `:605-610` |
| action_type | business_action_card 必填 | string | — | 1..100 字节 | — | 越界 → invalid_request | `:566-572,605-610` |
| url | link_card 必填; business_action_card 可选 | string | — | scheme http/https, host 非空, ≤2048 字节 | — | 非法 → invalid_request | `required_url` `:624-637`; `valid_url` `:672-683`; `?MAX_URL_LEN=2048` `:18` |
| description | 否 | string | — | 1..2000 字节 | 不携带 | 形状非法静默不带（可选键宽收） | `optional_text` `:612-621` |
| thumb | 否 | string | — | URL, 1..2048 字节 | 不携带 | 非法静默不带 | `optional_url` `:639-651` |
| action_params | 否 | object | — | 序列化后 ≤4000 字节 | — | 非 map → invalid_request | `action_params` `:655-669` |
| width/height | 否（image 才读） | integer | — | >0 才透传 | 不携带 | 非法静默不带 | `:484-499` |
| as_user_id / actor_user_id | 禁止 | — | — | — | — | **出现即拒** invalid_request（INV-5） | `forbidden_alias` `:171-180` |
| sender_display_name / sender_name / system_name / display_name / system_display_name | 禁止 | — | — | — | — | **出现即拒** invalid_request（BE08 五别名, A.3） | `display_alias_present` `:182-187`; `:155-162` |

- 条件必填/互斥/依赖:
  - sender_mode=human ⇏ 缺 sender_user_id（`sender_user_id_required` `:219-220`）
  - sender_mode=application: 须 principal_user_id 存在且 active（`application_sender` `:231-246`; 缺 principal → invalid_request `application_principal_required`; 不活跃 → `application_principal_inactive`）
  - sender_mode=system: Ctx 必须 source_kind=integration_system（App 凭证误用 system → invalid_request `system_source_required`, `:253-298`; 系统停用 → `system_not_active`）
  - msg_type=text/file/image/link_card/business_action_card 各自的字段条件必填见上表
- 成功响应: 200 + `{msg_id, sender_kind, sender_user_id, origin_kind, origin_application_id, accepted_at}`（moduledoc `:34-35`）
- 失败模式→错误码映射:
  - 各参数负例 → `invalid_request`(400)（详上）; sender/recipient 未映射/离职/停用/解绑 → `identity_not_mapped`(422)（`:368-372,389-393`）
  - system 态发群消息在 INT-10 被拒（此处 direct 无此门）
- DB 副作用: `msg_c2c` 插入（`insert_direct_tx` `:50-53`; sender_user_id 仅 human 写入, DB CHECK `(sender_kind='human')=(sender_user_id IS NOT NULL)` `:899-904` 注释）; origin 账本 + 审计 + webhook 事件同事务（`finish_accept` `:13,45-64`）; COMMIT 后离线推送（handler `:192-227`, replay 分支不推送）
- 幂等: required; 资源类型 `enterprise_message`; resource_id=msg 行 row id（handler `:229-241`）
- 备注/CONTRACT_DRIFT 候选:
  - **DRIFT-09a**: OpenAPI `msg_type` enum 仅 `["text","file"]`（internalMessageDirect/Group）, handler 实际支持 `text/file/image/link_card/business_action_card`（`enterprise_message_logic.erl:426-454`, V3-23 白名单扩展）
  - **DRIFT-09b**: OpenAPI `sender_mode` enum 仅 `["application","human"]`, handler 实际接受 `<<"system">>`（ibs_ 域, `enterprise_message_logic.erl:222-223`）; 冻结表 sender_mode=application_human 亦未含 system
  - manifest INT-09 `persistence` 字段与 DB 一致; sender 禁字段族（五别名/as_user_id/actor_user_id）未进 OpenAPI schema（仅 INV-5 注释提及）——契约层无枚举表达

### INT-10 — POST /api/internal/v1/groups/{group_id}/messages
- handler: `enterprise_message_handler`（接线证据 `src/imboy_router.erl:2850-2852`; 冻结表 `routes.erl:157-166`: POST, rate=internal_write, idempotency=required, sender_mode=application_human, domain=application_and_integration; 边界=workspace——先 `boundary_workspace_tx` 定位群所属 ws 再 enforce（handler `:77-87`））
- path 参数: group_id — TSID（中间件收敛 integer, `middleware:169-171`; handler 缺省 0 → `group_tx` guard `is_integer(GroupId), GroupId > 0` 失败 → `invalid_request input_not_map` 形态, `enterprise_message_logic.erl:88,121-122`）
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表: 同 INT-09（sender_mode/sender_user_id/msg_type/content/object_key/title/action_type/url/description/thumb/action_params/width/height + 禁字段族）; **无 recipient_user_id**（目标即群）
- 条件必填/互斥/依赖: 同 INT-09, 另加:
  - human sender 须为目标 Workspace 成员 + 群 active 成员（`sender_group_authorized` `:424-442`; 非 ws 成员 → `organization_boundary_violation {sender_not_workspace_member,...}`; 非群成员 → `organization_boundary_violation sender_not_group_member`）
  - system sender 群目标一律拒（白名单配置面未落地, fail-closed → `organization_boundary_violation system_group_scope_denied`, `:406-410` 注释 `:398-405`）
  - 群所在 Workspace 须 active（`group_tx` `:98-111`——ws 非.active → `resource_not_found workspace_not_active`）
- 成功响应: 200 + 同 INT-09 形态（msg_id 等; `group_payload_and_insert` `:124-142`）
- 失败模式→错误码映射: 同 INT-09 + 群不存在/跨 Org/personal/disabled → `resource_not_found group_not_found`（`:113-114`）; ws archived → `resource_not_found workspace_not_active`（`:110-111`）
- DB 副作用: `msg_c2g` 插入（`insert_group_tx` `:129-131`）; 审计/webhook/推送同 INT-09（推送目标=群 active 成员, handler `:219-227` 注释）
- 幂等: required; digest 用具体群路径（handler `group_path` `:164-167`——同 key 换 group_id → digest_conflict）
- 备注/CONTRACT_DRIFT 候选: 同 DRIFT-09a/09b（同一 body schema 复用）

### INT-11 — POST /api/internal/v1/friend-requests
- handler: `enterprise_friend_request_handler`（接线证据 `src/imboy_router.erl:2854-2856`; 冻结表 `routes.erl:167-174`: POST, rate=internal_write, idempotency=required, sender_mode=human）
- path 参数: 无
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表（白名单键: handler `:195-210` 仅 3 键, 其余丢弃）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| sender_user_id | 是 | string | — | 1..256 字节 | — | 非法 → invalid_request | logic `validate_input` `enterprise_friend_request_logic.erl:136-157`; `valid_external` `:159-161`（?MAX_EXTERNAL_ID_LEN=256 `:30`） |
| target_user_id | 是 | string | — | 1..256 字节; ≠ sender | — | 非法/自发 → invalid_request | `:141-147` |
| greeting | 否 | string | — | ≤500 字节 | <<>> | 非 binary → invalid_request | `?MAX_GREETING_LEN=500` `:31`; `:148-154` |

- 条件必填/互斥/依赖: sender ≠ target（self_request `:145-147`）; 双侧须本 (org,app) 已映射（`resolve_and_create` `:167-178`——sender 未映射 detail=sender_not_mapped, target=target_not_mapped, stable 码同一）
- 成功响应: 200 + `{request_status: "pending", sender_user_id, target_user_id}`（`:223-228`——只创建 pending, 无自动接受, moduledoc `:14-18`）
- 失败模式→错误码映射:
  - 已是好友/已申请/被拉黑 → `invalid_request`（`gate_and_insert` `:206-212`: already_requested/already_friends/blocked 皆归 invalid_request）
  - 未映射 → `identity_not_mapped`(422)（`:173-177`）
- DB 副作用: `user_friend` status=0 pending 行（`insert_pending_tx` `:218-221`）; 审计 `friend_request.created` 同事务 REQUIRED_AUDIT（`:56-63,78-97`; resource_id=null——user_friend 无 TSID 主键, 注释 `:75-77`）; COMMIT 后 best-effort S2C 通知 apply_friend（handler `:94-97`, logic `notify_request` `:103-121`; 失败只记日志）
- 幂等: required; 资源类型 `friend_request`; resource_id 恒 null（handler `:82-84`）
- 备注/CONTRACT_DRIFT 候选: 无（OpenAPI internalFriendRequestCreate 一致: greeting ≤500）

### INT-12 — PUT /api/internal/v1/webhook
- handler: `enterprise_webhook_handler`（接线证据 `src/imboy_router.erl:2858`; 冻结表 `routes.erl:175-182`: PUT, rate=internal_write, idempotency=required; 边界=none（boundary spec `enterprise_internal_boundary.erl:76-77`——应用自属面））
- path 参数: 无
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表（handler `params_to_input` 全键 `binary_to_atom` 无白名单, `enterprise_webhook_handler.erl:405-412`）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| url | 是 | string | — | ≤2048 字节; 另过 SSRF guard（协议/主机/IP/DNS pin） | — | 非法 → invalid_request | logic `configure_tx` `enterprise_webhook_logic.erl:307-338`; `valid_url` `:1829-1832`（只限大小）; `bot_webhook_guard:validate_and_pin` `:316-318` |
| events | 是 | string[] | 白名单 8 值: message.enterprise.accepted / message.enterprise.failed / message.enterprise.delivered / message.enterprise.read / group.member.changed / user.mapping.changed / cs.session.changed / file.confirmed | 项数 ≤ 白名单长度（≤8） | — | 非 list/含白名单外值 → invalid_request | `?EVENTS_WHITELIST` `:77-91`; `valid_events` `:1834-1839` |
| status | 否 | string | enabled/disabled | — | enabled | 其他值 → status=invalid → invalid_request | `status_of` `:1840-1842`; 读取 `:310` |
| rotate | 否 | boolean | — | — | false | 仅 `true` 字面为真 | `Rotate = maps:get(rotate,...)=:=true` `:311` |

- 条件必填/互斥/依赖: 无显式互斥; rotate=true 或首次配置时生成并**一次性**回显 `secret`（`maybe_rotate` `:381-403`; `new_secret` `:1845-1848` `whsec_`+32B base64url; `no_key` → `security_gate_closed webhook_secret_key_missing`）
- 成功响应: 200 + `{url, events, status, secret_rotated, endpoint_generation, secret?}`（`result` `:425+`; `configured_reply` `:405-411`——代际回填失败则整体 `internal_error` 回滚, 注释 `:398-404`）
- 失败模式→错误码映射:
  - url/events/status 非法 → `invalid_request`（`:311-314,335-338`）
  - SSRF 命中 → `invalid_request {ssrf_or_invalid_url, Reason}`（`:329-331`）
  - 无 principal → `invalid_request application_principal_required`（`:371-373`）
  - secret 密钥缺失 → `security_gate_closed`(503)（`:390-392`）
- DB 副作用: `upsert_config_tx` + `set_secret_tx`（rotate/首次）+ `bump_generation_tx` + 审计 `audit_configure` 同事务 REQUIRED_AUDIT（`:316-334,398-411`）
- 幂等: required; 资源类型 `enterprise_webhook_config`; resource_id 恒 null（handler `:87-95`）
- 备注/CONTRACT_DRIFT 候选:
  - **DRIFT-12a**: `api/internal/v1/manifest.yaml:172` INT-12 `events_whitelist` 仅 4 值 `[message.enterprise.accepted, message.enterprise.failed, group.member.changed, file.confirmed]`, 代码白名单已扩到 **8 值**（`enterprise_webhook_logic.erl:77-91`）——manifest 落后; OpenAPI（internalWebhookConfigure）与代码一致（8 值）

### INT-13 — POST /api/internal/v1/webhook/deliveries/{delivery_id}/replay
- handler: `enterprise_webhook_handler`（接线证据 `src/imboy_router.erl:2859-2861`; 冻结表 `routes.erl:183-190`: POST, rate=internal_write, idempotency=required; 边界=none）
- path 参数: delivery_id — binary（**不在** TSID 收敛白名单, 保持 binary, `middleware:168-179`; logic 收空/非 binary → `invalid_request invalid_delivery_id`, `enterprise_webhook_logic.erl:1081-1083`）
- query 参数: 无
- header 参数: `Idempotency-Key` 必带
- body 参数表: 无（digest 对 `#{}` 计算——空 body; handler `:128-134`）
- 条件必填/互斥/依赖: delivery 必须属于本 Application（ownership 三元组 org/app/principal 复核 + 配置 active, `replay_owner_ok` `:1099-1130`; 失败统一 `resource_not_found` 不泄露存在性）
- 成功响应: 200 + 新 delivery 行视图（新 delivery id, 原 event id 保留——manifest `:177`; `replay_finalize` `:1085+`）
- 失败模式→错误码映射:
  - delivery 不存在/他属 → `resource_not_found`（`:1067-1078`; 指标 metric_replay(rejected)）
  - delivery_id 空/非法 → `invalid_request`（`:1081-1083`）
- DB 副作用: 插入新 delivery 行（replay 挂点 `replay_finalize`）; 并发同源行重放由唯一索引 `uq_ewh_delivery_replay_inflight` 仲裁成 idempotency_conflict（handler moduledoc `:19-23`）
- 幂等: required; 资源类型 `enterprise_webhook_replay`; 幂等资源=新 delivery 行, key=replay-<新id> 天然唯一; Idempotency-Key 在 begin_tx 层兜底重放原结果（moduledoc `:19-23`; handler `:141-188`）
- 备注/CONTRACT_DRIFT 候选: OpenAPI delivery_id 声明 `type: string, minLength: 1` 与 handler 一致

### INT-14 — POST /api/internal/v1/oa/sso/exchange
- handler: `enterprise_oa_sso_exchange_handler`（接线证据 `src/imboy_router.erl:2881-2883`; 冻结表 `routes.erl:191-198`: POST, rate=internal_sso, idempotency=**single_use_code**（code 即幂等键, 重放=拒绝; 豁免 Idempotency-Key gate, `auth:472-487` else 分支））
- path 参数: 无
- query 参数: 无
- header 参数: 无业务 header（Idempotency-Key 不要求）
- body 参数表:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| code | 是 | string | — | 前缀 `oa_sso_`, 整体 8..128 字节, `[A-Za-z0-9_-]` | — | 非法 → invalid_request | logic `validate_exchange_params` `enterprise_oa_sso_logic.erl:295-308`; `valid_code` `:617-624` |
| redirect_uri | 是 | string | — | >8 且 ≤2048 字节; `https://` 前缀; 禁 `#`; host 非空 | — | 非法 → invalid_request | `valid_redirect_uri` `:596-607`; `valid_host_head` `:609-618` |
| nonce | 是 | string | — | 16..128 字节 `[A-Za-z0-9_-]` | — | 非法 → invalid_request | `valid_nonce` `:623-630`（注释 `:621-622`） |

- 条件必填/互斥/依赖: code 行四元组绑定 (application_id, redirect_uri, nonce) + 未过期 + 未消费, 全部一致才消费（`exchange_with_row` `:461-490`——BindingOk 任一不满足统一 `resource_not_found` 不泄露具体原因, 注释 `:455-459`）
- 成功响应: 200 + **裸 JSON payload 五字段** `{organization_id, application_id, user_id, external_user_id, consumed_at}`（handler `:53-55`; `exchange_payload` `:562-571`——无错误信封形态差异: 成功裸体, 失败 stable 信封）
- 失败模式→错误码映射:
  - 语法非法 → `invalid_request`(400)（`:301-306`）
  - 未知 code / 绑定不匹配 / 已消费（重放） → `resource_not_found`(404) 统一不透明拒绝（NEG-01, `:444-447`; `:479-489`）
  - 权限复核失败 → `invalid_credential`/`credential_expired`/`application_disabled`（`lock_authority_tx` `:167-205`）
  - 审计失败 → `internal_error` 且整体回滚（code 停留 issued; INT-BE-03 REQUIRED_AUDIT, `:227-241`）
- DB 副作用: `consume_tx` CAS 单次消费（`:491+`）; 审计 `oa.sso.exchanged` 同事务（`audit_exchange` `:248-266`——detail 无 code/nonce 原文/digest）
- 幂等: single_use_code——CAS 保证; 重放已消费 code → 404 拒绝（非 replay 响应）, 无业务变更无审计行（`:228-232` 注释）
- 备注/CONTRACT_DRIFT 候选:
  - **DRIFT-14a**: OpenAPI（internalOaSsoExchange）code/redirect_uri/nonce 仅 `type:string` 无长度/字符集/前缀约束; handler 硬限 `oa_sso_` 8..128 / https ≤2048 禁 fragment / nonce 16..128（`enterprise_oa_sso_logic.erl:617-630`）——契约弱于实现（非冲突, 约束缺失记录）

### INT-44 — POST /api/internal/v1/oa/login/tickets
- handler: `enterprise_oa_login_handler`（接线证据 `src/imboy_router.erl:2880`; 冻结表 `routes.erl:46-52`: POST, rate=internal_sso, idempotency=not_required——单次工件自幂等）
- path 参数: 无
- query 参数: 无
- header 参数: 无业务 header
- body 参数表（`validate_issue`, logic `enterprise_oa_login_logic.erl:273-287`）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| external_user_id | 是 | string | — | 1..256 字节 | — | 缺失→<<>>→invalid_request | `:274,278-284` |
| intent | 是 | string | login / link | — | — | 其他 → invalid_request | `:275,280` |
| code_challenge | 是 | string | — | 恰 43 字符 `[A-Za-z0-9_-]` | — | 非法 → invalid_request | `valid_token(Challenge,43,43)` `:281`; `valid_token` `:289-292` |
| code_challenge_method | 是 | string | 仅 S256 | — | — | 非 S256 → invalid_request | `:279-280` |

- 条件必填/互斥/依赖: 无（凭据上下文来自 HMAC Ctx: application_id/credential_id, `issue` `:5-29`）
- 成功响应: 200 + `{"ticket": <43 字符 base64url>, "expires_in": 60}`（`:25`; `elib_response:success` 信封）
- 失败模式→错误码映射:
  - 参数非法 → `invalid_request`(400)（`validate_issue` `:284`; handler `machine_error` `:37`）
  - org 边界（authority 复核） → `organization_boundary_violation`(403)（`machine_error` `:36`）
  - DB/审计失败 → `internal_error`（`machine_error` `:39`）
- DB 副作用: `enterprise_oa_login_repo:issue_tx` 插入 digest 化 ticket 行（`issue` `:13-22`）; 审计 `oa.login_ticket_issued` 同事务（`:23`）; authority 双复核（`:11,24`）
- 幂等: not_required——ticket 为单次工件, 无 Idempotency-Key gate
- 备注/CONTRACT_DRIFT 候选: 无（OpenAPI internalOaLoginIssue 与 validate_issue 逐字段一致: 43/43 + charset + intent enum + 256）

### GI-31 — POST /api/internal/v1/sso/login/tickets
- handler: `enterprise_sso_issue_handler`（接线证据 `src/imboy_router.erl:2893`; 冻结表 `routes.erl:65-73`: POST, rate=internal_sso, idempotency=not_required, sender_mode=none, **domain=application_and_integration**）
- path 参数: 无
- query 参数: 无
- header 参数: `X-Imboy-Organization` —— ibs_ 域必带（1..255 字节无控制字符, `auth:189-203`）; ib_int_ 域可选（绑定解析, `auth:146-156`）
- body 参数表（handler `enterprise_sso_issue_handler.erl:26-29` 平面四键）:

| 字段 | 必填 | 类型 | 枚举 | 长度/数值界 | 默认 | null 语义 | 验证证据 |
|---|---|---|---|---|---|---|---|
| assertion | 是 | string（9 行 \n 连接文本） | — | 行结构: IMBOY-ASSERTION-V1 / sha256 / iss / ext_org(1..255) / ext_sub(1..256) / iat(10 位数字) / exp(10 位数字) / jti(16..128 `[A-Za-z0-9_-]`) / aud(1..128 可打印 ASCII); 各行禁 \n | — | 格式坏 → assertion_format_invalid | handler `:26,32`; logic `parse_assertion` `enterprise_sso_logic.erl:115-145`; 常量 `:48-56`; `valid_field/valid_jti/valid_aud` `:146-158` |
| assertion_signature | 是 | string | — | `sha256=` + 64 小写 hex（HMAC-SHA256 of 断言原文, 常时比较） | — | 不匹配 → assertion_signature_invalid | handler `:27,33`; `sign_assertion` `:84-88`; `verify_order` ③ `:205-271` |
| code_challenge | 是 | string | — | 恰 43 字节 | — | ≠43 → assertion_format_invalid(400) | handler `:28,35` |
| code_challenge_method | 是 | string | 仅 S256 | — | — | 其他 → assertion_format_invalid | handler `:29,36` |

- 条件必填/互斥/依赖: 验证序唯一（②格式→③签名+iss=凭证前缀→④时间窗 exp>now ∧ exp-iat≤300 ∧ iat≤now+300→⑤aud 注册集合（缺省拒绝含 `'*'`）→⑥jti nonce 预留（ON CONFLICT=replay）→⑦ext_org==绑定登记逐字节→⑧唯一映射解析 G-6）——`enterprise_sso_logic.erl` moduledoc `:11-23` 与 `verify_order` `:200-279`
- 成功响应: 200 + `{"ticket": "sso_"+43 base64url, "expires_in": 60}`（`resolve_and_issue` `:281-309`; ?TICKET_PREFIX/`?TICKET_TTL` `:57-58`; handler `:46-57`）
- 失败模式→错误码映射（**专用信封** `{"error":{"code","message":code}}`, 非 17 stable 码表, handler `reply_error` `:71-84`）:
  - 形态校验任一失败 → `assertion_format_invalid`(400)（handler `:63-64`）
  - 签名/iss 域不匹配 → `assertion_signature_invalid`(401)（logic `:269-276`）
  - 时间窗未命中 → `assertion_expired`(401)（`:265-267`）
  - aud 未注册 → `audience_mismatch`(401)（`:262-264`）
  - jti 重放 → `assertion_replay`(401)（`:257-259`）
  - ext_org 与绑定不符 → `organization_mismatch`(400)（`:251-254`）
  - 非唯一映射/未映射 → `mapping_conflict` / `identity_not_mapped`（G-6, moduledoc `:20-22`; `resolve_and_issue` 下游）
- DB 副作用: `reserve_assertion_nonce_tx`（jti 预留, `:228-233`）; `insert_ticket_tx` 插入 digest 化 ticket（`:296-309`）; 无审计行（GI-31 不走 REQUIRED_AUDIT 审计链）
- 幂等: not_required——单次工件自幂等（INT-44 同款, 冻结表注释 `:60-63`）; jti nonce 表提供断言层防重放
- 备注/CONTRACT_DRIFT 候选:
  - **DRIFT-31a（重大）**: OpenAPI（integrationSsoLoginTicketIssue, `api/openapi-internal.bundle.yaml:21343+`）body schema 声明**结构化对象** `{iss, ext_org, ext_sub, iat, exp, nonce, aud, signature, code_challenge}`; handler 实际读取**平面字段** `assertion / assertion_signature / code_challenge / code_challenge_method`（`enterprise_sso_issue_handler.erl:26-29`——断言为 9 行 \n 文本）——契约与实现字段名完全不一致
  - **DRIFT-31b**: OpenAPI `code_challenge` 描述 "43..128"; handler 硬限恰 43 字节（handler `:35`）
  - **DRIFT-31c**: OpenAPI 将 `X-Imboy-Organization` 标为 required=true; 冻结表 GI-31 `domain=application_and_integration`——ib_int_（App 域）调用腿该头可选（`auth:146-156` App 分支无此硬门）
  - **DRIFT-31d**: GI-31 错误码族（assertion_format_invalid / assertion_replay / assertion_expired / assertion_signature_invalid / audience_mismatch / organization_mismatch）不在 manifest `stable_error_codes` 17 码表（`manifest.yaml:582-587`; `enterprise_internal_error.erl:37-56`）, 且使用独立信封形态——错误面未收口进冻结码表

---

## 附: 公共错误码（引用）
- 17 stable 码 + HTTP 映射: `src/api/enterprise_internal_error.erl:37-76`; manifest `api/internal/v1/manifest.yaml:582-587` 一致（`integration_system_disabled`/`cs_session_required` 已在两侧）
- INT-13 路径参数 delivery_id 的 OpenAPI 类型 `string`（非 TSID 整数）——与中间件白名单豁免一致（`enterprise_internal_middleware.erl:168-179`）

## 参数数量统计（body 业务字段, 不含公共 HMAC 头/Idempotency-Key）
| Op | path 参数 | query 参数 | body 字段（含条件必填/禁字段） |
|---|---|---|---|
| INT-01 | 0 | 0 | 0 |
| INT-02 | 0 | 0 | 2 |
| INT-03 | 0 | 0 | 1 |
| INT-04 | 0 | 0 | 5 |
| INT-05 | 1 | 0 | 1 |
| INT-06 | 1 | 0 | 1 |
| INT-07 | 0 | 0 | 6（operation/file_name/mime_type/size_bytes/client_upload_id/object_key） |
| INT-08 | 0 | 0 | 2 |
| INT-09 | 0 | 0 | 18（9 正常字段 + width/height + 2 禁键族 + 5 display 别名 + url 族细分） |
| INT-10 | 1 | 0 | 同 INT-09（17, 无 recipient） |
| INT-11 | 0 | 0 | 3 |
| INT-12 | 0 | 0 | 4 |
| INT-13 | 1 | 0 | 0 |
| INT-14 | 0 | 0 | 3 |
| INT-44 | 0 | 0 | 4 |
| GI-31 | 0 | 0 | 4 |
