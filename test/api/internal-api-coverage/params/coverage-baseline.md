# IMBoy Internal API（/api/internal/v1）既有测试覆盖基线 — A1-d 审计

- 仓库: `/Users/leeyi/project/imboy.pub/_task_worktrees/imboy-intapi-cov`（imboy Erlang 基线 `cc76d61e4`）
- 审计日期: 2026-12-08（只读分析；本文件是唯一写入产物）
- 冻结真源: `src/api/enterprise_internal_routes.erl:43-620`（routes/0，57 条）+ `src/imboy_router.erl:2830-2950`（cowboy 映射）
- 数量核验: `enterprise_internal_wiring_http_tests.erl:56,59,101` 断言 `length(Manifest)==57`；ID 集合 = `GI-31 ++ INT-01..INT-56`（wiring:105-109）

## 0. 判定口径

| 维度 | 含义 |
|---|---|
| REAL_HTTP_POSITIVE | 经真 cowboy listener + 与 imboy_app 同序中间件链（`intbe02_http_support.erl:127-135`）的真实 HTTP 200/业务语义响应（禁裸 404 计入，wiring:306-308） |
| PARAM_NEGATIVE | 参数级负例：缺参/类型错/越界/非法枚举/未知字段（粗粒度） |
| PG_ASSERT | 直查一次性 marker PG 验证副作用（非 mock） |
| AUTH_NEGATIVE | HMAC/凭证/域负例（缺头、错签、过期、撤销、禁用、跨域） |
| IDEMPOTENT | 同 key 同 body 重放同响应 / 同 key 异 body 409 / 缺·畸形 key 400 |
| ISOLATION | 跨 Org / 跨凭证 / 跨 Application / 未覆盖 Workspace 拒绝 |

状态口径（本次审计约定）：
- **IMPLEMENTED** = REAL_HTTP_POSITIVE + AUTH_NEGATIVE + PG/行为断言齐备（幂等 required 者含 IDEMPOTENT）。
- **PARTIAL** = 有真实 HTTP 腿但存在明显维度缺口（典型：EUnit 门内仅 401 腿、正例只在 E2E 栈轨道单 happy-path、幂等 required 无重放测试）。
- **NOT_IMPLEMENTED** = 连真实 HTTP 腿都没有（本次无一落入；最接近的是 INT-54，仅有 401/auth-matrix 腿、全仓无正例）。
- **UNKNOWN_REVIEW_REQUIRED** = 证据不确定。

## 1. 57-operation 覆盖映射表

证据缩写：
- **W** = `test/api/enterprise_internal_wiring_http_tests.erl`
- **SUP** = `test/api/intbe02_http_support.erl`
- **AUTHZ** = `test/api/enterprise_internal_authorization_http_checks.erl`（57 条 × 5 凭证态矩阵：missing/bearer/wrong-signature → 401 invalid_credential、disabled → 403 application_disabled、expired → 401 credential_expired、revoked → 401 invalid_credential；AUTHZ:14-48, 50-94 —— 对 **全部 57 条** 生效，下表不再逐条重复）
- **AUD** = `test/api/enterprise_internal_audit_http_checks.erl`（30 个 REQUIRED 审计 op 的审计回滚演练：审计写失败 → 500+全库快照回滚、成功 → 审计 +1、重放不重执行；AUD:160-211）
- **AUDPOL** = `test/api/enterprise_internal_audit_policy_pg_tests.erl`（39 条非 GET 的政策冻结 + 真 HTTP 审计腿；AUDPOL:39-134, 198-504, 593-633）
- **SIG** = `test/api/enterprise_internal_signature_http_tests.erl`
- **READPG** = `test/api/enterprise_internal_read_pg_tests.erl`（logic 层+真库，非 HTTP）
- **PG2** = `test/api/enterprise_internal_pg_tests.erl`（auth 链/scope/幂等，logic+真库）
- **FULL** = `test/logic/enterprise_full_api_pg_tests.erl`（logic+真库）

| ID | Method+Path | REAL_HTTP_POSITIVE | PARAM_NEGATIVE | PG_ASSERT | AUTH_NEG | IDEMPOTENT | ISOLATION | 状态 |
|---|---|---|---|---|---|---|---|---|
| INT-01 | GET /application | W:431-435; rate_http:54-58; 生命周期 SIG:384-413 + cred_lifecycle_http:250-265 | 畸形 bearer 五形态 W:158-177；sha512/缺头/bearer/双头 SIG:130-142 | 绑定真实 app/cred id cred_lifecycle_http:250-265; AUD 快照 | AUTHZ 全矩阵 + SIG:143-148（nonce 一次性：8 并发同头 1×200/7×401 SIG:171-192） | n/a(not_required) | org 头跨 Org SIG:154-165；多源消歧 SIG:346-382 | IMPLEMENTED |
| INT-02 | PUT identity-mappings | W:437-449 | user_id>2^63→400 identity_contract:10-13；缺/畸形 key W:1317-1336 | identity_contract:86-94（status 字段落库）; AUDPOL:198 | Y | 重放同体 identity_contract:14-30 + AUD 重放不重执行 | INT-03 present-only 跨 Org 不可见 W:451-463 | IMPLEMENTED |
| INT-03 | POST resolve | W:452-463 | **无**（空列表/超量/类型错未见） | 仅 AUD 快照（DEVIATION 无审计行 AUDPOL:92） | Y | n/a | present-only 语义 W:458-462; FULL:486-498（revoke 后即刻不可见） | IMPLEMENTED（参数负例 0） |
| INT-04 | POST groups | W:466-482 | 缺/畸形 key W:1317-1336; 跨资源 key 冲突 channel_write:409-437 | AUD + workspace 自建群/频道 PG 断言 workspace_write:156-165 | Y | 幂等矩阵 W:966-1001,1239-1268 | 人类群 origin 不可见 W:856-864; e2e01 ibs_ 域 | IMPLEMENTED |
| INT-05 | PUT members | W:486-498 | 仅 idem-key 负例 | AUD + INT-27 列表可见性 | Y | W:970-971 | INT-27 active 过滤 W:533-540 | IMPLEMENTED |
| INT-06 | DELETE members | W:542-554 | 仅 idem-key 负例 | AUD | Y | W:975 | INT-26/27 不可见 | IMPLEMENTED |
| INT-07 | POST files/presign | W:556-582（注册态重放）+ 确认态重放 W:1242,1259-1260 | 边界仅 meck 单元 asset_presign_boundary:44-80 | attach_pending 窗口/身份 W:1075-1096 | Y | V5 语义：注册态逐字段同体+确认态回读终态 W:1003-1073 | eoa/ 前缀 org 归属 W:569 | IMPLEMENTED（DEVIATION 无审计 AUDPOL:93） |
| INT-08 | POST files/confirm | W:584-605（真 S3 PUT→替身读回） | 无（错 hash/缺 object_key 未见 HTTP 负例） | attachment.file_hash256 直查 W:599-604 | Y | W:978-979 | S3-only 命名空间 SUP:1116-1136 | IMPLEMENTED |
| INT-09 | POST messages/direct | W:625-645 | **无 HTTP 参数负例**（msg_type/超长 content 等） | AUD REQUIRED AUDPOL:348 | Y | W:982-983 | sender 语义在 logic（FULL ④ 双痕迹） | IMPLEMENTED（参数负例 0） |
| INT-10 | POST groups/{gid}/messages | W:647-665（sender 必为群成员） | 无 HTTP 参数负例 | AUD AUDPOL:368 | Y | W:984-985 | 群 W 边界（logic） | IMPLEMENTED |
| INT-11 | POST friend-requests | W:687-699 | 无 HTTP 参数负例 | AUD AUDPOL:387 | Y | W:986-987 | pending 状态断言 | IMPLEMENTED |
| INT-12 | PUT webhook | W:701-717（DNS 替身 SSRF 正例） | 事件超白名单/非法 URL 无 HTTP 负例 | AUD AUDPOL:399 | Y | W:988-989 | SSRF 守卫（仅正例路径） | IMPLEMENTED |
| INT-13 | POST deliveries/{id}/replay | W:731-743（终态行→新投递行） | 无 | seed 行两步迁移 W:382-407 | 跨 Application 重放 404 SIG:103-116 | W:990-992 | bot 行三元归属 W:384-392 | IMPLEMENTED |
| INT-14 | POST oa/sso/exchange | W:763-781 | 重放已消费 code→404 同体 W:782-793 | consumed_at/CAS oa_expiry:51-53 | 凭证/应用生命周期撤销矩阵 oa_expiry:198-226（403/401/422） | single_use_code 豁免 W:782-793; AUDPOL:622-633 | redirect/nonce 绑定 W:764-780 | IMPLEMENTED |
| INT-15 | DELETE identity-mappings | W:795-807 | completion 失败两形态 identity_contract:47-94 | status 落库 identity_contract:86-94 | Y | identity_contract:18-30 | 撤销后 resolve 不可见 | IMPLEMENTED |
| INT-16 | POST identity-mappings/directory | W:809-824 | page_size 超上限拒绝（logic FULL:604-616） | 仅 AUD 快照（DEVIATION AUDPOL:94） | Y | n/a | 跨 App 不可见 FULL:552-556 | IMPLEMENTED |
| INT-17 | POST directory/users | W:826-838 | page_size 负例（logic FULL:611-616,636） | DEVIATION AUDPOL:95 | Y | n/a | workspace 过滤 | IMPLEMENTED |
| INT-18 | GET groups/{gid} | W:514-517 | 无 | READPG int25/int18 族（IDOR 同体 READPG:712） | Y | n/a | 跨 Org 404 logic 层 | IMPLEMENTED |
| INT-19 | PATCH groups/{gid} | W:519-531 | 仅 idem-key | AUD AUDPOL:258 | Y | W:974 | — | IMPLEMENTED |
| INT-20 | PUT members/roles | W:500-512 | role=4 群主不开放（注释 W:500） | AUD AUDPOL:246 | Y | W:972-973 | — | IMPLEMENTED |
| INT-21 | DELETE groups/{gid} | W:952-963 | 仅 idem-key | AUD AUDPOL:504 | Y | W:995 | — | IMPLEMENTED |
| INT-22 | POST files/governance | W:607-623 | meck 单元 asset_presign_boundary:248 | AUD AUDPOL:330 | Y | W:980-981 | retention 上限边界（logic） | IMPLEMENTED |
| INT-23 | GET webhook/deliveries | W:719-729 | 旧 offset 兼容单元 webhook_handler_tests:2-47 | 无（只读） | Y | n/a | principal 归属 | IMPLEMENTED |
| INT-24 | GET workspaces | W:840-848 | 越界 limit/cursor 负例（logic READPG:429-431） | 无（只读）+ usage 计数 FULL ⑥ | Y | n/a | Grant 收窄+archived/personal/跨 Org 不可见 READPG:11-13 | IMPLEMENTED |
| INT-25 | GET workspaces/{id} | W:850-854 | 无 | 无（只读） | 跨 Org 404 W:1349-1360 + READPG:642 | n/a | IDOR 同体 READPG:14 | IMPLEMENTED |
| INT-26 | GET groups | W:856-864 | cursor 负例（logic READPG:436-437） | 无（只读） | Y | n/a | origin app 过滤（人类群/他 app 群不可见）READPG:15 | IMPLEMENTED |
| INT-27 | GET members | W:533-540 | 跨群游标拒绝（logic READPG:17） | 无（只读） | 跨 Org 群 404 READPG:712 | n/a | 非活跃不可见 | IMPLEMENTED |
| INT-28 | GET projects | W:866-878 | workspace_id 必填/非整数 400（READPG:19）+ filter 绑定 READPG:442-443 | 无（只读） | Y | n/a | W 过滤必填 | IMPLEMENTED |
| INT-29 | GET projects/{id} | W:880-884 | 无 | 无（只读） | 跨 Org 404 READPG:822 | n/a | 未覆盖 W boundary | IMPLEMENTED |
| INT-30 | GET channels | W:886-898 | workspace_id 必填（READPG:22-23） | 无（只读） | Y | n/a | scope/status 强制 READPG:22 | IMPLEMENTED |
| INT-31 | GET channels/{id} | W:900-904 | 无 | 无（只读） | personal/停用/跨 Org 一律 404 同体 READPG:897-905 | n/a | 同上 | IMPLEMENTED |
| INT-32 | POST webhook/test-delivery | W:745-761 | 无 | AUD AUDPOL:432 | Y | W:996-997 | — | IMPLEMENTED |
| INT-33 | GET seats | W:919-931 | 外籍 seat 404 seat_negative W:1178-1181 | 无（只读） | Y | n/a | org 归属 | IMPLEMENTED |
| INT-34 | GET seats/{id} | W:932-934 | 同上 404 | 无（只读） | Y | n/a | 同上 | IMPLEMENTED |
| INT-35 | POST seats | W:907-918 | 重复 409/外籍 404/停用 403 seat_negative W:1192-1237; 缺/畸形/异 body key W:1271-1301 | AUD(表=customer_service_event) AUD:228-244 | Y | 并发同 key 1×200+1×replay W:1257-1266; 异 body 409 | workspace 仅审计位 | IMPLEMENTED |
| INT-36 | PATCH seats/{id} | W:935-950 | stale version 409 W:1192-1200; 停用后 403 W:1223-1236 | version 断言 W:948-949; 审计回滚 W:1143-1170 | Y | 并发 expected_version 200/409 W:1098-1141 | — | IMPLEMENTED |
| INT-37 | POST workspaces | workspace_write:7-10; 零 Grant bootstrap SIG:272-291 | 未知字段/缺 key/畸形 key/异 body 409 workspace_write:41-79 | 自建群+频道 PG 断言 workspace_write:156-165 | Y | 重放同体 workspace_write:23-37; 并发 200/409 :114-145 | 跨 Org 头 403 :58-65 | IMPLEMENTED |
| INT-38 | PATCH workspaces/{id} | workspace_write:12-15 | stale version/stale key 同体 :66 | version/name 直查 :98-99 | Y | 同上 | 跨 Org 404 :75 | IMPLEMENTED |
| INT-39 | DELETE workspaces/{id} | workspace_write:19-22 | 审计失败回滚 :81-112 | 归档 status 直查 :21 | Y | 重放+停用后重放仍鉴权 :167-179 | 替代项归属（README:373，测试仅 disabled 重放腿） | IMPLEMENTED |
| INT-40 | POST channels | channel_write:7-14 | 未知字段/visibility=0/外籍 owner/停用成员/guest/父 archived/配额满 channel_write:67-105,236-274,276-328,330-362 | channel_subscription/channel_admin/审计 4 行直查 :173-196 | Y | 并发 create 同 key :364-399; 异 body 409 :92-100 | 跨 Org 头 403 :84-105; personal/跨 Org 资源 404 :276-303 | IMPLEMENTED |
| INT-41 | PATCH channels/{id} | channel_write:16-22 | immutable scope :257-274; stale version :92 | updated_at/version 直查 :18-21 | Y | 重放+异 body :45-63; 并发 :140-171 | 同上 | IMPLEMENTED |
| INT-42 | DELETE channels/{id} | channel_write:41-44 | 历史保留断言（消息不删）:34-38,192-196 | status=0 直查 :43 | Y | 重放 :55-59; 异 expected_version 409 :60-63 | 同上 | IMPLEMENTED |
| INT-43 | POST directory/sync | AUD:50-81（正例+cover）; SIG bootstrap:234-291; admin 配置链 directory_admin:17-66 | header ext==body 逐字节校验（e2e13:12-14，非 EUnit） | org 行 owner/binding 直查 directory_admin:185-201; 重放同体 :184 | disabled source→boundary violation directory_admin:136-152; 无凭据 401 | e2e13 全栈; AUD 重放 | bootstrap org_policy（BE17 注释 routes:465-474）; e2e13 pending_claim | IMPLEMENTED |
| INT-44 | POST oa/login/tickets | AUD:83-102（签票+PG 计数）; SIG ticket:293-319（PKCE 交换 requires_account_choice） | 缺凭据 401 AUD:97; intent=invalid 400+快照不变 AUD:99-100 | ticket_count 直查 AUD:221-226 | Y | 每次新票（fresh_ticket）AUD:189-195 | application 自属面 FULL:1964 | IMPLEMENTED |
| INT-45 | GET directory/organizations | source_read:12-20 | unknown param/缺凭据/跨 Org foreign 404 source_read:36-74 | 无（只读） | Y | n/a | 双域（routes:477-483） | IMPLEMENTED |
| INT-46 | GET directory/departments | source_read:12-20 | 缺 external_organization_id→400; % 编码; 重复参数 source_read:36-52 | 无（只读） | Y | n/a | foreign→404 | IMPLEMENTED |
| INT-47 | GET directory/persons | source_read:12-20 | 同上 + 无参直接 400 :40 | 无（只读） | Y | n/a | 同上 | IMPLEMENTED |
| INT-48 | GET directory/memberships | member_checks:32-34 | %/重复参数/unknown/foreign 404 member_checks:35-48 | can_suspend 投影直查 :33 | Y | n/a | no-store 缓存禁 :77 | IMPLEMENTED |
| INT-49 | PATCH directory/memberships | member_checks:52-54（pause）,59-63（restore） | stale member_version→409 :58 | member_version/status 直查 :51,56-62; 撤权效果 access check :49-55,63 | Y | AUD 重放 | no-store; AUDPOL:83 action 冻结 | IMPLEMENTED |
| INT-50 | POST channels/{cid}/messages | W:667-685（application 模式） | 边界 logic 单元 message_channel_boundary:121 | AUD REQUIRED AUDPOL?（50 在 REQUIRED 30 内，共享 HTTP 助手） | Y | W:966-1001 外；channel W 边界 logic | application 无订阅要求（W:667-668） | IMPLEMENTED |
| INT-51 | POST integration/bindings | AUD binding:104-126（ibs_ 凭据+org 头+idem 正例）; e2e02（PK/唯一锚转正） | 无参数负例 | 审计行 org_id NULL + resource_type 直查 AUD:240-241 | 域门 SysCtx→App 路由 404 dispatch:812-822 | AUD 重放 | org-less org_policy=none（routes:536-551）; uq 双锚 e2e02 | IMPLEMENTED |
| GI-31 | POST sso/login/tickets | **EUnit 门内仅 401 腿** W:357-372; 正例仅在 e2e10（全栈轨道：ibs_ HMAC 自签断言→200 ticket→GI-32 交换） | 无（code_challenge 形态等负例缺） | 无 | AUTHZ 矩阵覆盖 | n/a(not_required) | domain=双域 routes:66-73 | **PARTIAL** |
| INT-52 | PUT integration/webhook | EUnit 门内仅 401 腿 W:364-372; 正例仅 e2e09:70-97（org_policy=binding 修复后全链） | 无 | e2e09 有库内观测（栈 DB） | AUTHZ | 幂等 required **无重放测试** | per(org,system) 唯一活配置合同无直接测试 | **PARTIAL** |
| INT-53 | GET integration/webhook/deliveries | EUnit 门内仅 401 腿 W:366-372; 正例仅 e2e09:123-140（CURSOR-V2 首页+续页）；logic 层 cursor 单元 webhook_cursor_system_tests:1-12 | logic 层 cursor 方言；HTTP 参数负例无 | 无（EUnit） | AUTHZ | n/a | (org,system) 双列归因过滤无行为测试 | **PARTIAL** |
| INT-54 | POST integration/webhook/deliveries/{id}/replay | **全仓无正例**（grep INT-54 仅 boundary/routes/policy/handler 注册）；EUnit 仅 401 腿 W:368 | 无 | 无 | AUTHZ | 幂等 required **无测试** | 无 | **PARTIAL（最弱，行为维度全缺）** |
| INT-55 | POST integration/webhook/test-delivery | EUnit 门内仅 401 腿 W:369; 正例仅 e2e09:99-121（合成 ping→worker 投递→receiver 记录） | 无 | 无（EUnit） | AUTHZ | 幂等 required **无重放测试** | — | **PARTIAL** |
| INT-56 | POST conversations/{id}/notifications | EUnit 门内仅 401 腿 W:370; e2e06（409 cs_session_required 门负例+五表零插入）+ e2e07（门过 200 三键回执） | 无 | e2e06 五表零插入 oracle（栈 DB）；消息落库断言挂 INT01 O-06（e2e07:8-9） | AUTHZ | 幂等 required 无重放测试（accepted 存证行仅正例） | INV-5 display 禁字段 fail-loud（handler 黑名单，routes:604-611，无测试引用） | **PARTIAL** |

### 统计

- **IMPLEMENTED: 51**（INT-01..INT-51）
- **PARTIAL: 6**（GI-31、INT-52、INT-53、INT-54、INT-55、INT-56 —— BE10/BE11 六条新面）
- **NOT_IMPLEMENTED: 0**（若按"无任何真实 HTTP 腿"口径；INT-54 为行为覆盖意义上的全缺户）
- **UNKNOWN_REVIEW_REQUIRED: 0**（57 条均有 file:line 证据）

覆盖登记机制：conformance 末尾 `assert_coverage()` 强制 covered_ids 与冻结表 57 条精确相等（W:1362-1368），并按 `IMBOY_GATE_RUN_DIR` 导出 `internal-operation-coverage.json`（W:1370-1395）；审计矩阵导出 `internal-audit-matrix.jsonl`（AUD:306-331）。

## 2. 基架资产清单

### 2.1 `test/api/intbe02_http_support.erl`（1390 行，共享主基架）

| Helper | arity | 用途 | 连真 PG |
|---|---|---|---|
| `setup_all` | 0 | 一次性 marker PG（`inttest_marker_db:provision`，env 前缀 `INTBE02_INTTEST`，SUP:208-211）+ pooler `pgsql` 池 + 真 cowboy listener（全量 dispatch+同序中间件链 SUP:127-135,232-241）+ throttle/限流/游标签名 key 注入 + S3 替身安装 | Y（全链迁移到 head） |
| `teardown_all` | 1 | listener/ETS/限流/游标 key/池/marker 库/存储 env 逐项复原（SUP:468-504,574-611） | Y |
| `http` | 3/4/5 | 裸 TCP HTTP 客户端，返回 `#{status,headers,body,raw}`；自动签 HMAC（`signed_credential` 键触发 SUP:1007-1015）；chunked 解码 | — |
| `signed_headers` | 6 | IMBOY-INTERNAL-V1 HMAC-SHA256 真签客户端（canonical 12 行，SUP:1358-1390） | — |
| `auth` | 1 | 凭证 → Bearer 头 map（SUP:973-976） | — |
| `idem` | 1 | Idempotency-Key 头 map（SUP:978-979） | — |
| `cover` / `covered_ids` | 2 / 0 | ETS 覆盖登记/读出（assert_coverage 数据源，SUP:1101-1106） | — |
| `sql_exec` / `one` | 2,3 / 2,3 | marker 库直连 SQL 执行/单行查询（用例侧 PG 断言与修补，SUP:1334-1352） | Y |
| `issue_credential` | 4 | 经 `enterprise_internal_ops:issue_credential_tx/5` 签发真凭证（SUP:891-894） | Y |
| `fixture` | 2 | 995 段合成租户常量（org/ws/group/project/channel/ext_id/redirect/nonce，SUP:670-694） | — |
| `upload_file` | 3 | S3 PUT 直传（替身截获）+ 替身读回校验（SUP:1116-1136） | — |
| `direct_group_file` / `enable_group_direct` | 4 / 0 | 真 Garage 模式下群文件直传/registry 注入（SUP:1139-1181） | Y |
| `s3_stub_object` | 1 | S3 替身对象读取（persistent_term） | — |
| `declare_real_garage` | 1 | 真 Garage env 声明（须在 setup_all 前调用，SUP:1293-1296） | — |
| `with_public_dns` | 1 | INT-12 SSRF 守卫 DNS 替身（meck inet:getaddrs，SUP:1307-1328） | — |
| seed_*（模块私有） | — | user/org/ws/project/channel/group/mapping/credential 合成租户种子，setup 阶段 COMMIT（SUP:700-900） | Y |

外部替身仅两处：`inet:getaddrs`（SSRF DNS）与 V3-14 S3 服务端替身（meck httpc passthrough 分流 + garage driver 供数，SUP:1193-1241）——**认证链、业务事务、幂等、审计全部真库真事务**（模块头 SUP:1-25）。

### 2.2 其他 support/checks 模块

| 模块 | 提供的可复用入口 | 连真 PG |
|---|---|---|
| `enterprise_internal_audit_http_checks` | `reset/0`、`assert_complete/0`（30 REQUIRED 全演练断言）、`http/6`（对 REQUIRED op 自动加审计回滚演练+重放验证的包装）、`request/5`、`directory_sync/1`、`oa_login/1`、`seats/1`、`binding/1`；`snapshot/1` 全库 md5 快照（AUD:274-304）、`reject_audits/2` CHECK(false) 注入（AUD:252-272）、`audit_count/2` | Y |
| `enterprise_hmac_test_support` | `context_tx`（真链 auth context 构造，READPG:413 引用） | Y |
| `isolated_pg_fixture` | `run/1`（SIG 套件的一次性 PG 包装，SIG:5） | Y |
| `inttest_marker_db`（test/common） | `provision/1`、`release/1`、`migration_head/0`；PG 连接来源 = `imboy.pg_conf`（-config）+ `<PREFIX>_PG_USER/_PG_PASSWORD/_PG_HOST/_PG_PORT` 覆盖（inttest_marker_db:329-356） | Y |
| `e2e_http_driver`（test/e2e） | 全栈轨道 ibs_/App 真签 HTTP 驱动（e2e 腿共用） | 栈沙箱 DB |
| `eb_pg_test_fixture` | `install_asset_registry/0`、`restore_asset_registry/1`（存储 registry 夹具，SUP:541,610） | Y |
| 非 internal 旁支 | `workspace_channel_limit_http_checks`（人类 JWT `/api/v1/.../channels`）、`customer_service_seat_http_checks`（`/api/v1/cs`、`/api/v1/enterprise` 坐席会话面）— 复用 SUP 的 HTTP 客户端但**不覆盖任何 internal operation** | Y |

## 3. 测试执行入口

- **EUnit 门轨道**（绝大多数 internal 覆盖所在）：
  - `IMBOYENV=local make eunit-local t=<模块>`（docs/reference/make-commands.md:51，封装 `-config` 注入）；全量 `make eunit-all` / `make quality-full`（:52-54）；legacy：`make eunit-legacy`（EUNIT_CONFIG 默认 `config/sys.local`，:53）。裸 `make eunit` 走 erlang.mk（ERL 已补 global_name_server 旗标，Makefile:149-153）。
  - **必须 `IMBOYENV=test` OS env**：`intbe02_http_support:snapshot_default_pool/1` 断言 `os:getenv("IMBOYENV") =:= "test"`（SUP:347）。证据脚本先例：`scripts/archive/one-off-acceptance/enterprise_internal_curl_evidence.sh:89`（`export IMBOYENV=test`）。
  - **PG env**：marker 库要求 `<PREFIX>_PG_USER`/`_PG_PASSWORD` 必填、`_PG_HOST`/`_PG_PORT` 可选（缺省回落 `imboy.pg_conf`，inttest_marker_db:329-356）。前缀：`INTBE02_INTTEST`（conformance/audit/authorization/seat/channel/workspace/directory/oa/signature/rate_http）、`EPGZ02_INTTEST`（pg_tests）、`EOV21A2_INTTEST`（read_pg_tests）、`BE03_INTTEST`（domain dispatch）、`FULL02_INTTEST`（full api）。QA 沙箱先例：imboy_pg18:4323（pg_tests:5）、run01-sandbox-pg18:15432（adm_webhook:17）。
  - **可选** `IMBOY_GATE_RUN_DIR`：导出覆盖/审计/身份响应等收据 JSON（W:1370-1395; AUD:306-331; identity_contract:37-45; oa_expiry:368-380; cred_lifecycle:272-291）。
  - 已知超时口径：conformance `{timeout, 900}`（W:321-327）、audit policy `{timeout, 900}`、SIG `{timeout, 900}`（SIG:4-5）——防 kill 需按此预留。
- **E2E 栈轨道**（GI-31/INT-52..56 正例所在）：`test/e2e/start_stack.sh`（HTTP 9800 + 沙箱 imboy_v1 迁移全链）→ `test/e2e/e2e01..e2e13_leg.erl` 独立 erl 进程（e2e01_leg:3-5）。GI-31=e2e10、INT-52/53/55=e2e09、INT-56=e2e06/e2e07、INT-43 bootstrap=e2e13、INT-51=e2e02、INT-04/05/06 ibs_ 域=e2e01/e2e04、INT-02/03=e2e03。
- **`test/api/test_api.sh`**：对运行中服务（BASE_URL 缺省 `http://localhost:9800`）的 curl 冒烟脚本，非 EUnit 覆盖的一部分（test_api.sh:13-15）。

## 4. 已知基线失败/跳过/欠账

- **审计 DEVIATION 欠账登记（唯一正式白名单）**：`GI-31`、`INT-52`、`INT-54`、`INT-55`、`INT-56`（+ 只读 `INT-03/07/16/17`）按现状登记为 no-audit deviation，注释明言"BE10/BE11 欠账五条……审计腿待补后升格 required"（AUDPOL:11-12,88-101）。与 W:352-355 注释一致："正例业务腿随审计演练腿一并补齐"。
- REQUIRED=30 / DEVIATION=9 / 非 GET=39 为机械冻结断言（AUDPOL:60-63）——审计腿补齐时本测试会先红，属设计内守门而非豁免。
- 历史 QA 记录（docs/qa/limiter-v1/*/final-eunit/）中 `enterprise_internal_audit_policy_pg_tests:policy_coverage` 曾因旧 manifest 数量失败——属基线过期记录，当前代码已冻结 57/39/30/9（AUDPOL:62-64），非现行白名单。
- 未发现任何 `skip`/`todo`/known-red 声明于 internal 套件。
- INT-56 消息落库断言明确挂账"INT01 O-06 拍板后补"（e2e07:8-9）——另一处登记在案的欠账。

## 5. gaps 总结

1. **覆盖最薄弱的 API 组：BE10/BE11 六条 system 腿新面（GI-31 + INT-52..56）**。EUnit 门槛轨道内它们只有 401 transport 腿 + 57×5 auth 矩阵；正例只存在于 e2e 全栈轨道的单 happy-path；幂等 required（INT-52/54/55/56）无任何重放/冲突测试；参数负例为零；审计腿整体欠账（DEVIATION）。INT-54 是全仓唯一**没有任何行为测试腿**的 operation（连 e2e 腿都没有）。
2. **参数负例密度估计**：写管理面（INT-35..42，seat/workspace/channel）密度最高（未知字段/stale version/外籍资源/配额/并发，HTTP 层 5-10 例/条）；目录读面（INT-45..49）中等（query 形态负例齐全）；群族 INT-04..06/18..21 与 webhook 族 INT-12/13/23/32、消息族 INT-09/10/11、附件族 INT-07/08/22 的 HTTP 参数负例≈0（负例主要在 logic/真库层：FULL/READPG/pg2），HTTP 层仅 idempotency-key 三负例（缺/畸形/异 body）兜底。
3. **完全无真实 HTTP 正例**：严格口径下无（57 条均有至少一条真实 HTTP 腿）；行为口径下 **INT-54**（无正例）为唯一。
4. **隔离覆盖不均**：跨 Org 头注入负例（x-imboy-organization→organization_boundary_violation）只在 channel/workspace 写族（channel_write:84-105, workspace_write:58-65）与 SIG multi_source（INT-24）有；群族/消息族 HTTP 层无跨 Org 头负例（logic 层有 IDOR 同体 404）。零 Grant 应用（cred_d）在 seed 中备好但仅 SIG bootstrap 零 Grant 流用到。
5. **幂等覆盖强**（19 mutation 全量重放矩阵 + digest 冲突 + 跨资源 key 命名空间冲突 + 并发同 key 竞争），但仅覆盖 App 域；system 域（INT-52..56）幂等无测试。
6. INT-43 的 header/body external_id 逐字节一致性负例与 pending_claim bootstrap 正例只在 e2e13（全栈）。
