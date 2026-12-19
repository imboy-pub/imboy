# CONTRACT_DRIFT — Internal API 合同漂移台账（RUN intapi-cov-20261208T1250Z）

> 判定基准：Handler/Logic 实际行为为最终真值；OpenAPI/manifest/文档与之不一致处记 DRIFT。
> 处置纪律：只记录不改业务行为；测试按 Handler 真值断言并标注 DRIFT 编号。

| ID | 状态 | API/范围 | 漂移内容 | 证据 | 处置建议 |
|---|---|---|---|---|---|
| CD-001 | **CLOSED(P08)** | 文档面 | README §7 称"通用 15 个稳定错误码"，manifest.yaml 列 16 个 stable_error_codes | manifest.yaml:582-587 vs api/internal/v1/README.md §7 | 待 A1 印证 handler 实际可返回码集合后定案（可能 README 少计 1，如 cs_session_required） |
| CD-002 | OPEN | 执行文档 | `make eunit-local` 目标不存在（历史注释/外部文档仍引用）；实际入口 `make eunit t=<module>` | Makefile:151-152 注释；grep 无目标定义 | 无需改代码；本 RUN 台账已更正 |
| CD-003 | OPEN | 任务书入口 | `src/api/enterprise_internal_boundary.erl` 实际位于 `src/logic/` | 文件系统实测 | 无需改代码；盘点已按实际路径 |

（A1-a/b 已返回；A1-c 待返回后继续追加 INT-33..56 段）

## A1-a 段（INT-01..14 + INT-44 + GI-31，2026-12-08T21:2xZ）

| ID | 状态 | API/范围 | 漂移内容 | 证据 | 处置建议 |
|---|---|---|---|---|---|
| CD-004 | OPEN(重大) | GI-31 | OpenAPI body 为结构化对象 `{iss,ext_org,ext_sub,iat,exp,nonce,aud,signature,code_challenge}`，handler 实际读平面字段 `assertion/assertion_signature/code_challenge/code_challenge_method`（9 行文本断言）——字段名整体错位 | `enterprise_sso_issue_handler.erl:26-29` vs `openapi-internal.bundle.yaml:21343+` | 测试按 handler 真值断言；OpenAPI 修订呈属主拍板 |
| CD-005 | OPEN | GI-31 | OpenAPI `code_challenge` 43..128 vs handler 硬限恰 43 字节 | params-a.md §GI-31 | 同上 |
| CD-006 | OBSOLETE（R04 旧域退役后失效） | GI-31 | OpenAPI `X-Imboy-Organization` required=true；GI-31 现为 integration_system 单域，旧 App 腿已删除 | routes 表 domain=integration_system | 测试按单域语义 |
| CD-007 | OPEN | GI-31 | 六个错误码（assertion_*/audience_mismatch/organization_mismatch）不在 manifest stable 码表，且用独立信封（message=code） | params-a.md §GI-31 | 登记；README 15/16 计数（CD-001）一并核对 |
| CD-008 | OPEN | INT-12 | manifest events_whitelist 4 值 vs 代码 8 值（+delivered/read/user.mapping.changed/cs.session.changed） | `enterprise_webhook_logic.erl:77-91`；OpenAPI 与代码一致 | manifest 落后，建议更新 manifest（属主拍板） |
| CD-009 | OPEN | INT-09/10 | OpenAPI msg_type enum `[text,file]` vs handler 支持 `text/file/image/link_card/business_action_card`（V3-23） | `enterprise_message_*`（params-a.md） | 测试覆盖 5 值全谱 |
| CD-010 | OPEN(行为面) | INT-09/10 | sender_mode 实际接受 `system`（ibs_ 域）——OpenAPI enum 与冻结表 sender_mode=application_human 均未含 | `enterprise_message_logic.erl:222-223` | system 态测试按真值；合同三方对齐呈属主 |
| CD-011 | OPEN(轻) | INT-02 | OpenAPI 未声明 external_user_id 长度界；handler 硬限 1..256 字节 | params-a.md §INT-02 | 测试按 handler 界 |
| CD-012 | OPEN(轻) | INT-14 | OpenAPI 三字段仅 type:string；handler 硬限 `oa_sso_` 8..128 / https≤2048 禁 fragment / nonce 16..128 | params-a.md §INT-14 | 测试按 handler 界 |

## A1-b 段（INT-15..32，2026-12-08T21:2xZ）

| ID | 状态 | API/范围 | 漂移内容 | 证据 | 处置建议 |
|---|---|---|---|---|---|
| CD-013 | OPEN | INT-23 | status 参数 OpenAPI 声明 enum，但非法值静默折成不过滤（无 400） | `enterprise_webhook_logic`（params-b.md §INT-23） | 测试按真值（静默不过滤）；合同修订呈属主 |
| CD-014 | OPEN(信息) | INT-16/17/23 vs 24/26/27/28/30 | 响应分页信封键两方言（page_size vs limit） | params-b.md 分页方言表 | 不改行为；矩阵登记 |
| CD-015 | OPEN(信息) | INT-19 | PATCH 额外键静默丢弃（allowlist 外无 400） | params-b.md §INT-19 | UNKNOWN_FIELD 场景按真值断言 |
| CD-016 | OPEN(信息) | INT-21/22 | INT-21 DELETE body 进 digest 但被忽略；INT-22 purge 后 usage 指标复用 file.confirmed 事件 | params-b.md | 登记 |

## A1-c 段（INT-33..56，2026-12-08T21:4xZ）

| ID | 状态 | API/范围 | 漂移内容 | 证据 | 处置建议 |
|---|---|---|---|---|---|
| CD-017 | OPEN | INT-51 | OpenAPI 缺 requestBody 与 X-Imboy-Organization 头声明（body 外部 org id 须与头逐字节相等） | bundle:21180-21205 vs binding_logic:12-43 / auth:189-203 | OpenAPI 修订呈属主 |
| CD-018 | OPEN(行为面) | INT-52(+INT-12 同构) | `status` 枚举 HTTP 形态缺陷：`status_of/1` 仅匹配原子，JSON binary 值（含合法枚举）恒 400 | wh_logic:1840-1842,2050；openapi:21238-21242 | HTTP 复现后升格 IDEFC；测试先按真值断言 400 并标注 |
| CD-019 | OPEN | INT-50/09/10 | OpenAPI sender_mode 枚举无 `system`，实现接受（ibs_ 域） | msg_logic:222 | 同 CD-010 |
| CD-020 | OPEN | INT-50 | sender_user_id application 态：OpenAPI「忽略」vs 实现拒绝 | msg_logic:195-199 | 测试按实现（拒绝）断言 |
| CD-021 | **CLOSED(P08)** | INT-43/45..50 | manifest actor 单值，未标注双域（历史 routes 曾用双域 domain 标注，现役已统一 integration_system） | manifest:456-520 vs routes | manifest 修订呈属主 |
| CD-022 | OPEN | INT-43 | organization.owner_external_user_id 实现可选、OpenAPI 未列 | sync_logic:641-660 | OpenAPI 修订呈属主 |
| CD-023 | OPEN | INT-34 | 分页参数「校验但忽略」未入契约 | params-c.md §INT-34 | OpenAPI 标注 |
| CD-024 | OPEN | INT-56 | INV-5 禁字段档位：moduledoc 称 422、实装 400 | handler:6 vs handler:81 + err:70 | 文档对齐（呈属主） |
| CD-025 | **CONFIRMED(HTTP 复现)** | INT-56 | 非数字 conversation_id 不做形校验，直落 O-07 查无 → 404 resource_not_found（同码无 oracle）；OpenAPI int64 上界未实现 | t12c_r9/r10 INT-56-PARAM-006 真值断言 | 测试按实现；形校验/合同修订呈属主 |
| CD-026 | OPEN | INT-53 | page_size 缺省 20 未标 default；status 非法值静默按无过滤（同 CD-013 族） | params-c.md §INT-53 | OpenAPI default 标注 |
| CD-027 | OPEN(信息) | INT-50 | link_card.url 必填无 2048 上限（OpenAPI 已自述=实现语义非缺陷） | params-c.md §INT-50 | 矩阵登记 |
| CD-028 | OPEN(代码质量) | GI-31/repo | 生产路径遗留调试输出：`BE10DBG` io:format ×2（enterprise_sso_logic.erl verify_order 与 enterprise_sso_repo:decorate_secret） | logic:210 附近 / repo:46-50 | 呈属主清理（本 RUN 不动产品代码） |

| CD-029 | OPEN(信息) | INT-53/54 | system 腿行为漂移：INT-53 未挂 App 族 page/size 拒收门（page=1 静默忽略返 200，App INT-23 有 cursor_required_v1）；INT-54 非数字 delivery_id 不做 400 形校验、走查无 404（无 oracle 一致） | T-12b 套件真值断言注释（enterprise_webhook_system_param_http_tests） | 合同是否收口 system 腿分页/形校验呈属主 |
| CD-030 | OPEN | INT-55 | 无配置时 test-delivery 返 400 invalid_request，契约记录 404——错误码语义漂移 | t55_before_config 真值断言（CD-030 注释） | 呈属主拍板合同修订 |
| CD-031 | OPEN(信息) | INT-01 | handler `self_info/2` 的非 GET 405 分支（enterprise_application_handler:53-54）在本中间件链不可达：冻结表 method+path 全等 match 先行，POST /application 落 404 resource_not_found（no-oracle 策略）——405 死代码 | P04e INT-01-PARAM-003 真值断言（enterprise_identity_bind_param_http_tests） | 呈属主：合同按 404 收口或 handler 分支清理 |
| CD-032 | OPEN | INT-04 | 缺 workspace_id 的参数负例返 **503 security_gate_closed**（handler 边界 enforce 先于 logic parse，undefined ws 走 fail-closed）——参数负例合同应为 400 invalid_request | P04f INT-04-PARAM-002 真值断言（enterprise_group_param_http_tests，r2 实证） | 呈属主拍板：边界前置与参数校验的顺序/错误码语义 |
| CD-033 | OPEN(信息) | INT-12/52 | 空 events 语义不对称：App configure_tx 空列表=200（moduledoc「空列表=只停用订阅」设计语义，valid_events 空表空洞真）；INT-52 system 路径同输入=400（EVD-006 断言留证）——同一冻结 op 族双路径校验漂移 | P04h INT-12-PARAM-004 vs INT-52-PARAM-003 双真值断言 | 呈属主统一空 events 语义 |
| CD-034 | OPEN(信息) | INT-13/54 | App 域 replay 对禁用配置=400 invalid_request（current_url 守卫拒，no-oracle 失效可区分禁用/不存在）；system 路径 :1101-1107 有 config-active 归一 404——replay 守卫行为不对称 | P04h INT-13-PARAM-003 真值断言（r4 健康 DNS 窗实证） | 呈属主统一 replay 拒绝语义 |
| CD-035 | **CONFIRMED(HTTP 复现)** | INT-21 | logic `already=true` 分支（模块注释「重复归档 → {ok, archived:true, already:true}」）**HTTP 不可达**：boundary 层群→ws 定位用 active 过滤，已归档群 fresh 调用（新幂等键）先回 404 resource_not_found，到不了 logic 已归档分支；同 key 重放则走幂等存证回放（原样返回首次响应 already=false）。行为本身 fail-closed 安全，但 internal-doc 与可观测行为不一致 | p05b2_r1..r3 HTTP 实证（enterprise_group_roles_archive_param_http_tests INT-21-PARAM-002 双语义断言留证：同 key 存证回放 200/新 key 404） | 呈属主裁决：改 doc（幂等语义=重放存证+fresh 404）或调 boundary 使 already=true 可达；测试侧已按真值双断言钉死 |
| CD-036 | CANDIDATE(HTTP 复现) | INT-23 | status 查询参数未知值**静默折 undefined 不过滤**（status_filter :1789-1793）→ 200 照常分页；openapi status 声明 enum pending/retry/success/dead 且未声明 400 行为——参数校验宽松于合同（对比 INT-16/17 同名 page_size 严格 400） | p05b3_r4 HTTP 实证（enterprise_governance_deliveries_param_http_tests INT-23-PARAM-009 真值断言 status=definitely-not-a-status→200） | 呈属主裁决：logic 加枚举校验（400）或 openapi 标注 x-unknown-policy=silent-ignore；测试侧已按真值钉 200 |
| CD-037 | **CONFIRMED(HTTP 复现)** | INT-16/17 | INT-16 无 per-workspace 边界：App 域携 Org_B workspace_id 照常 200 受理（行集 org 全量不过滤），与 INT-17 同场景 403 organization_boundary_violation 不对称；ibs_ 域 INT-16 则 500（IDEFC-001）。workspace 维度防护两 op 各缺一角 | p10_r3 HTTP 实证（enterprise_ibs_security_param_http_tests P10-APP-003 行集含既有映射留证） | 呈属主统一：INT-16 补 workspace 边界（对齐 INT-17 workspace_boundary）或文档显式降级 workspace_id 语义；测试侧已按真值钉死 |

## IMPLEMENTATION_DEFECT 候选（代码读证，待 HTTP 复现后定案）

| ID | 状态 | API | 描述 | 证据 | 复现计划 |
|---|---|---|---|---|---|
| IDEFC-001 | **CONFIRMED(HTTP 复现×2)** | INT-16 | ibs_ 域请求 → logic 硬取 `application_id`（ibs_ Ctx 无此键）→ badarg 500；与 routes 双域声明矛盾 | `enterprise_directory_repo:page_mappings_tx/5`（params-b.md §INT-16） | P05 阶段真 HTTP ibs_ 腿复现（预期 500/错误信封取证） |
| IDEFC-002 | CANDIDATE | INT-16 | body workspace_id 过滤不生效：SQL 只按 org+app 过滤，workspace_id 仅进游标绑定，行集不收窄；且无 INT-17 同款边界校验 | 同上 | P05 阶段双 workspace 夹具复现（跨 W 行集不收窄取证） |
| IDEFC-003 | **CONFIRMED(HTTP 复现)** | INT-52 | 合法枚举 status="enabled" 的 JSON binary 值被 status_of/1 拒绝（仅原子匹配）→ 合法请求恒 400 invalid_request | t12b_r1..r8 T52STATUSDBG + INT-52-PARAM-007 真值断言（缺陷修复后该例应改断 200） | 呈属主修 status_of/1（binary 匹配）；INT-12 同构待复现 |
| IDEFC-004 | **CONFIRMED(HTTP 复现)** | GI-31 | 缺失 `code_challenge` 的合法负例使 handler 在 5 元组检查处 `byte_size(undefined)` badarg → **500 crash**（`enterprise_sso_issue_handler.erl:35`；元组元素无条件求值，合同应为 400 assertion_format_invalid）。响应侧无错误信封，cowboy 直接 500 | t12a_gi31_r6.log CRASH REPORT（cowboy_stream_h:request_process / issue/3）+ PARAM-004 复现请求 | 呈属主修 handler（改串联 guard）；测试侧 PARAM-004 按合同 400 期望标 skip=BLOCKED，缺陷修复后解锁 |
| IDEFC-005 | **CONFIRMED(HTTP 复现×2)** | INT-07 | `operation=status` 未知 client_upload_id → **500 internal_error**；合同（盘点 :140-141）应为 404 resource_not_found。stable 码定位链在未知 id 上崩 | p04g_r1/r2 双跑 HTTP 复现（enterprise_asset_param_http_tests INT-07-PARAM-008 真值断言留证） | 呈属主修 logic status 分支（未知 id 归一 not_found→404）；测试侧已按真值 500 断言留证，修复后改断 404 |
| IDEFC-006 | CANDIDATE(HTTP 复现×1) | INT-12 | SSRF IP 字面量 host（https://127.0.0.1/hook）→ **500 internal_error**；合同（盘点 :329-331）应为 400 invalid_request {ssrf_or_invalid_url}——bot_webhook_guard:validate_and_pin 对 IP 字面量 crash；且 crash 污染 DNS 替身窗口（其后守卫类调用全 400，r3 实证→测试侧将本例排至套件最末） | p04h_r3/r4-r6 HTTP 复现（enterprise_webhook_app_param_http_tests INT-12-PARAM-007 真值断言留证，套件末位） | 呈属主修 guard IP 字面量分支；修复后改断 400 并移回正常位次 |

## P06 addendum — INT-57（2026-12-09）

- `POST /api/internal/v1/directory/persons/provision`：实现、冻结路由表、manifest、OpenAPI 叶子与 Postman 集合五源一致（rate=internal_write / idempotency=required / domain=integration_system）。
- 无漂移登记；SINGLE-USE/IDEFC 类例外不适用。

## P08 triage（2026-12-09，RUN IMBOY-OA-ZERO-TOUCH-V2）

- **CD-001 CLOSED**：`check_enterprise_release_manifest.py` ⑭ 四源一致（17 码：`enterprise_internal_error:?STABLE_CODES` ↔ manifest ↔ ErrorEnvelope ↔ README §7 表格/计数），15/16 计数漂移消除。
- **CD-021 CLOSED（D-15）**：manifest INT-43/45..49 actor 改为 `application | integration system (ibs_ HMAC)`、INT-50 标注 system sender 腿，与冻结表 domain 标注对齐（历史双域值已随 R04 统一退役，现役冻结表全部 integration_system）。
- 维持 OPEN（属主拍板/合同修订项，行为不改、测试按真值）：CD-002/003/004..020/022..039 中除上述两条外全部保持原状态；本 RUN 未改任何业务行为。
- INT-57（本 RUN 新增）：无漂移——实现/冻结表/manifest/OpenAPI/Postman 五源一致（rate=internal_write，idempotency=required，domain=integration_system）。
