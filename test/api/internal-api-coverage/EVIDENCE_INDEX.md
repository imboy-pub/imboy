# EVIDENCE_INDEX — RUN intapi-cov-20261208T1250Z

> 每条收据：ID / 时间 / 实际命令 / 退出码 / 关键输出 / 日志位置。禁并发复写；A0 串行更新。

## EVD-000 — P00 恢复现场 + API 清点（2026-12-08T12:50Z）

| # | 验证项 | 命令（实际执行） | 退出码 | 关键结果 |
|---|---|---|---|---|
| 1 | 主检出状态 | `cd imboy && git rev-parse --show-toplevel && git branch --show-current && git log --oneline -3` | 0 | main @ cc76d61e4；脏文件仅 RTC 车道 2 个 docs 文件（非本任务） |
| 2 | 无先前 RUN | `ls test/api/internal-api-coverage/`、`git worktree list`、`git branch -a \| grep internal` | 0/1 | 目录 NOT EXIST；唯一 worktree=主检出；无相关分支 → **首次执行** |
| 3 | manifest ID 清点 | `grep -c -E '^\s*-?\s*(id\|operationId):' api/internal/v1/manifest.yaml` | 0 | 58（含 HUMAN-SSO-01 人类面 1 条 → 内部面 57） |
| 4 | 路由注册表清点 | 通读 `src/api/enterprise_internal_routes.erl` routes()/0 | — | 57 条注册（GI-31+INT-01..56），与既有 wiring 测试断言一致 |
| 5 | 契约门禁现状 | `head test/rest/contracts.tsv`、`grep -c internal test/rest/contracts.tsv` | 0 | 9 行全人类面，internal=0 行（P11 缺口锚点） |
| 6 | worktree 创建 | `git worktree add /Users/leeyi/project/imboy.pub/_task_worktrees/imboy-intapi-cov -b feat/intapi-cov-20261208T1250Z cc76d61e4` | 0 | 分支 feat/intapi-cov-20261208T1250Z @ cc76d61e4 |
| 7 | worktree 构建 | `cp -Rc ../imboy/deps ./deps && make compile` | 0 | APP imboy 编译通过（COMPILE_EXIT=0） |
| 8 | 基架真跑 | `INTBE02_INTTEST_PG_USER=… INTBE02_INTTEST_PG_PASSWORD=… make eunit t=enterprise_internal_pg_tests` | 见 T-06 收据 | （在飞） |

## 环境事实（T-06 供给）

- 本机 PG：docker `imboy_pg18` @ 127.0.0.1:4323（user=imboy_user，见 config/sys.config.example pg_conf/super_account 注释）。
- marker 库机制：`test/common/inttest_marker_db.erl` 强制要求 `INTBE02_INTTEST_PG_USER/_PG_PASSWORD` env；在 4323 服务器上自建一次性 marker 库并全链迁移，teardown 整库 DROP；不触碰 imboy_v1 dev 库。
- 聚焦跑法：`make eunit t=<module>`（Makefile:79-88 证实 t= 直通，绕过全量排除表）。
- 已知坑（记忆）：worktree 目录必须 `imboy-` 前缀；同目录禁并发构建；裸 make eunit 需 -config 注入（Makefile 139-146 自动补 config/sys.runtime）。

## EVD-001 — T-06 基架真跑首轮（2026-12-08T13:0xZ）

- 命令：`INTBE02_INTTEST_PG_USER=imboy_user INTBE02_INTTEST_PG_PASSWORD=abc54321 make eunit t=enterprise_internal_pg_tests`
- 日志：会话后台任务输出（首轮）；复跑 `/tmp/intapi-cov-a1/t06_rerun.log`
- 结果：**Failed 5 / Passed 29**（make Error 2；首轮 shell 管道 T06_EXIT=0 是 tail 退出码，误报源已记录——**后续收据一律落盘日志后读文件判读**）
- 5 红全同根：`enterprise_internal_auth:decide/4` → rate_gate → `enterprise_internal_rate:check/2` → `ensure_existing` → throttle scope 不存在 → `rate_not_configured` → `security_gate_closed`
- 根因：GAP-04 收紧后 throttle scope 仅 boot 期可创建（`src/api/enterprise_internal_rate.erl:135` 注释实证；产品 boot 装配修复 83d314bca 已在 HEAD）；`enterprise_internal_pg_tests` 夹具只 set_env 未 `boot_install()`，eunit 不走完整 app boot
- 定性：**main 基线既有红（非本 RUN 引入）**，测试夹具缺口；修复=夹具补 `ok = enterprise_internal_rate:boot_install()`（对齐 intbe02_http_support 序列，零断言降低）
- 附带发现：判读管道退出码不可靠——`cmd | tail; echo $?` 取的是 tail 的退出码，已立纪律：长跑命令一律重定向落盘 + 单独取 RC。

## EVD-002 — T-04 既有覆盖基线审计（A1-d，2026-12-08T13:2xZ）

- 产出：`/tmp/intapi-cov-a1/coverage-baseline.md`（仓库零改动）；关键结论入 COVERAGE 报告
- **覆盖分布**：IMPLEMENTED 51 / PARTIAL 6（GI-31、INT-52..56 = BE10/BE11 system 腿，eunit 门内仅 401 transport 腿）/ NOT_IMPLEMENTED 0
- **Top 缺口**：INT-54 全缺行为腿；INT-52/55/56/53 仅 e2e 轨道单 happy-path；GI-31/INT-03/07/09/11/12/22/32 无 HTTP 层参数负例；群族跨 Org 头注入负例缺
- **审计欠账白名单**：DEVIATION 九条（GI-31、INT-52/54/55/56 + 只读 INT-03/07/16/17）登记于 `enterprise_internal_audit_policy_pg_tests.erl:88-101`
- **执行入口事实核查**：A1-d 报告的 `make eunit-local` 目标在本分支 Makefile **不存在**（仅注释提及）——已验证入口 = `IMBOYENV=test INTBE02_INTTEST_PG_USER=… INTBE02_INTTEST_PG_PASSWORD=… make eunit t=<module>`（`intbe02_http_support.erl:347` 硬断言 `IMBOYENV=:= "test"` 实证；EPGZ02 前缀套件无此断言，T-06 无 IMBOYENV 亦通过）
- P04..P12 优先级据此重排：system 腿六条 + HTTP 参数负例缺口为第一批

## EVD-003 — T-06b intbe02 基架全链验证（2026-12-08T21:1xZ）

- 命令：`IMBOYENV=test INTBE02_INTTEST_PG_USER=… INTBE02_INTTEST_PG_PASSWORD=… make eunit t=enterprise_internal_wiring_http_tests`
- 日志：`/tmp/intapi-cov-a1/t06b_wiring.log`
- 结果：**All 9 tests passed，MAKE_EXIT=0**（含 IMBOYENV=test 硬断言路径、marker PG、真 listener、covered_ids 登记）
- 结论：新测试统一载体 = intbe02 基架；执行入口实证有效。

## EVD-004 — T-01/T-02 参数盘点（A1-a/A1-b，2026-12-08T21:2xZ）

- 产出：`/tmp/intapi-cov-a1/params-a.md`（45KB，16 op 全参数级明细+file:line）；`/tmp/intapi-cov-a1/params-b.md`（327 行，18 op）
- 参数规模速览：INT-09=18 body 字段（含禁字段族）、INT-10=1+17、INT-07=6 字段三态操作、GI-31=4 body 字段但断言 9 行文本格式、INT-20=roles 数组≤200 嵌套两字段
- 重大发现移交 CONTRACT_DRIFT.md（CD-004..）与 IMPLEMENTATION_DEFECT 候选（INT-16 双条，待 HTTP 复现）

## EVD-005 — T-12a GI-31 参数矩阵套件全绿（2026-12-08T21:5xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_USER=… INTBE02_INTTEST_PG_PASSWORD=… make eunit t=enterprise_sso_issue_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/t12a_final9.log`（`All 21 tests passed.`，MAKE_EXIT=0）
- 新文件：`test/api/intbe02_sso_support.erl`（system 域种子+断言铸造 harness，复用 intbe02 基架）、`test/api/enterprise_sso_issue_param_http_tests.erl`（21 例参数矩阵）
- 覆盖：正例(200+ticket/nonce/audit 三表 DB 断言)、四键 MISSING×4、NULL、WRONG_TYPE、challenge 42B/44B 边界、CCM 非法枚举×2、8 行 FORMAT、非法 jti charset（服务端 parse）、签名后篡改、过期、窗口>300s、aud 未注册、jti 重放（恰一票一 nonce）、ext_org≠绑定、ext_sub 未映射(422)、iss≠凭证前缀、OpenAPI legacy 字段忽略(CD-004 真值)
- 攻坚收据链（红→绿迭代 r1..r9，全部留痕 /tmp/intapi-cov-a1/t12a_gi31_*.log / t12a_final*.log）：
  1. default_jti 拼接跌破 16B 下限 → 12B 随机 hex
  2. 基架响应无 json 键 → jsone:decode(body)
  3. 手敲 challenge 常量 42B≠43B → binary:copy(43)（教训入宏注释）
  4. **IDEFC-004 实锤**：missing code_challenge → handler badarg 500（crash report 留档 t12a_final7.log）
  5. nonce 表存裸 jti 非 digest（repo INSERT 证据）
  6. identity_not_mapped 真值=422（logic :332）
  7. PARAM-021 NOT_APPLICABLE：uq_eei_source_org_ext 约束使 G-6 HTTP 层不可达
  8. eunit 无 skip 语义（仓内先例 talk_record_attachment_lifecycle_tests:34）→ 生成器让位
- **环境重大事件**：umbrella `_task_worktrees` 间歇 iCloud 驱逐（记忆已知坑本轮再实证：后台跑 cd ENOENT 空日志退出）→ **worktree 已迁 `/private/tmp/imboy-intapi-cov`**，迁移后修复 .d/test-compile-files 烙印旧绝对路径

## EVD-006 — T-12b INT-51..55 system 腿套件全绿（2026-12-08T22:0xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_webhook_system_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/t12b_r8.log`（`All 23 tests passed.`，MAKE_EXIT=0）
- 新文件：`test/api/enterprise_webhook_system_param_http_tests.erl`（23 例）；support 增强：`sys_http/5`（header merge 语义）+ mint iat_abs/exp_abs
- 覆盖：INT-51 六例（valid+pending 行 DB 断言/字节相等负例/缺键/多余键/replay 无重复行/同 key 异 body 409）；INT-52 八例（valid v1+secret_once+配置行 DB 断言/缺 url/缺 events/空 events/未知事件/超长 url/**IDEFC-003 复现（合法枚举 400）**/同 key 重放不 bump version）；INT-53 四例（无配置 404/valid 信封无 summary/page_size=51/legacy 门缺位 CD-029）；INT-54 三例（坏 id 404/未知 id/缺幂等键）；INT-55 三例（无配置 400 CD-030/valid+幂等重放同投递 id）
- 关键真值发现（全部已断言+入 CD）：with_public_dns 只替身精确主机 oa.customer.example.com；INT-51 body 与 X-Imboy-Organization 逐字节相等（换目标必须成对换头）；request_tx ON CONFLICT DO NOTHING（种子行占位则落 existing 分支）；INT-52 重放=首建存储响应原样回放（含 secret_once 快照）；INT-55 投递时 SSRF 重新钉扎（需 DNS 窗口）
- 迭代 r1..r8 全留痕 /tmp/intapi-cov-a1/t12b_r*.log

## EVD-007 — T-12c INT-56 套件全绿（2026-12-08T22:2xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_notification_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/t12c_r10.log`（`All 7 tests passed.`，MAKE_EXIT=0）
- 新文件：`test/api/enterprise_notification_param_http_tests.erl`（7 例）
- 覆盖：未知会话 404（O-07）/ 无 session 409 cs_session_required / closed session 409（门谓词逐字）/ 开放 session 受理 200 / INV-5 禁字段 400（CD-024 实现真值）/ 非数字 conv id 404（CD-025 实证）/ O-08 关闸后重放仍 200 且响应体逐字节等于首次存证
- CS 夹具链（全实证）：customer_service_seat（fk_csss_seat 前置）→ enterprise_contact（bigint id，fk_ec_contact）→ enterprise_conversation（BID 995701=intbe02 基架既有）→ customer_service_session（status ∈ queued/active/closed，'open' 触发 ck_csss_status check 违例）
- 至此 **P09 system 腿家族全收口**：GI-31(21)+INT-51..55(25)+INT-56(7)=53 例真 HTTP 测试全绿

## 后续收据

## EVD-008 — T-07/P04a INT-03 resolve 参数矩阵 7 例全绿 + INT-54 回放两例补录收据（2026-12-08T23:0xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_identity_resolve_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04a_r2.log`（`All 7 tests passed.`，MAKE_EXIT=0；r1=syntax error 未跑通，已修）
- 新文件：`test/api/enterprise_identity_resolve_param_http_tests.erl`（7 例，App 域 cred_a + EXT_H1↔H_A1 既有映射）
- 覆盖：缺 external_user_ids 400 / 非 list 400 / 空数组 400 / 101 超批 400 / 元素整数 400 / 元素 >256B 400（全 invalid_request）/ valid 部分命中（EXT_H1 命中回映射、未映射 id 静默缺席；read-only 无副作用）
- 补录：INT-54-IDEM-001 + INT-54-PARAM-004 两例（277d00f00 已提交但目录漏登）收据=`/tmp/intapi-cov-a1/t12b2_r1.log`（`All 25 tests passed.`，MAKE_EXIT=0）→ 目录 status EXECUTED_PASS EVD-008
- 台账修复：CASE_CATALOG 生成器升级 v2 合并模式（重生成保留 operator status/receipt 列 + EXTRA_ROWS 保 BLOCKED/NA 行 + 去重）——v1 重生成实证会清列丢行，且坐实 HEAD 目录含 INT-56-PARAM-001..006 各重复两份（先前登记缺陷，本次去重）
- 目录终态：62 行（53 唯一旧例 + INT-03×7 + INT-54×2 补录），零 IMPL 占位残留

## EVD-009 — T-07/P04b INT-11 friend-requests 参数矩阵 15 例全绿（2026-12-08T23:2xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_friend_request_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04b_r4.log`（`All 15 tests passed.`，MAKE_EXIT=0；r1=syntax error 缺 end/r2=cover_op undef/r3=IDEM-001 撞 already_requested，迭代全留痕）
- 新文件：`test/api/enterprise_friend_request_param_http_tests.erl`（15 例，App 域 cred_a + EXT_H1..3↔H_A1..3 既有映射，零新种子）
- 覆盖：valid（200 pending+user_friend status=0 行+审计 friend_request.created resource_id=null detail ext 对 DB 断言）/缺 sender/缺 target/null sender/自发 request/greeting 501B/greeting int/sender 257B→400 invalid_request/sender 未映射与 target 未映射→422 identity_not_mapped（指侧 detail 不上信封）/同方向重申→400 already_requested 且零新行/未知键白名单静默→200/缺幂等键→400（INT-54 同款）/同 key 同 body 重放→存证原样（digest 按原始字节，含白名单外键）+零新行/同 key 异 body→409 idempotency_conflict（INT-51 同款）
- 坑（复用价值）：IDEM 重放例不能自建首调（会撞 already_requested 门）——须重放先前例的 key+字节同 body；cover_op 在 sso_support，基架原语=intbe02_http_support:cover(OpId, State)

## EVD-010 — T-07/P04c INT-09 messages/direct 参数矩阵 26 例全绿（2026-12-08T23:5xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_message_direct_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04c_r2.log`（`All 26 tests passed.`，MAKE_EXIT=0；r1=1 红=PARAM-020 语境错，r2 全绿）
- 新文件：`test/api/enterprise_message_direct_param_http_tests.erl`（26 例；confirmed 附件夹具镜像 enterprise_message_authorization_http_checks:confirmed/3）
- 覆盖：application/human 双正例（msg_c2c from_id=principal 995014 / H_A1 + enterprise_message_origin sender_kind/application_id DB 断言）/缺 sender_mode/未知枚举/退役域凭证误用 system 态 400/缺 recipient/未映射 422/缺 msg_type/未知枚举 video(DRIFT-09a 真值)/text 缺 content/空 content/4001B/human 缺 sender/application 带 sender(INV-5)/display 别名(BE08)/as_user_id(INV-5)→400/image 缺 object_key/link_card 缺 url/ftp scheme/action_params 非 map(card 语境)→400/width 负数与 description 2001B→200 静默不带(payload 断言)/缺幂等键 400/重放存证原样+零新行/异 body 409
- **实现真值修正（对 params-a.md 盘点）**：action_params 非 map 校验**仅在 business_action_card 分支**（logic action_params/1 只被 card payload 调用）——text 语境非 map 静默忽略 200（PARAM-024 留证）；card 语境必拒（PARAM-020）
- 复用：App A principal=PRIN_A(995014) 已种（:733 注释+DB 断言实证），application 态正例零额外种子

## EVD-011 — T-07/P04d INT-10 group messages 参数矩阵 13 例全绿（2026-12-09T00:1xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_message_group_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04d_r3.log`（`All 13 tests passed.`，MAKE_EXIT=0；r1=2 红（group_info 表名猜错+system 态语境）/r2=1 红（42P18 参数类型）/r3 全绿）
- 新文件：`test/api/enterprise_message_group_param_http_tests.erl`（13 例；grp_human=995301 唯一成员 H_A1 既有夹具）
- 覆盖：human 成员/application 双正例（msg_c2g from_id=H_A1/principal）+非成员 403 organization_boundary_violation 零新行+未知群 404+归档 ws 404（临时群挂 WS_A2 用后恢复）+recipient 键静默忽略 200+human 缺 sender/content 4001B/as_user_id 400+幂等重放零新行+**同 key 换群路径 409**（digest 含 group_path）
- **真值三钉（r1/r2 实证）**：①退役域凭证（原前缀字面量已从交付树退役）system 态=400 invalid_request（sender 解析先于群 scope 门；403 system_group_scope_denied 仅真 ibs_ 可达→P10）；②非数字 group_id=400 invalid_request（handler guard 生效，与 INT-56 CD-025 404 对照）；③归档夹具坑=`"group"` 表整型列须字符串拼接（42P18 indeterminate_datatype，elib_pg 参数无类型提示）

## EVD-012 — T-07/P04e INT-01 self 读 + INT-02 bind 参数矩阵 17 例全绿（2026-12-09T00:4xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_identity_bind_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04e_r4.log`（`All 17 tests passed.`，MAKE_EXIT=0；r1..r3 迭代留痕）
- 新文件：`test/api/enterprise_identity_bind_param_http_tests.erl`（INT-01×3 + INT-02×14）
- INT-01 覆盖：GET self 200 七字段+org/app 匹配（DB 实值断言）/无幂等键 200（not_required）/POST 同路径 404（CD-031 middleware no-oracle；handler 405 死代码）
- INT-02 覆盖：valid→200+enterprise_external_identity 行（org/app/ext 定位 user_id=ALICE）/缺 ext/缺 uid/空 ext/257B/uid 字符串/uid float→400/非成员 403/H_A3 影子（account_type=3 翻转恢复）→422/换绑 PRIN_A→409 resource_conflict/ALICE 重绑新 ext→400 user_already_mapped/缺幂等键 400/重放存证+行恰一/异 body 409
- **坑（高复用价值）**：①seed_mapping 已占 EXT_H1..3↔H_A1..3——绑 H_A1..3 必撞 user_already_mapped 400；合法绑定锚=未映射 org 成员 ALICE(995017)/PRIN_A(995014)；②State 无 org_a 键（fixture(org_a, State) 才是正确取法，maps:get(org_a, State)=badkey）；③目录 method 列=合同方法（PUT），探测方法（POST 404 例）由 Case 名承载

## EVD-013 — T-07/P04f INT-04/05/06 群族合并卡 26 例全绿（2026-12-09T01:2xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_group_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04f_r6.log`（`All 26 tests passed.`，MAKE_EXIT=0；r1=setup bind invalid_member/r2=3 红（503 真值+grp_human owner 行缺）/r3-r5=审计连坐+目标错位迭代/r6 全绿）
- 新文件：`test/api/enterprise_group_param_http_tests.erl`（INT-04×14 + INT-05×7 + INT-06×4 + IDEM×3…共 26）
- INT-04：valid（group 行 id+ws 定位+audit group.created resource_id=group_id）/缺 ws=**503 security_gate_closed（CD-032）**/缺 title/members、members 空/非 list、title 201B、intro 2001B、owner∉members→400/未知键白名单丢→200/跨 Org ws 边界拒/缺幂等键 400/重放存证恰一群/异 body 409
- INT-05：valid add→200 added=1+member 行/缺键/空数组→400/未映射→422/**已映射非 ws 成员（setup 补绑 ALICE↔新 ext）→400**/未知群 404/**同 key 换群路径 409**/重放存证行恰一
- INT-06：移非 owner→200 removed≥1/移 owner→400 cannot_remove_group_owner/重复移→200 already_absent/空 body→400
- **夹具重大发现**：harness grp_human 无 role=4 owner 成员行→count_active_owners_tx=0→任意 remove 撞 last_owner_not_removable 400（r2 实证）——INT-05/06 夹具必须经真实 INT-04 建群（owner 自动落角色行）；bind_tx 自带 classify（非 org 成员 invalid_member），"已映射非 ws 成员"锚只能用 ALICE 系 org 成员

## EVD-014 — T-07/P04g INT-07 presign + INT-08 confirm 参数矩阵 19 例全绿（2026-12-09T02:0xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_asset_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04g_r3.log`（`All 19 tests passed.`，MAKE_EXIT=0；r1=4 红（attachment 列名+500 未钉）/r2=2 红（确定性取证）/r3 全绿）
- 新文件：`test/api/enterprise_asset_param_http_tests.erl`（INT-07×11 + INT-08×8）
- INT-07：valid register（稳定字段+put_url+UUID 透传）/缺 file_name/mime、size=0、短 uuid→400/未知 operation 落 register→200（枚举不拒真值）/status 无定位键→400/未知 id→**500（IDEFC-005 CONFIRMED×2）**/已知 id→200 只读视图/缺幂等键 400/**replay=稳定字段逐字一致+put_url 重签**（断稳定子集非全 body——:352-372 语义）
- INT-08：**E2E presign→httpc PUT(s3_stub 拦截)→confirm→200+attachment 行**/缺 key/非 eoa 域→400/跨 org well-formed→404/own 域未登记→400 invalid_request（not_presigned=detail 原子不外显，:482 真值）/hash 63B→400/缺幂等键 400/重放快照行恰一
- 复用：**S3 全 stub 可行**——garage_mode=stub meck 拦 httpc:request，测试进程直接 httpc PUT put_url 即入库；attachment 键列=**path**（非 object_key，r1 42703 实证）

## EVD-015 — T-07/P04h INT-12 App configure + INT-13 App replay 15 例全绿（2026-12-09T02:4xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_webhook_app_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04h_r6.log`（`All 15 tests passed.`，MAKE_EXIT=0；r1=触发器 23514（eapp 行须 born pending+三元一致）/r2=编译/r3=5 红（窗口污染串联）/r4=1 红（rotated 键名）/r6 全绿）
- 新文件：`test/api/enterprise_webhook_app_param_http_tests.erl`（INT-12×11 + INT-13×4）
- INT-12：valid 首配（bot 行 user_id=principal+whsec_ secret）/缺 url/events/未知事件/空 host/status 坏枚举→400/空 events→**200 设计语义（CD-033）**/rotate→200 rotated 键+新 secret/缺幂等键 400/同 key 重放代际不 bump/**SSRF IP 字面量→500（IDEFC-006，套件末位）**
- INT-13：valid replay（DNS 窗）→200+ewh_replay_of 行+event_type 沿用/未知 id→404/禁用配置→**400 guard 拒（CD-034，no-oracle 失效）**/同 key 存证重放零新行
- 夹具真值：**trg_ewh_delivery_guard**——eapp 行 born 'pending' 强制+三元一致（org/app/bot_id↔principal）强制+跨 org 行物理插不进（bot 行须先经 INT-12 建立）；born pending 后 UPDATE 'success'（guard 为 INSERT-only）即满足 replay_finalize 终态门
- 坑：**SSRF crash 污染 DNS 替身窗口**（r3：其后守卫类全 400）→ SSRF 例排套件最末；INT-12 响应键=rotated（:426）非 manifest secret_rotated

## EVD-016 — T-07/P04i INT-14 exchange single_use 13 例全绿（2026-12-09T03:2xZ）——**T-07 全收口**

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_oa_sso_exchange_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p04i_r2.log`（`All 13 tests passed.`，MAKE_EXIT=0；r1=1 红=org_a badkey 老坑复现（State 无该键）/r2 全绿）
- 新文件：`test/api/enterprise_oa_sso_exchange_param_http_tests.erl`（13 例）
- 覆盖：E2E seed（issue_tx/8 直种未来过期行）→ 200 **裸五字段 payload**（无信封；org/app/user/external/consumed_at 全断言）+consumed_at 落库+audit oa.sso.exchanged 同事务/重放已消费→404（NEG-03 拒绝非回放）+**零新审计行**/缺三键、坏前缀、code 7B、http:// redirect、#fragment、nonce 15B→400/未知 code、redirect 错配、过期→404（NEG-01 no-oracle）
- single_use 语义实证：全套件零 Idempotency-Key 头照常走完（豁免 gate）；重放=404 拒绝而非存证回放——与 required 幂等族（replay 原样）形成两族对照
- **T-07 终态：INT-01..14 全收口 151 例**（7+15+26+13+17+26+19+15+13=151）；RUN 累计 204 例真 HTTP 绿（system 腿 53+App 腿 151）

## EVD-017 — T-08/P05a INT-15 revoke + INT-16 directory 分页 15 例全绿（2026-12-09T03:5xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_identity_revoke_directory_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p05a_r1.log`（`All 15 tests passed.`，MAKE_EXIT=0——**净稿首跑全绿**）
- 新文件：`test/api/enterprise_identity_revoke_directory_param_http_tests.erl`（INT-15×8 + INT-16×7）
- INT-15：bind-then-revoke（bind_tx 临时 ext↔ALICE）→200 removed+revoked=true+软删行 status=removed+审计 identity.mapping.revoked/缺/非 binary/257B→400/未知→404 no-oracle/缺幂等键 400/重放存证/异 body 409
- INT-16：valid 默认页（items+page_size=50+has_more+next_cursor 全断言）/page_size 0/101/字符串→400/ws_id 负数→400/垃圾 cursor→400（CURSOR-V2 不回显原因）/valid ws 过滤→200 页形
- IDEFC-001/002（ibs_ 域 500+workspace 过滤失效）留 P10 ibs_ 卡复现——本卡 App 域先钉

## EVD-018 — T-08/P05b INT-17 directory/users + INT-18/19 group read/patch 21 例全绿（2026-12-09T04:5xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_group_read_patch_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p05b_r1.log`（净稿首跑 `All 21 tests passed.` MAKE_EXIT=0，foreign-ws 例为 403/404 双真值容忍）→ 钉死后 `/tmp/intapi-cov-a1/p05b_r2.log`（`All 21 tests passed.` MAKE_EXIT=0）
- 新文件：`test/api/enterprise_group_read_patch_param_http_tests.erl`（INT-17×7 + INT-18×5 + INT-19×9=21；setup 经真实 INT-04 建 patch-group 存 patch_group_id）
- INT-17：默认页形 page_size=50+四键/items 四字段全断言/page_size 0、101/垃圾 cursor/ws_id 负数→400/own ws→200 页形/**foreign ws（Org_B）→403 organization_boundary_violation（r1 实证+代码链钉死：workspace_tx 跨 org→org_boundary→reply 403）**
- INT-18：INT-04 群详情→200 七键+origin{application_id,workspace_id,status,mine=true}+owner H_A1 role=4 行/grp_human（无 origin 行）→**origin=null 真值**/未知 995300999→404/非数字段→400 middleware 白名单/归档群（临时 995303 挂 WS_A2 status=0，整型列字面量 SQL，try-after 删除恢复）→404
- INT-19：valid title→200 updated+DB 行+审计 group.updated(detail.title_changed=true)/空 body→400 empty_update/title 201B、intro 2001B、title null→400/未知键 allowlist 静默丢→200（ws/members 未被改写断言）/缺幂等键→400/重放存证（digest 具体群路径）/异 body→409
- 环境事件：r2 首试 setup 失败 **PG 53100 disk_full**（`/tmp/intapi-cov-a1/p05b_r2.log` 首段；Docker 卷近满）——清 63 个本车道历史 `inttest_intbe02%` disposable 库（2.5GB，`/tmp/intapi-cov-a1/drop_stale_inttest.sql`）后复跑绿；`inttest_imboy%` 前缀=他车道产物**未碰**
- RUN 累计 **240 例真 HTTP 绿**（219+21）；CASE_CATALOG 242 行零占位

## EVD-019 — T-08/P05b INT-20 member_roles + INT-21 archive 21 例全绿（2026-12-09T05:0xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_group_roles_archive_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p05b2_r1.log`（20/21，INT-21-PARAM-002 真值修正）→ `p05b2_r2.log`（20/21，新 key 再归档实码 404 取证）→ **`p05b2_r3.log`（`All 21 tests passed.` MAKE_EXIT=0，双语义钉死版）**
- 新文件：`test/api/enterprise_group_roles_archive_param_http_tests.erl`（INT-20×14 + INT-21×7=21；setup 经真实 INT-04 建 roles-group（H1+H2）与 archive-group（H1）双夹具）
- INT-20：valid 单人 role=2→200 updated=1+DB group_member.role=2+审计 group.member_roles.set/缺 roles、空数组、非 list、entry 缺 ext、role=4 群主枚举、改群主→400/未映射→422 identity_not_mapped/EXT_H3 非本群成员→400（not_member 真值=invalid_request，r1 钉死）/未知群→404/重复同角色→unchanged 业务幂等/缺幂等键→400/重放存证/异 body→409
- INT-21：归档本 App 群→200 archived=true+DB status=0+归属行 archived+审计 group.archived/**同 key 重放=存证回放原样 already=false；新 key 再归档=404（boundary active 过滤先于 logic，already=true 分支 HTTP 不可达→CD-035 新账）**/归档后 GET 详情 404 fail-closed 交叉实证/grp_human→400 not_group_owner_application/未知→404/缺幂等键→400/同 key 异 body→409（DELETE body 进 digest）
- RUN 累计 **261 例真 HTTP 绿**（240+21）；CASE_CATALOG 264 行零占位；CD 表+CD-035

## EVD-020 — T-08/P05b 尾卡 INT-22 governance + INT-23 deliveries 26 例全绿（2026-12-09T05:2xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_governance_deliveries_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p05b3_r1.log`（21/26：uuid bit-syntax 语法错修后 5 败同根因=**默认留存 365 天**，set_retention 30d=缩短被拒/purge 前置=retention 到期且失败请求不入幂等库连锁 400）→ `p05b3_r2.log`（24/26：UPDATE 种过期撞 **23514**）→ `p05b3_r3.log`（24/26：DELETE 同撞 23514）→ **`p05b3_r4.log`（`All 26 tests passed.` MAKE_EXIT=0）**
- 新文件：`test/api/enterprise_governance_deliveries_param_http_tests.erl`（INT-22×17 + INT-23×9=26；每正例 presign→httpc PUT(stub)→confirm 造独立文件；IDEM 三例共用 setup gov 文件）
- INT-22 真值沉淀：**set_retention extend-only**（valid=400d；30d 缩短→400 retention_not_extended=PARAM-015 单独钉；**migration 00000140 触发器 trg_efapi_attachment_retention_guard DB 层同样强制只可延长且拦 DELETE——种过期须 DISABLE TRIGGER 包 UPDATE 后 ENABLE 还原**，trg 拦截本身=extend-only 语义 DB 层加固，非缺陷）；purge 前置=hold none+retention 到期（DB 种过期后 200 purged+purged_at+purge_state 终态）；re-purge→400 终态；unknown key no-oracle 404；审计 file.governance.op(detail.op) 三例 DB 断言
- INT-23 真值：默认 page_size=20+summary.status_counts/page_size 0、51、非整数/垃圾 cursor→400/**page、size 任一→400 cursor_required_v1（versioned 迁移码）**/status=dead→200/未知 status→200 静默不过滤（**CD-036 CANDIDATE 新账**：openapi enum 未声明该行为）
- RUN 累计 **287 例真 HTTP 绿**（261+26）；CASE_CATALOG 290 行零占位；CD 表+CD-036；**T-08=INT-15..23 全收口（15+21+21+26=83 例，EVD-017..020）**

## EVD-021 — T-09/P06a INT-24 workspaces 列表 + INT-25 详情 11 例全绿（2026-12-09T05:4xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_workspace_read_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p06a_r1.log`（净稿首跑 `All 11 tests passed.` MAKE_EXIT=0，foreign-ws 容忍双真值）→ 钉死后 `p06a_r2.log`（`All 11 tests passed.` MAKE_EXIT=0）
- 新文件：`test/api/enterprise_workspace_read_param_http_tests.erl`（INT-24×6 + INT-25×5=11；基架 ws_a1/ws_a2/ws_b1 现成夹具零新种）
- INT-24：默认 limit=50+四键+item 五键+行集含 ws_a1/page_size 0、101→400/**page_size+limit 同传→400（别名组合禁，不比较值）**/垃圾 cursor→400/limit 单传→200 回显（v1 别名）
- INT-25：ws_a1/ws_a2 详情五键/未知 995300999→404/非数字段→400/**foreign ws_b1→404 no-oracle 钉死**（locate SQL `WHERE id AND organization_id AND status='active'` deny-precedence，边界 403 分支本 op 不可达——r1 实证+代码链）
- 复核项（非缺陷）：params-b 冻结表注释「行集被 Grant 覆盖 W 收窄」与实际 SQL 仅 org 过滤有出入（既有盘点已列检查项，本卡行为实证=org 级过滤）
- RUN 累计 **298 例真 HTTP 绿**（287+11）；CASE_CATALOG 301 行零占位

## EVD-022 — T-09/P06b INT-26 groups 列表 + INT-27 群成员页 14 例全绿（2026-12-09T05:5xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_group_list_members_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p06b_r1.log`（首试 bit-syntax 段内本地调用语法错→绑变量修后 **`All 14 tests passed.` MAKE_EXIT=0 净稿全绿**）
- 新文件：`test/api/enterprise_group_list_members_param_http_tests.erl`（INT-26×6 + INT-27×8=14；setup 经真实 INT-04 建 G_A(H1+H2)/G_B(H1) 双夹具）
- INT-26：默认 limit=50+envelope 四键+item 五键/**行集定义实证：INT-04 建群在列、harness grp_human（无 origin 行）不在列**（BE06 N-5 归属可见性）/page_size 0、101/别名同传/垃圾 cursor→400
- INT-27：默认页含 owner user_id role=4 行/limit=1 别名→200/page_size 101/垃圾 cursor→400/**游标 filter 绑定 group_id：同群复用 200、跨群（G_A cursor 打 G_B）→400**（filter 绑定拒实证）/未知群 404/非数字段 400
- 复用配方：**bit syntax 段内不可本地函数调用/不可 fun 变量调用**（remote 形或先绑变量）；游标拼 query 须 percent-encode
- RUN 累计 **312 例真 HTTP 绿**（298+14）；CASE_CATALOG 315 行零占位

## EVD-023 — T-09/P06c INT-28 projects 列表 + INT-29 详情 14 例全绿（2026-12-09T06:0xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_project_read_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p06c_r1.log`（净稿首跑 14/14，foreign-ws 容忍）→ 钉死后 `p06c_r2.log`（`All 14 tests passed.` MAKE_EXIT=0）
- 新文件：`test/api/enterprise_project_read_param_http_tests.erl`（INT-28×11 + INT-29×3=14；夹具 prj_a1=995401 ws_a1 'active' 基架现成）
- INT-28：workspace_id 必填（缺/非整数→400）/status 枚举（active 含 prj_a1、**done 行集不含 active prj**=filter 实证、bogus→400）/foreign ws_b1→**403 organization_boundary_violation 钉死**（与 INT-17 同链：W 取自 query 无 locate 前置）/page_size 0、101/别名同传/垃圾 cursor→400
- INT-29：prj_a1 七键详情（workspace_id=ws_a1、status='active' 全断言）/未知 404/非数字段 400
- RUN 累计 **326 例真 HTTP 绿**（312+14）；CASE_CATALOG 329 行零占位

## EVD-024 — T-09/P06d INT-30/31 channels + INT-32 test-delivery 18 例全绿（2026-12-09T06:1xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_channel_webhook_read_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p06d_r1.log`（15/18：INT-32 三例 ping 撞 **SSRF guard 400——ping 必须包 with_public_dns 窗**）→ `p06d_r2.log`（18/18）→ foreign-ws 钉死后 `p06d_r3.log`（`All 18 tests passed.` MAKE_EXIT=0）
- 新文件：`test/api/enterprise_channel_webhook_read_param_http_tests.erl`（INT-30×8 + INT-31×4 + INT-32×6=18）
- INT-30：workspace_id 必填（缺/非整数 400）/ws_a1 行集含 chn_a1+item 六键/foreign ws_b1→**403 钉死**（INT-28 同链）/page_size 0、101/别名同传/垃圾 cursor→400
- INT-31：chn_a1/chn_a2 七键详情/未知 404/非数字段 400
- INT-32：**未配置→400 endpoint_not_configured**（PRIN_A 过 principal 门后 current_url 空）/PUT /webhook 配置（DNS 窗）→200 enabled/**valid ping→200 四键 enqueued=true+DB bot_delivery(webhook.ping)+审计 webhook.test_delivered**/缺幂等键 400/重放存证/**同 key 异 body→存证回放原样（digest 恒 #{} 的 body-ignored 语义实证——与 INT-21 族对照）**
- 复用真值：**ping 类 SSRF-guard op 的 HTTP 调用必须包 with_public_dns**（窗外 guard 拒 400；SSRF 负例仍留 P10）
- RUN 累计 **344 例真 HTTP 绿**（326+18）；CASE_CATALOG 347 行零占位；**T-09=INT-24..32 全收口（11+14+14+18=57 例，EVD-021..024）**

## EVD-025 — T-10/P07a INT-33 seats 列表 + INT-34 详情 13 例全绿（2026-12-09T06:2xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_cs_seat_read_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p07a_r1.log`（usage 列名两修：`amount`→**`counter`**（repo bump_tx 实证）后 **`All 13 tests passed.` MAKE_EXIT=0 净稿全绿**）
- 新文件：`test/api/enterprise_cs_seat_read_param_http_tests.erl`（INT-33×8 + INT-34×5=13；setup SQL 种 enabled 坐席（max_concurrent=3，identity=995701））
- 环境真值：CS feature=编译期宏 include/generated/imboy_product_features.hrl true+beam 在编（cs_seat 路由/逻辑双门全通）；夹具 995701(Org_A)/995702(Org_B) 基架已种
- INT-33：默认 limit=50+item 五键+行集含 995701/limit 别名 200/page_size 0、101/别名同传/垃圾 cursor→400/**未知 query 键即 400**（本族方言）/**读也计数 seat.read usage bump DB 断言**
- INT-34：seed 详情（enabled=true/max_concurrent=3 全断言）/未知 404/**org 域外 995702→404 no-oracle**/非数字段 400/**query validated-then-ignored（page_size=101 详情也 400）**
- RUN 累计 **357 例真 HTTP 绿**（344+13）；CASE_CATALOG 360 行零占位

## EVD-026 — T-10/P07b INT-35 seats 创建 + INT-36 CAS 更新 19 例全绿（2026-12-09T06:3xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_cs_seat_write_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p07b_r1.log`（16/19：审计表+duplicate 真值两修正）→ `p07b_r2.log`（17/19：审计表字符串锚未中）→ **`p07b_r3.log`（`All 19 tests passed.` MAKE_EXIT=0）**
- 新文件：`test/api/enterprise_cs_seat_write_param_http_tests.erl`（INT-35×11 + INT-36×8=19；setup 另种 995703 第二 CS 身份+customer_service_seat_limit=1 额度线）
- 真值沉淀：**CS 族审计落 `customer_service_event` 表**（business_identity_id 定位，非 enterprise_audit_event）；**额度门先于 duplicate 检测**（enabled 重复创建=409 seat_limit_exceeded，23505 不可达）；无 seat_limit 行=unlimited
- INT-35：valid 默认（enabled=true/max=1）+DB+审计/缺双键 400/未知 ws、identity 404/max 0 400/**额度满 409 seat_limit_exceeded**/缺幂等键 400/重放存证/异 body 409
- INT-36：CAS v1→2（max=5+version=2+DB+审计）/双缺 body 400/缺 expected_version、workspace_id 400/**版本不符 409 version_conflict**/max 0 400/未知 404/重放存证
- RUN 累计 **376 例真 HTTP 绿**（357+19）；CASE_CATALOG 379 行零占位

## EVD-027 — T-10/P07c INT-37/38/39 workspaces 写族 23 例全绿（2026-12-09T05:2xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_workspace_write_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p07c_r1..r9.log`（r1 403 全链崩→**owner 须 org owner/admin 真值**；r3 改名断链→LIKE 前缀派生；r4 重放 digest 漂移→自包含对；r6 归档例独立 ws；r9 **`All 23 tests passed.` MAKE_EXIT=0**）
- 新文件：`test/api/enterprise_workspace_write_param_http_tests.erl`（INT-37×9 + INT-38×7 + INT-39×7=23）
- 真值沉淀：**owner_user_id 须 org owner/admin（普通成员=403 organization_boundary_violation，harness 全员 member 需 setup 升 admin）**；**org 默认空间=独立表 organization_default_workspace（harness 直种 ws 无此行）**——setup 种行后钉死：归档默认空间无 replacement=409 resource_conflict（handover_required）、带 replacement=ws_a2=200+default 行交接 DB 断言；幂等重放字节须例内冻结（跨例 version bump→digest 漂移 409）
- INT-37：valid 九键 view+审计 workspace.create/缺 name、owner 400/空白名、201 字符 400/未知键 400/**普通成员 owner 403**/缺幂等键 400/重放存证/异 body 409
- INT-38：CAS version+1+审计 workspace.update/仅 expected_version 400/缺 version 400/版本不符 409/primaryColor 非 #hex6 400/未知 ws 404/重放存证
- INT-39：归档自建 ws 200 archived+审计 workspace.archive/缺 version 400/重放存证/新 key 重归档 404/**默认空间 409 handover+200 replacement 交接双例**
- RUN 累计 **399 例真 HTTP 绿**（376+23）；CASE_CATALOG 402 行零占位

## EVD-028 — T-10/P07d INT-40/41/42 channels 写族 21 例全绿（2026-12-09T06:5xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_channel_write_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p07d_r1.log`（19/21：h_b1 无 fixture 子句（H_B1=995021 宏值直用）+未知 ws 实码 403）→ **`p07d_r2.log`（`All 21 tests passed.` MAKE_EXIT=0）**
- 新文件：`test/api/enterprise_channel_write_param_http_tests.erl`（INT-40×9 + INT-41×7 + INT-42×5=21）
- 真值沉淀：**未知 ws 创建=403 org_boundary（边界先拒；409 resource_conflict 仅现存非 active ws 可达——与 INT-17/28 同链）**；H_B1=995021 无 fixture 子句
- INT-40：valid 十四键 view+DB(scope/status)+审计 channel.create/缺 name、creator 400/name 201 字符 400/**H_B1 creator 403**/未知 ws 403/缺幂等键 400/重放存证/异 body 409
- INT-41：CAS description+审计 channel.update/仅 version 400/缺 version 400/版本不符 409/avatar 321 字符 400/未知 404/重放存证（自包含对）
- INT-42：归档 200 status=0+审计 channel.archive/缺 version 400/重放存证（自建第二频道）/新 key 重归档 404（自建第三频道）/未知 404
- RUN 累计 **420 例真 HTTP 绿**（399+21）；CASE_CATALOG 423 行零占位；**T-10=INT-33..42 全收口（13+19+23+21=76 例，EVD-025..028）**

## EVD-029 — T-11/P08a INT-45..48 directory source 读族 20 例全绿（2026-12-09T07:0xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_directory_source_read_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p08a_r1.log`（16/20：ext-org 资源定位语义实证）→ `p08a_r2.log`（18/20）→ **`p08a_r3.log`（`All 20 tests passed.` MAKE_EXIT=0）**
- 新文件：`test/api/enterprise_directory_source_read_param_http_tests.erl`（INT-45×6 + INT-46×5 + INT-47×5 + INT-48×4=20）
- 真值沉淀：**external_organization_id=资源定位**（source 表无行 → 404 resource_not_found 而非空页——INT-46/47/48 一致；source 正例行留给 P08b INT-43 sync 卡 API 种后读后验）；App 域 org=0 全量语义=INT-45 无行仍 200 空页
- INT-45：valid 空页形+**Cache-Control: no-store 头断言**/page_size 字符串形态 "0"、"abc"→400/未知键 400/**重复同名 query 键 400**/垃圾 cursor 400
- INT-46/47：缺 external_organization_id 400/status、source_status、projection_status 枚举非法 400/合法枚举+未知 ext-org→404
- INT-48：双必填键缺一 400/未知目标 404/未知键 400
- RUN 累计 **440 例真 HTTP 绿**（420+20）；CASE_CATALOG 443 行零占位

## EVD-030 — T-11/P08b INT-49 memberships PATCH + INT-50 频道消息 19 例全绿（2026-12-09T07:1xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_membership_message_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p08b_r1.log`（17/19）→ r2（18/19）→ r3（18/19）→ **`p08b_r4.log`（`All 19 tests passed.` MAKE_EXIT=0）**
- 新文件：`test/api/enterprise_membership_message_param_http_tests.erl`（INT-49×6 + INT-50×13=19）
- 真值沉淀：频道消息落表=**enterprise_channel_message**（非 msg_channel——那是 direct/group 表）；origin 账本列=**conversation_kind**（非 kind）；human 态 sender_user_id 须 ?EXT_H1 实值（<<"intbe02-ext-h1">>，字面 "ext_h1"=未映射 422）；managed 六重谓词正例与 human 订阅者正例留 P08c sync 卡
- INT-49：四键缺一 400/status bogus 400/未知目标 404
- INT-50：application text→200 六键+DB 三表断言+审计/app 态带 sender_user_id 400/黑名单 400/缺 msg_type、bogus 400/text 缺 content、4001B 400/未知频道 404/human 未映射 422/**human 已映射非订阅者 403**/缺幂等键 400/重放存证/异 body 409
- RUN 累计 **459 例真 HTTP 绿**（440+19）；CASE_CATALOG 462 行零占位；INT-01..50 全部有参数级套件（仅 INT-43 sync 重 op 未动）

## EVD-031 — T-11/P08c INT-43 directory sync 15 例全绿（2026-12-09T07:2xZ）——**INT-01..50 参数级套件全收口**

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_directory_sync_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p08c_r1.log`（8/15：裸 `payload(1)#{}` 语法错修后 App 域 sync 403）→ r1b 种 source 行 → **`p08c_r2.log`（`All 15 tests passed.` MAKE_EXIT=0）**
- 新文件：`test/api/enterprise_directory_sync_param_http_tests.erl`（15 例）
- 真值沉淀：**App 域 sync 需预配 enabled `enterprise_directory_organization_source` 行**（无行=403 organization_boundary_violation fail-closed，bootstrap 需 ADM 预配）；同版异 digest=409 version_conflict、低版 stale=409；replay 持 `idempotent-replayed` 头
- INT-43：valid minimal→200 synced+source 行+审计/缺 organization、departments、persons 400/organization 多键 400/version 0 400/removed 联动两向 400/重复 person 400/ghost parent 拒/缺幂等键 400/重放存证+头/异 body 409/版本冲突 409×2
- RUN 累计 **474 例真 HTTP 绿**（459+15）；CASE_CATALOG 477 行零占位；**57 op 全部有 EXECUTED_PASS 参数级套件**

## EVD-032 — P10 安全专项 ibs_ 域卡 6 例全绿（2026-12-09T07:3xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_… make eunit t=enterprise_ibs_security_param_http_tests`
- 日志：`/tmp/intapi-cov-a1/p10_r1.log`（sso State 错）→ r2（3/6 三真值）→ **`p10_r3.log`（`All 6 tests passed.` MAKE_EXIT=0）**
- 新文件：`test/api/enterprise_ibs_security_param_http_tests.erl`（6 例；sys_http 经 intbe02_sso_support:setup_all）
- **IDEFC-001 升 CONFIRMED(HTTP 复现×2)**：ibs_ 凭证 INT-16 空 body/合法 body 均 500 internal_error（page_mappings_tx 硬取 application_id badarg）
- **CD-037 新账 CONFIRMED**：App 域 INT-16 携 Org_B workspace_id → 200 受理（行集 org 全量含既有映射，ws 未过滤未拒）——与 INT-17 同场景 403 不对称
- 其他真值：INT-17 ibs_ 凭证=404 fail-closed（域不可达不泄露）；ibs_ 群消息 system 态=400 invalid_request；ibs_ INT-45=200 绑定 org 正常面
- SSRF 面（IDEFC-006）维持 P04h 末位留证，本卡未重复触发（防 DNS 窗污染）
- RUN 累计 **480 例真 HTTP 绿**（474+6）

## EVD-033 — P11 覆盖率门禁 GREEN（2026-12-09T07:4xZ）

- 命令：`cd /private/tmp/imboy-intapi-cov && python3 -I scripts/checks/check_intapi_param_coverage.py .`
- 退出码：0（首次 FAIL 两修：状态列复合值前缀语义+让位白名单 GI-31-PARAM-004/021/INT-52-PARAM-007）
- 输出：`OK: 476 rows, 57/57 ops covered, 469 EXECUTED_PASS*, 7 exempt (BLOCKED/NA/REPRO), zero placeholders`
- 新文件：`scripts/checks/check_intapi_param_coverage.py`（零占位门+57 op 覆盖门+状态前缀门，fail-fast exit 1）

## EVD-034 — INT-57 参数级台账扩展 + 门禁三方对账（2026-12-09）

- 新端点 INT-57 `POST /api/internal/v1/directory/persons/provision`（OA 零触接入，P06 实现、P07 并发/幂等验收）。
- `enterprise_directory_provision_param_http_tests` 真实 HTTP+PG 15 例全绿（B 建号/A 幂等/replay/not_synced/invalid/person_unavailable/mobile_mismatch/link_required/+86 归一/缺 key 400/信封 400/>100 400/App 域 404/未知 org 404/审计行）。
- CASE_CATALOG 追加 15 行（INT-57-PARAM-001..015）。
- 台账归位：INT-54 两行占位路径 `{id}` 归一为 `{delivery_id}`；补登 INT-44 `POST /oa/login/tickets`（`enterprise_oa_login_http_tests` 2/2 绿）——旧门禁只比对计数，两个 op 的替换曾互相抵消。
- 门禁升级（`scripts/checks/check_intapi_param_coverage.py`）：EXPECTED_OPS 57→58；新增 manifest↔OpenAPI↔CASE_CATALOG 三方操作集相等、Case ID 唯一、impl_file 在工作区 test/ 实存；复跑输出 `OK: 491 rows, 58/58 ops covered ...`。

## EVD-035 — INT-57 参数全集 020 + E2E 16 步旅程（P09，2026-12-09）

- `enterprise_directory_provision_param_http_tests` **20/20 绿**：新增 5 例——PARAM-016 双形同号（裸号与 +86 两账号并存）→ `conflict/mobile_ambiguous`；PARAM-017 禁用账号（lookup 道与已绑定 lifecycle 道双通道）→ `conflict/account_unavailable`；PARAM-018 同源他人已 claim 同号 → `conflict/identity_taken_in_source`（不建第二账号、不 claim）；PARAM-019 四态混合批（新建/未同步/非法/待登录）单事务 200 且逐人结局独立；PARAM-020 C 态重复 provision 原地续期同一活跃行（行 id 不变、expires_at 递增、活跃行恒 1，禁 DELETE+INSERT）。
- `enterprise_oa_zero_touch_e2e_http_tests` **7/7 绿**：新增 E2E-07 16 步无人值守旅程（零触起点→INT-43 自举→INT-45/47 可读→App 域 404→INT-57 开通→幂等重放→同号幂等→异号拒绝→C 态备料→Owner 边界→本人短信登录→配对消费→八表一致→混合批→审计/幂等台账→终态不变量），断言覆盖 user / enterprise_source_person / enterprise_directory_membership_source / organization_member / organization_department_member / enterprise_directory_department_member_source / organization_member_role_grant / enterprise_directory_pending_link 八表 + `directory.persons_provisioned`/`directory.pending_link_consumed` 审计 + 5 条 provision 幂等行。
- 日志：`/tmp/p09_eunit2.log`（20/20）、`/tmp/p09_e2e2.log`（7/7）。
- CASE_CATALOG 追加 INT-57-PARAM-016..020（receipt=EVD-035）；PARAMETER_MATRIX INT-57 行更新为 001..020/8 表/App 域 404。

## EVD-036 — 覆盖率门禁接入 CI（P10，2026-12-09）

- `quality.yml` contract-lint job 新增 “Verify internal API coverage and release manifest” 步：`check_enterprise_release_manifest.py` + `check_intapi_param_coverage.py`，push/PR 到 main/dev 全量触发（无 path 过滤）。
- 本地等效实跑：release `14/14 PASS`；coverage `OK: 497 rows, 58/58 ops covered, 490 EXECUTED_PASS*, 7 exempt`；`actionlint` rc=0；`check_scripts_registry.py` OK。

## EVD-037 — P11 安全修复增补用例（2026-12-09）

- `enterprise_directory_provision_param_http_tests` 22/22：新增 PARAM-021（跨键重指合并两个活跃配对 → `conflict/identity_conflict`，整批 200、配对原样）与 PARAM-022（来源停用后登录不产生 claim，恢复后消费成功），另加 NUL `external_user_id` 信封 400 用例。
- `enterprise_oa_role_source_pg_tests` 10/10：新增 ROLE-08（跨源 C 态：S1 已 claim、S2 provision → link_required → 本人登录按源 claim）、ROLE-09（owner 升降级归属：升 owner 清空、降级写 local、OA member 不撤）、ROLE-10（多源 admin 本地移除后来源恢复不 500）。
- `enterprise_integration_binding_http_pg_tests` 6/6：新增绑定 disable 与系统 disable 均撤本源 grant。

## EVD-038 — R05c INT-64/65 参数级真实 HTTP 矩阵（2026-12-17）

- `enterprise_department_admin_param_http_tests` 10/10（INT-64 部门管理员读族）：合法页+source 投影、缺参/未知键（含 application_id 拒）/坏 view/超长 id 400、未映射部门 404、page_size=1 游标走查、跨系统游标 400（family/来源 fail-closed）、未绑定组织头 403、audit 视图走查。
- `enterprise_workspace_governance_param_http_tests` 12/12（INT-65 工作区成员治理）：valid suspend/restore + DB + integration 审计（actor_role=enterprise_integration_system、source 双键、无 origin_application_id）、缺幂等键/缺 action/未知 action/多余 application_id 键/NUL 400、未映射 422、未知工作区 404、owner 目标 400、同键重放/同键异体 409。
- 环境：隔离 PG18（intapi-root-pg18:15433）一次性 marker 库，ibs_ 腿（intbe02_sso_support 种子系统）。日志 `run/main/r05c_dept_param.log`、`run/main/r05c_gov_param.log`。
- 种子配方新增坑账：①已绑定 ibs_ 源的 INT-43 sync 不走 bootstrap（仅 org-less Ctx 开放）——须预种 `enterprise_directory_organization_source` 行（uq_edos_source_org 源内首行）；②同 org 跨源同 external_id 部门 name 唯一（第二系统须换部门名，先例 directory_sources 的 A/B 部门名）；③池连接仅装时间戳 codec——jsonb 列回文本需 jsone:decode。

## EVD-039 — R06 群域显式授权依赖删除（2026-12-17）

- 产品面（契约 §5「群显式授权依赖」删除）：`own_origin`/`assert_source_manage_tx`/`assert_read_tx` 三门改判 org 绑定 + 目标一致性（调用方决定业务授权；跨 org 掩蔽在 locate 层保持）；INT-04 停写 creator 授权行（`origin_source` 响应键改调用来源 scope 纯回显）；INT-26 ibs_ 行集 = 绑定 org 全量 active workspace-scope 群（与 INT-28 projects 同判；App 分支逐字保留，R04 后 HTTP 面仅 ibs_ 可达）。`enterprise_group_source_grant_repo` 模块删除；迁移 392 落幕表/触发器/三索引（down 按 380 对称重建空表）。
- 文档同步：manifest INT-18/26/27（grant 措辞 → org 定位措辞，actor 对齐 R04 后 ibs_-only）；OpenAPI 叶子 group/detail、create(list)、members；endpoints.md 群读段；`flatten_internal.py` 重生成 bundle（46 paths / 62 operations，`enterprise_group_source_grant` 残留 0）；data-disposition 条目改「已落幕」。
- 测试（隔离 PG18 intapi-root-pg18:15433，全部 exit 0）：
  - `enterprise_group_source_decouple_pg_tests` 13/13：R06 翻转重写——跨来源治理/读/成员操作 org 绑定放行（含 App 归属群与人类群归档 200）、INT-26 org 域行集（S1=S2 同集、App 行集不变）、grant 通道不存在机械断言（code:which non_existing + information_schema 零表）、跨 org/幽灵群 404 掩蔽保持、游标跨来源拒绝保持、b01 建群未映射 identity_not_mapped 保持。
  - `enterprise_group_param_http_tests` 26/26：全套件腿迁移 sso 系统腿（NON_WS 锚直插模式）。
  - `enterprise_group_read_patch_param_http_tests` 21/21：ibs_ 读系统建群 origin=null 断言 + owner 推导随 sso 映射（ext_h1→prin_a）。
  - `enterprise_group_list_members_param_http_tests` 14/14：INT-26 org 域行集翻转（人类群可见）。
  - `enterprise_group_roles_archive_param_http_tests` 21/21：人类群归档 200 翻转、sys 建群无 origin 行断言。
  - `enterprise_group_source_read_pg_tests` 8/8：重写——org 绑定读权（S2 读 S1 群 200）、App 凭证 internal 面 401 invalid_credential 拒绝测试（契约 §5 允许的必要拒绝测试）、no-grant 机械断言、游标跨来源/跨 org 掩蔽保持。
  - `enterprise_internal_wiring_http_tests` 9/9：62-op conformance 回归（INT-26 人类群可见断言翻转）。
- 坑账新增：①BE06 系套件有独立 env 门 `BE06_INTTEST_PG_*`（marker 库 provision 凭据，从隔离容器口令注入，勿裸跑——裸跑会静默 0 tests）；②`uq_eesp_source_user`——R05b sso 种子已占 ext_h1/2/3→prin_a/h_a2/h_a3（源 995901），T06 时代套件自补种 M2/M3 同源同用户必撞 23505，须复用种子 ext id；③`bind_tx` 是 App 域原语（写 application_id FK），ibs_ 映射种子用直插模式；④R06 翻转在 logic 级套件走 BEGIN/ROLLBACK 每例隔离，HTTP 套件各自独占 marker 库。
- 日志：`run/main/r06_decouple.log`、`r06_group_param.log`、`r06_read_patch.log`、`r06_list_members.log`、`r06_roles_archive.log`、`r06_source_read.log`、`r06_wiring.log`。

## EVD-040 — R07 身份/目录/SSO 家族套件 ibs_ 腿迁移（2026-12-17）

- 六套件腿迁移（App 凭证腿已随 R04 退役，全部换 `intbe02_sso_support:setup_all()` 系统腿，隔离 PG18 intapi-root-pg18:15433，全部 exit 0）：
  - `enterprise_directory_sync_param_http_tests` 15/15（INT-43）：setup 换 sso 腿 + 预种 `enterprise_directory_organization_source` 行（绑定的 ibs_ 源无 bootstrap 路径，见 EVD-038 坑①）+ org_map external_id 对齐 `intapi-sso-ext-org` + source 行按 `integration_system_id` 查询；第二系统跨源用例部门名参数化（同 org 跨源 name 唯一，坑②）。
  - `enterprise_identity_bind_param_http_tests` 17/17（INT-01）：绑定 payload 重锚 5 键（integration_system_id/organization_id/credential_id/authentication/integration_system）；DB 断言 `integration_system_id`。
  - `enterprise_identity_resolve_param_http_tests` 7/7（INT-02）：post helper → `sys_headers`；ext_h1 在 sso 种子下解析到 prin_a。
  - `enterprise_identity_revoke_directory_param_http_tests` 15/15（INT-03）：bind_tx 为 App 域原语（写 application_id FK）→ 直插映射模式（EVD-039 坑③）；断言列 `integration_system_id`。
  - `enterprise_directory_source_read_param_http_tests` 20/20（INT-15）：ext-org-1 → `intapi-sso-ext-org`。
  - `enterprise_oa_sso_exchange_param_http_tests` 13/13（INT-16）：仅 setup+auth 换腿——exchange logic 的 ibs_ 分支为 any_application，code 行仍按 App 归属（语义未翻转，注释在案）。
- 两套件纯复验（R05b 时代已在 ibs_ 腿）：`enterprise_sso_issue_param_http_tests` 21/21（GI-31；目录 23 行含 BLOCKED/NA 各 1）；`enterprise_directory_provision_param_http_tests` 24/24（INT-57）。
- 语义翻转一处：INT-57-PARAM-013 App 凭证负例——原断言「域门 404」，R04 删除 App 凭证腿后认证层即拒 `invalid_credential`（401），域门不可达；用例更名 `t_app_credential_401`，负例意图不变（App 腿不可达本域面）断言前移；目录行 scenario+receipt（EVD-034→EVD-040）同步。
- 日志：`run/main/r07_sync.log`、`r07_bind.log`、`r07_identity_resolve.log`、`r07_identity_revoke_directory.log`、`r07_directory_source_read.log`、`r07_oa_sso_exchange.log`、`r07_sso_issue.log`、`r07_directory_provision.log`。

## EVD-041 — R08 消息/公告/客服参数套件 ibs_ 腿迁移 + INT-66/67 参数矩阵（2026-12-17）

- 迁移 8 族套件 App 腿（cred_a/退役域形态（中性化 r10legacy_））→ ibs_ 系统腿（intbe02_sso_support:setup_all + sys_http/sys_headers），R04 应用凭证域退役后全绿（隔离 PG18）：`enterprise_message_direct_param_http_tests` 26/26、`enterprise_message_group_param_http_tests` 13/13、`enterprise_friend_request_param_http_tests` 15/15、`enterprise_governance_deliveries_param_http_tests` 26/26、`enterprise_cs_seat_read_param_http_tests` 13/13、`enterprise_cs_seat_write_param_http_tests` 19/19、`enterprise_membership_message_param_http_tests` 19/19、`enterprise_message_authorization_http_checks` passed。
- 语义重锚（R01 契约）：INT-09/10/50 正例改 system 发送者（`esys_<sysid>` 影子账号 from_id、origin_kind=integration_system、application_id=NULL）与 human 代发（ext_sub→H_A1 / ext_h1→PRIN_A 995014）；application sender_mode 在 ibs_ 域 400 invalid_request（应用 principal 退役钉）；CS 读不计量 application usage；INT-23 在 ibs_ 域走系统投递列表信封（无 summary；须先经 INT-52 system 自服务配置建 config 行）；INT-11 审计 actor_role=enterprise_integration_system。
- 产品修复 2：`enterprise_message_payload:find_confirmed_source_tx/4` 仅在 application 分支读 application_id（ibs_ file/image 消息原 500 badarg）；`enterprise_message_logic:resolve_active_identity/3` 增 is_binary 守卫（缺 recipient_user_id 400 invalid_request，原 422 identity_not_mapped）。
- 新套件 `enterprise_announcement_delivery_param_http_tests` 29/29（INT-66 23 例 + INT-67 6 例）：合法组织目标投递+DB+审计、13 类参数/幂等/边界 400、无 grant/跨组织目标 failed boundary 零业务落库、同 announcement+target 同内容重放同 message_id 零新行、异内容 conflict、异 announcement 新行；GET 投递结果/未知 404/坏 id 400/跨系统不可见 404/pending 不可见 404/未绑定组织头 403。
- 目录：CASE_CATALOG.tsv 增 INT-66/67 共 29 行（op 覆盖 60→62，全 62 op 补齐）；日志 `run/main/r08b_*.log`（终绿）、`run/main/r08a_*.log`（迁移初轮基线）。
