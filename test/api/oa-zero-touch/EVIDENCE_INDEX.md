# EVIDENCE_INDEX — OA Zero-Touch V2

| # | 证据 | 内容/命令 | 结果 |
|---|---|---|---|
| EVD-001 | P00 现场核对报告（只读子代理） | main=origin/main=25b311c90；G1 已修+f3 回归；INT-57/58 空闲；计数 57/42；迁移 00000319；幂等三态语义；role 硬编码 member 无来源列 | 关键事实入 CP-0 |
| EVD-002 | 手机号登录链两仓追查报告（只读子代理） | APP 恒提交 +86（PhoneInputWidget/passport_notifier 原文）；服务端零归一化（passport_handler:196/407/444）；jverify +86（passport_logic:70-72,87）；Web 无短信链 | 结论表：+86 端到端通、裸号无现行提交路径 |
| EVD-003 | 既有 OA 关联机制 | `/api/v1/oa/login/link`（imboy_router:104）+ `enterprise_oa_login_logic:link/4` 导出 | case C 复用通道确认 |
| EVD-004 | E1 现场建立 | `git fetch` FRESHNESS=ok；`git worktree add /private/tmp/imboy-oa-zero-touch -b feat/oa-zero-touch-v2-20261209 main` → HEAD=25b311c90，dirty=0 | 本 ledger commit |
| EVD-005 | f3b disabled/revoked/expired 绑定拒绝测试 | `make eunit t=enterprise_owner_claim_pg_tests`（BE17_INTTEST_PG_*=oa-sandbox-pg18@15432）→ **12 passed/2 failed**，f3b 绿；日志 /tmp/oa-p01-f3b3.log | P01 缺口闭合 |
| EVD-006 | 基线既有红记录 | 同套件 a01/a02 迁移往返例红（main 基线自带；env-gated 套件 CI 从不执行） | 非本车道债，呈属主 |
| EVD-007 | P03/P04 参数级真实 HTTP+PG | `make eunit t=enterprise_directory_provision_param_http_tests`（INTBE02_INTTEST_PG_*=oa-sandbox-pg18@15432）→ **15/15 passed**；四表断言（user / enterprise_source_person / organization_member / membership_source）+ 审计 + 幂等行；commit d6db69498 | P03/P04 绿 |
| EVD-008 | P05 真实短信登录 E2E | `make eunit t=enterprise_oa_zero_touch_e2e_http_tests` → **6/6 passed**（E2E-01..06：自举 pending_claim 组织→INT-45/47 读回→INT-57 开通→Owner 边界→真实 getcode+login 同 user_id）；根因=测试 type 应为 Flutter 真值 `sms`（非 login 的 `mobile`）、登录 payload 键 `user_id` 非 `id`、org 断言须拆 status vs owner_claim_status；commit 52486dead | P05 绿 |
| EVD-009 | P03 钉子/审计矩阵补全回归 | commit 510ce067d：boundary candidate_ids +INT-57；wiring manifest 58/audit Required 31/NonGet 40/authorization 58；audit conformance 增 INT-57 腿（审计拒绝→整批回滚 500；放行→+1 行；replay 零写）→ `wiring` **9/9**、`audit_policy_pg` **2/2**、`provision_param` **15/15**、`e2e` **6/6** | 机械面闭合 |
| EVD-010 | P06 role 模型 + C 态桥验收 | commit 352950ad3/859423a9b；`enterprise_oa_role_source_pg_tests` **7/7**：ibs 授 admin（账本+投影）、撤销→member/NULL、本地优先/防复活、多来源转移（granted_at/source_kind/source_id）、owner 豁免、App 域 admin→400（member 对照 200）、C 态配对经真实短信登录消费（claim+role-aware 投影+审计+CAS） | P06 功能面绿 |
| EVD-011 | Migration 00000320 对称性 | 一次性库全链 up → 320 down → 320 up 均成功；down/up 后列/表复位。`enterprise_directory_sync_pg_tests` 的 177/208/303..306 schema 往返把 320 纳入逆序/正序（320 down 先行、up 收尾），快照仅余 org_member 归属双列 +2 的 attnum 位移（已加入 expected_recreated_column） | 迁移面绿 |
| EVD-012 | P06 回归矩阵 | provision_param 15/15、E2E 6/6、wiring 9/9、owner-claim PG **14/14（a01/a02 自 EVD-006 基线红修复为绿：head-306 步数定位+try/after 复位）**、directory source-repo 12/12、sync-logic 21/21、directory sync PG 2/2、sync/read param 15/15+20/20、directory admin/organization directory/identity revoke 全绿 | 无回归 |
| EVD-013 | P07 幂等/并发/回滚/时长 | commit 93c183165/7971fc20c；`enterprise_oa_provision_idempotency_pg_tests` **5/5**：同 key 并发（1 apply+1 replay，响应字节一致，1 用户对/1 审计）；同号不同 key（第二连接未提交 INSERT 阻塞→23505→SAVEPOINT 重查→C 桥，仅 1 账号）；审计拒绝与批中 user CHECK 失败→500+零残留+原 key 全量重试；**100 人批 614ms**（PROVISION_BATCH100_MS，jsonl 落 IMBOY_GATE_RUN_DIR） | P07 绿 |
