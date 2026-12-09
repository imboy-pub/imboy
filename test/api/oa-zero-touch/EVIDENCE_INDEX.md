# EVIDENCE_INDEX — OA Zero-Touch V2

| # | 证据 | 内容/命令 | 结果 |
|---|---|---|---|
| EVD-001 | P00 现场核对报告（只读子代理） | main=origin/main=25b311c90；G1 已修+f3 回归；INT-57/58 空闲；计数 57/42；迁移 00000319；幂等三态语义；role 硬编码 member 无来源列 | 关键事实入 CP-0 |
| EVD-002 | 手机号登录链两仓追查报告（只读子代理） | APP 恒提交 +86（PhoneInputWidget/passport_notifier 原文）；服务端零归一化（passport_handler:196/407/444）；jverify +86（passport_logic:70-72,87）；Web 无短信链 | 结论表：+86 端到端通、裸号无现行提交路径 |
| EVD-003 | 既有 OA 关联机制 | `/api/v1/oa/login/link`（imboy_router:104）+ `enterprise_oa_login_logic:link/4` 导出 | case C 复用通道确认 |
| EVD-004 | E1 现场建立 | `git fetch` FRESHNESS=ok；`git worktree add /private/tmp/imboy-oa-zero-touch -b feat/oa-zero-touch-v2-20261209 main` → HEAD=25b311c90，dirty=0 | 本 ledger commit |
| EVD-005 | f3b disabled/revoked/expired 绑定拒绝测试 | `make eunit t=enterprise_owner_claim_pg_tests`（BE17_INTTEST_PG_*=oa-sandbox-pg18@15432）→ **12 passed/2 failed**，f3b 绿；日志 /tmp/oa-p01-f3b3.log | P01 缺口闭合 |
| EVD-006 | 基线既有红记录 | 同套件 a01/a02 迁移往返例红（main 基线自带；env-gated 套件 CI 从不执行） | 非本车道债，呈属主 |
