# CHECKPOINT — OA Zero-Touch V2

## CP-0 · P00 现场核对 DONE（2026-12-09）

- main=origin/main=25b311c90（chore(contract): re-export api_contract）；主检出 WIP=RTC docs 2 文件（他任务）。
- G1 已修（PR #230）：`enterprise_directory_source_read_repo.erl` 全文零 `confirmed_owner_user_id`；f3 回归 `test/repo/enterprise_owner_claim_pg_tests.erl:293-338`。缺口：无 disabled-binding 拒绝用例（revoked 凭证拒绝在 read_logic_tests:441）→ P01 补。
- INT-57/INT-58 全仓零命中；routes=57 条（56 INT+GI-31，INT-44 在表首）；wiring 钉 57/57/42/42；release 常量 57/42；coverage 门 EXPECTED_OPS=57；最新迁移 00000319。
- 既有机制：`/api/v1/oa/login/link`（router:104，logic `link/4`）；`project_member_tx/6` 无 role 参数硬编码 member；organization_member 无角色来源列；幂等三态 inserted/pending/replay+digest_conflict，begin/complete 与业务同事务。
- 手机号登录链证据（两仓追查）：APP 恒提交 +86 整串（PhoneInputWidget 拼装）；服务端零归一化逐字节匹配；jverify 存 +86；Web 无短信链。→ D-06。

## CP-1 · E1 LEDGER V2.1 落盘 DONE（2026-12-09）

- worktree `/private/tmp/imboy-oa-zero-touch` @ `feat/oa-zero-touch-v2-20261209`（基线 25b311c90，零脏）。
- 六件套：RUN_STATE/TASKS/CHECKPOINT/EVIDENCE_INDEX/DECISIONS(D-01..D-16)+ARCHITECTURE 落盘；FINAL_REPORT 留 P11。

## CP-2 · E2 独立审查门（占位）

- 审查对象：D-03/D-05/D-06/D-07/D-11/D-16 + 三补充细节。
- 通过判据：独立 Agent 书面 PASS；未过项→修订 DECISIONS 后复审。
