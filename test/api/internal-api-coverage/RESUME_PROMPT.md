# RESUME_PROMPT — RUN intapi-cov-20261208T1250Z

> 下一次续跑（重发任务提示词或新会话）时，从本节唯一动作开始，禁止新建 RUN。

## 当前唯一动作（随 CHECKPOINT 演进更新）

1. `cd /Users/leeyi/project/imboy.pub/_task_worktrees/imboy-intapi-cov && git status --short` 核对现场。
2. 核对 `test/api/internal-api-coverage/TASKS.md` 中各卡状态。
3. 继续「最早未 PASS 的可执行任务」：
   - 若 T-01..04（A1 只读盘点）已有产出（/tmp/intapi-cov-a1/*.md 存在）→ 执行 T-05 汇编。
   - 若 T-06 收据未落 → 重跑 `INTBE02_INTTEST_PG_USER=imboy_user INTBE02_INTTEST_PG_PASSWORD=abc54321 make eunit t=enterprise_internal_pg_tests` 并登记 EVIDENCE_INDEX.md。
4. 每完成一卡：更新 TASKS.md/CHECKPOINT.md/EVIDENCE_INDEX.md，独立 commit（conventional+DCO，只含本任务文件）。

## 续跑纪律提醒

- 恢复原 RUN_ID/PLAN_ID/worktree/分支，不新建。
- 不 reset/clean/stash 他人 WIP；主检出 main 上的 RTC 车道脏文件不碰。
- 最多两轮无新证据恢复尝试 → BLOCKED。
- 不 push/不开 PR/不合并/不部署。
