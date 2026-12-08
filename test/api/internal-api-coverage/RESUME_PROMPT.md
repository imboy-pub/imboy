# RESUME_PROMPT — RUN intapi-cov-20261208T1250Z

> 下一次续跑（重发任务提示词或新会话）时，从本节唯一动作开始，禁止新建 RUN。

## 当前唯一动作（随 CHECKPOINT 演进更新）

1. `cd /private/tmp/imboy-intapi-cov && git status --short` 核对现场（worktree 已因 iCloud 驱逐迁出 umbrella `_task_worktrees`，勿回旧路径）。
2. 核对 `test/api/internal-api-coverage/TASKS.md` 与 `CHECKPOINT.md` 最新 CP。
3. 继续「最早未 PASS 的可执行任务」＝**P05b 尾卡：INT-22+INT-23 参数矩阵**（params-b.md；INT-22 governance 正例先复用 enterprise_asset_param_http_tests.erl 的 S3 stub 确认流配方）。执行入口：`cd /private/tmp/imboy-intapi-cov && IMBOYENV=test INTBE02_INTTEST_PG_USER=imboy_user INTBE02_INTTEST_PG_PASSWORD=abc54321 make eunit t=<module>`。
4. 每完成一卡：更新 TASKS.md/CHECKPOINT.md/EVIDENCE_INDEX.md，独立 commit（conventional+DCO，只含本任务文件）。

## 续跑纪律提醒

- 恢复原 RUN_ID/PLAN_ID/worktree/分支，不新建。
- 不 reset/clean/stash 他人 WIP；主检出 main 上的 RTC 车道脏文件不碰。
- 最多两轮无新证据恢复尝试 → BLOCKED。
- 不 push/不开 PR/不合并/不部署。
