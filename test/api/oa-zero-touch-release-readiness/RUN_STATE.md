# RUN_STATE — IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS

- RUN ID：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS`
- 目标：把已完成的 OA Zero-Touch V2 研发成果推进到「可交付客户试运行 / 可完成投产评审」状态（审计、文档、演练准备；不重做功能）
- 状态：**IN_PROGRESS**
- 开始：2026-12-09（UTC+8）
- 仓库：`/Users/leeyi/project/imboy.pub/imboy`
- 审计基线：`ebd4b61fbfd3a823ab93603ad8093e4325ed8dec`（github/gitee/gitcode 三方一致）
- 独立 Worktree：`/private/tmp/imboy-oa-release-readiness`
- 独立分支：`audit/oa-zero-touch-release-readiness`
- 本地修复提交：`56de2ec1e`（尺寸/elvis）、`cba129057`（dialyzer）
- 纪律：不 push、不开 PR、不合并远程 main、不部署生产、不改生产库、不接真实客户 OA、不发真实短信；单写者；每阶段 DCO commit。

## 阶段状态

| 阶段 | 内容 | 状态 | 交付物 |
|---|---|---|---|
| P00 | 现场恢复 + 远程 CI 收口 | **DONE**（3 个失败已定性并本地修复；远程复验待 push 窗口） | `CI_AUDIT.md` |
| P01 | Migration 00000320 生产部署评估 | **IN_PROGRESS** | `MIGRATION_000320_DEPLOYMENT_PLAN.md` |
| P02 | OA 管理员授权过期/撤权策略 | PENDING | `ADMIN_GRANT_EXPIRY_POLICY.md` |
| P03 | 安全残余风险专项审计 | PENDING | `SECURITY_RESIDUAL_RISKS.md` |
| P04 | 生产部署与升级 Runbook | PENDING | `OA_ZERO_TOUCH_PRODUCTION_RUNBOOK.md` |
| P05 | 广州 OA 客户联调准备 | PENDING | `GUANGZHOU_OA_UAT_CHECKLIST.md` |
| P06 | 客户 UAT 测试矩阵 | PENDING | `OA_ZERO_TOUCH_UAT_MATRIX.md` |
| P07 | 跨仓兼容性检查 | PENDING | `CROSS_PLATFORM_COMPATIBILITY.md` |
| P08 | 最终投产评审 | PENDING | `RELEASE_READINESS_REPORT.md` |

## 当前阻塞/限制

- 远程 CI 复验：修复提交未 push（纪律），远程 check-runs 仍停留在审计基线的 3 红。
- 生产规模 Migration 数据量未知：P01 只做合成规模实测，不虚构生产耗时。
- 客户 OA 侧字段/幂等能力未确认：P05 全部标为「OA 侧待确认」。

## 下一步

P01：读取 Migration runner 语义（erlang_migrate 0.3.4 / 单文件单事务 / advisory lock），在一次性 PG 上执行 up→down→up 与合成规模锁/耗时实测。
