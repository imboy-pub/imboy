# TASKS — IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS

| ID | 任务 | 交付物 | 状态 | 证据/备注 |
|---|---|---|---|---|
| P00 | 恢复现场、核对 main、GitHub Actions 全量核验、CI 回归修复 | `CI_AUDIT.md` | DONE（远程复验通过） | EVD-RR-001..007/024；3 红全部定性为本交付并修复；`48268112115` 13/13 绿 |
| P01 | Migration 00000320 生产部署评估 | `MIGRATION_000320_DEPLOYMENT_PLAN.md` | DONE | EVD-RR-008..010；空表 up/down/up + 55P03/dirty/force 恢复 + 合成规模 |
| P02 | OA 管理员授权过期与撤权策略 | `ADMIN_GRANT_EXPIRY_POLICY.md` | DONE | EVD-RR-011；A/B 对比，推荐 B（定时幂等+懒触发），未改生产行为 |
| P03 | 安全残余风险专项审计 | `SECURITY_RESIDUAL_RISKS.md` | DONE | EVD-RR-012；SEC-10/10b/11/12/13 + R1..R8 |
| P04 | 生产部署与升级 Runbook | `OA_ZERO_TOUCH_PRODUCTION_RUNBOOK.md` | DONE | EVD-RR-013；20 项清单，合成数据 |
| P05 | 广州 OA 客户联调准备 | `GUANGZHOU_OA_UAT_CHECKLIST.md` | DONE | EVD-RR-014；四态清单，OA 硬前提待确认 |
| P06 | 客户 UAT 测试矩阵 | `OA_ZERO_TOUCH_UAT_MATRIX.md` | DONE | EVD-RR-015；24 项全部 NOT_TESTED |
| P07 | 跨仓兼容性检查 | `CROSS_PLATFORM_COMPATIBILITY.md` | DONE | EVD-RR-016；X-01/X-02/X-03 发现 |
| P08 | 最终投产评审 | `RELEASE_READINESS_REPORT.md` | DONE | A-G 七项独立结论；G=NO |
| P09 | 属主决策落账 + X-01/X-02 | DECISIONS RR-D07..D09；`user_ds`/passport/pending-link | DONE | E2E 7/7、ROLE 10/10、param 22/22、web 36/36；elvis/dialyzer 绿 |
| P10 | SEC-10b 通知 + 存量 admin 补偿 + 可选 C + 监控 | notice 321 + 登录投递 + APP 弹窗 + 配置门 | DONE（后端+APP；真机未验证） | `5af9f0768`；Flutter `eb8e0701c`；E2E 7/7、ROLE 11/11；Flutter CI `48263336080` 全绿 |

## P00 子任务

| ID | 内容 | 状态 | 备注 |
|---|---|---|---|
| P00-1 | fetch 并核对三远端 main | DONE | 三方均 `ebd4b61fb` |
| P00-2 | OA 代码/迁移 320/INT-57/覆盖率门禁在 main | DONE | 全部 YES |
| P00-3 | 34 个 check-run 全量分类 | DONE | 29 success / 3 failure / 2 skipped |
| P00-4 | 3 个失败根因与归属 | DONE | 均属本交付回归 |
| P00-5 | 修复（不放宽门禁） | DONE | `56de2ec1e`、`cba129057` |
| P00-6 | 本地等价门禁 + 聚焦回归 | DONE | 尺寸/elvis/dialyzer/合同门 + 96 tests |
| P00-7 | 远程 CI 复验 | **DONE** | push 后 `workflow_dispatch`：Backend CI `48268112115` 13/13；Quality/Security/Contract/SBOM 全绿 |

## Final Closeout RUN（`IMBOY-OA-ZERO-TOUCH-FINAL-CLOSEOUT`，2026-12-09）

| ID | 任务 | 交付物 | 状态 | 证据/备注 |
|---|---|---|---|---|
| FC-0 | 现场恢复：三仓 fetch、main 对比、CI 实查、worktree 占用 | RUN_STATE Post-closeout 段 | DONE | 三仓本地 main=github/main（0/0）；后端 7 绿/Flutter 4 绿/admin 2 红（TS2339 非 OA） |
| FC-1 | P00 文档事实一致性 | RELEASE_READINESS_REPORT 附录 D + CHECKPOINT CP-RR-06 + RUN_STATE + DECISIONS | DONE | 状态更正层模式，历史记录未改写 |
| FC-2 | P01 Migration 320/321 Runbook 校准 | MIGRATION_000320_DEPLOYMENT_PLAN §12 + Runbook §3/§20.2 修正 | DONE | 后置校验 321,false；执行序列含 321；失败恢复分覆盖 320/321 |
| FC-3 | P02 INT-57 探测保护审计+最小补强 | INT57_ABUSE_PROTECTION_AUDIT.md + monitor/provision 代码 + PARAM-023/024 | DONE | 缺口先行证明；限流策略未动；真实 HTTP+PG 回归 |
| FC-4 | P03 部署侧告警 | OA_ZERO_TOUCH_MONITORING.md + imboy-alerts.yml 新规则组 + 6 计数器 | DONE | 模板+仓库内规则；未部署生产（如实标注） |
| FC-5 | P04 广州 UAT 联调启动清单 | GUANGZHOU_OA_UAT_CHECKLIST.md 更新 | DONE | 24 项矩阵保持不变，仅状态标注 |
| FC-6 | P05 跨仓最终状态 | FINAL_CLOSEOUT_REPORT §P05 | DONE | main/CI/迁移/通知/裸号/pending-link 全核对 |
| FC-7 | P06 最终收口报告 | FINAL_CLOSEOUT_REPORT.md | DONE | 10 问逐一作答 + DONE/PASS/CONDITIONAL/NOT_TESTED/BLOCKED_RELEASE |
