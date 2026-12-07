# 工程约定例外台账 / Convention Exception Ledger

本台账是 `docs/CONVENTIONS.md` 例外流程的记录位置。当前没有在本轮审计中登记的新例外。

This ledger records exceptions approved under `docs/CONVENTIONS.md`. No new exception was approved in this audit.

## 记录格式 / Record Format

| PR | Date | Rule ID / Section | Exact scope | Rationale | Reviewer(s) | Review condition | Status |
|---|---|---|---|---|---|---|---|
| — | — | — | — | No active exception registered by this change | — | — | — |

## 约束 / Requirements

- 例外必须精确到文件、模块、端点或明确场景。
- 例外必须说明为什么不能按规则实现，以及替代风险控制。
- 例外必须指定复审条件；长期例外应给出复审日期。
- 不得把例外扩大为整个仓库或整个业务目录的永久豁免。
- 规则被移除或替代时，应同步关闭相关例外记录。

- Scope must be limited to specific files, modules, endpoints, or scenarios.
- Explain why compliance is not currently feasible and identify compensating controls.
- Specify a review condition; long-lived exceptions should include a review date.
- Do not turn an exception into a permanent repository-wide or broad-directory waiver.
- Close related entries when a rule is retired or replaced.
