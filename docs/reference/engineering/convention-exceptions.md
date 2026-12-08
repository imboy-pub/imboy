# 工程约定例外台账 / Convention Exception Ledger

本台账记录经批准的工程规则例外。当前没有登记的 active 例外；新增例外必须按下方 10 列格式登记。

This ledger records approved engineering-rule exceptions. No active exception is currently registered. Every new exception must use the 10-column format below.

## 记录格式 / Record Format

| PR | Date | Rule ID | Exact scope | Rationale | Compensating control | Owner | Approver | Review by (YYYY-MM-DD) | Status |
|---|---|---|---|---|---|---|---|---|---|
| — | — | — | — | No active exception registered | — | — | — | — | — |

## 强制字段 / Required fields

- **Exact scope**：精确到文件、模块、端点、消息 action 或明确场景；禁止 `*`、全仓或宽泛业务目录。
- **Rationale**：说明不能遵守规则的具体原因和影响。
- **Compensating control**：说明临时替代控制及如何降低风险。
- **Owner**：负责推动例外退出的责任人。
- **Approver**：批准该例外的非作者维护者；安全、身份授权、协议或数据迁移例外按 CONVENTIONS 要求双人批准。
- **Review by**：必须是未来的 YYYY-MM-DD 日期；到期后 active 例外阻断 CI，必须关闭、续期并重新审批，不能静默延长。
- **Status**：仅允许 active / closed / retired。

Active exceptions missing any field, using a broad scope, referencing an unknown rule, or past the review date fail the Rule Registry gate. Closed/retired records remain for audit history and do not expire.
