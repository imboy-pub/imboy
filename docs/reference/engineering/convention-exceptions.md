# 工程约定例外台账 / Convention Exception Ledger

本台账是规则例外的唯一权威记录。没有列出的例外不生效。新增或修改例外必须由对应规则 Owner 和 Reviewer 审批，并在 PR 中关联记录。

This is the single authoritative ledger for rule exceptions. An exception not recorded here is not valid. Creation or modification requires approval by the rule owner and a reviewer, with a linked PR.

## 记录格式 / Record Format

| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / objective review trigger | Status |
|---|---|---|---|---|---|---|---|---|---|
| — | — | — | — | — | — | — | — | — | — |

## 约束 / Requirements

- 必须引用已登记的 Rule ID；旧版章节例外需明确标记 legacy 并由 Owner 迁移。
- 范围必须精确到文件、模块、端点、动作或明确场景；禁止全仓、整个 src/ 或 test/ 等宽泛豁免。
- 必须说明无法合规的原因及补偿性控制。
- 必须指定 Owner、Reviewer 和 PR/Issue。
- 必须有明确到期日期，或可客观验证的复审触发条件；不能只写“以后复审”。允许 `review by YYYY-MM-DD`、`until issue #123 is closed`、`until PR #123 is merged`、`until commit <40-hex-SHA> is superseded`。禁止 `until further notice`、`until fixed` 等无法判定的描述。
- 到期或触发条件满足后，必须关闭、续期审批或删除例外；不能静默延期。
- 规则被移除或替代时，同步关闭相关例外。

- Every exception references a registered Rule ID; legacy section-based exceptions must be explicitly marked and migrated by an owner.
- Scope is limited to files, modules, endpoints, actions or a precise scenario. Repository-wide, whole-src or whole-test exemptions are prohibited.
- State why compliance is infeasible and document a compensating control.
- Record an owner, reviewer and PR/Issue.
- Provide an expiry date or objectively verifiable review trigger. Accepted triggers are a dated review, closure of a named issue, merge of a named PR, or supersession of a specific commit SHA. Vague conditions such as “until further notice” or “until fixed” are prohibited.
- When expired or triggered, close, explicitly renew or remove the exception. No silent extensions.
- Close exceptions when the rule is retired or superseded.
