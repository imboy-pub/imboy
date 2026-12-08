# RA — Version Compatibility Risk Register

> **范围 / Scope**: 版本兼容性维度的风险登记（RA），逐项登记验证状态与证据。
> 本文件由 PG30 残余收口车道维护；其他风险维度见 `docs/engineering/` 各专项审计文档。
>
> **版本 / Version**: 1.1.0 | **最后更新 / Last updated**: 2026-12-08

---

## 1. 验证状态语义 / Verification status semantics

| 状态 | 含义 |
|------|------|
| VERIFIED | 真实环境/演练实测通过，有 receipt 或原始证据 |
| PARTIAL | 部分场景实测，其余场景仅模拟级/未验证 |
| UNVERIFIED | 仅设计推断，无实测证据 |
| FAIL | 实测失败，已知缺陷 |

---

## 7. 验证矩阵 / Verification matrix（Journal / Ra 集群）

> 注：本矩阵在本车道建立时仅登记 V-08 一行；其余条目由各专项卡片
> （M02/M09/M10 演练 receipt，见 `docs/engineering/receipts/`）单独承载，
> 汇总入本矩阵的动作随后续车道按证据落账，不预填无证据行。

| ID | 场景 | 状态 | 已验证部分 | 未验证部分 | 证据 |
|----|------|------|-----------|-----------|------|
| V-08 | journal 三成员 Ra 集群故障韧性（成员宕机 / 追平 / leader 切换 / 少数派隔离） | VERIFIED | 三成员 quorum 在 PG 停机 1815s 下保活：M10 drill 真实验证（PG 全停期间 journal append/读取零 PG 依赖持续受理）；2026-12-08 真实故障注入四腿（成员宕/追平/leader 切换/少数派隔离）全部 PASS，receipt 见 v08-fault-injection-receipt.json | 无（journal 自身成员宕机、leader 切换、少数派分区的真实故障注入已由本演练补齐；此前仅 M02 EUnit 模拟级，commit 68345d2） | `docs/engineering/receipts/m10-1800s-drill-receipt.json`、`docs/engineering/receipts/v08-fault-injection-receipt.json` |
