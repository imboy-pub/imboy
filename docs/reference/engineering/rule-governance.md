# 工程规则治理 / Engineering Rule Governance

> 状态：Engineering Rules V2 治理基础。本文定义规则如何被维护，不替代各仓库的技术规范。
> Status: Engineering Rules V2 governance foundation. This document governs rule maintenance; it does not replace repository-specific technical standards.

## 1. 目标 / Goals

- 每条规则只有一个权威定义；Rule Registry 的 `source` 字段指向该规则唯一规范来源，其他文档只能引用或说明本端实现。
- 文档规则必须说明 P0/P1/P2、适用范围、价值/风险和自动化状态。
- `ci_blocking` 必须映射到真实 Workflow + Job、跨仓 Workflow + Job 证据，或可解析且存在的验证命令；仅有 Workflow 文件存在不够。
- 规则和检查器、正向/负向测试同步变更；无法同步时必须诚实降级 enforcement 状态。
- 例外必须有精确范围、理由、补偿控制、Owner、Approver 和未来复审日期。
- 不为追求规则数量而增加低价值门禁。

## 2. 唯一权威来源 / One Authority per Rule

Rule Registry 是索引，不是第二份规范。每条规则必须有一个字符串 `source` 路径，代表唯一权威来源；不得将多个互相独立的文件塞入一个 source 字段。跨仓本端实现文档可由治理 PRD/实现映射引用，但不能重定义规范要求。

全局跨端合同的总入口是 `docs/CONVENTIONS.md`；Backend、Flutter、Admin 的专项规则分别由各仓的 AGENTS/CLAUDE/DESIGN 或专项合同维护。Registry 的 source 指向最具体且具规范权威性的文件。

## 3. 规则记录必填字段 / Required Rule Metadata

Schema version 2 的每条 Registry rule 必须包含：

| 字段 | 含义 |
|---|---|
| id | 永不复用的唯一 Rule ID |
| title | 规范性规则名称 |
| priority | P0 / P1 / P2 |
| scope | 明确适用仓库、路径、组件或事件范围 |
| rationale | 风险、价值和为何值得该检查成本 |
| owner | 单一责任角色 |
| source | 唯一权威规范来源 |
| status | active / planned / retired |
| enforcement.level | ci_blocking / review_required / local_advisory / planned / retired |

新增或修改规则必须同时说明失败模式、风险降低价值、适用/排除范围、误报成本、运行成本、已有替代检查和回滚/分阶段启用策略。不要仅因为“可以写脚本”就新增门禁。

## 4. 自动化状态 / Enforcement Levels

| 状态 | 含义 |
|---|---|
| `ci_blocking` | CI 检查失败会阻断合并，且 Registry 可验证其真实 Job/命令入口 |
| `local_advisory` | 本地工具提示，不保证 CI 阻断 |
| `review_required` | 需要人工评审，没有机器强制检查 |
| `planned` | 尚未实施，不得宣称已生效 |
| `retired` | 已废止，保留历史记录但不再执行 |

跨仓 evidence 必须使用结构化 `repo/workflow/job` 三字段，并校验文件和 Job 均存在。单纯列出 Workflow 文件不能证明 Job 真实运行。

## 5. 规则变更流程 / Rule Change Process

1. 搜索现有 Rule ID 和唯一 source，确认不是重复规则。
2. 写明问题、价值、适用范围、排除范围、风险和预期行为。
3. 更新权威文档及 Rule Registry 元数据。
4. 自动化规则在同一逻辑 PR 中更新 checker、正向/负向测试和 Workflow 映射。
5. 证明合法输入通过、违规输入失败；检查器语义测试不能仅断言文件存在。
6. 对覆盖率、基线或阈值变更提供前后差异、工具版本和受影响文件清单。
7. PR 描述列出 Rule ID、命令、退出码、证据 SHA 和未执行验证。

## 6. 例外管理 / Exception Lifecycle

例外格式见 `convention-exceptions.md`。Active 例外必须填写 PR、日期、Rule ID、精确范围、理由、补偿控制、Owner、Approver 和未来复审日期。宽泛/全仓范围、过期复审日期、缺少批准人或补偿控制均阻断 CI。到期必须关闭或重新审批，不得静默延长。

## 7. 自动校验 / Automated Validation

Backend Quality Gate 的 `rule-registry` job 调用：

```bash
python3 scripts/checks/docs/check_rule_registry.py \
  --repo-root . --app-root ../imboyapp --admin-root ../imboyadmin
python3 -m unittest discover -s test/scripts -p 'test_rule_registry.py' -v
```

Validator 检查 schema version、Rule ID 唯一性、priority/scope/rationale、唯一 source 文件、Workflow + Job 映射、跨仓 evidence 的 repo/workflow/job、脚本命令入口、enforcement/status 一致性及例外生命周期。

通过只证明声明的来源、Job 和入口存在，不证明业务语义覆盖完整；真实正负测试、运行证据和人工架构评审仍不可替代。

## 8. 分阶段状态 / Rollout

- Phase 1A：Schema v2、规则元数据、结构化跨仓 Job evidence、例外生命周期、规则提案模板。
- Phase 1B：强制门静默跳过审计、测试覆盖/隔离治理、Ratchet 基线审批证据。
- 后续：NEW-09..12 的跨仓契约、生成物、依赖许可证和 Agent 验证入口治理。

NEW-06/07/08 在 Phase 1B 完成前不得宣称已实现；现有 Required Checks 和分支保护不得在本阶段放宽。
