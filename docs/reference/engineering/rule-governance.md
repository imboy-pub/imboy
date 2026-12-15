# 工程规则治理 / Engineering Rule Governance

> 状态：第一阶段治理约定。本文定义规则如何被维护，不替代各仓库的技术规范。
> Status: Phase-one governance policy. This document governs rule maintenance; it does not replace repository-specific technical standards.

## 1. 目标 / Goals

- 每条跨端规则只有一个权威定义；其他仓库通过链接引用或维护本端实现说明。
- 文档规则必须说明是否自动执行；没有自动化的规则不得描述为 CI 强制门。
- 能稳定机器判定的规则优先转成脚本、Lint、类型检查或 CI。
- 规则和检查器一起变更；规则删除、调整阈值或豁免必须留下可审查记录。
- 不为追求规则数量而增加低价值门禁。

- Every cross-platform rule has one authoritative definition; other repositories link to it or document platform-specific implementation.
- Each documented rule states whether it is automated. A manual guideline must not be described as a CI-enforced gate.
- Deterministic rules should be enforced by scripts, linters, type checks, or CI where practical.
- Change the rule and its enforcement together. Removal, threshold changes, and exceptions require reviewable evidence.
- Do not add low-value gates merely to increase rule count.

## 2. 权威来源 / Sources of Truth

| 范围 / Scope | 权威来源 / Authority |
|---|---|
| 跨端 API、ID、时间、错误码和通用工程约定 / Cross-platform contracts | `docs/CONVENTIONS.md` |
| Backend Erlang 架构、测试与运行约束 / Backend architecture and operations | `imboy/AGENTS.md` 及对应目录级规则 |
| Flutter 架构、UI、测试与平台约束 / Flutter architecture, UI, tests and platforms | `imboyapp/CLAUDE.md`、`DESIGN.md`、测试专项文档 |
| Admin 架构、类型、UI 与测试约束 / Admin architecture, types, UI and tests | `imboyadmin/AGENTS.md`、`DESIGN.md` |
| 规则 ID、所有者、执行方式索引 / Rule IDs, owners and enforcement index | 本目录的 `rule-registry.yml` |
| 例外 / Exceptions | 本目录的 `convention-exceptions.md` |

目录级文档可以细化规则，但不得另行定义与权威来源冲突的阈值或合同。

Directory-level documents may refine a rule but must not redefine conflicting thresholds or contracts.

## 3. 自动化状态 / Enforcement Levels

每条规则必须归入以下一种状态：

| 状态 / Level | 含义 / Meaning |
|---|---|
| `ci_blocking` | CI 检查失败会阻断合并 |
| `local_advisory` | 本地工具提示，不保证 CI 阻断 |
| `review_required` | 需要人工评审，没有机器强制检查 |
| `planned` | 尚未实施，不得宣称已生效 |
| `retired` | 已废止，保留历史记录但不再执行 |

CI 工作流名称、Job、Step 和命令必须以当前仓库实际配置为准。若映射无法确认，应标记 `review_required`，不得猜测。

Workflow, job, step, and command mappings must match the current repository configuration. If the mapping is unverified, use `review_required` rather than guessing.

## 4. 规则变更流程 / Rule Change Process

1. 搜索现有规则 ID 和权威文档，确认不是重复规则。
2. 写明问题、适用范围、风险和预期行为。
3. 更新权威文档及 Rule Registry。
4. 若规则可自动判定，同一 PR 更新检查器和负向测试。
5. 证明新门能拦截违规输入，并允许合法输入通过。
6. 对阈值或基线变更提供前后差异；禁止仅为变绿而重采基线。
7. PR 描述列出规则 ID、执行命令、退出码和未执行的验证。

1. Search existing rule IDs and authoritative sources to avoid duplication.
2. State the problem, scope, risk, and expected behavior.
3. Update the authoritative document and Rule Registry.
4. For automatable rules, update the checker and negative tests in the same PR.
5. Demonstrate both rejection of invalid input and acceptance of valid input.
6. Provide before/after evidence for threshold or baseline changes; never resample a baseline merely to turn CI green.
7. List rule IDs, commands, exit codes, and unrun validations in the PR.

## 5. 例外管理 / Exceptions

例外必须精确限定对象和原因，并有复审条件。禁止全局关闭规则、宽泛目录豁免或无期限静默豁免。记录格式见 `convention-exceptions.md`。

Exceptions must identify the exact scope, rationale, and review condition. Global disablement, broad directory exclusions, and silent indefinite waivers are prohibited. See `convention-exceptions.md`.

## 6. 自动校验 / Automated Validation

Backend Quality Gate 的 `rule-registry` job 调用：

```bash
python3 scripts/checks/docs/check_rule_registry.py \
  --repo-root . --app-root ../imboyapp --admin-root ../imboyadmin
python3 -m unittest discover -s test/scripts -p 'test_rule_registry.py' -v
```

校验器检查：

- Rule ID 格式与唯一性；
- Registry 的 authority / governance / exceptions 引用；
- 每条规则的权威来源文件；
- Workflow 文件及声明的 Job 是否存在；
- 跨仓 evidence workflow 是否存在；
- `bash/sh/python/python3/dart` 脚本入口是否存在；
- `bun run <script>` 是否已在对应仓库 `package.json` 声明；
- `ci_blocking` 是否声明至少一种执行映射；
- planned 规则不得冒充 active 强制门；
- 例外记录状态、规则 ID、日期和复审期限；
- 存在受管规则时，Registry 必须引用唯一台账 `docs/reference/engineering/rule-rollout-ledger.yml`（含 ADM-01 原始 ID `IMBOY-ADMIN-MODULE-001`）；校验规则全覆盖、schema、verdict 一致性、PR 字段、验收项唯一性，非 VERIFIED 必须披露 non_claims。仅没有受管规则的 Registry 可以省略台账引用 / A registry containing governed rules (including the original ADM-01 ID) must reference the canonical ledger. Validate coverage, schema, verdict consistency, PR fields, unique obligations and non-claims for non-VERIFIED rules. Only registries without governed rules may omit the ledger reference.
- 台账验收义务以 `rule_id` 与原始 `item` 文本作为现有稳定键，不另建副本。GitHub/AtomGit PR 治理审计直接比较事件提供的目标提交与候选提交中的台账：普通台账更新可以追加验收义务或更新 verdict/evidence，但不得删除、替换原有义务或移除/重定向台账引用；如需改变义务，须在单独评审的权威规范/Schema 迁移中说明，不以 PR 标签豁免 / The existing obligation key is `rule_id` plus the exact `item` text. The PR governance audit compares the committed base and head ledger, allowing additions and status/evidence updates but not removals, replacements or pointer removal/redirection. Changing an obligation requires a separately reviewed authority/schema migration; no PR-label exemption.
- 历史 PASS 原样保留为原候选的历史陈述（不等于独立认证）。PR 禁止无独立、按验收义务限定范围的 exact-SHA receipt 的新增 PASS、修改仍为 PASS 的证据、把 PASS 移植到不同候选、变更其证据等级，并禁止删除其历史 non_claims；允许如实降级、补充待验证义务和限制说明。不得以自填 receipt、任意 CI 绿色或 PR 标签解锁。现有 Flutter/Admin 契约专用 receipt verifier 只能证明各自范围，不能直接作为通用业务验收准入 / Preserve unchanged PASS as historical statements, not independent certifications. Reject new/modified PASS or candidate/tier changes retaining PASS without an obligation-scoped exact-SHA receipt, and always reject removal of limitations; allow downgrades, pending obligations and additional limitations. A self-issued receipt, unrelated green CI or label is not an exemption.
- 对新增或修改的候选/PR 引用，通过公开 GitHub 只读元数据解析 main 至精确 SHA，核实际 commit、PR 编号/状态/head/merge SHA 和祖先关系；MERGED 必须目标为 main，且 merge commit 在声明候选的 main 历史中。未合并 PR 不作为 main 实现证据；非 main 候选仅可作为明确的同仓 unmerged PR 未验收范围。未变历史引用不重复联网，更不代表重新认证；网络不可达或缺少可信元数据时 BLOCKED / Validate new or changed candidate/PR links using read-only public GitHub metadata, including exact commits, PR state and ancestry against a resolved immutable main SHA. A MERGED claim requires the merge in the declared candidate's main history; non-main candidates are only explicit same-repo unmerged non-PASS evidence. Unchanged historical links are not recertified; unavailable metadata blocks.
- 首个受限准入 flutter-sqlite-migration-matrix-linux-v1 仅适用于 APP-03 的升级/初装/数据/重开及故障注入两个 unit 义务。消费既有 Flutter execution-linux-sqlite-ffi 工件（main push、精确候选、run/attempt/job/artifact、服务端摘要、创建时间、受审源文件 blob、干净 checkout、结果/进程/非 root 上下文/实际 machine events、68 个受审可见 case）。只读 gh api 下载复用契约门禁方式；无权访问、过期、缺失、不同 attempt 或不符均 BLOCKED，不允许以文字代替。其余义务仍禁止无 receipt 升级，wrong-key 为 host 模拟，不声称原生 SQLCipher、真机、真实停库、全量或独立验收。历史引用不自动重跑或重认证；修改候选或受审文件须重新评审适配器。 / The first bounded adapter admits only two APP-03 unit obligations using the existing exact-SHA Linux SQLite worker artifact and reviewed 68-case inventory/source blobs. Missing, expired, mismatched or inaccessible receipts block; the wrong-key case is host simulated, not native SQLCipher/device evidence. Other obligations remain fail-closed for new claims without a scoped verifier; unchanged historical rows are not re-certified.
- 上述结构检查及证据准入不是完整业务验收或独立 Reviewer 批准。未接入的义务不得借用本 receipt；不得把 CI 绿色、台账统计或 issue 状态当作业务验收 / Schema and bounded receipt admission are not full business acceptance or independent Reviewer approval. Unrelated obligations must not reuse this receipt.

CI 通过 checkout 三仓当前 main 来校验跨仓路径，并上传 30 天保留期的 `rule-registry-health` JSON artifact。报告记录三仓 SHA、规则总数与状态分布、执行映射数量、例外状态及校验结果。该检查证明文件和入口存在，不证明脚本语义正确或每条规则覆盖了所有代码路径；负向测试、真实 CI 执行和人工架构评审仍不可替代。

The Backend Quality Gate `rule-registry` job runs the validator and its unit tests. It checks unique rule IDs, source and governance references, workflow/job mappings, cross-repository workflow evidence, script entrypoints, Bun package scripts, enforcement declarations, planned-vs-active status, and exception lifecycle metadata.

The job checks cross-repository paths against the checked-out sibling `main` branches and uploads a 30-day `rule-registry-health` JSON artifact. The report records the three repository SHAs, rule counts/statuses, enforcement mapping counts, exception states, and validation result. A passing path check does not prove the enforcement is semantically complete or covers every code path; negative tests, actual CI execution, and architecture review remain necessary.

## 7. 规则健康度 / Rule Health

至少每季度或每次大型工程治理收口时检查：

- 文档引用是否存在；
- 规则 ID 是否唯一；
- 自动化映射是否仍然存在；
- CI 是否真的执行且失败语义正确；
- 是否有长期未复审的例外；
- 是否存在重复、矛盾或已失效规则；
- 是否有脚本静默跳过、缺目录按零违规、扫描不完整却报告 PASS 的风险。

Review these items quarterly or during major engineering-governance closeouts:

- whether referenced documents exist;
- whether rule IDs are unique;
- whether enforcement mappings still exist;
- whether CI executes the intended check with correct failure semantics;
- whether exceptions are overdue for review;
- whether rules are duplicated, contradictory, or retired;
- whether scripts can silently skip, treat missing paths as zero violations, or report PASS after incomplete analysis.

## 8. Engineering Rules V2 / V2 规则元数据与强制护栏

规则提案模板位于 `docs/reference/engineering/rule-proposal-template.md`。Ratchet 变更证据的唯一台账位于 `docs/reference/engineering/baseline-change-records.yml`。

Rule Registry schema v2 要求每条规则必须有唯一 Rule ID、单一 `source` 权威来源、Owner、P0/P1/P2 优先级、非空适用范围、价值/风险说明、状态和 Enforcement Level。相同权威来源下不得重复定义相同标题。Registry validator 对缺失元数据和重复权威定义失败关闭。

每条规则的 `source` 是该规则唯一的规范性定义来源；Rule Registry 只登记元数据与执行映射，不复制完整规则正文。其他仓库只能引用该来源，并记录本仓实现位置。

### NEW-06 — 强制质量门不可静默绕过

`governance-controls` Job 检查 Rule Registry 声明的本仓 `ci_blocking` workflow/job：
- required job/step 不允许 `continue-on-error: true`；
- 不允许无条件 `if: false`；
- 声明的强制命令必须出现在映射 Job；
- 强制命令不能通过 `|| true` 或 `|| exit 0` 掩盖失败。

该静态检查不是对所有动态 shell 语义的形式化证明；高风险 workflow 仍需负向测试和人工审查。合法的条件跳过必须可见、可解释，并由独立策略测试覆盖。

### NEW-07 — 测试保证不可静默降低

删除测试文件、修改覆盖率配置或覆盖率报告配置时，PR 必须同时满足：
- maintainer 添加 `test-assurance-approved` 标签；
- PR body 填写非空 `Test assurance rationale:`，说明删除/调整理由、替代测试或覆盖影响。

本护栏不引入新的全仓覆盖率百分比，也不把普通测试重构误判为覆盖率降低。它保证高风险变更必须显式评审；实际覆盖率阈值和 changed-code coverage 仍需先完成稳定性盘点，再独立立项。

### NEW-08 — Ratchet 基线更新需要审批与可复核的 Git 对象证据

修改受管基线时，PR 必须同时满足：
- maintainer 添加 `ratchet-baseline-approved` 标签；
- PR body 填写 `Baseline change record: <ID>`；
- `baseline-change-records.yml` 有唯一记录，列出受影响文件、原因、关联 Issue、Owner、Reviewer、前后 SHA、固定生成命令和变更摘要。

基线记录只提供可审计审批，不会自动放宽基线阈值。具体基线仍由各自检查器解释，不得混为一个通用快照。

### 本阶段范围

当前 Backend PR 先提供权威 schema、Backend workflow bypass audit、Backend test deletion/coverage-config approval 和 Backend baseline approval。Flutter/Admin 的本仓测试/基线适配由独立后续任务完成；在适配完成前，不得宣称 NEW-06/07/08 已在三个仓库全部强制生效。


### NEW-04 — 规则与检查器同步变更

当本仓库 Rule Registry 中标记为 `ci_blocking` 的规则，其权威来源文件发生变更时，同一 PR 必须：
- 更新对应治理检查器，或证明现有检查器语义无需变化并由对应正向/负向测试覆盖；
- 更新正向/负向测试；
- 在 PR body 的 `Rule IDs changed:` 字段列出受影响规则 ID。

Backend Governance Controls 根据 Rule Registry 中的本仓权威来源路径自动检测上述变更。跨仓权威来源由所属仓库的本地门禁适配，不以 Backend 的路径检查替代。

该机制检查文件变更耦合，不声称自动证明规则语义正确；仍需测试和人工审查。
