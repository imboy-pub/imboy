# IMBoy ECC 独立提示词案例库

本目录统一维护七个仓库的 133 个 ECC 案例。每个案例一个 Markdown 文件，每个文件必须包含 A（原始案例主任务）、B（独立复审/优化）、C（测试现有功能）三个独立、完整、可复制提示词；C 包含 C1 前后端联调、C2 仅前端、C3 仅后端。最终目标 133 个文件、399 个提示词入口。

> **迁移状态：** 本 PR 已迁移 ECC-001–133 共 133 个案例、399 个 A/B/C 提示词入口。全量语义复审和交叉引用审计仍在进行；迁移完成不等于质量验收完成。

## 使用

1. 只复制目标文件中需要执行的 A、B 或 C 完整代码块；A 的具体行为以该案例原始任务为准，不一律解释为新增产品功能。
2. 每个代码块必须自包含业务背景、自动调查、技术约束、Worktree、测试策略、交付物和验收标准，不依赖外部 A/B/C 模板。
3. 所有档位强制使用 `.worktrees/ECC-NNN-A|B|C/` 和分支 `ecc/ECC-NNN-A|B|C`，不受任务时长影响。
4. 执行时自动检查远端、最新 main SHA、主工作区、现有 Worktree、路径和分支占用；不得覆盖 WIP，完成后保留 Worktree。
5. 可从源码、文档、测试、Issue 和合同自动取得的信息不得要求用户填写；无法确定的产品决策标 UNKNOWN/BLOCKED，不得编造。

## 七仓编号归属

| 仓库 | ECC 编号 | 数量 |
|---|---|---:|
| Backend | 001、005–022、043–045、051–089、110–116 | 68 |
| Flutter（imboy-flutter） | 002、023–034、090–101、117–118、124 | 28 |
| Admin（imboy-admin-frontend） | 003、035–042、102–107、119–123 | 20 |
| geo_regions | 004、046–050、108–109、125 | 9 |
| erlang_migrate | 126 | 1 |
| erlang_pay | 127–128 | 2 |
| imboy-textguard | 129–133 | 5 |
| **合计** | **001–133** | **133** |

## 全部案例导航

- [ECC-001](./ECC-001.md)
- [ECC-002](./ECC-002.md)
- [ECC-003](./ECC-003.md)
- [ECC-004](./ECC-004.md)
- [ECC-005](./ECC-005.md)
- [ECC-006](./ECC-006.md)
- [ECC-007](./ECC-007.md)
- [ECC-008](./ECC-008.md)
- [ECC-009](./ECC-009.md)
- [ECC-010](./ECC-010.md)
- [ECC-011](./ECC-011.md)
- [ECC-012](./ECC-012.md)
- [ECC-013](./ECC-013.md)
- [ECC-014](./ECC-014.md)
- [ECC-015](./ECC-015.md)
- [ECC-016](./ECC-016.md)
- [ECC-017](./ECC-017.md)
- [ECC-018](./ECC-018.md)
- [ECC-019](./ECC-019.md)
- [ECC-020](./ECC-020.md)
- [ECC-021](./ECC-021.md)
- [ECC-022](./ECC-022.md)
- [ECC-023](./ECC-023.md)
- [ECC-024](./ECC-024.md)
- [ECC-025](./ECC-025.md)
- [ECC-026](./ECC-026.md)
- [ECC-027](./ECC-027.md)
- [ECC-028](./ECC-028.md)
- [ECC-029](./ECC-029.md)
- [ECC-030](./ECC-030.md)
- [ECC-031](./ECC-031.md)
- [ECC-032](./ECC-032.md)
- [ECC-033](./ECC-033.md)
- [ECC-034](./ECC-034.md)
- [ECC-035](./ECC-035.md)
- [ECC-036](./ECC-036.md)
- [ECC-037](./ECC-037.md)
- [ECC-038](./ECC-038.md)
- [ECC-039](./ECC-039.md)
- [ECC-040](./ECC-040.md)
- [ECC-041](./ECC-041.md)
- [ECC-042](./ECC-042.md)
- [ECC-043](./ECC-043.md)
- [ECC-044](./ECC-044.md)
- [ECC-045](./ECC-045.md)
- [ECC-046](./ECC-046.md)
- [ECC-047](./ECC-047.md)
- [ECC-048](./ECC-048.md)
- [ECC-049](./ECC-049.md)
- [ECC-050](./ECC-050.md)
- [ECC-051](./ECC-051.md)
- [ECC-052](./ECC-052.md)
- [ECC-053](./ECC-053.md)
- [ECC-054](./ECC-054.md)
- [ECC-055](./ECC-055.md)
- [ECC-056](./ECC-056.md)
- [ECC-057](./ECC-057.md)
- [ECC-058](./ECC-058.md)
- [ECC-059](./ECC-059.md)
- [ECC-060](./ECC-060.md)
- [ECC-061](./ECC-061.md)
- [ECC-062](./ECC-062.md)
- [ECC-063](./ECC-063.md)
- [ECC-064](./ECC-064.md)
- [ECC-065](./ECC-065.md)
- [ECC-066](./ECC-066.md)
- [ECC-067](./ECC-067.md)
- [ECC-068](./ECC-068.md)
- [ECC-069](./ECC-069.md)
- [ECC-070](./ECC-070.md)
- [ECC-071](./ECC-071.md)
- [ECC-072](./ECC-072.md)
- [ECC-073](./ECC-073.md)
- [ECC-074](./ECC-074.md)
- [ECC-075](./ECC-075.md)
- [ECC-076](./ECC-076.md)
- [ECC-077](./ECC-077.md)
- [ECC-078](./ECC-078.md)
- [ECC-079](./ECC-079.md)
- [ECC-080](./ECC-080.md)
- [ECC-081](./ECC-081.md)
- [ECC-082](./ECC-082.md)
- [ECC-083](./ECC-083.md)
- [ECC-084](./ECC-084.md)
- [ECC-085](./ECC-085.md)
- [ECC-086](./ECC-086.md)
- [ECC-087](./ECC-087.md)
- [ECC-088](./ECC-088.md)
- [ECC-089](./ECC-089.md)
- [ECC-090](./ECC-090.md)
- [ECC-091](./ECC-091.md)
- [ECC-092](./ECC-092.md)
- [ECC-093](./ECC-093.md)
- [ECC-094](./ECC-094.md)
- [ECC-095](./ECC-095.md)
- [ECC-096](./ECC-096.md)
- [ECC-097](./ECC-097.md)
- [ECC-098](./ECC-098.md)
- [ECC-099](./ECC-099.md)
- [ECC-100](./ECC-100.md)
- [ECC-101](./ECC-101.md)
- [ECC-102](./ECC-102.md)
- [ECC-103](./ECC-103.md)
- [ECC-104](./ECC-104.md)
- [ECC-105](./ECC-105.md)
- [ECC-106](./ECC-106.md)
- [ECC-107](./ECC-107.md)
- [ECC-108](./ECC-108.md)
- [ECC-109](./ECC-109.md)
- [ECC-110](./ECC-110.md)
- [ECC-111](./ECC-111.md)
- [ECC-112](./ECC-112.md)
- [ECC-113](./ECC-113.md)
- [ECC-114](./ECC-114.md)
- [ECC-115](./ECC-115.md)
- [ECC-116](./ECC-116.md)
- [ECC-117](./ECC-117.md)
- [ECC-118](./ECC-118.md)
- [ECC-119](./ECC-119.md)
- [ECC-120](./ECC-120.md)
- [ECC-121](./ECC-121.md)
- [ECC-122](./ECC-122.md)
- [ECC-123](./ECC-123.md)
- [ECC-124](./ECC-124.md)
- [ECC-125](./ECC-125.md)
- [ECC-126](./ECC-126.md)
- [ECC-127](./ECC-127.md)
- [ECC-128](./ECC-128.md)
- [ECC-129](./ECC-129.md)
- [ECC-130](./ECC-130.md)
- [ECC-131](./ECC-131.md)
- [ECC-132](./ECC-132.md)
- [ECC-133](./ECC-133.md)

## 七仓技术与消费者边界

- **Backend**：Erlang/OTP；REST/WS、Handler → Logic → DS → Repo、PostgreSQL、消息可靠性和认证授权以当前代码/测试为准。
- **Flutter**：仓库 `imboy-pub/imboy-flutter`；Flutter/Dart、Riverpod、MVVM + Repository、SQLite/SQLCipher、feature gate 按当前 main 核实。
- **Admin**：仓库 `imboy-pub/imboy-admin-frontend`；React/TypeScript/Bun、模块 public entrypoint、EntityId、RBAC。
- **geo_regions**：独立地区数据 SDK；来源许可、manifest、CLDR、Consumer Contract、发布成熟度分别核验，不是 REST/WS 服务。
- **erlang_migrate**：独立 Erlang/OTP 迁移库；迁移源、数据库适配、strict mode、锁、事务与回滚按驱动核验。
- **erlang_pay**：独立支付网关库；签名/验签、Webhook、金额、幂等、沙箱验证；验签不等于订单入账。
- **imboy-textguard**：独立 Rust 文本检测服务；协议、Unicode provenance、密钥隔离、规则加载、预算和发布门禁。
- Backend、Flutter、Admin 的 TSID/EntityId 对齐；普通消息 ID 不透明；geo_regions 的 country/region ID 与 pathIds 是独立稳定标识。
- API 认证区分用户 JWT、Admin Session/CSRF、内部 HMAC；E2EE 密钥及不应由服务端读取的明文不得进入 Backend/Admin。

## 语义审计规则

- A 档必须忠实执行原始案例的主目标。只有源案例明确要求新增功能时才进入产品功能实施；只读架构梳理、调用链分析、契约盘点、安全审计、性能基线、ADR 草案、发布/备份计划、PR/Worktree 治理和 Agent 评测等案例，A 必须保持相应的只读/规划/验证边界。
- B 档独立复审旧 AI/既有实现或历史结论。默认先反证、给出证据和最小建议；原案例只读或未授权写入时，不得擅自改代码。
- B 档必须定位与本 ECC 对应的既有候选实现及批准依据，不得重新执行 A 档新功能开发；无唯一候选时 BLOCKED。只有原始 A 属于可写优化/修复任务且缺陷可复现、修复边界明确时才允许最小修复；只读 A 案例的 B 同样只读。
- C 档的 C1/C2/C3 合同嵌入每个提示词。模式不适用时须说明架构理由并标 NOT APPLICABLE，不为凑模式制造服务或测试。
- C 档仅验证现有行为：允许新增/调整测试代码、Fixture 和测试辅助工具；禁止修改生产代码、产品配置、协议、数据库 Schema/迁移或运行时行为。生产缺陷留在 FAIL，交由 B 档或另行授权修复；此边界必须在每个独立 C 提示词内重复声明。
- 客户场景信息必须从项目 Issue、产品文档、协议、现有代码和测试中自动获取。缺失的客户专属决策标 UNKNOWN/BLOCKED，不在提示词中要求用户填占位符。
- 已知语义阻塞：ECC-095 原始标题“客户消息互动与效率工具”与历史代码/测试锚点指向企业通讯录/OA/工作台。A/B/C 均必须先由权威 Issue/批准需求/当前 UI 消歧；未消歧时 A 不实施、B 只读、C 不做功能测试，统一 BLOCKED。

## Skills 兼容与来源

- Skill 名称以 ECC 上游固定 commit [4adeee6732a12d1540f49a4d50a38ce8c97f9a53](https://github.com/affaan-m/ECC/tree/4adeee6732a12d1540f49a4d50a38ce8c97f9a53) 的 `skills/<name>/SKILL.md` 目录为准。
- 每个案例保留原始 Skills 来源元数据；A 档优先保留源案例 Skill，B/C 可按独立复审和测试职责补充适用 Skill。
- 已核对七个原始案例库的 Skill 名称；将 ECC-125 无效别名 `flutter-dart-patterns` 校准为实际目录 `dart-flutter-patterns`，并将 ECC-001/005 中新增的无效 `code-review` 替换为存在的 `ai-regression-testing`。
- 上游目录存在不代表 Codex/ZCODE 宿主已安装或启用；执行时核对宿主状态。Skill 不覆盖项目规则、权限边界和本轮授权。

## 每案质量门禁

- A/B/C 三档都存在且目标不同；A 忠实完成原始案例主任务（只有源案例要求新功能时才实施功能；审计/架构/规划案例保持对应只读边界），B 独立复审旧 AI 实现/历史结论，C 提供 C1/C2/C3。
- 不含用户填写占位符；自动从仓库资料获取可得输入。
- 每个提示词独立完整，含正确 ECC Worktree 路径和分支。
- 业务流程、状态机、不变量、API/WS/DB/本地数据契约、权限、安全、并发、幂等、异常恢复按场景适用性明确。
- 代码路径、测试命令、Skills、消费者须按当前 main 重新核实；历史路径只是搜索锚点。
- 测试状态只允许 PASS、FAIL、BLOCKED、NOT RUN、NOT VERIFIED、NOT APPLICABLE；Mock、编译、单测和真实联调不能互相冒充。
- 本 PR 只修改 Backend 的 `docs/prompts/`；不修改其他六仓，不合并、不部署、不访问生产数据。

## 跨会话单 PR 规则

- 唯一分支：`docs/ecc-case-library-complete`；所有会话和批次只更新同一个 PR。
- 每次继续前读取 PR、分支最新 HEAD、README 和目标 ECC 文件；写入前重新读取文件 SHA。
- 不并行修改同一文件，不 force push，不创建第二个 PR。
- 每批在 PR 评论中记录编号、文件、质量检查、未完成项和下一批范围。
- PR/分支状态不明确时先报告；本 PR 不授权合并。

## 首批语义复审记录（2026-12-12）

已完成 ECC-001、ECC-005、ECC-006、ECC-007、ECC-008 的首轮语义复审（5/5），对照来源单体案例库及 Backend 当前 main 的项目规则、架构文档、消息/WS 代码与测试定位锚点；并抽查 Flutter、Admin、geo_regions 当前 main 的仓库规则、包清单和地区 SDK 消费者合同。

本批修正：
- 五个案例的 C 档曾混入 A 档业务目标，且将“改动文件/根因/回滚”作为通用交付，容易让测试档执行审计、维护或功能实施。现已重写五个 C 提示词的案例专属部分，明确只验证现有行为；只允许测试代码/fixture/测试专用脚本变更，禁止修改生产实现或被测文档。
- 为 ECC-001 明确区分架构文档中的 Router/Middleware 前置层与 Handler → Logic → DS → Repo 业务分层，并纳入 feature/plugin、Garage S3、Journal/事件基础设施的调查范围。
- 为 ECC-005 增加 Journal writer/cutover/partition-owner 与 PostgreSQL legacy/staging 路径核验，禁止把 Journal 描述为始终启用或假设 owner 查询失败时回退 PostgreSQL。
- C1/C2/C3 按案例真实适用性分别处理；不适用模式必须给出架构理由并标 NOT APPLICABLE，不为凑模式制造测试依赖。

本批结构复核：每个文件保留 3 个独立 text 提示词块；A/B/C Worktree 编号与分支分别匹配；C1/C2/C3 合同、六种证据状态和代码围栏完整；未发现用户填写占位符。以上为首轮复审结果，不代表已完成全量 133 案例验收。

当前仍未完成：剩余 128 个案例逐案语义复审、七仓所有参与者与测试命令的完整核验、Skills 运行时可用性、全量链接/交叉引用检查，以及最终全量回归。

## 第二批语义复审记录（2026-12-12）

已完成 ECC-009–017 的首轮语义复审（9/9），并与来源单体案例目标及 Backend 当前 main 的相关实现/合同锚点交叉核对。涉及 REST 路由与响应 helper、错误码、WS Action registry/router、C2C ACK 与 staging/Journal、C2G conv_seq/accepted_at、消息动作时间窗、OTP application/supervisor 和架构边界脚本。

本批修正：
- ECC-009–017 的 C 档均存在 A/B 工作流串入问题，包括让 C 档执行功能实施、最小修复、输出生产改动/回滚等。现已逐案重写 C 档案例专属正文，限定为验证当前已存在行为；C1/C2/C3 分别按真实适用性描述，不允许在 C 档新增 API/Action 或改变协议/生产实现。
- ECC-009 明确 C 档只测试已存在 REST endpoint；没有已实现目标时不得为“新增 REST API”造出测试对象。
- ECC-010 保留 HTTP status、业务错误码、标准 envelope 与专用端点例外的区分，并分别测试 page/size、after_id、cursor，不强制统一。
- ECC-011 明确只测试当前注册的 WS Action；尚未实现的新 Action 不属于 C 档实施范围。
- ECC-012 补充设备维度 ACK、SERVER_ACK/CLIENT_ACK 区分，以及 Journal writer/cutover/partition-owner 与 PostgreSQL 路径核验。
- ECC-013 聚焦 conv_seq、accepted_at、重复 msg_id、成员快照/epoch 与真实 PostgreSQL 事务证据；不声称未测试的多节点全序。
- ECC-014 将时间窗测试绑定当前实际配置与可信时间字段；C2C/C2G 阈值、低可信回退和边界由当前代码/合同决定，不依赖真实长时间 sleep。
- ECC-015 限定受控隔离压测；没有负载上限、停止条件和专用环境时只做计划，不访问生产、不编造 SLO。
- ECC-016 限定在隔离测试进程/节点验证 OTP supervisor；C1/C2 通常不适用，禁止对共享或生产节点注入故障。
- ECC-017 聚焦现有 `check_module_boundaries.sh` 与架构门禁自身的扫描/回归测试，不通过修改 allowlist 或搬迁生产逻辑来消除告警。

本批结构复核：9 个文件均有独立 A/B/C 三块；27 个入口的 ECC Worktree 路径/分支分别匹配；C1/C2/C3 与六种证据状态齐备；未发现用户填写占位符；代码围栏完整。该检查为结构和定向语义复审，不代表已运行全部后端/跨端测试。

累计首轮语义复审：ECC-001、ECC-005–017，共 14/133 个案例。仍需审查其余 119 个案例，并完成七仓参与者/命令、Skills、链接与最终全量交叉引用审计。

## 第三批语义复审记录（2026-12-12）

已完成 ECC-018–022 的首轮语义复审（5/5），并对照 Backend 当前 main 的迁移门禁/ADR、E2EE 零密码学脚本与协议、附件上传/下载实现和冻结合同；另读取 erlang_migrate 当前 main 的 README 与迁移入口。

本批修正：
- ECC-018 将 C 档限定为既有查询正确性/执行计划/性能基线测试；EXPLAIN ANALYZE、并发和写入型基准只允许在获准隔离 DB + 合成数据 + 明确负载上限/停止条件下执行，禁止生产压测和编造 SLO。
- ECC-019 将 C 档限定为迁移门禁与隔离数据库测试；C1/C2 通常 NOT APPLICABLE，真实迁移只允许在专属可丢弃数据库，按 PostgreSQL/MySQL/SQLite 分别验证驱动语义，静态 migrations-check 不冒充真实升级/回滚。
- ECC-020 将 C 档限定为服务端零密码学合同和合成 E2EE fixture；禁止使用真实密钥/明文、关闭扫描或扩大 allowlist。
- ECC-021 将 C 档限定为现有 JWT、Admin Session/CSRF、Internal HMAC、资源授权和限流行为；只使用合成身份和隔离资源，前端隐藏 UI 不视为服务端授权证据。
- ECC-022 将 C 档限定为现有附件 presign/PUT/confirm/HEAD/ACL/TTL/download/GC 合同，真实 S3/Garage 仅使用专属隔离 bucket；明确当前 main 对 `docs/architecture/resource-access-control.md` 返回 404（源码注释仍引用它），不得依赖该缺失文档。并明确 V2.3 计划当前标记为 `PLAN_UPDATED / IMPLEMENTATION_NOT_ASSESSED / ACCEPTANCE_NOT_RUN / NO_GO`，不能当作已实施/已验收事实。

本批结构复核：5 个文件均有 A/B/C 三个独立提示词块；15 个入口的 Worktree 路径/分支与编号、档位匹配；C1/C2/C3、六种证据状态和代码围栏完整；未发现用户填写占位符或 A/B 工作流混入 C 档。

累计首轮语义复审：ECC-001、ECC-005–022，共 19/133 个案例。仍有 114 个案例待逐案复审；本批为结构/定向语义审查，未声称全部 DB、安全或对象存储运行测试 PASS。

## 第四批（Flutter）首轮复审记录（2026-12-12）

已完成 Flutter 来源案例 ECC-023–034 的首轮语义复审（12/12）。本批重新读取 Flutter 当前 main 的 CLAUDE.md、AGENTS.md、DESIGN 约束入口、docs/testing/execution.md、test/CLAUDE.md、execution_contract.json、SQLite migration generator/gate、module boundary checker、buildapp CLI 和 20 余个案例定位锚点。

当前 Flutter 工程合同核对结果：
- Riverpod 为唯一状态管理方案；工程采用 MVVM + Repository，模块公开边界经 public.dart/Facade。
- 当前 SQLite schema v41；迁移唯一真源为 lib/service/migrations/manifest_all.dart；SQL/embedded constants 是生成物。
- 测试归属/profile/matrix 真源为 test/auto_test/execution_contract.json；scripts/auto_test.py 是统一入口；scripts/run_test_suite.sh 是兼容转发。不得用裸 flutter test 或 all_tests.dart 代表全量测试。
- 当前测试合同区分 unit、widget、component、sqlite-ffi、crypto-ffi、backend-contract、golden、route-smoke、device-single、device-pair、native-ui、tooling；设备/平台/依赖缺失必须 BLOCKED/NOT RUN。
- iOS/macOS 平台目录与 plugin/r_upgrade 是根级 CLAUDE.md 保留区；ECC-034 不得擅自修改这些目录。

本批修正：
- ECC-023–034 的 C 档原有通用步骤将 A/B 的功能实施、复审、修复交付串入测试档。已逐案重写 C 档案例专属部分，限定为测试现有行为；按实际场景分别说明 C1/C2/C3 适用性、测试输入、执行、交付与六态验收。
- ECC-023 只测试当前已有消息类型；ECC-024 聚焦 Riverpod 生命周期/竞态；ECC-025 聚焦 manifest 驱动 SQLite 迁移与中断重放；ECC-026 只用合成密钥/恢复材料；ECC-027 聚焦 WS 重连与设备 ACK；ECC-028 只用合成附件和隔离 S3 bucket；ECC-029 按平台分别验收，不把单平台 PASS 外推；ECC-030 区分 Widget Semantics 与真实 VoiceOver/TalkBack；ECC-031 区分 compile-time manifest/runtime gate/权限；ECC-032 验证测试执行器本身；ECC-033 验证模块边界检查器；ECC-034 只验证构建/发布证据，不上传或发布。
- ECC-032 将仓外报告路径改为自动 mktemp 创建，移除不可直接复制的路径占位符，并按 docs/testing/execution.md 使用 execution-check/plan/matrix。
- ECC-025 使用已核实的完整命令 dart run tool/generate_sqlite_migrations.dart --check。
- ECC-034 明确 buildapp.sh 需要 customer_id 且默认 environment 为 production；没有可证明安全的 development/staging 客户配置时不得运行 buildapp，只做本地门禁/计划检查。

本批结构复核：12 个文件均有 A/B/C 三个独立提示词块；36 个入口的 Worktree 路径/分支分别匹配；C1/C2/C3、六种证据状态、代码围栏完整；未发现用户填写占位符或 A/B 工作流混入 C 档。

累计首轮语义复审：ECC-001、ECC-005–034，共 31/133 个案例。ECC-035–050（Admin 与 geo_regions）尚未复审；其后还有 083 个案例待审。当前只完成提示词与源代码/测试合同定向校准，未运行全部设备、跨端、数据库或发布测试。

## 第四批（Admin、跨仓契约与 geo_regions）首轮复审记录（2026-12-12）

已完成 ECC-035–050 的首轮语义复审（16/16），补齐第四批剩余的 Admin、Backend 跨仓契约与 geo_regions 案例。

**Admin 当前 main 核验：**
- AGENTS.md/CLAUDE.md、package.json、bunfig.toml 与 docs/module_map.md。
- React 19 + TypeScript + Bun；单测通过 package script bun run test（bun test --isolate），不得使用裸 bun test、Vitest 或 Jest。
- 模块间依赖必须经 public.ts；EntityId 为 string；safeParseBigIntJson 在 JSON.parse 精度丢失前保护大整数。
- 已核对 identity/public.ts、safeParseBigIntJson.ts、API client、EntityId/common types、authStore 和 Playwright config。
- Playwright 必须按 config 的 testDir/testMatch/baseURL/webServer 隔离；test:e2e:prod 不属于本轮可执行范围。

**Backend 跨仓契约案例核验：**
- 当前 Backend api/README.md 明确区分 APP JWT、Admin Cookie Session、Internal HMAC 与 WS 协议。
- three-platform-alignment、TSID field convention、error_code.hrl 当前 main 已读取。
- Flutter 当前 error_code.dart 是生成物，头部明确生成命令与 --check 校验，不得手工编辑。
- Flutter geo_regions_host.dart 当前存在；地区 SDK 通过 Flutter host adapter 消费，不得假设 Backend 提供 geo_regions REST/WS 服务。
- ECC-043/044 的 C1 仅保留 Backend→Flutter/Admin 真实 provider-consumer 联调；geo_regions SDK 本地 host adapter 归 C2；C3 严格限定 Backend-only。

**geo_regions 当前 main 核验：**
- 当前未找到根 AGENTS.md；已读取 README、PROTOCOL.md、CONSUMER_CONTRACT.md、PROMPT_QUALITY.md、manifest/schema、source-lock、geo_data.py、readiness config/checker、package_release.py、pubspec。
- README 当前声明 productionSdkExpected=true / stage=production-sdk-implemented，但数据成熟度仍为 research-seed；config.expectedProductionGateRefusal=true 要求生产数据门禁按预期拒绝当前 seed。
- package_release.py 当前生成 research-seed ZIP，不代表生产发布；python3 tool/check_readiness.py、geo_data.py validate/manifest checks 和 Python unittest 命令已按 README 核验。
- geo_regions 是独立 Dart/Flutter 数据 SDK，当前由 Flutter 消费，不是 Backend 服务；因此 ECC-046–050 的 C1/C3 在没有真实 Backend 链路时应 NOT APPLICABLE，C2 适用于 Flutter/SDK 消费者测试。
- ECC-048 许可证法律兼容性不能由自动测试替代；缺证据必须 BLOCKED/UNKNOWN，不得写成已获法律批准。

本批修正：
- ECC-035–042：重写 Admin C 档，分别限定模块公开入口、React Hooks/Query/Zustand、TSID 精度、缓存性能、Admin Session/CSRF/RBAC、分页搜索、Playwright E2E、首屏性能测试；统一使用 Bun package test script 与隔离 Playwright config。
- ECC-040 将 DataTablePagination 定位改为从组件/模块地图自动发现，消除模糊路径提示。
- ECC-041 明确禁止使用生产 E2E config、真实客服坐席和生产数据。
- ECC-043–045：重写跨仓契约 C 档，严格区分 Backend wire contract 与 geo_regions SDK data contract；C1 仅 Backend→Flutter/Admin，C3 仅 Backend provider，geo_regions 不得混入 Backend 测试结论。
- ECC-046–050：重写 geo_regions C 档，禁止测试档新增数据、修改 manifest、source-lock 或发布；区分 SDK/Flutter host adapter 测试与 Backend C3；ECC-049 明确 seed 数据预期拒绝生产门禁，不得把 productionSdkExpected=true 误读成数据已 production-ready。

本批结构复核：16 个文件均有 A/B/C 三个独立提示词块；48 个入口的 Worktree 路径/分支分别匹配；C1/C2/C3、六种证据状态、代码围栏完整；未发现用户填写占位符或 A/B 工作流混入 C 档。

累计首轮语义复审：ECC-001、ECC-005–050，共 47/133 个案例。仍有 86 个案例待审。当前为定向语义/结构复审，未声称完成真实 Admin E2E、四平台设备测试、geo_regions 发布或全部跨仓运行时验收。


## 补充复核：首批五案当前 main 锚点与文案清理（2026-12-12）

对已完成首轮复审的 ECC-001、005–008 进行补充检查。重新核对 Backend 当前 main commit `2807417576a20879a08c6f8ea584075d5c727e6e`，并检查以下现行锚点：

- ECC-001：`AGENTS.md`、`src/`、`docs/architecture/`、启动监督树与 Handler/Logic/DS/Repo 的实际职责；提示词明确区分路由/Middleware 前置层与业务分层，不把四层规则错误套用于所有基础设施调用。
- ECC-005：`src/logic/msg_c2c_logic.erl`、消息 DS/Repo、WS 路由、可靠性合同及 Journal/PG owner 边界；历史路径仍只作为定位线索，执行时按候选 SHA 重新确认。
- ECC-006：`src/lib/imboy_ws_action_registry.erl`、`src/logic/message_router_logic.erl`、`src/imboy_plugin_sup.erl`、`docs/CONVENTIONS.md`、`docs/reference/ws-protocol-contract.md`，以及 Flutter `lib/service/message_type_constants.dart`。确认 registry 是 Backend 运行时注册/查表入口，supervisor 负责先启动 registry；不能把不同方向/类别的 WS action 假定为一个简单的双端单一常量表。
- ECC-007：继续按真实依赖图区分 Backend REST/WS → Flutter/Admin 与 geo_regions SDK → Flutter；erlang_migrate、erlang_pay、imboy-textguard 只有在具体业务调用链实际涉及时才纳入，不将七仓清单误写为七仓彼此直接依赖。
- ECC-008：文档结论必须对照当前代码、测试合同、CI 与权威协议；历史文档、计划和生成文件不得自动当作实现真源。

本轮发现并修正五个文件 A/B 调查步骤中重复的 `Makefile/Makefile` 锚点；ECC-006 另修正重复中文句号。再次检查五个文件均保留三个独立提示词块、A/B/C Worktree 编号和档位匹配、六种证据状态齐备，未发现用户填写占位符。该轮是文案/锚点补充审查，不代表实际启动服务、真实 WS 联调、PostgreSQL 故障演练或所有消费者测试已执行。


## 第五批（Backend ECC-051–055）首轮复审记录（2026-12-12）

已开始复审 Backend ECC-051–089，本次完成 ECC-051–055（5/39）。对照 Backend 当前 main `2807417576a20879a08c6f8ea584075d5c727e6e`，重新读取 `AGENTS.md`、`test/README.md`、`Makefile`、`include/deps.mk`、`scripts/README.md`、`docs/README.md`、脚本登记和文档治理工具。

**逐案核验与修正：**
- ECC-051：核实 EUnit、Common Test、integration、acceptance、performance、smoke 与 CI 的测试资产导航；`test/README.md` 当前明确记录 `make eunit`、`make ct`、`make tests`、`make smoke` 等入口。C1/C2 对“测试资产地图”不适用，C3 只检查 Backend 测试资产/入口/CI 映射，不创建重复索引。
- ECC-052：保持历史缺陷与修复候选驱动；没有唯一候选、可追溯 fix SHA 或修复前失败证据时不得捏造测试对象。C 档只补测试/fixture，不改生产实现。
- ECC-053：保持 provider→consumer→tests 的真实调用边分析；不从目录结构推断下游。Backend 模块边界检查器当前 main 路径为 `scripts/checks/architecture/check_module_boundaries.sh`，不是仓库根目录脚本；只在该边界确实受影响时作为补充门禁。
- ECC-054：确认当前 main 同时存在 `.github/workflows/` 与 `.gitcode/workflows/quality.yml`；检查必须区分 workflow 静态配置、检查器自测与真实 job 日志/产物，不把静态审计写成运行时 PASS。
- ECC-055：确认 `docs/documentation-system/scripts/check-doc-links.py` 存在；`docs/documentation-system/docs-as-code.md` 明确指出 Markdown lint/lychee 尚未接入 Docs Site workflow。已将该事实写入 ECC-055，禁止将 VitePress build PASS 或本地脚本存在误报为 CI 已完成链接检查。

**文案修正：**
- ECC-051–055 清理重复的 `Makefile` 锚点与重复句号；ECC-051 修正“稳定测试模块/suite/CI job 标识”的断裂表述。
- ECC-055 补充当前文档死链检查器路径及其非 CI 门禁边界。

**结构检查：**5 个文件均保留 3 个独立 A/B/C 提示词块；15 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。测试命令依据 `test/README.md` 和当前 Makefile 核对；未执行所有测试套件、CI runner 或文档构建，不声明运行时 PASS。

累计首轮语义复审进度：ECC-001、ECC-005–055，共 52/133 个案例。ECC-056–089 及其余来源仓案例仍待复审。


## 第六批（Backend ECC-056–060）首轮复审记录（2026-12-12）

已完成 Backend ECC-056–089 后续复审中的 ECC-056–060（5/34）。对照 Backend 当前 main `2807417576a20879a08c6f8ea584075d5c727e6e`，重新核对 ADR、文档治理、安全门禁、Agent/MCP 实现和依赖清单。

**逐案核验：**
- ECC-056：架构决策记录以 `docs/adr/` 与现有设计文档为准；先查重复决策，未获决策人批准只输出 ADR 草案，不擅自写入或改变状态。
- ECC-057：区分 AGENTS/CLAUDE 规则、README/架构地图、路线图/状态与历史证据；遵守 `docs/README.md` 和 documentation-system 现有分类，不创建第二套长期文档索引。
- ECC-058：核对 Backend API/Admin/Logic/DS/Repo、配置、安全脚本和 E2EE 零密码学边界；安全发现必须区分已证实漏洞、可复现问题与待验证风险，不做生产攻击测试。
- ECC-059：核实当前 Agent 代码 `src/features/agent/`、`src/features/agent/application/agent_tool_authorizer.erl`、`src/api/ai_agent_handler.erl`、`src/api/mcp_handler.erl`、`src/logic/mcp_governance_logic.erl`、`src/mcp/mcp_authz_gate.erl` 与 Agent/MCP 测试目录。发现并补充关键差异：Agent `agent_tool_authorizer:authorize/3` 是 fail-closed 授权链；MCP client governance `mcp_governance_logic:enforce/0` 的默认值按有效 product profile 决定（agent_hub/audited/enterprise 默认开启，其他 profile 默认关闭），并允许 app env override。提示词现要求分别验证两道 gate，不得把模块存在等同于运行时启用。
- ECC-060：核对 `include/deps.mk`、`rebar.lock`、`src/mcp/`、`src/api/mcp_handler.erl`、MCP governance 与 tests。当前 main 的 `include/deps.mk` 未声明 `dep_barrel_mcp`，但源码树存在 `barrel_mcp_*` 模块；已补充 provenance 审计要求，必须依据源码头部、Git 历史、license、生成/复制记录与依赖图确认归属，不得从模块名前缀推断第三方依赖。

**文案修正：** ECC-056–060 清理重复 `Makefile` 锚点与重复句号。ECC-059 补充 Agent/MCP 两道授权 gate 的 profile 语义和当前代码/测试锚点；ECC-060 补充 MCP 模块的供应链 provenance 区分。

**结构检查：**5 个文件均保留 3 个独立 A/B/C 提示词块；15 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未运行真实 Agent/MCP 外部工具、生产授权链或依赖安装；所有运行时结论仍需在隔离候选中按 profile/配置和真实测试验证。

累计首轮语义复审进度：ECC-001、ECC-005–060，共 57/133 个案例。ECC-061–089 及其他来源仓案例仍待复审。


## 第七批（Backend ECC-061–065）首轮复审记录（2026-12-12）

已完成 Backend ECC-061–089 后续复审中的 ECC-061–065（5/29）。对照 Backend 当前 main `2807417576a20879a08c6f8ea584075d5c727e6e`，核对部署入口、Compose/Docker、迁移目录、备份恢复脚本、运维文档和 CI。

**逐案核验与修正：**
- ECC-061：生产风险审计绑定精确 main HEAD、CI、migration、config、health 和 rollback 证据；只给 SHIP/BLOCK 评估，不实际部署。
- ECC-062：核实统一部署入口 `scripts/imboy-deploy.sh`、`deploy/`、`priv/migrations/` 与根目录 `docker-compose.yml`；蓝绿/迁移顺序必须以当前脚本为准，不套通用模板、不执行切流或生产迁移。
- ECC-063：发现原提示词使用不存在的 `scripts/install*` 和过泛的 `Dockerfiles` 锚点。已校准为真实 `deploy/install.sh`、`deploy/preflight.sh`、`docker/*_Dockerfile`、根 `.env.example`、`deploy/.env.example` 与 `docker-compose.yml`；核实仓根没有默认 `Dockerfile`，镜像构建应使用 docker/ 下的显式 Dockerfile。
- ECC-064：发现备份恢复文档路径大小写/目录错误。已校准为 `docs/guides/operations/deployment/backup-restore.md`，并列出 `scripts/backup_pg.sh`、`scripts/restore_pg.sh`、`scripts/backup_garage.sh`；恢复测试必须只使用合成数据、可丢弃 PG 和隔离 S3 bucket，严禁生产备份/恢复。
- ECC-065：PR/CI/Release 盘点保持只读；不得评论、重跑 CI、改 PR/Issue 状态、关闭 PR、删除分支或合并，除非另行授权。

**文案修正：** ECC-061–065 清理重复句号；ECC-063 修正安装器、Dockerfile 与 env 样例路径；ECC-064 修正文档和备份恢复脚本路径。

**结构检查：**5 个文件均保留 3 个独立 A/B/C 提示词块；15 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未运行生产部署、切流、真实备份/恢复、外部 CI 重跑或 GitHub 写操作；本批是代码/文档锚点与提示词审计，不是部署验收。

累计首轮语义复审进度：ECC-001、ECC-005–065，共 62/133 个案例。ECC-066–089 及其他来源仓案例仍待复审。


## 第八批（Backend ECC-066–070）首轮复审记录（2026-12-12）

已完成 Backend ECC-066–089 后续复审中的 ECC-066–070（5/24）。对照 Backend 当前 main `2807417576a20879a08c6f8ea584075d5c727e6e`，复核 Git Worktree/分支治理、WebSocket 性能、CI/部署效率与 Agent 并行开发边界。

**逐案核验：**
- ECC-066：Worktree/分支清理仅输出清单和安全检查；A/B 不删除、不 prune，C 只允许用临时 Git 仓库/合成分支测试既有检查器，不得把 ECC 自身 Worktree 当清理对象。
- ECC-067：确认 `src/api/websocket_handler.erl`、`src/logic/websocket_logic.erl`、`src/ds/message_ds.erl` 当前存在；性能基线覆盖握手/认证、心跳、消息、ACK、广播和重连。没有隔离负载环境与明确停止条件时只做计划，不压生产、不宣称百万连接。
- ECC-068：性能优化要求先测量、单变量、功能正确性回归；没有可复现 profiling 数据时不得臆造热点；生产负载和性能变更需独立授权。
- ECC-069：CI/部署耗时分析只读，拆分 job graph、缓存、构建、artifact provenance；不删测试/门禁、不重跑 CI、不实际部署；产物绑定 commit/config/digest。
- ECC-070：最多五 Agent 只做依赖/文件所有权/共享资源/集成计划，不启动 Agent、不创建额外 Agent 子 Worktree；当前 ECC-A/B/C 专属 Worktree 仍必须创建并保留，不能误解为并行代理授权。

**文案修正：** ECC-066–070 清理 A/B 调查步骤中的重复中文句号。代码锚点已核实；没有将 test/bench 或 Agent coordination 的目录名当作必然存在的 README/脚本入口。

**结构检查：**5 个文件均保留 3 个独立 A/B/C 提示词块；15 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。没有执行真实压测、生产 CI/部署、Worktree 删除/prune 或 Agent 并行运行。

累计首轮语义复审进度：ECC-001、ECC-005–070，共 67/133 个案例。ECC-071–089 及其他来源仓案例仍待复审。


## 第九批（Backend ECC-071–075）首轮复审记录（2026-12-12）

已完成 Backend ECC-071–089 后续复审中的 ECC-071–075（5/19）。对照 Backend 当前 main `2807417576a20879a08c6f8ea584075d5c727e6e`，复核 Agent Runtime、Coding Agent 评测，以及 C2C、群聊、频道业务路径。

**逐案核验：**
- ECC-071：Agent Runtime 审计覆盖 prompt/context/memory/model/tool/MCP/authorization/executor/persistence；补充 Agent `agent_tool_authorizer:authorize/3` 与 MCP `mcp_governance_logic:enforce/0` 两道独立授权门及 profile/env override 语义。A/B/C 均要求分别验证，不得将授权模块存在误报为运行时已启用。
- ECC-072：Coding Agent 能力比较只设计可复现评测集；固定仓库 SHA、Agent/模型版本、输入、工具权限、环境、验收命令、重复次数、成本和回归缺陷；真实模型调用、源码/样本外传和付费预算需独立授权，不编造成绩。
- ECC-073：核实当前 Backend `src/api/msg_handler.erl`、`src/api/websocket_handler.erl`、`src/ds/message_ds.erl`、`src/ds/msg_c2c_ds.erl`、`src/ds/msg_c2g_ds.erl`，以及 message DS/ACK/policy 测试入口；保留多设备、ACK、离线同步和消息状态一致性。
- ECC-074：核实群组、成员、公告、日程、任务、投票 Handler 与对应 API tests 均存在；提示词要求继续沿当前 Logic/DS/Repo 和 Flutter 消费者追踪，不把 Handler 测试等同端到端群治理验收。
- ECC-075：核实频道主 Handler、评论、消息、订单、Webhook Handler 与对应 API tests；频道发现、内容权限、付费订单与 Webhook 副作用须分开验证，不能把支付验签当作订单入账。

**文案修正：** ECC-071–072 清理重复中文句号；ECC-071 补充 Agent/MCP 双授权 gate 的精确代码路径与 profile 行为。

**结构检查：**5 个文件均保留 3 个独立 A/B/C 提示词块；15 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未调用真实模型、外部工具、支付、Webhook 或生产数据；当前代码/测试路径核对不代表已执行真实跨端回归。

累计首轮语义复审进度：ECC-001、ECC-005–075，共 72/133 个案例。ECC-076–089 及其他来源仓案例仍待复审。


## 第十批（Backend ECC-076–080）首轮复审记录（2026-12-12）

已完成 Backend ECC-076–089 后续复审中的 ECC-076–080（5/14）。对照 Backend 当前 main `2807417576a20879a08c6f8ea584075d5c727e6e`，核对朋友圈/社区、企业组织、项目协作、客服坐席和企业通讯能力的 Handler 与现有测试资产。

**逐案核验：**
- ECC-076：确认 moment 与 micro-community 分域；当前 moment/community Handler、WS tests、atomic binding 与 delete PG tests 均存在。必须分别验证服务端 ACL、内容/评论/互动计数、通知/索引同步及删除原子性。
- ECC-077：核实 organization、organization member、enterprise directory/member、enterprise workspace、workspace Handler 与 mobile bootstrap/directory access/OA workbench HTTP tests；严格区分 platform organization、enterprise organization、workspace、directory 和 employee 身份，不擅自扩展多租户模型。
- ECC-078：核实 project、project channel/member/milestone/task Handler，以及 project member/milestone API/DS tests；状态机、owner、成员权限、时区/截止时间、里程碑完成条件与 activity feed 顺序均按当前合同验证。
- ECC-079：核实客服 feature 的 seat Handler/Logic、application tests、closure/inbox contract tests、HTTP/SSE checks；访客/坐席/主管/租户身份分离，队列分配/转接/关闭幂等，SSE 断线/取消释放资源，跨租户会话隔离。
- ECC-080：核实 enterprise directory/member、asset、message、group 与 internal routes，以及 directory access、asset presign、message/internal authorization tests；联系人归属、成员身份、资产 ACL、会话历史和离岗交接是不同授权维度，不能只改 UI owner 字段。

**结构检查：**5 个文件均保留 3 个独立 A/B/C 提示词块；15 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符或本批明显重复标点。所有上述业务模块与所列测试路径已在当前 main 树核对；未执行真实跨端设备、客服 SSE 生产流量、真实支付/通知或生产数据验收。

累计首轮语义复审进度：ECC-001、ECC-005–080，共 77/133 个案例。ECC-081–089 及其他来源仓案例仍待复审。


## 第十一批（Backend ECC-081–085）首轮复审记录（2026-12-12）

已完成 Backend ECC-081–089 后续复审中的 ECC-081–085（5/9）。对照 Backend 当前 main `2807417576a20879a08c6f8ea584075d5c727e6e`，核对 Agent/机器人/Webhook、E2EE、附件直传/下载和 RTC feature/媒体验收合同。

**逐案核验与修正：**
- ECC-081：知识助手/群内助手/受控自动化，保持知识库 ACL 在检索层过滤、工具 grant/mandate 与 actor/resource 绑定、Prompt Injection 不授予权限、E2EE 明文不进入模型。
- ECC-082：核实 bot/channel/enterprise webhook Handler、delivery Logic 与 tests；签名、timestamp/nonce、防重放、幂等、退避、死信和回调超时分别验证；第三方事件不得直接授权本地工具。
- ECC-083：核实 E2EE handler/backup/trust/Olm 路径与安全合同测试；Backend 零密码学，不解密、不记录明文/私钥、不绕过设备信任；设备绑定/撤销/群历史授权/恢复失败必须 fail-closed。
- ECC-084：发现并修正错误测试路径 `web_attachment_logic_tests.erl` → `test/api/web_attachment_logic_tests.erl`，并补充 `test/logic/attach_direct_sign_view_tests.erl`、`attachment_v3_download_contract_tests.erl` 与当前 direct-transfer/V3 TTL 合同。重大语义校准：上传 register 不授予写权；grant 是绑定唯一 attempt/target、host/content-type/checksum 的 S3 PUT capability；checksum 是 Base64 raw SHA-256；S3 signed GET 在每次 mint/renew 时重验 ACL，但已签发 URL 在 TTL 内仍可用，不得宣称每个 Range 请求即时重验或即时撤权。提示词加入 V3 TTL 上限、private/no-store、GC 引用/hold/retention/lease/位置证明和 E2EE 不解密约束。
- ECC-085：核实 Backend `imboy_feature`、profile preset、tracked `phase1_delivery` manifest、packaging contract、RTC room handler/logic 与 feature tests，以及 Flutter feature-status 文档。补充三层门禁区别：编译 manifest、Backend effective runtime profile/features、Flutter compiled/local-disabled/remote snapshot。当前一期选择 `rtc`、不选择 `rtc_group`；显式 `features.rtc=false` 可关闭；群通话受交付锁关闭。当前媒体验收卡仍为 OPEN，双 WS probe receipt 的 ALL PASS 只证明 signaling，不是双向媒体 PASS；真实设备、LiveKit track 和所需 relay 证据齐备前必须 NOT VERIFIED/BLOCKED。

**结构检查：**5 个文件均保留 3 个独立 A/B/C 提示词块；15 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未触发真实 webhook、外部工具、E2EE 明文处理、S3 上传/下载、LiveKit 真实媒体呼叫或生产数据访问。

累计首轮语义复审进度：ECC-001、ECC-005–085，共 82/133 个案例。ECC-086–089 及其他来源仓案例仍待复审。


## 第十二批（Backend ECC-086–089）首轮复审记录（2026-12-12）

已完成 Backend ECC-086–089（4/4），Backend 来源仓 ECC-001、ECC-005–089 的首轮逐案复审至此完成（86 个编号，包含 002–004 的来源仓案例不属于 Backend owner；按 Backend owner 范围实际复审数为 68 个，余下 18 个案例属于其他仓，见各仓批次）。

**逐案核验：**
- ECC-086：确认 passport/OIDC/QR login/SSE/WeChat mini auth/device Handler 与 Logic 当前路径存在；注册、登录、OIDC、扫码登录、小程序认证、设备会话、联系人关系是不同身份/授权流程。凭据一次性消费、session revoke/device unlink、replay 和账号切换必须分别测试；不得发送真实短信/邮件。
- ECC-087：确认 wallet/billing/payment callback Handler、billing plan/subscription/payment transaction/wallet DS、billing route tests、callback allowlist tests 和钱包 API 合同存在。订单、支付交易、账本、订阅、账单和权益分别建状态机；金额用整数最小单位；验签不等于订单匹配/入账；Webhook 重放、超时未知、退款、对账必须幂等。禁止真实支付/退款，只允许获准沙箱。
- ECC-088：确认 FTS、channel discovery、group discovery Handler/Logic 与 API/DS tests 存在。搜索索引不得扩大资源 ACL；结果按服务端主体权限过滤；索引删除/更新与事务一致；分页稳定、缓存按主体隔离；搜索 query 防滥用。
- ECC-089：确认 app feature/manifest/version/upgrade-log Handler 和对应 API/DS tests 存在。明确区分编译期 manifest、服务端 runtime feature、用户/租户授权、最低/建议版本、客户端本地门禁和真实设备验收；不以 dart-define 或 manifest 检查通过宣称功能开放。

**结构检查：**4 个文件均保留 3 个独立 A/B/C 提示词块；12 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符或本批明显重复标点。未执行真实短信/邮件、真实支付/退款、生产搜索数据或生产升级/发布。

Backend owner 的首轮复审已完成 68/68：ECC-001、ECC-005–089 与 ECC-110–116 中 Backend 归属案例均已复审。ECC-002–004 与 ECC-023–050 等其他仓案例按各自 owner 范围统计，不在此 Backend 业务批次重复计数。全库累计已复审 114/133 个案例。其他来源仓 Flutter/Admin/geo_regions/erlang_migrate/erlang_pay/imboy-textguard 的剩余案例仍待复审。


## 第十三批（Flutter ECC-090–095）首轮复审记录（2026-12-12）

已开始 Flutter 来源 ECC-090–124，本批完成 ECC-090–095（6/35）。对照 Flutter 当前 main commit `f83e9f6b67a14004877ed8d6a1ed1cc729a64c3d`，核对 `docs/module-map.md`、根 `CLAUDE.md`、各 feature 的 CLAUDE.md/public.dart、integration tests 与 passport auto-test specs。

**逐案核验与校准：**
- ECC-090：确认 `messaging` 是 DDD 充血限界上下文，`public.dart`/MessagingFacade 为对外入口；部分 chat/conversation 页面与 service 仍是遗留实现根。已写入提示词，避免误判物理迁移已全部完成。
- ECC-091：确认 `group_collab` 是遗留页面/服务之上的稳定 seam，聚合/值对象与 repository port 已抽取，页面实现根仍在 legacy tree；保留服务端成员权限为最终权威。
- ECC-092：确认 `channel_content` 当前是 pure seam，public.dart re-export 遗留 channel pages/channel_service，尚无完整 DDD domain layer。已写入 A/B/C，避免按模块名推断实现成熟度。
- ECC-093：确认 `moment_social` 是遗留 moment pages 上的稳定 seam，经 application facade 编排，尚未抽取 rich domain entity；朋友圈与微社区继续分开。
- ECC-094：确认 `identity` 是 legacy passport pages 上的稳定 seam，用户资料 rich profile entity 已抽取；登录/注册/找回密码/账号管理仍须从 public.dart、passport 页面与 auth/session bootstrap 还原。
- ECC-095：保留已知标题/实现锚点冲突；企业、组织、workspace、OA SSO 是不同上下文，OA SSO 是按 application 配置的可选能力。权威 Issue/PR/UI 不能消歧时 A/B/C 必须 BLOCKED，不擅自把消息互动改写成企业通讯录。

**测试锚点：**已核对 dual-account message、group collaboration/creation/member-role、channel creator/paid/readonly、moments flow、passport login/signup JSON specs 等现存测试入口。目录型路径仅作为搜索范围，实际文件须由执行时自动发现。

**修正：**ECC-090–095 增加各 feature 的真实模块成熟度与 public entrypoint/legacy implementation seam 事实，并在每个 A/B/C 独立提示词中重复，确保复制后仍自包含。未发现本批填写型占位符或明显重复标点。

**结构检查：**6 个文件均保留 3 个独立 A/B/C 提示词块；18 个入口 Worktree 编号/档位匹配；六种证据状态齐备。未执行真实双设备联调、真实支付、真实 OA SSO 或生产身份验证。

全库累计首轮语义复审进度：92/133。ECC-096–125、Backend ECC-110–116、以及 Admin/geo_regions/erlang_migrate/erlang_pay/imboy-textguard 后续案例仍待复审。


## 第十四批（Flutter ECC-096–101）首轮复审记录（2026-12-12）

已完成 Flutter ECC-090–124 复审中的 ECC-096–101（6/29）。对照 Flutter 当前 main `f83e9f6b67a14004877ed8d6a1ed1cc729a64c3d`，核对附件/定位、RTC、E2EE、企业、客服录音和钱包执行合同。

**逐案核验与修正：**
- ECC-096：确认附件页面位于 `lib/modules/attachments/`，当前未发现该模块 `public.dart`；地区宿主适配器为 `lib/service/geo_regions/geo_regions_host.dart`。补充 execution_contract：attachment lifecycle 是 Android-only 且需 V5_E2E_OPT_IN/专用变量；location recovery 是 Android-only，需显式地图外部请求授权和有效配置；POI response gate 文件是 helper，其单测在 test/unit_test/integration。
- ECC-097：补充 feature-status/generated product features/app_feature_registry 的实际 feature gate。phase1_delivery 允许一对一 rtc、不选 rtc_group；rtc_negative_matrix_test 使用 override 替代媒体，不是 LiveKit 证明；rtc_relay_realdevice_test 使用 full-selected + LiveKit + TEST_GROUP_ID。Backend 双 WS probe 仅为 signaling 证据，媒体卡 OPEN 时不得报媒体 PASS。
- ECC-098：确认 security_privacy 是 pure seam，public.dart re-export E2EE 页面/服务，尚无 DDD domain layer。跨平台 interop 是 Android/macOS device-pair 三阶段 runner，真实 vodozemac/synthetic SQLite transport，不启动 App/登录/服务 socket；已写入每个 A/B/C 提示词。
- ECC-099：确认 enterprise、enterprise_app、organization 各自有 public.dart；区分组织、企业应用、workspace 与 OA SSO。OA SSO 是按 application 配置的可选能力，需遵循 OA SSO decoupling contract。
- ECC-100：确认 customer_service 有 public.dart，talk_record 当前无 public.dart；owned capture/lifecycle 两项测试在 execution_contract 中为 Android-only 且需显式 opt-in/device lease/run identity，不能报告为 iOS/桌面覆盖。
- ECC-101：确认 Flutter phase1_delivery 不包含 wallet；wallet_transfer_flow_test 要求 full-selected 且 compiled/runtime wallet feature enabled。已补充门禁说明，禁止把 phase1 的钱包不可用误报成缺陷，也禁止用 dart-define 伪造编译 feature。

**结构检查：**6 个文件均保留 3 个独立 A/B/C 提示词块；18 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未执行原生设备定位、真实 RTC/LiveKit 媒体、跨平台 E2EE 设备对、真实录音、真实 OA SSO 或支付/退款。

全库累计首轮语义复审进度：98/133。Flutter ECC-102–124、Backend ECC-110–116，以及 Admin/geo_regions/erlang_migrate/erlang_pay/imboy-textguard 其他案例仍待复审。


## 第十五批（Admin ECC-102–107）首轮复审记录（2026-12-12）

已开始 Admin 来源 ECC-102–123，本批完成 ECC-102–107（6/22）。对照 Admin 当前 main commit `2a2da5d26b5be9b51297441ff29e68c3ed1e9d3d`，核对 `docs/module_map.md`、`package.json`、`.github/workflows/ci.yml`、模块 public.ts 与实际 Bun tests。

**逐案核验与修正：**
- ECC-102：确认 identity/public.ts 与 api public entrypoints；UserListPage、AdminListPage、RolePermissionPage、auth tests 当前均存在。强调跨模块 public.ts、EntityId 字符串语义、RBAC UI 不替代 Backend 授权。
- ECC-103：确认 Channels 只有 api/index.ts 与 api/public.ts，没有根 public.ts/index.ts；Groups、Moments、Social Graph 有 public entrypoints。ChannelAdminPage、GroupListPage、MomentListPage 与 social_graph API tests 当前存在。
- ECC-104：确认 enterprise_access 只声明 preset.ts/hooks.ts，enterprise_business、enterprise_apps、organization 各有 public.ts。发现 `EnterpriseBusinessPage.orgWorkspace.test.tsx` 当前不存在，已从测试锚点移除；保留 WorkspaceDetailPage 与 offboarding/contracts/createOrganization API tests。Organization 不自动等同租户隔离边界。
- ECC-105：发现 platformSessions/provisioning 测试原路径不准确，已校准为 `src/modules/customer_service/api/platformSessions.test.ts` 与 `provisioning.test.ts`。SeatWorkspacePage/workbenchApi/sessionActions/detailPanel tests 当前存在。module_map 指出 seat 子树为独立构建根，不得将 Admin client/Cookie 代码带入 seat chunk。
- ECC-106：发现 AiAgentListPage/AiRolesPage/KnowledgeConfigPage 专属页面测试未核实存在，已移除这些虚假测试锚点；改用现存 `ai_agent/api/public.test.ts`、`bots/api/public.test.ts`、`plugin_management/api/plugins.test.ts`。agent-hub/api.ts 是 pages/ai-hub 适配层；plugin_management 只声明 index.ts，没有 api barrel。
- ECC-107：确认 finance/public.ts 与 api/public.ts；PricingPage 测试准确路径为 `src/pages/pricing/PricingPage.test.tsx`。Finance 列表/报表缺少专用测试时登记覆盖缺口，不把 PricingPage 单测外推为全财务验收。

**工具链校准：**当前 package scripts 使用 `bun test --isolate`、`bun run check`、`bun run check:module-boundary`、`bun run test:module-boundary`；CI 调用 Bun tests。禁止引入 Vitest/Jest 或改变模块 public entrypoint 门禁。

**结构检查：**6 个文件均保留 3 个独立 A/B/C 提示词块；18 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未运行真实 Admin/Backend RBAC 联调、客服真实坐席浏览器栈、真实财务支付或生产账号操作。

全库累计首轮语义复审进度：104/133。Admin ECC-108–123、geo_regions ECC-108–109/125、Flutter ECC-117–118/124、Backend ECC-110–116 与其他基础设施仓案例仍待复审。


## 第十六批（geo_regions ECC-108、109、125）首轮复审记录（2026-12-12）

已完成 geo_regions 来源 ECC-108、109、125（3/9）。对照 geo_regions 当前 main 的 lib/geo_regions.dart、lib/src/load/repository.dart、lib/src/load/contracts.dart、lib/src/selection.dart、data/manifest.json、sources/source-lock.json、PROTOCOL/CONSUMER_CONTRACT/PROMPT_QUALITY/UPDATE_RUNBOOK 与 loader/concurrency/update tests，并核对 Flutter host adapter。

**逐案核验与修正：**
- ECC-108：明确 public API 为 lib/geo_regions.dart，Selection 实现在 lib/src/selection.dart；country/region identity 是稳定 ID/pathIds，不得用 label/数组索引替代。当前 manifest datasetId 为 geo-regions-seed，PROTOCOL 定义为 research-seed；coverage completeness 不代表全球无更细行政区。datasets/csc-candidate/ 与正式 data/ 必须分离。
- ECC-109：明确 source-lock 每条来源需要 repository/full commit/upstream path/full SHA-256/bytes/retrieval date/source version/license；区分正式 seed 与独立 CSC candidate（来源许可不同）；translationQualityById、人工审核、coverage、--production gate 是数据成熟度证据，不能由 SDK 代码或 manifest hash PASS 替代。
- ECC-125：核实 GeoRegionsRepository 持有 immutable published set；generation token 丢弃过期 country/locale 请求；updateTo 完整验证后原子切换。真实 cache key 为 datasetId/kind/country/locale/revision/sha256，不包含 IMBoy account ID；账号隔离和持久缓存 namespace 由 Flutter host adapter 负责。memory_store.dart 不是生产 durable store，生产 store 必须满足 contracts 的 atomic write。

**发现的文档矛盾：**geo_regions README 声称 Phase 1 complete/productionSdkExpected=true，而 PRD 仍写 production SDK 尚待实施；PROTOCOL 又明确正式数据为 research-seed。已把矛盾与“SDK 实现成熟度≠数据生产成熟度”写入 ECC-108/109 A/B/C，要求执行者按代码、manifest、许可、覆盖和质量门禁分别判断，不擅自选边或宣称全球 production-ready。

**修正：**三个文件校准真实 public API、manifest/source-lock、Flutter host adapter 路径；ECC-125 修正缓存键和 account isolation 责任边界，清理重复句号。

**结构检查：**3 个文件均有 A/B/C 三个独立提示词块；9 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未修改 geo_regions/Flutter 源仓；未运行数据导入、来源下载、发布、生产部署或外部数据抓取。

全库累计首轮语义复审进度：122/133。geo_regions owner 范围内 ECC-004、046–050 仍待复审，ECC-108、109、125 已复审。其他仓案例继续推进。


## 第十七批（Backend ECC-110–116）首轮复审记录（2026-12-12）

已完成 Backend owner 最后一批 ECC-110–116（7/7）。对照 Backend 当前 main 的消息/设备/推送、用户关系/位置、举报申诉/审核、录制治理、企业应用/OA SSO/Webhook/MCP、公告反馈/指标路径与对应测试文件。

**逐案核验：**
- ECC-110：新一代模型复审旧 AI 生成代码；明确 B 是核心旧实现复审，只有原始 A 是已批准可写优化/修复时 B 才能改动；只读审计/分析/规划任务的 B 同样只读。禁止全仓重写、未经授权改公共协议/权限/Schema/迁移。
- ECC-111：核实 user_device Handler/Logic/DS、push_notification Logic/DS 和测试；设备 token 生命周期、账号归属、平台/环境、撤销、DND、多设备竞争分别核验；provider accepted 不等于设备送达，token 不得入日志，禁止真实推送。
- ECC-112：核实收藏、黑名单、标签、好友分类、位置 Handler 与 API tests；关系类型彼此独立，位置授权与好友关系分离，精度/目的/TTL/删除/撤权必须有独立规则，不读取真实位置。
- ECC-113：核实 report/appeal/Admin moderation Handler 与测试；report/review/action/appeal 状态机分离，最小权限、二次复核、证据保留、审计和申诉回滚；AI 建议不得自动处罚。
- ECC-114：核实 talk-record capture/playback/governance/recovery Handler、DS 与 owned fixture tests；区分采集/上传/处理/回放/分享/清理/恢复，consent、数据 owner、retention/hold、删除和审计独立验证；不读取真实录音/媒体。
- ECC-115：核实 enterprise application、OA login/SSO/exchange、Webhook、MCP Handler 与 HTTP/PG tests；Admin Session 与企业用户身份分离，OAuth/OIDC state/nonce/issuer/audience/redirect_uri 校验，secret 一次性展示/轮换/撤销，Webhook/SSO callback 防重放；MCP grant 不等于 SSO 授权。
- ECC-116：核实公告、Admin feedback/stats、用户 feedback、metrics Handler/DS 与 tests；公告发布/外部通知、用户反馈、指标 API、结构化日志、metrics、audit trail 是不同能力，统计指标不等同完整 tracing。

**修正：**ECC-110–116 清理重复中文句号；本批 Handler、Logic、DS 和测试路径均已逐个从当前 Backend main 确认存在。A/B/C 结构与授权边界保持不变。

**结构检查：**7 个文件均有 A/B/C 三个独立提示词块；21 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未执行真实推送、位置访问、处罚/申诉生产操作、录音采集、外部 SSO、Webhook 触达或公告推送。

Backend owner 首轮复审现为 68/68 完成。全库累计首轮语义复审进度：114/133。其余 19 个案例属于 Flutter/Admin/geo_regions/erlang_migrate/erlang_pay/imboy-textguard owner 范围，仍待复审。


## 第十八批（Flutter ECC-117、118、124 与 Admin ECC-119–123）首轮复审记录（2026-12-12）

已完成 Flutter ECC-090–124 中 ECC-117、118、124（3 案），以及 Admin ECC-102–123 中 ECC-119–123（5 案），本批共 8/8。对照 Flutter main `f83e9f6b67a14004877ed8d6a1ed1cc729a64c3d` 与 Admin main `2a2da5d26b5be9b51297441ff29e68c3ed1e9d3d`。

**逐案核验与修正：**
- ECC-117：核实 push_notification_service、message_notifications、notification_provider、jpush_flutter_binding 与 push token lifecycle/notification/JPush/deep-link tests；Token 生命周期、账号/设备归属、DND、敏感 payload、provider accepted 与设备 delivered 分开验证；深链重新鉴权。
- ECC-118：核实 account_local_data_service/inventory/ownership/files、personal_history_key_service、native/web personal history sync 与 account deletion/personal history tests；位置授权、举报、账号注销、本地缓存清理、临时导出和加密历史备份/恢复是不同生命周期，必须按 inventory/ownership 判断可见/导出/删除/恢复边界，不假定服务端持有所有数据。
- ECC-119：发现原提示词把 `src/modules/reports` 误当作举报/申诉业务模块。当前 Admin module_map 中它只声明 report-panel extension contract/registry；唯一由 CI 确认的相关业务页面测试为 `src/pages/moments/MomentReportPage.test.tsx`。已将真实锚点与“未知的审核队列/申诉页面必须重新从路由/API 定位”写入 A/B/C，缺测试登记覆盖缺口。
- ECC-120：核实公告、反馈、Analytics 页面测试和 ops_governance feedback pure functions tests；清理重复句号。公告外部触达、反馈处理、聚合指标、审计日志分开治理。
- ECC-121：核实 plugin_management、enterprise_apps、enterprise_access、SSOConfigPage 与插件/应用合同、secret one-time、preset、SSO 页面测试；清理重复句号。MCP grant、插件权限、企业 SSO 和应用凭据生命周期分别审计。
- ECC-122：核实 ai_agent public.ts 导出 AiAgentListPage/AiRolesPage/KnowledgeConfigPage/OnboardingConfigPage；当前确认 API public contract test，但未确认页面级专测。已将该测试缺口写入 A/B/C，禁止把 API client tests 当成模型输出质量验收。
- ECC-123：核实 customer_service public/API public、platformSessions/provisioning tests、seatApiClient、seatAuthStore/SeatTokenVault、seatAuthGuard、qrLoginSession、seatSseProtocol 与 SeatWorkbench tests。Admin provisioning 和 Seat runtime 身份隔离；SeatTokenVault 仅内存保存；QR session_token 一次性、非 JWT，仅允许在 status/subscribe 查询合同路径；seat chunk 不得引入 Admin Router/client/Cookie。
- ECC-124：核实 FeatureScope、AppFeatureRegistry、AppManifestService、ScopedPreferenceWriter、RuntimeFeatureRecovery。FeatureScope key = normalized endpoint + uid + productFeatureManifestHash；epoch 防旧请求覆盖；manifest hash/schema/compiled feature 集合必须匹配；灰度 rollout 与编译能力分层。

**文案修正：**ECC-117/118/120/121 清理重复中文句号；ECC-119/122/123/124 补充实际模块边界、测试资产、Seat 安全和 feature scope 事实。

**结构检查：**8 个文件均保留 A/B/C 三个独立提示词块；24 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符。未触发真实推送、账号注销、真实位置/导出、处罚申诉、外部 SSO、坐席真实二维码登录或生产 feature rollout。

全库首轮 owner 语义复审已完成：133/133。Backend 68/68、Flutter 28/28、Admin 20/20、geo_regions 9/9、erlang_migrate 1/1、erlang_pay 2/2、imboy-textguard 5/5。


## 第十九批（geo_regions ECC-004、046–050）首轮复审记录（2026-12-12）

已完成 geo_regions owner 剩余 ECC-004、046–050（6/6）。对照 geo_regions 当前 main 的 SDK public API、GeoRegionsRepository、load contracts、data manifest、source-lock、readiness、release tooling、PROTOCOL/CONSUMER_CONTRACT 与 Flutter host adapter。

**逐案核验与修正：**
- ECC-004：将架构定位校准到真实 public entrypoint `lib/geo_regions.dart`、Selection/Names/Revision、load repository/contracts、BundledLoader、schemas、manifest、source-lock、candidate 数据层；明确 memory_store 是测试/原型实现，host store/verifier/loader 由宿主注入。SDK 代码、数据成熟度和发布状态分开判断。
- ECC-046：纠正正式数据与候选数据路径，正式层是 `data/manifest.json` / `geo-regions-seed`，候选层是 `datasets/csc-candidate/`；没有批准的具体国家/locale 目标不得自行选国家、下载、导入或发布。
- ECC-047：纠正 GeoCacheKey 语义为 datasetId/kind/countryCode/locale/revision/sha256；补充实际 pipeline/concurrency/update/unavailable/revision/hash tests，以及 manifest 完整校验、generation token、原子 updateTo 语义。
- ECC-048：明确根 LICENSE BSD-3-Clause 只适用于 SDK 代码，不代表数据许可；逐资源核对 source-lock 与上游许可；当前仓根未发现 NOTICE，不得虚构统一 NOTICE 清单。
- ECC-049：核实 `config/readiness.json` 为 productionSdkExpected=true、stage=production-sdk-implemented；README 同称 Phase 1 complete，但 PRD 仍写 production SDK pending，PROTOCOL/data manifest 将正式数据集定义为 research-seed，`tool/package_release.py` 说明产出 research-seed ZIP。已将准入矛盾写入 A/B/C：readiness flag、SDK 可编译与数据 production-ready/可发布不是同一结论。
- ECC-050：纠正接入文档为 `docs/IMBOY_INTEGRATION.md`，并明确其 2026-11-13 历史快照、Phase 2 设计，不是当前 Flutter 实现证据。当前 Flutter host adapter 为 `lib/service/geo_regions/geo_regions_host.dart`，包含 local preview 与 Android Geo QA 门禁；不能将 preview/QA 误报为生产 SDK 已全面接入。账号缓存隔离与业务 Selection 持久化由 Flutter 宿主负责。

**结构检查：**6 个文件均保留 A/B/C 三个独立提示词块；18 个入口 Worktree 编号/档位匹配；六种证据状态齐备；无填写型占位符。未导入数据、修改 source-lock、发布 SDK/数据、下载许可不明数据或修改 Flutter/Backend 源仓。

**累计进度重新对账：**根据 README 七仓归属表与各 owner 批次记录，Backend 68/68、Flutter 28/28、Admin 20/20、geo_regions 9/9，共 125/133；erlang_migrate 0/1、erlang_pay 0/2、imboy-textguard 0/5，剩余 8 个案例。此前 README 的 122/133 与 owner 汇总不一致，现以逐仓归属核算结果纠正；不把未完成的三个基础设施仓案例提前计入。


## 第二十批（erlang_migrate、erlang_pay、imboy-textguard ECC-126–133）首轮复审记录（2026-12-12）

已完成最后 8 个基础设施仓案例：erlang_migrate ECC-126（1/1）、erlang_pay ECC-127–128（2/2）、imboy-textguard ECC-129–133（5/5）。至此七仓 133 个案例均完成首轮 owner 语义复审。

**逐案核验与修正：**
- ECC-126（erlang_migrate）：核实 facade/source/driver/PG/MySQL/SQLite、各驱动 EUnit、SQLite real-DB integration、PG/MySQL Docker integration 与 OTP 27/29 CI。补充 MySQL DDL 隐式提交导致多语句文件中途失败不能整体回滚；SQLite global:set_lock 仅同 node 互斥、不提供跨 VM 分布式锁；Strict mode 首次启用可能回填旧版本，strict_bootstrap=fail 可拒绝猜测；dirty=true 阻止后续迁移，force/2 是人工恢复入口。
- ECC-127（erlang_pay）：核实 capabilities/0 + supports/2 显式能力门、Alipay App、WeChat Pay v3 JSAPI/Native、Stripe PaymentIntent；金额最小货币单位整数与 ISO 4217 exponent；出站 HTTPS/TLS/hostname 验证。README 0.3.0 明确尚未真实沙箱联调，不能将 EUnit/gate PASS 说成真实支付验收。
- ECC-128（erlang_pay）：补充验签只证明来源/报文真实性；订单匹配、金额/币种核对、幂等和入账由调用方负责；Stripe refund 必须有稳定 idempotency key，Webhook timestamp tolerance 防重放。禁止真实支付/退款/生产 Webhook。
- ECC-129（TextGuard）：核实 Rust engine/normalization/provenance/matcher/policy/model；README 明确本地候选、尚未完成产品验收。Unicode provenance 保留原文 byte range；literal/alias/gap/regex/exceptions 语义不同，最终 action 不由 severity 覆盖。
- ECC-130（TextGuard）：核实 HTTP/gRPC 共用 CheckCore 与 admission/worker/queue/budget、管理 API 和 check token 分离、secret file/TLS/observability；区分 in-process contract tests 与真实二进制并发/隐私/nginx TLS acceptance。
- ECC-131（TextGuard）：核实 ACTIVE manifest 权威指针、孤儿包不自动激活、ETag + If-Match CAS、staging/fsync/atomic rename；manifest rename 后目录 fsync 失败属于 post-commit durability unknown；fault-injection 仅测试构建启用。
- ECC-132（TextGuard）：核实 52 条人工编写 default review seed 与 8,851 条来源复审候选；二者均不是已验证的 40,000 条生产词库。补充 source-lock/NOTICE/COUNTS/provenance/licenses 对账；review 命中不等于自动封禁；ACTIVE 损坏时不得静默回退 seed。
- ECC-133（TextGuard × Backend）：核实 Backend moderation business/shadow/transport/HTTP/gRPC/grpcbox/publisher 消费链。明确 TextGuard 尚未完成产品验收，部署文档不是生产通过证据；没有另行授权不得部署、发布规则、切流、回滚或对真实用户执行处罚。

**结构检查：**8 个文件均保留 A/B/C 三个独立提示词块；24 个入口 Worktree 编号/档位匹配；六种证据状态齐备；未发现填写型占位符或重复中文句号。未运行生产数据库迁移、真实支付/退款、真实 Webhook、TextGuard 生产部署、规则发布、切流或真实用户处罚。

**最终 owner 对账：**
- Backend 68/68
- Flutter 28/28
- Admin 20/20
- geo_regions 9/9
- erlang_migrate 1/1
- erlang_pay 2/2
- imboy-textguard 5/5

全库首轮 owner 语义复审：133/133。此状态表示案例内容、当前代码锚点、合同和测试资产已逐案审阅并校准；不表示 399 个提示词入口都已执行，也不表示七仓全部运行测试、生产验收、部署或商业发布均已通过。最终全量交叉引用、Worktree/Skills/链接和 PR CI 门禁仍须单独完成。


## 第二十一批（133 案例 / 399 入口全量结构复核）记录（2026-12-12）

在 133 个 owner 案例语义复审完成后，对 `docs/prompts/ECC-001.md` 至 `ECC-133.md` 逐文件执行全量结构扫描。

**全量结果：**
- 133/133 文件均可读取，README 导航链接 133/133。
- 399/399 独立 text 提示词块：每案恰有 A/B/C 三块。
- 399/399 入口的 ECC-NNN-A/B/C 标识、专属 `.worktrees/ECC-NNN-A|B|C` 路径和 `ecc/ECC-NNN-A|B|C` 分支名逐一匹配。
- 133/133 C 档均含 C1/C2/C3 模式。
- 133/133 文件均包含 PASS、FAIL、BLOCKED、NOT RUN、NOT VERIFIED、NOT APPLICABLE 六种证据状态。
- 未发现 `[填写]`、`[待填写]`、TODO/TBD 类用户填写占位符。
- 全量扫描发现 33 个早期案例文件存在重复中文句号，已逐案修正；再次扫描未发现重复句号。
- 全库 owner 汇总为 Backend 68/68、Flutter 28/28、Admin 20/20、geo_regions 9/9、erlang_migrate 1/1、erlang_pay 2/2、imboy-textguard 5/5。

**链接与 CI 边界：**
- README 的 133 个 ECC 导航目标均可读取。
- Backend 当前存在 `docs/documentation-system/scripts/check-doc-links.py`，默认扫描 docs/ 下已跟踪 Markdown；它不是 Docs Site workflow 已执行的证据。
- Markdown lint/lychee 尚未接入 Docs Site workflow；因此本轮不宣称全部 Markdown 相对链接通过自动 CI 检查。
- 本轮未在真实仓库工作树运行本地 link checker、rebar3、cargo、Flutter/Bun 测试或部署验收。

**PR 状态：**继续使用原 PR #267 / `docs/ecc-case-library-complete`，不新建 PR，不合并，不 force push，不部署。结构审计完成不等于 CI 已通过；以 GitHub 最新 checks 为最终门禁依据。

## 进度

| 指标 | 当前 | 目标 |
|---|---:|---:|
| 独立 ECC 文件 | 133 | 133 |
| 独立 A/B/C 提示词入口 | 399 | 399 |
| 完成编号 | 001–133 | 001–133 |
| A 档原始主任务语义优先级约束 | 133/133 | 133/133 |
| A/B/C 结构与 C1/C2/C3 独立验收合同 | 133/133 | 133/133 |
| C 档测试专属边界（不改生产实现） | 133/133 | 133/133 |
| B 档独立复审边界（不重做 A 新功能） | 133/133 | 133/133 |
| Skill 来源名/上游路径核验 | 首轮完成（1 个别名已校准） | 全部有效 |
| C 档独立测试边界语义复审 | 133/133（首轮） | 133/133 |
| 逐案代码路径、测试命令与业务语义复审 | 133/133（首轮） | 133/133 |
