# test/AGENTS.md — Test asset rules

本文件约束仓库根目录 test/。仓库级工程约束以根目录 AGENTS.md 为准。

## 目录归属

| 目录 | 定义 | 典型执行方式 |
|---|---|---|
| scripts/ | 测试脚本自身的单元/回归测试、测试 harness | 被测试框架或开发命令调用 |
| smoke/ | 快速运行时检查，验证关键链路可用 | 开发/集成环境快速执行 |
| bench/ | 显式运行的性能基准、容量测量、性能实验 | 手工或专门性能流水线执行 |
| acceptance/ | 业务验收、跨模块集成、E2E | 专项验收命令/受控环境 |
| performance/ | 测试框架发现的性能回归 suite（如 EUnit） | make eunit 或专项测试目标 |
| stress/ | 并发、长时间运行、耐久性和压力测试 | 专用压力环境 |
| fixtures/ | 跨 suite 共享的静态测试数据 | 由测试读取，不作为独立入口 |

专属 fixture 优先与其 suite 放在一起；只有多个 suite 确实共享时才放入 fixtures/。不得为了目录整齐而复制大型数据集。

## Smoke 与生产验证边界

- Smoke 验证开发/集成环境的最小关键路径，不应依赖生产凭据或对生产数据执行写操作。
- 需要真实生产 TOKEN、生产网络或变更性操作的发布后检查归入 scripts/ops/verify/，不是 test/smoke/。
- Smoke 必须标明环境前置、凭据来源、是否只读、超时和清理行为。
- Smoke 聚合器只负责编排，不重复实现业务请求。

## Benchmark 与性能回归边界

- bench/ 存放手工/专项性能运行器和实验，不由普通 EUnit 默认自动执行。
- performance/ 存放测试框架发现的性能回归测试，必须遵守普通测试的隔离、超时和清理规则。
- stress/ 用于并发、耐久性和压力测试；不得把短基准误归为 stress。
- 每个 benchmark 必须记录 workload、数据规模、环境/硬件、预热、重复次数、统计口径和可比较限制。
- 不得将一次本地 benchmark 结果宣传为生产容量或百万连接实测证据。

## 组织和安全规则

- Acceptance 按业务域组织，不按脚本语言或创建日期组织。
- 每个 suite 应有单一入口和 README/注释说明运行条件、数据准备、清理方式、预期结果。
- 测试不得依赖隐式生产配置、硬编码密码或共享开发者数据。
- 需要数据库的测试必须明确 schema/fixture 所有权、隔离策略和清理范围。
- 共享 PostgreSQL、BEAM 全局状态、ETS、meck、固定端口和构建目录未证明隔离时，测试必须串行执行。
- 测试失败必须保留日志和可复现命令；不得通过跳过断言或放宽预期来让迁移通过。

## 路径迁移要求

- 移动测试文件必须更新 Makefile、Erlang.mk 测试发现、CI workflow、Python import、escript 路径、fixture 相对路径和文档。
- 保持测试模块名与运行入口稳定；若路径变化影响工具发现，必须提供显式配置或兼容 wrapper。
- 迁移完成后不得保留第二套 scripts/test/、scripts/smoke/ 或 scripts/bench/。
- Registry 若登记测试脚本，应引用其新路径；测试 fixture 不应冒充可执行脚本资产。

## 必须报告的验证

- 变更 suite 的发现数量和实际运行数量。
- 新旧入口映射和路径残留扫描结果。
- Shell/Python/Erlang 语法与编译结果。
- 相关 EUnit、smoke、acceptance 和 bench 的执行结果。
- 数据库/生产依赖的测试是否因环境不可用而 NOT RUN。
