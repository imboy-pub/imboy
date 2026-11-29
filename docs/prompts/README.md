# IMBoy ECC Prompt Library

IMBoy 的 ECC 可复制提示词统一索引。每个仓库维护自己的案例文件，所有案例编号全局唯一。ECC-001–072 是基础工程案例；ECC-073–125 是 IMBoy 产品功能场景；ECC-126–133 是三个独立基础设施仓库的工程/集成场景。每个功能场景提供 A 新增功能、B 优化现有功能（含新模型复审旧 AI 代码）、C 测试现有功能三个独立提示词。执行时复制单个代码块即可。当前共 133 个案例、255 个可复制提示词代码块，其中 61 个场景各提供 A/B/C 三种工作模式。

## 七仓案例

| 仓库 | 案例编号 | 数量 | 文件 |
|---|---|---:|---|
| Backend | ECC-001、ECC-005–022、ECC-043–045、ECC-051–089、ECC-110–116 | 68 | [ECC_USE_CASES.zh-CN.md](./ECC_USE_CASES.zh-CN.md) |
| Flutter | ECC-002、ECC-023–034、ECC-090–101、ECC-117–118、ECC-124 | 28 | [Flutter 案例库](https://github.com/imboy-pub/imboy-flutter/blob/main/docs/prompts/ECC_USE_CASES.zh-CN.md) |
| Admin | ECC-003、ECC-035–042、ECC-102–107、ECC-119–123 | 20 | [Admin 案例库](https://github.com/imboy-pub/imboy-admin-frontend/blob/main/docs/prompts/ECC_USE_CASES.zh-CN.md) |
| geo_regions | ECC-004、ECC-046–050、ECC-108–109、ECC-125 | 9 | [geo_regions 案例库](https://github.com/imboy-pub/geo_regions/blob/main/docs/prompts/ECC_USE_CASES.zh-CN.md) |\n| erlang_migrate | ECC-126 | 1 | [erlang_migrate 案例库](https://github.com/imboy-pub/erlang_migrate/blob/main/docs/prompts/ECC_USE_CASES.zh-CN.md) |\n| erlang_pay | ECC-127–128 | 2 | [erlang_pay 案例库](https://github.com/imboy-pub/erlang_pay/blob/main/docs/prompts/ECC_USE_CASES.zh-CN.md) |\n| imboy-textguard | ECC-129–133 | 5 | [imboy-textguard 案例库](https://github.com/imboy-pub/imboy-textguard/blob/main/docs/prompts/ECC_USE_CASES.zh-CN.md) |
| **合计** | **ECC-001–ECC-133** | **133** | |

## 四仓契约边界

- Backend 是 REST/WS 提供方，Flutter App 与 Admin 分别是消费端；API/WS 契约以 Backend 当前真源及各消费端实现为准。
- geo_regions 是独立 Dart/Flutter 地区数据 SDK，当前由 Flutter 消费；地区协议以 geo_regions 的 `docs/PROTOCOL.md`、`docs/CONSUMER_CONTRACT.md` 为准，不把它当作 REST/WS 服务。
- TSID/EntityId 一致性只覆盖 Backend、Flutter、Admin 三端；geo_regions 的 country/region ID 与 pathIds 是独立稳定标识。
- 四个 IMBoy 产品仓提示词中的代码路径和测试文件是当前定位锚点，不是封闭清单；每次执行都必须重新核对目标仓 HEAD、工作树和实际代码。

## 三个独立基础设施仓边界\n\n- erlang_migrate 是独立 Erlang/OTP 数据库迁移库，负责迁移执行、dirty 状态、驱动锁和版本历史；它不是 Backend 的业务模块，PostgreSQL/MySQL/SQLite 的事务和锁保证必须按驱动分别判断。\n- erlang_pay 是独立 Erlang 支付网关库，提供 Alipay/WeChat Pay/Stripe 网关交互；验签不等于订单匹配或入账，订单状态、幂等和 POSTABLE 仍由调用方负责。\n- imboy-textguard 是独立 Rust 文本检测服务；Backend 是消费方和业务审核决策方。检测结果、规则包发布、人工复核和生产切流是不同责任边界。\n- 三个基础设施仓各自维护案例正文；跨仓集成案例 ECC-133 只作为 TextGuard 的消费端集成指导，不意味着允许在一个仓库 PR 中修改其他仓库。\n\n## 如何使用

1. 在 Codex 中打开对应仓库。
2. 打开本仓库的 docs/prompts/ECC_USE_CASES.zh-CN.md。
3. 复制目标案例完整代码块（包含 $skill-name 行）。
4. 粘贴到 Codex 会话并执行。
5. 新功能选 A，优化/新模型复审旧 AI 代码选 B，独立验证现有行为选 C；可先执行 B 建立基线，再执行 C 证明改进。
6. 核对实际命令、退出码、测试证据和未执行项。

## 统一维护规则

- 案例编号由本索引统一登记；新增案例必须先分配未使用编号。
- 每个案例内的 A/B/C 提示词必须各自独立可复制，不依赖此前执行过的提示词。
- 新模型复审旧 AI 代码时，先限定功能切片、重建实际行为并建立基线；不得为了展示模型差异而全仓重写。
- Skill 名称以 ECC 官方仓库 skills/<name>/SKILL.md 的目录名为准。
- 项目自己的 AGENTS.md、CLAUDE.md、架构约束、测试合同和安全规则优先于 ECC 通用建议。
- 提示词不是质量证明；真实代码、测试和 CI 证据才是验收依据。
- 跨仓提示词必须区分 REST/WS 契约与 geo_regions SDK 数据契约；不得因四仓共用索引而假定四仓两两直接依赖。
- 不将一次性任务状态、会话恢复材料、运行日志、真实凭据或用户数据写入本案例库。
- 后端主仓负责编号登记和跨仓索引；各仓只维护本仓案例正文，避免重复副本。

## ECC 上游

- [ECC GitHub](https://github.com/affaan-m/ECC)
- [ECC Skills](https://github.com/affaan-m/ECC/tree/main/skills)
- [Codex Plugin 安装说明](https://github.com/affaan-m/ECC/blob/main/.codex-plugin/README.md)


## 执行时间与闲时任务安排

每个案例正文标题下方标注单次执行预算。原工程案例标注一个预计分钟数；新增业务场景分别标注 A（新增功能）、B（优化现有功能）、C（测试现有功能）的预算，三者是互斥选择，不是相加时间。

- **少于 30 分钟**：适合日常交互、只读盘点或单点验证。
- **30 分钟及以上**：建议放入 ZCODE 闲时任务；优先选择单一仓库、边界明确的案例。
- **90 分钟及以上**：建议设置阶段检查点；如需跨仓、设备、数据库或外部服务，先确认环境可用。
- 预算包含读取项目规则、分析代码、必要实施和相关验证；不包含排队等待、人工决策、环境安装及外部服务不可用造成的阻塞。
- 预算是调度参考，不是交付承诺。必须如实报告 PASS/FAIL/BLOCKED/NOT RUN，不得为赶时间缩减测试或伪造完成。

时间估算基于当前七仓代码规模、架构边界、提示词任务范围和现有测试入口；首次运行或仓库状态变化后应重新校准。
