# scripts/AGENTS.md — Script tooling rules

本文件约束 scripts/ 下的所有脚本和配置。仓库级产品、架构、编码与测试规则仍以根目录 AGENTS.md 为准。

## 目录归属

| 目录 | 允许内容 |
|---|---|
| ops/ | 部署、备份恢复、DB 运维、诊断、定时任务、生产验证、受控迁移 |
| dev/ | 本地开发环境、开发数据、mock 服务、开发者辅助工具 |
| checks/ | 可复用的静态检查、架构/契约/安全/卫生/发布配置门禁 |
| ci/ | CI 专用编排和 workflow glue；通用检查不得重复实现 |
| release/ | 发布、交付包、版本、SBOM、发布证据 |
| lib/ | 被其他脚本 source/import 的内部共享实现，不作为 CLI |
| registry/ | 脚本资产登记、schema 和治理元数据 |
| archive/ | 已停用/历史复现工具，不得被默认流程调用 |

Smoke、benchmark 和业务验收不属于生产脚本，分别放在仓库根目录 test/smoke/、test/bench/ 和 test/acceptance/。禁止新增 scripts/smoke/、scripts/bench/、scripts/test/。

## 根目录白名单

scripts/ 根目录仅允许：
- 少量稳定、文档化的公开入口（部署、控制、备份恢复、开发初始化等）。
- README.md、必要环境模板及过渡期兼容 wrapper。
- 不允许一次性探针、专项验收、基准、临时迁移或内部 helper。

新增根目录入口必须同步：
1. 更新根目录 AGENTS 约束中的 allowlist；
2. 更新 registry；
3. 在 PR 中说明为何不能归入子目录或复用既有入口；
4. 增加入口级测试或可复现的验证步骤。

## 编写规则

- 优先复用既有入口和 lib/，禁止复制粘贴相同实现。
- Shell 必须显式处理错误、引用路径变量、支持从任意当前工作目录启动（或明确声明只允许仓库根目录运行）。
- Python 必须使用稳定的模块/脚本路径解析，不依赖调用者当前目录；临时文件和 fixture 不得写入仓库外的不可控位置。
- Erlang/escript 必须说明 OTP 前置条件、依赖加载方式和退出码语义。
- 不得在脚本中写入默认生产凭据、真实 token 或可用密码；凭据必须来自受控环境变量/secret store。
- 变更性运维工具必须有 dry-run/确认机制（如适用）、备份/恢复说明和明确风险提示。

## 迁移、归档与删除

- 移动文件时同步更新 Makefile、include/*.mk、GitHub Actions、Docker/Compose、deploy、cron、文档、内部相对路径和 registry。
- 对公开路径保留薄 wrapper，直至调用方完成迁移；wrapper 不得包含第二份业务实现。
- 未被静态引用不等于无用。人工 runbook、发布演练、数据库维护和历史验收工具须核查后才可归档/删除。
- 归档资产必须在 registry 标记生命周期和原因，且默认执行链不得引用。
- 删除必须在 PR 提供证据、替代方案和恢复路径。

## 验收要求

- 路径残留扫描：活跃配置和文档无失效旧路径。
- Registry：所有脚本均有登记，登记路径均存在，根目录 allowlist 通过。
- Shell：对变更文件执行 bash -n（仅限 Bash 脚本）及适用 lint。
- Python：对变更文件执行语法/静态检查及相关测试。
- Erlang：对变更模块执行编译/格式检查和适用 EUnit。
- git diff --check 通过。
- 生产数据库、生产服务和真实凭据相关脚本只做静态验证，除非另有明确授权。
- PR 必须区分 PASS、FAIL、NOT RUN；不得将未执行验证描述为通过。
