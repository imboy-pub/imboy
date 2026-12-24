> [imboy.pub 根目录](../AGENTS.md) > **imboy（Erlang/OTP 后端）**

# Imboy - AI 上下文文档 / AI Context Document

> **最后更新 / Last updated**: 2026-11-06 CST | **版本**: 1.0.0-alpha.84（版本号以 `VERSION` 文件为准，更新本文时同步）
> **架构**: 单应用 4 层架构 Handler -> Logic -> DS -> Repo | **语言**: Erlang/OTP 28+ + PostgreSQL 18+
> **术语与概念**: 正式术语见 `docs/glossary.md`；核心业务概念见 `docs/concepts/`；三端 API 对齐见 `docs/api-contracts/three-platform-alignment.md`
> 双语文档规则见根级 [CLAUDE.md](../CLAUDE.md#双语文档规则--bilingual-documentation-rule-mandatory)

---

## 产品定位 / Product Positioning

IMBoy 的核心定位：**用户真正拥有数据、用户关系和运营权的 IM + 社群平台**——开放、可私有化部署，不做单纯聊天工具，也不一开始做超级 App。

核心对象层级 / 路线图方向（而非 IM → Feed → 算法推荐 → 广告平台）：

```
User → Conversation → Group → Channel → Bot/Service → 可选公域
```

| 层级 | 对象 | 关系模型 | 当前状态 |
|------|------|---------|---------|
| **L1 身份根** | User | 统一身份，TSID 主键，多设备 | ✅ 完善 |
| **L2 私域通信** | Conversation (C2C) | 端到端加密，好友关系驱动 | ✅ 完善 |
| **L3 社群** | Group | 成员角色 6 级，公开/私有群 | ✅ 完善 |
| **L4 订阅分发** | Channel | 公开/私有/付费，纯订阅制 | ✅ 完善 |
| **L5 可编程平台** | Bot/Service | Webhook 推送，OAuth 授权 | ⚠️ 消息通道就绪，生态缺失 |
| **L6 公域内容** | — | 刻意不做 Feed 推荐、算法分发 | ❌ 不在路线图 |

### 核心设计原则

1. **私域优先**：第一优先级是 Contact/Friend/Conversation 的私域关系，其次 Group Member，最后 Channel 的 Follow/Subscribe。
2. **订阅制，不做算法推荐**：Channel 服务于"用户主动订阅"，不做公域信息流/算法推荐引擎、广告平台、超级 App 式功能堆砌。
3. **用户拥有数据**：所有数据存储在用户自己的 PostgreSQL 中，不依赖中心化服务。
4. **E2EE 是基础设施**：Olm 协议全套，服务端不解密，仅路由存储。
5. **Bot 是开放生态**：Bot 通过 GitOps 插件市场分发，用户自托管，走 Webhook 推送。

### 账号类型语义（权威）

| 值 | 常量 | 说明 |
|----|------|------|
| `0` | `human` | 普通人类用户 |
| `1` | `agent` | 平台 AI 助手（绑定 `ai_agent` 表，LLM 驱动） |
| `2` | `system_bot` | 频道 incoming webhook bot（`channel_webhook_ds` 创建，非开发者 Bot） |
| `3` | `bot` | 开发者服务 Bot（`bot` 表，Webhook 驱动的第三方服务） |

**Agent 与 Bot 分离**：Agent（`account_type=1`）是平台自带的 AI 助手，走 LLM 调用链路；Bot（`account_type=3`）是开发者注册的第三方服务，走 Webhook 推送。判定 Bot 须同时检查 `account_type=3` 且 `bot` 表存在该 user_id 行。

### Organization 定位（权威裁决，2026-10-12）

**organization 是业务对象（business object），不是租户（tenant）。** 授权与隔离边界是部署实例；org 只承载寻址与业务归属（`enterprise_*` 域表的 `organization_id` 是业务归属外键，不是授权边界）。`enterprise` 前缀是「企业集成域」命名空间（对接外部系统的能力面），与 organization 不是同层概念，**不要互改命名**。OA 免登（`enterprise_oa_sso_*`）已按此改造：application_key 实例内全局唯一、发现/签发/兑换不依赖 org、身份映射可选（缺省回退 `user_id`）。规范性全文：`docs/architecture/2026-10-12-organization-positioning-amendment.md`（含术语澄清 §2 与迁移计划 §5）。历史文档中的「SaaS 租户/租户边界」表述一律按此裁决重新解读。

---

## 构建系统规则 / Build System Rules

- **禁止修改 `erlang.mk`**（vendored / Do NOT modify）。自定义逻辑只能在 `Makefile` 中实现。
- `IMBOYENV=local make run` 按 Makefile 回落链解析配置源：`config/sys.<IMBOYENV>.config` → `config/sys.config` → `config/sys.config.example`（仓内跟踪的模板只有 example；前两者为运行时生成/可选覆盖，不入 Git），再复制为 `config/sys.runtime.config`。
- release 以 `config/sys.runtime.config` 为 sys_config（relx.config 钉定）；`IMBOY_*` 环境变量运行时优先级最高。

---

## 技术栈

| 层级 | 技术 |
|------|------|
| 语言 | Erlang/OTP 28+ |
| Web 框架 | Cowboy 2.10 (HTTP/WS) |
| 数据库 | PostgreSQL 18+ (pg_jieba, postgis, timescaledb, pgcrypto) |
| 缓存 | depcache (Erlang 内存缓存) — **IMBoy 核心禁止引入 Redis** |
| 连接池 | epgsql + pooler |
| 日志 | lager |

### ⛔ 项目级约束：全栈不引入 Redis

**IMBoy 核心、LiveKit 和其他业务服务不得依赖 Redis。仅可选 Uptrace 自托管允许使用其专用 Redis，必须限制在追踪内部网络。** 缓存用进程内 depcache，跨节点共享状态用 PostgreSQL（`DELETE ... RETURNING` 天然原子），进程发现用 `syn`。已按此清除（2026-08-02）：`imboy_redis` / `imboy_rtc_redis` 容器、LiveKit 的 `redis:` 配置段、`imboy_egress` 录制服务、`redis_options` 配置键与 `imboy_env:override_redis/0`。

引申影响，提新方案前先看：
- **LiveKit 只能单节点**（`redis:` 段仅多节点分布式路由需要）。横向扩展须**应用层按房间分片**：`/api/v1/rtc/room/join` 按 `consistent_hash(room_name)` 返回独立 LiveKit 节点的 `ws_url`，同房间参与者必落同一节点 → 节点间无需通信。
- **LiveKit Egress 房间录制不可用**：egress 与 livekit-server 之间只有 Redis 一条总线，无替代传输。该功能三端本就从未接线，删除零损失；要恢复须先解除本约束。

---

## 4 层架构

调用链：`Handler → Logic → DS → Repo → PostgreSQL`，横向 `Lib` 层提供基础设施。

> 数量随开发漂移，以 `find src/<dir> -maxdepth 1 -name '*.erl' | wc -l` 为准（下表 2026-11-28 实测刷新）。

| 层级 | 目录 | 数量 | 职责 | 文档 |
|------|------|------|------|------|
| Handler (API+ADM) | `src/api/` + `src/adm/` | 135+45=180 个 | HTTP/WS 入口、参数验证 | [api](./src/api/CLAUDE.md) / [adm](./src/adm/CLAUDE.md) |
| Logic | `src/logic/` | 230 个 | 业务逻辑 | [logic](./src/logic/CLAUDE.md) |
| DS | `src/ds/` | 154 个 | 数据服务、缓存封装 | [ds](./src/ds/CLAUDE.md) |
| Repo | `src/repo/` | 189 个 | SQL/PostgreSQL 访问 | [repo](./src/repo/CLAUDE.md) |
| Lib | `src/lib/` | 117 个 | 基础库 (elib_pg, elib_async, elib_retry…) | [lib](./src/lib/CLAUDE.md) |

---

## 按功能快查

| 功能 | Handler | Logic | DS | Repo |
|------|---------|-------|-----|------|
| 用户管理 | `user_handler` | `user_logic` | `user_ds` | `user_repo` |
| 认证授权 | `passport_handler` | `passport_logic` | `auth_ds` | `token_ds` |
| 好友管理 | `friend_handler` | `friend_logic` | `friend_ds` | `friend_repo` |
| 群组管理 | `group_handler` | `group_logic` | `group_ds` | `group_repo` |
| 消息处理 | `msg_handler` | `msg_c2c_logic` | `message_ds` | `msg_c2c_repo` |
| WebSocket | `websocket_handler` | `websocket_logic` | `websocket_ds` | - |
| E2EE | `e2ee_handler` | `e2ee_logic` | - | `user_device_repo` |
| 免打扰(DND) | -（待建） | -（待建） | `user_dnd_rule_ds` | `user_dnd_rule_repo` |
| 群组发现 | `group_discovery_handler` | `group_discovery_logic` | `fts_group_ds` | `fts_group_repo` |
| 频道发现 | `channel_discovery_handler` | `channel_discovery_logic` | - | - |
| Agent 发现 | `ai_agent_handler` | `ai_agent_logic` | `ai_agent_ds` | `ai_agent_repo` |
| Agent 对话 | - | `ai_agent_reply` | - | - |
| Bot 管理 | `bot_handler` | `bot_logic` | `bot_ds` | `bot_repo` |
| Bot Webhook | - | `bot_webhook_logic` | - | - |
| Bot 管理后台 | `adm_bot_handler` | `bot_logic`（admin_set_status） | `bot_ds` | `bot_repo` |

---

## 运行命令速查

```bash
make compile                          # 编译
IMBOYENV=local make run               # 本地运行
IMBOYENV=local make run HTTP_PORT=9800
IMBOYENV=local make rel               # 构建发布
make eunit                            # 原生 erlang.mk 单 VM EUnit（t=模块 可定向）
make eunit-local                      # 隔离 HTTP 端口/PG 中继的单 VM 包装器（别名 eunit-legacy）
make eunit-full                       # 并行质量全量（需供给质量门控上下文，不静默降级）
erl -noshell -eval "eunit:test([user_repo_tests],[verbose])" -s init stop
make dialyze                          # 类型检查
make ctl ARGS="node status"           # CLI 工具
make ctl ARGS="smoke all"             # 冒烟测试
make ctl ARGS="db ping"
make ctl ARGS="plugin list"
_rel/imboy/bin/imboy remote_console   # 远程调试 shell
lm()                                  # 热加载（在 shell 中）
config_ds:local_reload()              # 重新加载配置
observer_cli:start()                  # 节点监控
```

CLI 环境变量：`IMBOY_CTL_NODE`, `IMBOY_CTL_COOKIE`, `IMBOY_CTL_TIMEOUT`；代码生成模板：

```bash
make new t=imboy.rest_handler n=demo_handler
make new t=imboy.logic n=demo_logic
make new t=imboy.repository n=demo_repo
make new t=imboy.ds n=demo_ds
```

---

## 编码规范速查

| 规范 | 要点 |
|------|------|
| **UTF-8** | 中文字符串加 `/utf8` 后缀：`<<"操作成功"/utf8>>` |
| **错误码** | `?ERR_OK`, `?ERR_USER_NOT_FOUND` 等宏，include `error_code.hrl` |
| **数据库** | 所有 SQL 必须通过 `elib_pg` 模块，参数化查询防注入 |
| **模块命名前缀** | `elib_` 仅用于**通用、可独立复用的基础库**（如 `elib_pg`、`elib_dt`、`elib_cnv`）；领域业务模块（如 `group_member_transfer`）**禁止**使用 `elib_` 前缀，放入 `src/lib/` 时保留原有语义命名 |

关键文件：`include/error_code.hrl`（错误码），`include/imboy_const.hrl`（常量），`src/imboy_router.erl`（路由），`priv/migrations/*.sql`（迁移）

---

## 测试策略

- 框架：EUnit；Mock：meck；超时：30s；环境标记：`application:set_env(imboy, env, test)`
- 目录：`test/api/`(50+)、`test/repo/`(40+)、`test/lib/`(30+)、`test/logic/`(20+)、`test/ds/`(10+)
- 覆盖率目标：见根级 [CLAUDE.md](../CLAUDE.md#测试策略--testing-strategy)

---

## 关键特性

**消息 QoS 投递**：消息先落存储（staging → msg_c2c/msg_s2c，离线是存储常态而非"重试失败后转存"）；在线设备按类型节奏推送重试（真值见 `src/lib/elib_retry_config.erl`：C2C `[0,3s]`、C2G `[0]`、S2C `[0,1.5s,...]`）；CLIENT_ACK 按设备送达标记（`msg_delivery` 表），全部活跃设备确认后清理主行，离线设备重连仍可拉取。

**消息永久存储（conv_seq 游标）**：配置 `{msg_archive_enabled, true}`（默认 false）。严格顺序以 `conv_seq` 为准，不用 `msg_id`/`TSID`。conv_key 格式：C2C=`"c2c:{min_uid}:{max_uid}"`，C2G=`"c2g:{group_id}"`。相关模块：`msg_archive_repo`, `msg_archive_ds`, `msg_store_worker`。

**Token 刷新**：WS 连接时 token 过期仍响应成功 → 发 S2C 要求 8s 内刷新 → 失败则强制下线。

**E2EE**：C2C=Olm（X3DH+Double Ratchet，per-device fan-out）、C2G=Megolm（room key 经 Olm 包裹分发），密文走 PFv3 认证信封（vodozemac 0.8.x）；legacy RSA-OAEP+AES-GCM 仅保留历史密文解密（decrypt-only），不再产生新密文。服务端不解密 `ciphertext`，仅路由存储（`scripts/checks/security/check_server_zero_crypto.sh` CI 守护）。API：`/api/v1/e2ee/*`、`/api/v1/e2ee/olm/*`（详见 `docs/reference/e2ee-protocol-specification.md`）。

**分布式**：基于 Erlang/OTP 分布式，`syn` 库进程注册发现，跨节点消息投递。

**缓存**：depcache 内存缓存，缓存键格式 `{Table, Id}`；`IMBOY_*` 环境变量运行时覆盖。

---

## FAQ（精选）

- **调试 WS**：`http://coolaf.com/tool/chattest`；Token：`token_ds:encrypt_token(Uid)`
- **DB 连接池**：`pooler:status()`（热加载 `lm()`、重载配置 `config_ds:local_reload()` 见上方命令块）
- **添加新端点**：`src/api/` 建 handler → `imboy_router.erl` 加路由 → `src/logic/` 建 logic → 写测试

---

## 相关文档

- 架构：[docs/architecture/overview.md](./docs/architecture/overview.md)
- 数据库访问：[docs/architecture/database-access.md](./docs/architecture/database-access.md)
- DDD 充血模型落地现状：[docs/archive/architecture/ddd-rich-model-status.md](./docs/archive/architecture/ddd-rich-model-status.md)
- WebSocket API：[docs/reference/websocket-api-2.md](./docs/reference/websocket-api-2.md)（协议契约速查：[docs/reference/ws-protocol-contract.md](./docs/reference/ws-protocol-contract.md)）
- UTF-8 规范：[docs/reference/utf8-encoding.md](./docs/reference/utf8-encoding.md)
- 错误码：[docs/reference/error-codes.md](./docs/reference/error-codes.md)
- TSID 规范：[docs/reference/tsid-field-convention.md](./docs/reference/tsid-field-convention.md)
- API 格式：[docs/reference/api-format.md](./docs/reference/api-format.md)
- /api/v1/* 端点总目录：[docs/reference/rest-api-v1-catalog.md](./docs/reference/rest-api-v1-catalog.md)

## 工程交付边界 / Engineering delivery boundaries

部署配置以 [deploy/README.md](./deploy/README.md) 和[本地开发指南](./docs/guides/operations/deployment/local-development.md) 为准。Compose 服务名是脚本与配置的引用合同，不随意改名；Helm 后端单副本限制及适用边界以 [Helm 手册](./docs/guides/operations/deployment/helm.md) 为准。

代码优先复用，保持简洁，避免无需求抽象、重复实现、调试残留和假通过。优先更新权威文档，完成总结放对话，不为每次测试或讨论生成报告。临时日志、截图、覆盖率、缓存、数据和调试脚本默认不提交；必要的脱敏 fixtures、回归测试、生成物、验收证据按项目要求保留。禁止提交秘密或真实用户数据。

开发阶段定向验证，最终集成候选统一执行适用全量检查；不跳过强制门禁，证据失效必须重验。测试/文档可选不代表免验证。仅在任务授权 commit 时提交，push/合并/部署另按授权；一次提交是完整可评审可回滚的功能或 fix，捆绑必要测试/迁移/文档，独立 docs/test/refactor 可单独提交。不按每步或每个小测试提交。审查 diff、明确路径/块暂存、审查最终暂存区，禁止盲目 git add . 或 -A。保护既有 WIP，多 agent 由主集成者控制共享分支提交，不绕过 hooks/CI。

Keep code simple and reuse existing capabilities. Update authoritative docs; summarize in conversation instead of creating routine reports. Exclude temporary artifacts, but retain required sanitized fixtures, regression tests, generated deliverables and acceptance evidence. Never commit secrets or real user data. Use focused validation during development and applicable full gates on the final integration candidate; revalidate stale evidence. Commit only when authorized, with one reviewable, reversible logical change; review explicit staging and preserve existing WIP. The integrator controls shared-branch commits. Do not bypass hooks or CI.

### Erlang 验证节奏 / Erlang validation cadence

- 规划/勘察默认静态取证，必要时定向验证，不默认跑全量 EUnit。实现步骤验证受影响模块与直接调用方；最终集成候选由主集成者统一跑适用全量，子 agent 不分别跑全量。
- 当前仓库使用 Makefile/erlang.mk（无根级 rebar.config）。定向入口：`IMBOYENV=local make eunit t=user_repo_tests`（按实际影响替换模块）；单个导出测试生成器可用 `t=模块:函数`，先确认函数导出。`make eunit-local t=<模块>` 也是现有入口。这些入口仍可能编译并启动应用/数据库，不等于纯函数轻量 runner。
- 纯函数测试先核查 setup 无共享状态；涉及 BEAM 注册名、ETS、meck、应用环境或数据库的测试按共享资源分组串行。未经证明独立隔离，不并发运行多个 make/BEAM 或多 agent 测试；独立 VM 仍不隔离共享数据库和构建目录。
- 最终入口沿用现有 CI/专项门约定（如 `scripts/ci/eunit_owned_pg.sh` / `IMBOYENV=local make eunit-local EUNIT_USE_RELAY=0`，或供给质量门控上下文后的 `make eunit-full`），按现有 CI/专项门补足其排除套件及环境前置；`make eunit` 是 erlang.mk 原生单 VM 入口，不作为全部验收的替代。依赖、OTP、共享基础设施变化、影响无法界定或强制门禁需扩大验证时说明理由；失败修复或候选变化使证据失效时必要重跑，不设绝对一次上限。

Plan with static evidence and focused tests; validate affected modules and direct callers per step. The integrator runs applicable full EUnit and required specialized gates for the final candidate. Explain broader validation for dependency, OTP or shared-infrastructure changes and unknown impact; rerun when evidence becomes stale. Serialize shared BEAM/ETS/meck/database tests unless isolation is proven.


---

## Scripts and test assets governance (mandatory for humans and AI agents)

This section is normative. When it conflicts with an old path mentioned in a historical plan or evidence record, preserve the historical record but use the current layout for all new work.

### Directory ownership

- `scripts/` root is an entrypoint layer, not a dumping ground. Only the allowlisted public entrypoints and the two temporary compatibility symlinks (`scripts/smoke`, `scripts/test`) may live directly below it. Do not add new root files without updating this rule and the registry in the same change.
- `scripts/ops/`: production and operator tools (database, migration, backup, storage, diagnostics, scheduled jobs, workers, post-release verification). Production post-release checks belong here, not in local smoke tests.
- `scripts/dev/`: local development setup, dependencies, plugins, mock services, onboarding and seed data.
- `scripts/checks/`: deterministic repository, architecture, contract, security, compliance and release checks. Checks must be safe to run in CI and must not mutate production resources.
- `scripts/ci/`: CI-only orchestration and adapters. Reusable assertions belong in `scripts/checks/` or tests, not in workflow-specific wrappers.
- `scripts/lib/`: internal implementation libraries. They are not public commands and must not be invoked directly by users.
- `scripts/release/`: release preparation, delivery packaging, SBOM, evidence and release validation.
- `scripts/archive/`: retired historical tools only. Archived tools must not be referenced by Makefile, CI, deployment, installation, release or scheduled default flows.
- `test/smoke/`: fast, repeatable local or test-environment smoke checks.
- `test/bench/`: manually invoked performance benchmarks and experiments. Do not mix benchmark runners with EUnit performance regression tests.
- `test/acceptance/`: business acceptance, integration and end-to-end runners, grouped by domain.
- `test/scripts/imboy/`: migrated tests and fixtures that formerly lived under `scripts/test/`. Existing repository-wide script tests remain under `test/scripts/`; keep the two groups distinct by subject, not by creating another top-level test root.
- `test/performance/`: automated performance regression tests (for example EUnit modules). `test/stress/`: concurrency and stress suites. `test/fixtures/`: reusable synthetic fixtures only.

### Placement and lifecycle rules

1. Before adding a script, identify its owner, user, lifecycle, execution environment and whether it mutates data. Prefer an existing Make target, EUnit or Common Test over another wrapper script.
2. Choose the directory by responsibility, not by extension or implementation language. A production verifier is an ops tool; a smoke test is a test; a benchmark is a benchmark; a static rule is a check.
3. Every maintained script/fixture in the managed inventory roots must have a unique `scripts/registry/INVENTORY.yml` entry with purpose and concrete caller/document evidence. Update the registry in the same change as a move, add or delete.
4. Keep scripts independent of the caller's current working directory. Resolve repository-relative paths from the script's own location; quote paths and preserve macOS Bash 3.2 compatibility for scripts used on macOS.
5. Do not merge scripts solely because their names or languages are similar. Merge only when behavior, safety boundary, lifecycle and callers are proven equivalent; preserve the old contract or provide an explicit migration.
6. Do not delete a one-off, migration, DBA or acceptance tool merely because CI does not call it. Confirm lifecycle completion, documentation references, external/operator use and a safe replacement. Record the deletion rationale in the PR.
7. For every move, update Makefile, `include/*.mk`, CI, deployment, Docker/Compose/Helm, cron, scripts that call it, active docs and registry. Historical plans/evidence keep their original paths and are not rewritten to manufacture current evidence.
8. Compatibility symlinks are temporary migration aids only. Do not add new references to `scripts/smoke`, `scripts/test` or root `bench`; update callers to `test/smoke`, `test/scripts/imboy` and `test/bench`. Remove aliases only after a repository-wide caller audit.
9. Never place secrets, real user data, production receipts or generated logs in the repository. Destructive operations must fail closed, require explicit target identity and confirmation, and have safe dry-run behavior.
10. Keep documentation concise: `scripts/README.md` is the operations/tool navigation; `test/README.md` is the test navigation and authoring guide. Detailed runbooks belong under `docs/guides/` and should not be duplicated in these indexes.

### Required checks for script changes

- Run `python3 scripts/check_scripts_registry.py`.
- Run the directly affected tests and script self-tests; run syntax/lint checks appropriate to each language.
- Inspect all path references and test invocation from repository root and from an unrelated working directory.
- For installation/deployment changes, retain the platform-specific checks (including macOS Bash 3.2 where applicable); never substitute a syntax-only check for the actual supported flow.
- Do not claim a gate passed unless its command completed successfully on the exact candidate commit. Preserve failing CI evidence and fix the cause before marking the PR ready.
