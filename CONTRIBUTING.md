# 贡献指南 / Contributing to IMBoy

感谢你对 IMBoy 的兴趣！本文档定义参与本项目的标准流程。

> IMBoy 是一个 workspace，包含三个独立可发布的子项目。贡献时请先确定你的改动属于哪一个：
>
> - **后端** `imboy/` — Erlang/OTP + Cowboy + PostgreSQL
> - **客户端** `imboyapp/` — Flutter（Android / iOS）
> - **管理后台** `imboy-admin-frontend/` — React + Vite + Bun

---

## 贡献者协议 / Contributor Agreement

向本项目提交代码（Pull Request、Patch 或任何形式的代码贡献），即表示你已阅读并同意以下协议：
By submitting code to this project (Pull Request, patch, or any form of contribution), you confirm that you have read and agree to the following:

### DCO（开发者起源证书）/ Developer Certificate of Origin

本项目采用 [DCO（Developer Certificate of Origin）](https://developercertificate.org/) 作为贡献者协议，不使用 CLA（Contributor License Agreement）。
This project uses the [DCO (Developer Certificate of Origin)](https://developercertificate.org/) as its contributor agreement. No CLA (Contributor License Agreement) is required.

**每个 commit 必须附带 DCO sign-off，否则 PR 将被 CI 自动拒绝。**
**Every commit must include a DCO sign-off, otherwise the PR will be automatically rejected by CI.**

```bash
# 提交时自动添加 Signed-off-by / Add sign-off automatically when committing
git commit -s -m "feat(backend): your message"

# 忘记签名时补签最后一次提交 / Sign the last commit retroactively
git commit -s --amend --no-edit

# 批量补签 PR 中所有 commit（N 为 commit 数量）/ Bulk sign all commits in the PR
git rebase HEAD~N --signoff
```

sign-off 会在 commit message 末尾自动追加一行：
The sign-off appends the following line to the commit message:

```
Signed-off-by: Your Name <your@email.example>
```

这表示你确认：你有权提交此代码，并同意以 [BSL 1.1](./LICENSE) 授权给本项目。
This confirms: you have the right to submit this code, and you agree to license it to this project under [BSL 1.1](./LICENSE).

> **CI 强制执行**：`.github/workflows/backend-ci.yml` 中的 `dco-check` job 会检查 PR 中的每一个 commit。
> **CI enforcement**: The `dco-check` job in `.github/workflows/backend-ci.yml` checks every commit in the PR.

---

## 行为准则

请先阅读 [CODE_OF_CONDUCT.md](./CODE_OF_CONDUCT.md)。参与本项目即表示同意遵守其中条款。

---

## 开始之前 / Before You Start

### 我应该在哪讨论？

| 情况 | 去哪里 |
|------|--------|
| 发现了 bug | GitHub Issue，选 **Bug Report** 模板 |
| 想做一个新功能 | **先开 Issue 讨论**，选 **Feature Request** 模板 |
| 使用问题 / 部署失败 | GitHub Issue，选 **Question** 模板 |
| 安全漏洞 | **不要开公开 Issue**。见 [SECURITY.md](./SECURITY.md) |
| 文档改进 | 直接 PR 即可 |

### 不接受的贡献

- 纯粹的代码风格调整（缩进、换行、引号）—— 除非配合有实质性改动
- 一次性把多个无关改动塞到一个 PR
- 引入未经讨论的大型依赖
- 破坏现有 API 兼容性而没有 ADR 讨论

---

## 开发环境

### 前置依赖

容器化开发由 `bash scripts/dev_setup.sh` 检查 Docker / Compose 并启动。
需要调试后端源码时使用 `--infra-only`，另行准备下列 Erlang / Make 依赖；
详细配置见[本地开发指南](./docs/guides/operations/deployment/local-development.md)。

- Erlang/OTP **28+**
- PostgreSQL **18+**（含扩展 `pg_jieba`、`postgis`、`timescaledb`、`pgcrypto`、`pg_trgm`）
- Flutter **3.24+**（客户端）
- Bun **1.0+**（管理后台）

### 快速开始

```bash
# 后端
cd imboy && make compile && IMBOYENV=local make eunit

# 客户端
cd imboyapp && flutter pub get && flutter test

# 管理后台
cd imboy-admin-frontend && bun install && bun run test
```

详细开发说明见各子项目 `README.md` 与 `CLAUDE.md`。

### 后端测试流程（imboy）

框架：EUnit（mock 用 meck）。数据库类用例需要真 PG 连接配置——给 EUnit VM 注入 `-config`（`EUNIT_ERL_OPTS`）这一步已由 `make eunit-local` 封装，**不要手工拼参**：

```bash
IMBOYENV=local make eunit                    # 全量（IMBOYENV=local 下自动等价 eunit-local）
IMBOYENV=local make eunit t=elib_uri_tests   # 单模块（含 DB 用例同走 eunit-local 路径）
make eunit-local                             # 显式入口：-config 注入 + PG 中继 + 私有端口
EUNIT_CONFIG=config/sys make eunit-local     # CI 同款口径（无 sys.local.config 的环境）
```

要点：

- `make eunit-local` 默认读 `config/sys.local`（`EUNIT_CONFIG` 可覆盖），自动替换 PG/HTTP 端口并起 `test/common/pg_relay.py` 中继（`EUNIT_USE_RELAY=0` 直连）
- 本地 `imboy_v1` schema 必须已迁移到最新，否则 app 启动 `{out_of_order, ...}`、全套件被取消
- TSID核心套件操纵BEAM全局Runtime，须独立执行`make eunit-local t=elib_tsid`；不要把全量通过当作隔离专项通过。旧guard/bootstrap套件已随V10删除，实际排除集合以Makefile为准。
- REST 黑盒：`make rest-api-test`（runner 自持隔离 scratch DB，凭证只来自环境变量）
- E2EE 全套验证：`make e2ee-verify`；覆盖率目标见根 `CLAUDE.md`（Repo 80% / Logic 70% / Handler 60%）

### 后端常用命令速查

完整命令参考（自动生成，真源 `Makefile`）见 [docs/reference/make-commands.md](./docs/reference/make-commands.md)；环境变量见 [docs/reference/env-vars.md](./docs/reference/env-vars.md)。

| 命令 | 用途 |
|------|------|
| `make compile` | 编译 |
| `IMBOYENV=local make run` | 本地启动（自动加载 `config/sys.local.config`） |
| `IMBOYENV=local make eunit [t=<模块>]` | 测试 |
| `make dialyze-check` | Dialyzer 递减基线门（基线外新增即红） |
| `make format` / `make format-check` | erlfmt 写入 / 检查 |
| `make security-gate` | 零密码学守护 + 模块边界 + 纵切架构三重门禁 |
| `make contract-check` | 跨仓契约预检（改契约面时必跑） |
| `make ctl ARGS="node status"` | 节点 CLI |

---

## 分支模型 / Branching

采用简化的 **GitHub Flow**：

```
main                    <- 受保护，只接受 PR 合入
  ↑
  feat/your-feature     <- 功能开发
  fix/bug-description   <- bug 修复
  docs/xxx              <- 文档
  refactor/xxx          <- 重构
  chore/xxx             <- 杂项（依赖升级等）
```

**发版分支**：`release/1.0.0` 在发版冻结期间创建，只接受 backport。

---

## 远程仓与推送规范（双 remote 双推）

三仓均配置多个远程仓。**gitee（origin）为主托管，github 为 GitHub Actions 门禁所在**——两处都必须推送，缺一不可（原因见下）。本节适用于有直推权限的 maintainer / 内部开发者；Fork 贡献者走 GitHub PR 即可（PR 事件同样触发门禁）。

### 现状（2026-08-22 实查 `git remote -v`）

| 仓 | `origin`（主托管） | `github`（Actions 门禁） | 其他 remote |
|----|--------------------|--------------------------|-------------|
| imboy | `git@gitee.com:imboy-pub/imboy.git` | `git@github.com:imboy-pub/imboy.git` | `gitee` → `git@gitee.com:leeyi/imboy.git`（个人 remote）；`gitcode` → `git@gitcode.com:imboy/imboy.git` |
| imboyapp | `https://gitee.com/imboy-pub/imboy-flutter.git` | `git@github.com:imboy-pub/imboy-flutter.git` | `gitcode` → `git@gitcode.com:imboy/imboy-flutter.git` |
| imboyadmin | `git@gitee.com:imboy-pub/imboy-admin-frontend.git` | `git@github.com:imboy-pub/imboy-admin-frontend.git` | `gitcode` → `git@gitcode.com:imboy/imboy-admin-frontend.git` |

> gitcode 与个人名下 remote 不在强制推送规范内，按需手动推。

### 为什么必须双推

**GitHub Actions 只在 github.com 的事件（push / pull_request / tag）上触发**，gitee 不运行 GitHub Actions。当前三仓在 github 侧的门禁与流水线：

| 仓 | github 上的 workflow |
|----|----------------------|
| imboy | `backend-ci.yml`、`contract-gate.yml`（API/枚举/EntityId 契约门）、`quality.yml`、`docs.yml`、`codemap.yml`、`sbom-diff.yml`、`release.yml`（tag 触发发布链） |
| imboyapp | `contract.yml`（错误码契约门）、`ci.yml`、`integration_test.yml`、`quality.yml` |
| imboyadmin | `admin-e2e.yml`、`ci.yml`、`quality.yml` |

**只推 gitee 不推 github = 门禁空转**：契约门（`contract-gate.yml` / `contract.yml`）不会执行，非法漂移无人拦截——等于门禁不存在；tag 漏推 github 则 `release.yml` 发布链不触发。

### 标准化命令（供你本人执行；remote 配置属个人资产，本文档只给命令不代执行）

**方案 A（推荐）：origin 配双 pushurl，一条 `git push` 双达**

```bash
# 以 imboy 仓为例（其余两仓按下表 URL 替换）：
git remote set-url --add --push origin git@gitee.com:imboy-pub/imboy.git
git remote set-url --add --push origin git@github.com:imboy-pub/imboy.git

# 验证（应看到 origin 有两条 push 记录）：
git remote -v
```

> 注意：第一条 `set-url --add --push` 的语义是**替换**（origin 无显式 pushurl 时默认继承 fetch URL，首次设置即覆盖该继承），第二条才是**追加**。两条都执行后 `git push` 一次推两处。
>
> URL 对照：imboyapp 的 gitee 侧为 `https://gitee.com/imboy-pub/imboy-flutter.git`；imboyadmin 的 gitee 侧为 `git@gitee.com:imboy-pub/imboy-admin-frontend.git`；github 侧三仓均为 `git@github.com:imboy-pub/<仓名>.git`。

- 优点：漏推 github 从机制上不可能——这正是要根治的风险。
- 缺点：一处失败时 git 整体非零退出但另一处可能已成功，需看输出分辨；临时只想推一处时需显式 `git push git@github.com:... <branch>`。

**方案 B：保持显式双 remote（三仓 `github` remote 已配好，零配置改动）**

```bash
git push origin && git push github        # 分支
git push origin vX.Y.Z && git push github vX.Y.Z   # tag（release.yml 只认 github 侧 tag）
```

- 优点：零配置改动、失败定位清晰。
- 缺点：全靠人记，漏推 github 无任何告警——恰是本规范要消除的风险。

**推荐**：日常用方案 A 兜底防漏推；一次性补推 / 单侧推送用方案 B 语法。

---

## 提交规范 / Commit Message

采用 [Conventional Commits 1.0](https://www.conventionalcommits.org/zh-hans/v1.0.0/)：

```
<type>(<scope>): <subject>

<body>

<footer>
```

### type

| type | 含义 |
|------|------|
| `feat` | 新功能 |
| `fix` | bug 修复 |
| `docs` | 文档 |
| `refactor` | 重构（无功能变化） |
| `perf` | 性能优化 |
| `test` | 测试 |
| `chore` | 构建、依赖、杂项 |
| `ci` | CI/CD 配置 |
| `revert` | 回滚 |

### scope（可选）

用于标注影响的子项目或模块：

```
feat(backend/msg): 支持批量撤回
fix(app/chat): 修复会话滚动错位
docs(deploy): 补充 Sentry DSN 注入说明
chore(admin/deps): 升级 React 到 19.1
```

### 示例

```
feat(backend/e2ee): 支持社交恢复流程

在 e2ee_logic 中新增 social_recovery_init/2 与 social_recovery_complete/3，
允许用户通过预先指定的 3 位联系人恢复加密密钥。

Closes #123
Refs ADR 2026-04-01-social-recovery
```

### 提交签名（DCO）/ Commit Sign-off (DCO)

每个 commit 必须附带 `Signed-off-by` 行，详见顶部"[贡献者协议](#贡献者协议--contributor-agreement)"章节。
Every commit must include a `Signed-off-by` line. See the "[Contributor Agreement](#贡献者协议--contributor-agreement)" section at the top.

```bash
git commit -s -m "feat(backend): ..."
```

---

## Pull Request 流程

### 1. Fork → 本地开发

```bash
git clone https://github.com/YOUR_USERNAME/imboy.git
cd imboy
git checkout -b feat/your-feature
```

### 2. 开发前自检

- [ ] 我知道改动会影响的子项目
- [ ] 我已阅读对应子项目的 `CLAUDE.md`
- [ ] 大改动已在 Issue 中讨论并获得 maintainer 同意

### 3. 开发中

- 遵循现有代码风格（后端：`erlfmt`，pre-commit 由 lefthook 强制 `erlfmt --check`，`make format` 可写入；前端：`prettier` + `eslint`；Flutter：`dart format`）
- 为新功能添加测试，目标覆盖率 **≥ 80%**
- 保持 commit 粒度清晰，不要一个 commit 塞十件事

### 4. 提交前检查

| 子项目 | 命令 |
|--------|------|
| 后端 | `make format-check && make compile && IMBOYENV=local make eunit && make dialyze-check && make security-gate` |
| 客户端 | `flutter analyze && flutter test` |
| 管理后台 | `bun run lint && bun run test && bun run build` |

后端 PR 检查清单：

- [ ] `make format-check` 通过（erlfmt）
- [ ] `IMBOYENV=local make eunit` 全绿；涉及 DB 用例的单跑用 `make eunit-local t=<模块>`
- [ ] `make dialyze-check` 无基线外新增告警
- [ ] `make security-gate` 通过（服务端零密码学 / Handler→Logic→DS→Repo 边界 / 纵切架构）
- [ ] 改动跨仓契约面（错误码 / 路由 / DB 枚举 / EntityId）→ `make contract-regen` 已跑且 `make contract-check` 通过（见下方「契约变更 SOP」）
- [ ] 新增迁移文件 → `make migrations-check` 通过（up-down 成对）
- [ ] 改动 ecron 定时作业 → `make cron-check` 通过
- [ ] 每个 commit 已 `git commit -s` 附 DCO 签名

### 5. 创建 PR

- 使用仓库 `.github/PULL_REQUEST_TEMPLATE.md` 模板
- 标题用 Conventional Commits 格式
- 描述中必须包含：
  - **Why**：为什么做这个改动
  - **What**：改了什么
  - **How to verify**：审阅者如何验证
  - **Breaking changes**（如有）
- 关联相关 Issue：`Closes #123`

### 6. 审阅 / Review

- 所有 PR 需要至少 **1 位 maintainer 同意**
- CI 必须全绿
- 合并方式：**Squash and merge**（保持主干历史清爽）

---

## 契约变更 SOP（跨仓契约，必读）

三仓之间共享的契约——错误码、API 端点、DB 枚举值域、EntityId/TSID 类型——实行**单一真源（Source of Truth）治理**，配套 CI 硬门禁。任何跨仓契约面改动（改错误码、加路由、扩枚举值域）前必读本节。

### 铁律：真源永远在后端

| 契约面 | 真源（imboy 仓） | 客户端镜像 |
|--------|------------------|------------|
| 错误码 | `include/error_code.hrl` | imboyapp `lib/config/error_code.dart`（生成物，入仓） |
| API 端点 | `src/imboy_router.erl`（可执行路由实况） | `.contract/api_contract.json` 产物 + `api/openapi.yaml`（手工文档） |
| DB 枚举值域 | `priv/migrations/*.up.sql` 的 `CHECK` 约束 | imboyadmin `src/types/billing.ts` 类型注释 / imboyapp 钱包注释 |
| EntityId/TSID | canonical：JSON 传输层 integer（TSID 64-bit） | admin 网络层 `safeParseBigIntJson` + `EntityId` 类型 |

**任何"以 Flutter 为准还是以 Admin 为准"的争论一律非法**——客户端只是真源的镜像，不存在反向"先改客户端再让后端追认"。手改客户端生成物绕过门禁同样非法。

### 合法变更流程（两步跨仓提交）

> 三仓是三个独立 git 仓，"同一 PR 内同时改后端真源 + Flutter 生成物"结构性不可行
> （PR 只存在于单仓）。因此合法变更固定拆成**两步跨仓提交**，顺序不可颠倒。

**第 1 步 —— imboy 仓（真源 + 契约产物，同一 PR）**

```bash
cd imboy
# 1. 修改真源：include/error_code.hrl / src/imboy_router.erl / priv/migrations（新枚举约束需在 scripts/checks/contracts/contract_gate.py 的 ENUM_SOURCES 登记）
# 2. 一行重生成全部契约物：
make contract-regen
#    ① 重新导出 .contract/api_contract.json（确定性输出：内容不变则文件不变）
#    ② 若并排存在 ../imboyapp，顺带重生成 imboyapp/lib/config/error_code.dart
#    （并排仓是本地布局假设；CI 与独立 clone 缺仓时该步 WARN 跳过，到 imboyapp 仓内自行生成）
# 3. 同一 PR 提交：真源改动 + .contract/api_contract.json
# 4. 本地预检（可选 ADMIN_DIR= / FLUTTER_DIR= 覆盖客户端仓路径）：
make contract-check
```

**第 2 步 —— imboyapp 仓（生成物，单独提交）**

```bash
cd imboyapp
dart run scripts/generate_error_code.dart        # 若第 1 步未在并排布局下顺带生成
git diff lib/config/error_code.dart              # 生成物 diff 可见可 review
# 提交 lib/config/error_code.dart（commit message 建议 chore(contract): regen error_code from hrl@<后端短 SHA>）
```

**为什么顺序不可颠倒**：CI（见下表）checkout 的是**远端 main/dev 快照**。imboyapp 的契约门禁会双仓 checkout 后端真源做逐字比对——若 Flutter 生成物先合入而后端真源 PR 尚未推送/合并，比对必然失败（红门禁）；若后端真源被回滚，Flutter 生成物就成了无源之水。固定顺序 = **后端真源先合并 → Flutter 生成物再提交**。

### 非法漂移 = 只改一端（这些 CI 会红）

| 漂移场景 | 红的 CI | 检查内容 |
|----------|---------|----------|
| 后端真源改了，`.contract/api_contract.json` 未同步提交 | imboy `.github/workflows/contract-gate.yml` | 重导出 vs 落仓产物 diff |
| admin / flutter 枚举与后端注册表不一致（多值、缺关键值） | imboy `.github/workflows/contract-gate.yml` | 双端枚举 diff（`scripts/checks/contracts/contract_gate.py check`） |
| EntityId 规则违规（ID 字段裸 `number` 等） | imboy `.github/workflows/contract-gate.yml` | EntityId/TSID 规则子集 |
| 后端 `.hrl` 改了，imboyapp 生成物未重生成 | imboyapp `.github/workflows/contract.yml` | 双仓 checkout 后 `dart run scripts/generate_error_code.dart --check` 逐字断言 |
| 手改 imboyapp 生成物（绕过生成器） | imboyapp `.github/workflows/contract.yml` | 同上（生成物与真源失配即红） |

**本地预检（push 前跑，别等 CI）**：

```bash
# imboy 仓：自检 + admin/flutter 枚举 diff + EntityId 规则（任一漂移非零退出）
make contract-check

# imboyapp 仓：生成物 vs .hrl 逐字校验
# 默认读跨仓相对路径 ../imboy/include/error_code.hrl；
# 独立 clone（无并排 imboy）时用 --source= 或环境变量 IMBOY_ERROR_CODE_HRL 指定
dart run scripts/generate_error_code.dart --check
```

### 错误码变更 SOP（与上同一逻辑）

```text
改 imboy/include/error_code.hrl
  → make contract-regen（imboy 仓内重生成 api_contract.json + 顺带 imboyapp error_code.dart）
  → imboy 仓提交真源 + api_contract.json（第 1 步 PR）
  → imboyapp 仓提交 lib/config/error_code.dart（第 2 步）
  → 双仓 contract 门禁绿
```

新增错误码必须走 `?ERR_XXX` 宏定义（不用裸数字），并注意 `contract_gate.py` 会按错误码段位（每 100 一段）做摘要入契约物。

### EntityId / TSID canonical 约定

- **canonical**：常规业务TSID保持JSON **integer**；已有显式string的Admin/专用端点遵循自身合同，不为文档统一而改协议。`server_ts`为毫秒number；完整边界见[TSID字段规范](docs/reference/tsid-field-convention.md)。
- **V10生成**：静态Namespace独立游标；同实体入口共用，跨域同值合法，引用/缓存须带Domain。无持久化不保证同毫秒重启、跨重启回拨或同NodeId多实例唯一；生产实体禁用动态register与无参generate。
- **admin 侧**：网络层经 `safeParseBigIntJson` 转 string，TS 类型一律 `EntityId`；ID 字段（`id`、`user_id`、`wallet_id`、`plan_id`、`tenant_id`、`subscription_id`、`group_id`、`channel_id` 等）**禁止裸 `number`**。
- **校验**：以上规则由 `scripts/checks/contracts/contract_gate.py` 的 EntityId 检查项承担（`make contract-check` 带 admin 目录时自动执行），违规逐条列出并非零退出。

### 当前已知漂移欠账（drift debt）

> 已全部清零（2026-08-23）：`contract_gate.py` 所有枚举 binding 均为 `exact` 模式，
> 无 `drift_debt` 标记。历史欠账的处理记录：

| 原欠账 | 处理结果（2026-08-23） |
|------|------------------------|
| `payment_tx_status=5`（退款中） | ✅ admin 注释/`TX_STATUS_LABELS`/`TX_STATUS_VARIANTS`/筛选下拉已补 5，binding 转回 exact |
| `wallet_tx_type=4` 语义缺失 | ✅ 代码考古：后端无 `tx_type => 4` 写入路径，定为「保留（未使用）」并双端登记，binding 转 exact |
| `wallet_tx_type=2` 语义错误（隐匿欠账） | ✅ 修正：双端曾写「2=充值退款」，代码实写证明 2=频道订单支付（消费扣减、负数出账，`payment_wallet_gateway.erl:61`）、3=订单退款（`:111`）；admin/flutter/docs 三处已同步纠正 |
| `wallet_status=2` 语义缺失 | ✅ 代码考古：仅 status=1 在用（freeze/unfreeze 守卫），0=冻结（语义预留）、2=保留（未使用），admin 注释补齐，binding 转 exact |
| `openapi.yaml` 与 router 漂移（573 vs 494，95/16 端点差异） | ⏳ 仍为 informational（不阻塞，`make contract-check` 打印）；后续增量补齐或建立豁免清单 |

---

## 代码规范速查

### 后端（Erlang）

见 [docs/CONVENTIONS.md](./docs/CONVENTIONS.md)：

- UTF-8 字符串必须带 `/utf8` 后缀
- 错误码使用 `?ERR_XXX` 宏，不用裸数字
- 所有数据库操作必须走 `elib_pg` 模块
- TSID 是唯一 ID 标准，不再用 HashID / BIGSERIAL
- 层级边界严格：`Handler → Logic → DS → Repo`，禁止跨层直连

### 客户端（Flutter）

- 状态管理统一 Riverpod（不再接受 GetX 新代码）
- 遵循 `imboyapp/DESIGN.md` 的 iOS 原生感风格
- 测试命名：`describe behavior, not implementation`

### 管理后台（React）

- 使用 `DataTablePagination` 组件，不允许自定义分页
- 默认 `size = 10`，搜索/筛选/切页时 `page` 必须重置为 1
- 遵循 `imboy-admin-frontend/CLAUDE.md` 约定

---

## 许可协议 / License

本项目采用 [Business Source License 1.1（BSL 1.1）](./LICENSE)。这**不是**一个开源许可证：源码公开，但生产使用限于许可中 Additional Use Grant 允许的范围，四年后自动转为 MPL 2.0。

**贡献即表示你同意：**
- 你有权提交该代码
- 你的贡献以 BSL 1.1 授权给项目及其所有用户
- 你以 [DCO](https://developercertificate.org/) 形式确认以上两点

> BSL 1.1 要求许可方向所有接收者承诺：全部代码（含你的贡献）在 Change Date 自动转为 MPL 2.0 授权。该承诺已写入本项目的 `LICENSE`，DCO 即可满足，无需额外授权动作。
> 若维护者日后需要变更 Change License 或增加商业双授权，则需另行取得贡献者同意——**引入外部贡献之前，应先引入 CLA**。

---

## 发版流程（仅 maintainer）

1. 更新根 `VERSION` 文件
2. 更新根 `CHANGELOG.md`（`[Unreleased]` → 新版本）
3. 三端同步版本：imboy 仓 `VERSION` 文件与 `relx.config` 版本行（二者须一致；`Makefile` 经 `cat VERSION` 读取，release 打包版本以 `relx.config` 为准）/ `imboyapp/pubspec.yaml` / `imboy-admin-frontend/package.json`
4. 打 tag `vX.Y.Z` 并推送
5. CI 自动构建产物：`aab`、`ipa`、`docker image`、`source tarball`
6. 创建 GitHub Release 并附带产物

---

## 问题？

- 一般问题：GitHub Issue（Question 模板）
- 安全问题：`security@imboy.pub`
- 其他联系：见根 `README.md` 或官网

感谢你让 IMBoy 变得更好！

## 自动安全扫描

[Security Scan](./.github/workflows/security-scan.yml) 在推送到 `main` / `dev`、以这两个分支为目标的 PR，以及手动触发时运行。其他分支仅 push 不触发；开 PR 后会随 PR 更新扫描。扫描当前检出的完整工作区，不是只检查新增问题，也不扫描完整 Git 历史。

- Semgrep CE 使用 `p/security-audit`、`p/secrets`、`p/owasp-top-ten`；所有规则级别进入报告，`HIGH` / `CRITICAL` 及旧格式 `ERROR` 级发现使检查失败。Semgrep 规则级别不等同于 CVSS 高危评分。
- Trivy 显式启用 `vuln,misconfig,secret`，扫描依赖、受支持的配置及密钥；报告并阻断 `HIGH,CRITICAL`，包含开发依赖和暂无修复版本的漏洞。
- 两个扫描 job 独立运行；安装失败、规则/数据库下载错误、扫描器致命错误或报告上传失败都使检查失败。汇总检查名称固定为 `security-scan`。
- Trivy 扫描步骤固定 `exit-code: "0"`，仅分离扫描执行状态；发现不会在该步骤提前终止。`Verify Trivy report` 在非取消情况下检查扫描步骤确已成功，以及固定版本的 SARIF 结构、规则对应关系、严重性和位置。执行失败、报告缺失或未知/损坏格式以退出码 2 失败；独立 `Enforce Trivy findings` 再按 `FINDINGS_EXIT_CODE` 阻断发现。Semgrep 也先检查扫描步骤的真实 outcome，执行错误不能按正常发现处理。
- Semgrep 原始 SARIF 仅保留在本次 runner；严格对账后的上传版本与 Trivy SARIF 使用各自既有 category 上传到 **Security → Code scanning**，PR 分析也显示在对应检查中。原始 JSON/SARIF 可能包含源码或密钥片段，不上传普通 Actions artifact，也不提交进仓库。
- 每个扫描器另外生成字段白名单脱敏清单，以独立 Actions artifact 保留 14 天；名称包含 run ID 和 attempt。清单保留规则 ID、分类、严重性、文件/行号，依赖项另含包名、已安装版本和修复版本；记录扫描器版本、仓库、`GITHUB_SHA`、run ID/attempt。Semgrep 另保留 14 天的例外清单，含位置、当前源文件 SHA256、理由及同一运行身份。两类清单均不含原始 message、源码片段或密钥匹配内容，只在相应报告验证成功后上传；发现门禁失败仍可上传有效清单。
- 保留既有 Gitleaks、测试和质量门。使用普通 `pull_request`，不需要业务密钥或 Semgrep 账号，不运行应用安装/构建脚本。

Semgrep 的 `warn` / `warning` 级解析、规则匹配或超时诊断不单独阻断，但摘要会明确显示数量、类型和“部分文件或规则未完成分析”。其他级别（含未知级别）的诊断、报告无效或零文件扫描均失败。绿色只表示配置的门禁通过，不保证所有源码路径都被完整分析；不得把覆盖告警当成零问题。

### 接入与维护

工作流默认 `FINDINGS_EXIT_CODE: "1"`。存量发现也会让检查失败。若维护者明确选择观察期，可在评审后的变更中设为 `"0"`；仅发现问题不再阻断，扫描器执行/报告错误仍失败。这不自动提供“只拦新增”的基线能力，也不改变既有 Gitleaks 门。

首次运行后，在目标分支保护或 ruleset 中把 **`security-scan`** 加入必需检查，才会强制阻止失败 PR 合并；仅合入 YAML 不会修改仓库设置。先确认三项 job 实际执行及 SARIF 可见，再启用必需检查。若 Code scanning 上传被权限或仓库功能设置拒绝，应修正配置，不能以忽略错误代替成功。

Dependabot/fork 的普通 PR 可上传 SARIF。若 Dependabot authored 的 squash merge 使 `push` 运行只有只读 token，上传可能返回 403；由有权限维护者发起新的 `workflow_dispatch` 获取该提交的报告，并评估后续合并方式。不要为解决此问题改用 `pull_request_target` 执行 PR 代码或忽略上传错误。

外部 Actions 固定到完整提交 SHA，注释保留版本；既有 Dependabot 的 `github-actions` 更新继续适用。Semgrep/Trivy 引擎版本固定在 workflow 中，需要随升级验证。Semgrep Registry 规则和 Trivy 漏洞数据库随上游更新，因此即使代码不变，发现也可能变化。误报或例外应逐项记录理由并审阅，不用排除整个业务目录压低数量。

### 本仓覆盖边界

Semgrep CE 没有原生 Erlang 语义分析；本次使用适用的通用规则以及受支持的脚本、配置和前端语言规则，不能替代 Erlang 业务逻辑安全审查。Trivy 能识别 `docs-site/bun.lock`（包含开发依赖），但不能直接把 `Makefile` / `include/deps.mk` 的 erlang.mk Git 依赖图当作可扫描的 Erlang 锁文件；根 `rebar.lock` 为空。现有 SBOM diff 继续保留，生成 SBOM 不等于已完成所有 Erlang 依赖漏洞检查。Helm chart 含必填渲染参数，默认扫描可能 WARN 跳过；完整配置审查还需提供脱敏的渲染参数，不能把跳过当成通过。

参考：[Semgrep CE 语言](https://semgrep.dev/docs/semgrep-ce-languages)、[Trivy 依赖覆盖](https://trivy.dev/docs/latest/coverage/language/)、[Bun 开发依赖](https://trivy.dev/docs/latest/coverage/language/nodejs/)。

## Automated security scanning

[Security Scan](./.github/workflows/security-scan.yml) runs on pushes to `main` / `dev`, pull requests targeting either branch, and manual dispatch. A push to another branch alone does not trigger it; subsequent PR updates do. It scans the checked-out workspace, not only newly introduced findings or the entire Git history.

- Semgrep CE uses `p/security-audit`, `p/secrets`, and `p/owasp-top-ten`. All rule severities are reported; `HIGH` / `CRITICAL` and legacy `ERROR` findings fail the check. Semgrep rule severity is not a CVSS rating.
- Trivy explicitly enables `vuln,misconfig,secret` for dependencies, supported configurations, and secrets. It reports and blocks `HIGH,CRITICAL`, including development dependencies and vulnerabilities with no available fix.
- The scanners run independently. Installation, rule/database download, fatal scanner, and report-upload errors fail the workflow. The aggregate check has the stable name `security-scan`.
- The Trivy scan step uses `exit-code: "0"` solely to separate execution status from findings. Unless cancelled, `Verify Trivy report` checks that the scan actually succeeded and validates the pinned version, SARIF structure, rule mappings, severities, and locations. Execution failures and missing, malformed, or unknown reports fail with exit code 2; a separate `Enforce Trivy findings` step applies `FINDINGS_EXIT_CODE` to validated findings. Semgrep also checks the scan step's actual outcome before evaluating findings.
- Original Semgrep SARIF remains only on the current runner. Its strictly reconciled upload copy and Trivy SARIF go to **Security → Code scanning** under their existing categories, with PR analyses also appearing in PR checks. Raw JSON/SARIF may contain source or secret snippets and is never uploaded as an ordinary Actions artifact or committed.
- Each scanner produces a field-allowlisted inventory retained as a separate Actions artifact for 14 days, named with the run ID and attempt. It records rule IDs, categories, severities, locations and dependency versions, with scanner/repository/`GITHUB_SHA`/run provenance. A separate Semgrep exceptions inventory retains locations, current source SHA256, reasons and the same run identity for 14 days. Neither inventory includes raw messages, source snippets or secret matches. Only successfully validated inventories are uploaded; valid inventories remain available when the findings gate fails.
- Existing Gitleaks, tests, and quality gates remain in place. Ordinary `pull_request` events require no application secrets or Semgrep account, and no application install/build scripts are executed.

Semgrep `warn` / `warning` diagnostics for parsing, rule matching, or timeouts do not independently block, but the summary shows their counts/types and explicitly states that some files or rules were not fully analyzed. Other or unknown diagnostic levels, invalid reports, and zero scanned files fail. A green check means the configured gate passed, not that every source path was fully analyzed; coverage warnings are not zero findings.

### Rollout and maintenance

The default is `FINDINGS_EXIT_CODE: "1"`, so existing findings also fail the check. If maintainers explicitly choose an observation period, change it to `"0"` through a reviewed change. Findings then become report-only, but scanner/report errors still fail. This does not implement a new-findings-only baseline or relax existing Gitleaks gates.

After the first run, require **`security-scan`** in the target branch protection or ruleset to enforce merge blocking. Merging the YAML does not change repository settings. Verify that all three jobs run and SARIF reports are visible before requiring the check. Resolve permission or Code scanning availability errors instead of ignoring upload failures.

Ordinary Dependabot/fork PR runs can upload SARIF. A Dependabot-authored squash merge may leave a push run with a read-only token and produce an upload 403. A maintainer can start a new `workflow_dispatch` to report that commit and review the merge strategy for future updates. Do not switch to `pull_request_target` to execute PR code or ignore upload errors.

External Actions are pinned to full commit SHAs with version comments; existing Dependabot `github-actions` updates still apply. Engine versions are pinned in the workflow and need validation when upgraded. Semgrep Registry rules and the Trivy vulnerability database update independently, so findings may change without source changes. Review and document individual exceptions instead of excluding entire application directories.

### Repository coverage limits

Semgrep CE has no native Erlang semantic analysis. Applicable generic rules and supported script, configuration, and frontend-language rules do not replace an Erlang application security review. Trivy can read `docs-site/bun.lock`, including development dependencies. It does not resolve the erlang.mk Git dependency graph in `Makefile` / `include/deps.mk` as an Erlang lockfile; the root `rebar.lock` is empty. Existing SBOM diff remains useful, but generating an SBOM does not prove that all Erlang dependencies were vulnerability-scanned. Helm charts with required render values may be skipped with a warning; complete configuration review also needs sanitized render values. A skipped chart is not a passed check.

References: [Semgrep CE languages](https://semgrep.dev/docs/semgrep-ce-languages), [Trivy dependency coverage](https://trivy.dev/docs/latest/coverage/language/), [Bun development dependencies](https://trivy.dev/docs/latest/coverage/language/nodejs/).

### 已复核的局部边界 / Reviewed local boundaries

`nosemgrep` 只标注已复核调用的完整规则 ID：操作者选择的本地工具链、固定测试/生成器入口及独立 argv 参数；当前运行已执行同一 checkout 后生成的私有 EUnit 报告；只构造 XML 的测试 fixture；Dex 端到端测试中的公开示例凭据。它们不是通用不可信命令或 XML 输入入口。改变输入来源、调用权限或部署用途时必须重新审查；不要把 Dex 测试配置用于生产。原始 SARIF 保留对应的 in-source suppression。

上传适配器只移除引擎标记 `inSource`、且当前源码同一行或前一行有完整规则 ID 注释证明的结果；未抑制结果必须按规则、路径、起止行列、严重性与重复次数同已验证 JSON 精确对账。driver/category 保持不变，未知格式、缺少或伪造的注释及任何不一致均失败。Python/YAML 注释按语法识别；Dockerfile 仅支持已审的顶层注释，不承诺识别未来 heredoc 内的伪注释。源文件哈希记录当前内容，不证明提交不可变；新例外仍需人工审查。

`docker/pg18_Dockerfile` 继承官方 PostgreSQL entrypoint 的初始化流程和后续 `gosu postgres` 降权，仅对该行为添加局部说明。根应用镜像使用 UID/GID `10001:10001`，通过最小 POSIX ACL 准备私钥/PEM 与日志 bind 挂载，保留只读 `backend_priv` 和受限 HOME/cookie/临时目录。`Backend Container Runtime` 在 PR 中以真实镜像验证运行用户、release 启动和挂载权限；完整业务安装/升级仍由发布 Golden 门验收。配置及手动升级步骤见 [deploy/README.md](./deploy/README.md)。

文档工具链的安全版本固定及 Vite/VitePress 兼容边界见 [docs-site/README.md](./docs-site/README.md)。这些逐项处理不降低 HIGH/CRITICAL/ERROR 门槛，也不把剩余扫描阻断标记为已解决。

Exact-rule `nosemgrep` annotations cover reviewed operator-selected toolchains, fixed test/generator entry points with separate argv values, private EUnit reports produced after executing the same checkout, XML-construction fixtures, and the public Dex end-to-end test credential. They do not authorize untrusted command/XML inputs. Reassess them when input authority or deployment use changes; the Dex test configuration is not a production configuration. Original SARIF retains the in-source suppressions.

The upload adapter removes only engine-marked `inSource` results proven by an exact-rule comment on the same or preceding line of current source. Active findings must match verified JSON by rule, path, start/end coordinates, severity and multiplicity; driver/category stay unchanged. Unknown formats, missing or false annotations and mismatches fail. Python/YAML comments use syntax-aware recognition; Dockerfile support is limited to reviewed top-level comments, not future heredoc constructs. Source hashes record current content, not immutable-commit proof. New exceptions still require human review.

The PostgreSQL image keeps upstream initialization and its subsequent `gosu postgres` privilege drop. The application image instead runs as UID/GID `10001:10001`, with minimal POSIX ACLs for private-key/PEM and log bind mounts, read-only `backend_priv`, and restricted release HOME/cookie/temporary paths. `Backend Container Runtime` checks actual image startup and permissions on PRs; complete business installation/upgrade acceptance remains in the release Golden gates. See [deploy/README.md](./deploy/README.md) for configuration and manual upgrades, and [docs-site/README.md](./docs-site/README.md) for documentation dependency compatibility. HIGH/CRITICAL/ERROR gates remain strict.
