# imboy 运维脚本 / Operations Scripts

> 后端开发、部署、备份、诊断脚本汇总。生产部署完整流程见
> [deploy/README.md](../deploy/README.md) 与 [docs/guides/operations/deployment/](../docs/guides/operations/deployment/)。

## 开发环境

| 脚本 | 用途 |
|------|------|
| `dev_setup.sh` | 根目录 Compose 起停唯一入口：预检、`.env` 与密钥补齐、`--check` / `--stop`、`--infra-only` 供宿主机源码调试 |
| `seed_demo.sh` / `seed_ai_personas.sh` | 灌入演示数据 / AI 角色数据 |
| `start_node.sh` / `stop_node.sh` | 本地节点启停 |
| `onboarding_setup.sh` / `verify_onboarding.sh` | 新部署初始化与自检 |

## 部署与节点控制

| 脚本 | 用途 |
|------|------|
| `imboy-deploy.sh` | 唯一部署入口：`all` / `api` / `admin` / `migrate` / `rollback` |
| `lib/blue_green_deploy.sh` | 蓝绿内部实现，不接受人工直接调用 |
| `imboy_ctl` | 节点 CLI（迁移、冒烟、状态），环境变量 `IMBOY_CTL_NODE` / `IMBOY_CTL_COOKIE` |

```bash
export IMBOY_CTL_NODE=imboy_dev@127.0.0.1
export IMBOY_CTL_COOKIE=imboy_local_dev_only
escript scripts/imboy_ctl db migrate
```

### 蓝绿发布的迁移时序

`imboy-deploy.sh all/api` 会在新节点启动前执行 `.env.deploy` 中
`DEPLOY_EXPAND_MIGRATIONS` 列出的可加性迁移；本版本必须包含
`00000064_msg_store_sender_did.up.sql`、`00000108_group_attachment_anchor.up.sql`
、`00000109_c2g_timeline_generation_boundary.up.sql`、
`00000111_c2g_request_recipient_boundary.up.sql` 和
`00000112_e2ee_group_session_attestation.up.sql`，并机器验证对应 schema。
随后以 `IMBOY_AUTO_MIGRATE=false` 启动新节点，避免 application boot
抢先执行完整迁移；该值也会写入 release 的 `sys.config`，普通重启不会恢复
自动迁移。新节点通过 `/healthz`、切换 Nginx 后，脚本停止旧节点并确认端口
关闭（Nginx reload 不会断开既有 WebSocket），最后才显式执行完整 `db migrate`。

`DEPLOY_EXPAND_MIGRATIONS` 只允许放入已经完成兼容性评审的 expand SQL，不能
把删除列/表等 contract 迁移提前。

首次启用 109 时，部署脚本会在新节点启动前停止旧节点，再迁移 legacy C2G
staging backlog，避免旧节点继续写入缺少 GID/`conv_seq`/snapshot 的行；109 已
存在的后续发布仍走正常蓝绿顺序。首次启用不允许搭配 `--no-migrate`。

非蓝绿的首次安装或本地启动仍默认自动迁移；如需自行编排迁移时序，可显式设置
`IMBOY_AUTO_MIGRATE=false`，并负责在节点启动后调用 `imboy_ctl db migrate`。
统一入口的 `all`/`api` 模式均由私有蓝绿实现在同一流程完成切流、停止旧节点
和显式迁移；`migrate` 模式仅用于独立补跑，不参与 `all` 的正常时序。独立补跑前
会校验 Nginx 正指向目标版本、另一蓝绿端口已关闭；无法可靠证明时拒绝迁移。

对已有数据库和 API，可在维护窗口内用同一条命令升级数据库和蓝绿发布 API。

```bash
bash scripts/imboy-deploy.sh api --offline -v -l
```

`-l` 从本地 Git `HEAD` 构建已提交的候选版本，候选须包含 `imboy_migrate:migrate/2`。服务器先构建并检查候选，随后停止原活动节点，
确认生产槽关闭、目标数据库无其他客户端连接，并将完整备份写入 `/var/backups/imboy/`。
严格迁移和台账核验通过后，脚本启动另一色节点并等待 `/healthz` 通过，再切换 Nginx。
维护期间 API 会短暂停服，执行前请暂停外部自动拉起和其他数据库写入方。
生产环境文件使用 Bash 赋值语法，即使本地使用 Fish。`IMBOY_PG_PORT` 必须与生产库实际端口一致。
迁移开始后失败会保留 `.imboy-offline-upgrade`，也会阻止普通发布和脚本回滚。
台账干净时可用同一候选重跑原命令。台账显示 dirty 时，先核对台账及失败的 SQL，再按备份恢复流程处理。

仅需执行数据库迁移时，可从本地 Git `HEAD` 的 `priv/migrations/` 执行以下命令。

```bash
bash scripts/imboy-deploy.sh migrate --offline -v -l
```

先备份数据库，暂停外部自动拉起机制，断开目标库的其他客户端。`-l` 会先检查迁移运行时和
数据库连接，再调用已确认归属的蓝绿及 legacy 发布包的 `bin/imboy stop`。端口和写入进程
全部退出后才迁移。省略 `-l` 时需先手动停节点。
`-l` 校验 `HEAD` 的 `VERSION` 与 `.env.deploy` 的 `DEPLOY_VSN` 一致，上传已提交的迁移 SQL
和独立迁移运行时所需的源码。服务器需要 Erlang/OTP 28+ 的 `erl` 和 `erlc`，生产环境文件须提供
`IMBOY_PG_PASSWORD` 及实际连接地址（非默认端口须配置 `IMBOY_PG_PORT`）。省略 `-l` 时使用版本和
`HEAD` 均匹配的已安装候选。两种模式都持有部署锁，核对连接指向同一 PostgreSQL 库，执行严格迁移并核验台账。
命令完成后仍处于维护窗口。先安排启动已迁移版本和验证恢复，避免直接运行 `api` 时
脚本把 Nginx 当前指向的旧节点拉起。失败时核对台账和 schema 后再决定如何恢复。

私有实现的 `--no-migrate` 只用于发布对当前 schema 完全兼容的代码：它会强制保留旧节点，
不会授权紧接着执行完整迁移。若之后使用独立 `migrate` 补跑，必须先停止另一色旧节点，
入口会重新核对监听状态。反之，正常完整迁移必须停止旧节点及既有长连接，因此不接受
`IMBOY_DEPLOY_STOP_OLD=false`；迁移开始后若失败，须先核对已应用 schema，再决定是否
人工恢复旧版本，不能自动切回。

管理后台远端目录固定限制在 `/www/wwwroot/<站点>`，且部署前必须由管理员在真实目录
创建 `.imboy-admin-root` 标记文件；上传脚本会校验 `realpath` 与标记，并在同步时保留
该标记，避免 `--delete` 或清理回退误作用于系统目录或符号链接目标。

### 环境层配置文件（发版不丢的 OS env 真源）

插件公钥、附件存储 registry（`IMBOY_ATTACHMENT_REGISTRY`）、Garage 公开桶等
OS env 配置不随 release 的 `sys.config` 分发，统一放在服务器
`/usr/local/imboy-prod.env`（可用 `IMBOY_DEPLOY_PROD_ENV_FILE` 覆盖路径）。
服务器统一启动入口 `start_imboy_prod` 与蓝绿部署拉起节点前都会
`set -a; .` 该文件；部署期显式变量（端口/E2EE/TSID）在其后注入，优先级更高。
新代码对缺 registry 的启动是 strict 拒启（`attachment_registry_empty`，
2026-10-22 alpha.83 部署失败实因），因此 `lib/check_prod_config.sh` 的预检
分两层：`REQUIRED_KEYS`（`sys.pro.config`）与 `REQUIRED_ENV_VARS`
（环境层文件）。后端新增「缺配即 fail-closed」的配置时，必须同步把键加入
对应清单——只加代码不加清单，预检形同虚设。

## 备份与恢复

| 脚本 | 用途 |
|------|------|
| `backup_pg.sh` / `restore_pg.sh` | PostgreSQL 备份/恢复（内置 timescaledb pre/post_restore 包裹） |
| `backup_garage.sh` | Garage S3 附件备份 |
| `restore_smoke.sh` | 备份恢复冒烟（验证可恢复性） |

> 恢复操作见 [备份与恢复指南](../docs/guides/operations/deployment/backup-restore.md)。每次演练记录保存在仓库外，绑定环境、备份哈希、恢复后校验和实测 RTO。
> 旧主机备份工具 `backup_imboy_db.sh` 已归档（`archive/legacy-backup/`，硬编码旧容器布局；
> 合规登记见 `docs/compliance/retention-policy.yml` 的 `backups_imboy_db` 条目）。

## Garage S3

`garage-install.sh`（Linux 独立安装）、`dev_setup.sh`（本地 Compose 与桶初始化）、`garage_e2e_test.sh`（端到端验证）。
本地步骤统一见[本地开发指南](../docs/guides/operations/deployment/local-development.md)。

## 测试与冒烟

`smoke/`（c2c/ws/ctl 冒烟）、`smoke_extended.sh`、`run_feature_flag_smoke.sh`、`rtc_e2e_test.sh`、`sso_oidc_e2e.sh`、`bench_websocket.sh`（R0 后 WS 容量压测；入口委托 bench_websocket.py，以 Ping/Pong 检测存活并与 /metrics 的 imboy_ws_admission_current 严格对账）、`payment_credit_in_tx_it.sh`（支付集成测试）、`paid_channel_fixture.sh`（付费频道闭环 fixture）、`verify_device_api_sql.sh`。

## 校验与诊断

`check_module_boundaries.sh`（四层边界门禁）、`check_dco.sh`、`check_duplicate_modules.sh`、`check_server_zero_crypto.sh`、`check_release_consistency.sh`（商业化发布一致性门禁）、`check_migrations.sh`（迁移命名/up-down 配对门禁，ADR-0002）、`check_cron_config.sh`（ecron 定时作业门禁：模板真源硬门 + 逐机运行配置漂移告警，`--strict` 供发布前自查）、`check_tls_expiry.sh`（TLS 证书到期检查）、`validate_p5_manifest.sh`、`sanity_check.sh`、`erl_crashdump_analyzer.sh`（崩溃转储分析）、`websocket_diagnose.sh`（WS 连接逐层诊断：端口→HTTP→握手→在线数）。

钱包约束有两级数据库门禁：`verify_wallet_constraint_sql.sh` 在一次性 PostgreSQL 18
合成实例验证 SQL 语义；`verify_wallet_constraint_clone.sh` 默认只读预检，只有在显式
确认后才对生产规模的隔离可写克隆执行 65/66 正反迁移、锁兼容与恢复演练。后者的操作
手册见 [wallet-constraint-clone-acceptance.md](../docs/guides/operations/wallet-constraint-clone-acceptance.md)。
其离线 fail-closed 守卫已纳入 `check_release_consistency.sh` 和 Backend CI；CI 只证明
脚本守卫与编排，不能代替生产规模隔离克隆证据。

API 契约门禁（P3-C2）：`contract_gate.py` 从 `src/imboy_router.erl`、
`priv/migrations` CHECK 约束、`include/error_code.hrl` 静态导出
`.contract/api_contract.json`（确定性产物，内容不变则文件不变），并校验
admin/flutter 枚举镜像与 EntityId/TSID 规则。用法：`make contract-export`
（合法变更时同 PR 重导出）/ `make contract-check`（漂移非零退出；可传
`ADMIN_DIR=` / `FLUTTER_DIR=`，缺省自动探测同级仓）。CI 见
`.github/workflows/contract-gate.yml`。

## 其他

`channel_daily_digest.sh`（频道日报）、`plugin_install.sh`（插件安装）、`sso/`（SSO 相关）。

发布门禁与审计：`evidence_manifest.sh`（发布证据清单，审计就绪包附录 B）、`license_inventory.sh`（第三方依赖许可证清单，D3 门）、`validate_sales_release_config.escript`（销售版功能策略门禁，不读取密钥）、`recrypt_user_collect.escript`（A-06 主密钥轮换，`user_collect.info` 清洗）。

## 目录说明 / Layout

| 位置 | 内容 |
|------|------|
| `scripts/`（根） | Core 运维/部署/校验入口 + Acceptance 专项验收工具 |
| `scripts/ci/` | CI 专用步骤（native-eunit、lee5、xref 门） |
| `scripts/lib/` | 部署链内部实现（blue_green、metrics_push 等），不接受人工直接调用 |
| `scripts/smoke/` | 冒烟链 |
| `scripts/deliver/` | 社区交付包制包 |
| `scripts/sso/` | SSO 测试配置 |
| `scripts/test/` | **测试 `scripts/` 自身的门禁与回归**（CI 逐个点名 + v5 冻结家族 + fixtures） |
| `scripts/archive/` | 历史工具归档（溯源见 [archive/README.md](archive/README.md)） |

> 顶层 `test/scripts/`（非本目录）测试的是**仓库级 Python 工具**（repository_hygiene、
> gitleaks、api 聚合等）；两个目录按“被测对象所在仓内位置”划分，CI 两者都用
> （quality.yml / backend-ci.yml），不可混用 `unittest` 包形式导入。

## 资产登记簿 / Inventory

[INVENTORY.yml](INVENTORY.yml) 是全部 446 个脚本资产的机器可读登记簿
（category: core/optional/acceptance/archived × disposition: keep/move/merge/archive/delete，
逐文件用途 + 调用证据）。新增根目录脚本必须登记（护栏 `check_scripts_registry.sh` 校验）；
归档工具不得被 Makefile/CI/安装链默认流程引用。
