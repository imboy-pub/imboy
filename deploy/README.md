# 安装 IMBoy / Install IMBoy

## 第一次安装 / First install

在 Linux 单机上安装社区版。先准备 Docker 24+、Compose 2.23.1+、Bash、jq、curl、OpenSSL，以及可拉取发布镜像的网络。准备五个不同的域名，都指向部署入口，并开放 TCP 80 和 443。80 用于签发证书，443 用于 HTTPS 和 WebSocket。

For a single Linux host, prepare Docker 24+, Compose 2.23.1+, Bash, jq, curl, OpenSSL, and registry access. Point five distinct hostnames to the host and open TCP ports 80 and 443 for certificate issuance, HTTPS, and WebSocket.

<a id="customer-input"></a>

| 填什么 / Input | 用途 / Purpose |
|---|---|
| `API_DOMAIN`、`ADMIN_DOMAIN`、`CS_WIDGET_DOMAIN` | 后端、管理后台、客服入口 / Backend, Admin, support |
| `RTC_DOMAIN`、`TURN_DOMAIN` | 音视频信令、中继 / Call signaling and relay |
| `CERTBOT_EMAIL` | 你确认的证书联系人 / Your confirmed certificate contact |

把商务交付的 `docker-compose.prod.yml` 放到本目录，用 `.env.example` 准备现场配置，在仓库根目录运行：

Place the delivered `docker-compose.prod.yml` in this directory, prepare site settings from `.env.example`, and run from the repository root:

```bash
bash deploy/install.sh --site-compose
```

### 经审核的 Compose 安装材料 / Reviewed Compose deployment evidence

正式安装包含两个检查。先提供由部署责任方审阅的本机 JSON，令
`IMBOY_DEPLOYMENT_EVIDENCE_FILE` 指向它的绝对路径。JSON 使用
`schema_version: 1`、`operating_scope`、`deployment_sha256` 和 `reviews`。
`reviews` 与镜像晋升采用同一组独立事项。每项须提供负责方、依据、核验日与复核截止日，
状态须为 `READY` 或带依据的 `NOT_APPLICABLE_WITH_BASIS`。对 `READY` 提供
`material_valid_until`（无截止日须明示 `null`）、相对材料路径与 SHA-256。材料保留现场，
请勿放入仓库或交付包。安装器只验证记录和本机文件，适用性由记录上的责任方裁定。

The installer's first check reads a local operator-reviewed JSON file from
`IMBOY_DEPLOYMENT_EVIDENCE_FILE`. Use an absolute path. It requires
`schema_version: 1`, `operating_scope`, `deployment_sha256` and `reviews`.
Use the independent obligation keys from the release-promote evidence contract.
Each review provides its owner, basis, review date and review due date. A
`READY` review also provides a material expiration date (explicit `null` if
it has none), a relative attachment path and its SHA-256. Retain materials on
site. The installer checks the recorded operator decisions and attachment bytes.

版本 tag 继续用于发布定位。现场安装前，应从已审核的发布记录取得各 OCI
manifest 的 digest，再用 `BACKEND_IMAGE`、`ADMIN_IMAGE`、`IMBOY_WIDGET_IMAGE`、
`PG_IMAGE` 或已选 Compose overlay 把镜像固定成
`repository:version@sha256:<reviewed-digest>`。按实际安装选项渲染 Compose，
把 JSON 通过管道交给
`bash validate-deployment-evidence.sh fingerprint <layout> <profile> <active-profiles> <backend-service> <compose-files...>`，
审核所选配置后将输出记录为 `deployment_sha256`。检查涵盖解析出的服务、固定镜像、
端口、规定的启动配置和出站地址，以及有序 Compose 源文件。运行时数据库策略和外部服务
实际位置仍需要各自的现场证据。

Release tags are still useful references. Before installation, resolve the
reviewed OCI manifest digests from the release record and pin each selected
image through the image variables above or an installer-selected overlay. Render
Compose using the actual install options, then pass its JSON to the fingerprint
command above. The resulting digest covers the selected services, immutable
images, ports, listed boot configuration and endpoints, and ordered Compose
source bytes. Database policy and the actual location of external services
still require separate site evidence.

## 展开目录时看哪里 / What each directory does

日常安装只从上面的入口开始。商务安装器读取本机交付的 Compose，`deploy/` 提供部署脚本和配置。目录按用途速查如下。

Start with the install command above. The business installer uses the site-specific Compose file. The folders below supply the scripts and settings it uses.

| 目录 / Directory | 用途 / Purpose |
|---|---|
| `cleanup-db/` | 安装器建立或验证附件清理专用数据库账号 / Checks and setup for the attachment cleanup role |
| `nginx/` | 域名路由、HTTPS 证书和续期 / Domain routing, HTTPS certificates and renewal |
| `haproxy/` | 已有宿主机部署让 HTTPS 与 TURN 共用 443 时使用的模板 / Shared port 443 template for existing host deployments |
| `prometheus/`、`grafana/` | 采集指标、配置告警规则和展示仪表盘 / Metrics, alert rules, and dashboards |
| `uptrace/` | 可选链路追踪，让运维按一次请求查看处理路径 / Optional request tracing |
| `cron/` | 备份、证书检查等定时任务定义 / Schedules for backup and certificate checks |
| `helm/` | [Kubernetes 部署 / Kubernetes deployment](../docs/guides/operations/deployment/helm.md) |
| `native-shell/` | [原生 systemd 交付 / Native systemd delivery](../docs/guides/operations/deployment/native-shell/README.md) |
| `widget/` | 客服静态资源的独立测试镜像和演练工具 / Widget test image and rehearsal tools |
| `secrets/` | 现场密钥文件的位置 / Site secret files |

`preflight.sh` 检查安装条件。`ops.env.example` 配置定时任务。其余初始化和权限脚本由安装器调用。TSID 节点登记和旧宿主机 SNI 切换属于专项运维。本机的 `data/`、`.env` 和商务私有 `docker-compose.prod.yml` 是现场配置或数据。

Use `preflight.sh` for prerequisite checks and `ops.env.example` for scheduled jobs. The installer handles initialization and runtime permissions. TSID node registration and legacy host SNI cutover are specialist tasks. Local `data/`, `.env`, and private business `docker-compose.prod.yml` hold site state or configuration.

<a id="operations-lifecycle"></a>

## 按任务找手册 / Find a guide by task

- [配置、可选服务、排障和旧部署兼容 / Configuration, optional services, troubleshooting, and legacy installs](../docs/guides/operations/deployment/compose-operations.md)
- [备份和恢复 / Backup and restore](../docs/guides/operations/deployment/backup-restore.md)
- [金丝雀/灰度发布 / Canary release](../docs/guides/operations/deployment/canary-release-runbook.md)
- [PG18 镜像目录换壳升级 / PG18 image directory-swap upgrade](../docs/guides/operations/pg18-image-directory-swap-upgrade.md)
- [可重建共享缓存验证 / Shared cache validation](../docs/guides/operations/cache-shared-validation.md)
- [企业历史文件迁移与恢复 / Enterprise legacy file migration recovery](../docs/guides/operations/deployment/enterprise-file-migration-recovery.md)
- [本地开发 / Local development](../docs/guides/operations/deployment/local-development.md)

<a id="rtc-turn-regression"></a>

[音视频和 TURN 验证 / RTC and TURN checks](../docs/guides/operations/deployment/compose-operations.md#rtc-turn-regression)
