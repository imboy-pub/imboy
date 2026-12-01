# Compose 服务目录与资源规划

本页解释仓库根 `docker-compose.yml` 中各服务的职责、是否必需、推荐启用条件、资源与权限配置，以及日志留存合同。它是**当前单文件 Compose 的服务目录**，不是要求用户手工启动全部容器的清单。

- 事实基准：backend main `1256f5299` 的 `docker-compose.yml`（约 1630 行，40 个 service、19 个 profile）。
- 复核命令：`docker compose --env-file deploy/.env.example --profile <组合> config --services`（输出服务名，已解析 profile 变量与 depends_on）。
- 生产安装以 [Compose 运维入口](compose-operations.md) 和 `bash deploy/install.sh` 为准；本地开发以 [本地开发指南](local-development.md) 和 [本地快速开始](local-quickstart.md) 为准。
- 本页与 Compose 不一致时，以当前 `docker-compose.yml` 与 `docker compose config` 渲染结果为准，并更新本页。

## 1. Profile 使用约定

本项目约定一条命令按以下顺序书写：

1. 第一个 `--profile`：运行环境，只能选择一个，取值为 `dev`、`test` 或 `prod`。
2. 后续 `--profile`：需要额外启用的功能/服务组，可追加零个或多个。

**Docker Compose 本身不把第一个 Profile 当作环境选择器。** 所有 Profile 都是同级、累加的 OR 条件，顺序没有语义；一个服务配置了多个 Profile 时，激活其中任意一个就会启用它。因此：

- 不要在同一条命令中同时启用 `dev`、`test`、`prod`。
- 测试必须使用独立的 `-p imboy-test`、`.env.test`、网络和数据卷。
- Profile 不是安全边界，也不能替代服务依赖、端口规划或数据隔离。

当前单文件 Compose 定义的全部 19 个 profile（`docker compose config --profiles` 输出）：

| Profile | 分类 | 说明 |
|---|---|---|
| `dev` | 开发环境标签 | 本地基础设施：`imboy_pg18` + `garage` |
| `gateway` | 开发服务组 | 开发反向代理 `imboy_nginx` |
| `api` | 开发服务组 | 开发后端 `imboy_backend` |
| `admin` | 开发服务组 | 开发管理后台 `imboy_admin` |
| `widget` | 开发服务组 | 开发客服 Widget `imboy_widget` |
| `livekit` | 开发服务组 | 开发 RTC `imboy_livekit` |
| `docs` | 开发服务组 | Swagger UI `api_docs`（独立 `api_docs` 网络，仅 loopback） |
| `test` | 测试环境标签 | 隔离测试栈：`test_pg18` + `test_garage` + `test_backend` |
| `test-rtc` | 测试服务组 | `test_livekit`（端口与生产 RTC 不同段） |
| `test-monitoring` | 测试服务组 | `test_prometheus` |
| `test-uptrace` | 测试服务组 | 独立测试 Uptrace 四件套 |
| `prod` | 生产环境标签 | 生产基础 7 服务；同时是 `prod_imboy_nginx` 的默认 profile |
| `rtc` | 生产可选组 | `prod_imboy_livekit`（SFU 媒体面） |
| `monitoring` | 生产可选组 | Prometheus/Grafana + 3 个采集/推送组件 |
| `uptrace` | 生产可选组 | Uptrace 追踪栈 4 服务 |
| `enterprise-direct` | 生产可选组 | 企业 Direct Proof 独立身份 |
| `prod-turn` | 生产网关变体 | TURN/TLS 5349 网关（含 `prod_imboy_livekit_turn`） |
| `prod-sni` | 生产网关变体 | 共享 TCP 443 的 SNI 网关（HAProxy 分流） |
| `pro` | 历史兼容 | 仅启动 `prod_imboy_pg18` 的历史入口，不是生产整栈入口 |

`test-*` / `prod-*` 的下划线前缀是**单文件 Compose 下的服务唯一性/隔离合同**：所有环境共用一个 YAML，服务名必须全局唯一，且生产容器名、网络别名、卷名依赖这些前缀区分。**不得为了命名整齐而删除或重命名**；若未来按环境拆分 Compose 文件，才适合统一简化服务名。

## 2. 已退役组件（不得恢复）

以下组件**已从 main 的 Compose 与代码中退役**，本文档不把它们描述为当前服务，任何"保留 Edge/Collector"的历史建议均已失效：

| 组件 | 状态 | 说明 |
|---|---|---|
| 下载 Edge（`download_edge.escript` 边车及其 Compose 服务、路由） | **已退役**（PR #107，2026-12-01，S3 V3；B13 起移除边车路由） | 附件下载统一为 Backend 直签 presigned GET（V3 合同）；客户端直连配置的 S3 endpoint。普通附件正文不经过任何中间 Erlang VM。 |
| OTEL Collector | **已退役**（B12/B14） | Backend 遥测经 OTLP 直发 Uptrace；Prometheus 直接抓取 Backend `/metrics`，无 Collector 环节。 |

注：历史头像的 Edge URL 注入面已随退役一并清理——当前 Compose、Helm ConfigMap 与 `config/sys.config.example` 均不再注入 `IMBOY_AVATAR_EDGE` 前缀的键。运行时兼容面仍按 P0-01/P0-02 合同保留在 B16 允许清单内：`src/lib/imboy_env.erl` 的环境读取项与 `attachment_avatar_alias_repo` 的历史别名解析（存量头像 alias 迁移完成前 fail-closed 保留）。这不是恢复 Edge 的依据。

## 3. 生产基础服务（profile `prod`）

生产安装入口是 `bash deploy/install.sh`；基础组合共 **7 个服务**：

| Compose 服务 | container_name | 必要性 | 端口发布 | healthcheck | 职责 |
|---|---|---|---|---|---|
| `prod_imboy_pg18` | `prod_imboy_pg18` | 必需 | `${PG_BIND_ADDR:-127.0.0.1}:${PG_PORT:-5432}->5432` | `pg_isready` | PostgreSQL 18 + 扩展（postgis/timescaledb/pg_jieba/pgcrypto/pg_trgm 等）。数据目录 `${IMBOY_PROD_DATA_DIR}/pg18`（bind mount）。绑定地址安全默认 loopback；公网直连是高危配置。 |
| `prod_garage` | `imboy_garage` | 必需 | 不发布（compose 网络内 expose 3900/3903） | `/garage status` | Garage S3 单机对象存储。附件字节由客户端经签名 URL 直达公网入口（nginx `/s3/` 反代或独立 S3 域名）；Garage 是存储数据面。数据目录 `${IMBOY_PROD_DATA_DIR}/garage`。启动参数 `--single-node --default-bucket` 承担幂等 init（key/bucket/layout 三条幂等保证，见 compose 注释）。 |
| `prod_imboy_backend` | `imboy_backend` | 必需 | `${BACKEND_BIND_ADDR:-127.0.0.1}:${BACKEND_PORT:-9800}->9800` | **无**（就绪判定走 `/healthz`，见下） | Erlang/OTP 业务控制面：身份与权限、附件会话/元数据、签名 URL、消息与业务 API。附件正文不经过 Backend BEAM。直接发布 9800 到公网等于绕过 nginx 全部防护。 |
| `prod_imboy_admin` | `imboy_admin` | 标准产品组件 | 不发布（expose 80） | **无** | React 管理后台静态运行时；`/api/adm` 同源经网关反代。 |
| `prod_imboy_widget` | `imboy_widget` | 按产品功能启用；当前标准栈默认包含 | 不发布（expose 8080） | `wget /health.txt` | 客服托管 Widget 纯静态运行时（零业务配置、零 DB、零 secret）。只读根文件系统。公网唯一入口是 nginx 的 `CS_WIDGET_DOMAIN` vhost。 |
| `prod_imboy_nginx` | `imboy_nginx` | 默认网关必需 | **公网 `80`、`443`** | **无** | TLS 入口；API/Admin/Widget 反向代理、`/s3/` 附件公网入口（S3 访问日志剥离签名 query）、限流与安全响应头。profile 为 `${IMBOY_PROD_DEFAULT_GATEWAY_PROFILE:-prod}`（见 §4 互斥机制）。 |
| `prod_imboy_certbot` | `imboy_certbot` | Compose 管理证书时必需 | 无 | 无 | 每 12h `certbot renew` 自动续期；首次签发用 `nginx/init-letsencrypt.sh`。 |

就绪判定：Compose 未给生产 backend 定义 healthcheck；安装器/运维以 `curl -fsS http://127.0.0.1:9800/healthz` 返回 ok 为准（`prod_imboy_nginx` 对 backend 的 `service_healthy` 依赖在无 healthcheck 时退化为 started 语义，这属当前 Compose 事实，勿在文档中宣称"健康门禁"）。

依赖链：`prod_imboy_backend` 依赖 `prod_imboy_pg18`、`prod_garage` 健康；`prod_imboy_nginx` 依赖 backend/admin/widget。所有生产核心服务加入外部网络 `pro`（名称 `${IMBOY_DEPLOY_NETWORK:-imboy-network}`，`external: true`），网络别名与服务名一致（`imboy_pg18`/`garage`/`imboy_backend`/...）。

## 4. 特殊网关与音视频组件（互斥拓扑）

**默认网关、TURN 网关、SNI 共享 443 网关是三种互斥拓扑**，不是可任意叠加的服务组：

| Profile | Compose 服务 | 端口 | 说明 |
|---|---|---|---|
| `rtc` | `prod_imboy_livekit` | `127.0.0.1:7880`（信令，TLS 由 nginx 终结）；公网 `7881/tcp`、`50000-50200/udp`（媒体直连宿主，防火墙须放行） | 由 `LIVEKIT_ENABLED=true` 选择。standalone 单节点（无 Redis）；横向扩展靠应用层按房间一致性哈希分片。 |
| `prod-turn` | `prod_imboy_nginx_turn` + `prod_imboy_livekit_turn` | nginx_turn：公网 `80/443`；livekit_turn：`127.0.0.1:7880` + 公网 `7881`、`50000-50200/udp`、`3478/udp`、`5349/tcp`、`50201-50500/udp` | embedded TURN/TLS 独立 5349 方案；LiveKit 挂载 TURN 证书（只读）。 |
| `prod-sni` | `prod_imboy_haproxy` + `prod_imboy_nginx_sni` + `prod_imboy_livekit_sni` | HAProxy 公网 `443`；nginx_sni 公网 `80`；livekit_sni 同 prod-turn 媒体端口但 TURN TLS 走 443 | 单公网 IP 共用 443：HAProxy 按 TLS SNI 把 `${TURN_DOMAIN}` 转给 LiveKit（`send-proxy-v2`），其余 HTTPS 转给 nginx（PROXY protocol）。固定 IP `172.31.91.2/3/4` 于 `sni_proxy` 网络（`172.31.91.0/29`）。 |

互斥机制与强制约束：

- `prod_imboy_nginx` 的 profile 是 `${IMBOY_PROD_DEFAULT_GATEWAY_PROFILE:-prod}`。安装器切换到 TURN/SNI 网关时置 `IMBOY_PROD_DEFAULT_GATEWAY_PROFILE=prod-default-gateway` 解除默认绑定。
- **不要手工混搭**：`prod + prod-turn`（不解除默认绑定）会同时渲染两个都绑 `80/443` 的 nginx 变体（端口冲突）；`prod + rtc` 与 `prod + prod-turn`/`prod + prod-sni` 同用时 `imboy_livekit` 容器名冲突，`docker compose config` 直接报错。TURN 域名与证书按 `${TURN_DOMAIN}` 注入。
- 生产网关形态由 `deploy/.env`（`LIVEKIT_TURN_ENABLED`、`LIVEKIT_SNI_ENABLED`）与 `deploy/install.sh` 统一选择。

| 独立身份 | Profile | 说明 |
|---|---|---|
| `prod_imboy_enterprise_proof` | `enterprise-direct` | 企业 Direct Proof 独立运行身份（`EB_PROOF_*` 凭据**永不注入 API 容器**）。以 `65532:65532` 运行、只读根文件系统、cap_drop ALL、no-new-privileges、healthcheck 显式 disabled。依赖 PG/Garage 健康，加入 `pro` 网络。仅启用对应企业能力时启动。 |

## 5. 监控组件（profile `monitoring`）

`monitoring` 共 **5 个服务**，全部可选，默认不启动：

| 服务 | container_name | 用途 | 消费者 / 启用条件 | 端口 |
|---|---|---|---|---|
| `prod_imboy_prometheus` | `imboy_prometheus` | 拉取 Backend `/metrics`、Pushgateway、Node Exporter、Postgres Exporter 时序数据 | Grafana 仪表盘、告警规则（`deploy/prometheus/rules/`） | `127.0.0.1:9090` |
| `prod_imboy_grafana` | `imboy_grafana` | 可视化仪表盘（依赖 Prometheus） | 运维人员；经 nginx `/grafana/` 反代或 SSH 隧道 | `127.0.0.1:3000`（无 TLS，公网暴露等于明文传管理口令） |
| `prod_imboy_pushgateway` | `imboy_pushgateway` | 接收宿主机短时任务推送的指标（持久化到卷） | `scripts/lib/metrics_push.sh`（备份结果、TLS 有效期）经宿主机 cron 推送；故必须绑 loopback 而非仅 expose | `127.0.0.1:9091` |
| `prod_imboy_node_exporter` | `node_exporter` | 采集 Linux 宿主机 CPU/内存/文件系统/网络指标 | 宿主机仪表盘 | 不发布（网络内 expose 9100） |
| `prod_imboy_postgres_exporter` | `postgres_exporter` | 采集 PG 连接、事务、统计视图 | PG 仪表盘与告警 | 不发布（expose 9187） |

- Prometheus 启动参数 `--storage.tsdb.retention.time=180d`：这是**有实证依据的 Prometheus 指标样本本地留存**（`deploy/prometheus/` 的 retention-policy 与启动 flag 一致），与日志留存合同（§10）无关——**等保"审计日志 ≥180 天"仍为 TARGET/NOT_PROVEN，两者不得混引**。边界事实：留存只由 CLI flag 控制（`prometheus.yml` 无留存键）；未设 `retention.size`，时间先到或磁盘先满两者取先，唯一兜底是 80% 磁盘告警；"180 天"以磁盘不先满为前提，而该容量前提未经规划证明。
- Postgres Exporter 凭据（P0-04 最小权限合同，当前 Compose 已落地）：`DATA_SOURCE_NAME` 只取专用账号 `PG_EXPORTER_USER/PASSWORD`，**无主库凭据回退**。启用 `monitoring` 时两项必填，缺失由 `deploy/preflight.sh` fail-fast（不回显 secret）；账号权限为 `pg_monitor` 只读角色（无 SUPERUSER/CREATEDB/CREATEROLE、无业务表写），幂等建号 SQL 见 `deploy/prometheus/postgres-exporter-account.sql`。monitoring 未启用时不要求配置 exporter 凭据。
- Node Exporter 的 `pid: host` 与 `/:/host:ro,rslave` 挂载是**刻意的权限放大**（详见 §12 权限矩阵）。

## 6. Uptrace 追踪栈（profile `uptrace`）

独立可选观测栈，共 **4 个服务**；只承载已验证的 **Traces** 能力（Backend OTLP 直发，无 Collector）：

| 服务 | 类型 | 用途 | 网络 |
|---|---|---|---|
| `uptrace_pg_init` | **一次性 init job**（`restart: "no"`） | 在现有 `prod_imboy_pg18` 中幂等创建 `uptrace` 角色与数据库 | `pro` |
| `uptrace_clickhouse` | 常驻 | Trace 列存后端；数据目录 `${IMBOY_PROD_DATA_DIR}/uptrace/clickhouse` | `uptrace_private`（internal） |
| `uptrace_redis` | 常驻 | Uptrace 内部缓存；密码必填、无持久化 | `uptrace_private`（internal） |
| `uptrace` | 常驻 | Uptrace 控制台与 OTLP 接收；配置文件只读挂载 | `uptrace_private` + `pro` |

- `uptrace` 依赖 pg_init `service_completed_successfully` + clickhouse/redis 健康。
- `uptrace_redis` 是全仓「业务栈零 Redis」约束的**唯一例外**（仅追踪链路、独立 internal 网络）；业务栈（含 LiveKit）仍零 Redis。
- 不开启 Uptrace 时，核心 IM 服务不依赖 ClickHouse/Redis/Uptrace。
- Uptrace UI 经 nginx `UPTRACE_DOMAIN` 反代（`prod_imboy_nginx` 模板按 `UPTRACE_ENABLED` 渲染）。

## 7. 开发与 API 文档服务

本地开发推荐 `bash scripts/dev_setup.sh`（组合 dev + gateway + api + admin）；细节见[本地开发指南](local-development.md)，快速体验见[本地快速开始](local-quickstart.md)，本页不复制其内容。

| 服务 | Profile | 端口（均绑 loopback） | 说明 |
|---|---|---|---|
| `imboy_pg18` | `dev` | `${IMBOY_PG_HOST_PORT:-4323}->5432` | 开发 PG18（命名卷 `imboy_pg18_data`，不迁移到 macOS bind mount）；mem_limit 4096M + memswap_limit 4g |
| `garage` | `dev` | `${GARAGE_S3_PORT:-3900}->3900` | 开发 Garage；config `garage_config` 启用 S3 Website（`.garage.localhost`），与生产 config 有实际差异 |
| `imboy_backend` | `api` | `${IMBOY_API_HOST_PORT:-9800}->9800` | 本地 API（本地源码构建或 `BACKEND_IMAGE`）；健康检查比较 `healthz_handler:probe_db()` 实际输出 |
| `imboy_admin` | `admin` | 不发布 | 本地管理后台；健康检查 `wget /health` |
| `imboy_widget` | `widget` | 不发布 | 本地 Widget；`dockerfile_inline` 多阶段构建（bun build:widget + verify），`read_only: true`，USER 101 |
| `imboy_nginx` | `gateway` | `${NGINX_HTTP_PORT:-8080}->80` | 开发网关，按 API/ADMIN/CS_WIDGET/RTC/FILES 五域分虚拟主机反代，含 `/s3/` 代理 |
| `imboy_livekit` | `livekit` | `127.0.0.1:7881`、`127.0.0.1:50000-50200/udp` | 本地 RTC 联调（信令 7880 不发布，走网关反代） |
| `api_docs` | `docs` | `127.0.0.1:${API_DOCS_PORT:-8081}->8080` | Swagger UI，只读挂载仓库 `api/openapi.yaml`。**保留**：不属于业务运行依赖，但对二次开发/接口核对有价值。独立 `api_docs` 网络；默认 8081 与开发 Nginx 默认 8080 分离，loopback only；端口与根 `Makefile` 的 `api-docs` 目标输出一致。`docs` profile 不会被 `prod` 基础 profile 隐式启用。 |

## 8. 隔离测试栈（`test` / `test-rtc` / `test-monitoring` / `test-uptrace`）

测试服务**不是**生产服务的重复部署，而是隔离测试的资源边界。全部绑定独立 loopback 端口与独立网络/卷：

| 服务 | Profile | 端口 | 说明 |
|---|---|---|---|
| `test_pg18` | `test` | 不发布（`ports: []`） | 复用 dev PG 锚点；独立卷 `test_pg_data`；加入 `test` 网络并保留别名 `imboy_pg18`（使测试配置无需区分主机名） |
| `test_garage` | `test` | `127.0.0.1:${IMBOY_TEST_S3_PORT:-13900}->3900` | 独立卷 `test_garage_data` |
| `test_backend` | `test` | `127.0.0.1:${IMBOY_TEST_API_PORT:-19800}->9800` | `IMBOYENV=test`；endpoint 全部指向 test_* 主机或 loopback 端口 |
| `test_livekit` | `test-rtc` | `127.0.0.1:${IMBOY_TEST_RTC_PORT:-17880}`、`17881`、`51000-51200/udp` | 端口段与生产 RTC 完全隔离 |
| `test_prometheus` | `test-monitoring` | `127.0.0.1:${IMBOY_TEST_METRICS_PORT:-19090}->9090` | 抓取 `test_backend:9800`；TSDB 保留 `1d`；config `test_prometheus_config` |
| `test_uptrace_pg_init` | `test-uptrace` | 无 | 一次性 job，作用于 `test_pg18` |
| `test_uptrace_clickhouse` / `test_uptrace_redis` / `test_uptrace` | `test-uptrace` | 仅 uptrace 控制台 `127.0.0.1:${IMBOY_TEST_UPTRACE_PORT:-14318}->80` | 独立 `test_uptrace_private`（internal）网络与测试卷，避免连接生产 PG 或复用生产观测数据 |

测试必须使用独立 Compose project（`-p imboy-test`）、独立 env-file（`.env.test`）、独立网络与数据卷；命令模板见 [compose-operations.md](compose-operations.md#隔离测试-isolated-test-stack)。

## 9. configs、networks、volumes 不是服务

`configs:`、`networks:`、`volumes:` 是配置注入与资源声明，不各自创建业务容器。

### 9.1 configs（5 个，全部内联 `content:`，需 Compose v2.23.1+）

| Config | 消费者 | 用途 | 必需性 |
|---|---|---|---|
| `test_prometheus_config` | `test_prometheus` | 测试 Prometheus 最小抓取配置（target `test_backend:9800`） | 测试专用 |
| `garage_config` | `garage`（dev） | 开发 Garage 配置；**含 S3 Website**（`root_domain = .garage.localhost`） | 开发专用；与生产配置有实际差异 |
| `prod_garage_config` | `prod_garage` | 生产 Garage 最小配置（LMDB、单节点、rpc_secret 由 env 注入）；**不含** S3 Website 段 | 生产必需 |
| `prod_haproxy_config` | `prod_imboy_haproxy` | SNI TCP 分流：按 `req.ssl_sni` 匹配 `${TURN_DOMAIN}` 转发 LiveKit（`send-proxy-v2`），默认转 nginx | 仅 `prod-sni` |
| `prod_sni_nginx_realip` | `prod_imboy_nginx_sni` | 信任 `172.31.91.2`（HAProxy）并以 PROXY protocol 取真实客户端地址 | 仅 `prod-sni` |

### 9.2 networks（7 个）

| 网络 | 属性 | 消费者 | 用途 |
|---|---|---|---|
| `default`（名 `imboy-local`） | 本地 | dev 服务 | 开发默认网络 |
| `api_docs` | 普通桥接 | `api_docs` | Swagger UI 独立网络，与业务栈隔离 |
| `pro` | **external**，名 `${IMBOY_DEPLOY_NETWORK:-imboy-network}` | 全部生产核心/监控/Uptrace/网关 | 生产网络；别名复用服务名（`garage`、`imboy_backend`...） |
| `uptrace_private` | `internal: true` | uptrace_clickhouse/redis/uptrace | 追踪栈私有内网（含唯一的 Redis 例外） |
| `sni_proxy` | 固定子网 `172.31.91.0/29` | haproxy(.2)/nginx_sni(.3)/livekit_sni(.4) | SNI 分流与 PROXY protocol 信任关系 |
| `test` | 本地 | test 服务 | 测试隔离网络 |
| `test_uptrace_private` | `internal: true` | test_uptrace 三件套 | 测试追踪私有内网 |

### 9.3 volumes 与生产数据目录

**命名卷**（dev/test/监控数据；改名 = 数据兼容合同破坏，不得随意重命名）：

| 卷 | 实际卷名 / 固定名 | 消费者 | 说明 |
|---|---|---|---|
| `imboy_pg18_data` | **固定名 `imboy_pg18_data`**（数据兼容合同） | `imboy_pg18`、`test_pg18` 用独立卷 `test_pg_data` | dev/test PG 数据 |
| `garage_data` / `test_garage_data` | — | dev/test Garage | dev/test 对象存储数据 |
| `backend_runtime` / `backend_logs` | — | `imboy_backend` | dev 后端 priv_runtime 与日志 |
| `test_backend_runtime` / `test_backend_logs` | — | `test_backend` | 测试后端私有文件与日志 |
| `prometheus_data` | 固定名 `imboy_prometheus_data` | `prod_imboy_prometheus` | 指标 TSDB |
| `grafana_data` | 固定名 `imboy_grafana_data` | `prod_imboy_grafana` | Grafana 状态 |
| `pushgateway_data` | 固定名 `imboy_pushgateway_data` | `prod_imboy_pushgateway` | 推送指标持久化 |
| `test_prometheus_data` / `test_uptrace_clickhouse_data` | — | test_* | 测试观测数据 |

**生产 bind mount**（默认根 `${IMBOY_PROD_DATA_DIR:-./deploy/data}`；备份/容量规划的主角，正式部署须放独立挂载点）：

| 宿主目录 | 容器内 | 消费者 |
|---|---|---|
| `pg18/` | `/var/lib/postgresql` | `prod_imboy_pg18` |
| `garage/` | `/var/lib/garage` | `prod_garage` |
| `backend_priv/` | `/opt/imboy/priv_runtime`（**ro**） | `prod_imboy_backend`（安装器生成的 RSA 等私有文件） |
| `backend_log/` | `/opt/imboy/log` | `prod_imboy_backend`（业务持久化日志，见 §10） |
| `nginx_log/` | `/var/log/nginx` | `prod_imboy_nginx`（访问/错误日志，见 §10） |
| `certbot/conf`、`certbot/www` | `/etc/letsencrypt`、`/var/www/certbot` | nginx（ro）+ certbot（读写） |
| `uptrace/clickhouse` | `/var/lib/clickhouse` | `uptrace_clickhouse` |

## 10. 日志职责与留存合同

必须区分四类职责，**不能把容器日志轮转说成合规留存**：

| 类别 | 载体 | 轮转/上限 | 谁负责留存 |
|---|---|---|---|
| ① Docker stdout/stderr（容器日志） | json-file（compose `logging:` 配置） | 每容器 `max-size × max-file` 有界本地轮转（见下表） | Docker 本地；**容量上限 ≠ 保留天数** |
| ② Backend 持久化业务日志 | bind mount `${DATA_DIR}/backend_log` → `/opt/imboy/log`（lager 文件后端） | compose 不轮转宿主文件；由宿主 logrotate/部署方策略管理 | 部署方 |
| ③ Nginx 访问/错误日志 | bind mount `${DATA_DIR}/nginx_log` → `/var/log/nginx`；S3 vhost 用 `s3_nosig` 格式（**不落签名 query**） | 同上，compose 未配置自动轮转 | 部署方 |
| ④ 外部归档/SIEM（Loki 等） | **未随 Compose/`deploy/` 交付** | — | 部署方自建；这是唯一能满足"180 天可检索"的层 |

**容器本地轮转上限（事实，①类）**：

| 服务组 | max-size × max-file | 本地容量上限 |
|---|---|---|
| `prod_imboy_pg18` / `prod_imboy_backend` / `prod_imboy_nginx`（含 turn/sni 变体） | `100m × 30` | ≈3 GiB/容器 |
| `prod_garage` / `prod_imboy_admin` / `prod_imboy_widget` / `prod_imboy_certbot` / LiveKit 三个形态 / `prod_imboy_prometheus` / `prod_imboy_grafana` | `50m × 30` | ≈1.5 GiB/容器 |
| `prod_imboy_pushgateway` / `prod_imboy_node_exporter` / `prod_imboy_postgres_exporter` | `20m × 5` | ≈100 MiB/容器 |
| dev/test 服务（`x-logging` 锚点） | `10m × 10` | ≈100 MiB/容器 |
| `prod_imboy_enterprise_proof` / `prod_imboy_haproxy` / Uptrace 四服务 / `api_docs` | **无 logging 配置**（Docker 默认，无轮转上限） | 无界增长，需部署方留意（观测建议，见 §12） |

**180 天留存结论 [CURRENT_LIMITATION / TARGET]**：

- 等保 2.0（GB/T 22239-2019）三级要求安全审计日志留存 ≥ 6 个月（约 180 天）。
- 当前仓库（Compose、`deploy/`）**没有任何已实现的 180 天日志归档机制**：没有 Loki/Promtail/SIEM 服务，容器轮转只是本地容量上限，实际可回溯天数取决于真实日志增速——**仓库内无实测日志增速数据，任何"可覆盖 180 天"的估算都不能作为合规证据**。
- 因此：**180 天留存为 TARGET**。部署方接入外部归档/SIEM、按实测日志增速验证"最旧可检索审计事件 ≥ 6 个月"并具备恢复/检索能力后，才可在自身合规文档中标记为已实现。
- 达成 180 天需覆盖：①类容器日志的归档（docker logs 导出或日志驱动改造）、②类 backend_log 文件、③类 nginx_log 文件，并明确查询、归档、保留、清理与恢复职责。

## 11. 附件直传与 S3 endpoint 三元组

普通附件直传（无 Edge；正文不经过任何中间服务）：

```text
上传：Client ──申请会话/presigned PUT──> Backend（鉴权/额度/元数据/签名）
             Client ────对象字节 PUT────> 配置的 S3 公网入口（Garage）
下载：Client ──请求 view_url──> Backend（检查归属与读取权限，直签短期 GET）
             Client ────GET────> 配置的 S3 公网入口（Garage）
```

三类 endpoint 冻结合同（与 `deploy/.env.example` 注释一字不差）：

| 变量 | 合同 | 生产 compose 默认值 | 消费方 |
|---|---|---|---|
| `IMBOY_GARAGE_ENDPOINT` | Backend/Worker 内部访问 Garage 的 S3 API；仅需 compose 网络内可达，勿填公网地址 | `http://garage:3900` | Backend 服务端自身 S3 调用（confirm HEAD 核实/删除/服务端上传） |
| `IMBOY_GARAGE_PUBLIC_ENDPOINT` | 客户端可达的 S3 API endpoint（presign 直传/下载 URL 的公网基址） | `https://<API_DOMAIN>/s3`（经 nginx 剥前缀反代到 garage:3900；客户端不得看到 `garage:3900` 等内部地址） | 客户端 App/Web |
| `IMBOY_GARAGE_PUBLIC_BASE_URL` | 公开 Website URL（匿名读取；scope=public 资源如公开头像/表情/频道公开图） | `${IMBOY_GARAGE_PUBLIC_BASE_URL:-}`（compose 已注入透传）：留空 = 沿用镜像内 sys.config 默认（官方示例域，仅供 imboy.pub 官方部署）；客户自部署须在 `deploy/.env` 显式设置自己的公开 Website 地址 | 匿名公开资源（public bucket Website URL） |

- 三者不得混用；客户端可达的两项（`PUBLIC_ENDPOINT`、`PUBLIC_BASE_URL`）**禁止指向 `garage:3900/3902` 等内网地址**——`deploy/preflight.sh` 对显式配置值做内网泄漏检查并拒绝。
- `s3.imboy.pub` 是**官方推荐生产示例，不是客户强制域名**；使用独立 S3 域名时需自行确认该域名的 TLS、CORS、DNS 与反代指向 Garage。
- dev compose 三元组：内部 `http://garage:3900`、公开 `http://api.localhost:8080/s3`、Website `http://files.localhost:8080`；test compose 全部指向 loopback 测试端口。

## 12. 资源与权限（P1-04 口径）

三种数字口径，**不得混用**：

1. **host sizing baseline**：部署手册给主机的最低/建议内存磁盘（低负载基线，非容器实测）。
2. **container limit**：compose 配置的容器内存上限（上限 ≠ 预留 ≠ 实际消耗；也不能相加当作主机最低内存）。
3. **measured consumption**：真实 `docker stats`/cgroup 实测。**当前仓库没有任何服务的实测消耗数据**；下表没有实测列，未实测服务的调优须先观测再设值，不得编造。

### 12.1 host sizing baseline（部署手册口径）

| 部署组合 | 最低基线 | 建议配置 |
|---|---:|---:|
| 核心生产栈（不含 Uptrace） | 4 GB RAM / 10 GB 磁盘 | 8 GB RAM / 20 GB 磁盘 |
| 核心栈 + Uptrace | 8 GB RAM / 20 GB 磁盘 | 16 GB RAM / 40 GB 磁盘 |

### 12.2 container memory limit（compose 配置口径）

| 服务 | limit | 来源变量 |
|---|---:|---|
| `prod_imboy_pg18` | 4096 MiB | `PG_MEM_LIMIT` |
| `prod_imboy_backend` | 8192 MiB | `BACKEND_MEM_LIMIT` |
| `prod_garage` | 1024 MiB | `GARAGE_MEM_LIMIT` |
| `prod_imboy_admin` | 256 MiB | 固定值 |
| `prod_imboy_widget` | 128 MiB | 固定值 |
| `prod_imboy_livekit`（rtc/turn/sni 三形态） | 768 MiB | `LIVEKIT_MEM_LIMIT`（LK-01 容量合同：单节点无 Redis 512m–768m 可调） |
| `prod_imboy_prometheus` | 1024 MiB | 固定值 |
| `prod_imboy_grafana` | 512 MiB | 固定值 |
| `prod_imboy_pushgateway` | 128 MiB | 固定值 |
| `prod_imboy_node_exporter` | 128 MiB | 固定值 |
| `prod_imboy_postgres_exporter` | 128 MiB | 固定值 |
| `uptrace_clickhouse` | 4096 MiB | `UPTRACE_CLICKHOUSE_MEM_LIMIT` |
| `uptrace` | 2048 MiB | `UPTRACE_MEM_LIMIT` |
| dev `imboy_pg18` | 4096 MiB（另有 `mem_limit` + `memswap_limit: 4g` + 等额 reservation） | dev 锚点 |

**无 memory limit 的服务**（消耗未实测；先观测 `docker stats`/cgroup 再设值，不可凭空猜）：`prod_imboy_nginx`（含 turn/sni 变体）、`prod_imboy_certbot`、`prod_imboy_enterprise_proof`、`prod_imboy_haproxy`、`uptrace_redis`、`uptrace_pg_init`（一次性 job）、`api_docs`、dev/test 的非 PG 服务。

调优参数来源：Backend 容量参数（ERL_FLAGS/`IMBOY_MAX_WS_CONNECTIONS` 等）见 `docs/engineering/r0-capacity-remediation-design.md`；容量数字一律区分预算参数与实测（跨车道硬规则）。PG/Garage/ClickHouse 的内存上限可在 `deploy/.env` 用上表变量调整，调整后须实测验证。

### 12.3 CPU / PID / 其他

- 仅 `prod_imboy_backend` 配置 `ulimits.nofile = 1048576`（软=硬）；其余服务未设 nofile。
- 未配置任何服务的 CPU limit/reservation 与 `pids_limit`（当前事实；如需限制先观测）。
- dev `imboy_pg18` 是唯一同时配置 memory reservation 的服务。

### 12.4 权限矩阵

| 服务 | read_only | user | cap_drop | no-new-privileges | tmpfs | pid/network mode | 宿主挂载 |
|---|---|---|---|---|---|---|---|
| `prod_imboy_backend` | 否（app priv 合同：日志目录可写、私钥 ro） | 镜像内 UID 10001（非 root） | ALL | 是 | `/tmp`、`/home/imboy`、`/opt/imboy/var`（noexec/nosuid，UID 10001） | 默认 | `backend_priv`（ro）、`backend_log` |
| `prod_imboy_enterprise_proof` | 是 | `65532:65532` | ALL | 是 | `/tmp`、`/home/imboy`、`/opt/imboy/var` | 默认 | 无宿主挂载 |
| `prod_imboy_widget` | 是 | 镜像内 USER 101 | 默认 | 默认 | `/tmp`（noexec/nosuid） | 默认 | 无 |
| `prod_imboy_node_exporter` | 否 | 镜像默认 | 默认 | 默认 | 无 | **`pid: host`** | **`/:/host:ro,rslave`** |
| 其余生产服务 | 默认 | 默认（root） | 默认 | 默认 | — | 默认 | 见 §9.3 |

**Node Exporter 权限放大说明（启用 `monitoring` 时评估）**：`pid: host` + `/:/host:ro,rslave` 让该容器以宿主 PID 命名空间运行并只读挂载宿主根目录。这是 node-exporter 采集真实宿主指标的标准且必要的做法——否则它采集的是容器自身文件系统，磁盘面板会显示与宿主无关的数字（比没数据更危险）。代价是：容器内进程可看到全部宿主进程信息、宿主根文件系统（只读）内容。缓解：镜像 digest 钉死、无 published 端口（仅 compose 网络内 expose 9100）、挂载 `ro,rslave`、filesystem 采集排除 sys/proc/dev/run 与 docker 目录。它不属于不可信代码路径，但仍是监控组件里权限最高的容器，应纳入安全边界评估。

## 13. 按需启用与磁盘规划

- 不使用 RTC：不要启用 `rtc`/`LIVEKIT_ENABLED`；TURN/SNI 网关由安装器按 `.env` 选择，勿手工混搭。
- 不需要监控：不要启用 `monitoring`；不需要追踪：保持 `UPTRACE_ENABLED=false`。
- 不需要企业独立 Proof：不要启用 `enterprise-direct`。
- API Docs 仅开发/接口核对时启动（`docs` profile），不属于生产核心服务。

磁盘口径（host sizing）：

- PostgreSQL、Garage 是业务数据增长主要来源；附件容量按业务规模单独规划，10 GB 只是基础安装底线。
- `${DATA_DIR}/backend_log`、`${DATA_DIR}/nginx_log` 有独立持久化目录；轮转上限 ≠ 备份（§10）。
- Prometheus 启用后按 180 天 TSDB 保留评估磁盘增长；注意 180 天是时间上限且以磁盘不先满为前提（未设 `retention.size`，磁盘先满会提前截断样本，唯一兜底为 80% 磁盘告警），容量规划未证明前不得承诺"指标必有 180 天"。
- Uptrace 启用后增加 ClickHouse 持久化目录；部署手册建议至少 20 GB 磁盘、推荐 40 GB。
- 正式部署必须将备份放到独立于当前数据盘的存储位置，并真实演练恢复（见 [backup-restore](backup-restore.md)）。
