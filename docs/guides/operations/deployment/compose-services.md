# Compose 服务目录与资源规划

本页解释根目录 `docker-compose.yml` 中各服务的职责、是否必需、推荐启用条件，以及生产资源规划。它是**当前单文件 Compose 的服务目录**，不是要求用户手工启动全部容器的清单。

生产安装以 [Compose 运维入口](compose-operations.md) 和 `bash deploy/install.sh` 为准；本地开发以 [本地开发指南](local-development.md) 为准。

## 1. Profile 使用约定

本项目约定一条命令按以下顺序书写：

1. 第一个 `--profile`：运行环境，只能选择一个，取值为 `dev`、`test` 或 `prod`。
2. 后续 `--profile`：需要额外启用的功能/服务组，可以追加零个或多个。

```bash
# 开发：基础设施 + API + Admin + Nginx
docker compose --profile dev --profile gateway --profile api --profile admin up -d

# 生产：基础服务 + 监控
docker compose --env-file deploy/.env --profile prod --profile monitoring up -d

# 测试：独立测试项目 + Uptrace 测试组件
docker compose -p imboy-test --env-file .env.test \
  --profile test --profile test-uptrace up -d
```

**Docker Compose 本身不把第一个 Profile 当作环境选择器。** 所有 Profile 都是同级、累加的 OR 条件，顺序没有语义；一个服务配置了多个 Profile 时，激活其中任意一个就可能启用它。因此：

- 不要在同一条命令中同时启用 `dev`、`test`、`prod`。
- 测试必须使用独立的 `-p imboy-test`、`.env.test`、网络和数据卷。
- Profile 不是安全边界，也不能替代服务依赖、端口规划或数据隔离。
- 当前单文件仍有 `test-rtc`、`test-uptrace`、`prod-turn`、`prod-sni` 等环境专属/兼容 Profile；它们不是统一命名的普通功能组。

## 2. 生产基础服务

以下服务构成当前社区 Compose 的标准生产入口。这里的“基础”表示当前安装器默认交付组合，不代表每个部署形态都必须使用 Compose 内置的同一实现。

| Compose 服务 | 必要性 | 职责与保留理由 |
|---|---|---|
| `prod_imboy_pg18` | 必需 | PostgreSQL 18 业务数据库，要求配套扩展；数据目录是持久化合同，不能因服务改名而更换卷或数据路径。 |
| `prod_garage` | 必需 | Garage S3 对象存储。附件字节应由客户端通过签名 URL 直达配置的 S3 公网入口，Garage 是存储数据面。 |
| `prod_imboy_backend` | 必需 | Erlang/OTP 业务控制面：身份与权限校验、附件会话/元数据、签名 URL、消息与业务 API。普通附件正文不应经过主 Backend BEAM。 |
| `prod_imboy_admin` | 标准产品组件 | React 管理后台静态运行时。没有管理后台的定制部署可以另行裁剪，但标准社区安装保留。 |
| `prod_imboy_widget` | 按产品功能启用；当前标准栈默认包含 | 客服 Widget 静态资源运行时。它不承载业务数据库或消息逻辑；使用客服 Widget 时需要。 |
| `prod_imboy_nginx` | 默认网关必需 | TLS 入口、API/Admin/Widget 反向代理、S3 代理入口、限流和安全响应头；采用外部网关时应使用经过验收的替代部署，而不是同时占用 80/443。 |
| `prod_imboy_certbot` | Compose 管理证书时必需 | 自动续期 Let's Encrypt 证书。若由外部平台独立管理证书，需按对应部署方案裁剪，不能只删容器而不调整证书挂载与续期流程。 |
| `prod_imboy_edge` | 当前标准栈保留；架构边界待收敛 | 独立下载代理，服务于部分逐请求授权/隐藏存储源的受控内容路由。它不是普通 S3 上传下载的默认通道，详见第 3 节。 |

### 2.1 Edge 与 S3 直传的边界

必须区分“普通附件直连 S3”和“需要逐请求重新授权的受控内容”。

**普通上传：**

```text
Flutter / Web
    |
    | 先向 Backend 申请上传会话与 presigned PUT
    v
Backend（鉴权、额度、元数据和签名）
    |
    | 只返回有界控制数据
    v
Flutter / Web --------------------> Garage S3
                 直接上传对象字节
```

**普通下载：**

```text
Flutter / Web
    |
    | 请求 view_url
    v
Backend（检查对象归属和读取权限）
    |
    | 返回短期 presigned GET
    v
Flutter / Web --------------------> Garage S3
                 直接下载对象字节
```

公开资源使用配置的公开 S3 URL；适用短期授权窗口的受限资源先经 Backend 授权，再由客户端携带短期签名 URL 访问 S3。生产环境可以把客户端可达的 S3 endpoint 配置为 `https://s3.imboy.pub`。当前根 Compose 的默认值仍是 API 域名下的 `/s3` 代理路径；如部署采用独立 S3 域名，应在 `deploy/.env` 中显式设置 `IMBOY_GARAGE_PUBLIC_ENDPOINT`，并确认该域名的 TLS、CORS、DNS 和 Nginx vhost 均指向正确的 Garage 服务。不要把域名硬编码进业务代码。

**当前代码仍存在受控下载例外：**

- `attach_logic:view_url/2` 对部分 `group`、`channel`、`moment`、`talk_record` scope 使用下载票据路径，而不是直接返回 S3 URL。
- `attachment_download_handler` 对票据下载进行鉴权后重定向到 Edge。
- Edge 还承载 `/edge`、`/_avatar/:alias` 和 `/api/v1/talk-records/client-audio-source`；企业/客服内容也有使用受控票据和边缘内容路由的场景。
- Edge 的独立入口是 `priv/workers/download_edge.escript`。它向主 Backend 的内部授权端点请求有界 JSON，再从 Garage 拉取并向客户端流式转发正文。

因此，Edge 的准确描述是：

- 它不运行完整的 IMBoy Backend 应用。
- 正文不经过主 Backend BEAM。
- **正文仍会经过独立 Edge Erlang VM**；所以它不是客户端到 Garage 的直接 S3 传输。
- 它提供逐请求 ACL 重验、隐藏 Garage 签名 URL/对象定位以及 Range/HEAD 等受控下载语义。

Edge 在 2026-11-02 的 S3-only V3 改造中加入（提交 [f042686](https://github.com/imboy-pub/imboy/commit/f0426860511d94946fb030fcfd7299befda31b52)）；后续 [C07 清理](https://github.com/imboy-pub/imboy/commit/42213e1d95716d3e02b9ab2fbaf1717cff229340) 删除了旧的主 BEAM 正文流处理死代码。

**架构治理建议：** 普通附件继续统一走 S3 presigned PUT/GET。对群、频道、朋友圈、录音等 scope，应明确接受多长的签名 URL 授权窗口；只有确实要求下一次请求立即重新校验撤权、隐藏存储源的场景才保留 Edge。当前这些 scope 的直连/受控范围尚需按产品授权合同逐项确认，因此本次不删除 Edge，也不把它误写成所有附件下载的必需路径。

## 3. 特殊网关与音视频组件

| Compose 服务 | Profile / 选择方式 | 必要性与说明 |
|---|---|---|
| `prod_imboy_livekit` | `rtc`；由 `LIVEKIT_ENABLED=true` 选择 | 可选音视频媒体服务。信令/业务状态仍由 IMBoy Backend 管理，媒体由 LiveKit 转发。 |
| `prod_imboy_livekit_turn` | `prod-turn` | TURN/TLS 使用独立 TCP 5349，和默认 Nginx 443 方案配套。仅启用 embedded TURN 时使用。 |
| `prod_imboy_nginx_turn` | `prod-turn` | TURN 模式对应的 Nginx 网关变体。 |
| `prod_imboy_livekit_sni` | `prod-sni` | LiveKit TURN/TLS 监听共享 443 的特殊变体，加入专用 SNI 网络。 |
| `prod_imboy_nginx_sni` | `prod-sni` | SNI 模式下只监听 80 的 Nginx 变体，通过 PROXY protocol 接收真实客户端地址。 |
| `prod_imboy_haproxy` | `prod-sni` | 监听公网 TCP 443，读取 TLS SNI，将 TURN 域名转发到 LiveKit，其他 HTTPS 流量转发到 Nginx。 |
| `prod_imboy_enterprise_proof` | `enterprise-direct` | 企业 Direct Proof 的独立运行身份；凭据不注入普通 API 容器。只有启用对应企业能力时才启动。 |

默认网关、TURN 网关和 SNI 共享 443 网关是互斥拓扑，不是可以任意叠加的普通服务。生产安装应由 `deploy/install.sh` 根据 `LIVEKIT_TURN_ENABLED` 和 `LIVEKIT_SNI_ENABLED` 选择。不要手工同时启动默认 Nginx、TURN Nginx 和 SNI HAProxy 组合。

## 4. 可选监控与追踪组件

### 4.1 Monitoring

`monitoring` Profile 当前包含以下组件：

| 服务 | 用途 | 保留理由 / 启用条件 |
|---|---|---|
| `prod_imboy_prometheus` | 拉取 Backend、Pushgateway、Node Exporter、Postgres Exporter 指标并保存时序数据 | 监控栈的采集核心；不需要监控时不启动。当前保留 180 天 TSDB 数据。 |
| `prod_imboy_grafana` | Prometheus 指标仪表盘 | 查看应用、主机和数据库指标；依赖 Prometheus。 |
| `prod_imboy_pushgateway` | 接收短时任务推送的指标 | `scripts/lib/metrics_push.sh` 为备份结果和 TLS 检查提供推送入口；不使用这些运维指标时可不启用整组 monitoring。 |
| `prod_imboy_node_exporter` | 采集 Linux 宿主机 CPU、内存、文件系统和网络指标 | 宿主机仪表盘需要；使用 host PID 和只读根目录挂载，权限高于普通应用容器，应按安全边界评估。 |
| `prod_imboy_postgres_exporter` | 采集 PG 连接数、事务和统计视图 | PG 仪表盘需要。建议配置独立 `pg_monitor` 只读账号；当前 Compose 仍有回退到主数据库账号的兼容写法，后续应收紧。 |

Prometheus 和 Grafana 是监控主链；三个 Exporter/Pushgateway 是不同数据源的采集补充。不要因为它们都属于 monitoring 就认为每个生产实例都必须运行。

### 4.2 Uptrace

`uptrace` Profile 是独立可选的观测栈：

| 服务 | 用途 | 为什么保留 |
|---|---|---|
| `uptrace_pg_init` | 在现有 PG 中幂等创建 Uptrace 专用角色和数据库 | Uptrace 的 PG 初始化任务；不是常驻业务服务。 |
| `uptrace_clickhouse` | Uptrace 存储使用的 ClickHouse | Uptrace 存储依赖，持久化到独立数据目录。 |
| `uptrace_redis` | Uptrace 内部缓存 | 仅在 Uptrace 私有网络中使用；不是 IMBoy 业务栈引入 Redis。 |
| `uptrace` | Uptrace 控制台与接收服务 | 提供独立观测平台。 |
| `uptrace_otelcol` | 抓取 Backend `/metrics` 并通过 OTLP 转发 | 当前 `deploy/uptrace/otel-collector.yml` 配置只有 Prometheus Metrics Pipeline；不能据此宣称已经采集 Traces 或 Logs。 |

Uptrace 不属于 IMBoy 核心业务依赖。不开启时，核心 IM 服务不应依赖 ClickHouse、Redis 或 Uptrace。

## 5. 开发、测试与 API 文档服务

| 服务 | 环境/Profile | 用途与保留理由 |
|---|---|---|
| `imboy_pg18`、`garage` | `dev` | 本地开发数据库和对象存储。 |
| `imboy_backend`、`imboy_edge` | `api` | 本地 API 与当前受控内容路由的运行环境。 |
| `imboy_admin` | `admin` | 本地管理后台。 |
| `imboy_nginx` | `gateway` | 本地多域名反向代理、S3 和 Edge 路由。 |
| `imboy_widget` | `widget` | 本地客服 Widget 联调；按需构建和启动。 |
| `imboy_livekit` | `livekit` | 本地 RTC 联调。 |
| `api_docs` | `docs` | Swagger UI，挂载仓库的 `api/openapi.yaml`，供开发者查看和调试 REST API。它不属于业务运行依赖，但对二次开发和接口核对有价值，**保留**。默认宿主机端口为 8081，避免与 Nginx 默认 8080 冲突。 |

本地开发推荐使用 `bash scripts/dev_setup.sh`，它负责组合默认的 dev、gateway、api、admin 服务。Widget、LiveKit 和 API Docs 按需开启。

测试服务全部使用独立项目和数据：

| 服务 | Profile | 用途 |
|---|---|---|
| `test_pg18`、`test_garage`、`test_backend`、`test_edge` | `test` | 隔离测试的数据库、对象存储、API 和受控内容路由。 |
| `test_livekit` | `test-rtc` | 测试 RTC 服务。 |
| `test_prometheus` | `test-monitoring` | 测试 Prometheus 对测试 Backend 的抓取。 |
| `test_uptrace_pg_init`、`test_uptrace_clickhouse`、`test_uptrace_redis`、`test_uptrace`、`test_uptrace_otelcol` | `test-uptrace` | 在测试 project/network/volume 内运行独立 Uptrace 依赖，避免连接生产 PG 或复用生产观测数据。 |

测试服务不是生产基础服务的重复部署；它们是隔离测试的资源边界。由于目前所有环境共用一个 Compose 文件，服务名需要保持唯一，所以带有 `test_` / `prod_` 前缀。若未来按环境拆分 Compose 文件，才适合统一简化服务名。

## 6. configs、networks 和 volumes 不是服务

`configs:`、`networks:`、`volumes:` 是配置注入和资源声明，不会各自创建业务容器。

当前关键 configs：

| Config | 用途 | 处理建议 |
|---|---|---|
| `test_prometheus_config` | 测试 Prometheus 的最小抓取配置 | 测试专用，保留。 |
| `edge_health_vm_args` | Edge 健康探测使用的短命 Erlang VM 参数 | 开发和生产共用，保留。 |
| `garage_config` | 开发 Garage 配置，包含本地 S3 Website | 与生产配置有实际差异，保留。 |
| `prod_garage_config` | 生产 Garage 配置，不启用开发用 S3 Website | 保留。 |
| `prod_haproxy_config` | SNI 模式的 HAProxy TCP/SNI 路由 | 只在 `prod-sni` 使用，保留。 |
| `prod_sni_nginx_realip` | 信任指定 HAProxy 地址并读取 PROXY protocol | 只在 SNI 模式使用，保留。 |

卷和网络承担数据隔离与兼容合同。尤其 PostgreSQL 数据卷、Garage 数据目录、Backend runtime/log、Prometheus/Grafana 数据和 Uptrace ClickHouse 数据，不能为了减少 YAML 行数而随意改名或删除。

## 7. 生产资源规划

### 7.1 主机最低配置与建议配置

当前部署手册的资源基线：

| 部署组合 | 最低基线 | 建议配置 |
|---|---:|---:|
| 核心生产栈（不含 Uptrace） | 4 GB RAM / 10 GB 磁盘 | 8 GB RAM / 20 GB 磁盘 |
| 核心栈 + Uptrace | 8 GB RAM / 20 GB 磁盘 | 16 GB RAM / 40 GB 磁盘 |

这些是低负载部署的主机容量基线，不是容器空闲内存实测值，也不代表任意用户量、附件量或音视频并发都能满足。生产容量仍需按实际在线连接数、消息量、附件存储增长、备份窗口和保留周期压测。

### 7.2 Compose 中配置的容器内存上限

以下是当前生产 Compose 的默认 memory limit，不是启动后必然消耗的内存：

| 服务 | 默认上限 |
|---|---:|
| PostgreSQL | 4096 MiB |
| Backend | 8192 MiB |
| Garage | 1024 MiB |
| Admin | 256 MiB |
| Widget | 128 MiB |
| LiveKit（各生产形态） | 768 MiB |
| Prometheus | 1024 MiB |
| Grafana | 512 MiB |
| Pushgateway | 128 MiB |
| Node Exporter | 128 MiB |
| Postgres Exporter | 128 MiB |
| Uptrace ClickHouse | 4096 MiB |
| Uptrace | 2048 MiB |

Edge、Nginx、Certbot、HAProxy、Uptrace Redis 和 Collector 当前没有显式 memory limit。不要把表中上限简单相加后当作主机最低内存：上限不是预留量，服务也不会一启动就占满上限。反过来，缺少上限也不代表资源消耗为零；后续应根据实际 `docker stats` / cgroup 数据补充观测后再设置限制。

### 7.3 磁盘规划

- PostgreSQL、Garage 是业务数据增长的主要来源；附件容量必须按业务规模单独规划，10 GB 只是基础安装底线。
- Backend、Nginx 的业务日志和访问日志有独立持久化目录；日志轮转上限不等于业务数据备份。
- Prometheus 当前配置保留 180 天时序数据，启用 monitoring 后应额外评估 TSDB 磁盘增长。
- Uptrace 启用后增加 ClickHouse 持久化目录，部署手册建议至少 20 GB 磁盘，推荐 40 GB。
- 正式部署必须将备份放到独立于当前数据盘的存储位置，并真实演练恢复。

### 7.4 按需启用，避免不必要的资源消耗

- 不使用 RTC：不要启用 `rtc` / `LIVEKIT_ENABLED`。
- 不需要监控：不要启用 `monitoring`。
- 不需要 Uptrace：保持 `UPTRACE_ENABLED=false`。
- 不需要企业独立 Proof：不要启用 `enterprise-direct`。
- 不需要本地 Widget 联调：开发环境不要启用 `widget`。
- API Docs 仅开发/接口核对时启动，不属于生产核心服务。

## 8. 清理结论与后续治理

本次服务审计没有发现可以直接删除且没有代码、测试、脚本或运维消费者的服务：

- Pushgateway 有备份/TLS 指标生产者。
- Node Exporter、Postgres Exporter 被 Prometheus 配置和监控面板使用。
- Test Prometheus 和 Test Uptrace 是隔离测试能力。
- Uptrace 的 ClickHouse、Redis、PG init 和 Collector 是其运行依赖。
- SNI 三个服务构成一套完整的互斥网关拓扑。
- API Docs 是独立开发工具，不是多余的业务容器。

因此本次不为减少服务数量而删除这些组件；它们保持可选，默认不启动。后续真正值得做的清理顺序：

1. 先冻结附件各 scope 的直连 S3 授权窗口；明确哪些业务确实需要 Edge 逐请求撤权。
2. 将普通附件下载统一到 S3 presigned GET；只有仍需强撤权/隐藏 origin 的业务保留 Edge。
3. 依据实际使用情况收紧 Postgres Exporter 的只读账号，补齐 Edge/Redis/Collector 等服务的资源观测。
4. 在安装器和脚本完成迁移后，废弃 `pro` 兼容 Profile，并统一 `rtc`、`test-rtc`、`uptrace`、`test-uptrace` 命名。
5. 最后再评估将 dev/test/prod 拆分为多个 Compose 文件；拆分前不要只改服务名或卷名。

本页与代码不一致时，以当前 Compose、真实代码和测试为准，并更新本页；不要把“计划迁移”写成“已经完成”。
