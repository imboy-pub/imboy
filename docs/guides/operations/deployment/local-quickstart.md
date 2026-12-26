# 零基础本地上手 / Local quickstart for beginners

> 目标：**不装 Erlang、不装 Bun、不手改配置文件**，按「装 Docker → clone → 跑一个脚本」三步在本机跑起 IMBoy（PostgreSQL + 对象存储 + 后端 + 管理后台 + 网关）。
> Goal: bring up the whole local stack in three steps (install Docker, clone, run one script) with no host Erlang/Bun and no manual config editing.
>
> 需要更细的配置、数据保留策略、手机联调、宿主源码调试 → [本地开发指南](./local-development.md)。
> 要装到服务器对外提供服务 → [部署 README](../../../../deploy/README.md) → [Day-1 部署](./day1-quickstart.md)。

---

## 0. 先看结果：跑起来以后你能打开什么

| 入口 | 地址 | 用途 |
|---|---|---|
| 管理后台 | <http://admin.localhost:8080> | 首次进 `/setup` 创建第一个超级管理员 |
| 后端 API | <http://api.localhost:8080/api/v1/init> | 后端初始化接口 |
| 公开文件 | `http://files.localhost:8080/<object-key>` | 附件匿名下载 |
| 可选：客服 Widget | <http://cs.localhost:8080/v1/loader.js> | 加 `--with-widget` 才有 |
| 可选：音视频 | `ws://rtc.localhost:8080` | 加 `--with-livekit` 才有 |

默认只启动 **5 个容器**：PostgreSQL、Garage（S3 对象存储）、后端、管理后台、Nginx 网关。
本地栈**不含** Prometheus / Uptrace 等监控组件。

### 会占用哪些本机端口

全部只绑在 `127.0.0.1`（`.env` 的 `IMBOY_BIND_ADDR`），同网段的其他机器访问不到，适合本机试跑。

| 端口 | 服务 | 什么时候用 |
|---|---|---|
| `8080` | Nginx 网关（所有域名入口） | 默认就有；浏览器访问后台/API 都走它 |
| `4323` | PostgreSQL | 想用 psql / 图形客户端连库时 |
| `3900` | Garage S3 | 需要用 S3 客户端直连对象存储时 |
| `9800` | 后端容器直连端口（绕过网关） | 调试接口、排查网关问题时 |
| `7881`（TCP）、`50000-50200`（UDP） | LiveKit 音视频 | 仅 `--with-livekit` |

端口被占用时不需要改 compose 文件，改 `.env` 里对应的 `NGINX_HTTP_PORT` / `IMBOY_PG_HOST_PORT` / `GARAGE_S3_PORT` / `IMBOY_API_HOST_PORT` 即可（见第 7 节）。

---

## 1. 准备依赖（只需一次）

### 硬件

| 项 | 建议 |
|---|---|
| 内存 | 空闲 6 GB 以上。只有 PostgreSQL 设了 4 GB 上限，Docker 总内存给到 8 GB 最稳 |
| 磁盘 | 空闲 10 GB 以上（基础镜像 + 首次构建层） |
| 网络 | 首次启动要联网：拉基础镜像、下载前端源码、编译后端 |

### 软件

只需要 **Docker**（自带 Compose）和 **OpenSSL**。宿主机**不需要** Erlang / Elixir / Bun / Node。

| 系统 | 怎么装 |
|---|---|
| macOS | 装 [Docker Desktop](https://docs.docker.com/desktop/install/mac-install/)；OpenSSL 系统自带 |
| Windows | 装 [Docker Desktop](https://docs.docker.com/desktop/install/windows-install/)（WSL2 后端），并全程在 **Git Bash** 里执行命令（Git for Windows 自带 openssl） |
| Linux | 装 Docker Engine + `docker-compose-plugin`；`openssl` 一般已装（`sudo apt install openssl`） |

装完确认这三条都通过（Mac/Windows 先打开 Docker Desktop，等托盘图标显示 Running）：

```bash
docker --version
docker compose version    # 需要 v2.23.1 或更新
docker info > /dev/null && echo daemon-ok
```

> **版本要求**：Docker Engine / Docker Desktop **24+**，Compose **v2.23.1+**。
> Docker Desktop 与官方 `docker-compose-plugin` 现在的版本都满足；只有很老的发行版仓库包会低于这条线。
> 低于 v2.23.1 时 Garage 的内联配置（`configs.content`）解析不到，容器会在启动阶段报错。
> 脚本启动前会逐项检查 `docker`、`openssl`、Compose 版本和 Docker 守护进程，任一项不满足就停下来告诉你缺什么，不会半启动。

---

## 2. 拿到代码

```bash
git clone https://github.com/imboy-pub/imboy.git
cd imboy
```

备用镜像仓（内容同步，只是入口不同）：

```bash
git clone https://gitcode.com/imboy/imboy.git && cd imboy
git clone https://gitee.com/imboy-pub/imboy.git && cd imboy
```

没装 git：在仓库页点 **Code → Download ZIP**，解压后 `cd` 进目录即可。

**后面的命令全部在这个仓库根目录执行**（判断方法：当前目录下能同时看到 `docker-compose.yml` 和 `scripts/`）。

---

## 3. 镜像怎么来（不用手动准备）

Docker 镜像分两类，**都由脚本自动处理**，你不需要执行 `docker build`：

| 镜像 | 来源 | 说明 |
|---|---|---|
| `imboy/pg18:3.7.0-2` | 从 Docker Hub 拉取 | PostgreSQL 18.7 + PostGIS / TimescaleDB 2.32.3 / pgvector 1.0.0 / pg_jieba |
| `dxflrs/garage`、`nginx` | 从 Docker Hub 拉取 | 对象存储与网关 |
| `imboy-backend:local`、`imboy-admin:local` | **本机构建** | 首次启动自动编译；后端不依赖宿主机 Erlang |
| `livekit/livekit-server` | 从 Docker Hub 拉取 | 仅 `--with-livekit` 时才拉 |

> 已有 PostgreSQL 数据卷：换镜像不会自动升级库内 TimescaleDB 或 pgvector。先备份并在副本上验证
> 扩展升级，再切换；参见 [PG18 镜像说明](../../../../docker/README.md)。

两种例外情况：

**① 拉不到 `imboy/pg18`（网络受限 / 触发限流）** —— 本机自己构建同名镜像：

```bash
docker build -f docker/pg18_Dockerfile -t imboy/pg18:3.7.0-2 .
```

**② 你已经有验证过的镜像** —— 在 `.env` 里指名，然后跳过构建：

```bash
# .env
BACKEND_IMAGE=your-registry/imboy-backend:verified-tag
ADMIN_IMAGE=your-registry/imboy-admin:verified-tag
```

```bash
bash scripts/dev_setup.sh --no-build
```

> 用 Widget 时再加 `WIDGET_IMAGE`。镜像 tag 必须真实存在，不能只按 `VERSION` 猜。
> 有本地管理后台检出时，可设 `IMBOY_FRONTEND_CONTEXT=../imboy-admin-frontend` 用本地源码构建。

---

## 4. 一条命令启动

```bash
bash scripts/dev_setup.sh
```

它按顺序做三件事，**期间不需要你编辑任何文件**：

1. **检查依赖** —— Docker 是否安装、Compose 是否 ≥ v2.23.1、守护进程是否在跑、openssl 是否可用。任一项不满足会直接告诉你缺什么。
2. **准备 `.env`** —— 没有就从 `.env.example` 复制一份（权限 600），并**随机生成两个数据库密码**；已有 `.env` 则原样保留，绝不复写你填过的值。
3. **构建并启动** —— 同一次执行继续完成：初始化 Garage 桶、按顺序启动、逐个等服务健康检查通过、最后打印容器状态。

首次执行要拉镜像并编译后端，**耗时取决于网络和机器**；之后再启动会快很多（加 `--no-build` 连编译也跳过）。

想先只做前两步、不启动容器：

```bash
bash scripts/dev_setup.sh --check
```

### `.env` 文件在哪？要填什么？

**只有一个 `.env`，就在仓库根目录**（与 `docker-compose.yml` 同级）。逐服务各建一份 `.env` 是常见误解 —— 本地栈没有这回事：

| 文件 | 用途 | 需要你创建吗 |
|---|---|---|
| `.env`（仓库根） | 本地 Compose 栈的全部变量 | **不用**，脚本从 `.env.example` 复制并补齐密钥 |
| `.env.local.example` | 宿主源码调试（`start_node.sh`）的额外变量 | 不用，跑容器栈用不到 |
| `deploy/.env.example` | 服务器部署变量 | 不用，那是 `deploy/install.sh` 的事，别拿来跑本地 |

**要填的内容：默认一个都不用填。** 下表说明谁负责填：

| 变量 | 谁初始化 | 说明 |
|---|---|---|
| `IMBOY_PG_PASSWORD`<br>`IMBOY_PG_PRO_PASSWORD` | 脚本随机生成 | Compose 解析时**两个都必须非空**；填了 pro 密码也**不会**启动 pro 数据库。若本机已有 `imboy_pg18_data` 数据卷而 `.env` 缺密码，脚本会报错要求填回原密码，不会静默换新密码 |
| `GARAGE_RPC_SECRET`<br>`IMBOY_GARAGE_ACCESS_KEY`<br>`IMBOY_GARAGE_SECRET_KEY` | `dev_setup.sh` 自动补齐 | Garage 内部 RPC 与访问密钥；只补空值，不覆盖已有值 |
| `LIVEKIT_API_KEY` / `LIVEKIT_API_SECRET` | 模板固定 `devkey` + 自动补 secret | 仅 `--with-livekit` 用到 |
| `IMBOY_JWT_KEY`、`IMBOY_POSTGRE_AES_KEY`、`IMBOY_ADM_COOKIE_SECRET`、`IMBOY_PASSWORD_SALT`、`IMBOY_SOLIDIFIED_KEY(_IV)` | 留空即可 | **local/dev 留空会使用稳定默认值**；`pro/prod` 才强制显式赋值（否则启动 fail-fast） |
| `IMBOY_LOGIN_RSA_*_FILE` | 留空即可 | local 用 `priv/dev_keys/` 下持久化的默认密钥文件 |
| `BIGMODEL_API_KEY`、短信 / 推送 / SMTP | 留空 | 只有启用对应功能才需要 |

脚本补齐后，`.env` 里被自动填好的部分是这个形状（下面全是占位符，脚本写进去的是随机串）：

```bash
IMBOY_PG_PASSWORD=<32 位十六进制随机串>
IMBOY_PG_PRO_PASSWORD=<32 位十六进制随机串>
GARAGE_RPC_SECRET=<64 位十六进制随机串>
IMBOY_GARAGE_ACCESS_KEY=GK<32 位十六进制随机串>
IMBOY_GARAGE_SECRET_KEY=<64 位十六进制随机串>
LIVEKIT_API_KEY=devkey
LIVEKIT_API_SECRET=<64 位十六进制随机串>
IMBOY_JWT_KEY=          # 本地留空 = 稳定默认值
```

`<...>` 不是要你替换的字面量 —— 那是脚本生成的内容，你看到真实随机串说明已经就绪。`.env` 已在 `.gitignore` 中，别把真实密钥（`BIGMODEL_API_KEY` 之类）提交进仓库。

改端口、改域名、换镜像时才需要动 `.env`（模板里每一项都有注释）。**生产不要用这个 `.env`**，生产配置是 `deploy/.env`，见 [Day-1 部署](./day1-quickstart.md)。

---

## 5. 怎么确认真的起来了

脚本自带健康检查：最后一步会等到后端 `/readyz`、后台 `/health` 都返回成功才打印 `Selected services are ready`。看到这一句就说明服务已经可用，不只是"容器在跑"。

再手工验三件事（命令可直接复制；用 `Host` 头不依赖 hosts 配置）：

```bash
# ① 后端就绪探针 → 期望输出 200
curl -sS -o /dev/null -w '%{http_code}\n' -H 'Host: api.localhost' http://127.0.0.1:8080/readyz

# ② 管理后台健康检查 → 期望输出 200
curl -sS -o /dev/null -w '%{http_code}\n' -H 'Host: admin.localhost' http://127.0.0.1:8080/health

# ③ 容器状态 → 期望 SERVICE 列为 imboy_pg18 / garage / imboy_nginx / imboy_backend / imboy_admin，
#    5 行 STATUS 都是 healthy（NAME 列带目录名前缀属正常）
docker compose --profile dev --profile gateway --profile api --profile admin ps
```

**最后一步（只需要做一次）**：浏览器打开 <http://admin.localhost:8080/setup>，按向导创建第一个超级管理员，然后用它登录后台。

> `*.localhost` 在 Chrome / Safari / Edge 里通常自动解析到本机。若浏览器打不开而上面 `curl` 返回 200，说明是域名解析问题：给 `api.localhost`、`admin.localhost`、`files.localhost` 各加一条 `127.0.0.1` 的 hosts 记录即可。

---

## 6. 停止与再次启动

```bash
# 停止（容器和数据卷都保留，下次启动数据还在）
bash scripts/dev_setup.sh --stop

# 再次启动（镜像已构建，跳过编译更快）
bash scripts/dev_setup.sh --no-build

# 想连编译一起重来
bash scripts/dev_setup.sh
```

数据放在命名卷 `imboy_pg18_data` 和 `garage_data` 里。

> ⚠️ **同一台机器只跑一份本地栈**。容器名 `imboy_pg18` 与卷名 `imboy_pg18_data` 是固定的（改名等于丢库），另 clone 一份再启动会直接撞名、或误用另一份的数据卷。想并行试不同分支，请改 `IMBOY_BIND_ADDR`/端口并显式设 `COMPOSE_PROJECT_NAME`，或干脆一次只留一份。

> ⚠️ **不要执行 `docker compose down -v`**。`-v` 会删除数据卷，等于清库；想彻底重置时先想清楚是否还要里面的数据。

---

## 7. 常见失败对照表

| 现象 | 原因 | 处理 |
|---|---|---|
| `Cannot connect to the Docker daemon` | Docker 没启动 | 打开 Docker Desktop（Windows/macOS）或 `sudo systemctl start docker`（Linux），等状态变 Running |
| `Compose 版本过低` / `unknown flag: --wait` | Compose < v2.23.1 | 升级 Docker Desktop，或安装新版 `docker-compose-plugin` |
| `Bind for 127.0.0.1:8080 failed: port is already allocated`（部分版本显示 `0.0.0.0:8080`） | 端口被别的程序占用 | 在 `.env` 里改 `NGINX_HTTP_PORT=18080` 并同步 `IMBOY_BASE_URL` / `IMBOY_WS_URL`；PostgreSQL 占用改 `IMBOY_PG_HOST_PORT`；Garage 改 `GARAGE_S3_PORT`；后端直连端口改 `IMBOY_API_HOST_PORT`（9800） |
| 浏览器返回 **421 Misdirected Request** | 访问用的 Host 不在网关允许列表里 | 用 `admin.localhost:8080` 这类配置中的域名访问；换域名要同步改 `.env` 的 `*_DOMAIN` 与公开 URL |
| `password authentication failed for user "imboy_user"` | 数据卷里已存在旧密码，改 `.env` **不会**改卷内账号密码 | 把 `.env` 的 `IMBOY_PG_PASSWORD` 改回原密码；确实要换密码需进容器 `ALTER USER`，不要直接删卷 |
| `Conflict. The container name "/imboy_pg18" is already in use` | 同一台机器上已有另一份本地栈在跑 | `docker ps` 找到它，到对应目录执行 `bash scripts/dev_setup.sh --stop`；不要为了启动新的去删正在用的数据卷 |
| 拉 `imboy/pg18` 失败 / `toomanyrequests` | 网络受限或触发 Docker Hub 限流 | 重试；配置镜像加速器；或本地构建：`docker build -f docker/pg18_Dockerfile -t imboy/pg18:3.7.0-2 .` |
| `no matching manifest for linux/arm64` | 该镜像没有你的 CPU 架构 | 换官方多架构镜像，或改用 amd64 机器 / 开启仿真 |
| 构建或启动中途被 Killed / 卡在 `waiting for health` | Docker 可用内存不足（PG 上限 4 GB） | Docker Desktop → Settings → Resources 把内存调到 ≥ 8 GB 后重试 |
| 首次构建很慢、长时间无输出 | 正在下载前端源码并编译后端 | 属正常；想跳过编译用 `--no-build`（需已有镜像） |
| 需要看后端为什么起不来 | — | `docker compose --profile dev --profile api logs --tail=200 imboy_backend` |

排查通用顺序：先看 `docker compose --profile dev --profile gateway --profile api --profile admin ps` 里谁不是 `healthy`，再看那个服务的 `logs`。

---

## 8. 下一步

| 想做的事 | 命令 / 文档 |
|---|---|
| 加音视频（LiveKit） | `bash scripts/dev_setup.sh --with-livekit` |
| 加客服 Widget | `bash scripts/dev_setup.sh --with-widget` |
| 只起 PG/Garage/网关，后端在宿主机跑 | `bash scripts/dev_setup.sh --infra-only`，再按[本地开发指南](./local-development.md#宿主机源码调试)构建宿主节点 |
| 改代码、跑测试、多环境配置 | [本地开发指南](./local-development.md) |
| 各服务职责与资源占用 | [Compose 服务清单](./compose-services.md) |
| 部署到服务器 | [部署 README](../../../../deploy/README.md) → [Day-1 部署](./day1-quickstart.md) |
