# 自动化部署脚本使用手册

> 适用版本：imboy v1.0.0-rc.1+
> 脚本位置：`scripts/imboy-deploy.sh`
> 配置模板：`scripts/.env.deploy.example`
> 适用路径：宿主机 / SSH release 发布；首次 Docker Compose 客户安装使用
> [`deploy/install.sh`](../../../../deploy/README.md)，配置放在 `deploy/.env`，两套配置不可互抄。

---

## 运维处置卡片（owner / 止损 / 回滚）· W3-A04

| 要素 | 值 |
|---|---|
| **Owner** | IMBoy Ops（待用户指名，指名后替换本行） |
| **Escalation** | ① IMBoy Ops 值班 → ② 待指名平台负责人（IM/电话占位）→ ③ 脚本本身缺陷提 issue 到 imboy 仓（附 `--verbose` 日志） |

### 止损线（量化，触发即回滚）

- **自动止损**（脚本内置，无需人工）：smoke 验证失败 / 新节点 40s 未就绪 /
  nginx 切换失败——脚本自动恢复 symlink/vhost（见"失败语义（不变量）"）。
- **人工止损**：nginx 切换成功后 **10 分钟观察窗**内，5xx > 1%（5 分钟窗口）
  或消息投递 p99 > 1s 持续 5 分钟，或 WS 连接较切换前掉 > 50%——立即执行
  下方回滚，不在新节点上排障。

### 回滚（紧急回滚 = nginx 切回旧色节点）

```bash
bash scripts/imboy-deploy.sh rollback
```

前提：旧节点仍在运行且身份通过核验。若此前做过 Journal 重签、旧槽已停机，不要手动启动旧包；
按「常见问题 → 回滚时旧节点未运行」选择反向重签或降版恢复。回滚后确认指标回绿再收尾。

---

## 概述

`scripts/imboy-deploy.sh` 是统一的部署入口，支持两种模式：

| 模式 | 命令 | 说明 |
|------|------|------|
| **全量部署** | `bash scripts/imboy-deploy.sh all -l` | api + admin + cs + web（后端恰一次，迁移在 api 内），一步到位 |
| **增量部署** | `bash scripts/imboy-deploy.sh <组件>` | 按需只部署某个组件 |

服务器地址、端口和 Key 写在默认的 `scripts/.env.deploy`，也可用 `--env-file PATH`
选择一套独立客户配置，敏感配置不在命令行逐项传递。

---

## 首次配置（只做一次）

### 1. 生成配置文件

```bash
cp scripts/.env.deploy.example scripts/.env.deploy
$EDITOR scripts/.env.deploy   # 填写真实值
```

### 2. 配置项说明

```bash
# ── 服务器 SSH ────────────────────────────────────────────
SERVER_HOST=your.server.ip   # 服务器 IP 或域名
SERVER_PORT=22               # SSH 端口
SERVER_USER=root             # SSH 用户

# ── Erlang 后端 ───────────────────────────────────────────
# all、api 及包含后端的 cs：版本取自发布 Git 提交的 VERSION，无需配置。
# 独立 admin、cs --skip-backend、migrate、rollback：执行时请显式提供 DEPLOY_VSN。
# 注意：不要写成空的 DEPLOY_VSN=（会覆盖后端自动派生的版本并导致校验失败）。
# DEPLOY_VSN=1.0.0-rc.1
DEPLOY_NODE_NAME=                                  # 留空推荐；只可断言本次派生短名（不含 @host），不是改名入口
DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE=~/.config/imboy/customer/plugin-signing-public.raw  # 32 字节 Ed25519 raw 公钥
DEPLOY_PROJECT_DIR=/www/wwwroot/imboy-api          # 服务器上项目工作目录
DEPLOY_BRANCH=main                                 # 部署分支
DEPLOY_BLUE_PORT=9800                              # 蓝槽端口（脚本按 Nginx 活动 upstream 识别当前色）
DEPLOY_GREEN_PORT=9801                             # 绿槽端口
DEPLOY_LEGACY_PORT=                                # 旧单节点 upstream 端口（首次割接用，可空）
DEPLOY_LEGACY_RELEASE_DIR=                         # 旧单节点 release 目录（首次割接恢复点，可空）
DEPLOY_COOKIE=<your-random-cookie>                 # Erlang 节点 cookie（随机值，经 secrets 注入，严禁写死）
NGINX_CONF=/path/to/nginx/pro.conf                 # nginx 配置文件路径
API_DOMAIN=api.domain.com                          # API 对外域名（省略时从 NGINX_CONF 文件名推导）
PRODADM_CONF=/path/to/nginx/admin.conf             # Admin API vhost 配置路径
DEPLOY_STOP_OLD=true                               # 完整迁移必须停旧；不公开 --no-migrate
DEPLOY_TSID_DC_ID=1                                # TSID 数据中心 ID（default: 1）
DEPLOY_TSID_DC_BITS=3                              # TSID DC 位宽（全集群一致，0..10，default: 3）
DEPLOY_TSID_BLUE_NODE_ID=1                         # 蓝槽 TSID node_id（两色必须不同）
DEPLOY_TSID_GREEN_NODE_ID=2                        # 绿槽 TSID node_id
DEPLOY_LEGACY_STOP_ACK=                            # 首次 legacy 割接停写确认（I-CONFIRM-OLD-WRITER-STOPPED）
DEPLOY_EXPAND_MIGRATIONS=""                        # 切流前 expand 迁移清单（留空 = 自动模式）
DEPLOY_START_AUTO_MIGRATE=false                    # 只给批准的可加迁移选择在线候选启动时执行
DEPLOY_SALES_RELEASE=true                          # 销售版频道/支付门禁
DEPLOY_E2EE_MODE=disabled                          # disabled / optional / compliance / required
DEPLOY_FEATURE_E2EE=false                          # 一期默认关闭，不降级原有强制加密政策
DEPLOY_TEXTGUARD_MODE=legacy                       # 一期仅本地敏感词；shadow / rust 需明确启用
DEPLOY_JOURNAL_DATA_DIR=/var/lib/imboy/journal     # Journal 数据目录（绝对路径；留空 = 以服务器 sys.pro.config 为准）

# ── 管理后台 ─────────────────────────────────────────────
ADMIN_BUILD_DIR=../../imboyadmin                   # 本地 admin 源码目录（相对 scripts/；imboyadmin 与 imboy 同级）
ADMIN_REMOTE_DIR=/www/wwwroot/prodadm.domain.com   # 服务器上静态文件目录
ADMIN_DOMAIN=prodadm.domain.com                    # Admin 对外域名（省略时从 ADMIN_REMOTE_DIR basename 推导）

# ── Flutter Web ──────────────────────────────────────────
WEB_BUILD_DIR=/path/to/imboyapp                    # 本地 Web 源码目录（绝对路径，需已安装 Flutter 依赖）
WEB_DOMAIN=web.domain.com                          # Web 独立域名（省略默认 web.imboy.pub）
# WEB_REMOTE_ROOT=/www/wwwroot/web.domain.com      # 可选；不设置则跟随 /www/wwwroot/<WEB_DOMAIN>

# ── 数据库 ────────────────────────────────────────────────
DB_CONTAINER=prod_imboy_pg18   # Docker 容器名
DB_NAME=imboy_pro              # 数据库名
DB_USER=imboy_user             # 数据库用户

# ── 客服托管 Widget（cs / all）────────────────────────────
# 见下文「客服 Widget 部署（cs）· 专属配置项」：CS_WIDGET_DOMAIN / CS_BUILD_DIR /
# CS_REMOTE_ROOT / CS_NGINX_CONF / CS_CERT_FULLCHAIN / CS_CERT_KEY / CS_SMOKE_SHOP_ORIGIN
```

> `.env.deploy` 已加入 `.gitignore`，不会提交到仓库。

旧命令中的服务器地址迁移为 `SERVER_HOST`；独立组件的目标版本用 `DEPLOY_VSN` 指定，含 Backend 的发布从提交获取版本。旧 `-v` 对应统一入口末尾的 `-v`。

### 生产 Backend 的源码与节点身份

`api`、`all` 和实际部署 Backend 的 `cs` 使用干净检出中的完整 40 位 Git 提交 SHA。
节点名默认为 `prod_<该 SHA 的前 9 个小写十六进制字符>@127.0.0.1`，与版本号、蓝绿端口和
上一次发布名无关。例如，SHA 以 `a833bb49f` 开头，节点名就是 `prod_a833bb49f@127.0.0.1`。
`DEPLOY_NODE_NAME` 通常留空。显式值为 `prod_` 加本提交前 9–40 位小写十六进制字符，不含 `@host`。
Shell 和配置文件同时提供非空值时必须一致。旧槽与回退目标按各自制品的完整提交和节点名核验，前缀长度可以不同。
省略 `DEPLOY_VSN` 时使用候选提交的 `VERSION`；如配置，只能断言同一版本。命令不改写 `VERSION` 或 relx 配置。

- 本地发布（`-l`）通过 `git archive` 上传该提交；普通远端发布仅接受与该提交完全相同的
  `DEPLOY_BRANCH`。两种模式都不接受暂存、未暂存或未跟踪改动作为发布内容，不支持以
  `IMBOY_DEPLOY_ALLOW_DIRTY` 或 `IMBOY_DEPLOY_OFFLINE_WORKTREE` 放行。
- 已有槽位与事务绑定须可核对完整 SHA 和实际节点，不能只比较版本号或九位前缀。
  同前缀不同 SHA、SHA/配置/运行身份不符、发布事务绑定冲突，都在停旧或切流前拒绝。
- 不要在生产运行时配置里用 `VMARGS_PATH`、`RELX_CONFIG_PATH` 或额外 Erlang 参数绕开
  已绑定的 release 配置。停旧前和启动时均核对配置来源，切流前再核对实际就绪节点名。
- 首次接管同主机的非 `prod_<sha9–40>` 形态的历史 Journal 节点，须使用显式 `api --offline`
  （也可用 `all --offline -l`）并通过归属验证；支持新旧节点名长度不同（上限 255 字符），
  不能靠给 `DEPLOY_NODE_NAME` 填旧值绕过，详见下文「Journal 数据目录与节点名」。
- 旧固定名 `prod_<9–40位hex>` 若与该旧包自己的 `etc/source-head` 不对应，脚本会拒绝接管，
  包括自动转离线的 `all -l` 和显式 `--offline`。离线时可诊断 Git 祖先关系、活动进程及
  Journal 落盘成员是否一致，但这些不是旧包制品来源、停机续跑或回退的证明；即使全部吻合，
  仍在启停、重签与切流前拒绝（`identity_diagnostic=historical_fixed_name_unverified`）。

The production Backend node is `prod_<first 9–40 hex characters of the full release commit>@127.0.0.1`.
The default prefix length is nine. Use a clean checkout. Nonempty shell and file assertions must match and omit the host.
Verify each slot against its own full commit and prefix length, including on rollback.
A legacy Journal identity requires explicit offline maintenance and identity verification.
A historical `prod_<sha9–40>` name that disagrees with its own release's recorded commit is not eligible
for automated takeover, including in offline mode. Matching observations are diagnostic only.
A rollback binds to the historical target release's own commit and node, never the current checkout.

每个发布提交中的 `VERSION` 与 `relx.config` 必须事先一致；入口不重写。
服务器未提供独立 `relxpro.config` 时，构建使用提交的 `relx.config`。若显式提供，
文件必须是普通文件并且只声明一个同版本的 IMBoy release。两份配置在编译和停旧前校验，
生效文件按字节复制到该次隔离构建目录，源码/生效 SHA-256 分别记入制品的
`etc/release-relx-inputs.sha256`。不接受动态 `relx.config.script` 或试图靠自动改版本补错。

销售版还必须为每套客户配置独立的 `DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE`：
它是 32 字节 Ed25519 raw 公钥，脚本只把公钥安装进新 release，私钥不得进入仓库或服务器。

`DEPLOY_JOURNAL_DATA_DIR` 指定 Journal（WAL）数据目录的绝对路径：api 发布把它写进候选
release 的 `{imboy_journal, data_dir}`（整块缺失则补标准块），同时确保 `{imboy, [...]}`
里有 Journal projector 必需的 `{projector_callback, msg_journal_c2c_projector_callback}`
（代码无缺省），服务器 `config/sys.pro.config` 不动，并在启动候选前建好目录。留空时以服务器 `sys.pro.config` 为准；Journal 块缺失或
`data_dir` 不是绝对路径时，发布在停旧节点之前拒绝——新节点 boot 会以
`journal_data_dir_must_be_absolute` 拒启，而 `api --offline` 维护升级到那一步不会自动回退。

多客户部署建议把配置放在仓库外并限制读取权限：

```bash
mkdir -p ~/.config/imboy/deploy
cp scripts/.env.deploy.example ~/.config/imboy/deploy/customer-a.env
chmod 600 ~/.config/imboy/deploy/customer-a.env
```

### 补充部署参数与生效范围

| 变量 | 默认 | 说明 |
|---|---|---|
| `DEPLOY_VSN` | 发布提交的 `VERSION` | 后端发布自动派生，无需配置；独立 `admin` / `cs --skip-backend` / `migrate` / `rollback` 须显式设置。不要写成空值（空值会覆盖派生版本并触发校验失败） |
| `IMBOY_DEPLOY_PROD_ENV_FILE` | `/usr/local/imboy-prod.env` | 服务器环境层配置文件路径；启动节点前 source，预检核对其中必需变量 |
| `IMBOY_DEPLOY_HEALTH_TIMEOUT_SECS` | `40` | 新节点启动/健康探测预算秒数，范围 10..1800 |
| `IMBOY_DEPLOY_ALLOW_DIRTY` | `0` | 置 `1` 允许 Admin/Web 按当前脏工作树构建并告警；生产 Backend release 不允许放行。独立 CS 按其规则告警构建，与此值无关 |
| `IMBOY_DEPLOY_OFFLINE_WORKTREE` | `0` | 禁止置 `1`：生产 release 只接受已提交的 Git 快照 |
| `IMBOY_DEPLOY_NODE_HOST` | `127.0.0.1` | 仅内部/测试断言节点 host；生产 Git release 必须为 `127.0.0.1` |

> 其余 `IMBOY_DEPLOY_*` 为 `scripts/imboy-deploy.sh` 传给内部实现的映射变量，不直接配置；
> 完整清单与默认值见 `scripts/lib/blue_green_deploy.sh` 文件头注释。

### 3. 配置 SSH 免密登录

```bash
ssh-copy-id -p $SERVER_PORT $SERVER_USER@$SERVER_HOST
# 验证
ssh -p $SERVER_PORT $SERVER_USER@$SERVER_HOST "echo ok"
```

---

## 使用方式

### 全量部署

`all` 等价于依次执行 `api`、`admin`、`cs --skip-backend`、`web` 四个组件（后端只执行一次：
普通部署为蓝绿；若标准形态的 Journal 落盘成员与候选节点名不同，`api` 段会自动转入离线流程。
只有旧槽身份核验通过才执行停旧、原地重签、启新与切流；转离线不放行未验证的历史固定名。数据库迁移包含在 `api` 内，
`migrate` 不作为独立步骤重复执行）。顺序为
api → admin → cs artifact/gateway → web → 统一 readiness。`all` 包含 web（本地 Flutter 构建），
因此必须带 `-l`。Web 本地 Git 身份或工作树状态不能核实、或 Web 源码未提交且未明确
放行时，`all` 在连接服务器前拒绝。Web 构建前再次检查工作树及预检确认的完整 Git SHA：

```bash
bash scripts/imboy-deploy.sh all -l
```

### 增量部署

```bash
# 远端 Git 模式：服务器拉取 DEPLOY_BRANCH，必须与本地完整发布提交一致
bash scripts/imboy-deploy.sh api -v

# 本地源码模式：git archive 导出干净检出的完整发布提交，经 SSH 上传
bash scripts/imboy-deploy.sh api -v -l --env-file ~/.config/imboy/deploy/customer-a.env

# 只部署 React 管理后台（本地 bun build → rsync 上传）
bash scripts/imboy-deploy.sh admin

# 只部署 Flutter Web 独立站点（本地构建，必须 -l）
bash scripts/imboy-deploy.sh web -l

# 只执行数据库迁移
bash scripts/imboy-deploy.sh migrate

# 紧急回滚（将 Nginx 切回另一个节点端口）
bash scripts/imboy-deploy.sh rollback

# 首次把含 Journal C2G 接管的版本上线到存量实例（离线升级同样适用）
bash scripts/imboy-deploy.sh api --offline -l -v --c2g-backfill
```

`--c2g-backfill`（仅 `api`）：候选就绪后、切流之前，经控制面入口 `imboy_ctl db c2g-backfill`
给每个存量群写入接管围栏并激活。C2G 没有懒激活，回填之前存量群发消息一律
`unavailable`，切流前检查也会以 `pg_fence_missing` 拒绝切流；已回填过的实例不需要再带。

---

## 客服 Widget 部署（cs）

> 本节描述 `cs` 组件合同（CSD-CLI-01 冻结）；命令由 `scripts/imboy-deploy.sh`
> 统一入口提供。面向**蓝绿多节点生产**形态；标准 Compose 部署（`imboy_widget`
> 静态容器）见 [customer-service-widget.md](./customer-service-widget.md)。

### 命令

```bash
bash scripts/imboy-deploy.sh cs [--env-file ~/.config/imboy/deploy/customer-a.env]
```

`cs` 每次都在其上级源码仓重新执行 `bun run build:widget`，不会复用旧产物；源码有
未提交改动时告警并按当前工作树构建（`source_head` 仅记录 Git HEAD 基线）。Backend
默认由服务器拉取同一完整 Backend 提交。`-v` 只增加日志；`-l` 通过本地 `git archive`
提供相同的提交快照。若 Backend 尚需接管非标准历史节点，先按手册完成显式离线发布，
再执行 Widget 部署。
固定顺序：

```text
PRECHECK → BUILD_AND_VERIFY_WIDGET → STAGE_WIDGET_RELEASE → VALIDATE_CS_VHOST_AND_TLS
  → DEPLOY_BACKEND_BLUE_GREEN → ATOMIC_ACTIVATE_WIDGET_AND_VHOST → REAL_SMOKE
  → FINALIZE_OR_ROLLBACK_WIDGET_GATEWAY
```

### 专属配置项（`.env.deploy`）

```bash
CS_WIDGET_DOMAIN=cs.example.com          # Widget 网关域名（与 API/Admin 两两不同）
CS_BUILD_DIR=../../imboyadmin/dist-widget # 本地 Widget 产物目录（相对 scripts/；上级为 imboyadmin 源码仓）
CS_REMOTE_ROOT=/www/wwwroot/cs.domain.com # 服务器上不可变 release 根（须含 .imboy-cs-root marker）
CS_NGINX_CONF=/path/to/nginx/cs.conf     # CS vhost 配置路径
CS_CERT_FULLCHAIN=/path/to/fullchain.pem # CS 域证书链
CS_CERT_KEY=/path/to/privkey.pem         # CS 域证书私钥
CS_SMOKE_SHOP_ORIGIN=https://shop.example.com # smoke 用的宿主页 origin（须在 allowlist 内）
```

### 失败语义（不变量）

- Backend 先成功再激活新 Widget；新 Backend 必须向后兼容旧 Widget。
- Backend release、Admin deploy-meta 与 Widget manifest 都绑定并校验源码 Git HEAD。
- 升级失败：只恢复先前 Widget symlink/vhost；已成功且向后兼容的 Backend 不回滚。
- 首次安装失败：移除一切未成功激活的 vhost/symlink/临时文件，无半配置残留。
- smoke 失败：恢复先前 symlink/vhost；新 release 目录保留待人工排查。
- 远端写入前生成时间戳备份 + checksum + 恢复命令记录；未知/foreign 文件不覆盖不删除。
- 全部输入（domain/path/host/port/version）在 SSH 前 allowlist 校验；CS 远端
  realpath 必须位于批准根内且含 `.imboy-cs-root` marker。
- verbose 输出零 secret/token/证书私钥/完整敏感配置/联系方式。

---

## 蓝绿部署原理

```
当前状态:   [蓝 :9800] ← nginx upstream
                              ↓
部署新版本: [蓝 :9800]  [绿 :9801] ← 编译、启动
                              ↓
切换 nginx: [蓝 :9800]  [绿 :9801] ← nginx upstream
                              ↓
停旧节点:                [绿 :9801] ← nginx upstream（蓝已停）
```

- 每次部署自动识别当前活跃色，选对立色为目标
- nginx 切换前先 `nginx -t` 验证配置，失败自动回滚备份
- 统一入口的完整迁移须保留 `DEPLOY_STOP_OLD=true`；内层 `--no-migrate` 不是公开参数。
  Journal 离线重签不允许新旧节点同时打开同一数据目录。
- **Journal 单机落盘**：数据目录绑定落盘成员节点名。候选名与标准形态的落盘成员不同（如提交
  派生名变化）时，`all` 或 `api` 无需带 `--offline` 即转入离线流程，但不跳过旧槽身份核验。
  通过后才停旧节点（出现停机窗口）→ 原地事务化重签（支持变长名）→ 离线迁移 → 启新并健康核验 →
  Nginx 切流。前端 admin/cs/web 在 `all` 中随后继续。重签完成后若后续步骤失败，不要手工起旧包，
  保持同一提交重跑同一命令自动续跑（resume）。

### 紧急回滚

新版本出现问题时：

```bash
bash scripts/imboy-deploy.sh rollback
```

> 普通回切要求旧槽健康且通过历史目标完整 SHA、节点名和归属校验；不能拿当前检出的 SHA 或
`DEPLOY_NODE_NAME` 给旧包改名。冷旧槽同机器版本的处理和机器版本降级恢复不同，见下文；
不得靠修改目录时间选择旧包。

**B-38 槽位归属 / Slot ownership**：部署在切流前与原节点停机前核验唯一监听 PID、BEAM 根目录和 release 的 `bin/imboy pid`。在项目目录写入 `.imboy-slot-<port>`，绑定 release 目录与启动器、sys.config、vm.args、已有 source-head 的 SHA-256。旧安装没有绑定时，只接受唯一匹配；冲突、指纹变化、无法确定进程归属时拒绝自动恢复。保留现场，核对节点、端口、包来源和 Journal 数据目录，不要 `touch` 或删除绑定来绕过检查。非活动候选只按本次候选的完整根目录回收，不对同名节点发 stop；其他实例占用目标端口时须先确认其属主。

首次安装失败放下的单一 release 目录也不是恢复点。普通停机槽没有经过健康监听验证的槽位标记时，脚本会拒绝恢复，而不是按 HTTP 端口匹配目录或把发布当成全新安装。已有在线旧版仍可通过实际监听 PID、BEAM 根目录与 release RPC 一致来建立绑定；首次接管 legacy 时才可使用显式配置的 legacy 路径，且此前对歧义和停写确认的门禁不变。

候选 daemon 启动调用与随后健康探测各有独立预算。两者均沿用 `IMBOY_DEPLOY_HEALTH_TIMEOUT_SECS`（记为 N，默认 40 秒）。启动调用上限 N + 5 秒（TERM→KILL 宽限）；后续最多 ⌈N/2⌉ 轮，每轮 HTTP 最多 3 秒、休眠 2 秒。因此默认远端启动及探测最坏预算为 145 秒（不含 SSH、系统调度开销、归属回收和迁移）。服务器须提供兼容的 GNU 或 BusyBox `timeout -k`，发布在停旧前检测。仅启动当前候选，输出留在该 release 的 `log/deploy-launch.*`，防止 heart 残留继承 SSH 管道；超时仅清理同次启动标记和 release 指纹仍可核验的候选；目标槽确认已闭才允许恢复，不改变旧槽启动行为。

The deploy script binds each verified listener to its release and configuration hashes. Missing ownership, ambiguous fallback or changed fingerprints block automated recovery. Preserve the slot receipt and verify the release and Journal directory before retrying; never select a release by touching its directory.

脚本先检查目标槽健康，再核对 Journal 群控制和 S2C 归档契约。目标槽的群控制
契约至少为 40，且须覆盖当前槽的版本。S2C 归档契约 1 覆盖本候选已接管的
WAL 通知 action 和有效载荷格式。将来新增旧 worker 无法识别的 WAL 通知时，
必须同时更新归档契约和升级门禁。

活动槽缺少该归档契约时，应安排 `api --offline` 维护升级，先停止旧 worker。
若兼容性检查失败，发布脚本拒绝并行启动或回切。

应用切流保留数据库结构。若需要单独回退迁移 329，先停止群重入写入及其投影，
再在目标库使用只读会话核对：

```sql
SELECT version, dirty FROM public.schema_migrations;
SELECT EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_rejoin_intent) AS has_rejoin_intent,
       EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_rejoin) AS has_rejoin_projection;
```

任何一列重入检查为 true、查询失败或迁移状态为 dirty 时，停止 schema 回退，
保留当前结构并采用兼容版本修复。两个重入检查均为 false 只是迁移 329 的前置条件，
还需核对目标版本与有效 Ra 机器契约。迁移器在执行 down SQL 前会标记 dirty，
因此不要用试跑 down 代替预检。

---

## 前端部署说明

`admin` 组件执行以下步骤：

1. 本机执行 `bun install --frozen-lockfile && bun run build`，生成 `dist/`
2. 用 `rsync -az --delete` 增量同步到服务器（比全量 scp 快，文件未变不传输）
3. 若本机无 rsync，回退为 scp 全量上传

前置要求：本机已安装 `bun`（`curl -fsSL https://bun.sh/install | bash`）。

---

## 脚本内部机制

| 机制 | 说明 |
|------|------|
| SSH ControlMaster | 整个部署只握手一次，所有命令复用同一 TCP 连接 |
| 远端编译 | 从远端分支取到与本地已确认的完整 Git SHA 一致的提交后 `make rel`；`-l` 改为上传 `git archive` 导出的同一提交 |
| 节点命名 | 完整发布提交派生 `prod_<sha9–40>@127.0.0.1`；`DEPLOY_NODE_NAME` 只可断言该结果。非标准历史身份接管允许变长（上限 255 字符），但须显式 `--offline` 并核验归属；形如 `prod_<sha9–40>` 但与旧包自身提交不符的旧固定名仅作只读诊断，不准接管。 |
| Journal 落盘身份 | 所有启停前只读核对 `ra/<uid>/config`、`identity/<cluster>.term` 与完整候选节点名。离线换名在身份自洽（含变长）时给出 `JOURNAL_STORE=REKEY_REQUIRED`；停旧并重签后必须严格复核。未完成事务只允许核实同一候选后续跑，不允许带遗留事务启动 |
| 就绪检测 | 每 2s 探 `GET /healthz`，默认每阶段预算变量为 40 秒；切流前除 HTTP 200 和版本外，还必须核对实际节点名、监听进程与已绑定的 release 归属。同版本返回 200 不足以切流 |
| 依赖 pin 对齐 | 编译前 `scripts/lib/sync_pinned_deps.sh` 让服务器 `deps/` 的检出与 `include/deps.mk` 的 pin 一致（erlang.mk 只在依赖目录缺失时才拉取，pin 升级本身不触发），编译后 `--check` 复核。无漂移时零开销；有漂移时该次发布把漂移的依赖一次性升到 pin 并重编，构建明显变长 |
| 输入校验 | `SERVER_HOST`、`VSN`、`COOKIE` 等均有正则校验，防注入 |
| 错误中止 | `set -Eeuo pipefail`，任意步骤失败立即终止 |
| 退出清理 | `trap cleanup EXIT` 确保 SSH 连接正常关闭 |

---

## 常见问题

### SSH 连接失败

```
❌ SSH 连接失败，请检查 SERVER_HOST / SERVER_PORT / SERVER_USER
```

检查：
1. `.env.deploy` 中 `SERVER_HOST`、`SERVER_PORT`、`SERVER_USER` 是否正确
2. 是否配置了 SSH 免密：`ssh-copy-id -p $SERVER_PORT $SERVER_USER@$SERVER_HOST`

### nginx 切换失败，已回滚

```
upstream 替换失败已回滚
```

检查 `NGINX_CONF` 路径是否正确，以及配置文件中的端口格式是否为 `server 127.0.0.1:XXXX;`。

### 新节点 40s 未就绪或版本不符

```
✗ 新节点 40s 内未就绪或版本不符 (port=9801, expect=<VSN>)
```

就绪判定要求 `/healthz` 返回 200 且自报 `version` 与目标版本一致；最常见原因是目标色端口上有上一次部署的残留进程。

SSH 到服务器查看日志：

```bash
tail -100 /usr/local/imboy-*/log/console.log
tail -100 /usr/local/imboy-*/log/error.log
```

### 候选 sys.config 未通过启动前校验

```
✗ 候选 sys.config 未通过启动前校验，未启停任何节点：
BOOT_CONFIG=FAIL journal_block_missing
```

新节点 boot 会拒绝的配置形状在停旧节点之前被拦下；蓝绿模式下旧节点仍在线，
`api --offline` 按提示以同一候选续跑。`BOOT_CONFIG=FAIL` 的原因指出缺口：
`journal_block_missing` / `journal_data_dir_*` / `journal_required_consumers_missing` /
`projector_callback_missing` 等（`journal_member_*` 是落盘存储身份，见下一节）。处置二选一：

- 在 `.env.deploy` 设 `DEPLOY_JOURNAL_DATA_DIR=/var/lib/imboy/journal`：发布把该目录写进
  候选 release 的 `{imboy_journal, data_dir}` 并补齐 `projector_callback`，服务器
  `config/sys.pro.config` 不动；
- 或补服务器 `config/sys.pro.config`（release `sys.config` 的 overlay 真源），块形状见
  `config/sys.config.example` 的 `{imboy_journal, [...]}` 段。

自检只输出判定行、不回显配置值：

```bash
escript scripts/release/validate_boot_config.escript <sys.config>
escript scripts/release/validate_boot_config.escript --journal-data-dir /var/lib/imboy/journal <sys.config>
```

### Journal 数据目录与节点名

```
✗ 候选 sys.config 未通过启动前校验，未启停任何节点：
BOOT_CONFIG=FAIL journal_member_node_mismatch persisted prod_a833bb49f@127.0.0.1 candidate prod_1289b2f6d@127.0.0.1
  原因：候选提交的派生节点名与落盘成员不同，不能未经重签打开既有存储。
  处置：先确认原 release 与落盘身份，再用同一候选提交按离线维护流程发布；不要覆写节点名。
```

Journal 的 Ra 成员配置（数据目录下 `ra/<uid>/config`）与身份旁证（`identity/<cluster>.term`）
把存储绑定到**落盘时的节点名、选民集与保留策略**。库打开既有存储时逐项比对，任一不同即以
`ra_member_config_mismatch` 拒启：节点名换了，候选就打不开既有数据目录，而离线升级此时旧节点
已经停了（2026-12-15 因此发生第二次停机）。启动前门禁带候选节点名（`--node-name`）只读核对
这三项，早于任何节点启停，通过时输出 `JOURNAL_STORE=` 一行：

- `JOURNAL_STORE=NEW data_dir=<dir>`：数据目录还没有落盘成员，候选以自己的节点名建库；
- `JOURNAL_STORE=BOUND node=<name@host>`：落盘成员与候选节点名一致；
- `JOURNAL_STORE=REKEY_REQUIRED persisted=<old@host> candidate=<new@host>`：仅 `api --offline`
  时序（守卫收到 `--rekey-pending`）且落盘身份本身完全自洽而候选名不同（含变长名，上限 255
  字符）——发布链在停旧节点之后对数据目录原地重签（见下），再以目标完整名**严格**复核
  （不带该标志），通过才允许启动候选；蓝绿并存模式不带该标志，候选≠落盘成员照旧拒绝；
- `BOOT_CONFIG=FAIL journal_member_node_mismatch`（节点名）、`journal_member_retention_mismatch`
  （保留策略）、`journal_member_voters_mismatch`（集群选民集）、`journal_node_name_invalid`
  （非法字符或超过 255 字符上限）、`journal_rekey_txn_incomplete`（数据目录有未完成的重签
  事务：锁/备份/未完成清单——**凡未完成事务，启动路径必须拒绝**）等：拒绝。

处置要点：

- **新目录**使用候选提交派生的节点名。**现有标准节点**与新提交异名时，部署入口走离线
  重签，不让两节点并存打开该目录；同名仅可在完整提交和已有 release 身份一致时幂等复用，
  或续跑已核验的同一事务。九位前缀相同而完整 SHA 不同不是幂等。
- **非 `prod_<sha9–40>` 形态的历史节点**必须与派生完整名同主机，使用显式 `api --offline`（或
  `all --offline -l`）并设置 `IMBOY_DEPLOY_LEGACY_NAME_MIGRATION=1`，证明活动或已绑定的原
  release、`vm.args`、实际节点及 Journal 落盘身份相符。允许新旧节点名变长：重签工具按 RASN
  Meta 字节长度是否变化分发——等长走原地 `pwrite` 快速路径；变长在同一文件系统写新头并分块
  流式拷贝原 Body，fsync 后独立复读全文校验 CRC32，再原子 `rename` 覆盖目标（任何时刻目标只
  可能是完整旧文件或完整新文件，且保留原文件权限位、best-effort 保留属主/属组），变长前
  `preflight` 只读核对磁盘剩余空间。节点名总长度上限
  为 BEAM atom 物理硬上限 255 字符，超过即 `invalid_node_name` 拒绝；不能将 `DEPLOY_NODE_NAME`
  改成旧名或自定义新名。
- **旧固定名 `prod_<sha9–40>` 与旧包自身 `source-head` 不符**：即使该前缀是旧包所声明提交的
  祖先，活动端口、进程、RPC 节点名、健康状态和落盘成员也都一致，脚本仍不启停该节点、
  不重签、不迁移、不切流。这些观察不能证明旧安装制品来源，也不能保证停旧后可续跑或回退。
  已停机的同类旧槽也不会被自动启动。先在隔离副本独立核验旧制品与安装绑定、备份可恢复，
  演练停旧中断后的续跑以及切流后的回退，再另行批准维护方案，不能改写线上身份来凑相等。
- **中断续跑**核对服务器标记 `$DEPLOY_PROJECT_DIR/.imboy-deploy-node-name`（完整源码 SHA
  与不含主机的候选节点名）。只续跑原提交/原候选；冲突、不可读或重签清单目标不明时保留现场，
  不覆盖标记，不继续启停。中断在重签阶段且目标可验证时，同一候选 `api --offline` 可
  在启动前恢复事务再重跑守卫。
- release 目录通常是 `imboy-<版本>-<节点名>`，不拿颜色或版本号决定节点名。
  同一版本的新提交依然派生不同身份；版本从该提交的 `VERSION` 获取。
- 保留策略三项（`required_consumers` / `max_pending_payload_bytes` / `snapshot_interval`）同样
  绑定：改动它们等于换存储，须走 Journal 运维流程，不要直接改配置真源后重启。
- **不要删除或改名数据目录来绕过**：未归档的 WAL 与群接管归属都在里面。
- 回滚目标同理：选择已验证的旧 release，核对其自身完整提交、实际目标名与落盘身份；
  不能把新候选节点名套给历史包。
- **机器版本只升不降**：候选打开 Journal 并生效更高机器版本之后（当前 pin 为 v60；确认口径是
  `ra:member_overview/2` 的 `effective_machine_version`），v58/v59 的旧 release 读不懂 v60 快照，
  遇到升级条目后状态冻结（写入只进日志、调用超时）。部署链对该场景做了机制化（B-31，2026-12-16；
  V5.2 2026-12-17 收口为 fail-closed + 同版本零整库备份）：
  - **四类发布路径**：
    | 路径 | 机器版本 | 升级前整库备份 | 行为 |
    |---|---|---|---|
    | A 同版本换名 | candidate = on-disk | **禁止**（跳过，不 `cp -a` 整库、不产生 `.preupgrade-*`） | 停旧节点 → 原地重签身份元数据 → 严格复核 → 启动 |
    | B 同版本普通升级 | candidate = on-disk | **禁止**（同上） | 停旧节点 → 同名校验/启动 |
    | C 升级（旧→新） | candidate > on-disk | 需要：先整目录 + manifest 备份，再重签/迁移 | 停旧节点 → 备份 → 重签 → 严格复核 → 迁移 → 启动 |
    | D 降版/未知 | candidate < on-disk 或未知 | 不进入（停旧节点前拒绝） | `journal_machine_version_ahead_of_release` / `_release_unknown` 等 fail-closed |
  - **升级前一致性备份（仅 C 类）**：离线升级（`api --offline`）在停旧节点之前依据启动守卫判定行
    `journal_machine_version=release=<r> on_disk=<d>` 决定是否需要备份，并输出
    `journal_upgrade_backup=needed|skip reason=...`；同版本（A/B）同时输出
    `journal_backup=skip reason=same_version`，不创建备份目录。需要备份时在「旧节点已停、候选未启动」
    窗口内（停旧节点之后、身份重签之前）对 Journal 数据目录做整目录 + 清单备份：
    `<journal_dir>.preupgrade-<UTC 时间戳>/`，内含 `preupgrade-manifest.json`（`manifest_version`、
    `status: complete`、`completed: true`、落盘/候选机器版本、文件数、总字节数与逐文件 size/sha256；
    清单由 `scripts/release/journal_backup_manifest.escript` 生成，不依赖 `find -printf`，Erlang
    整数累加 >4GiB 不溢出）。磁盘不足（需要约目录大小 +10% + 1MiB 余量）或复制/核验/清单生成
    失败时候选不启动、清理临时目录并保留维护状态与旧节点自动恢复语义；全新安装（无落盘成员）
    跳过（`journal_backup=skip reason=fresh_store`）。
  - **启动守卫（fail-closed）**：`validate_boot_config.escript`（同层只读探针
    `scripts/release/journal_machine_version.escript`）在启动前比对「落盘有效机器版本」与
    「候选 release 机器版本」（同一口径：成员目录/`ra/wal` 的升级条目与 RASN 快照 meta 的
    `machine_version` 取最大；ra 3.3 的 `{noop, #{ts => T}, MacVer}` 与旧式
    `{machine_version,Old,New}` 均识别）。部署链在 `boot_guard_run` 显式传
    `--release-lib-dir "<release>/lib"` 并带 `--rekey-pending`（离线）或严格模式（蓝绿），
    以下任一情况均在停旧节点之前拒绝：
    * release 版本不可判定：beam 缺失/加载失败/version() 非整数
      （`journal_machine_version_release_unknown|_invalid`）；
    * `--release-machine-version` 声明值 ≠ 实际加载 beam 版本或无法核对
      （`journal_machine_version_override_mismatch|_unverified`）；
    * 落盘版本读不出/格式损坏（`journal_machine_version_on_disk_unknown`）或已有落盘成员却无任何
      机器版本信号（`journal_machine_version_on_disk_none`）；
    * 持久化格式标记缺失/非法/不可读（`journal_storage_format_*`）；
    * 落盘 > 候选（`journal_machine_version_ahead_of_release persisted <n> release <n>`）。
    全新目录（`JOURNAL_STORE=NEW`，无成员目录）不做落盘版本比较；若调用方给了 release 侧输入仍
    核对 release 元数据。
  - **`rollback` 降版恢复**：`rollback` 目标槽未运行/不健康时，只当目标 release 机器版本 <
    落盘有效版本才恢复备份；目标 ≥ 落盘（含同版本）不恢复。同版本冷旧槽不直接回切，
    要按「回滚时旧节点未运行」通过验证后的原提交做反向重签。
    恢复前**先校验**最新 `.preupgrade-*` 备份清单（`journal_backup_manifest.escript verify`）：
    目录可读、manifest 可解析、`file_count`/`total_bytes` 与 entries 一致、entries 与实际文件集合
    完全一致、逐文件 size/sha256 匹配；任何异常拒绝恢复且不停止当前槽（fail-closed）。校验通过后
    停当前槽、把当前目录改名保留 `<journal_dir>.postupgrade-<ts>`、还原备份（同时回退升级前落盘
    身份），再经恢复点守卫/TSID 校验后拉起旧 release；无备份时明确拒绝
    （`journal_machine_downgrade_without_backup`）。
  - **升级后写入守卫（S6，2026-12-17）**：候选升级成功并已接受新业务写入后，恢复升级前备份会
    **静默丢失升级后已接受的写入（msg/event/payload）**，因此默认禁止自动恢复：
    * 升级后基线：离线 C 类升级（已生成 `.preupgrade-*`）在候选健康就绪、**切流之前**记录一份
      Journal 业务日志指纹 sidecar：`<journal_dir>.postupgrade-baseline-<stamp>.json`
      （与备份 `<journal_dir>.preupgrade-<stamp>` 用同一 `<stamp>` 关联；位于 Journal 数据目录
      与备份目录之外，不修改 Journal 业务内容）。
      判据为 `journal_business_log_v1`：只读扫描 `<journal_dir>/ra` 下全部 Ra WAL 与 segment
      日志条目，按日志 idx 去重，过滤 Ra/后台内部条目（`noop`、`machine_version`、
      `group_control_ready`、`due_recipient_hints`、`complete_recipient_hint`），对其余 `$usr`
      业务条目（`append` 事件及业务变更命令）计算聚合 sha256 与条数。sidecar 字段包括
      `manifest_version`、`kind=postupgrade-baseline`、`criterion=journal_business_log_v1`、
      `created_at_utc`、`source_dir`、`upgrade_backup`、`business_entry_count`、
      `business_log_sha256`、`ignored_internal_entry_count`、`max_log_index`；由
      `journal_backup_manifest.escript fingerprint/verify-baseline` 生成与校验。
      基线记录失败即拒绝切流（fail-closed）。
      说明：V5.2 真实沙箱实测发现，文件级 sha256 全量指纹会被 Ra 后台内部条目的周期性写入
      （如 `due_recipient_hints`/`group_control_ready`）与 `ra/meta.dets` 瞬时改写触发假阳性；
      业务日志指纹在无业务写入时保持稳定，而在任何业务 append/命令到来时必然变化。
      该判据只覆盖 Ra 日志（WAL + segment）；若期间发生快照截断/日志回收或出现工具未识别的
      内部条目，会表现为指纹变化并 fail-closed 拒绝自动恢复（转人工核对），不会静默放行。
    * 恢复前校验：`b31_rollback_restore` 在停止当前槽/换入之前对当前 store 执行
      `verify-baseline`；若基线缺失/损坏/不可判定 → 拒绝并报
      `journal_postupgrade_baseline_missing` / `journal_postupgrade_baseline_invalid` /
      `journal_postupgrade_baseline_unverified`；若指纹变化（业务日志条目集合/内容变化，
      即升级后已前进/有新业务写入）→ 拒绝并报 `journal_postupgrade_writes_present`
      （`verify-baseline` 输出 `POSTUPGRADE_BASELINE=CHANGED reason=business_log_changed ...`）。
      拒绝时不停止当前槽、不换入、不产生 `.postupgrade-*`；只有基线一致（升级后无新业务写入）
      才允许原恢复流程（manifest verify → 停当前槽 → 换入 → 恢复点守卫 → 起旧 release）。
      停当前槽后还会再复核一次基线以关闭「预校验→停槽」窗口；若期间出现写入同样拒绝换入
      （当前高版本 store 保留）。
    * 人工恢复路径：拒绝后保留现场与当前高版本 store；先为当前 v60 存储做一致性备份/导出，
      若确需回退必须由运维显式确认可接受数据丢失，或使用兼容当前 v60 存储格式的恢复/导出包，
      按 Journal 运维流程人工处置；脚本不自动删除任何数据、备份或基线文件。
    * 基线缺失的历史升级（如 V5.1 之前生成的 `.preupgrade-*`）不能自动恢复：需先人工核对当前
      store 是否有升级后写入/是否需要兼容当前格式的恢复包。
  - **历史 manifest 兼容规则**（`verify`）：无 `manifest_version`/`status`/`completed` 三字段的旧清单
    视为旧版 schema；旧版 `total_bytes` 缺失或为 0 而 entries 之和 > 0 时，**仍逐文件全量校验
    size/sha256 与文件集合**后才允许恢复，并在输出标记 `compat=legacy_total_bytes_missing` /
    `compat=legacy_total_bytes_zero`；旧版非零 total_bytes 与 entries 之和不符、或新版清单任何
    total_bytes 不一致/缺失 ⇒ 一律拒绝。禁止未经校验自动采信旧清单。
  - **`.preupgrade-*` 运维管理**（本轮不自动删除任何真实备份，代码亦不引入自动清理）：
    * 保留：升级成功后 `.preupgrade-*` 目录仍留在 Journal 目录旁，作为 C 类升级期间唯一降版恢复点；
      确认新版本稳定（建议至少观察跨一个业务低峰/无回滚窗口）前不得清理。
    * 校验：`escript scripts/release/journal_backup_manifest.escript verify <journal_dir>.preupgrade-<ts> <journal_dir>`
      输出 `BACKUP_MANIFEST=OK ...` 才可视为可用恢复点；失败输出 `BACKUP_MANIFEST=FAIL reason=...`。
    * 识别未完成备份：无 `preupgrade-manifest.json`、清单 `status≠complete`/`completed≠true`、
      `verify` 失败、或残留 `<journal_dir>.preupgrade-tmp.*`（备份中断/被强杀）⇒ 不可用于恢复；
      残留临时目录需人工确认无进程占用后清理，不要把它改名为正式备份。
    * 升级后基线文件：`<journal_dir>.postupgrade-baseline-<stamp>.json` 与对应 `.preupgrade-<stamp>`
      成对保留/清理；删除或损坏基线会使该备份的自动恢复被拒绝（`journal_postupgrade_baseline_missing|
      _invalid`），需要人工按 Journal 运维流程处置，禁止把缺失基线当作“无写入”放行。
    * 降版恢复成功换入后，脚本会移除现网 `<journal_dir>/preupgrade-manifest.json`（该清单只属于备份目录；
      不得残留在现网数据目录中，否则会被下一次升级备份扫描/排除导致计数不一致）。
    * 磁盘容量：备份需要约 Journal 目录大小 +10% + 1MiB 的余量；不足时离线发布会在停旧节点后、
      备份阶段失败并自动拉回旧节点，清理磁盘后可同一候选重试。
    * 清理：确认新版本稳定且不再需要该恢复点后，由人工 `rm -rf <journal_dir>.preupgrade-<ts>`
      （先核实对应版本已无需回滚且备份未被任何待执行回滚引用）；`.postupgrade-*` 是降版恢复时保留
      的升级现场，供核查后人工清理。脚本不会自动删除任何 `.preupgrade-*`/`.postupgrade-*`。

自检（只输出判定与节点名，不写任何东西）：

```bash
escript scripts/release/validate_boot_config.escript --node-name prod_a833bb49f@127.0.0.1 <sys.config>
```

### 依赖拉取未完成（PIN_SYNC=FETCH_FAILED）

```
PIN_SYNC=REFETCH checked=32 ok=15 refetch=[ranch cowlib cowboy ...]
PIN_SYNC=FETCH_FAILED attempts=5 stale=[none] pending=[cowboy]
```

服务器 `deps/` 里有依赖停在旧版本，发布把它们按 `include/deps.mk` 的 pin 重新拉取，
但服务器访问依赖源（GitHub）间歇超时，5 次仍没拉完。未启停任何节点，稍后重跑发布即可，
已到位的依赖不再重拉。没拉完的名单记在 `.erlang.mk/pin-sync.pending`：这期间
`--check` 一直报 `pending=[...]`，直到名单里的依赖全部回到 pin 才清除。只核对不拉取：

```bash
cd <服务器项目目录> && bash scripts/lib/sync_pinned_deps.sh --check   # 全部在 pin 时输出 PIN_SYNC=OK
```

注意：积压了多次 pin 升级的服务器，第一次带此步的发布会把所有漂移依赖一次升到 pin
（例如 2026-12-15 的生产一次升了 17 个），不是只升报错里点名的那一个——这是让生产
回到 CI 实际构建和测试的依赖组合。

### 切流前检查：C2G_CUTOVER=ERROR tenant_unavailable / pg_fence_missing

```
PG30_JOURNAL=OK effective_machine_version=59
PG30_SCHEMA=OK
C2G_CUTOVER=ERROR tenant_unavailable
✗ PG30 Ra 版本、表结构、权限或 C2G 接管覆盖检查失败，拒绝切流。
```

候选已健康，但切流前检查不放行。两种原因各有固定处置：

- `tenant_unavailable`：候选缺 `{imboy, journal_lease_tenant, {dedicated, <<"部署标识">>}}`。
  这是 Journal 租约与 C2C/C2G 投递约 50 个模块的必需键（读侧硬匹配、无代码缺省），
  没有任何安装形态渲染它；实例独占绑定一个租户时才设。在服务器
  `config/sys.pro.config` 的 `{imboy, [...]}` 里补上（启动前校验
  `validate_boot_config.escript` 同样以 `journal_lease_tenant_missing` 拦截）。
- `pg_fence_missing group=N`：存量群还没有接管围栏。`api` 发布加 `--c2g-backfill`。

### bun 未安装

```
❌ 本机未安装 bun
```

```bash
curl -fsSL https://bun.sh/install | bash
```

### 回滚时旧节点未运行

```
✗ 旧节点 (port=9800) 未在运行，无法回滚
```

先核验目标安装包能消费当前 Journal 事件及共享待归档队列中的 WAL 通知；兼容性核验
必须早于旧节点启动。直接 `rollback` 不启动重签前、同机器版本的冷旧槽，也不恢复同版本备份。
同版本反向重签须以已确认的原 release 提交为候选，使用已验证支持该身份合同的发布入口，
按 `api --offline` 维护流程执行。若原提交中的部署脚本还不支持该合同，不要直接运行其旧脚本，
须先验证能绑定原提交与目标节点的发布工具与恢复步骤。原目标不可证明时不执行；目标机器版本
较低则走 B-31 已验证备份恢复，不拿这条同版本路径降版。

### 活动 release 节点名与其完整提交不相符（historical_fixed_name_unverified）

```
✗ 活动 release 节点名与其完整提交不相符，且不满足显式历史迁移条件（--offline + IMBOY_DEPLOY_LEGACY_NAME_MIGRATION=1）；拒绝启停（identity_diagnostic=historical_fixed_name_unverified active_source_head=... active_node_observed=prod_a833bb49f@127.0.0.1 active_node_expected=prod_dbd5dda17@127.0.0.1 candidate_node=prod_5e89d3d44@127.0.0.1 verify_reason=...）
```

停旧前核验的是**旧包自身**的 `etc/source-head` 与其 `vm.args` `-name`：新规则要求二者为
`prod_<source-head前9位>` 对应关系。`active_source_head` 是旧包源码提交，不是本次候选提交；
`candidate_node` 才是本次派生节点名。常见原因与处置：

- 旧包可能沿用了固定节点名（例如 `prod_a833bb49f`，旧包记录的源码则是 `dbd5dda17…`）。
  离线模式下脚本只比较 Git 祖先链、监听进程/RPC 归属、`/healthz` 和 Journal 落盘成员，
  **比较结果不会授权接管**。`verify_reason` 表示拒绝原因：
  - `artifact_and_recovery_evidence_required`：上述观察一致，但仍无独立制品来源与恢复证据；
  - `active_slot_stopped`：旧槽已停，脚本不会尝试启动它以取得活体证据；
  - `offline_required`：不是离线模式，未执行离线诊断；切换为 `--offline` 也不会放行；
  - `rpc_node_name_mismatch` / `port_release_binding_mismatch` / `active_healthz_not_ok`：
    核查进程归属与健康状态，不要停进程；
  - `journal_member_not_active_node`：先按 Journal 运维流程核对落盘成员；
  - `active_source_commit_missing` / `node_prefix_not_commit` / `node_origin_not_ancestor_of_active_source`
    / `active_source_not_ancestor_of_candidate`：先核对本地 Git 对象与旧包声明，不能把祖先关系
    当作制品验真。
- **不要**修改运行中 release 的 `etc/source-head`、`vm.args`、槽位标记，或把 `DEPLOY_NODE_NAME`
  填成旧名；也不要在停旧前手动杀进程或删除/改名 Journal 数据目录。

---

## 与现有脚本的关系

| 脚本 | 用途 |
|------|------|
| `scripts/imboy-deploy.sh` | **本文档**：统一入口，全量/增量部署 |
| `scripts/lib/blue_green_deploy.sh` | 蓝绿部署内部实现，仅由统一入口调用，不接受人工直接运行 |
| `scripts/start_node.sh` | 手动启动单个节点 |
| `scripts/stop_node.sh` | 手动停止节点 |
| `scripts/backup_pg.sh` | 数据库备份 |
| `scripts/restore_pg.sh` | 数据库恢复 |

---

## 参考文档

- 从零搭建服务器：[deployment.md](./deployment.md)
- Day-1 快速上手：[day1-quickstart.md](./day1-quickstart.md)
- 备份与恢复：[backup-restore.md](./backup-restore.md)
- 监控：[monitoring.md](./monitoring.md)
- 生产架构图：[production-architecture.md](./production-architecture.md)

## C2G 附件 schema 4 读端兼容准入（Journal Ra v67）

图片和文件是独立的明文消息类型，不能伪装成文本，也不使用密文 schema 3。
已开启强制加密的历史群仍由 Journal 拒绝明文；全局关闭 E2EE 不改变既有群加密要求。
schema 4 的写入必须在读端兼容 floor 已经持久化后进行。
/healthz 的 x-imboy-c2g-attachment-reader: 4 仅宣告编译后的读端能力，不代表写入已获准。

- **嵌入式单节点**：实际 Ra 成员仅本机、Journal 独立 TLS listener 未配置且未运行、
  Backend 未配置多节点，应用已运行并绑定实际加载的 decoder/projector/delivery/replay
  BEAM 后，由可信本地应用自动安装持久 floor；不配置人工功能开关。
- **单宿主独立 Journal + 蓝绿 Backend**：预置独立 Journal 的受信本机 ctl 身份
  DEPLOY_JOURNAL_ADMIN_NODE（仅 name@127.0.0.1）及既有认证
  DEPLOY_JOURNAL_ADMIN_COOKIE（可与已有合法 ctl cookie 相同）。使用私有部署配置，
  不把真实 cookie、证书私钥提交到代码库。每个不可变 Backend 制品应有已签发且不同的
  mTLS 客户端身份，且证书指纹必须在该 Journal 现有可信 roles 配置中明确供给。
  控制器在候选发布时自动核对真实证书握手身份、实际加载 reader BEAM 摘要和当前 cohort。
  初次从旧读端升级时，先让新读端准备就绪、切流、排空并停止旧槽位、核对端口关闭、
  完成对应数据库迁移，再提交 floor 4；后续兼容版本以仅返回自己身份的预准入探针纳入
  新 reader，完成切流与排空后再退役旧证书。旧证书、同证书复用、未知实例和未知 RPC
  结果不得被视为通过。远端该路径不可与跳过旧节点排空的 --no-migrate 混用。
- **多 Journal 节点/多宿主**：v67 保持原有文本及旧事件协议；schema 4 新写入在未证实
  全体 transport 成员及 reader cohort 原子排空/身份准入前保持关闭。单 Journal 读端
  控制器不能证明多 Journal transport 拓扑。不得使用单宿主的回执宣告多节点通过。

运行期间可使用原有可信 ctl 认证执行只读命令
db c2g-reader-inventory 查看该独立 Journal 的 floor、准入与退役指纹集合，
以及 db c2g-reader-probe 查看指定 Backend 的真实 reader 身份/epoch。
输出仅包含指纹与代码摘要，不包含认证秘密。
控制面 db c2g-reader-transition 专供部署编排调用，不是手工启用开关。

退役身份为永久、单调、有界集合（最多 4096 个 SHA-256 指纹）。
达到上限时拒绝后续 cohort 变化；不可按时间清除、重用旧证书或删除 floor。
应预先规划证书轮换与容量；安全回收需要可信证书撤销/过期及不存在旧连接的独立证明，
当前流程不自动实施回收。新身份需经现有受信配置预置；不得自动生成生产私钥。
未知状态必须停止推进，保留可恢复的部署及 WAL 状态。
既有独立 read_only 监控认证可继续调用 health/overview；不得读取事件正文、分区或快照，
亦不得借角色变更重新接入已退役的 Backend 证书。

旧 release 的静态 reader 能力缺失或较低，或远端目标不在当前持久 cohort，
均不得切回。退役的旧兼容制品也不能通过旧证书重新接入，需使用新的独立身份走正式
兼容发布流程。新 WAL 一旦记录 v67，现有机器版本启动门拒绝运行低版本 release；
不能靠恢复旧备份丢弃已接受消息。v66 的历史 witness 证据和 PG30 长窗证据保留为其
原候选证据，新 v67 仍需要按当前制品执行针对性 reader/attachment 联合验收；
任何未实际启动的正式路径都不得标记通过。

### V68 / schema 5：显式单 Journal 读端切换（不可逆）

schema 5 绑定系统身份群文本和成员控制事件的同一组真实 reader BEAM；
它不是普通功能开关。V4 的蓝绿发布流程不自动升级 V5，也拒绝已进入 V5 的
实例继续调用 V4 transition：必须在切换生产流量前明确停止该发布流程。
本版本 V5 控制器只支持实际单成员 Journal；独立三成员或多宿主
V5 迁移没有本文的准入证明，必须保持 HOLD。原有多成员旧协议能力保持。

执行前由可信部署者验证：

1. 候选不可变 release、完整迁移及真实加载的八个 reader BEAM 摘要，通过
   候选运行中的 db c2g-system-reader-probe 与独立制品清单比对。
2. 使用既有私有 ctl 认证；独立 Journal 预置不同的旧/新客户端证书及
   Backend 角色权限，不提交私钥/cookie。只读 db c2g-system-reader-inventory
   必须证明精确允许/已观测集合、当前 schema、epoch、cohort 和退役集合。
3. 先隔离外部流量、排空并停止旧 release 的进程/监听器（嵌入式同样先
   隔离流量），保留实际排空、版本与拓扑不可变证据且计算 SHA-256。
   旧节点不可达不是排空的唯一证明。没有独立真实排空证据不可调用
   transition。持久化 V5 后不能回退旧代码或使用旧证书。

独立 Journal（可信控制器连接 Journal 管理节点，候选 Backend 使用已有单独认证）：

    # 在候选管理通道只读采集实际指纹、摘要、能力。
    IMBOY_CTL_NODE=<candidate@127.0.0.1> IMBOY_CTL_COOKIE=<private-cookie> escript bin/imboy_ctl db c2g-system-reader-probe
    IMBOY_CTL_NODE=<journal@127.0.0.1> IMBOY_CTL_COOKIE=<private-journal-cookie> escript bin/imboy_ctl db c2g-system-reader-inventory

    # 真正全新 legacy floor：仅新证书允许且已观测。
    IMBOY_CTL_NODE=<journal@127.0.0.1> IMBOY_CTL_COOKIE=<private-journal-cookie> IMBOY_C2G_READER_BACKEND_COOKIE=<private-backend-cookie> escript bin/imboy_ctl db c2g-system-reader-transition --action fresh --candidate-node <candidate@127.0.0.1> --candidate-fingerprint <actual-new-fp> --candidate-digest <verified-reader-digest> --drain-digest <actual-drain-sha256>

    # 已有 V4 单旧 reader：旧槽已排空、停止、旧节点不可达。
    IMBOY_CTL_NODE=<journal@127.0.0.1> IMBOY_CTL_COOKIE=<private-journal-cookie> IMBOY_C2G_READER_BACKEND_COOKIE=<private-backend-cookie> escript bin/imboy_ctl db c2g-system-reader-transition --action upgrade --candidate-node <candidate@127.0.0.1> --candidate-fingerprint <actual-new-fp> --candidate-digest <actual-new-reader-digest> --old-node <stopped-old@127.0.0.1> --old-fingerprint <actual-old-fp> --old-digest <actual-old-reader-digest> --drain-digest <actual-drain-sha256>

旧、新 cohort 不得共用证书。PLANNED 是准备提交的 receipt，不是成功。
只有 COMMITTED、实际候选证书 active 同 epoch、真实 member-control-v68
能力探针 ready、持久退役集合核对、独立旧证书实际 mTLS 拒绝正文、
以及真实业务正负验收全部通过，才可恢复流量。超时或中断后只读核对同一持久
receipt；若已提交 V5 但 marker 未完成，可显式 --action resume，继续传原始旧节点/指纹/摘要（fresh 无旧节点）、
原始 --drain-digest（不是 receipt 或新摘要）及同一实际候选摘要；控制器重新计算与
持久化完全相同的 receipt，只补同一 marker，
不提高 epoch、不扩大 cohort；任何未知状态保持 HOLD。

嵌入式单节点（先隔离外部流量，使用相同候选节点私有 ctl）：

    escript bin/imboy_ctl db c2g-system-reader-probe
    escript bin/imboy_ctl db c2g-system-reader-embedded-drain --candidate-fingerprint <actual-new-fp> --candidate-digest <actual-new-reader-digest>
    escript bin/imboy_ctl db c2g-system-reader-embedded-transition --action upgrade --candidate-fingerprint <actual-new-fp> --candidate-digest <actual-new-reader-digest> --drain-digest <actual-drain-sha256>

全新真实 legacy floor 使用 fresh；实际已是 V4 使用 upgrade；已提交同一
V5 marker 补验使用 resume（同上 receipt）。排空命令调用既有应用停止
接收/关闭监听器逻辑，仅用于受控部署，不自动切换 schema。
INSTALLED_RESTART_REQUIRED 不是对外就绪：须用相同候选标准入口重启同一
持久 Journal，重新验证 reader 指纹/摘要、V5 floor、成员能力 ready、
真实历史消息/ACK 与成员控制恢复。在未知结果或旧版本仍可读正文时保持 HOLD，
不降低 floor、清库、重用旧证书或恢复会丢事件的备份。

已持久化 schema 5 的本地实例，旧 c2g-reader-probe 也拒绝返回普通 local；
因此原自动蓝绿发布/回滚命令在旧槽快照或回滚读端检查处保持 HOLD，不得在
旧读端失败之前先停旧槽/切流。仅真实 legacy、有效 schema 4 或精确证明
旧 API 不存在的旧 release 保持本地兼容路径；RPC 错误、未知或畸形 floor
不是 legacy。V68 后续发布须走上述显式受控流程；当前不宣告 V68 自动蓝绿
滚动升级/自动回滚可用。

普通离线升级或重签中断恢复的 reader 证明必须在任何停止、重签或迁移前
核对。活旧槽先用候选控制器只读探测，schema5 或未知立即拒绝；只有
实际旧 writer 停止后才原子保存权限 0600 的
.imboy-offline-upgrade.reader-floor-v4，绑定本次候选与旧完整源码/节点名/
release/端口/Journal 配置以及实际旧 reader 观察结果。远端还绑定精确
持久 inventory 摘要。中断后旧槽已停只能复用这份完全匹配的已停证明；
没有该证明、版本身份或 inventory 已变化，不得猜测 V4 或自动 resume。
先通过原版本及原数据的受控恢复/独立核验确认当前真实 reader floor，
再决定是否走显式 V68 部署控制器；禁止人工伪造证明文件。成功完成离线
维护清理该证明。正常启动或切流前不会自动提高 schema5。
