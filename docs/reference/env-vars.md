# 环境变量与配置参考 / Environment Variables & Configuration Reference

> **Last Updated:** 2026-10-11
> **真源 / Source of Truth:**
> - `deploy/.env.example`（部署期变量）
> - `config/sys.config.example` 及 `config/sys.*.config` 结构（运行时配置键）
> - `src/lib/imboy_env.erl`（`IMBOY_*` → sys.config 键的覆盖映射）
> - `src/imboy_app.erl: validate_runtime_config/0` + `src/lib/imboy_secret_policy.erl`（生产 fail-fast 必填清单）
>
> 部署流程文档不在本文范围，见 `deploy/README.md`。

## TSID V10 配置边界 / TSID V10 Configuration Boundary

TSID仅消费下表五个覆盖变量，真源为`src/lib/imboy_env_overrides.erl:override_tsid/0`。不配置Cursor/Fence状态目录、store/bootstrap/manifest/catalog或logical-lead参数。升级时移除旧模板中的这些参数；不要删除来源未知的旧状态文件或业务数据。

默认DC/Node只是模板示例，不能用于多个实例。无持久化不保证同毫秒重启、跨重启回拨或同NodeId多实例唯一，见[TSID风险规范](./tsid-field-convention.md)。

V10 has five runtime overrides and no persistent cursor/fence directory. Unique NodeIds and restart risk review remain required.

## 配置加载链

1. **构建期**：`IMBOYENV` 决定加载 `relx$(IMBOYENV).config` + `config/sys.$(IMBOYENV).config`（未设置回退 `relx.config` + `config/sys.config`，后者不存在时回退 `sys.config.example`）。选中的 sys 配置被复制为 `config/sys.runtime.config` 后启动。
2. **启动期**：`imboy_env:override_from_env/0` 读取进程环境里的 `IMBOY_*` 变量，覆盖 sys.config 同名键。**优先级：`IMBOY_*` 环境变量 > sys 配置文件。**
3. **环境判定**：`imboy_env:current/0` 读取 `IMBOYENV`（缺省回退 `application env imboy.env`，最终 fail-safe 为 `prod`）。`imboy_app:is_strict_env/1`：**仅显式 `dev` / `local` / `test` 宽松，空或未知值一律按生产严格校验。**

<!-- AUTO-GENERATED:fail-fast-required BEGIN（提取自 imboy_app:validate_runtime_config/0 与 imboy_secret_policy；仅 IMBOYENV ∉ {dev,local,test} 时校验） -->

## 生产 fail-fast 必填（缺任一项节点拒绝启动）

| 变量 | 要求 | 校验来源 |
|------|------|----------|
| `IMBOY_JWT_KEY` | 必填，≥32 字节，与下列两者互异 | `imboy_secret_policy:validate_strict/0` |
| `IMBOY_POSTGRE_AES_KEY` | 必填，≥32 字节，三者互异 | 同上 |
| `IMBOY_ADM_COOKIE_SECRET` | 必填，三者互异 | 同上 |
| `IMBOY_SOLIDIFIED_KEY` | 必填，32 字节（AES-256-CBC + HMAC-SHA512） | `ensure_required_secret` |
| `IMBOY_SOLIDIFIED_KEY_IV` | 必填，16 字节 | `ensure_required_secret` |
| `IMBOY_PASSWORD_SALT` | 必填；**投产后不可更改**（改了存量旧格式密码全部失效） | `ensure_required_secret` |
| `IMBOY_LOGIN_RSA_PUB_KEY_FILE` | 必填，容器内 PEM 路径，文件必须存在 | `ensure_required_file` |
| `IMBOY_LOGIN_RSA_PRIV_KEY_FILE` | 必填，容器内 PEM 路径，文件必须存在 | `ensure_required_file` |
| `IMBOY_API_AUTH_SWITCH` | 必须为 `on`（生产显式开启 API 认证） | `ensure_api_auth_switch_on/0` |
| `IMBOY_PG_PASSWORD` | 必填且不得为默认/弱值（`123456`/`password`/`abc54321`/空 均拒绝；`pg_conf` 与 `super_account` 同步校验） | `ensure_pg_password_not_default/0` 等 |
| `IMBOY_PAYMENT_MODE` | 外部支付网关启用时必须为 `live`；strict 环境下 `sandbox` 直接启动失败（sandbox 跳过回调验签） | `ensure_payment_gateway_config/0` |
| `IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES` | 商务版（`IMBOY_PRODUCT_PROFILE=enterprise`）必填：≥1 个可信 Ed25519 公钥文件 | `ensure_plugin_signature_config/0` |

<!-- AUTO-GENERATED:fail-fast-required END -->

<!-- AUTO-GENERATED:conditional-required BEGIN（提取自 imboy_app ensure_jpush_if_push_enabled / ensure_sms_if_enabled / ensure_payment_gateway_config 与 deploy/.env.example） -->

## 条件必填（由功能开关驱动）

| 前提条件 | 必填变量 |
|----------|----------|
| 推送启用（`{push, enabled, true}`） | `IMBOY_JPUSH_APP_KEY`、`IMBOY_JPUSH_MASTER_SECRET` |
| 短信启用（`IMBOY_SMS_SWITCH=on`）且平台 `yjsms` | `IMBOY_YJSMS_ACCOUNT`、`IMBOY_YJSMS_SECRET`、`IMBOY_YJSMS_URL` |
| 短信启用且平台 `jsms` | `IMBOY_JPUSH_APP_KEY`、`IMBOY_JPUSH_MASTER_SECRET`、`IMBOY_JSMS_TEMP_ID`、`IMBOY_JSMS_SIGN_ID` |
| 外部支付网关启用（`IMBOY_PAYMENT_GATEWAY_ENABLED=true`，`IMBOY_PAYMENT_MODE=live`） | 微信：`IMBOY_WECHAT_MCH_ID` / `IMBOY_WECHAT_APP_ID` / `IMBOY_WECHAT_API_V3_KEY` / `IMBOY_WECHAT_CERT_SERIAL` / `IMBOY_WECHAT_PRIVATE_KEY` / `IMBOY_WECHAT_PLATFORM_PUBLIC_KEY`（`IMBOY_WECHAT_NOTIFY_URL` 留空由 install.sh 派生）；支付宝：`IMBOY_ALIPAY_APP_ID` / `IMBOY_ALIPAY_PRIVATE_KEY` / `IMBOY_ALIPAY_PUBLIC_KEY` / `IMBOY_ALIPAY_PID`（证书模式另需 `IMBOY_ALIPAY_APP_CERT_SN` / `IMBOY_ALIPAY_ROOT_CERT_SN`，可选 `IMBOY_ALIPAY_AES_KEY`，`IMBOY_ALIPAY_NOTIFY_URL` 可派生）；Stripe：`IMBOY_STRIPE_SECRET_KEY` / `IMBOY_STRIPE_WEBHOOK_SECRET`。**至少一个网关凭据完整。** |
| Garage 附件存储（文件上传必需） | `IMBOY_GARAGE_ENDPOINT`、`IMBOY_GARAGE_BUCKET`、`IMBOY_GARAGE_ACCESS_KEY`、`IMBOY_GARAGE_SECRET_KEY`；社区版 compose 内置 garage 时 endpoint 默认 `http://garage:3900` |

## deploy/.env.example 变量全表

### 客户填写与核对

五个域名必须是互不相同的真实纯域名，`CERTBOT_EMAIL` 必须填写。`TURN_DOMAIN` 不因
`LIVEKIT_TURN_ENABLED=false` 而变为可选。独立清理数据库账号及条件字段、预检命令见
[客户填写与自动生成](../../deploy/README.md#customer-input)；下面的占位值不能用于正式部署。

| 变量 | 默认值 | 说明 |
|------|--------|------|
| `API_DOMAIN` | `api.example.com` | 后端 API + WebSocket 域名 |
| `ADMIN_DOMAIN` | `admin.example.com` | 管理后台域名 |
| `CS_WIDGET_DOMAIN` | `cs.example.com` | 客服 Widget 域名（五个必填域之一，须与其余四域互不相同） |
| `IMBOY_BASE_URL` | `https://api.example.com` | 对外 API origin，必须恰为 `https://<API_DOMAIN>`（preflight 精确比对）；presign 公网基址另见 `IMBOY_GARAGE_PUBLIC_ENDPOINT` |
| `RTC_DOMAIN` | `rtc.example.com` | LiveKit RTC 信令域 |
| `TURN_DOMAIN` | `turn.example.com` | LiveKit embedded TURN 域（TLS 固定 5349） |
| `CERTBOT_EMAIL` | `ops@example.com` | Let's Encrypt 通知邮箱 |
| `IMBOY_DIRECT_CLEANUP_PG_USER` | 空 | 独立清理数据库 LOGIN；与业务账号不同，由交付方创建并授权，安装器不创建该账号 |

### 安装器自动生成（新安装；已有有效值保留）

| 变量 | 说明 |
|------|------|
| `POSTGRES_PASSWORD` | PG 密码 |
| `IMBOY_DIRECT_CLEANUP_PG_PASSWORD` | 独立清理账号口令；已有 LOGIN 时须与其实际口令一致，生成值本身不创建数据库账号 |
| `IMBOY_PASSWORD_SALT` | 密码哈希盐，已有用户后不可随意更换 |
| `IMBOY_GARAGE_ACCESS_KEY` / `IMBOY_GARAGE_SECRET_KEY` / `GARAGE_RPC_SECRET` | Garage 凭据与集群 RPC 密钥；产生数据后不得随意更换 |
| `LIVEKIT_API_KEY` / `LIVEKIT_API_SECRET` | LiveKit API 凭据 |
| `GRAFANA_ADMIN_PASSWORD` | Grafana 管理口令 |
| `JWT_KEY` | 核心 JWT 密钥（32 字节） |
| `POSTGRE_AES_KEY` | PG 列加密 AES 密钥 |
| `ADM_COOKIE_SECRET` | 管理后台 Cookie 签名密钥 |
| `IMBOY_SOLIDIFIED_KEY` / `IMBOY_SOLIDIFIED_KEY_IV` | 客户端 init 握手密钥（32B / 16B） |
| `RSA 登录密钥对` | install.sh 生成至 `data/backend_priv/keys/login_rsa_{pub,priv}.pem` |

### 业务开关与部署预设

| 变量 | 默认值 | 说明 |
|------|--------|------|
| `IMBOY_VERSION` | 见 `deploy/.env.example` | 镜像版本。模板值与仓库根目录 `VERSION` 保持一致。部署前核验对应镜像是否已经发布 |
| `IMBOY_PRODUCT_PROFILE` | `standard` | 部署预设：`standard`、`audited`、`overseas_baseline` 或 `phase1_delivery`；不控制商业配额 |
| `IMBOY_PRODUCT_EXPERIENCE` | `chat` | 产品体验开关：`chat` \| `workspace`（改后需受控重启） |
| `IMBOY_E2EE_MODE` | `disabled` | 一期默认；已声明 required/compliance 的会话或配置不得因功能关闭而降级 |
| `IMBOY_FEATURE_E2EE` | `false` | 一期全局功能关闭，拒绝新增密文/room-key；完整启用态延期 |
| `IMBOY_FEATURE_CHANNEL` / `IMBOY_FEATURE_CHANNEL_ORDER` | `true` | 内置频道功能开关 |
| `IMBOY_TEXTGUARD_MODE` | `legacy` | 一期仅本地敏感词；外部检测 `shadow` / `rust` 需明确启用 |
| `IMBOY_SALES_RELEASE` | `true` | 销售发布检查清单开关 |
| `IMBOY_PAYMENT_GATEWAY_ENABLED` | `true` | 外部支付网关总开关（false 时站内钱包不受影响） |
| `IMBOY_PAYMENT_MODE` | `live` | `live` \| `sandbox`（仅本地联调；strict 环境 sandbox 拒启） |
| `IMBOY_PLUGIN_LIFECYCLE_ENABLED` | `false` | 动态插件写操作总开关（子系统 FROZEN，默认关闭） |
| `IMBOY_API_AUTH_SWITCH` | `on` | API 认证开关（生产必须 on） |
| `IMBOY_TRUSTED_PROXY_IPS` | 空（默认 `127.0.0.1,::1`） | 受信反代白名单，逗号分隔；前面还有 LB/ingress 时必配 |

### 可选 / 按需

| 变量 | 默认值 | 说明 |
|------|--------|------|
| `TZ` | `Asia/Shanghai` | 时区 |
| `DATA_DIR` | `./data` | 数据持久化根目录 |
| `POSTGRES_USER` / `POSTGRES_DB` | `imboy_user` / `imboy_pro` | PG 账号与库名 |
| `PG_PORT` / `PG_BIND_ADDR` | `5432` / `127.0.0.1` | PG 宿主机暴露（默认仅本机） |
| `PG_MEM_LIMIT` / `PG_IMAGE` | `4096M` / `imboy/pg18:3.7.0-2` | PG 容器资源与镜像覆盖；PG18 不随 `IMBOY_VERSION` 变化 |
| `BACKEND_PORT` / `BACKEND_BIND_ADDR` | `9800` / `127.0.0.1` | 后端端口与绑定 |
| `BACKEND_MEM_LIMIT` / `BACKEND_IMAGE` | `8192M` / GHCR 随版本 | 后端容器资源与镜像覆盖 |
| `ADMIN_IMAGE` / `IMBOY_WIDGET_IMAGE` | GHCR 随版本 | admin / widget 镜像覆盖 |
| `IMBOY_GARAGE_PUBLIC_ENDPOINT` | 未设置（回落 endpoint） | presign 公网基址（独立 s3 域名或外部存储时设置） |
| `IMBOY_GARAGE_PUBLIC_BUCKET` | `imboy-public` | 公开读桶（scope=public 资源：头像/表情/频道公开图）；未设置时 public 上传会被拒 |
| `IMBOY_ATTACHMENT_REGISTRY` | 未设置（注释模板） | 显式附件存储 registry（单行 JSON，优先级最高；生产推荐，发版替换 release 不会丢失） |
| `IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE` | `true` | registry 无根时由 Garage 四键派生；更换 Garage 地址/桶必须改显式 registry |
| `IMBOY_TALK_RECORD_JOB_WORKER_ENABLED` | `true`（compose 生产档 / helm / native-shell 模板） | 面聊记录后台作业 worker：装配 / AI / 清理重试作业的消费；关闭时录完的记录停在 `assembling`、删除后的存储清理不推进。代码缺省 false（未设置即关闭，启动日志有 WARN）；dev/test compose 档缺省关闭（test 用例直驱 worker） |
| `IMBOY_DIRECT_CLEANUP_PG_USER` / `IMBOY_DIRECT_CLEANUP_PG_PASSWORD` | 空 | direct-v1 清理任务专用 PG 账号（仅属 v5_worker，单独开通） |
| `IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED` | `true`（compose 生产档 / helm / native-shell 模板；dev/test compose 档缺省关闭） | 附件删除 worker：物理删除 `delete_intent` 附件的字节（面聊记录音频、聊天附件）。开启后删除不可逆；关闭时删除后的存储清理一直停在 `pending`、已删内容滞留对象存储。代码缺省 false（未设置即关闭）；仅接受精确的 `true` / `1`（忽略大小写与首尾空白），非法值拒启。不需物理清理的部署显式设 `false` |
| `IMBOY_EB_DIRECT_ENABLED` 与 `EB_PROOF_*`（12 项） | `false` / 模板值 | 企业 direct 独立 proof 身份与探针（启用需 `COMPOSE_PROFILES=enterprise-direct`） |
| `IMBOY_JVERIFICATION_RSA_PRIV_KEY_FILE` | 复用登录 RSA 私钥 | 极光认证私钥 |
| `LIVEKIT_RECORDING_BUCKET` | 未设置 | 录制输出桶（egress 录制当前不可用） |
| `IMBOY_LIVEKIT_WS_URL` | `wss://<RTC_DOMAIN>` | 客户端信令地址覆盖 |
| `LIVEKIT_TURN_ENABLED` | `false` | embedded TURN 开关（前置条件见 .env.example 注释） |
| `LIVEKIT_TURN_CERT_DIR` | 安装器自动展开 | TURN TLS 证书目录（宿主机 certbot 形态才需设置） |
| `IMBOY_SMTP_RELAY` / `PORT` / `SSL` / `USERNAME` / `PASSWORD` / `FROM` | 空 / `465` / `true` | SMTP 邮件（填任意一项即要求整组完整；FROM 空时回退 USERNAME） |
| `IMBOY_SMS_SWITCH` / `IMBOY_SMS_PLATFORM` | `off` / `yjsms` | 短信开关与平台（`yjsms` \| `jsms`；aliyun 无实现会被 preflight 拒绝） |
| `SENTRY_DSN` | 空 | Sentry 监控 |
| `GRAFANA_PORT` / `GRAFANA_BIND_ADDR` | `3000` / `127.0.0.1` | Grafana 端口与绑定 |
| `UPTRACE_ENABLED` | `false` | Uptrace overlay 总开关 |
| `UPTRACE_DOMAIN` / `UPTRACE_ADMIN_EMAIL` | - | Uptrace 域名与管理员邮箱（ENABLED=true 时必填） |
| `UPTRACE_IMAGE` 等 12 项 `UPTRACE_*` | 模板值 | Uptrace overlay 镜像与凭据（安装器生成密钥） |
| `PG_EXPORTER_USER` / `PG_EXPORTER_PASSWORD` | 回落 POSTGRES_* | postgres_exporter 只读账号 |
| `IMBOY_TSID_DC_ID` / `IMBOY_TSID_NODE_ID` / `IMBOY_TSID_DC_BITS` | `1` / `1` / `3` | 全体实例的DC+Node组合须唯一；dc_bits全集群一致，部署范围1..10 |
| `IMBOY_TSID_CAPACITY_WAIT_TIMEOUT_MS` | `100` | 正整数；有界容量等待/竞争预算（ms），不主动借未来毫秒 |
| `IMBOY_TSID_MAX_CLOCK_DRIFT_MS` | `5000` | 正整数；固定Offset时钟与系统钟偏差阈值（ms），readiness检出超限后阻断发号 |

<!-- AUTO-GENERATED:conditional-required END -->

<!-- AUTO-GENERATED:runtime-override BEGIN（提取自 src/lib/imboy_env.erl 头注释与 Makefile LLM 注入段） -->

## 运行时 IMBOY_* 覆盖键（imboy_env:override_from_env/0）

以下环境变量在启动时覆盖 sys.config 同名键（完整映射见 `src/lib/imboy_env.erl` 头注释）：

| 分组 | 变量 → sys.config 键 |
|------|----------------------|
| 核心密钥 | `IMBOY_JWT_KEY`→`jwt_key`；`IMBOY_POSTGRE_AES_KEY`→`postgre_aes_key`；`IMBOY_POSTGRE_AES_KEY_OLD`→`postgre_aes_key_old`（Bot 轮换只读窗）；`IMBOY_ADM_COOKIE_SECRET`→`adm_cookie_secret` |
| URL | `IMBOY_BASE_URL`→`base_url`；`IMBOY_WS_URL`→`ws_url` |
| 数据库 | `IMBOY_PG_HOST` / `IMBOY_PG_PORT` / `IMBOY_PG_PASSWORD` → `pg_conf`；`IMBOY_PG_DATABASE`（别名 `IMBOY_PG_DB`）/ `IMBOY_PG_USERNAME`（别名 `IMBOY_PG_USER`） |
| SMTP | `IMBOY_SMTP_RELAY` / `PORT` / `SSL` / `USERNAME` / `PASSWORD` / `FROM` → `smtp_option` |
| 推送/短信 | `IMBOY_JPUSH_APP_KEY` / `IMBOY_JPUSH_MASTER_SECRET`；`IMBOY_YJSMS_ACCOUNT` / `SECRET` / `URL`；`IMBOY_SMS_SWITCH` / `IMBOY_SMS_PLATFORM`；`IMBOY_JSMS_TEMP_ID` / `IMBOY_JSMS_SIGN_ID` |
| Garage | `IMBOY_GARAGE_ENDPOINT` / `IMBOY_GARAGE_PUBLIC_ENDPOINT`（未设置时回落 endpoint）/ `IMBOY_GARAGE_BUCKET` / `IMBOY_GARAGE_ACCESS_KEY` / `IMBOY_GARAGE_SECRET_KEY` |
| 支付 | `IMBOY_WECHAT_MCH_ID` / `APP_ID` / `API_V3_KEY` / `CERT_SERIAL` / `PRIVATE_KEY` / `PLATFORM_PUBLIC_KEY`；`IMBOY_ALIPAY_APP_ID` / `PRIVATE_KEY` / `PUBLIC_KEY`；`IMBOY_STRIPE_SECRET_KEY` / `WEBHOOK_SECRET`；`IMBOY_PAYMENT_MODE` |
| 功能开关 | `IMBOY_AUTO_MIGRATE`→`auto_migrate`；`IMBOY_API_AUTH_SWITCH`；`IMBOY_PRODUCT_PROFILE`；`IMBOY_PRODUCT_EXPERIENCE`；`IMBOY_E2EE_MODE`；`IMBOY_FEATURE_E2EE` / `IMBOY_FEATURE_CHANNEL` / `IMBOY_FEATURE_CHANNEL_ORDER` |
| 插件 | `IMBOY_PLUGIN_ROOT`（SEC-02 受控插件根）；`IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES`（逗号分隔公钥文件） |
| 遥测 | `IMBOY_UPTRACE_DSN`（含 token 属敏感，只走 env；**未设置则遥测整体关闭**）；`IMBOY_UPTRACE_OTLP_ENDPOINT`：OTLP/HTTP(protobuf) 上报地址，**仅 traces**（无 metrics/logs 出口），仅在 DSN 已设置时生效。未显式设置时按部署形态取值：Uptrace overlay / 安装器启用（`UPTRACE_ENABLED=true`）注入 `http://uptrace:80`（install.sh 装配 overlay 时写入，容器网直连）；其余形态回落代码默认 `http://127.0.0.1:14318`（Backend 与 Uptrace 同机假设，容器内/跨机部署必须显式设置）。不读取标准 `OTEL_EXPORTER_OTLP_ENDPOINT` |
| CS Widget / CORS | `IMBOY_CS_WIDGET_*`、`IMBOY_CORS_*_ORIGINS` 各键由 `imboy_env_overrides` 装载（映射见该模块头注释） |

## 本地开发（IMBOYENV=local）

| 变量 | 说明 |
|------|------|
| `BIGMODEL_API_KEY` / `ARK_API_KEY` / `BAILIAN_API_KEY` | LLM 密钥；`IMBOYENV=local make run` 会从 `.env.local`（优先）或 `.env` 读取并导出到节点进程环境（Makefile LLM 注入段）；可选 `BIGMODEL_MODEL` / `ARK_MODEL` / `BAILIAN_MODEL` 覆盖默认模型 |
| `IMBOY_PG_HOST` / `IMBOY_PG_PORT` 等 | 本地 PG 指向（sys.local.config 的 `pg_conf` 已含本地默认，env 优先） |
| `IMBOYENV` | `local` / `dev` / `test` / `pro`；仅 `dev` / `local` / `test` 跳过生产 fail-fast 校验 |

<!-- AUTO-GENERATED:runtime-override END -->

## 相关文档

- Make 命令：[make-commands.md](./make-commands.md)
- 配置工程笔记（现状评审）：[engineering/configuration-notes.md](./engineering/configuration-notes.md)
- 部署流程与运维变量（ops.env.example）：`deploy/README.md`（不在本文范围）
