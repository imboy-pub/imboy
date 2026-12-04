# 配置布局笔记（Configuration Notes）

> 工程视角 · 描述现状 + 增量改进 · 补充 `docs/archive/review/` 中零散的配置漂移记录

## 现状

**后端配置架构**(`imboy/config/`):
- Git 跟踪 `sys.config`（默认基线）、`debug.config`、`cron.config` 与 `sys.config.example` 模板。
- 本地、生产和运行时生成的覆盖文件按 `.gitignore:11-15,43-45` 排除；`IMBOYENV=local` 会加载本地覆盖并生成运行时配置。仓库只能审计模板与加载逻辑，不能据未跟踪文件推断买家/生产环境的实际值。
- `IMBOY_*` 环境变量运行时优先级最高,经 `imboy_env`/`config_ds` 读取
- `vm.args`(节点名/cookie/端口)、`nginx-imboy.conf`。原 `turnserver.conf`（coturn）已删除——TURN 不再有独立配置文件，由 LiveKit embedded TURN 承载：后端侧是 `{livekit, #{ws_url, api_key, api_secret}}` 配置段（`sys.config.example` 模板 + `IMBOY_LIVEKIT_*` env 覆盖，缺键时入会返回受控错误 `livekit_not_configured`），媒体侧是 `根 docker-compose.yml 的 prod-turn/prod-sni profile` overlay（`LIVEKIT_TURN_ENABLED` 开关）
- 生产 fail-fast:`imboy_app.erl` 的 `validate_runtime_config()` 在 strict env 下 `ensure_required_secret`(jwt_key/postgre_aes_key/adm_cookie_secret/solidified_key 等)+ `ensure_required_file` + `ensure_api_auth_switch_on`

**Flutter**:`example.env`、`flutter_options.yaml`、build flavor;**Admin**:vite env(`VITE_API_BASE_URL` 等 build-arg)。

## App 消息操作灰度开关

`GET /api/v1/app/features` 在产品域开关之外，下发三个独立的 App 灰度键。
在实际加载的 `sys.config` 的 `imboy` 配置段中显式启用，例如：

```erlang
{client_rollout_flags, #{
    <<"chat_multi_select_v1">> => true,
    <<"chat_history_bundle_v1">> => true,
    <<"chat_export_share_v1">> => true
}}
```

仅上述 binary 键的布尔 `true` 开启；缺省、非 map、字符串和数字均关闭，未知键不回显。
这些键不改变编译产品域、产品清单或 Admin 域开关。隔离验收环境应明确配置并检查真实响应，
不能用客户端测试覆盖代替服务端下发；示例不表示自动开启生产灰度。

## 限流、依赖保护与可选功能降级 / Resilience

`config/sys.config.example` 中的 `throttle.rates`、`imboy.dependency_guards`
与 `imboy.degraded_features` 是本轮保护配置的来源。依赖策略在启动时校验、
装配到监督树；更新依赖预算后应重启应用，不要在请求路径安装或重置 fuse。

### 限流 / Rate limiting

throttle 固定在上游 0.3.0 的 commit
`4f5fb17c9d4a86ba016e7011648ae5dfe539ac01`；
`vendor/throttle/` 记录 ETS 生命周期补丁及原许可证，Makefile 对干净构建和
已有依赖缓存应用同一覆盖。`erlang.mk` 不修改。

- 设置 `{throttle, [{auto_setup, false}, ...]}`，由 `imboy_app:init_throttle_rates/0`
  在环境覆盖完成后统一装配。删除旧的重复 `refreshtoken` / `throttle_ws` 项，
  分别改为 `*_second` 和 `*_minute` 两个独立 scope。
- 同配置 `setup` 幂等；显式 `configure` 保留已消费额度和当前窗口截止点。
  临时 worker 重启保留 supervisor 持有的计数；整个 throttle 应用重启后，
  未重新完成可信启动装配的请求返回不可用，不由请求现场创建空桶。
- HTTP 入口中间件、刷新令牌与 WS 握手超额返回 429 与 `Retry-After`；
  其他业务防抖保留既有超额响应。限流设施不可用时明确拒绝操作。
  WS 使用明确的限流/暂不可用业务响应；存活与就绪探针不消费业务额度。
- `login_attempt_ds` 仍是登录/IP/oidc_request 的唯一权威；不得将这些 scope
  同时写入 `throttle.rates`。

这些是**节点内固定窗口计数**，不是令牌桶、滑动窗口或跨节点全局配额。
秒桶与分钟桶串联抑制部分边界突发；扩容时不能把单节点阈值解释为部署总量。

### 依赖保护 / Dependency protection

使用纯 Erlang `fuse` 2.5.0，固定 commit
`2187bb52b4d7f5af78ec1ce73a0683403d8a46db`。
策略键包括 `timeout_ms`、`max_in_flight`、`failure_limit`、`window_ms`、
`reset_ms`。示例值是初始预算，需依据实际延迟、连接池容量和故障演练调整，
不表示已验证生产 QPS 或百万活跃消息吞吐。

| 依赖 | 保护边界 |
| --- | --- |
| `pgsql` | 查询、只读查询和事务入口；有限 pooler 等待；超时取消/丢弃连接；保留调用者事务上下文 |
| `object_storage` | 服务端 Garage GET/PUT/HEAD/DELETE/Copy；客户端直传本身不经过本节点 fuse |
| `push_jpush` / `push_fcm` / `push_apns` | 各推送通道分别计数；FCM token 请求共享 FCM 故障域；到期取消流 |
| `{llm, ProviderName}` | 从有限的 provider 配置展开；各提供商独立计数；流式响应具有总时限 |
| `webhook` | 只限制并发和时间，`circuit => false`；一个客户目标故障不能熔断其他目标 |

启用保护时，Gun 推送响应的正文等待使用绝对截止时间，连续的小分片不会延长
预算；正文最多保留 1 MiB。FCM token 刷新与消息发送分别是一次 HTTP 操作，
共享 `push_fcm` 熔断计数，各有操作预算；不把两次操作之和称为整次发送预算。

With protection enabled, Gun push bodies have an absolute deadline and a 1 MiB
limit. FCM token refresh and message delivery share a circuit but retain separate
HTTP operation budgets.

千帆开启保护后，仅缓存 get/set 在受截止时间和调用者监控约束的辅助进程中
执行，OAuth 与聊天请求仍在原调用者内执行。冷缓存可以并发刷新，受 provider
的 `max_in_flight` 限制；关闭保护时保留原来的 memo 合并等待行为。

For guarded Qianfan calls, only cache get/set runs in bounded helper processes;
OAuth and chat stay in the original caller. Cold refreshes may run concurrently
within the provider's admission limit. Disabled guards retain legacy memo behavior.

失败计数覆盖依赖超时、连接故障及 HTTP 5xx，不将普通验证失败、鉴权失败、
额度不足或数据库唯一约束冲突当成依赖故障。并发名额在调用者退出时回收；
owner 或 fuse 服务重启期间保守暂停准入，避免旧的在途请求与重建的预算叠加。
PG 取消和归还还有有限清理时间，截止时间不等于调用线程在同一毫秒完成回收。
通用 guard 把截止时间交给适配器执行，不强杀业务回调；新增适配器必须将剩余
预算传到 I/O 并在异常/超时后取消或关闭。它不能为忽略预算的任意回调或 CPU
死循环提供硬执行时限。
已确认成功的 COMMIT 不因迟到定时器改写为失败；未知提交结果不得自动重放。

`fuse` 使用窗口内失败次数及定时复位，**没有严格的半开探测状态机**，也不是
慢调用比例/错误率熔断器。复位后的恢复流量受 `max_in_flight` 约束。
升级既有部署时必须加入 `dependency_guards` 策略表；配置缺项保留旧行为，
不会仅因升级代码而自动启用依赖保护。`{dependency_guards, false}` 是显式回滚
开关；启用后找不到 owner 或策略则拒绝操作，不静默绕过。它不关闭既有
PostgreSQL statement_timeout 或网络超时。

Existing deployments must add the policy map to enable protection. An absent key
retains legacy behavior; explicit `false` is the rollback switch.

### 可选发现功能 / Optional discovery

`{degraded_features, [group_discovery, channel_discovery]}` 可在节点故障处理时
关闭公开发现查询；仅接受这两个功能。默认空列表。数据库不可用时这些读接口
也可返回显式空兜底，查询程序错误仍返回错误。身份、授权、消息写入、已读进度
和付款结果不使用此空兜底。

正常成功仍为原来的 `code: 0` + `payload`；降级成功额外包含顶层 `meta`：

```json
{
  "code": 0,
  "msg": "temporarily_unavailable",
  "payload": {"list": []},
  "meta": {
    "degraded": true,
    "feature": "group_discovery",
    "reason": "dependency_unavailable",
    "source": "empty_fallback",
    "retry_after_ms": 30000
  }
}
```

分页接口的 payload 另带 `total: 0`。兜底响应设置 `Cache-Control: no-store`；
普通无结果不附带 `degraded`。客户端必须读取独立的顶层元数据，保留现有内容并
显示可重试错误，不能把兜底空覆盖为正常空列表。HTTP 429/503 的分类优先于
body 内的业务码；业务码仍独立保留。写请求不得因通用网络重试而自动重放。

发布时先部署识别 `meta.degraded` 与 HTTP 429/503 的客户端，再部署本后端版本
并配置依赖保护，避免旧客户端将兜底空当作真实空结果。依赖故障的自动兜底随
后端代码生效；`degraded_features` 只控制主动关闭哪些可选功能。HTTP CORS
响应会暴露 `Retry-After`，使允许的跨域客户端能够读取重试提示。

Roll out compatible clients before this backend version and its dependency policies.
Automatic fallbacks apply when the code is deployed; `degraded_features` controls
operator-disabled features. Allowed origins can read the exposed `Retry-After` header.

节点可读取 `imboy_dependency_guard:status(Name)`，并订阅
`[imboy, dependency, rejected]`、`[imboy, dependency, completed]` 和
`[imboy, degradation]` telemetry 事件。指标标签使用有限策略名/功能名，
不加入用户 ID、设备 ID、URL 或原始查询内容。

## 优点（配置架构）

- 三层 + env 覆盖的优先级清晰,本地/生产隔离良好。
- 生产启动 fail-fast 校验敏感项,漏配即崩(强于静默用默认值)。
- `.example` 模板齐全,新环境可复制。
- 密钥经 env/config 注入,未入库(gitleaks 门 + 评审复核确认)。

## 潜在改进

1. **默认值/文档漂移修正**(优先级中,增量):
   - `msg_archive_enabled` 在 `sys.config` 为 true,根 `CLAUDE.md` 称默认 false(见 review P3-1)——统一文档与配置。
   - 默认 `ws_url` 指向不存在的 `/ws`,真实路由 `/api/v1/ws`(见 review P1-P6)——修默认值或加 preflight 校验。
   - `adm_cookie_secret` 有硬编码默认 `imboy-adm-cookie`(见 review P1-A3)——建议无默认值直接依赖 fail-fast,消除误配穿透。
2. **配置项文档化**(中):关键配置项集中说明(用途/默认/生产要求),降低漂移。当前配置语义散落在多个 `.config` 注释与 CLAUDE.md。
3. **多环境一致性校验**(低):`.example` 与实际 config 的键集 diff 进 preflight,防漏配新键。
4. **fail-fast 覆盖面复核**(中):`validate_runtime_config` 依赖 `is_strict_env` 判定;记录并测试"误配 IMBOYENV 导致 strict 判定错误"的兜底(见 review 对 P1-A3 的裁决)。

## ecron 定时任务键名约束（易错）

周期作业统一在 `config/sys.config.example` 的 `{ecron, [...]}` 段定义。当前 pin 的 ecron v1.1.1（`include/deps.mk`，`sys.config.example` 内注释所写 v1.1.0 已过时）只消费 `local_jobs`（每节点各跑）或 `global_jobs`（集群单实例，依赖 global 注册与 quorum）两个键；写成 `{jobs, [...]}` 不报错但**整段静默不生效**（2026-09-09 之前入仓的作业块曾因此从未被调度，已修正为 `local_jobs`；仓内作业均幂等/带守卫，双节点重复执行安全）。

两点运维须知（源自 wiki Configuration 页回流，2026-09-30）：

1. **作业在节点重启后才真正激活**。旧版本升级后首次重启时各作业第一次实际运行：支付对账首跑回看约 25 小时，清理类按各自阈值扫描——属预期行为，不必告警。
2. **验活方法**：节点启动后执行 `ecron:statistic().`，应返回各作业且 `status => activate`、`ok` 计数随周期增长；返回 `[]` 即配置键名有误或 ecron 未启动。

## 相关模块

`imboy/config/*.config`、`imboy/config/vm.args`、`imboy/src/lib/imboy_env.erl`、`imboy/src/ds/config_ds.erl`、`imboy/src/imboy_app.erl`(validate_runtime_config)、`imboyapp/example.env`、`imboyadmin/vite.config.ts`

## 优先级

| 建议 | 优先级 |
|---|---|
| 默认值/文档漂移修正(archive_enabled/ws_url/cookie) | 中 |
| fail-fast 覆盖面复核与测试 | 中 |
| 配置项集中文档化 | 中 |
| .example 键集 diff 进 preflight | 低 |
