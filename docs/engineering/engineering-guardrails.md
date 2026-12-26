# 工程守则（跨车道硬规则 / engineering-guardrails）

> 版本 1.4 | 2026-12-26 增补 §8（真机初始化配置）| 2026-11-25 首版（R0 容量治理车道 P1-1 实证）| 2026-12-06 增补 §5（MVP03 WAL-only 车道实证）| 2026-12-15 增补 §6（生产发布停机事故实证：同目录 [deploy-outage-2026-12-14.md](./deploy-outage-2026-12-14.md)）| 2026-12-16 增补 §7（共享 PG 数据卷事故实证）
> 证据链：同目录 `r0-capacity-remediation-design.md`（§11 勘误）、`r0-capacity-test-results.md`（六态总账）、`r0-capacity-status.json`；实施 PR #78（merge commit `62ebb54ed`）。
> 根级 `AGENTS.md`「AI 使用指引」第 9 条指向本文件。修改任一条前先复核证据是否仍然成立。

## 1. cowboy/WS 生命周期改动：必须隔离节点真实链路验证

**规则**：凡涉及 cowboy websocket handler、ranch listener 生命周期（升级、接管、supervisor 模式、listener opts）的改动，合并前必须在隔离 release 节点用真实升级链路验证；EUnit/meck mock 不能作为此类行为的证据。

**背景（R0 实证）**：

- cowboy supervisor 模式升级会**替换进程**：`init/2` 的 pid 在 101 升级后 ~1s 内退出，ws 循环跑在另一个幸存进程。R0 第一版准入名额挂在 init pid 上，EUnit 全绿、cap 仍静默失效——只有隔离节点 recorder 抓到（勘误与修复见 `6825219c2`）。
- ranch `normalize_opts/1` 把 bare-list 形态 TransportOpts **只当 socket_opts**：钉住 `max_connections`/`num_conns_sups` 必须 map 形态（TLS 证书也要放进 socket_opts），否则误传 gen_tcp。

**操作要求**：

- 隔离 release 节点：复制 vm.args 改 `-name`，以 `VMARGS_PATH=<副本>` 启动（`NAME=` 在 `foreground` 模式不生效）。
- 停止节点只用 RPC `init:stop`（release 带 `-heart`，强杀会被拉起）。
- 验证点必须覆盖真实 WS 握手 → 升级 → 幸存进程认领 → 释放的全程。

## 2. 容量数字口径：预算参数 ≠ 实测容量

**规则**：20,000 并发连接是属主批准的**预算参数**，不是实测生产承载能力；任何文档、报告、对外材料不得写成"实测/已验证的生产容量"。交付报告必须区分 已实现/已编译/已测试/已压测/已验证/尚未验证。

**背景（R0 实证）**：本机 rig 对真实 imboy 的服务端稳态天花板 ≈1.6–1.8k（recorder 三轮复现）；`bench_websocket.sh` 在 ≥3k 时报的 connected/held 是客户端半开假象（裸 cowboy 可到 16.2k；真实服务含 per-conn 鉴权/DB/user_server 成本）。

**操作要求**：引用容量数字时写明口径（预算参数/客户端口径/服务端实测）；压测前先认清 rig 天花板。

## 3. EUnit 库纪律：一次性库 + 聚焦枚举

**规则**：PG 相关测试禁止打共享 dev 库；"全量绿"结论必须先确认枚举范围。

**背景（R0 实证）**：裸 `make eunit` 经 `config/sys.runtime.config` 默认连共享 dev 库 imboy_v1@4323——迁移守卫（out_of_order[275]）拦截后零写入，但那是守卫在挡，不是流程在挡。另外裸 `make eunit` 依 erlang.mk 枚举（剔除与 src 模块同名的 `*_tests`），**新增测试模块根本不在全量跑里**。

**操作要求**：

- 用 `IMBOY_PG_*` env 覆盖指向一次性测试库（容器 `imboy/pg18:3.7.0-2`，12 扩展按 `test/common/inttest_marker_db.erl` 顺序安装）。
- 分支自有覆盖须 `EUNIT_MODS=<mod>` 聚焦跑 + CT 定向跑；不要把"全量没跑过它"误读成"全量过了它"。
- 失败集比对：与上一次 triage 清单逐项 `comm` 比对再下"零新增"结论；CI 基线红灯逐 job 双侧取证（PR 侧 + main 侧各跑一次同 job）。

## 4. 进程/端口清理：只用精确 PID

**规则**：禁止用路径/名称模式杀进程（`pkill -f <模式>`、宽匹配 `pgrep` 管道）。

**背景（R0 实证）**：`pkill -f "_rel/imboy/bin/imboy"` 两次误杀主检出 prodready_e2e（worktree 与主检出 argv 同含该路径；`pgrep -fl beam` 因 argv 重写漏检）；heart 连带清掉后 beam 自停。

**操作要求**：先 `lsof -ti :<端口>` 等精确手段枚举 → 逐 PID 核对 cwd/argv → 按 PID 处理；停止 release 节点用 RPC `init:stop`（见 §1）。

## 5. 跨仓引用路径：移动文件当次必须同步清扫消费仓

**规则**：本仓移动/重组任何被其他仓（imboyapp/imboyadmin 等）引用的脚本、配置或 include 文件，**移动的同一个 PR 内**必须 sweep 全部下游仓引用并同步修改；下游仓的 CI source-lock 重钉（relock）前，必须先把新钉 SHA 的仓树与消费侧全部引用路径逐条对账。

**背景（MVP03 WAL-only 车道实证，2026-12-06）**：PR #112（`0faee67205`，scripts 重组）把 `generate_product_features.py` 移到 `scripts/checks/features/`；imboyapp 侧 14 处引用停留旧路径。旧 source-lock 恰好钉 pre-#112 的 backend SHA，引用一直命中，缺陷隐身 4 天；relock 到 `8f30136ac` 当天**七类 CI 红门同根因爆发**（PR tests 矩阵 14 job 经 framework gate 全量 ENV_MISSING 连坐、Route Smoke 177 例 BLOCKED、Debian 13 core 6 例 `PRODUCT_MANIFEST_VALIDATION_FAILED:FileNotFoundError`、UIUX shared gates seal BLOCKED、Auto-test framework 门等）。修复跨两轮：轮 1 修了连续串引用，轮 2 才抓到拆分串形态（test_gate.py 夹具 `'scripts' / 'generate_product_features.py'`）。

**操作要求**：

- 移动文件的 PR：提交前跑一次双形态 sweep——连续串 `grep -rn "<旧路径>"` **加**拆分串 `grep -rn "<文件名>" | grep -v <新路径>`（pathlib `'scripts' / 'x.py'`、bash 拼接、f-string 都会让连续串 grep 盲区）。
- source-lock relock 的 PR：先 `GET /repos/<o>/<r>/git/trees/<新SHA>?recursive=1` dump 仓树，消费侧引用路径逐条 `grep -qx` 对账后再改锁。
- 测试夹具若以 `__file__` 深度推导仓根（`parents[N]`），随夹具文件移动同步改 N。
- CI 判据：重跑（rerun --failed）**原样复现 = 系统性缺陷**，速死 ≠ infra 抖动；ENV_MISSING 的真因直证在 evidence artifact 的 `environment_missing` 行，不在 job 日志首屏。

## 6. 发布零停机：停旧节点之前，把能验的全部验完

**规则**：发布不得以停机换验证。候选的运行期前置条件——启动级配置、依赖 pin、数据面接管覆盖、持久化身份——必须在停止旧节点**之前**有静态校验或沙箱预演。离线升级（停旧节点 → 迁移 → 启动候选，`api --offline`）是例外路径而非普通发布：不能假定可以自动回退，执行前必须完成停机前预演并显式确认维护窗口。

**背景（2026-12-14 生产停机事故实证，约 18 小时 + 第二次约 6 分半）**：alpha.86 首次发布到生产被要求走离线升级；新版本的五项前置条件直到停机之后才逐项暴露——配置真源缺 `{imboy_journal, ...}` 块、缺 `projector_callback`、服务器 `deps/` 有 17 个依赖停在旧 pin（生产自 9 月起一直用旧依赖配新代码运行）、缺 `journal_lease_tenant`（约 50 个模块硬匹配、无任何安装形态渲染）、31 个存量群未做 C2G 接管回填。每一项都需要在停机状态下跑完一整轮发布才能看到下一项。恢复四分钟后第二次停机：又一次离线发布换了节点名（`prod_1289b2f6d`），候选打不开落盘成员为 `prod_a833bb49f` 的 Journal 数据目录，在 `imboy_journal_cluster` 启动处崩溃循环——门禁当时只校验配置形状，没有任何一处核对“这个节点名能不能打开既有存储”。完整因果链与时间线见 [deploy-outage-2026-12-14.md](./deploy-outage-2026-12-14.md)。

**操作要求**：

- 新增「缺配即拒启 / 即崩」的配置键，**同一个 PR** 必须补齐四件：安装形态渲染（compose / helm / native-shell）、`scripts/release/validate_boot_config.escript` 的规则与 `--self-test` 形状、示例配置、`check_prod_config.sh` 的处置提示。缺一件不得合并。
- 启动守卫与探测脚本的输出契约：只出判定行与键名，不回显配置值；生产配置的任何探测都走这一契约。
- 服务器上改过依赖 pin 之后的第一次发布，日志里构建前、后各须有一行 `PIN_SYNC=OK`；release 内的依赖版本必须等于 `include/deps.mk` 的 pin。
- 离线升级之前：对配置真源跑 `escript scripts/release/validate_boot_config.escript <sys.config>` 必须为 PASS；核对未回填的存量群数与租户绑定；配置备份放 `/root/imboy-config-backups/`（服务器 `config/` 下不在仓库里的文件会被本地源码同步删除）。
- **发布节点名由提交决定**：生产 Backend 用完整候选 Git SHA 派生 `prod_<前 9–40 位小写 hex，默认 9 位>@127.0.0.1`。`DEPLOY_NODE_NAME` 通常留空；填写时仅断言本次派生的短名（不含 `@host`），不能覆盖节点身份或给旧包改名。Journal 落盘成员须与已核验的当前 release 相符。
- **共享 Journal 数据目录只允许一个写者**：已核验的标准节点换名走离线原地重签：停旧 → 重签 → 严格校验落盘身份 → 启新，并按维护窗口处理，不得称为在线蓝绿或零停机。重签支持变长节点名（含 RASN `.dat` 快照流式原子重写），节点名长度上限为 BEAM atom 物理边界 255 字符（`journal_lease_tenant` 的 1..128 字节租户约束不受影响）。回退须绑定目标 release 自己的提交和节点；涉及 Journal 机器版本降级，走经验证的备份恢复流程。同主机的非标准历史节点（允许变长）须显式离线并核验归属；形如 `prod_<sha9–40>` 却与旧包自身 `source-head` 不符的旧固定名，包括 `--offline`，均拒绝自动接管。不得改写旧槽身份，或删除、改名 Journal 数据目录绕过保护。调整保留策略（`required_consumers` / `max_pending_payload_bytes` / `snapshot_interval`）或选民集仍须走 Journal 运维流程。详见[部署手册](../guides/operations/deployment/deploy-script.md)。

  **English:** Derive the Backend node from the full release commit. `DEPLOY_NODE_NAME` only asserts the derived short name. Renaming a verified Journal member on a shared data directory is an offline, single-writer operation, not a zero-downtime cutover. Variable-length node names are supported for rekey (including streaming atomic RASN snapshot rewrite) up to the BEAM atom limit of 255 characters, while legacy takeover still requires explicit `--offline` plus verified ownership. A fixed `prod_<sha9–40>` name inconsistent with its old release's recorded commit remains ineligible for automated takeover, including offline mode.
- 新增绑定持久身份的存储类依赖（Ra 集群成员、DETS 所有权、按节点名归属的状态）时，**同一个 PR** 给启动前门禁补身份核对（`validate_boot_config.escript --node-name`），演练须覆盖“换节点名重启”与“改配置重启”两种形状。
- 恢复旧节点用脚本拼装的启动环境，或照部署手册的完整命令执行，不凭记忆手敲：`IMBOY_E2EE_MODE` 这类值缺省回落会直接改变线上行为（回落到库里的 `required` 即拒收明文消息）。
- 迁移含 contract 或挂在存量表上的围栏触发器时，视作不可回退的发布：必须附「旧 release × 新 schema」兼容性证明，或经批准的离线升级计划。
- 演练栈不得用补丁注入配置来绕过安装 / 部署路径；演练必须走与生产相同的发布命令和配置形状。

## 7. 共享 dev PG 与裸名卷禁碰：合成栈先过隔离检查，测试默认拒绝共享库

**规则**：并行会话共机开发时，（1）任何 compose 项目**必须先过 `scripts/checks/check_resource_isolation.sh compose-check`** 才允许 `up`，跑完后用 `verify -p <项目>` 留存判定；禁止把容器挂到「已存在且无本项目 `com.docker.compose.project` 标签」的命名卷上，禁止发布保留端口（4323/15432/9800/9801/9706/3900/3901/63603/15447）或他人已发布的宿主端口。（2）任何测试/工具**默认拒绝连接共享 dev PG**（imboy_pg18@127.0.0.1:4323、oa-sandbox-pg18@15432）：连接前即失败（`{shared_pg_refused, Port}`），必须显式 `IMBOY_ALLOW_SHARED_PG=1` 才放行；**AI 车道一律禁止设置该变量**。compose 顶层无显式 `name:` 的裸名卷声明，跨项目复用时等价于共享卷——按上一条检查而不是靠 compose 的告警。

**背景（2026-12-16 共享 PG 数据卷事故实证）**：一轮子 Agent 的 compose 把 PG 跑在了他会话 dev 容器 `imboy_pg18` 的数据卷 `imboy_pg18_data` 上：两个 postgres 实例在同一数据目录并存，他会话 dev PG 服务中断约 3.5 秒（旧实例检测到 `postmaster.pid` 失效被迫 immediate shutdown，容器 unless-stopped 重启后从对方停库点恢复）。独立核验另发现：共享库上残留 25 个测试库约 16.4 GB（`attv5_chain_cs15cap` 等钉名库由硬编码 4323 的套件反复创建，事故之后仍在被建）；`pg_database` 里 `directory_sync_demo@4323`、`t6_adm_demo@4323` 等更早的钉名残留早有登记。伤害不是损坏（checksums=on 零告警），而是**边界外的服务扰动与持续误用**。

**操作要求**：

- 合成栈：`compose-check -p <项目> -f <文件>…` → `up`（或脚本 `up` 包装器）→ 结束后 `verify -p <项目>` 存证。compose 顶层卷显式 `name:` 命名空间化；bind 源不得与任何运行容器重叠。
- 测试侧汇合点已挂闸（`test/common/test_pg_guard.erl`）：`inttest_marker_db`（全部 marker 套件、intbe02 等的 resolve/safe_connect）、`test_config:get_test_db_config/0`、`scripts/quality.escript`（full/ct 数据面）、`Makefile rest-api-test`（REST_PG_PORT 缺省 4323）。指向 4323/15432 未放行一律在**连接前**报 `{shared_pg_refused, Port}`。
- 放行只有两条口径：人审场景 `IMBOY_ALLOW_SHARED_PG=1`（自担风险；AI 车道禁止设置）；CI runner `GITHUB_ACTIONS=true` 豁免（CI 的 4323 是 job 自建一次性容器 `imboy_pg_eunit`，不是共享 dev 库）。
- eunit relay（`pg_relay.py`，VM 连 15432 → 转发 4323）属于共享库使用：同样需要 `IMBOY_ALLOW_SHARED_PG=1` 显式放行； relay 存在的意义（楔死 fork 子进程的按进程拦截）不能替代隔离库。
- DB-backed 套件一律走 `inttest_marker_db:provision`（env 前缀 + 一次性 marker 库 + release 整库 DROP）；禁止硬编码 dev 库 4323 账号与钉名库（两个 cs 套件已不再使用钉名库；共享 dev PG 内的残留库 `attv5_chain_cs15cap` 仍在，待属主授权删除）。残留清理属属主授权操作，测试只增删自己 lifecycle 内的 marker 库。

<a id="qa-init-decryption"></a>

## 8. 真机 QA 启动报「配置解密失败」

**识别**　App 显示「配置解密失败：应用与服务端安全密钥不一致」，或日志出现 `initConfig`、`initConfigDecryptFailed`、`InvalidCipherTextException` 时，先查初始化。即使 `/healthz`、`/readyz` 和 `/api/v1/init` 都返回 200，也要单独验证 App 能解密并解析配置。两台设备同时失败时优先查共用的构建参数和服务端配置。单凭异常不能判定密钥错误。

1. **确定目标。** 核实真机实际安装的 QA 包名、APK 哈希、编译环境、API 与 WS 地址。使用回环地址时逐台检查 ADB reverse 与目标节点。确认请求到达本轮隔离节点。若没有响应，先排查路由和服务可用性。
2. **检查有效配置。** 查看节点启动日志中的 `solidified_key not set` 或 `solidified_key_iv not set`。开发环境留空会触发本地派生，换节点名可能改变结果，不能假定与 Flutter 一致。核对启动进程实际加载的配置和环境变量，尤其是 release 外部配置、容器和清空环境的启动脚本。只记录配置来源、是否设置和长度校验结果。
3. **对齐本轮隔离 QA。** 从同一份私有临时配置向后端和 App 分别传入下表对应值。为本轮独立随机生成，例如分别取 16 和 8 个随机字节编码成十六进制文本。后端重启本轮节点，App 用 `APP_ENV=local` 和 `--dart-define-from-file` 重新构建。仅更新签名匹配的 QA 包，签名不同用独立 QA 包名并存。热重载不能改变编译参数。

| 后端进程环境变量 | Flutter local 编译参数 | 文本字节数 |
|---|---|---|
| `IMBOY_SOLIDIFIED_KEY` | `SOLIDIFIED_KEY_OVERRIDE` | 32 |
| `IMBOY_SOLIDIFIED_KEY_IV` | `SOLIDIFIED_KEY_IV_OVERRIDE` | 16 |

4. **分层验收。** 两机冷启动，分别核实初始化解析成功、正常账号登录、WS 连接、首条消息到达。若配置一致仍失败，检查实际响应结构、版本、截断与客户端异常类别。GCM 自带 nonce，不能把 GCM 失败直接归因于旧版 IV。只有初始化通过后，才把后续问题归入登录或消息链路。
5. **保护数据。** 不使用生产配置，不清数据、不卸载正式包、不跳过校验或回退加密协议。临时文件仅当前用户可读，用后销毁。禁止在仓库、日志、截图或交接记录中保存密钥、令牌、原始响应或完整编译参数。QA 编译产物按含测试配置处理。

实现依据见后端 `src/lib/imboy_secret_policy.erl` 的 `ensure_solidified_keys/0`、`src/lib/imboy_env.erl`，以及 App 的 `lib/config/env_local.dart`、`lib/config/init.dart`。其他 flavor 或环境先核实实际实现，不直接套用 local 覆盖参数。
