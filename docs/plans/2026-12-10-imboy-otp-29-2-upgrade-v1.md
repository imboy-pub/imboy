# IMBoy Erlang/OTP 29.2 升级方案与执行记录

> 状态：PR #249 已合并（CI 基线钉 OTP 29.2）；生产服务器宿主机 OTP 已按属主 2026-12-11 授权升级到 29.2（见 §14）；生产 release 切换在下次蓝绿部署时自然发生（构建即打包 ERTS 17.x），仍走既有就绪门+自动回滚
> 建立日期：2026-12-10
> 基线仓库：`imboy-pub/imboy`
> 基线分支：`main`
> 基线提交：`c83365b275d35dfc14d1b40a089fe1e7fa1d1946`
> 目标版本：Erlang/OTP 29.2（ERTS 17.1.3）

## 1. 目标与边界

将 IMBoy 后端构建、测试与自包含 Release 的验证基线升级到 OTP 29.2，获得 OTP 29.2 的安全修复和运行时修复，同时保持业务协议、数据库结构、Journal 协作协议和客户端接口不变。

本次仅修改后端仓库。Flutter 客户端和管理后台仓库不依赖 Erlang/OTP 运行时，不纳入代码升级范围；仅在后端完成后执行必要的端到端兼容性验证。

不在本任务中：
- 不升级 OTP 大版本（仍为 OTP 29）。
- 不升级 Cowboy、Ra、Journal 或其他第三方依赖，除非兼容性测试证明是必要条件。
- 不修改 C2C/C2G/S2C/ACK/Journal 业务语义，不重构 WAL。
- 不发布生产镜像、不修改生产服务器、不执行生产滚动升级。
- 不绕过三仓既有 PR、CI、治理和镜像签名/摘要校验门禁。

## 2. 当前基线（已从 GitHub main 读取）

- 后端 main：`c83365b275d35dfc14d1b40a089fe1e7fa1d1946`。
- `docker/backend_Dockerfile` Builder 已更新为 `erlang:29.2.0.0@sha256:e5e4ee4c610cd1fa96eeaa1f907b92d2a1afb539bbcf269d9364f65efd6971eb`（多架构 OCI index digest）。
- `.github/workflows/backend-ci.yml` 编译矩阵为 OTP `29`、`28`，OTP `27.3` 为实验项。
- 同一 CI 的 Debian 13 core-EUnit 容器已更新为 `erlang:29.2.0.0-slim@sha256:de31fab1ce58d55ab242276b97be0f116589e8ad3bb394556e436990670e6cb6`（多架构 OCI index digest），版本断言为 OTP `29.2` / ERTS `17.1.3`。
- `Makefile` 使用 erlang.mk + relx，Release 配置要求自包含 ERTS（`include_erts=true`）。
- `.github/workflows/backend-runtime.yml` 负责真实 Release 镜像构建、非 root 运行、挂载权限和本地 Compose smoke。
- 后端依赖版本集中在 `include/deps.mk`；本次不主动变更依赖锁定版本。

## 3. OTP 29.2 上游变化与兼容性关注点

OTP 29.2 于 2026-12-09 发布，目标组件包括 ERTS 17.1.3、kernel 11.0.5、stdlib 8.1.3、crypto 5.11、public_key 1.21.10、ssl 11.8、ssh 6.1。

专项审计必须覆盖：

1. TCP packet parser：OTP-20574 / CVE-2026-128875，核查所有 socket listener 的 `read_ahead`、`packet`、`buffer` 组合。
2. `decode_packet/3` 与 packet_size：OTP-20583 / CVE-2026-133565，核查外部输入是否可控制包长度或解码选项。
3. Erlang Distribution：OTP-20557，回归分片消息头、集群节点重连和跨节点 RPC。
4. SSL/TLS：OTP-20550、OTP-20596 等，回归主动关闭、recv timeout、异常/无序证书链和 TLS 握手。
5. public_key：严格解码及证书链校验变化；核查自签/内部 CA、SAN、通配符域名和证书链配置。
6. SSH/SFTP：严格公钥/签名解码及 SFTP root 符号链接路径修复；仅在项目确实使用 Erlang SSH/SFTP 时列为业务阻断项。
7. NIF/端口/系统动态库：核查所有本地 NIF、外部端口程序、OpenSSL ABI 和 Debian 13 运行依赖。

不得仅因某组件出现在 OTP 变更记录中就推断 IMBoy 一定受影响；必须通过代码搜索、配置追踪或可重复测试建立证据。

## 4. 首轮静态兼容性审计（基于 main 源码搜索与定点阅读）

本节是首轮代码证据，不等于全部协议和运行时验收完成。

- TCP listener：`src/imboy_app.erl` 的 `start_clear/2`、`start_tls/2` 经 Cowboy/Ranch 启动；`base_socket_opts/1` 只设置 `{port, Port}` 或 `{ip, Ip}` + `{port, Port}`，没有显式配置 `{read_ahead,false}`、`{packet,...}` 或 `{buffer,...}`。
- 应用自有 TCP outbound：`src/lib/bot_webhook_delivery_sender.erl` 使用 `gen_tcp:connect/4`，选项为 `binary`、`active=false`、`nodelay=true` 和 send timeout；未设置 packet/read_ahead/buffer。TLS 走 `ssl:connect/3`，启用 `verify_peer`、系统 CA、HTTPS hostname match 和 `depth=4`。
- LDAP 连通性探测：`src/logic/sso_logic.erl` 使用 `gen_tcp:connect/4`，选项为 `binary`、`active=false`；没有自定义 packet parser 选项。
- `decode_packet` 与 `read_ahead`：对后端仓库代码搜索未发现直接调用/配置；`packet_size` 仅命中质量工具辅助代码，尚未发现来自外部 socket 的可控使用。
- Distribution：项目使用 `net_kernel:connect_node/1`、`net_adm:ping/1` 和 `rpc:call/4`（`src/lib/imboy_cluster.erl`），运行节点参数见 `config/vm.args`；这是 OTP-20557 相关回归的明确范围。
- TLS/public_key：代码中存在 OIDC JWKS HTTPS 拉取、Webhook TLS、Garage/FCM/JPush/Moderation 等出站 HTTPS，以及 JWT/支付签名验签。必须区分证书路径验证和纯签名验签，不能把所有 `public_key` 命中都视为证书链兼容风险。
- SSH/SFTP：未发现后端 Erlang SSH/SFTP 服务调用；当前搜索命中 SFTP 的位置属于部署测试脚本。OTP SSH 变化初步判定不在应用运行主路径，但仍需检查部署工具和依赖。
- NIF/port：未发现应用源码直接调用 `erlang:load_nif/2`；存在 `open_port` 子进程/外部工具使用（如录音处理、附件 worker），需在 Release 镜像中回归其可执行文件与动态库。第三方依赖是否包含 NIF 尚待构建产物盘点。

初步风险判断：OTP-20574 的特定 TCP socket 危险选项组合在已阅读的应用自有 listener/outbound socket 中未出现；Ranch 2.3.0 会过滤 `packet` / `packet_size` listener 选项；OTP-20583 的 `decode_packet/3` 未发现直接调用。Webhook 现有 EUnit 已覆盖 `verify_peer`、hostname mismatch、真实 TLS handshake、TCP/TLS timeout 和 socket cleanup；Webhook TLS 配置使用 `depth=4`。Distribution 是集群环境必须验证的运行时风险点，已新增真实 `erpc:call` 大载荷分片回归。

## 5. 执行阶段

### P0 — 基线固定与差异盘点

- [x] 读取后端 main SHA、Docker Builder、CI 编译矩阵、Debian core-EUnit 固定镜像。
- [ ] 记录现有 main CI 状态和最近一次 Release 构建证据。
- [ ] 盘点所有 OTP 版本引用、镜像 digest、构建脚本、安装文档和运行时报告。
- [x] 从 Docker Official Images 的 `library/erlang` 清单及已签名提交确认 `29.2.0.0` / `29.2.0.0-slim` 标签已发布，架构清单包含 amd64、arm64 等多架构；官方 Builder 基于 `buildpack-deps:trixie`，slim 基于 `debian:trixie`。不可变 manifest digest 正由 CI 实际解析，未拿到 digest 前不改镜像 pin。

### P1 — 兼容性审计

- [x] 完成首轮搜索并定点检查主要 listener/outbound TCP 代码；未发现应用自有 socket 使用危险的 read_ahead/packet/buffer 组合，最终仍需依赖/运行时验证。
- [x] 完成首轮 public_key/TLS/SSH/SFTP 搜索；发现多个 verify_peer 出站 HTTPS 路径，未发现 Erlang SSH/SFTP 主路径；证书链动态回归待做。
- [x] 定位 net_kernel/Distribution 配置及 open_port 使用；未发现应用源码直接 load_nif；第三方 NIF 和 Distribution 动态回归待做。
- [x] 审查 Cowboy/Ranch socket options：Ranch 2.3.0 `ranch_tcp:disallowed_listen_options/0` 明确过滤 `packet`、`packet_size`、`header`、`line_delimiter` 等；IMBoy listener 未配置 `read_ahead`、`packet` 或 `buffer`。尚需在 Release smoke 中验证依赖运行行为。
- [ ] 输出逐项证据、风险等级、结论（受影响/不受影响/待实测）。

### P2 — OTP 29.2 编译和 Release 验证

- [x] CI 已通过 setup-beam 安装精确 OTP 29.2；OTP 29.2 / ERTS 17.1.3 / SSL / Crypto 运行断言通过。
- [x] OTP 29.2 编译门（含 Makefile 检查、WebSocket benchmark 契约、nightly 脚本路径检查、LEE-5 证据守卫、SBOM 基线）已通过。
- [ ] OTP 29.2 Debian 13 core-EUnit 和 Journal packaged-release smoke 正在新镜像上重新执行。
- [ ] 运行格式、静态检查、编译、EUnit 和现有核心验收。
- [ ] 构建 relx 自包含 Release，核对 `erts-17.1.3`、应用版本树、启动脚本和 NIF。
- [ ] 在 Debian 13 / glibc 运行环境验证 Release 可启动，检查动态库、OpenSSL、CA 和非 root 权限。
- [ ] 不允许用 OTP 29.1.x 构建的 Release 冒充 OTP 29.2 产物。

### P3 — CI 与 Docker 基线更新

- [x] 将阻塞编译门明确为 OTP 29.2；保留 OTP 28 兼容性门及 OTP 27.3 实验门，并增加 OTP/ERTS/SSL/Crypto 精确运行断言（CI 待 PR 触发验证）。
- [x] 确认官方 OTP 29.2 Docker tags 已发布，并核实官方源 Dockerfile 使用 Debian 13 Trixie；manifest digest 由 `backend-runtime` CI 现场解析。
- [x] 更新 `docker/backend_Dockerfile` 的 Builder tag + digest，并用 CI 的 `buildx imagetools inspect` 输出核实多架构 OCI index。
- [x] 更新 Debian 13 core-EUnit 镜像、OTP 29.2 / ERTS 17.1.3 版本断言和缓存键。
- [ ] 运行真实 Release 镜像、runtime 权限和 Compose smoke。
- [ ] 所有镜像继续 tag + digest 双钉；禁止猜测 digest 或使用浮动 tag 投产。

### P4 — OTP 专项运行时回归（不替代 PG30 全消息可靠性验收）

- [x] 新增 `distribution_fragmented_payload_rpc_roundtrip_test_`：启动两个真实命名 Erlang 节点、建立 Distribution 连接，通过 `erpc:call/5` 发送 2 MiB binary 并将完整 binary 返回，使用完整二进制相等断言及 SHA-256 二次核对，覆盖 OTP-20557 分片消息头及双向大包路径；明确不使用 `peer:call/5`，因为它走 peer alternative control channel，不经过 Erlang Distribution。测试显式启动 EPMD，并在 PATH 不含 `epmd` 时回退到 bundled ERTS 路径。
- [x] 将上述测试加入 `scripts/ci/core-eunit.sh` 的显式 generator 列表，避免测试模块只运行旧的 cluster config 用例而遗漏分片回归。
- [x] 现有 `bot_webhook_delivery_sender_tests` 覆盖 TLS `verify_peer`、hostname mismatch、真实 TLS handshake、TCP/TLS timeout 和 socket cleanup；随 OTP 29.2 core EUnit 一起回归。
- [ ] 在最终 SHA 的 OTP 29.2 CI 上通过新分片 Distribution 测试；确认测试输出确实包含该 selector、测试确实返回完整 2 MiB binary，而不只看 core-eunit 总体通过。
- [ ] 通过 OTP 29.2 Debian 13 packaged Release Journal lifecycle smoke。
- [ ] 在 Docker OTP 29.2 Release 镜像上通过真实 ERTS/crypto NIF、非 root、mount permissions 和 Compose smoke。
- [ ] 对本次升级影响到的 C2C/C2G/S2C/ACK/Journal 现有自动化门禁做回归；只核销本 PR 实际执行且有证据的测试。

**与 PG30 全消息可靠性项目的边界：** 不把 OTP 升级 PR 当作 C2C/C2G/C2S/S2C 可靠性收口。后端已有 M10 1,815 秒 PostgreSQL 停机收据，但它绑定旧候选 `0712bf7...`，结论是 `PASS_WITH_FINDINGS`，存在尚未关闭的 F-M10-01：过载下部分已接受消息既未在线可见，也未进入离线补拉可见路径。当前四方向消息可靠性合同仍为 `BLOCKED`。该 finding 和完整 PG30 终端/全 action 验收必须在 PG30 独立计划中处理，不允许在本次 OTP 升级中顺手标记通过。
### P5 — PR 与交付验收

- [x] 单独升级分支和 Draft PR #249，不直接提交 main。
- [ ] 最新候选 CI 全绿；必须附带 OTP 版本、ERTS 版本、Release 镜像 digest 和关键测试证据。
- [ ] 更新运行时基线文档、构建说明和回滚说明。
- [ ] 生产发布仍需单独审批；本 PR 合并不等于生产已升级。

## 6. 验收标准

全部满足才可标记“OTP 29.2 升级代码完成”：

- 构建工具链和 Release 内 ERTS 确认是 OTP 29.2 / ERTS 17.1.3。
- OTP 29.2 编译、静态检查、EUnit、核心验收通过。
- Docker Builder 与 Debian core-EUnit 镜像均为可验证的 OTP 29.2 固定 digest。
- Release 镜像启动、健康检查、非 root 权限和 Compose smoke 通过。
- OTP 专项 Distribution 分片、TLS、Journal packaged Release 与现有消息可靠性自动化回归通过；完整 PG30 30 分钟停机及四方向消息可靠性验收仍按独立计划处理，不能从历史 M10 收据推断当前候选 PASS。
- 没有未解释的新增失败、跳过项或被削弱的门禁。
- PR 未绕过现有治理要求。

## 7. 当前阻塞与处置

截至 2026-12-10，Erlang 官方 OTP 29.2 页面、Docker Official Images 的 `library/erlang` 清单及官方 `erlang/docker-erlang-otp` 提交均确认 OTP 29.2 镜像已发布。Docker Hub Overview/Search 页面仍缓存显示 29.1.3，属于索引滞后，不能据此判断镜像未发布。

官方标签：`erlang:29.2.0.0`（Builder）与 `erlang:29.2.0.0-slim`（Debian 13 slim）。官方镜像源码提交：`erlang/docker-erlang-otp@1705a6a384b10c1c26aa2c41fe58a103bba64e70`；官方 images 清单提交：`docker-library/official-images@673d3d2a065d099000010047df99c4cfb0ff24ef`。Builder 基于 `buildpack-deps:trixie`，slim 基于 `debian:trixie`，均匹配当前后端运行镜像的 Debian 13 Trixie 体系。

CI 实测 manifest（2026-12-10）：Builder `erlang:29.2.0.0` OCI index 为 `sha256:e5e4ee4c610cd1fa96eeaa1f907b92d2a1afb539bbcf269d9364f65efd6971eb`，amd64 子 manifest 为 `sha256:0649c06a07845789148baf80dd543e3c49c7c29e6a9cf218fa4a7a678d04a8a0`；slim `erlang:29.2.0.0-slim` OCI index 为 `sha256:de31fab1ce58d55ab242276b97be0f116589e8ad3bb394556e436990670e6cb6`，amd64 子 manifest 为 `sha256:7f5c85443b46590307447b1636d021b2a6f7ade89225c0c8a836156352076a96`。两个 index 的 amd64 描述均有 `org.opencontainers.image.version=29.2.0.0`，revision 为 `1705a6a384b10c1c26aa2c41fe58a103bba64e70`；Builder base 为 `buildpack-deps:trixie`，slim base 为 `debian:trixie`。这些 index digest 已写入 Dockerfile 与 CI，后续仍需通过真实 Release build 和 core-EUnit 验证。

不得把浮动 tag 直接留作最终生产基线。

## 8. 回滚原则

- 回滚只回退 OTP 基线和对应镜像引用，不回滚数据库 schema 或业务数据。
- 不在运行中的节点上混用不同 OTP/ERTS Release。
- 回滚镜像必须使用已记录的前一版不可变 digest。
- PostgreSQL、Journal WAL 和消息数据不得因 OTP 回滚而清理或重建。


## 9. OTP 29.2 官方兼容性变化与 IMBoy 影响判断

根据官方 `OTP-29.2.README`：

- OTP-20574 / CVE-2026-128875：默认 TCP socket 在 `{read_ahead,false}` 与特定 `{packet,Type}` / 小 `{buffer,Size}` 组合下存在 VM crash / RCE 风险。已审计的 IMBoy listener 和自有 TCP outbound 未设置这些危险组合；仍需审查 Ranch/Cowboy 依赖实际传入的选项。
- OTP-20583 / CVE-2026-133565：`decode_packet/3` 的极端 `packet_size` 范围可能导致越界 binary / OOM / crash。应用源码未发现直接调用 `decode_packet` 或 `{packet_size,...}` 配置；需要确认第三方依赖未暴露对应 socket 选项。
- OTP-20557：修复 Distribution 分片消息头检查及 buffer overread。IMBoy 使用 `net_kernel`、`net_adm` 和 `rpc`，因此必须做真实双节点连接、重连、RPC 和消息头异常边界回归。
- OTP-20596 / CVE-2026-123639：TLS 对无序/额外证书链的路径构建增加 CPU 工作上限；常规有序链和少量交叉签名证书保持兼容。应使用真实外部 IdP、Garage 等证书链做握手回归。
- OTP-20550：修复 `exit_on_close=false` 时 SSL close/recv 行为。IMBoy Webhook TLS 当前没有设置该选项，仍需覆盖 TLS close/timeout 测试。
- OTP-20553：eldap StartTLS 在 verify_peer + hostname + 仅 IP SAN 证书时改为拒绝。IMBoy 当前没有 eldap StartTLS 调用，LDAP 仅做普通 TCP 探测，暂不构成应用主路径兼容风险。
- OTP-20513：SSH 公钥和签名解码更严格，拒绝尾随数据及算法不匹配。未发现 IMBoy Erlang SSH daemon/client 或 SFTP 服务调用；该项当前不在应用主路径，但需确认部署工具链没有运行 OTP SSH 服务。

## 10. 执行过程发现的门禁要求

- 仓库 hygiene 不允许把临时执行计划以普通 `*-PLAN.md` 文件放在 `docs/engineering/`；正式版本化方案应放入 `docs/plans/` 并使用日期 + 版本号命名。本文件已按仓库规则调整路径。
- 首次 PR 检查指出 repository hygiene 对方案文件路径有明确约束；不得通过关闭检查或增加豁免解决，应按仓库正式文档命名规则修正。


## 11. 当前候选执行记录

- 精确 OTP 29.2 / ERTS 17.1.3 断言、SSL 启动和 Crypto SHA-256 检查已通过。
- OTP 29.2 编译门、OTP 28 编译门、OTP 27.3 实验编译门、DCO、Repository Hygiene、Quality Gate、Security Scan、API Contract Gate 均已在候选 CI 中通过；加入 Distribution 回归 selector 后须以最新 SHA 重新确认。
- OTP 29.2 Debian 13 编译、共享 core EUnit 和 packaged Journal WAL lifecycle smoke 已在上一候选通过；新 selector 纳入后必须重跑确认。
- Docker OTP 29.2 Release build / runtime permission / Compose smoke 尚待最新候选完成。


## 11. 当前候选执行记录

- 精确 OTP 29.2 / ERTS 17.1.3 断言、SSL 启动和 Crypto SHA-256 检查已通过。
- OTP 29.2 / OTP 28 / OTP 27.3 编译门、DCO、Repository Hygiene、Quality Gate、Security Scan、API Contract Gate 均已在前一候选通过；最新候选需重跑确认。
- OTP 29.2 Debian 13 compile、core EUnit 和 Journal lifecycle smoke 在前一候选通过。新加的 Distribution 分片测试首次执行发现 CI 容器未启动 EPMD（`inet_tcp` 注册返回 `econnrefused`）；测试已增加 EPMD 显式启动及 bundled ERTS 路径回退，最新候选需重跑验证。
- Docker OTP 29.2 Release build / runtime permission / Compose smoke 尚待最新候选完成。
- 历史 M10 1,815 秒 PG outage 收据绑定旧 Backend SHA `0712bf7...`，结论 `PASS_WITH_FINDINGS`，F-M10-01 未关闭；当前四方向消息可靠性 contracts 仍 `BLOCKED`。本 OTP PR 不关闭该独立项目。


## 12. Distribution 大包测试验收口径修订

PR 初始候选的测试虽然使用 `erpc:call/5`，请求方向的大包确实经过 Erlang Distribution，但被调用函数只返回长度和 SHA-256 摘要，不能证明完整大包从 peer 节点返回 origin 节点的路径正常。因此该初始测试不能作为双向大包收发通过证据。

已在后续提交修正：
- peer 节点导出 `distribution_payload_echo/1`，原样返回收到的 binary。
- origin 通过 `erpc:call/5` 发送 2 MiB binary，并接收 peer 返回的完整 2 MiB binary。
- 使用 `?assertEqual(Payload, Returned)` 对完整内容逐字节比较，并额外核对 SHA-256。
- `peer:start_link` 的 `connection => standard_io` 仅用于启动/控制 peer OS 进程；业务测试调用明确使用已连接命名节点的 `erpc:call/5`，数据往返走 Erlang Distribution。不可把 peer control channel 描述成 Distribution。
- 验收收据必须绑定最终 PR head SHA，包含测试 selector、实际测试输出和完整 binary round-trip 断言。未取得该收据前不得把该项标记通过。


## 13. PR #249 Backend Container Runtime failure diagnosis and fix

Latest candidate runtime smoke failed after the OTP 29.2 Release was assembled successfully. The backend process then crashed during Journal startup:

`imboy_journal_cluster:ensure_storage_format_marker/2` at `imboy-journal/src/imboy_journal_cluster.erl:618` received `{error, enoent}` from `filelib:ensure_dir("/var/lib/imboy/journal/.keep")`. The container runs as UID/GID 10001; the image had prepared writable `/opt/imboy/log`, `/opt/imboy/var` and `/opt/imboy/priv_runtime`, but not `/var/lib/imboy/journal`. Compose also had no dedicated persistent Journal mount.

This is a real runtime filesystem/persistence defect exposed by the new OTP 29.2 runtime smoke, not an OTP 29.2 API incompatibility.

Fixes applied:
- Dockerfile creates `/var/lib/imboy/journal` and gives the directory to UID/GID 10001:10001 before switching to the non-root user.
- Dev Compose mounts dedicated named volume `journal_data`; test Compose mounts isolated `test_journal_data`; production Compose binds `${IMBOY_PROD_DATA_DIR:-./deploy/data}/journal` to `/var/lib/imboy/journal`.
- Compose model regression asserts all three deployment modes have a dedicated Journal data mount and the production path is distinct.
- `deploy/prepare-backend-runtime.sh` now requires the third dedicated Journal bind mount, validates it is writable/non-overlapping, creates it and grants UID 10001 ACL access without changing host ownership.
- `backend_runtime_test.sh` fixture now exercises the Journal bind mount in the non-root runtime permission test.

Do not classify this runtime failure as caused by OTP 29.2 itself. It is an existing Journal data-directory provisioning omission made visible by executing the real packaged release.


## 14. 生产服务器宿主机 OTP 升级执行记录（2026-12-11，属主授权）

本节记录的是**宿主机构建工具链**升级（`IMBoyProd01` = 106.53.76.53，Debian 12），不等于生产 release 已切换；§1 的边界（不发布生产镜像、不执行生产滚动升级）仍然有效，release 升级在属主下次蓝绿部署时自然完成。

**升级前基线（当日实测）**：

- 宿主机生效 `erl` = `/usr/local/bin/erl` → `/usr/local/lib/erlang`（prefix 安装，OTP 28 / ERTS 16.2；该树内堆积 13.2.2.9 / 14.2.5.3 / 15.2.6 / 16.2 四代 erts，多年原地升级痕迹）。
- `/etc/profile.d/erlang.sh` 为坏行 `export PATH=/usr/local/erlang-/bin:$PATH`（2026-09-08 `OTP_VSN` 未赋值写入，PATH 指向不存在目录；ssh 非登录 shell 本就不读它，静默无害但误导）。
- 遗留 `/usr/local/erlang-29.0.6`：2026-09-08 安装后因文档自检命令 `application:ensure_all_ok/1`（不存在的 API，`undef` 崩溃）从未通过验证、且 profile.d 坏行未切换生效，闲置 3 个月；2026-12-11 用正确 API `ensure_all_started/1` 复测 **crypto/ssl 实际可用**（此前"crypto 破损"系误判）。原样保留待属主处置。
- 旧 epmd 由 `/usr/local/erlang`（OTP 25 系，ERTS 13.2.2.10）拉起，运行 868 天，在跑节点 distribution 注册其上——**有意保留不动**。
- 探测时在跑生产节点为 `prod_7ea1f72c2`（alpha.86，端口 9800，自包含 release 自带 ERTS 16.2）；升级窗口内属主的蓝绿部署完成切流：新节点 `prod_6c23c2c12` 在 GREEN 9801 起服务、nginx upstream 切至 9801、旧 9800 节点按 `DEPLOY_STOP_OLD=true` 停止。该部署仍以宿主机旧 OTP 28 构建（切换发生在其构建之后），与本升级零干扰；宿主机切换后生产链路 443→9801 实测 200。

**执行内容**：

1. 官方源码包 `otp_src_29.2.tar.gz`（GitHub release），本地下载后 SHA256 与官方 `SHA256.txt` 双端核对一致（`b5d2a40c3503c0f2e930e69eb349b50cdf6a52dbcbc56c7efc8c0942dd27d0b1`），scp 上服务器（CN 直连 GitHub 仅 ~40KB/s，scp 通道快 ~30 倍）。
2. 源码编译 `--prefix=/usr/local/erlang-29.2 --without-wx --without-javac --without-odbc --without-jinterface --without-megaco`，`nice -n 19 make -j2`（2C/3.8G 生产机，让位在跑服务），configure 时 OpenSSL 取系统 3.0.17。
3. §2.4 双验证通过后（OTP 版本 + crypto/ssl 自检），备份 `/usr/local/bin` 符号链接状态到 `/root/otp-symlink-backup-20261211.txt`，重指 erl/erlc/escript/epmd/dialyzer/typer/run_erl/to_erl/ct_run 九个链接到 `/usr/local/erlang-29.2/bin`，修复 `/etc/profile.d/erlang.sh`。
4. 验证：新 ssh 会话 `erl` = OTP 29.2；crypto/ssl 自检通过；生产节点 9800 全程无扰动（进程/端口/日志无变化）；服务器树 `make compile` 探针通过（下次部署的 `_build` 缓存即 29.2 产物）。

**边界与后续**：

- 在跑 release（打包 ERTS 16.2）继续服务；下次 `make rel` 在服务器上构建时即产出 ERTS 17.x 自包含 release——这正是"不允许用旧 OTP 构建 Release 冒充 29.2 产物"（§5 P2）在宿主机侧的前提条件。
- 回滚 = 按 `/root/otp-symlink-backup-20261211.txt` 重指链接回 `/usr/local/lib/erlang`，秒级，无需动任何运行进程。
- 同日属主宣布 **OTP 27 停止支持**（支持面=28/29 及后续新版本）：CI 27.3 experimental 观察门移除，CHANGELOG/SECURITY/ci-notes 口径同步更新。
- 操作细则与坑已沉淀到 `docs/guides/operations/erlang-otp29-installation.md` §2.3/§2.5。


## 15. 依赖库 OTP 28/29 兼容性盘点（2026-12-11，OTP 27 停止支持配套）

`include/deps.mk` 共 67 个依赖 pin。**支持面收敛到 28/29+ 的依据分三层**：

1. **imboy CI 直接实证（最强证据）**：PR #249 引入精确 29.2 钉版时缓存键同版本重建=全量依赖从零重编；此后每个 PR 的阻塞门都在 **OTP 29.2 与 OTP 28** 下完成全部依赖+应用的编译，并跑核心 EUnit、Moment、PG、E2EE、Xref；Debian 13 `erlang:29.2.0.0-slim@sha256:de31fab1…` 容器跑 core EUnit；Dialyzer 递减基线在 OTP 28 下保持 0 NEW；`backend-runtime` 用 `erlang:29.2.0.0@sha256:e5e4ee4c…` builder 构建真实 release 做 Compose 冒烟（deps 运行时验证）。
2. **上游官方口径（抽查高风险库）**：ra v3.3.0（Journal 共识引擎）上游 README 官方支持 OTP 27/28/29；erlydtl 上游 release 已声明适配 OTP 28（29 无官方声明，由本仓 29.2 阻塞门实证）；opentelemetry-erlang 跟进最新 OTP 且无 max pin；jose 1.11.12 在 deps.mk 有仓内 OTP29 实证注释（22 处 catch 弃用警告不阻断构建）。
3. **自研依赖同源验证**：imboy-journal（钉 commit 61420afc）、erlang_pay v0.3.2、erlang_migrate v0.3.4、hird_runtime、uid、aho_corasick 等随本仓同门编译+回归。

**重点库结论（OTP 敏感代表）**：

| 库 | pin | 上游口径 | imboy 实证 | 结论 |
|---|---|---|---|---|
| ra | v3.3.0 | 官方支持 27/28/29 | 29.2 编译+EUnit+release 冒烟 | ✅ 支持面内 |
| cowboy/ranch/cowlib/gun | 2.19.0/2.3.0/2.20.0/2.6.0 | ninenines 活跃维护 | 双门编译 + WS/HTTP 全链路 EUnit | ✅ |
| epgsql/pooler | 4.8.0/1.7.0 | 活跃维护 | 双门编译 + PG 门 | ✅ |
| jose | 1.11.12 | 仓内 OTP29 实证注释 | JWT 全链 EUnit（HS256） | ✅ |
| jsone | 1.9.0 | 纯 Erlang | 编解码字节级等价契约测试 | ✅ |
| lager/goldrush/hut | 3.9.2/0.2.0/1.4.0 | **上游维护模式，无 28/29 官方声明**（parse_transform 敏感；RabbitMQ 已迁内建 logger） | 29.2+28 双门编译 + EUnit + 生产 release 日志路径 | ⚠️ 实证可用，上游停更风险登记 |
| erlydtl | 0.15.0 | 上游已适配 OTP 28 | 29.2 编译 + 模板门 | ✅ 实证可用 |
| gen_smtp | 1.3.0 | 维护中 | 双门编译 + SMTP 路径 | ✅ |
| opentelemetry 系 + grpcbox | — | SDK 跟进新 OTP | 双门编译 + OTel 路径 | ✅ |
| recon/redbug/observer_cli/system_monitor/fs | 2.5.6/2.0.10/2.0.0/2.2.6/6.1 | 调试工具，活跃 | 双门编译 | ✅ |
| hackney/idna/tls_certificate_check/ssl_verify_fun/chatterbox 等 | 1.20.1/6.1.1/—/—/— | 活跃或低频稳定 | 双门编译 + 出站 HTTPS verify_peer EUnit（webhook 等） | ✅ |

**残余风险与决策项**：

1. **生产服务器 deps beams 混编口径**：服务器 `_build`/`deps` 为 OTP 28 时代产物（`make compile` 探针因 stamp 未失效只重编应用层）。下次部署 `make rel` 若不清理，release = ERTS 29.2（bundled）+ OTP 28 编译器的 deps beams——BEAM 跨 minor 加载是 OTP 官方兼容承诺，运行无虞；若要"纯 29.2 产物"口径，部署前在服务器 `make distclean` 全量重编（2C 约 20–40 分钟）。**待属主拍板**。
2. lager 系上游停更：中期可评估迁 OTP 内建 `logger`（RabbitMQ 先例）；非本宣布阻塞项。
3. `dep_khepri = main`、`dep_aho_corasick = master` 等浮动 pin 属版本治理债，与 OTP 口径无关，另行立卡。
4. CI/CD 配置 OTP 残留清查（2026-12-11 全仓 sweep）：`.github/`、`docker/`、`deploy/`、`scripts/` 无 OTP 27 引用；`backend_dev_Dockerfile` 29.1.3 已补齐至 29.2.0.0（与 builder 同 digest）；native-shell 交付链 `build-backend.sh:50` 本就硬性要求 OTP 29；唯一 "27" 命中为 rebar3-3.27.3 版本号（无关）。
