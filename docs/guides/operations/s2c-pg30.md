# S2C PostgreSQL 30 分钟停机验收 / S2C PG30 acceptance

追踪 [#223](https://github.com/imboy-pub/imboy/issues/223)。本命令验证配套
Backend、Journal v18 和 Flutter 候选。真实 1800 秒停库和真机可见性当前为
**NOT_RUN**，发布验收保持 **BLOCKED**。

## 环境 / Environment

使用专用、可中断的 PostgreSQL 18 测试容器，应用 migration 322 后启动配套
Backend。Journal cutover 已完成的 Alice/Bob 会话与 Alice、Bob、Carol 三人群
应能发送普通文本。使用这次候选启动后新受理的原消息，旧原件没有 v18 见证。
三人不能共享 UID。Bob 有两个 active DID，Alice 有两个 active DID，Carol
有一个 active DID，均使用对应 UID/DID 的原生 JWT。退出这些身份的其他客户端，
避免代为 ACK。初始 S2C inbox 必须为空。凭据及受保护授权租约要覆盖全部窗口。
两种 EVERYONE 也必须覆盖 Alice 的两个设备；当前连接的操作应答不能代替
操作者 UID 的持久通知。C2C 自通知携带 `payload.peer_id` 绑定原会话对方。

需要 Python 3.11+、Docker CLI、容器内 `pg_controldata` 与 `PGDATA`。
`PGHOST/PGPORT/PGDATABASE/PGUSER/PGPASSFILE` 指向该测试库。数据库检查账号可读
`pg_control_system()`、群成员、设备、原消息、recipient snapshot、timeline、
cutover、checkpoint 和 tombstone。脚本的 SQL 使用只读事务。

`--pg-container` 指定实际停止目标。`TEST_PG_CONTAINER_ID` 必须是操作人员确认的
同一容器完整 ID，容器重启策略为 `no`。脚本比对 SQL 与容器的 PostgreSQL system
identifier 后才写测试原件并停库。无需修改生产运行开关，也无需给容器新增标签。

## 真实停库命令 / Command

从 Backend 仓库根目录执行。环境文件仅放合成测试身份，权限设为 0600。

```bash
python3 -m venv .s2c-pg30-venv
. .s2c-pg30-venv/bin/activate
python -m pip install 'psycopg[binary]>=3.2,<4' 'websockets>=14,<17'
set -a
. /absolute/path/to/isolated-imboy-test.env
set +a
# 环境文件包含
# PGHOST PGPORT PGDATABASE PGUSER PGPASSFILE
# IMBOY_TEST_WS TEST_GID TEST_PG_CONTAINER TEST_PG_CONTAINER_ID
# BACKEND_SHA JOURNAL_SHA FLUTTER_SHA FLUTTER_CHECKOUT
# ALICE_UID ALICE_DID ALICE_TOKEN ALICE2_DID ALICE2_TOKEN
# BOB_UID BOB_DID BOB_TOKEN BOB2_DID BOB2_TOKEN
# CAROL_UID CAROL_DID CAROL_TOKEN
# 可选 TEST_DEVICE_ACTIVE_DAYS（默认30）与 TEST_PROJECTOR_CONSUMER
# TEST_PG_CONTAINER_ID 的值通过 docker inspect --format '{{.Id}}' 核实
(cd "${FLUTTER_CHECKOUT:?}" && flutter pub get)
python -u test/acceptance/delivery/s2c/s2c_pg30.py \
  --ws "${IMBOY_TEST_WS:?}" --pg-container "${TEST_PG_CONTAINER:?}" \
  --flutter-root "${FLUTTER_CHECKOUT:?}" --include-for-me --preflight-only
set -o pipefail
python -u test/acceptance/delivery/s2c/s2c_pg30.py \
  --ws "${IMBOY_TEST_WS:?}" --pg-container "${TEST_PG_CONTAINER:?}" \
  --flutter-root "${FLUTTER_CHECKOUT:?}" --include-for-me \
  | tee "s2c-pg30-$(date -u +%Y%m%dT%H%M%SZ).jsonl"
```

`--preflight-only` 只执行 Docker inspect/exec、只读 SQL 和本地候选指纹检查。
它不执行 offline GET，因为该接口可能登记逐设备的抑制收据。完整运行才调用
offline API、写测试原件、停止和恢复确认的容器。正常退出、异常、SIGTERM、
Ctrl-C 均进入恢复路径。探针主机断电或 SIGKILL 后需按日志中的完整 ID 恢复
同一测试容器，重新开始完整窗口。

省略 `--flutter-root` 可仅执行协议段，宿主应用记为 NOT_RUN。
省略 `--include-for-me` 只测两种 EVERYONE 动作，私有删除与全部三类验收记为
NOT_RUN；Alice 两个设备仍为必需。Flutter 同时记录 HEAD 与包含暂存/未暂存改动的 diff SHA-256，支持
干净已提交候选。手填部署 SHA 只记为 `candidate_supplied`；实际发行物版本需
独立提供镜像 digest 或部署证明。

## 核对判据 / Observations

| 阶段 | 必须观察的结果 |
|---|---|
| 预热 | 生成三波全新文本并核对 SERVER_ACK、作者、会话、内容。C2C 的序号读主行；C2G 从按 msg_id、from_id、to_gid、created_at 绑定的 recipient snapshot 读取，`msg_c2g` 没有 conv_seq 列。源 cutover 映射与 PG checkpoint 已覆盖原件。 |
| 停库 | 从独立 libpq 首次 NO_RESPONSE 起用单调时钟计满1800秒。约每秒采样，间隔达到6秒或PG恢复即失败。0、900、1710秒分别发起三种删除并原样重发，心跳保持到1800秒。 |
| 受理 | 回复关联操作ID、动作、作者、会话、old_msg_id，且有规范 WAL event_id/partition/seq。重发收据完全一致。明确拒绝、unknown提交结果、缺失回执分别记录，不能由后来的拒绝推断先前未提交。 |
| 投影 | 恢复后每项等待至多180秒。tombstone匹配原会话/原件/conv_seq/event_id/hidden_for_uid，PG checkpoint覆盖删除事件。EVERYONE旧投递行消失，FOR_ME只隐藏Alice timeline，其他成员保留。 |
| 设备 | 同DID故意丢首ACK后重读相同通知ID。相同UID的DID分别确认，A的ACK不能清掉B的义务。C2C EVERYONE覆盖Alice与Bob各两台，C2G EVERYONE另含Carol；不同接收UID有不同确定性ID。FOR_ME只允许Alice两台设备。 |
| 应用与ACK | 指定Flutter时，把实际响应逐DID送入候选SQLite消费逻辑，独立连接观察提交后才发真实ACK。Bob第一台通过WS逐次等待关联的CLIENT_ACK_CONFIRM，其余通过REST重复ACK，再逐设备确认清空。 |

最后的 `protocol_probe_pass` 仅覆盖实际观察的协议、SQL、设备收据及可选宿主
SQLite。三节点切换、独立 Ra quorum/checkpoint 审计、投递前离群/再入群、
物理设备界面、全部持久 S2C 类别和部署SHA背书需独立证据。它们没有执行时
持续为 NOT_RUN，Issue #223 不会自动变成发布 PASS。三次抽样也不代表持续吞吐。

## 短时故障回归 / Focused fault checks

准备已编译的配套 Backend 与 Journal test profile。以下 runner 自建临时数据目录，
按顺序执行，使用18143、18144、18145端口。无需真实用户数据。

```bash
export BACKEND_DIR="$PWD"
export BACKEND_EBIN="$BACKEND_DIR/ebin"
export JOURNAL_DIR=/absolute/path/to/imboy-journal-candidate
export JOURNAL_CHECKOUT="$JOURNAL_DIR"
export ERL_LIBS="$BACKEND_DIR/deps:$JOURNAL_DIR/_build/test/lib"
export PG_BIN=/absolute/path/to/postgresql18/bin
export S223_EBIN="$(mktemp -d)"
bash test/acceptance/delivery/s2c/run-pg.sh
bash test/acceptance/delivery/s2c/device/run.sh
bash test/acceptance/delivery/s2c/cross/run.sh
python3 -m unittest discover -s test/scripts -p test_s2c_pg30.py -v
```

PG短时suite复核实际事务回滚与checkpoint，device suite使用真实PG逐设备收据。
cross suite使用真实单成员Ra和PG，登录授权事实、连接池与网络发送端有测试适配。
这些分层测试不能合并宣称为一次完整部署演练。
