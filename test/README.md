# ImBoy 测试说明

> Last Updated: 2026-12-02  
> Scope: 当前仓库测试目录、推荐入口与维护约定

## 测试形态

当前仓库主要有三类测试：

- `EUnit`：覆盖 `adm/`、`api/`、`logic/`、`ds/`、`repo/`、`lib/` 等模块级测试；
- `Common Test`：根目录下的 `*_SUITE.erl` 流程测试；
- 手工脚本：少量补充脚本放在 `test/api/`、`test/logic/` 中，用于特定联调或烟测。

## 目录结构

```text
test/
├── adm/                           # 后台 Handler / Middleware / Logic 测试
├── api/                           # App 侧 HTTP / WebSocket Handler 测试
├── auto_test/                     # 自动化测试用例
├── common/                        # 测试辅助模块
├── domain/                        # 领域聚合（DDD）测试
├── ds/                            # DS 层测试
├── integration/                   # 端到端 / 集成场景测试（EUnit 风格）
├── lib/                           # 公共库测试
├── logic/                         # 业务逻辑测试
├── mcp/                           # MCP 协议与工具测试
├── acceptance/                   # 按业务领域组织的验收 / E2E runners
├── bench/                        # 手工性能基准与实验
├── fixtures/                     # 可复用的合成测试资源
├── performance/                   # 自动化性能回归测试（EUnit 等）
├── scripts/                      # 仓库级脚本测试
│   └── imboy/                     # 从 scripts/test 迁入的脚本测试与 fixtures
├── smoke/                        # 快速冒烟检查
├── repo/                          # Repo 层测试
├── store/                         # 存储层测试
├── stress/                        # 压力 / 并发测试
├── *_SUITE.erl                    # Common Test suites
└── README.md                      # 本文档
```

当前仓库可见的 Common Test suites：

- `friend_management_flow_SUITE.erl`
- `group_management_flow_SUITE.erl`
- `group_notice_SUITE.erl`
- `group_vote_SUITE.erl`
- `messaging_flow_SUITE.erl`
- `msg_ack_logic_SUITE.erl`
- `msg_delivery_SUITE.erl`
- `user_auth_flow_SUITE.erl`
- `websocket_connection_flow_SUITE.erl`

## 运行记录

测试日志、截图、压测结果和专项审查记录保存在仓库外，并绑定实际提交、环境、执行命令和退出码。仓库保留可重复运行的测试代码、合成测试输入及维护说明。

## 推荐入口

### 1. 运行全部 EUnit

```bash
make eunit
```

### 2. 聚焦运行少量模块

```bash
make eunit EUNIT_MODS='app_feature_handler_tests adm_admin_feature_config_tests router_consistency_tests'
```

### 3. 指定测试配置

```bash
make eunit EUNIT_CONFIG=config/sys.local.config
```

说明：`Makefile` 会把 `EUNIT_CONFIG` 转成 `erl -config` 所需格式，并在测试启动前 `load` 应用、设置 `env=test`。

### 4. 运行全部 Common Test

```bash
make ct
```

### 5. 运行单个 Common Test suite

```bash
make ct-msg_ack_logic
make ct-msg_delivery
```

### 6. 运行全部测试

```bash
make tests
```

## 补充脚本

当前仓库仍保留少量定向脚本：

- `test/api/test_api.sh`
- `test/api/test_edge_cases.sh`
- `test/logic/run_device_session_tests.sh`

这些脚本不再作为统一测试入口；新增测试时，优先补到 `EUnit` 或 `Common Test`。

## 性能测试说明

自动化性能回归模块位于 `test/performance/`，例如 `msg_send_performance_tests.erl`、`db_query_performance_tests.erl`。手工基准和实验统一位于 `test/bench/`，按 `cache/`、`websocket/`、`erlang/` 和 `ws_parse_reuse/` 分类。压力/并发测试继续放在 `test/stress/`。

建议按模块聚焦运行自动化性能回归，而不是依赖额外包装脚本，例如：

```bash
make eunit EUNIT_MODS='msg_send_performance_tests db_query_performance_tests websocket_performance_tests'
```

## 编写约定

- 测试文件命名保持 `<module>_tests.erl`；
- API / Logic / Repo / DS 测试尽量放回对应层级目录；
- 流程性、多步骤、跨模块验证优先使用 `Common Test`；
- 新增测试入口时，优先复用 `make eunit`、`make ct`、`make tests`，避免重新引入仓库级包装脚本。

## 维护规则

- 如果删除某个测试脚本或入口，必须同步更新本文档；
- 如果新增长期保留的 suite 或目录结构，优先补本文档，不单独新建“临时测试说明”；
- 如果某类测试只服务当前阶段，优先记录在阶段性文档或 issue，不长期挂在测试主说明里。

## 体验账号

账号1:15001@imboy.pub   密码 admin888
账号2:15002@imboy.pub   密码 admin888


## Smoke、acceptance 与 benchmark

- `test/smoke/`：快速、可重复的本地或测试环境冒烟。使用 `make smoke`、`make smoke-8step` 等已登记入口；不得把需要生产凭据的发布后核验放入此目录。
- `test/acceptance/<domain>/`：按业务域组织的集成和验收 runner。每个 runner 应说明所需环境、数据库隔离方式、是否写入数据及清理策略。
- `test/bench/<domain>/`：手工运行的性能基准。基准报告和原始日志默认保存在仓库外，并记录提交 SHA、硬件/运行环境、参数和命令。
- `test/scripts/imboy/`：从原 `scripts/test/` 迁入的测试 harness、回归测试和 fixtures。不要再新增 `scripts/test/` 文件。
- `test/fixtures/`：只放合成、可公开的测试输入；禁止真实用户数据、生产凭据和生产回执。

`test/performance/` 是自动化回归测试，`test/bench/` 是手动性能实验，`test/stress/` 是并发/压力测试。三者不能因为名称相似而互相替代。

## PostgreSQL 停机时的在线 C2C 验证

在隔离演练环境中准备两个可互发文本消息的账号，独占该会话。设置 `ALICE_UID`、`ALICE_DID`、`ALICE_TOKEN` 和对应的 `BOB_*` 环境变量，DID 与登录设备一致。用 libpq 环境变量指定后端实际使用的数据库。运行端需要 Python 3.11+、websockets 14+ 和 psycopg 3（含 libpq）。

```sh
python3 test/acceptance/delivery/c2c_pg_outage.py --ws "$TEST_WS_URL" > "$EVIDENCE_DIR/online.jsonl"
```

探针通过两条真实 WebSocket 连接发送预热消息，并在指定 PG 中查到该条记录后输出 `ready_for_test_pg_stop`。此时由演练环境停止专属测试 PG，保持停机直到探针结束，再恢复 PG。默认观测 1800 秒。日志包含单调时钟计算的采样间隔、消息 ID、内容摘要、发送端 ACK、接收端投递序号以及首条断库消息的同键重试结果。`--seconds` 可缩短协议调试，实际时长见 `observed_seconds`。运行端应与 Backend 处于相同的 PG 网络路径，并另存 PG 实例的停机/恢复日志。

`online_probe_pass` 仅记录既有会话中的在线投递及 ACK。完整演练还须核对 Journal 多数派提交与重启后的记录、离线设备补拉、授权租约到期行为和 PG 恢复后的连续 checkpoint。隔离环境需独立保留候选 SHA 和拓扑。探针自身的协议回归可运行 `python3 -m unittest discover -s test/scripts -p test_c2c_pg_outage.py`。
