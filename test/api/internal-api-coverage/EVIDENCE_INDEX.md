# EVIDENCE_INDEX — RUN intapi-cov-20261208T1250Z

> 每条收据：ID / 时间 / 实际命令 / 退出码 / 关键输出 / 日志位置。禁并发复写；A0 串行更新。

## EVD-000 — P00 恢复现场 + API 清点（2026-12-08T12:50Z）

| # | 验证项 | 命令（实际执行） | 退出码 | 关键结果 |
|---|---|---|---|---|
| 1 | 主检出状态 | `cd imboy && git rev-parse --show-toplevel && git branch --show-current && git log --oneline -3` | 0 | main @ cc76d61e4；脏文件仅 RTC 车道 2 个 docs 文件（非本任务） |
| 2 | 无先前 RUN | `ls test/api/internal-api-coverage/`、`git worktree list`、`git branch -a \| grep internal` | 0/1 | 目录 NOT EXIST；唯一 worktree=主检出；无相关分支 → **首次执行** |
| 3 | manifest ID 清点 | `grep -c -E '^\s*-?\s*(id\|operationId):' api/internal/v1/manifest.yaml` | 0 | 58（含 HUMAN-SSO-01 人类面 1 条 → 内部面 57） |
| 4 | 路由注册表清点 | 通读 `src/api/enterprise_internal_routes.erl` routes()/0 | — | 57 条注册（GI-31+INT-01..56），与既有 wiring 测试断言一致 |
| 5 | 契约门禁现状 | `head test/rest/contracts.tsv`、`grep -c internal test/rest/contracts.tsv` | 0 | 9 行全人类面，internal=0 行（P11 缺口锚点） |
| 6 | worktree 创建 | `git worktree add /Users/leeyi/project/imboy.pub/_task_worktrees/imboy-intapi-cov -b feat/intapi-cov-20261208T1250Z cc76d61e4` | 0 | 分支 feat/intapi-cov-20261208T1250Z @ cc76d61e4 |
| 7 | worktree 构建 | `cp -Rc ../imboy/deps ./deps && make compile` | 0 | APP imboy 编译通过（COMPILE_EXIT=0） |
| 8 | 基架真跑 | `INTBE02_INTTEST_PG_USER=… INTBE02_INTTEST_PG_PASSWORD=… make eunit t=enterprise_internal_pg_tests` | 见 T-06 收据 | （在飞） |

## 环境事实（T-06 供给）

- 本机 PG：docker `imboy_pg18` @ 127.0.0.1:4323（user=imboy_user，见 config/sys.config.example pg_conf/super_account 注释）。
- marker 库机制：`test/common/inttest_marker_db.erl` 强制要求 `INTBE02_INTTEST_PG_USER/_PG_PASSWORD` env；在 4323 服务器上自建一次性 marker 库并全链迁移，teardown 整库 DROP；不触碰 imboy_v1 dev 库。
- 聚焦跑法：`make eunit t=<module>`（Makefile:79-88 证实 t= 直通，绕过全量排除表）。
- 已知坑（记忆）：worktree 目录必须 `imboy-` 前缀；同目录禁并发构建；裸 make eunit 需 -config 注入（Makefile 139-146 自动补 config/sys.runtime）。

## EVD-001 — T-06 基架真跑首轮（2026-12-08T13:0xZ）

- 命令：`INTBE02_INTTEST_PG_USER=imboy_user INTBE02_INTTEST_PG_PASSWORD=abc54321 make eunit t=enterprise_internal_pg_tests`
- 日志：会话后台任务输出（首轮）；复跑 `/tmp/intapi-cov-a1/t06_rerun.log`
- 结果：**Failed 5 / Passed 29**（make Error 2；首轮 shell 管道 T06_EXIT=0 是 tail 退出码，误报源已记录——**后续收据一律落盘日志后读文件判读**）
- 5 红全同根：`enterprise_internal_auth:decide/4` → rate_gate → `enterprise_internal_rate:check/2` → `ensure_existing` → throttle scope 不存在 → `rate_not_configured` → `security_gate_closed`
- 根因：GAP-04 收紧后 throttle scope 仅 boot 期可创建（`src/api/enterprise_internal_rate.erl:135` 注释实证；产品 boot 装配修复 83d314bca 已在 HEAD）；`enterprise_internal_pg_tests` 夹具只 set_env 未 `boot_install()`，eunit 不走完整 app boot
- 定性：**main 基线既有红（非本 RUN 引入）**，测试夹具缺口；修复=夹具补 `ok = enterprise_internal_rate:boot_install()`（对齐 intbe02_http_support 序列，零断言降低）
- 附带发现：判读管道退出码不可靠——`cmd | tail; echo $?` 取的是 tail 的退出码，已立纪律：长跑命令一律重定向落盘 + 单独取 RC。

## EVD-002 — T-04 既有覆盖基线审计（A1-d，2026-12-08T13:2xZ）

- 产出：`/tmp/intapi-cov-a1/coverage-baseline.md`（仓库零改动）；关键结论入 COVERAGE 报告
- **覆盖分布**：IMPLEMENTED 51 / PARTIAL 6（GI-31、INT-52..56 = BE10/BE11 system 腿，eunit 门内仅 401 transport 腿）/ NOT_IMPLEMENTED 0
- **Top 缺口**：INT-54 全缺行为腿；INT-52/55/56/53 仅 e2e 轨道单 happy-path；GI-31/INT-03/07/09/11/12/22/32 无 HTTP 层参数负例；群族跨 Org 头注入负例缺
- **审计欠账白名单**：DEVIATION 九条（GI-31、INT-52/54/55/56 + 只读 INT-03/07/16/17）登记于 `enterprise_internal_audit_policy_pg_tests.erl:88-101`
- **执行入口事实核查**：A1-d 报告的 `make eunit-local` 目标在本分支 Makefile **不存在**（仅注释提及）——已验证入口 = `IMBOYENV=test INTBE02_INTTEST_PG_USER=… INTBE02_INTTEST_PG_PASSWORD=… make eunit t=<module>`（`intbe02_http_support.erl:347` 硬断言 `IMBOYENV=:= "test"` 实证；EPGZ02 前缀套件无此断言，T-06 无 IMBOYENV 亦通过）
- P04..P12 优先级据此重排：system 腿六条 + HTTP 参数负例缺口为第一批

## 后续收据

（T-05 / T-06 / T-07.. 各自追加于此）
