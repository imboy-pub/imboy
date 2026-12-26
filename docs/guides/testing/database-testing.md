# 数据库测试（Database Testing）

## 为什么需要
120 张表（up.sql 唯一 CREATE TABLE，可复现口径见 database-review）、8 张 TimescaleDB hypertable、钱包资金完整性、epgsql cast 陷阱(评审:$N::float8 对 binary 崩溃吞错返空)。数据库测试保证 SQL 正确、约束有效、事务原子、无注入。

## 覆盖范围
- Repo 层全部 SQL:参数化、cast 类型、返回结构(评审:query 二元组陷阱)
- 约束:CHECK(钱包 frozen<=balance)、唯一键(幂等,含 hypertable msg_id 去重键含 created_at 缺陷)、外键 CASCADE(频道/朋友圈域)
- 事务:钱包两腿结算 with_tx、recharge 单事务、SKIP LOCKED 消息持久化
- 注入面:elib_pg_sql raw 逃生门、标识符拼接
- TimescaleDB:hypertable 分区、生命周期(队列/timeline/msg_store)、create_hypertable 版本耦合

## 推荐框架
CT + 真 PG(docker imboy_pg18)。schema 断言用 information_schema 查询。可用 MCP `local_imboy`(只 SELECT)辅助验证 schema。

## 目录结构
```
imboy/test/repo/*_repo_tests.erl(升级为 CT 真 PG)
imboy/test/migration/(见 migration-testing)
```

## Mock 策略
**零 mock**——数据库测试的全部价值在于真 PG。用真实 epgsql 连接,真实类型编码(暴露 cast 陷阱)。

## Fixture 策略
事务回滚隔离;每用例独立播种。约束测试用"违约输入应被拒"(冻结态借记应拒、frozen>balance 应被 CHECK 拦)。cast 测试用真实 binary/float 参数暴露编码路径。

## 数据准备
迁移到 head 的真 PG;工厂造钱包/订单/消息/群成员。TimescaleDB 测试需真 hypertable(不能用普通表 mock)。

## CI 执行方式
Stage 2,PG18 + timescaledb 服务容器,迁移到 head,每 PR。

## 覆盖率要求
Repo 80%;资金/结算路径 100%;所有 CHECK/唯一约束有"违约被拒"测试。

## 验收标准
- [ ] 全 repo SQL 真 PG 测(cast/参数化/返回结构)
- [ ] 钱包 frozen/status 守卫 + 表级 CHECK 有测试
- [ ] hypertable 去重键、生命周期有测试
- [ ] raw SQL 逃生门有注入防护断言
- [ ] epgsql cast 陷阱有回归(binary 经纬度不再吞错返空)

### 显式自有本机 PG / Explicit owned loopback PostgreSQL

隔离 runner 已拥有 PG 时，先显式设置 PGHOST、PGPORT、PGUSER、PGDATABASE、PGPASSWORD，确认 IMBOY_TEST_OWNED_PG_SOURCE=1，再通过 scripts/ci/with-owned-pg-env.sh 启动测试命令。它将同一明确来源接线到 Hird、目录同步与 TextGuard 的 PG 前缀，不解析日常 sys.local.config，不生成凭据，也不打印其值。PGPASSWORD 必须存在；显式空串合法；本次验证使用 trust 实例，不能用占位密码冒充认证验证。

When a runner already owns a loopback PG instance, set PGHOST, PGPORT, PGUSER, PGDATABASE and PGPASSWORD explicitly, acknowledge IMBOY_TEST_OWNED_PG_SOURCE=1, then run the test command through scripts/ci/with-owned-pg-env.sh. This wires one explicit source into Hird, directory-sync and TextGuard prefixes without reading daily application configuration, generating credentials, or logging their values. An explicitly empty password is permitted; this validation used trust; a placeholder is not authentication evidence.

例如 / Example: IMBOY_TEST_OWNED_PG_SOURCE=1 scripts/ci/with-owned-pg-env.sh make eunit-local EUNIT_CONFIG=/owned/test-config EUNIT_USE_RELAY=0。

此入口不替代附件 manifest、真实 Garage/TextGuard 服务、不同 OS UID 能力或专项验收门。缺任何前置都应在全量之前预检并明确失败，不能排除测试宣称全绿。

This entry does not replace attachment manifests, real Garage/TextGuard services, different-OS-UID capability, or separate acceptance gates. Check those prerequisites before full EUnit; do not exclude tests to claim a green run.

### 一次性自有隔离栈 / Disposable owned stack

本机没有现成隔离实例时，用 `scripts/ci/eunit_owned_pg.sh` 起一套只属于本次调用的栈：PostgreSQL 18 扩展镜像与 Garage 各一个容器，绑定随机回环高端口，随机口令，独立 compose 项目；在 `imboy_v1` 铺扩展并 strict 迁移到 head；由 `config/sys.config.example` 派生本轮专属 `sys.config`。共享 dev PG（4323/15432）与共享 dev Garage（3900/3901）不会被触碰——起栈前后各过一次 `scripts/checks/check_resource_isolation.sh`。

When no isolated instance is at hand, `scripts/ci/eunit_owned_pg.sh` brings up a stack that belongs to this invocation only: one PostgreSQL 18 image container and one Garage container, random loopback ports, random credentials, a dedicated compose project; extensions and strict migrations to head in `imboy_v1`; a per-run `sys.config` derived from `config/sys.config.example`. Shared dev PG and Garage are never touched — the resource isolation guard runs before and after startup.

```bash
scripts/ci/eunit_owned_pg.sh up                 # 总是新建 root；口令只落 root 内四个 0600 文件
export IMBOY_EUNIT_OWNED_ROOT=<run root>        # 或每条命令带 --root DIR
scripts/ci/eunit_owned_pg.sh status             # 脱敏身份：容器 ID、端口、system_identifier
scripts/ci/eunit_owned_pg.sh run                # 缺省全量 eunit-local（单 VM legacy 轨道）
scripts/ci/eunit_owned_pg.sh run -- make eunit t=organization_direct_conversation_isolation_pg_tests
scripts/ci/eunit_owned_pg.sh down               # 按本项目标签拆除并删除含口令文件，留 cleanup.json
```

- 每一轮都必须是新 root：`up` 不接受 `--root`。镜像只从本机取，脚本从不 pull。
- `run` 导出 `PGHOST/PGPORT/...`、`EUNIT_CONFIG`、`EUNIT_USE_RELAY=0` 与 Hird/目录同步/TextGuard 的 PG 前缀，并把 `IMBOY_EUNIT_AUDIO_WINDOW` 缺省设为 `short`（Client Audio 夹具走 20s 有界会话，不再自然等待 3600s）；调用方显式设置 `short`/`original` 则保留，其他取值在起跑前拒绝。应用启动时 `imboy_env:override_from_env/0` 会让 `IMBOY_PG_*` 盖过配置文件，所以 `run` 把它们（以及 `IMBOY_GARAGE_PUBLIC_ENDPOINT`）一律钉到本栈，并清除继承来的 `IMBOY_ATTACHMENT_REGISTRY` 与 `IMBOY_ALLOW_SHARED_PG`——外层 shell 残留这些变量不会把被测应用导向别的数据面。
- 该栈只解除 PG/Garage 前置；附件 manifest（W403）、V5 槽位、TextGuard 服务二进制、`TALK_OWNED_*` 合同等独占前置仍由各自入口供给，不因此入口而满足。
- 企业直传夹具（`eb_direct_test_support`）的独占前置同属本栈，口径与 nightly 一致：`up` 建出桶 `synthetic-enterprise-assets`（`enterprise_*_garage_*checks` 按名直用，缺桶即 404）与受限登录角色 `imboy_eb_proof_worker`（成员角色 `eb_direct_proof_worker` 由迁移建出；随机口令只追加进 `secret.env`）；`run` 导出 `EB_TEST_PROOF_NAMESPACE`/`EB_TEST_PROOF_QUEUE` 并后台起 proof worker（`scripts/ci/native-eunit-widget-proof.sh`）落扫描证明，被测命令退出后随即停掉并删除队列（队列建在运行根内；被 SIGKILL 的运行留下的残由 `down` 一并清除）。proof 登录口令只交给 worker，不进被测命令的环境。
- 缺省全量 `run`（不带 CMD）会先在本栈构建或复用候选模板库（`imboy_quality_resources:ensure_candidate_template/3`），导出 `IMBOY_EUNIT_MARKER_TEMPLATE=<system_identifier>:<digest12>`；显式 opt-in `candidate_template => true` 的 marker 套件因此直接以 `CREATE DATABASE ... TEMPLATE` 克隆模板，不再逐库重跑扩展与迁移。调用方已给出该变量则沿用；模板前置或构建失败只在 `template.log` 记录并回退 fresh 供给，不改变套件结果口径。
- 口令与 Garage 密钥只落运行根（0700）内的四个 0600 文件：`secret.env`、`compose.json`、`sys.config`、`garage/garage.toml`（后三个是 docker compose / Garage 读取所必需；Garage 自身另在 `garage/lib` 下写节点私钥与密钥表）；不进命令行、日志或 `identity.json`。`down` 在容器与卷确已清空后把这些文件连同 `garage/lib` 一并删除（`cleanup.json` 的 `secret_files_removed`）；`up` 中途失败或被中断时会自动拆掉半成品栈并删除这些文件，docker 不可达时打印确切的 `down` 命令。

#### 在自有栈上采集逐根耗时 / Per-root timing on the owned stack

`scripts/ci/eunit_timing_profile.py collect --root <run root> --out <dir>` 用同一根全集（`imboy_quality_full:inventory/1`）在自有栈上测每个根的耗时，供给方式与分片运行器同构：候选模板库（`imboy_quality_resources:ensure_candidate_template/3`）→ 每条车道一个私有克隆库与私有 `-config`（`EUNIT_CONFIG` 与 `IMBOY_TEST_CONFIG` 同指一个文件，`IMBOY_EUNIT_MARKER_TEMPLATE` 绑定模板），所以 VM 之间既不共享库也不抢 HTTP 端口；独占根复用运行器自己的合同表（`imboy_quality_env:attv5/9`、`isolated/7`、`hird/5`、`textguard/4`——每根专属克隆、私有 config、按根 env），并与其他根一样**按车道并行**执行：供给器给每份私有 config 发放唯一 HTTP/adm 端口对（合同表槽位在 attv5/isolated 两族间重叠，正是旧串行的根因），VM 的监听端口由 `TEST_HTTP_PORT=0` 交内核随机分配，与官方 full 环境一致。普通根按批（`EUNIT_MODS`）进 fresh VM；失败批次里的根单跑一次后，通过的那些再回批次重新计时（单 VM 会高估 HTTP 根），合同时有测量不被后来的失败覆盖。`imboy_quality_timing` 监听器给出 VM 内毫秒，监听器看不见的（被 `entry/1` 包裹的预算根）用「墙钟 − 启动基线」并在报告 `via` 列标 `wall`。`report --out <dir>` 重出 `REPORT.md`。它只是测量工具：不产生验收结论，不打开任何凭据文件（每个 VM 都经 `eunit_owned_pg.sh run` 启动）；合同 env 里的一次性凭据由供给器直接传给 VM，`--out/prepared.json` 只记录变量名。仍缺资源的根（如需要 HIRD/TextGuard 二进制、外部向量的）如实列为未计量。

`scripts/ci/eunit_timing_profile.py collect --root <run root> --out <dir>` times every root of the same universe on the owned stack, provisioned the way the sharded runner does it: the candidate template (`imboy_quality_resources:ensure_candidate_template/3`), then one private clone and one private `-config` per lane (`EUNIT_CONFIG` and `IMBOY_TEST_CONFIG` name the same file, `IMBOY_EUNIT_MARKER_TEMPLATE` binds the template), so VMs share no database and fight over no HTTP port. Exclusive roots reuse the runner's own contract tables (`imboy_quality_env:attv5/9`, `isolated/7`, `hird/5`, `textguard/4` -- a clone, a config and an env per root) and take **lanes like every other root**: the provisioner hands each private config its own HTTP/adm port pair (the tables' slot indices overlap between the attv5 and isolated families, which is what kept the old lane serial), and the VM's listener port is left to the kernel via `TEST_HTTP_PORT=0`, matching the official full environment. Ordinary roots go in batches (`EUNIT_MODS`) through fresh VMs; the roots of a failed batch run once alone and the ones that pass are batched again (a lone VM overstates HTTP roots), and merging never trades a measurement for a later failure. The `imboy_quality_timing` listener supplies in-VM milliseconds; roots it cannot see (the wrapped budgeted ones) are measured as wall-clock minus the boot baseline and marked `wall` in the report. `report --out <dir>` re-renders `REPORT.md`. It is a measurement tool only: no acceptance verdict, no secret file is ever opened (every VM starts through `eunit_owned_pg.sh run`); the throwaway credentials in the contract environment travel from the provisioner to the VMs and `--out/prepared.json` keeps their names only. Roots that still lack a resource (a HIRD/TextGuard binary, external vectors) are reported as untimed.

#### 600s 性能回归门禁 / 600s performance regression gate

`make perf-gate IMBOY_EUNIT_PROFILE=<root-times.json> [IMBOY_QUALITY_WORKERS=4]` 把计时 profile 交给 `scripts/ci/eunit_perf_gate.escript`：普通根按 LPT 建模 W 个 worker，独占根串行相加，与入仓棘轮 `test/quality/eunit_perf_budget.json` 的 `ceiling_ms`（×1.10 噪声容忍）比较，超出即退出码 1；同时报告距 `target_ms`（600000）的差距。棘轮只准下调：`escript scripts/ci/eunit_perf_gate.escript --accept PROFILE`，被拒（试图上调、或未计时的根比封存时多）退出码 1。`--accept` 把验收时的 audio 窗口、worker 数与未计时根数一并封存进棘轮：窗口或 worker 数与本次运行不一致退出码 2（不是同一个模型，不可比）。没有计时的根只计数报告——门禁不产生验收结论，600s 目标未达成时如实给出差距。

`make perf-gate IMBOY_EUNIT_PROFILE=<root-times.json> [IMBOY_QUALITY_WORKERS=4]` hands a timing profile to `scripts/ci/eunit_perf_gate.escript`: ordinary roots are modelled over W workers by longest-processing-time-first, exclusive roots are summed serially, and the total is compared with `ceiling_ms` in the committed `test/quality/eunit_perf_budget.json` (×1.10 noise allowance); exceeding it exits 1, and the gap to `target_ms` (600000) is always reported. The ratchet only goes down: `escript scripts/ci/eunit_perf_gate.escript --accept PROFILE`, and a refused accept (an increase, or more untimed roots than when the ratchet was sealed) exits 1. `--accept` seals the audio window, the worker count and the untimed-root count of the run into the ratchet: a run whose window or worker count differs exits 2 (not the same model, not comparable). Untimed roots are counted, not passed — the gate is no acceptance verdict and states the distance to the 600s target as it is.
