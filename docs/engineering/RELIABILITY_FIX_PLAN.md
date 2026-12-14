# RELIABILITY_FIX_PLAN.md — PG30 WAL-only 可靠性修复计划与实施记录

> 仓库：`imboy`（branch `work/pg30-prod-acceptance`，基线 main `8c3a429bb`）与
> `imboy-journal`（@`44816b9e`，未改动）。
> 配套：[RELIABILITY_AUDIT.md](./RELIABILITY_AUDIT.md)（发现与证据）、
> [RELIABILITY_ACCEPTANCE.md](./RELIABILITY_ACCEPTANCE.md)（验收矩阵）、
> [RELIABILITY_GAPS.md](./RELIABILITY_GAPS.md)（遗留缺口）。

## 0. 原则（任务书约束的实现口径）

1. **WAL only**：修复不得给消息主路径增加任何 PG 依赖或开关。
2. **零开关**：不引入 feature flag / 降级开关；行为按部署形态无条件成立。
3. **fail-closed 与自愈并重**：持久化失败必须显式可见（不静默吞、不假 ACK）；
   暂态失败（连接类）必须自愈（重探/重试），不崩不依赖 PG 的面。
4. **最小修复**：每个缺陷先亲读根因（file:line），修最小面，测试钉住合同。

## 1. 已实施修复（全绿回归）

### R1（commit `caaacd159`）Phase 7 首批：agent 族 + webhook + 安装器

| # | 级别 | 缺陷（根因锚点） | 修复 | 回归 |
|---|---|---|---|---|
| D1 | P0 | `ai_agent_reply.erl:174` / `ai_agent_proactive.erl:62` / `ai_agent_group_reply.erl:265` / `agent_task_observer.erl:187`：`_ = msg_store_ds:stage(...)` 吞持久化错误 → 停库期静默丢 + 在线端假成功 | stage 结果显式 case：`{ok,_}` 才 enqueue 推送；失败 `ERROR_LOG` 跳过在线推送（fail-closed，不假 ACK） | ai_agent_reply 12/12、proactive 13/13、group_reply 17/17、observer 13/13 |
| D2 | P1 | `channel_webhook_ds.erl` `find_by_token` 把 `{storage_error,_}` 当「无此 token」→ 停库期 webhook 入站被误拒 401 | 短路 `{error, storage_unavailable}`；logic 层 passthrough；handler 映射 **503** | channel_webhook_logic 8/8（新增 storage_unavailable 用例） |
| I-P1-1 | P1 | native-shell `ReadWritePaths` 缺 journal 数据目录 → systemd 沙箱内 WAL 写失败 | `install -d -m 700` journal 目录 + `ReadWritePaths=$DATA_DIR/backend $DATA_DIR/journal` | native-shell service_templates PASS（套件回到 macOS 既有基线 19 PASS/10 BSD-FAIL） |
| I-P1-2 | P1 | helm deployment 无 journal PVC/mount → Ra log 落容器临时层，重启即丢 | `values.yaml` `persistence.journal 20Gi` + PVC 挂载 + `fsGroup: 10001` | helm template 静态校验 5/5 |
| I-P2-4 | P2 | compose prod service 无 healthcheck（readiness 不含 journal 门） | 复用 dev readiness 形态 | compose config 解析 + healthcheck present |

### R3-1（commit `26d34a6e0`）★P0：停库窗 VM 重启 → boot 崩整树（场景 C 实测抓获）

- **根因**：`msg_store_ds:init` → `msg_store_repo:ensure_table_exists` 在 PG
  不可达时 `{error, no_connection}` → `error({msg_store_init_failed,…})` →
  `msg_store_sup` 崩 → `imboy_sup` 崩 → **imboy 应用拒启**（heart boot 重试
  循环至 PG 恢复）。journal/WS 会话面（零 PG 依赖）被连坐拉倒——违背 WAL-only
  核心目标（验收目标 1「核心聊天持续可靠运行」在「停机中节点重启」子场景破）。
- **修复**：`staging_check/1` 分类——`no_connection`（连接暂态）延后 5s 重探
  自愈（`retry_ensure_table`）；迁移产物缺失（表不存在/权限）维持原 fail-fast
  拒启（「迁移未跑透就拒绝启动」合同不变）；重探期间确认缺表只记 fatal 并停
  止重试，不 crash 已带在线会话的树。readiness 经 `cache_sync`/`journal` 门
  如实降级（无需新增开关，零开关约束保持）。
- **回归**：be01 新增 `msg_store_sup_no_connection_defers_boot_test_`
  （sup 启动成功 + pending 探测态 + 重探翻转 pending）；既有
  `…dependency_failure_rejects_start…`（`staging_schema_unavailable`）保持绿。
  be01 + msg_store_ds_tests + msg_store_sup_tests = 57/57 PASS。
- **实证**：场景 B+C 第 3 跑 T+240 VM 重启 180s 内恢复（见 ACCEPTANCE §窗口）。

### R3-2/R3-3（commit `997611d2e`）验收 harness 修复（非产品代码）

- `run-pg.sh` 五层陈旧（main 基线即红；CI 未门禁此套件=过程发现）：
  缺 `msg_c2g_recipient_snapshot` 表、send_next 期望为 WAL-delivery 前旧合同
  （改为 assertNot：s2cdel 事件 Ra commit 已扇出，PG 投影必须零二次投递）、
  编译清单缺 4 repo 模块、meck 集缺 `current_member_sql/2` 与 `current_member/4`
  （无 passthrough 时未 expect 的原生导出=undef，独立探针实证）、缺
  `msg_journal_c2g_member_rejoin` 表且读者位置须更新到新窗口 floor
  （`pg_high_water+rejoin+1`；Expected 两列表在新 floor=10 下重算不变）。
  终态 rc=0，五里程碑行全过。
- pg30acc 窗口 harness：bootstrap `$HERE` 未定义（token_for 炸）、
  run_window_bc 用系统 python3（无 websockets → 流量零发）、`PG_USER/PG_DB`
  未落 acc.env 被 `set -u` 杀。
- 归因澄清（stash 基线对照）：`msg_store_worker_tests` 裸 VM 6 挂（undef via
  pure_mock_fixture）= 既有轨道不匹配（eunit_runner 轨道套件），与本轮无关。

## 2. 计划中修复（需属主拍板或另立卡，未实施）

| # | 级别 | 缺口 | 最小修法（已设计，未实施） |
|---|---|---|---|
| E2EE-in-WAL | **P0（结构性）** | E2EE room-key 分发停库期断路（AUDIT Phase 3 FAIL；属主已记录延后，Issue #238） | 短期：journal 增独立 `e2ee.room_key.relayed` 事件类型 + `policy_violation` 与普通 relay 区分；正解：room-key 信封入 WAL 事件体（端到端密文，journal 不可见明文，不降安全性） |
| agent 接 journal | P1 | agent 族修复后仍走 msg_store staging（PG 恢复后补投），停库期不可用 | 中期：复用 bot journal-only 链路（`msg_journal_bot_lease` 模式），reply/proactive/observer 三处切换事件类型 |
| I-P1-3 | P1 | `journal_lease_tenant` 无任何安装形态渲染（~20 读侧），装完即 1013 | native-shell/helm/compose 渲染 `{dedicated, <tenant>}`；演练栈已用补丁验证形状 |
| I-P1-4 | P1 | `sys.config.example:224` 幽灵 `cluster_nodes` → cache_sync 永卡 recovering → readyz 永 503 | example 改注释化或空表；启动校验非空即要求可达 |
| I-P2-3 | P2 | disk_guard 全形态零接线零默认 | 渲染 `disk_guard_enabled=true` + `disk_max_bytes/min_free_bytes` 显式预算（缺预算 fail-closed 拒启是现行为，勿绕）；readiness 聚合 `imboy_journal_disk_guard:status/0` |
| I-P2-5 | P2 | 蓝绿 sys.pro.config 反向覆盖无 journal 段漂移校验 | 构建期校验 journal data_dir 绝对路径存在且非容器临时层 |

## 3. 明确不改（有意决策，防回归误判）

- journal 仓本轮零改动（`44816b9e` 原样）——Phase 2 审计未发现其核心路径
  （Ra append/checkpoint/lease verify/capacity）需修缺陷；E2EE room-key 属
  端到端协议层，单改 journal 不成立（见 GAPS）。
- `imboy_app.erl` readiness 门不放宽：停库窗内 readyz=degraded 是如实状态
  （cache_sync/journal 门），验收引擎（s2c_pg30.py）在停库窗内不消费 readyz。
- E2EE 不降安全换可用：任何「明文过 journal」的捷径一律拒绝（任务书红线）。
