# RUN_STATE — IMBoy Internal API 参数级 HTTP+PG 集成测试建设

- **PLAN_ID**: `PLAN-INTAPI-PARAMCOV-V1`
- **RUN_ID**: `intapi-cov-20261208T1250Z`
- **创建时间**: 2026-12-08 12:50 UTC（首次执行，无先前 RUN 可恢复）
- **仓库**: `/Users/leeyi/project/imboy.pub/imboy`（imboy 产品主仓）
- **Worktree**: `/private/tmp/imboy-intapi-cov`（2026-12-08T21:3xZ 自 umbrella `_task_worktrees/` 迁入——iCloud 间歇驱逐再实证；重启后 /tmp 可能被清：恢复配方=从主检出 `git -C imboy worktree add /private/tmp/imboy-intapi-cov feat/intapi-cov-20261208T1250Z` 重建，分支含全部已提交内容）
- **分支**: `feat/intapi-cov-20261208T1250Z`
- **基线 HEAD**: `cc76d61e4`（main @ 2026-12-08，PG30 收口态）
- **主检出状态**: main @ cc76d61e4，含 RTC media 车道 2 个脏文件（docs/engineering/rtc-device-media-card.md + receipts/rtc-media-campaign-receipt.json）——**非本任务所有，不触碰**

## 恢复判据（每次续跑先核对本节）

1. worktree 存在且分支 `feat/intapi-cov-20261208T1250Z` 可达 → 恢复本 RUN。
2. 主检出不得切分支；本 RUN 全部写入只发生在 worktree 内。
3. 每个任务卡独立 commit（conventional + DCO `Signed-off-by`，author email == 签行 email）。
4. 不 push、不开 PR、不合并、不部署。

## 已核实的基线事实（2026-12-08，来自最新代码）

| 事实 | 值 | 证据 |
|---|---|---|
| 正式内部 API 总数 | **57**（GI-31 + INT-01..INT-56；HUMAN-SSO-01 在 /api/v1/* 人类面不计） | `api/internal/v1/manifest.yaml`（58 条 route 记录 − 1 人类面）；`src/api/enterprise_internal_routes.erl:routes()` 57 条 |
| 唯一 cowboy path | 42（同 path 多方法） | `enterprise_internal_wiring_http_tests.erl` route_table 断言 |
| 幂等 required | 29 条写/双侧路由 | routes 注册表 idempotency 字段 |
| 特殊幂等语义 | INT-14=single_use_code；INT-44/GI-31=not_required（单次票据工件自幂等） | manifest.yaml |
| 凭证域 | application(ib_int_) / integration_system(ibs_) / 双域 application_and_integration | routes 注册表 domain 字段 |
| 稳定错误码 | 16 个（invalid_request..cs_session_required） | manifest.yaml:582-587 |
| 现有 REST 契约门禁 | `test/rest/contracts.tsv` 仅 9 行人类面；**internal 57 条未入契约台账** | test/rest/contracts.tsv |
| 既有测试基架 | `intbe02_http_support`（真节点+独占 scratch PG+真 HTTP）；`enterprise_internal_wiring_http_tests`（路由接线黑盒）；`enterprise_internal_pg_tests` | test/api/ |
| 入口清单漂移 | 任务提示词列的 `src/api/enterprise_internal_boundary.erl` 实际位于 **`src/logic/enterprise_internal_boundary.erl`**；`enterprise_internal_auth.erl` 同在 `src/logic/`；`enterprise_internal_rate.erl` 在 `src/api/`。boundary:spec/1 与 routes 表机械比对测试存在 | 定位证据 2026-12-08 |

## 当前阶段

- P00..P03：**DONE**（现场+盘点+矩阵+基架验证，EVD-001..004）
- P09 system 腿（GI-31+INT-51..56）：**DONE**（53 例真 HTTP 全绿，EVD-005..007）
- P04 App 域参数负例（T-07）：**IN_PROGRESS**（INT-03 子卡 7 绿 EVD-008；余 INT-01/02/04..14 未动）
- P10/P11/P12：PENDING（详见 TASKS.md / CHECKPOINT.md CP-5）

## Agent 编排（Coordinator = A0 / 本会话）

- A1-a：INT-01..14 + INT-44 + GI-31（核心写面/SSO）只读盘点
- A1-b：INT-15..32（identity 撤销/目录/群详情/ws+channel 读写/webhook 扩面）只读盘点
- A1-c：INT-33..56（seats/ws/channel CRUD/directory sync/integration system 族/INT-56）只读盘点
- A1-d：既有测试覆盖基线审计（57 API × 现有正例/负例/PG 断言映射）只读
- 写入纪律：同 worktree 同时刻仅 A0 一个代码写入者（ZCode 降级执行，真实能力如实申报）

## 终态（2026-12-09T05:35+08:00 · P12；12-09 复审修订）

- **RUN CLOSED_CANDIDATE**：T-00..T-12 全 DONE；P10 安全专项/P11 门禁/P12 终审全收口
- 57/57 op 参数级覆盖 · 480 例真 HTTP 绿 · 38 commits（58cd22299）+复审修订 · 零 push/PR
- 缺陷账：CD-001..037 共 37 条（本 RUN 台账登记：P02 首批 3 → T-05/T-12b 扩至 30 → P04e..P10 执行期 +7）+ IDEFC-001..006（4 CONFIRMED / 2 CANDIDATE）——全部 HTTP 实证留证未擅修
- 门禁 GREEN（EVD-033）；终审报告 FINAL_REPORT.md；唯一未决=属主 push/PR 裁决与 6 条缺陷修复排期
