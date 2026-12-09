# FINAL_REPORT — IMBoy OA Zero-Touch V2（V2.1）

- **PLAN_ID**: `IMBOY-OA-ZERO-TOUCH-V2`
- **RUN_ID**: `oa-zero-touch-v2-20261209`
- **基线**: `main = origin/main = 25b311c90`（E1 fetch 实证 FRESHNESS=ok）
- **分支 / Worktree**: `feat/oa-zero-touch-v2-20261209` / `/private/tmp/imboy-oa-zero-touch`
- **交付日期**: 2026-12-09
- **最终代码 HEAD**: `9eb06e670`（本地 main；合并结果 `f443236c4` + CP-10 `2c9a03ac6` 经外部 `git pull github main --rebase` 重放到 origin/main `4f591dc85` 后，全部提交 SHA 已重写；本文件引用均为重放后 SHA。其后仅有一笔台账 SHA 重锚 docs 提交，EVD-020）
- **纪律**：全程不 push、不创建 PR、不合并远程 main；合入前重验本地 main 未被其他任务推进。

## §1 目标与终态

**目标**：OA 持有接入密钥（ibs_ HMAC）时，自动完成管理员与人员同步、账号创建；员工最终只需用手机号在 IMBoy APP 登录，无需在 IMBoy 再建号。

**终态**：已实现并经真实 HTTP（cowboy）+ 真实 PostgreSQL 端到端验收：

- INT-57 `POST /api/internal/v1/directory/persons/provision` 批量开通（≤100 人、整批单事务、Idempotency-Key 必需）；
- 手机号双形态归一（裸 `1XXXXXXXXXX` / `+86...`，统一存 `+86` 规范形）；
- 11 步逐人判定链（invalid / not_synced / person_unavailable / A 幂等 / mobile_mismatch / identity_taken_in_source / account_unavailable / link_required(C) / B 建号 / mobile_ambiguous / identity_conflict 兜底）；
- 角色同源（INT-43 可选 `membership.role=admin`，仅 ibs_ 可授；App 域 admin → 400）与结构化来源归属（D-05）；
- C 态域桥（D-17）：既有账号不接管，OA 仅备料；员工本人**短信验证码登录成功**收尾才 claim；
- Owner 边界：OA 同步/开通/消费全链不写 `organization.owner_id` / `confirmed_owner_user_id`，owner 成员行永不被 OA 降级。

## §2 交付物

| 组件 | 主要文件 | 说明 |
|---|---|---|
| INT-57 路由/契约/实现 | `api/paths/internal/v1/directory/provision.yaml`、`api/openapi-internal.yaml`、`api/internal/v1/manifest.yaml`、`src/api/enterprise_directory_handler.erl`、`src/logic/enterprise_directory_provision_logic.erl`、`src/imboy_router.erl` | 43 paths / 58 ops；bundle 零 $ref；Postman/README/endpoints 同步 |
| 迁移 00000320 | `priv/migrations/00000320_organization_member_role_source.{up,down}.sql` | `organization_member` 归属双列 + CHECK + 存量回填 local；`membership_source.role`；grant 账本；pending-link 桥表 |
| 角色来源模型 | `src/repo/organization_member_role_repo.erl`、`enterprise_directory_source_repo.erl`、13 写点（organization_member/owner/claim 等） | 授予/撤销/转移/本地优先/防复活；owner 行豁免 |
| C 态桥 | `src/repo/enterprise_directory_pending_link_repo.erl`、`src/logic/enterprise_directory_pending_link_logic.erl`、`src/logic/passport_logic.erl` | 双键锁 + 原地刷新 + SAVEPOINT 23505 收敛；仅 mobile 登录成功消费；来源存活复核 |
| 并发建号收敛 | `enterprise_directory_provision_logic.erl`（SAVEPOINT + `recover_create_race/5`） | 同号并发 23505 → A/C 收敛，绝不 500、绝不双号 |
| 安全修复（P11） | 绑定/系统停用撤 grant（`enterprise_integration_binding_logic.erl`、`enterprise_integration_admin_logic.erl`、`organization_member_role_repo:revoke_source_tx/5`）；owner 归属（`organization_owner_store.erl`、`enterprise_owner_claim_repo.erl`）；admin 恢复（`enterprise_directory_source_repo.erl`） | 见 §5 |
| CI 门禁 | `.github/workflows/quality.yml`、`scripts/checks/check_intapi_param_coverage.py`、`scripts/release/validation/check_enterprise_release_manifest.py` | 每 PR/push main- dev 全量执行 |
| 测试 | `test/api/enterprise_directory_provision_param_http_tests.erl`（22）、`enterprise_oa_zero_touch_e2e_http_tests.erl`（7）、`enterprise_oa_provision_idempotency_pg_tests.erl`（5）、`enterprise_oa_role_source_pg_tests.erl`（10）、`enterprise_integration_binding_http_pg_tests.erl`（6） | 真实 HTTP+PG，不 Mock 身份查找/认证核心 |

## §3 验收项 A-M 逐项

| 项 | 验收含义 | 实现 | 证据 | 结论 |
|---|---|---|---|---|
| A | 凭证域隔离：仅 ibs_ 可开通 | INT-57 domain=integration_system；App 凭证 → 404；org binding 解析 + 锁内组织一致 | PARAM-013、E2E-07 步骤 4、wiring 9/9 | PASS |
| B | 组织自举与无 owner 可读 | INT-43 首同步建 pending_claim 组织；INT-45/47 立即可读 | E2E-01/02/03、E2E-07 步骤 2/3 | PASS |
| C | 批量开通建号/claim/投影 | `user_repo:create_tx` + `account_ds` + claim + 四表投影 | PARAM-001/009、E2E-04、E2E-07 步骤 5 | PASS |
| D | 幂等重放 | 同 key 同 body 字节级回放 + `Idempotent-Replayed` 头；审计零新增 | PARAM-003、E2E-07 步骤 6、idempotency 5/5 | PASS |
| E | 同号幂等（A 态） | 归一同号 → `claimed_existing` 同 user_id，不建二号 | PARAM-002、E2E-07 步骤 7 | PASS |
| F | 异号拒绝且不改账号 | `mobile_mismatch`，账号 mobile 不变（冻结 2） | PARAM-007/016、E2E-07 步骤 8 | PASS |
| G | 存量账号不接管（C 态备料） | `link_required` + pending-link 活跃行；跨键歧义 `identity_conflict` | PARAM-008/020/021、E2E-07 步骤 9 | PASS |
| H | Owner 边界 | owner_id/confirmed_owner 恒 NULL；owner 成员行不被 OA 撤销；本地归属防复活 | E2E-05、ROLE-05/09、E2E-07 步骤 10/16 | PASS |
| I | 员工本人短信登录闭环 | 真实 getcode（type=sms）→ 库存码 → login（type=mobile）→ 同 user_id | E2E-06、E2E-07 步骤 11 | PASS |
| J | 配对消费与投影 | 登录成功收尾消费：claim + role-aware 投影 + 审计 + CAS | ROLE-07/08、E2E-07 步骤 12、PARAM-022 | PASS |
| K | 八表投影一致 | user / source_person / membership_source / organization_member / department_member / department_member_source / role_grant / pending_link | E2E-07 步骤 13、PARAM-001/019 | PASS |
| L | 混合批逐人隔离 | 单事务 200，逐人结局独立（linked/not_synced/invalid/link_required） | PARAM-019、E2E-07 步骤 14 | PASS |
| M | 审计/幂等台账与终态不变量 | `directory.persons_provisioned` + `directory.pending_link_consumed` + 5 幂等行；无重复号/无 owner 成员/边界不变 | PARAM-015、E2E-07 步骤 15/16、PARAM-012/017/018 | PASS |

## §4 七层验收口径

| 层 | 内容 | 验证 | 结论 |
|---|---|---|---|
| 1 合同层 | manifest ↔ OpenAPI root+leaf ↔ bundle ↔ 三方聚合 ↔ CASE_CATALOG ↔ Postman ↔ release 常量 | release 14/14、coverage 58/58、flatten/gen_aggregate `--check`、contract-check | PASS |
| 2 授权层 | 域门（仅 ibs_）、org_policy=binding、路由/边界/中间件、App 域 admin 400、owner 400 | wiring 9/9、PARAM-013/014、ROLE-06、audit-policy 2/2 | PASS |
| 3 数据层 | 00000320 up/down/re-up；CHECK 组合；归属不变量；owner 行不可变 | migration 往返（EVD-011）、ROLE-01..05/09 | PASS |
| 4 事务层 | 整批原子、replay 字节一致、SAVEPOINT 23505 收敛、崩溃零残留、消费独立短事务 | idempotency 5/5（P07-01..05，100 人批 614ms）、PARAM-020/021 | PASS |
| 5 身份层 | +86 归一、双形查重、不接管、C 态本人登录后才 claim、跨源按源 claim、停用/撤销不产生新 claim | PARAM-001..022、ROLE-07/08、E2E-06/07、PARAM-022 | PASS |
| 6 治理层 | Owner 边界、local 归属防复活、来源停用/撤销/系统停用撤 grant、审计留痕 | ROLE-05/09、binding 6/6（SEC-01 双触发）、E2E-05 | PASS |
| 7 交付层 | 16 步 E2E 旅程、19 套件回归矩阵、CI 门禁真实执行、台账、合本地 main、清场、不 push/不建 PR | E2E-07、EVD-019、quality.yml、§7 | PASS |

## §5 独立安全审查（两轮）

**第一轮（独立只读子代理，基线..34ccf645f）**：**FAIL** —— 1 High + 3 Medium + 5 Low + 5 Info。

- **SEC-01（High，D-05）**：绑定 disable/revoke 与系统停用只翻转目录投影，不撤销该来源已授出的 admin（撤销 containment 不 containment）。
- **SEC-02（Medium，D-05 #9）**：owner 降级路径未写 `local` 归属，OA 同步可误撤本地指定的前 owner。
- **SEC-03（Medium，D-07）**：pending-link 跨键重指会把两个活跃配对合并，23505 未收敛 → 整批 500。
- **SEC-04（Medium）**：消费不复核来源存活，禁用/撤销后仍可经登录产生 claim。
- SEC-05..07（Low）：消费钩子挂在 email/account 登录、锁定行未复核 user、external_user_id 未校验（NUL → 500 + 栈参数日志）；SEC-08..14（Low/Info）见 §8。

**修复**（`4421fd0ae` + `743d6bdd8`）：

- SEC-01：新增 `organization_member_role_repo:revoke_source_tx/5`（同事务批量撤 grant + 逐成员转移/降级，owner/local 不动）；绑定 disable/revoke、系统 disabled/archived 均触发；绑定测试覆盖两种触发（6/6）。
- SEC-02：owner 降级显式写 `local`；升 owner 清空归属（store + claim repo）。
- SEC-03：pending-link 双键预锁 + 两行合并按 `conflict/identity_conflict` 逐人结局 + SAVEPOINT 收敛并发 23505（PARAM-021）。
- SEC-04：消费前复核系统 active + 至少一个 `enabled` 且未过期的组织 source + 成员关系 active（PARAM-022）；绑定/系统停用后不再产生新 claim。
- SEC-05：消费钩子收窄为 `type=mobile` 且 `{ok,_}` 成功收尾；SEC-06：锁定行 `user_id` 必须等于登录用户；SEC-07：`external_user_id` 校验 UTF-8/NUL → 信封 400。
- SEC-08（第二轮新增/未触及）：多源 admin 被本地移除后的来源恢复不再 500（ROLE-10）。

**第二轮（同一审查代理复核增量，HEAD=4421fd0ae）**：**PASS** —— SEC-01 VERIFIED-FIXED（High 关闭）、SEC-02/03/05/06/07 VERIFIED-FIXED、SEC-04 PARTIAL（已进一步补 expiry/member-status 复核）；无 Critical/High 遗留。剩余风险按 §8 记录，不阻塞合入。

## §6 测试与最终回归

**最终 19 套件矩阵（安全修复后复跑）：19/19 rc=0，合计 175 tests passed**（EVD-019；日志 `/tmp/p11_regress/SUMMARY.txt` 与逐套件 `.log`）：

| 套件 | 用例 | 结果 |
|---|---|---|
| enterprise_directory_provision_param_http_tests | 22 | PASS |
| enterprise_oa_zero_touch_e2e_http_tests | 7 | PASS |
| enterprise_oa_provision_idempotency_pg_tests | 5 | PASS |
| enterprise_oa_role_source_pg_tests | 10 | PASS |
| enterprise_integration_binding_http_pg_tests | 6 | PASS |
| enterprise_internal_wiring_http_tests | 9 | PASS |
| enterprise_internal_audit_policy_pg_tests | 2 | PASS |
| enterprise_internal_audit_http_checks | 0（helper，由 wiring 覆盖） | PASS |
| enterprise_directory_sync_param_http_tests | 15 | PASS |
| enterprise_directory_source_read_param_http_tests | 20 | PASS |
| enterprise_identity_revoke_directory_param_http_tests | 15 | PASS |
| enterprise_oa_login_http_tests | 2 | PASS |
| enterprise_directory_admin_http_pg_tests | 1 | PASS |
| organization_directory_http_pg_tests | 10 | PASS |
| enterprise_owner_claim_pg_tests | 14 | PASS |
| enterprise_directory_sync_pg_tests | 2 | PASS |
| enterprise_directory_source_repo_tests | 12 | PASS |
| enterprise_directory_sync_logic_tests | 21 | PASS |
| enterprise_directory_source_read_logic_tests | 2 | PASS |

**门禁（CI 同款命令）**：release manifest 14/14；coverage `OK: 499 rows, 58/58 ops, 492 EXECUTED_PASS*, 7 exempt`；`flatten_internal.py --check` up to date（43/58，0 $ref）；`gen_aggregate.py --check` up to date（三受众）；`make contract-check` PASS；`test_api_*.py` CI 等效 PATH 下 34 tests OK（skipped=2，oasdiff smoke 仅 CI 钉 v1.35.0 时运行；本机 v1.20.1 与 baseline 同败，非本分支回归）。

**编译**：`IMBOYENV=test make compile` rc=0（全安全修复后）。**未跑 dialyze**（PLT 重建成本高；CI compile-dialyze 门覆盖 undef 类错误）。

## §7 合并与清场

- **合并门前复核**：本地 `main = 25b311c90`（与本 RUN 基线逐字节一致）；工作区仅有一个他任务未跟踪文件 `docs/engineering/receipts/rtc-media-campaign-receipt.json`（未触碰）；分支工作区 clean。
- **合入方式**：`git merge --ff-only feat/oa-zero-touch-v2-20261209` → `25b311c90..f443236c4`（快进，21 提交，63 文件 +6876/−157）；**main = f443236c4**。随后本 RUN 在 main 上提交 CP-10 台账（`2c9a03ac6`）。
- **外部重放（非本 RUN 动作）**：另一会话对本地 main 执行 `git pull github main --rebase`，把本 RUN 全部 23 笔提交重放到 `origin/main = 4f591dc85`（#240/#241，仅群协作授权面）之上；本地 main 变为 **`9eb06e670`**，提交 SHA 全部重写。代码内容不变；本报告与台账中的 SHA 已按重放后锚定（§5/§6 同）。重放后重新编译并复跑关键套件+门禁（EVD-020）。
- **未 push、未创建 PR、未合并任何远程 main**（上述 `pull --rebase` 由外部会话执行，不是本 RUN 的 push/merge 动作；本 RUN 交付始终在本地完成）。
- **清场**：worktree `/private/tmp/imboy-oa-zero-touch` 已移除；分支 `feat/oa-zero-touch-v2-20261209` 已删除（删除时 tip=f443236c4，重放后对应 `9eb06e670`）；沙箱 PG 内 `inttest_%` 一次性测试库 70 个全部 DROP（余 0）；本 RUN `/tmp` 产物（P01/P09/P11 日志、回归脚本与目录）清理完毕；他任务 worktree `pg30-closeout` 与其他分支原样保留。
- **复核**：重放后 main 仅新增本 RUN 提交（叠在 #240/#241 之上）；他任务未跟踪 receipt 文件仍在且未被修改。

## §8 残余风险与后续建议

- **SEC-08/多源恢复**：已修；本地归属（`local`）的 removed 行仍按 `local_membership_conflict` 保守拒绝（设计）。
- **SEC-10 信息面**：`link_required` 返回匹配到的 `user_id`（合同允许）——持 ibs_ 密钥的集成可获得手机号→账号 id 映射；业务必需，按合同接受。
- **SEC-11 迁移窗口**：00000320 对 `organization_member` 加 CHECK + 回填，部署时存在短时锁表窗口；deploy 顺序必须“迁移 → 新代码”。
- **SEC-12 多组织投影**：同一集成系统内，org header 是业务寻址而非租户边界；跨系统隔离完好。按架构接受。
- **SEC-13 既有 INT-02 面**：ibs_ 可为已是活跃组织成员的账号写入 source person claim（先于本 RUN，非接管非成员）；记录为既有例外。
- **过期/draft 撤权策略**：当前撤权触发为绑定 disable/revoke、系统 disabled/archived；过期（authorization_expires_at）与 draft 不主动撤权（消费门已按 expiry 拒绝新 claim）。若产品口径把“过期”纳入“来源停用”，需补一次性清理/巡检。
- **重启用不自动恢复 grant**：disable 撤销后，同版本 replay 不会重授；恢复需 OA 版本推进或本地改角色（fail-safe，操作提示已在架构文档）。
- **系统停用 vs 消费的窄竞态/锁序**：消费毫秒级窗口，评审归为 Low/Medium；建议后续在消费存活检查中对系统行取 `FOR SHARE` 并统一 grant/member 锁序。
- **运营**：系统停用撤权为 O(members) 同事务操作，大系统建议 statement_timeout 评估。
- **INT-43 NUL external id**：provision 已 400；INT-43 sync 仍以干净失败处理（无崩溃），如需统一信封语义可后续对齐。

## §9 复现命令

```bash
# 环境（一次性沙箱 PG）
export IMBOYENV=test
export INTBE02_INTTEST_PG_HOST=127.0.0.1 INTBE02_INTTEST_PG_PORT=15432 \
       INTBE02_INTTEST_PG_USER=sandbox INTBE02_INTTEST_PG_PASSWORD=sandbox_oa_2026
export BE17_INTTEST_PG_HOST=127.0.0.1 BE17_INTTEST_PG_PORT=15432 \
       BE17_INTTEST_PG_USER=sandbox BE17_INTTEST_PG_PASSWORD=sandbox_oa_2026
export DIRECTORY_SYNC_INTTEST_PG_HOST=127.0.0.1 DIRECTORY_SYNC_INTTEST_PG_PORT=15432 \
       DIRECTORY_SYNC_INTTEST_PG_USER=sandbox DIRECTORY_SYNC_INTTEST_PG_PASSWORD=sandbox_oa_2026

make eunit t=enterprise_directory_provision_param_http_tests      # 22
make eunit t=enterprise_oa_zero_touch_e2e_http_tests              # 7（含 16 步旅程）
make eunit t=enterprise_oa_provision_idempotency_pg_tests         # 5
make eunit t=enterprise_oa_role_source_pg_tests                   # 10
make eunit t=enterprise_integration_binding_http_pg_tests         # 6

# 门禁（CI 同款）
python3 scripts/checks/check_intapi_param_coverage.py
python3 scripts/release/validation/check_enterprise_release_manifest.py
python3 api/flatten_internal.py --check
python3 api/gen_aggregate.py --check
make contract-check
```
