# CHECKPOINT — OA Zero-Touch V2

## CP-0 · P00 现场核对 DONE（2026-12-09）

- main=origin/main=25b311c90（chore(contract): re-export api_contract）；主检出 WIP=RTC docs 2 文件（他任务）。
- G1 已修（PR #230）：`enterprise_directory_source_read_repo.erl` 全文零 `confirmed_owner_user_id`；f3 回归 `test/repo/enterprise_owner_claim_pg_tests.erl:293-338`。缺口：无 disabled-binding 拒绝用例（revoked 凭证拒绝在 read_logic_tests:441）→ P01 补。
- INT-57/INT-58 全仓零命中；routes=57 条（56 INT+GI-31，INT-44 在表首）；wiring 钉 57/57/42/42；release 常量 57/42；coverage 门 EXPECTED_OPS=57；最新迁移 00000319。
- 既有机制：`/api/v1/oa/login/link`（router:104，logic `link/4`）；`project_member_tx/6` 无 role 参数硬编码 member；organization_member 无角色来源列；幂等三态 inserted/pending/replay+digest_conflict，begin/complete 与业务同事务。
- 手机号登录链证据（两仓追查）：APP 恒提交 +86 整串（PhoneInputWidget 拼装）；服务端零归一化逐字节匹配；jverify 存 +86；Web 无短信链。→ D-06。

## CP-1 · E1 LEDGER V2.1 落盘 DONE（2026-12-09）

- worktree `/private/tmp/imboy-oa-zero-touch` @ `feat/oa-zero-touch-v2-20261209`（基线 25b311c90，零脏）。
- 六件套：RUN_STATE/TASKS/CHECKPOINT/EVIDENCE_INDEX/DECISIONS(D-01..D-16)+ARCHITECTURE 落盘；FINAL_REPORT 留 P11。

## CP-2 · E2 独立审查门 DONE（2026-12-09，三轮）

- **R1**：1 FAIL（六态完备性：C 态对纯 ibs_ 客户死锁——`/oa/login/link` 仅 claim App 域 person；同源双 ID 撞 uq_eesp_source_user）+ 5 PASS-WITH-CONDITIONS + Owner 边界 PASS。
- **R2**：修订落盘（D-17 pending-link 桥等 8 项）→ 复审：**D-17 桥结构 PASS**；唯一阻塞 R2-1（D-03 步骤 7"他源占用=identity_conflict"错分类死锁）+ 条件 C1-C3/注记 N1-N3。
- **R3**：R2-1 落盘（跨源单命中流 C；E 降级兜底）+ C1-C3/N1-N3 全落 → **审查门声明"R2-1 修订落盘后，本审查门可给 PASS"→ E2 PASS 达成**。条件项（消费并发原语/复数消费/jverify 不挂点/刷新 DO UPDATE/排期/措辞）由 P03/P06 验收核对。
- Owner 边界全轮 PASS（无新口子；唯一 confirmed_owner 写点=管理端）。

## CP-3 · P01 现状复核 + disabled-binding 测试 DONE（2026-12-09）

- **G2/G3 原语 scope 贯穿复核 PASS**：`sync_tx/6`/`claim_tx/4`/`pending_projections_tx/3`/`login_projections_tx/3`/`save_membership_tx/7`/`membership_tx/4` 全部 `CASE WHEN kind='application'/'integration_system'` 域通用（enterprise_source_person_repo:14-110、enterprise_directory_source_repo:400-450 实读）。
- **oa link 全链确认**：`link/4`（enterprise_oa_login_logic:58-72）=Human JWT(Uid,AuthDid,epoch/expiry)+verified ticket(pending)+human_tx+epoch 匹配+require_device→claim→complete——case C 的 `link_required` 指引通道成立。
- **disabled-binding 拒绝测试补齐**：新 `f3b_binding_lifecycle_rejects_read/1`（enterprise_owner_claim_pg_tests:353-437）——bootstrap 后 disabled→拒、revoked→拒、expired 授权窗→拒、恢复后可读（f3 对照）。跑法 `IMBOYENV=test BE17_INTTEST_PG_HOST=127.0.0.1 BE17_INTTEST_PG_PORT=15432 BE17_INTTEST_PG_USER=sandbox BE17_INTTEST_PG_PASSWORD=... make eunit t=enterprise_owner_claim_pg_tests`（沙箱 PG oa-sandbox-pg18@15432，一次性容器）。**结果 12 passed / 2 failed；f3b 绿；2 败=a01/a02 迁移往返例系 main 基线既有红**（该套件 env-gated，CI 无 BE17 env 从不执行，非本车道债，EVD-006）。
- INT-58/INT-43 响应评估结论已冻结（D-09/D-10）。

## CP-4 · P03/P04/P05 DONE（2026-12-09）

- **P03/P04（10950683b）**：INT-57 `POST /api/internal/v1/directory/persons/provision` 落地——11 步判定链、+86 规范形（双形历史查重）、整批单事务（serialize→lock_source→begin→逐人→audit→complete）、`user_repo:create_tx` + `account_ds` + 随机密码、claim_tx + 投影（project_member/department_members/save_membership/save_offboarding）；`user_repo:lookup_tx/4`（tx 内身份查找）、`enterprise_source_person_repo:user_claimed_tx/3`（同源双 ID 预检）。参数级真实 HTTP+PG **15/15**（EVD-007）。
- **P03 钉子补全（00a66c13a）**：P03 首次提交遗漏三处机械面，回归时暴露→修：`enterprise_internal_boundary:candidate_ids/0` 补 INT-57（boundary_parity 双向一致）；wiring `manifest_v21_entries` 57→58、authorization 矩阵 57→58、audit policy 计数 58/40/31/9；audit conformance 增 INT-57 腿（fresh ibs_ 系统自举→开通 1 人；审计拒绝→500 整批回滚；放行→恰 +1 行；原 key replay 字节回放+零写）。验证：wiring **9/9**、audit_policy_pg **2/2**、provision_param **15/15**（EVD-009）。
- **P05（0bdcb4bfc）**：`enterprise_oa_zero_touch_e2e_http_tests` 6/6 绿——E2E-01 自举组织（`status=active` + `owner_claim_status=pending_claim` + `owner_id NULL` 三列分离，00000306 域拆分）；E2E-02/03 INT-45/47 无 owner 确认可读；E2E-04 INT-57 双人 linked+created+投影 active；E2E-05 Owner 边界（binding confirmed_owner/org owner_id 恒 NULL）；E2E-06 真实发码→库取码→登录同 user_id。三个测试侧根因：getcode `type` 须为 Flutter 真值 `sms`（`mobile` 仅 login 用；错用走 `send_code/2` 不支持分支仍 HTTP 200 但不落码）、登录成功 payload 标识键 `user_id`（非 `id`）、`per_minute_once` throttle 作用域由 -config 装配（1/min，键私有；缺省才补建高配额，不 meck）。

## CP-5 · P06 DONE（2026-12-09）

- **00000320（51f52bda2）**：`organization_member.role_source_kind/role_source_id` 双列 + 冻结组合 CHECK（(NULL,NULL) 合法）、存量 admin 回填 local；`enterprise_directory_membership_source.role`；`organization_member_role_grant` 账本（活跃部分唯一 + 转移排序索引）；`enterprise_directory_pending_link`（两条活跃部分唯一 + 查询索引）。down 精确逆；一次性库验证 up→down→up（EVD-011）。
- **角色模型（D-05/D-11/D-04）**：`organization_member_role_repo`（grant/revoke/rederive，全部 CAS + owner 行不动 + 归属匹配才写 + 转移排序键）；13 写点处置——update_role_tx/activate_tx/demote_owner_member_tx/owner_activation upsert_member_tx 显式 local；project_member_tx 改 /8 role-aware（OA 建 member 行保持 (NULL,NULL)，admin 走 grant，member/removed 走撤本源，active 后 rederive）；INT-43 `membership.role` 可选（member|admin），application 域 admin→sync_tx Ctx-aware 400 invalid_request（owner 两域 400）；`membership_spec/1` 按存储 digest 重建载荷 Spec，兼容 P06 前不含 role 的行。
- **C 态桥（D-17）**：INT-57 `link_required` 写/刷新配对（原地 refresh）；`passport_logic:code_login_success` 原生短信码登录收尾旁路 `consume_for_user/1`（独立短事务、FOR UPDATE+CAS、复数消费逐行隔离、claim+role-aware 投影+审计，失败只告警；jverify 不挂）。
- **验收**：`enterprise_oa_role_source_pg_tests` 7/7（EVD-010）；迁移对称 EVD-011；全回归矩阵无红（EVD-012，**含 owner-claim a01/a02 两个历史基线红修复**）。

## CP-7 · P08 DONE（2026-12-09，commit ca43c89ac）

- **合同面五源对齐**：新叶子 `api/paths/internal/v1/directory/provision.yaml`（HMAC-only security、Idempotency-Key/X-Imboy-Organization、persons 1..100 精确键、items status/code 全枚举、400/401/403/404/409/429/500/503）；`api/openapi-internal.yaml` 42→43 path / 57→58 op；manifest +INT-57；bundle 重生成（43/58、零 $ref）；`make contract-export`（958 endpoints）；Postman ibs_ 文件夹 +INT-57；README/endpoints/POSTMAN 指南计数。
- **CD-021 收口**：manifest 六条 actor 改 `application | integration system (ibs_ HMAC)`；INT-50 system 腿标注；缺陷台账 CD-001/CD-021 CLOSED。
- **门禁补强（防同类抵消缺陷）**：`check_intapi_param_coverage.py` 由“只数条数”升级为 manifest↔OpenAPI↔CASE_CATALOG 三方操作集两两相等 + Case ID 唯一 + impl_file 在 test/ 实存；借此发现并修复 INT-54 `{id}`→`{delivery_id}` 占位路径与 INT-44 整行缺失（旧计数门两块互相抵消）。
- **结果**：release manifest **14/14 PASS**；coverage `OK: 492 rows, 58/58 ops covered, 485 EXECUTED_PASS*, 7 exempt`；`flatten_internal.py --check` up to date；`test/scripts/test_api_internal.py` **7/7**；`make contract-check` PASS（EVD-014）。

## CP-8 · P09 DONE（2026-12-09）

- **参数全集 20/20**（EVD-015）：既有 15 例 + 016 双形同号（裸号与 +86 两账号并存→`mobile_ambiguous`）、017 禁用账号（lookup 道 + 已绑定 lifecycle 道双通道→`account_unavailable`）、018 同源他人已 claim（→`identity_taken_in_source`，不建第二账号/不 claim）、019 四态混合批（新建/未同步/非法/待登录，单事务逐人结局）、020 C 态重复 provision（原地续期同一活跃行：id 不变、expires_at 递增、活跃行恒 1）。
- **E2E 7/7**（EVD-015）：新增 E2E-07 16 步无人值守旅程，单链走完零触起点→自举→可读→域隔离→开通→重放→同号幂等→异号拒绝→C 态备料→Owner 边界→本人短信登录→配对消费→八表一致→混合批→审计/幂等台账→终态不变量；断言覆盖**八表**（user / enterprise_source_person / enterprise_directory_membership_source / organization_member / organization_department_member / enterprise_directory_department_member_source / organization_member_role_grant / enterprise_directory_pending_link）+ `directory.persons_provisioned` / `directory.pending_link_consumed` 两类审计 + 5 条 provision 幂等行。
- **16 步 ↔ 验收项 A-M 映射（本 RUN 口径；步骤号为 E2E-07 旅程断言顺序）**：

| 验收项 | 含义 | 旅程步骤 / 收据 |
|---|---|---|
| A | 凭证域隔离：仅 ibs_ 可开通 | 步骤 1（系统/密钥 active、零 binding）+ 4（App 凭证→404） |
| B | 组织自举与无 owner 可读 | 2（pending_claim/owner NULL）+ 3（INT-45/47 读回） |
| C | 批量开通建号/claim/投影 | 5（2 人 linked/created） |
| D | 幂等重放（同 key 同 body） | 6（字节回放+header+审计零新增） |
| E | 同号幂等（A 态） | 7（claimed_existing 同 user_id） |
| F | 异号拒绝且不改账号 | 8（mobile_mismatch+mobile 未变） |
| G | 存量账号不接管（C 态备料） | 9（link_required+1 活跃配对） |
| H | Owner 边界 | 10（pending_claim/owner_id NULL/confirmed NULL） |
| I | 员工本人短信登录闭环 | 11（真实 getcode→login→同 user_id） |
| J | 配对消费与投影 | 12（claim+projected+audit+CAS 收尾） |
| K | 八表投影一致 | 13（user/claim/投影/成员各 3；部门/角色 0；配对已消费） |
| L | 混合批逐人隔离 | 14（新建/未同步/非法 1+2，单批 200） |
| M | 审计/幂等台账与终态不变量 | 15（5 provision 审计+1 消费审计+5 幂等行）+ 16（无重复号/无 owner 成员/边界不变） |

- 门禁复跑：`check_intapi_param_coverage.py` → `OK: 497 rows, 58/58 ops covered, 490 EXECUTED_PASS*, 7 exempt`。

## CP-9 · P10 DONE（2026-12-09）

- **核查结论**：`quality.yml` 此前只跑 `gen_aggregate.py --check` / `flatten_internal.py --check` / `test_api_*.py`；`check_intapi_param_coverage.py` 与 `check_enterprise_release_manifest.py` **均未接入 CI**（`contract-gate.yml` 的 `rest-contract-check` 覆盖的是另一套 `test/rest/contracts.tsv` 面，不能替代）。
- **接入**：`quality.yml` 的 `contract-lint` job（该 job 已装 PyYAML 6.0.2，且本就承担契约产物校验）新增步骤 **Verify internal API coverage and release manifest**：
  - `python3 scripts/release/validation/check_enterprise_release_manifest.py`（14 项四方计数+/api/open/v1 零暴露硬边界）；
  - `python3 scripts/checks/check_intapi_param_coverage.py`（零占位/58 op/manifest↔OpenAPI↔catalog 三方相等/Case ID 唯一/impl 实存）。
- **触发面**：workflow 在 push/PR 到 main/dev 全量运行（无 path 过滤），新增端点漏登记或漏测试会直接红。
- **本地等效验证**：`yaml.safe_load` 解析通过；`actionlint .github/workflows/quality.yml` rc=0；按 CI 原命令顺序实跑 → `RC MANIFEST ASSERT PASS (14/14)` + `OK: 497 rows, 58/58 ops covered, 490 EXECUTED_PASS*, 7 exempt`；`check_scripts_registry.py` OK（脚本已在 INVENTORY.yml，无新增未登记脚本）。

## CP-10 · P11 DONE — 安全审查闭环 + 全量回归 + 合入本地 main + 清场（2026-12-09）

- **独立安全审查两轮**（EVD-018）：R1 **FAIL**（1 High SEC-01 来源停用不撤 grant，违反 D-05；3 Medium SEC-02 owner 降级归属、SEC-03 配对跨键合并 500、SEC-04 撤销后可消费；5 Low/5 Info）→ 修复 `4421fd0ae`（SEC-01..07：`revoke_source_tx/5` 批量撤权挂绑定 disable/revoke 与系统 disabled/archived；owner 降级写 local/升 owner 清空归属；pending-link 双键预锁 + identity_conflict 逐人结局 + SAVEPOINT 23505；消费存活复核；SMS-only 钩子；锁定行复核；UTF-8/NUL 校验）→ 同代理复核增量 **PASS**（High 关闭，无 Critical/High 遗留）→ 追加 `743d6bdd8`（SEC-08 admin 恢复不再 500、消费 expiry/member-status、SEC-14 文档对齐）。残余风险见 FINAL_REPORT §8。
- **最终全量回归**（EVD-019）：19 套件串行 **19/19 rc=0、175 tests passed**（含 param 22 / E2E 7 / idempotency 5 / role 10 / binding 6 / wiring 9 / owner-claim 14 / sync+read+identity 50 / 其余既有面）；门禁 6/6：release 14/14、coverage 499 rows/58 ops、flatten/gen_aggregate `--check`、contract-check、CI 等效 `test_api_*.py`（34 OK/2 skipped）。
- **合并门**：合入前复核本地 main = 基线 `25b311c90`（唯一差异为他任务未跟踪 receipts/rtc-media-campaign-receipt.json，未触碰）；`git merge --ff-only feat/oa-zero-touch-v2-20261209` → **main=f443236c4**（FF，21 提交，63 文件 +6876/−157）。随后另一会话对本地 main 执行 `git pull github main --rebase`，把本 RUN 23 笔提交重放到 origin/main `4f591dc85`（#240/#241，仅群协作面），**最终 main=`9eb06e670`、SHA 全部重写**；代码内容不变（EVD-020 重放后复验）。未 push、未创建 PR、未合并远程 main（本 RUN 动作）。
- **清场**：worktree `/private/tmp/imboy-oa-zero-touch` 已移除；分支 `feat/oa-zero-touch-v2-20261209` 已删（was f443236c4）；沙箱内 **70 个 `inttest_%` 一次性测试库全部 DROP（余 0）**；/tmp 本 RUN 产物（`p09_*`/`p11_*`/`oa-p01-*` 日志、回归脚本与目录）全部清理；他任务 worktree `pg30-closeout` 原样保留。
- **终态**：PLAN `IMBOY-OA-ZERO-TOUCH-V2` 全阶段 DONE；FINAL_REPORT（A-M 逐项 + 七层口径 + 两轮审查 + 回归/合并/清场）在 `test/api/oa-zero-touch/FINAL_REPORT.md`（已随 main）。
