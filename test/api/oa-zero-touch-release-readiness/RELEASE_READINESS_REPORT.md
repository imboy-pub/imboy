# 最终投产评审报告（P08）

- RUN：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS`
- 审计基线：`ebd4b61fbfd3a823ab93603ad8093e4325ed8dec`（github/gitee/gitcode 三方一致）
- 后端版本：`1.0.0-alpha.86`
- 评审时间：2026-12-09（UTC+8）
- 评审范围：P00 CI、P01 迁移、P02 过期撤权、P03 安全残余、P04 Runbook、P05 联调、P06 UAT、P07 跨仓
- 纪律：审计阶段未 push；属主 `授权 push` 后仅推送分支（tip `0ce4ff56c`），未开 PR、未合并/推送远程 main、未部署生产、未接真实客户 OA、未发真实短信。
- **本报告不把「本地测试通过」写成「客户 UAT 通过」，也不把「文档完成」写成「可无风险投产」。**

> **Post-closeout 更新（2026-12-09，RUN `IMBOY-OA-ZERO-TOUCH-FINAL-CLOSEOUT`）**：
> 本报告正文中「待决 / 未完成」的历史表述已被后续事件取代——属主 8 项决策已全部
> 拍板、X-01/X-02/P10 已实现并合入 main（main=`9ad0c96a8`，三远端一致）、后端与
> Flutter main CI 全绿。逐项更正见 **附录 D · Final Closeout 状态更正**；正文历史
> 审计记录按原样保留，不做改写。最新总账以 `FINAL_CLOSEOUT_REPORT.md` 为准。

---

## 1. 七个结论（分别给出，不合并为模糊 READY）

### A. 研发交付是否完成？

**YES（代码与本地验收完成；两仓分支已 push，后端与 Flutter 远程 CI 全绿）。**

- OA Zero-Touch 代码、迁移 320、INT-57、覆盖率门禁均在 main（`9eb06e670` 为祖先）。
- V2.1 既有 175 项专项测试证据保留；本 RUN 复跑 96 个聚焦用例全部 PASS。
- 本 RUN 发现并修复 3 个属于本次交付的 CI 回归（文件尺寸、elvis、dialyzer），提交 `56de2ec1e`/`cba129057`，本地等价门禁全绿。
- 已 push 分支 `audit/oa-zero-touch-release-readiness`（tip `0ce4ff56c`，属主授权）；未开 PR、未合并远程 main。

### B. GitHub CI 是否全部通过？

**YES（后端 + Flutter）。**

- 审计基线 `ebd4b61fb` 的 34 个 check：29 success、**3 failure**、2 skipped。
- 失败：Architecture gates（尺寸）、Erlang lint（elvis NEW=16）、Dialyzer baseline（NEW=4），均归因于本次 OA 交付。
- 修复后 push 分支 tip `0ce4ff56c` 并 `workflow_dispatch` 复跑：**Backend CI `48268112115` 13/13 全绿**；imboy Quality Gate `48268122148`、Security Scan `48268131650`、API Contract Gate `48268139776`、SBOM `48268148788` 全部 success。
- 3 个原失败在远程复跑中全部消失；未删除断言或放宽门禁。
- 不计 PASS：DCO check（分支 dispatch 下 skipped）、OpenAPI breaking check（无 PR base 时 skipped）；提交均带 sign-off。
- Flutter：`imboyapp` run `48263336080` @ `eb8e0701c` **completed success**：29 success / 2 skipped（DCO、Governance assurance 条件跳过）/ 0 failure，含 Build APK、Build iOS、Linux×6、Web×4、macOS×6 与全部 quality/contract gates；B 两侧均闭合为 YES。

### C. 数据库 Migration 是否具备生产执行条件？

**CONDITIONAL / NOT YET（机制验证通过，生产条件未闭环）。**

- 已验证：320 单文件单事务、up→down→up 成功（空表 43/30/22ms）；锁冲突 5.0s 快速失败（55P03）、schema 回滚、ledger dirty、`force(319)+up` 恢复；结构断言全过。
- 已确认：迁移对 `organization_member` 与 `enterprise_directory_membership_source` 取 ACCESS EXCLUSIVE 并持有到 COMMIT；**不是 Online DDL**。
- 未验证：生产真实行数/索引膨胀/长事务分布；合成 1M 行仅代理（CHECK ~53/41ms、回填 549ms、持锁 ≈0.65s）。
- 未决策：生产规模超阈值时是否改写 320（NOT VALID + 分批回填 + VALIDATE）或接受更长窗口；迁移前备份/恢复演练未做（未触碰生产）。
- 结论：**不能批准直接对生产执行 320**；需属主决策 + 生产只读规模采集 + 备份演练。

### D. 安全残余风险是否可接受？

**ACCEPTED WITH CONDITIONS（属主已拍板；通知/补偿实现与监控为条件）。**

属主决策（2026-12-09）：
- **SEC-10**：保留 `user_id`；需每来源配额/异常告警 + 合同/隐私告知。
- **SEC-10b**：保持静默消费 + 登录后通知；notice/APP 弹窗列入 P10。
- **SEC-13**：A + 通知 + 特权补偿；映射保持自动，存量账号 admin 加通知/审计/可选本地确认（默认关闭 C），见 DECISIONS RR-D08。
- **SEC-R1 / P02**：选 A（到期不自动撤 admin）；需定期复核 SOP。
- **SEC-11**：迁移选 A（维护窗口直接跑 320），仍需生产规模/备份演练。

可接受/低风险（需监控或后续任务）：
- SEC-12 多组织寻址（Low，按架构接受）；
- SEC-R2/R3/R4/R5/R6/R7/R8（Low，见 P03）。

### E. 是否需要属主决策？

**YES（8 项已全部拍板；SEC-13 已选 A+补偿；push 已授权并完成）。** 见 §3 与 DECISIONS RR-D07。

### F. 是否可以进入广州客户 UAT？

**CONDITIONAL（IMBoy 侧已就绪；OA 侧硬前提未确认，当前尚未开始）。**

- IMBoy 侧：E2E 16 步、INT-57/角色/幂等/绑定/目录读/迁移演练均有本地证据；P05 联调清单与 P06 24 项 UAT 矩阵已交付。
- OA 侧：external_user_id 稳定性、source_version 单调、离职/复职/换号事件、HMAC 能力、重试/幂等均**未书面确认**。
- 因此：可以开始联调准备（环境、合成数据、时间窗），**不能在硬前提未闭环前进入真实客户数据 UAT**。

### G. 是否可以生产投产？

**NO。**

阻断项（全部关闭才可投产）：
1. ~~远程 CI 全绿~~（已闭合：后端 `48268112115` 13/13；Flutter `48263336080` 29 success / 0 failure）；
2. 迁移生产规模验证 + 窗口/改写决策 + 备份恢复演练；
3. 广州 OA 联调 PASS + 真实数据验证 + 真实短信验证；
4. SEC-10/10b/13、P02 过期策略的属主决策已给出；SEC-10b 通知、存量 admin 补偿/可选 C、INT-02 监控日志已实现（P10），仅剩部署侧监控告警规则配置；
5. 跨仓 X-01 已实现、X-02 已放开（Web 当前无手机验证码入口，实际不可达）；仍需真机/真实短信验收；
6. 生产部署批准与回滚演练（本 RUN 未获批准）。

---

## 2. 七层交付口径（禁止混淆）

| 层 | 状态 | 证据/说明 |
|---|---|---|
| 1. 代码实现 | **DONE** | OA 代码/迁移 320/INT-57 在 main；本 RUN 修复 2 笔本地提交 |
| 2. 本地自动化测试 | **PASS** | 本 RUN 96 个聚焦用例；既有 175 项全集证据保留 |
| 3. GitHub CI | **PASS** | `0ce4ff56c`：Backend CI 13/13 + Quality/Security/Contract/SBOM 全绿；`eb8e0701c`：Flutter CI 29 success / 2 条件 skipped / 0 failure（含 Build iOS 与 macOS 全腿） |
| 4. Migration 生产规模验证 | **NOT VERIFIED** | 仅空表 + 合成 1M 行代理；生产行数未知 |
| 5. 跨端联调 | **NOT TESTED** | P07 仅静态审查；未真机/未 Web 会话 |
| 6. 客户 OA UAT | **NOT TESTED** | P06 24 项全部 NOT_TESTED；未接真实 OA |
| 7. 真实短信/生产部署批准 | **NOT TESTED / NOT APPROVED** | 未发真实短信、未部署生产 |

---

## 3. 需属主决策清单

| ID | 决策 | 选项 | 建议 | 影响 |
|---|---|---|---|---|
| RR-DEC-01 | SEC-10 `link_required.user_id` | A 去掉 user_id / B 不透明 ticket / C 保留+严配额 | **A 或 B** | API 合同/客户兼容 |
| RR-DEC-02 | SEC-10b 静默入企 | 保持现状 / 登录后通知 / admin 需本地确认 | **至少通知** | 产品/合规 |
| RR-DEC-03 | SEC-13 INT-02 例外 | 书面接受 + 监控 / 收紧 | 书面接受 | 既有行为 |
| RR-DEC-04 | P02 过期撤权 | A 现状 / B 定时+懒触发 | **B** | 安全/运维 |
| RR-DEC-05 | P01 迁移路径 | 维护窗口直接跑 / 改写 320 两阶段 | 视生产规模 | 停机/风险 |
| RR-DEC-06 | X-01 裸号历史账号 | 后端回退查裸号 / 数据迁移 / 接受 | 回退查裸号 | C 态闭环 |
| RR-DEC-07 | X-02 Web 登录消费 | 允许 Web 消费 / 明确 APP-only | 允许（需 E2 复核 D-17） | 行为一致性 |
| RR-DEC-08 | CI 推送与复跑 | 授权 push 修复分支/合并 main 后复跑 | 授权后执行 | 结论 B |

---

## 4. 研发与 CI 证据（P00）

- 审计基线：`ebd4b61fb`；OA 代码锚点 `9eb06e670` 为祖先。
- 34 checks：29 success、3 failure、2 skipped（DCO/OpenAPI breaking 在 push 事件 skipped，不计 PASS）。
- 失败归属：全部本交付回归；修复 `56de2ec1e`（9 文件，尺寸/elvis）+ `cba129057`（2 文件，dialyzer）。
- 本地等价门禁：file-size ratchet PASS（router 2953、passport 1515）；elvis 0 NEW；dialyzer GREEN（188 KNOWN/0 NEW/1 GONE）；release manifest 14/14；coverage 499/58/492；flatten/aggregate up-to-date。
- 本 RUN 复跑：param 22、E2E 7、idempotency 5、role 10、binding 6、passport 10、sync 15、source read 20、directory admin 1 = **96 PASS**。
- 远程复验（push 后）：`0ce4ff56c` → Backend CI `48268112115` 13/13 success；Quality `48268122148`、Security `48268131650`、Contract `48268139776`、SBOM `48268148788` 全 success；原 3 红全部消失。

## 5. 迁移证据（P01）

- runner：erlang_migrate 0.3.4，单文件单事务，advisory lock 15s，失败留 dirty。
- 实测：up 43ms/down 30ms/re-up 22ms；锁冲突 5022ms→55P03；schema 回滚；ledger `320,true`；`force(319)+up` 25ms。
- 合成 1M 行 + 4 索引：CHECK 52.7/40.9ms、回填 549ms、COMMIT 4.2ms → 持锁 ≈0.65s。
- 结论：机制可用、非 Online；生产窗口未验证。

## 6. 安全与撤权证据（P02/P03）

- 8 类状态矩阵完成；缺口 = binding/source 过期不撤权（当前 A）。
- SEC-10/10b/11/12/13 + R1..R8 逐项定级、代码位置、处置建议。
- 未修改生产权限行为；未新增迁移/worker。

## 7. UAT 与跨仓证据（P05/P06/P07）

- P05：OA 侧 27 项问卷 + 18 项联调 + 8 项真实数据，全部四态标注；硬前提未确认。
- P06：24 项矩阵，全部 NOT_TESTED（客户 UAT），附本地等价证据映射。
- P07：静态审查；X-01 裸号历史账号、X-02 Web 不消费、X-03 无通知；运行时全部 NOT_TESTED。

---

## 8. 残余阻断与风险（按投产影响排序）

1. ~~远程 CI 3 红~~（已闭合：后端 13/13；Flutter 29/29 有效 job 绿）。
2. 迁移生产规模/窗口/备份未闭环（C=CONDITIONAL）。
3. OA 硬前提未确认 + 客户 UAT 未执行（F=CONDITIONAL，G=NO）。
4. SEC-10/10b/13 + 过期策略未获属主决策（D=NOT YET）。
5. 跨仓 X-01/X-02 未决策（可能影响 C 态闭环与 Web 体验）。
6. 真实短信、生产部署、回滚演练均未执行。

---

## 9. 下一步（建议顺序）

1. **属主审阅本报告 + 8 项决策**（§3）。
2. ~~push 修复提交并复跑 CI，闭合结论 B~~（已完成：后端 13/13 绿）。
3. 生产只读采集 `organization_member` 规模；按 P01 §10 决定迁移路径；做备份恢复演练。
4. OA 书面确认 P05 硬前提；部署 staging；执行 P06 JT-01..JT-18。
5. 关闭 SEC-10/10b/13、X-01/X-02 或书面接受；实施 P02 B（如需）。
6. 真实数据/真实短信验证；最后才进入生产投产评审。

---

## 10. 结论一句话

**研发交付已完成且本地验证通过，后端与 Flutter 远程 CI 均已全绿；但迁移生产条件未闭环、客户 UAT/真实短信未执行——因此当前不能生产投产，也不应把本报告解读为“可无风险上线”。**

---

## 附录 A · 本 RUN 交付物

`test/api/oa-zero-touch-release-readiness/`：
- `RUN_STATE.md`、`TASKS.md`、`CHECKPOINT.md`、`EVIDENCE_INDEX.md`、`DECISIONS.md`
- `CI_AUDIT.md`
- `MIGRATION_000320_DEPLOYMENT_PLAN.md`
- `ADMIN_GRANT_EXPIRY_POLICY.md`
- `SECURITY_RESIDUAL_RISKS.md`
- `OA_ZERO_TOUCH_PRODUCTION_RUNBOOK.md`
- `GUANGZHOU_OA_UAT_CHECKLIST.md`
- `OA_ZERO_TOUCH_UAT_MATRIX.md`
- `CROSS_PLATFORM_COMPATIBILITY.md`
- `RELEASE_READINESS_REPORT.md`（本文件）

## 附录 B · 本 RUN 本地提交

| 提交 | 内容 |
|---|---|
| `56de2ec1e` | CI 尺寸/elvis 回归修复（9 文件） |
| `cba129057` | dialyzer 基线门修复（2 文件） |
| `4ab1f2092` | P00 CI 审计 + RUN 台账 |
| `c96d32d5c` | P01 迁移方案 + P02 过期策略 + P03 安全残余 |
| `b73e71a10` | P04 Runbook + P05 联调清单 + P06 UAT 矩阵 + P07 跨仓 + P08 最终评审 |

> 审计阶段全部未 push、未开 PR、未合并远程 main；属主授权后分支已 push 并完成远程 CI 复验（附录 C / §1.B）。

## 附录 C · Post-P08 变更（2026-12-09）

- 提交：`1549feefd`（X-01 裸号回退）、`7c2f181ba`（X-02 Web 消费）、`3e002f4f0`（决策台账/P10 范围）、`423df532c`（锚点）、`5af9f0768`（P10 通知/存量 admin 补偿/可选 C/监控）、`4d0978947`（本节点 ETS 爆发计数）。
- Flutter：`imboyapp` 分支 `feat/oa-enterprise-notice-20261209`，`e0b8ad0bc`（登录后通知弹窗；“查看企业”跳 `/organization/picker`）、`eb8e0701c`（file-size ratchet 修复）。
- 外部变动：本地 `main` 被 pg30 任务连续推进到 `bdc1b5258`（`4e1dd8fcd` → `bdc1b5258`，均仅 `docs/engineering/pg30-status.json`）；本分支仍基于 `ebd4b61fb`，未合入、无冲突。
- 属主决策记录：`DECISIONS.md` RR-D07（8 项）与 RR-D08（SEC-13 A+通知+特权补偿实施设计）。
- X-01：`user_ds:lookup_mobile_compat/2` + `passport_logic` 接入；E2E 16 步历史裸号 + APP `+86` 登录消费 **7/7 PASS**。
- X-02：`consume_on_login` 放开 `{web_login,_}`；ROLE 套件 Web 形态消费 **10/10 PASS**。
- P10：迁移 321 + 登录投递 + pending-link 关联通知 + 存量 admin 通知/审计/可选 C（默认关闭）+ INT-02 映射监控；E2E 7/7（含通知）、ROLE 11/11（含存量 admin/可选 C）、param 22/22、identity bind 17/17、sync 15/15、idempotency 5/5、passport 10/10。
- APP：登录后通知弹窗；`flutter analyze` 零问题；真机运行时未验证。
- 回归：elvis 0 NEW；dialyzer 188 KNOWN / 0 NEW / 1 GONE；迁移门禁 PASS（630 文件/315 组）。
- 远程 CI：分支已推 **github**；后端 `0ce4ff56c` Backend CI `48268112115` 13/13 + Quality/Security/Contract/SBOM 全绿；Flutter `eb8e0701c` CI `48263336080` 29 success / 2 条件 skipped / 0 failure。
- 文档回写：`e07a88fd5` 及本轮提交（Flutter 全绿证据），均已 push github 分支。
- 仍待：部署侧监控告警规则配置、真机/真实短信验证、main 合入/推送授权、生产迁移条件（320+321）、OA UAT。

## 附录 D · Final Closeout 状态更正（2026-12-09，RUN `IMBOY-OA-ZERO-TOUCH-FINAL-CLOSEOUT`）

> 本附录是权威更正层；正文与附录 A-C 为历史审计记录，按原样保留。

### D.1 正文矛盾点逐项更正

| 正文位置 | 历史表述 | 更正后状态 |
|---|---|---|
| §1.A / 附录 C | 分支已 push、main 未合并 | **DONE**：全部 OA 成果已合入 main（10 个锚点提交 `9eb06e670`/`0ce4ff56c`/`e07a88fd5`/`40e1adbfa`/`5af9f0768`/`4d0978947`/`1549feefd`/`7c2f181ba`/`3e002f4f0`/`423df532c` 经 `git merge-base --is-ancestor` 逐一验证均为 main 祖先；`audit/oa-zero-touch-release-readiness` 分支已清理） |
| §1.B 结论 B | 分支级 workflow 复跑绿 | **PASS（main 级）**：后端 main=`9ad0c96a8` 7 workflow 全绿（Backend CI、API Contract Gate、Quality Gate、Security Scan、SBOM、Docs Site、Mirror，2026-12-09T11:00Z）；Flutter main=`eb8e0701c` 4 workflow 全绿 |
| §3 决策表 | 8 项待属主决策 | **DECIDED**：8 项已全部拍板（RR-D07，2026-12-09）——SEC-10=保留 user_id、SEC-10b=保持+通知、SEC-13=A+通知+特权补偿、P02=A、P01=A、X-01=回退裸号、X-02=允许 Web、push=已授权完成；表中「建议」列为拍板前历史记录 |
| §7 P07 | X-01/X-02/X-03 未完成 | **DONE**：X-01 裸号回退已实现（RR-D09）、X-02 Web 消费已放开（RR-D09）、X-03 通知已由 P10 实现（迁移 321 + 登录投递 + APP 弹窗，RR-D10）；真机运行时验证仍 **NOT_TESTED** |
| §8 残余阻断 #4 | 属主决策未给出 | 已闭合：决策全部给出（D=ACCEPTED WITH CONDITIONS 成立） |
| §8 残余阻断 #5 | X-01/X-02 未决策 | 已闭合：均已实现并验证落 main；跨端真机运行时仍 NOT_TESTED |
| §9 下一步 #1 | 属主审阅 8 项决策 | 已完成 |
| §10 结论一句话 | main 未合入语境 | 结论本体仍成立：迁移生产条件未闭环、客户 UAT/真实短信未执行 → **当前仍不能生产投产** |

### D.2 投产阻断项最新口径（取代 §8）

| # | 阻断项 | 当前状态 |
|---|---|---|
| 1 | GitHub CI | **PASS**（后端 main 7/7 绿 + Flutter main 4/4 绿）；⚠️ admin main 有 2 个 workflow 红（`ChannelOrdersPanel.tsx:219` TS2339，channels 车道引入，非 OA 范畴）——见 FINAL_CLOSEOUT_REPORT §P05 |
| 2 | 迁移生产规模/窗口/备份演练 | **BLOCKED_RELEASE**（未执行生产只读采集与演练） |
| 3 | OA 硬前提 + 客户 UAT + 真实短信 | **NOT_TESTED** |
| 4 | SEC-10b 通知/存量 admin 补偿/INT-02 监控 | 实现已合 main；INT-57 专项监控已补（本 RUN）；**部署侧告警规则见 `OA_ZERO_TOUCH_MONITORING.md`（配置模板，未部署）** |
| 5 | 真机/真实短信验收 | **NOT_TESTED** |
| 6 | 生产部署批准与回滚演练 | **NOT APPROVED** |

### D.3 本 RUN（Final Closeout）交付物

- `INT57_ABUSE_PROTECTION_AUDIT.md`（P02 安全审计 + 最小补强证据）
- `OA_ZERO_TOUCH_MONITORING.md`（P03 部署侧告警规则 + 配置模板）
- `MIGRATION_000320_DEPLOYMENT_PLAN.md` §12（P01 320+321 最终部署检查表）与 Runbook 校准
- `GUANGZHOU_OA_UAT_CHECKLIST.md` 联调启动清单（P04）
- `FINAL_CLOSEOUT_REPORT.md`（P06 总收口）
- 代码：`enterprise_security_monitor` INT-57 探测监控 + provision 审计分解 + 真实 HTTP+PG 回归（PARAM-023/024）
