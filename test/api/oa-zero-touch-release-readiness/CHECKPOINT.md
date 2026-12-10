# CHECKPOINT — IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS

## CP-RR-00 · P00 完成（本地）

- 时间：2026-12-09（UTC+8）
- 基线：`ebd4b61fb`（三方远端一致；`9eb06e670` 为祖先）
- 现场：独立 worktree `/private/tmp/imboy-oa-release-readiness`，分支 `audit/oa-zero-touch-release-readiness`
- CI 快照：34 checks = 29 success / 3 failure / 2 skipped
  - failure：Architecture gates、Erlang lint (elvis)、Dialyzer baseline
  - skipped：DCO check、OpenAPI breaking change（push 事件；不计 PASS）
- 归属判定：3 红均为本次 OA 交付回归（尺寸增长、16 条 elvis NEW、4 条 dialyzer NEW）
- 修复：
  - `56de2ec1e` 9 文件（尺寸/elvis）
  - `cba129057` 2 文件（dialyzer）
  - 未 push；未改任何基线/门禁
- 本地验证：
  - file size ratchet PASS（router 2953 ≤ 2954；passport 1515 = 1515）
  - elvis 0 NEW
  - dialyzer GREEN（188 KNOWN / 0 NEW / 1 GONE）
  - release manifest 14/14、coverage 499/58/492、flatten/aggregate up-to-date
  - 9 套件 96 tests PASS
- 遗留：远程 CI 复验需 push（当前纪律禁止）；已记入 `CI_AUDIT.md` §6

## CP-RR-01 · P01 完成

- runner：erlang_migrate 0.3.4；单文件单事务；advisory lock 15s；fail 留 dirty
- 空表：up 43ms / down 30ms / re-up 22ms；列/表/索引/约束断言全过
- 锁冲突：5022ms → 55P03；schema 回滚、ledger `320,true`；`force(319)+up` 25ms 恢复
- 合成 1M 行 + 4 索引：CHECK 52.7/40.9ms、回填 549ms、COMMIT 4.2ms（持锁 ≈0.65s）
- 生产规模：**未验证**（未连接生产库；不虚构耗时）
- 迁移期间 ACCESS EXCLUSIVE 锁 `organization_member` + `enterprise_directory_membership_source` 至 COMMIT

## CP-RR-02 · P02/P03 完成

- P02：8 类状态矩阵完成；缺口 = binding/source 过期不撤权；推荐方案 B（定时幂等 `revoke_source_tx` + 懒触发），需属主拍板；未改生产行为
- P03：SEC-10（user_id + 全局手机号 oracle）、SEC-10b（登录静默入企）、SEC-11（迁移锁窗）、SEC-12（多组织寻址，Low）、SEC-13（INT-02 既有例外）+ SEC-R1..R8
- 重大待决：SEC-10/10b、SEC-13、SEC-R1、SEC-11 的 A/B

## CP-RR-03 · P04-P08 完成（RUN 收口）

- P04：Runbook 20 项（自举路径 A/B、HMAC canonical、INT-43/45-47/57、撤回滚）
- P05：27 项 OA 问卷 + 18 项联调 + 8 项真实数据，四态标注；硬前提未确认
- P06：24 项 UAT，全部 NOT_TESTED；附本地等价证据映射
- P07：静态审查；新发现 X-01 裸号历史账号、X-02 Web 不消费、X-03 无通知
- P08：A=YES(本地)、B=NO、C=CONDITIONAL、D=NOT YET、E=YES、F=CONDITIONAL、G=NO
- 本 RUN 结束：审计/方案交付完成，不投产、不 push、不合并远程 main

## 最终状态

- 分支 `audit/oa-zero-touch-release-readiness`；本地提交：2 代码修复 + P00..P08 文档
- 远程 main 仍 `ebd4b61fb`；本地 main 被他任务连续推进到 `bdc1b5258`（4e1dd8fcd → bdc1b5258，均仅 pg30 docs，非本 RUN 动作）
- 待属主 8 项决策（见 RELEASE_READINESS_REPORT §3）

## CP-RR-04 · 属主决策 + X-01/X-02（Post-P08）

- 属主决策：SEC-10 保留 user_id；SEC-10b 保持+通知；SEC-13 A+通知+特权补偿；P02 A；P01 A；X-01 回退裸号；X-02 允许 Web；push 待授权（DECISIONS RR-D07）
- X-01：`user_ds:lookup_mobile_compat/2` + passport 接入；E2E 历史裸号 + APP `+86` 登录消费 7/7
- X-02：`consume_on_login` 放开 web；ROLE 套件新增 Web 消费断言 10/10
- 回归：param 22/22、web 36/36、passport 10/10；elvis 0 NEW；dialyzer 188/0/1
- P10 已实现：`5af9f0768`（迁移 321 notice + 登录投递 + 关联/admin 通知 + 可选 C + 监控日志）；Flutter `e0b8ad0bc`（登录后弹窗，analyze 零问题，真机未验证）
- 回归：E2E 7/7、ROLE 11/11、param 22/22、identity bind 17/17、sync 15/15、idempotency 5/5、passport 10/10；elvis 0 NEW；dialyzer 188/0/1；迁移门禁 PASS
- 待完成：部署侧监控告警规则、真机/真实短信、push 授权 + 远程 CI、生产迁移 320+321、OA UAT

## CP-RR-05 · push + 远程 CI 复验（Post-P08，属主授权后）

- 属主授权：`授权 push`（仅分支；未授权 PR/合并远程 main）
- 分支推送：`audit/oa-zero-touch-release-readiness` tip `0ce4ff56c` → `e07a88fd5`（**github**，CI 权威远端；gitee/gitcode 未推）
- 远程复验（`workflow_dispatch`，因 push 工作流只在 main/dev 触发）：
  - Backend CI `48268112115`：**13/13 success**（Compile 27.3/28/29、Debian EUnit、Dialyzer 0 NEW、E2EE、Quick Reply、Moment、Xref、部署配置、P5 manifest）
  - imboy Quality Gate `48268122148`、Security Scan `48268131650`、API Contract Gate `48268139776`、SBOM `48268148788`：全部 success
  - 审计基线 3 红（Architecture/elvis/dialyzer）在 tip 全部消失；未改基线/门禁/断言
  - DCO 与 OpenAPI breaking 在分支 dispatch 下 skipped，不计 PASS
- Flutter：`imboyapp` 分支 `feat/oa-enterprise-notice-20261209` tip `eb8e0701c` 已 push；run `48263336080` **completed success**（29 success / 2 skipped / 0 failure，含 Build iOS 与 macOS 全腿）
- 结论 B 更新：**YES（后端 13/13；Flutter 29/29 有效 job 绿）**
- 文档回写提交：`e07a88fd5`（后端证据）+ 本轮（Flutter 全绿证据），已 push github 分支
- 未执行：main 合并、PR、远程 main 推送（仍需属主单独授权）

## CP-RR-06 · Final Closeout（RUN `IMBOY-OA-ZERO-TOUCH-FINAL-CLOSEOUT`，2026-12-09）

- main 合入核验：OA 全部锚点提交（10 个，见 RELEASE_READINESS_REPORT 附录 D.1）
  经 `git merge-base --is-ancestor` 验证均为 main 祖先；后端 main=`9ad0c96a8`
  （= github/gitee/gitcode 三方一致）；Flutter main=`eb8e0701c`（= github/main）；
  `audit/oa-zero-touch-release-readiness` 分支已清理。
- main CI（2026-12-09T11:00Z 实查）：后端 7 workflow 全绿；Flutter 4 workflow 全绿；
  admin main=`3378601f1` 有 2 workflow 红（`ChannelOrdersPanel.tsx:219` TS2339，
  channels 车道引入，非 OA 范畴）。
- 【状态更正 2026-12-10】该 TS2339 已按属主裁决一行修复（`e.currentTarget.value`），
  PR #198 全绿（16/16，CLEAN+MERGEABLE）；本 RUN 分支 PR #248 亦全绿
  （36 pass / 0 fail / 1 skipped，含首轮红的 Dialyzer 门已修绿）。push/PR
  已按属主授权执行；**合并未执行**。
- P00 文档一致性：RELEASE_READINESS_REPORT 附录 D 状态更正层 + 本检查点 +
  RUN_STATE/TASKS/DECISIONS 收口记录。
- P01：Runbook/迁移方案 321 校准（后置校验 321,false、执行序列含 321、
  §12 最终部署检查表）。
- P02：INT-57 探测保护审计（`INT57_ABUSE_PROTECTION_AUDIT.md`）+ 最小补强：
  `enterprise_security_monitor:provision_outcomes/5`（ETS 爆发 + metric 计数器）、
  provision 审计 detail 结局分解；真实 HTTP+PG 回归 PARAM-023/024；
  限流策略未改动（多节点语义已在审计文档如实记录）。
- P03：6 个 Prometheus 计数器接线 + `deploy/prometheus/rules/imboy-alerts.yml`
  新增企业安全规则组 + `OA_ZERO_TOUCH_MONITORING.md`（模板；未部署生产）。
- P04/P05/P06：UAT 联调启动清单、跨仓核对、`FINAL_CLOSEOUT_REPORT.md`。
- 纪律：单写者 worktree（`.worktrees/imboy-oa-final-closeout`，分支
  `docs/oa-zero-touch-final-closeout`）；未 push/未 PR/未合并 main/未触碰生产。
