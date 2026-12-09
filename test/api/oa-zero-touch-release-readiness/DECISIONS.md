# DECISIONS — IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS

> 本文件只记录本 RUN（投产评审）新增的决策；V2.1 功能冻结决策见
> `test/api/oa-zero-touch/DECISIONS.md`，本 RUN 不修改、不重开。

## RR-D01 · 审计基线与隔离

- 决策：以 `ebd4b61fb`（三方远端一致）为审计基线；在 `/private/tmp/imboy-oa-release-readiness` + 分支 `audit/oa-zero-touch-release-readiness` 独立执行；不接管其他任务 worktree/分支。
- 理由：可复现、可回滚、与其他任务隔离。
- 影响：本轮所有修复提交只在本地分支，不 push/PR/合并远程 main。

## RR-D02 · CI 失败按「本交付回归」修复，不放宽门禁

- 决策：Architecture/file-size、elvis、dialyzer 三个失败全部定性为本交付回归；只改代码，不改 `.qa/elvis-baseline.tsv`、`dialyzer.baseline`、`file_size_ratchet` 阈值或删除断言。
- 理由：任务书明确禁止通过放宽门禁提前宣告完成；三处失败均能用本次交付的 diff 解释。
- 影响：修复提交 `56de2ec1e`、`cba129057`；若后续发现无法等价修复，再回到属主决策，而不是调基线。

## RR-D03 · D-17 登录消费的去穿透等价性

- 决策：`passport_logic` 不再把 `Type` 穿透 5 层函数；改为认证结果返回处调用 `enterprise_directory_pending_link_logic:consume_on_login/3`。
- 等价条件：仅 `<<"mobile">>` + 非 `{web_login,_}` + `{ok,_}` 才消费；按 `uid` 调既有 `consume_for_user/1`；返回原 `Result`；内部 `try/catch` 全包，失败不阻塞登录。
- 证据：E2E-07 16 步旅程（含 C 态配对消费）7/7；param 22/22；role 10/10；passport_handler 10/10。
- 影响：文件回到 1515 行（= 基线），行为与冻结的 D-17 语义一致。

## RR-D04 · 远程 CI 复验待 push 窗口

- 决策：修复提交不 push；`CI_AUDIT.md` 明确记录「审计基线 3 红、修复树本地全绿、远程复跑无证据」。
- 理由：任务书禁止自动 push；不能把本地通过写成 GitHub CI 通过。
- 影响：P08 的结论 B（GitHub CI 是否全部通过）必须如实给 NO/条件性结论。

## RR-D05 · 文档与证据边界

- 决策：所有文档集中在 `test/api/oa-zero-touch-release-readiness/`；示例只使用合成数据；不含 Access Key/HMAC Secret/验证码/真实手机号/客户 PII。
- 影响：P04/P05/P06 的示例字段与编号均为合成占位。

## RR-D06 · RUN 终态：交付审计，不批准投产

- 决策：本 RUN 只交付审计/方案/演练准备，**不** push、不合并远程 main、不部署生产、不执行生产迁移、不接真实客户 OA、不发真实短信。
- P08 结论（2026-12-09 审计当时）：A=YES（本地研发）、B=NO（远程 CI 3 红未复跑）、C=CONDITIONAL、D=NOT YET、E=YES（8 项决策）、F=CONDITIONAL、G=**NO**。
  - 后续更新（RR-D07/CP-RR-05）：B 已更新为**后端 YES（run `48268112115` 13/13）；Flutter PENDING（run `48263336080` 收口中）**；D 在属主拍板后为 ACCEPTED WITH CONDITIONS。
- 影响：任何「可上线」解读均超出本 RUN 证据；后续须按 P08 §9 顺序关闭阻断项。

## RR-D07 · 属主决策记录（2026-12-09）

| ID | 决策 |
|---|---|
| RR-DEC-01 SEC-10 | **继续返回 IMBoy `user_id`**（保留现合同）；残余探测风险由限流/监控承担 |
| RR-DEC-02 SEC-10b | **保持静默消费 + 登录后通知**（通知文字/查看/退出企业待实现） |
| RR-DEC-03 SEC-13 | **A + 通知 + 特权补偿**（映射保持自动；存量账号 admin 加通知/审计/可选本地确认） |
| RR-DEC-04 P02 | **A 保持现状**（到期不自动撤 admin）；需配套定期复核 SOP |
| RR-DEC-05 P01 | **A 维护窗口直接跑 320**；仍需生产规模采集 + 备份恢复演练 |
| RR-DEC-06 X-01 | **后端回退查裸号**（已实现，见 RR-D09） |
| RR-DEC-07 X-02 | **允许 Web 消费**（后端已放开；Web 当前无手机验证码入口，实际不可达） |
| RR-DEC-08 CI push | **已执行（2026-12-09，属主授权 push）**：后端分支 tip `0ce4ff56c`/`e07a88fd5` 已推 **github**（CI 权威远端；gitee/gitcode 未推）；Backend CI `48268112115` 13/13 绿；Flutter `eb8e0701c` run `48263336080` 29 success / 0 failure；未开 PR、未合并/推送 main |

## RR-D08 · SEC-13 A+通知+特权补偿实施设计（已实现：`5af9f0768`、`322d3fdaf`、`0ce4ff56c`；Flutter `eb8e0701c`）

- **映射层**：INT-02 保持 A（已实现行为不变）；不新增本人确认。
- **通知层（SEC-10b）**：
  - 新增 notice 存储（建议 321：`enterprise_user_notice(id,user_id,organization_id,kind,title,body,created_at,seen_at)` + `(user_id) WHERE seen_at IS NULL` 索引）；
  - 触发：pending-link 消费成功、存量账号被 OA 授予 admin；
  - 投递：登录成功后由 `passport_handler:login_success_response` 读取未读 notice（独立短事务、失败不阻塞登录），登录响应加 `enterprise_notices`（additive）；
  - APP：登录后弹提示“你已通过 X 企业关联”，提供“查看企业/退出企业”；
  - Web：当前无手机验证码入口，暂不实现 UI。
- **特权补偿**：
  - 判定“存量账号”：`user.source <> 'directory_provision'`；
  - OA 给存量账号授 admin 时：写审计 `directory.existing_account_admin_granted`，给本人/组织 Owner 各写一条 notice，并打 `enterprise_security_alert` 日志；
  - 可选策略 C：配置 `enterprise_existing_account_admin_requires_approval`（默认 false）；开启时跳过自动 admin、写 Owner notice/审计，等本地授权；
  - 默认不全量开启 C（保留“OA 管理员自动 admin”冻结卖点）。
- **监控**：结构化日志 `enterprise_security_alert`：
  - 同一 OA 短时间大量 INT-02 映射；
  - 存量账号 admin 提权；
  - 映射后 10 分钟内立即提权；
  由部署侧 Loki/Prometheus 规则告警（本仓只产生事件）。
- **合同/告知**：客户合同与员工告知写明“企业通过 OA 同步身份与角色；员工可在 APP 查看关联企业”。

## RR-D09 · X-01/X-02 已实施（2026-12-09）

- X-01：`user_ds:lookup_mobile_compat/2`；`find_user_by_type(mobile)` 在精确未命中时回退 `+86`/裸号另一形态。E2E 16 步把历史账号改为裸号存储，APP `+86` 登录成功并消费配对（7/7 PASS）。
- X-02：`consume_on_login` 移除 `{web_login,_}` 跳过；角色套件新增 Web 形态消费断言（10/10 PASS）。
- 限制：Web 当前 `web_login_page` 无手机验证码入口（ARCHITECTURE 已记），X-02 为一致性/未来兼容，实际 Web 用户仍需 APP 完成 C 态关联。

## RR-D10 · P10 已实施（SEC-10b / SEC-13 补偿）

- 迁移 321：`enterprise_user_notice`（per-user 通知，未读索引）。
- 后端：pending-link 消费写 `enterprise_linked`；登录成功由 `passport_handler` 投递 `enterprise_notices`（独立短事务、失败不阻塞登录）；存量账号（`user.source != 'directory_provision'`）被 OA 授 admin 时写本人/Owner 通知 + 审计 + `enterprise_security_alert`；可选 C（`enterprise_existing_account_admin_requires_approval` 默认 false）改为本地确认；INT-02 映射爆发/映射后提权监控日志（爆发计数为本节点 ETS，5 分钟窗口，阈值 `enterprise_int02_burst_threshold` 默认 50）。
- APP：`imboyapp` 分支 `feat/oa-enterprise-notice-20261209`（`e0b8ad0bc`）登录后弹窗，服务端 title/body，“查看企业”跳 `/organization/picker`；`flutter analyze` 零问题；**真机运行时未验证**。
- 验证：E2E 7/7（含通知投递）、ROLE 11/11（含存量 admin 通知/可选 C）、param 22/22、identity bind 17/17、sync 15/15、idempotency 5/5、passport 10/10；elvis 0 NEW；dialyzer 188/0/1；迁移门禁 PASS（630 文件/315 组）。
- 仍待：monitoring 告警规则需部署侧配置；真机/真实短信验证；push 授权与 CI 复跑。
- 【状态更正 2026-12-09】上列「仍待」中 push 授权与 CI 复跑已完成并随 main 合入
  （main=`9ad0c96a8` 三方一致，CI 全绿）；monitoring 告警规则已产出配置与模板
  （`OA_ZERO_TOUCH_MONITORING.md`），实际部署生产仍未执行；真机/真实短信仍未验证。

## RR-D11 · Final Closeout 收口决策（2026-12-09，RUN `IMBOY-OA-ZERO-TOUCH-FINAL-CLOSEOUT`）

| ID | 决策 | 理由 |
|---|---|---|
| RR-D11-01 | INT-57 监控补强采用「既有 ETS 爆发表 + elib_metric 计数器 + 结构化日志」形态（`provision_outcomes/5`），不新增任何监控基础设施 | 复用 int02 同款模式；部署侧 Loki/Prometheus 均可消费；零合同变化 |
| RR-D11-02 | 不修改 INT-57 限流数值与策略（`internal_write` 桶保持现状） | 任务书禁止在误报/误封/分布式一致性评估完成前改限流；现状为 fail-closed 每 (system,org) 每分钟桶，多节点语义已在审计文档如实记录，留运维评估 |
| RR-D11-03 | `link_required`/`mobile_ambiguous` 单独统计落在两处：审计 detail 结局分解（持久追溯）+ 5 分钟 ETS 爆发计数（实时告警） | 满足 SEC-10 属主决策「每来源配额、异常告警」中监控半边 |
| RR-D11-04 | 阈值默认 50/5 分钟/每 (source,org)，env `enterprise_int57_probe_threshold` 可调；与 int02 同族默认值 | 首选防漏报方向；误报调参交给运维（阈值型监控不拦截业务） |
| RR-D11-05 | admin main 的 2 个 CI 红门（TS2339）不在本 RUN 修复 | 任务边界「不为完成审计而修改无关客户端代码」；channels 车道引入，移交属主裁决 |
| RR-D11-06 | 文档更正采用「附录/追加层」，不改写历史审计记录正文 | 任务书要求 |
