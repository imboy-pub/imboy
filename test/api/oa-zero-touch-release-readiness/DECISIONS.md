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
- P08 结论：A=YES（本地研发）、B=NO（远程 CI 3 红未复跑）、C=CONDITIONAL、D=NOT YET、E=YES（8 项决策）、F=CONDITIONAL、G=**NO**。
- 影响：任何「可上线」解读均超出本 RUN 证据；后续须按 P08 §9 顺序关闭阻断项。
