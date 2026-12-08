# TASKS — PLAN-INTAPI-PARAMCOV-V1 / RUN intapi-cov-20261208T1250Z

状态: PENDING / IN_PROGRESS / DONE / BLOCKED / BLOCKED_ENV / NOT_APPLICABLE
每卡验收必须附实际命令+退出码+日志路径，登记进 EVIDENCE_INDEX.md。

| ID | 阶段 | 任务 | Owner | 文件所有权 | 依赖 | 状态 | 收据 |
|---|---|---|---|---|---|---|---|
| T-00 | P00 | 恢复现场+API 全量清点（57 核实）+RUN 状态建立 | A0 | test/api/internal-api-coverage/* | — | DONE | EVD-000 |
| T-01 | P01 | A1-a 参数盘点：INT-01..14+INT-44+GI-31 | A1-a(只读) | params-a.md(45KB,16 op) | T-00 | DONE | EVD-004 |
| T-02 | P01 | A1-b 参数盘点：INT-15..32 | A1-b(只读) | params-b.md(327 行,18 op) | T-00 | DONE | EVD-004 |
| T-03 | P01 | A1-c 参数盘点：INT-33..56 | A1-c(只读) | params-c.md(441 行,24 op) | T-00 | DONE | EVD-004 |
| T-04 | P01 | A1-d 既有测试覆盖基线审计 | A1-d(只读) | COVERAGE_BASELINE 草稿 | T-00 | DONE | EVD-002 |
| T-05 | P02 | 汇编 INVENTORY/ENDPOINT_MATRIX/PARAMETER_MATRIX/CONTRACT_DRIFT/CASE_CATALOG.tsv | A0 | internal-api-coverage/* | T-01..04 | DONE(第一批；CASE_CATALOG 随各测试卡增量) | EVD-004/005 |
| T-06 | P03 | 测试基架复用核验：worktree 构建+intbe02 基架真跑+scratch PG 供给确认 | A0 | —（只运行+夹具修复 enterprise_internal_pg_tests.erl） | T-00 | DONE | EVD-001 |
| T-06b | P03 | intbe02 基架全链验证（IMBOYENV=test + wiring 套件真跑） | A0 | —（只运行） | T-06 | DONE | EVD-003 |
| T-07 | P04 | INT-01..14 参数级测试补齐 | A0（串行写入） | test/api/enterprise_*_param_http_tests.erl（9 新文件） | T-05,T-06 | DONE（INT-01..14=151 例全 EXECUTED_PASS；EVD-008..016 九卡；IDEFC-005 CONFIRMED 顺带产出） | EVD-008..016 |
| T-08 | P05 | INT-15..23 补齐 | A0 | 同上（b 组文件） | T-07 模式 | DONE（INT-15/16=EVD-017 15 绿；INT-17/18/19=EVD-018 21 绿；INT-20/21=EVD-019 21 绿；INT-22/23=EVD-020 26 绿；合计 83 例） | EVD-017 |
| T-09 | P06 | INT-24..32 补齐 | A0 | 同上（c 组） | T-07 模式 | IN_PROGRESS（INT-24/25=EVD-021 11 绿；INT-26/27=EVD-022 14 绿；INT-28/29=EVD-023 14 绿；余 INT-30..32） | EVD-021 |
| T-10 | P07 | INT-33..42 补齐 | A0 | 同上（d 组） | T-07 模式 | DONE（INT-33..42 全收口：INT-33/34=EVD-025 13 绿、INT-35/36=EVD-026 19 绿、INT-37..39=EVD-027 23 绿、INT-40..42=EVD-028 21 绿；合计 76 例） | EVD-025 |
| T-11 | P08 | INT-43..50 补齐 | A0 | 同上（e 组） | T-07 模式 | IN_PROGRESS | EVD-029 |
| T-12 | P09 | INT-51..56+GI-31 补齐 | A0 | 同上（f 组） | T-07 模式 | DONE（GI-31=EVD-005 21 绿；INT-51..55=EVD-006 25 绿含 INT-54 正例回放 T-12b2；INT-56=EVD-007 7 绿） | EVD-005 |
| T-13 | P10 | 全量安全/幂等/并发/DB 副作用专项（HMAC 矩阵、nonce 重放、org 隔离、IDOR） | A0 | test/api/intapi_security_*.erl | T-07..12 | PENDING | — |
| T-14 | P11 | 参数覆盖率门禁（扩展 check_rest_contract_coverage.sh 或新增 internal 台账接入既有门） | A0 | scripts/checks/contracts/*（最小侵入） | T-07..12 | PENDING | — |
| T-15 | P12 | A4 独立审查（虚假 PASS/漏参数/漏 DB 断言）+ 最终验收报告 | A0+A4(只读) | FINAL_REPORT.md | T-14 | PENDING | — |

## DAG 关键约束

- T-01..04 可并行（只读）。
- T-05 必须等全部盘点返回；T-06 可与 T-05 并行（独立环境验证）。
- T-07..12 串行写入（单写入者纪律），但每组 API 的测试模式在 T-07 固化后可加速复制。
- T-14 门禁必须在 T-07..12 全部 EXECUTED_PASS 后接入，避免中途卡死后续组。
- 任一组 BLOCKED 不阻塞其他组；连续两轮无新证据 → 标 BLOCKED 并继续独立任务。

## 禁止事项 reminders（全文见任务书 §十一）

不迁就测试改业务行为；不改 OpenAPI 合同；不新增迁移；不降既有断言；不伪造 PASS；
不自动 push/PR/合并；不覆盖他人 WIP；CONTRACT_DRIFT/IMPLEMENTATION_DEFECT 只记录不擅修。
