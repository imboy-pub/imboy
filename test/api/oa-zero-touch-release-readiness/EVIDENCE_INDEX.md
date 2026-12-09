# EVIDENCE_INDEX — IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS

> 本 RUN 的独立证据台账。P00 证据均可在本地复跑；不含真实客户数据/密钥/手机号。

| ID | 类型 | 内容 | 采集方式/位置 | 关联 |
|---|---|---|---|---|
| EVD-RR-001 | 现场 | 三远端 main 一致 + `9eb06e670` 祖先 | `git fetch` / `git merge-base --is-ancestor` | P00 / CI_AUDIT §1 |
| EVD-RR-002 | CI 快照 | `ebd4b61fb` 34 个 check-runs 全量状态 | GitHub check-runs API（`/tmp/oa-ci-checks.json`，内容见 CI_AUDIT §2） | P00 |
| EVD-RR-003 | CI 失败 | Architecture gates 原始错误（2954→2957；1515→1535） | job `148105461297` 日志 | P00 §3.1 |
| EVD-RR-004 | CI 失败 | elvis `NEW=16`（7 文件逐规则） | job `148105461166` 日志 + `.qa/classify.sh` | P00 §3.2 |
| EVD-RR-005 | CI 失败 | dialyzer `NEW=4`（provision_logic ×3、source_person_repo ×1） | job `148111868152` 日志 | P00 §3.3 |
| EVD-RR-006 | 修复 | `56de2ec1e` + `cba129057`（DCO sign-off） | `git log --format='%H %s'` | P00 §4 |
| EVD-RR-007 | 本地门禁 | ratchet PASS / elvis 0 NEW / dialyzer GREEN / 4 合同门 / 96 tests | 命令与结果见 CI_AUDIT §5 | P00 §5 |
| EVD-RR-008 | 迁移语义 | erlang_migrate 0.3.4 单文件单事务、advisory lock 15s、dirty 语义 | `src/erlang_migrate_pg.erl` / `erlang_migrate.erl` 只读审读 | P01 §2 |
| EVD-RR-009 | 迁移演练 | 空表 up 43ms/down 30ms/re-up 22ms；锁冲突 5022ms→55P03；dirty `320,true`；force(319)+up 25ms | 一次性 marker 库 + 临时 eunit 演练（已删除），输出见 P01 §4.1-4.2 | P01 §4 |
| EVD-RR-010 | 合成规模 | 100k/1M 行 + 4 索引：CHECK 5.0/4.7ms、53/41ms；回填 53/549ms；持锁 ≈66ms/0.65s | scratch 表 `\timing`（临时库已 DROP） | P01 §4.3 |
| EVD-RR-011 | 撤权策略 | 8 类状态矩阵 + A/B 对比 + 方案 B 设计 | 代码只读：`enterprise_internal_access_repo`、`enterprise_integration_binding_logic`、`organization_member_role_repo` | P02 |
| EVD-RR-012 | 安全残余 | SEC-10/10b/11/12/13 + R1..R8 逐项定级与处置 | 代码只读 + 既有测试（PARAM/ROLE/E2E/identity bind） | P03 |
| EVD-RR-013 | Runbook | 20 项生产部署/升级操作手册（合成数据） | `enterprise_internal_signature.erl`、binding 生命周期、E2E 自举 | P04 |
| EVD-RR-014 | 联调清单 | 27 OA 问卷 + 18 联调 + 8 真实数据，四态 | 代码/合同 + OA 待确认 | P05 |
| EVD-RR-015 | UAT 矩阵 | 24 项，前置/步骤/预期/DB/审计/责任方 | 全部 NOT_TESTED；本地证据映射 | P06 |
| EVD-RR-016 | 跨仓 | Flutter/Web/Admin 静态审查；X-01/X-02/X-03 | `login_page.dart`、`passport_logic`、`OwnerClaimPanel` | P07 |
| EVD-RR-017 | 最终评审 | A-G 七项结论 + 七层口径 + 8 项决策 | 汇总 P00-P07 | P08 |
| EVD-RR-018 | X-01 | 历史裸号 + APP `+86` 登录回退并消费配对 | E2E 16 步 7/7（`enterprise_oa_zero_touch_e2e_http_tests`） | Post-P08 |
| EVD-RR-019 | X-02 | Web 形态 `consume_on_login` 消费 pending-link | ROLE-07b（`enterprise_oa_role_source_pg_tests` 10/10） | Post-P08 |
| EVD-RR-020 | 属主决策 | 8 项决策 + SEC-13 A+通知+补偿设计 | `DECISIONS.md` RR-D07..D09 | Post-P08 |
| EVD-RR-021 | P10 通知 | 迁移 321 + 登录投递 `enterprise_notices` + 关联通知 | E2E 7/7（含 `enterprise_linked` 断言） | P10 |
| EVD-RR-022 | 存量 admin 补偿 | 存量账号 admin 通知/审计 + 可选 C 拦截 | ROLE-11（ROLE 11/11） | P10 |
| EVD-RR-023 | APP 通知 | 登录后弹窗 + 查看企业路由 | `imboyapp` `feat/oa-enterprise-notice-20261209` `eb8e0701c`；`flutter analyze` 零问题；CI run `48263336080` **completed success**（29 success / 2 skipped / 0 failure） | P10 |
| EVD-RR-024 | 远程 CI | 双仓分支远程复跑：后端 `0ce4ff56c` Backend CI **13/13 绿** + Quality/Security/API Contract/SBOM 全绿；Flutter `eb8e0701c` CI **29 success / 2 条件 skipped / 0 failure**（含 Build iOS、Linux/Web/macOS 全腿） | GitHub run `48268112115` / `48268122148` / `48268131650` / `48268139776` / `48268148788`；`48263336080` | P00 §7 / 结论 B |

## 复跑命令（P00）

```bash
cd /private/tmp/imboy-oa-release-readiness
python3 scripts/checks/file_size_ratchet.py --base-ref 4f591dc85
elvis rock   # 与 .qa/elvis-baseline.tsv 对比
make dialyze-check
python3 scripts/release/validation/check_enterprise_release_manifest.py
python3 scripts/checks/check_intapi_param_coverage.py
python3 api/flatten_internal.py --check
python3 api/gen_aggregate.py --check
IMBOYENV=test INTBE02_INTTEST_PG_HOST=127.0.0.1 INTBE02_INTTEST_PG_PORT=15432 \
INTBE02_INTTEST_PG_USER=sandbox INTBE02_INTTEST_PG_PASSWORD=*** \
make eunit t=enterprise_directory_provision_param_http_tests
```

## 说明

- CI job 日志为 GitHub 临时产物；本台账只记录可核对的 job id、命令和关键行，不复制大段日志。
- 证据不含任何 Access Key、HMAC Secret、短信验证码、真实手机号或客户数据。
