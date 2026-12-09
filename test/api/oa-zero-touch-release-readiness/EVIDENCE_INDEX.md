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
