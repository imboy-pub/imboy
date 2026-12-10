# CI_AUDIT — IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS / P00

- RUN：`IMBOY-OA-ZERO-TOUCH-RELEASE-READINESS`
- 审计时间（UTC+8）：2026-12-09
- 仓库：`/Users/leeyi/project/imboy.pub/imboy`
- 审计基线：`ebd4b61fbfd3a823ab93603ad8093e4325ed8dec`
- 审计方式：只读核对 + 本地等价门禁复跑；属主授权 push 后已用 `workflow_dispatch` 复跑远程 CI（§7）；未开 PR、未合并远程 main
- 结论摘要：审计基线在 GitHub 上 **3 个 check 失败**（Architecture / Elvis / Dialyzer），全部归因于本次 OA Zero-Touch 交付；已在独立分支修复（本地提交 `56de2ec1e`、`cba129057`），本地等价门禁全绿。**push 后远程复验已通过**：分支 tip `0ce4ff56c` 的 Backend CI 13/13 绿，Quality/Security/API Contract/SBOM 全绿（§7），结论 B 更新为 YES（后端）。

---

## 1. 现场与内容锚点核对

### 1.1 远端一致性（2026-12-09 重新 fetch）

| 引用 | SHA | 说明 |
|---|---|---|
| `github/main` | `ebd4b61fbfd3a823ab93603ad8093e4325ed8dec` | 审计基线；GitHub 最新 main |
| `origin/main`（gitee） | 同上 | 三方一致 |
| `gitcode/main` | 同上 | 三方一致 |
| 本地 `main` | 同上 | 干净（仅其他任务 untracked 收据文件，未触碰） |

基线提交：`docs(oa-zero-touch): re-anchor ledger SHAs after external main rebase`（2026-12-09 14:31:45 +0800）。

### 1.2 交付内容是否完整在 main

| 检查项 | 结果 | 证据 |
|---|---|---|
| OA Zero-Touch 最终代码锚点 `9eb06e670` 是 main 祖先 | **YES** | `git merge-base --is-ancestor 9eb06e670 github/main` rc=0 |
| Migration `00000320` up/down 在 main | **YES** | `priv/migrations/00000320_organization_member_role_source.{up,down}.sql`（824 / 5388 bytes） |
| INT-57 代码在 main | **YES** | `enterprise_directory_provision_logic.erl`、handler、路由、repo、专属测试等 10+ 文件命中 |
| quality.yml 参数覆盖率/发布 manifest 门禁在 main | **YES** | `.github/workflows/quality.yml:245-246` 两个脚本调用 |

补充：`9eb06e670` 本身没有独立 check-runs（push 只对 head 触发），CI 证据以基线 head `ebd4b61fb` 为准。

---

## 2. 审计基线的全部 check 状态（34 项，禁止把 SKIPPED 当 PASS）

统计：**success 29 · failure 3 · skipped 2 · cancelled 0 · queued/in_progress 0**。

| # | Check | 状态 | 结论 |
|---|---|---|---|
| 1 | API contract (router/enums/EntityId vs admin & flutter) | completed | success |
| 2 | API→DS 层违规不得增长 | completed | success |
| 3 | Architecture gates (layer / size / silent-catch) | completed | **failure** |
| 4 | Cleanup Database Bootstrap (PG18) | completed | success |
| 5 | Compile Gate (OTP 27.3) | completed | success |
| 6 | Compile Gate (OTP 28) | completed | success |
| 7 | Compile Gate (OTP 29) | completed | success |
| 8 | Contract lint (redocly) | completed | success |
| 9 | Cross-repo feature artifacts (ADR-0007) | completed | success |
| 10 | DCO check | completed | **skipped**（push 事件，非 PR；不等于通过） |
| 11 | Debian 13 compile and core EUnit (OTP 29.1.2) | completed | success |
| 12 | Deployment Configuration | completed | success |
| 13 | Dialyzer baseline gate (ratchet: 0 new warnings) | completed | **failure** |
| 14 | E2EE Verify Gate (security-gate + eunit) | completed | success |
| 15 | Engineering rule registry guardrail | completed | success |
| 16 | Erlang lint (elvis) | completed | **failure** |
| 17 | Generate SBOM & diff | completed | success |
| 18 | Governance controls (NEW-06/07/08) | completed | success |
| 19 | Message reliability contract definitions | completed | success |
| 20 | Migration files gate (ADR-0002) | completed | success |
| 21 | Moment EUnit Gate | completed | success |
| 22 | OpenAPI breaking change check | completed | **skipped**（push 事件无 PR base；不等于通过） |
| 23 | Plugin manifest (p5, blocking) | completed | success |
| 24 | Push to gitee + gitcode | completed | success |
| 25 | Quick reply native PostgreSQL Gate | completed | success |
| 26 | REST API contract coverage gate | completed | success |
| 27 | Repository hygiene | completed | success |
| 28 | Scripts registry guardrail | completed | success |
| 29 | Secrets scan (gitleaks) | completed | success |
| 30 | Semgrep | completed | success |
| 31 | Third-party data inventory (V-01) | completed | success |
| 32 | Trivy | completed | success |
| 33 | Xref undefined-calls (ratchet: 0 allowed) | completed | success |
| 34 | security-scan | completed | success |

CI 运行 ID：Backend CI `48246285406`、imboy Quality Gate `48246285514`、Mirror `48246285160`、SBOM `48246285128`、Security Scan `48246285191`、API Contract Gate `48246285263`。

---

## 3. 三个失败的根因判定（均属本次交付回归）

### 3.1 Architecture gates（file size ratchet）— 本次交付导致

Job：`148105461297`（run `48246285514`）。原始日志：

```text
ERROR: src/imboy_router.erl: 2954 -> 2957 lines (limit 1200); oversized files may only shrink
ERROR: src/logic/passport_logic.erl: 1515 -> 1535 lines (limit 1200); oversized files may only shrink
```

- `imboy_router.erl`：新增 INT-57 路由注册 +3 行；
- `passport_logic.erl`：D-17 登录后消费链的 `Type` 穿透与注释 +20 行。
- 判定：**本次交付回归**（基线 `4f591dc85` 为 2954/1515；head 增长），非历史基线。
- 处置：不改棘轮、不调基线；通过等价重构把两个文件压回基线以下。

### 3.2 Erlang lint（elvis）— 本次交付导致

Job：`148105461166`（run `48246285514`）。分类器输出 `QA_CLASSIFY gate=elvis NEW=16 KNOWN=3324 FIXED=3 VERDICT=NEW_FAILURE`。

16 条 NEW 全部落在本次 OA 文件（file :: rule +count）：

| 文件 | 规则 | NEW |
|---|---|---|
| `src/repo/enterprise_directory_source_repo.erl` | no_deep_nesting / dont_repeat_yourself / no_boolean_in_comparison | 1 / 1 / 1 |
| `src/api/enterprise_directory_handler.erl` | dont_repeat_yourself | 1 |
| `src/repo/organization_member_role_repo.erl` | dont_repeat_yourself | 2 |
| `src/logic/enterprise_directory_pending_link_logic.erl` | no_throw / no_boolean_in_comparison | 2 / 1 |
| `src/repo/user_repo.erl` | dont_repeat_yourself | 1 |
| `src/logic/enterprise_directory_provision_logic.erl` | no_deep_nesting / prefer_robot_butt / no_throw / no_boolean_in_comparison / dont_repeat_yourself | 各 1 |
| `src/repo/enterprise_directory_pending_link_repo.erl` | no_boolean_in_comparison | 1 |

判定：**本次交付回归**；处置：改代码（不往基线加白）。

### 3.3 Dialyzer baseline gate — 本次交付导致

Job：`148111868152`（run `48246285406`）。原始日志：

```text
DIALYZER BASELINE GATE: RED —— 新增 4 条告警
NEW enterprise_directory_provision_logic.erl|The pattern {'error', Inner} can never match the type 'closed' | ... | #error{...}
NEW enterprise_directory_provision_logic.erl|The pattern {pgsql_error, #{code := <<"23505">>}} can never match the type ...
NEW enterprise_directory_provision_logic.erl|The variable _ can never match since previous clauses completely covered the type binary()
NEW enterprise_source_person_repo.erl|Unknown type enterprise_source_scope:scope/0
```

判定：**本次交付回归**（新逻辑死分支 + 未定义/未导出类型 + 不可达防御子句）；处置：删死分支、补类型导出、单子句化校验（详见 §4）。

---

## 4. 修复内容（本地分支 `audit/oa-zero-touch-release-readiness`）

### 4.1 提交

| 提交 | 内容 | 文件数 |
|---|---|---|
| `56de2ec1e` | `fix(enterprise): clear OA zero-touch CI size and lint regressions` | 9（+137/−160） |
| `cba129057` | `fix(enterprise): clear OA zero-touch dialyzer baseline gate` | 2（+10/−14） |

两笔均带 DCO sign-off；未 push。

### 4.2 关键等价重构

1. **D-17 消费去穿透**：`passport_logic.erl` 回退 `Type` 五层穿透，改为在 `do_code_login_lookup` 拿到认证结果后调用 `enterprise_directory_pending_link_logic:consume_on_login(Type, DType, Result)`；仅 `<<"mobile">>`、非 `{web_login,_}`、`{ok,_}` 才消费，返回原 `Result`，全程 `try/catch`，失败不阻塞登录。文件回到 **1515 行**（= 基线）。
2. **路由行数**：`/directory/users`、`/friend-requests` 既有条目各压为 1 行（纯格式，路由/方法不变），新增 provision 路由保持 erlfmt 规范 3 行；文件 **2953 行**（< 基线 2954）。
3. **elvis**：
   - 新增 `throw({abort_tx, Reason})` → `elib_pg:abort({abort_tx, Reason})`（复用既有事务中止协议，语义一致）；
   - `X =:= true/false` → 直接布尔或 `not`；
   - 提取 `write_link_item/5`、`user_available/1`、`claimed_in_source/3`、`project_member_role_tx/7`、`maybe_rederive_member/5`、`restore_removed_member/5`、`member_row_result/1`、`select_sql/2`、`request_scope/2`、`reply_idempotent/4` 等小函数，消除重复结构与深层嵌套。
4. **dialyzer**：
   - 删除 `{pgsql_error, _}` / `{error, Inner}` 两个可证明不可达分支（真实唯一冲突形如 `#error{code = <<"23505">>}`，已被并发用例覆盖）；
   - `valid_external_id/1`、`canon_form/1` 单子句化，消除不可达 `_` 子句；
   - `enterprise_source_scope.erl` 导出 `scope/0` 类型（`pos_integer() | {binary(), pos_integer()}`），修复 `Unknown type`；
   - `fail/1` 标注 `no_return()`。

---

## 5. 修复后的本地等价验证

| 门禁 | 命令 | 结果 |
|---|---|---|
| File size ratchet | `python3 scripts/checks/file_size_ratchet.py --base-ref 4f591dc85` | **PASS**（router 2953、passport 1515） |
| Elvis | `elvis rock` + `.qa/elvis-baseline.tsv` 对比 | **0 NEW**（全部文件规则计数 ≤ 基线） |
| Dialyzer | `make dialyze-check`（OTP 29 本机） | **GREEN**：188 KNOWN / 0 NEW / 1 GONE |
| Release manifest | `check_enterprise_release_manifest.py` | **14/14 PASS** |
| Internal API 覆盖率 | `check_intapi_param_coverage.py` | **499 rows / 58 ops / 492 PASS / 7 exempt / 0 placeholder** |
| OpenAPI flatten | `api/flatten_internal.py --check` | up to date（43 paths / 58 ops） |
| OpenAPI aggregate | `api/gen_aggregate.py --check` | up to date |
| erlfmt | 全部改动文件 `erlfmt --check` | 全部符合 |

聚焦回归（真实 HTTP + 真实 PostgreSQL，disposable marker 库）：

| 套件 | 用例数 | 结果 |
|---|---|---|
| `enterprise_directory_provision_param_http_tests` | 22 | PASS |
| `enterprise_oa_zero_touch_e2e_http_tests` | 7 | PASS |
| `enterprise_oa_provision_idempotency_pg_tests` | 5 | PASS |
| `enterprise_oa_role_source_pg_tests` | 10 | PASS |
| `enterprise_integration_binding_http_pg_tests` | 6 | PASS |
| `passport_handler_tests` | 10 | PASS |
| `enterprise_directory_sync_param_http_tests` | 15 | PASS |
| `enterprise_directory_source_read_param_http_tests` | 20 | PASS |
| `enterprise_directory_admin_http_pg_tests` | 1 | PASS |
| **合计** | **96** | **PASS** |

---

## 6. 仍然存在的限制与结论

1. **GitHub CI 在审计基线不等于全绿**：`ebd4b61fb` 的 3 个失败已定性为本交付回归；修复树 `cba129057` 只在本地验证，未 push，因此远程复跑尚无证据。
2. DCO check 与 OpenAPI breaking check 在 push 事件为 `skipped`，本报告不将其计为 PASS；两笔修复提交均带 sign-off。
3. 本机 OTP 为 29；CI Dialyzer 使用 OTP 28。修复前的 4 条 NEW 指纹与 CI 日志逐字一致，修复后本地 0 NEW；仍建议在允许 push 后以 CI 复跑作为最终证据。
4. 本机 Elvis 为 5.0.4（CI pin 5.0.3）；按 `.qa/elvis-baseline.tsv` 的文件/规则计数比较，7 个 OA 文件全部回到基线内（0 NEW）；远端 5.0.3 复跑仍是最终证据。
5. 未通过删除断言、放宽门禁或修改基线完成变绿；Elvis 与 Dialyzer 基线均未改动。

**P00 结论：现场完整、交付内容在 main、CI 三个失败均属本交付且已修复；push 后远程复验通过（§7），结论 B 闭合为 YES（后端）。**

---

## 7. Post-push 远程 CI 复验（2026-12-09，属主授权 push 后）

> 本仓 push 工作流仅在 `main`/`dev` 触发，分支复验使用 `workflow_dispatch` 手动触发。以下 run 均针对分支 tip `0ce4ff56c`（含 `ebd4b61fb` 之后的全部修复与 P10 增量）。

| Workflow | Run ID | 结果 | 关键内容 |
|---|---|---|---|
| Backend CI | `48268112115` | **success** | 13/13 jobs：P5 manifest、Debian 13 compile+core EUnit、Deployment Config、Compile Gate 27.3/28/29、Cleanup DB Bootstrap、Dialyzer 0 NEW、E2EE（security-gate+eunit）、Quick Reply PG、Moment EUnit、Xref 0 allowed |
| imboy Quality Gate | `48268122148` | **success** | Architecture/文件尺寸/silent-catch/elvis/Repository hygiene/Governance |
| Security Scan | `48268131650` | **success** | |
| API Contract Gate | `48268139776` | **success** | 合同/覆盖率/OpenAPI |
| SBOM Diff Report | `48268148788` | **success** | |

- 复验链：`ebd4b61fb`（3 红）→ `7f2557dda`（Quality/Security/Contract/SBOM 首次全绿）→ `0ce4ff56c`（E2EE boundary 修复后 Backend CI 13/13 全绿）。
- 审计基线的 3 个失败（Architecture/elvis/dialyzer）在 tip 远程复跑中全部消失。
- **不计 PASS**：DCO check 在分支 dispatch 下 `skipped`（非 PR 事件）、OpenAPI breaking check 无 PR base 时 `skipped`；两者不作为通过证据，提交均带 sign-off。
- 未删除断言、未放宽基线、未修改治理规则；全部变绿均来自代码修复（提交清单见 §4 与 EVIDENCE_INDEX EVD-RR-006/024）。
- Flutter 侧复验：`imboyapp` run `48263336080` @ `eb8e0701c` **completed success**：29 success / 2 skipped（DCO、Governance assurance 条件跳过）/ 0 failure，含 Build APK、Build iOS、Linux×6、Web×4、macOS×6 与全部 quality/contract gates。
