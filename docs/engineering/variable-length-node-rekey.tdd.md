# 变长节点重签与 `DEPLOY_NODE_NAME` 长度放开 — TDD 证据报告

> 方法：`tdd-workflow`（RED → GREEN → REFACTOR checkpoint）+ `hexagonal-architecture`
> （纯规则/IO 适配分离与边界 fail-closed 策略）。
> 分支策略：两仓各自 `feat/variable-length-node-rekey`（从各自 `main` 拉出），仅本地提交、
> DCO `-s` 签名、跑 pre-commit/commit-msg hooks，**未 push、未合并 main**。

## 1. Source plan（来源与已确认决策）

本次无独立 `*.plan.md` 计划文件，用户旅程与范围来自 2026-12-25 对话内用户确认的三项决策：

1. **保持 `DEPLOY_NODE_NAME` 断言语义，只解长度限制**：`DEPLOY_NODE_NAME` 仍只可留空或断言
   提交派生短名 `prod_<sha9>`，不放开自定义覆写节点身份；底层节点名软上限从 128 放宽到
   BEAM atom 物理硬上限 **255 字符**（超过 255 仍拒绝）；`journal_lease_tenant` 的 1..128 字节
   租户约束不动。
2. **历史非标准固定节点接管（`LEGACY_NAME_MIGRATION`）一并放开变长**：完整保留归属核验
   （`IMBOY_DEPLOY_LEGACY_NAME_MIGRATION=1` + `--offline`、本机 `127.0.0.1`、完整提交祖先链、
   RPC/healthz/落盘成员一致）；形如 `prod_<sha9>` 但 `source-head` 不符的
   `historical_fixed_name_unverified` 拒绝保护保持原样。
3. **两仓各建特性分支，仅本地提交不 push**。

## 2. User journeys（用户旅程）

- J1：作为运维发布系统，当 Journal 落盘成员名与提交派生名长度不同（含存在 RASN `.dat` 快照）
  时，我可以在离线单写者窗口内安全原地重签，快照 Body 字节不变、CRC 与元数据经 `ra_log_snapshot`
  独立恢复验证，且进程崩溃后可 resume 收敛。
- J2：作为发布守卫，我要求节点名长度上限与 BEAM atom 一致（255 字符），超过 255 或非法字符
  在任何写盘/启停前拒绝。
- J3：作为运维负责人，我要求非标准历史节点变长接管仍需显式 `--offline` 与归属核验，标准节点
  仍只能由提交派生 `prod_<sha9>` 且 `DEPLOY_NODE_NAME` 仅作断言。

## 3. Task report（阶段证据）

### Checkpoint 链（均可从各仓分支 `HEAD` 到达）

| 仓库 | 基线 `main` | RED commit | GREEN commit | REFACTOR/收尾 |
|---|---|---|---|---|
| `imboy` | `1334e93955c86e865aaf2f69363545864bda7555` | `fcfdb599e` (`test(rekey): add failing tests...`) | `4104f24e1` (`fix(deploy): allow variable-length Journal node rekey...`) | 当前收尾提交 |
| `imboy-journal` | `d42b0928c64e9d2f778400c574891b42493c0c12` | `5cdeacf` (`test(rekey): add failing tool contract runner...`) | `2c0426b` (`fix(tools): support variable-length RASN snapshot rekey`) | 纯函数/IO 清理 + 同步权威副本（无行为变化） |

### RED（先测后码，实测失败且失败原因即目标缺陷）

- 命令 1（`imboy`）：
  `python3 test/scripts/imboy/journal_node_rekey_test.py`
  输出摘录：
  ```text
  AssertionError: 3 != 0 : REFUSED: {length_mismatch_with_rasn_files,
    {old,15},{new,24}, "in-place Meta patch requires equal-length names; ..."}
  AssertionError: 3 != 0 : REFUSED: {invalid_node_name, "bbb...b@127.0.0.1"}  %% 255 字符名
  Ran 7 tests in 9.871s
  FAILED (failures=5)
  ```
  其中 2 个通过的是特征测试（等长路径保持可用、256 字符拒绝），5 个失败全部指向“变长+RASN
  拒绝”或“>128 字符拒绝”。
- 命令 2（`imboy-journal`）：
  `bash test/journal_node_rekey_tool_test.sh`（包装器直接测权威源 `tools/journal_node_rekey.escript`）
  输出摘录：`Ran 7 tests ... FAILED (failures=5)`（同上）。
- 命令 3（启动守卫自测与 shell 策略测试）：
  `escript scripts/release/validate_boot_config.escript --self-test` → `BOOT_CONFIG_SELF_TEST=FAIL ... store_node_name_255_bound_ok`；
  `python3 test/scripts/imboy/test_deploy_script_paths.py` → 除 2 个基线环境失败外，新增 `原地重签要求等长名 unexpectedly found` 策略断言失败。
- 基线排除：用 `git archive main` 解到 `/tmp/imboy-baseline-main` 跑未修改代码，确认
  `migrate_gate_test.sh` 固定 6 个失败与 `test_deploy_script_paths.py` 的 2 个 GNU
  `chmod --reference=...` 子用例失败（macOS BSD `chmod`）在 `main` 基线完全一致，非本次引入。

### GREEN（最小实现后转绿）

- `python3 test/scripts/imboy/journal_node_rekey_test.py` → `Ran 7 tests ... OK`（后端镜像脚本）。
- `bash imboy-journal/test/journal_node_rekey_tool_test.sh` → `Ran 7 tests ... OK`（权威脚本）。
- `bash imboy-journal/tools/check_rekey_tool_consistency.sh` → 两副本 SHA256 一致，输出 `IDENTICAL`。
- `escript scripts/release/validate_boot_config.escript --self-test` → `BOOT_CONFIG_SELF_TEST=PASS cases=55`。
- `bash test/scripts/imboy/deploy_sequence_test.sh` → `总计: PASS=215 FAIL=0`。
- `bash test/scripts/imboy/migrate_gate_test.sh` → `总计: PASS=53 FAIL=6`（PASS 较基线 51 增加 2 个
  变长放行为正例；FAIL 6 个标题与基线逐一相同）。

### REFACTOR 与边界补充测试

- 清理 `collect_df` 计数预算参数（保留 10s `after` 超时与 `close_port_quietly` 回收 Port）；
  更新 `txn_name_part` / 文件头过时注释；恢复后端镜像脚本可执行权限位 `100755`（`tools/` 源保持 `100644`），
  重构后两副本再次字节级 `IDENTICAL`。
- 补充 3 个边界契约测试（fake `df` 磁盘不足/命令失败/乱码输出 fail-closed、崩溃后篡改目标拒绝 resume），
  两份工具副本上均 `Ran 10 tests ... OK`。
- 额外回归：`imboy_journal_rekey_guard_tests` EUnit `All 11 tests passed`；
  `journal_upgrade_backup_test.sh` `PASS=58 FAIL=0`；`release_contract_test.sh` 29 项全过；
  `check_release_consistency_test.sh` 22 项全过；`test_scripts_registry.py` 16 项全过；
  `test_repository_hygiene.py` 4 项全过；`test_product_doc_links.py` 2 项全过。

## 4. Test specification（行为保证映射表）

| # | 保证内容 | 测试目标 | 类型 | 结果 | 证据命令 |
|---|---|---|---|---|---|
| 1 | 等长名 + RASN 原地 `pwrite` 特征行为不变 | `test_equal_length_with_rasn_inplace_still_works` | 集成（真实 `ra_log_snapshot`） | PASS | `python3 test/scripts/imboy/journal_node_rekey_test.py` |
| 2 | 变长（短→长）+ RASN、跨 8 MiB CRC 分块 9 MiB+777 Body 流式重写后字节完全一致，CRC/`validate`/`recover`/`verify` 全过 | `test_varlen_shorter_to_longer_with_rasn_and_large_body` | 集成 | PASS | 同上 |
| 3 | 变长（长→短）支持，`reverse-rekey` 反向变长同样成功 | `test_varlen_longer_to_shorter_with_rasn` | 集成 | PASS | 同上 |
| 4 | 变长 `.dat` 写入阶段故障硬退出（exit 9）后 `status=INCOMPLETE`、`resume` 可收敛至 `COMPLETE` 且快照无损 | `test_varlen_crash_mid_dat_write_then_resume` | 故障注入集成 | PASS | 同上 |
| 5 | `.dat` 全为 New、`meta.dets` 仍 Old 的混合态崩溃可 resume 收敛 | `test_varlen_crash_before_meta_dets_then_resume` | 故障注入集成 | PASS | 同上 |
| 6 | 160→255 字符节点名（突破旧 128 软上限、达 BEAM atom 边界）可重签 | `test_node_name_length_over_128_up_to_255_accepted` | 集成 | PASS | 同上 |
| 7 | 256 字符（超 atom 255 物理上限）拒绝且 exit 3 `invalid_node_name` | `test_node_name_length_256_still_refused` | 边界集成 | PASS | 同上 |
| 8 | 磁盘可用空间不足、或 `df` 非零退出/乱码输出时在变更前 fail-closed 拒绝，数据目录仍完整绑定旧名 | `test_varlen_insufficient_disk_space_refused_before_mutation`、`test_varlen_df_failure_and_bad_output_refused_fail_closed` | 边界集成 | PASS | 同上 |
| 9 | 未完成事务目标文件被篡改（非完整旧态也非完整新态）时拒绝 resume（`backup_target_unknown_state`） | `test_varlen_corrupt_target_after_crash_refuses_resume` | 负向恢复集成 | PASS | 同上 |
| 10 | 启动前守卫 `--rekey-pending` 对变长+RASN 输出 `REKEY_REQUIRED`，130/255 字符放行、256 字符拒绝；严格模式不变 | `validate_boot_config.escript --self-test` 55 例（含 `store_pending_varlen_with_rasn_ok`、`store_pending_node_name_130/255/256`、`store_strict_mode_unchanged`） | 单元/自测 | PASS | `escript scripts/release/validate_boot_config.escript --self-test` |
| 11 | `prod_<sha9>` 候选 + 非标准历史落盘名：显式离线+迁移标志放行变长；缺 flag 或缺 `--offline` 在 BUILD/STOP 前拒绝；`historical_fixed_name_unverified` 仍拒绝 | `deploy_sequence_test.sh` 215 例 | Shell 序列集成 | PASS | `bash test/scripts/imboy/deploy_sequence_test.sh` |
| 12 | `imboy-deploy.sh` / `blue_green_deploy.sh` / `check_prod_config.sh` 不再含等长门禁，保留本机 host 与离线历史迁移校验 | `test_deploy_script_paths.py` 策略用例 | 策略静态检查 | PASS（仅余 2 个基线 macOS `chmod` 失败） | `python3 test/scripts/imboy/test_deploy_script_paths.py` |
| 13 | 启动期 Erlang 重签事务守卫（lock/backup/不可读目录/分类器）行为不变 | `imboy_journal_rekey_guard_tests` 11 例 | EUnit 单元 | PASS | `erl -noshell -pa ebin -pa test -pa deps/*/ebin -eval 'eunit:test([imboy_journal_rekey_guard_tests])'` |
| 14 | 权威脚本与 `imboy` 镜像脚本 SHA256 完全一致 | `check_rekey_tool_consistency.sh` | 跨仓契约 | PASS (`IDENTICAL`) | `bash imboy-journal/tools/check_rekey_tool_consistency.sh` |
| 15 | 变长原子重写及反向重签保留 `snapshot.dat` 原权限位（如 `0640` 不退化为 `0644`），chown 先于 chmod、随 fd fsync 持久化 | `test_varlen_preserves_snapshot_file_mode` | 集成 | PASS | `python3 test/scripts/imboy/journal_node_rekey_test.py` |

### 复核追加修复（Review follow-up，独立 checkpoint）

复核发现：变长路径用临时文件 `rename` 覆盖原 `snapshot.dat` 会替换 inode，未保留原权限位
（`0600`/`0640` 会退化为 umask 默认的 `0644`，放宽文件权限）。

- **RED**：新增 `test_varlen_preserves_snapshot_file_mode`（原文件设为 `0640`，变长 `apply`
  与 `reverse-rekey` 后断言权限位仍为 `0640`），实测失败：
  `AssertionError: 420 != 416`（`0o644=420` vs `0o640=416`）。注：OTP `file:change_mode/2`
  对 raw fd 返回 `{error, badarg}`，必须在 fd 关闭前按 `TmpPath` 路径调用并随即 `file:sync(DstFd)`。
- **GREEN 实现**：新增 `preserve_file_metadata/3`（属主/属组 best-effort 先于 chmod，权限位严格
  `Mode band 8#7777`），在 `patch_dat_varlen` 与 `restore_varlen_one` 写临时文件 fsync 前调用；
  同步清理 `.env.deploy.example` 残留“等长”注释。
- **GREEN 验证**：权威源与镜像两份脚本均 `Ran 11 tests ... OK`；`test_templates.py` 10/10 PASS；
  两副本 SHA256 再次 `IDENTICAL`。

## 5. Coverage and known gaps（覆盖率与已知边界）

### 覆盖率测量方法与实际结果

Escript 不是标准模块，采用以下无损测量方式（全部在 `/tmp/jnr-cov` 临时目录进行）：
`escript:extract/2` 取出权威脚本源码体，加上 `-module(journal_node_rekey_cov).` 后用
`compile:file(..., [debug_info, export_all, {outdir, ...}])` 编译，包装 escript 每次调用前执行
`cover:compile_beam/1` 并在退出前 `cover:export/1` 写出 `.coverdata`；最后导入全部 26 份
`.coverdata` 用 `cover:analyse/2` 汇总。

实际结果（10/10 契约测试在覆盖包装器下同样 `OK`）：

- **本次新增/修改函数合计行覆盖率：91.54%**（覆盖 184 行，未覆盖 17 行，共 201 个可执行行，> 80% 目标）。
  其中纯核心与主要 IO 路径：`build_varlen_header` / `patched_meta_bin` / `expected_varlen_header` /
  `patch_dat_dispatch` / `varlen_disk_space_check` / `varlen_max_tmp_bytes` / `varlen_tmp_size_for_dat` /
  `restore_varlen_one` 行覆盖率均为 **100%**，`patch_dat_varlen` 96.15%、`binding_varlen_target` 80%。
- **整文件行覆盖率：70.31%**（881/1253 可执行行）。整文件包含大量本次未改的历史拒绝分支与子命令分支，
  不作为本次改动的覆盖基线，仅如实列出。

### 已知未覆盖/环境差异说明

- `collect_df` 的 10 秒 `after` 超时分支与 `close_port_quietly`（仅在超时触发）未注入真实 10 秒挂死测试，
  属刻意控制测试时长的留白（合计占新增未覆盖行中的少数行）。
- `migrate_gate_test.sh` 仍有 6 个失败（与未修改 `main` 基线完全同标题），日志伴随 macOS 下监听进程归属
  探测与 `tar` 参数差异（`file rollback is not tracked for these tar options`）；非本次改动引入，Linux CI 不受影响。
- `test_deploy_script_paths.py` 有 2 个子用例失败（`gap`、`other`），原因是脚本使用 GNU
  `chmod --reference=...` 而本机为 BSD `chmod`；未修改 `main` 基线同样 2 个失败。

## 6. Merge evidence（合并证据说明）

- 当前未合并 `main`、未推送远端（严格遵循用户确认的分支策略）。
- 保留 `RED (fcfdb599e / 5cdeacf) → GREEN (4104f24e1 / 2c0426b) → REFACTOR` 三段独立 checkpoint
  提交，不 squash；若未来 squash 合并，需将本报告复制到 PR 描述或 squash commit body。
