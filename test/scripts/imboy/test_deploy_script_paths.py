"""Regression guard for executable deployment-script paths."""

import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import textwrap
import unittest


ROOT = Path(__file__).resolve().parents[3]


class DeploymentScriptPathTest(unittest.TestCase):
    def test_sales_release_validator_path_matches_repository_layout(self):
        deploy_script = ROOT / "scripts/lib/blue_green_deploy.sh"
        validator = ROOT / "scripts/release/validate_sales_release_config.escript"
        source = deploy_script.read_text(encoding="utf-8")

        self.assertTrue(validator.is_file(), f"missing validator: {validator}")
        # 路径经单引号内本地展开下发：远端文本零双引号、零活 $（内嵌双引号会把
        # ssh_exec 的串提前闭合，payload 被拆参截断——43587cfcc 前后的两次事故）。
        self.assertIn(
            "escript '$PROJECT_DIR/scripts/release/validate_sales_release_config.escript'"
            " config/sys.pro.config",
            source,
        )
        self.assertNotIn("SALES_VALIDATOR=", source)
        self.assertNotIn("escript scripts/validate_sales_release_config.escript", source)

    def test_deploy_lib_parses_cleanly(self):
        # 双引号串内的引号配对错位（连注释里的一个 " 都算）只能在 bash 解析层抓住。
        deploy_script = ROOT / "scripts/lib/blue_green_deploy.sh"
        result = subprocess.run(
            ["bash", "-n", str(deploy_script)], capture_output=True, text=True
        )
        self.assertEqual(
            result.returncode, 0, f"bash -n failed:\n{result.stderr}"
        )

    def test_relxpro_release_apps_match_relx_config(self):
        # prod 构建（IMBOYENV=pro）走 relxpro.config：两个 release 描述的 app
        # 集合漂移 = 生产静默缺 app（imboy_journal:health() undef 事故）。
        # 该文件被 .gitignore 的 *pro*.config 覆盖（未被跟踪），缺失时跳过。
        import re

        relxpro = ROOT / "relxpro.config"
        if not relxpro.is_file():
            self.skipTest("relxpro.config not present (untracked deploy-local file)")

        def release_apps(name: str) -> set:
            text = (ROOT / name).read_text(encoding="utf-8")
            match = re.search(
                r"\{release,\s*\{imboy,[^}]*\},\s*\[(.*?)\]\s*\}\.",
                text,
                re.S,
            )
            assert match, f"no release clause in {name}"
            body = re.sub(r"%%.*", "", match.group(1))
            return {
                token.strip().strip("{}").strip().split(",")[0].strip()
                for token in body.replace("\n", " ").split(",")
                if token.strip()
            }

        self.assertEqual(
            release_apps("relx.config"),
            release_apps("relxpro.config"),
            "relx.config and relxpro.config release app sets drifted",
        )

    def test_c2g_backfill_flag_runs_before_the_pretraffic_check(self):
        # 存量群没有接管围栏时切流前检查必拒：回填必须发生在检查之前，且只能显式开启。
        cli = (ROOT / "scripts/imboy-deploy.sh").read_text(encoding="utf-8")
        self.assertIn("C2G_BACKFILL=1; DEPLOY_ARGS+=(--c2g-backfill); shift ;;", cli)
        lib = (ROOT / "scripts/lib/blue_green_deploy.sh").read_text(encoding="utf-8")
        check = lib.index("check_candidate_pg30_pretraffic() {\n")
        self.assertIn('[ "$C2G_BACKFILL" -eq 0 ] || backfill_candidate_c2g\n', lib[check:])

    def test_all_covers_api_admin_cs_web_without_duplicate_backend_or_migrate(self):
        # all 等价于分别 api + admin + cs + web 四样：后端恰一次，migrate 含在 api 内。
        cli = (ROOT / "scripts/imboy-deploy.sh").read_text(encoding="utf-8")
        match = re.search(r"\n  all\)\n(.*?)\n    ;;", cli, re.S)
        self.assertIsNotNone(match, "all branch not found")
        body = match.group(1)
        calls = (
            "deploy_api",
            "deploy_admin",
            "deploy_cs skip-backend",
            'web_deploy "$LOCAL_MODE"',
            "deploy_readiness",
        )
        positions = [body.index(call) for call in calls]
        self.assertEqual(positions, sorted(positions), "all order drifted")
        self.assertNotIn("deploy_migrate", body)
        self.assertNotIn("deploy_cs with-backend", body)
        # all 包含 web（本地 Flutter 构建）：不带 -l 在预检阶段拒绝。
        self.assertIn(
            '|| fail "all 包含 web 组件（本地 Flutter 构建），必须使用 -l/--local"', cli
        )
        self.assertIn('if [[ "$COMPONENT" == web || "$COMPONENT" == all ]]; then', cli)

    def test_cli_uses_original_release_sha_not_persisted_node_name(self):
        cli = (ROOT / "scripts/imboy-deploy.sh").read_text(encoding="utf-8")
        # Public CLI behavioral assertions run in migrate_gate_test.sh. These guards
        # keep approval/immutable-source checks ahead of transport and blue/green.
        clean = cli.index('require_clean_source "$BACKEND_REPO_ROOT" "Backend 源码" release')
        bind = cli.index('RELEASE_NODE_NAME="prod_${BACKEND_SOURCE_HEAD:0:9}"')
        probe = cli.index("PROBE_JOURNAL_MEMBER=1 check_prod_config")
        connect = cli.index("\n_ssh_connect\n")
        self.assertLess(clean, bind)
        self.assertLess(bind, connect)
        self.assertLess(connect, probe)
        self.assertIn('show "$BACKEND_SOURCE_HEAD:VERSION"', cli[clean:bind])
        self.assertNotIn("sync_local_release_version", cli)
        self.assertNotIn('auto_gen_node_name', cli)
        # A persisted name may request an offline sequence but never supply the
        # candidate name. A maintenance marker binds the full original SHA/name.
        policy = cli[probe:cli.index('case "$COMPONENT" in', probe)]
        self.assertNotIn('原地重签要求等长名', policy)
        self.assertNotIn('${#journal_member_name}', policy)
        self.assertIn('必须显式使用 api --offline', policy)
        self.assertIn('DEPLOY_ARGS+=(--offline)', policy)
        self.assertIn('"$txn_state" == "$BACKEND_SOURCE_HEAD $RELEASE_NODE_NAME"', policy)
        self.assertNotRegex(policy, r"(?m)^\s*DEPLOY_NODE_NAME=")
        self.assertNotIn("DEPLOY_ALLOW_REKEY", cli)

    def test_backend_local_release_sync_reads_only_the_exact_git_archive(self):
        lib = (ROOT / "scripts/lib/blue_green_deploy.sh").read_text(encoding="utf-8")
        declare = lib.index('LOCAL_SNAPSHOT=$(mktemp -d)')
        archive = lib.index('git -C "$LOCAL_SRC_DIR" archive "$SOURCE_HEAD"', declare)
        local_sync = lib.index('phase "源码与迁移同步"', archive)
        self.assertRegex(lib[:declare], r"if \[ \"\$LOCAL_MODE\" -eq 1 \]; then\s*$")
        self.assertIn('LOCAL_SRC_DIR=$LOCAL_SNAPSHOT', lib[archive:local_sync])
        self.assertNotIn('OFFLINE_WORKTREE=1;', lib[declare:local_sync])
        self.assertIn('禁止未提交的 release 工作区来源', lib[:declare])
        self.assertIn("--exclude='/relxpro.config'", lib[local_sync:])
        self.assertIn("active_release_node_is", lib)
        self.assertIn('rm -f \'$PROJECT_DIR/.imboy-deploy-node-name\'', lib)

    def test_release_identity_is_verified_before_stop_or_traffic_switch(self):
        lib = (ROOT / "scripts/lib/blue_green_deploy.sh").read_text(encoding="utf-8")
        # The substrate must use the actual healthy listener, not just the
        # expected short name written into a release directory or /healthz.
        admission = lib.index('managed_release_identity "$RELEASE_DIR" "$SOURCE_HEAD" >/dev/null')
        effective = lib.index('require_release_runtime_inputs "$RELEASE_DIR"', admission)
        stop = lib.index('stop_old_node\n', effective)
        launch = lib.index('start_candidate "$APP_PORT"', stop)
        ready = lib.index('require_running_release_identity "$APP_PORT" "$RELEASE_DIR" "$SOURCE_HEAD"', launch)
        self.assertLess(admission, effective)
        self.assertLess(effective, stop)
        self.assertLess(stop, launch)
        self.assertLess(launch, ready)
        self.assertLess(ready, lib.index('switch_nginx "$OLD_PORT" "$APP_PORT"', ready))
        self.assertIn('check_release_name_collision\n', lib[:admission])
        rollback = lib.index('require_running_release_identity "$RB_PORT" "$RB_DIR_RB"')
        self.assertLess(rollback, lib.index(': imboy-nginx-rollback', rollback))
        running = lib[lib.index("require_running_release_identity() {"):]
        running = running[:running.index("\n}")]
        self.assertIn("/readyz", running)
        self.assertIn("find_running_release_for_port", running)
        self.assertIn("managed_release_identity", running)


class BootConfigGuardTest(unittest.TestCase):
    """2026-12-14 alpha.86 停机回归：启动级配置缺口必须在停旧节点之前被拒绝。"""

    REQUIRED_KEYS = ("cs_widget_subject_key", "eb_enterprise_keyring", "cors_widget_origins")
    SECRET = "SYNTHETIC-SECRET-VALUE-42"
    # Journal 起来之后 imboy_sup 立即启动 projector：{imboy, Env} 必须带回调
    # （msg_journal_projector:validate_config/0 无缺省）。
    CALLBACK = "{projector_callback, msg_journal_c2c_projector_callback}"
    # Journal 租约与 C2C/C2G 投递的必需键：读侧硬匹配 {dedicated, Binary}，无代码缺省。
    TENANT_LINE = '        {journal_lease_tenant, {dedicated, <<"pro">>}},\n'
    APP_BLOCK = (
        "{imboy, [\n"
        '        {projector_callback, msg_journal_c2c_projector_callback},\n'
        + TENANT_LINE
        + '        {cs_widget_subject_key, <<"SYNTHETIC-SECRET-VALUE-42">>},\n'
        '        {eb_enterprise_keyring, <<"synthetic-keyring">>},\n'
        '        {cors_widget_origins, [<<"https://cs.example.test">>]}\n'
        "    ]}"
    )
    JOURNAL_BLOCK = (
        "{imboy_journal, [\n"
        "        {mode, single},\n"
        '        {data_dir, "/var/lib/imboy/journal"},\n'
        '        {required_consumers, [<<"postgres-projector-v1">>]}\n'
        "    ]}"
    )

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.guard = ROOT / "scripts/release/validate_boot_config.escript"
        # 守卫只接受无空格、无 .. 的绝对路径：临时目录须满足同一约束。
        self.APPLY_DIR = str(self.root / "journal-from-env")
        if not re.fullmatch(r"/[A-Za-z0-9._/@+-]+", self.APPLY_DIR):
            self.skipTest(f"tmp dir is not a shell-safe journal path: {self.APPLY_DIR}")

    def require_escript(self):
        if shutil.which("escript") is None:
            self.skipTest("escript not available")

    def config(self, name, *blocks):
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("[\n    " + ",\n    ".join(blocks) + "\n].\n", encoding="utf-8")
        return path

    def run_guard(self, config):
        return subprocess.run(
            ["escript", str(self.guard), str(config), *self.REQUIRED_KEYS],
            capture_output=True, text=True,
        )

    def assert_no_secret(self, result):
        self.assertNotIn(self.SECRET, result.stdout + result.stderr)

    def test_candidate_gate_precedes_every_node_stop(self):
        # 离线升级先停旧节点、跑迁移才启动候选：启动级校验必须排在任何启停之前。
        source = (ROOT / "scripts/lib/blue_green_deploy.sh").read_text(encoding="utf-8")
        gate = source.index("escript '$PROJECT_DIR/scripts/release/validate_boot_config.escript'")
        offline_branch = source.index('if [ "$OFFLINE_UPGRADE" -eq 1 ]; then\n  START_AUTO_MIGRATE=false')
        offline_stop = source.index("stop_old_node\n", offline_branch)
        offline_migrate = source.index("offline_upgrade_db migrate", offline_branch)
        first_start = source.index('start_candidate "$APP_PORT"')
        self.assertLess(gate, offline_stop)
        self.assertLess(gate, first_start)
        # 缺 PASS 判定必须失败，不得静默跳过（overlay 曾因 test 恒 false 被静默跳过）。
        self.assertIn("grep -q '^BOOT_CONFIG=PASS'", source)
        # 2026-12-15 第二次停机：候选换了节点名，Journal 落盘成员打不开，旧节点停掉之后才崩。
        # 启动前门禁（--rekey-pending 仅离线时序）与续跑路径都必须带上候选节点名核对落盘身份。
        main_gate = source.index('boot_guard_run() {')
        self.assertIn("--node-name '${NODE_NAME}@${NODE_HOST}'", source[main_gate:offline_stop])
        resume_start = source.index('start_candidate "$OLD_PORT"')
        resume_gate = source.index("journal_store_gate || fail")
        self.assertLess(resume_gate, resume_start)
        self.assertIn("JOURNAL_STORE=", source[main_gate:offline_stop])
        # 2026-12-16 v5 重签时序：--rekey-pending 只在离线时序传给守卫（蓝绿并存不得带）；
        # 重签之后、启动候选之前以目标完整名严格复核（不带标志），未完成事务一律拒绝。
        rekey_flag = source.index('REKEY_FLAG=""')
        self.assertIn('REKEY_FLAG="--rekey-pending"', source[rekey_flag:main_gate])
        strict_gate = source.index(": imboy-post-rekey-strict-gate")
        self.assertLess(offline_stop, strict_gate)
        self.assertLess(strict_gate, offline_migrate)
        self.assertLess(offline_migrate, first_start)

    def test_guard_self_test_passes(self):
        self.require_escript()
        result = subprocess.run(
            ["escript", str(self.guard), "--self-test"], capture_output=True, text=True
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("BOOT_CONFIG_SELF_TEST=PASS", result.stdout)

    def test_incident_shape_is_rejected_without_leaking_values(self):
        # 服务器 sys.pro.config 整块缺失 → 库缺省相对路径 → 新节点拒启。
        self.require_escript()
        result = self.run_guard(self.config("incident.config", self.APP_BLOCK))
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1)
        self.assertEqual(
            result.stdout.splitlines(),
            ["CONFIG_KEYS_OK", "BOOT_CONFIG=FAIL journal_block_missing"],
        )

    def test_fixed_shape_passes_and_reports_journal_dir(self):
        self.require_escript()
        result = self.run_guard(
            self.config("fixed.config", self.APP_BLOCK, self.JOURNAL_BLOCK)
        )
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            result.stdout.splitlines(),
            [
                "CONFIG_KEYS_OK",
                "BOOT_CONFIG=PASS mode=single",
                "journal_data_dir=/var/lib/imboy/journal",
            ],
        )

    def test_missing_required_key_skips_boot_rules(self):
        self.require_escript()
        app = self.APP_BLOCK.replace(
            '        {eb_enterprise_keyring, <<"synthetic-keyring">>},\n', ""
        )
        result = self.run_guard(self.config("keys.config", app, self.JOURNAL_BLOCK))
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1)
        self.assertEqual(
            result.stdout.splitlines(),
            ["CONFIG_KEYS_FAIL missing=[eb_enterprise_keyring] empty_binary=[]"],
        )

    def test_unparseable_config_yields_single_error_line(self):
        # file:consult 失败不得把崩溃报告（可能带配置项）交给部署日志。
        self.require_escript()
        broken = self.root / "broken.config"
        broken.write_text(
            '[\n    {imboy, [{cs_widget_subject_key, <<"' + self.SECRET, encoding="utf-8"
        )
        result = self.run_guard(broken)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1)
        lines = result.stdout.splitlines()
        self.assertEqual(len(lines), 1, lines)
        self.assertTrue(lines[0].startswith("CONFIG_KEYS_ERROR consult_failed parse_error"), lines[0])

    def run_preflight(self, config, journal_dir=None, probe=False):
        # 远端命令原样本地执行，仅把上传后的守卫路径换回仓库真身；
        # 清理命令不替换，避免删到仓库文件。
        bin_dir = self.root / "bin"
        bin_dir.mkdir(exist_ok=True)
        env_file = self.root / "imboy-prod.env"
        env_file.write_text("IMBOY_ATTACHMENT_REGISTRY=/synthetic/roots\n", encoding="utf-8")
        fake_ssh = bin_dir / "ssh"
        fake_ssh.write_text(
            "#!/usr/bin/env bash\n"
            'for last in "$@"; do :; done\n'
            'case "$last" in\n'
            '  "rm -f "*) exit 0 ;;\n'
            "esac\n"
            'if [[ "$last" == *"command -v escript"* ]]; then\n'
            '  last="$(printf \'%s\\n\' "$last" \\\n'
            '    | sed "s|/tmp/imboy-config-key-guard\\.escript\\.[0-9][0-9]*|$GUARD|")"\n'
            "fi\n"
            'exec bash -c "$last"\n',
            encoding="utf-8",
        )
        fake_scp = bin_dir / "scp"
        fake_scp.write_text("#!/usr/bin/env bash\nexit 0\n", encoding="utf-8")
        for fake in (fake_ssh, fake_scp):
            fake.chmod(0o755)
        harness = self.root / "preflight.sh"
        harness.write_text(
            textwrap.dedent(
                """\
                set -Eeuo pipefail
                ok()   { echo "OK $*"; }
                warn() { echo "WARN $*"; }
                fail() { echo "FAIL $*" >&2; exit 1; }
                SSH_OPTS=(-p 2222)
                source "$SCRIPT_DIR/lib/check_prod_config.sh"
                check_prod_config deploy@example.invalid 2222
                """
            ),
            encoding="utf-8",
        )
        env = dict(
            os.environ,
            PATH=f"{bin_dir}{os.pathsep}{os.environ.get('PATH', '')}",
            GUARD=str(self.guard),
            SCRIPT_DIR=str(ROOT / "scripts"),
            DEPLOY_PROJECT_DIR=str(self.root / "project"),
            IMBOY_DEPLOY_PROD_ENV_FILE=str(env_file),
        )
        if journal_dir is not None:
            env["DEPLOY_JOURNAL_DATA_DIR"] = journal_dir
        if probe:
            env["PROBE_JOURNAL_MEMBER"] = "1"
        return subprocess.run(
            ["bash", str(harness)], capture_output=True, text=True, env=env, cwd=str(ROOT)
        )

    def test_preflight_fails_closed_on_journal_block_gap(self):
        self.require_escript()
        config = self.config("project/config/sys.pro.config", self.APP_BLOCK)
        result = self.run_preflight(config)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn(
            "生产配置不满足启动级要求: BOOT_CONFIG=FAIL journal_block_missing",
            result.stdout + result.stderr,
        )

    def test_preflight_passes_with_journal_block(self):
        self.require_escript()
        config = self.config("project/config/sys.pro.config", self.APP_BLOCK, self.JOURNAL_BLOCK)
        result = self.run_preflight(config)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("生产配置键预检通过", result.stdout)

    def test_preflight_probe_reports_persisted_journal_member(self):
        # 探测模式用一个哨兵节点名触发 journal_member_node_mismatch 判定行；
        # 配置预检照常通过，并把落盘成员节点名交给上层自动切换节点名与升级时序。
        self.require_escript()
        store = self.root / "journal-store-probe"
        self.journal_store(store)
        config = self.config(
            "project/config/sys.pro.config",
            self.APP_BLOCK,
            self.JOURNAL_BLOCK.replace("/var/lib/imboy/journal", str(store)),
        )
        result = self.run_preflight(config, probe=True)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("生产配置键预检通过", result.stdout)
        self.assertIn(f"Journal 落盘成员 {self.OLD_NODE}", result.stdout)

    def test_preflight_rejects_unparseable_config(self):
        self.require_escript()
        config = self.config("project/config/sys.pro.config", self.APP_BLOCK)
        config.write_text(
            '[\n    {imboy, [{cs_widget_subject_key, <<"' + self.SECRET, encoding="utf-8"
        )
        result = self.run_preflight(config)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("生产配置键预检输出异常", result.stdout + result.stderr)

    # ---- DEPLOY_JOURNAL_DATA_DIR：.env.deploy 指定 Journal 目录的绝对路径 ----

    def apply(self, config, *extra, option_first=False):
        """守卫写入模式。目录用与夹具不同的值，证明结果里的目录来自参数。"""
        self.require_escript()
        option = ["--journal-data-dir", self.APPLY_DIR]
        if option_first:
            argv = ["escript", str(self.guard), *option, str(config)]
        else:
            argv = ["escript", str(self.guard), str(config), *option]
        return subprocess.run(
            argv + list(extra) + list(self.REQUIRED_KEYS), capture_output=True, text=True
        )

    def test_apply_in_memory_leaves_source_untouched(self):
        config = self.config("incident.config", self.APP_BLOCK)
        before = config.read_bytes()
        result = self.apply(config)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            result.stdout.splitlines(),
            ["CONFIG_KEYS_OK", "BOOT_CONFIG=PASS mode=single", f"journal_data_dir={self.APPLY_DIR}"],
        )
        self.assertEqual(config.read_bytes(), before)

    def test_apply_option_order_does_not_matter(self):
        config = self.config("incident.config", self.APP_BLOCK)
        self.assertEqual(self.apply(config).stdout, self.apply(config, option_first=True).stdout)

    def test_apply_writes_only_into_precreated_target(self):
        config = self.config("incident.config", self.APP_BLOCK)
        before = config.read_bytes()
        target = self.root / "staged.config"
        target.touch(mode=0o600)
        result = self.apply(config, "--write", str(target))
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(config.read_bytes(), before)
        self.assertEqual(target.stat().st_mode & 0o777, 0o600)
        verdict = self.run_guard(target)
        self.assertEqual(verdict.returncode, 0, verdict.stdout + verdict.stderr)
        self.assertIn(f"journal_data_dir={self.APPLY_DIR}", verdict.stdout)
        missing = self.root / "missing.config"
        result = self.apply(config, "--write", str(missing))
        self.assertEqual(result.returncode, 1)
        self.assertEqual(
            result.stdout.splitlines(), ["CONFIG_KEYS_ERROR write_failed write_target_missing"]
        )
        self.assertFalse(missing.exists())

    def test_apply_refuses_unsafe_dir_or_unbootable_result_without_writing(self):
        # 本用例首段直接以 escript 为可执行文件拉起守卫；无 Erlang 的 CI job
        # （Scripts registry guardrail 只装 Python）必须按惯例让位。
        self.require_escript()
        config = self.config("incident.config", self.APP_BLOCK)
        before = config.read_bytes()
        result = subprocess.run(
            ["escript", str(self.guard), str(config), "--journal-data-dir", "data/relative",
             *self.REQUIRED_KEYS],
            capture_output=True, text=True,
        )
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stdout.splitlines(), ["CONFIG_KEYS_ERROR journal_data_dir_apply_failed"])
        # 写入只负责 data_dir：块缺 required_consumers 时判定不过，--write 目标保持空。
        broken = self.config(
            "consumers.config", self.APP_BLOCK, '{imboy_journal, [{data_dir, "/old/path"}]}'
        )
        target = self.root / "staged.config"
        target.touch(mode=0o600)
        result = self.apply(broken, "--write", str(target))
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1)
        self.assertEqual(
            result.stdout.splitlines()[-1], "BOOT_CONFIG=FAIL journal_required_consumers_missing"
        )
        self.assertEqual(target.read_bytes(), b"")
        self.assertEqual(config.read_bytes(), before)

    def test_journal_lease_tenant_is_filled_when_missing_and_never_overridden(self):
        # 2026-12-15 生产第三次发布：停机前的 release 与配置真源都没有这个键，候选健康但
        # 切流前检查以 tenant_unavailable 拒绝切流。缺 → 拒；--journal-lease-tenant 补上。
        self.require_escript()

        def stage(config, name):
            """只给租户选项的写入模式；返回 (退出码, 目标文件)。"""
            target = self.root / name
            target.touch(mode=0o600)
            result = subprocess.run(
                ["escript", str(self.guard), str(config), "--journal-lease-tenant", "pro", "--write", str(target),
                 *self.REQUIRED_KEYS], capture_output=True, text=True,
            )
            return result, target

        no_tenant = self.config("no-tenant.config", self.APP_BLOCK.replace(self.TENANT_LINE, ""), self.JOURNAL_BLOCK)
        verdict = self.run_guard(no_tenant)
        self.assertEqual((verdict.returncode, verdict.stdout.splitlines()[-1]),
                         (1, "BOOT_CONFIG=FAIL journal_lease_tenant_missing"))
        result, target = stage(no_tenant, "staged-tenant.config")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(target.read_text(encoding="utf-8").count(self.TENANT_LINE.strip()), 1)
        # 已绑别的租户是显式决定：不覆盖、不替运维二选一，判定拒绝，不落盘。
        other = self.config("other-tenant.config", self.APP_BLOCK.replace('<<"pro">>', '<<"acme">>'), self.JOURNAL_BLOCK)
        result, target = stage(other, "staged-other-tenant.config")
        self.assertEqual((result.returncode, result.stdout.splitlines()[-1]),
                         (1, "BOOT_CONFIG=FAIL journal_lease_tenant_mismatch"))
        self.assertEqual(target.read_bytes(), b"")

    def test_preflight_honours_journal_dir_without_touching_config(self):
        # 真源缺整块、.env.deploy 给了目录：预检按「真源 + 目录」放行，且不改真源。
        self.require_escript()
        config = self.config("project/config/sys.pro.config", self.APP_BLOCK)
        before = config.read_bytes()
        result = self.run_preflight(config, journal_dir=self.APPLY_DIR)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn(f"DEPLOY_JOURNAL_DATA_DIR={self.APPLY_DIR}", result.stdout)
        self.assertEqual(config.read_bytes(), before)

    def test_preflight_rejects_unsafe_journal_dir(self):
        config = self.config("project/config/sys.pro.config", self.APP_BLOCK)
        result = self.run_preflight(config, journal_dir="/var/lib;touch /tmp/pwned")
        self.assertEqual(result.returncode, 1)
        self.assertIn("DEPLOY_JOURNAL_DATA_DIR 不安全", result.stderr)

    def gate_config(self, *blocks):
        return "[\n    " + ",\n    ".join(blocks) + "\n].\n"

    def release_fixture(self, release, version=60):
        """按 B-31 的真实 release 目录结构编译版本模块，不用声明值绕过侧加载。"""
        ebin = release / "lib/imboy_journal-1.0.0/ebin"
        ebin.mkdir(parents=True)
        src = self.root / "imboy_journal_wal_machine.erl"
        src.write_text(
            "-module(imboy_journal_wal_machine).\n-export([version/0]).\n"
            f"version() -> {version}.\n",
            encoding="utf-8",
        )
        subprocess.run(["erlc", "-o", str(ebin), str(src)], check=True)
        return release / "lib"

    def run_gate(self, case, sys_config_text, journal_dir=None, node_name=None):
        """启动前门禁原样本地执行：从 blue_green_deploy.sh 截取门禁片段（REKEY_FLAG 起、
        成功 ok 行止，含 boot_guard_run 与遗留事务 resume 重试），ssh_capture 换成本地
        bash，release 树是假的，守卫用仓库真身。返回 (进程结果, 版本目录)。"""
        self.require_escript()
        source = (ROOT / "scripts/lib/blue_green_deploy.sh").read_text(encoding="utf-8")
        start = source.index('REKEY_FLAG=""')
        tail = source[start:]
        gate = tail[: tail.index("\n", tail.index('ok "Journal 落盘存储身份校验通过'))]
        release = self.root / case / "release"
        self.release_fixture(release)
        vsn_dir = release / "releases/1.0.0"
        vsn_dir.mkdir(parents=True)
        (vsn_dir / "sys.config").write_text(sys_config_text, encoding="utf-8")
        bin_dir = self.root / case / "bin"
        bin_dir.mkdir()
        # 远端是 Linux；macOS 的 chmod 没有 --reference，垫片只认这一个形态。
        fake_chmod = bin_dir / "chmod"
        fake_chmod.write_text(
            "#!/usr/bin/env bash\n"
            'if [[ "$1" == --reference=* ]]; then\n'
            '  exec python3 -c \'import os, sys; os.chmod(sys.argv[2], os.stat(sys.argv[1]).st_mode & 0o7777)\' '
            '"${1#--reference=}" "$2"\n'
            "fi\n"
            "exec /bin/chmod \"$@\"\n",
            encoding="utf-8",
        )
        fake_chmod.chmod(0o755)
        # journal_store_hint 是门禁失败路径上的函数：一并从源码取出来。
        hint = source[source.index("journal_store_hint() {"):]
        hint = hint[: hint.index("\n}\n") + 3]
        harness = self.root / case / "gate.sh"
        harness.write_text(
            textwrap.dedent(
                f"""\
                set -Eeuo pipefail
                ssh_capture() {{ bash -c "$1"; }}
                ssh_exec() {{ bash -c "$1"; }}
                log()   {{ echo "LOG $*"; }}
                fail() {{ echo "FAIL $*" >&2; exit 1; }}
                ok()   {{ echo "OK $*"; }}
                OFFLINE_UPGRADE=0
                UPGRADE_MARKER=/unused/offline/marker
                UPGRADE_PENDING=0
                UPGRADE_HINT=""
                RELEASE_DIR='{release}'
                PROJECT_DIR='{ROOT}'
                JOURNAL_DATA_DIR='{journal_dir or ""}'
                NODE_NAME='{node_name or "prod_test"}'
                NODE_HOST='127.0.0.1'
                """
            )
            + hint
            + gate
            + "\n",
            encoding="utf-8",
        )
        env = dict(
            os.environ, PATH=f"{bin_dir}{os.pathsep}{os.environ.get('PATH', '')}"
        )
        result = subprocess.run(
            ["bash", str(harness)], capture_output=True, text=True, env=env
        )
        return result, vsn_dir

    def test_gate_without_override_keeps_config_and_prepares_dir(self):
        journal_dir = str(self.root / "journal")
        text = self.gate_config(
            self.APP_BLOCK, self.JOURNAL_BLOCK.replace("/var/lib/imboy/journal", journal_dir)
        )
        result, vsn_dir = self.run_gate("plain", text)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn(f"Journal 数据目录就绪: {journal_dir}", result.stdout)
        self.assertNotIn("来源", result.stdout)
        self.assertEqual(Path(journal_dir).stat().st_mode & 0o777, 0o700)
        self.assertEqual((vsn_dir / "sys.config").read_text(encoding="utf-8"), text)

    def test_gate_with_override_writes_dir_into_candidate_only(self):
        # 目录只写进候选 release 的 sys.config：整块缺失则补块，目录不同则替换，相同则不换文件。
        self.require_escript()
        block = self.JOURNAL_BLOCK.replace("/var/lib/imboy/journal", "{DIR}")
        for case, journal_block, source in (
            ("gap", None, "DEPLOY_JOURNAL_DATA_DIR"),
            ("same", block.replace("{DIR}", self.APPLY_DIR), "sys.pro.config"),
            ("other", block.replace("{DIR}", "/old/path"), "DEPLOY_JOURNAL_DATA_DIR"),
        ):
            with self.subTest(case=case):
                blocks = [self.APP_BLOCK] + ([journal_block] if journal_block else [])
                result, vsn_dir = self.run_gate(case, self.gate_config(*blocks), self.APPLY_DIR)
                self.assert_no_secret(result)
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertIn(f"（来源 {source}）", result.stdout)
                self.assertIn(f"Journal 数据目录就绪: {self.APPLY_DIR}", result.stdout)
                candidate = vsn_dir / "sys.config"
                text = candidate.read_text(encoding="utf-8")
                self.assertNotIn("/old/path", text)
                verdict = self.run_guard(candidate)
                self.assertEqual(verdict.returncode, 0, verdict.stdout + verdict.stderr)
                self.assertEqual(list(vsn_dir.glob(".sys.config.journal.*")), [])
                self.assertEqual(Path(self.APPLY_DIR).stat().st_mode & 0o777, 0o700)

    def test_gate_refuses_before_touching_candidate(self):
        # 无 override 且整块缺失：拒绝，候选原样、目录不建（真实部署里此时旧节点仍在线）。
        text = self.gate_config(self.APP_BLOCK)
        result, vsn_dir = self.run_gate("gap-plain", text)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1)
        self.assertIn("候选 sys.config 未通过启动前校验", result.stderr)
        self.assertIn("BOOT_CONFIG=FAIL journal_block_missing", result.stderr)
        self.assertEqual((vsn_dir / "sys.config").read_text(encoding="utf-8"), text)
        self.assertFalse((self.root / "journal").exists())
        # 有 override 但缺口不是目录能修的：同样拒绝，不留下半写文件或临时文件。
        text = self.gate_config(
            self.APP_BLOCK,
            '{imboy_journal, [{data_dir, "/old/path"}, {required_consumers, [<<"pg_projector">>]}]}',
        )
        result, vsn_dir = self.run_gate("consumer", text, self.APPLY_DIR)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1)
        self.assertIn("journal_consumer_not_required", result.stderr)
        self.assertEqual((vsn_dir / "sys.config").read_text(encoding="utf-8"), text)
        self.assertEqual(list(vsn_dir.glob(".sys.config.journal.*")), [])

    # 2026-12-15 第二次停机：Journal 的 Ra 成员属于落盘时的节点名，换了名字的候选打不开
    # 既有存储，库在 imboy_journal_cluster 启动处以 ra_member_config_mismatch 拒启——离线
    # 发布此时旧节点已停。
    OLD_NODE = "prod_old@127.0.0.1"

    def journal_store(self, store, node=OLD_NODE, retention=None):
        """落盘存储夹具，与 imboy_journal_cluster 的落盘形态一致：ra/<uid>/config 是 Ra 以
        ~p. 写的文本，identity/<cluster>.term 是 term_to_binary。"""
        machine = {
            "name": "imboy_journal",
            "max_events": 100000,
            "max_payload_bytes": 1048576,
            "max_read_page_size": 1000,
            "required_consumers": '[<<"postgres-projector-v1">>]',
            "max_pending_payload_bytes": 1073741824,
            "snapshot_interval": 1000,
            "max_dedup_entries": 1000000,
            "max_partitions": 100000,
        }
        machine.update(retention or {})
        config = (
            f"#{{cluster_name => imboy_journal,id => {{imboy_journal,'{node}'}},"
            f"initial_members => [{{imboy_journal,'{node}'}}],"
            "machine => {module,imboy_journal_wal_machine,#{"
            + ",".join(f"{k} => {v}" for k, v in machine.items())
            + "}},uid => <<\"UID1\">>}."
        )
        member = store / "ra" / "UID1"
        member.mkdir(parents=True)
        (member / "config").write_text(config, encoding="utf-8")
        # 与守卫自测 mv_wal_noop 形态相同：仅为版本扫描提供 ETF 字节，不当作可恢复 WAL。
        (store / ".imboy_journal_storage_format").write_bytes(b"wal-v1")
        wal = store / "ra/wal/0000000000000001.wal"
        wal.parent.mkdir()
        identity = store / "identity"
        identity.mkdir()
        script = self.root / "write_term.escript"
        script.write_text(
            "#!/usr/bin/env escript\n"
            "main([Path, Wal]) ->\n"
            "    Noop = term_to_binary({noop, #{ts => 1797426192000}, 58}),\n"
            '    ok = file:write_file(Wal, [<<"RAWA", 1:8, 0:32>>, Noop]),\n'
            "    ok = file:write_file(Path, term_to_binary(#{schema_version => 1, system => imboy_journal,\n"
            f"        cluster => imboy_journal, server_id => {{imboy_journal, '{node}'}},\n"
            f"        uid => <<\"UID1\">>, members => ['{node}']}}, [compressed])),\n"
            "    halt(0).\n",
            encoding="utf-8",
        )
        subprocess.run(
            ["escript", str(script), str(identity / "imboy_journal.term"), str(wal)], check=True,
        )

    @staticmethod
    def store_bytes(store):
        return sorted((p.relative_to(store), p.read_bytes()) for p in store.rglob("*") if p.is_file())

    def guard_with_node(self, config, node, lib=None):
        if lib is None:
            lib = self.root / "candidate/lib"
            if not lib.exists():
                self.release_fixture(lib.parent)
        return subprocess.run(
            ["escript", str(self.guard), "--node-name", node, "--release-lib-dir", str(lib),
             str(config), *self.REQUIRED_KEYS],
            capture_output=True, text=True,
        )

    def test_store_identity_is_bound_to_the_persisted_node_name(self):
        self.require_escript()
        store = self.root / "journal-store"
        self.journal_store(store)
        config = self.config(
            "store.config", self.APP_BLOCK,
            self.JOURNAL_BLOCK.replace("/var/lib/imboy/journal", str(store)),
        )
        config_before = config.read_bytes()
        store_before = self.store_bytes(store)
        same = self.guard_with_node(config, self.OLD_NODE)
        self.assertEqual(same.returncode, 0, same.stdout + same.stderr)
        self.assertIn("journal_machine_version=release=60 on_disk=58", same.stdout.splitlines())
        self.assertEqual(same.stdout.splitlines()[-1], f"JOURNAL_STORE=BOUND node={self.OLD_NODE}")
        renamed = self.guard_with_node(config, "prod_new@127.0.0.1")
        self.assert_no_secret(renamed)
        self.assertEqual(renamed.returncode, 1)
        self.assertEqual(
            renamed.stdout.splitlines()[-1],
            "BOOT_CONFIG=FAIL journal_member_node_mismatch "
            "persisted prod_old@127.0.0.1 candidate prod_new@127.0.0.1",
        )
        # 不给节点名的调用方（对配置真源的预检）不判落盘身份：输出契约不变。
        plain = self.run_guard(config)
        self.assertEqual(plain.returncode, 0, plain.stdout + plain.stderr)
        self.assertNotIn("JOURNAL_STORE=", plain.stdout)
        # 守卫对配置与落盘存储都只读。
        self.assertEqual(config.read_bytes(), config_before)
        self.assertEqual(self.store_bytes(store), store_before)

    def test_store_guard_rejects_unproven_or_older_release_and_missing_format(self):
        self.require_escript()
        current = self.release_fixture(self.root / "current")
        older = self.release_fixture(self.root / "older", version=57)
        for lib, reason in (
            (self.root / "missing/lib", "journal_machine_version_release_unknown"),
            (older, "journal_machine_version_ahead_of_release"),
            (current, "journal_storage_format_missing"),
        ):
            with self.subTest(reason=reason):
                store = self.root / reason
                self.journal_store(store)
                config = self.config(
                    f"{reason}.config", self.APP_BLOCK,
                    self.JOURNAL_BLOCK.replace("/var/lib/imboy/journal", str(store)),
                )
                if reason == "journal_storage_format_missing":
                    (store / ".imboy_journal_storage_format").unlink()
                before = self.store_bytes(store)
                result = self.guard_with_node(config, self.OLD_NODE, lib)
                self.assert_no_secret(result)
                self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
                self.assertIn(f"BOOT_CONFIG=FAIL {reason}", result.stdout)
                self.assertNotIn("JOURNAL_STORE=BOUND", result.stdout)
                self.assertEqual(before, self.store_bytes(store))

    def test_store_retention_change_is_refused_before_boot(self):
        # 库同样比对保留策略三项：候选改了 max_pending_payload_bytes 就打不开既有存储。
        self.require_escript()
        store = self.root / "journal-retention"
        self.journal_store(store, retention={"max_pending_payload_bytes": 536870912})
        block = self.JOURNAL_BLOCK.replace("/var/lib/imboy/journal", str(store)).replace(
            "    ]}", ",\n        {max_pending_payload_bytes, 1073741824}\n    ]}"
        )
        result = self.guard_with_node(self.config("retention.config", self.APP_BLOCK, block), self.OLD_NODE)
        self.assertEqual(result.returncode, 1)
        self.assertEqual(
            result.stdout.splitlines()[-1],
            "BOOT_CONFIG=FAIL journal_member_retention_mismatch max_pending_payload_bytes",
        )

    def test_gate_refuses_renamed_candidate_before_touching_anything(self):
        # 真实部署里此时旧节点仍在线：换名候选在门禁处被拒，处置指向落盘成员的节点名，
        # 候选配置与落盘存储零改动；同名候选放行并报出落盘身份。
        self.require_escript()
        store = self.root / "journal-store"
        self.journal_store(store)
        text = self.gate_config(
            self.APP_BLOCK, self.JOURNAL_BLOCK.replace("/var/lib/imboy/journal", str(store))
        )
        store_before = self.store_bytes(store)
        result, vsn_dir = self.run_gate("renamed", text, node_name="prod_new")
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1)
        self.assertIn("未启停任何节点", result.stderr)
        self.assertIn(
            "BOOT_CONFIG=FAIL journal_member_node_mismatch persisted prod_old@127.0.0.1 "
            "candidate prod_new@127.0.0.1",
            result.stderr,
        )
        self.assertIn("保持该发布提交派生名不变", result.stderr)
        self.assertIn("只有同宽且归属一致时才使用 api --offline", result.stderr)
        self.assertNotIn("DEPLOY_NODE_NAME=prod_old", result.stderr)
        self.assertNotIn("补齐配置真源", result.stderr)
        self.assertEqual((vsn_dir / "sys.config").read_text(encoding="utf-8"), text)
        self.assertEqual(self.store_bytes(store), store_before)
        # 目录由 .env.deploy 写入候选的形态：同样先拒，不留下半写的候选配置或临时文件。
        result, vsn_dir = self.run_gate(
            "renamed-apply", self.gate_config(self.APP_BLOCK), journal_dir=str(store), node_name="prod_new"
        )
        self.assertEqual(result.returncode, 1)
        self.assertIn("journal_member_node_mismatch", result.stderr)
        self.assertEqual((vsn_dir / "sys.config").read_text(encoding="utf-8"), self.gate_config(self.APP_BLOCK))
        self.assertEqual(list(vsn_dir.glob(".sys.config.journal.*")), [])
        result, _ = self.run_gate("same-name", text, node_name="prod_old")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn(
            f"Journal 落盘存储身份校验通过（候选节点 {self.OLD_NODE}）: BOUND node={self.OLD_NODE}",
            result.stdout,
        )

    def test_gate_reports_a_fresh_store(self):
        # 数据目录还没有落盘成员：候选以自己的节点名建库。
        journal_dir = str(self.root / "journal")
        text = self.gate_config(
            self.APP_BLOCK, self.JOURNAL_BLOCK.replace("/var/lib/imboy/journal", journal_dir)
        )
        result, _ = self.run_gate("fresh", text)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn(
            "Journal 落盘存储身份校验通过（候选节点 prod_test@127.0.0.1）: "
            f"NEW data_dir={journal_dir}",
            result.stdout,
        )

    def test_projector_callback_gap_is_rejected_and_filled_by_apply(self):
        # 2026-12-15 生产第二次拒启：Journal 块齐了，但 {imboy, Env} 缺 projector_callback。
        self.require_escript()
        without_callback = self.APP_BLOCK.replace("        " + self.CALLBACK + ",\n", "")
        config = self.config("callback.config", without_callback, self.JOURNAL_BLOCK)
        before = config.read_bytes()
        result = self.run_guard(config)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stdout.splitlines()[-1], "BOOT_CONFIG=FAIL projector_callback_missing")
        # --journal-data-dir 只修 Journal 可启动所需的配置：回调补进 {imboy, Env} 开头。
        result = self.apply(config)
        self.assert_no_secret(result)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(config.read_bytes(), before)
        target = self.root / "staged.config"
        target.touch(mode=0o600)
        result = self.apply(config, "--write", str(target))
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        text = target.read_text(encoding="utf-8")
        self.assertEqual(text.count(self.CALLBACK), 1)
        self.assertLess(text.index(self.CALLBACK), text.index("cs_widget_subject_key"))
        verdict = self.run_guard(target)
        self.assertEqual(verdict.returncode, 0, verdict.stdout + verdict.stderr)
        # 配了别的回调是显式决定：不覆盖、判定拒绝、不落盘。
        other = self.config(
            "other.config",
            self.APP_BLOCK.replace(self.CALLBACK, "{projector_callback, some_other_module}"),
            self.JOURNAL_BLOCK,
        )
        target = self.root / "staged-other.config"
        target.touch(mode=0o600)
        result = self.apply(other, "--write", str(target))
        self.assertEqual(result.returncode, 1)
        self.assertEqual(
            result.stdout.splitlines()[-1],
            "BOOT_CONFIG=FAIL projector_callback_unsupported some_other_module",
        )
        self.assertEqual(target.read_bytes(), b"")

    def test_env_dir_is_passed_to_blue_green_deploy(self):
        deploy = (ROOT / "scripts/imboy-deploy.sh").read_text(encoding="utf-8")
        self.assertIn(
            '"IMBOY_DEPLOY_JOURNAL_DATA_DIR=${DEPLOY_JOURNAL_DATA_DIR:-}"', deploy
        )


class SyncPinnedDepsTest(unittest.TestCase):
    """2026-12-15 生产回归：pin 升级在持久构建树里被 erlang.mk 静默忽略。"""

    # 桩 make：像 erlang.mk 一样只拉取缺失的依赖目录。FAIL_FIRST 模拟依赖源超时；
    # FETCH_DEPS_ONLY=none 模拟 fetch-deps 不覆盖的隐式依赖（按依赖目标才拉）；NO_RULE_FOR 模拟不在构建图里的依赖。
    STUB_MAKE = r"""#!/usr/bin/env bash
set -e
echo "$*" >> "$STUB_LOG"
n=$(($(cat "$STUB_COUNT" 2>/dev/null || echo 0) + 1))
echo "$n" > "$STUB_COUNT"
if [ "$n" -le "${FAIL_FIRST:-0}" ]; then
  echo "fatal: unable to access (simulated timeout)" >&2
  exit 128
fi
# erlang.mk 的 git 拉取：clone -n + checkout pin，目录已在则无事可做。
fetch_one() {
  local name=$1 line url ver
  line="$(grep -E "^dep_$name = git " include/deps.mk)" || return 0
  url="$(printf '%s\n' "$line" | awk '{print $4}')"
  ver="$(printf '%s\n' "$line" | awk '{print $5}')"
  [ -e "deps/$name" ] && return 0
  git clone -q -n "$url" "deps/$name"
  git -C "deps/$name" checkout -q "$ver"
}
if [ "$1" = fetch-deps ]; then
  [ "${FETCH_DEPS_ONLY:-all}" != none ] || exit 0
  while IFS= read -r line; do
    [[ "$line" =~ ^dep_([A-Za-z0-9_]+)\ =\ git\  ]] || continue
    fetch_one "${BASH_REMATCH[1]}"
  done < include/deps.mk
elif [[ "$1" == "$PWD"/deps/* ]]; then
  name="${1##*/}"
  case " ${NO_RULE_FOR:-} " in
    *" $name "*) echo "make: *** No rule to make target '$1'.  Stop." >&2; exit 2 ;;
  esac
  fetch_one "$name"
fi
"""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        base = Path(self.tmp.name)
        self.root = base / "repo"
        self.bin = base / "bin"
        for path in ("deps", ".erlang.mk/dep_built"):
            (self.root / path).mkdir(parents=True)
        (base / "remotes").mkdir()
        self.bin.mkdir()
        (self.bin / "make").write_text(self.STUB_MAKE)
        # 重试间隔不拖慢测试：脚本里的 sleep 走这个空桩。
        (self.bin / "sleep").write_text("#!/usr/bin/env bash\n")
        for stub in self.bin.iterdir():
            stub.chmod(0o755)
        self.log = base / "make.log"
        self.count = base / "make.count"
        self.script = ROOT / "scripts/lib/sync_pinned_deps.sh"
        self.new = {}

    def git(self, *args, cwd=None):
        env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_SYSTEM=os.devnull)
        cmd = ["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid", *args]
        return subprocess.run(cmd, cwd=cwd or self.root, env=env, check=True, capture_output=True, text=True).stdout.strip()

    def remote(self, name):
        """裸仓库当依赖源：master 指向新提交，新提交打 v2 标签；返回 (url, 旧提交)。"""
        work = Path(self.tmp.name) / f"{name}-work"
        work.mkdir()
        self.git("init", "-q", "-b", "master", str(work))
        (work / "a.erl").write_text("-module(a).\n")
        self.git("add", "a.erl", cwd=work)
        self.git("commit", "-qm", "old", cwd=work)
        old = self.git("rev-parse", "HEAD", cwd=work)
        (work / "a.erl").write_text("-module(a).\n% new\n")
        self.git("commit", "-qam", "new", cwd=work)
        self.new[name] = self.git("rev-parse", "HEAD", cwd=work)
        self.git("tag", "v2", cwd=work)
        repo = Path(self.tmp.name) / "remotes" / f"{name}.git"
        self.git("init", "-q", "--bare", str(repo))
        self.git("push", "-q", str(repo), "master", "v2", cwd=work)
        return repo.as_uri(), old

    def checkout(self, name, url, commit):
        self.git("clone", "-q", "-n", url, f"deps/{name}")
        self.git("checkout", "-q", commit, cwd=self.root / "deps" / name)
        (self.root / ".erlang.mk/dep_built" / name).touch()

    def pins(self, *lines):
        (self.root / "include").mkdir(exist_ok=True)
        (self.root / "include/deps.mk").write_text("".join(f"{line}\n" for line in lines))

    def run_sync(self, *args, fail_first=0, env=None):
        stub = {"STUB_LOG": str(self.log), "STUB_COUNT": str(self.count), "FAIL_FIRST": str(fail_first)}
        env = dict(os.environ, PATH=f"{self.bin}{os.pathsep}{os.environ['PATH']}", **stub, **(env or {}))
        return subprocess.run(["bash", str(self.script), *args], cwd=self.root, env=env, capture_output=True, text=True)

    def makes(self):
        return len(self.log.read_text().splitlines()) if self.log.exists() else 0

    def head(self, name):
        return self.git("rev-parse", "HEAD", cwd=self.root / "deps" / name)

    def alpha(self, stale=True):
        """一个依赖：stale 时检出停在旧提交，否则已在 pin（tag v2）。"""
        url, old = self.remote("alpha")
        self.pins(f"dep_alpha = git {url} v2")
        self.checkout("alpha", url, old if stale else self.new["alpha"])
        return url, old

    def test_everything_at_pin_is_a_noop(self):
        self.alpha(stale=False)
        result = self.run_sync()
        self.assertEqual((result.returncode, result.stdout, self.makes()), (0, "PIN_SYNC=OK checked=1\n", 0))

    def test_stale_checkout_is_refetched_at_the_pin(self):
        self.alpha()
        result = self.run_sync()
        self.assertIn("PIN_SYNC=REFETCH checked=1 ok=0 refetch=[alpha]", result.stdout)
        self.assertIn("PIN_SYNC=FETCHED attempts=1", result.stdout)
        self.assertEqual((result.returncode, self.head("alpha")), (0, self.new["alpha"]))
        # 旧模块的已构建戳一并清掉，随后的 make 一定重编。
        self.assertFalse((self.root / ".erlang.mk/dep_built/alpha").exists())

    def test_check_reports_drift_without_touching_anything(self):
        _url, old = self.alpha()
        result = self.run_sync("--check")
        self.assertEqual((result.returncode, result.stderr.count("PIN_SYNC=DRIFT checked=1 stale=[alpha]")), (1, 1))
        self.assertEqual((self.head("alpha"), self.makes()), (old, 0))
        self.assertTrue((self.root / ".erlang.mk/dep_built/alpha").exists())

    def test_transient_fetch_failure_is_retried(self):
        self.alpha()
        # 每轮先 fetch-deps 再按依赖目标补拉：前两次调用都失败，第二轮才到位。
        result = self.run_sync(fail_first=2)
        self.assertEqual((result.returncode, self.makes()), (0, 3))
        self.assertIn("PIN_SYNC=FETCHED attempts=2", result.stdout)
        self.assertEqual(self.head("alpha"), self.new["alpha"])

    def test_persistent_fetch_failure_fails_loudly_and_stays_pending(self):
        self.alpha()
        result = self.run_sync(fail_first=99)
        self.assertEqual((result.returncode, self.makes()), (1, 10))
        self.assertIn("PIN_SYNC=FETCH_FAILED attempts=5 stale=[none] pending=[alpha]", result.stderr)
        self.assertIn("simulated timeout", result.stderr)
        # 没拉到位的目录不留在 deps/ 里冒充依赖；也不因为「目录不存在」就报一致。
        self.assertFalse((self.root / "deps/alpha").exists())
        result = self.run_sync("--check")
        self.assertEqual(result.returncode, 1)
        self.assertIn("PIN_SYNC=DRIFT checked=1 stale=[none] pending=[alpha]", result.stderr)

    def test_rerun_resumes_the_pending_fetch(self):
        self.alpha()
        self.assertEqual(self.run_sync(fail_first=99).returncode, 1)
        result = self.run_sync()
        self.assertIn("PIN_SYNC=REFETCH checked=1 ok=0 refetch=[alpha]", result.stdout)
        self.assertIn("PIN_SYNC=FETCHED attempts=1", result.stdout)
        self.assertEqual((result.returncode, self.head("alpha")), (0, self.new["alpha"]))
        self.assertFalse((self.root / ".erlang.mk/pin-sync.pending").exists())
        result = self.run_sync("--check")
        self.assertEqual((result.returncode, result.stdout), (0, "PIN_SYNC=OK checked=1\n"))

    def test_pending_list_is_cleared_once_back_at_pin_by_another_route(self):
        url, _old = self.alpha()
        self.assertEqual(self.run_sync(fail_first=99).returncode, 1)
        # 名单里的依赖已被别的途径拉回（生产上 hex_core 是手工按依赖目标拉的）。
        self.checkout("alpha", url, self.new["alpha"])
        result = self.run_sync()
        self.assertEqual((result.returncode, result.stdout, self.makes()), (0, "PIN_SYNC=OK checked=1\n", 10))
        self.assertFalse((self.root / ".erlang.mk/pin-sync.pending").exists())

    def test_dep_fetch_deps_does_not_cover_is_fetched_by_its_make_target(self):
        # erlang.mk 的隐式依赖（hex_core）：fetch-deps 不会主动拉，按依赖目标才拉得到。
        self.alpha()
        result = self.run_sync(env={"FETCH_DEPS_ONLY": "none"})
        self.assertEqual((result.returncode, self.head("alpha")), (0, self.new["alpha"]))
        self.assertIn("PIN_SYNC=FETCHED attempts=1", result.stdout)
        self.assertIn(str(self.root / "deps" / "alpha"), self.log.read_text())

    def test_dep_without_a_make_rule_is_reported_absent(self):
        self.alpha()
        result = self.run_sync(env={"FETCH_DEPS_ONLY": "none", "NO_RULE_FOR": "alpha"})
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("PIN_SYNC=FETCHED attempts=1", result.stdout)
        self.assertIn("不在本次构建图、无需拉取: [alpha]", result.stdout)
        pending = self.root / ".erlang.mk/pin-sync.pending"
        self.assertFalse((self.root / "deps/alpha").exists() or pending.exists())

    def test_only_exact_git_pins_are_managed(self):
        url, old = self.remote("alpha")
        beta_url, _old = self.remote("beta")
        self.pins(
            f"dep_alpha = git {url} v2",
            f"dep_beta = git {beta_url} {self.new['beta']}",
            "dep_odd = git file:///nowhere/odd.git master extra",
            "dep_hexish = hex 1.2.3",
        )
        self.checkout("alpha", url, old)
        self.checkout("beta", beta_url, self.new["beta"])
        for name in ("odd", "hexish"):
            (self.root / "deps" / name).mkdir()
            (self.root / "deps" / name / "keep").touch()
        result = self.run_sync()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("PIN_SYNC=REFETCH checked=2 ok=1 refetch=[alpha]", result.stdout)
        self.assertTrue((self.root / "deps/odd/keep").exists())
        self.assertTrue((self.root / "deps/hexish/keep").exists())

    def test_release_build_syncs_pins_before_and_verifies_after(self):
        source = (ROOT / "scripts/lib/blue_green_deploy.sh").read_text(encoding="utf-8")
        steps = ("IMBOYENV=pro bash '$PROJECT_DIR/scripts/lib/sync_pinned_deps.sh'\n",
                 "bash scripts/lib/prepare_release_build.sh '$VSN'", "make rel RELX_TAR=0 RELX_OUTPUT_DIR=",
                 "bash '$PROJECT_DIR/scripts/lib/sync_pinned_deps.sh' --check")
        self.assertEqual([source.index(s) for s in steps], sorted(source.index(s) for s in steps))


# ---- `--ci` 严格入口 -----------------------------------------------------------
# quality.yml 的 Scripts registry guardrail job 以 `python3 <本文件> --ci` 运行本套件。
# 旧写法（unittest discover）在没有 Erlang 的 runner 上：绝大多数用例靠
# require_escript()/setUp 的 skip 让位，个别直接 FileNotFoundError 报错；即便给报错的
# 用例补上 skip 变成全绿，也证明不了用例真的执行过。严格入口不接受任何让位：工具先齐、
# 用例全跑，只认 test_relxpro_release_apps_match_relx_config 这一条精确例外
# （relxpro.config 被 .gitignore 覆盖，CI 检出里本就不存在）。
CI_REQUIRED_TOOLS = ("python3", "bash", "git", "erl", "escript", "erlc")
CI_ALLOWED_SKIP_ID = (
    f"{DeploymentScriptPathTest.__module__}.{DeploymentScriptPathTest.__name__}"
    f".{DeploymentScriptPathTest.test_relxpro_release_apps_match_relx_config.__name__}"
)
CI_ALLOWED_SKIP_REASON = "relxpro.config not present (untracked deploy-local file)"


def ci_leaf_tests(suite):
    """套件里的每个用例（套件可以嵌套）。"""
    for item in suite:
        if isinstance(item, unittest.TestSuite):
            yield from ci_leaf_tests(item)
        else:
            yield item


def ci_verdict(result, discovered):
    """严格裁决一次跑完的 unittest 结果对象；返回 (是否通过, 统计行, 拒绝原因)。"""
    reasons = []
    allowed_skips = 0
    unexpected = []
    for test, reason in result.skipped:
        if allowed_skips == 0 and test.id() == CI_ALLOWED_SKIP_ID and reason == CI_ALLOWED_SKIP_REASON:
            allowed_skips = 1
        else:
            unexpected.append(f"{test.id()} ({reason})")
    skipped = len(result.skipped)
    executed = result.testsRun - skipped
    stats = (
        f"discovered={discovered} run={result.testsRun} executed={executed}"
        f" allowed_skips={allowed_skips} unexpected_skips={len(unexpected)}"
        f" failures={len(result.failures)} errors={len(result.errors)}"
        f" expected_failures={len(result.expectedFailures)}"
        f" unexpected_successes={len(result.unexpectedSuccesses)}"
    )
    if discovered == 0:
        reasons.append("no tests discovered")
    if result.testsRun != discovered:
        reasons.append(f"ran {result.testsRun} of {discovered} discovered tests")
    if executed == 0:
        reasons.append("no test actually executed")
    if result.failures or result.errors:
        reasons.append(f"{len(result.failures)} failure(s), {len(result.errors)} error(s)")
    if result.expectedFailures:
        reasons.append(f"{len(result.expectedFailures)} expected failure(s) (xfail)")
    if result.unexpectedSuccesses:
        reasons.append(f"{len(result.unexpectedSuccesses)} unexpected success(es)")
    reasons.extend(f"unexpected skip: {item}" for item in unexpected)
    if allowed_skips and (ROOT / "relxpro.config").exists():
        reasons.append("allowed skip claims relxpro.config is absent, but it is present")
    return not reasons, stats, reasons


def run_ci():
    """`--ci` 入口：预检不过不进套件；任何静默让位都非零退出。"""
    missing = [tool for tool in CI_REQUIRED_TOOLS if shutil.which(tool) is None]
    if missing:
        print(f"DEPLOY_TEST_GATE=FAIL tools missing on PATH: {', '.join(missing)}")
        return 1
    suite = unittest.defaultTestLoader.loadTestsFromModule(sys.modules[__name__])
    discovered = sum(1 for _ in ci_leaf_tests(suite))
    result = unittest.TextTestRunner(verbosity=2).run(suite)
    passed, stats, reasons = ci_verdict(result, discovered)
    print(f"DEPLOY_TEST_GATE {stats}")
    for reason in reasons:
        print(f"DEPLOY_TEST_GATE=REJECT {reason}")
    print(f"DEPLOY_TEST_GATE={'PASS' if passed else 'FAIL'}")
    return 0 if passed else 1


if __name__ == "__main__":
    if sys.argv[1:] == ["--ci"]:
        sys.exit(run_ci())
    unittest.main()
