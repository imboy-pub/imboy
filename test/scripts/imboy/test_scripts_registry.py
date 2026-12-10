#!/usr/bin/env python3
"""scripts/check_scripts_registry.py 的自测（S2-07）。

覆盖：INVENTORY.yml 解析、引用正则的跨仓路径排除、历史档案豁免、
预期引用豁免表、归档隔离的静态断言。
"""
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(REPO / "scripts"))

import check_scripts_registry as guard  # noqa: E402


class TestInventoryParsing(unittest.TestCase):
    def test_inventory_parses_and_complete(self):
        inv = guard.parse_inventory()
        self.assertGreater(len(inv), 400, f"登记条目过少：{len(inv)}")
        for path, fields in inv.items():
            self.assertIn("category", fields, f"{path} 缺 category")
            self.assertIn(fields["category"],
                          ("core", "optional", "acceptance", "archived", "unknown"),
                          f"{path} category 非法：{fields.get('category')}")
            self.assertIn(fields.get("disposition", ""),
                          ("keep", "move", "merge", "archive", "delete"),
                          f"{path} disposition 非法")


class TestRefRegex(unittest.TestCase):
    def test_explicit_command_path_matched(self):
        self.assertEqual(
            guard.COMMAND_REF_RX.findall("bash scripts/backup_pg.sh"),
            ["scripts/backup_pg.sh"],
        )

    def test_non_command_mentions_and_cross_repo_paths_ignored(self):
        for line in (
            "见 `imboyapp/scripts/build_play_aab.sh`",
            "委托 `../imboyapp/scripts/regen_protobuf.sh`",
            "服务器路径 /opt/imboy/scripts/rotate_secrets.sh",
            "覆盖 `test/scripts/test_repository_hygiene.py`",
        ):
            self.assertEqual(guard.COMMAND_REF_RX.findall(line), [], line)

    def test_controller_escript_matched(self):
        self.assertEqual(
            guard.COMMAND_REF_RX.findall("escript scripts/imboy_ctl db ping"),
            ["scripts/imboy_ctl"],
        )


class TestActiveScriptReferenceScan(unittest.TestCase):
    def test_active_sources_are_inventoried(self):
        sources = guard.script_source_files()
        self.assertIn("scripts/lib/blue_green_deploy.sh", sources)
        self.assertIn("test/acceptance/customer_service/customer_service_feature_matrix.sh", sources)
        self.assertIn("test/scripts/imboy/customer_service_migration_gate_test.sh", sources)
        self.assertIn("test/scripts/test_write_agent_hub_e2e_evidence.py", sources)
        self.assertNotIn("scripts/check_scripts_registry.py", sources)

    def test_real_missing_command_path_fails(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "scripts/ops").mkdir(parents=True)
            (root / "scripts/ops/real_tool.escript").write_text("% real")
            content = (
                "escript scripts/ops/real_tool.escript\n"
                "escript scripts/ops/missing_tool.escript\n"
            )
            self.assertEqual(
                ["scripts/ops/missing_tool.escript"],
                guard.broken_script_references("scripts/lib/deploy.sh", content, root),
            )

    def test_variable_prefixed_invocation_is_checked(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "scripts/release").mkdir(parents=True)
            content = 'python3 "$PROJECT_ROOT/scripts/release/missing.py"\n'
            self.assertEqual(
                ["scripts/release/missing.py"],
                guard.broken_script_references("scripts/lib/deploy.sh", content, root),
            )

    def test_fixture_strings_and_globs_are_not_invocations(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            content = (
                'fixture = "scripts/not_a_real_fixture.py"\n'
                '# bash scripts/comment_only_missing.sh\n'
                'echo "usage: bash scripts/echo_only_missing.sh"\n'
                'bash scripts/check_*.sh\n'
                'echo "test/fixtures/message.json"\n'
            )
            self.assertEqual(
                [], guard.broken_script_references("scripts/lib/test.sh", content, root)
            )


class TestHistoryExemption(unittest.TestCase):
    def test_history_files_exempt(self):
        for f in ("docs/design/2026-10-11-unified-delivery-closeout/plan-v1.md",
                  "docs/plans/2026-10-13-limiter-v1-local-evidence-and-plan.md",
                  "docs/architecture/attachment-lifecycle-v5/evidence/current-baseline.json",
                  "docs/design/x/materials-index.json",
                  "docs/engineering/erlang-performance-audit.md",
                  "docs/engineering/erlang-testing-gap-analysis.md"):
            self.assertRegex(f, guard.HISTORY_RX, f)

    def test_live_docs_not_exempt(self):
        for f in ("docs/engineering/engineering-guardrails.md",
                  "docs/guides/operations/deployment/compose-operations.md",
                  "scripts/README.md"):
            self.assertNotRegex(f, guard.HISTORY_RX, f)


class TestBareNameResolution(unittest.TestCase):
    """3b 无扩展名引用：解析/豁免/跳过规则。"""

    def _scan(self, text, fname="docs/x.md"):
        errs = []
        # 复用 main() 的 3b 逻辑代价高，直接对公开常量做最小行为验证：
        # 用 guard.REF_RX/bare_rx 的 findall + 与 main 相同的判定序列太耦合，
        # 这里验证正则本身的关键行为。
        hits = guard.REF_RX.findall(text)
        bares = guard.BARE_REF_RX.findall(text)
        return hits, bares

    def test_glob_prefix_not_flagged(self):
        # bare_rx 应捕获完整 glob（含 *），供后续 "*" 过滤
        _, bares = self._scan("既有 Bench：`scripts/cache_*_bench.erl` ×5、`scripts/check_*.sh`")
        self.assertEqual(len(bares), 2, bares)
        self.assertTrue(all("*" in b for b in bares), bares)
        self.assertEqual(guard.broken_script_references(
            "docs/x.md", "既有 Bench：`scripts/cache_*_bench.erl` ×5、`scripts/check_*.sh`",
            root=Path("/tmp/nonexistent-imboy-test-root")
        ), [])

    def test_dotfile_and_cross_repo_excluded(self):
        _, bares = self._scan("透传给 `deploy/install.sh`、写入 `imboy/scripts/.env.deploy` 与 `scripts/.env.deploy`")
        crossed = [b for b in bares if "imboy/scripts" in b]
        self.assertEqual(crossed, [], bares)  # 他仓前缀被负向断言排除

    def test_erl_crashdump_resolves_via_suffix(self):
        ref = "scripts/ops/diagnostics/erl_crashdump_analyzer"
        root = guard.ROOT
        self.assertFalse((root / ref).exists())
        self.assertTrue(any((root / (ref + s)).exists()
                            for s in (".sh", ".py", ".escript")))


class TestExpectedRel(unittest.TestCase):
    def test_contributing_entry_present(self):
        self.assertIn(("CONTRIBUTING.md", "scripts/generate_error_code.dart"),
                      guard.EXPECTED_REL)


class TestArchiveIsolation(unittest.TestCase):
    def test_no_flow_file_references_archive(self):
        flow = set()
        for pat in ("Makefile", "include/*.mk", ".github/workflows/*.yml",
                    "deploy/install.sh", "deploy/preflight.sh", "deploy/cron/*",
                    "deploy/helm/templates/*.yaml", "Dockerfile*", "docker-compose*.yml"):
            flow.update(guard.glob_tracked(pat))
        for f in sorted(flow):
            text = (REPO / f).read_text(encoding="utf-8", errors="replace")
            self.assertNotIn("scripts/archive/", text, f"{f} 引用了归档工具")


if __name__ == "__main__":
    unittest.main(verbosity=2)
