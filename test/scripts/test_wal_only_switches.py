import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPT = REPO / "scripts/checks/reliability/check_wal_only_switches.py"


def run(root: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(SCRIPT), str(root)], capture_output=True, text=True, check=False
    )


class WalOnlySwitchTests(unittest.TestCase):
    def make_tree(self, files: dict[str, str]) -> Path:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        (root / "src").mkdir()
        for name, body in files.items():
            (root / "src" / name).write_text(body, encoding="utf-8")
        return root

    def test_clean_tree_passes(self) -> None:
        root = self.make_tree({"ok.erl": "-module(ok).\n"})
        result = run(root)
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertIn("OK wal-switch-check", result.stdout)

    def test_action_wal_key_fails(self) -> None:
        root = self.make_tree(
            {"bad.erl": "-module(bad).\nf() -> application:get_env(imboy, c2g_action_wal, false).\n"}
        )
        result = run(root)
        self.assertEqual(1, result.returncode)
        self.assertIn("c2g_action_wal", result.stdout)

    def test_journal_switch_key_fails(self) -> None:
        root = self.make_tree(
            {"bad.erl": "-module(bad).\nf() -> application:get_env(imboy, journal_c2g_enabled, false).\n"}
        )
        result = run(root)
        self.assertEqual(1, result.returncode)
        self.assertIn("journal_c2g_enabled", result.stdout)

    def test_journal_app_level_switch_fails(self) -> None:
        root = self.make_tree(
            {"bad.erl": "-module(bad).\nf() -> application:get_env(imboy_journal, enabled, false).\n"}
        )
        result = run(root)
        self.assertEqual(1, result.returncode)
        self.assertIn("enabled", result.stdout)

    def test_worker_toggle_stays_out_of_scope(self) -> None:
        root = self.make_tree(
            {
                "worker.erl": (
                    "-module(worker).\n"
                    "f() -> application:get_env(imboy, attachment_delete_worker_enabled, false).\n"
                )
            }
        )
        result = run(root)
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)

    def test_repository_tree_has_no_wal_switch(self) -> None:
        result = run(REPO)
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)


if __name__ == "__main__":
    unittest.main()
