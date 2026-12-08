from __future__ import annotations

from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[2] / "scripts" / "checks" / "file_size_ratchet.py"


class BackendFileSizeRatchetTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.git("init", "-q", "-b", "main")
        self.git("config", "user.name", "Ratchet Test")
        self.git("config", "user.email", "ratchet@example.invalid")
        (self.root / "src").mkdir()
        (self.root / "test").mkdir()

    def tearDown(self) -> None:
        self.temp.cleanup()

    def git(self, *args: str) -> str:
        result = subprocess.run(
            ["git", "-C", str(self.root), *args],
            check=True,
            text=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        return result.stdout

    def write_lines(self, path: str, count: int) -> None:
        target = self.root / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text("x\n" * count, encoding="utf-8")

    def commit(self, message: str) -> str:
        self.git("add", ".")
        self.git("commit", "--allow-empty", "-qm", message)
        return self.git("rev-parse", "HEAD").strip()

    def run_gate(self, base: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [sys.executable, str(SCRIPT), "--root", str(self.root), "--base-ref", base],
            text=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )

    def test_production_boundary_1200_1201(self) -> None:
        self.write_lines("src/valid.erl", 1200)
        base = self.commit("base")
        self.write_lines("src/new.erl", 1201)
        self.commit("new oversized")
        self.assertEqual(1, self.run_gate(base).returncode)

    def test_test_boundary_2000_2001(self) -> None:
        self.write_lines("test/valid_tests.erl", 2000)
        base = self.commit("base")
        self.write_lines("test/new_tests.erl", 2001)
        self.commit("new oversized test")
        self.assertEqual(1, self.run_gate(base).returncode)

    def test_existing_oversized_file_may_shrink(self) -> None:
        self.write_lines("src/legacy.erl", 1300)
        base = self.commit("base")
        self.write_lines("src/legacy.erl", 1250)
        self.commit("shrink")
        self.assertEqual(0, self.run_gate(base).returncode)

    def test_existing_oversized_file_may_not_grow(self) -> None:
        self.write_lines("test/legacy_tests.erl", 2100)
        base = self.commit("base")
        self.write_lines("test/legacy_tests.erl", 2101)
        self.commit("grow")
        self.assertEqual(1, self.run_gate(base).returncode)

    def test_parallel_prs_only_exceed_limit_after_merge(self) -> None:
        module = self.root / "src" / "parallel.erl"
        initial = "".join(f"line {i}\n" for i in range(1190))
        module.write_text(initial, encoding="utf-8")
        fork = self.commit("fork")
        self.git("checkout", "-qb", "feature")
        module.write_text("top\n" * 10 + initial, encoding="utf-8")
        self.commit("add at start")
        self.assertEqual(0, self.run_gate(fork).returncode)
        self.git("checkout", "-q", "main")
        module.write_text(initial + "bottom\n" * 10, encoding="utf-8")
        target = self.commit("add at end")
        self.assertEqual(0, self.run_gate(fork).returncode)
        self.git("merge", "--no-ff", "-qm", "test merge", "feature")
        self.assertEqual(target, self.git("rev-parse", "HEAD^1").strip())
        gate = self.run_gate("HEAD^1")
        self.assertEqual(1, gate.returncode)
        self.assertIn("1200 -> 1210", gate.stderr)

    def test_multi_commit_push_uses_previous_tip(self) -> None:
        before = self.commit("push starting point")
        self.write_lines("src/big.erl", 1201)
        self.commit("introduce new debt")
        self.write_lines("src/other.erl", 1)
        self.commit("last pushed commit")
        self.assertEqual(0, self.run_gate("HEAD^1").returncode)
        self.assertEqual(1, self.run_gate(before).returncode)
        self.assertEqual(2, self.run_gate("").returncode)

    def test_same_class_rename_retains_only_previous_size(self) -> None:
        self.write_lines("src/original.erl", 1250)
        base = self.commit("legacy")
        renamed = "src/新 文件.erl"
        self.git("mv", "src/original.erl", renamed)
        self.commit("rename")
        self.assertEqual(0, self.run_gate(base).returncode)
        self.write_lines(renamed, 1251)
        self.commit("grow")
        self.assertEqual(1, self.run_gate(base).returncode)

    def test_move_from_tests_to_production_has_new_limit(self) -> None:
        self.write_lines("test/old.erl", 1500)
        base = self.commit("test module")
        self.git("mv", "test/old.erl", "src/new.erl")
        self.commit("move to production")
        self.assertEqual(1, self.run_gate(base).returncode)

    def test_missing_revision_or_blob_blocks(self) -> None:
        base = self.commit("empty")
        self.write_lines("src/new.erl", 25)
        self.commit("add")
        self.assertEqual(2, self.run_gate("missing-ref").returncode)
        oid = self.git("rev-parse", "HEAD:src/new.erl").strip()
        (self.root / ".git" / "objects" / oid[:2] / oid[2:]).unlink()
        self.assertEqual(2, self.run_gate(base).returncode)

    def test_generated_protobuf_is_excluded(self) -> None:
        base = self.commit("base")
        self.write_lines("src/imboy_pb.erl", 5000)
        self.write_lines("src/textguard_pb.erl", 5000)
        self.commit("generated imboy protobuf")
        self.write_lines("src/textguard_pb.erl", 5000)
        self.commit("generated textguard protobuf")
        self.assertEqual(0, self.run_gate(base).returncode)

    def test_unchanged_legacy_oversized_file_does_not_block(self) -> None:
        self.write_lines("test/legacy_tests.erl", 2100)
        base = self.commit("base")
        self.write_lines("src/small.erl", 10)
        self.commit("unrelated")
        self.assertEqual(0, self.run_gate(base).returncode)


if __name__ == "__main__":
    unittest.main(verbosity=2)
