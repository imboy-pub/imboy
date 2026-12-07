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
        self.git("init", "-q")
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
