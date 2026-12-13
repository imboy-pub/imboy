from __future__ import annotations

import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from textwrap import dedent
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

    def run_pr_step(self, base: str, head: str, event_sha: str) -> subprocess.CompletedProcess[str]:
        # Replay the actual quality.yml run block. The PR identity guard lives in
        # this shell step, so invoking the checker alone cannot test a wrong checkout.
        # quality.yml derives parents from the merge commit itself and only
        # cross-checks the event payload SHAs (set -u: both must be provided).
        return self.run_workflow_step(".github", {
            "GITHUB_EVENT_NAME": "pull_request", "GITHUB_SHA": event_sha,
            "BASE_SHA": "HEAD^1", "PR_BASE_SHA": base, "PR_HEAD_SHA": head,
        })

    def run_atomgit_step(self, base: str, head: str, event: str = "MR") -> subprocess.CompletedProcess[str]:
        payload = self.root / "event.json"
        payload.write_text(json.dumps({
            "object_attributes": {}, "git_target_branch_commit_no": base, "git_commit_no": head,
        }))
        return self.run_workflow_step(".gitcode", {
            "ATOMGIT_EVENT_NAME": event, "ATOMGIT_EVENT_PATH": str(payload),
        })

    def run_workflow_step(self, provider: str, env: dict[str, str]) -> subprocess.CompletedProcess[str]:
        script_path = "scripts/checks/file_size_ratchet.py"
        workflow = SCRIPT.parents[2] / provider / "workflows/quality.yml"
        lines = workflow.read_text().splitlines()
        [gate] = [i for i, line in enumerate(lines) if f"python3 {script_path} " in line]
        start = max(i for i in range(gate) if lines[i].strip() == "run: |")
        indent = lines[start].index("run:")
        end = next(
            (i for i in range(gate + 1, len(lines))
             if lines[i].strip() and not lines[i].startswith(" " * (indent + 1))),
            len(lines),
        )
        command = dedent("\n".join(lines[start + 1 : end]))
        dest = self.root / script_path
        dest.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(SCRIPT, dest)
        return subprocess.run(
            ["bash", "-ec", command], cwd=self.root, text=True, capture_output=True,
            env={**os.environ, **env},
        )

    def test_production_boundary_1200_1201(self) -> None:
        base = self.commit("empty")
        self.write_lines("src/valid.erl", 1200)
        self.commit("at limit")
        self.assertEqual(0, self.run_gate(base).returncode)
        self.write_lines("src/new.erl", 1201)
        self.commit("new oversized")
        self.assertEqual(1, self.run_gate(base).returncode)

    def test_test_boundary_2000_2001(self) -> None:
        base = self.commit("empty")
        self.write_lines("test/valid_tests.erl", 2000)
        self.commit("at limit")
        self.assertEqual(0, self.run_gate(base).returncode)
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

    def test_listed_legacy_file_may_grow_up_to_its_ceiling(self) -> None:
        path = "src/api/websocket_handler.erl"
        self.write_lines(path, 1577)
        base = self.commit("base")
        self.write_lines(path, 1725)
        self.commit("grow within ceiling")
        self.assertEqual(0, self.run_gate(base).returncode)
        self.write_lines(path, 1800)
        self.commit("at ceiling")
        self.assertEqual(0, self.run_gate(base).returncode)
        self.write_lines(path, 1801)
        self.commit("above ceiling")
        result = self.run_gate(base)
        self.assertEqual(1, result.returncode)
        self.assertIn("1577 -> 1801 lines (limit 1200)", result.stderr)

    def test_ceiling_does_not_apply_to_new_or_unlisted_files(self) -> None:
        listed = "src/features/enterprise_business/infrastructure/eb_pg_store.erl"
        self.write_lines("src/small.erl", 10)
        base = self.commit("base")
        self.write_lines(listed, 1300)
        self.commit("listed path is new in this change")
        self.assertEqual(1, self.run_gate(base).returncode)
        self.write_lines("src/api/websocket_handler_extra.erl", 1300)
        self.commit("unlisted oversized file")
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

    def test_parallel_shrinks_merge_above_current_base(self) -> None:
        path = self.root / "src" / "legacy.erl"
        original = [f"% original {i}\n" for i in range(1500)]
        path.write_text("".join(original))
        ancestor = self.commit("1500 lines")
        self.git("branch", "feature")

        # Identical 200-line deletion, plus separate additions at opposite ends.
        common = original[:300] + original[500:]
        path.write_text("% main addition\n" * 100 + "".join(common))
        base = self.commit("main shrinks to 1400")
        self.git("switch", "feature")
        path.write_text("".join(common) + "% feature addition\n" * 50)
        feature = self.commit("feature shrinks to 1350")
        self.assertEqual(0, self.run_gate(ancestor).returncode)
        self.assertEqual(0, self.run_gate(base).returncode)

        self.git("switch", "main")
        self.git("merge", "--no-ff", "--no-edit", "feature")
        self.assertEqual([1400, 1350, 1450], [
            len(self.git("show", f"{ref}:src/legacy.erl").splitlines())
            for ref in (base, feature, "HEAD")
        ])
        merge = self.git("rev-parse", "HEAD").strip()
        merge_result = self.run_atomgit_step(base, feature)
        self.assertEqual(1, merge_result.returncode, merge_result.stderr)
        self.assertIn("1400 -> 1450", merge_result.stderr)
        self.assertEqual(2, self.run_atomgit_step(ancestor, feature).returncode)
        result = self.run_pr_step(base, feature, merge)
        self.assertEqual(1, result.returncode, result.stderr)
        self.assertIn("1400 -> 1450", result.stderr)
        stale_base = self.run_pr_step(ancestor, feature, merge)
        self.assertEqual(1, stale_base.returncode, stale_base.stderr)
        self.assertIn("1400 -> 1450", stale_base.stderr)
        self.assertEqual(2, self.run_pr_step(base, ancestor, merge).returncode)
        self.git("switch", "feature")
        self.assertEqual(2, self.run_pr_step(base, feature, merge).returncode)
        self.assertEqual(2, self.run_pr_step(base, feature, feature).returncode)
        source_result = self.run_atomgit_step(base, feature)
        self.assertEqual(1, source_result.returncode, source_result.stderr)
        self.assertIn("1400 -> 1450", source_result.stderr)

    def test_behind_feature_can_merge_with_shrinking_result(self) -> None:
        self.write_lines("src/legacy.erl", 1350)
        self.commit("ancestor")
        self.git("branch", "feature")
        self.write_lines("src/on_main.erl", 10)
        base = self.commit("main advances")
        self.git("switch", "feature")
        self.write_lines("src/legacy.erl", 1300)
        head = self.commit("shrink")
        self.git("switch", "main")
        self.git("merge", "--no-ff", "--no-edit", "feature")
        merge = self.git("rev-parse", "HEAD").strip()
        result = self.run_pr_step(base, head, merge)
        self.assertEqual(0, result.returncode, result.stderr)

    def test_atomgit_events_and_unrelated_checkout(self) -> None:
        base = self.commit("base")
        self.write_lines("src/current.erl", 12)
        head = self.commit("feature")
        self.assertEqual(0, self.run_atomgit_step(base, head, "pull_request").returncode)
        self.assertEqual(2, self.run_atomgit_step(base, head, "unknown").returncode)
        for event in ("push", "workflow_dispatch"):
            self.assertEqual(0, self.run_atomgit_step(base, head, event).returncode)
        self.git("checkout", "--detach", base)
        self.assertEqual(2, self.run_atomgit_step(base, head).returncode)

    def test_conflict_has_no_valid_merge_checkout(self) -> None:
        path = self.root / "src" / "conflict.erl"
        path.write_text("ancestor\n")
        self.commit("ancestor")
        self.git("branch", "feature")
        path.write_text("main\n")
        base = self.commit("main edit")
        self.git("switch", "feature")
        path.write_text("feature\n")
        head = self.commit("feature edit")
        self.git("switch", "main")
        with self.assertRaises(subprocess.CalledProcessError):
            self.git("merge", "--no-ff", "--no-edit", "feature")
        self.assertIn("src/conflict.erl", self.git("diff", "--name-only", "--diff-filter=U"))
        self.assertEqual(2, self.run_pr_step(base, head, base).returncode)
        self.git("merge", "--abort")
        self.git("switch", "feature")
        self.assertEqual(2, self.run_atomgit_step(base, head).returncode)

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
