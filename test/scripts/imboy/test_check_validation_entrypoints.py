#!/usr/bin/env python3
"""test_check_validation_entrypoints.py — NEW-12 清单门自测。

覆盖：临时仓 fixtures 上的全部拒绝规则（schema 枚举/必需键/未知键、独占无
cleanup、共享资源无锁、CI 未知命令棘轮双向、未登记脚本、Makefile 目标缺失、
重复 id、锁名 cleanup 不一致、证据记录缺 commit SHA / PASS 弱命令替换）、
GitHub Actions 输出定界符不误判 heredoc、真仓清单绿断言、登记簿解析等价。
"""
import json
import sys
import tempfile
import unittest
from pathlib import Path

import yaml

REPO = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(REPO / "scripts" / "checks" / "repository"))

import check_validation_entrypoints as guard  # noqa: E402

POLICY = "docs/reference/engineering/VERIFICATION_POLICY.md"
WORKFLOW = """\
name: quality
jobs:
  gate:
    runs-on: ubuntu-latest
    steps:
      - run: bash scripts/tool.sh
      - run: make smoke-target
"""


def base_manifest():
    return {
        "schema_version": 1,
        "rule": "NEW-12",
        "working_repo": "imboy",
        "record_schema": {"reference": POLICY},
        "entrypoints": [{
            "id": "tool-check",
            "purpose": "Fixture validation entrypoint.",
            "command": "bash scripts/tool.sh",
            "working_dir": ".",
            "prerequisites": {"bash": "any"},
            "toolchain": "bash",
            "resource_class": "cpu-light",
            "isolation": "none",
            "shared_resources": [],
            "concurrency": "parallel-safe",
            "cleanup": {"mode": "none", "reason": "read-only"},
            "evidence_outputs": ["step console log"],
            "ci_mapping": [{"workflow": ".github/workflows/quality.yml", "job": "gate"}],
        }],
        "unmapped_ci_commands": [
            {"command": "make:smoke-target", "reason": "fixture make target"},
        ],
    }


def build_repo(root: Path, manifest: dict | None = None, workflow: str = WORKFLOW) -> Path:
    (root / "docs/reference/engineering").mkdir(parents=True)
    (root / "docs/reference/engineering/VERIFICATION_POLICY.md").write_text("policy", encoding="utf-8")
    (root / "scripts/registry").mkdir(parents=True)
    (root / "scripts/registry/INVENTORY.yml").write_text(
        "- path: scripts/tool.sh\n  category: core\n  disposition: keep\n"
        '- path: scripts/extra.sh\n  category: core\n  disposition: keep\n',
        encoding="utf-8",
    )
    (root / "scripts/tool.sh").write_text("#!/usr/bin/env bash\n", encoding="utf-8")
    (root / "scripts/extra.sh").write_text("#!/usr/bin/env bash\n", encoding="utf-8")
    (root / "Makefile").write_text(
        ".PHONY: smoke-target\nsmoke-target:\n\techo hi\n", encoding="utf-8"
    )
    (root / ".github/workflows").mkdir(parents=True)
    (root / ".github/workflows/quality.yml").write_text(workflow, encoding="utf-8")
    (root / guard.DEFAULT_MANIFEST).write_text(
        yaml.safe_dump(manifest or base_manifest(), allow_unicode=True), encoding="utf-8"
    )
    return root


def mutated(**changes):
    data = base_manifest()
    entry = dict(data["entrypoints"][0])
    entry.update({key: value for key, value in changes.items() if key != "_entry_remove"})
    for key in changes.get("_entry_remove", []):
        entry.pop(key, None)
    data["entrypoints"][0] = entry
    for key, value in changes.items():
        if key.startswith("_entry_"):
            continue
        data[key] = value
    return data


class CheckPositiveTests(unittest.TestCase):
    def test_valid_fixture_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            errors = guard.run_check(build_repo(Path(tmp)))
            self.assertEqual([], errors, errors)

    def test_heredoc_body_creates_no_ratchet_obligation(self):
        workflow = WORKFLOW + (
            "  extra:\n"
            "    runs-on: ubuntu-latest\n"
            "    steps:\n"
            "      - run: |\n"
            "          python3 - <<'PY'\n"
            "          bash scripts/never_a_command.sh\n"
            "          PY\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            errors = guard.run_check(build_repo(Path(tmp), workflow=workflow))
            self.assertEqual([], errors, errors)

    def test_actions_output_delimiter_is_not_a_heredoc(self):
        workflow = (
            "name: q\njobs:\n  gate:\n    runs-on: ubuntu-latest\n    steps:\n"
            "      - run: |\n"
            "          echo \"list<<EOF\"\n"
            "          echo \"EOF\"\n"
            "          bash scripts/tool.sh\n"
            "      - run: make smoke-target\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            errors = guard.run_check(build_repo(Path(tmp), workflow=workflow))
            self.assertEqual([], errors, errors)


class CheckNegativeTests(unittest.TestCase):
    def check_fails(self, root):
        errors = guard.run_check(root)
        self.assertTrue(errors, "expected the mutation to fail the check")
        return errors

    def test_unknown_enum_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = mutated(resource_class="gpu-turbo")
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(any("resource_class" in error for error in errors), errors)

    def test_unknown_entry_key_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = mutated(lock_mechanism_typo="oops")
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(any("unknown keys" in error for error in errors), errors)

    def test_exclusive_without_cleanup_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = mutated(
                concurrency="exclusive", lock="fixture-lock", _entry_remove=["cleanup"],
            )
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(any("must declare cleanup" in error for error in errors), errors)

    def test_shared_resource_without_lock_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = mutated(
                concurrency="exclusive",
                shared_resources=["pg://127.0.0.1:4323 fixture"],
                _entry_remove=["lock"],
                cleanup={"mode": "none", "reason": "fixture owned by CI job"},
            )
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(any("without a lock" in error for error in errors), errors)

    def test_isolation_none_with_shared_resources_requires_exclusive(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = mutated(
                concurrency="parallel-safe",
                shared_resources=["pg://127.0.0.1:4323 fixture"],
            )
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(
                any("must not declare shared resources" in error for error in errors), errors
            )

    def test_shared_lock_with_inconsistent_cleanup_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = base_manifest()
            data["entrypoints"].append({
                "id": "tool-check-2",
                "purpose": "Second fixture entrypoint sharing the lock.",
                "command": "bash scripts/extra.sh",
                "working_dir": ".",
                "prerequisites": {"bash": "any"},
                "toolchain": "bash",
                "resource_class": "cpu-light",
                "isolation": "none",
                "shared_resources": ["fixture-shared-resource"],
                "concurrency": "exclusive",
                "lock": "fixture-lock",
                "cleanup": {"mode": "self", "detail": "different contract"},
                "evidence_outputs": ["step console log"],
                "ci_mapping": "local-only",
            })
            data["entrypoints"][0].update({
                "concurrency": "exclusive",
                "lock": "fixture-lock",
                "shared_resources": ["fixture-shared-resource"],
                "cleanup": {"mode": "none", "reason": "retained by design"},
            })
            root = build_repo(Path(tmp), data)
            workflow = root / ".github/workflows/quality.yml"
            workflow.write_text(
                workflow.read_text(encoding="utf-8")
                + "  extra:\n    runs-on: ubuntu-latest\n    steps:\n      - run: bash scripts/extra.sh\n",
                encoding="utf-8",
            )
            errors = self.check_fails(root)
            self.assertTrue(any("inconsistent cleanup" in error for error in errors), errors)

    def test_unregistered_script_path_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = build_repo(Path(tmp))
            (root / "scripts/unregistered.sh").write_text("#!/bin/sh\n", encoding="utf-8")
            data = yaml.safe_load((root / guard.DEFAULT_MANIFEST).read_text(encoding="utf-8"))
            data["entrypoints"][0]["command"] = "bash scripts/unregistered.sh"
            (root / guard.DEFAULT_MANIFEST).write_text(
                yaml.safe_dump(data), encoding="utf-8"
            )
            errors = self.check_fails(root)
            self.assertTrue(any("not registered" in error for error in errors), errors)

    def test_missing_makefile_target_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = build_repo(Path(tmp))
            data = yaml.safe_load((root / guard.DEFAULT_MANIFEST).read_text(encoding="utf-8"))
            data["entrypoints"][0]["command"] = "make no-such-target"
            data["unmapped_ci_commands"].append(
                {"command": "make:smoke-target-unused-x", "reason": "unused"}
            )
            (root / guard.DEFAULT_MANIFEST).write_text(
                yaml.safe_dump(data), encoding="utf-8"
            )
            # The workflow still invokes make:smoke-target, which is now neither
            # declared nor ratcheted — assert the make-target error is present.
            errors = self.check_fails(root)
            self.assertTrue(any("make target does not exist" in error for error in errors), errors)

    def test_duplicate_id_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = base_manifest()
            clone = dict(data["entrypoints"][0])
            clone["ci_mapping"] = "local-only"
            data["entrypoints"].append(clone)
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(any("duplicate id" in error for error in errors), errors)

    def test_unmapped_ci_command_absent_from_ratchet_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = build_repo(Path(tmp))
            workflow = root / ".github/workflows/quality.yml"
            workflow.write_text(
                workflow.read_text(encoding="utf-8")
                + "  extra:\n    runs-on: ubuntu-latest\n    steps:\n      - run: bash scripts/extra.sh\n",
                encoding="utf-8",
            )
            errors = self.check_fails(root)
            self.assertTrue(any("unknown CI validation command" in error for error in errors), errors)

    def test_stale_ratchet_line_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = base_manifest()
            data["unmapped_ci_commands"].append(
                {"command": "make:never-invoked", "reason": "stale"}
            )
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(any("stale" in error for error in errors), errors)

    def test_ci_mapping_must_match_actual_usage_both_ways(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = mutated(ci_mapping=[{"workflow": ".github/workflows/quality.yml", "job": "other"}])
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(any("never runs there" in error for error in errors), errors)

    def test_local_only_entry_invoked_by_ci_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = mutated(ci_mapping="local-only")
            errors = self.check_fails(build_repo(Path(tmp), data))
            self.assertTrue(any("local-only" in error for error in errors), errors)

    def test_unterminated_heredoc_is_a_hard_error(self):
        workflow = (
            "name: q\njobs:\n  gate:\n    runs-on: ubuntu-latest\n    steps:\n"
            "      - run: |\n"
            "          python3 - <<'PY'\n"
            "          bash scripts/tool.sh\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            errors = self.check_fails(build_repo(Path(tmp), workflow=workflow))
            self.assertTrue(any("unterminated heredoc" in error for error in errors), errors)


class RecordTests(unittest.TestCase):
    def record(self, **overrides):
        record = {
            "entrypoint_id": "tool-check",
            "command": "bash scripts/tool.sh",
            "exit_code": 0,
            "commit_sha": "a" * 40,
            "environment": {"otp": "28", "worktree": "clean"},
            "evidence_path": "evidence/tool/run.log",
            "verdict": "PASS",
        }
        record.update(overrides)
        return record

    def run_record(self, root, record, allow=()):
        path = root / "record.json"
        path.write_text(json.dumps(record), encoding="utf-8")
        return guard.main(
            ["record", str(path), "--repo-root", str(root),
             "--manifest", str(root / guard.DEFAULT_MANIFEST)] + list(allow)
        )

    def test_valid_pass_record_accepted(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(0, self.run_record(build_repo(Path(tmp)), self.record()))

    def test_missing_commit_sha_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            code = self.run_record(build_repo(Path(tmp)), self.record(commit_sha=None))
            self.assertEqual(1, code)

    def test_allow_commit_sha_accepts_missing_field(self):
        with tempfile.TemporaryDirectory() as tmp:
            record = self.record()
            del record["commit_sha"]
            code = self.run_record(build_repo(Path(tmp)), record, allow=["--allow", "commit_sha"])
            self.assertEqual(0, code)

    def test_allow_rejects_unwaivable_exit_code(self):
        with tempfile.TemporaryDirectory() as tmp:
            record = self.record()
            del record["exit_code"]
            code = self.run_record(build_repo(Path(tmp)), record, allow=["--allow", "exit_code"])
            self.assertEqual(1, code)

    def test_pass_with_substitute_command_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            code = self.run_record(
                build_repo(Path(tmp)),
                self.record(command="bash scripts/extra.sh", exit_code=0),
            )
            self.assertEqual(1, code)

    def test_pass_requires_declared_entrypoint(self):
        with tempfile.TemporaryDirectory() as tmp:
            code = self.run_record(
                build_repo(Path(tmp)), self.record(entrypoint_id=None)
            )
            self.assertEqual(1, code)

    def test_fail_record_allows_diagnostic_command(self):
        with tempfile.TemporaryDirectory() as tmp:
            code = self.run_record(
                build_repo(Path(tmp)),
                self.record(verdict="FAIL", command="bash scripts/extra.sh", exit_code=3),
            )
            self.assertEqual(0, code)


class RealRepositoryTests(unittest.TestCase):
    def test_real_manifest_passes(self):
        self.assertEqual([], guard.run_check(REPO), "real validation-entrypoints manifest must pass")

    def test_inventory_parser_matches_registry_guard(self):
        sys.path.insert(0, str(REPO / "scripts"))
        try:
            import check_scripts_registry as registry_guard
            expected = set(registry_guard.parse_inventory())
        finally:
            sys.path.pop(0)
        self.assertEqual(expected, guard.inventory_paths(REPO))


if __name__ == "__main__":
    unittest.main(verbosity=2)
