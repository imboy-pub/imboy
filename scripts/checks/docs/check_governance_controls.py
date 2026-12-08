#!/usr/bin/env python3
"""Fail-closed governance checks for required gates, test assurance and baselines."""
from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
from pathlib import Path

import yaml


def load_yaml(path: Path):
    with path.open(encoding="utf-8") as stream:
        return yaml.safe_load(stream)


def audit_workflow_bypasses(root: Path) -> list[str]:
    registry_path = root / "docs/reference/engineering/rule-registry.yml"
    try:
        registry = load_yaml(registry_path)
    except (OSError, yaml.YAMLError) as exc:
        return [f"registry unavailable: {exc}"]
    if not isinstance(registry, dict) or not isinstance(registry.get("rules"), list):
        return ["registry must contain a rules list"]

    errors = []
    for rule in registry["rules"]:
        if not isinstance(rule, dict):
            errors.append("registry contains a malformed rule entry")
            continue
        enforcement = rule.get("enforcement") or {}
        if not isinstance(enforcement, dict):
            errors.append(f"{rule.get('id')}: malformed enforcement mapping")
            continue
        if enforcement.get("level") != "ci_blocking" or not enforcement.get("workflow"):
            continue
        workflow_rel = str(enforcement["workflow"])
        workflow_path = (root / workflow_rel).resolve()
        if not workflow_path.is_relative_to(root.resolve()) or not workflow_path.is_file():
            errors.append(f"{rule.get('id')}: workflow missing or outside repo: {workflow_rel}")
            continue
        try:
            workflow = load_yaml(workflow_path)
        except (OSError, yaml.YAMLError) as exc:
            errors.append(f"{rule.get('id')}: invalid workflow YAML: {exc}")
            continue
        if not isinstance(workflow, dict):
            errors.append(f"{rule.get('id')}: workflow root must be a mapping")
            continue
        job_name = enforcement.get("job")
        if not job_name:
            continue
        jobs = workflow.get("jobs") or {}
        job = jobs.get(job_name) if isinstance(jobs, dict) else None
        if not isinstance(job, dict):
            errors.append(f"{rule.get('id')}: blocking job missing: {job_name}")
            continue
        prefix = f"{rule.get('id')} ({workflow_rel}/{job_name})"
        if job.get("continue-on-error") is True:
            errors.append(f"{prefix}: job-level continue-on-error bypass")
        if str(job.get("if", "")).strip().lower() in {"false", "$" + "{{ false }}"}:
            errors.append(f"{prefix}: job has unconditional false condition")
        command = enforcement.get("command")
        command_seen = command is None
        steps = job.get("steps") or []
        if not isinstance(steps, list):
            errors.append(f"{prefix}: job steps must be a list")
            continue
        for step in steps:
            if not isinstance(step, dict):
                errors.append(f"{prefix}: malformed workflow step")
                continue
            name = str(step.get("name", "<unnamed>"))
            if step.get("continue-on-error") is True:
                errors.append(f"{prefix}: step {name!r} sets continue-on-error")
            if str(step.get("if", "")).strip().lower() in {"false", "$" + "{{ false }}"}:
                errors.append(f"{prefix}: step {name!r} has unconditional false condition")
            run = step.get("run")
            if isinstance(run, str) and command:
                command_seen |= command in run
                for line in run.splitlines():
                    if command in line and re.search(r"\|\|\s*(?:true|exit\s+0)\b", line):
                        errors.append(f"{prefix}: mapped command masked by success fallback in {name!r}")
        if command and not command_seen:
            errors.append(f"{prefix}: mapped command is not invoked: {command}")
    return errors


def changed_paths(root: Path, base: str, head: str) -> list[tuple[str, str]]:
    proc = subprocess.run(
        ["git", "-C", str(root), "diff", "--name-status", "-z", "--find-renames",
         f"{base}...{head}"],
        check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
    )
    fields = [item.decode("utf-8") for item in proc.stdout.split(b"\0") if item]
    result: list[tuple[str, str]] = []
    index = 0
    while index < len(fields):
        status = fields[index]
        index += 1
        if status.startswith(("R", "C")):
            if index + 1 >= len(fields):
                raise RuntimeError("incomplete rename/copy record")
            result.extend([("D", fields[index]), ("A", fields[index + 1])])
            index += 2
        else:
            if index >= len(fields):
                raise RuntimeError("incomplete diff record")
            result.append((status, fields[index]))
            index += 1
    return result


_TEST_DIRS = {"test", "tests", "__tests__", "integration_test", "integration_tests", "spec", "specs"}
_TEST_SUFFIXES = (
    "_test.erl", "_tests.erl", "_test.py", "_tests.py", "_test.sh", "_test.dart",
    "_test.go", "_spec.rb", ".test.py", ".test.js", ".test.jsx", ".test.ts",
    ".test.tsx", ".test.mjs", ".test.cjs", ".spec.js", ".spec.jsx", ".spec.ts",
    ".spec.tsx", ".spec.mjs", ".spec.cjs",
)


def is_test(path: str) -> bool:
    normalized = path.replace("\\", "/")
    name = Path(normalized).name.lower()
    if any(part.lower() in _TEST_DIRS for part in normalized.split("/")):
        return True
    if name.startswith("test_") or name.startswith("test.") or name.endswith(_TEST_SUFFIXES):
        return True
    return bool(re.fullmatch(r".+_test\.go", name))


def is_coverage_config(path: str) -> bool:
    normalized = path.replace("\\", "/").lower()
    name = Path(normalized).name
    if "coverage" in normalized or "coveralls" in name:
        return True
    return name in {
        ".coveragerc", "lcov.info", "sonar-project.properties",
        "codecov.yml", "codecov.yaml", ".nycrc", ".nycrc.json",
    }


def is_baseline(path: str) -> bool:
    """Recognize ratchet baselines by path/name, not a narrow directory allowlist."""
    normalized = path.replace("\\", "/").lower()
    name = Path(normalized).name
    if name == "baseline-change-records.yml":
        return False  # approval evidence ledger is not itself a generated baseline
    return (
        "baseline" in name
        or name in {"dialyzer.baseline", ".gradualizer-baseline.txt"}
        or name.endswith(".baseline")
    )


# Catch assertion statements/macros and common assertion APIs across the three stacks.
# This is deliberately conservative: a possible assertion deletion requires review;
# it never attempts to decide whether the removed assertion was redundant.
_REMOVED_ASSERTION = re.compile(
    r"(?:"
    r"\?assert[A-Za-z_0-9]*"                         # EUnit/Common Test macros
    r"|\bassert[A-Za-z_0-9]*\s*(?:\(|\b|!)"          # assert, assertEqual, assert!, assert_called...
    r"|\b(?:expect|expectLater|verify|verifyAll|should|require|fail)\s*\("
    r"|\b(?:EXPECT|ASSERT)_[A-Z_]+\s*\("             # GoogleTest/C++ macros
    r"|\b(?:t|tc)\.(?:Error|Errorf|Fatal|Fatalf)\s*\("  # Go testing assertions
    r"|\bAssertions?\.(?:assert|fail)[A-Za-z_0-9]*\s*\("
    r")"
)


def removed_test_assertions(root: Path, base: str, head: str,
                            changes: list[tuple[str, str]]) -> bool:
    modified_tests = [path for status, path in changes if status == "M" and is_test(path)]
    if not modified_tests:
        return False
    proc = subprocess.run(
        ["git", "-C", str(root), "diff", "--unified=0", f"{base}...{head}", "--", *modified_tests],
        check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
    )
    return any(
        line.startswith("-") and not line.startswith("---") and _REMOVED_ASSERTION.search(line[1:])
        for line in proc.stdout.splitlines()
    )


def _pull_request_payload(event: dict | None) -> dict:
    if not isinstance(event, dict):
        return {}
    payload = event.get("pull_request")
    return payload if isinstance(payload, dict) else {}


def validate_baseline_record(root: Path, paths: set[str], body: str,
                             base: str | None = None, head: str | None = None) -> list[str]:
    matches = re.findall(r"(?im)^\s*Baseline change record:\s*([A-Z][A-Z0-9_-]+)\s*$", body)
    if len(matches) != 1:
        return ["baseline changes require exactly one 'Baseline change record: <ID>'"]
    try:
        data = load_yaml(root / "docs/reference/engineering/baseline-change-records.yml")
    except (OSError, yaml.YAMLError) as exc:
        return [f"baseline change record file unavailable: {exc}"]
    if not isinstance(data, dict) or data.get("schema_version") != 1 or not isinstance(data.get("records"), list):
        return ["baseline change record ledger must use schema_version 1 and a records list"]

    records = data["records"]
    if any(not isinstance(record, dict) for record in records):
        return ["baseline change record ledger contains a malformed record"]
    all_ids = [record.get("id") for record in records]
    if any(not isinstance(record_id, str) or not record_id for record_id in all_ids):
        return ["baseline change record IDs must be non-empty strings"]
    if len(all_ids) != len(set(all_ids)):
        return ["baseline change record IDs must be unique"]

    record_id = matches[0]
    selected = [record for record in records if record.get("id") == record_id]
    if len(selected) != 1:
        return [f"baseline record {record_id!r} must exist exactly once"]
    record = selected[0]
    required = ("files", "reason", "linked_issue", "owner", "reviewer",
                "before_sha", "after_sha", "generated_by", "summary")
    errors = [f"baseline record {record_id} missing {field}"
              for field in required if not record.get(field)]

    declared_value = record.get("files")
    if not isinstance(declared_value, list) or not all(
        isinstance(item, str) and item.strip() for item in declared_value
    ):
        errors.append(f"baseline record {record_id} files must be a list of exact paths")
        declared: set[str] = set()
    else:
        declared = set(declared_value)
        if len(declared) != len(declared_value):
            errors.append(f"baseline record {record_id} files must not contain duplicates")
    if declared != paths:
        errors.append(
            f"baseline record {record_id} files must exactly match changed baselines; "
            f"does not cover changed file set (missing={sorted(paths - declared)}, "
            f"unexpected={sorted(declared - paths)})"
        )

    for field in ("before_sha", "after_sha"):
        value = record.get(field)
        if value and not re.fullmatch(r"[0-9a-f]{40}", str(value)):
            errors.append(f"baseline record {record_id} {field} must be a 40-character Git SHA")
    if base and record.get("before_sha") != base:
        errors.append(f"baseline record {record_id} before_sha must equal the PR base commit")
    if head and record.get("after_sha") != head:
        errors.append(f"baseline record {record_id} after_sha must equal the PR head commit")
    return errors


def validate_change_approvals(root: Path, changes: list[tuple[str, str]], event: dict | None,
                              assertions_removed: bool = False, base: str | None = None,
                              head: str | None = None) -> list[str]:
    pr = _pull_request_payload(event)
    labels_value = pr.get("labels") or []
    labels = {
        label.get("name", "") for label in labels_value if isinstance(label, dict)
    } if isinstance(labels_value, list) else set()
    body = str(pr.get("body") or "")
    deleted_tests = {path for status, path in changes if status == "D" and is_test(path)}
    coverage = {path for _, path in changes if is_coverage_config(path)}
    baselines = {path for _, path in changes if is_baseline(path)}
    errors: list[str] = []
    changed = {path for _, path in changes}
    baseline_ledger = "docs/reference/engineering/baseline-change-records.yml"
    ledger_changed = baseline_ledger in changed
    if ledger_changed and not baselines:
        errors.append(
            "baseline change record ledger cannot be changed without a matching protected baseline file update"
        )

    if "docs/reference/engineering/rule-registry.yml" in changed:
        if not ({"scripts/checks/docs/check_rule_registry.py",
                 "scripts/checks/docs/check_governance_controls.py"} & changed):
            errors.append("Rule Registry changes must update a checker in the same PR")
        if not ({"test/scripts/test_rule_registry.py",
                 "test/scripts/test_governance_controls.py"} & changed):
            errors.append("Rule Registry changes must update positive/negative validator tests in the same PR")
        if not re.search(r"(?im)^\s*Rule IDs changed:\s*\S+", body):
            errors.append("Rule Registry changes require 'Rule IDs changed:' in the PR body")

    if deleted_tests or coverage or assertions_removed:
        if "test-assurance-approved" not in labels:
            errors.append("test deletion/assertion removal/coverage config change requires maintainer label test-assurance-approved")
        if not re.search(r"(?im)^\s*Test assurance rationale:\s*\S+", body):
            errors.append("test deletion/assertion removal/coverage config change requires non-empty Test assurance rationale")

    if baselines:
        if "ratchet-baseline-approved" not in labels:
            errors.append("baseline change requires maintainer label ratchet-baseline-approved")
        errors.extend(validate_baseline_record(root, baselines, body, base, head))
    return errors


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo-root", type=Path, default=Path("."))
    args = parser.parse_args()
    root = args.repo_root.resolve()
    errors = audit_workflow_bypasses(root)
    base = os.getenv("BASE_SHA", "").strip()
    head = os.getenv("HEAD_SHA", "").strip()

    if bool(base) != bool(head):
        errors.append("BLOCKED: BASE_SHA and HEAD_SHA must both be set or both be absent")
    elif base:
        try:
            for revision in (base, head):
                subprocess.run(
                    ["git", "-C", str(root), "rev-parse", "--verify", f"{revision}^{{commit}}"],
                    check=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
                )
            changes = changed_paths(root, base, head)
            event_path = os.getenv("GITHUB_EVENT_PATH")
            if not event_path:
                raise RuntimeError("GITHUB_EVENT_PATH is unavailable for a pull-request diff audit")
            event = json.loads(Path(event_path).read_text(encoding="utf-8"))
            if not isinstance(event, dict) or not isinstance(event.get("pull_request"), dict):
                raise RuntimeError("GitHub event payload does not contain pull_request")
            assertions_removed = removed_test_assertions(root, base, head, changes)
            deleted_test_paths = sorted(path for status, path in changes if status == "D" and is_test(path))
            coverage_config_paths = sorted(path for _, path in changes if is_coverage_config(path))
            print(
                "Test assurance audit: "
                f"deleted_tests={deleted_test_paths}, "
                f"coverage_configs={coverage_config_paths}, "
                f"removed_assertions={assertions_removed}"
            )
            errors.extend(validate_change_approvals(root, changes, event, assertions_removed, base, head))
        except (OSError, subprocess.CalledProcessError, RuntimeError,
                UnicodeDecodeError, json.JSONDecodeError) as exc:
            errors.append(f"BLOCKED: change audit incomplete: {exc}")

    if errors:
        for error in errors:
            print(f"FAIL: {error}")
        return 1
    print("Governance controls PASS: required gate bypass audit and PR change approvals are valid.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
