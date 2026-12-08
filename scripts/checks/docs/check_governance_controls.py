#!/usr/bin/env python3
"""Fail-closed governance checks for required gates, test assurance and baselines."""
from __future__ import annotations
import argparse, json, os, re, subprocess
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
    errors = []
    for rule in registry.get("rules", []):
        enforcement = rule.get("enforcement") or {}
        if enforcement.get("level") != "ci_blocking" or not enforcement.get("workflow"):
            continue
        workflow_rel = enforcement["workflow"]
        workflow_path = (root / workflow_rel).resolve()
        if not workflow_path.is_relative_to(root.resolve()) or not workflow_path.is_file():
            errors.append(f"{rule.get('id')}: workflow missing or outside repo: {workflow_rel}")
            continue
        try:
            workflow = load_yaml(workflow_path)
        except (OSError, yaml.YAMLError) as exc:
            errors.append(f"{rule.get('id')}: invalid workflow YAML: {exc}")
            continue
        job_name = enforcement.get("job")
        if not job_name:
            continue
        job = (workflow.get("jobs") or {}).get(job_name)
        if not isinstance(job, dict):
            errors.append(f"{rule.get('id')}: blocking job missing: {job_name}")
            continue
        prefix = f"{rule.get('id')} ({workflow_rel}/{job_name})"
        if job.get("continue-on-error") is True:
            errors.append(f"{prefix}: job-level continue-on-error bypass")
        if str(job.get("if", "")).strip().lower() in {"false", "${{ false }}"}:
            errors.append(f"{prefix}: job has unconditional false condition")
        command = enforcement.get("command")
        command_seen = command is None
        for step in job.get("steps", []) or []:
            if not isinstance(step, dict):
                continue
            name = str(step.get("name", "<unnamed>"))
            if step.get("continue-on-error") is True:
                errors.append(f"{prefix}: step {name!r} sets continue-on-error")
            if str(step.get("if", "")).strip().lower() in {"false", "${{ false }}"}:
                errors.append(f"{prefix}: step {name!r} has unconditional false condition")
            run = step.get("run")
            if isinstance(run, str) and command:
                command_seen |= command in run
                for line in run.splitlines():
                    if command in line and re.search(r"\|\|\s*(true|exit\s+0)\b", line):
                        errors.append(f"{prefix}: mapped command masked by success fallback in {name!r}")
        if command and not command_seen:
            errors.append(f"{prefix}: mapped command is not invoked: {command}")
    return errors


def changed_paths(root: Path, base: str, head: str) -> list[tuple[str, str]]:
    p = subprocess.run(["git", "-C", str(root), "diff", "--name-status", "-z", "--find-renames",
                        f"{base}...{head}"], check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    fields = [x.decode("utf-8") for x in p.stdout.split(b"\0") if x]
    result, i = [], 0
    while i < len(fields):
        status = fields[i]; i += 1
        if status.startswith(("R", "C")):
            if i + 1 >= len(fields): raise RuntimeError("incomplete rename record")
            result.extend([("D", fields[i]), ("A", fields[i + 1])]); i += 2
        else:
            if i >= len(fields): raise RuntimeError("incomplete diff record")
            result.append((status, fields[i])); i += 1
    return result


def is_test(path: str) -> bool:
    p = path.replace("\\", "/")
    name = Path(p).name.lower()
    return any(x in {"test", "tests", "__tests__", "integration_test"} for x in p.split("/")) or name.endswith(
        ("_test.erl", "_test.py", "_test.sh", "_test.dart", ".test.ts", ".test.tsx", ".spec.ts", ".spec.tsx"))


def is_coverage_config(path: str) -> bool:
    p = path.replace("\\", "/").lower()
    return "coverage" in p or "coveralls" in Path(p).name or Path(p).name in {
        "sonar-project.properties", ".coveragerc", "lcov.info"}


def is_baseline(path: str) -> bool:
    p = path.replace("\\", "/").lower()
    name = Path(p).name
    return ((p.startswith(".qa/") or p.startswith("scripts/quality/")) and "baseline" in name) or name in {
        "dialyzer.baseline", ".gradualizer-baseline.txt", "feature-prune-baseline.tsv"} or name.endswith(".baseline")


def validate_baseline_record(root: Path, paths: set[str], body: str, base: str | None = None, head: str | None = None) -> list[str]:
    m = re.search(r"Baseline change record:\s*([A-Z][A-Z0-9_-]+)", body)
    if not m: return ["baseline changes require 'Baseline change record: <ID>'"]
    try:
        data = load_yaml(root / "docs/reference/engineering/baseline-change-records.yml")
    except (OSError, yaml.YAMLError) as exc:
        return [f"baseline change record file unavailable: {exc}"]
    if not isinstance(data, dict) or data.get("schema_version") != 1 or not isinstance(data.get("records"), list):
        return ["baseline change record ledger must use schema_version 1 and a records list"]
    all_ids = [r.get("id") for r in data["records"] if isinstance(r, dict)]
    if len(all_ids) != len(set(all_ids)):
        return ["baseline change record IDs must be unique"]
    records = [r for r in data["records"] if isinstance(r, dict) and r.get("id") == m.group(1)]
    if len(records) != 1: return [f"baseline record {m.group(1)!r} must exist exactly once"]
    record = records[0]
    required = ("files", "reason", "linked_issue", "owner", "reviewer", "before_sha", "after_sha", "generated_by", "summary")
    errors = [f"baseline record {m.group(1)} missing {key}" for key in required if not record.get(key)]
    for field in ("before_sha", "after_sha"):
        value = record.get(field)
        if value and not re.fullmatch(r"[0-9a-f]{40}", str(value)):
            errors.append(f"baseline record {m.group(1)} {field} must be a 40-character Git SHA")
    if base and record.get("before_sha") != base:
        errors.append(f"baseline record {m.group(1)} before_sha must equal the PR base commit")
    if head and record.get("after_sha") != head:
        errors.append(f"baseline record {m.group(1)} after_sha must equal the PR head commit")
    declared = set(record.get("files", [])) if isinstance(record.get("files"), list) else set()
    if not declared:
        errors.append(f"baseline record {m.group(1)} must list at least one exact file")
    errors.extend(f"baseline record does not cover changed file: {p}" for p in sorted(paths - declared))
    return errors


def removed_test_assertions(root: Path, base: str, head: str, changes: list[tuple[str, str]]) -> bool:
    modified_tests = [path for status, path in changes if status == "M" and is_test(path)]
    if not modified_tests:
        return False
    proc = subprocess.run(
        ["git", "-C", str(root), "diff", "--unified=0", f"{base}...{head}", "--", *modified_tests],
        check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
    )
    assertion = re.compile(r"^-(?!-).*(?:\?assert[A-Z_]|\bassert\b|\btest_[A-Za-z0-9_]+\s*\(|\b(?:expect|expectLater|verify|it|test)\s*\()")
    return any(assertion.search(line) for line in proc.stdout.splitlines())


def validate_change_approvals(root: Path, changes: list[tuple[str, str]], event: dict | None,
                              assertions_removed: bool = False, base: str | None = None,
                              head: str | None = None) -> list[str]:
    labels = {x.get("name", "") for x in ((event or {}).get("pull_request") or {}).get("labels", []) if isinstance(x, dict)}
    body = str(((event or {}).get("pull_request") or {}).get("body") or "")
    deleted_tests = {p for status, p in changes if status == "D" and is_test(p)}
    coverage = {p for _, p in changes if is_coverage_config(p)}
    baselines = {p for _, p in changes if is_baseline(p)}
    errors = []
    changed = {path for _, path in changes}
    registry_changed = "docs/reference/engineering/rule-registry.yml" in changed
    if registry_changed:
        if "scripts/checks/docs/check_rule_registry.py" not in changed and "scripts/checks/docs/check_governance_controls.py" not in changed:
            errors.append("Rule Registry changes must update a checker in the same PR")
        if not ({"test/scripts/test_rule_registry.py", "test/scripts/test_governance_controls.py"} & changed):
            errors.append("Rule Registry changes must update negative/positive validator tests in the same PR")
        if not re.search(r"Rule IDs changed:\s*\S", body):
            errors.append("Rule Registry changes require 'Rule IDs changed:' in the PR body")
    if deleted_tests or coverage or assertions_removed:
        if "test-assurance-approved" not in labels:
            errors.append("test deletion/coverage config change requires maintainer label test-assurance-approved")
        if not re.search(r"Test assurance rationale:\s*\S", body):
            errors.append("test deletion/coverage config change requires non-empty Test assurance rationale")
    if baselines:
        if "ratchet-baseline-approved" not in labels:
            errors.append("baseline change requires maintainer label ratchet-baseline-approved")
        errors.extend(validate_baseline_record(root, baselines, body, base, head))
    return errors


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--repo-root", type=Path, default=Path("."))
    args = ap.parse_args()
    root = args.repo_root.resolve()
    errors = audit_workflow_bypasses(root)
    base, head = os.getenv("BASE_SHA", "").strip(), os.getenv("HEAD_SHA", "").strip()
    if bool(base) != bool(head):
        errors.append("BLOCKED: BASE_SHA and HEAD_SHA must both be set or both be absent")
    elif base:
        try:
            for rev in (base, head):
                subprocess.run(["git", "-C", str(root), "rev-parse", "--verify", f"{rev}^{{commit}}"],
                               check=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
            changes = changed_paths(root, base, head)
            event_file = os.getenv("GITHUB_EVENT_PATH")
            event = json.loads(Path(event_file).read_text(encoding="utf-8")) if event_file else None
            if event_file and event is None: errors.append("BLOCKED: event payload missing")
            assertions_removed = removed_test_assertions(root, base, head, changes)
            errors.extend(validate_change_approvals(root, changes, event, assertions_removed, base, head))
        except (OSError, subprocess.CalledProcessError, RuntimeError, UnicodeDecodeError, json.JSONDecodeError) as exc:
            errors.append(f"BLOCKED: change audit incomplete: {exc}")
    if errors:
        for error in errors: print(f"FAIL: {error}")
        return 1
    print("Governance controls PASS: required gate bypass audit and PR change approvals are valid.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
