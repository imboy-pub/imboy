#!/usr/bin/env python3
"""Validate the IMBoy engineering Rule Registry against checked-out repositories."""
from __future__ import annotations

import argparse
import json
from datetime import date, datetime, timezone
from pathlib import Path
import re
import shlex
import subprocess
import sys

import yaml

from check_rule_rollout_ledger import build_ledger_summary, validate_registry_ledger_reference

VALID_LEVELS = {"ci_blocking", "local_advisory", "review_required", "planned", "retired"}
VALID_STATUSES = {"active", "planned", "retired"}
VALID_PRIORITIES = {"P0", "P1", "P2"}


def load_yaml(path: Path):
    with path.open(encoding="utf-8") as stream:
        return yaml.safe_load(stream)


def resolve_repo_path(value: str, roots: dict[str, Path], default_repo: str = "imboy") -> Path | None:
    if not isinstance(value, str) or not value.strip():
        return None
    value = value.strip()
    for prefix, repo in (("../imboyapp/", "imboyapp"), ("../imboyadmin/", "imboyadmin"),
                         ("imboyapp/", "imboyapp"), ("imboyadmin/", "imboyadmin")):
        if value.startswith(prefix):
            root = roots[repo].resolve()
            candidate = (root / value[len(prefix):]).resolve()
            return candidate if candidate.is_relative_to(root) else None
    if value.startswith("../"):
        return None
    root = roots[default_repo].resolve()
    candidate = (root / value).resolve()
    return candidate if candidate.is_relative_to(root) else None


def parse_command(command: str) -> tuple[str | None, str | None]:
    try:
        tokens = shlex.split(command)
    except ValueError:
        return None, "cannot parse enforcement command"
    if not tokens:
        return None, "empty enforcement command"
    if tokens[0] in {"bash", "sh", "python", "python3", "dart"} and len(tokens) > 1:
        candidate = tokens[1]
        if candidate.endswith((".sh", ".py", ".dart")) or "/" in candidate:
            return candidate, None
    if tokens[0] == "bun" and len(tokens) >= 3 and tokens[1] == "run":
        return f"@bun-script:{tokens[2]}", None
    return None, None


def validate_registry(registry_path: Path, roots: dict[str, Path], today: date | None = None) -> list[str]:
    today = today or date.today()
    errors: list[str] = []
    try:
        data = load_yaml(registry_path)
    except (OSError, yaml.YAMLError) as exc:
        return [f"registry cannot be loaded: {exc}"]

    if not isinstance(data, dict) or data.get("schema_version") != 2:
        return ["registry schema_version must be 2"]
    for key in ("authority", "governance", "exceptions", "baseline_change_records"):
        ref = data.get(key)
        path = resolve_repo_path(ref, roots)
        if path is None or not path.is_file():
            errors.append(f"registry {key} reference does not exist: {ref!r}")
    if not isinstance(data.get("rules"), list):
        return ["registry rules must be a list"]

    ids: set[str] = set()
    canonical_definitions: set[tuple[str, str]] = set()
    for index, rule in enumerate(data["rules"], start=1):
        label = f"rules[{index}]"
        if not isinstance(rule, dict):
            errors.append(f"{label} must be a mapping")
            continue
        rule_id = rule.get("id")
        if not isinstance(rule_id, str) or not re.fullmatch(r"[A-Z][A-Z0-9-]+", rule_id):
            errors.append(f"{label}: invalid or missing rule id")
        elif rule_id in ids:
            errors.append(f"duplicate rule id: {rule_id}")
        else:
            ids.add(rule_id)

        status = rule.get("status")
        if status not in VALID_STATUSES:
            errors.append(f"{label} {rule_id}: invalid status {status!r}")
        if not isinstance(rule.get("title"), str) or not rule["title"].strip():
            errors.append(f"{label} {rule_id}: title is required")
        if not isinstance(rule.get("owner"), str) or not rule["owner"].strip():
            errors.append(f"{label} {rule_id}: owner is required")

        priority = rule.get("priority")
        if priority not in VALID_PRIORITIES:
            errors.append(f"{label} {rule_id}: priority must be one of {sorted(VALID_PRIORITIES)}")
        scope = rule.get("scope")
        if not isinstance(scope, list) or not scope or any(not isinstance(item, str) or not item.strip() for item in scope):
            errors.append(f"{label} {rule_id}: scope must be a non-empty list of non-empty strings")
        rationale = rule.get("rationale")
        if not isinstance(rationale, str) or len(rationale.strip()) < 12:
            errors.append(f"{label} {rule_id}: rationale must explain the rule value (at least 12 characters)")

        source = rule.get("source")
        if not isinstance(source, str) or not source.strip():
            errors.append(f"{label} {rule_id}: exactly one authoritative source is required")
        else:
            definition = (source.strip(), re.sub(r"\s+", " ", str(rule.get("title", "")).strip().lower()))
            if definition in canonical_definitions:
                errors.append(f"{label} {rule_id}: duplicate authoritative definition {definition!r}")
            canonical_definitions.add(definition)
        source_path = resolve_repo_path(source, roots)
        if source_path is None or not source_path.is_file():
            errors.append(f"{label} {rule_id}: source does not exist: {source!r}")

        enforcement = rule.get("enforcement")
        if not isinstance(enforcement, dict):
            errors.append(f"{label} {rule_id}: enforcement mapping is required")
            continue
        level = enforcement.get("level")
        if level not in VALID_LEVELS:
            errors.append(f"{label} {rule_id}: invalid enforcement level {level!r}")
        if status == "planned" and level != "planned":
            errors.append(f"{label} {rule_id}: planned rule must use planned enforcement level")
        if status == "active" and level == "planned":
            errors.append(f"{label} {rule_id}: active rule cannot use planned enforcement level")
        if status == "retired" and level != "retired":
            errors.append(f"{label} {rule_id}: retired rule must use retired enforcement level")
        if status != "retired" and level == "retired":
            errors.append(f"{label} {rule_id}: non-retired rule cannot use retired enforcement level")

        workflow = enforcement.get("workflow")
        if workflow:
            wf_path = resolve_repo_path(workflow, roots)
            if wf_path is None or not wf_path.is_file():
                errors.append(f"{label} {rule_id}: workflow does not exist: {workflow!r}")
            else:
                job = enforcement.get("job")
                is_local_workflow = not str(workflow).startswith("../")
                if level == "ci_blocking" and is_local_workflow and not job:
                    errors.append(f"{label} {rule_id}: local ci_blocking workflow must declare a job")
                if job:
                    try:
                        wf_data = load_yaml(wf_path)
                    except (OSError, yaml.YAMLError) as exc:
                        errors.append(f"{label} {rule_id}: workflow YAML invalid: {exc}")
                    else:
                        jobs = wf_data.get("jobs", {}) if isinstance(wf_data, dict) else {}
                        if job not in jobs:
                            errors.append(f"{label} {rule_id}: job {job!r} missing from {workflow}")

        evidence = enforcement.get("evidence", [])
        if evidence:
            if not isinstance(evidence, list):
                errors.append(f"{label} {rule_id}: evidence must be a list")
            else:
                for item in evidence:
                    if not isinstance(item, dict) or len(item) != 1:
                        errors.append(f"{label} {rule_id}: invalid evidence entry {item!r}")
                        continue
                    repo_name, workflow_name = next(iter(item.items()))
                    repo_key = {"imboy": "imboy", "imboyapp": "imboyapp",
                                "imboyadmin": "imboyadmin"}.get(repo_name)
                    if repo_key is None:
                        errors.append(f"{label} {rule_id}: unknown evidence repository {repo_name!r}")
                        continue
                    workflow_root = (roots[repo_key] / ".github" / "workflows").resolve()
                    evidence_path = (workflow_root / workflow_name).resolve()
                    if not evidence_path.is_relative_to(workflow_root) or not evidence_path.is_file():
                        errors.append(
                            f"{label} {rule_id}: evidence workflow missing or outside workflow directory: "
                            f"{repo_name}/{workflow_name}"
                        )

        command = enforcement.get("command")
        if command:
            command_path, command_error = parse_command(command)
            if command_error:
                errors.append(f"{label} {rule_id}: {command_error}")
            elif command_path:
                command_repo = rule.get("owner")
                repo_key = {"backend": "imboy", "app": "imboyapp",
                            "admin": "imboyadmin"}.get(command_repo, "imboy")
                if command_path.startswith("@bun-script:"):
                    script_name = command_path.split(":", 1)[1]
                    package_file = roots[repo_key] / "package.json"
                    try:
                        package = json.loads(package_file.read_text(encoding="utf-8"))
                    except (OSError, json.JSONDecodeError) as exc:
                        errors.append(f"{label} {rule_id}: cannot read {repo_key} package.json: {exc}")
                    else:
                        if script_name not in package.get("scripts", {}):
                            errors.append(f"{label} {rule_id}: bun script missing: {script_name}")
                else:
                    path = resolve_repo_path(command_path, roots, repo_key)
                    if path is None or not path.is_file():
                        errors.append(f"{label} {rule_id}: command entrypoint missing: {command_path}")

        if level == "ci_blocking" and not any((workflow, evidence, command)):
            errors.append(f"{label} {rule_id}: ci_blocking rule needs a workflow, evidence, or command mapping")

    return errors


def validate_exceptions(ledger: Path, known_rule_ids: set[str], today: date | None = None) -> list[str]:
    today = today or date.today()
    try:
        lines = ledger.read_text(encoding="utf-8").splitlines()
    except OSError as exc:
        return [f"exception ledger cannot be read: {exc}"]

    errors: list[str] = []
    for line_no, line in enumerate(lines, start=1):
        if not line.startswith("|") or line.startswith("|---"):
            continue
        cells = [cell.strip() for cell in line.strip("|").split("|")]
        if not cells or cells[0] in {"PR", "PR / Issue"}:
            continue
        if cells[0] == "—":
            if any(cell != "—" for cell in cells):
                errors.append(f"ledger line {line_no}: empty ledger row must use the all-placeholder form")
            continue
        if len(cells) != 10:
            errors.append(f"ledger line {line_no}: exception row must contain exactly 10 columns")
            continue
        pr, raw_date, rule_id, scope, rationale, compensating, owner, reviewers, condition, status = cells
        if status.lower() not in {"active", "closed", "retired"}:
            errors.append(f"ledger line {line_no}: invalid exception status {status!r}")
        if not rule_id or rule_id not in known_rule_ids:
            errors.append(f"ledger line {line_no}: exception must reference a registered rule id, got {rule_id!r}")
        if status.lower() == "active":
            if not all((pr, raw_date, rule_id, scope, rationale, compensating, owner, reviewers, condition)):
                errors.append(f"ledger line {line_no}: active exception has incomplete fields")
            if scope.strip().lower() in {"*", "**", "/", "all", "all files", "entire repository", "src/", "test/"}:
                errors.append(f"ledger line {line_no}: active exception scope is too broad")
            try:
                recorded = date.fromisoformat(raw_date)
                if recorded > today:
                    errors.append(f"ledger line {line_no}: exception date is in the future")
            except ValueError:
                errors.append(f"ledger line {line_no}: date must use YYYY-MM-DD")
            date_trigger = re.fullmatch(r"(?:review by|复审日期)[:： ]*(\d{4}-\d{2}-\d{2})", condition, re.I)
            if date_trigger:
                try:
                    if date.fromisoformat(date_trigger.group(1)) < today:
                        errors.append(f"ledger line {line_no}: exception review date has expired")
                except ValueError:
                    errors.append(f"ledger line {line_no}: review date must use a valid YYYY-MM-DD date")
            else:
                objective_trigger = re.fullmatch(
                    r"until (?:issue #\d+ is closed|PR #\d+ is merged|commit [0-9a-f]{40} is superseded)",
                    condition.strip(),
                    re.I,
                )
                if not objective_trigger:
                    errors.append(
                        f"ledger line {line_no}: review trigger must be 'review by YYYY-MM-DD' "
                        "or an objective issue/PR/commit completion condition"
                    )
    return errors


def _count_exceptions(roots: dict[str, Path]) -> dict[str, int]:
    """Count exception ledger rows by status for the health report."""
    exception_counts = {"active": 0, "closed": 0, "retired": 0, "invalid": 0}
    ledger = roots["imboy"] / "docs/reference/engineering/convention-exceptions.md"
    if ledger.is_file():
        for line in ledger.read_text(encoding="utf-8").splitlines():
            if not line.startswith("|") or line.startswith("|---"):
                continue
            cells = [cell.strip() for cell in line.strip("|").split("|")]
            if len(cells) >= 10 and cells[0] not in {"PR", "PR / Issue", "—"}:
                state = cells[9].lower()
                exception_counts[state if state in exception_counts else "invalid"] += 1
    return exception_counts


def _repo_revisions(roots: dict[str, Path]) -> dict:
    revisions = {}
    for name, root in roots.items():
        try:
            revisions[name] = subprocess.check_output(
                ["git", "-C", str(root), "rev-parse", "HEAD"], text=True, stderr=subprocess.DEVNULL
            ).strip()
        except (OSError, subprocess.CalledProcessError):
            revisions[name] = None
    return revisions


def build_health_report(
    roots: dict[str, Path], registry_data: dict, errors: list[str], ledger_data: dict | None = None
) -> dict:
    rules = registry_data.get("rules", [])
    levels: dict[str, int] = {}
    statuses: dict[str, int] = {}
    workflow_mappings = 0
    command_mappings = 0
    source_mappings = 0
    for rule in rules:
        if not isinstance(rule, dict):
            continue
        status = str(rule.get("status", "unknown"))
        statuses[status] = statuses.get(status, 0) + 1
        enforcement = rule.get("enforcement") or {}
        level = str(enforcement.get("level", "unknown")) if isinstance(enforcement, dict) else "unknown"
        levels[level] = levels.get(level, 0) + 1
        if rule.get("source"):
            source_mappings += 1
        if isinstance(enforcement, dict):
            workflow_mappings += bool(enforcement.get("workflow"))
            workflow_mappings += len(enforcement.get("evidence", [])) if isinstance(enforcement.get("evidence", []), list) else 0
            command_mappings += bool(enforcement.get("command"))

    exception_counts = _count_exceptions(roots)

    revisions = _repo_revisions(roots)

    return {
        "schema_version": 2,
        "generated_at": datetime.now(timezone.utc).isoformat(),
        "repositories": revisions,
        "validation": {"status": "pass" if not errors else "fail", "issue_count": len(errors), "issues": errors},
        "rules": {
            "total": len(rules),
            "by_status": statuses,
            "by_enforcement_level": levels,
            "source_mappings": source_mappings,
            "workflow_mappings": workflow_mappings,
            "command_mappings": command_mappings,
        },
        "exceptions": exception_counts,
        "rollout_ledger": build_ledger_summary(ledger_data) if isinstance(ledger_data, dict) else None,
    }


def _load_registry_and_exceptions(registry: Path, ledger: Path, errors: list[str]) -> tuple[dict, set[str]]:
    known_rule_ids: set[str] = set()
    try:
        registry_data = load_yaml(registry)
        known_rule_ids = {
            rule.get("id") for rule in registry_data.get("rules", [])
            if isinstance(rule, dict) and isinstance(rule.get("id"), str)
        }
        errors.extend(validate_exceptions(ledger, known_rule_ids))
    except (OSError, yaml.YAMLError, AttributeError):
        registry_data = {"rules": []}
        # Registry load errors are already reported by validate_registry.
    return registry_data, known_rule_ids


def _ledger_note(report: dict) -> str:
    summary = report.get("rollout_ledger")
    return "skipped" if not summary else f"{summary['entries']} entries"


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo-root", type=Path, default=Path("."))
    parser.add_argument("--app-root", type=Path, default=None)
    parser.add_argument("--admin-root", type=Path, default=None)
    parser.add_argument("--report-json", type=Path, default=None, help="Write a machine-readable rule-health report")
    args = parser.parse_args()

    backend = args.repo_root.resolve()
    roots = {
        "imboy": backend,
        "imboyapp": (args.app_root or backend.parent / "imboyapp").resolve(),
        "imboyadmin": (args.admin_root or backend.parent / "imboyadmin").resolve(),
    }
    registry = backend / "docs/reference/engineering/rule-registry.yml"
    ledger = backend / "docs/reference/engineering/convention-exceptions.md"
    for required in (backend / "docs/reference/engineering/rule-governance.md", ledger):
        if not required.is_file():
            print(f"FAIL: required governance document missing: {required}")
            return 1
    errors = validate_registry(registry, roots)
    registry_data, known_rule_ids = _load_registry_and_exceptions(registry, ledger, errors)
    ledger_errors, ledger_data = validate_registry_ledger_reference(registry_data, roots, known_rule_ids)
    errors.extend(ledger_errors)
    report = build_health_report(roots, registry_data, errors, ledger_data)
    if args.report_json:
        args.report_json.parent.mkdir(parents=True, exist_ok=True)
        args.report_json.write_text(json.dumps(report, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    if errors:
        for error in errors:
            print(f"FAIL: {error}")
        print(f"Rule registry validation failed: {len(errors)} issue(s)")
        return 1
    print(
        f"Rule registry PASS: {report['rules']['total']} rules; "
        f"sources={report['rules']['source_mappings']}; "
        f"workflow_mappings={report['rules']['workflow_mappings']}; "
        f"command_mappings={report['rules']['command_mappings']}; "
        f"exceptions={report['exceptions']}; "
        f"rollout_ledger={_ledger_note(report)}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
