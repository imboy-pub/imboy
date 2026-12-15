#!/usr/bin/env python3
"""Fail-closed governance checks for required gates, test assurance and baselines."""
from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
from urllib.request import Request, urlopen
from pathlib import Path

import yaml

if __package__:
    from .check_rule_rollout_ledger import (
        CANONICAL_LEDGER_PATH, HEX40_PATTERN, PR_REPOS, PR_STATES,
        validate_evidence_transition, validate_obligation_transition,
    )
else:
    from check_rule_rollout_ledger import (
        CANONICAL_LEDGER_PATH, HEX40_PATTERN, PR_REPOS, PR_STATES,
        validate_evidence_transition, validate_obligation_transition,
    )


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
        return ["registry rules must be a list"]
    errors: list[str] = []
    for rule in registry["rules"]:
        if not isinstance(rule, dict):
            errors.append("registry contains a non-mapping rule")
            continue
        enforcement = rule.get("enforcement") or {}
        if not isinstance(enforcement, dict) or enforcement.get("level") != "ci_blocking":
            continue
        workflow_rel = enforcement.get("workflow")
        if not workflow_rel or str(workflow_rel).startswith("../"):
            # Cross-repository workflow evidence is validated by the Rule Registry checker;
            # do not mistake a sibling repository workflow for a local required job.
            continue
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
            errors.append(f"{rule.get('id')}: ci_blocking workflow mapping must name a job")
            continue
        jobs = workflow.get("jobs") if isinstance(workflow, dict) else None
        job = jobs.get(job_name) if isinstance(jobs, dict) else None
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
            if not isinstance(run, str):
                continue
            if command:
                command_seen |= command in run
                command_lines = [line for line in run.splitlines() if command in line]
                for line in command_lines:
                    if re.search(r"\|\|\s*(?:true|exit\s+0)\b", line):
                        errors.append(f"{prefix}: mapped command masked by success fallback in {name!r}")
                if command_lines and re.search(r"\b(?:continue-on-error|allow_failure)\s*[:=]\s*true\b", run):
                    errors.append(f"{prefix}: mapped command is in a script with an explicit failure bypass")
        if command and not command_seen:
            errors.append(f"{prefix}: mapped command is not invoked: {command}")
    return errors



def normalize_pr_event(payload: dict) -> dict | None:
    """Normalize documented GitHub and AtomGit/GitCode PR/MR event payloads."""
    if not isinstance(payload, dict):
        return None
    pr = payload.get("pull_request")
    if isinstance(pr, dict):
        labels, body = pr.get("labels"), pr.get("body")
    else:
        attrs = payload.get("object_attributes")
        if not isinstance(attrs, dict):
            return None
        labels, body = payload.get("labels"), attrs.get("description")
    if not isinstance(labels, list) or not isinstance(body, str):
        return None
    normalized = []
    for item in labels:
        if isinstance(item, str) and item.strip():
            normalized.append({"name": item.strip()})
        elif isinstance(item, dict):
            name = item.get("name") or item.get("title")
            if isinstance(name, str) and name.strip():
                normalized.append({"name": name.strip()})
    return {"pull_request": {"labels": normalized, "body": body}}


def event_revisions(payload: dict) -> tuple[str, str]:
    """Read immutable PR base/head SHAs from official AtomGit event payload fields."""
    pr = payload.get("pull_request") if isinstance(payload, dict) else None
    if isinstance(pr, dict):
        base = pr.get("base") if isinstance(pr.get("base"), dict) else {}
        head = pr.get("head") if isinstance(pr.get("head"), dict) else {}
        return str(base.get("sha") or ""), str(head.get("sha") or "")
    attrs = payload.get("object_attributes") if isinstance(payload, dict) else None
    if isinstance(attrs, dict):
        base_obj = attrs.get("target_branch_commit")
        head_obj = attrs.get("last_commit")
        base = payload.get("git_target_branch_commit_no") or (
            base_obj.get("id") if isinstance(base_obj, dict) else ""
        )
        head = payload.get("git_commit_no") or (
            head_obj.get("id") if isinstance(head_obj, dict) else ""
        )
        return str(base or ""), str(head or "")
    return "", ""


def audit_gitcode_workflow(root: Path) -> list[str]:
    """Require GitCode's quality workflow to run the same approval-aware guard."""
    file = root / ".gitcode/workflows/quality.yml"
    if not file.is_file():
        return ["BLOCKED: GitCode quality workflow missing"]
    try:
        workflow = load_yaml(file)
    except (OSError, yaml.YAMLError) as exc:
        return [f"BLOCKED: GitCode quality workflow invalid: {exc}"]
    jobs = workflow.get("jobs") if isinstance(workflow, dict) else None
    if not isinstance(jobs, dict):
        return ["BLOCKED: GitCode quality workflow has no jobs mapping"]
    required = {"migrations", "architecture-gates", "governance-controls"}
    errors: list[str] = []
    triggers = workflow.get("on", workflow.get(True))  # PyYAML 1.1 reads unquoted on as True.
    pr = triggers.get("pull_request") if isinstance(triggers, dict) else None
    activities = pr.get("types") if isinstance(pr, dict) else None
    for activity in ("open", "reopen", "update", "labeled", "unlabeled"):
        if not isinstance(activities, list) or activity not in activities:
            errors.append(f"GitCode pull_request missing activity {activity}")
    gate_scripts = {
        "architecture-gates": "scripts/checks/file_size_ratchet.py",
        "governance-controls": "scripts/checks/docs/check_governance_controls.py",
    }
    for name in sorted(required):
        job = jobs.get(name)
        if not isinstance(job, dict):
            errors.append(f"GitCode mandatory job missing: {name}")
            continue
        if job.get("continue-on-error") is True:
            errors.append(f"GitCode {name}: job-level continue-on-error bypass")
        steps = job.get("steps")
        if not isinstance(steps, list) or not steps:
            errors.append(f"GitCode {name}: mandatory steps missing")
            continue
        gate = gate_scripts.get(name)
        if gate and not any(isinstance(step, dict) and step.get("uses") == "checkout"
                            and isinstance(step.get("with"), dict)
                            and step["with"].get("fetch-depth") == 0 for step in steps):
            errors.append(f"GitCode {name}: full history checkout required")
        if "if" in job and str(job["if"]).strip().lower() in {"false", "${{ false }}"}:
            errors.append(f"GitCode {name}: mandatory job is disabled")
        gate_found = False
        for index, step in enumerate(steps):
            if not isinstance(step, dict):
                errors.append(f"GitCode {name}: malformed step {index}")
                continue
            if step.get("continue-on-error") is True:
                errors.append(f"GitCode {name}: step {index} has continue-on-error bypass")
            if "if" in step and str(step["if"]).strip().lower() in {"false", "${{ false }}"}:
                errors.append(f"GitCode {name}: step {index} is disabled")
            command = step.get("run")
            if gate and isinstance(command, str) and re.search(
                rf"^\s*python3 {re.escape(gate)}(?:\s|$)", command, re.MULTILINE
            ):
                gate_found = True
                env = step.get("env") if isinstance(step.get("env"), dict) else {}
                for variable in ("event_path", "event_name"):
                    if env.get(f"ATOMGIT_{variable.upper()}") != "${{ atomgit." + variable + " }}":
                        errors.append(f"GitCode {name}: checker step must map atomgit.{variable}")
                if name == "architecture-gates" and '--pr-head "${refs[1]}"' not in command:
                    errors.append("GitCode architecture-gates: file-size check needs event PR head")
            if name == "governance-controls" and isinstance(command, str) and re.search(
                r"\|\|\s*(?:true|echo\s+0|exit\s+0)\b", command
            ):
                errors.append(f"GitCode {name}: step {index} may mask failure")
        if gate and not gate_found:
            errors.append(f"GitCode {name} missing command: {gate}")
        if name == "governance-controls":
            for suite in ("test_governance_controls.py", "test_file_size_ratchet.py"):
                if not any(isinstance(step, dict) and suite in str(step.get("run", "")) for step in steps):
                    errors.append(f"GitCode governance-controls missing {suite}")
    return errors


def changed_paths(root: Path, base: str, head: str) -> list[tuple[str, str]]:
    p = subprocess.run(
        ["git", "-C", str(root), "diff", "--name-status", "-z", "--find-renames", f"{base}...{head}"],
        check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
    )
    fields = [x.decode("utf-8") for x in p.stdout.split(b"\0") if x]
    result: list[tuple[str, str]] = []
    i = 0
    while i < len(fields):
        status = fields[i]
        i += 1
        if status.startswith(("R", "C")):
            if i + 1 >= len(fields):
                raise RuntimeError("incomplete rename record")
            result.extend([("D", fields[i]), ("A", fields[i + 1])])
            i += 2
        else:
            if i >= len(fields):
                raise RuntimeError("incomplete diff record")
            result.append((status, fields[i]))
            i += 1
    return result


def is_test(path: str) -> bool:
    p = path.replace("\\", "/")
    name = Path(p).name.lower()
    return any(x in {"test", "tests", "__tests__", "integration_test"} for x in p.split("/")) or name.endswith((
        "_test.erl", "_test.py", "_test.sh", "_test.dart",
        ".test.ts", ".test.tsx", ".test.js", ".test.jsx",
        ".spec.ts", ".spec.tsx", ".spec.js", ".spec.jsx",
    ))


def is_coverage_config(path: str) -> bool:
    p = path.replace("\\", "/").lower()
    name = Path(p).name
    return "coverage" in p or "coveralls" in name or name in {
        "sonar-project.properties", ".coveragerc", "lcov.info", ".nycrc", "codecov.yml",
    }


def is_baseline(path: str) -> bool:
    p = path.replace("\\", "/").lower()
    name = Path(p).name
    return (
        (p.startswith(".qa/") or p.startswith("scripts/quality/")) and "baseline" in name
    ) or p == "config/product-feature-manifests/overseas_baseline.json" or name in {
        "dialyzer.baseline", ".gradualizer-baseline.txt", "feature-prune-baseline.tsv",
    } or name.endswith(".baseline")


def git_blob_sha(root: Path, revision: str, path: str) -> str:
    proc = subprocess.run(
        ["git", "-C", str(root), "rev-parse", "--verify", f"{revision}:{path}"],
        check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
    )
    return proc.stdout.strip()


def validate_baseline_record(
    root: Path, paths: set[str], body: str, base: str | None = None, head: str | None = None,
) -> list[str]:
    match = re.search(r"Baseline change record:\s*([A-Z][A-Z0-9_-]+)", body)
    if not match:
        return ["baseline changes require 'Baseline change record: <ID>'"]
    try:
        data = load_yaml(root / "docs/reference/engineering/baseline-change-records.yml")
    except (OSError, yaml.YAMLError) as exc:
        return [f"baseline change record file unavailable: {exc}"]
    if not isinstance(data, dict) or data.get("schema_version") != 2 or not isinstance(data.get("records"), list):
        return ["baseline change record ledger must use schema_version 2 and a records list"]
    all_ids = [r.get("id") for r in data["records"] if isinstance(r, dict)]
    if len(all_ids) != len(set(all_ids)):
        return ["baseline change record IDs must be unique"]
    records = [r for r in data["records"] if isinstance(r, dict) and r.get("id") == match.group(1)]
    if len(records) != 1:
        return [f"baseline record {match.group(1)!r} must exist exactly once"]
    record = records[0]
    required = ("files", "reason", "linked_issue", "owner", "reviewer", "before_commit_sha",
                "before_blob_shas", "after_blob_shas", "generated_by", "summary")
    errors = [f"baseline record {match.group(1)} missing {key}" for key in required if not record.get(key)]
    if base and record.get("before_commit_sha") != base:
        errors.append(f"baseline record {match.group(1)} before_commit_sha must equal the PR base commit")
    declared = set(record.get("files", [])) if isinstance(record.get("files"), list) else set()
    if not declared:
        errors.append(f"baseline record {match.group(1)} must list at least one exact file")
    if declared != paths:
        errors.extend(f"baseline record does not cover changed file: {p}" for p in sorted(paths - declared))
        errors.extend(f"baseline record declares unchanged file: {p}" for p in sorted(declared - paths))
    for field, revision in (("before_blob_shas", base), ("after_blob_shas", head)):
        mapping = record.get(field)
        if not isinstance(mapping, dict) or set(mapping) != declared:
            errors.append(f"baseline record {match.group(1)} {field} must map every declared file exactly once")
            continue
        if revision:
            for path in sorted(declared):
                expected = mapping.get(path)
                if expected == "ABSENT":
                    try:
                        git_blob_sha(root, revision, path)
                    except subprocess.CalledProcessError:
                        continue
                    errors.append(f"baseline record {match.group(1)} {field}[{path}] says ABSENT but file exists")
                    continue
                if not isinstance(expected, str) or not re.fullmatch(r"[0-9a-f]{40}", expected):
                    errors.append(f"baseline record {match.group(1)} {field}[{path}] must be a blob SHA or ABSENT")
                    continue
                try:
                    actual = git_blob_sha(root, revision, path)
                except subprocess.CalledProcessError:
                    errors.append(f"baseline record {match.group(1)} {field}[{path}] points to a missing file")
                    continue
                if actual != expected:
                    errors.append(f"baseline record {match.group(1)} {field}[{path}] does not match {revision}:{path}")
    return errors


def removed_test_assertions(root: Path, base: str, head: str, changes: list[tuple[str, str]]) -> bool:
    modified_tests = [path for status, path in changes if status == "M" and is_test(path)]
    if not modified_tests:
        return False
    proc = subprocess.run(
        ["git", "-C", str(root), "diff", "--unified=0", f"{base}...{head}", "--", *modified_tests],
        check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
    )
    assertion = re.compile(
        r"^-(?!-).*(?:"
        r"\?assert[A-Za-z_0-9]*"                         # Erlang EUnit/Common Test macros
        r"|\bassert[A-Za-z_0-9]*\s*(?:\(|\b|!)"          # assert / unittest / mock APIs
        r"|\b(?:expect|expectLater|verify|verifyAll|should|require|fail)\s*\("
        r"|\b(?:EXPECT|ASSERT)_[A-Z_]+\s*\("             # GoogleTest/C++ macros
        r"|\b(?:t|tc)\.(?:Error|Errorf|Fatal|Fatalf)\s*\(" # Go testing APIs
        r"|\b(?:it|test|skip|xit|xdescribe)\s*\("
        r"|@Skip|pytest\.mark\.skip"
        r")"
    )
    return any(assertion.search(line) for line in proc.stdout.splitlines())



# These are public, read-only GitHub lookups. No PR-supplied URL or token is used.
ROLLOUT_REPOS = {
    "imboy": "imboy-pub/imboy",
    "imboyapp": "imboy-pub/imboy-flutter",
    "imboyadmin": "imboy-pub/imboy-admin-frontend",
}


def github_rollout_metadata(path: str) -> dict:
    request = Request(f"https://api.github.com/repos/{path}", headers={
        "Accept": "application/vnd.github+json",
        "User-Agent": "IMBoy-rollout-source-audit",
    })
    limit = 4 * 1024 * 1024
    with urlopen(request, timeout=10) as response:
        data = response.read(limit + 1)
    if len(data) > limit:
        raise ValueError("GitHub response exceeds source audit size limit")
    value = json.loads(data)
    if not isinstance(value, dict):
        raise ValueError("GitHub source metadata must be a JSON object")
    return value


def audit_rollout_source_transition(before, after, read_metadata=github_rollout_metadata) -> list[str]:
    """Validate new/changed candidate and PR links without recertifying unchanged history."""
    original = {rule["rule_id"]: rule for rule in before["rules"]}
    cache = {}

    def get(path):
        if path not in cache:
            cache[path] = read_metadata(path)
        return cache[path]

    def sha(value):
        if not isinstance(value, str) or not HEX40_PATTERN.fullmatch(value) or value == "0" * 40:
            raise ValueError(f"invalid exact source commit {value!r}")
        return value

    def ancestor(repo, older, newer):
        comparison = get(f"{repo}/compare/{sha(older)}...{sha(newer)}?per_page=1")
        return (comparison.get("status") in {"ahead", "identical"}
                and (comparison.get("merge_base_commit") or {}).get("sha") == older)

    def links(values):
        result = {}
        if not isinstance(values, list):
            raise ValueError("pull_requests must be a list")
        for pr in values:
            if not isinstance(pr, dict) or pr.get("repo") not in PR_REPOS or pr.get("state") not in PR_STATES:
                raise ValueError("malformed rollout pull request reference")
            number = pr.get("number")
            if type(number) is not int or number <= 0:
                raise ValueError("invalid PR number")
            key = (pr["repo"], number)
            if key in result:
                raise ValueError(f"duplicate PR reference: {key!r}")
            result[key] = pr
        return result

    errors = []
    for rule in after["rules"]:
        rule_id = rule["rule_id"]
        prior = original.get(rule_id, {})
        try:
            candidates = rule.get("candidate")
            changed_candidates = candidates != prior.get("candidate")
            previous_links = links(prior.get("pull_requests", []))
            current_links = links(rule.get("pull_requests", []))
            if set(previous_links) - set(current_links):
                raise ValueError("existing PR references cannot be removed")
            changed_links = {
                key: pr for key, pr in current_links.items()
                if changed_candidates or previous_links.get(key) != pr
            }
            if not changed_candidates and not changed_links:
                continue
            if not isinstance(candidates, dict) or not candidates or set(candidates) - set(ROLLOUT_REPOS):
                raise ValueError("invalid candidate repository inventory")
            checked = {}
            for key, value in candidates.items():
                repo = ROLLOUT_REPOS[key]
                value = sha(value)
                if not changed_candidates and repo not in {link[0] for link in changed_links}:
                    continue
                if get(f"{repo}/commits/{value}").get("sha") != value:
                    raise ValueError(f"{repo}: candidate commit identity mismatch")
                main = get(f"{repo}/branches/main")
                if main.get("name") != "main":
                    raise ValueError(f"{repo}: main ref identity mismatch")
                main_sha = sha((main.get("commit") or {}).get("sha"))
                checked[repo] = (value, ancestor(repo, value, main_sha))

            # A non-main candidate is acceptable only as explicit, non-PASS
            # pending evidence on a confirmed same-repository unmerged PR.
            pending_heads = set()
            for (repo, number), pr in changed_links.items():
                info = get(f"{repo}/pulls/{number}")
                base = info.get("base") or {}
                head = info.get("head") or {}
                if (info.get("number") != number or base.get("ref") != "main"
                        or (base.get("repo") or {}).get("full_name") != repo):
                    raise ValueError(f"{repo}#{number}: wrong PR identity or target branch")
                candidate, on_main = checked.get(repo, (None, False))
                if candidate is None:
                    raise ValueError(f"{repo}#{number}: missing candidate binding")
                state = pr["state"]
                if state == "MERGED":
                    merge = sha(pr.get("merge_commit"))
                    if (info.get("merged") is not True or info.get("state") != "closed"
                            or info.get("merge_commit_sha") != merge):
                        raise ValueError(f"{repo}#{number}: MERGED state/commit is not confirmed")
                    if not on_main or not ancestor(repo, merge, candidate):
                        raise ValueError(f"{repo}#{number}: merge commit not in candidate main history")
                else:
                    claimed_head = sha(pr.get("head_commit"))
                    if (info.get("merged") is not False
                            or info.get("state") != ("open" if state == "OPEN" else "closed")
                            or head.get("sha") != claimed_head
                            or (head.get("repo") or {}).get("full_name") != repo):
                        raise ValueError(f"{repo}#{number}: unmerged PR state/head is not confirmed")
                    pending_heads.add((repo, claimed_head))

            has_pass = any(item.get("verdict") == "PASS" for item in rule["acceptance"])
            for repo, (candidate, on_main) in checked.items():
                if not on_main and (has_pass or (repo, candidate) not in pending_heads):
                    raise ValueError(f"{repo}: candidate is not reachable from main or an explicit non-PASS PR")
        except (OSError, ValueError, TypeError, AttributeError, KeyError) as exc:
            errors.append(f"{rule_id}: BLOCKED: rollout source audit: {exc}")
    return errors


def audit_rollout_ledger_transition(root: Path, base: str, head: str) -> list[str]:
    """Read the exact event commits, not mutable workspace files or claimed candidate SHAs."""
    def read(revision, path):
        result = subprocess.run(
            ["git", "-C", str(root), "show", f"{revision}:{path}"],
            check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
        )
        return yaml.safe_load(result.stdout)

    try:
        registry = read(head, "docs/reference/engineering/rule-registry.yml")
        if not isinstance(registry, dict) or registry.get("rollout_ledger") != CANONICAL_LEDGER_PATH:
            return [f"head Rule Registry must retain canonical rollout_ledger reference: {CANONICAL_LEDGER_PATH}"]
        before = read(base, CANONICAL_LEDGER_PATH)
        after = read(head, CANONICAL_LEDGER_PATH)
        errors = validate_obligation_transition(before, after)
        if errors:
            return errors
        errors = validate_evidence_transition(before, after)
        if errors:
            return errors
        return audit_rollout_source_transition(before, after)
    except (OSError, subprocess.CalledProcessError, UnicodeDecodeError, yaml.YAMLError) as exc:
        return [f"BLOCKED: rollout ledger transition audit incomplete: {exc}"]


def validate_change_approvals(
    root: Path, changes: list[tuple[str, str]], event: dict | None,
    assertions_removed: bool = False, base: str | None = None, head: str | None = None,
) -> list[str]:
    pr = (event or {}).get("pull_request")
    labels = {x.get("name", "") for x in (pr or {}).get("labels", []) if isinstance(x, dict)}
    body = str((pr or {}).get("body") or "")
    deleted_tests = {path for status, path in changes if status == "D" and is_test(path)}
    coverage = {path for _, path in changes if is_coverage_config(path)}
    baselines = {path for _, path in changes if is_baseline(path)}
    errors: list[str] = []
    changed = {path for _, path in changes}
    registry_changed = "docs/reference/engineering/rule-registry.yml" in changed
    if CANONICAL_LEDGER_PATH in changed or registry_changed:
        if not base or not head:
            errors.append("BLOCKED: rollout ledger/registry change requires exact base and head commits")
        else:
            errors.extend(audit_rollout_ledger_transition(root, base, head))
    source_candidate_changes = {
        path for path in changed
        if Path(path).suffix.lower() in {".md", ".rst", ".yml", ".yaml", ".toml"}
    }
    registry_data = {}
    if source_candidate_changes and not registry_changed:
        try:
            registry_data = load_yaml(root / "docs/reference/engineering/rule-registry.yml")
        except (OSError, yaml.YAMLError) as exc:
            errors.append(f"BLOCKED: cannot load Rule Registry for source-change audit: {exc}")
    registered_sources = {
        str(rule.get("source")).strip()
        for rule in (registry_data.get("rules", []) if isinstance(registry_data, dict) else [])
        if isinstance(rule, dict)
        and (rule.get("enforcement") or {}).get("level") == "ci_blocking"
        and isinstance(rule.get("source"), str)
        and not rule["source"].strip().startswith("../")
    }
    changed_authorities = changed & registered_sources
    if changed_authorities:
        if not ({"scripts/checks/docs/check_rule_registry.py", "scripts/checks/docs/check_governance_controls.py"} & changed):
            errors.append("Automated normative source changes must update a governance checker in the same PR")
        if not ({"test/scripts/test_rule_registry.py", "test/scripts/test_governance_controls.py"} & changed):
            errors.append("Automated normative source changes must update positive/negative checker tests in the same PR")
        if not re.search(r"Rule IDs changed:\s*\S", body):
            errors.append("Automated normative source changes require 'Rule IDs changed:' in the PR body")
    if registry_changed:
        if not ({"scripts/checks/docs/check_rule_registry.py", "scripts/checks/docs/check_governance_controls.py"} & changed):
            errors.append("Rule Registry changes must update a checker in the same PR")
        if not ({"test/scripts/test_rule_registry.py", "test/scripts/test_governance_controls.py"} & changed):
            errors.append("Rule Registry changes must update positive/negative validator tests in the same PR")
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
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo-root", type=Path, default=Path("."))
    args = parser.parse_args()
    root = args.repo_root.resolve()
    errors = audit_workflow_bypasses(root) + audit_gitcode_workflow(root)
    event_name = (os.getenv("GITHUB_EVENT_NAME") or os.getenv("ATOMGIT_EVENT_NAME") or "").strip().lower()
    event_file = os.getenv("GITHUB_EVENT_PATH") or os.getenv("ATOMGIT_EVENT_PATH") or ""
    pr_event = event_name in {
        "pull_request", "pull_request_target", "merge_request",
        "merge_request_target", "mr", "pull request",
    }
    if not pr_event and event_name in {"push", "push_hook", "workflow_dispatch", "manual", "schedule", "scheduler"}:
        if errors:
            for error in errors:
                print(f"FAIL: {error}")
            return 1
        print("Governance controls: skipped PR approval checks for non-PR event; workflow wiring audited.")
        return 0
    if not pr_event:
        print("BLOCKED: unrecognized PR event name.")
        return 1
    if not event_file:
        print("BLOCKED: PR event payload path is required (GITHUB_EVENT_PATH/ATOMGIT_EVENT_PATH).")
        return 1
    try:
        payload = json.loads(Path(event_file).read_text(encoding="utf-8"))
        event = normalize_pr_event(payload)
        if event is None:
            raise RuntimeError("PR payload has no documented pull_request or object_attributes approval context")
        base = os.getenv("BASE_SHA", "").strip()
        head = os.getenv("HEAD_SHA", "").strip()
        payload_base, payload_head = event_revisions(payload)
        if (base and base != payload_base) or (head and head != payload_head):
            raise RuntimeError("environment SHAs differ from the PR payload")
        base, head = payload_base, payload_head
        if not all(re.fullmatch(r"[0-9a-f]{40}", sha) for sha in (base, head)):
            raise RuntimeError("PR payload is missing immutable base/head commit SHAs")
        for revision in (base, head):
            subprocess.run(
                ["git", "-C", str(root), "rev-parse", "--verify", f"{revision}^{{commit}}"],
                check=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
            )
        changes = changed_paths(root, base, head)
        assertions_removed = removed_test_assertions(root, base, head, changes)
        errors.extend(validate_change_approvals(root, changes, event, assertions_removed, base, head))
    except (OSError, subprocess.CalledProcessError, RuntimeError, UnicodeDecodeError, json.JSONDecodeError) as exc:
        errors.append(f"BLOCKED: change audit incomplete: {exc}")
    if errors:
        for error in errors:
            print(f"FAIL: {error}")
        return 1
    print("Governance controls PASS: required GitHub/AtomGit gates and PR change approvals are valid.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
