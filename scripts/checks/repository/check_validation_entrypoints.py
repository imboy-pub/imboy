#!/usr/bin/env python3
"""NEW-12 guardrail: validation entrypoint manifest, CI ratchet and evidence records.

Rule NEW-12 (docs/design/engineering-rules-v2/PRD.md, GOV-V2 umbrella #216):
agents must use declared validation entrypoints and safe resource classes.

Subcommands (both fail closed, exit 1 on any finding):
  check   Validate docs/reference/engineering/validation-entrypoints.yml against
          this repository: schema, script/registry/Makefile existence, CI
          workflow ratchet (unknown commands rejected in both directions),
          unsafe shared-resource concurrency.
  record  Validate one NEW-12 agent evidence record (JSON): exact command,
          exit code, commit SHA (40 hex), environment and evidence path. A
          verdict PASS must cite a declared entrypoint and record its canonical
          command (no weaker substitute may claim a canonical gate passed).

Command key identity (mirrors the manifest header):
  make:<target>                  `make` starting a logical line (after VAR=VALUE
                                 prefixes) or following a `--` wrapper argument
  <script path>                  bash/sh/python3/escript (or `./`) invocation of
                                 scripts/, test/scripts/, test/smoke/, test/bench/,
                                 test/acceptance/ assets, without a leading ./
  unittest-discover:<-s>:<-p>    `python3 -m unittest discover` invocations
"""
from __future__ import annotations

import argparse
import json
import re
import shlex
import sys
from pathlib import Path

import yaml

DEFAULT_MANIFEST = "docs/reference/engineering/validation-entrypoints.yml"
INVENTORY_REL = "scripts/registry/INVENTORY.yml"
WORKFLOW_PREFIX = ".github/workflows"
LOCAL_REPO = "imboy"

RESOURCE_CLASSES = {"cpu-light", "cpu-heavy", "needs-postgres", "needs-docker", "needs-network"}
ISOLATION_MODES = {"none", "tmpdir", "docker", "peer-vm"}
CONCURRENCY_MODES = {"parallel-safe", "exclusive"}
CLEANUP_MODES = {"self", "none", "command"}
ENTRY_REQUIRED = (
    "id", "purpose", "command", "working_dir", "prerequisites", "toolchain",
    "resource_class", "isolation", "shared_resources", "concurrency",
    "cleanup", "evidence_outputs", "ci_mapping",
)
ENTRY_ALLOWED = set(ENTRY_REQUIRED) | {"repo", "lock", "lock_mechanism"}
TOP_ALLOWED = {
    "schema_version", "rule", "evidence_schema", "working_repo",
    "entrypoints", "unmapped_ci_commands", "record_schema",
}
ID_RX = re.compile(r"^[a-z0-9][a-z0-9-]*$")
LOCK_RX = re.compile(r"^[a-z0-9][a-z0-9.-]*$")
SHA_RX = re.compile(r"^[0-9a-f]{40}$")
ENV_ASSIGN_RX = re.compile(r"^[A-Za-z_][A-Za-z0-9_]*=")
REPO_PATH_RX = re.compile(
    r"^(?:scripts|test/scripts|test/smoke|test/bench|test/acceptance)/[A-Za-z0-9_./-]+$"
)
TARGET_RX = re.compile(r"^[a-zA-Z][A-Za-z0-9_.-]*$")
MAKEFILE_TARGET_RX = re.compile(r"^([A-Za-z0-9_.%+-]+)(?:::|:)(?:\s|$)")
INTERPRETERS = {"bash", "sh", "python", "python3", "escript", "node", "dart"}
CONNECTORS = {"|", "||", "&&", ";", "--", "sudo", "do", "then"}
VERDICTS = {"PASS", "FAIL", "NEEDS_MANUAL_REVIEW"}
RECORD_REQUIRED = ("command", "exit_code", "commit_sha", "environment", "evidence_path", "verdict")
RECORD_ALLOWABLE = {"commit_sha", "environment", "evidence_path"}
RECORD_OPTIONAL = (
    "entrypoint_id", "task_id", "run_id", "verifier", "verdict_at", "commits",
    "branch", "base", "levels", "level_selection_rationale", "not_covered",
    "counts", "notes",
)
# Shell heredoc operator only: `<<` must follow a word boundary. This keeps the
# GitHub Actions output-delimiter syntax (`echo "name<<EOF"`) out of heredoc
# detection while still matching `cat <<EOF` / `python3 - <<'PY'`.
HEREDOC_RX = re.compile(r"(?<=\s)<<-?\s*(['\"]?)([A-Za-z_][A-Za-z0-9_]*)\1\s*$")


def interpreterish(token: str) -> bool:
    base = token.rsplit("/", 1)[-1]
    return base in INTERPRETERS or token.endswith(";")


def join_logical_lines(run_text: str) -> list[str]:
    """Join backslash continuations and drop comment lines."""
    joined: list[str] = []
    buffer = ""
    for raw in run_text.splitlines():
        line = buffer + " " + raw.strip() if buffer else raw.strip()
        if line.endswith("\\") and not line.endswith("\\\\"):
            buffer = line[:-1].rstrip()
            continue
        buffer = ""
        if line and not line.startswith("#"):
            joined.append(line)
    if buffer and not buffer.startswith("#"):
        joined.append(buffer)
    return joined


def skip_heredoc_bodies(lines: list[str], errors: list[str]) -> list[str]:
    """Drop heredoc bodies; an unterminated heredoc is a hard error."""
    kept: list[str] = []
    terminator = None
    for line in lines:
        if terminator is not None:
            if line.strip() == terminator:
                terminator = None
            continue
        match = HEREDOC_RX.search(line)
        if match:
            terminator = match.group(2)
            kept.append(line[: line.rfind("<<")])
            continue
        kept.append(line)
    if terminator is not None:
        errors.append(f"unterminated heredoc (expected terminator {terminator!r}) in a run block")
    return kept


def make_key(tokens: list[str], index: int) -> str | None:
    """`make` must start a logical line (after env prefixes) or follow `--`.

    `env VAR=... make ...` is transparent (the nightly-gate wrapper runs
    `-- env IMBOYENV=local make <target>`), and `dpkg-query -W ... make git`
    style mid-line package lists are rejected.
    """
    previous = index - 1
    while previous >= 0 and (ENV_ASSIGN_RX.match(tokens[previous]) or tokens[previous] == "env"):
        previous -= 1
    if previous >= 0 and tokens[previous] != "--":
        return None
    for token in tokens[index + 1:]:
        if token.startswith("-") or ENV_ASSIGN_RX.match(token):
            continue
        return f"make:{token}" if TARGET_RX.fullmatch(token) else None
    return None


def script_key(tokens: list[str], index: int) -> str | None:
    """Managed path invoked by an interpreter, a connector, or at line start."""
    target = tokens[index][2:] if tokens[index].startswith("./") else tokens[index]
    if not REPO_PATH_RX.match(target):
        return None
    previous = index - 1
    while previous >= 0 and ENV_ASSIGN_RX.match(tokens[previous]):
        previous -= 1
    if index == 0 or previous < 0:
        return target
    token = tokens[previous]
    if interpreterish(token) or token in CONNECTORS:
        return target
    return None


def unittest_key(tokens: list[str]) -> str | None:
    """`python3 -m unittest discover -s DIR -p PATTERN` canonical key."""
    for position, token in enumerate(tokens):
        if (token == "unittest" and position >= 2
                and tokens[position - 1] == "-m"
                and tokens[position - 2] in {"python", "python3"}):
            start = pattern = None
            for scan, item in enumerate(tokens):
                if item == "-s" and scan + 1 < len(tokens):
                    start = tokens[scan + 1]
                if item == "-p" and scan + 1 < len(tokens):
                    pattern = tokens[scan + 1]
            if pattern:
                return f"unittest-discover:{start}:{pattern}"
    return None


def extract_keys(run_text: str) -> tuple[set[str], list[str]]:
    """Command keys referenced by one workflow step's run block."""
    errors: list[str] = []
    keys: set[str] = set()
    for line in skip_heredoc_bodies(join_logical_lines(run_text), errors):
        try:
            tokens = shlex.split(line)
        except ValueError:
            tokens = line.split()
        for index, token in enumerate(tokens):
            if token == "make":
                key = make_key(tokens, index)
            elif token == "unittest":
                key = unittest_key(tokens)
            else:
                key = script_key(tokens, index)
            if key:
                keys.add(key)
    return keys, errors


def load_yaml(path: Path):
    with path.open(encoding="utf-8") as stream:
        return yaml.safe_load(stream)


def workflow_index(repo_root: Path) -> tuple[dict[str, set[tuple[str, str]]], set[tuple[str, str]], list[str]]:
    """Map command key -> {(workflow, job)} plus every workflow/job pair."""
    index: dict[str, set[tuple[str, str]]] = {}
    pairs: set[tuple[str, str]] = set()
    errors: list[str] = []
    directory = repo_root / WORKFLOW_PREFIX
    paths = sorted(directory.glob("*.yml")) + sorted(directory.glob("*.yaml"))
    if not paths:
        errors.append(f"no workflow files found under {WORKFLOW_PREFIX}/")
    for path in paths:
        rel = path.relative_to(repo_root).as_posix()
        try:
            data = load_yaml(path)
        except (OSError, yaml.YAMLError) as exc:
            errors.append(f"workflow YAML cannot be loaded: {rel}: {exc}")
            continue
        jobs = data.get("jobs") if isinstance(data, dict) else None
        if not isinstance(jobs, dict):
            errors.append(f"workflow has no jobs mapping: {rel}")
            continue
        for job, job_data in jobs.items():
            pairs.add((rel, str(job)))
            steps = (job_data or {}).get("steps") if isinstance(job_data, dict) else None
            for step in steps or []:
                if isinstance(step, dict) and isinstance(step.get("run"), str):
                    keys, step_errors = extract_keys(step["run"])
                    errors.extend(f"{rel}:{job}: {error}" for error in step_errors)
                    for key in keys:
                        index.setdefault(key, set()).add((rel, str(job)))
    return index, pairs, errors


def parse_inventory_lines(text: str) -> set[str]:
    """Registered paths (mirrors scripts/check_scripts_registry.py line format)."""
    paths: set[str] = set()
    for line in text.splitlines():
        if line.startswith("- path: "):
            paths.add(line[len("- path: "):].strip().strip('"'))
    return paths


def inventory_paths(repo_root: Path) -> set[str]:
    path = repo_root / INVENTORY_REL
    if not path.is_file():
        return set()
    return parse_inventory_lines(path.read_text(encoding="utf-8", errors="replace"))


def makefile_targets(repo_root: Path) -> set[str]:
    """Targets defined in the Makefile and included .mk files."""
    targets: set[str] = set()
    makefiles = [repo_root / "Makefile"]
    makefiles.extend(sorted((repo_root / "include").glob("*.mk")))
    for path in makefiles:
        if not path.is_file():
            continue
        for line in path.read_text(encoding="utf-8", errors="replace").splitlines():
            if line.startswith("\t"):
                continue
            match = MAKEFILE_TARGET_RX.match(line)
            if match:
                targets.add(match.group(1))
    return targets


def command_key(command: str) -> tuple[str | None, str | None]:
    """Canonical key of one declared command; must hold exactly one invocation."""
    if not isinstance(command, str) or not command.strip():
        return None, "command must be a non-empty string"
    keys, errors = extract_keys(command)
    if errors:
        return None, "; ".join(errors)
    if len(keys) != 1:
        return None, f"command must contain exactly one repository invocation, got {sorted(keys)}"
    return next(iter(keys)), None


def check_entry_asset(key: str | None, entry: dict, ctx: dict) -> list[str]:
    """Declared command must resolve to a registered script or a real target."""
    errors: list[str] = []
    if key is None:
        return errors
    if key.startswith("make:"):
        if key[len("make:"):] not in ctx["targets"]:
            errors.append(f"{entry['id']}: make target does not exist in Makefile/include/*.mk: {key}")
        return errors
    if not (ctx["root"] / key).is_file():
        errors.append(f"{entry['id']}: command script does not exist: {key}")
    elif key not in ctx["inventory"]:
        errors.append(f"{entry['id']}: command script exists but is not registered in {INVENTORY_REL}: {key}")
    return errors


def validate_entry(entry: dict, index: int, ctx: dict) -> tuple[str | None, list[str]]:
    """Schema + asset checks for one entry; returns (key, errors)."""
    errors: list[str] = []
    label = f"entrypoints[{index}]"
    if not isinstance(entry, dict):
        return None, [f"{label}: must be a mapping"]
    unknown = sorted(set(entry) - ENTRY_ALLOWED)
    if unknown:
        errors.append(f"{label}: unknown keys {unknown}")
    missing = [key for key in ENTRY_REQUIRED if key not in entry]
    if missing:
        errors.append(f"{label}: missing required keys {missing}")
        return None, errors
    entry_id = entry["id"]
    if not isinstance(entry_id, str) or not ID_RX.fullmatch(entry_id):
        errors.append(f"{label}: id must match {ID_RX.pattern}")
    if not isinstance(entry.get("purpose"), str) or not entry["purpose"].strip():
        errors.append(f"{label} {entry_id}: purpose is required")
    if entry.get("working_dir") is None or not str(entry["working_dir"]).strip():
        errors.append(f"{label} {entry_id}: working_dir is required")
    if not isinstance(entry.get("prerequisites"), dict) or not entry["prerequisites"]:
        errors.append(f"{label} {entry_id}: prerequisites must be a non-empty {tool: version} mapping")
    if not isinstance(entry.get("toolchain"), str) or not entry["toolchain"].strip():
        errors.append(f"{label} {entry_id}: toolchain is required")
    if entry.get("resource_class") not in RESOURCE_CLASSES:
        errors.append(f"{label} {entry_id}: resource_class must be one of {sorted(RESOURCE_CLASSES)}")
    if entry.get("isolation") not in ISOLATION_MODES:
        errors.append(f"{label} {entry_id}: isolation must be one of {sorted(ISOLATION_MODES)}")
    if entry.get("concurrency") not in CONCURRENCY_MODES:
        errors.append(f"{label} {entry_id}: concurrency must be one of {sorted(CONCURRENCY_MODES)}")
    if not isinstance(entry.get("shared_resources"), list) or \
            any(not isinstance(item, str) or not item.strip() for item in entry["shared_resources"]):
        errors.append(f"{label} {entry_id}: shared_resources must be a list of strings (possibly empty)")
    if not isinstance(entry.get("evidence_outputs"), list) or not entry["evidence_outputs"] or \
            any(not isinstance(item, str) or not item.strip() for item in entry["evidence_outputs"]):
        errors.append(f"{label} {entry_id}: evidence_outputs must be a non-empty list of strings")
    errors.extend(validate_cleanup(f"{label} {entry_id}", entry.get("cleanup")))
    key, key_error = command_key(entry["command"])
    if key_error:
        errors.append(f"{label} {entry_id}: {key_error}")
    foreign = entry.get("repo") not in (None, LOCAL_REPO)
    if entry.get("repo") is not None and not isinstance(entry.get("repo"), str):
        errors.append(f"{label} {entry_id}: repo must be a string")
    if foreign:
        if entry["ci_mapping"] != "local-only":
            errors.append(f"{label} {entry_id}: foreign-repo entries must use ci_mapping: local-only")
        return key, errors
    errors.extend(check_entry_asset(key, entry, ctx))
    return key, errors


def validate_cleanup(label: str, cleanup) -> list[str]:
    """cleanup is {mode: self|none|command, reason?, command?}; none needs a reason."""
    errors: list[str] = []
    if not isinstance(cleanup, dict):
        return [f"{label}: cleanup must be a mapping with mode/reason/command/detail"]
    unknown = sorted(set(cleanup) - {"mode", "reason", "command", "detail"})
    if unknown:
        errors.append(f"{label}: unknown cleanup keys {unknown}")
    mode = cleanup.get("mode")
    if mode not in CLEANUP_MODES:
        errors.append(f"{label}: cleanup.mode must be one of {sorted(CLEANUP_MODES)}")
        return errors
    if mode == "none" and not str(cleanup.get("reason", "")).strip():
        errors.append(f"{label}: cleanup mode 'none' requires a non-empty reason")
    if mode == "command" and not str(cleanup.get("command", "")).strip():
        errors.append(f"{label}: cleanup mode 'command' requires a non-empty command")
    return errors


def validate_concurrency(entries: list[dict]) -> list[str]:
    """Unsafe shared-resource concurrency rules (NEW-12)."""
    errors: list[str] = []
    locks: dict[str, tuple[str, str]] = {}
    for entry in entries:
        if not isinstance(entry, dict) or entry.get("concurrency") not in CONCURRENCY_MODES:
            continue
        entry_id = entry.get("id", "?")
        shared = entry.get("shared_resources") or []
        cleanup = entry.get("cleanup") if isinstance(entry.get("cleanup"), dict) else {}
        signature = (str(cleanup.get("mode")), str(cleanup.get("command", "")))
        if entry["concurrency"] == "exclusive":
            if not str(entry.get("lock", "")).strip():
                errors.append(f"{entry_id}: exclusive entries must declare a lock")
            elif not LOCK_RX.fullmatch(str(entry["lock"])):
                errors.append(f"{entry_id}: lock must match {LOCK_RX.pattern}")
            if shared and not str(entry.get("lock", "")).strip():
                errors.append(f"{entry_id}: shared resources declared without a lock")
            if not cleanup:
                errors.append(f"{entry_id}: exclusive entries must declare cleanup")
        else:
            if shared:
                errors.append(f"{entry_id}: parallel-safe entries must not declare shared resources; serialize instead")
            if str(entry.get("lock", "")).strip():
                errors.append(f"{entry_id}: parallel-safe entries must not declare a lock")
        if entry.get("isolation") == "none" and shared and entry["concurrency"] != "exclusive":
            errors.append(f"{entry_id}: isolation none with fixed shared resources requires exclusive + lock")
        lock = str(entry.get("lock", "")).strip()
        if lock and entry["concurrency"] == "exclusive":
            if lock in locks and locks[lock] != signature:
                errors.append(
                    f"{entry_id}: lock {lock!r} is shared with inconsistent cleanup "
                    f"{signature} != {locks[lock]}"
                )
            locks.setdefault(lock, signature)
    return errors


def validate_ci_mapping(entry: dict, key: str | None, wf_index: dict, wf_pairs: set) -> list[str]:
    """ci_mapping must match exactly where the command actually runs (both ways)."""
    errors: list[str] = []
    entry_id = entry.get("id", "?")
    mapping = entry.get("ci_mapping")
    if mapping == "local-only":
        used = wf_index.get(key, set()) if key else set()
        if used:
            errors.append(f"{entry_id}: declared local-only but CI runs it at {sorted(used)}")
        return errors
    if not isinstance(mapping, list) or not mapping:
        return [f"{entry_id}: ci_mapping must be a non-empty list or the literal 'local-only'"]
    declared: set[tuple[str, str]] = set()
    for item in mapping:
        if not isinstance(item, dict) or set(item) != {"workflow", "job"}:
            errors.append(f"{entry_id}: ci_mapping items must be {{workflow, job}} mappings: {item!r}")
            continue
        workflow, job = str(item["workflow"]), str(item["job"])
        if (workflow, job) not in wf_pairs:
            errors.append(f"{entry_id}: ci_mapping workflow/job not found: {workflow}:{job}")
        declared.add((workflow, job))
    if key is None:
        return errors
    actual = wf_index.get(key, set())
    for location in sorted(declared - actual):
        errors.append(f"{entry_id}: ci_mapping lists {location} but its command never runs there")
    for location in sorted(actual - declared):
        errors.append(f"{entry_id}: command runs at {location} but ci_mapping does not list it")
    return errors


def validate_unmapped(unmapped, wf_index: dict, declared_keys: set[str]) -> list[str]:
    """Unknown-CI-command ratchet: complete, deduplicated, and non-stale."""
    errors: list[str] = []
    if not isinstance(unmapped, list):
        return ["unmapped_ci_commands must be a list"]
    seen: dict[str, str] = {}
    for index, item in enumerate(unmapped):
        label = f"unmapped_ci_commands[{index}]"
        if not isinstance(item, dict) or set(item) != {"command", "reason"}:
            errors.append(f"{label}: must be a {{command, reason}} mapping: {item!r}")
            continue
        command, reason = item["command"], item["reason"]
        if not isinstance(command, str) or not command.strip():
            errors.append(f"{label}: command must be a non-empty string")
            continue
        if not isinstance(reason, str) or not reason.strip():
            errors.append(f"{label} {command}: reason must be a non-empty string")
            continue
        if command in seen:
            errors.append(f"{label} {command}: duplicate ratchet line (first at {seen[command]})")
        seen[command] = label
        if command in declared_keys:
            errors.append(f"{label} {command}: command is already a declared entrypoint")
        elif command not in wf_index:
            errors.append(f"{label} {command}: ratchet line is stale, no workflow invokes this command")
    for key in sorted(set(wf_index) - declared_keys - set(seen)):
        errors.append(
            f"unknown CI validation command not declared and not in unmapped_ci_commands: "
            f"{key} at {sorted(wf_index[key])}"
        )
    return errors


def validate_manifest_header(data: dict, root: Path) -> list[str]:
    """Top-level schema, identity and record-schema reference checks."""
    errors: list[str] = []
    unknown = sorted(set(data) - TOP_ALLOWED)
    if unknown:
        errors.append(f"manifest: unknown top-level keys {unknown}")
    if data.get("schema_version") != 1:
        errors.append("manifest: schema_version must be 1")
    if data.get("rule") != "NEW-12":
        errors.append("manifest: rule must be NEW-12")
    if data.get("working_repo") != LOCAL_REPO:
        errors.append(f"manifest: working_repo must be {LOCAL_REPO}")
    record_ref = data.get("record_schema") or {}
    if not isinstance(record_ref, dict) or not str(record_ref.get("reference", "")).strip():
        errors.append("manifest: record_schema.reference is required")
    else:
        ref = root / str(record_ref["reference"])
        if not ref.is_file():
            errors.append(f"manifest: record_schema.reference does not exist: {record_ref['reference']}")
    return errors


def validate_entries(entries, ctx: dict) -> tuple[list[tuple[dict, str | None]], list[str]]:
    """Per-entry schema/assets; also rejects duplicate ids."""
    errors: list[str] = []
    validated: list[tuple[dict, str | None]] = []
    keys: dict[str, str] = {}
    for index, entry in enumerate(entries):
        key, entry_errors = validate_entry(entry, index, ctx)
        errors.extend(entry_errors)
        if not isinstance(entry, dict):
            continue
        validated.append((entry, key))
        entry_id = entry.get("id")
        if isinstance(entry_id, str) and ID_RX.fullmatch(entry_id):
            if entry_id in keys:
                errors.append(
                    f"entrypoints[{index}]: duplicate id {entry_id} (first at {keys[entry_id]})"
                )
            keys[entry_id] = f"entrypoints[{index}]"
    return validated, errors


def run_check(repo_root: Path, manifest_path: Path | None = None) -> list[str]:
    """Full NEW-12 manifest + workflow ratchet validation."""
    root = repo_root.resolve()
    manifest = manifest_path or root / DEFAULT_MANIFEST
    try:
        data = load_yaml(manifest)
    except (OSError, yaml.YAMLError) as exc:
        return [f"manifest cannot be loaded: {exc}"]
    if not isinstance(data, dict):
        return ["manifest must be a mapping"]
    errors = validate_manifest_header(data, root)
    ctx = {
        "root": root,
        "inventory": inventory_paths(root),
        "targets": makefile_targets(root),
    }
    if not ctx["inventory"]:
        errors.append(f"inventory missing or empty: {INVENTORY_REL}")
    wf_index, wf_pairs, wf_errors = workflow_index(root)
    errors.extend(wf_errors)
    entries = data.get("entrypoints")
    if not isinstance(entries, list) or not entries:
        errors.append("manifest: entrypoints must be a non-empty list")
        return errors
    validated, entry_errors = validate_entries(entries, ctx)
    errors.extend(entry_errors)
    declared_keys = {key for _, key in validated if key}
    for entry, key in validated:
        errors.extend(validate_ci_mapping(entry, key, wf_index, wf_pairs))
    errors.extend(validate_concurrency([entry for entry, _ in validated]))
    errors.extend(validate_unmapped(data.get("unmapped_ci_commands"), wf_index, declared_keys))
    return errors


def validate_record(record, declared_ids: set[str], allow: set[str]) -> list[str]:
    """Validate one NEW-12 evidence record (JSON dict)."""
    errors: list[str] = []
    if not isinstance(record, dict):
        return ["record must be a JSON mapping"]
    unknown = sorted(set(record) - set(RECORD_REQUIRED) - set(RECORD_OPTIONAL))
    if unknown:
        errors.append(f"record: unknown keys {unknown} (policy fields allowed: {sorted(RECORD_OPTIONAL)})")
    waived = set(allow)
    illegal = sorted(waived - RECORD_ALLOWABLE)
    if illegal:
        errors.append(f"--allow only accepts {sorted(RECORD_ALLOWABLE)}, got {illegal}")
    for field in RECORD_REQUIRED:
        if field in record:
            continue
        if field in waived:
            continue
        errors.append(f"record: missing required field {field}")
    verdict = record.get("verdict")
    if verdict is not None and verdict not in VERDICTS:
        errors.append(f"record: verdict must be one of {sorted(VERDICTS)}")
    exit_code = record.get("exit_code")
    if "exit_code" in record and (isinstance(exit_code, bool) or not isinstance(exit_code, int)):
        errors.append("record: exit_code must be an integer (bool is not an exit code)")
    commit = record.get("commit_sha")
    if "commit_sha" in record and (not isinstance(commit, str) or not SHA_RX.fullmatch(commit)):
        errors.append("record: commit_sha must be 40 lowercase hex characters")
    environment = record.get("environment")
    if "environment" in record:
        ok = (isinstance(environment, str) and environment.strip()) or (
            isinstance(environment, dict) and bool(environment))
        if not ok:
            errors.append("record: environment must be a non-empty string or non-empty mapping")
    evidence = record.get("evidence_path")
    if "evidence_path" in record and (not isinstance(evidence, str) or not evidence.strip()):
        errors.append("record: evidence_path must be a non-empty string")
    command = record.get("command")
    if not isinstance(command, str) or not command.strip():
        errors.append("record: command must be a non-empty string (the exact executed command)")
        return errors
    entry_id = record.get("entrypoint_id")
    if verdict == "PASS":
        if not entry_id:
            errors.append("record: a PASS verdict must cite entrypoint_id of a declared validation entrypoint")
        elif entry_id not in declared_ids:
            errors.append(f"record: entrypoint_id {entry_id!r} is not a declared entrypoint")
    elif entry_id is not None and entry_id not in declared_ids:
        errors.append(f"record: entrypoint_id {entry_id!r} is not a declared entrypoint")
    return errors


def cmd_check(args: argparse.Namespace) -> int:
    root = Path(args.repo_root).resolve()
    manifest = Path(args.manifest).resolve() if args.manifest else None
    errors = run_check(root, manifest)
    if errors:
        for error in errors:
            print(f"FAIL: {error}")
        print(f"check_validation_entrypoints: {len(errors)} error(s)")
        return 1
    manifest_rel = (manifest or root / DEFAULT_MANIFEST).relative_to(root)
    print(f"check_validation_entrypoints: OK (manifest={manifest_rel})")
    return 0


def cmd_record(args: argparse.Namespace) -> int:
    root = Path(args.repo_root).resolve()
    manifest = Path(args.manifest).resolve() if args.manifest else root / DEFAULT_MANIFEST
    try:
        data = load_yaml(manifest)
        entries = data.get("entrypoints") or []
    except (OSError, yaml.YAMLError) as exc:
        print(f"FAIL: manifest cannot be loaded: {exc}")
        return 1
    declared: dict[str, str | None] = {}
    for entry in entries:
        if isinstance(entry, dict) and isinstance(entry.get("id"), str):
            declared[entry["id"]], _ = command_key(entry.get("command", ""))
    try:
        record = json.loads(Path(args.record).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        print(f"FAIL: record cannot be loaded: {exc}")
        return 1
    errors = validate_record(record, set(declared), set(args.allow))
    errors.extend(_record_pass_key_errors(record, declared))
    if errors:
        for error in errors:
            print(f"FAIL: {error}")
        print(f"record validation failed: {len(errors)} error(s)")
        return 1
    print(
        f"record OK: {args.record} "
        f"(entrypoint={record.get('entrypoint_id') or '-'}, verdict={record.get('verdict')})"
    )
    return 0


def _record_pass_key_errors(record: dict, declared: dict[str, str | None]) -> list[str]:
    """For PASS records, compare the recorded command key with the entry key."""
    if record.get("verdict") != "PASS" or not record.get("entrypoint_id"):
        return []
    entry_key = declared.get(record["entrypoint_id"])
    if entry_key is None:
        return []
    recorded_key, key_error = command_key(record.get("command", ""))
    if key_error or recorded_key != entry_key:
        return [
            f"record: PASS claims entrypoint {record['entrypoint_id']} but the recorded command "
            f"is not its canonical command ({record.get('command')!r} != key {entry_key!r}) — "
            "a weaker substitute may not report the canonical gate as passed"
        ]
    return []


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    subparsers = parser.add_subparsers(dest="subcommand", required=True)

    check = subparsers.add_parser("check", help="validate the manifest against this repository")
    check.add_argument("--repo-root", type=Path, default=Path("."))
    check.add_argument("--manifest", type=Path, default=None, help="override manifest path")

    record = subparsers.add_parser("record", help="validate one NEW-12 evidence record (JSON)")
    record.add_argument("record", type=str, help="path to the evidence record JSON file")
    record.add_argument("--repo-root", type=Path, default=Path("."))
    record.add_argument("--manifest", type=Path, default=None, help="override manifest path")
    record.add_argument(
        "--allow", action="append", default=[], metavar="FIELD",
        help="explicitly accept a record missing this field (only "
             f"{sorted(RECORD_ALLOWABLE)} are waivable; policy supplies it at file level)",
    )

    args = parser.parse_args(argv)
    if args.subcommand == "check":
        return cmd_check(args)
    return cmd_record(args)


if __name__ == "__main__":
    sys.exit(main())
