#!/usr/bin/env python3
"""NEW-10 generated-code provenance and drift checker (umbrella issue #216).

Subcommands:
  check                       Validate docs/reference/engineering/generated-code-provenance.yml
                              (fail-closed schema + path existence where a repository
                              directory is known).
  pins                        Re-read every declared generator pin from its pinned
                              source file in that repository and compare. Backend pins
                              are read from this repository; sibling pins require
                              --flutter-dir / --admin-dir. A family whose repository
                              directory is not supplied is reported NOT_VERIFIED and
                              makes the exit code 2: CI must never silently pass an
                              unverified pin.
  diff --base <sha> [--body-file <path>]
                              For backend-owned families: an output that changed while
                              none of its declared source inputs changed is BLOCKED
                              (exit 2) unless the PR body contains a line
                              `NEW-10-EMERGENCY: <family-id>: <reason>`. Vendored
                              families are exempt by declaration and printed as such.

Exit codes:
  check : 0 valid, 1 invalid inventory (fail-closed).
  pins  : 0 every family verified OK, 1 a verified mismatch/missing pin or
          generator, 2 at least one family NOT_VERIFIED (no hard failure found).
  diff  : 0 OK, 1 inventory/malformed-acknowledgement error, 2 BLOCKED.

Design rules (PRD NEW-10):
  - reuse the existing drift gates; this checker owns the inventory schema,
    the pin audit and the backend output-mutation rule only;
  - vendored copies are modelled explicitly (no inputs, vendor: true, with a
    recorded reason / owner / review trigger) and exempt by declaration;
  - fail closed on unknown, unmapped, or malformed input.
"""
from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from pathlib import Path

import yaml

REPOS = ("backend", "imboyapp", "imboyadmin")
ROOT_KEYS = {"schema_version", "families"}
FAMILY_KEYS = {"id", "repo", "description", "generator", "source_inputs",
               "outputs", "vendor", "local_only", "emergency", "pin", "ci"}
GENERATOR_KEYS = {"entry", "regenerate", "check"}
PIN_KEYS = {"value", "source", "pattern"}
EMERGENCY_KEYS = {"reason", "owner", "review"}
CI_KEYS = {"repo", "workflow", "job", "step"}
FAMILY_ID_RX = re.compile(r"^[a-z0-9][a-z0-9-]*$")
EMERGENCY_ACK_RX = re.compile(r"^NEW-10-EMERGENCY:\s*([a-z0-9][a-z0-9-]*)\s*:\s*(\S.*)$",
                              re.M)
INVENTORY_PATH = (Path(__file__).resolve().parents[3]
                  / "docs/reference/engineering/generated-code-provenance.yml")
# Sibling repositories declare their generator entries relative to their own
# checkout ("../imboy/..."); map those prefixes onto the backend directory.
CROSS_REPO_PREFIXES = {"../imboy/": "backend", "../imboyapp/": "imboyapp",
                       "../imboyadmin/": "imboyadmin"}

REPO = next((p for p in Path(__file__).resolve().parents
             if (p / "Makefile").is_file() and (p / "src").is_dir()
             and (p / "scripts").is_dir()), None)
if REPO is None:
    raise RuntimeError("cannot locate repository root from " + str(__file__))


# ---------------------------------------------------------------------------
# loading + schema validation (fail-closed)
# ---------------------------------------------------------------------------

def load_inventory(path: Path) -> dict:
    with path.open(encoding="utf-8") as stream:
        return yaml.safe_load(stream)


def safe_path(raw: object) -> str | None:
    """Return the path unchanged when repo-relative and traversal-free."""
    if not isinstance(raw, str) or not raw.strip():
        return None
    path = raw.strip()
    if path.startswith("/") or ".." in Path(path).parts or not Path(path).parts:
        return None
    return path


def path_matches(path: str, pattern: str) -> bool:
    if pattern.endswith("/"):
        return path.startswith(pattern)
    return path == pattern


def validate_inventory(document: object, repo_dirs: dict) -> list[str]:
    """Return a list of invariant violations (empty = valid).

    repo_dirs maps each repo name to a checkout directory or None. File
    existence is only validated for repositories whose directory is known,
    so schema-only checks stay possible without sibling checkouts.
    """
    errors: list[str] = []
    if not isinstance(document, dict) or document.get("schema_version") != 1:
        return ["inventory must be a schema_version 1 mapping"]
    unknown_root = sorted(set(document) - ROOT_KEYS)
    if unknown_root:
        errors.append(f"unknown root keys: {', '.join(unknown_root)}")
    families = document.get("families")
    if not isinstance(families, list) or not families:
        return errors + ["families must be a non-empty list"]

    seen_ids: set[str] = set()
    claimed: list[tuple[str, str]] = []
    for index, family in enumerate(families):
        prefix = f"family[{index}]"
        if not isinstance(family, dict):
            errors.append(f"{prefix}: must be a mapping")
            continue
        errors.extend(_validate_family(family, prefix, repo_dirs, seen_ids))
        claimed.extend((fid, output) for output in family.get("outputs", [])
                       if (fid := family.get("id")) and safe_path(output) is not None)
    errors.extend(_validate_output_ownership(claimed))
    return errors


def _validate_family(family: dict, prefix: str, repo_dirs: dict,
                     seen_ids: set) -> list[str]:
    errors: list[str] = []
    fid = family.get("id")
    if not isinstance(fid, str) or not FAMILY_ID_RX.match(fid):
        return [f"{prefix}: id must match {FAMILY_ID_RX.pattern}"]
    if fid in seen_ids:
        errors.append(f"duplicate family id: {fid}")
    seen_ids.add(fid)
    prefix = f"family {fid}"
    unknown = sorted(set(family) - FAMILY_KEYS)
    if unknown:
        errors.append(f"{prefix}: unknown keys: {', '.join(unknown)}")
    repo = family.get("repo")
    if repo not in REPOS:
        errors.append(f"{prefix}: repo must be one of {list(REPOS)}")
    if not isinstance(family.get("description"), str) or not family["description"].strip():
        errors.append(f"{prefix}: description must be a non-empty string")
    generator = family.get("generator")
    if not isinstance(generator, dict) or sorted(set(generator) - GENERATOR_KEYS) \
            or not all(isinstance(generator.get(k), str) and generator[k].strip()
                       for k in GENERATOR_KEYS):
        errors.append(f"{prefix}: generator must map entry/regenerate/check to non-empty strings")
    errors.extend(_validate_lists(family, prefix))
    vendor = family.get("vendor", False)
    local_only = family.get("local_only", False)
    if not isinstance(vendor, bool) or not isinstance(local_only, bool):
        errors.append(f"{prefix}: vendor and local_only must be booleans")
    errors.extend(_validate_emergency(family, prefix, vendor))
    if local_only and family.get("ci"):
        errors.append(f"{prefix}: local_only families cannot declare a ci check")
    if family.get("pin"):
        errors.extend(_validate_pin(family["pin"], f"{prefix} pin", repo_dirs, repo))
    if family.get("ci"):
        errors.extend(_validate_ci(family["ci"], f"{prefix} ci", repo_dirs))
    if repo_dirs.get(repo):
        errors.extend(_validate_family_paths(family, prefix, repo_dirs))
    return errors


def _validate_lists(family: dict, prefix: str) -> list[str]:
    errors: list[str] = []
    vendor = family.get("vendor", False)
    inputs = family.get("source_inputs", [])
    if not isinstance(inputs, list):
        errors.append(f"{prefix}: source_inputs must be a list")
    elif vendor and inputs:
        errors.append(f"{prefix}: vendored families must declare no source_inputs")
    else:
        for entry in inputs:
            repo, path = _input_entry(entry)
            if repo is None or path is None:
                errors.append(f"{prefix}: source_inputs entries must be repo paths "
                              "or {repo, path} mappings with safe paths")
    outputs = family.get("outputs")
    if not isinstance(outputs, list) or not outputs:
        errors.append(f"{prefix}: outputs must be a non-empty list")
        return errors
    for output in outputs:
        if safe_path(output) is None:
            errors.append(f"{prefix}: unsafe output path: {output!r}")
    return errors


def _input_entry(entry: object) -> tuple[str | None, str | None]:
    if isinstance(entry, str):
        return "family", safe_path(entry)
    if isinstance(entry, dict) and set(entry) <= {"repo", "path"}:
        return entry.get("repo"), safe_path(entry.get("path"))
    return None, None


def _validate_emergency(family: dict, prefix: str, vendor: bool) -> list[str]:
    emergency = family.get("emergency")
    if not vendor:
        if emergency not in (None, {}):
            return [f"{prefix}: emergency is only allowed on vendored families"]
        return []
    if not isinstance(emergency, dict) or sorted(set(emergency) - EMERGENCY_KEYS) \
            or not all(isinstance(emergency.get(k), str) and emergency[k].strip()
                       for k in EMERGENCY_KEYS):
        return [f"{prefix}: vendored families need emergency reason/owner/review"]
    return []


def _validate_pin(pin: object, prefix: str, repo_dirs: dict, repo: object) -> list[str]:
    if not isinstance(pin, dict) or sorted(set(pin) - PIN_KEYS) \
            or not all(isinstance(pin.get(k), str) and pin[k].strip() for k in PIN_KEYS):
        return [f"{prefix}: must map value/source/pattern to non-empty strings"]
    errors: list[str] = []
    if safe_path(pin["source"]) is None:
        errors.append(f"{prefix}: unsafe source path: {pin['source']!r}")
    try:
        re.compile(pin["pattern"], re.M | re.S)
    except re.error as exc:
        errors.append(f"{prefix}: pattern does not compile: {exc}")
    if errors:
        return errors
    directory = repo_dirs.get(repo) if isinstance(repo, str) else None
    if directory and not (Path(directory) / pin["source"]).is_file():
        errors.append(f"{prefix}: pin source missing in repo: {pin['source']}")
    return errors


def _validate_ci(ci: object, prefix: str, repo_dirs: dict) -> list[str]:
    if not isinstance(ci, dict) or sorted(set(ci) - CI_KEYS) \
            or not all(isinstance(ci.get(k), str) and ci[k].strip() for k in CI_KEYS):
        return [f"{prefix}: must map repo/workflow/job/step to non-empty strings"]
    if ci.get("repo") not in REPOS:
        return [f"{prefix}: repo must be one of {list(REPOS)}"]
    if safe_path(ci["workflow"]) is None:
        return [f"{prefix}: unsafe workflow path: {ci['workflow']!r}"]
    directory = repo_dirs.get(ci["repo"])
    if directory and not (Path(directory) / ci["workflow"]).exists():
        return [f"{prefix}: workflow missing in repo: {ci['workflow']}"]
    return []


def _validate_family_paths(family: dict, prefix: str, repo_dirs: dict) -> list[str]:
    directory = Path(repo_dirs[family["repo"]])
    errors: list[str] = []
    if not family.get("local_only"):
        # local_only families are generated into gitignored paths at build
        # time; their declared outputs intentionally never exist in a checkout.
        for output in family.get("outputs", []):
            if safe_path(output) and not (directory / output).exists():
                errors.append(f"{prefix}: output missing in repo: {output}")
    for entry in family.get("source_inputs", []):
        repo, path = _input_entry(entry)
        owner = repo_dirs.get(family["repo"] if repo == "family" else repo)
        if owner and path and not (Path(owner) / path).exists():
            errors.append(f"{prefix}: source input missing in repo: {path}")
    return errors


def _validate_output_ownership(claimed: list) -> list[str]:
    errors: list[str] = []
    for index, (owner_a, path_a) in enumerate(claimed):
        for owner_b, path_b in claimed[index + 1:]:
            if owner_a == owner_b:
                continue
            if path_a == path_b \
                    or (path_a.endswith("/") and path_b.startswith(path_a)) \
                    or (path_b.endswith("/") and path_a.startswith(path_b)):
                errors.append(f"output claimed by two families: {path_a} "
                              f"({owner_a}) vs {path_b} ({owner_b})")
    return errors


# ---------------------------------------------------------------------------
# pins audit
# ---------------------------------------------------------------------------

def repo_dirs_for(repo_root: Path, flutter_dir: str | None,
                  admin_dir: str | None) -> dict:
    return {"backend": repo_root,
            "imboyapp": Path(flutter_dir) if flutter_dir else None,
            "imboyadmin": Path(admin_dir) if admin_dir else None}


def _pin_status(family: dict, directory: Path) -> tuple[str, str]:
    pin = family["pin"]
    source = Path(directory) / pin["source"]
    if not source.is_file():
        return "PIN_SOURCE_MISSING", f"pin source not found: {pin['source']}"
    # Patterns may anchor to line starts and span lockfile blocks; MULTILINE
    # and DOTALL are part of the contract for every declared pattern.
    match = re.search(re.compile(pin["pattern"], re.M | re.S),
                      source.read_text(encoding="utf-8"))
    if match is None:
        return "PATTERN_NO_MATCH", f"pattern not found in {pin['source']}"
    found = match.group(1)
    if found != pin["value"]:
        return "MISMATCH", f"declared {pin['value']}, pinned in repo {found}"
    return "OK", f"pin {found} == {pin['source']}"


def _in_repo_status(family: dict, repo_dirs: dict) -> tuple[str, str]:
    entry = family["generator"]["entry"]
    owner_repo, relative = next(((target, entry[len(prefix):])
                                 for prefix, target in CROSS_REPO_PREFIXES.items()
                                 if entry.startswith(prefix)), (None, None))
    directory = repo_dirs.get(owner_repo) if owner_repo else repo_dirs.get(family["repo"])
    if directory is None:
        return "NOT_VERIFIED", "repository directory not supplied"
    if relative is not None:
        exists = (Path(directory) / relative).is_file()
    else:
        exists = (Path(directory) / entry).is_file()
    if not exists:
        return "IN_REPO_MISSING", f"generator entry not found: {entry}"
    return "IN_REPO_OK", "first-party generator, version = its repository commit"


def pin_statuses(document: dict, repo_dirs: dict) -> list[dict]:
    rows: list[dict] = []
    for family in document["families"]:
        fid = family["id"]
        directory = repo_dirs.get(family["repo"])
        if directory is None:
            rows.append({"family": fid, "repo": family["repo"], "status": "NOT_VERIFIED",
                         "detail": "repository directory not supplied"})
        elif family.get("pin"):
            status, detail = _pin_status(family, directory)
            rows.append({"family": fid, "repo": family["repo"],
                         "status": status, "detail": detail})
        else:
            status, detail = _in_repo_status(family, repo_dirs)
            rows.append({"family": fid, "repo": family["repo"],
                         "status": status, "detail": detail})
    return rows


PIN_FAILURE_STATUSES = {"MISMATCH", "PIN_SOURCE_MISSING", "PATTERN_NO_MATCH",
                        "GENERATOR_MISSING", "IN_REPO_MISSING"}


def pins_exit_code(rows: list[dict]) -> int:
    if any(row["status"] in PIN_FAILURE_STATUSES for row in rows):
        return 1
    if any(row["status"] == "NOT_VERIFIED" for row in rows):
        return 2
    return 0


def pins_text_report(rows: list[dict]) -> str:
    lines = ["## NEW-10 generator pins"]
    for row in rows:
        lines.append(f"- {row['family']} [{row['repo']}]: {row['status']} — {row['detail']}")
    unverified = sum(1 for row in rows if row["status"] == "NOT_VERIFIED")
    if unverified:
        lines.append(f"NOT_VERIFIED families ({unverified}) are failures to verify, "
                     "not passes: supply the repository directories in CI.")
    return "\n".join(lines) + "\n"


# ---------------------------------------------------------------------------
# diff: backend output-mutation rule
# ---------------------------------------------------------------------------

def changed_files(base: str, repo_dir: Path, head: str = "HEAD") -> list[str]:
    merge_base = subprocess.run(
        ["git", "merge-base", base, head], cwd=repo_dir,
        capture_output=True, text=True, check=True,
    ).stdout.strip()
    out = subprocess.run(
        ["git", "diff", "--name-only", f"{merge_base}..{head}"], cwd=repo_dir,
        capture_output=True, text=True, check=True,
    ).stdout
    return sorted({line for line in out.splitlines() if line.strip()})


def parse_acknowledgements(body: str, known_ids: set) -> dict:
    """Return {family_id: reason}; unknown family ids are a malformed input."""
    acks: dict = {}
    for match in EMERGENCY_ACK_RX.finditer(body):
        fid, reason = match.group(1), match.group(2).strip()
        if fid not in known_ids:
            raise ValueError(f"NEW-10-EMERGENCY references unknown family id: {fid}")
        acks[fid] = reason
    return acks


def backend_families(document: dict) -> list[dict]:
    return [family for family in document["families"] if family["repo"] == "backend"]


def diff_verdicts(document: dict, changed: list[str], acks: dict) -> dict:
    """Classify backend families into ok / vendor_exempt / blocked records."""
    records: list[dict] = []
    for family in backend_families(document):
        touched = [path for path in changed
                   for pattern in family["outputs"] if path_matches(path, pattern)]
        if not touched:
            continue
        fid = family["id"]
        if family.get("vendor"):
            records.append({"family": fid, "status": "VENDOR_EXEMPT", "outputs": touched,
                            "detail": "vendored family, exempt by declaration"})
            continue
        inputs_touched = [path for path in changed
                          for entry in family.get("source_inputs", [])
                          for input_repo, input_path in [_input_entry(entry)]
                          if input_repo in ("family", "backend") and input_path
                          and path_matches(path, input_path)]
        if inputs_touched:
            records.append({"family": fid, "status": "OK", "outputs": touched,
                            "inputs": inputs_touched,
                            "detail": "output changed together with its source inputs"})
        elif fid in acks:
            records.append({"family": fid, "status": "ACKNOWLEDGED", "outputs": touched,
                            "inputs": [], "acknowledgement": acks[fid],
                            "detail": "hand edit acknowledged via NEW-10-EMERGENCY"})
        else:
            records.append({"family": fid, "status": "BLOCKED", "outputs": touched,
                            "inputs": [],
                            "detail": "generated output changed without any source "
                                      "input change; regenerate from the source or "
                                      "add 'NEW-10-EMERGENCY: <family-id>: <reason>' "
                                      "to the PR body"})
    return {"status": "BLOCKED" if any(r["status"] == "BLOCKED" for r in records) else "OK",
            "families": records, "acknowledged": dict(acks)}


def diff_text_report(verdict: dict, base: str) -> str:
    lines = [f"## NEW-10 generated-output drift (base `{base}`)"]
    if not verdict["families"]:
        lines.append("")
        lines.append("No backend generated output changed.")
    for record in verdict["families"]:
        lines.append("")
        lines.append(f"- **{record['family']}**: {record['status']} — {record['detail']}")
        for output in record["outputs"]:
            lines.append(f"  - output: `{output}`")
    if verdict["status"] == "BLOCKED":
        lines.append("")
        lines.append("Change generated files only through their source inputs "
                     "(PRD NEW-10), or acknowledge an emergency hand edit with "
                     "`NEW-10-EMERGENCY: <family-id>: <reason>` in the PR body.")
    return "\n".join(lines) + "\n"


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------

def _run_check(args) -> int:
    document = load_inventory(Path(args.inventory))
    errors = validate_inventory(document, repo_dirs_for(REPO, args.flutter_dir, args.admin_dir))
    if errors:
        for error in errors:
            print(f"generated-code provenance: {error}", file=sys.stderr)
        return 1
    print(f"generated-code provenance inventory OK: {len(document['families'])} families")
    return 0


def _run_pins(args) -> int:
    document = load_inventory(Path(args.inventory))
    errors = validate_inventory(document, repo_dirs_for(REPO, args.flutter_dir, args.admin_dir))
    if errors:
        for error in errors:
            print(f"generated-code provenance: {error}", file=sys.stderr)
        return 1
    rows = pin_statuses(document, repo_dirs_for(REPO, args.flutter_dir, args.admin_dir))
    print(pins_text_report(rows))
    if args.github_output:
        code = pins_exit_code(rows)
        overall = {0: "OK", 1: "FAILED", 2: "NOT_VERIFIED"}[code]
        with open(args.github_output, "a", encoding="utf-8") as stream:
            stream.write(f"new10_pins_status={overall}\n")
            stream.write(f"new10_pins_unverified="
                         f"{sum(1 for r in rows if r['status'] == 'NOT_VERIFIED')}\n")
    return pins_exit_code(rows)


def _run_diff(args) -> int:
    document = load_inventory(Path(args.inventory))
    errors = validate_inventory(document, repo_dirs_for(REPO, args.flutter_dir, args.admin_dir))
    if errors:
        for error in errors:
            print(f"generated-code provenance: {error}", file=sys.stderr)
        return 1
    known_ids = {family["id"] for family in document["families"]}
    try:
        acks = parse_acknowledgements(_body_text(args), known_ids)
        changed = changed_files(args.base, REPO, args.head)
    except (ValueError, subprocess.CalledProcessError) as exc:
        print(f"generated-code provenance diff: {exc}", file=sys.stderr)
        return 1
    verdict = diff_verdicts(document, changed, acks)
    if args.format == "json":
        print(json.dumps(verdict, indent=2))
    else:
        print(diff_text_report(verdict, args.base))
    return 2 if verdict["status"] == "BLOCKED" else 0


def _body_text(args) -> str:
    if not args.body_file:
        return ""
    return Path(args.body_file).read_text(encoding="utf-8")


def _add_repo_dirs(parser) -> None:
    parser.add_argument("--inventory", default=str(INVENTORY_PATH))
    parser.add_argument("--flutter-dir", help="imboyapp checkout for sibling families")
    parser.add_argument("--admin-dir", help="imboyadmin checkout for sibling families")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = parser.add_subparsers(dest="command", required=True)
    for name, help_text in (("check", "validate the inventory invariants"),
                            ("pins", "verify declared generator pins"),
                            ("diff", "backend output-mutation rule on a base..HEAD diff")):
        child = sub.add_parser(name, help=help_text)
        _add_repo_dirs(child)
        child.add_argument("--format", choices=("text", "json"), default="text")
    sub.choices["pins"].add_argument("--github-output", help="append key=value status lines")
    diff_parser = sub.choices["diff"]
    diff_parser.add_argument("--base", required=True, help="base commit SHA (PR base)")
    diff_parser.add_argument("--head", default="HEAD")
    diff_parser.add_argument("--body-file", help="PR body file for NEW-10-EMERGENCY lines")

    args = parser.parse_args(argv)
    return {"check": _run_check, "pins": _run_pins, "diff": _run_diff}[args.command](args)


if __name__ == "__main__":
    sys.exit(main())
