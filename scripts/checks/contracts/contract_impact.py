#!/usr/bin/env python3
"""NEW-09 shared API contract impact classifier (issues #250 / umbrella #216).

Subcommands:
  map-check                  Validate docs/reference/engineering/api-contract-impact-map.yml
                             against this repository (fail-closed).
  impact --base <sha>        Classify the git diff merge-base(base, HEAD)..HEAD into
                             impacted contract families and their required consumer
                             checks. Any changed file under a watched root that no
                             family classifies is an error (exit 2).

Design rules (PRD NEW-09 / issue #250):
  - reuse the existing Backend API Contract Gate, never a second orchestrator;
  - source-file existence is not compatibility evidence: consumers carry an
    explicit evidence_policy (ci_check / exact_sha_receipt / review_required);
  - fail closed on unknown, unmapped, or malformed input.
"""
from __future__ import annotations

import argparse
import fnmatch
import json
import subprocess
import sys
from pathlib import Path

import yaml

VALID_DIRECTIONS = {"producer_first_additive", "producer_first_breaking",
                    "consumer_first", "lockstep"}
VALID_POLICIES = {"ci_check", "exact_sha_receipt", "review_required"}

REPO = next((p for p in Path(__file__).resolve().parents
             if (p / "Makefile").is_file() and (p / "src").is_dir()
             and (p / "scripts").is_dir()), None)
if REPO is None:
    raise RuntimeError("cannot locate repository root from " + str(__file__))
MAP_PATH = REPO / "docs/reference/engineering/api-contract-impact-map.yml"


# ---------------------------------------------------------------------------
# loading + validation
# ---------------------------------------------------------------------------

def load_map(path: Path) -> dict:
    with path.open(encoding="utf-8") as stream:
        return yaml.safe_load(stream)


def validate_map(root: Path, document: object) -> list[str]:
    """Return a list of invariant violations (empty = valid)."""
    errors: list[str] = []
    if not isinstance(document, dict) or document.get("schema_version") != 1:
        return ["impact map must be a schema_version 1 mapping"]

    watched = document.get("watched_roots")
    if not isinstance(watched, list) or not watched:
        return ["watched_roots must be a non-empty list"]
    for entry in watched:
        if not isinstance(entry, str) or not entry.strip():
            errors.append(f"watched_roots entry invalid: {entry!r}")
            continue
        if not (root / entry).exists():
            errors.append(f"watched root does not exist in repo: {entry}")

    families = document.get("families")
    if not isinstance(families, list) or not families:
        errors.append("families must be a non-empty list")
        return errors

    seen_ids: set[str] = set()
    covering_paths: list[str] = []
    for index, family in enumerate(families):
        fid = family.get("id") if isinstance(family, dict) else None
        prefix = f"family[{index}]"
        if not isinstance(fid, str) or not fid.strip():
            errors.append(f"{prefix}: missing family id")
            continue
        if fid in seen_ids:
            errors.append(f"duplicate family id: {fid}")
        seen_ids.add(fid)
        prefix = f"family {fid}"

        source = family.get("canonical_source")
        if not isinstance(source, str) or not source.strip():
            errors.append(f"{prefix}: canonical_source must be a repo path")
        elif not (root / source).exists():
            errors.append(f"{prefix}: canonical_source missing in repo: {source}")

        paths = family.get("paths")
        if not isinstance(paths, list) or not paths or not all(isinstance(p, str) and p.strip() for p in paths):
            errors.append(f"{prefix}: paths must be a non-empty list of strings")
        else:
            covering_paths.extend(paths)

        if family.get("compatibility_direction") not in VALID_DIRECTIONS:
            errors.append(f"{prefix}: compatibility_direction must be one of {sorted(VALID_DIRECTIONS)}")
        for field in ("rollout", "mixed_version_window"):
            value = family.get(field)
            if not isinstance(value, str) or not value.strip():
                errors.append(f"{prefix}: missing non-empty {field}")

        consumers = family.get("consumers")
        if not isinstance(consumers, list) or not consumers:
            errors.append(f"{prefix}: consumers must be a non-empty list")
            continue
        for cindex, consumer in enumerate(consumers):
            cprefix = f"{prefix} consumer[{cindex}]"
            if not isinstance(consumer, dict):
                errors.append(f"{cprefix}: must be a mapping")
                continue
            repo = consumer.get("repo")
            if not isinstance(repo, str) or "/" not in repo:
                errors.append(f"{cprefix}: repo must be an owner/name string")
            policy = consumer.get("evidence_policy")
            if policy not in VALID_POLICIES:
                errors.append(f"{cprefix}: evidence_policy must be one of {sorted(VALID_POLICIES)}")
                continue
            check = consumer.get("required_check")
            if policy in {"ci_check", "exact_sha_receipt"}:
                if not isinstance(check, str) or not check.strip():
                    errors.append(f"{cprefix}: {policy} requires a non-empty required_check name")
            elif not isinstance(consumer.get("note"), str) or not consumer["note"].strip():
                errors.append(f"{cprefix}: review_required requires a non-empty note")

    # every exact-file watched root must be classified by at least one family
    # path; directory roots keep their fail-closed behaviour at impact time.
    for entry in watched:
        if isinstance(entry, str) and (root / entry).is_file():
            if not any(fnmatch.fnmatch(entry, pattern) or entry == pattern
                       for pattern in covering_paths):
                errors.append(f"watched root {entry} is not classified by any family path")
    return errors


# ---------------------------------------------------------------------------
# classification
# ---------------------------------------------------------------------------

def watched_match(path: str, watched: list[str]) -> bool:
    for root_entry in watched:
        if path == root_entry or path.startswith(root_entry.rstrip("/") + "/"):
            return True
        if any(ch in root_entry for ch in "*?[") and fnmatch.fnmatch(path, root_entry):
            return True
    return False


def family_match(path: str, families: list[dict]) -> list[str]:
    matched: list[str] = []
    for family in families:
        for pattern in family.get("paths", []):
            if path == pattern:
                matched.append(family["id"])
                break
            if any(ch in pattern for ch in "*?["):
                if fnmatch.fnmatch(path, pattern):
                    matched.append(family["id"])
                    break
            elif path.startswith(pattern.rstrip("/") + "/"):
                # glob-free directory pattern classifies everything under it
                matched.append(family["id"])
                break
    return matched


def classify(document: dict, changed: list[str]) -> tuple[list[str], list[str]]:
    """Split changed paths into (impacted family ids, unclassified paths).

    Files outside every watched root are ignored (not contract-adjacent).
    """
    families = [f for f in document.get("families", []) if isinstance(f, dict)]
    impacted: list[str] = []
    unclassified: list[str] = []
    for path in changed:
        if not watched_match(path, document.get("watched_roots", [])):
            continue
        matched = family_match(path, families)
        if not matched:
            unclassified.append(path)
            continue
        for fid in matched:
            if fid not in impacted:
                impacted.append(fid)
    return impacted, unclassified


def consumer_rows(document: dict, impacted: list[str]) -> list[dict]:
    rows: dict[tuple[str, str], dict] = {}
    for family in document.get("families", []):
        if family.get("id") not in impacted:
            continue
        for consumer in family.get("consumers", []):
            key = (consumer["repo"], consumer.get("required_check") or "")
            existing = rows.get(key)
            if existing is None:
                rows[key] = {
                    "repo": consumer["repo"],
                    "required_check": consumer.get("required_check"),
                    "evidence_policy": consumer["evidence_policy"],
                    "families": [family["id"]],
                }
            else:
                existing["families"].append(family["id"])
    return sorted(rows.values(), key=lambda row: (row["repo"], row["evidence_policy"]))


# ---------------------------------------------------------------------------
# git helpers + reporting
# ---------------------------------------------------------------------------

def changed_files(base: str, head: str = "HEAD") -> list[str]:
    merge_base = subprocess.run(
        ["git", "merge-base", base, head],
        capture_output=True, text=True, check=True,
    ).stdout.strip()
    out = subprocess.run(
        ["git", "diff", "--name-only", f"{merge_base}..{head}"],
        capture_output=True, text=True, check=True,
    ).stdout
    return sorted({line for line in out.splitlines() if line.strip()})


def text_report(document: dict, impacted: list[str], unclassified: list[str],
                base: str | None) -> str:
    lines: list[str] = ["## NEW-09 contract impact"]
    if base:
        lines.append(f"Base: `{base}`")
    if not impacted and not unclassified:
        lines.append("")
        lines.append("No shared contract families impacted by this change.")
        return "\n".join(lines) + "\n"
    lines.append("")
    lines.append("Impacted contract families: "
                 + (", ".join(f"`{fid}`" for fid in impacted) or "(none)"))
    lines.append("")
    rows = consumer_rows(document, impacted)
    if rows:
        lines.append("| consumer repository | required check | evidence policy | families |")
        lines.append("|---|---|---|---|")
        for row in rows:
            check = row["required_check"] or "_(none declared)_"
            lines.append(f"| {row['repo']} | {check} | {row['evidence_policy']} | "
                         + ", ".join(row["families"]) + " |")
    review_only = [row["repo"] for row in rows if row["evidence_policy"] == "review_required"]
    if review_only:
        lines.append("")
        lines.append("Consumers without an automated check (review-gated): "
                     + ", ".join(sorted(set(review_only))))
    if unclassified:
        lines.append("")
        lines.append("**Unclassified contract-adjacent changes (gate blocks):**")
        for path in unclassified:
            lines.append(f"- `{path}`")
        lines.append("")
        lines.append("Add each file to a family in "
                     "`docs/reference/engineering/api-contract-impact-map.yml` "
                     "(or widen a family's paths) and declare its consumers.")
    return "\n".join(lines) + "\n"


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = parser.add_subparsers(dest="command", required=True)

    sub.add_parser("map-check", help="validate the impact map invariants")
    impact = sub.add_parser("impact", help="classify a base..HEAD diff")
    impact.add_argument("--base", required=True, help="base commit SHA (PR base)")
    impact.add_argument("--head", default="HEAD")
    impact.add_argument("--format", choices=("text", "json"), default="text")
    impact.add_argument("--map", default=str(MAP_PATH), help=argparse.SUPPRESS)

    args = parser.parse_args(argv)

    map_path = Path(args.map) if hasattr(args, "map") else MAP_PATH
    document = load_map(map_path)
    if args.command == "map-check":
        errors = validate_map(REPO, document)
        if errors:
            print("impact map invariants FAILED:", file=sys.stderr)
            for error in errors:
                print(f"  - {error}", file=sys.stderr)
            return 1
        print(f"impact map OK: {len(document['families'])} families, "
              f"{len(document['watched_roots'])} watched roots")
        return 0

    if document.get("schema_version") != 1:
        print("impact map is not a schema_version 1 mapping", file=sys.stderr)
        return 2
    errors = validate_map(REPO, document)
    if errors:
        print("impact map invariants FAILED (fail-closed):", file=sys.stderr)
        for error in errors:
            print(f"  - {error}", file=sys.stderr)
        return 2

    changed = changed_files(args.base, args.head)
    impacted, unclassified = classify(document, changed)
    if unclassified:
        if args.format == "json":
            print(json.dumps({
                "impacted_families": impacted,
                "consumers": consumer_rows(document, impacted),
                "unclassified": unclassified,
                "status": "BLOCKED_UNCLASSIFIED",
            }, indent=2))
        else:
            print(text_report(document, impacted, unclassified, args.base))
        print(f"NEW-09 gate: {len(unclassified)} unclassified contract-adjacent "
              "change(s) under watched roots", file=sys.stderr)
        return 2

    if args.format == "json":
        print(json.dumps({
            "impacted_families": impacted,
            "consumers": consumer_rows(document, impacted),
            "unclassified": [],
            "status": "OK",
        }, indent=2))
    else:
        print(text_report(document, impacted, unclassified, args.base))
    return 0


if __name__ == "__main__":
    sys.exit(main())
