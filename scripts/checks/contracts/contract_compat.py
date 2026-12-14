#!/usr/bin/env python3
"""NEW-09 old/new contract compatibility, linked consumer candidates and exact-SHA receipts.

Companion to contract_impact.py (impact map + PR diff classification):

  plan            classify a base..head diff, compare the producer contract
                  inventories of base and head per impacted family (ADDITIVE /
                  UNCHANGED / BREAKING / LOCKSTEP_CHANGE / AS_DECLARED /
                  NOT_ANALYZED against the declared compatibility direction),
                  resolve the consumer candidate SHAs linked from the PR body and
                  emit the consumer checks that must be re-run in this job.
                  Exit 3 on an unacknowledged breaking change, 2 otherwise blocked.
  compat          only the old/new comparison (same exit codes).
  candidate       resolve the consumer candidate linked from a PR body (exit 2
                  when missing or ambiguous).
  receipt         build the exact-SHA compatibility receipt from a plan plus the
                  consumer check outcomes and verify it; a missing, stale, failed
                  or skipped consumer check yields BLOCKED (exit 2).
  verify-receipt  re-verify a stored receipt against an expected Backend SHA.

"Source-file existence is not compatibility evidence" (PRD NEW-09): a consumer
row is PASS only with an exact 40-hex consumer SHA, a named required check and a
successful outcome. Review-gated consumers stay REVIEW_REQUIRED, never PASS.
"""
from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import contract_impact as impact  # noqa: E402

SHA = re.compile(r"[0-9a-f]{40}")
CONTRACT_ARTIFACT = ".contract/api_contract.json"
RECEIPT_KIND = "new09-compatibility-receipt"
PLAN_KIND = "new09-compatibility-plan"
BACKEND_REPO = "imboy-pub/imboy"
OUTCOMES = ("success", "failure", "skipped")
EMPTY_DIFF = {"added": [], "removed": [], "changed": []}

# family id -> (producer source path, inventory parser). Families without an
# entry are NOT_ANALYZED: their consumer check is the only compatibility oracle.
FAMILY_SOURCES = {
    "rest_endpoints": (CONTRACT_ARTIFACT, "endpoints"),
    "db_enum_values": (CONTRACT_ARTIFACT, "enums"),
    "ws_actions_upstream": (CONTRACT_ARTIFACT, "ws_actions"),
    "error_codes": ("include/error_code.hrl", "error_codes"),
    "proto_messages": ("src/imboy.proto", "proto"),
}
# consumer check name -> in-job step id re-running the consumer's own check.
IN_JOB_RERUNS = {
    "contract-gates / Error code contract (hrl ↔ generated dart)": "flutter_error_code",
    "contract-gates / Proto regen drift (imboy.proto ↔ lib/service/protocol)": "flutter_proto",
    "lint-and-build": "admin_cross_repo",
}


# ---------------------------------------------------------------------------
# producer contract inventories (identity -> payload)
# ---------------------------------------------------------------------------

ERR_DEFINE = re.compile(r"-define\(\s*(ERR_[A-Z0-9_]+)\s*,\s*(\d+)\s*\)")
PROTO_OPEN = re.compile(r"(?:message|enum)\s+([A-Za-z_]\w*)\s*$")
PROTO_FIELD = re.compile(
    r"^(?:optional\s+|required\s+|repeated\s+)?(?:map\s*<[^>]+>|[A-Za-z_][\w.]*)\s+"
    r"([A-Za-z_]\w*)\s*=\s*(\d+)(?:\[[^\]]*\])?\s*$", re.S)
PROTO_ENUM_VALUE = re.compile(r"^([A-Z][A-Z0-9_]*)\s*=\s*(-?\d+)$")


def error_codes(text: str) -> dict:
    return {name: code for name, code in ERR_DEFINE.findall(text)}


def _artifact(text: str):
    try:
        data = json.loads(text)
    except ValueError:
        return None
    return data if isinstance(data, dict) else None


def endpoints(text: str):
    data = _artifact(text)
    if data is None:
        return None
    out = {}
    for scope, rows in (data.get("endpoints") or {}).items():
        for row in rows or []:
            out[f"{scope} {row.get('path')} {row.get('action')}"] = f"{row.get('handler')}|static={row.get('static')}"
    return out


def enums(text: str):
    data = _artifact(text)
    if data is None:
        return None
    out = {}
    for name, spec in (data.get("enums") or {}).items():
        for value in (spec.get("values") if isinstance(spec, dict) else []) or []:
            out[f"{name}={json.dumps(value)}"] = ""
    return out


def ws_actions(text: str):
    data = _artifact(text)
    if data is None:
        return None
    out = {}
    for row in (data.get("ws_actions") or {}).get("actions") or []:
        out[f"{row.get('route')}.{row.get('action')}"] = f"{row.get('handler')}|{row.get('function')}"
    return out


def proto_inventory(text: str) -> dict:
    """message.field=number and ENUM.VALUE=number keys; oneof keeps the parent scope."""
    code = "\n".join(line.split("//", 1)[0] for line in text.splitlines())
    code = re.sub(r"/\*.*?\*/", "", code, flags=re.S)
    out: dict[str, str] = {}
    scopes: list[str] = []
    named: list[bool] = []  # True when the brace opened a message/enum scope
    buffer = ""
    for char in code:
        if char == "{":
            opened = PROTO_OPEN.search(buffer)
            named.append(bool(opened))
            if opened:
                scopes.append(opened.group(1))
            buffer = ""
        elif char == "}":
            if named.pop() if named else False:
                scopes.pop()
            buffer = ""
        elif char == ";":
            statement = " ".join(buffer.split())
            field, enum_value = PROTO_FIELD.match(statement), PROTO_ENUM_VALUE.match(statement)
            if scopes and field:
                out[".".join(scopes + [field.group(1)]) + "=" + field.group(2)] = "field"
            elif scopes and enum_value:
                out[".".join(scopes + [enum_value.group(1)]) + "=" + enum_value.group(2)] = "value"
            buffer = ""
        else:
            buffer += char
    return out


PARSERS = {"endpoints": endpoints, "enums": enums, "ws_actions": ws_actions,
           "error_codes": error_codes, "proto": proto_inventory}


def diff_inventory(old: dict, new: dict) -> dict:
    return {
        "added": sorted(key for key in new if key not in old),
        "removed": sorted(key for key in old if key not in new),
        "changed": sorted(f"{key} ({old[key]} -> {new[key]})"
                          for key in old if key in new and old[key] != new[key]),
    }


def verdict(direction, diff) -> str:
    if diff is None:
        return "NOT_ANALYZED"
    if diff["removed"] or diff["changed"]:
        if direction == "producer_first_additive":
            return "BREAKING"
        return "LOCKSTEP_CHANGE" if direction == "lockstep" else "AS_DECLARED"
    return "ADDITIVE" if diff["added"] else "UNCHANGED"


def compat_report(document: dict, impacted: list[str], read, base: str, head: str) -> dict:
    directions = {family["id"]: family.get("compatibility_direction")
                  for family in document.get("families", []) if isinstance(family, dict)}
    report = {}
    for family in impacted:
        direction = directions.get(family)
        diff = None
        spec = FAMILY_SOURCES.get(family)
        if spec:
            path, parser = spec
            old_text, new_text = read(base, path), read(head, path)
            if old_text is not None and new_text is not None:
                old, new = PARSERS[parser](old_text), PARSERS[parser](new_text)
                if old is not None and new is not None:
                    diff = diff_inventory(old, new)
        report[family] = {"direction": direction, "verdict": verdict(direction, diff),
                          **(diff or EMPTY_DIFF)}
    return report


# ---------------------------------------------------------------------------
# PR body: linked consumer candidates and breaking acknowledgements
# ---------------------------------------------------------------------------

LINK = re.compile(r"https?://github\.com/([\w.-]+/[\w.-]+)/(commit|tree|pull)/([0-9a-f]{40}|\d+)")
ACK = re.compile(r"NEW-09-BREAKING-ACK:\s*`?([a-z0-9_]+)`?", re.I)


def linked_candidate(body, repo: str):
    """Exactly one distinct candidate link for repo, else None; ambiguous links fail closed."""
    found = {}
    for owner_repo, kind, ref in LINK.findall(body or ""):
        if owner_repo.lower() != repo.lower():
            continue
        if kind == "pull":
            found[f"refs/pull/{ref}/head"] = {"kind": "pull", "ref": f"refs/pull/{ref}/head"}
        else:
            found[ref.lower()] = {"kind": "commit", "ref": ref.lower()}
    if len(found) > 1:
        raise ValueError(f"ambiguous {repo} candidate links: {sorted(found)}; link exactly one")
    return next(iter(found.values()), None)


def breaking_acks(body) -> list[str]:
    return sorted({ack.lower() for ack in ACK.findall(body or "")})


# ---------------------------------------------------------------------------
# plan
# ---------------------------------------------------------------------------

def _plan_status(unclassified, unacknowledged, missing):
    if unclassified:
        return "BLOCKED_UNCLASSIFIED", "unclassified contract-adjacent change(s): " + ", ".join(unclassified)
    if unacknowledged:
        return "BLOCKED_BREAKING", "breaking change without NEW-09-BREAKING-ACK: " + ", ".join(unacknowledged)
    if missing:
        return "BLOCKED_NO_CANDIDATE", "consumer candidate not linked in the PR body: " + "; ".join(missing)
    return "OK", "impact classified, compatibility declared and every consumer has a candidate"


def build_plan(document: dict, base: str, impacted: list[str], unclassified: list[str],
               compat: dict, acks: list[str], body) -> dict:
    unacknowledged = sorted(family for family, entry in compat.items()
                            if entry["verdict"] == "BREAKING" and family not in {ack.lower() for ack in acks})
    consumers, reruns, missing = [], {}, []
    for row in impact.consumer_rows(document, impacted):
        consumer = dict(row, candidate=None)
        if row["evidence_policy"] != "review_required":
            candidate = linked_candidate(body, row["repo"])
            consumer["candidate"] = candidate
            if row["evidence_policy"] == "exact_sha_receipt" and candidate is None:
                missing.append(f"{row['repo']} ({', '.join(row['families'])})")
            rerun = IN_JOB_RERUNS.get(row["required_check"])
            if rerun and rerun not in reruns:
                reruns[rerun] = {"repo": row["repo"], "check": row["required_check"],
                                 "ref": candidate["ref"] if candidate else ""}
        consumers.append(consumer)
    status, reason = _plan_status(unclassified, unacknowledged, missing)
    return {
        "schema_version": 1, "kind": PLAN_KIND, "base_sha": base,
        "impacted_families": impacted, "unclassified": unclassified, "compat": compat,
        "acknowledged_breaking": sorted(family for family in compat
                                        if family in {ack.lower() for ack in acks}),
        "consumers": consumers, "reruns": reruns, "status": status, "reason": reason,
    }


def plan_exit_code(status: str) -> int:
    return {"OK": 0, "BLOCKED_BREAKING": 3}.get(status, 2)


def _short(sha):
    return (sha or "")[:12] or "_(none)_"


def plan_summary(plan: dict) -> str:
    lines = ["## NEW-09 contract impact, compatibility and consumer evidence", ""]
    lines.append(f"Status: **{plan['status']}** — {plan['reason']}")
    if plan["impacted_families"]:
        lines += ["", "| family | direction | old/new verdict | added | removed | changed |", "|---|---|---|---|---|---|"]
        for family, entry in plan["compat"].items():
            lines.append(f"| `{family}` | {entry['direction']} | **{entry['verdict']}** | "
                         f"{len(entry['added'])} | {len(entry['removed'])} | {len(entry['changed'])} |")
    lines += ["", "| consumer repository | required check | evidence policy | linked candidate | families |",
              "|---|---|---|---|---|"]
    for row in plan["consumers"]:
        candidate = (row["candidate"] or {}).get("ref") or "—"
        lines.append(f"| {row['repo']} | {row['required_check'] or '_(none declared)_'} | "
                     f"{row['evidence_policy']} | `{candidate}` | {', '.join(row['families'])} |")
    review_only = sorted({row["repo"] for row in plan["consumers"] if row["evidence_policy"] == "review_required"})
    if review_only:
        lines += ["", "Review-gated consumers (no automated consumer check; never reported as PASS): "
                  + ", ".join(review_only)]
    return "\n".join(lines) + "\n"


def github_outputs(plan: dict) -> dict:
    outputs = {"impacted": str(bool(plan["impacted_families"])).lower(), "status": plan["status"]}
    for step_id, rerun in plan["reruns"].items():
        outputs[f"rerun_{step_id}"] = "true"
        outputs[f"{step_id}_ref"] = rerun["ref"]
    return outputs


def git_read(rev: str, path: str):
    result = subprocess.run(["git", "show", f"{rev}:{path}"], capture_output=True, text=True)
    return result.stdout if result.returncode == 0 else None


def load_body(path):
    return path.read_text(encoding="utf-8") if path else ""


def resolve_rev(rev: str) -> str:
    """Canonical 40-hex commit for a ref, so receipts never store a moving name."""
    result = subprocess.run(["git", "rev-parse", "--verify", f"{rev}^{{commit}}"], capture_output=True, text=True)
    commit = result.stdout.strip()
    if result.returncode != 0 or not SHA.fullmatch(commit):
        raise ValueError(f"cannot resolve base revision to a commit: {rev}")
    return commit


# ---------------------------------------------------------------------------
# receipt
# ---------------------------------------------------------------------------

def declared_consumers(document: dict) -> set:
    return {(consumer["repo"], consumer.get("required_check"), consumer["evidence_policy"])
            for family in document.get("families", []) if isinstance(family, dict)
            for consumer in family.get("consumers", []) if isinstance(consumer, dict)}


def consumer_status(row: dict, outcomes: dict, checked: dict) -> tuple:
    if row["evidence_policy"] == "review_required":
        return None, "REVIEW_REQUIRED"
    sha = checked.get((row["repo"], row["required_check"]))
    outcome = outcomes.get(row["required_check"])
    if not sha or outcome is None:
        return sha, "MISSING"
    return sha, {"success": "PASS", "failure": "FAIL"}.get(outcome, "SKIPPED")


def build_receipt(plan: dict, backend_sha: str, outcomes: dict, checked: dict) -> dict:
    consumers = []
    for row in plan["consumers"]:
        sha, status = consumer_status(row, outcomes, checked)
        consumers.append({"repo": row["repo"], "sha": sha, "evidence_policy": row["evidence_policy"],
                          "required_check": row["required_check"], "status": status,
                          "families": row["families"]})
    return {
        "schema_version": 1, "kind": RECEIPT_KIND, "backend_repo": BACKEND_REPO,
        "backend_sha": backend_sha, "base_sha": plan.get("base_sha"),
        "impacted_families": plan["impacted_families"], "unclassified": plan.get("unclassified", []),
        "compat": plan["compat"], "acknowledged_breaking": plan["acknowledged_breaking"],
        "consumers": consumers,
    }


def _row_errors(row: dict, declared: set, allow_review_required: bool) -> list[str]:
    label = f"{row.get('repo')} / {row.get('required_check')}"
    status, policy = row.get("status"), row.get("evidence_policy")
    if status == "REVIEW_REQUIRED":
        if allow_review_required and policy == "review_required":
            return []
        return [f"consumer is review-gated, no automated evidence: {label}"]
    if status != "PASS":
        return [f"consumer check is {status}: {label}"]
    errors = []
    if not SHA.fullmatch(row.get("sha") or ""):
        errors.append(f"PASS without an exact 40-hex consumer SHA: {label}")
    if not row.get("required_check"):
        errors.append(f"PASS without a named required check: {label}")
    if (row.get("repo"), row.get("required_check"), policy) not in declared:
        errors.append(f"consumer check is not declared in the impact map: {label}")
    return errors


def verify_receipt(receipt, document: dict, *, backend_sha: str, base_sha=None,
                   allow_review_required: bool = False) -> list[str]:
    """Return every fail-closed violation of an exact-SHA compatibility receipt."""
    if not isinstance(receipt, dict) or receipt.get("schema_version") != 1 or receipt.get("kind") != RECEIPT_KIND:
        return ["receipt must be a schema_version 1 " + RECEIPT_KIND]
    errors = []
    if not SHA.fullmatch(backend_sha or ""):
        errors.append("expected Backend SHA is not a 40-hex commit")
    if receipt.get("backend_sha") != backend_sha:
        errors.append(f"stale receipt: backend_sha {_short(receipt.get('backend_sha'))} != candidate {_short(backend_sha)}")
    if base_sha is not None and receipt.get("base_sha") != base_sha:
        errors.append(f"stale receipt: base_sha {_short(receipt.get('base_sha'))} != {_short(base_sha)}")
    known = {family["id"] for family in document.get("families", []) if isinstance(family, dict)}
    errors += [f"unknown contract family: {family}" for family in receipt.get("impacted_families", [])
               if family not in known]
    errors += [f"unclassified contract-adjacent change: {path}" for path in receipt.get("unclassified", [])]
    consumers = receipt.get("consumers")
    if not isinstance(consumers, list):
        return errors + ["receipt has no consumer rows"]
    if receipt.get("impacted_families") and not consumers:
        errors.append("receipt has no consumer rows")
    for family in receipt.get("impacted_families", []):
        if not any(family in (row.get("families") or []) for row in consumers if isinstance(row, dict)):
            errors.append(f"missing consumer evidence for family: {family}")
    declared = declared_consumers(document)
    for row in consumers:
        if isinstance(row, dict):
            errors += _row_errors(row, declared, allow_review_required)
    acknowledged = receipt.get("acknowledged_breaking") or []
    for family, entry in (receipt.get("compat") or {}).items():
        if entry.get("verdict") == "BREAKING" and family not in acknowledged:
            errors.append(f"breaking change not acknowledged: {family}")
    return errors


def receipt_summary(receipt: dict, errors: list[str]) -> str:
    lines = ["## NEW-09 exact-SHA compatibility receipt", "",
             f"- Backend: `{receipt['backend_sha']}` (base `{receipt.get('base_sha')}`)",
             f"- Status: **{receipt['status']}**", "",
             "| consumer repository | consumer SHA | required check | evidence policy | status | families |",
             "|---|---|---|---|---|---|"]
    for row in receipt["consumers"]:
        lines.append(f"| {row['repo']} | `{_short(row['sha'])}` | {row['required_check'] or '_(none declared)_'} | "
                     f"{row['evidence_policy']} | **{row['status']}** | {', '.join(row['families'])} |")
    if errors:
        lines += ["", "**Blocking findings:**"] + [f"- {error}" for error in errors]
    return "\n".join(lines) + "\n"


def parse_pairs(items: list[str], sep: str) -> dict:
    parsed = {}
    for item in items:
        key, separator, value = item.partition(sep)
        if not (separator and key and value):
            raise ValueError(f"expected <key>{sep}<value>, got: {item}")
        parsed[key] = value
    return parsed


def checkout_heads(items: list[str]) -> dict:
    """'<repo>|<policy>=<dir>' -> {(repo, policy): 40-hex HEAD} for existing checkouts."""
    heads = {}
    for specification in items:
        left, separator, directory = specification.partition("=")
        repo, pipe, policy = left.partition("|")
        if not (separator and pipe and repo and policy):
            raise ValueError(f"expected '<repo>|<policy>=<dir>', got: {specification}")
        result = subprocess.run(["git", "-C", directory, "rev-parse", "HEAD"], capture_output=True, text=True)
        if result.returncode == 0 and SHA.fullmatch(result.stdout.strip()):
            heads[(repo, policy)] = result.stdout.strip()
    return heads


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------

def _add_map(parser):
    parser.add_argument("--map", default=str(impact.MAP_PATH), help=argparse.SUPPRESS)


def _load_document(path):
    document = impact.load_map(Path(path))
    errors = impact.validate_map(impact.REPO, document)
    if errors:
        raise ValueError("impact map invariants FAILED: " + "; ".join(errors))
    return document


def cmd_plan(args) -> int:
    document = _load_document(args.map)
    base = resolve_rev(args.base)
    changed = impact.changed_files(base, args.head)
    impacted, unclassified = impact.classify(document, changed)
    compat = compat_report(document, impacted, git_read, base, args.head)
    body = load_body(args.body)
    plan = build_plan(document, base, impacted, unclassified, compat, breaking_acks(body), body)
    if args.out:
        args.out.write_text(json.dumps(plan, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    if args.github_output:
        with args.github_output.open("a", encoding="utf-8") as stream:
            for key, value in github_outputs(plan).items():
                stream.write(f"{key}={value}\n")
    print(json.dumps(plan, indent=2) if args.format == "json" else plan_summary(plan))
    return plan_exit_code(plan["status"])


def cmd_candidate(args) -> int:
    try:
        candidate = linked_candidate(load_body(args.body), args.repo)
    except ValueError as exc:
        print(f"NEW-09 gate: {exc}", file=sys.stderr)
        return 2
    if candidate is None:
        print(f"NEW-09 gate: no {args.repo} candidate linked in the PR body; link exactly one "
              "https://github.com/<repo>/commit/<40-hex> or /pull/<number>", file=sys.stderr)
        return 2
    print(json.dumps(candidate))
    return 0


def cmd_receipt(args) -> int:
    plan = json.loads(args.plan.read_text(encoding="utf-8"))
    document = _load_document(args.map)
    outcomes = parse_pairs(args.outcome, "=")
    unknown = sorted(set(outcomes.values()) - set(OUTCOMES))
    if unknown:
        raise ValueError(f"unknown check outcome(s): {unknown}")
    heads = checkout_heads(args.checkout)
    checked = {}
    for row in plan["consumers"]:
        sha = heads.get((row["repo"], row["evidence_policy"])) or heads.get((row["repo"], "*"))
        if sha:
            checked[(row["repo"], row["required_check"])] = sha
    receipt = build_receipt(plan, args.backend_sha, outcomes, checked)
    # For pull_request events backend_sha is the tested merge commit; the PR head
    # is what a linked consumer source-lock pins, so it is recorded separately.
    receipt["backend_head_sha"] = args.head_sha
    errors = verify_receipt(receipt, document, backend_sha=args.backend_sha, base_sha=args.base_sha,
                            allow_review_required=args.allow_review_required)
    review_gated = any(row["status"] == "REVIEW_REQUIRED" for row in receipt["consumers"])
    # A review-gated consumer is reported as such and never counted as evidence,
    # so the overall status says so instead of a bare PASS.
    receipt["status"] = "BLOCKED" if errors else ("PASS_WITH_REVIEW_GATED" if review_gated else "PASS")
    receipt["errors"] = errors
    args.out.write_text(json.dumps(receipt, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(receipt_summary(receipt, errors))
    return 0 if not errors else 2


def cmd_verify(args) -> int:
    document = _load_document(args.map)
    receipt = json.loads(args.receipt.read_text(encoding="utf-8"))
    errors = verify_receipt(receipt, document, backend_sha=args.backend_sha, base_sha=args.base_sha,
                            allow_review_required=args.allow_review_required)
    for error in errors:
        print(f"NEW-09 receipt BLOCKED: {error}", file=sys.stderr)
    if not errors:
        print(f"NEW-09 receipt OK: backend {args.backend_sha}, "
              f"{len(receipt['impacted_families'])} impacted family(ies)")
    return 0 if not errors else 2


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = parser.add_subparsers(dest="command", required=True)
    for name in ("plan", "compat"):
        command = sub.add_parser(name)
        command.add_argument("--base", required=True, help="base commit SHA (PR base)")
        command.add_argument("--head", default="HEAD")
        command.add_argument("--body", type=Path, help="PR body file")
        command.add_argument("--out", type=Path, help="write the plan JSON here")
        command.add_argument("--format", choices=("text", "json"), default="text")
        _add_map(command)
        if name == "plan":
            command.add_argument("--github-output", type=Path, help=argparse.SUPPRESS)
    candidate = sub.add_parser("candidate")
    candidate.add_argument("--body", type=Path, required=True)
    candidate.add_argument("--repo", required=True)
    receipt = sub.add_parser("receipt")
    receipt.add_argument("--plan", type=Path, required=True)
    receipt.add_argument("--backend-sha", required=True)
    receipt.add_argument("--base-sha")
    receipt.add_argument("--head-sha", help="PR head commit (recorded, not verified)")
    receipt.add_argument("--checkout", action="append", default=[], metavar="REPO|POLICY=DIR")
    receipt.add_argument("--outcome", action="append", default=[], metavar="CHECK=OUTCOME")
    receipt.add_argument("--allow-review-required", action="store_true")
    receipt.add_argument("--out", type=Path, required=True)
    _add_map(receipt)
    verify = sub.add_parser("verify-receipt")
    verify.add_argument("--receipt", type=Path, required=True)
    verify.add_argument("--backend-sha", required=True)
    verify.add_argument("--base-sha")
    verify.add_argument("--allow-review-required", action="store_true")
    _add_map(verify)
    args = parser.parse_args(argv)
    handlers = {"plan": cmd_plan, "candidate": cmd_candidate, "receipt": cmd_receipt,
                "verify-receipt": cmd_verify}
    try:
        return handlers[args.command](args)
    except (OSError, ValueError, KeyError, TypeError) as exc:
        print(f"NEW-09 gate BLOCKED: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
