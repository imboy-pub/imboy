#!/usr/bin/env python3
"""Validate the engineering rule rollout ledger referenced by the Rule Registry.

Engineering Rules V2 (docs/design/engineering-rules-v2/PRD.md, section 10) requires
every package to report PASS / FAIL / BLOCKED / NOT RUN per acceptance item, with
evidence bound to exact commit SHAs. The rollout ledger
(``docs/reference/engineering/rule-rollout-ledger.yml``, ``schema_version: 1``) is
the machine-readable record of those reports. The Rule Registry points at it via a
top-level ``rollout_ledger`` key; ``check_rule_registry.py`` validates the ledger
when that key is present. Governed rules require the canonical reference; only
registries with no governed rules may omit it.

Fail-closed verdict consistency between a rule entry and its acceptance items: the
declared rule verdict must equal the verdict derived from the item verdicts.

- ``VERIFIED``: at least one item and every item is PASS;
- ``FAIL``: at least one item is FAIL;
- ``BLOCKED``: no FAIL item and at least one BLOCKED item;
- ``PARTIAL``: no FAIL, no BLOCKED, and both PASS and NOT_RUN items present;
- ``NOT_RUN``: at least one item and every item is NOT_RUN.

Any other combination has no valid rule verdict and is rejected.

Coverage: every registry rule id under a governed prefix
(``IMBOY-GOV-NEW-`` / ``IMBOY-BE-V2-`` / ``IMBOY-APP-V2-`` / ``IMBOY-ADM-V2-``)
and the original ADM-01 id (IMBOY-ADMIN-MODULE-001) must have exactly one
ledger entry; entries may also reference other registered ids.

The current item text is the stable obligation key within each rule. The PR
governance check compares base and head documents, forbidding removal or rewriting
of existing obligations and new or changed unverified PASS claims. Historical
PASS records are not thereby authenticated or certified as current evidence.

This module is a library; ``check_rule_registry.py`` stays the single CLI entry
point. Imports from ``check_rule_registry`` are deferred into functions to avoid a
circular import at module load time.
"""
from __future__ import annotations

from datetime import date
from pathlib import Path
import re

import yaml

SCHEMA_VERSION = 1
CANONICAL_LEDGER_PATH = "docs/reference/engineering/rule-rollout-ledger.yml"
ALLOWED_ROOT_KEYS = {"schema_version", "authority", "registry", "recorded_through", "rules"}
REQUIRED_ENTRY_KEYS = {
    "rule_id", "package", "issue", "candidate", "verdict", "evidence_tier",
    "acceptance", "pull_requests", "review_trigger",
}
OPTIONAL_ENTRY_KEYS = {"non_claims"}
RULE_VERDICTS = {"VERIFIED", "PARTIAL", "BLOCKED", "FAIL", "NOT_RUN"}
ITEM_VERDICTS = {"PASS", "FAIL", "BLOCKED", "NOT_RUN"}
EVIDENCE_TIERS = {"unit", "real_wal", "real_pg_stop", "real_device", "unified_window", "ci_gate", "review"}
CANDIDATE_REPOS = {"imboy", "imboyapp", "imboyadmin"}
PR_REPOS = {"imboy-pub/imboy", "imboy-pub/imboy-flutter", "imboy-pub/imboy-admin-frontend"}
PR_STATES = {"MERGED", "OPEN", "CLOSED_UNMERGED"}
PR_FIELDS = {"repo", "number", "state", "merge_commit", "head_commit"}
ACCEPTANCE_FIELDS = {"item", "verdict", "evidence", "receipt"}
SQLITE_RECEIPT_SCOPE = "flutter-sqlite-migration-matrix-linux-v1"
SQLITE_RECEIPT_EVIDENCE = {
    "Old-version snapshot upgrade, fresh install, data preservation and reopen are tested":
        "Exact-SHA Linux host SQLite migration matrix: reviewed 68-case upgrade/fresh-install/data/reopen target; host scope only.",
    "Failure rollback, an unwritable snapshot, a wrong key and a corrupt database fail closed":
        "Exact-SHA Linux host SQLite migration matrix: reviewed 68-case failure-injection target; simulated wrong key, not native-device SQLCipher.",
}
RECEIPT_FIELDS = {"scope", "run_id", "attempt", "job_id", "artifact_id", "artifact_digest"}
ISSUE_PATTERN = re.compile(r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+#[0-9]+")
HEX40_PATTERN = re.compile(r"[0-9a-f]{40}")
GOVERNED_PREFIXES = ("IMBOY-GOV-NEW-", "IMBOY-BE-V2-", "IMBOY-APP-V2-", "IMBOY-ADM-V2-")


def _registry_guard():
    """Deferred import; the registry validator imports this module at load time."""
    import check_rule_registry

    return check_rule_registry


def is_governed_rule_id(rule_id: str) -> bool:
    return rule_id == "IMBOY-ADMIN-MODULE-001" or any(
        rule_id.startswith(prefix) for prefix in GOVERNED_PREFIXES
    )


def derive_rule_verdict(item_verdicts: list[str]) -> str | None:
    """Derive the rule verdict from acceptance item verdicts (see module docstring)."""
    if not item_verdicts:
        return None
    if "FAIL" in item_verdicts:
        return "FAIL"
    if "BLOCKED" in item_verdicts:
        return "BLOCKED"
    if all(verdict == "PASS" for verdict in item_verdicts):
        return "VERIFIED"
    if all(verdict == "NOT_RUN" for verdict in item_verdicts):
        return "NOT_RUN"
    if "PASS" in item_verdicts and "NOT_RUN" in item_verdicts:
        return "PARTIAL"
    return None


def validate_document(data, roots: dict[str, Path], today: date) -> list[str]:
    """Validate document-level keys; one error per violation."""
    if not isinstance(data, dict):
        return ["rollout ledger must be a mapping"]
    errors: list[str] = []
    if data.get("schema_version") != SCHEMA_VERSION:
        errors.append(f"rollout ledger schema_version must be {SCHEMA_VERSION}")
    unknown = set(data) - ALLOWED_ROOT_KEYS
    if unknown:
        errors.append(f"rollout ledger has unknown top-level keys: {sorted(unknown)}")
    guard = _registry_guard()
    for key in ("authority", "registry"):
        ref = data.get(key)
        path = guard.resolve_repo_path(ref, roots)
        if path is None or not path.is_file():
            errors.append(f"rollout ledger {key} reference does not exist: {ref!r}")
    try:
        recorded = date.fromisoformat(str(data.get("recorded_through")))
        if recorded > today:
            errors.append("rollout ledger recorded_through date is in the future")
    except ValueError:
        errors.append("rollout ledger recorded_through must use YYYY-MM-DD")
    if not isinstance(data.get("rules"), list) or not data["rules"]:
        errors.append("rollout ledger rules must be a non-empty list")
    return errors


def _validate_identity(entry: dict, label: str, rule_id, known_rule_ids, seen, errors) -> None:
    if not isinstance(rule_id, str) or not rule_id.strip():
        errors.append(f"{label}: rule_id must be a non-empty string")
    elif rule_id not in known_rule_ids:
        errors.append(f"{label} {rule_id}: unknown rule id (not registered in the Rule Registry)")
    elif rule_id in seen:
        errors.append(f"{label} {rule_id}: duplicate rule id")
    else:
        seen.add(rule_id)
    if not isinstance(entry.get("package"), str) or not entry["package"].strip():
        errors.append(f"{label} {rule_id}: package must be a non-empty string")
    issue = entry.get("issue")
    if not isinstance(issue, str) or not ISSUE_PATTERN.fullmatch(issue):
        errors.append(f"{label} {rule_id}: issue must match <owner>/<repo>#<number>, got {issue!r}")
    verdict = entry.get("verdict")
    if verdict not in RULE_VERDICTS:
        errors.append(f"{label} {rule_id}: invalid rule verdict {verdict!r}")
    tier = entry.get("evidence_tier")
    if tier not in EVIDENCE_TIERS:
        errors.append(f"{label} {rule_id}: invalid evidence_tier {tier!r}")


def _validate_candidate(entry: dict, label: str, rule_id, errors) -> None:
    candidate = entry.get("candidate")
    if not isinstance(candidate, dict) or not candidate:
        errors.append(f"{label} {rule_id}: candidate must be a non-empty mapping")
        return
    for repo, sha in candidate.items():
        if repo not in CANDIDATE_REPOS:
            errors.append(f"{label} {rule_id}: unknown candidate repository {repo!r}")
        if not isinstance(sha, str) or not HEX40_PATTERN.fullmatch(sha):
            errors.append(
                f"{label} {rule_id}: candidate {repo} must be 40 lowercase hex characters, got {sha!r}"
            )



def validate_sqlite_receipt_reference(rule: dict, item: dict) -> None:
    """Validate only the supported receipt reference and its bounded statement.

    Shape validation is not authentication; the PR transition audit retrieves
    independent GitHub metadata and the actual archive before admitting PASS.
    """
    receipt = item.get("receipt")
    key = item.get("item")
    candidate = rule.get("candidate")
    if (rule.get("rule_id") != "IMBOY-APP-V2-03" or rule.get("evidence_tier") != "unit"
            or key not in SQLITE_RECEIPT_EVIDENCE or item.get("verdict") != "PASS"
            or not isinstance(candidate, dict) or set(candidate) != {"imboyapp"}
            or item.get("evidence") != SQLITE_RECEIPT_EVIDENCE.get(key)):
        raise ValueError("receipt scope, candidate, verdict, tier or canonical evidence does not match reviewed APP-03 obligation")
    if (not isinstance(receipt, dict) or set(receipt) != RECEIPT_FIELDS
            or receipt.get("scope") != SQLITE_RECEIPT_SCOPE
            or any(type(receipt.get(field)) is not int or receipt[field] <= 0
                   for field in ("run_id", "attempt", "job_id", "artifact_id"))
            or not isinstance(receipt.get("artifact_digest"), str)
            or not re.fullmatch(r"sha256:[0-9a-f]{64}", receipt["artifact_digest"])):
        raise ValueError("invalid exact SQLite receipt reference")


def _validate_acceptance(entry: dict, label: str, rule_id, errors) -> None:
    acceptance = entry.get("acceptance")
    if not isinstance(acceptance, list) or not acceptance:
        errors.append(f"{label} {rule_id}: acceptance must be a non-empty list")
        return
    item_verdicts: list[str] = []
    seen_items: set[str] = set()
    for index, item in enumerate(acceptance, start=1):
        item_label = f"{label} {rule_id} acceptance[{index}]"
        if not isinstance(item, dict):
            errors.append(f"{item_label} must be a mapping")
            continue
        unknown = set(item) - ACCEPTANCE_FIELDS
        if unknown:
            errors.append(f"{item_label} has unknown keys: {sorted(unknown)}")
        key = item.get("item")
        if not isinstance(key, str) or not key.strip():
            errors.append(f"{item_label} item must be a non-empty string")
        elif key in seen_items:
            errors.append(f"{item_label}: duplicate acceptance obligation {key!r}")
        else:
            seen_items.add(key)
        verdict = item.get("verdict")
        if verdict not in ITEM_VERDICTS:
            errors.append(f"{item_label}: invalid verdict {verdict!r}")
            continue
        item_verdicts.append(verdict)
        evidence = item.get("evidence")
        if verdict == "PASS" and (not isinstance(evidence, str) or not evidence.strip()):
            errors.append(f"{item_label}: PASS item requires non-empty evidence")
        if "receipt" in item:
            try:
                validate_sqlite_receipt_reference(entry, item)
            except (ValueError, TypeError) as exc:
                errors.append(f"{item_label}: {exc}")
    expected = derive_rule_verdict(item_verdicts)
    claimed = entry.get("verdict")
    if claimed in RULE_VERDICTS and expected is not None and claimed != expected:
        errors.append(
            f"{label} {rule_id}: verdict {claimed!r} does not match acceptance items "
            f"(expected {expected!r})"
        )


def _validate_pull_requests(entry: dict, label: str, rule_id, errors) -> None:
    pull_requests = entry.get("pull_requests")
    if not isinstance(pull_requests, list):
        errors.append(f"{label} {rule_id}: pull_requests must be a list")
        return
    for index, pr in enumerate(pull_requests, start=1):
        pr_label = f"{label} {rule_id} pull_requests[{index}]"
        if not isinstance(pr, dict):
            errors.append(f"{pr_label} must be a mapping")
            continue
        unknown = set(pr) - PR_FIELDS
        if unknown:
            errors.append(f"{pr_label} has unknown keys: {sorted(unknown)}")
        if pr.get("repo") not in PR_REPOS:
            errors.append(f"{pr_label}: unknown repository {pr.get('repo')!r}")
        number = pr.get("number")
        if isinstance(number, bool) or not isinstance(number, int) or number <= 0:
            errors.append(f"{pr_label}: number must be a positive integer, got {number!r}")
        state = pr.get("state")
        if state not in PR_STATES:
            errors.append(f"{pr_label}: invalid state {state!r}")
            continue
        _validate_pr_commits(pr, pr_label, state, errors)


def _validate_pr_commits(pr: dict, pr_label: str, state: str, errors) -> None:
    merge_commit = pr.get("merge_commit")
    head_commit = pr.get("head_commit")
    merged = state == "MERGED"
    required, forbidden = ("merge_commit", "head_commit") if merged else ("head_commit", "merge_commit")
    value = merge_commit if merged else head_commit
    other = head_commit if merged else merge_commit
    if required not in pr:
        errors.append(f"{pr_label}: {state} pull request requires {required}")
    if forbidden in pr:
        errors.append(f"{pr_label}: {state} pull request must not declare {forbidden}")
    if required in pr and (not isinstance(value, str) or not HEX40_PATTERN.fullmatch(value)):
        errors.append(f"{pr_label}: {required} must be 40 lowercase hex characters")
    if forbidden in pr and (not isinstance(other, str) or not HEX40_PATTERN.fullmatch(other)):
        errors.append(f"{pr_label}: {forbidden} must be 40 lowercase hex characters")


def _validate_extras(entry: dict, label: str, rule_id, errors) -> None:
    if entry.get("verdict") != "VERIFIED" and "non_claims" not in entry:
        errors.append(f"{label} {rule_id}: non-VERIFIED rule requires non_claims")
    if "non_claims" in entry:
        non_claims = entry.get("non_claims")
        if not isinstance(non_claims, list):
            errors.append(f"{label} {rule_id}: non_claims must be a list of strings")
        elif entry.get("verdict") != "VERIFIED" and not non_claims:
            errors.append(f"{label} {rule_id}: non_claims may only be empty for VERIFIED rules")
        else:
            for index, claim in enumerate(non_claims, start=1):
                if not isinstance(claim, str) or not claim.strip():
                    errors.append(f"{label} {rule_id} non_claims[{index}] must be a non-empty string")
    trigger = entry.get("review_trigger")
    if not isinstance(trigger, str) or not trigger.strip():
        errors.append(f"{label} {rule_id}: review_trigger must be a non-empty string")


def validate_entry(entry, label: str, known_rule_ids, seen: set[str], errors) -> None:
    if not isinstance(entry, dict):
        errors.append(f"{label} must be a mapping")
        return
    unknown = set(entry) - REQUIRED_ENTRY_KEYS - OPTIONAL_ENTRY_KEYS
    if unknown:
        errors.append(f"{label} has unknown keys: {sorted(unknown)}")
    missing = REQUIRED_ENTRY_KEYS - set(entry)
    if missing:
        errors.append(f"{label} is missing required keys: {sorted(missing)}")
    rule_id = entry.get("rule_id")
    _validate_identity(entry, label, rule_id, known_rule_ids, seen, errors)
    _validate_candidate(entry, label, rule_id, errors)
    _validate_acceptance(entry, label, rule_id, errors)
    _validate_pull_requests(entry, label, rule_id, errors)
    _validate_extras(entry, label, rule_id, errors)


def validate_coverage(seen_rule_ids: set[str], known_rule_ids: set[str]) -> list[str]:
    """Every governed registry rule id must have exactly one ledger entry."""
    return sorted(
        f"rollout ledger is missing the governed rule id: {rule_id}"
        for rule_id in known_rule_ids
        if is_governed_rule_id(rule_id) and rule_id not in seen_rule_ids
    )


def validate_ledger_data(data, roots: dict[str, Path], known_rule_ids: set[str], today: date | None = None) -> list[str]:
    """Validate a loaded rollout ledger document and return its errors."""
    today = today or date.today()
    errors = validate_document(data, roots, today)
    rules = data.get("rules") if isinstance(data, dict) else None
    if not isinstance(rules, list):
        return errors
    seen: set[str] = set()
    for index, entry in enumerate(rules, start=1):
        validate_entry(entry, f"rules[{index}]", known_rule_ids, seen, errors)
    errors.extend(validate_coverage(seen, known_rule_ids))
    return errors


def validate_obligation_transition(before, after) -> list[str]:
    """Keep each existing obligation (rule_id, exact item text) in the next ledger.

    An intentional change to an obligation requires a separately reviewed
    schema/authority migration; ordinary ledger updates can add obligations
    or update their verdict/evidence, but cannot silently remove or rename one.
    """
    def index(data, version):
        if not isinstance(data, dict) or not isinstance(data.get("rules"), list) or not data["rules"]:
            raise ValueError(f"{version} rollout ledger has no rule list")
        entries = {}
        for rule in data["rules"]:
            if not isinstance(rule, dict) or not isinstance(rule.get("rule_id"), str) or not rule["rule_id"].strip():
                raise ValueError(f"{version} rollout ledger has invalid rule id")
            rule_id = rule["rule_id"]
            if rule_id in entries:
                raise ValueError(f"{version} rollout ledger has duplicate rule {rule_id}")
            items = rule.get("acceptance")
            if not isinstance(items, list) or not items:
                raise ValueError(f"{version} {rule_id} has no acceptance obligations")
            keys = set()
            for item in items:
                key = item.get("item") if isinstance(item, dict) else None
                if not isinstance(key, str) or not key.strip() or key in keys:
                    raise ValueError(f"{version} {rule_id} has invalid or duplicate acceptance obligation")
                keys.add(key)
            entries[rule_id] = keys
        return entries

    try:
        old, new = index(before, "base"), index(after, "head")
    except ValueError as exc:
        return [str(exc)]
    return [
        f"{rule_id}: existing acceptance obligation removed or rewritten: {key!r}"
        for rule_id, keys in sorted(old.items())
        for key in sorted(keys - new.get(rule_id, set()))
    ]



def validate_evidence_transition(before, after, verify_receipt=None) -> list[str]:
    """Reject new acceptance claims without a verified, obligation-scoped receipt.

    Existing PASS records remain historical statements on the same candidate,
    evidence text and tier; they are not authenticated or silently re-certified.
    A newly asserted or modified PASS needs an independently trusted, obligation-
    specific receipt verifier, not another self-asserted field in the ledger.
    """
    old = {rule["rule_id"]: rule for rule in before["rules"]}
    errors = []
    for rule in after["rules"]:
        rule_id = rule["rule_id"]
        previous = old.get(rule_id, {})
        old_items = {item["item"]: item for item in previous.get("acceptance", [])}
        pass_items = [item for item in rule["acceptance"] if item.get("verdict") == "PASS"]
        for item in pass_items:
            prior = old_items.get(item["item"], {})
            if (prior.get("verdict") != "PASS" or prior != item
                    or previous.get("candidate") != rule.get("candidate")
                    or previous.get("evidence_tier") != rule.get("evidence_tier")):
                if verify_receipt is None or "receipt" not in item:
                    errors.append(
                        f"{rule_id}: new or changed PASS requires independently verified "
                        f"scope-specific exact-SHA receipt: {item['item']!r}"
                    )
                else:
                    try:
                        validate_sqlite_receipt_reference(rule, item)
                        verify_receipt(rule, item)
                    except (ValueError, OSError, TypeError, KeyError, AttributeError) as exc:
                        errors.append(f"{rule_id}: BLOCKED: receipt admission: {exc}")
        if pass_items:
            # Do not broaden the scope by stripping a historical caveat.
            def claims(entry):
                values = entry.get("non_claims", [])
                if not isinstance(values, list) or not all(isinstance(value, str) for value in values):
                    raise ValueError(f"{rule_id}: malformed non_claims")
                return set(values)
            try:
                removed = claims(previous) - claims(rule)
            except ValueError as exc:
                errors.append(str(exc))
                continue
            if removed:
                errors.append(f"{rule_id}: historical PASS limitations cannot be removed: {sorted(removed)!r}")
    return errors


def validate_ledger(ledger_path: Path, roots: dict[str, Path], known_rule_ids: set[str], today: date | None = None) -> list[str]:
    """Load a rollout ledger from disk and validate it."""
    guard = _registry_guard()
    try:
        data = guard.load_yaml(ledger_path)
    except (OSError, yaml.YAMLError) as exc:
        return [f"rollout ledger cannot be loaded: {exc}"]
    return validate_ledger_data(data, roots, known_rule_ids, today)


def validate_registry_ledger_reference(
    registry_data, roots: dict[str, Path], known_rule_ids: set[str], today: date | None = None
) -> tuple[list[str], dict | None]:
    """Resolve and validate the rollout ledger when the registry references one.

    Returns ``(errors, ledger_data)``. Only a registry with no governed rule
    may omit the ledger reference.
    """
    governed = any(is_governed_rule_id(rule_id) for rule_id in known_rule_ids)
    ref = registry_data.get("rollout_ledger") if isinstance(registry_data, dict) else None
    if governed and ref != CANONICAL_LEDGER_PATH:
        return [f"governed rules require canonical rollout_ledger reference: {CANONICAL_LEDGER_PATH}"], None
    if not ref:
        return [], None
    guard = _registry_guard()
    path = guard.resolve_repo_path(ref, roots)
    if path is None or not path.is_file():
        return [f"registry rollout_ledger reference does not exist: {ref!r}"], None
    try:
        data = guard.load_yaml(path)
    except (OSError, yaml.YAMLError) as exc:
        return [f"rollout ledger cannot be loaded: {exc}"], None
    return validate_ledger_data(data, roots, known_rule_ids, today), data


def build_ledger_summary(ledger_data) -> dict:
    """Summarize the ledger for the health report: counts by verdict and tier."""
    entries = ledger_data.get("rules", []) if isinstance(ledger_data, dict) else []
    entries = entries if isinstance(entries, list) else []
    by_verdict: dict[str, int] = {}
    by_tier: dict[str, int] = {}
    items_by_verdict: dict[str, int] = {}
    for entry in entries:
        if not isinstance(entry, dict):
            continue
        verdict = str(entry.get("verdict", "unknown"))
        by_verdict[verdict] = by_verdict.get(verdict, 0) + 1
        tier = str(entry.get("evidence_tier", "unknown"))
        by_tier[tier] = by_tier.get(tier, 0) + 1
        for item in entry.get("acceptance", []) if isinstance(entry.get("acceptance"), list) else []:
            if isinstance(item, dict):
                item_verdict = str(item.get("verdict", "unknown"))
                items_by_verdict[item_verdict] = items_by_verdict.get(item_verdict, 0) + 1
    return {
        "entries": len(entries),
        "rules_by_verdict": by_verdict,
        "rules_by_evidence_tier": by_tier,
        "acceptance_items_by_verdict": items_by_verdict,
    }
