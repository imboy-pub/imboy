#!/usr/bin/env python3
"""NEW-11 dependency license policy checker (umbrella issue #216, GOV-V2).

Subcommands:
  policy     Validate docs/reference/engineering/license-policy.yml (fail-closed),
             including the unknown-license baseline it declares.
  evaluate   Classify a `license_inventory.sh --tsv` inventory against the policy.
             Exits non-zero when:
               - a dependency's license is prohibited and no exception covers it;
               - an UNKNOWN license is not recorded in the unknown baseline
                 (policy unknown_license.treatment=baseline_review: baseline
                 unknown -> REVIEW, new unknown -> BLOCK);
               - a license id belongs to no class (unclassified, fail-closed).

Design rules (single classification authority):
  - the shell tool only reports facts (license token read from the LICENSE
    body, scope from the Makefile declaration, evidence = detection source);
    approved/review/prohibited decisions happen ONLY here;
  - no new third-party dependencies (PyYAML is already installed by CI);
  - fail closed on malformed policy, malformed baseline, malformed inventory.

Exit codes: 0 = ok / review-only; 1 = blocked; 2 = malformed input (fail-closed).
"""
from __future__ import annotations

import argparse
import json
import re
import sys
from datetime import date
from pathlib import Path

import yaml

REPO = next((p for p in Path(__file__).resolve().parents
             if (p / "Makefile").is_file() and (p / "src").is_dir()
             and (p / "scripts").is_dir()), None)
if REPO is None:
    raise RuntimeError("cannot locate repository root from " + str(__file__))
DEFAULT_POLICY = REPO / "docs/reference/engineering/license-policy.yml"

CLASS_ORDER = {"approved": 0, "review": 1, "prohibited": 2}
CLASS_NAMES = ("approved", "review", "prohibited")
SCOPES = ("runtime", "build", "test", "doc", "transitive")
EXCEPTION_SCOPES = SCOPES + ("any",)
EVIDENCE = ("license_body", "app_metadata", "none")
# Class members are single SPDX license identifiers: no '+' (expression
# syntax), no parentheses, no operators, and never the UNKNOWN sentinel.
SPDX_ID_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9.-]*$")
TOKEN_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9.+-]*$")
EXPRESSION_KEYWORDS = {"AND", "OR", "WITH", "(", ")"}
UNKNOWN_TOKEN = "UNKNOWN"
UNKNOWN_TREATMENTS = {"baseline_review"}
UNCLASSIFIED_TREATMENTS = {"block"}


class PolicyError(Exception):
    """Raised for malformed input that must fail closed (exit 2)."""


class ExpressionError(PolicyError):
    """Raised for a malformed SPDX license expression."""


# ---------------------------------------------------------------------------
# loading + policy validation
# ---------------------------------------------------------------------------

def load_yaml(path: Path) -> object:
    try:
        with path.open(encoding="utf-8") as stream:
            return yaml.safe_load(stream)
    except OSError as exc:
        raise PolicyError(f"cannot read {path}: {exc}") from exc
    except yaml.YAMLError as exc:
        raise PolicyError(f"cannot parse {path}: {exc}") from exc


def _nonempty_str(value: object) -> bool:
    return isinstance(value, str) and value.strip() != ""


def validate_baseline(document: object) -> list[str]:
    """Validate the unknown-license baseline document (fail-closed)."""
    errors: list[str] = []
    if not isinstance(document, dict) or document.get("schema_version") != 1:
        return ["baseline must be a schema_version 1 mapping"]
    entries = document.get("entries")
    if not isinstance(entries, list):
        return ["baseline entries must be a list"]
    seen: set[str] = set()
    for index, entry in enumerate(entries):
        prefix = f"baseline entry[{index}]"
        if not isinstance(entry, dict):
            errors.append(f"{prefix}: must be a mapping")
            continue
        dep = entry.get("dependency")
        if not _nonempty_str(dep):
            errors.append(f"{prefix}: missing non-empty dependency")
            continue
        if dep in seen:
            errors.append(f"{prefix}: duplicate baseline dependency: {dep}")
        seen.add(dep)
        if not _nonempty_str(entry.get("reason")):
            errors.append(f"{prefix} {dep}: missing non-empty reason")
        if entry.get("scope") not in SCOPES:
            errors.append(f"{prefix} {dep}: scope must be one of {list(SCOPES)}")
        for field in ("evidence", "review_trigger"):
            value = entry.get(field)
            if value is not None and not isinstance(value, str):
                errors.append(f"{prefix} {dep}: {field} must be a string")
        recorded = entry.get("first_recorded")
        if recorded is not None and not isinstance(recorded, (str, date)):
            errors.append(f"{prefix} {dep}: first_recorded must be a "
                          "YYYY-MM-DD string or date")
    return errors


def _validate_classes(classes: dict, errors: list[str]) -> dict[str, str]:
    """Validate the three license classes; return {license id: class name}."""
    owner: dict[str, str] = {}
    for name in CLASS_NAMES:
        ids = classes.get(name)
        if not isinstance(ids, list):
            errors.append(f"classes.{name} must be a list")
            continue
        if name == "approved" and not ids:
            errors.append("classes.approved must not be empty")
        for lic in ids:
            if not isinstance(lic, str) or not SPDX_ID_RE.fullmatch(lic):
                errors.append(f"classes.{name}: malformed SPDX identifier: {lic!r}")
                continue
            if lic.upper() == UNKNOWN_TOKEN:
                errors.append(f"classes.{name}: UNKNOWN is not a license id; "
                              "use the unknown_license section")
                continue
            if lic in owner and owner[lic] != name:
                errors.append(f"license id in two classes: {lic} "
                              f"({owner[lic]} and {name})")
            owner[lic] = name
    return owner


def _validate_aliases(aliases: object, owner: dict[str, str],
                      errors: list[str]) -> None:
    if not isinstance(aliases, dict):
        errors.append("license_aliases must be a mapping")
        return
    for key, target in aliases.items():
        if not isinstance(key, str) or not SPDX_ID_RE.fullmatch(key):
            errors.append(f"license_aliases: malformed alias key: {key!r}")
        elif key in owner:
            errors.append(f"license_aliases: {key} collides with a class member")
        if target not in owner:
            errors.append(f"license_aliases: {key!r} target {target!r} "
                          "is not a class member")


def _validate_unknown(unknown: object, errors: list[str]) -> object:
    """Validate unknown_license; return the declared baseline path."""
    if not isinstance(unknown, dict):
        errors.append("unknown_license must be a mapping")
        return None
    if unknown.get("treatment") not in UNKNOWN_TREATMENTS:
        errors.append(f"unknown_license.treatment must be one of "
                      f"{sorted(UNKNOWN_TREATMENTS)}")
    baseline_file = unknown.get("baseline_file")
    if not _nonempty_str(baseline_file):
        errors.append("unknown_license.baseline_file must be a non-empty path")
    return baseline_file


def _validate_scope_rule(scope_rule: object, errors: list[str]) -> None:
    if not isinstance(scope_rule, dict):
        errors.append("scope_rule must be a mapping")
        return
    allowed = {
        "prohibited_runtime": {"block"},
        "prohibited_non_runtime": {"exception_required"},
        "transitive_strictness": set(SCOPES),
    }
    for key, values in allowed.items():
        if key in scope_rule and scope_rule[key] not in values:
            errors.append(f"scope_rule.{key} must be one of {sorted(values)}")


def _validate_exceptions(exceptions: object, owner: dict[str, str],
                         errors: list[str]) -> None:
    if not isinstance(exceptions, list):
        errors.append("exceptions must be a list")
        return
    required = ("dependency", "license", "scope", "reason", "owner", "review_trigger")
    seen_exceptions: set[tuple[str, str]] = set()
    for index, exc in enumerate(exceptions):
        prefix = f"exception[{index}]"
        if not isinstance(exc, dict):
            errors.append(f"{prefix}: must be a mapping")
            continue
        dep = exc.get("dependency", "?")
        for field in required:
            if not _nonempty_str(exc.get(field)):
                errors.append(f"{prefix} {dep}: missing non-empty {field}")
        if exc.get("scope") not in EXCEPTION_SCOPES:
            errors.append(f"{prefix} {dep}: scope must be one of "
                          f"{list(EXCEPTION_SCOPES)}")
        lic = exc.get("license")
        if isinstance(lic, str):
            lic_class = owner.get(lic)
            if lic_class not in ("review", "prohibited"):
                errors.append(f"{prefix} {dep}: license {lic!r} must be a "
                              "member of the review or prohibited class")
        key = (str(dep), str(exc.get("scope")))
        if key in seen_exceptions:
            errors.append(f"{prefix} {dep}: duplicate exception for the same "
                          "dependency and scope")
        seen_exceptions.add(key)


def _validate_coverage(coverage: object, errors: list[str]) -> None:
    if not isinstance(coverage, dict):
        errors.append("coverage must be a mapping")
        return
    for key, value in coverage.items():
        if not isinstance(value, dict):
            errors.append(f"coverage.{key} must be a mapping")
            continue
        for flag in ("scanned", "gated"):
            if flag in value and not isinstance(value[flag], bool):
                errors.append(f"coverage.{key}.{flag} must be a boolean")


def _validate_baseline_file(baseline_file: object, root: Path,
                            errors: list[str]) -> None:
    # The policy declares the baseline, so a missing or malformed baseline is
    # a policy defect: the recorded-state contract must hold before evaluation.
    if not _nonempty_str(baseline_file):
        return
    baseline_path = root / baseline_file
    if not baseline_path.is_file():
        errors.append(f"unknown_license.baseline_file does not exist: "
                      f"{baseline_file}")
        return
    for error in validate_baseline(load_yaml(baseline_path)):
        errors.append(f"baseline_file: {error}")


def validate_policy(document: object, root: Path = REPO) -> list[str]:
    """Return a list of policy invariant violations (empty = valid)."""
    errors: list[str] = []
    if not isinstance(document, dict) or document.get("schema_version") != 1:
        return ["license policy must be a schema_version 1 mapping"]

    classes = document.get("classes")
    if not isinstance(classes, dict) or set(classes) != set(CLASS_NAMES):
        return [f"classes must define exactly {list(CLASS_NAMES)}"]

    owner = _validate_classes(classes, errors)
    _validate_aliases(document.get("license_aliases", {}), owner, errors)
    baseline_file = _validate_unknown(document.get("unknown_license"), errors)

    unclassified = document.get("unclassified_license", {"treatment": "block"})
    if not isinstance(unclassified, dict) or \
            unclassified.get("treatment") not in UNCLASSIFIED_TREATMENTS:
        errors.append(f"unclassified_license.treatment must be one of "
                      f"{sorted(UNCLASSIFIED_TREATMENTS)}")

    _validate_scope_rule(document.get("scope_rule", {}), errors)
    _validate_exceptions(document.get("exceptions"), owner, errors)
    _validate_coverage(document.get("coverage", {}), errors)
    _validate_baseline_file(baseline_file, root, errors)
    return errors


# ---------------------------------------------------------------------------
# SPDX license expression classification (the single authority)
# ---------------------------------------------------------------------------

def _tokenize(expression: str) -> list[str]:
    tokens = re.findall(r"\(|\)|[^\s()]+", expression)
    if not tokens:
        raise ExpressionError("empty license expression")
    for token in tokens:
        if token in EXPRESSION_KEYWORDS:
            continue
        if not TOKEN_RE.fullmatch(token):
            raise ExpressionError(f"malformed license token: {token!r}")
    depth = 0
    for token in tokens:
        if token == "(":
            depth += 1
        elif token == ")":
            depth -= 1
            if depth < 0:
                raise ExpressionError("unbalanced parentheses")
    if depth != 0:
        raise ExpressionError("unbalanced parentheses")
    return tokens


def _owner_map(document: dict) -> dict[str, str]:
    """license id -> class name, from the policy classes."""
    classes = document.get("classes", {})
    return {lic: name for name in CLASS_NAMES
            for lic in classes.get(name, [])}


class _Parser:
    """expr := and (OR and)* ; and := with (AND with)* ; with := atom (WITH atom)*"""

    def __init__(self, tokens: list[str], owner: dict[str, str],
                 aliases: dict[str, str]):
        self.tokens = tokens
        self.pos = 0
        self.owner = owner
        self.aliases = aliases

    def _peek(self) -> str | None:
        return self.tokens[self.pos] if self.pos < len(self.tokens) else None

    def _take(self) -> str:
        if self.pos >= len(self.tokens):
            raise ExpressionError("truncated license expression")
        token = self.tokens[self.pos]
        self.pos += 1
        return token

    def id_class(self, token: str) -> str | None:
        base = token[:-1] if token.endswith("+") else token
        base = self.aliases.get(base, base)
        return self.owner.get(base)

    def parse(self) -> tuple[str | None, set[str]]:
        """OR: best branch class; any unclassified operand fails the whole
        expression (fail-closed — an unknown alternative must be classified
        by the policy owner, never silently ignored)."""
        ids: set[str] = set()
        cls, part_ids = self.parse_and()
        ids |= part_ids
        best = cls
        while self._peek() == "OR":
            self._take()
            cls, part_ids = self.parse_and()
            ids |= part_ids
            if cls is None or best is None:
                best = None
            elif CLASS_ORDER[cls] < CLASS_ORDER[best]:
                best = cls
        return best, ids

    def parse_and(self) -> tuple[str | None, set[str]]:
        """AND: worst term class; any unclassified operand fails closed."""
        ids: set[str] = set()
        cls, part_ids = self.parse_with()
        ids |= part_ids
        worst = cls
        while self._peek() == "AND":
            self._take()
            cls, part_ids = self.parse_with()
            ids |= part_ids
            if cls is None or worst is None:
                worst = None
            elif CLASS_ORDER[cls] > CLASS_ORDER[worst]:
                worst = cls
        return worst, ids

    def parse_with(self) -> tuple[str | None, set[str]]:
        # SPDX binds WITH tighter than AND/OR. The exception operand is not a
        # license and never changes the class of the base identifier; relaxing
        # that requires a recorded exception in the policy ledger.
        cls, ids = self.parse_atom()
        while self._peek() == "WITH":
            self._take()
            token = self._take()
            if token in EXPRESSION_KEYWORDS:
                raise ExpressionError(f"malformed WITH operand: {token!r}")
        return cls, ids

    def parse_atom(self) -> tuple[str | None, set[str]]:
        token = self._take()
        if token == "(":
            cls, ids = self.parse()
            closing = self._take()
            if closing != ")":
                raise ExpressionError("unbalanced parentheses")
            return cls, ids
        if token in EXPRESSION_KEYWORDS:
            raise ExpressionError(f"unexpected operator token: {token!r}")
        return self.id_class(token), {token}


def classify_license(expression: str, document: dict) -> str | None:
    """Classify an SPDX license expression; None when unclassified.

    OR takes the best branch class (dual license: you may ship under the
    approved alternative), AND takes the worst, WITH follows its base id (a
    license exception never lightens the class — relaxing that requires a
    recorded exception in the policy), and a '+' suffix follows its base id.
    Aliases resolve before class lookup.
    """
    tokens = _tokenize(" ".join(expression.split()))
    parser = _Parser(tokens, _owner_map(document),
                     document.get("license_aliases", {}))
    cls, _ = parser.parse()
    if parser.pos != len(tokens):
        raise ExpressionError(
            f"unexpected trailing token: {tokens[parser.pos]!r}")
    return cls


def expression_ids(expression: str, document: dict) -> set[str]:
    """All license identifiers occurring in the expression (alias-resolved)."""
    tokens = _tokenize(" ".join(expression.split()))
    parser = _Parser(tokens, _owner_map(document),
                     document.get("license_aliases", {}))
    _, ids = parser.parse()
    if parser.pos != len(tokens):
        raise ExpressionError(
            f"unexpected trailing token: {tokens[parser.pos]!r}")
    resolved: set[str] = set()
    for token in ids:
        base = token[:-1] if token.endswith("+") else token
        resolved.add(base)
        resolved.add(parser.aliases.get(base, base))
    return resolved


# ---------------------------------------------------------------------------
# inventory parsing + evaluation
# ---------------------------------------------------------------------------

def parse_tsv(text: str) -> list[dict]:
    rows: list[dict] = []
    seen: set[str] = set()
    for number, line in enumerate(text.splitlines(), 1):
        if not line.strip() or line.startswith("#"):
            continue
        fields = line.split("\t")
        if len(fields) < 5:
            raise PolicyError(
                f"inventory line {number}: expected >= 5 tab-separated "
                f"fields (name version scope license evidence [note]), got "
                f"{len(fields)}")
        name, version, scope, lic, evidence = fields[:5]
        note = fields[5] if len(fields) >= 6 else ""
        if not name or not lic:
            raise PolicyError(f"inventory line {number}: empty name or license")
        if scope not in SCOPES:
            raise PolicyError(f"inventory line {number} ({name}): unknown "
                              f"scope {scope!r}; expected one of {list(SCOPES)}")
        if evidence not in EVIDENCE:
            raise PolicyError(f"inventory line {number} ({name}): unknown "
                              f"evidence {evidence!r}; expected one of "
                              f"{list(EVIDENCE)}")
        if name in seen:
            raise PolicyError(f"inventory line {number}: duplicate dependency "
                              f"{name!r}")
        seen.add(name)
        rows.append({"name": name, "version": version, "scope": scope,
                     "license": lic, "evidence": evidence, "note": note})
    if not rows:
        raise PolicyError("inventory contains no dependency rows")
    return rows


def baseline_names(document: dict) -> dict[str, dict]:
    return {entry["dependency"]: entry
            for entry in document.get("entries", []) if isinstance(entry, dict)}


def find_exception(row: dict, exceptions: list, document: dict) -> dict | None:
    ids = expression_ids(row["license"], document)
    for exc in exceptions:
        if exc.get("dependency") != row["name"]:
            continue
        if exc.get("scope") not in ("any", row["scope"]):
            continue
        lic = exc.get("license")
        if lic == row["license"] or lic in ids:
            return exc
    return None


def evaluate_rows(rows: list[dict], document: dict,
                  unknowns: dict[str, dict]) -> list[dict]:
    exceptions = [e for e in document.get("exceptions", []) if isinstance(e, dict)]
    entries: list[dict] = []
    for row in rows:
        entry = dict(row)
        entry["exception"] = None
        if row["license"] == UNKNOWN_TOKEN:
            if row["name"] in unknowns:
                entry["license_class"] = "unknown"
                entry["status"] = "review_unknown"
            else:
                entry["license_class"] = "unknown"
                entry["status"] = "blocked_new_unknown"
        else:
            cls = classify_license(row["license"], document)
            entry["license_class"] = cls or "unclassified"
            if cls is None:
                entry["status"] = "blocked_unclassified"
            elif cls == "prohibited":
                exc = find_exception(row, exceptions, document)
                entry["exception"] = exc.get("dependency") if exc else None
                entry["status"] = "exception" if exc else "blocked_prohibited"
            elif cls == "review":
                entry["status"] = "review"
            else:
                entry["status"] = "ok"
        entries.append(entry)
    return entries


BLOCKED_STATUSES = ("blocked_prohibited", "blocked_new_unknown",
                    "blocked_unclassified")


def text_report(entries: list[dict], policy_path: Path, inventory_path: str,
                counts: dict) -> str:
    lines = ["NEW-11 license policy evaluation",
             f"Policy: {policy_path}",
             f"Inventory: {inventory_path} ({len(entries)} dependencies)",
             ""]
    header = ("DEPENDENCY", "VERSION", "SCOPE", "LICENSE", "CLASS", "STATUS",
              "EXCEPTION")
    widths = [len(col) for col in header]
    rows = [(
        e["name"], e["version"], e["scope"], e["license"],
        e["license_class"], e["status"], e["exception"] or "-",
    ) for e in entries]
    for row in (header,) + tuple(rows):
        for index, cell in enumerate(row):
            widths[index] = min(max(widths[index], len(str(cell))), 40)
    lines.append("  ".join(col.ljust(widths[i]) for i, col in enumerate(header)))
    lines.append("  ".join("-" * w for w in widths))
    for row in rows:
        lines.append("  ".join(str(cell)[:40].ljust(widths[i])
                               for i, cell in enumerate(row)))
    lines.append("")
    lines.append("summary: ok={ok} review={review} exception={exception} "
                 "review_unknown={review_unknown} blocked={blocked}".format(**counts))
    return "\n".join(lines) + "\n"


def load_inventory_rows(inventory_path: str) -> list[dict]:
    if inventory_path == "-":
        return parse_tsv(sys.stdin.read())
    inventory = Path(inventory_path)
    if not inventory.is_file():
        raise PolicyError(f"inventory file does not exist: {inventory_path}")
    return parse_tsv(inventory.read_text(encoding="utf-8"))


def load_baseline(document: dict, baseline_override: str | None) -> dict[str, dict]:
    baseline_rel = document["unknown_license"]["baseline_file"]
    baseline_path = Path(baseline_override) if baseline_override \
        else REPO / baseline_rel
    baseline_doc = load_yaml(baseline_path)
    baseline_errors = validate_baseline(baseline_doc)
    if baseline_errors:
        print("unknown-license baseline FAILED (fail-closed):", file=sys.stderr)
        for error in baseline_errors:
            print(f"  - {error}", file=sys.stderr)
        raise PolicyError("malformed unknown-license baseline")
    return baseline_names(baseline_doc)


def stale_baseline(entries: list[dict], unknowns: dict[str, dict]) -> list[dict]:
    """Baseline entries whose dependency now resolves to a known license.

    The baseline may only shrink: an entry kept after the inventory can
    classify its dependency hides a real classification behind REVIEW.
    """
    return [entry for entry in entries
            if entry["name"] in unknowns and entry["license"] != UNKNOWN_TOKEN]


def summarize(entries: list[dict]) -> dict:
    counts = {"ok": 0, "review": 0, "exception": 0, "review_unknown": 0,
              "blocked": 0}
    for entry in entries:
        if entry["status"].startswith("blocked"):
            counts["blocked"] += 1
        else:
            counts[entry["status"]] += 1
    return counts


def blocked_reasons(entries: list[dict]) -> list[str]:
    reasons: list[str] = []
    for entry in entries:
        name, lic = entry["name"], entry["license"]
        if entry["status"] == "blocked_prohibited":
            reasons.append(f"BLOCKED: {name} license={lic} "
                           "is prohibited with no covering exception")
        elif entry["status"] == "blocked_new_unknown":
            reasons.append(f"BLOCKED: {name} has an UNKNOWN license that is "
                           "not recorded in the unknown baseline")
        elif entry["status"] == "blocked_unclassified":
            reasons.append(f"BLOCKED: {name} license={lic} belongs to no policy class")
    return reasons


def evaluate(policy_path: Path, inventory_path: str, baseline_override: str | None,
             out_path: Path | None) -> int:
    document = load_yaml(policy_path)
    errors = validate_policy(document, REPO)
    if errors:
        print("license policy invariants FAILED (fail-closed):", file=sys.stderr)
        for error in errors:
            print(f"  - {error}", file=sys.stderr)
        return 2

    rows = load_inventory_rows(inventory_path)
    unknown = load_baseline(document, baseline_override)
    entries = evaluate_rows(rows, document, unknown)
    stale = stale_baseline(entries, unknown)
    if stale:
        print("unknown-license baseline has stale entries (fail-closed):",
              file=sys.stderr)
        for entry in stale:
            print(f"  - {entry['name']} now resolves to {entry['license']}; "
                  "remove it from the baseline", file=sys.stderr)
        return 2

    counts = summarize(entries)
    status = "BLOCKED" if counts["blocked"] else "OK"
    if out_path is not None:
        out_path.write_text(json.dumps({
            "status": status,
            "policy": str(policy_path),
            "inventory": inventory_path,
            "summary": counts,
            "entries": entries,
        }, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")

    print(text_report(entries, policy_path, inventory_path, counts))
    if out_path is not None:
        print(f"report written: {out_path}")
    reasons = blocked_reasons(entries)
    for reason in reasons:
        print(reason, file=sys.stderr)
    return 1 if reasons else 0


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------

def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = parser.add_subparsers(dest="command", required=True)

    sub.add_parser("policy", help="validate the license policy file (fail-closed)")

    ev = sub.add_parser("evaluate", help="classify an inventory against the policy")
    ev.add_argument("--inventory", required=True,
                    help="license_inventory.sh --tsv output (path or '-')")
    ev.add_argument("--policy", default=str(DEFAULT_POLICY))
    ev.add_argument("--baseline", default=None,
                    help="override the unknown-license baseline file")
    ev.add_argument("--out", default=None, help="write a JSON report here")

    args = parser.parse_args(argv)

    try:
        if args.command == "policy":
            document = load_yaml(DEFAULT_POLICY)
            errors = validate_policy(document, REPO)
            if errors:
                print("license policy invariants FAILED:", file=sys.stderr)
                for error in errors:
                    print(f"  - {error}", file=sys.stderr)
                return 1
            classes = document["classes"]
            print("license policy OK: "
                  f"{len(classes['approved'])} approved, "
                  f"{len(classes['review'])} review, "
                  f"{len(classes['prohibited'])} prohibited, "
                  f"{len(document.get('exceptions', []))} exceptions; "
                  f"unknown_license={document['unknown_license']['treatment']}")
            return 0

        out_path = Path(args.out) if args.out else None
        return evaluate(Path(args.policy), args.inventory, args.baseline,
                        out_path)
    except PolicyError as exc:
        print(f"license policy check: malformed input (fail-closed): {exc}",
              file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
