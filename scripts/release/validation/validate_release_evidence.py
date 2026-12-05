#!/usr/bin/env python3
"""Check operator-reviewed evidence before promoting immutable image references.

IMBOY_RELEASE_EVIDENCE_FILE is a JSON object with schema_version 1, version,
the four source images in CLI order, operating_scope and reviews by obligation.
Each review contains status, basis, responsible_party, verified_on and
review_due_on. READY also requires a relative evidence_path, evidence_sha256,
and material_valid_until (date or null after confirming no expiry).
Dates are inclusive UTC YYYY-MM-DD. Applicability remains an operator decision.
"""

import argparse
import datetime as dt
import hashlib
import json
import re
import sys
from pathlib import Path


OBLIGATIONS = (
    "website_filing",
    "app_filing",
    "public_security_filing",
    "graded_protection",
    "security_assessment",
    "operating_license",
    "content_service_license",
    "privacy_impact_assessment",
    "privacy_compliance_audit",
    "cross_border_arrangement",
    "channel_materials",
)


def unique_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("duplicate JSON key")
        result[key] = value
    return result


def present(value):
    return isinstance(value, str) and bool(value.strip())


def date_of(value):
    if not isinstance(value, str) or not re.fullmatch(r"[0-9]{4}-[0-9]{2}-[0-9]{2}", value):
        raise ValueError("invalid date")
    return dt.date.fromisoformat(value)


def valid_attachment(item, evidence_root):
    filename = item.get("evidence_path")
    expected = item.get("evidence_sha256")
    if not present(filename) or not isinstance(expected, str):
        return False
    if not re.fullmatch(r"[0-9a-f]{64}", expected):
        return False
    relative = Path(filename)
    if relative.is_absolute():
        return False
    try:
        attachment = (evidence_root / relative).resolve(strict=True)
        attachment.relative_to(evidence_root)
        if not attachment.is_file():
            return False
        digest = hashlib.sha256()
        with attachment.open("rb") as handle:
            for chunk in iter(lambda: handle.read(65536), b""):
                digest.update(chunk)
    except (OSError, RuntimeError, ValueError):
        return False
    return digest.hexdigest() == expected


def validate_review(item, today, evidence_root):
    if not isinstance(item, dict):
        return "review missing"
    state = item.get("status")
    if state not in ("READY", "NOT_APPLICABLE_WITH_BASIS"):
        return "review pending or expired"
    if not present(item.get("basis")) or not present(item.get("responsible_party")):
        return "review basis or responsible party missing"
    try:
        reviewed_on = date_of(item.get("verified_on"))
        review_due_on = date_of(item.get("review_due_on"))
    except ValueError:
        return "review dates invalid"
    if not reviewed_on <= today <= review_due_on:
        return "review falls outside its validity period"
    if state == "READY":
        if "material_valid_until" not in item:
            return "material validity undecided"
        validity = item["material_valid_until"]
        if validity is not None:
            try:
                valid_until = date_of(validity)
            except ValueError:
                return "material expiry date invalid"
            if today > valid_until:
                return "supporting material expired"
        if not valid_attachment(item, evidence_root):
            return "supporting evidence absent or does not match its digest"
    return None


def validate_release(evidence, version, images, today, evidence_root):
    schema_version = evidence.get("schema_version") if isinstance(evidence, dict) else None
    if type(schema_version) is not int or schema_version != 1:
        return ["evidence schema missing or unsupported"]
    if evidence.get("version") != version or evidence.get("images") != images:
        return ["release identity changed; review the requested image set"]
    if not present(evidence.get("operating_scope")):
        return ["explicit operating and distribution scope missing"]
    disclosure = evidence.get("public_disclosure")
    if not isinstance(disclosure, dict) or disclosure.get("status") != "APPROVED":
        return ["public disclosure approval missing; public repository artifacts must be reviewed before upload"]
    if not present(disclosure.get("reviewer")) or not present(disclosure.get("scope")):
        return ["public disclosure reviewer or scope missing"]
    try:
        disclosure_date = date_of(disclosure.get("approved_on"))
    except ValueError:
        return ["public disclosure approval date invalid"]
    if disclosure_date > today:
        return ["public disclosure approval date is in the future"]
    reviews = evidence.get("reviews")
    if not isinstance(reviews, dict):
        return ["required reviews missing"]
    if reviews.keys() - OBLIGATIONS:
        return ["evidence includes an unsupported review type"]
    failures = []
    for obligation in OBLIGATIONS:
        reason = validate_review(reviews.get(obligation), today, evidence_root)
        if reason:
            failures.append(f"{obligation}: {reason}")
    return failures


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("evidence_file")
    parser.add_argument("version")
    parser.add_argument("images", nargs=4)
    args = parser.parse_args()
    try:
        if not args.evidence_file:
            raise ValueError("missing path")
        evidence_file = Path(args.evidence_file).resolve(strict=True)
        if not evidence_file.is_file():
            raise ValueError("not a file")
        evidence = json.loads(
            evidence_file.read_text(encoding="utf-8"),
            object_pairs_hook=unique_object,
        )
    except (OSError, RuntimeError, ValueError):
        print("Release evidence blocked: missing or invalid evidence file", file=sys.stderr)
        return 1

    today = dt.datetime.now(dt.timezone.utc).date()
    failures = validate_release(evidence, args.version, args.images, today, evidence_file.parent)
    for reason in failures:
        print(f"Release evidence blocked: {reason}", file=sys.stderr)
    return int(bool(failures))


if __name__ == "__main__":
    sys.exit(main())
