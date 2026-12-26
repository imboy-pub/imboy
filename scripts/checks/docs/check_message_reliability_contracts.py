#!/usr/bin/env python3
"""Validate the four independent message-direction contracts and their evidence map."""
from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path

import yaml

CONTRACT_IDS = {"MSG-C2C", "MSG-C2G", "MSG-C2S", "MSG-S2C"}
# Domain extensions are documented in the same manifest but do not replace or
# count as one of the four core direction contracts.
EXTENSION_CONTRACT_IDS = {"MSG-ORGDIRECT"}
# request_reply: an answer to one client request (ack/confirm/reject or an
# error reply). It is not stored or replayed; the client retries the request.
ACTION_CLASSES = {"durable", "ephemeral", "read_only", "side_effecting",
                  "security_control", "control", "request_reply", "unsupported",
                  "unknown"}
EVIDENCE_CLASSES = {"mocked_eunit", "unit_eunit", "common_test", "real_postgresql",
                    "historical_websocket_postgresql_drill"}
EXTENSION_EVIDENCE_CLASSES = EVIDENCE_CLASSES | {"real_http_postgresql"}
REQUIRED_ASSERTIONS = {
    "MSG-C2C": {"C2C-ACCEPT-ACK", "C2C-DUPLICATE", "C2C-STAGE-FAILURE",
                "C2C-ACTION-REPLAY", "C2C-DEVICE-ACK", "C2C-PG-OUTAGE",
                "C2C-OUTAGE-RECOVERY"},
    "MSG-C2G": {"C2G-ACCEPT-ACK", "C2G-DUPLICATE", "C2G-AUTHORIZATION",
                "C2G-ACTION-COMMIT", "C2G-OFFLINE-ORDER", "C2G-ACK"},
    "MSG-C2S": {"C2S-SYNC-AUTH", "C2S-SYNC-FAILURE", "C2S-EMPTY-VS-FAILURE",
                "C2S-EXTERNAL-DUPLICATE", "C2S-ACK-IDEMPOTENCY", "C2S-ACK-SQL",
                "C2S-EXTERNAL-NO-PUBLIC-ENTRY"},
    "MSG-S2C": {"S2C-SEND-STAGE", "S2C-OFFLINE-PULL", "S2C-DELETE-AUTH",
                "S2C-UNKNOWN-ACTION", "S2C-DEVICE-ACK", "S2C-ACK-CT",
                "S2C-ATOMIC-PROJECTION", "S2C-WAL-ADMISSION"},
}


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def validate_contract_document(root: Path, document: dict | None = None):
    errors: list[str] = []
    manifest_path = root / "docs/reference/engineering/message-reliability-contracts.yml"
    if document is None:
        try:
            document = yaml.safe_load(manifest_path.read_text(encoding="utf-8"))
        except (OSError, yaml.YAMLError) as exc:
            return [f"contract manifest unavailable or invalid: {exc}"], {
                "definition_gate": "FAIL", "runtime_acceptance": "BLOCKED", "contracts": {}
            }
    if not isinstance(document, dict) or document.get("schema_version") != 1:
        return ["message reliability manifest must be a schema_version 1 mapping"], {
            "definition_gate": "FAIL", "runtime_acceptance": "BLOCKED", "contracts": {}
        }

    for field in ("source_inventory", "protocol_contract"):
        rel = document.get(field)
        if not isinstance(rel, str) or not (root / rel).is_file():
            errors.append(f"{field} must reference an existing repository file")
    historical = document.get("historical_evidence")
    if not isinstance(historical, dict):
        errors.append("historical_evidence must be a mapping")
    else:
        for key, value in historical.items():
            if key == "evidence_rule":
                continue
            if not isinstance(value, str) or not (root / value).is_file():
                errors.append(f"historical_evidence.{key} must reference an existing receipt")

    contracts = document.get("contracts")
    if not isinstance(contracts, dict):
        errors.append("contracts must be a mapping")
        contracts = {}
    missing = CONTRACT_IDS - set(contracts)
    extra = set(contracts) - CONTRACT_IDS - EXTENSION_CONTRACT_IDS
    errors.extend(f"missing independent contract: {key}" for key in sorted(missing))
    errors.extend(f"unknown contract id: {key}" for key in sorted(extra))

    report_contracts = {}
    for contract_id in sorted(CONTRACT_IDS & set(contracts)):
        contract = contracts[contract_id]
        prefix = contract_id
        if not isinstance(contract, dict):
            errors.append(f"{prefix}: contract must be a mapping")
            continue
        required = ("direction", "identity", "acceptance_point", "acknowledgement",
                    "ordering", "retry", "persistence", "authorization",
                    "unknown_outcome", "recovery", "telemetry")
        for field in required:
            if not isinstance(contract.get(field), str) or not contract[field].strip():
                errors.append(f"{prefix}: missing non-empty {field}")

        complete = contract.get("inventory_complete")
        if not isinstance(complete, bool):
            errors.append(f"{prefix}: inventory_complete must be boolean")
        unclassified = contract.get("unclassified")
        if not isinstance(unclassified, list):
            errors.append(f"{prefix}: unclassified must be a list")
            unclassified = []
        if complete is False and not unclassified:
            errors.append(f"{prefix}: incomplete inventory must explain unclassified scope")

        actions = contract.get("actions")
        if not isinstance(actions, list) or not actions:
            errors.append(f"{prefix}: actions must be a non-empty list")
            actions = []
        seen_actions = set()
        for index, action in enumerate(actions):
            if not isinstance(action, dict):
                errors.append(f"{prefix}: action[{index}] must be a mapping")
                continue
            name, action_class = action.get("action"), action.get("class")
            if not isinstance(name, str) or not name.strip():
                errors.append(f"{prefix}: action[{index}] missing action name")
                continue
            if name in seen_actions:
                errors.append(f"{prefix}: duplicate action entry {name}")
            seen_actions.add(name)
            if action_class not in ACTION_CLASSES:
                errors.append(f"{prefix}: action {name} has invalid class {action_class!r}")
            if action_class == "unknown" and complete is True:
                errors.append(f"{prefix}: unknown action {name} prevents a complete inventory")
            if not isinstance(action.get("source"), str) or not action["source"].strip():
                errors.append(f"{prefix}: action {name} must cite its inventory/source")

        tests = contract.get("tests")
        if not isinstance(tests, list) or not tests:
            errors.append(f"{prefix}: tests must be a non-empty assertion-to-test mapping")
            tests = []
        seen_test_ids = set()
        for index, item in enumerate(tests):
            if not isinstance(item, dict):
                errors.append(f"{prefix}: tests[{index}] must be a mapping")
                continue
            test_id, test_path, selector = item.get("id"), item.get("test"), item.get("selector")
            if not isinstance(test_id, str) or not test_id.strip():
                errors.append(f"{prefix}: tests[{index}] missing assertion id")
            elif test_id in seen_test_ids:
                errors.append(f"{prefix}: duplicate assertion id {test_id}")
            else:
                seen_test_ids.add(test_id)
            if not isinstance(test_path, str) or not isinstance(selector, str) or not selector:
                errors.append(f"{prefix}: tests[{index}] requires test path and exact selector")
                continue
            source_path = root / test_path
            if not source_path.is_file():
                errors.append(f"{prefix}: mapped test file missing: {test_path}")
                continue
            try:
                source = source_path.read_text(encoding="utf-8")
            except (OSError, UnicodeDecodeError) as exc:
                errors.append(f"{prefix}: mapped test file unreadable: {test_path}: {exc}")
                continue
            if selector not in source:
                errors.append(f"{prefix}: selector {selector!r} not found in {test_path}")
            if item.get("evidence") not in EVIDENCE_CLASSES:
                errors.append(f"{prefix}: {test_id} has invalid evidence class {item.get('evidence')!r}")

        runtime = contract.get("runtime")
        if not isinstance(runtime, dict):
            errors.append(f"{prefix}: runtime acceptance record is required")
            runtime = {}
        status = runtime.get("status")
        blocked_reasons = runtime.get("blocked_reasons")
        if status not in {"BLOCKED", "PASS"}:
            errors.append(f"{prefix}: runtime status must be BLOCKED or PASS, never an implicit success")
        if status == "BLOCKED" and (
            not isinstance(blocked_reasons, list) or not blocked_reasons
            or not all(isinstance(reason, str) and reason.strip() for reason in blocked_reasons)
        ):
            errors.append(f"{prefix}: BLOCKED runtime status requires explicit blocked_reasons")
        if status == "PASS":
            if complete is not True or unclassified:
                errors.append(f"{prefix}: incomplete action inventory cannot claim runtime PASS")
            receipt = runtime.get("receipt")
            if not isinstance(receipt, str) or not (root / receipt).is_file():
                errors.append(f"{prefix}: runtime PASS requires an existing evidence receipt")
            elif runtime.get("receipt_sha256") != _sha256(root / receipt):
                errors.append(f"{prefix}: runtime receipt SHA-256 does not match")
            candidate_sha = runtime.get("candidate_sha")
            tested_sha = runtime.get("tested_sha")
            if not isinstance(candidate_sha, str) or not isinstance(tested_sha, str) or (
                len(candidate_sha) != 40 or candidate_sha != tested_sha
            ):
                errors.append(f"{prefix}: runtime PASS requires matching 40-character candidate_sha/tested_sha")
            results = runtime.get("results")
            if not isinstance(results, dict) or not results or any(value != "PASS" for value in results.values()):
                errors.append(f"{prefix}: runtime PASS requires a non-empty all-PASS result matrix")

        if seen_test_ids != REQUIRED_ASSERTIONS[contract_id]:
            errors.append(
                f"{prefix}: required assertion map mismatch "
                f"(missing={sorted(REQUIRED_ASSERTIONS[contract_id] - seen_test_ids)}, "
                f"unexpected={sorted(seen_test_ids - REQUIRED_ASSERTIONS[contract_id])})"
            )

        report_contracts[contract_id] = {
            "runtime_acceptance": status if status in {"BLOCKED", "PASS"} else "BLOCKED",
            "inventory_complete": complete is True,
            "unclassified_count": len(unclassified),
            "blocked_reasons": blocked_reasons if isinstance(blocked_reasons, list) else [],
            "mapped_assertions": len(tests),
        }

    report_extensions = {}
    for contract_id in sorted(EXTENSION_CONTRACT_IDS & set(contracts)):
        contract = contracts[contract_id]
        prefix = contract_id
        if not isinstance(contract, dict):
            errors.append(f"{prefix}: contract must be a mapping")
            continue
        required = ("direction", "identity", "acceptance_point", "acknowledgement",
                    "ordering", "retry", "persistence", "authorization",
                    "unknown_outcome", "recovery", "telemetry")
        for field in required:
            if not isinstance(contract.get(field), str) or not contract[field].strip():
                errors.append(f"{prefix}: missing non-empty {field}")
        complete = contract.get("inventory_complete")
        if not isinstance(complete, bool):
            errors.append(f"{prefix}: inventory_complete must be boolean")
        unclassified = contract.get("unclassified")
        if not isinstance(unclassified, list):
            errors.append(f"{prefix}: unclassified must be a list")
            unclassified = []
        if complete is False and not unclassified:
            errors.append(f"{prefix}: incomplete inventory must explain unclassified scope")
        tests = contract.get("tests")
        if not isinstance(tests, list) or not tests:
            errors.append(f"{prefix}: tests must be a non-empty assertion-to-test mapping")
            tests = []
        seen_test_ids = set()
        for index, item in enumerate(tests):
            if not isinstance(item, dict):
                errors.append(f"{prefix}: tests[{index}] must be a mapping")
                continue
            test_id, test_path = item.get("id"), item.get("test")
            if not isinstance(test_id, str) or not test_id.strip():
                errors.append(f"{prefix}: tests[{index}] missing assertion id")
            elif test_id in seen_test_ids:
                errors.append(f"{prefix}: duplicate assertion id {test_id}")
            else:
                seen_test_ids.add(test_id)
            if not isinstance(test_path, str) or not test_path.strip():
                errors.append(f"{prefix}: tests[{index}] requires test path")
                continue
            source_path = root / test_path
            if not source_path.is_file():
                errors.append(f"{prefix}: mapped test file missing: {test_path}")
                continue
            try:
                source = source_path.read_text(encoding="utf-8")
            except (OSError, UnicodeDecodeError) as exc:
                errors.append(f"{prefix}: mapped test file unreadable: {test_path}: {exc}")
                continue
            selector = item.get("selector")
            if selector is not None:
                if not isinstance(selector, str) or not selector or selector not in source:
                    errors.append(f"{prefix}: selector {selector!r} not found in {test_path}")
            if item.get("evidence") not in EXTENSION_EVIDENCE_CLASSES:
                errors.append(f"{prefix}: {test_id} has invalid evidence class {item.get('evidence')!r}")
        report_extensions[contract_id] = {
            "inventory_complete": complete is True,
            "unclassified_count": len(unclassified),
            "mapped_assertions": len(tests),
        }

    # A contract with any validation error is BLOCKED even if its input says PASS.
    if errors:
        for item in report_contracts.values():
            item["runtime_acceptance"] = "BLOCKED"

    runtime_status = (
        "PASS" if not errors and len(report_contracts) == 4
        and all(item["runtime_acceptance"] == "PASS" for item in report_contracts.values())
        else "BLOCKED"
    )
    report = {
        "definition_gate": "FAIL" if errors else "PASS",
        "runtime_acceptance": runtime_status,
        "contracts": report_contracts,
        "extensions": report_extensions,
        "note": "Definition-gate success is not runtime-reliability acceptance.",
    }
    return errors, report


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo-root", type=Path, default=Path("."))
    parser.add_argument("--report-json", type=Path)
    args = parser.parse_args()
    root = args.repo_root.resolve()
    errors, report = validate_contract_document(root)
    if args.report_json:
        args.report_json.parent.mkdir(parents=True, exist_ok=True)
        args.report_json.write_text(json.dumps(report, ensure_ascii=False, indent=2) + "\n",
                                    encoding="utf-8")
    for error in errors:
        print(f"FAIL: {error}")
    if errors:
        return 1
    print(f"Message reliability definition gate: PASS; runtime acceptance: {report['runtime_acceptance']}")
    for contract_id, item in report["contracts"].items():
        print(f"{contract_id}: runtime={item['runtime_acceptance']}, "
              f"inventory_complete={item['inventory_complete']}, "
              f"mapped_assertions={item['mapped_assertions']}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
