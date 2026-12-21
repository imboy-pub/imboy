"""Negative and positive probes for the independent message reliability contract gate."""
import hashlib
from pathlib import Path
import tempfile
import unittest

from scripts.checks.docs import check_message_reliability_contracts as gate


CONTRACT_IDS = ("MSG-C2C", "MSG-C2G", "MSG-C2S", "MSG-S2C")


class MessageReliabilityContractTests(unittest.TestCase):
    def fixture(self):
        tmp = tempfile.TemporaryDirectory()
        root = Path(tmp.name)
        (root / "docs/engineering").mkdir(parents=True)
        (root / "docs/reference").mkdir(parents=True)
        (root / "test").mkdir()
        (root / "docs/engineering/inventory.md").write_text("inventory", encoding="utf-8")
        (root / "docs/reference/protocol.md").write_text("protocol", encoding="utf-8")
        (root / "test/example_test.py").write_text("def exact_assertion_selector():\n    assert True\n", encoding="utf-8")
        contracts = {}
        for contract_id in CONTRACT_IDS:
            contracts[contract_id] = {
                "direction": "test direction",
                "inventory_complete": False,
                "unclassified": ["unverified action family"],
                "identity": "stable identity",
                "acceptance_point": "durable acceptance boundary",
                "acknowledgement": "acknowledgement meaning",
                "ordering": "ordering scope",
                "retry": "retry policy",
                "persistence": "persistence policy",
                "authorization": "authorization boundary",
                "unknown_outcome": "unknown outcome behavior",
                "recovery": "recovery behavior",
                "telemetry": "telemetry policy",
                "actions": [{"action": "example", "class": "durable", "source": "inventory"}],
                "tests": [{
                    "id": assertion_id,
                    "test": "test/example_test.py",
                    "selector": "exact_assertion_selector",
                    "evidence": "mocked_eunit",
                } for assertion_id in sorted(gate.REQUIRED_ASSERTIONS[contract_id])],
                "runtime": {"status": "BLOCKED", "blocked_reasons": ["runtime evidence not yet bound"]},
            }
        doc = {
            "schema_version": 1,
            "source_inventory": "docs/engineering/inventory.md",
            "protocol_contract": "docs/reference/protocol.md",
            "historical_evidence": {"evidence_rule": "historical receipts are not transferable"},
            "contracts": contracts,
        }
        return tmp, root, doc

    def test_valid_definition_is_not_runtime_pass(self):
        tmp, root, doc = self.fixture()
        try:
            errors, report = gate.validate_contract_document(root, doc)
            self.assertEqual([], errors)
            self.assertEqual("PASS", report["definition_gate"])
            self.assertEqual("BLOCKED", report["runtime_acceptance"])
            self.assertEqual(set(CONTRACT_IDS), set(report["contracts"]))
        finally:
            tmp.cleanup()

    def test_missing_direction_contract_fails_closed(self):
        tmp, root, doc = self.fixture()
        try:
            del doc["contracts"]["MSG-C2G"]
            errors, report = gate.validate_contract_document(root, doc)
            self.assertTrue(any("missing independent contract: MSG-C2G" in e for e in errors), errors)
            self.assertEqual("FAIL", report["definition_gate"])
            self.assertEqual("BLOCKED", report["runtime_acceptance"])
        finally:
            tmp.cleanup()

    def test_required_assertion_mapping_cannot_be_deleted(self):
        tmp, root, doc = self.fixture()
        try:
            doc["contracts"]["MSG-C2C"]["tests"].pop()
            errors, _ = gate.validate_contract_document(root, doc)
            self.assertTrue(any("required assertion map mismatch" in e for e in errors), errors)
        finally:
            tmp.cleanup()

    def test_missing_test_selector_fails(self):
        tmp, root, doc = self.fixture()
        try:
            doc["contracts"]["MSG-C2C"]["tests"][0]["selector"] = "assertion_that_does_not_exist"
            errors, _ = gate.validate_contract_document(root, doc)
            self.assertTrue(any("selector" in e and "not found" in e for e in errors), errors)
        finally:
            tmp.cleanup()

    def test_missing_test_file_fails(self):
        tmp, root, doc = self.fixture()
        try:
            doc["contracts"]["MSG-C2C"]["tests"][0]["test"] = "test/missing_test.erl"
            errors, _ = gate.validate_contract_document(root, doc)
            self.assertTrue(any("mapped test file missing" in e for e in errors), errors)
        finally:
            tmp.cleanup()

    def test_runtime_pass_without_receipt_is_rejected(self):
        tmp, root, doc = self.fixture()
        try:
            item = doc["contracts"]["MSG-C2C"]
            item["inventory_complete"] = True
            item["unclassified"] = []
            item["runtime"] = {
                "status": "PASS", "candidate_sha": "a" * 40, "tested_sha": "a" * 40,
                "results": {"outage": "PASS"},
            }
            errors, report = gate.validate_contract_document(root, doc)
            self.assertTrue(any("requires an existing evidence receipt" in e for e in errors), errors)
            self.assertEqual("BLOCKED", report["runtime_acceptance"])
        finally:
            tmp.cleanup()

    def test_incomplete_inventory_can_never_claim_pass(self):
        tmp, root, doc = self.fixture()
        try:
            item = doc["contracts"]["MSG-C2C"]
            item["runtime"] = {
                "status": "PASS", "receipt": "receipt.json", "receipt_sha256": "0" * 64,
                "candidate_sha": "a" * 40, "tested_sha": "a" * 40,
                "results": {"outage": "PASS"},
            }
            (root / "receipt.json").write_text("{}", encoding="utf-8")
            errors, report = gate.validate_contract_document(root, doc)
            self.assertTrue(any("incomplete action inventory cannot claim runtime PASS" in e for e in errors), errors)
            self.assertEqual("BLOCKED", report["runtime_acceptance"])
            self.assertEqual("BLOCKED", report["contracts"]["MSG-C2C"]["runtime_acceptance"])
        finally:
            tmp.cleanup()

    def test_receipt_hash_and_candidate_identity_are_mandatory(self):
        tmp, root, doc = self.fixture()
        try:
            item = doc["contracts"]["MSG-C2C"]
            item["inventory_complete"] = True
            item["unclassified"] = []
            receipt = root / "receipt.json"
            receipt.write_text('{"result":"PASS"}', encoding="utf-8")
            item["runtime"] = {
                "status": "PASS", "receipt": "receipt.json",
                "receipt_sha256": hashlib.sha256(receipt.read_bytes()).hexdigest(),
                "candidate_sha": "a" * 40, "tested_sha": "b" * 40,
                "results": {"outage": "PASS"},
            }
            errors, _ = gate.validate_contract_document(root, doc)
            self.assertTrue(any("matching 40-character candidate_sha/tested_sha" in e for e in errors), errors)
        finally:
            tmp.cleanup()

    def test_request_reply_class_is_accepted_and_completable(self):
        tmp, root, doc = self.fixture()
        try:
            item = doc["contracts"]["MSG-S2C"]
            item["inventory_complete"] = True
            item["unclassified"] = []
            item["actions"][0]["class"] = "request_reply"
            errors, report = gate.validate_contract_document(root, doc)
            self.assertFalse(any("invalid class" in e for e in errors), errors)
            self.assertEqual("PASS", report["definition_gate"])
        finally:
            tmp.cleanup()

    def test_unknown_action_class_is_rejected(self):
        tmp, root, doc = self.fixture()
        try:
            doc["contracts"]["MSG-S2C"]["actions"][0]["class"] = "best_effort_but_durable"
            errors, _ = gate.validate_contract_document(root, doc)
            self.assertTrue(any("invalid class" in e for e in errors), errors)
        finally:
            tmp.cleanup()

    def test_unknown_action_prevents_inventory_completion(self):
        tmp, root, doc = self.fixture()
        try:
            item = doc["contracts"]["MSG-S2C"]
            item["inventory_complete"] = True
            item["unclassified"] = []
            item["actions"][0]["class"] = "unknown"
            errors, report = gate.validate_contract_document(root, doc)
            self.assertTrue(any("unknown action" in e and "prevents a complete inventory" in e
                                for e in errors), errors)
            self.assertEqual("BLOCKED", report["runtime_acceptance"])
        finally:
            tmp.cleanup()

    def test_blocked_requires_explicit_reason(self):
        tmp, root, doc = self.fixture()
        try:
            doc["contracts"]["MSG-C2S"]["runtime"]["blocked_reasons"] = []
            errors, _ = gate.validate_contract_document(root, doc)
            self.assertTrue(any("BLOCKED runtime status requires explicit blocked_reasons" in e for e in errors), errors)
        finally:
            tmp.cleanup()

    def test_inventory_incomplete_requires_unclassified_scope(self):
        tmp, root, doc = self.fixture()
        try:
            doc["contracts"]["MSG-S2C"]["unclassified"] = []
            errors, _ = gate.validate_contract_document(root, doc)
            self.assertTrue(any("incomplete inventory must explain unclassified scope" in e for e in errors), errors)
        finally:
            tmp.cleanup()

    def extension_contract(self):
        return {
            "direction": "organization-scoped direct conversation",
            "inventory_complete": False,
            "unclassified": ["organization direct attachments are out of scope"],
            "identity": "stable message id",
            "acceptance_point": "durable Journal append",
            "acknowledgement": "server acceptance",
            "ordering": "conversation sequence",
            "retry": "same-id retry",
            "persistence": "durable projection",
            "authorization": "member revision fence",
            "unknown_outcome": "same-id retry resolves",
            "recovery": "Journal projector replay",
            "telemetry": "metadata only",
            "tests": [{
                "id": "ORGDIRECT-EXAMPLE",
                "test": "test/example_test.py",
                "evidence": "real_http_postgresql",
            }],
        }

    def test_registered_extension_contract_is_validated_and_reported(self):
        tmp, root, doc = self.fixture()
        try:
            doc["contracts"]["MSG-ORGDIRECT"] = self.extension_contract()
            errors, report = gate.validate_contract_document(root, doc)
            self.assertEqual([], errors)
            self.assertEqual("PASS", report["definition_gate"])
            self.assertEqual(set(CONTRACT_IDS), set(report["contracts"]))
            self.assertEqual(1, report["extensions"]["MSG-ORGDIRECT"]["mapped_assertions"])
        finally:
            tmp.cleanup()

    def test_unknown_contract_id_is_still_rejected(self):
        tmp, root, doc = self.fixture()
        try:
            doc["contracts"]["MSG-UNKNOWN"] = self.extension_contract()
            errors, report = gate.validate_contract_document(root, doc)
            self.assertTrue(any("unknown contract id: MSG-UNKNOWN" in e for e in errors), errors)
            self.assertEqual("FAIL", report["definition_gate"])
        finally:
            tmp.cleanup()

    def test_registered_extension_missing_test_file_fails(self):
        tmp, root, doc = self.fixture()
        try:
            extension = self.extension_contract()
            extension["tests"][0]["test"] = "test/missing_test.erl"
            doc["contracts"]["MSG-ORGDIRECT"] = extension
            errors, _ = gate.validate_contract_document(root, doc)
            self.assertTrue(
                any("mapped test file missing: test/missing_test.erl" in e for e in errors),
                errors,
            )
        finally:
            tmp.cleanup()


if __name__ == "__main__":
    unittest.main(verbosity=2)
