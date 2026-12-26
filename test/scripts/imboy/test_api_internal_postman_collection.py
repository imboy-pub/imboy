"""Postman collection structural contract for IMBoy Internal API v1.

This test protects the handoff collection from silently losing request URLs or
its ibs_ system-credential HMAC pre-request signing behavior.
"""

import json
import os
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
COLLECTION_PATH = ROOT / "api/internal/v1/IMBoy-Internal-API-v1.postman_collection.json"

RETIRED_TERMS_ENV = "IMBOY_RETIRED_TERMS"


def retired_terms():
    """External retired-credential term list; None = rules missing (must fail)."""
    ref = os.environ.get(RETIRED_TERMS_ENV, "").strip()
    if not ref:
        return None
    try:
        raw = Path(ref).read_text(encoding="utf-8")
    except OSError:
        return None
    terms = [
        line.strip().lower()
        for line in raw.splitlines()
        if line.strip() and not line.strip().startswith("#")
    ]
    return terms or None


def flatten(items):
    for item in items:
        if "item" in item:
            yield from flatten(item["item"])
        elif "request" in item:
            yield item


class InternalPostmanCollectionContractTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.collection = json.loads(COLLECTION_PATH.read_text(encoding="utf-8"))
        cls.requests = list(flatten(cls.collection.get("item", [])))

    def test_every_request_has_a_complete_url(self):
        missing = [
            item["name"]
            for item in self.requests
            if not item.get("request", {}).get("url", {}).get("raw", "").strip()
        ]
        self.assertEqual(missing, [], f"Postman requests without URL: {missing}")

    def test_repaired_request_urls_match_the_expected_paths(self):
        expected = {
            "坐席列表": ("GET", "/api/internal/v1/customer-service/seats?page_size=50"),
            "坐席详情": ("GET", "/api/internal/v1/customer-service/seats/{{business_identity_id}}"),
            "创建坐席": ("POST", "/api/internal/v1/customer-service/seats"),
            "修改坐席": ("PATCH", "/api/internal/v1/customer-service/seats/{{business_identity_id}}"),
            "创建工作空间": ("POST", "/api/internal/v1/workspaces"),
            "修改工作空间": ("PATCH", "/api/internal/v1/workspaces/{{workspace_id}}"),
            "归档工作空间": ("DELETE", "/api/internal/v1/workspaces/{{workspace_id}}"),
            "Channel Create": ("POST", "/api/internal/v1/channels"),
            "Channel Update": ("PATCH", "/api/internal/v1/channels/{{channel_id}}"),
            "Channel Archive": ("DELETE", "/api/internal/v1/channels/{{channel_id}}"),
            "INT-43 来源目录显式增量同步": ("POST", "/api/internal/v1/directory/sync"),
            "INT-45 来源organizations核对": ("GET", "/api/internal/v1/directory/organizations?page_size=50"),
            "INT-46 来源departments核对": ("GET", "/api/internal/v1/directory/departments?external_organization_id={{directory_external_organization_id}}&page_size=50"),
            "INT-47 来源persons核对": ("GET", "/api/internal/v1/directory/persons?external_organization_id={{directory_external_organization_id}}&page_size=50"),
            "INT-48 来源成员离职检查": ("GET", "/api/internal/v1/directory/memberships?external_organization_id={{directory_external_organization_id}}&external_user_id={{directory_external_user_id}}"),
            "INT-49 来源成员停用或恢复": ("PATCH", "/api/internal/v1/directory/memberships"),
        }
        by_name = {item["name"]: item for item in self.requests}
        self.assertEqual(set(expected) - set(by_name), set())
        for name, (method, suffix) in expected.items():
            request = by_name[name]["request"]
            self.assertEqual(request["method"], method, name)
            self.assertTrue(request["url"]["raw"].endswith(suffix), name)

    def test_raw_json_bodies_remain_valid_after_variable_substitution(self):
        invalid = []
        for item in self.requests:
            body = item.get("request", {}).get("body", {})
            if body.get("mode") != "raw":
                continue
            rendered = re.sub(r"\{\{[^}]+\}\}", "123", body.get("raw", ""))
            try:
                json.loads(rendered)
            except json.JSONDecodeError as error:
                invalid.append(f"{item['name']}: {error}")
        self.assertEqual(invalid, [], f"Invalid Postman JSON body templates: {invalid}")

    def test_internal_requests_have_expected_hmac_domains(self):
        internal = [
            item for item in self.requests
            if "/api/internal/v1/" in item.get("request", {}).get("url", {}).get("raw", "")
        ]
        self.assertEqual(len(internal), 62, "all registered internal operations + GI-31")
        missing = []
        for item in internal:
            scripts = [
                event.get("script", {}).get("exec", [])
                for event in item.get("event", [])
                if event.get("listen") == "prerequest"
            ]
            source = "\n".join(line for script in scripts for line in script)
            retired = retired_terms()
            if retired is None:
                missing.append(f"{item['name']} (RETIRED_TERMS missing — gate requires the external list)")
                continue
            residue = [t for t in retired if t in source.lower()]
            if not (
                "ibs_" in source
                and not residue
                and "directory_external_organization_id" in source
                and "X-Imboy-Signature" in source
                and "crypto.subtle.sign" in source
            ):
                missing.append(item["name"])
        self.assertEqual(missing, [], f"Internal requests have incorrect HMAC domains: {missing}")

    def test_human_companion_requests_are_not_internal_hmac_requests(self):
        human = [
            item for item in self.requests
            if "/api/v1/" in item.get("request", {}).get("url", {}).get("raw", "")
        ]
        self.assertEqual(len(human), 3)
        for item in human:
            scripts = [
                event.get("script", {}).get("exec", [])
                for event in item.get("event", [])
                if event.get("listen") == "prerequest"
            ]
            source = "\n".join(line for script in scripts for line in script)
            self.assertNotIn("X-Imboy-Signature", source, item["name"])

    def test_directory_collection_uses_external_org_header_variable(self):
        variables = {item["key"]: item.get("value") for item in self.collection.get("variable", [])}
        self.assertIn("directory_external_organization_id", variables)
        by_name = {item["name"]: item for item in self.requests}
        for name in (
            "INT-43 来源目录显式增量同步",
            "INT-45 来源organizations核对",
            "INT-46 来源departments核对",
            "INT-47 来源persons核对",
            "INT-48 来源成员离职检查",
            "INT-49 来源成员停用或恢复",
        ):
            self.assertIn(name, by_name)
            item = by_name[name]
            raw = item["request"]["url"]["raw"]
            scripts = [
                event.get("script", {}).get("exec", [])
                for event in item.get("event", [])
                if event.get("listen") == "prerequest"
            ]
            source = "\n".join(line for script in scripts for line in script)
            self.assertIn("directory_external_organization_id", source, name)
            if name in (
                "INT-43 来源目录显式增量同步",
                "INT-46 来源departments核对",
                "INT-47 来源persons核对",
                "INT-48 来源成员离职检查",
                "INT-49 来源成员停用或恢复",
            ):
                payload = item["request"].get("body", {}).get("raw", "")
                self.assertTrue(
                    "directory_external_organization_id" in raw
                    or "directory_external_organization_id" in payload,
                    name,
                )


if __name__ == "__main__":
    unittest.main(verbosity=2)
