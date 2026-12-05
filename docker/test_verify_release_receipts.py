#!/usr/bin/env python3
"""Offline tests for cross-validation of final release receipts."""
import json
import subprocess
import tempfile
from pathlib import Path
import unittest

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "scripts/release/verify_release_receipts.py"
VERSION = "1.2.3"
COMPONENTS = ("backend", "pg18", "admin", "widget")
REGISTRIES = ("ghcr.io/imboy-pub", "docker.io/imboy")
PLATFORMS = ["linux/amd64", "linux/arm64"]


def fixtures():
    digest = {
        "schema_version": 1, "version": VERSION,
        "registries": list(REGISTRIES), "all_digests_match": True,
        "images": [
            {
                "component": name,
                "ghcr_ref": "ghcr.io/imboy-pub/imboy-" + name + ":" + VERSION,
                "docker_hub_ref": "docker.io/imboy/" + name + ":" + VERSION,
                "digest": "sha256:" + str(i) * 64,
                "digest_match": True,
            }
            for i, name in enumerate(COMPONENTS, 1)
        ],
    }
    platform = {
        "schema_version": 1, "version": VERSION, "all_platforms_present": True,
        "required_platforms": list(PLATFORMS),
        "images": [
            {
                "component": component, "registry": registry,
                "reference": registry + "/" + (("imboy-" + component) if registry == "ghcr.io/imboy-pub" else component) + ":" + VERSION,
                "platforms": list(PLATFORMS),
            }
            for component in COMPONENTS for registry in REGISTRIES
        ],
    }
    return digest, platform


class VerifyReleaseReceiptsTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.digest_path = self.root / "digest.json"
        self.platform_path = self.root / "platform.json"

    def run_check(self, digest, platform):
        self.digest_path.write_text(json.dumps(digest), encoding="utf-8")
        self.platform_path.write_text(json.dumps(platform), encoding="utf-8")
        return subprocess.run(
            ["python3", str(SCRIPT), VERSION, str(self.digest_path), str(self.platform_path)],
            capture_output=True, text=True, check=False,
        )

    def test_complete_same_version_receipts_pass(self):
        digest, platform = fixtures()
        result = self.run_check(digest, platform)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_missing_or_unsupported_schema_version_fails(self):
        digest, platform = fixtures()
        digest.pop("schema_version")
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)
        digest, platform = fixtures()
        platform["schema_version"] = 2
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)

    def test_boolean_schema_version_is_rejected(self):
        digest, platform = fixtures()
        digest["schema_version"] = True
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)
        digest, platform = fixtures()
        platform["schema_version"] = True
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)

    def test_missing_or_wrong_required_platforms_contract_fails(self):
        digest, platform = fixtures()
        platform.pop("required_platforms")
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)
        digest, platform = fixtures()
        platform["required_platforms"] = ["linux/amd64"]
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)

    def test_version_mismatch_fails(self):
        digest, platform = fixtures()
        platform["version"] = "9.9.9"
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)

    def test_missing_component_or_registry_fails(self):
        digest, platform = fixtures()
        platform["images"].pop()
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)

    def test_missing_platform_fails(self):
        digest, platform = fixtures()
        platform["images"][0]["platforms"] = ["linux/amd64"]
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)

    def test_unverified_digest_fails(self):
        digest, platform = fixtures()
        digest["images"][0]["digest_match"] = False
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)

    def test_wrong_digest_registry_reference_fails(self):
        digest, platform = fixtures()
        digest["images"][0]["docker_hub_ref"] = "docker.io/imboy/widget:" + VERSION
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)

    def test_wrong_platform_image_reference_fails(self):
        digest, platform = fixtures()
        platform["images"][0]["reference"] = "docker.io/imboy/widget:" + VERSION
        self.assertNotEqual(self.run_check(digest, platform).returncode, 0)


if __name__ == "__main__":
    unittest.main(verbosity=2)
