#!/usr/bin/env python3
"""Offline tests for final-registry multi-platform verification."""
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "scripts/release/verify_registry_platforms.py"
INDEX = {
    "schemaVersion": 2,
    "mediaType": "application/vnd.oci.image.index.v1+json",
    "manifests": [
        {"platform": {"os": "linux", "architecture": "amd64"}},
        {"platform": {"os": "linux", "architecture": "arm64"}},
    ],
}


class VerifyRegistryPlatformsTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.bin = Path(self.tmp.name)
        docker = self.bin / "docker"
        docker.write_text(
            "#!/usr/bin/env python3\n"
            "import json, os\n"
            "doc = " + repr(INDEX) + "\n"
            "if os.environ.get('MOCK_MISSING_ARM') == '1':\n"
            "    doc['manifests'] = doc['manifests'][:1]\n"
            "print(json.dumps(doc))\n",
            encoding="utf-8",
        )
        docker.chmod(0o755)
        self.receipt = self.bin / "platform-receipt.json"
        self.env = os.environ.copy()
        self.env["IMBOY_REGISTRY_PLATFORM_RECEIPT"] = str(self.receipt)
        self.env["PATH"] = str(self.bin) + os.pathsep + self.env.get("PATH", "")

    def run_check(self, missing_arm=False):
        if missing_arm:
            self.env["MOCK_MISSING_ARM"] = "1"
        else:
            self.env.pop("MOCK_MISSING_ARM", None)
        return subprocess.run(
            ["python3", str(SCRIPT), "1.0.0"],
            env=self.env, capture_output=True, text=True, check=False,
        )

    def test_all_eight_registry_refs_require_both_platforms(self):
        result = self.run_check()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(result.stdout.count("PASS "), 9)
        payload = json.loads(self.receipt.read_text(encoding="utf-8"))
        self.assertEqual(payload["version"], "1.0.0")
        self.assertTrue(payload["all_platforms_present"])
        self.assertEqual(len(payload["images"]), 8)
        self.assertTrue(all(item["platforms"] == ["linux/amd64", "linux/arm64"] for item in payload["images"]))

    def test_missing_arm64_blocks_final_acceptance(self):
        result = self.run_check(missing_arm=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("missing required platforms: linux/arm64", result.stderr)
        self.assertFalse(self.receipt.exists())


if __name__ == "__main__":
    unittest.main(verbosity=2)
