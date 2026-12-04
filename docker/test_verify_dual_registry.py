#!/usr/bin/env python3
"""Offline regression tests for four-image dual-registry digest receipts."""
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "scripts/release/verify_dual_registry.sh"
VERSION = (ROOT / "VERSION").read_text(encoding="utf-8").strip()
DIGEST = "sha256:" + "a" * 64


class VerifyDualRegistryTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.bin = self.root / "bin"
        self.bin.mkdir()
        self.receipt = self.root / "receipt.json"
        self.docker = self.bin / "docker"
        self.docker.write_text(
            "#!/usr/bin/env python3\n"
            "import os, sys\n"
            "ref = sys.argv[4]\n"
            "if os.environ.get('MOCK_MISMATCH') == '1' and ref.startswith('docker.io/imboy/'):\n"
            "    print('sha256:' + 'b' * 64)\n"
            "else:\n"
            "    print('" + DIGEST + "')\n",
            encoding="utf-8",
        )
        self.docker.chmod(0o755)

    def run_verify(self, mismatch=False):
        env = os.environ.copy()
        env["PATH"] = str(self.bin) + os.pathsep + env.get("PATH", "")
        env["IMBOY_DUAL_REGISTRY_RECEIPT"] = str(self.receipt)
        if mismatch:
            env["MOCK_MISMATCH"] = "1"
        else:
            env.pop("MOCK_MISMATCH", None)
        return subprocess.run(
            ["bash", str(SCRIPT), VERSION],
            cwd=ROOT,
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )

    def test_four_matching_digests_write_complete_receipt(self):
        result = self.run_verify()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        payload = json.loads(self.receipt.read_text(encoding="utf-8"))
        self.assertEqual(payload["version"], VERSION)
        self.assertTrue(payload["all_digests_match"])
        self.assertEqual(
            [item["component"] for item in payload["images"]],
            ["backend", "pg18", "admin", "widget"],
        )
        self.assertTrue(all(item["digest_match"] for item in payload["images"]))
        self.assertTrue(all(item["digest"] == DIGEST for item in payload["images"]))

    def test_digest_mismatch_fails_and_does_not_write_receipt(self):
        result = self.run_verify(mismatch=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("registry digest mismatch", result.stderr)
        self.assertFalse(self.receipt.exists())

    def test_failed_rerun_removes_previous_success_receipt(self):
        success = self.run_verify()
        self.assertEqual(success.returncode, 0, success.stdout + success.stderr)
        self.assertTrue(self.receipt.exists())
        failure = self.run_verify(mismatch=True)
        self.assertNotEqual(failure.returncode, 0)
        self.assertFalse(self.receipt.exists())


if __name__ == "__main__":
    unittest.main(verbosity=2)
