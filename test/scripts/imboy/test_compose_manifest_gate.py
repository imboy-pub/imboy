"""P2-05 wrapper: the manifest gate passes on the current compose and fails
on deliberate fixture tampering (proving it is not a no-op)."""

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
GATE = ROOT / "scripts" / "checks" / "operations" / "check_compose_manifest.py"
SUPPORT = ROOT / "test" / "scripts" / "imboy" / "compose_test_support.py"
FIXTURE = ROOT / "test" / "scripts" / "imboy" / "fixtures" / "compose_manifest.json"


class ManifestGateTests(unittest.TestCase):
    @staticmethod
    def make_mirror(tmp):
        """Minimal repo mirror so the gate resolves its own ROOT layout.

        The gate locates ROOT by a Makefile+src+scripts ancestor walk and
        reads the fixture plus compose_test_support from
        ``test/scripts/imboy/`` -- the mirror reproduces exactly that
        layout (post 0faee6720 reorganization)."""
        work = Path(tmp) / "repo-mirror"
        (work / "scripts" / "checks" / "operations").mkdir(parents=True)
        (work / "test" / "scripts" / "imboy" / "fixtures").mkdir(parents=True)
        (work / "src").mkdir()
        (work / "deploy").mkdir()
        # Layout markers required by the gate's ROOT detection
        # (Makefile + src + scripts), mirroring the real repo.
        (work / "Makefile").write_text("")
        shutil.copy2(GATE, work / "scripts" / "checks" / "operations" / GATE.name)
        shutil.copy2(SUPPORT, work / "test" / "scripts" / "imboy" / SUPPORT.name)
        shutil.copy2(ROOT / "docker-compose.yml", work / "docker-compose.yml")
        shutil.copy2(ROOT / ".env.example", work / ".env.example")
        shutil.copy2(ROOT / "deploy" / ".env.example", work / "deploy" / ".env.example")
        return work

    def render_mirror_gate(self, work):
        return subprocess.run(
            [sys.executable, "-I", str(work / "scripts" / "checks" / "operations" / GATE.name)],
            text=True,
            capture_output=True,
            timeout=300,
            cwd=str(work),
        )

    def test_gate_passes_on_current_compose(self):
        result = subprocess.run([sys.executable, "-I", str(GATE)],
                                text=True, capture_output=True, timeout=300)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("== PASS", result.stdout)

    def test_gate_fails_on_fixture_tampering(self):
        with tempfile.TemporaryDirectory(prefix="imboy-manifest-tamper-") as tmp:
            work = self.make_mirror(tmp)
            tampered = json.loads(FIXTURE.read_text())
            first_combo = next(iter(tampered["combos"]))
            tampered["combos"][first_combo]["services"]["ghost_service"] = {
                "image": "ghost:latest", "container_name": None, "profiles": [],
                "ports": [], "volumes": [], "mem_limit": None, "cap_drop": [],
                "security_opt": [], "read_only": False, "pid": None, "user": None,
                "privileged": False, "healthcheck": False,
            }
            (work / "test" / "scripts" / "imboy" / "fixtures" / "compose_manifest.json"
             ).write_text(json.dumps(tampered))
            result = self.render_mirror_gate(work)
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertIn("== FAIL: compose manifest drift ==", result.stdout)
            # The phantom service exists only in the (tampered) fixture.
            self.assertIn("ghost_service", result.stdout)

    def test_gate_fails_when_doc_inventory_diverges(self):
        with tempfile.TemporaryDirectory(prefix="imboy-manifest-inventory-") as tmp:
            work = self.make_mirror(tmp)
            tampered = json.loads(FIXTURE.read_text())
            tampered["services_doc_inventory"] = ["stale_service_only_in_docs"]
            (work / "test" / "scripts" / "imboy" / "fixtures" / "compose_manifest.json"
             ).write_text(json.dumps(tampered))
            result = self.render_mirror_gate(work)
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertIn("services_doc_inventory diverges", result.stdout)


if __name__ == "__main__":
    unittest.main(verbosity=2)
