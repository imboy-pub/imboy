"""Check fixed fixture failure codes without exposing raw log bytes."""
import os
import subprocess
import tempfile
import unittest
from pathlib import Path


DIAG = Path(__file__).resolve().with_name("diagnostics.sh")
MARKER = "synthetic-private-content-must-not-appear"
EXPECTED_HEADER = "stage\tstatus\texit\tcode\n"


class FixtureDiagnostics(unittest.TestCase):
    def exe(self, stage, body, rc):
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            receipt, private = d / "safe.tsv", d / "private.log"
            receipt.write_text(EXPECTED_HEADER)
            env = dict(os.environ, PG30_DIAGNOSTICS_FILE=str(receipt))
            cp = subprocess.run(["bash", "-c",
                                 'set -eu; source "$1"; pg30_capture "$2" "$3" bash -c \'printf "%s\\n" "$1"; exit "$2"\' cmd "$4" "$5"',
                                 "diag", str(DIAG), stage, str(private), body, str(rc)],
                                env=env, text=True, capture_output=True, check=False)
            self.assertEqual(cp.returncode, rc)
            self.assertEqual(private.read_text(), body + "\n")
            for emitted in (cp.stdout, cp.stderr, receipt.read_text()):
                self.assertNotIn(MARKER, emitted)
            return receipt.read_text().splitlines()

    def test_exact_apt_failure_fails_closed_and_hides_package_log(self):
        rows = self.exe("fixture_image", "E: Version 'x-1' for 'sample' was not found; " + MARKER, 50)
        self.assertEqual(rows[-2:], ["fixture_image\tSTART\t0\tnot_finished",
                                    "fixture_image\tFAIL\t50\tubuntu_exact_package_unavailable"])

    def test_publisher_dependency_failure_keeps_its_own_exit(self):
        rows = self.exe("publisher", "ERROR: 工程阻塞：发布机缺少必需已安装包 " + MARKER, 2)
        self.assertEqual(rows[-1], "publisher\tFAIL\t2\tpublisher_host_package_missing")

    def test_unknown_message_is_not_used_as_code(self):
        rows = self.exe("fixture_launch_admission", MARKER, 1)
        self.assertEqual(rows[-1], "fixture_launch_admission\tFAIL\t1\tunclassified_in_stage")

    def test_snapshot_ca_refusal_uses_fixed_code(self):
        for log, code in (("PG30_SNAPSHOT_REFUSED:argument_contract", "ubuntu_snapshot_setup_refused"),
                          ("PG30_SNAPSHOT_REFUSED:ca_unreadable", "ubuntu_snapshot_ca_unreadable"),
                          ("PG30_SNAPSHOT_REFUSED:archive_keyring_missing", "ubuntu_snapshot_setup_refused")):
            with self.subTest(code=code):
                rows = self.exe("fixture_image", log + "; " + MARKER, 1)
                self.assertEqual(rows[-1], f"fixture_image\tFAIL\t1\t{code}")

    def test_both_snapshot_callers_copy_readable_ca_and_pass_it(self):
        for script in ("build_publisher_image.sh", "build_pg_fixture.sh"):
            with self.subTest(script=script):
                data = DIAG.with_name(script).read_text()
                ca = "/etc/apt/pg30-bootstrap-ca.crt"
                self.assertIn(f"COPY --chown=0:0 --chmod=0644 bootstrap-ca.crt {ca}", data)
                self.assertRegex(data, r'(?m)^RUN bash /tmp/[^ ]+\.sh "\$APT_SNAPSHOT" ' + ca + r'(?=[ ;])')

    def test_success_never_transfers_private_stdout(self):
        rows = self.exe("base_pull", MARKER, 0)
        self.assertEqual(rows[-1], "base_pull\tPASS\t0\tok")

    def test_arbitrary_reason_rejected_before_emit(self):
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "safe.tsv"
            receipt.write_text(EXPECTED_HEADER)
            cp = subprocess.run(["bash", "-c", 'source "$1"; pg30_mark publisher FAIL 2 "$2"',
                                 "diag", str(DIAG), "not_a_real_classifier"],
                                env=dict(os.environ, PG30_DIAGNOSTICS_FILE=str(receipt)),
                                capture_output=True, check=False)
            self.assertEqual(cp.returncode, 2)
            self.assertEqual(receipt.read_text(), EXPECTED_HEADER)


if __name__ == "__main__":
    unittest.main()
