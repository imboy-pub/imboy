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
    def test_snapshot_transport_retries_do_not_relax_trust_pins(self):
        text = DIAG.with_name("configure_ubuntu_snapshot.sh").read_text()
        self.assertIn('Acquire::Retries "5";', text)
        self.assertIn('Acquire::https::Timeout "120";', text)
        self.assertIn('Acquire::http::Timeout "120";', text)
        self.assertIn('Acquire::AllowInsecureRepositories "false";', text)
        self.assertIn('APT::Get::AllowUnauthenticated "false";', text)
        self.assertIn('Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg', text)
        self.assertIn('apt-get --error-on=any update', text)

    def exe(self, stage, body, rc, nested=None, link=False):
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            receipt, private = d / "safe.tsv", d / "private.log"
            if nested:
                log = d / nested / "build.log"
                log.parent.mkdir(parents=True)
                target = d / "target" if link else log
                target.write_text("No rule to make target /" + MARKER + "/erlang.mk")
                if link:
                    log.symlink_to(target)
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

    def test_private_release_logs(self):
        for stage, folder in (("baseline_release", "backend-out"),
                              ("wip_release", "wip-blue/build"),
                              ("wip_release", "wip-green/build")):
            rows = self.exe(stage, "make: *** Error 2", 2, folder)
            self.assertEqual(rows[-1], f"{stage}\tFAIL\t2\tdep_makefile")
            rows = self.exe(stage, MARKER, 17, folder, link=True)
            self.assertEqual(rows[-1], f"{stage}\tFAIL\t17\tunclassified_in_stage")

    def test_wip_pair_errors_preserve_specific_reason(self):
        for detail, code in (
            ("identical raw builds cannot be distinguished by slot labels", "wip_raw_duplicate"),
            ("duplicate slot manifests", "wip_slot_duplicate"),
            ("duplicate build invocation", "wip_invocation_duplicate"),
            ("build origin mismatch", "wip_origin_invalid"),
            ("identical release payloads", "wip_payload_duplicate"),
        ):
            rows = self.exe("wip_release", MARKER + "\nValueError: " + detail, 1)
            self.assertEqual(rows[-1], "wip_release\tFAIL\t1\t" + code)

    def test_native_transport(self):
        rows = self.exe("native_deps", "Could not resolve host " + MARKER, 6)
        self.assertEqual(rows[-1], "native_deps\tFAIL\t6\tdep_transport")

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

    def test_apts_resolver_and_exact_lock_failures_are_distinct(self):
        for text, code in (("resolver", "ubuntu_solver_refused"),
                           ("lock_policy", "ubuntu_exact_lock_policy_refused")):
            with self.subTest(code=code):
                rows = self.exe("fixture_image", f"PG30_APT_REFUSED:{text} " + MARKER, 1)
                self.assertEqual(rows[-1], f"fixture_image\tFAIL\t1\t{code}")

    def test_bounded_apt_audit_reads_only_normalized_package_fields(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            lock = base / "lock.tsv"
            lock.write_text("package\tversion\tarchitecture\n"
                            "bash\t5.2.21-2ubuntu4\tamd64\n"
                            "nginx-common\t1.24.0-2ubuntu7.23\tall\n")
            plan = base / "plan"
            plan.write_text("Inst bash [5.2.21-2ubuntu4] (5.2.21-2ubuntu4 Ubuntu:24.04 [amd64])\n"
                            "Inst nginx-common (1.24.0-2ubuntu7.22 Ubuntu:24.04 [all])\n"
                            "Inst libc-bin (2.39-0ubuntu8.14 Ubuntu:24.04 [amd64]) []\n"
                            "Inst libc-bin (2.39-0ubuntu8.14 Ubuntu:24.04 [amd64]) []\n"
                            "Remv bash [5.2.21-2ubuntu4]\n"
                            "Remv unlisted [1.4]\n"
                            + MARKER + "\n")
            cp = subprocess.run(["bash", str(DIAG.with_name("apt_plan_audit.sh")), str(lock), str(plan)],
                                text=True, capture_output=True, check=True)
            self.assertEqual(cp.stdout.splitlines(),
                             ["PG30_APT_PLAN\tbinding_mismatch\tnginx-common\tall\t1.24.0-2ubuntu7.23\t1.24.0-2ubuntu7.22",
                              "PG30_APT_PLAN\toutside_lock\tlibc-bin\tamd64\t-\t2.39-0ubuntu8.14",
                              "PG30_APT_PLAN\tremove\tbash\tamd64\t5.2.21-2ubuntu4\t-",
                              "PG30_APT_PLAN\tremove\tunlisted\t-\t-\t-"])
            self.assertNotIn(MARKER, cp.stdout + cp.stderr)

    def test_awk_conflict_extractors_find_records_behind_buildkit_prefix(self):
        src = DIAG.with_name("build_pg_fixture.sh").read_text()
        parts = src.split("awk -F '\\t' '")[1:3]
        progs = [p.split("' \"$")[0] for p in parts]
        self.assertEqual(len(progs), 2)
        with tempfile.TemporaryDirectory() as tmp:
            lock = Path(tmp) / "lock.tsv"
            log = Path(tmp) / "build.log"
            lock.write_text("package\tversion\tarchitecture\nbash\t5.2.21-2ubuntu4\tamd64\n")
            log.write_text(
                "#12 34.56 PG30_APT_PLAN\tbinding_mismatch\tlibc-bin\tamd64\t2.39-0ubuntu8.13\t2.39-0ubuntu8.14\n"
                "#12 34.56 PG30_APT_PLAN\toutside_lock\textra\tamd64\t-\t1.0\n"
                "#12 34.56 PG30_APT_PLAN\toutside_lock\tbad secret with spaces\n"
                "#12 34.57 PG30_APT_MISSING\tbash\t5.2.21-2ubuntu4\tamd64\n")
            r1 = subprocess.run(["awk", "-F\t", progs[0], str(lock), str(log)],
                                capture_output=True, text=True, check=True)
            r2 = subprocess.run(["awk", "-F\t", progs[1], str(lock), str(log)],
                                capture_output=True, text=True, check=True)
        self.assertEqual(r1.stdout, "bash\t5.2.21-2ubuntu4\tamd64\n")
        self.assertEqual(r2.stdout,
                         "binding_mismatch\tlibc-bin\tamd64\t2.39-0ubuntu8.13\t2.39-0ubuntu8.14\n"
                         "outside_lock\textra\tamd64\t-\t1.0\n")

    def test_glibc_companion_is_exact_and_does_not_rewrite_publisher_lock(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            lock, pin, fixture = [base / f for f in ("publisher.tsv", "companion.tsv", "fixture.tsv")]
            original = "package\tversion\tarchitecture\nlibc6\t2.39-0ubuntu8.14\tamd64\n"
            lock.write_text(original)
            pin.write_text("libc-bin\t2.39-0ubuntu8.14\tamd64\n")
            command = ["bash", str(DIAG.with_name("apt_glibc_pair.sh")), str(lock), str(pin), str(fixture)]
            subprocess.run(command, capture_output=True, check=True)
            self.assertEqual(lock.read_text(), original)
            self.assertEqual(fixture.read_text(), original + pin.read_text())
            fixture.unlink()
            lock.write_text(original + pin.read_text())
            subprocess.run(command, capture_output=True, check=True)
            self.assertEqual(fixture.read_text(), lock.read_text())

    def test_glibc_companion_rejects_other_package_arch_and_version(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            lock, pin, fixture = [base / f for f in ("publisher.tsv", "companion.tsv", "fixture.tsv")]
            lock.write_text("package\tversion\tarchitecture\nlibc6\t2.39-0ubuntu8.14\tamd64\n")
            command = ["bash", str(DIAG.with_name("apt_glibc_pair.sh")), str(lock), str(pin), str(fixture)]
            for value in ("libc-bin\t2.39-0ubuntu8.13\tamd64\n",
                          "libc-bin\t2.39-0ubuntu8.14\tarm64\n",
                          "libc-extra\t2.39-0ubuntu8.14\tamd64\n"):
                with self.subTest(value=value):
                    pin.write_text(value)
                    self.assertEqual(subprocess.run(command, capture_output=True, check=False).returncode, 2)
                    self.assertFalse(fixture.exists())

    def test_live_stages_only_report_fixed_diagnostics(self):
        for stage, line, code in (("backend_host_policy", "unavailable", "live_host_policy_unavailable"),
                                  ("live_readiness", "PG30_PHASE1_LIVE_REFUSED stage=readyz", "live_readyz_failed"),
                                  ("live_readiness", "PG30_PHASE1_LIVE_REFUSED stage=private_x", "unclassified_in_stage"),
                                  ("live_receipt", "private helper failed", "live_receipt_failed")):
            with self.subTest(stage=stage, line=line):
                rows = self.exe(stage, line + "\n" + MARKER, 2)
                self.assertEqual(rows[-1], f"{stage}\tFAIL\t2\t{code}")

    def test_success_never_transfers_private_stdout(self):
        rows = self.exe("base_pull", MARKER, 0)
        self.assertEqual(rows[-1], "base_pull\tPASS\t0\tok")

    def test_formal_lane_stages_and_refusals_are_bounded(self):
        for stage, line, code in (
                ("live_readiness", "PG30_PHASE1_LIVE_REFUSED stage=fixed_formal", "live_fixed_formal_failed"),
                ("live_readiness", "PG30_PHASE1_LIVE_REFUSED stage=bluegreen_gate", "live_bluegreen_gate_failed")):
            with self.subTest(stage=stage, line=line):
                rows = self.exe(stage, line + "\n" + MARKER, 2)
                self.assertEqual(rows[-1], f"{stage}\tFAIL\t2\t{code}")
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "safe.tsv"
            receipt.write_text(EXPECTED_HEADER)
            env = dict(os.environ, PG30_DIAGNOSTICS_FILE=str(receipt))
            for stage in ("bluegreen_rehearsal", "bluegreen_proof"):
                cp = subprocess.run(["bash", "-c",
                                     'set -eu; source "$1"; pg30_mark "$2" START 0 not_finished; '
                                     'pg30_mark "$2" PASS 0 ok; pg30_mark "$2" FAIL 1 unclassified_in_stage',
                                     "diag", str(DIAG), stage],
                                    env=env, capture_output=True, text=True, check=False)
                self.assertEqual(cp.returncode, 0, cp.stderr)
                self.assertNotIn(MARKER, cp.stdout + cp.stderr + receipt.read_text())
            rows = receipt.read_text().splitlines()
            self.assertIn("bluegreen_rehearsal\tPASS\t0\tok", rows)
            self.assertIn("bluegreen_proof\tFAIL\t1\tunclassified_in_stage", rows)
            cp = subprocess.run(["bash", "-c", 'source "$1"; pg30_mark unadmitted_stage PASS 0 ok',
                                 "diag", str(DIAG)], env=env, capture_output=True, check=False)
            self.assertNotEqual(cp.returncode, 0)

    def test_fixture_reset_stage_and_classification_are_bounded(self):
        for body, code in (
                ("FIXTURE_RESET_REFUSED: owned PG target identity changed", "fixture_pg_physical_identity"),
                ("FIXTURE_RESET_REFUSED: native strict migration failed; private log excluded",
                 "fixture_strict_migrator_failed"),
                ("FIXTURE_RESET_REFUSED: rehearsed fixture migration state is not clean 413",
                 "fixture_migration_binding"),
                ("FIXTURE_RESET_REFUSED: owned fixture reset SQL exited 1", "fixture_migration_sql_admission"),
                ("FIXTURE_RESET_REFUSED: reset fixture table is not pristine: msg_c2c",
                 "fixture_receipt_missing_or_invalid")):
            with self.subTest(code=code):
                rows = self.exe("fixture_reset", body + "\n" + MARKER, 2)
                self.assertEqual(rows[-1], f"fixture_reset\tFAIL\t2\t{code}")
        with tempfile.TemporaryDirectory() as tmp:
            receipt = Path(tmp) / "safe.tsv"
            receipt.write_text(EXPECTED_HEADER)
            env = dict(os.environ, PG30_DIAGNOSTICS_FILE=str(receipt))
            cp = subprocess.run(["bash", "-c",
                                 'set -eu; source "$1"; pg30_mark fixture_reset START 0 not_finished; '
                                 'pg30_mark fixture_reset PASS 0 ok',
                                 "diag", str(DIAG)], env=env, capture_output=True, text=True, check=False)
            self.assertEqual(cp.returncode, 0, cp.stderr)
            self.assertIn("fixture_reset\tPASS\t0\tok", receipt.read_text())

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
