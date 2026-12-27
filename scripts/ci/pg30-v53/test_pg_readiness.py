"""Regression coverage for fixed-code diagnostics and unchanged readiness."""
import json
import subprocess
import unittest
from unittest.mock import patch

import pg_readiness as pg


MARKER = "private-pg-test-field-not-an-artifact"
CID = "a" * 64


class PGReadiness(unittest.TestCase):
    def test_host_select_one_is_the_only_success_predicate(self):
        for stdout, expected in (("1\n", "select_one_ok"), ("2\n", "unexpected_probe_output"),
                                 ("1", "unexpected_probe_output"), ("", "unexpected_probe_output")):
            self.assertEqual(pg.client_code("", 0, stdout), expected)
        self.assertEqual(pg.client_code("FATAL: password authentication failed " + MARKER, 2, ""),
                         "host_auth_refused")

    def test_bounded_diagnostic_reports_specific_preload_failure_no_raw_text(self):
        fixture = "PG30_FIXTURE_BOOT:initdb_completed\nPG30_FIXTURE_BOOT:postgres_exec\n"
        fixture += 'FATAL: could not access file "timescaledb": ' + MARKER
        output = pg.server_diagnosis({"Status": "exited", "ExitCode": 1, "Running": False}, fixture)
        self.assertEqual(output["server_signal"], "server_extension_binary_unavailable")
        self.assertEqual(output["boot_phase"], "postgres_exec")
        self.assertEqual(output["container_exit_code"], 1)
        self.assertNotIn(MARKER, json.dumps(output))

    def test_tmpfs_permissions_remain_distinct_from_unexpected_user(self):
        state = {"Status": "exited", "ExitCode": 2}
        prefix = "PG30_FIXTURE_BOOT:initdb_started\n"
        suffix = "\nPG30_FIXTURE_REFUSED:initdb_started\n"
        result = pg.server_diagnosis(state, prefix + "initdb: error: Permission denied\n" + suffix)
        self.assertEqual(result["server_signal"], "server_volume_permission")
        self.assertEqual(result["boot_phase"], "initdb_started")
        self.assertEqual(pg.server_diagnosis(state, prefix + suffix)["server_signal"], "server_entrypoint_refused")

    def test_container_local_accepting_without_host_auth_never_passes(self):
        sample = subprocess.CompletedProcess(["psql"], 2, "", "FATAL: password authentication failed " + MARKER)
        record = []
        with patch.object(pg, "run_local", return_value=sample), patch.object(pg.time, "sleep"),              patch.object(pg, "observe_container", return_value={"container_loopback_pg_isready": "accepting"}):
            started = pg.poll_owned_pg(["psql"], {}, CID, {}, record.append)
        self.assertFalse(started)
        self.assertEqual(len(record), 1)
        self.assertEqual(record[0]["tries"], 80)
        self.assertEqual(record[0]["client_signal"], "host_auth_refused")
        self.assertEqual(record[0]["container_loopback_pg_isready"], "accepting")
        self.assertNotIn(MARKER, json.dumps(record))

    def test_positive_skips_optional_diagnostic_and_timeout_remains_red(self):
        with patch.object(pg, "run_local", return_value=subprocess.CompletedProcess(["psql"], 0, "1\n", "")),              patch.object(pg, "observe_container") as monitor:
            self.assertTrue(pg.poll_owned_pg(["psql"], {}, CID, {}, self.fail))
            monitor.assert_not_called()
        results = []
        with patch.object(pg, "run_local", side_effect=subprocess.TimeoutExpired(["psql"], 6)),              patch.object(pg, "observe_container", return_value={}):
            self.assertFalse(pg.poll_owned_pg(["psql"], {}, CID, {}, results.append))
        self.assertEqual(results[0]["client_signal"], "host_client_timeout")

    def test_docker_diagnostic_refuses_non_exact_target_without_querying_docker(self):
        with patch.object(pg, "run_local") as executor, self.assertRaises(ValueError):
            pg.observe_container("postgres", {})
        executor.assert_not_called()


if __name__ == "__main__":
    unittest.main()
