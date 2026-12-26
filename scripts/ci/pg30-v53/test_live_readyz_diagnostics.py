import http.server
import json
import pathlib
import socket
import subprocess
import tempfile
import threading
import unittest
from unittest.mock import patch

import live_readyz_diagnostics as diag
import live_v53 as live

NODE = "pg30v53_" + "a" * 12 + "@127.0.0.1"


class ReadyFailureDiagnostics(unittest.TestCase):
    def test_real_local_http_distinguishes_liveness_degraded_and_late(self):
        payload = {"/livez": (200, {"status": "live"}),
                   "/readyz": (503, {"node": NODE, "status": "degraded", "db": "down", "tsid": "ready",
                                     "runtime": "degraded", "untrusted": "private-secret"})}
        class Handler(http.server.BaseHTTPRequestHandler):
            def do_GET(self):
                status, body = payload[self.path]
                self.send_response(status)
                self.end_headers()
                self.wfile.write(json.dumps(body).encode())
            def log_message(self, *_):
                pass
        srv = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        thread = threading.Thread(target=srv.serve_forever, daemon=True)
        thread.start()
        try:
            base = f"http://127.0.0.1:{srv.server_port}"
            self.assertEqual(diag.sample_http(base, "/livez", NODE), {"signal": "livez_live"})
            self.assertEqual(diag.sample_http(base, "/readyz", NODE),
                             {"signal": "readyz_degraded", "db": "down", "tsid": "ready", "runtime": "degraded"})
            payload["/readyz"] = (200, {"status": "ok", "node": "other-test-node"})
            self.assertEqual(diag.sample_http(base, "/readyz", NODE)["signal"], "node_mismatch")
            payload["/readyz"] = (200, {"status": "ok", "node": NODE})
            self.assertEqual(diag.sample_http(base, "/readyz", NODE)["signal"], "reported_ready_after_deadline")
        finally:
            srv.shutdown()
            thread.join(timeout=5)
            srv.server_close()

    def test_refused_socket_and_outside_target_not_overstated(self):
        with socket.socket() as passive:
            passive.bind(("127.0.0.1", 0))
            base = f"http://127.0.0.1:{passive.getsockname()[1]}"
        self.assertEqual(diag.sample_http(base, "/readyz", NODE), {"signal": "connection_refused"})
        with self.assertRaises(ValueError):
            diag.sample_http("http://192.168.55.1:12345", "/livez", NODE)

    def test_labels_only_from_expected_bounded_files_and_no_symlinks(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            logs = root / "data/backend/log"
            logs.mkdir(parents=True)
            outside = root / "foreign.log"
            outside.write_text("error while loading shared libraries USER_PRIVATE")
            (root / "backend.private.log").write_text("password authentication failed PRIVATE_PASSWORD")
            (logs / "sasl-error.log").symlink_to(outside)
            crash = logs.parent / "erl_crash.dump"
            crash.write_text("Runtime terminating during boot PRIVATE_DETAIL\n" + "x" * 90000)
            self.assertEqual(diag.log_signals(root), ["pg_pool_or_auth", "supervisor_or_application_exit"])

    def test_strict_public_schema_never_includes_private_values(self):
        good = {"stage": "LIVE_READYZ_FAILED_DIAGNOSTIC",
                "unit": diag.unit_summary("loaded", "active", "running", "success", None),
                "epmd": "expected_node_registered", "livez": {"signal": "livez_live"},
                "readyz": {"signal": "readyz_degraded", "db": "down", "tsid": "ready", "runtime": "degraded"},
                "log_signals": ["pg_pool_or_auth"]}
        self.assertEqual(diag.validate_diag(good), good)
        for wrong in ({"log_signals": ["PRIVATE"]}, {"epmd": "MY_PRIVATE_NODE"},
                      {"unit": good["unit"] | {"private_pid": 15}}, {"readyz": good["readyz"] | {"token": "secret"}},
                      {"readyz": good["readyz"] | {"db": "MY_PRIVATE_DB"}},
                      {"unit": good["unit"] | {"exec_status": True}}):
            with self.subTest(wrong=wrong), self.assertRaises(ValueError):
                diag.validate_diag(good | wrong)

    @patch("live_v53.subprocess.run")
    def test_scoped_pg_login_uses_same_policy_and_no_secret_argv(self, run):
        pg = {"port": 52341, "system_identifier": "12345"}
        run.side_effect = [subprocess.CompletedProcess([], 0, "imboy|imboy_pg30_isolated|12345\n", ""),
                           subprocess.CompletedProcess([], 0, "pg30_role_projection|imboy_pg30_isolated\n", "")]
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            self.assertIs(live.scoped_pg_connectivity(pathlib.Path("/opt/imboy/runtime/postgresql/bin/psql"),
                                                      root, root, pg, "a" * 48, "b" * 48), True)
            self.assertEqual((root / "scoped-pg-probe.pw").stat().st_mode & 0o777, 0o600)
            for call in run.call_args_list:
                args = call.args[0]
                for policy in live.loopback_properties():
                    self.assertIn(policy, args)
                self.assertNotIn("a" * 48, " ".join(args))
                self.assertNotIn("b" * 48, " ".join(args))
            self.assertFalse((root / "live-readyz-diagnostic.private.json").exists())

    @patch("live_v53.subprocess.run")
    def test_scoped_pg_denial_typed_and_no_login_of_other_role(self, run):
        pg = {"port": 52341, "system_identifier": "12345"}
        run.return_value = subprocess.CompletedProcess([], 2, "", "connection timed out PRIVATE_DETAIL")
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            self.assertIs(live.scoped_pg_connectivity(pathlib.Path("/opt/imboy/runtime/postgresql/bin/psql"),
                                                      root, root, pg, "a" * 48, "b" * 48), False)
            self.assertEqual(run.call_count, 1)
            value = (root / "live-readyz-diagnostic.private.json").read_text()
            self.assertNotIn("PRIVATE", value)
            self.assertEqual(diag.validate_diag(json.loads(value)), {"stage": "LIVE_SCOPED_PG_REFUSED",
                                                                    "role": "imboy", "signal": "host_tcp_timed_out"})


if __name__ == "__main__":
    unittest.main()
