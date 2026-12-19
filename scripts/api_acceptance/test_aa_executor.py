from http.server import BaseHTTPRequestHandler, HTTPServer
import io
import json
from pathlib import Path
import tempfile
from threading import Thread
import unittest
from unittest.mock import Mock

from aa_executor import Context, Executor, check_assertion, load_binary_fixtures


class BinaryFixtures(unittest.TestCase):
    def test_load_upload_body_and_reject_shadowing(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "photo.jpg"
            path.write_bytes(b"\xff\xd8\x00\xff")
            spec = json.dumps({"photo": str(path)})
            seeds = {}
            load_binary_fixtures(spec, seeds)
            self.assertEqual(seeds, {"photo": b"\xff\xd8\x00\xff"})
            with self.assertRaisesRegex(ValueError, "duplicate"):
                load_binary_fixtures(spec, seeds)

    def test_empty_binary_fixture_fails(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "empty"
            path.touch()
            with self.assertRaisesRegex(ValueError, "empty"):
                load_binary_fixtures(json.dumps({"photo": str(path)}), {})


class StrictAssertions(unittest.TestCase):
    def test_redirect_is_observed_without_following(self):
        visited = []

        class Handler(BaseHTTPRequestHandler):
            def do_GET(self):
                visited.append(self.path)
                if self.path == "/download":
                    self.send_response(302)
                    self.send_header("Location", "/object")
                else:
                    self.send_response(200)
                self.end_headers()

            def log_message(self, *args):
                pass

        with HTTPServer(("127.0.0.1", 0), Handler) as server:
            thread = Thread(target=server.serve_forever, args=(0.02,))
            thread.start()
            try:
                url = f"http://127.0.0.1:{server.server_port}/download"
                response = Executor.__new__(Executor)._http("GET", url, {}, None)
            finally:
                server.shutdown()
                thread.join()
        self.assertEqual(visited, ["/download"])
        self.assertEqual(response[0], 302)
        self.assertEqual(response[1]["Location"], "/object")

    def test_business_code_cannot_override_missing_data(self):
        runner = Executor.__new__(Executor)
        runner.state = {"done": [], "results": {}}
        runner.routes = {"POST /item": {}}
        runner.ctx = Context()
        runner.record_result = Mock()
        runner.do_attempt = Mock(return_value=dict(
            status=200, body={"code": 0, "id": 9}, text="", headers={}, dur=1))
        outcome = runner.run_case(dict(
            case_id="create", method="POST", path="/item", applicability="applicable",
            depends_on="", param_sources="item=$resp.id", expected_business="0",
            assertions="status=200|json:code=0|json:payload=__exists__"))
        self.assertEqual(outcome, "ASSERT_FAIL")
        runner.do_attempt.assert_called_once()
        self.assertNotIn("item", runner.ctx.vars)

    def test_download_digest_is_mandatory_when_declared(self):
        runner = Executor.__new__(Executor)
        runner.state = {"done": [], "results": {}}
        runner.routes = {"GET /play": {}}
        runner.ctx = Context()
        runner.record_result = Mock()
        runner.do_attempt = Mock(return_value=dict(
            status=200, body=None, text="", headers={}, dur=1, resp_sha256="a" * 64))
        for expected, outcome in [("b" * 64, "ASSERT_FAIL"), ("a" * 64, "PASS")]:
            self.assertEqual(runner.run_case(dict(
                case_id=expected, method="GET", path="/play", applicability="applicable",
                depends_on="", param_sources="", expected_business="",
                assertions="status=200|sha256=" + expected)), outcome)

    def test_native_fixture_signature(self):
        import base64
        import hmac
        from aa_auth import AuthManager
        from aa_sanitize import sanitize_headers

        creds = Mock()
        creds.get.return_value = "t" * 32
        auth = AuthManager("http://127.0.0.1", creds)
        auth.tokens = {"u1": {"did": "test-device", "token": "test-token"}}
        headers = {}
        auth.apply_human("u1", headers)
        raw = b"test-device|4.9.9|ios|pub.imboy"
        signature = base64.b64encode(hmac.digest(b"t" * 32, raw, "sha256")).decode()
        self.assertEqual(headers["sign"], signature)
        self.assertEqual(headers["method"], "sha256")
        self.assertNotIn("short", str(sanitize_headers({"Sign": "short"}, {})))
        creds.get.return_value = None
        unsigned = {}
        auth.apply_human("u1", unsigned)
        self.assertNotIn("sign", unsigned)

    def test_human_idempotency_key(self):
        from aa_auth import AuthManager
        auth = AuthManager.__new__(AuthManager)
        auth.apply_human = Mock()
        for key in ("record-1", None):
            headers = {}
            auth.apply(dict(fixture_ref="human:u1", idem_key=key),
                       "POST", "/api/v1/talk-records", headers, {})
            self.assertEqual(headers, {"idempotency-key": key} if key else {})

    def test_query_preserves_escapes_and_encodes_literals_and_variables(self):
        self.assertEqual(Context().render("q=研发 组%2B&page=1", query=True),
                         "q=%E7%A0%94%E5%8F%91%20%E7%BB%84%2B&page=1")
        ctx = Context({"value": "a+b/c=& #中文"})
        self.assertEqual(ctx.render("v={{value}}&fixed=%2B", query=True),
                         "v=a%2Bb%2Fc%3D%26%20%23%E4%B8%AD%E6%96%87&fixed=%2B")
        self.assertEqual(ctx.render("{{value}}"), "a+b/c=& #中文")

    def test_idle_mcp_stream_requires_complete_heartbeat(self):
        from aa_executor import first_sse_data
        self.assertEqual(first_sse_data(io.BytesIO(b": heartbeat\n\n"), mcp=True), b": heartbeat")
        for incomplete in (b": heartbeat\n", b": unrelated\n\n"):
            with self.assertRaises(ValueError):
                first_sse_data(io.BytesIO(incomplete), mcp=True)

    def test_sse_requires_complete_data_frame(self):
        from aa_executor import first_sse_data
        stream = io.BytesIO(b": heartbeat\n\nevent: update\r\ndata: a\r\ndata: b\r\n\r\ndata: c\n\n")
        self.assertEqual(first_sse_data(stream), b"a\nb")
        for incomplete in (b": heartbeat\n\n", b"data: incomplete\n", b"data: " + b"x"*65536):
            with self.assertRaises(ValueError):
                first_sse_data(io.BytesIO(incomplete))

    def test_concurrent_event_and_cancel_receipts(self):
        import json
        import tempfile
        import threading
        from concurrent.futures import ThreadPoolExecutor
        from pathlib import Path

        with tempfile.TemporaryDirectory() as directory:
            runner = Executor.__new__(Executor)
            runner.state_path = Path(directory) / "state.json"
            runner.receipt_lock = threading.RLock()
            runner.results_fp = io.StringIO()
            runner.run_id, runner.sha, runner.round = "case", "abc", 1
            runner.alias_abv = {}
            runner.state = {"done": [], "results": {}, "pending_write": "cancel"}
            with ThreadPoolExecutor(2) as pool:
                list(pool.map(lambda cid: runner.record_result(cid, "PASS", "", 1, 1),
                              ("event", "cancel")))
            state = json.loads(runner.state_path.read_text())
            self.assertCountEqual(state["done"], ["event", "cancel"])
            self.assertNotIn("pending_write", state)
            self.assertEqual(len(runner.results_fp.getvalue().splitlines()), 2)

    def test_decimal_string_id(self):
        for value in (None, 1, True, "0", "01", "-1", "１", "9223372036854775808", "42"):
            ok, _ = check_assertion("json:id=__decimal_id__", 200, {"id": value}, {}, "")
            self.assertEqual(ok, value == "42")

    def test_positive_ids_and_redacted_mismatch(self):
        for value in (None, 0, True, -1, "42", 42):
            ok, _ = check_assertion("json:id=__positive_id__", 200, {"id": value}, {}, "")
            self.assertEqual(ok, value == 42)
        ok, msg = check_assertion("json:payload.code=INV123", 200,
                                  {"payload": {"code": "INV456"}}, {}, "")
        self.assertFalse(ok)
        self.assertNotIn("INV", msg)

    def test_binary_upload_preserves_bytes_and_signed_mime(self):
        import hashlib
        runner = Executor.__new__(Executor)
        runner.ctx = Context()
        runner.auth_mod = None
        runner.base_url = "http://127.0.0.1"
        runner.run_id, runner.round, runner.sha = "local", 1, "test"
        runner.state = {}
        runner._save_state = Mock()
        runner.log_request = Mock()
        runner._http = Mock(return_value=(200, {}, "", None, b""))
        case = dict(case_id="part", method="PUT", path="/s3/upload",
                    scenario="hdr:Content-Type=audio/aac|s3put:http://127.0.0.1/part|bytes:aac")
        self.assertEqual(runner.do_attempt(case)["error"], "PARAM_UNRESOLVED")
        runner._http.assert_not_called()
        data = bytes([0, 255, 1])
        runner.ctx.vars["aac"] = data
        runner.do_attempt(case)
        self.assertEqual(runner._http.call_args.kwargs["raw"], data)
        self.assertEqual(runner.log_request.call_args.args[0]["req_body"],
                         dict(size=3, type="audio/aac", sha256=hashlib.sha256(data).hexdigest()))

        runner._http.return_value = (200, {"Content-Type": "audio/aac"}, "lossy", None, data)
        result = runner.do_attempt(dict(case_id="play", method="GET", path="/play", scenario=""))
        digest = hashlib.sha256(data).hexdigest()
        self.assertEqual(result["resp_sha256"], digest)
        self.assertEqual(runner.log_request.call_args.args[0]["resp_text"],
                         dict(size=3, type="audio/aac", sha256=digest))

    def test_boolean_and_null_require_json_types(self):
        for token, value in [("true", True), ("false", False), ("null", None)]:
            for body, expected in [({"x": value}, True), ({"x": token}, False), ({}, False)]:
                ok, _ = check_assertion("json:x=" + token, 200, body, {}, "")
                self.assertEqual(ok, expected)

    def test_sources(self):
        ctx = Context()
        ctx.apply_param_sources("x=$resp.id; y=$resp.id|z=$status", {"id": 7}, {}, 201)
        self.assertEqual(ctx.vars, dict(x=7, y=7, z=201))

    def test_internal_field_presence(self):
        for body, expected in [({"id": 2}, True), ({}, False)]:
            result, _ = check_assertion("json:id__exists__", 200, body, {}, "")
            self.assertEqual(result, expected)

    def test_unresolved_variables_block_before_http(self):
        runner = Executor.__new__(Executor)
        runner.ctx = Context()
        for path, spec in [("/{{id}}", ""), ("/", "query:id={{id}}"), ("/", "hdr:X={{id}}")]:
            result = runner.do_attempt(dict(method="GET", path=path, scenario=spec))
            self.assertEqual(result["error"], "PARAM_UNRESOLVED")

    def test_route_shape_preserves_method_and_literals(self):
        from aa_executor import route_shape
        self.assertEqual(route_shape("GET /item/<source>"), route_shape("GET /item/<id>"))
        self.assertNotEqual(route_shape("POST /item/<id>"), route_shape("GET /item/<id>"))
        self.assertNotEqual(route_shape("GET /item/list"), route_shape("GET /item/<id>"))

    def test_catalog_list_bounds(self):
        for spec, items, ok in [
            ("items __len>=7__", [1] * 7, True), ("items __len>=7__", [1] * 6, False),
            ("items=__len>=1__", [], False), ("items=__len=0__", [], True),
            ("items=__len=0__", None, False),
        ]:
            self.assertEqual(check_assertion("json:" + spec, 200, {"items": items}, {}, "")[0], ok)

    def test_no_selection_or_cycle(self):
        from aa_executor import topo_sort
        runner = Executor.__new__(Executor)
        runner.cases = [{"case_id": "a"}]
        for selection in ([], ["b"]):
            with self.assertRaises(ValueError):
                runner.run_all(selection)
        with self.assertRaises(ValueError):
            topo_sort([dict(case_id="a", depends_on="a")])

    def test_unknown_write_does_not_replay(self):
        import tempfile
        from pathlib import Path
        from aa_executor import CATALOG_COLUMNS

        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            catalog = root / "cases.tsv"
            routes = root / "routes.json"
            catalog.write_text("\t".join(CATALOG_COLUMNS) + "\n" +
                               "c\tx\tPOST\t/item\t{}\topen\t\t\t200\t0\tstatus=200\t\tapplicable\n")
            routes.write_text('{"routes":[{"key":"POST /item"}]}')

            def runner(sha):
                ex = Executor("http://127.0.0.1", root, "test", 1, sha, catalog, routes)
                self.addCleanup(ex.requests_fp.close)
                self.addCleanup(ex.results_fp.close)
                ex._http = Mock(return_value=(0, {}, "", "NO_RESPONSE timeout", b""))
                return ex

            first = runner("abc")
            self.assertEqual(first.run_all(), {"NO_RESPONSE": 1})
            first._http.assert_called_once()
            retry = runner("abc")
            self.assertEqual(retry.run_all(), {"NO_RESPONSE": 1})
            retry._http.assert_not_called()
            self.assertEqual(retry.state["unknown_writes"], ["c"])
            with self.assertRaises(ValueError):
                runner("def")
            retry.state["pending_write"] = "c"
            retry._save_state()
            with self.assertRaises(ValueError):
                runner("abc")
