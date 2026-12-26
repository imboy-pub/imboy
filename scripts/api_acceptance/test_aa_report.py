import unittest

from aa_report import assess, oidc_redirects


class CoverageTest(unittest.TestCase):
    def test_oidc_redirects_require_correlated_exchange(self):
        root = "/api/v1/auth/oidc/"
        dest = "http://127.0.0.1/auth?state=s&nonce=n&code_challenge=c&code_challenge_method=S256"
        start = dict(case_id="a", method="GET", status=302, req_url=root+"authorize",
                     resp_headers={"location": dest})
        cb = dict(start, case_id="b", req_url=root+"callback?code=c&state=s",
                  resp_headers={"location": "imboy://oidc/callback?otc=t"})
        end = dict(case_id="c", method="POST", status=200, req_url=root+"exchange",
                   req_body={"otc":"t"}, resp_text={"code":0,"payload":{"uid":1,"token":"test"}})
        results = {k: {"outcome":"PASS"} for k in "abc"}
        self.assertEqual(oidc_redirects([start, cb, end], results), {"a","b"})
        for rows in ([start, cb], [cb, start, end], [start, cb, dict(end, req_body={"otc":"other"})],
                     [start, dict(cb, req_url=root+"callback?code=c&state=z"), end]):
            self.assertFalse(oidc_redirects(rows, results))

    def test_group_download_requires_matching_followup(self):
        self._check_download_followup("/api/v1/group/file/download", "/api/v1/group/file/download")

    def test_widget_download_requires_matching_followup(self):
        self._check_download_followup(
            "/api/v1/cs/widget/sessions/{{id}}/assets/{{asset}}/content",
            "/api/v1/cs/widget/sessions/123/assets/456/content",
        )

    def _check_download_followup(self, path, request_path):
        url = "http://127.0.0.1:25903/file?X-Amz-Signature=masked"
        op = "GET " + path.replace("{{id}}", "<id>").replace("{{asset}}", "<asset>")
        catalog = {"g": dict(method="GET", path=path, expected_http="302", applicability="applicable"),
                   "d": dict(method="GET", path="/s3/download", applicability="evidence-only",
                             depends_on="g", assertions="sha256=" + "a"*64)}
        grant = dict(case_id="g", status=302, method="GET", req_url=request_path, round=1, sha="x",
                     resp_headers={"location": url})
        get = dict(grant, case_id="d", status=200, req_url=url, operation="GET /s3/download",
                   resp_text={"sha256": "a"*64})
        def covered(rows):
            results = {k: dict(round=1, sha="x", outcome="PASS") for k in catalog}
            return assess(catalog, results, rows, {op}, 1)[1]
        self.assertEqual(covered([grant, get]), {op})
        for rows in ([grant], [get, grant], [grant, dict(get, req_url=url+"2")],
                     [grant, dict(get, resp_text={"sha256": "b"*64})],
                     [dict(grant, req_url=request_path + "/extra"), get]):
            self.assertFalse(covered(rows))

    def test_direct_transfer_needs_prior_grant_and_receipt(self):
        url = "http://127.0.0.1:25903/bucket/part?X-Amz-Signature=masked"
        case = dict(method="PUT", path="/s3/upload", applicability="evidence-only")
        grant = dict(case_id="grant", status=200, method="POST", req_url="/api/v1/grant",
                     sha="s", round=1, resp_text={"code": 0, "payload": {"grant": {"url": url}}})
        put = dict(case_id="put", status=200, method="PUT", req_url=url, round=1, sha="s",
                   req_body={"size": 2, "sha256": "a" * 64}, operation="PUT /s3/upload")
        def outcome(rows):
            results = {k: dict(outcome="PASS", round=1, sha="s") for k in ("grant", "put")}
            catalog = {"put": case, "grant": dict(method="POST", path="/api/v1/grant", applicability="applicable")}
            _, covered, _, _ = assess(catalog, results, rows, set(), 1)
            self.assertFalse(covered)
            return results["put"]["outcome"]
        self.assertEqual(outcome([grant, put]), "PASS")
        raw = dict(grant, req_url="/api/internal/v1/files/presign",
                   resp_text={"session_state": "registered", "put_url": url})
        self.assertEqual(outcome([raw, put]), "PASS")
        for bad in (dict(raw, status=403), dict(raw, method="GET"), dict(raw, req_url="/other"),
                    dict(raw, resp_text={"session_state": "expired", "put_url": url})):
            self.assertEqual(outcome([bad, put]), "INVALID_EVIDENCE")
        for rows in ([put, grant], [grant, dict(put, req_body=None)],
                     [grant, dict(put, req_url="/s3/upload")], [grant, dict(put, req_url=url+"x")]):
            self.assertEqual(outcome(rows), "INVALID_EVIDENCE")

    def test_websocket_requires_verified_upgrade(self):
        from aa_sanitize import sanitize_headers
        from aa_report import verified_upgrade
        key = "dGhlIHNhbXBsZSBub25jZQ=="
        req = {"Sec-WebSocket-Key": key, "Sec-WebSocket-Protocol": "imboy.v2, imboy.auth.private"}
        clean = sanitize_headers(req, {})
        self.assertNotIn("private", str(clean))
        headers = {"Upgrade": "websocket", "Connection": "Upgrade",
                   "Sec-WebSocket-Protocol": "imboy.v2",
                   "Sec-WebSocket-Accept": "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="}
        row = dict(status=101, method="GET", req_url="/api/v1/web/ws",
                   req_headers=clean, resp_headers=headers)
        self.assertTrue(verified_upgrade(row))
        for change in (dict(status=200), dict(req_url="/api/v1/page"), dict(method="POST"),
                       dict(resp_headers=dict(headers, **{"Sec-WebSocket-Accept": "bad"}))):
            self.assertFalse(verified_upgrade(dict(row, **change)))

    def test_unmatched_evidence_rejected(self):
        with self.assertRaises(ValueError):
            assess({}, {}, [], set(), 1)
        with self.assertRaises(ValueError):
            assess({"one": {}}, {"unknown": {}}, [], set(), 1)

    def test_operation_requires_positive_and_all_cases(self):
        op = "GET /api/v1/items/<id>"
        case = dict(method="GET", path="/api/v1/items/{{id}}", applicability="applicable")
        catalog = {"a": case, "b": dict(case, applicability="applicable-negative")}
        results = {k: dict(outcome="PASS", sha="s", round=1) for k in catalog}
        requests = [dict(case_id=k, status=status, sha="s", round=1,
                         method="GET", req_url="/api/v1/items/42")
                    for k, status in zip(catalog, (200, 401))]

        def check(rows):
            return assess(catalog, results, rows, {op}, 1)[1]

        self.assertEqual(check(requests), {op})
        self.assertFalse(check(requests[1:]))
        self.assertFalse(check([dict(requests[0], status=400), requests[1]]))
        self.assertFalse(check([dict(requests[0], req_url="/other"), requests[1]]))
        self.assertFalse(check([dict(requests[0], sha="old"), requests[1]]))
        results["b"]["outcome"] = "ASSERT_FAIL"
        self.assertFalse(check(requests))
        del results["b"]
        self.assertFalse(check(requests))
        self.assertFalse(assess(catalog, results, [], {op}, 1)[2])

    def test_error_envelope_and_mixed_candidate(self):
        op = "GET /api/v1/page"
        case = dict(method="GET", path="/api/v1/page", applicability="applicable")
        record = dict(case_id="a", status=200, sha="s", round=1, method="GET",
                      req_url=case["path"], resp_text={"code": 400})
        result = dict(outcome="PASS", sha="s", round=1)
        self.assertFalse(assess({"a": case}, {"a": result}, [record], {op}, 1)[1])
        rows = [dict(record, resp_text={"code": 0}), dict(record, case_id="b", sha="t")]
        results = {"a": result, "b": dict(result, sha="t")}
        self.assertFalse(assess(dict(a=case, b=case), results, rows, {op}, 1)[1])
