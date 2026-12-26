import unittest

from aa_sanitize import sanitize_headers, sanitize_request, sanitize_tree, sanitize_text, sanitize_url


class FixturePrivacy(unittest.TestCase):
    def test_presigned_url_in_error_text(self):
        url = "http://localhost/object?part=1&X-Amz-%53ignature=fixture-signature"
        aliases = {}
        sanitized_url = sanitize_url(url, aliases)
        raw_message = f'Invalid response for "{url}": retry'
        message = sanitize_text(raw_message, aliases)
        self.assertEqual(f'Invalid response for "{sanitized_url}": retry', message)
        self.assertIn("?part=1", message)
        self.assertNotIn("fixture-signature", message)
        self.assertEqual(
            {"error": message}, sanitize_tree({"error": raw_message}, aliases)
        )

    def test_alipay_authinfo(self):
        data = {"payload": {"authinfo": "app_id=fixture&sign=private-proof"}}
        self.assertNotIn("private-proof", str(sanitize_tree(data, {})))

    def test_oidc_redirects_keep_safe_binding(self):
        aliases = {}
        url = "imboy://oidc/callback?otc=private-proof"
        clean = sanitize_headers({"location": url}, aliases)["location"]
        self.assertNotIn("private-proof", clean)
        self.assertIn(sanitize_request({"otc": "private-proof"}, aliases)["otc"], clean)
        self.assertNotIn("private", sanitize_url("/login?state=private1&nonce=private2", {}))

    def test_channel_qr_proof(self):
        proof = "a" * 32
        url = "/api/v1/channel/qrcode?id=42&tk=" + proof
        self.assertNotIn(proof, sanitize_url(url, {}))
        self.assertNotIn(proof, sanitize_tree({"tk": proof}, {})["tk"])

    def test_relative_playback_url_redacts_ticket(self):
        part = {"url": "/api/v1/talk-records/42/playback/parts/1?ticket=part-proof"}
        clean = sanitize_tree({"parts": [part]}, {})["parts"][0]["url"]
        self.assertNotIn("part-proof", clean)
        self.assertIn("/parts/1?ticket=", clean)

    def test_incoming_webhook_path_is_a_credential(self):
        path = "/api/v1/webhook/channel/local-test-proof?mode=test"
        aliases = {}
        for value in (sanitize_url("http://localhost" + path, aliases),
                      sanitize_tree({"url": path}, aliases)["url"],
                      sanitize_text("POST " + path + " HTTP/1.1", aliases)):
            self.assertNotIn("local-test-proof", value)
            self.assertIn("/webhook/channel/", value)
            self.assertIn("?mode=test", value)

    def test_private_headers(self):
        for key in ("X-CS-Shop-Key", "X-CS-Visit-Token", "Mcp-Session-Id"):
            self.assertNotIn("private-key", str(sanitize_headers({key: "private-key"}, {})))

    def test_login_proofs_are_private(self):
        for key in ("code_verifier", "assertion", "assertion_signature", "stream_key", "upload_key"):
            self.assertNotIn("private-proof", str(sanitize_request({key: "private-proof"}, {})))

    def test_report_omits_private_values(self):
        fields = dict(pwd="sample-pass", mobile="+8610000000001", code="test-only",
                      url="http://localhost/file?X-Amz-Signature=sample-sig")
        clean = str(sanitize_request(fields, {}))
        for value in ("sample-pass", "10000000001", "test-only", "sample-sig"):
            self.assertNotIn(value, clean)
        self.assertEqual(sanitize_tree({"code": 0}), {"code": 0})
        aliases = {}
        response = sanitize_tree({"code": 0, "payload": [{"code": "INV123"}]}, aliases)
        self.assertNotIn("INV123", str(response))
        self.assertEqual(response["payload"][0], sanitize_request({"code": "INV123"}, aliases))
        self.assertEqual(sanitize_tree({"error": {"code": "invalid"}})["error"]["code"], "invalid")
        self.assertNotIn("example", sanitize_url("/?account=example%40test.local", {}))
        self.assertNotIn("sample-key", sanitize_text("ibs_123456789012.sample-key", {}))
