import unittest

from aa_sanitize import sanitize_request, sanitize_tree, sanitize_text, sanitize_url


class FixturePrivacy(unittest.TestCase):
    def test_report_omits_private_values(self):
        fields = dict(pwd="sample-pass", mobile="+8610000000001", code="test-only",
                      url="http://localhost/file?X-Amz-Signature=sample-sig")
        clean = str(sanitize_request(fields, {}))
        for value in ("sample-pass", "10000000001", "test-only", "sample-sig"):
            self.assertNotIn(value, clean)
        self.assertEqual(sanitize_tree({"code": 0}), {"code": 0})
        self.assertNotIn("example", sanitize_url("/?account=example%40test.local", {}))
        self.assertNotIn("sample-key", sanitize_text("ibs_123456789012.sample-key", {}))
