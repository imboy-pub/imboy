import unittest
from unittest.mock import Mock

from aa_auth import AuthManager, Credentials


class WebFixtureTest(unittest.TestCase):
    def setUp(self):
        self.auth = AuthManager("http://127.0.0.1", Credentials())
        self.auth.tokens["u1"] = dict(uid=7, account="fixture", password="test",
                                      token="native", did="native-device")
        self.auth._post_form = Mock(return_value={
            "code": 0, "payload": {"uid": "7", "token": "web"},
        })

    def headers(self, path):
        headers = {}
        self.auth.apply({"fixture_ref": "human:u1"}, "GET", path, headers, None)
        return headers

    def test_distinct_devices(self):
        for _ in range(2):
            headers = self.headers("/api/v1/web/feedback/page")
            self.assertEqual(headers["Authorization"], "Bearer web")
            self.assertEqual(headers["cos"], "web")
        self.auth._post_form.assert_called_once()
        self.assertEqual(self.headers("/api/v1/feedback/page")["Authorization"], "Bearer native")

    def test_reject_wrong_actor(self):
        self.auth.tokens["u1"]["uid"] = 8
        with self.assertRaises(RuntimeError):
            self.headers("/api/v1/web/feedback/page")
        self.assertFalse(self.auth.web_tokens)
