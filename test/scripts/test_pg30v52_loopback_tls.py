"""Offline cfg and fake transport tests only. No sockets, PG or real credentials."""
import asyncio
import hashlib
import json
from pathlib import Path
import ssl
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import Mock, patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "acceptance/delivery/pg30v52"))
import pg30v52_controller as ctrl
import pg30v52_loopback_tls as tls
import pg30v52_rtc_sidecar as rtc
import test_pg30v52_rtc_sidecar as previous

CA_PEM = previous.CA_PEM
NON_CA_PEM = b"""-----BEGIN CERTIFICATE-----
MIIDHTCCAgWgAwIBAgIUf4a6BOZ3dSCgYPeYTrd7lYhNpV8wDQYJKoZIhvcNAQEL
BQAwKDEmMCQGA1UEAwwdSU1Cb3kgUEczMCBwZzMwdjUyLXJ0Y293bmVyMDEwHhcN
MjYxMjE3MTA0MjA4WhcNMjYxMjE4MTA0MjA4WjAoMSYwJAYDVQQDDB1JTUJveSBQ
RzMwIHBnMzB2NTItcnRjb3duZXIwMTCCASIwDQYJKoZIhvcNAQEBBQADggEPADCC
AQoCggEBAK9yx76b5LM53IoSWqrM2TAkupaYDY6WEGqVW6IkrpbMlAj0wHWm7WQ0
CHZlpRdmY+3uYTgm2HAQTE9kQ70oACD6dTcM7v1mUZX4kjoRWi8XWd3kLb9cVJyc
9hjfWiv5EnxigZIF6CrTnVbRGq8lAN0yHEYQZObXgPsjADRgQ8OTQIL5TTdmruVM
2J22OOmu+XNVk+w90jgmq7MzwdyOeyKD+sYvf/vqSLWtSEj5wCRIoS/vZmCGy+ZW
k7117tKXCLZPPLDeKNde13zI6YxfszHTf+fVgDwjPW1SOhvOwVFiT2/RSJ2CL+gL
OSF1eQzEYqN/uP7XuN4VZsz5aoKRsgUCAwEAAaM/MD0wHQYDVR0OBBYEFIdU60U+
N20bFegbVG7ELw3TiU4oMAwGA1UdEwEB/wQCMAAwDgYDVR0PAQH/BAQDAgeAMA0G
CSqGSIb3DQEBCwUAA4IBAQBGhcWywnkyo0L6j1Dxp37sM8NEb4n2fbb4cb5JaIAQ
QbDwvy8zmUuVNXQdTwcK7F85v2S84atH4upHHdfOK+7qQkvKjM5PSWV8H9nJ7d+m
CeT+Cw3+lJoOjBBxdMYgZO+r+4uZDo7+wf2lQRM+nAyYJ0RYwWGVy23Ntfg7YWVM
O7xp7i/OvEp5bm2zGwmGFhxTslHWKbgbchqMunGVJR829wVT3f/fGRXG8l4rQa5T
Ahi3G+CeqrR37V5MVReLp0sJBuYhhit/2zuXsof23RkLP3lh1jGnh/6nthmhxMNg
ojTF5DWMyt90pXaHNEBL+t2tn0Sh/fTN11lv8t19I4Po
-----END CERTIFICATE-----
"""

HTTPS = "https://127.0.0.1:26822"
WSS = "wss://127.0.0.1:26822/api/v1/ws"
OWNER = "pg30v52-rtcowner01"
READY_NODE = "prod_49d58edec@127.0.0.1"


class TransportTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.dir = Path(temp.name)
        self.ca = self.dir / "only-public-ca.pem"
        self.ca.write_bytes(CA_PEM)
        self.ca.chmod(0o600)
        self.sha = hashlib.sha256(CA_PEM).hexdigest()

    def policy(self):
        return tls.FixtureTLS.load(HTTPS, WSS, self.ca, self.sha, owner=OWNER)

    def cfg(self):
        return SimpleNamespace(
            http_base=HTTPS, ws_url=WSS, node=READY_NODE, pg_port=25822,
            rtc_production_sidecar=self.dir / "sidecar", rtc_release_manifest=self.dir / "manifest",
            rtc_release_manifest_sha256="d" * 64, candidate_tar=self.dir / "archive",
            pg_owner=OWNER, pg_container_id="a" * 64, loopback_tls_ca=self.ca, loopback_tls_ca_sha256=self.sha,
        )

    def test_tls_uses_only_one_pinned_owner_ca_and_verifies_ip_name(self):
        policy = ctrl.safe_endpoints(self.cfg())
        context = policy.context()
        self.assertEqual(context.protocol, ssl.PROTOCOL_TLS_CLIENT)
        self.assertEqual(context.verify_mode, ssl.CERT_REQUIRED)
        self.assertIs(context.check_hostname, True)
        self.assertIs(context.hostname_checks_common_name, False)
        self.assertEqual(context.minimum_version, ssl.TLSVersion.TLSv1_2)
        self.assertEqual(context.cert_store_stats(), {"x509": 1, "crl": 0, "x509_ca": 1})
        self.assertEqual(policy.receipt_field(), {"mode": "https_wss_exact_loopback", "ca_sha256": self.sha})
        self.assertIsNone(policy.ws_kwargs(WSS)["proxy"])
        self.assertEqual(policy.ws_kwargs(WSS)["server_hostname"], "127.0.0.1")
        self.assertNotIn("BEGIN CERTIFICATE", repr(policy))

    def test_follow_only_canonical_matched_tls_pair_not_alias_or_downgrade(self):
        cfg = self.cfg()
        for key, value in (
            ("http_base", "http://127.0.0.1:26822"),
            ("http_base", "https://localhost:26822"),
            ("http_base", "https://127.0.0.2:26822"),
            ("http_base", "https://127.0.0.1:26822/"),
            ("http_base", "https://u@127.0.0.1:26822"),
            ("http_base", "https://[::1]:26822"),
            ("http_base", "https://127.0.0.1:026822"),
            ("http_base", "https://127.0.0.1:26822?wrong"),
            ("ws_url", "ws://127.0.0.1:26822/api/v1/ws"),
            ("ws_url", "wss://127.0.0.1:26821/api/v1/ws"),
            ("ws_url", "wss://127.0.0.1:26822/api/v1/ws?changed"),
            ("ws_url", "wss://127.0.0.1:26822/api/v1/ws#changed"),
            ("ws_url", "wss://127.0.0.1:26822/other"),
            ("pg_port", 26822), ("node", "pg30qa@127.0.0.1"),
            ("rtc_production_sidecar", None), ("pg_owner", None),
            ("candidate_tar", None), ("loopback_tls_ca", None), ("loopback_tls_ca_sha256", None),
        ):
            with self.subTest(key=key, value=value), self.assertRaises(tls.TLSRefused):
                ctrl.safe_endpoints(SimpleNamespace(**{**vars(cfg), key: value}))
        with self.assertRaisesRegex(tls.TLSRefused, "unreserved"):
            tls.exact_tls_pair("https://127.0.0.1:9801", "wss://127.0.0.1:9801/api/v1/ws")
        plain = SimpleNamespace(http_base="http://127.0.0.1:26822",
                                ws_url="ws://127.0.0.1:26822/api/v1/ws",
                                pg_port=25822, node="pg30qa@127.0.0.1")
        self.assertIsNone(ctrl.safe_endpoints(plain))

    def test_bad_ca_hash_symlink_permissions_multiple_certs_or_non_ca_fail_before_connection(self):
        with self.assertRaisesRegex(tls.TLSRefused, "digest_mismatch"):
            tls.FixtureTLS.load(HTTPS, WSS, self.ca, "f" * 64, owner=OWNER)
        link = self.dir / "link.pem"
        link.symlink_to(self.ca)
        with self.assertRaisesRegex(tls.TLSRefused, "unreadable"):
            tls.FixtureTLS.load(HTTPS, WSS, link, self.sha, owner=OWNER)
        self.ca.chmod(0o622)
        with self.assertRaisesRegex(tls.TLSRefused, "owner_regular"):
            self.policy()
        self.ca.chmod(0o600)
        with self.assertRaisesRegex(tls.TLSRefused, "owner_scope_mismatch"):
            tls.FixtureTLS.load(HTTPS, WSS, self.ca, self.sha, owner="pg30v52-different")
        self.ca.write_bytes(CA_PEM + CA_PEM)
        with self.assertRaisesRegex(tls.TLSRefused, "one_public"):
            tls.FixtureTLS.load(HTTPS, WSS, self.ca, hashlib.sha256(CA_PEM * 2).hexdigest(), owner=OWNER)
        self.ca.write_bytes(NON_CA_PEM)
        with self.assertRaisesRegex(tls.TLSRefused, "certificate_required"):
            tls.FixtureTLS.load(HTTPS, WSS, self.ca, hashlib.sha256(NON_CA_PEM).hexdigest(), owner=OWNER)

    def test_exact_ip_san_is_not_dns_cn_or_other_loopback(self):
        for bad in (
            {},
            {"subjectAltName": None},
            {"subjectAltName": [("DNS", "api.signup409c.invalid")]},
            {"subjectAltName": [("DNS", "127.0.0.1")]},
            {"subject": ((("commonName", "127.0.0.1"),),)},
            {"subjectAltName": [("IP Address", "127.0.0.2")]},
        ):
            with self.subTest(bad=bad), self.assertRaisesRegex(tls.TLSRefused, "ipv4_san"):
                tls.require_ip_san(SimpleNamespace(getpeercert=lambda: bad))
        tls.require_ip_san(SimpleNamespace(getpeercert=lambda: {"subjectAltName": [("IP Address", "127.0.0.1")]}))

    def connection(self, status=200, data=b'{"status":"ok"}', ip_san=True):
        conn = Mock()
        conn.sock.getpeercert.return_value = {
            "subjectAltName": [("IP Address", "127.0.0.1")] if ip_san else [("DNS", "127.0.0.1")]
        }
        conn.getresponse.return_value = Mock(status=status, read=Mock(return_value=data))
        return conn

    def test_https_readyz_and_signed_offline_never_use_unverified_http(self):
        policy = self.policy()
        conn = self.connection(data=json.dumps({"status": "ok", "node": READY_NODE}).encode())
        with (patch.object(tls.http.client, "HTTPSConnection", return_value=conn) as https,
              patch.object(ctrl.http.client, "HTTPConnection", side_effect=AssertionError("downgrade"))):
            self.assertTrue(ctrl.wait_http_readyz(HTTPS, READY_NODE, .01, fixture_tls=policy))
            https.assert_called_once()
            self.assertEqual(https.call_args.args, ("127.0.0.1", 26822))
            self.assertEqual(conn.method_calls[0], unittest.mock.call.connect())
            conn.request.assert_called_once_with("GET", "/readyz")
        conn.reset_mock()
        with (patch.object(tls.http.client, "HTTPSConnection", return_value=conn),
              patch.object(ctrl.http.client, "HTTPConnection", side_effect=AssertionError("downgrade")),
              patch.object(ctrl, "fixture_headers", return_value={"test": "model-only"}) as headers):
            status, _, _ = ctrl.http_json(HTTPS, "GET", "/api/v1/msg/offline?did=model-did&c2c_cursor=wal:start",
                                         "model-unused", "model-did", fixture_tls=policy)
            self.assertEqual(status, 200)
            headers.assert_called_once()
            self.assertEqual(conn.method_calls[0], unittest.mock.call.connect())

    def test_peer_failure_or_changed_origin_cannot_send_signed_headers(self):
        policy = self.policy()
        conn = self.connection(ip_san=False)
        path = "/api/v1/msg/offline?did=model-did"
        with (patch.object(tls.http.client, "HTTPSConnection", return_value=conn) as https,
              patch.object(ctrl.http.client, "HTTPConnection", side_effect=AssertionError("downgrade")),
              patch.object(ctrl, "fixture_headers") as headers):
            with self.assertRaisesRegex(tls.TLSRefused, "ipv4_san"):
                ctrl.http_json(HTTPS, "GET", path, "unused", "model-did", fixture_tls=policy)
            headers.assert_not_called()
            conn.request.assert_not_called()
            https.assert_called_once()
        conn = self.connection()
        conn.connect.side_effect = ssl.SSLCertVerificationError("model TLS certificate refused")
        with (patch.object(tls.http.client, "HTTPSConnection", return_value=conn) as https,
              patch.object(ctrl.http.client, "HTTPConnection", side_effect=AssertionError("downgrade")),
              patch.object(ctrl, "fixture_headers") as headers):
            with self.assertRaisesRegex(tls.TLSRefused, "peer_verification"):
                ctrl.http_json(HTTPS, "GET", path, "unused", "model-did", fixture_tls=policy)
            with self.assertRaisesRegex(tls.TLSRefused, "wrong_bound_http_origin"):
                ctrl.http_json("https://127.0.0.1:26821", "GET", path, "unused", "model-did", fixture_tls=policy)
            headers.assert_not_called()
            https.assert_called_once()
            conn.request.assert_not_called()

    def test_https_redirect_or_wrong_route_refused_without_following_or_reading_body(self):
        policy = self.policy()
        conn = self.connection(status=302)
        with (patch.object(tls.http.client, "HTTPSConnection", return_value=conn) as https,
              patch.object(ctrl.http.client, "HTTPConnection", side_effect=AssertionError("downgrade"))):
            self.assertFalse(ctrl.wait_http_readyz(HTTPS, READY_NODE, .01, fixture_tls=policy))
            https.assert_called_once()
            conn.getresponse.return_value.read.assert_not_called()
        with (patch.object(tls.http.client, "HTTPSConnection", return_value=conn) as https,
              patch.object(ctrl.http.client, "HTTPConnection", side_effect=AssertionError("downgrade")),
              patch.object(ctrl, "fixture_headers", return_value={}) as headers):
            with self.assertRaisesRegex(tls.TLSRefused, "redirect_refused"):
                ctrl.http_json(HTTPS, "POST", "/api/v1/msg/offline_ack", "model", "model-did",
                               {}, fixture_tls=policy)
            for bad in ("https://other.invalid/x", "//127.0.0.1/x", "/api/v1/passport/login",
                        "/api/v1/msg/offline#fragment", "/api/v1/msg/offline?x=\r\n"):
                with self.subTest(bad=bad), self.assertRaises(tls.TLSRefused):
                    ctrl.http_json(HTTPS, "GET", bad, "model", "model-did", fixture_tls=policy)
            headers.assert_called_once()
            https.assert_called_once()

    def test_wss_uses_no_proxy_or_redirect_and_cannot_fall_back_to_ws(self):
        policy = self.policy()
        calls = []
        peer = SimpleNamespace(getpeercert=lambda: {"subjectAltName": [("IP Address", "127.0.0.1")]})
        sock = SimpleNamespace(transport=SimpleNamespace(get_extra_info=lambda _: peer))

        class ModelConnector:
            def __init__(inner, url, **kwargs):
                calls.append((url, kwargs, inner.process_redirect))
            def __await__(inner):
                async def establish():
                    return sock
                return establish().__await__()

        with patch.dict(sys.modules, {"websockets.asyncio.client": SimpleNamespace(connect=ModelConnector)}):
            self.assertIs(asyncio.run(ctrl.connect_fixture_ws(WSS, fixture_tls=policy)), sock)
            for bad in ("ws://127.0.0.1:26822/api/v1/ws", "wss://127.0.0.1:26823/api/v1/ws"):
                with self.subTest(bad=bad), self.assertRaisesRegex(tls.TLSRefused, "wrong_bound_ws"):
                    asyncio.run(ctrl.connect_fixture_ws(bad, fixture_tls=policy))
        self.assertEqual(len(calls), 1)
        url, opts, process_redirect = calls[0]
        self.assertEqual(url, WSS)
        self.assertEqual(opts["server_hostname"], "127.0.0.1")
        self.assertIsNone(opts["proxy"])
        self.assertEqual(opts["ssl"].verify_mode, ssl.CERT_REQUIRED)
        redirect = ValueError("model redirect")
        self.assertIs(process_redirect(redirect), redirect)

    def test_old_direct_loopback_ws_still_works_without_tls_while_never_proxying_or_redirecting(self):
        calls = []

        class ModelConnector:
            def __init__(inner, url, **kwargs):
                calls.append((url, kwargs, inner.process_redirect))
            def __await__(inner):
                async def establish():
                    return "model-plain"
                return establish().__await__()

        with patch.dict(sys.modules, {"websockets.asyncio.client": SimpleNamespace(connect=ModelConnector)}):
            plain = "ws://127.0.0.1:26822/api/v1/ws"
            self.assertEqual(asyncio.run(ctrl.connect_fixture_ws(plain)), "model-plain")
            with self.assertRaisesRegex(RuntimeError, "requires unreserved IPv4 loopback"):
                asyncio.run(ctrl.connect_fixture_ws("ws://other.invalid:26822/api/v1/ws"))
            with self.assertRaisesRegex(tls.TLSRefused, "explicit_policy"):
                asyncio.run(ctrl.connect_fixture_ws(WSS))
        self.assertEqual(len(calls), 1)
        _, opts, redirect = calls[0]
        self.assertEqual(opts, {"proxy": None})
        error = ValueError("model redirect")
        self.assertIs(redirect(error), error)

    def test_standalone_plain_reconcile_cannot_relabel_secure_run(self):
        cfg = SimpleNamespace(http_base="http://127.0.0.1:26822",
                              ws_url="ws://127.0.0.1:26822/api/v1/ws", node="pg30qa@127.0.0.1",
                              pg_host="127.0.0.1", pg_port=25822, run_dir=self.dir)
        (self.dir / "plan.json").write_text("{}")
        (self.dir / "meta.json").write_text(json.dumps({"tls_transport": self.policy().receipt_field()}))
        with (patch.object(ctrl, "make_cfg", return_value=cfg),
              patch.object(ctrl, "reconcile_postgres", side_effect=AssertionError("PG runtime")) as project):
            with self.assertRaisesRegex(tls.TLSRefused, "original_bound_reconciliation"):
                ctrl.cmd_reconcile(SimpleNamespace(run_dir=self.dir))
            project.assert_not_called()
        self.assertFalse((self.dir / "reconcile-rerun.json").exists())

    def test_formal_core_cannot_omit_tls_even_if_plain_pair_and_named_lineage_match(self):
        replacements = {
            "loopback_tls_ca": None, "loopback_tls_ca_sha256": None,
            "http_base": "http://127.0.0.1:26822", "ws_url": "ws://127.0.0.1:26822/api/v1/ws",
            "run_dir": self.dir / "core-refused",
        }
        cfg = SimpleNamespace(**{**vars(self.cfg()), **replacements})
        with (patch.object(ctrl, "load_json", side_effect=AssertionError("must not read credentials")) as tokens,
              patch.object(ctrl, "fixture_signing_key", side_effect=AssertionError("must not read signing key")),
              patch.object(ctrl, "wait_http_readyz", side_effect=AssertionError("must not connect")),
              patch.object(ctrl, "find_pg_target", side_effect=AssertionError("must not inspect PG")),
              patch.object(ctrl, "WSClient", side_effect=AssertionError("must not create WS"))):
            for profile in ("short_rehearsal", "long_default"):
                with self.subTest(profile=profile), self.assertRaisesRegex(tls.TLSRefused, "strict_tls"):
                    asyncio.run(ctrl.run_controller(cfg, {"profile": profile}))
            tokens.assert_not_called()
        self.assertFalse(cfg.run_dir.exists())

    def test_reserved_prod_prefix_or_explicit_rendezvous_never_uses_plain_legacy(self):
        plain = {
            "http_base": "http://127.0.0.1:26822", "ws_url": "ws://127.0.0.1:26822/api/v1/ws",
            "pg_port": 25822,
        }
        for node, flags in (
            (READY_NODE, {}), ("prod-test123@127.0.0.1", {}),
            ("PROD_EXAMPLE@127.0.0.1", {}), ("pg30qa@127.0.0.1", {"rtc_production_sidecar": self.dir}),
        ):
            with self.subTest(node=node), self.assertRaisesRegex(tls.TLSRefused, "strict_tls"):
                ctrl.safe_endpoints(SimpleNamespace(node=node, **plain, **flags))
        for node in ("pg30qa@127.0.0.1", "a5reky@127.0.0.1"):
            self.assertIsNone(ctrl.safe_endpoints(SimpleNamespace(node=node, **plain)))

    def test_formal_rtc_cannot_opt_out_or_partially_supply_ca_before_credentials_or_connection(self):
        f = previous.Fixture("test_private_pair_only")
        f.setUp()
        self.addCleanup(f.doCleanups)
        f.prod_manifest()
        with (patch.object(rtc, "private_fixture", side_effect=AssertionError("no credentials")) as tokens,
              patch.object(rtc, "wait_http_readyz", side_effect=AssertionError("no HTTP")) as http,
              patch.object(rtc, "Peer", side_effect=AssertionError("no WS")) as peer):
            for missing in ({"loopback_tls_ca": None}, {"loopback_tls_ca_sha256": None},
                            {"loopback_tls_ca": None, "loopback_tls_ca_sha256": None}):
                for profile in ("short_rehearsal", "long_default"):
                    cfg = SimpleNamespace(**{**vars(f.cfg), **missing, "profile": profile})
                    with self.subTest(missing=missing, profile=profile), self.assertRaisesRegex(rtc.Invalid, "strict_tls"):
                        asyncio.run(rtc.run(cfg))
            tokens.assert_not_called()
            http.assert_not_called()
            peer.assert_not_called()
        self.assertFalse(f.cfg.out_dir.exists())

    def test_legacy_plain_prod_metadata_remains_readable_but_not_a_runtime_target(self):
        f = previous.Fixture("test_private_pair_only")
        f.setUp()
        self.addCleanup(f.doCleanups)
        f.prod_manifest()
        cfg = f.cfg
        plain = ctrl.rtc_release_binding(
            cfg.rtc_release_manifest, cfg.rtc_release_manifest_sha256, cfg.candidate_sha256,
            cfg.run_id, cfg.profile, cfg.node, "http://127.0.0.1:26822", "ws://127.0.0.1:26822/api/v1/ws",
            OWNER, cfg.pg_container_id)
        self.assertNotIn("tls_transport", plain)
        cfg.loopback_tls_ca = cfg.loopback_tls_ca_sha256 = None
        with self.assertRaisesRegex(rtc.Invalid, "strict_tls"):
            rtc.validate_target(cfg)

    def test_sidecar_exact_same_manifest_transport_and_recovery_ca_are_required(self):
        f = previous.Fixture("test_private_pair_only")
        f.setUp()
        self.addCleanup(f.doCleanups)
        f.prod_manifest()
        f.cfg.pg_owner = OWNER
        f.cfg.loopback_tls_ca, f.cfg.loopback_tls_ca_sha256 = self.ca, self.sha
        scoped = rtc.validate_target(f.cfg)
        other_core = ctrl.rtc_release_binding(
            f.cfg.rtc_release_manifest, f.cfg.rtc_release_manifest_sha256, f.cfg.candidate_sha256,
            f.cfg.run_id, f.cfg.profile, f.cfg.node, HTTPS, WSS, OWNER, f.cfg.pg_container_id,
            fixture_tls=self.policy())
        self.assertEqual(other_core, scoped)
        self.assertEqual(scoped["tls_transport"]["ca_sha256"], self.sha)
        f.cfg.ws_url = WSS
        f.ledger()
        pending = f.pending(scoped)
        pending["waiting_mono"] = f.t0 - 32
        f.rows[1].update(rtc_binding=pending, owner=OWNER, live_source_head=scoped["source_head"],
                         candidate=scoped["candidate"])
        f.core = rtc.Core(f.cfg, f.t0 - 32, pending)
        f.core.ready_to_schedule = True
        f.cfg.run_dir.chmod(0o700)
        f.write_rows()
        f.core.path.chmod(0o600)
        with self.assertRaisesRegex(rtc.Invalid, "recovery_tls_binding"):
            f.core.poll()
        f.rows[-2]["tls_transport"] = scoped["tls_transport"]
        f.core = rtc.Core(f.cfg, f.t0 - 32, pending)
        f.core.ready_to_schedule = True
        f.write_rows()
        f.core.path.chmod(0o600)
        meta = f.cfg.run_dir / "meta.json"
        meta.write_text(json.dumps({**rtc.load_json(meta), "http_base": HTTPS,
                                    "candidate": scoped["candidate"], "tls_transport": scoped["tls_transport"]}))
        receipt = f.cfg.run_dir / "receipt.json"
        receipt.write_text(json.dumps({**rtc.load_json(receipt), "candidate": scoped["candidate"]}))
        with self.assertRaisesRegex(rtc.Invalid, "tls_receipt_mismatch"):
            f.core.finish(f.spans)
        receipt.write_text(json.dumps({**rtc.load_json(receipt), "tls_transport": scoped["tls_transport"]}))
        self.assertEqual(f.core.finish(f.spans)["pg_ready_mono"], f.t0 + 96)


if __name__ == "__main__":
    unittest.main()
