"""P2-02 gateway mutual exclusion contracts (default / TURN / SNI).

Render-only assertions over real `docker compose config`:
  * legal gateway forms own public 80/443 exactly once, 5349 only in the TURN
    variant, and PROXY protocol only on the SNI path;
  * illegal gateway mixes are rejected at render time (shared container_name
    collision) -- this is the A2-D4 double-claim guard for
    prod+prod-turn/prod-sni previews that did not disarm the default gateway;
  * the installer whitelist rejects gateway profiles arriving via .env
    COMPOSE_PROFILES (static contract on deploy/install.sh).
"""

import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from compose_test_support import ROOT, make_env_file, published_ports, render  # noqa: E402

DISARM = {"IMBOY_PROD_DEFAULT_GATEWAY_PROFILE": "prod-default-gateway"}


class GatewayMutualExclusionTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="imboy-gateway-mutex-")
        cls.env_file = make_env_file(cls.tmp.name, "deploy/.env.example")

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def model(self, *profiles, **env):
        return render(*profiles, env_file=self.env_file, extra_env=env)

    def tcp_owners(self, model, port):
        return [name for name, ports in published_ports(model).items() if port in ports]

    def test_legal_forms_own_public_ports_exactly_once(self):
        cases = {
            "default gateway": (["prod"], {}),
            "TURN gateway": (["prod", "prod-turn"], DISARM),
            "SNI gateway": (["prod", "prod-sni"], DISARM),
        }
        for label, (profiles, env) in cases.items():
            with self.subTest(form=label):
                model = self.model(*profiles, **env)
                owners80 = self.tcp_owners(model, "80")
                owners443 = self.tcp_owners(model, "443")
                self.assertEqual(len(owners80), 1, owners80)
                self.assertEqual(len(owners443), 1, owners443)
                # 5349 is TURN-TLS only; never in the default or SNI nginx path.
                owners5349 = [n for n, ports in published_ports(model).items() if "5349" in ports]
                if label == "TURN gateway":
                    self.assertEqual(owners5349, ["prod_imboy_livekit_turn"], owners5349)
                else:
                    self.assertEqual(owners5349, [], owners5349)

    def test_illegal_gateway_mixes_rejected_at_render(self):
        # A2-D4: selecting the default gateway together with a replacement
        # gateway double-claims 80/443 (same container_name imboy_nginx);
        # Compose refuses to render this at config time.
        for profiles in (("prod", "prod-turn"), ("prod", "prod-sni"),
                         ("prod", "prod-turn", "prod-sni"), ("prod-turn", "prod-sni")):
            with self.subTest(mix=profiles):
                result = render(*profiles, env_file=self.env_file, expect_success=False)
                self.assertNotEqual(result.returncode, 0,
                                    f"illegal gateway mix {profiles} must fail config render")

    def test_proxy_protocol_only_on_sni_path(self):
        turn = self.model("prod", "prod-turn", TURN_DOMAIN="turn.test.invalid", **DISARM)
        sni = self.model("prod", "prod-sni", TURN_DOMAIN="turn.test.invalid", **DISARM)
        # TURN path: plain TLS termination, no PROXY protocol anywhere.
        self.assertNotIn("proxy-protocol", turn["services"]["prod_imboy_nginx_turn"]["command"])
        self.assertNotIn("proxy_protocol", turn["services"]["prod_imboy_livekit_turn"]["environment"]["LIVEKIT_CONFIG"])
        # SNI path: nginx started in proxy-protocol mode, trusted realip limited
        # to the haproxy address, and LiveKit trusts only the same /32.
        self.assertEqual(sni["services"]["prod_imboy_nginx_sni"]["command"][-1], "proxy-protocol")
        livekit_config = sni["services"]["prod_imboy_livekit_sni"]["environment"]["LIVEKIT_CONFIG"]
        self.assertIn("proxy_protocol: true", livekit_config)
        haproxy_ip = sni["services"]["prod_imboy_haproxy"]["networks"]["sni_proxy"]["ipv4_address"]
        self.assertRegex(livekit_config,
                         rf"proxy_protocol_trusted_cidrs:\s*- {haproxy_ip}/32")
        realip = sni["configs"]["prod_sni_nginx_realip"]["content"]
        self.assertIn(f"set_real_ip_from {haproxy_ip};", realip)

    def test_installer_whitelist_rejects_gateway_profiles_from_env(self):
        # deploy/install.sh accepts only monitoring / enterprise-direct as extra
        # root-Compose profiles; TURN/SNI selection goes through dedicated flags.
        source = (ROOT / "deploy/install.sh").read_text()
        self.assertRegex(source, r'\|\s*monitoring\|enterprise-direct\|monitoring,enterprise-direct\|enterprise-direct,monitoring\)\s*;;')
        self.assertRegex(source, r'Invalid additional production profiles')


if __name__ == "__main__":
    unittest.main(verbosity=2)
