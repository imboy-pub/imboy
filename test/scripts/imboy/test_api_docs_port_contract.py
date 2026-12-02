"""P2-04 API Docs (Swagger UI) port contract.

Contracts (docker-compose.yml `api_docs` + root .env.example + Makefile):
  * default published port 8081, bound to loopback only;
  * separate from the development Nginx listener (default 8080) -- no conflict;
  * API_DOCS_PORT override takes effect;
  * the `docs` profile is never implicitly enabled by the prod base stack.
"""

import re
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from compose_test_support import ROOT, make_env_file, render  # noqa: E402

DEFAULT_DOCS_PORT = "8081"
DEFAULT_NGINX_PORT = "8080"


class ApiDocsPortContractTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="imboy-api-docs-port-")
        cls.dev_env = make_env_file(cls.tmp.name, ".env.example")
        cls.deploy_env = make_env_file(cls.tmp.name, "deploy/.env.example")

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def doc_ports(self, model):
        return model["services"]["api_docs"].get("ports", [])

    def test_default_port_is_loopback_8081(self):
        model = render("dev", "docs", env_file=self.dev_env)
        ports = self.doc_ports(model)
        self.assertEqual(len(ports), 1, ports)
        port = ports[0]
        self.assertEqual((port.get("host_ip"), port.get("published"), port.get("target")),
                         ("127.0.0.1", DEFAULT_DOCS_PORT, 8080), ports)

    def test_custom_api_docs_port_override(self):
        model = render("dev", "docs", env_file=self.dev_env, extra_env={"API_DOCS_PORT": "18081"})
        ports = self.doc_ports(model)
        self.assertEqual(ports[0].get("published"), "18081", ports)
        self.assertEqual(ports[0].get("host_ip"), "127.0.0.1", ports)

    def test_no_conflict_with_dev_nginx_8080(self):
        model = render("dev", "gateway", "docs", env_file=self.dev_env)
        nginx_ports = {p.get("published") for p in model["services"]["imboy_nginx"].get("ports", [])}
        docs_ports = {p.get("published") for p in self.doc_ports(model)}
        self.assertIn(DEFAULT_NGINX_PORT, nginx_ports, nginx_ports)
        self.assertNotIn(DEFAULT_NGINX_PORT, docs_ports, docs_ports)
        self.assertEqual(nginx_ports & docs_ports, set(), "gateway and api_docs must not share a host port")

    def test_env_example_documents_default_8081(self):
        text = (ROOT / ".env.example").read_text()
        self.assertRegex(text, rf"(?m)^API_DOCS_PORT={DEFAULT_DOCS_PORT}$")
        self.assertIn("kept separate from the development Nginx listener", text)

    def test_prod_base_does_not_enable_docs_profile(self):
        model = render("prod", env_file=self.deploy_env)
        self.assertNotIn("api_docs", model["services"])
        # And even prod + docs explicitly enabled stays loopback (defense in depth).
        model = render("prod", "docs", env_file=self.deploy_env)
        for port in self.doc_ports(model):
            self.assertEqual(port.get("host_ip"), "127.0.0.1", self.doc_ports(model))


if __name__ == "__main__":
    unittest.main(verbosity=2)
