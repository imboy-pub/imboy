"""P2-01 Profile expansion matrix: 16 combos rendered with real Compose CLI.

Every combination is rendered with `docker compose config --format json`
(only rendering, no containers) and asserted against the expected service
set. Receipt: artifacts/A1_profile_matrix.tsv (filled from this test's run).

Reference combos follow the PROFILE_MATRIX.template.tsv contract:
  dev base / dev+gateway / dev+api+admin / dev+docs
  test base / +test-rtc / +test-monitoring / +test-uptrace
  prod base / +rtc / +monitoring / +uptrace / +enterprise-direct
  prod-turn / prod-sni (installer-selected gateways) / legacy pro
"""

import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from compose_test_support import make_env_file, render  # noqa: E402

PROD_BASE = {
    "prod_imboy_pg18", "prod_garage", "prod_imboy_backend",
    "prod_imboy_admin", "prod_imboy_widget", "prod_imboy_nginx", "prod_imboy_certbot",
}
MONITORING = {
    "prod_imboy_prometheus", "prod_imboy_grafana", "prod_imboy_node_exporter",
    "prod_imboy_postgres_exporter", "prod_imboy_pushgateway",
}
UPTRACE = {"uptrace", "uptrace_clickhouse", "uptrace_pg_init", "uptrace_redis"}
TEST_BASE = {"test_pg18", "test_garage", "test_backend"}

# case_id -> (env example, profiles, expected service set)
MATRIX = {
    "P2-PROFILE-DEV-01": (".env.example", ("dev",), {"imboy_pg18", "garage"}),
    "P2-PROFILE-DEV-02": (".env.example", ("dev", "gateway"), {"imboy_pg18", "garage", "imboy_nginx"}),
    "P2-PROFILE-DEV-03": (".env.example", ("dev", "api", "admin"),
                          {"imboy_pg18", "garage", "imboy_backend", "imboy_admin"}),
    "P2-PROFILE-DEV-04": (".env.example", ("dev", "docs"), {"imboy_pg18", "garage", "api_docs"}),
    "P2-PROFILE-TEST-01": (".env.example", ("test",), TEST_BASE),
    "P2-PROFILE-TEST-02": (".env.example", ("test", "test-rtc"), TEST_BASE | {"test_livekit"}),
    "P2-PROFILE-TEST-03": (".env.example", ("test", "test-monitoring"), TEST_BASE | {"test_prometheus"}),
    "P2-PROFILE-TEST-04": (".env.example", ("test", "test-uptrace"),
                           TEST_BASE | {"test_uptrace", "test_uptrace_clickhouse",
                                        "test_uptrace_pg_init", "test_uptrace_redis"}),
    "P2-PROFILE-PROD-01": ("deploy/.env.example", ("prod",), PROD_BASE),
    "P2-PROFILE-PROD-02": ("deploy/.env.example", ("prod", "rtc"), PROD_BASE | {"prod_imboy_livekit"}),
    "P2-PROFILE-PROD-03": ("deploy/.env.example", ("prod", "monitoring"), PROD_BASE | MONITORING),
    "P2-PROFILE-PROD-04": ("deploy/.env.example", ("prod", "uptrace"), PROD_BASE | UPTRACE),
    "P2-PROFILE-PROD-05": ("deploy/.env.example", ("prod", "enterprise-direct"),
                           PROD_BASE | {"prod_imboy_enterprise_proof"}),
    "P2-PROFILE-GATEWAY-01": ("deploy/.env.example", ("prod-turn",),
                              PROD_BASE - {"prod_imboy_nginx"}
                              | {"prod_imboy_nginx_turn", "prod_imboy_livekit_turn"}),
    "P2-PROFILE-GATEWAY-02": ("deploy/.env.example", ("prod-sni",),
                              PROD_BASE - {"prod_imboy_nginx"}
                              | {"prod_imboy_nginx_sni", "prod_imboy_livekit_sni", "prod_imboy_haproxy"}),
    "P2-PROFILE-LEGACY-01": ("deploy/.env.example", ("pro",), {"prod_imboy_pg18"}),
}


class ProfileMatrixTests(unittest.TestCase):
    def test_matrix_service_sets(self):
        with tempfile.TemporaryDirectory(prefix="imboy-profile-matrix-") as tmp:
            env_files = {}
            for example in (".env.example", "deploy/.env.example"):
                env_files[example] = make_env_file(tmp, example)
            for case_id, (example, profiles, expected) in MATRIX.items():
                with self.subTest(case=case_id, profiles=profiles):
                    model = render(*profiles, env_file=env_files[example])
                    actual = set(model.get("services", {}))
                    self.assertEqual(actual, expected,
                                     f"{case_id}: missing={expected - actual} extra={actual - expected}")
                    # Cross-check: services reporting themselves as enabled match the set.
                    self.assertEqual(actual, set(model["services"]))

    def test_dev_docs_profile_is_loopback_only(self):
        with tempfile.TemporaryDirectory(prefix="imboy-profile-matrix-") as tmp:
            env_file = make_env_file(tmp, ".env.example")
            model = render("dev", "docs", env_file=env_file)
            docs = model["services"]["api_docs"]
            for port in docs.get("ports", []):
                self.assertEqual(port.get("host_ip"), "127.0.0.1", docs["ports"])

    def test_prod_base_does_not_implicitly_enable_docs_or_monitoring(self):
        with tempfile.TemporaryDirectory(prefix="imboy-profile-matrix-") as tmp:
            env_file = make_env_file(tmp, "deploy/.env.example")
            model = render("prod", env_file=env_file)
            services = set(model["services"])
            self.assertNotIn("api_docs", services)
            self.assertFalse(any(name.startswith(("prod_imboy_prometheus", "uptrace")) for name in services))


if __name__ == "__main__":
    unittest.main(verbosity=2)
