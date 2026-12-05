#!/usr/bin/env python3
"""Offline contract tests for Docker Hub production readiness preflight."""
import importlib.util
import base64
import json
from unittest.mock import patch
from urllib.error import HTTPError
from pathlib import Path
import unittest

ROOT = Path(__file__).resolve().parents[1]
SPEC = importlib.util.spec_from_file_location("dockerhub_production_preflight",
    ROOT / "scripts/release/dockerhub_production_preflight.py")
MODULE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(MODULE)

EVIDENCE_SPEC = importlib.util.spec_from_file_location(
    "validate_release_evidence",
    ROOT / "scripts/release/validation/validate_release_evidence.py",
)
EVIDENCE_VALIDATOR = importlib.util.module_from_spec(EVIDENCE_SPEC)
EVIDENCE_SPEC.loader.exec_module(EVIDENCE_VALIDATOR)


class DockerHubProductionPreflightTest(unittest.TestCase):
    def refs(self):
        return {name: f"ghcr.io/imboy-pub/imboy-{name}@sha256:" + (chr(97 + i) * 64)
                for i, name in enumerate(MODULE.COMPONENTS)}

    def test_accepts_exact_four_immutable_ghcr_refs(self):
        MODULE.validate_inputs("1.2.3", self.refs())

    def test_rejects_floating_or_wrong_repository_refs(self):
        for bad in ("latest", "ghcr.io/imboy-pub/imboy-backend:1.2.3",
                    "ghcr.io/other/imboy-backend@sha256:" + "a" * 64):
            refs = self.refs()
            refs["backend"] = bad
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                MODULE.validate_inputs("1.2.3", refs)

    def test_rejects_incomplete_or_invalid_version(self):
        with self.assertRaises(ValueError):
            MODULE.validate_inputs("latest", {})
        with self.assertRaises(ValueError):
            MODULE.validate_inputs("1.2.3", {"backend": "x"})

    def test_extracts_repository_specific_granted_actions(self):
        payload = {"access": [{"type": "repository", "name": "imboy/backend",
                               "actions": ["pull", "push"]}]}
        self.assertEqual(MODULE.granted_actions(payload, "imboy/backend"), {"pull", "push"})
        self.assertEqual(MODULE.granted_actions(payload, "imboy/admin"), set())

    def test_request_token_asks_only_for_repository_scoped_pull_and_push(self):
        class Response:
            def __enter__(self):
                return self
            def __exit__(self, *_):
                return False
            def read(self, _limit):
                return json.dumps({"token": "opaque-token"}).encode()

        with patch.object(MODULE, "urlopen", return_value=Response()) as opened:
            token = MODULE.request_token("robot", "secret", "imboy/backend")
        self.assertEqual(token, "opaque-token")
        request = opened.call_args.args[0]
        self.assertIn("scope=repository%3Aimboy%2Fbackend%3Apull%2Cpush", request.full_url)
        self.assertEqual(request.get_method(), "GET")
        self.assertNotIn("secret", request.full_url)

    def test_verify_repository_uses_only_registry_read_request(self):
        class Response:
            def __enter__(self):
                return self
            def __exit__(self, *_):
                return False
            def read(self, _limit):
                return b'{"name":"backend","tags":["existing"]}'

        with patch.object(MODULE, "urlopen", return_value=Response()) as opened:
            MODULE.verify_repository("bearer-token", "backend")
        request = opened.call_args.args[0]
        self.assertEqual(request.get_method(), "GET")
        self.assertEqual(request.full_url, "https://registry-1.docker.io/v2/imboy/backend/tags/list?n=1")
        self.assertEqual(request.get_header("Authorization"), "Bearer bearer-token")

    def test_jwt_scope_requires_exact_repository_name(self):
        payload = {"access": [
            {"type": "repository", "name": "imboy/backend", "actions": ["pull", "push"]},
            {"type": "repository", "name": "imboy/admin", "actions": ["pull"]},
        ]}
        token = "header." + base64.urlsafe_b64encode(json.dumps(payload).encode()).decode().rstrip("=") + ".signature"
        self.assertEqual(MODULE.granted_actions(MODULE.jwt_payload(token), "imboy/backend"),
                         {"pull", "push"})
        self.assertEqual(MODULE.granted_actions(MODULE.jwt_payload(token), "imboy/admin"),
                         {"pull"})
        with self.assertRaises(ValueError):
            MODULE.jwt_payload("not-a-jwt")

    def test_release_tag_is_absent_only_for_manifest_unknown(self):
        class MissingResponse(HTTPError):
            def __init__(self):
                super().__init__("https://registry-1.docker.io/v2/imboy/backend/manifests/1.2.3",
                                 404, "missing", {}, None)
            def read(self, _limit):
                return b'{"errors":[{"code":"MANIFEST_UNKNOWN"}]}'

        with patch.object(MODULE, "urlopen", side_effect=MissingResponse()):
            self.assertEqual(MODULE.verify_release_tag("token", "backend", "1.2.3",
                                                       "sha256:" + "a" * 64), "missing")

    def test_release_tag_with_same_digest_is_idempotent(self):
        class Response:
            headers = {"Docker-Content-Digest": "sha256:" + "a" * 64}
            def __enter__(self):
                return self
            def __exit__(self, *_):
                return False

        with patch.object(MODULE, "urlopen", return_value=Response()) as opened:
            result = MODULE.verify_release_tag("token", "backend", "1.2.3",
                                                "sha256:" + "a" * 64)
        self.assertEqual(result, "same-digest")
        request = opened.call_args.args[0]
        self.assertEqual(request.get_method(), "HEAD")
        self.assertNotIn("PUT", request.get_method())

    def test_release_tag_with_different_digest_is_rejected(self):
        class Response:
            headers = {"Docker-Content-Digest": "sha256:" + "b" * 64}
            def __enter__(self):
                return self
            def __exit__(self, *_):
                return False

        with patch.object(MODULE, "urlopen", return_value=Response()):
            with self.assertRaisesRegex(RuntimeError, "conflicting Docker Hub release tag"):
                MODULE.verify_release_tag("token", "backend", "1.2.3",
                                           "sha256:" + "a" * 64)

    def test_release_evidence_template_covers_all_obligations_and_attachment_fields(self):
        template_path = ROOT / "docs/release/release-evidence.template.json"
        template = json.loads(template_path.read_text(encoding="utf-8"))
        self.assertEqual(set(template["reviews"]), set(EVIDENCE_VALIDATOR.OBLIGATIONS))
        for review in template["reviews"].values():
            self.assertEqual(review["status"], "PENDING")
            self.assertIn("material_valid_until", review)
            self.assertIn("evidence_path", review)
            self.assertIn("evidence_sha256", review)

    def test_release_evidence_template_fails_closed_until_real_reviews_are_completed(self):
        template_path = ROOT / "docs/release/release-evidence.template.json"
        template = json.loads(template_path.read_text(encoding="utf-8"))
        template["version"] = "1.2.3"
        template["images"] = [
            "ghcr.io/imboy-pub/imboy-backend@sha256:" + "a" * 64,
            "ghcr.io/imboy-pub/imboy-admin@sha256:" + "b" * 64,
            "ghcr.io/imboy-pub/imboy-widget@sha256:" + "c" * 64,
            "ghcr.io/imboy-pub/imboy-pg18@sha256:" + "d" * 64,
        ]
        import datetime as dt
        today = dt.datetime.now(dt.timezone.utc).date()
        # The public-disclosure gate is evaluated before review records. First
        # prove the untouched template fails closed at that boundary.
        failures = EVIDENCE_VALIDATOR.validate_release(
            template, "1.2.3", template["images"], today, template_path.parent,
        )
        self.assertEqual(
            failures,
            ["public disclosure approval missing; public repository artifacts must be reviewed before upload"],
        )
        # With only a synthetic disclosure approval added, every real review
        # remains PENDING and must still fail closed independently.
        template["public_disclosure"] = {
            "status": "APPROVED",
            "reviewer": "synthetic test reviewer",
            "approved_on": today.isoformat(),
            "scope": "synthetic fixture only; no real evidence is approved",
        }
        failures = EVIDENCE_VALIDATOR.validate_release(
            template, "1.2.3", template["images"], today, template_path.parent,
        )
        self.assertEqual(len(failures), len(EVIDENCE_VALIDATOR.OBLIGATIONS))
        self.assertTrue(all(": review pending or expired" in item for item in failures))

    def test_runbook_matches_seven_day_evidence_handoff_retention(self):
        runbook = (ROOT / "docs/release/four-image-dual-registry-promotion.md").read_text()
        workflow = (ROOT / ".github/workflows/promote-four-images.yml").read_text()
        self.assertIn("retention-days: 7", workflow)
        self.assertIn("7 天有效的 Actions Artifact", runbook)
        self.assertIn("不具有私密性", runbook)
        self.assertNotIn("7 天有效的私有 Actions Artifact", runbook)

    def test_workflow_is_environment_gated_and_read_only(self):
        workflow = (ROOT / ".github/workflows/dockerhub-production-preflight.yml").read_text()
        self.assertIn("environment: dockerhub-production", workflow)
        self.assertIn("ref: main", workflow)
        self.assertIn('git fetch --no-tags origin "refs/tags/v$VERSION:refs/tags/v$VERSION"', workflow)
        self.assertIn('git show "refs/tags/v$VERSION:VERSION"', workflow)
        self.assertIn("packages: read", workflow)
        self.assertNotIn("packages: write", workflow)
        self.assertNotIn("release_promote.sh --apply", workflow)
        self.assertNotIn("build_images.sh publish --apply", workflow)
        self.assertIn("retention-days: 90", workflow)


if __name__ == "__main__":
    unittest.main(verbosity=2)
