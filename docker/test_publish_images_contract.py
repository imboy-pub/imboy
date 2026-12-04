#!/usr/bin/env python3
"""Contract tests for safe GHCR-to-Docker-Hub promotion in build_images.sh."""
from pathlib import Path
import unittest

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "docker/build_images.sh"


class PublishImagesContractTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.script = SCRIPT.read_text(encoding="utf-8")
        start = cls.script.index("publish_images() {")
        end = cls.script.index('\ncase "' + '$' + '{1:-}" in', start)
        cls.publish = cls.script[start:end]

    def test_cli_order_and_component_mapping_are_fixed(self):
        self.assertIn("publish requires VERSION and four digest refs in backend pg18 admin widget order", self.publish)
        self.assertIn("components=(backend pg18 admin widget)", self.script)
        self.assertIn('targets+=("$HUB/$component:$version")', self.publish)
        self.assertIn('[[ "$ref" = "$GHCR/imboy-$component@$expected"', self.publish)

    def test_every_source_and_target_is_preflighted_before_first_copy(self):
        preflight = self.publish.index("# Preflight every source and target before the first write.")
        copy_loop = self.publish.index("skopeo copy --all --preserve-digests")
        self.assertLess(preflight, copy_loop)
        self.assertIn('digest_of "$ref"', self.publish[preflight:copy_loop])
        self.assertIn('digest_of "$source_tag"', self.publish[preflight:copy_loop])
        self.assertIn('hub_state "$target" "$expected"', self.publish[preflight:copy_loop])

    def test_copy_preserves_all_platform_manifests_and_digests(self):
        self.assertIn('skopeo copy --all --preserve-digests "docker://$ref" "docker://$target"', self.publish)
        self.assertIn('[[ "$(digest_of "$target")" = "$expected" ]]', self.publish)

    def test_existing_conflicting_dockerhub_tags_are_never_overwritten(self):
        self.assertIn('[[ "$actual" = "$expected" ]] || die "Refusing to replace existing tag:', self.script)
        self.assertIn('cat "$error" >&2; rm -f "$error"; return 1', self.script)

    def test_read_only_is_default_and_apply_is_required_for_copy(self):
        self.assertIn("local apply=false", self.publish)
        self.assertIn('if [[ "$apply" = true ]]; then require skopeo; fi', self.publish)
        self.assertIn('[[ "$apply" = true ]] || return 0', self.publish)


if __name__ == "__main__":
    unittest.main(verbosity=2)
