"""Negative and positive probes for the NEW-09 contract impact classifier."""
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from scripts.checks.contracts import contract_impact as impact

MAP_PATH = (Path(__file__).resolve().parents[3]
            / "docs/reference/engineering/api-contract-impact-map.yml")


def family(fid="fam", source="src/imboy_router.erl", paths=None, direction="lockstep",
           consumers=None):
    return {
        "id": fid,
        "canonical_source": source,
        "paths": paths or ["src/imboy_router.erl"],
        "compatibility_direction": direction,
        "rollout": "regenerate mirrors in the same PR",
        "mixed_version_window": "additive only",
        "consumers": consumers or [{
            "repo": "imboy-pub/imboy-flutter",
            "required_check": "some check",
            "evidence_policy": "ci_check",
        }],
    }


def document(watched=None, families=None):
    return {
        "schema_version": 1,
        "watched_roots": watched if watched is not None else ["src/imboy_router.erl"],
        "families": families if families is not None else [family()],
    }


def real_map():
    return impact.load_map(MAP_PATH)


class MapValidationTests(unittest.TestCase):
    def test_real_map_passes_invariants(self):
        self.assertEqual([], impact.validate_map(impact.REPO, real_map()))

    def test_rejects_wrong_schema_version(self):
        doc = document()
        doc["schema_version"] = 2
        self.assertIn("impact map must be a schema_version 1 mapping",
                      impact.validate_map(impact.REPO, doc))

    def test_rejects_missing_watched_roots(self):
        doc = document(watched=[])
        self.assertEqual(["watched_roots must be a non-empty list"],
                         impact.validate_map(impact.REPO, doc))

    def test_rejects_nonexistent_watched_root(self):
        doc = document(watched=["src/no_such_contract_root.erl"])
        errors = impact.validate_map(impact.REPO, doc)
        self.assertTrue(any("watched root does not exist" in e for e in errors), errors)

    def test_rejects_missing_canonical_source(self):
        doc = document(families=[family(source="src/no_such_source.erl")])
        errors = impact.validate_map(impact.REPO, doc)
        self.assertTrue(any("canonical_source missing" in e for e in errors), errors)

    def test_rejects_duplicate_family_ids(self):
        doc = document(families=[family(fid="same"), family(fid="same")])
        errors = impact.validate_map(impact.REPO, doc)
        self.assertTrue(any("duplicate family id" in e for e in errors), errors)

    def test_rejects_unknown_direction(self):
        doc = document(families=[family(direction="vibes_first")])
        errors = impact.validate_map(impact.REPO, doc)
        self.assertTrue(any("compatibility_direction must be one of" in e for e in errors), errors)

    def test_rejects_ci_check_without_required_check_name(self):
        consumer = {"repo": "imboy-pub/imboy-flutter",
                    "required_check": None, "evidence_policy": "ci_check"}
        doc = document(families=[family(consumers=[consumer])])
        errors = impact.validate_map(impact.REPO, doc)
        self.assertTrue(any("ci_check requires a non-empty required_check" in e
                            for e in errors), errors)

    def test_rejects_review_required_without_note(self):
        consumer = {"repo": "imboy-pub/imboy-flutter",
                    "required_check": None, "evidence_policy": "review_required"}
        doc = document(families=[family(consumers=[consumer])])
        errors = impact.validate_map(impact.REPO, doc)
        self.assertTrue(any("review_required requires a non-empty note" in e
                            for e in errors), errors)

    def test_rejects_watched_file_root_not_covered_by_families(self):
        doc = document(watched=["src/imboy.proto"], families=[family()])
        errors = impact.validate_map(impact.REPO, doc)
        self.assertTrue(any("not classified by any family path" in e for e in errors), errors)


class ClassificationTests(unittest.TestCase):
    def test_unchanged_diff_has_no_impact(self):
        doc = document(watched=["src/imboy_router.erl", ".contract"],
                       families=[family(fid="rest_endpoints",
                                        paths=["src/imboy_router.erl",
                                               ".contract/api_contract.json"])])
        impacted, unclassified = impact.classify(doc, [])
        self.assertEqual([], impacted)
        self.assertEqual([], unclassified)

    def test_error_code_change_maps_to_error_codes_family(self):
        impacted, unclassified = impact.classify(real_map(), ["include/error_code.hrl"])
        self.assertEqual(["error_codes"], impacted)
        self.assertEqual([], unclassified)

    def test_migration_file_maps_to_db_enum_family(self):
        impacted, _ = impact.classify(real_map(), ["priv/migrations/00000999_new_enum.up.sql"])
        self.assertEqual(["db_enum_values"], impacted)

    def test_unclassified_watched_change_fails_closed(self):
        impacted, unclassified = impact.classify(real_map(), [".contract/rogue_artifact.json"])
        self.assertEqual([], impacted)
        self.assertEqual([".contract/rogue_artifact.json"], unclassified)

    def test_change_outside_watched_roots_is_ignored(self):
        impacted, unclassified = impact.classify(real_map(), ["src/logic/not_a_contract.erl"])
        self.assertEqual([], impacted)
        self.assertEqual([], unclassified)

    def test_multiple_families_dedupe_impacted_list(self):
        impacted, _ = impact.classify(
            real_map(),
            ["include/error_code.hrl", "src/imboy.proto", "src/imboy.proto"],
        )
        self.assertEqual(["error_codes", "proto_messages"], impacted)


class ConsumerAggregationTests(unittest.TestCase):
    def test_consumer_rows_dedupe_by_repo_and_check(self):
        doc = document(families=[
            family(fid="a"),
            family(fid="b", source="src/imboy.proto", paths=["src/imboy.proto"],
                   consumers=[{"repo": "imboy-pub/imboy-flutter",
                               "required_check": "some check",
                               "evidence_policy": "ci_check"}]),
        ])
        rows = impact.consumer_rows(doc, ["a", "b"])
        self.assertEqual(1, len(rows))
        self.assertEqual(["a", "b"], rows[0]["families"])

    def test_null_check_consumer_is_reported_without_check(self):
        doc = document(families=[family(consumers=[
            {"repo": "imboy-pub/imboy-flutter", "required_check": None,
             "evidence_policy": "review_required", "note": "review-gated"},
        ])])
        rows = impact.consumer_rows(doc, ["fam"])
        self.assertIsNone(rows[0]["required_check"])
        self.assertEqual("review_required", rows[0]["evidence_policy"])


class GitDiffIntegrationTests(unittest.TestCase):
    def test_changed_files_between_two_commits(self):
        saved_cwd = Path.cwd()
        try:
            with tempfile.TemporaryDirectory() as tmp:
                repo = Path(tmp)

                def git(*args):
                    subprocess.run(["git", *args], cwd=repo, check=True,
                                   capture_output=True, text=True)

                git("init", "-q")
                git("config", "user.email", "fixture@example.com")
                git("config", "user.name", "fixture")
                (repo / "base.txt").write_text("base", encoding="utf-8")
                git("add", "-A")
                git("commit", "-qm", "base")
                base = subprocess.run(["git", "rev-parse", "HEAD"], cwd=repo,
                                      check=True, capture_output=True,
                                      text=True).stdout.strip()
                (repo / "feature.txt").write_text("feature", encoding="utf-8")
                git("add", "-A")
                git("commit", "-qm", "feature")
                import os
                os.chdir(repo)
                changed = impact.changed_files(base, "HEAD")
        finally:
            import os
            os.chdir(saved_cwd)
        self.assertIn("feature.txt", changed)
        self.assertNotIn("base.txt", changed)


if __name__ == "__main__":
    unittest.main()
