"""Positive and negative probes for the NEW-10 generated-code provenance checker."""
import contextlib
import io
import json
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from scripts.checks.contracts import generated_code_provenance as provenance

REPO = Path(__file__).resolve().parents[3]
FIXTURES = REPO / "test/fixtures/generated_code_provenance"
VALID_MINI = FIXTURES / "valid-mini.yml"


def load(name):
    return provenance.load_inventory(FIXTURES / name)


def errors_for(doc, backend_dir=None, flutter_dir=None, admin_dir=None):
    backend = REPO if backend_dir is None else backend_dir
    dirs = provenance.repo_dirs_for(backend, flutter_dir, admin_dir)
    return provenance.validate_inventory(doc, dirs)


def run_git(repo, *args):
    subprocess.run(["git", *args], cwd=repo, check=True, capture_output=True, text=True)


MINI_FILES = {
    "gen/generate_table.py": "print('generator')\n",
    "gen/table_source.tsv": "source\n",
    "gen/table_generated.out": "generated\n",
    "vendor-copy/README.md": "vendored\n",
    "vendor-copy/note.txt": "vendored note\n",
}


def build_repo(files):
    """Create a temp git repository with `files` committed; return (holder, repo, base)."""
    holder = tempfile.TemporaryDirectory()
    repo = Path(holder.name)
    run_git(repo, "init", "-q")
    run_git(repo, "config", "user.email", "fixture@example.com")
    run_git(repo, "config", "user.name", "fixture")
    for name, content in files.items():
        path = repo / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
    run_git(repo, "add", "-A")
    run_git(repo, "commit", "-qm", "base")
    base = subprocess.run(["git", "rev-parse", "HEAD"], cwd=repo, check=True,
                          capture_output=True, text=True).stdout.strip()
    return holder, repo, base


def commit_change(repo, files):
    for name, content in files.items():
        path = repo / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")
    run_git(repo, "add", "-A")
    run_git(repo, "commit", "-qm", "candidate change")


class SchemaValidationTests(unittest.TestCase):
    def test_real_inventory_passes_invariants(self):
        real = provenance.load_inventory(provenance.INVENTORY_PATH)
        self.assertEqual([], errors_for(real, backend_dir=REPO))

    def test_duplicate_output_claimed_by_two_families(self):
        errors = errors_for(load("mutated-duplicate-output.yml"))
        self.assertTrue(any("output claimed by two families" in e for e in errors), errors)

    def test_vendor_without_emergency_rejected(self):
        errors = errors_for(load("mutated-vendor-without-emergency.yml"))
        self.assertTrue(any("vendored families need emergency reason/owner/review"
                            in e for e in errors), errors)

    def test_unknown_family_key_rejected(self):
        errors = errors_for(load("mutated-unknown-key.yml"))
        self.assertTrue(any("unknown keys: skip_drift_check" in e for e in errors), errors)

    def test_wrong_schema_version_rejected(self):
        doc = {"schema_version": 2, "families": []}
        self.assertIn("inventory must be a schema_version 1 mapping",
                      provenance.validate_inventory(doc, {}))

    def test_duplicate_family_ids_rejected(self):
        doc = {"schema_version": 1, "families": [load("valid-mini.yml")["families"][0]] * 2}
        errors = errors_for(doc, backend_dir=None)
        self.assertTrue(any("duplicate family id" in e for e in errors), errors)

    def test_bad_repo_enum_rejected(self):
        family = dict(load("valid-mini.yml")["families"][0], repo="gitea")
        errors = errors_for({"schema_version": 1, "families": [family]}, backend_dir=None)
        self.assertTrue(any("repo must be one of" in e for e in errors), errors)

    def test_path_traversal_rejected(self):
        family = dict(load("valid-mini.yml")["families"][0],
                      source_inputs=["../secrets/table_source.tsv"])
        errors = errors_for({"schema_version": 1, "families": [family]}, backend_dir=None)
        self.assertTrue(any("source_inputs entries must be repo paths" in e
                            for e in errors), errors)

    def test_uncompilable_pin_pattern_rejected(self):
        family = load("valid-mini.yml")["families"][1]
        family["pin"]["pattern"] = "pin ([unclosed"
        errors = errors_for({"schema_version": 1, "families": [family]}, backend_dir=None)
        self.assertTrue(any("pattern does not compile" in e for e in errors), errors)

    def test_local_only_with_ci_rejected(self):
        family = dict(load("valid-mini.yml")["families"][1], local_only=True,
                      ci={"repo": "imboyapp", "workflow": "ci.yml", "job": "j", "step": "s"})
        errors = errors_for({"schema_version": 1, "families": [family]}, backend_dir=None)
        self.assertTrue(any("local_only families cannot declare a ci check" in e
                            for e in errors), errors)

    def test_local_only_outputs_skip_existence_check(self):
        # envied-style family: generated into gitignored paths, so its outputs
        # intentionally never exist in a checkout and must not fail existence.
        family = dict(load("valid-mini.yml")["families"][1], local_only=True,
                      outputs=["gen/never_committed.g.dart"])
        errors = errors_for({"schema_version": 1, "families": [family]}, backend_dir=REPO)
        self.assertFalse(any("output missing in repo" in e for e in errors), errors)

    def test_missing_output_file_fails_when_repo_dir_known(self):
        with tempfile.TemporaryDirectory() as tmp:
            errors = errors_for(load("valid-mini.yml"), backend_dir=Path(tmp))
        self.assertTrue(any("output missing in repo: gen/table_generated.out" in e
                            for e in errors), errors)

    def test_dir_prefix_output_overlap_rejected(self):
        first = load("valid-mini.yml")["families"][0]
        second = dict(load("valid-mini.yml")["families"][1], id="mini-other",
                      repo="backend", outputs=["gen/"])
        errors = errors_for({"schema_version": 1, "families": [first, second]},
                            backend_dir=None)
        self.assertTrue(any("output claimed by two families" in e for e in errors), errors)


class GlobOutputTests(unittest.TestCase):
    """Glob outputs are owned by the files they expand to, minus `exclude`."""

    def _sibling(self):
        holder = tempfile.TemporaryDirectory()
        self.addCleanup(holder.cleanup)
        sibling = Path(holder.name)
        for name in ("lib/page/page_provider.g.dart", "lib/i18n/strings.g.dart",
                     "lib/i18n/helper.dart"):
            path = sibling / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("generated\n", encoding="utf-8")
        return sibling

    def _doc(self, **overrides):
        glob_family = {"id": "mini-glob", "repo": "imboyapp", "description": "glob family",
                       "generator": {"entry": "build.yaml", "regenerate": "r", "check": "c"},
                       "source_inputs": ["lib/"], "outputs": ["lib/**/*.g.dart"],
                       "vendor": False}
        glob_family.update(overrides)
        i18n = {"id": "mini-i18n", "repo": "imboyapp", "description": "slang family",
                "generator": {"entry": "slang.yaml", "regenerate": "r", "check": "c"},
                "source_inputs": ["lib/i18n/helper.dart"], "outputs": ["lib/i18n/"],
                "vendor": False}
        return {"schema_version": 1, "families": [glob_family, i18n]}

    def _errors(self, sibling, **overrides):
        return errors_for(self._doc(**overrides), backend_dir=None,
                          flutter_dir=sibling, admin_dir=None)

    def test_glob_and_prefix_sharing_a_file_rejected(self):
        errors = self._errors(self._sibling())
        self.assertIn("output claimed by two families: lib/i18n/strings.g.dart "
                      "(mini-glob) vs lib/i18n/strings.g.dart (mini-i18n)", errors)

    def test_exclude_resolves_the_overlap(self):
        self.assertEqual([], self._errors(self._sibling(), exclude=["lib/i18n/"]))

    def test_glob_matching_nothing_rejected(self):
        errors = self._errors(self._sibling(), outputs=["lib/**/*.freezed.dart"])
        self.assertTrue(any("output glob matched no file in repo: lib/**/*.freezed.dart"
                            in e for e in errors), errors)

    def test_unsafe_exclude_rejected(self):
        errors = self._errors(self._sibling(), exclude=["../outside/"])
        self.assertTrue(any("unsafe exclude path" in e for e in errors), errors)

    def test_family_owns_honours_exclude(self):
        family = {"outputs": ["lib/**/*.g.dart"], "exclude": ["lib/i18n/"]}
        self.assertTrue(provenance.family_owns(family, "lib/page/page_provider.g.dart"))
        self.assertFalse(provenance.family_owns(family, "lib/i18n/strings.g.dart"))
        self.assertFalse(provenance.family_owns(family, "lib/i18n/helper.dart"))

    def test_glob_regex_semantics(self):
        matches = provenance.path_matches
        self.assertTrue(matches("lib/a/b/x.g.dart", "lib/**/*.g.dart"))
        self.assertTrue(matches("lib/x.g.dart", "lib/**/*.g.dart"))
        self.assertFalse(matches("lib/a/b/x.dart", "lib/**/*.g.dart"))
        self.assertFalse(matches("libx/a.g.dart", "lib/**/*.g.dart"))
        self.assertTrue(matches("lib/a/x_provider.g.dart", "lib/**/*_provider.g.dart"))


class ExporterSourceCoverageTests(unittest.TestCase):
    """The contract family must declare every input its exporter reports."""

    @staticmethod
    def _probe_path(token):
        """A concrete file path that an exporter source token stands for."""
        named = re.search(r"[A-Za-z0-9_.\-]+(?:/[A-Za-z0-9_.\-*]+)+", token)
        value = named.group(0) if named else token
        if "*" in value:
            return re.sub(r"\*[^/]*$", "sample.erl", value)
        last = value.rsplit("/", 1)[-1]
        return value if "." in last else value + "/sample.txt"

    def test_contract_family_inputs_cover_the_exporter_sources(self):
        real = provenance.load_inventory(provenance.INVENTORY_PATH)
        family = next(f for f in real["families"] if f["id"] == "backend-api-contract-json")
        contract = json.loads((REPO / ".contract/api_contract.json").read_text(encoding="utf-8"))
        inputs = [entry if isinstance(entry, str) else entry["path"]
                  for entry in family["source_inputs"]]
        tokens = []
        for value in contract["sources"].values():
            tokens.extend(value if isinstance(value, list) else [value])
        uncovered = [token for token in tokens
                     if not any(provenance.path_matches(self._probe_path(token), entry)
                                for entry in inputs)]
        self.assertEqual([], uncovered)

    def test_probe_path_shapes(self):
        probe = self._probe_path
        self.assertEqual("include/error_code.hrl", probe("include/error_code.hrl"))
        self.assertEqual("priv/migrations/sample.txt", probe("priv/migrations"))
        self.assertEqual("src/**/sample.erl", probe("assemble_s2c 字面量（src/**/*.erl）"))

    def test_narrow_input_list_is_reported_as_uncovered(self):
        # Mutation probe: the pre-fix narrow list misses the S2C scan and the
        # route delegates the exporter really reads.
        narrowed = ["src/imboy_router.erl", "priv/migrations/", "include/error_code.hrl"]
        self.assertFalse(any(provenance.path_matches(
            self._probe_path("assemble_s2c 字面量（src/**/*.erl）"), entry)
            for entry in narrowed))
        self.assertFalse(any(provenance.path_matches(
            self._probe_path("src/api/talk_record_routes.erl"), entry)
            for entry in narrowed))


class PinAuditTests(unittest.TestCase):
    def _sibling(self, pin_text):
        holder = tempfile.TemporaryDirectory()
        self.addCleanup(holder.cleanup)
        sibling = Path(holder.name)
        (sibling / "tool").mkdir()
        (sibling / "tool" / "pin.txt").write_text(pin_text, encoding="utf-8")
        return sibling

    def _rows(self, sibling, admin=None):
        doc = load("valid-mini.yml")
        dirs = provenance.repo_dirs_for(REPO, sibling, admin)
        return provenance.pin_statuses(doc, dirs)

    def _row(self, rows, family="mini-pinned-flutter"):
        return next(r for r in rows if r["family"] == family)

    def test_pin_match_is_ok(self):
        row = self._row(self._rows(self._sibling("generator pin 1.2.3\n")))
        self.assertEqual("OK", row["status"], row)

    def test_pin_mismatch_detected(self):
        rows = self._rows(self._sibling("generator pin 9.9.9\n"))
        self.assertEqual("MISMATCH", self._row(rows)["status"])
        self.assertEqual(1, provenance.pins_exit_code(rows))

    def test_missing_pin_source_detected(self):
        sibling = self._sibling("")
        (sibling / "tool" / "pin.txt").unlink()
        self.assertEqual("PIN_SOURCE_MISSING", self._row(self._rows(sibling))["status"])

    def test_unsupplied_sibling_is_not_verified(self):
        rows = self._rows(None)
        row = self._row(rows)
        self.assertEqual("NOT_VERIFIED", row["status"])
        self.assertIn("repository directory not supplied", row["detail"])

    def test_exit_code_semantics(self):
        self.assertEqual(2, provenance.pins_exit_code([{"status": "NOT_VERIFIED"}]))
        self.assertEqual(1, provenance.pins_exit_code([{"status": "NOT_VERIFIED"},
                                                       {"status": "MISMATCH"}]))
        self.assertEqual(0, provenance.pins_exit_code([{"status": "IN_REPO_OK"},
                                                       {"status": "OK"}]))

    def test_multiline_lockfile_pattern(self):
        sibling = self._sibling("")
        lock = ("  slang:\n    dependency: \"direct main\"\n"
                "    description:\n      name: slang\n    source: hosted\n"
                "    version: \"4.19.2\"\n  slang_flutter:\n    version: \"4.18.0\"\n")
        (sibling / "tool" / "pin.txt").write_text(lock, encoding="utf-8")
        doc = load("valid-mini.yml")
        doc["families"][1]["pin"]["pattern"] = r'^  slang:\n.*?^    version: "([^"]+)"'
        doc["families"][1]["pin"]["value"] = "4.19.2"
        rows = provenance.pin_statuses(
            doc, provenance.repo_dirs_for(REPO, str(sibling), None))
        self.assertEqual("OK", self._row(rows)["status"], self._row(rows))

    def test_cli_pins_real_inventory_without_siblings_exits_two(self):
        buffer = io.StringIO()
        with contextlib.redirect_stdout(buffer):
            code = provenance.main(["pins"])
        self.assertEqual(2, code)
        self.assertIn("NOT_VERIFIED", buffer.getvalue())
        self.assertIn("failures to verify", buffer.getvalue())


class DiffRuleTests(unittest.TestCase):
    def _run_diff(self, extra_files=None, body=None, fmt="json"):
        holder, repo, base = build_repo(dict(MINI_FILES))
        self.addCleanup(holder.cleanup)
        if extra_files:
            commit_change(repo, extra_files)
        argv = ["diff", "--base", base, "--inventory", str(VALID_MINI), "--format", fmt]
        if body is not None:
            body_path = Path(holder.name) / "body.md"
            body_path.write_text(body, encoding="utf-8")
            argv += ["--body-file", str(body_path)]
        saved = provenance.REPO
        provenance.REPO = repo
        try:
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                code = provenance.main(argv)
            return code, out.getvalue()
        finally:
            provenance.REPO = saved

    def _records(self, output):
        return json.loads(output)["families"]

    def test_no_changes_is_ok(self):
        code, out = self._run_diff()
        self.assertEqual(0, code)
        self.assertEqual([], self._records(out))

    def test_output_and_input_changed_is_ok(self):
        files = {"gen/table_source.tsv": "source v2\n",
                 "gen/table_generated.out": "generated v2\n"}
        code, out = self._run_diff(extra_files=files)
        self.assertEqual(0, code)
        self.assertEqual("OK", self._records(out)[0]["status"])

    def test_output_alone_is_blocked(self):
        code, out = self._run_diff(extra_files={"gen/table_generated.out": "hand edit\n"})
        self.assertEqual(2, code)
        self.assertEqual("BLOCKED", self._records(out)[0]["status"])

    def test_output_alone_with_acknowledgement_is_ok_and_recorded(self):
        body = ("context line\n"
                "NEW-10-EMERGENCY: mini-generated-table: hotfix hand edit pending regen\n")
        code, out = self._run_diff(extra_files={"gen/table_generated.out": "hand edit\n"},
                                   body=body)
        self.assertEqual(0, code)
        record = self._records(out)[0]
        self.assertEqual("ACKNOWLEDGED", record["status"])
        self.assertEqual("hotfix hand edit pending regen", record["acknowledgement"])

    def test_output_regenerated_with_generator_change_is_ok(self):
        # A first-party generator update that changes its output is a
        # legitimate origin: no source input changed, the generator did.
        files = {"gen/generate_table.py": "print('generator v2')\n",
                 "gen/table_generated.out": "generated v2\n"}
        code, out = self._run_diff(extra_files=files)
        self.assertEqual(0, code)
        record = self._records(out)[0]
        self.assertEqual("OK", record["status"])
        self.assertEqual([], record["inputs"])
        self.assertEqual(["gen/generate_table.py"], record["generator"])
        self.assertIn("together with its generator", record["detail"])

    def test_vendor_output_change_is_exempt(self):
        code, out = self._run_diff(extra_files={"vendor-copy/note.txt": "changed\n"})
        self.assertEqual(0, code)
        record = self._records(out)[0]
        self.assertEqual("VENDOR_EXEMPT", record["status"])
        self.assertIn("exempt by declaration", record["detail"])

    def test_unknown_ack_family_id_fails_closed(self):
        code, _ = self._run_diff(extra_files={"gen/table_generated.out": "hand edit\n"},
                                 body="NEW-10-EMERGENCY: no-such-family: sneaky\n")
        self.assertEqual(1, code)

    def test_ack_without_reason_is_not_an_acknowledgement(self):
        # The regex defines the whole acknowledgement: an empty reason does not
        # match, so the mutation stays BLOCKED (fail-closed, no silent pass).
        code, _ = self._run_diff(extra_files={"gen/table_generated.out": "hand edit\n"},
                                 body="NEW-10-EMERGENCY: mini-generated-table:\n")
        self.assertEqual(2, code)

    def test_text_report_names_blocked_family(self):
        _, out = self._run_diff(extra_files={"gen/table_generated.out": "hand edit\n"},
                                fmt="text")
        self.assertIn("mini-generated-table", out)
        self.assertIn("NEW-10-EMERGENCY", out)

    def test_parse_acknowledgements_rejects_unknown_family(self):
        with self.assertRaises(ValueError):
            provenance.parse_acknowledgements(
                "NEW-10-EMERGENCY: ghost: nope", known_ids={"real-family"})


if __name__ == "__main__":
    unittest.main()
