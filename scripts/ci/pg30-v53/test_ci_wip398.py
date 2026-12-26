"""Offline checks for the reviewed 398 lane. No network or service startup."""
import json
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import ci_wip398 as ci
import dualslot_x64 as dsl

ROOT = Path(__file__).resolve().parents[3]


def fixture():
    migration = {f"imboy/priv/migrations/{ci.w.MIGRATION}.{side}.sql": value * 64
                 for side, value in (("up", "a"), ("down", "b"))}
    return {"slots": {label: {"slot_manifest": value * 64,
                              "build": {"manifest_sha256": value.upper() * 64,
                                        "migration_pair": migration}}
                      for label, value in (("blue", "1"), ("green", "2"))}}


class Actions398(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name).resolve()
        env = patch.dict(os.environ, PG30_ROOT=str(self.root), PG30_PAIR_SHA256="a"*64)
        env.start()
        self.addCleanup(env.stop)

    def test_reviewed_content_binds_bytes_modes_and_links(self):
        import tarfile
        archive = self.root / "check.tar"

        def fingerprint(data=b"one", mode=False, target="a", valid=True):
            with tarfile.open(archive, "w") as out:
                ci.w.add_bytes(out, "a", data, mode)
                link = tarfile.TarInfo("b")
                link.type, link.linkname = tarfile.SYMTYPE, target
                out.addfile(link)
                digest = ci.hashlib.sha256(data).hexdigest() if valid else "0"*64
                ci.w.add_bytes(out, "INPUTS.sha256", f"{digest}  a\n".encode())
            return ci.content_digest(archive)

        expected = fingerprint()
        for value in (fingerprint(b"two"), fingerprint(mode=True), fingerprint(target="c")):
            self.assertNotEqual(value, expected)
        with self.assertRaisesRegex(ValueError, "manifest"):
            fingerprint(valid=False)

    def test_only_dedicated_first_push(self):
        event = self.root / "push.json"
        with patch.object(ci.p, "native_actions"), patch.dict(
                os.environ, GITHUB_EVENT_PATH=str(event), GITHUB_EVENT_NAME="push",
                GITHUB_REPOSITORY="imboy-pub/imboy", GITHUB_RUN_ATTEMPT="1", GITHUB_SHA="b"*40):
            for ref, slots in ci.REFS.items():
                os.environ["GITHUB_REF"] = ref
                data = dict(created=True, forced=False, deleted=False, ref=ref, after="b"*40)
                event.write_text(json.dumps(data))
                self.assertEqual(ci.admission(), slots)
                for change in (dict(created=False), dict(forced=True), dict(deleted=True),
                               dict(after="a"*40), dict(ref="refs/heads/main")):
                    event.write_text(json.dumps(data | change))
                    with self.assertRaises(ValueError):
                        ci.admission()
            os.environ["GITHUB_RUN_ATTEMPT"] = "2"
            with self.assertRaisesRegex(ValueError, "first push"):
                ci.admission()

    def test_sql_must_be_clean_at_expected_head_with_all_tables(self):
        def query(sql):
            return "398|f\n" if "schema_migrations" in sql else "t\n"
        ci.clean_schema(query, 398)
        ci.clean_schema(lambda _: "397|false\n", 397)
        for value in ("397|f\n", "398|t\n", "398|false\n398|false\n"):
            with self.assertRaises(ValueError):
                ci.clean_schema(lambda _: value, 398)
        for name in ("scope", "owner", "decision"):
            with self.assertRaises(ValueError):
                ci.clean_schema(lambda sql: "f\n" if name in sql else query(sql), 398)

    def test_migration_and_public_identity(self):
        pair = fixture()
        binding = ci.binding(pair)
        dsl._walk_public(binding)
        good = dict(stage="MIGRATED_AND_SEEDED_FIXTURE_ONLY", migration_head=398, dirty=False,
                    fixture_base_sha=ci.p.BACKEND, wip398=binding, runtime_role_non_superuser=True,
                    runtime_sql_matches=True, runtime_c2g_fence_acl_verified=True)
        ci.check_migration(good, pair)
        for change in (dict(migration_head=397), dict(dirty=True), dict(wip398={}),
                       dict(wip398=binding | {"pair_sha256": "f"*64}), dict(runtime_sql_matches=False)):
            with self.assertRaises(ValueError):
                ci.check_migration(good | change, pair)

    def test_slot_descriptor_is_not_build_identity(self):
        slots = fixture()["slots"]
        ci.distinct_artifacts(slots)
        slots["green"]["build"] = slots["blue"]["build"]
        with self.assertRaisesRegex(ValueError, "identical raw builds"):
            ci.distinct_artifacts(slots)

    def test_slot_copy_keeps_original_manifest(self):
        backend = self.root / "backend"
        (backend / "delivery-build").mkdir(parents=True)
        manifest = backend / "BUILD_FILES.sha256"
        manifest.write_text("fixture\n")
        expected = ci.deploy_copy(self.root, "blue")
        self.assertEqual(manifest.read_text(), "fixture\n")
        with patch.object(ci.w, "check_release"):
            ci.check_slot(self.root / "slot", "blue", expected)
            with self.assertRaises(ValueError):
                ci.check_slot(self.root / "slot", "green", expected)
            manifest.write_text("different\n")
            with self.assertRaises(ValueError):
                ci.check_slot(self.root / "slot", "blue", expected)

    def test_live_verdict_requires_both_releases(self):
        pair = fixture()
        beams = {}
        for label in pair["slots"]:
            path = self.root / f"wip-{label}/build/slot/lib/imboy-1/ebin"
            path.mkdir(parents=True)
            beams[label] = {}
            for name in ("imboy_app", "imboy_sup", "msg_journal_projector"):
                f = path / (name + ".beam")
                f.write_text(label + name)
                beams[label][name] = ci.p.digest(f)
        doc = dict(wip398=ci.binding(pair), loaded_wip_beams=beams,
                   pg_system_identifier="42", pg_container_id="a"*64)
        doc["verdict"] = "PASS"
        doc["bindings"] = dict(migration_head=398, pair_sha256=os.environ["PG30_PAIR_SHA256"],
                               pg_system_identifier="42", pg_container_id="a"*64)
        ci.check_verdict(doc, doc, pair)
        for mismatch in (dict(migration_head=397), dict(pair_sha256="b"*64), dict(pg_system_identifier="7")):
            with self.assertRaises(ValueError):
                ci.check_verdict(doc | {"bindings": doc["bindings"] | mismatch}, doc, pair)
        for wrong in (dict(pg_system_identifier="43"), dict(loaded_wip_beams={}), dict(wip398={})):
            with self.assertRaises(ValueError):
                ci.check_verdict(doc, doc | wrong, pair)
        f.write_text("changed")
        with self.assertRaises(ValueError):
            ci.check_verdict(doc, doc, pair)

    def test_workflows_keep_archives_private_and_require_frozen_input(self):
        for filename, label in (("v53-native-preflight", "native-r2"), ("x64-dualslot-rehearsal", "dualslot")):
            text = (ROOT / f".github/workflows/pg30-{filename}.yml").read_text()
            self.assertIn("refs/heads/ci/pg30-wip398-" + label, text)
            self.assertIn("vars.PG30_WIP398_SHA256", text)
            self.assertLess(text.index("--format=%P HEAD"), text.index("secrets.PG30_WIP398_BASES_URL"))
            self.assertIn(ci.PUBLIC_PARENT, text)
            self.assertIn("--max-filesize 1645467 ", text)
            self.assertIn('candidate.tar\\n\' "$PG30_WIP398_SHA256" | sha256sum -c -', text)
            self.assertRegex(ci.CONTENT, "^[0-9a-f]{64}$")
            self.assertIn("f2940917ebfe370878cd5840d5c54f90929850ebfb646fd44a885282da8e177c", text)
            self.assertLess(text.index("sha256sum -c -"), text.index("index-pack --strict --stdin"))
            self.assertLess(text.index("index-pack --strict --stdin"), text.index("Verify Ubuntu"))
            self.assertIn('python3 -B "$lane/ci_wip398.py"', text)
            self.assertIn('build="$PG30_ROOT/wip-blue/build/work/imboy"', text)
            self.assertIn("github.event.created", text)
            self.assertIn("github.run_attempt == 1", text)
            self.assertNotIn("workflow_dispatch", text)
            uploads = text.split("uses: actions/upload-artifact@", 1)[1]
            self.assertIn("wip398-binding.json", uploads)
            for private in ("candidate.tar", ".private.", "ARCHIVE_URL", "PG30_ROOT"):
                self.assertNotIn(private, uploads)
