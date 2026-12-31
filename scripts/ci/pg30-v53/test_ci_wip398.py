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


FORMAL_TEST_SLOTS = {"blue": ("1"*64, "2"*40, "3"*40),
                     "green": ("4"*64, "5"*40, "6"*40)}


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
        env = patch.dict(os.environ, GITHUB_REF=list(ci.REFS)[0], PG30_ROOT=str(self.root), PG30_PAIR_SHA256="a"*64)
        env.start()
        self.addCleanup(env.stop)

    def test_formal_archive_uses_770_files_and_the_reviewed_receipt_relay(self):
        from formal_v53 import FORMAL_REF
        relay = "imboy/src/msg_journal_decision_relay.erl"
        journal = {f"journal/{i}": "a"*64 for i in range(112)}
        sql = {f"imboy/priv/migrations/{i}.sql": "b"*64 for i in range(768)}
        sql.update(ci.w.FORMAL_SQL411)
        files = {**journal, **sql, relay: ci.w.FORMAL_RELAY_DIGEST}

        def digest(rows):
            return ci.hashlib.sha256(json.dumps(rows, sort_keys=True).encode()).hexdigest()

        with patch.dict(os.environ, GITHUB_REF=FORMAL_REF, PG30_FORMAL_PAIR="411-v63"), \
                patch.object(ci.w, "FORMAL_JOURNAL_DIGEST", digest(journal)), \
                patch.object(ci.w, "FORMAL_SQL411_DIGEST", digest(sql)):
            ci.check_shared_files(files)
            for name in (relay, next(iter(journal)), next(iter(sql))):
                with self.subTest(name=name), self.assertRaises(ValueError):
                    ci.check_shared_files({**files, name: "0"*64})
            with self.assertRaises(ValueError):
                ci.check_shared_files({**journal, **sql})
            short = dict(list(sql.items())[2:])
            with patch.object(ci.w, "FORMAL_SQL411_DIGEST", digest(short)), self.assertRaises(ValueError):
                ci.check_shared_files({**journal, **short, relay: files[relay]})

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

    def test_review_stops_before_packaging_without_native_pass(self):
        with patch.object(ci, "formal_pair", return_value=True), patch.object(ci, "verify_pair") as pair, \
                patch.object(ci, "binding"), patch.object(ci, "check_verdict") as check, \
                patch("formal_v53._pair_receipts", side_effect=ValueError("native pair not fully attested")), \
                patch.object(ci, "_review_archive") as archive, \
                patch.dict(os.environ, PG30_OWNED_DIR=str(self.root)):
            (self.root / "dualslot-native-evidence.json").write_text('{"verdict":"HOLD"}')
            (self.root / "pg-prep-receipt.json").write_text("{}")
            with self.assertRaisesRegex(ValueError, "regular"):
                ci.prepare_formal_review(None, self.root)
            (self.root / "dualslot-proof.json").write_text('{"verdict":"PASS"}')
            with self.assertRaisesRegex(ValueError, "native pair not fully attested"):
                ci.prepare_formal_review(None, self.root)
            check.assert_called_once_with({"verdict": "PASS"}, {"verdict": "HOLD"}, pair.return_value)
            archive.assert_not_called()

    def test_formal_journal_tree_is_verified_and_bound(self):
        repo = Path("/fixture")
        inputs = {label: {"bases": {"journal": ci.w.FORMAL_JOURNAL}}
                  for label in ("blue", "green")}
        with self.pair_env(), patch.object(ci.w, "git") as git:
            ci.check_formal_journal_tree(repo)
            git.assert_not_called()
            self.assertNotIn("journal_tree", ci.pair_identity())
            with patch.object(ci, "formal_pair", return_value=True), patch.object(ci, "sources", return_value=inputs):
                git.return_value = "0"*40
                with self.assertRaisesRegex(ValueError, "Journal source tree mismatch"):
                    ci.check_formal_journal_tree(repo)
                git.return_value = ci.w.FORMAL_JOURNAL_TREE
                ci.check_formal_journal_tree(repo)
                git.assert_called_with(repo, "rev-parse", "--verify", ci.w.FORMAL_JOURNAL + "^{tree}")
                self.assertEqual(ci.pair_identity()["journal_tree"], git.return_value)

    @patch.object(ci.w, "FORMAL_SLOTS", FORMAL_TEST_SLOTS)
    def test_no_outage_branch_uses_only_pinned_411_pair(self):
        import formal_v53
        with patch.dict(os.environ, GITHUB_REF=ci.REVIEW_REF, PG30_FORMAL_PAIR="411-v63",
                        PG30_CONTROLLER_TREE="f"*40, PG30_PRO_MANIFEST_SHA256="7"*64):
            ci.check_formal_selection()
            self.assertTrue(ci.paired())
            self.assertEqual(ci.migration_head(), 411)
            with patch.object(ci.w, "FORMAL_PACK_SHA256", ""), self.assertRaisesRegex(ValueError, "history pack"):
                ci.review_pins()
            with patch.object(ci.w, "FORMAL_PACK_SHA256", ci.LEGACY_PACK), self.assertRaisesRegex(ValueError, "history pack"):
                ci.review_pins()
            with patch.object(ci.w, "FORMAL_PACK_SHA256", "b"*64):
                self.assertEqual(ci.review_pins(), {"PG30_411_PACK": "b"*64, "PG30_411_BLUE": "1"*64,
                    "PG30_411_GREEN": "4"*64, "PG30_411_JOURNAL": ci.w.FORMAL_JOURNAL})
            for label, (digest, commit, tree) in FORMAL_TEST_SLOTS.items():
                self.assertEqual(ci.source_sha(label), digest)
                self.assertEqual(ci.sources()[label], {"sha256": digest, "backend_tree": tree,
                    "bases": {"imboy": commit, "journal": ci.w.FORMAL_JOURNAL}})
            with self.assertRaises(ValueError):
                formal_v53.authorize(True, dict(os.environ, GITHUB_EVENT_NAME="push", GITHUB_RUN_ATTEMPT="1"))
            for bad in (ci.w.BLUE_SHA256, ci.w.GREEN_SHA256, "1"*64, "short"):
                with patch.dict(ci.w.FORMAL_SLOTS, green=(bad, "a"*40, "b"*40)), self.assertRaises(ValueError):
                    ci.check_formal_selection()

    @patch.object(ci.w, "FORMAL_SLOTS", {})
    def test_formal_selection_fails_before_fixture_with_legacy_inputs(self):
        from formal_v53 import FORMAL_REF
        checks = (
            (FORMAL_REF, "", "branch and 411-v63"),
            (ci.REVIEW_REF, "", "branch and 411-v63"),
            (ci.PAIR_REF, "411-v63", "branch and 411-v63"),
            (FORMAL_REF, "411-v63", "Pro feature manifest"),
        )
        for ref, marker, message in checks:
            with patch.dict(os.environ, GITHUB_REF=ref, PG30_FORMAL_PAIR=marker,
                            PG30_PRO_MANIFEST_SHA256=""), patch.object(ci.p, "native_actions") as native:
                with self.assertRaisesRegex(ValueError, message):
                    ci.admission()
                native.assert_not_called()
        with patch.dict(os.environ, GITHUB_REF=FORMAL_REF, PG30_FORMAL_PAIR="411-v63",
                        PG30_PRO_MANIFEST_SHA256="a"*64):
            with self.assertRaisesRegex(ValueError, "Journal source identity"):
                ci.check_formal_selection()

    @patch.object(ci.w, "FORMAL_SLOTS", FORMAL_TEST_SLOTS)
    @patch.object(ci.p, "native_actions")
    def test_private_411_admission(self, native):
        event = self.root / "private.json"
        repo = dict(full_name=ci.PRIVATE_REPO, id=ci.PRIVATE_ID, private=True)
        data = dict(created=True, forced=False, deleted=False, ref=ci.REVIEW_REF, after="b"*40)
        with patch.dict(os.environ, GITHUB_EVENT_PATH=str(event), GITHUB_EVENT_NAME="push",
                        GITHUB_REPOSITORY=ci.PRIVATE_REPO, GITHUB_REPOSITORY_ID=str(ci.PRIVATE_ID),
                        GITHUB_RUN_ATTEMPT="1", GITHUB_SHA="b"*40, GITHUB_REF=ci.REVIEW_REF,
                        PG30_CONTROLLER_TREE="c"*40, PG30_FORMAL_PAIR="411-v63", PG30_PRO_MANIFEST_SHA256="a"*64):
            event.write_text(json.dumps(data | dict(repository=repo)))
            self.assertEqual(ci.admission(), ("blue", "green"))
            for change in (dict(private=False), dict(id=1), dict(full_name="imboy-pub/imboy")):
                event.write_text(json.dumps(data | dict(repository=repo | change)))
                with self.assertRaisesRegex(ValueError, "private controller"):
                    ci.admission()

    def test_public_legacy_formal_is_not_the_private_pair(self):
        from formal_v53 import FORMAL_REF
        cases = (
            (FORMAL_REF, ci.PUBLIC_REPO, None, True),
            (FORMAL_REF, ci.PUBLIC_REPO, "", True),
            (FORMAL_REF, ci.PUBLIC_REPO, "411-v63", False),
            (FORMAL_REF, ci.PRIVATE_REPO, None, False),
            (ci.REVIEW_REF, ci.PUBLIC_REPO, None, False),
            (ci.PAIR_REF, ci.PUBLIC_REPO, None, False),
        )
        for ref, repo, marker, expected in cases:
            env = dict(GITHUB_REF=ref, GITHUB_REPOSITORY=repo)
            if marker is not None:
                env["PG30_FORMAL_PAIR"] = marker
            with self.subTest(ref=ref, repo=repo, marker=marker), patch.dict(os.environ, env, clear=True):
                self.assertEqual(ci.public_legacy_formal(), expected)
                if expected:
                    # The legacy public formal branch is still not a paired admission.
                    self.assertFalse(ci.active())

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

    @patch.object(ci.w, "FORMAL_SLOTS", FORMAL_TEST_SLOTS)
    def test_formal_pair_requires_pro_on_each_slot(self):
        from formal_v53 import FORMAL_REF
        for ref, profile in ((FORMAL_REF, "pro"), (ci.PAIR_REF, "phase1_delivery")):
            with patch.dict(os.environ, GITHUB_REF=ref, PG30_FORMAL_PAIR="411-v63",
                            PG30_PRO_MANIFEST_SHA256="b"*64), patch.object(ci.w, "pro_contract") as check, patch.object(
                    ci.w, "verify") as verify:
                for label in ("blue", "green"):
                    ci.verify_slot_build(Path(label), label, "a"*64)
                    verify.assert_called_with(Path(label), ci.source_sha(label), "a"*64, profile=profile)
                self.assertEqual(check.call_count, 2 if profile == "pro" else 0)

    @patch.object(ci.w, "FORMAL_SLOTS", FORMAL_TEST_SLOTS)
    def test_formal_build_uses_only_reviewed_feature_pin(self):
        from formal_v53 import FORMAL_REF
        with patch.dict(os.environ, GITHUB_REF=FORMAL_REF, PG30_FORMAL_PAIR="411-v63",
                        PG30_PRO_MANIFEST_SHA256=""), patch.object(ci.subprocess, "run") as run:
            with self.assertRaisesRegex(ValueError, "Pro feature manifest"):
                ci.build_slot(ROOT, "blue", "image")
            run.assert_not_called()
            os.environ["PG30_PRO_MANIFEST_SHA256"] = "a"*64
            ci.build_slot(ROOT, "green", "image")
            self.assertEqual(run.call_args.args[0][-2:], ["--pro-manifest-sha256", "a"*64])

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

    def origin_fixture(self, same_raw=False, same_payload=False, same_cid=False):
        (self.root / "evidence").mkdir()
        env = patch.dict(os.environ, GITHUB_RUN_ID="71", GITHUB_RUN_ATTEMPT="1",
                         GITHUB_SHA="a"*40, GITHUB_REF=list(ci.REFS)[0])
        env.start()
        self.addCleanup(env.stop)
        frozen = patch.object(ci, "FROZEN", ci.hashlib.sha256(b"test").hexdigest())
        frozen.start()
        self.addCleanup(frozen.stop)
        slots = {}
        for label, token in (("blue", "b"), ("green", "c")):
            out = self.root / ("wip-" + label) / "build"
            backend = out / "backend"
            (backend / "delivery-build").mkdir(parents=True)
            (out / "input.tar").write_bytes(b"test")
            cid = ("b" if same_cid else token) * 64
            (self.root / f"build-{label}.cid").write_text(cid)
            dep = backend / "delivery-build/dependency-commits.tsv"
            dep.write_text("test" if same_raw else token)
            body = backend / "fixture"
            body.write_text("test" if same_raw or same_payload else token)
            raw = backend / "BUILD_FILES.sha256"
            raw.write_text("".join(f"{ci.p.digest(f)}  ./{f.relative_to(backend)}\n"
                                   for f in (body, dep)))
            row = {"build": {"manifest_sha256": ci.p.digest(raw)},
                   "slot_manifest": ci.deploy_copy(out, label)}
            path = ci.origin_path(label)
            ci.p.write_json(path, ci.build_origin(ROOT, "image", label, row))
            self.assertNotIn(cid, path.read_text())
            self.assertNotIn(str(self.root), path.read_text())
            row["origin_sha256"] = ci.p.digest(path)
            slots[label] = row
        return slots

    def test_separate_docker_invocations_keep_identical_build_arguments(self):
        with patch.object(ci.subprocess, "run") as run:
            outputs = [ci.build_slot(ROOT, k, "image") for k in ("blue", "green")]
        self.assertEqual(len(set(outputs)), 2)
        self.assertEqual(run.call_count, 2)
        commands = []
        for label, call in zip(("blue", "green"), run.call_args_list):
            args = call.args[0].copy()
            self.assertTrue(call.kwargs["check"])
            self.assertEqual(args.pop(args.index("--cidfile") + 1), str(self.root / f"build-{label}.cid"))
            args.remove(f"type=bind,src={self.root}/wip-{label},dst=/job")
            self.assertEqual(args[args.index("--wip-sha256") + 1], ci.FROZEN)
            self.assertEqual(args[args.index("--out") + 1], "/job/build")
            commands.append(args)
        self.assertEqual(*commands)

    def test_slot_duplicate_rejected_separately(self):
        slots = self.origin_fixture()
        for row in slots.values():
            row["slot_manifest"] = "a" * 64
        with self.assertRaisesRegex(ValueError, "duplicate slot manifests"):
            ci.distinct_artifacts(slots)

    def test_independent_builds_and_receipt_replay(self):
        slots = self.origin_fixture()
        ci.verify_origins(ROOT, "image", slots)
        with self.assertRaisesRegex(ValueError, "build origin mismatch"):
            ci.verify_origins(ROOT, "other-image", slots)
        with patch.dict(os.environ, GITHUB_RUN_ID="72"), self.assertRaisesRegex(ValueError, "origin mismatch"):
            ci.verify_origins(ROOT, "image", slots)
        ci.origin_path("blue").write_bytes(ci.origin_path("green").read_bytes())
        slots["blue"]["origin_sha256"] = ci.p.digest(ci.origin_path("blue"))
        with self.assertRaisesRegex(ValueError, "origin mismatch"):
            ci.verify_origins(ROOT, "image", slots)

    def test_identical_raw_keeps_both_origins_but_fails(self):
        slots = self.origin_fixture(same_raw=True)
        with self.assertRaisesRegex(ValueError, "identical raw builds"):
            ci.verify_origins(ROOT, "image", slots)
        self.assertTrue(all(ci.origin_path(k).is_file() for k in slots))
        self.assertFalse(ci.receipt_path().exists())

    def test_metadata_alone_is_not_a_different_payload(self):
        slots = self.origin_fixture(same_payload=True)
        with self.assertRaisesRegex(ValueError, "identical release payloads"):
            ci.verify_origins(ROOT, "image", slots)

    def test_reused_invocation_rejected(self):
        slots = self.origin_fixture(same_cid=True)
        with self.assertRaisesRegex(ValueError, "duplicate build invocation"):
            ci.verify_origins(ROOT, "image", slots)

    def test_stale_or_mutated_inputs_rejected(self):
        slots = self.origin_fixture()
        (self.root / "wip-blue/build/input.tar").write_bytes(b"changed")
        with self.assertRaisesRegex(ValueError, "origin mismatch"):
            ci.verify_origins(ROOT, "image", slots)
        with self.assertRaisesRegex(ValueError, "stale build invocation"):
            ci.build_slot(ROOT, "blue", "image")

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
            for name in ("imboy_app", "imboy_sup", "msg_journal_projector", "msg_journal_transport_client"):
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
        with self.pair_env():
            pinned = self.pinned_pair()
            live = doc | {"wip398": ci.binding(pinned)}
            ci.check_verdict(live, live, pinned)
            key = "msg_journal_transport_client"
            f.write_text("blue" + key)
            beams["green"][key] = ci.p.digest(f)
            with self.assertRaises(ValueError):
                ci.check_verdict(live, live, pinned)
        f.write_text("changed")
        with self.assertRaises(ValueError):
            ci.check_verdict(doc, doc, pair)

    def pair_env(self):
        return patch.dict(os.environ, GITHUB_REF=ci.PAIR_REF, PG30_CONTROLLER_TREE="f"*40,
                          GITHUB_RUN_ID="1", GITHUB_RUN_ATTEMPT="1", GITHUB_SHA="b"*40)

    def pinned_pair(self):
        pair = fixture()
        for label, row in pair["slots"].items():
            digest = ci.ARCHIVES[label]
            row["build"].update(wip_sha256=digest, bases=ci.w.bases_for(digest),
                                migration_pair=dict(ci.SQL398), migration_head_expected=398,
                                sql_files=768)
        return pair

    @patch.object(ci, "archives", lambda: ci.ARCHIVES)
    def test_deadline_lane_refuses_legacy_pair_even_with_new_sql(self):
        from formal_v53 import FORMAL_REF
        with self.pair_env():
            slots = self.pinned_pair()["slots"]
            ci.check_pair_builds(slots)
            self.assertEqual(ci.shared_pins(), (ci.JOURNAL_DIGEST, ci.SQL_DIGEST, ci.SQL398))
            with patch.dict(os.environ, GITHUB_REF=FORMAL_REF, PG30_FORMAL_PAIR="411-v63"):
                self.assertEqual(ci.journal_base(), ci.w.FORMAL_JOURNAL)
                self.assertNotEqual(ci.shared_pins()[0], ci.JOURNAL_DIGEST)
                self.assertNotEqual(ci.shared_pins()[1], ci.SQL_DIGEST)
                with self.assertRaisesRegex(ValueError, "Journal source identity"):
                    ci.pair_identity()
                for row in slots.values():
                    row["build"]["migration_pair"] = ci.w.FORMAL_SQL411
                with self.assertRaisesRegex(ValueError, "source or migration count"):
                    ci.check_pair_builds(slots)
                for row in slots.values():
                    row["build"].update(migration_head_expected=411, sql_files=770)
                with self.assertRaisesRegex(ValueError, "Journal build base"):
                    ci.check_pair_builds(slots)

    def test_two_archive_mounts_and_receipts(self):
        with self.pair_env(), patch.object(ci.subprocess, "run") as run:
            for label, digest in ci.ARCHIVES.items():
                ci.build_slot(ROOT, label, "image")
                args = run.call_args.args[0]
                self.assertIn(f"type=bind,src={self.root}/candidate-{label}.tar,dst=/candidate.tar,readonly", args)
                self.assertEqual(args[args.index("--wip-sha256") + 1], digest)
                self.assertEqual(ci.context()["sources"][label]["sha256"], digest)
            self.assertEqual(len(set(ci.ARCHIVES.values())), 2)
            self.assertNotEqual(ci.w.base_text(ci.ARCHIVES["blue"]), ci.w.base_text(ci.ARCHIVES["green"]))
            self.assertNotIn("wip_sha256", ci.context())

    def test_pair_migration_rejects_swap_and_drift(self):
        with self.pair_env():
            pair = self.pinned_pair()
            receipt = ci.binding(pair)
            dsl._walk_public(receipt)
            self.assertEqual(receipt["sources"], ci.sources())
            self.assertEqual(receipt["migration_files_sha256"], ci.SQL_DIGEST)
            for slot in ci.ARCHIVES:
                other = "green" if slot == "blue" else "blue"
                for key, value in (("wip_sha256", ci.ARCHIVES[other]),
                                   ("bases", ci.w.bases_for(ci.ARCHIVES[other])),
                                   ("migration_pair", {}), ("sql_files", 767),
                                   ("migration_head_expected", 397)):
                    bad = self.pinned_pair()
                    bad["slots"][slot]["build"][key] = value
                    with self.assertRaises(ValueError):
                        ci.binding(bad)
            del pair["slots"]["green"]
            with self.assertRaisesRegex(ValueError, "incomplete slot pair"):
                ci.binding(pair)

    def test_pair_rejects_cross_slot_descriptor(self):
        with self.pair_env(), patch.object(ci.w, "check_release"):
            backend = self.root / "backend"
            (backend / "delivery-build").mkdir(parents=True)
            (backend / "BUILD_FILES.sha256").write_text("sample")
            digest = ci.deploy_copy(self.root, "blue")
            ci.check_slot(self.root / "slot", "blue", digest)
            with self.assertRaisesRegex(ValueError, "wrong slot identity"):
                ci.check_slot(self.root / "slot", "green", digest)

    def test_pair_controller_rejects_other_tree_and_dirty_checkout(self):
        with self.pair_env():
            for answers in (["b"*40, ci.PUBLIC_PARENT, "", "c"*40],
                            ["b"*40, ci.PUBLIC_PARENT, "modified"], ["b"*40, "d"*40]):
                with patch.object(ci.w, "git", side_effect=answers), self.assertRaises(ValueError):
                    ci.check_controller(ROOT)

    def test_pair_rejects_only_labels_or_drifted_owner(self):
        libs = {k: self.root / k for k in ci.ARCHIVES}
        for label, lib in libs.items():
            path = lib / "imboy-1/ebin"
            path.mkdir(parents=True)
            for name in ("message_ds", "msg_journal_device_ack", "msg_journal_transport_client", "msg_journal_projector",
                         "msg_journal_decision_relay", "msg_journal_grant_coordinator",
                         "msg_journal_owned_lane", "msg_journal_route_dispatch", "msg_journal_transport_ops",
                         "msg_journal_projection_remote"):
                (path / (name + ".beam")).write_text(name)
        with self.assertRaises(ValueError):
            ci.check_backend_pair(libs)
        for name in ("message_ds", "msg_journal_device_ack", "msg_journal_transport_client"):
            (path / (name + ".beam")).write_text("second")
        ci.check_backend_pair(libs)
        (path / "msg_journal_owned_lane.beam").write_text("changed")
        with self.assertRaises(ValueError):
            ci.check_backend_pair(libs)

    def test_formal_expiry_probe_needs_both_refusals_and_clean_exit(self):
        relay = "lease_stage=relay_refused_expired\n"
        journal = "lease_stage=journal_refused_expired\n"
        failure = "lease_stage=expired_checkpoint_advanced\n"
        with patch.object(ci.subprocess, "run") as run:
            for rc, text in [(1, relay + failure), (0, relay), (0, journal), (0, failure + relay + journal),
                             (2, relay + journal), (0, "")]:
                run.return_value.returncode, run.return_value.stdout = rc, text
                with self.subTest(rc=rc, text=text), self.assertRaises(ValueError):
                    ci.require_expiry_refusal(["bash", "fixture"])
            run.return_value.returncode, run.return_value.stdout = 0, relay + journal
            ci.require_expiry_refusal(["bash", "fixture"])
            self.assertEqual(run.call_args.args[0], ["bash", "fixture", "--lease-apply"])
        with patch.object(ci, "formal_pair", return_value=False):
            self.assertNotIn("delayed_checkpoint_refused", ci.owner_evidence("image"))
        with patch.object(ci, "formal_pair", return_value=True):
            self.assertIs(ci.owner_evidence("image")["delayed_checkpoint_refused"], True)

    def test_owner_receipt_requires_success_and_stable_pair(self):
        import migrate_v53
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            source = root / "wip-blue/build/work/imboy"
            script = source / "test/acceptance/delivery/pg30v52/owner_remote.sh"
            script.parent.mkdir(parents=True)
            files = {}
            for path in (script, script.with_suffix(".erl"), script.with_name("pg30_slot_authority.erl")):
                path.write_text("fixture")
                files["imboy/" + str(path.relative_to(source))] = ci.p.digest(path)
            receipt = dict(container_id="pg", system_identifier="system", image_id="image")
            (root / "migration-receipt.json").write_text(json.dumps(receipt))
            (root / "evidence").mkdir()
            result = root / "evidence/owner-handoff.json"
            env = dict(PG30_ROOT=td, PG30_OWNED_DIR=td, GITHUB_WORKSPACE=td, GITHUB_ENV=str(root / "env"),
                       PG30_PAIR_SHA256="b"*64, GITHUB_REF=ci.PAIR_REF)
            with (patch.dict(os.environ, env), patch.object(ci.p, "git_candidate"),
                  patch.object(ci.p, "admission"), patch.object(ci, "check_migration"),
                  patch.object(migrate_v53, "owned_fixture", return_value=(root, receipt)),
                  patch.object(ci.w, "archive_inputs", return_value=files),
                  patch.object(ci, "verify_pair") as verify, patch.object(ci.subprocess, "run") as run):
                run.return_value.stdout = "incomplete"
                with self.assertRaises(ValueError):
                    ci.owner_gate()
                self.assertFalse(result.exists())
                run.return_value.stdout = "REMOTE_SIGNED_HANDOFF_OK\n"
                verify.side_effect = [1, 2, 1, 1, 1]
                with self.assertRaises(ValueError):
                    ci.owner_gate()
                self.assertFalse(result.exists())
                ci.owner_gate()
                proof = json.loads(result.read_text())
                self.assertEqual(proof["ownership_contract"], "NOT_ATTESTED")
                self.assertEqual(proof["pair_sha256"], env["PG30_PAIR_SHA256"])
                key, value = (root / "env").read_text().strip().split("=")
                self.assertEqual(key, "PG30_HANDOFF_SHA256")
                with patch.dict(os.environ, {key: value}):
                    self.assertEqual(ci.check_owner_evidence("image"), value)
                    with self.assertRaises(ValueError):
                        ci.check_owner_evidence("other-image")
                    with patch.dict(os.environ, PG30_PAIR_SHA256="a" * 64):
                        with self.assertRaises(ValueError):
                            ci.check_owner_evidence("image")
                    result.write_text(json.dumps(proof | {"ownership_contract": "ATTESTED"}))
                    with self.assertRaises(ValueError):
                        ci.check_owner_evidence("image")
                script.write_text("changed")
                with self.assertRaises(ValueError):
                    ci.owner_gate()
                self.assertEqual(run.call_count, 3)

    def test_owner_sources_are_separate_from_native_r2(self):
        self.assertEqual(ci.w.bases_for(ci.ARCHIVES["green"]), ci.w.PAIR_BASES)
        self.assertEqual(ci.w.bases_for(ci.ARCHIVES["blue"]),
                         dict(ci.w.PAIR_BASES, imboy=ci.PRE_REBASE))
        self.assertNotEqual(ci.w.PAIR_BASES["journal"], ci.w.BASES["journal"])
        self.assertEqual(ci.w.bases_for("0" * 64), ci.w.BASES)
        with patch.dict(os.environ, GITHUB_REF="refs/heads/ci/pg30-wip398-native-r2"):
            with self.assertRaises(ValueError):
                ci.owner_gate()

    def test_workflows_keep_archives_private_and_require_frozen_input(self):
        for filename, label in (("v53-native-preflight", "native-r2"), ("x64-dualslot-rehearsal", "dualslot-r5")):
            text = (ROOT / f".github/workflows/pg30-{filename}.yml").read_text()
            if label == "dualslot-r5":
                text = (ROOT / ".github/workflows/pg30-rehearsal-job.yml").read_text()
            self.assertIn("refs/heads/ci/pg30-wip398-" + label, text)
            if label == "native-r2":
                self.assertIn("vars.PG30_WIP398_SHA256", text)
            else:
                self.assertIn("vars[github.ref == '" + ci.REVIEW_REF +
                              "' && 'PG30_411_CONTROLLER_TREE' || 'PG30_WIP398_CONTROLLER_TREE']", text)
                self.assertNotIn("secrets.PG30_WIP398_ARCHIVE_URL", text)
                self.assertLess(text.index("--check-pair"), text.index("Install auxiliary"))
                for slot, digest in ci.ARCHIVES.items():
                    self.assertIn(f"secrets.PG30_WIP398_{slot.upper()}_ARCHIVE_URL", text)
                    self.assertIn(f"vars.PG30_411_{slot.upper()}_OCI", text)
                    self.assertIn("expected=" + digest, text)
                    self.assertIn(f"candidate-{slot}.tar\\n' \"$expected\" | sha256sum -c -", text)
            bases_key = "secrets.PG30_WIP398_BASES_URL"
            self.assertLess(text.index("--format=%P HEAD"), text.index(bases_key))
            self.assertIn(ci.PUBLIC_PARENT, text)
            if label == "native-r2":
                self.assertIn("--max-filesize 1645467 ", text)
            else:
                self.assertIn("limit=663207", text)
                self.assertIn("vars.PG30_411_BASES_OCI", text)
                self.assertIn("ghcr_411_lane.sh inputs", text)
                self.assertIn('--max-filesize "$limit"', text)
            if label == "native-r2":
                self.assertIn('candidate.tar\\n\' "$PG30_WIP398_SHA256" | sha256sum -c -', text)
            self.assertRegex(ci.CONTENT, "^[0-9a-f]{64}$")
            pack = ("f2940917ebfe370878cd5840d5c54f90929850ebfb646fd44a885282da8e177c"
                    if label == "native-r2" else
                    "ea1ec7c79c96043883a9fc27b4cbbbc1c7d325c979c2cd42ed867771c021ad9d")
            self.assertIn(pack, text)
            self.assertLess(text.index("sha256sum -c -"), text.index("index-pack --strict --stdin"))
            self.assertLess(text.index("index-pack --strict --stdin"), text.index("Verify Ubuntu"))
            self.assertIn('python3 -B "$lane/ci_wip398.py"', text)
            self.assertIn('build="$PG30_ROOT/wip-blue/build/work/imboy"', text)
            self.assertIn("github.event.created", text)
            self.assertIn("github.run_attempt == 1", text)
            self.assertNotIn("workflow_dispatch", text)
            uploads = text.split("uses: actions/upload-artifact@", 1)[1]
            self.assertIn("wip398-binding.json", uploads)
            if label == "dualslot-r5":
                self.assertIn("owner-handoff.json", uploads)
                self.assertLess(text.index("--owner-gate"), text.index("Run non-stop dual-slot"))
                for slot in ("blue", "green"):
                    self.assertIn(f"wip398-origin-{slot}.json", uploads)
                self.assertNotIn(".cid", uploads)
            for private in ("candidate.tar", "candidate-blue.tar", "candidate-green.tar", ".private.", "ARCHIVE_URL", "PG30_ROOT"):
                self.assertNotIn(private, uploads)
