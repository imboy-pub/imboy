"""Offline tests only. No native, migration or runner attestations."""
import hashlib
import json
import os
import shutil
import subprocess
import tarfile
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import wip398 as w


class BindingTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.roots = {k: self.root / k for k in w.BASES}
        for root in self.roots.values():
            root.mkdir()
            (root / "tracked").write_text("working bytes")
            (root / "new").write_text("untracked")
        self.approved = {"journal/new", "imboy/new"}

    @staticmethod
    def git(root, *args):
        if args[0] == "rev-parse":
            return str(root) if args[-1] == "--show-toplevel" else w.BASES[root.name]
        return "new\0" if "--others" in args else "tracked\0"

    @patch.object(w, "check_sql", lambda names: None)
    def test_freeze(self):
        def pack(name):
            with patch.object(w, "git", self.git):
                return w.freeze(self.roots, self.approved, self.root / name)["sha256"]
        first = pack("one")
        self.assertEqual(first, pack("two"))
        (self.roots["journal"] / "new").write_text("different")
        self.assertNotEqual(first, pack("three"))
        with self.assertRaises(ValueError):
            w.archive_inputs(self.root / "three", first)
        files = w.archive_inputs(self.root / "one", first)
        self.assertEqual(files["imboy/tracked"], hashlib.sha256(b"working bytes").hexdigest())

    def test_only_reviewed_blue_erlang_delta_is_applied(self):
        root = self.roots["imboy"]
        (root / "src").mkdir()
        sha = lambda data: hashlib.sha256(data).hexdigest()
        keys = [f"imboy/src/m{i}.erl" for i in range(91)]
        green = {k: sha(b"green") for k in keys}
        blue = {k: sha(b"blue") for k in keys[:-1]}
        for key in keys:
            (root / key[6:]).write_bytes(b"green")
        with tarfile.open(self.root / "candidate-blue.tar", "w") as tar:
            for key in blue:
                w.add_bytes(tar, key, b"blue")
        files = {k: (v, False) for k, v in green.items()}
        files["journal/source"] = ("current", False)
        expected = sha(json.dumps({**blue, keys[-1]: "absent"}, sort_keys=True).encode())
        with patch.object(w, "archive_inputs", side_effect=[blue, green] * 3):
            with self.assertRaisesRegex(ValueError, "unreviewed blue"):
                w.historical_blue(self.root, root, files, {})
            with patch.object(w, "BLUE_DELTA", expected):
                result, pinned = w.slot_inputs(self.roots, files, {}, self.root)
                self.assertEqual(result["journal/source"], ("current", False))
                self.assertNotIn(keys[-1], result)
                self.assertIn(keys[-1], files)
                self.assertEqual(pinned[keys[0]], (b"blue", False))
                (root / "src/m0.erl").write_bytes(b"local")
                with self.assertRaisesRegex(ValueError, "green source drift"):
                    w.historical_blue(self.root, root, files, {})

    def test_integration_reads_only_reviewed_changes(self):
        root = self.roots["imboy"]
        head, main, tree = "a"*40, "b"*40, "c"*40
        raw = ":100644 100755 old new M\0tracked\0:000000 100644 zero added A\0added\0"

        def git(repo, *args):
            return {"rev-parse": head if args[-1] == "HEAD" else main, "merge-tree": tree,
                    "diff": "", "diff-tree": raw}[args[0]]

        def blob(cmd):
            return {"old": b"working bytes", "new": b"updated", "added": b"migration"}[cmd[-1]]

        with patch.object(w, "git", git), patch.object(subprocess, "check_output", blob):
            self.assertEqual(w.integration_blobs(root, head, main, tree),
                             {"imboy/tracked": (b"updated", True), "imboy/added": (b"migration", False)})
            self.assertFalse((root / "added").exists())
            with self.assertRaisesRegex(ValueError, "preview mismatch"):
                w.integration_blobs(root, head, main, "d"*40)
            (root / "tracked").write_text("local edits")
            with self.assertRaisesRegex(ValueError, "overlaps"):
                w.integration_blobs(root, head, main, tree)
            self.assertEqual((root / "tracked").read_text(), "local edits")

    def test_committed_journal_reads_blobs_without_touching_wip(self):
        root = self.roots["journal"]
        w.git(root, "init", "-q")
        (root / "tracked").chmod(0o755)
        w.git(root, "add", "tracked")
        tree = w.git(root, "write-tree")
        (root / "tracked").write_bytes(b"experimental")
        with patch.object(w, "FORMAL_JOURNAL", tree), patch.object(w, "FORMAL_JOURNAL_TREE", tree):
            self.assertEqual(w.committed_journal(root, tree), {"journal/tracked": (b"working bytes", True)})
            with self.assertRaises(ValueError):
                w.committed_journal(root, "0"*40)
        self.assertEqual((root / "tracked").read_bytes(), b"experimental")
        with patch.object(w, "git", self.git), patch.object(w, "check_sql"):
            with self.assertRaisesRegex(ValueError, "requires formal"):
                w.freeze(self.roots, self.approved, self.root / "invalid.tar", journal_from_commit=True)

    def test_unreviewed_or_external_input(self):
        with patch.object(w, "git", self.git):
            with self.assertRaisesRegex(ValueError, "reviewed"):
                w.inputs(self.roots, set())
            f = self.roots["journal"] / "new"
            f.unlink()
            f.symlink_to("../imboy/new")
            with self.assertRaisesRegex(ValueError, "link"):
                w.inputs(self.roots, self.approved)

    def test_formal_411_sql_requires_exact_successors(self):
        old = {f"{i:08d}_fixture.{side}.sql" for i in range(14, 397) for side in ("up", "down")}
        extra = {f"{name}.{side}.sql" for name in ("00000410_direct_staging_reclaim", w.MIGRATION411)
                 for side in ("up", "down")}
        names = old | extra
        w.check_sql(names, migration=w.MIGRATION411)
        for bad in (names | {w.MIGRATION + ".up.sql"}, names - {w.MIGRATION411 + ".down.sql"},
                    old | {n.replace("00000410", "00000409") for n in extra}):
            with self.assertRaisesRegex(ValueError, "410 and 411"):
                w.check_sql(bad, migration=w.MIGRATION411)
        with self.assertRaises(ValueError):
            w.check_sql(names)

    def test_migrations(self):
        names = {f"{i:08d}_fixture.{s}.sql" for i in range(1, 398) for s in ("up", "down")}
        with self.assertRaises(ValueError):
            w.check_sql(names)
        names.update(f"{w.MIGRATION}.{s}.sql" for s in ("up", "down"))
        w.check_sql(names)
        with self.assertRaises(ValueError):
            w.check_sql(names | {"00000399_next.up.sql"})
        with self.assertRaises(ValueError):
            w.check_sql(names - {w.MIGRATION + ".down.sql"})

    def test_formal_migrations_match_both_build_and_release(self):
        source, app = self.roots.values()
        names = [f"{i:08d}_fixture.{side}.sql" for i in range(1, 384) for side in ("up", "down")]
        names.extend(f"{prefix}.{side}.sql" for prefix in
                     ("00000410_direct_staging_reclaim", w.MIGRATION411) for side in ("up", "down"))
        files = {}
        for name in names:
            for root in (source, app):
                path = root / "priv/migrations" / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text(name)
            files["imboy/priv/migrations/" + name] = w.digest(path)
        self.assertEqual((w.MIGRATION411, 770), w.verify_migrations(files, source, app, "pro"))
        with self.assertRaises(ValueError):
            w.verify_migrations(files, source, app, "phase1_delivery")
        for root in (source, app):
            path = root / "priv/migrations" / names[-1]
            path.write_text("stale")
            with self.assertRaisesRegex(ValueError, "corpus mismatch"):
                w.verify_migrations(files, source, app, "pro")
            path.write_text(names[-1])

    def test_sql_bytes(self):
        sql = self.root / "test.sql"
        sql.write_text("original")
        files = {"imboy/priv/migrations/test.sql": w.digest(sql)}
        with patch.object(w, "check_sql"):
            self.assertEqual(1, w.verify_sql(files, self.root))
            sql.write_text("replaced")
            with self.assertRaises(ValueError):
                w.verify_sql(files, self.root)

    def test_receipt(self):
        sha = "1" * 64
        data = ("BUILD_FORMAT=PG30_WIP_398\nWIP_SHA256=" + sha + "\nOS_ID=ubuntu\n"
                "OS_VERSION_ID=24.04\nARCH=x86_64\nOTP_VERSION=29.2.1\nERTS_VERSION=17.1.4\n"
                "PRODUCT_PROFILE=phase1_delivery\nBUILD_TEST_STATUS=NOT_RUN\nBACKEND_VERSION=1.2\n")
        self.assertEqual("1.2", w.check_receipt(data, sha))
        old_pro = data.replace("phase1_delivery", "pro")
        pro = old_pro.replace("PG30_WIP_398", "PG30_WIP_411")
        self.assertEqual("1.2", w.check_receipt(pro, sha, profile="pro"))
        for raw, profile in ((old_pro, "pro"), (data, "pro"), (pro, "phase1_delivery"),
                             (pro.replace("=pro", "=other"), "other"),
                             (data + "PRODUCT_PROFILE=pro\n", "pro")):
            with self.subTest(profile=profile), self.assertRaises(ValueError):
                w.check_receipt(raw, sha, profile=profile)
        for bad in [data.replace(sha, "2"*64), data.replace("x86_64", "arm64"),
                    data.replace("29.2.1", "29.2"), data + "SOURCE_SHA=abcd\n", data * 2]:
            with self.assertRaises(ValueError):
                w.check_receipt(bad, sha)

    def check_formal_freeze(self, source, pin, expected):
        roots = dict(self.roots, imboy=source)
        heads = {"imboy": "a"*40, "journal": "b"*40}
        archive = self.root / "formal.tar"

        def git(root, *args):
            if args[0] == "rev-parse":
                return str(root) if args[-1] == "--show-toplevel" else heads[root.name]
            if "--others" in args:
                return ""
            return "\0".join(str(f.relative_to(root)) for f in root.rglob("*") if f.is_file())

        with patch.object(w, "git", git), patch.object(w, "check_sql"), patch.object(w, "check_formal_sources"):
            for bad in [("a"*40, "c"*40, pin), ("a"*40, "b"*40, "0"*64)]:
                with self.assertRaises(ValueError):
                    w.freeze(roots, set(), archive, formal=bad)
                self.assertFalse(archive.exists())
            result = w.freeze(roots, set(), archive, formal=(*heads.values(), pin))
            frozen = self.root / "committed.tar"
            blobs = {"journal/tracked": (b"reviewed", True)}
            with patch.object(w, "committed_journal", return_value=blobs):
                w.freeze(roots, set(), frozen, formal=(*heads.values(), pin), journal_from_commit=True)
            merged = self.root / "merged.tar"
            preview = ("d"*40, "e"*40)
            with patch.object(w, "committed_journal", return_value=blobs), patch.object(
                    w, "integration_blobs", return_value={"imboy/added": (b"migration", False)}):
                receipt = w.freeze(roots, set(), merged, formal=(*heads.values(), pin),
                                   journal_from_commit=True, integration=preview)
            self.assertEqual(receipt["integration_tree"], preview[1])
            with tarfile.open(merged) as tar:
                self.assertEqual(tar.extractfile("imboy/added").read(), b"migration")
                self.assertEqual(tar.extractfile("journal/tracked").read(), b"reviewed")
            with tarfile.open(frozen) as tar:
                self.assertEqual(tar.extractfile("journal/tracked").read(), b"reviewed")
                self.assertEqual(tar.getmember("journal/tracked").mode, 0o755)
                self.assertNotIn("journal/new", tar.getnames())
        self.assertEqual(result["stage"], "SOURCE_ONLY")
        self.assertEqual(result["contract_hash"], expected)
        self.assertEqual(result["manifest_sha256"], pin)
        with tarfile.open(archive) as tar:
            self.assertEqual(tar.extractfile("BASES").read().decode(),
                             "".join(f"{k} {v}\n" for k,v in heads.items()))
        with self.assertRaisesRegex(ValueError, "base mismatch"):
            w.archive_inputs(archive, result["sha256"])

    @unittest.skipUnless(shutil.which("erlc") and shutil.which("erl"), "requires Erlang/OTP on PATH")
    def test_runtime_feature_probe_with_real_otp(self):
        import dualslot_x64 as dual
        from formal_v53 import FORMAL_REF
        g = w.feature_generator()
        header = self.root / "generated/imboy_product_features.hrl"
        header.parent.mkdir()
        with patch.dict(os.environ, GITHUB_REF=FORMAL_REF, PG30_FORMAL_PAIR="411-v63",
                        PG30_PRO_MANIFEST_SHA256="a"*64):
            self.assertIn("imboy_feature", dual.ci.runtime_modules())
            with self.assertRaisesRegex(ValueError, "runtime feature contract"):
                dual._product_probe(None)
            for selected in (["rtc"], []):
                manifest = g.read_manifest(g.ROOT / "config/product-feature-manifest.json")
                manifest.update(profile="pro", selected_features=selected)
                contract = g.validate(manifest, g.source_catalog(g.ROOT))
                header.write_text(g.render(contract)[g.ROOT / "include" / header.relative_to(self.root)])
                subprocess.run(["erlc", "-o", self.root, "-I", self.root, "-I", g.ROOT / "include",
                                g.ROOT / "src/lib/imboy_feature.erl"], cwd=self.root, check=True)
                for digest in (contract["manifest_hash"], "sha256:" + "0"*64):
                    product = dict(manifest_sha256="a"*64, contract_hash=digest)
                    probe = dual._product_probe(dict(product_contract=product))
                    expr = ("true = imboy_feature:compiled(rtc), try N = node()" + probe +
                            ", halt(0) catch error:{badmatch,_} -> halt(2) end.")
                    run = subprocess.run(["erl", "+S", "2:2", "-noshell", "-pa", self.root,
                                          "-eval", expr], cwd=self.root)
                    self.assertEqual(run.returncode, 0 if selected and digest == contract["manifest_hash"] else 2)
        with patch.dict(os.environ, GITHUB_REF=dual.ci.PAIR_REF):
            self.assertNotIn("imboy_feature", dual.ci.runtime_modules())
            self.assertEqual(dual._product_probe(None), "")

    @unittest.skipUnless(shutil.which("erlc") and shutil.which("erl"), "requires Erlang/OTP on PATH")
    def test_pro_compiler_inputs_and_real_packaged_beam(self):
        g = w.feature_generator()
        source = self.root / "work/imboy"
        meta = self.root / "backend/delivery-build"
        ebin = self.root / "backend/lib/imboy-test/ebin"
        for path in (meta, ebin, source / "include/generated", source / "config", source / "src/lib"):
            path.mkdir(parents=True)
        for name in ("imboy_feature", "imboy_plugin_registry", "imboy_policy_catalog"):
            rel = f"src/lib/{name}.erl"
            shutil.copyfile(g.ROOT / rel, source / rel)
        recipe = source / "config/product-feature-manifest.json"
        manifest = g.read_manifest(g.ROOT / "config/product-feature-manifest.json")
        # Synthetic recipe only. Never install it in a workspace or pin it as an approved product.
        manifest.update(profile="pro", selected_features=["rtc"])
        recipe.write_text(json.dumps(manifest))
        shutil.copyfile(recipe, meta / recipe.name)
        pin = w.digest(recipe)
        contract = g.validate(manifest, g.source_catalog(source))
        for path, text in g.render(contract).items():
            if path.parent == g.ROOT / "include/generated":
                (source / "include/generated" / path.name).write_text(text)
        header = source / "include/generated/imboy_product_features.hrl"
        self.check_formal_freeze(source, pin, contract["manifest_hash"])
        shutil.copyfile(header, meta / header.name)
        compile_args = ["erlc", "-o", ebin, "-I", source / "include", "-I", g.ROOT / "include",
                        source / "src/lib/imboy_feature.erl"]
        subprocess.run(compile_args, check=True, cwd=self.root)
        self.assertEqual(w.pro_contract(self.root, pin, "erl")["contract_hash"], contract["manifest_hash"])
        with self.assertRaises(ValueError):
            w.pro_contract(self.root, "0"*64, "erl")
        subprocess.run(compile_args[:3] + compile_args[5:], check=True, cwd=self.root)
        with self.assertRaisesRegex(ValueError, "compiled Pro"):
            w.pro_contract(self.root, pin, "erl")
        header.write_text("stale")
        with self.assertRaisesRegex(ValueError, "compiler input"):
            w.pro_contract(self.root, pin, "erl")

    def test_beams(self):
        left, right = self.roots.values()
        for root in (left, right):
            (root / "a.beam").write_bytes(b"module")
        self.assertEqual(1, w.check_beams(left, right))
        (right / "a.beam").write_bytes(b"stale")
        with self.assertRaises(ValueError):
            w.check_beams(left, right)

    def test_build_requires_native_actions_before_execution(self):
        with patch.object(w.prep, "native_actions", side_effect=ValueError("native required")), \
                patch.object(w.subprocess, "run") as command:
            with self.assertRaisesRegex(ValueError, "native"):
                w.build(self.root / "missing.tar", "0" * 64, self.root / "output")
            command.assert_not_called()

    def test_unlisted_release_file(self):
        (self.root / "BUILD_FILES.sha256").write_text("")
        with self.assertRaisesRegex(ValueError, "file set"):
            w.check_release(self.root)

    def test_input_drift(self):
        path = self.root / "sample.tar"
        with w.tarfile.open(path, "w") as archive:
            w.add_bytes(archive, "imboy/tracked", b"working bytes")
        f = self.roots["imboy"] / "tracked"
        files = {"imboy/tracked": w.digest(f)}
        w.check_work(self.root, files, path)
        f.chmod(0o755)
        with self.assertRaisesRegex(ValueError, "drift"):
            w.check_work(self.root, files, path)

    def test_manifest_digest_must_be_independent(self):
        out = self.root / "out"
        (out / "backend").mkdir(parents=True)
        (out / "backend/BUILD_FILES.sha256").write_text("other build")
        with patch.object(w.prep, "native_actions"):
            with self.assertRaisesRegex(ValueError, "artifact manifest"):
                w.verify(out, "0" * 64, "1" * 64)
