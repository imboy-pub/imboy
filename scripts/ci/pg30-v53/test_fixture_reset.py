"""Offline contracts for the owned fixture reset between rehearsal and formal lane."""
import io
import json
import os
import shutil
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

import fixture_reset_v53 as reset_mod
import migrate_v53 as migration
import prepare_v53 as prep

SYSTEM_ID = "7394859305218624571"
ADMIN_PW = "a" * 48
EXT_NAMES = ["pgcrypto", "pg_jieba", "timescaledb", "vector", "postgis", "pg_trgm",
             "btree_gin", "btree_gist", "citext", "unaccent", "intarray", "pg_stat_statements"]


def ext_versions_map():
    out = {n: "1.0" for n in EXT_NAMES}
    out.update(prep.EXT_VERSIONS)
    return out


class FakeSQL:
    """Scripted owned-fixture SQL: only the exact reset queries are admitted."""

    def __init__(self, *, schema_state="413|false\n", identity=SYSTEM_ID, started="2026-12-30 00:00:00+00",
                 ext_versions=None):
        self.database = 1
        self.projector = 1
        self.runtime = 1
        self.schema_state = schema_state
        self.identity = identity
        self.started = started
        self.queries = []
        self.postmaster_after = started
        self.ext_versions = dict(ext_versions or ext_versions_map())
        self.ext_installed = False

    def __call__(self, query, db="postgres"):
        self.queries.append((db, query))
        if ("public." in query and "pg_control_system()" not in query
                and db != prep.PG_DB):
            raise ValueError("owned fixture reset SQL exited 3")
        if query.startswith("BEGIN;CREATE EXTENSION IF NOT EXISTS "):
            self.ext_installed = True
            return ""
        if query.startswith("SELECT name, default_version, default_version FROM pg_available_extensions"):
            return "".join(f"{n}|{self.ext_versions[n]}|{self.ext_versions[n]}\n" for n in sorted(self.ext_versions))
        if query.startswith("SELECT e.extname, e.extversion, a.default_version FROM pg_extension e"):
            if not self.ext_installed:
                return ""
            return "".join(f"{n}|{self.ext_versions[n]}|{self.ext_versions[n]}\n" for n in sorted(self.ext_versions))
        if "FROM pg_control_system()" in query and "current_database()" in query:
            return f"postgres|{self.identity}\n"
        if "SELECT system_identifier::text FROM pg_control_system()" in query:
            return self.identity + "\n"
        if "SELECT pg_postmaster_start_time()" in query:
            return (self.started if sum("pg_postmaster_start_time" in q for _, q in self.queries) == 1
                    else self.postmaster_after) + "\n"
        if "FROM public.schema_migrations" in query:
            return self.schema_state
        if f"DROP DATABASE {prep.PG_DB} WITH (FORCE)" in query:
            self.database = 0
            return ""
        if query == f"CREATE DATABASE {prep.PG_DB}":
            self.database = 1
            return ""
        if query == "SELECT current_database()":
            return prep.PG_DB + "\n"
        if query == "SELECT to_regclass('public.schema_migrations') IS NULL":
            return "t\n"
        if f"DROP ROLE {reset_mod.PROJECTOR_ROLE}" in query:
            self.projector = 0
            return ""
        if f"DROP ROLE {migration.RUNTIME_ROLE}" in query:
            self.runtime = 0
            return ""
        if query.startswith("DROP OWNED BY "):
            return ""
        if "FROM pg_database WHERE datname" in query:
            return f"{self.database}\n"
        if f"FROM pg_roles WHERE rolname='{reset_mod.PROJECTOR_ROLE}'" in query:
            return f"{self.projector}\n"
        if f"FROM pg_roles WHERE rolname='{migration.RUNTIME_ROLE}'" in query:
            if "NOT (rolsuper" in query:
                return "t\n"
            return f"{self.runtime}\n"
        if "SELECT count(*) FROM public." in query:
            return "0\n"
        raise AssertionError(f"unexpected SQL: {query}")


class DropRehearsedFixture(unittest.TestCase):
    def test_drops_only_owned_database_and_fixture_roles(self):
        sql = FakeSQL()
        reset_mod.drop_rehearsed_fixture(sql, SYSTEM_ID)
        mutations = [q for _, q in sql.queries if q.startswith(("DROP ", "CREATE DATABASE "))]
        self.assertEqual(mutations, [
            f"DROP DATABASE {prep.PG_DB} WITH (FORCE)",
            f"DROP OWNED BY {reset_mod.PROJECTOR_ROLE}",
            f"DROP ROLE {reset_mod.PROJECTOR_ROLE}",
            f"DROP OWNED BY {migration.RUNTIME_ROLE}",
            f"DROP ROLE {migration.RUNTIME_ROLE}",
            f"CREATE DATABASE {prep.PG_DB}",
        ])
        self.assertEqual(sql.database, 1)
        self.assertTrue(all(db in ("postgres", prep.PG_DB) for db, _ in sql.queries))

    def test_refuses_every_unexpected_pre_state(self):
        cases = (("identity", dict(identity="1" * 19), "owned PG target identity changed"),
                 ("schema", dict(schema_state="411|false\n"), "not clean 413"),
                 ("dirty", dict(schema_state="413|true\n"), "not clean 413"))
        for label, kwargs, message in cases:
            with self.subTest(case=label), self.assertRaisesRegex(ValueError, message):
                reset_mod.drop_rehearsed_fixture(FakeSQL(**kwargs), SYSTEM_ID)
        for attr, message in (("database", "absent before reset"), ("projector", "projector role is absent"),
                              ("runtime", "runtime role is absent")):
            sql = FakeSQL()
            setattr(sql, attr, 0)
            with self.subTest(absent=attr), self.assertRaisesRegex(ValueError, message):
                reset_mod.drop_rehearsed_fixture(sql, SYSTEM_ID)
            self.assertFalse([q for _, q in sql.queries if q.startswith("DROP ")])

    def test_accepts_unified_head_and_refuses_mismatched_states(self):
        sql = FakeSQL(schema_state="414|false\n")
        reset_mod.drop_rehearsed_fixture(sql, SYSTEM_ID, 414)
        self.assertEqual(sql.database, 1)
        cases = (("stale_413_corpus", FakeSQL(schema_state="413|false\n"), 414, "not clean 414"),
                 ("dirty", FakeSQL(schema_state="414|true\n"), 414, "not clean 414"),
                 ("legacy_default_head", FakeSQL(schema_state="414|false\n"), None, "not clean 413"))
        for label, fake, head, message in cases:
            with self.subTest(case=label), self.assertRaisesRegex(ValueError, message):
                if head is None:
                    reset_mod.drop_rehearsed_fixture(fake, SYSTEM_ID)
                else:
                    reset_mod.drop_rehearsed_fixture(fake, SYSTEM_ID, head)

    def test_refuses_identity_change_after_drop(self):
        sql = FakeSQL()
        original = sql.__call__

        def changed(query, db="postgres"):
            if "SELECT system_identifier::text FROM pg_control_system()" in query:
                return "9" * 19 + "\n"
            return original(query, db)
        with self.assertRaisesRegex(ValueError, "identity changed during reset"):
            reset_mod.drop_rehearsed_fixture(changed, SYSTEM_ID)


class ArchiveEvidence(unittest.TestCase):
    def test_moves_exact_artifacts_and_requires_fresh_directory(self):
        with tempfile.TemporaryDirectory() as tmp:
            use = Path(tmp)
            for name in reset_mod.ARCHIVED:
                (use / name).write_text("old-" + name)
            archive = use / reset_mod.ARCHIVE_DIR
            reset_mod.archive_evidence(use, archive)
            self.assertEqual(archive.stat().st_mode & 0o777, 0o700)
            for name in reset_mod.ARCHIVED:
                self.assertFalse((use / name).exists())
                self.assertEqual((archive / name).read_text(), "old-" + name)
            with self.assertRaisesRegex(ValueError, "fresh reset archive directory"):
                reset_mod.archive_evidence(use, archive)

    def test_refuses_missing_or_symlinked_artifact(self):
        with tempfile.TemporaryDirectory() as tmp:
            use = Path(tmp)
            for name in reset_mod.ARCHIVED:
                (use / name).write_text("old")
            (use / "migration-receipt.json").unlink()
            (use / "migration-receipt.json").symlink_to(use / "pg-app-password")
            with self.assertRaisesRegex(ValueError, "expected a regular non-symlink file"):
                reset_mod.archive_evidence(use, use / reset_mod.ARCHIVE_DIR)


def fresh_receipt(**overrides):
    doc = {"stage": "MIGRATED_AND_SEEDED_FIXTURE_ONLY", "backend_head": prep.BACKEND,
           "migration_head": 413, "dirty": False, "runtime_role_non_superuser": True,
           "runtime_c2g_fence_acl_verified": True, "witness_verifier": "installed_vector_verified",
           "system_identifier": SYSTEM_ID, "container_id": "c" * 64, "bridge_id": "bridge-1"}
    doc.update(overrides)
    return doc


class ResetEndToEnd(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        root = Path(self.tmp.name)
        self.root = root
        self.job = root / "job"
        self.job.mkdir()
        self.owned = root / "owned"
        self.owned.mkdir()
        (self.owned / "pg-bootstrap-password").write_text(ADMIN_PW + "\n")
        (self.owned / "pg-bootstrap-password").chmod(0o600)
        for name in reset_mod.ARCHIVED:
            (self.owned / name).write_text("old-" + name)
        self.psql = root / "psql"
        self.psql.write_text("")
        (self.job / "otp").mkdir()
        self.escript = self.job / "otp" / "escript"
        self.escript.write_text("")
        self.repo = root / "repo"
        (self.repo / "scripts/ci").mkdir(parents=True)
        (self.repo / prep.STOCK_PINS).write_text(json.dumps({"extensions": EXT_NAMES}))
        # Synthetic legacy-413 corpus: drop_rehearsed_fixture/reset derive the expected
        # head from the repo (migration_expectation.expected_head); every pre-existing
        # E2E case keeps the historical 413 fixture semantics.
        (self.repo / "priv" / "migrations").mkdir(parents=True)
        for _name in ("00000412_billing_group_id", "00000413_projection_witness"):
            (self.repo / "priv" / "migrations" / f"{_name}.up.sql").write_text("")
        (root / "build").mkdir()
        self.sql = FakeSQL()
        self.sql_env = {"PG30_ROOT": str(self.job)}
        self.migrated = []

    def _clear_owned(self):
        archive = self.owned / reset_mod.ARCHIVE_DIR
        if archive.exists():
            shutil.rmtree(archive)
        for name in reset_mod.ARCHIVED:
            path = self.owned / name
            if path.exists() or path.is_symlink():
                path.unlink()

    def _run(self, *, receipt=None, fail_migrate=None, postmaster_after=None):
        receipt = receipt or fresh_receipt()
        self._clear_owned()
        for name in reset_mod.ARCHIVED:
            (self.owned / name).write_text("old-" + name)
        self.sql = FakeSQL()
        if postmaster_after is not None:
            self.sql.postmaster_after = postmaster_after
        psql_path = Path(self.psql).resolve()
        reset_mod_admin_sql = reset_mod.admin_sql

        def fake_admin_sql(psql, port, password, env):
            self.assertEqual(psql, psql_path)
            self.assertEqual(password, ADMIN_PW)
            return self.sql

        def fake_migrate(args):
            self.migrated.append(args)
            prep.write_private(args.owned / "pg-app-password", "b" * 48 + "\n")
            prep.write_private(args.owned / "migration.private.log", "private\n")
            prep.write_json(args.owned / "migration-receipt.json", receipt)
            if fail_migrate is not None:
                raise fail_migrate

        args = SimpleNamespace(repo=self.repo, build=self.root / "build", owned=self.owned,
                               psql=self.psql, escript=self.escript)
        with mock.patch.object(reset_mod, "PSQL", psql_path), \
                mock.patch.object(reset_mod, "admin_sql", fake_admin_sql), \
                mock.patch.object(prep, "git_candidate", return_value=self.repo), \
                mock.patch.object(prep, "admission", return_value=mock.Mock()), \
                mock.patch.object(migration, "owned_fixture",
                                  return_value=(self.owned, {"port": 55432, "system_identifier": SYSTEM_ID,
                                                             "container_id": "c" * 64, "bridge_id": "bridge-1",
                                                             "ext_versions": ext_versions_map()})), \
                mock.patch.object(migration, "build_live_fixture", side_effect=fake_migrate), \
                mock.patch.dict(os.environ, self.sql_env):
            return reset_mod.reset(args, self.job)

    def test_reset_archives_drops_remigrates_and_verifies_baseline(self):
        doc = self._run()
        self.assertEqual(doc["stage"], reset_mod.STAGE)
        self.assertEqual(doc["verdict"], "PASS")
        self.assertTrue(doc["pg_postmaster_unchanged"])
        self.assertTrue(doc["rehearsal_projector_role_removed"])
        self.assertEqual(doc["pristine_tables_empty"], list(reset_mod.PRISTINE_TABLES))
        archive = self.owned / reset_mod.ARCHIVE_DIR
        self.assertEqual((archive / "pg-app-password").read_text(), "old-pg-app-password")
        self.assertEqual((archive / "migration-receipt.json").read_text(), "old-migration-receipt.json")
        self.assertEqual(len(self.migrated), 1)
        self.assertEqual(self.migrated[0].owned, self.owned)
        written = json.loads((self.job / reset_mod.OUTPUT).read_text())
        self.assertEqual(written, doc)
        # Re-migration must run only after the database and both roles were dropped.
        drops = [i for i, (_, q) in enumerate(self.sql.queries) if q.startswith("DROP ")]
        self.assertTrue(drops and all(i < len(self.sql.queries) - 1 for i in drops))
        self.assertEqual(self.sql.database, 1)
        self.assertTrue(any(q == f"CREATE DATABASE {prep.PG_DB}" for _, q in self.sql.queries))

    def test_postmaster_restart_during_reset_is_refused(self):
        with self.assertRaisesRegex(ValueError, "PG restarted during fixture reset"):
            self._run(postmaster_after="2026-12-30 00:01:00+00")

    def test_wrong_remigrated_receipt_is_refused(self):
        for overrides in (dict(migration_head=411), dict(dirty=True), dict(witness_verifier="skipped"),
                          dict(container_id="d" * 64), dict(system_identifier="1" * 19),
                          dict(stage="PREP_ONLY_NOT_PG30_ACCEPTANCE")):
            with self.subTest(receipt=overrides), self.assertRaisesRegex(ValueError, "re-migrated fixture receipt"):
                self._run(receipt=fresh_receipt(**overrides))

    def test_rehearsal_role_or_non_pristine_table_is_refused(self):
        # Direct post-migration guard: projector role still present.
        self._clear_owned()

        def still_present(args):
            prep.write_private(args.owned / "pg-app-password", "b" * 48 + "\n")
            prep.write_private(args.owned / "migration.private.log", "private\n")
            prep.write_json(args.owned / "migration-receipt.json", fresh_receipt())
            self.sql.projector = 1
        with mock.patch.object(reset_mod, "drop_rehearsed_fixture"), \
                mock.patch.object(reset_mod, "archive_evidence"), \
                mock.patch.object(reset_mod, "admin_sql", return_value=self.sql), \
                mock.patch.object(reset_mod, "PSQL", Path(self.psql).resolve()), \
                mock.patch.object(prep, "git_candidate", return_value=self.repo), \
                mock.patch.object(prep, "admission", return_value=mock.Mock()), \
                mock.patch.object(migration, "owned_fixture",
                                  return_value=(self.owned, {"port": 55432, "system_identifier": SYSTEM_ID,
                                                             "container_id": "c" * 64, "bridge_id": "bridge-1",
                                                             "ext_versions": ext_versions_map()})), \
                mock.patch.object(migration, "build_live_fixture", side_effect=still_present), \
                mock.patch.dict(os.environ, self.sql_env):
            args = SimpleNamespace(repo=self.repo, build=self.root / "build", owned=self.owned,
                                   psql=self.psql, escript=self.escript)
            with self.assertRaisesRegex(ValueError, "projector role reappeared"):
                reset_mod.reset(args, self.job)
        # Pristine table guard: any surviving rehearsal row refuses the reset.
        self._clear_owned()
        self.sql = FakeSQL()
        self.sql.projector = 0
        original = self.sql.__call__

        def dirty(query, db="postgres"):
            if "SELECT count(*) FROM public.msg_journal_projector_checkpoint" in query:
                return "1\n"
            return original(query, db)
        with mock.patch.object(reset_mod, "drop_rehearsed_fixture"), \
                mock.patch.object(reset_mod, "archive_evidence"), \
                mock.patch.object(reset_mod, "admin_sql", side_effect=lambda *a: dirty), \
                mock.patch.object(reset_mod, "PSQL", Path(self.psql).resolve()), \
                mock.patch.object(prep, "git_candidate", return_value=self.repo), \
                mock.patch.object(prep, "admission", return_value=mock.Mock()), \
                mock.patch.object(migration, "owned_fixture",
                                  return_value=(self.owned, {"port": 55432, "system_identifier": SYSTEM_ID,
                                                             "container_id": "c" * 64, "bridge_id": "bridge-1",
                                                             "ext_versions": ext_versions_map()})), \
                mock.patch.object(migration, "build_live_fixture",
                                  side_effect=lambda args: prep.write_json(
                                      args.owned / "migration-receipt.json", fresh_receipt())), \
                mock.patch.dict(os.environ, self.sql_env):
            args = SimpleNamespace(repo=self.repo, build=self.root / "build", owned=self.owned,
                                   psql=self.psql, escript=self.escript)
            with self.assertRaisesRegex(ValueError, "not pristine"):
                reset_mod.reset(args, self.job)


class ResetCli(unittest.TestCase):
    def test_main_refuses_with_bounded_code(self):
        with tempfile.TemporaryDirectory() as tmp, mock.patch.object(reset_mod, "reset",
                                                                    side_effect=ValueError("owned PG target identity changed")):
            argv = sum((["--" + n, str(Path(tmp) / n)]
                        for n in ("repo", "build", "owned", "psql", "escript")), [])
            with mock.patch.object(sys, "argv", argv), mock.patch.dict(os.environ, {"PG30_ROOT": tmp}), \
                    redirect_stderr(io.StringIO()) as err, self.assertRaises(SystemExit) as caught:
                reset_mod.main(argv)
            self.assertEqual(caught.exception.code, 2)
            self.assertIn("FIXTURE_RESET_REFUSED: owned PG target identity changed", err.getvalue())

    def test_main_success_is_bounded(self):
        with tempfile.TemporaryDirectory() as tmp:
            argv = sum((["--" + n, str(Path(tmp) / n)]
                        for n in ("repo", "build", "owned", "psql", "escript")), [])
            doc = {"stage": reset_mod.STAGE, "verdict": "PASS", "migration_head": 413, "dirty": False}
            with mock.patch.object(reset_mod, "reset", return_value=doc), \
                    mock.patch.dict(os.environ, {"PG30_ROOT": tmp}), \
                    mock.patch("sys.stdout", new=io.StringIO()) as out:
                rc = reset_mod.main(argv)
            self.assertEqual(rc, 0)
            self.assertEqual(json.loads(out.getvalue()), {"stage": reset_mod.STAGE, "verdict": "PASS",
                                                          "migration_head": 413, "dirty": False})


class CreateFixtureExtensions(unittest.TestCase):
    def test_restores_exact_12_extensions_and_matching_versions(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            (repo / "scripts/ci").mkdir(parents=True)
            (repo / prep.STOCK_PINS).write_text(json.dumps({"extensions": EXT_NAMES}))
            sql = FakeSQL()
            versions = reset_mod.create_fixture_extensions(sql, repo, ext_versions_map())
        self.assertEqual(versions, ext_versions_map())
        creates = [q for _, q in sql.queries if q.startswith("BEGIN;CREATE EXTENSION")]
        self.assertEqual(len(creates), 1)
        for n in EXT_NAMES:
            self.assertIn(f'CREATE EXTENSION IF NOT EXISTS "{n}";', creates[0])
        self.assertTrue(all(db == prep.PG_DB for db, _ in sql.queries))

    def test_refuses_extension_version_drift(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            (repo / "scripts/ci").mkdir(parents=True)
            (repo / prep.STOCK_PINS).write_text(json.dumps({"extensions": EXT_NAMES}))
            drifted = ext_versions_map()
            drifted["pg_trgm"] = "9.9"
            sql = FakeSQL(ext_versions=drifted)
            with self.assertRaises(ValueError) as ctx:
                reset_mod.create_fixture_extensions(sql, repo, ext_versions_map())
        self.assertIn("differ from initial fixture", str(ctx.exception))

    def test_refuses_missing_initial_version_receipt(self):
        with self.assertRaises(ValueError):
            reset_mod.create_fixture_extensions(FakeSQL(), Path("/nonexistent"), None)


class MigrationFailureDiagnostics(unittest.TestCase):
    def test_missing_log_is_reported_without_invention(self):
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(reset_mod.migration_failure_diagnostics(Path(tmp) / "absent.log"),
                             {"log_present": False})

    def test_error_term_is_bounded_to_codes_version_and_sanitized_excerpt(self):
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "migration.private.log"
            log.write_text(
                "applying up 348 title\n"
                "applying up 349 c2g member role projection\n"
                "applying up 349 failed\n"
                "{error,{sql_exec_failed,{pgsql_error,#{code => <<\"42P07\">>, "
                "message => <<\"relation \\\"x\\\" already exists\">>}}}}\n")
            out = reset_mod.migration_failure_diagnostics(log)
        self.assertTrue(out["log_present"])
        self.assertEqual(out["kind"], "error")
        self.assertEqual(out["error_tag"], "sql_exec_failed")
        self.assertEqual(out["sqlstates"], ["42P07"])
        self.assertEqual(out["failed_version"], "349")
        self.assertEqual(out["log_lines"], 4)
        self.assertLessEqual(out["tail_len"], 6000)
        self.assertIn("already exists", out["error_excerpt"])
        self.assertNotIn("\n", out["error_excerpt"])

    def test_multiline_erl_pp_term_extracts_message_sqlstate_and_dirty_version(self):
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "migration.private.log"
            log.write_text(
                "{error,{sql_exec_failed,{error,error,<<\"23510\">>,\n"
                "                               <<\"unsafe enterprise scope owner role\">>,none,\n"
                "                               none,none,none,none,none,none}}}\n")
            out = reset_mod.migration_failure_diagnostics(
                log, migration_state={"version": 260, "dirty": True})
        self.assertEqual(out["kind"], "error")
        self.assertEqual(out["error_tag"], "sql_exec_failed")
        self.assertEqual(out["sqlstates"], ["23510"])
        self.assertEqual(out["failed_version"], "260")
        self.assertEqual(out["schema_migrations"], {"version": 260, "dirty": True})
        self.assertIn("unsafe enterprise scope owner role", out["error_messages"])
        self.assertIn("unsafe enterprise scope owner role", out["error_excerpt"])

    def test_connect_and_lock_failures_are_classified_and_password_text_is_dropped(self):
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "migration.private.log"
            log.write_text("connect failed: {error,{password authentication failed for user \"imboy\"}}\n")
            connect = reset_mod.migration_failure_diagnostics(log)
            log.write_text("{error,lock_timeout}\n")
            locked = reset_mod.migration_failure_diagnostics(log)
        self.assertEqual(connect["kind"], "connect_failed")
        self.assertNotIn("error_excerpt", connect)
        self.assertEqual(locked["kind"], "lock_timeout")
        self.assertIn("lock_timeout", locked["error_excerpt"])

    def test_main_writes_bounded_failure_document_for_strict_migration(self):
        with tempfile.TemporaryDirectory() as tmp:
            owned = Path(tmp) / "owned"
            owned.mkdir()
            (owned / "migration.private.log").write_text(
                "applying up 349 title\n"
                "{error,{sql_exec_failed,{pgsql_error,#{code => <<\"42P07\">>}}}}\n")
            argv = sum((["--" + n, str(Path(tmp) / n)]
                        for n in ("repo", "build", "owned", "psql", "escript")), [])
            message = "native strict migration failed; private log excluded from artifacts"
            with mock.patch.object(reset_mod, "reset", side_effect=ValueError(message)), \
                    mock.patch.dict(os.environ, {"PG30_ROOT": tmp}), \
                    redirect_stderr(io.StringIO()) as err, self.assertRaises(SystemExit) as caught:
                reset_mod.main(argv)
            doc = json.loads((Path(tmp) / reset_mod.FAILURE_OUTPUT).read_text())
        self.assertEqual(caught.exception.code, 2)
        self.assertIn("FIXTURE_RESET_REFUSED: " + message, err.getvalue())
        self.assertEqual(doc["stage"], reset_mod.STAGE)
        self.assertEqual(doc["verdict"], "FAIL")
        self.assertEqual(doc["reason"], message)
        self.assertEqual(doc["migration"]["kind"], "error")
        self.assertEqual(doc["migration"]["sqlstates"], ["42P07"])
        self.assertEqual(doc["migration"]["failed_version"], "349")


if __name__ == "__main__":
    unittest.main()
