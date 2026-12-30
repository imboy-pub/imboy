#!/usr/bin/env python3
"""Reset the owned PG30 fixture to its pristine post-migration baseline.

The same-job dual-slot rehearsal writes real messages, receipts and projector
checkpoints into the owned PG fixture and provisions its projector login role.
The formal lane's stock baseline requires the fresh migration-413 database
(stock seed only, no projector login role, zero projection rows and zero
checkpoints). Only the owned fixture database and the two fixture login roles
are dropped; the reviewed migrate_v53 entrypoint is then re-run against the
same owned PG container. No other database, role, container or postmaster is
touched.
"""

import argparse
import json
import os
import re
import subprocess
from pathlib import Path
from types import SimpleNamespace

import migrate_v53 as migration
import prepare_v53 as prep

STAGE = "OWNED_FIXTURE_RESET_TO_POST_MIGRATION_BASELINE"
OUTPUT = "fixture-reset.private.json"
ARCHIVE_DIR = "pre-reset"
ARCHIVED = ("pg-app-password", "migration.private.log", "migration-receipt.json")
PROJECTOR_ROLE = "pg30_role_projection"
PRISTINE_TABLES = ("msg_c2c", "msg_c2g", "msg_journal_projector_checkpoint", "c2c_device_receipt")
PSQL = Path("/opt/imboy/runtime/postgresql/bin/psql")


def admin_sql(psql, port, password, env):
    def sql(query, db="postgres"):
        prep.require(db in ("postgres", prep.PG_DB), "outside fixture database names")
        # SQL bearing synthetic credentials goes only to stdin; output and stderr never forwarded.
        return prep.command(
            [str(psql), "-XqAtw", "-v", "ON_ERROR_STOP=1", "-h", "127.0.0.1",
             "-p", str(port), "-U", prep.PG_ADMIN, "-d", db],
            "owned fixture reset SQL", env=dict(env, PGPASSWORD=password),
            data=query + "\n", timeout=40)
    return sql


def archive_evidence(use, archive):
    prep.require(not archive.exists() and not archive.is_symlink(), "fresh reset archive directory required")
    archive.mkdir(mode=0o700)
    for name in ARCHIVED:
        source = prep.regular(use / name)
        os.replace(source, archive / name)


def drop_rehearsed_fixture(sql, system_identifier):
    prep.require(sql("SELECT current_database(), system_identifier::text FROM pg_control_system()")
                 == f"postgres|{system_identifier}\n", "owned PG target identity changed")
    prep.require(sql(f"SELECT count(*) FROM pg_database WHERE datname='{prep.PG_DB}'") == "1\n",
                 "owned fixture database is absent before reset")
    state = sql("SELECT version || '|' || dirty FROM public.schema_migrations", db=prep.PG_DB)
    prep.require(state in ("413|false\n", "413|f\n"), "rehearsed fixture migration state is not clean 413")
    prep.require(sql(f"SELECT count(*) FROM pg_roles WHERE rolname='{PROJECTOR_ROLE}'") == "1\n",
                 "rehearsal projector role is absent")
    prep.require(sql(f"SELECT count(*) FROM pg_roles WHERE rolname='{migration.RUNTIME_ROLE}'") == "1\n",
                 "fixture runtime role is absent")
    sql(f"DROP DATABASE {prep.PG_DB} WITH (FORCE)")
    for role in (PROJECTOR_ROLE, migration.RUNTIME_ROLE):
        sql(f"DROP OWNED BY {role}")
        sql(f"DROP ROLE {role}")
    prep.require(sql(f"SELECT count(*) FROM pg_database WHERE datname='{prep.PG_DB}'") == "0\n",
                 "owned fixture database still present after reset")
    for role in (PROJECTOR_ROLE, migration.RUNTIME_ROLE):
        prep.require(sql(f"SELECT count(*) FROM pg_roles WHERE rolname='{role}'") == "0\n",
                     "fixture login role still present after reset")
    # migrate_v53 expects the prepared empty database to exist again before it
    # creates the runtime role and applies the strict migration corpus.
    sql(f"CREATE DATABASE {prep.PG_DB}", db="postgres")
    prep.require(sql("SELECT current_database()", db=prep.PG_DB) == prep.PG_DB + "\n"
                 and sql("SELECT to_regclass('public.schema_migrations') IS NULL", db=prep.PG_DB) == "t\n",
                 "recreated owned fixture database is not empty")
    prep.require(sql("SELECT system_identifier::text FROM pg_control_system()") == system_identifier + "\n",
                 "owned PG identity changed during reset")


def reset(args, job_root):
    repo = prep.git_candidate(args.repo)
    mod = prep.admission(repo)
    use, receipt = migration.owned_fixture(args, mod)
    psql = prep.regular(args.psql.resolve(strict=True))
    prep.require(psql == PSQL, "unexpected psql path")
    escript = prep.regular(args.escript.resolve(strict=True))
    prep.require(escript.name == "escript" and Path(os.environ["PG30_ROOT"]).resolve() in escript.parents,
                 "escript must belong to the native sibling build")
    pwfile = prep.regular(use / "pg-bootstrap-password")
    prep.require(pwfile.stat().st_uid == os.getuid() and pwfile.stat().st_mode & 0o077 == 0,
                 "ephemeral bootstrap password file is not private")
    admin_pw = pwfile.read_text().strip()
    prep.require(re.fullmatch(r"[0-9a-f]{48}", admin_pw), "expected generated bootstrap credential")
    system_id = str(receipt["system_identifier"])
    env = dict(prep.env_clean(), PGCONNECT_TIMEOUT="3", PGPASSFILE="/dev/null", PGSSLMODE="disable")
    sql = admin_sql(psql, receipt["port"], admin_pw, env)
    started = sql("SELECT pg_postmaster_start_time()::text")
    prep.require(len(started.splitlines()) == 1 and bool(started.strip()), "PG uptime witness unavailable")
    archive_evidence(use, use / ARCHIVE_DIR)
    drop_rehearsed_fixture(sql, system_id)
    migration.build_live_fixture(SimpleNamespace(repo=repo, build=args.build.resolve(strict=True), owned=use,
                                                 psql=psql, escript=escript))
    after = json.loads(prep.regular(use / "migration-receipt.json").read_text())
    prep.require(after.get("stage") == "MIGRATED_AND_SEEDED_FIXTURE_ONLY"
                 and after.get("backend_head") == prep.BACKEND
                 and after.get("migration_head") == 413 and after.get("dirty") is False
                 and after.get("runtime_role_non_superuser") is True
                 and after.get("runtime_c2g_fence_acl_verified") is True
                 and after.get("witness_verifier") == "installed_vector_verified"
                 and str(after.get("system_identifier")) == system_id
                 and after.get("container_id") == receipt["container_id"]
                 and after.get("bridge_id") == receipt["bridge_id"],
                 "re-migrated fixture receipt does not bind the owned baseline")
    prep.require(sql("SELECT pg_postmaster_start_time()::text") == started,
                 "PG restarted during fixture reset")
    prep.require(sql(f"SELECT count(*) FROM pg_roles WHERE rolname='{PROJECTOR_ROLE}'") == "0\n",
                 "rehearsal projector role reappeared after reset")
    prep.require(sql(f"SELECT NOT (rolsuper OR rolcreatedb OR rolcreaterole OR rolreplication OR rolbypassrls) "
                     f"FROM pg_roles WHERE rolname='{migration.RUNTIME_ROLE}'") == "t\n",
                 "runtime role is privileged after reset")
    for table in PRISTINE_TABLES:
        prep.require(sql(f"SELECT count(*) FROM public.{table}") == "0\n",
                     f"reset fixture table is not pristine: {table}")
    doc = {"stage": STAGE, "verdict": "PASS", "backend_head": prep.BACKEND,
           "migration_head": 413, "dirty": False,
           "pg_container_id": receipt["container_id"], "pg_system_identifier": system_id,
           "pg_postmaster_unchanged": True,
           "rehearsal_projector_role_removed": True,
           "runtime_role_non_superuser": True,
           "pristine_tables_empty": list(PRISTINE_TABLES),
           "archived": list(ARCHIVED),
           "witness_verifier": "installed_vector_verified"}
    prep.write_json(job_root / OUTPUT, doc)
    return doc


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("repo", "build", "owned", "psql", "escript"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args(argv)
    try:
        os.umask(0o077)
        job_root = Path(os.environ["PG30_ROOT"]).resolve(strict=True)
        doc = reset(args, job_root)
    except (ValueError, OSError, KeyError, TypeError, subprocess.TimeoutExpired) as err:
        message = str(err) if isinstance(err, ValueError) else type(err).__name__
        parser.exit(2, f"FIXTURE_RESET_REFUSED: {message}\n")
    print(json.dumps({key: doc[key] for key in ("stage", "verdict", "migration_head", "dirty")},
                     sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
