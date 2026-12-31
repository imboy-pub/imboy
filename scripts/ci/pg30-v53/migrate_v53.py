#!/usr/bin/env python3
"""Migrate and seed only this CI test's new PG18.7 fixture; no application/outage."""

import argparse
from contextlib import contextmanager
import json
import os
import re
import secrets
import signal
import subprocess
from pathlib import Path

import prepare_v53 as p
import ci_wip398 as ci
import migration_expectation

RUNTIME_ROLE = "imboy"
MIGRATE = "scripts/ops/migration/drill_migrate.escript"
SEED = "test/acceptance/delivery/pg30v52/fixture_seed.sql"


def enforce_signal_boundaries():
    def interrupted(signum, _frame):
        raise InterruptedError(f"owned fixture migration interrupted by signal {signum}")
    for sig in (signal.SIGINT, signal.SIGTERM):
        signal.signal(sig, interrupted)


def migration_source_check(repo, build):
    build = build.resolve(strict=True)
    p.require(build.is_dir() and p.digest(build / MIGRATE) == p.digest(repo / MIGRATE),
              "build checkout migration entrypoint differs")
    expected = {f.name: p.digest(f) for f in (repo / "priv/migrations").glob("*.sql")}
    actual = {f.name: p.digest(f) for f in (build / "priv/migrations").glob("*.sql")}
    migration_expectation.require_unified_corpus(repo, p.require)
    p.require(len(expected) > 700 and actual == expected
              and max(f.name[:8] for f in (repo / "priv/migrations").glob("*.up.sql"))
              == f"{migration_expectation.expected_head(repo):08d}",
              "backend build SQL files differ from frozen migration corpus")
    return build


def owned_fixture(args, mod):
    use = args.owned.resolve(strict=True)
    runner = Path(os.environ["RUNNER_TEMP"]).resolve(strict=True)
    p.require(use.parent == runner and use.name.startswith("pg30-v53-prep-") and
              use.stat().st_uid == os.getuid() and use.stat().st_mode & 0o077 == 0,
              "fixture prep directory is not this runner's private output")
    receipt_path = p.regular(use / "pg-prep-receipt.json")
    receipt = json.loads(receipt_path.read_text())
    owner, cid, port = receipt["owner"], receipt["container_id"], receipt["port"]
    p.require(receipt.get("backend_head") == p.BACKEND and receipt.get("database") == p.PG_DB
              and receipt.get("host") == "127.0.0.1" and receipt.get("pg_version") == p.PG_VERSION
              and receipt.get("stage") == "PREP_ONLY_NOT_PG30_ACCEPTANCE"
              and receipt.get("ownership") == "PHYSICAL_AND_LOOPBACK_SQL_MATCH"
              and re.fullmatch(r"pg30v53-act-[0-9a-f]{16}", owner)
              and p.HEX64.fullmatch(cid) and type(port) is int and 1024 < port <= 65535,
              "unexpected or inadmissible PG prep identity")
    raw = json.loads(p.command(["docker", "inspect", "--type", "container", cid], "exact PG fixture inspect"))[0]
    mod.pg_container_identity(raw, cid, "127.0.0.1", port, owner)
    p.require(raw.get("Image") == receipt["image_id"]
              and (raw.get("Config") or {}).get("Labels", {}).get("org.imboy.pg30.source") == p.BACKEND,
              "fixture image/source differs")
    refs = p.command(["docker", "ps", "-aq", "--no-trunc", "--filter", "volume=" + owner + "-pgdata"],
                     "fixture volume exclusivity")
    p.require(refs.split() == [cid], "owned volume is not exclusive")
    return use, receipt


@contextmanager
def temporary_migration_privilege(sql):
    # Enter the finally block even if a promotion was accepted but acknowledgement lost.
    try:
        sql(f"ALTER ROLE {RUNTIME_ROLE} SUPERUSER", db="postgres")
        yield
    finally:
        sql(f"ALTER ROLE {RUNTIME_ROLE} NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION NOBYPASSRLS", db="postgres")


def bind_runtime_c2g_reader(sql, password):
    # Reuse the frozen schema's existing runtime ACL; never grant its fence
    # write/owner or projector authority to the Backend's connection pool.
    p.require(sql("SELECT NOT (rolcanlogin OR rolsuper OR rolcreatedb OR rolcreaterole OR rolreplication OR rolbypassrls) "
                  "FROM pg_roles WHERE rolname='v5_app_runtime'") == "t\n",
              "fixture C2G runtime ACL role is missing or privileged")
    sql(f"GRANT v5_app_runtime TO {RUNTIME_ROLE}")
    p.require(sql("""SELECT pg_has_role(current_user,'v5_app_runtime','USAGE')
      AND NOT pg_has_role(current_user,'v5_fn_owner','MEMBER')
      AND NOT pg_has_role(current_user,'imboy_journal_role_projector','MEMBER')
      AND has_table_privilege('public.msg_journal_c2g_cutover','SELECT')
      AND NOT has_table_privilege('public.msg_journal_c2g_cutover','INSERT,UPDATE,DELETE,TRUNCATE')
      AND NOT (rolsuper OR rolcreatedb OR rolcreaterole OR rolreplication OR rolbypassrls)
      FROM pg_roles WHERE rolname=current_user;""", RUNTIME_ROLE, password) == "t\n",
              "fixture C2G runtime ACL is not read-only from the Backend login")


def build_live_fixture(args):
    p.native_actions()
    repo = p.git_candidate(args.repo)
    mod = p.admission(repo)
    use, receipt = owned_fixture(args, mod)
    pair = ci.verify_pair() if ci.active() else None
    head = ci.migration_head() if pair else migration_expectation.expected_head(repo)
    if pair:
        build = args.build.resolve(strict=True)
        p.require(build == ci.root() / "wip-blue/build/work/imboy" and
                  p.digest(build / MIGRATE) == p.digest(repo / MIGRATE),
                  "wrong WIP migration entrypoint")
    else:
        build = migration_source_check(repo, args.build)
    pwfile = p.regular(use / "pg-bootstrap-password")
    p.require(pwfile.stat().st_uid == os.getuid() and pwfile.stat().st_mode & 0o077 == 0,
              "ephemeral bootstrap password file is not private")
    admin_pw = pwfile.read_text().strip()
    p.require(re.fullmatch(r"[0-9a-f]{48}", admin_pw), "expected generated bootstrap credential")
    psql = p.regular(args.psql.resolve(strict=True))
    escript = p.regular(args.escript.resolve(strict=True))
    p.require(psql == Path("/opt/imboy/runtime/postgresql/bin/psql"), "unexpected psql path")
    p.require(escript.name == "escript" and Path(os.environ["PG30_ROOT"]).resolve() in escript.parents,
              "escript must belong to the native sibling build")
    rootenv = dict(p.env_clean(), PGCONNECT_TIMEOUT="3", PGPASSFILE="/dev/null", PGSSLMODE="disable")
    cmd = [str(psql), "-XqAtw", "-v", "ON_ERROR_STOP=1", "-h", "127.0.0.1", "-p", str(receipt["port"])]
    bind = "SELECT current_database(), system_identifier::text FROM pg_control_system()"
    expected = p.PG_DB + "|" + receipt["system_identifier"] + "\n"

    def sql(q, user=p.PG_ADMIN, password=admin_pw, db=p.PG_DB):
        p.require(db in ("postgres", p.PG_DB), "outside fixture database names")
        # SQL bearing synthetic credentials goes only to stdin; output and stderr never forwarded.
        return p.command(cmd + ["-U", user, "-d", db], "owned PG migration prerequisite SQL",
                         env=dict(rootenv, PGPASSWORD=password), data=q + "\n", timeout=40)

    p.require(sql(bind) == expected, "loopback PG target identity changed")
    p.require(sql("SELECT count(*) FROM pg_roles WHERE rolname='imboy'") == "0\n"
              and sql("SELECT to_regclass('public.schema_migrations') IS NULL") == "t\n",
              "fixture is not fresh; refuse reusing the role or migrated database")
    pw = secrets.token_hex(24)
    p.write_private(use / "pg-app-password", pw + "\n")
    sql(f"CREATE ROLE {RUNTIME_ROLE} LOGIN NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION "
        f"PASSWORD '{pw}'; ALTER DATABASE {p.PG_DB} OWNER TO {RUNTIME_ROLE};", db="postgres")

    # Native installer uses the same temporary migration privilege on its dedicated DB.
    # No Backend process starts here; application login is demoted and checked before release.
    with temporary_migration_privilege(sql):
        p.require(sql(bind, RUNTIME_ROLE, pw) == expected, "migration role connected to a different PG")
        private = os.open(use / "migration.private.log", os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
        with os.fdopen(private, "w", encoding="utf-8") as log:
            env = dict(rootenv, PGHOST="127.0.0.1", PGPORT=str(receipt["port"]), PGUSER=RUNTIME_ROLE,
                       PGDATABASE=p.PG_DB, PGPASSWORD=pw, IMBOY_DIR=str(build),
                       PATH=str(escript.parent) + ":/usr/bin:/bin", ERL_FLAGS="+S 2:2")
            res = subprocess.run([str(escript), MIGRATE, "up"], cwd=build, env=env,
                                 stdout=log, stderr=log, timeout=600)
        p.require(res.returncode == 0, "native strict migration failed; private log excluded from artifacts")
    p.require(sql("SELECT NOT (rolsuper OR rolcreatedb OR rolcreaterole OR rolreplication OR rolbypassrls) FROM pg_roles "
                  "WHERE rolname='imboy'") == "t\n", "runtime role remains privileged")
    ci.clean_schema(sql, head)
    # The witness verifier is DBA-provisioned: install.sql runs as the
    # persistent superuser (not the demoted runtime role) so the function stays
    # superuser-owned, then the fixed vector proves the module and the SQL
    # message layout agree with the Erlang imboy-terminal-v1 statement.
    sql(p.regular(repo / "scripts/ops/migration/witness/install.sql").read_text())
    p.require(sql(
        "SELECT count(*) FROM pg_proc p JOIN pg_language l ON l.oid=p.prolang "
        "JOIN pg_roles z ON z.oid=p.proowner WHERE z.rolsuper AND l.lanname='c' "
        "AND p.oid=to_regprocedure('public.imboy_verify_ed25519(bytea,bytea,bytea)')") == "1\n",
        "witness verifier function is missing or not owned by a superuser")
    p.require(sql(
        "SELECT has_function_privilege('v5_fn_owner',"
        "'public.imboy_verify_ed25519(bytea,bytea,bytea)','EXECUTE')") == "t\n",
        "witness verifier is not granted to v5_fn_owner")
    vector = sql(p.regular(repo / "scripts/ops/migration/witness/vector_check.sql").read_text())
    p.require(vector.strip() == "witness_vector=OK", "witness fixed-vector check failed")
    sql(f"GRANT EXECUTE ON FUNCTION pg_catalog.pg_control_system() TO {RUNTIME_ROLE}")
    p.require(sql(bind, RUNTIME_ROLE, pw) == expected, "runtime SQL identity query is not admitted")
    bind_runtime_c2g_reader(sql, pw)
    p.require(sql('SELECT count(*) FROM public."user" WHERE id BETWEEN 900101 AND 900104') == "0\n",
              "fixture already contains the PG30 synthetic accounts")
    # Stock seed can fire protected C2G owner triggers. Bootstrap owns fixture preparation;
    # do not grant its table authority to the demoted application role.
    sql(p.regular(repo / SEED).read_text())
    probe = sql("""SELECT
      (SELECT count(*) FROM public."user" WHERE id BETWEEN 900101 AND 900104),
      (SELECT count(*) FROM public.user_device WHERE id IN (88011,88012,88013,88014,88021)),
      (SELECT count(*) FROM public."group" WHERE id=900500000001 AND owner_uid=900101),
      (SELECT count(*) FROM public.group_member WHERE group_id=900500000001),
      (SELECT count(*) FROM pg_extension WHERE extname IN ('pgcrypto','pg_jieba','timescaledb','vector','postgis',
          'pg_trgm','btree_gin','btree_gist','citext','unaccent','intarray','pg_stat_statements'));""",
                RUNTIME_ROLE, pw)
    p.require(probe == "4|5|1|4|12\n", "fresh PG30 seed or extension count differs")
    result = {"stage": "MIGRATED_AND_SEEDED_FIXTURE_ONLY", "backend_head": p.BACKEND,
              "pg_version": receipt["pg_version"], "migration_head": head, "dirty": False,
              "runtime_role_non_superuser": True, "runtime_sql_matches": True,
              "runtime_c2g_fence_acl_verified": True,
              "witness_verifier": "installed_vector_verified",
              "container_id": receipt["container_id"], "system_identifier": receipt["system_identifier"],
              "bridge_id": receipt["bridge_id"],
              "synthetic_users": 4, "synthetic_devices": 5, "synthetic_groups": 1, "extensions": 12,
              "app_startup": "NOT_RUN", "live_app_pool": "NOT_RUN", "journal_cutover": "NOT_RUN",
              "short_window": "NOT_RUN", "formal_pg30": "NOT_RUN"}
    if pair:
        result["fixture_base_sha"] = result.pop("backend_head")
        result["wip398"] = ci.binding(pair)
        ci.check_migration(result, pair)
    p.write_json(use / "migration-receipt.json", result)
    print(json.dumps(result, sort_keys=True))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for arg in ("repo", "build", "owned", "psql", "escript"):
        parser.add_argument("--" + arg, type=Path, required=True)
    try:
        os.umask(0o077)
        enforce_signal_boundaries()
        build_live_fixture(parser.parse_args())
    except (ValueError, OSError, KeyError, subprocess.TimeoutExpired) as err:
        message = str(err) if isinstance(err, ValueError) else type(err).__name__
        parser.exit(2, f"MIGRATION_REFUSED: {message}\n")


if __name__ == "__main__":
    main()
