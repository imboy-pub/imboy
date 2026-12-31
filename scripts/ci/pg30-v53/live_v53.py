#!/usr/bin/env python3
"""Prove exact latest-main phase1 readiness; only the dedicated reviewed branch
may continue into the fixed 95s window, the reviewed negative controls and the
formal 1800s long window on the same owned fixture and release."""

import argparse
import json
import ipaddress
import pwd
import os
import re
import secrets
import shutil
import socket
import subprocess
import sys
import time
from contextlib import ExitStack
from pathlib import Path
from types import SimpleNamespace
from typing import IO

import baseline_fixture_v53 as membership
import bluegreen_proof_v53 as proof
import bluegreen_v53 as bluegreen
import formal_v53 as formal
import live_readyz_diagnostics as diag
import migrate_v53 as migration
import migration_expectation
import prepare_v53 as prep
import short_v53 as short
from pg_readiness import client_code

FIXTURE = "test/acceptance/delivery/pg30v52"
PROJECTOR = "pg30_role_projection"
GROUP = "900500000001"
NATIVE_USER = migration.RUNTIME_ROLE
NATIVE_OS_PATH = "/usr/bin:/bin"
HMAC_PATH = "native-signing-key"
BUCKETS = ("pg30-private", "pg30-public")
REGION = "pg30-lab"
MACHINE = "imboy_journal_wal_machine"
MACHINE_VERSION = 65
EXIT_DIAGNOSTIC_HOLD = 3


class DiagnosticHold(Exception):
    """Readiness passed, sequential-restart diagnostic collected; formal stays HOLD."""

    def __init__(self, receipt):
        super().__init__("sequential restart diagnostic cannot admit formal blue-green")
        self.receipt = receipt


TOKENS = "session.private.json"
TARGET_ROLES = {"alice": (900101, "88011"), "bob": (900102, "88012"),
                "carol": (900103, "88013"), "dave": (900104, "88014"), "bob2": (900102, "88021")}


def replace_once(text, old, new):
    prep.require(text.count(old) == 1, "frozen release config anchor mismatch")
    return text.replace(old, new)


def hexstr(value, length):
    prep.require(isinstance(value, str) and bool(re.fullmatch(f"[a-f0-9]{{{length}}}", value)),
                 "secret format is not fixture-generated")
    return value


def private_value(path, length):
    file = prep.regular(path)
    prep.require(file.stat().st_uid == os.getuid() and file.stat().st_mode & 0o077 == 0,
                 "fixture credential is not private")
    return hexstr(file.read_text().strip(), length)


def scoped_config(rendered, root, pg, app_key, control_key, projector_key, signing_key, s3_port):
    path = str(root)
    prep.require(bool(re.fullmatch("/[A-Za-z0-9_./-]+", path)), "unsafe private runtime path")
    keys = [hexstr(x, 48) for x in (app_key, control_key, projector_key, signing_key)]
    prep.require(len(set(keys)) == 4, "disposable credentials must be distinct")
    prep.require(type(pg["port"]) is int and 1024 < pg["port"] <= 65535 and
                 pg["host"] == "127.0.0.1" and pg["database"] == prep.PG_DB and
                 bool(re.fullmatch("pg30v53-act-[a-f0-9]{16}", pg["owner"])), "unowned PostgreSQL target")
    # The renderer already pinned host, port, DB, and user. Bind PG runtime and
    # operator-control roles independently; IMBOY_PG_* would override both maps.
    original = f'username => "{NATIVE_USER}",'
    before, marker, after = rendered.partition("{super_account, #{")
    prep.require(bool(marker) and after.count("{super_account, #{") == 0, "control map anchor changed")
    prep.require(before.count(original) == after.count(original) == 1, "PG role anchor changed")
    expected = f'database => "{prep.PG_DB}",'
    for part in (before, after):
        prep.require(part.count(expected) == part.count(f'port => {pg["port"]},') == 1 and
                     part.count('host => "127.0.0.1",') >= 1, "renderer PostgreSQL identity differs")
    before = replace_once(before, 'password => "",', f'password => "{app_key}",')
    after = replace_once(after, original, f'username => "{prep.PG_ADMIN}",')
    after = replace_once(after, 'password => "",', f'password => "{control_key}",')
    out = before + marker + after
    out = replace_once(out, "{imboy, [", "{imboy, [\n"
                       f'        {{journal_lease_tenant, {{dedicated, <<"{pg["owner"]}">>}}}},\n'
                       f'        {{journal_role_pg_conf, #{{username => "{PROJECTOR}", '
                       f'password => "{projector_key}"}}}},')
    out = replace_once(out, "{journal_native_http_signing_keys, #{}}",
                       "{journal_native_http_signing_keys, #{{<<\"pub.imboy.apk\">>,<<\"mac\">>,<<\"1.0.0\">>}"
                       f' => <<"{signing_key}">>}}}}')
    out = replace_once(out, '{data_dir, "/var/lib/imboy/journal"}', f'{{data_dir, "{path}/journal"}}')
    return replace_once(out, '\n            endpoint => <<"http://127.0.0.1:3900">>',
                        f'\n            endpoint => <<"http://127.0.0.1:{s3_port}">>')


def portset(mod, pgport):
    blocked = set(mod.RESERVED_PORTS) | {pgport, 4369}
    ports = []
    for _ in range(6):
        port = prep.fresh_port(blocked)
        blocked.add(port)
        ports.append(port)
    return tuple(ports)


def loopback_properties():
    return [f"User={os.getuid()}", "IPAddressDeny=any", "IPAddressAllow=localhost", "NoNewPrivileges=yes"]


def scoped_pg_connectivity(psql, job, root, pg, app, projector):
    # The socket preflight uses a plain loopback server, not a Docker-published
    # endpoint whose packet can have different forwarding semantics. Check
    # both actual DB login roles from the same systemd policy as the Backend.
    creds = root / "scoped-pg-probe.pw"
    prep.write_private(creds, "".join(f'127.0.0.1:{pg["port"]}:{prep.PG_DB}:{role}:{password}\n'
                                     for role, password in ((NATIVE_USER, app), (PROJECTOR, projector))))
    opts = ["sudo", "-n", "systemd-run", "--quiet", "--wait", "--collect", "--pipe"]
    for flag in loopback_properties() + ["UMask=0077"]:
        opts += ["-p", flag]
    cmd = [*opts, "--", "/usr/bin/env", "LC_ALL=C", "PGCONNECT_TIMEOUT=3", "PGSSLMODE=disable",
           f"PGPASSFILE={creds}", "LD_LIBRARY_PATH=/opt/imboy/runtime/postgresql/lib", str(psql),
           "-XqAtw", "-v", "ON_ERROR_STOP=1", "-h", "127.0.0.1", "-p", str(pg["port"]), "-d", prep.PG_DB]
    for role in (NATIVE_USER, PROJECTOR):
        query = "SELECT current_user,current_database()"
        expected = f"{role}|{prep.PG_DB}"
        if role == NATIVE_USER:
            query += ",system_identifier::text FROM pg_control_system()"
            expected += "|" + pg["system_identifier"]
        try:
            p = subprocess.run(cmd + ["-U", role, "-c", query], timeout=12, check=False, capture_output=True,
                               text=True, encoding="utf-8", errors="replace")
        except subprocess.TimeoutExpired:
            return diag.scoped_pg_failure(job, role, "probe_timeout")
        if p.returncode != 0:
            return diag.scoped_pg_failure(job, role, client_code(p.stderr, p.returncode, p.stdout))
        if p.stdout != expected + "\n":
            return diag.scoped_pg_failure(job, role, "identity_mismatch")
    return True


def prove_backend_cgroup():
    # systemd may allow a unit to start even when cgroup-BPF is unavailable.
    # Compare host-loopback and this runner's own private interface (not an
    # external address); no HTTP request, credentials, or outbound network.
    ip = json.loads(prep.command(["ip", "-j", "-4", "addr", "show", "up", "scope", "global"],
                                 "runner own address inventory"))
    addresses = [str(item["local"]) for row in ip for item in row.get("addr_info", [])
                 if item["family"] == "inet" and row["ifname"] not in {"lo", "docker0"}
                 and not row["ifname"].startswith("br-")]
    local = next((addr for addr in addresses if ipaddress.ip_address(addr).is_private
                  and not ipaddress.ip_address(addr).is_loopback), None)
    prep.require(bool(local), "runner must provide its own private interface for egress control proof")
    with socket.socket() as allowed, socket.socket() as denied:
        allowed.bind(("127.0.0.1", 0))
        denied.bind((local, 0))
        allowed.listen(4)
        denied.listen(4)
        a, b = allowed.getsockname()[1], denied.getsockname()[1]
        with socket.create_connection((local, b), timeout=1):
            inbound, _ = denied.accept()
            inbound.close()
        snippet = """import errno, socket, sys
socket.create_connection(("127.0.0.1", int(sys.argv[1])), timeout=1).close()
try:
    socket.create_connection((sys.argv[2], int(sys.argv[3])), timeout=1).close()
except TimeoutError:
    sys.exit(0)  # Some cgroup-SKB policies drop packets rather than rejecting the syscall.
except OSError as err:
    sys.exit(0 if err.errno in (errno.EPERM, errno.EACCES) else 2)
sys.exit(2)
"""
        preflight = ["sudo", "-n", "systemd-run", "--quiet", "--wait", "--collect"]
        for flag in loopback_properties():
            preflight += ["-p", flag]
        prep.command(preflight + ["--", "/usr/bin/python3", "-B", "-c", snippet, str(a), local, str(b)],
                     "active loopback-only kernel policy")
        with socket.create_connection((local, b), timeout=1):
            inbound, _ = denied.accept()
            inbound.close()


def same_owned_bridge(mod, pg):
    owner, cid = pg["owner"], pg["container_id"]
    service = json.loads(prep.command(["docker", "inspect", "--type", "container", cid],
                                      "exact migrated fixture container"))[0]
    mod.pg_container_identity(service, cid, "127.0.0.1", pg["port"], owner)
    prep.require(service.get("Image") == pg["image_id"]
                 and service["Config"]["Labels"].get("org.imboy.pg30.source") == prep.BACKEND,
                 "migrated PG image/source differs")
    net = json.loads(prep.command(["docker", "network", "inspect", owner + "-fixture"],
                                  "exact migrated fixture bridge"))[0]
    gateway = prep.verify_fixture_bridge(owner, net, cid, service)
    prep.require(pg.get("bridge_id") == net["Id"], "migrated fixture bridge ID differs")
    route = prep.command(["docker", "exec", cid, "cat", "/proc/net/route"], "migrated fixture kernel route")
    prep.require(prep.pg_route_gateway(route) == gateway, "migrated fixture bridge gateway differs")
    return gateway


def foreground(stack, args, env, logfile, cwd):
    fd = os.open(logfile, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as log:
        proc = subprocess.Popen(args, env=env, stdout=log, stderr=log, cwd=cwd)
    def stop():
        if proc.poll() is None:
            proc.terminate()
            try:
                proc.wait(timeout=10)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait(timeout=10)
    stack.callback(stop)
    return proc


def wait_port(port, proc):
    for _ in range(60):
        prep.require(proc.poll() is None, "owned loopback service exited before ready")
        try:
            with socket.create_connection(("127.0.0.1", port), timeout=1):
                return
        except OSError:
            time.sleep(0.2)
    raise ValueError("owned loopback service did not listen")


def setup_garage(stack, binpath, expected_hash, root, rpc, s3, admin, env):
    prep.require(prep.digest(binpath) == expected_hash, "native Garage binary did not match the frozen source")
    for path in (root / "garage/meta", root / "garage/data"):
        path.mkdir(mode=0o700, parents=True)
    cfg = root / "garage.private.toml"
    prep.write_private(cfg, f"""metadata_dir = "{root}/garage/meta"
data_dir = "{root}/garage/data"
db_engine = "lmdb"
replication_factor = 1
rpc_bind_addr = "127.0.0.1:{rpc}"
rpc_public_addr = "127.0.0.1:{rpc}"
rpc_secret = "{secrets.token_hex(32)}"
[s3_api]
s3_region = "{REGION}"
api_bind_addr = "127.0.0.1:{s3}"
[admin]
api_bind_addr = "127.0.0.1:{admin}"
admin_token = "{secrets.token_hex(32)}"
""")
    cmd = [str(binpath), "-c", str(cfg)]
    service = foreground(stack, cmd + ["server"], env, root / "garage.private.log", root)
    wait_port(rpc, service)
    def garage(*args):
        return prep.command(cmd + list(args), "owned loopback Garage CLI", env=env, timeout=25)
    selfid = [line.removeprefix("self: ").split("@")[0]
              for line in garage("node", "id").splitlines() if "@" in line]
    prep.require(len(selfid) == 1 and bool(re.fullmatch(r"[0-9a-f]{64}", selfid[0])),
                 "could not bind fresh Garage to its single self node")
    garage("layout", "assign", "-z", "pg30-lab", "-c", "1G", selfid[0])
    garage("layout", "apply", "--version", "1")
    for bucket in BUCKETS:
        garage("bucket", "create", bucket)
    out = garage("key", "create", "pg30-app")
    access = re.findall(r"(?im)^key id:\s*(GK[0-9a-f]{24,32})\s*$", out)
    secret = re.findall(r"(?im)^secret key:\s*([0-9a-f]{64})\s*$", out)
    prep.require(len(access) == len(secret) == 1, "Garage failed to create fresh keys")
    for bucket in BUCKETS:
        garage("bucket", "allow", bucket, "--read", "--write", "--owner", "--key", access[0])
    wait_port(s3, service)
    return access[0], secret[0]


def attest_pg(owned, pg, psql, gateway, *, head):
    prep.require(psql == Path("/opt/imboy/runtime/postgresql/bin/psql"), "native psql path is not admitted")
    env = dict(prep.env_clean(), PGSSLMODE="disable", PGPASSFILE="/dev/null", PGCONNECT_TIMEOUT="3")
    args = [str(psql), "-XqAtw", "-v", "ON_ERROR_STOP=1", "-h", "127.0.0.1",
            "-p", str(pg["port"]), "-d", prep.PG_DB]
    app = private_value(owned / "pg-app-password", 48)
    admin = private_value(owned / "pg-bootstrap-password", 48)
    def sql(code, role=prep.PG_ADMIN, password=admin):
        return prep.command(args + ["-U", role], "fresh owned live-fixture SQL",
                            env=dict(env, PGPASSWORD=password), data=code + "\n", timeout=30)
    live = "SELECT current_user,current_database(),system_identifier::text,host(inet_client_addr()) FROM pg_control_system()"
    ident = pg["system_identifier"]
    for user, pw in ((NATIVE_USER, app), (prep.PG_ADMIN, admin)):
        rows = sql(live, user, pw).splitlines()
        prep.require(len(rows) == 1 and rows[0] in {f"{user}|{prep.PG_DB}|{ident}|{source}"
                                                   for source in (gateway, "127.0.0.1")},
                     "PG runtime roles no longer bind to the same fixture/bridge")
    from ci_wip398 import clean_schema
    clean_schema(sql, head)
    prep.require(sql(f'SELECT (SELECT count(*) FROM public."group")=1 AND '
                     f'(SELECT count(*) FROM public."group" WHERE id={GROUP})=1;') == "t\n",
                 f"fixture must contain only the stock synthetic group on clean schema {head}")
    prep.require(sql(f"SELECT count(*) FROM pg_roles WHERE rolname='{PROJECTOR}'") == "0\n",
                 "only a fresh projector-role fixture is admitted")
    projector = secrets.token_hex(24)
    sql(f"CREATE ROLE {PROJECTOR} LOGIN NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION "
        f"NOBYPASSRLS PASSWORD '{projector}'; GRANT imboy_journal_role_projector TO {PROJECTOR};")
    check = ("SELECT current_user,current_database(),"
             "pg_has_role(current_user,'imboy_journal_role_projector','USAGE'),"
             "NOT (rolsuper OR rolcreatedb OR rolcreaterole OR rolreplication OR rolbypassrls),"
             "host(inet_client_addr()) FROM pg_roles WHERE rolname=current_user;")
    for role, pw, member in ((PROJECTOR, projector, "t"), (NATIVE_USER, app, "f")):
        rows = sql(check, role, pw).splitlines()
        prep.require(len(rows) == 1 and rows[0] in {f"{role}|{prep.PG_DB}|{member}|t|{source}"
                                                   for source in (gateway, "127.0.0.1")},
                     "PG role separation or bridge binding differs")
    return app, admin, projector, sql


def bind_database_and_beams(controller, cfg, pg, candidate):
    client = controller.PG("127.0.0.1", pg["port"], NATIVE_USER, prep.PG_DB, cfg.pg_password_file)
    info, system_id = controller.find_pg_target(cfg, client, False)
    prep.require(info["Id"] == pg["container_id"] and system_id == str(pg["system_identifier"]),
                 "controller PG binding changed")
    controller.probe_candidate_db(cfg, system_id)
    seen = controller.bind_runtime_candidate(cfg)
    prep.require(seen == {"tar_sha256": candidate["archive_sha256"],
                          "beam_sha256": candidate["archive_beam_sha256"]},
                 "live BEAMs differ from the admitted candidate")
    return seen


def bind_stock(controller, cfg, pg, candidate):
    seen = bind_database_and_beams(controller, cfg, pg, candidate)
    controller.probe_candidate_source_head(cfg, prep.BACKEND)
    return seen



def admit_owned_membership(bind, expected, read_pg, read_journal, leave_once, write_receipt):
    # Both live profiles get a fresh fixture. An earlier job's receipt does
    # not admit this job's DB or Journal or stand in for stock baseline checks.
    prep.require(bind() == expected, "candidate binding changed before membership preparation")
    membership.prepare(read_pg, read_journal, leave_once, write_receipt)
    prep.require(bind() == expected, "candidate binding changed after membership preparation")


def token_file(repo, cfg, root, env, controller):
    output = {}
    for name, (uid, did) in TARGET_ROLES.items():
        mint = repo / "test/acceptance/delivery/pg30acc/mint_token.escript"
        val = prep.command(["escript", str(mint), cfg.node, private_value(root / "cookie", 48),
                            str(uid), did], "owned device token mint", env=env).strip().splitlines()
        prep.require(len(val) == 1 and re.fullmatch(r"[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+", val[0]),
                     "candidate did not mint a single synthetic token")
        claim = controller.decode_token_claims(val[0])
        prep.require(str(claim.get("uid")) == str(uid) and claim.get("did") == did and
                     type(claim.get("ep")) is int and claim["ep"] >= 1,
                     "synthetic token does not bind effective UID/DID/epoch")
        output[name] = {"uid": uid, "did": did, "token": val[0]}
    prep.write_json(root / TOKENS, output)


def plugin_trust_file(erl, target):
    prep.require(not target.exists() and not target.is_symlink(), "fresh plugin public key path required")
    # The audited phase1 profile requires a trusted Ed25519 public key at boot,
    # even with the plugin lifecycle disabled. Discard the generated private key
    # in the short-lived OTP process; do not write a signer or install a plugin.
    opts = ("{Pub, _Discard} = crypto:generate_key(eddsa, ed25519), "
            "32 = byte_size(Pub), ok = file:write_file(os:getenv(\"PG30_PUBLIC_KEY_FILE\"), Pub, [exclusive]), halt(0).")
    prep.command([str(erl), "+S", "2:2", "-noshell", "-eval", opts], "fresh synthetic plugin public trust",
                 env={"PATH": NATIVE_OS_PATH, "PG30_PUBLIC_KEY_FILE": str(target)}, timeout=15)
    key = prep.regular(target)
    key.chmod(0o600)
    prep.require(key.stat().st_size == 32 and key.stat().st_uid == os.getuid(),
                 "synthetic plugin public key is not a raw Ed25519 key")
    return str(key)


def launch_unit(stack, release, envfile, log_path):
    # Launch the already-rendered frozen release under a fresh disposable
    # runtime unit. Every launch mints a new unit name; a same-package
    # sequential-restart diagnostic uses these names as process/unit instance
    # identities (distinct from logical blue/green slots). It is NOT a
    # dual-artifact blue-green switch and can never attest formal admission.
    if not log_path.exists():
        prep.write_private(log_path, "")
    unit = f"pg30-{secrets.token_hex(8)}.service"
    props = loopback_properties() + ["Type=exec", f"WorkingDirectory={release}",
             f"EnvironmentFile={envfile}", "UMask=0077", "Restart=no", "TimeoutStopSec=20s",
             f"StandardOutput=append:{log_path}",
             f"StandardError=append:{log_path}"]
    cmd = ["sudo", "-n", "systemd-run", "--quiet", "--collect", "--unit", unit]
    for flag in props:
        cmd += ["-p", flag]
    def unit_load():
        return prep.command(["systemctl", "show", unit, "-p", "LoadState", "--value"],
                            "isolated Backend unit existence", timeout=10).strip()
    prep.require(unit_load() == "not-found", "fresh Backend unit already exists")
    def owned_stop():
        if unit_load() == "not-found":
            return
        stop = subprocess.run(["sudo", "-n", "systemctl", "stop", unit], capture_output=True,
                              timeout=30, check=False)
        prep.require(stop.returncode == 0 or unit_load() == "not-found", "owned Backend stop failed")
        active = prep.command(["systemctl", "show", unit, "-p", "ActiveState", "--value"],
                              "owned Backend stopped", timeout=10).strip()
        prep.require(active in {"inactive", "failed"}, "owned Backend did not stop")
    stack.callback(owned_stop)
    prep.command(cmd + ["--", str(release / "bin/imboy"), "foreground"],
                 "isolated Backend launch", timeout=25)
    state = prep.command(["systemctl", "show", unit, "-p", "IPAddressDeny", "-p",
                          "IPAddressAllow", "-p", "NoNewPrivileges", "-p", "User"],
                         "loopback Backend unit scope").splitlines()
    parsed = dict(row.split("=", 1) for row in state if "=" in row)
    prep.require("0.0.0.0/0" in parsed.get("IPAddressDeny", "") and
                 "127.0.0.0/8" in parsed.get("IPAddressAllow", "") and
                 parsed.get("User") in {str(os.getuid()), pwd.getpwuid(os.getuid()).pw_name} and parsed.get("NoNewPrivileges") == "yes",
                 "systemd did not admit the owned nonprivileged loopback-only setup")
    return unit


def stop_owned_unit(name):
    # Sequential-restart diagnostic helper: stop one owned unit and confirm it
    # is down before any replacement unit starts (single active owner at a time).
    prep.require(re.fullmatch(r"pg30-[0-9a-f]{16}\.service", name), "unowned Backend unit name")
    subprocess.run(["sudo", "-n", "systemctl", "stop", name], capture_output=True,
                   timeout=30, check=False)
    active = prep.command(["systemctl", "show", name, "-p", "ActiveState", "--value"],
                          "owned Backend stopped for the switch", timeout=10).strip()
    prep.require(active in {"inactive", "failed"}, "owned Backend did not stop for the switch")


def start_backend(stack, root, node, dist, epmd, http, pg, keys, garage, release, repo, native_erl):
    cookie, signing = (secrets.token_hex(24) for _ in range(2))
    conf = root / "conf"
    for directory in ("conf/keys", "data/backend/log/sasl", "data/backend/mnesia", "data/journal"):
        (root / directory).mkdir(mode=0o700, parents=True)
    prep.write_private(root / "cookie", cookie + "\n")
    prep.write_private(root / HMAC_PATH, signing + "\n")
    renderer = prep.regular(repo / "deploy/native-shell/lib/render.sh")
    app, control, projector = keys
    access, secret, s3_port = garage
    render = {"PATH": NATIVE_OS_PATH, "CONF_DIR": str(conf), "DATA_DIR": str(root / "data"),
              "API_DOMAIN": "api.pg30.invalid", "S3_DOMAIN": "s3.pg30.invalid", "FILES_DOMAIN": "files.pg30.invalid",
              "HTTP_PORT": str(http), "PG_PORT": str(pg["port"]), "PG_USER": NATIVE_USER,
              "PG_DATABASE": prep.PG_DB, "PG_PASSWORD": app, "GARAGE_ACCESS_KEY": access,
              "GARAGE_SECRET_KEY": secret, "GARAGE_REGION": REGION, "ERLANG_COOKIE": cookie,
              "APP_TIMEZONE": "Etc/UTC", "PRIVATE_BUCKET": BUCKETS[0], "PUBLIC_BUCKET": BUCKETS[1]}
    for name, size in {"JWT_SECRET": 32, "POSTGRE_AES_KEY": 16, "ADM_COOKIE_SECRET": 32,
                       "SOLIDIFIED_KEY": 16, "SOLIDIFIED_KEY_IV": 8, "PASSWORD_SALT": 24}.items():
        render[name] = secrets.token_hex(size)
    prep.command(["bash", "-c", 'source "$1"; render_backend_config "$2" "$3"',
                  "pg30", str(renderer), str(release), str(conf)], "guarded frozen native renderer", env=render)
    version_meta = prep.regular(release / "releases/start_erl.data").read_text().split()
    prep.require(len(version_meta) == 2 and version_meta[0] == "17.1.4" and
                 re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9._-]*", version_meta[1]) and
                 ".." not in version_meta[1], "exact copied native release version required")
    release_conf = release / "releases" / version_meta[1]
    rendered = (conf / "sys.config").read_text()
    prep.require(rendered.count("\n        {listen_ip, {127, 0, 0, 1}},") == 1,
                 "native renderer must bind HTTP only to IPv4 loopback")
    (release_conf / "sys.config").unlink()
    cfg = scoped_config(rendered, root / "data", pg,
                        app, control, projector, signing, s3_port)
    prep.write_private(release_conf / "sys.config", cfg)
    vm = (conf / "vm.args").read_text()
    vm = replace_once(vm, "-name imboy@127.0.0.1", f"-name {node}")
    vm = replace_once(vm, "inet_dist_listen_min 9100 inet_dist_listen_max 9100",
                      f"inet_dist_listen_min {dist} inet_dist_listen_max {dist}")
    vm += "\n-kernel inet_dist_use_interface {127,0,0,1}\n+S 2:2\n+SDcpu 1\n+SDio 1\n"
    (release_conf / "vm.args").unlink()
    prep.write_private(release_conf / "vm.args", vm)
    (release / "etc").mkdir(mode=0o700, exist_ok=True)
    prep.write_private(release / "etc/source-head", prep.BACKEND + "\n")

    pem = conf / "keys/login_rsa_priv.pem"
    pub = conf / "keys/login_rsa_pub.pem"
    prep.command(["/usr/bin/openssl", "genpkey", "-algorithm", "RSA", "-pkeyopt",
                  "rsa_keygen_bits:2048", "-out", str(pem)], "fresh fixture RSA")
    prep.command(["/usr/bin/openssl", "pkey", "-in", str(pem), "-pubout", "-out", str(pub)],
                 "fresh fixture RSA public")
    pem.chmod(0o600)
    pub.chmod(0o600)
    env = dict(line.split("=", 1) for line in (conf / "backend.env").read_text().splitlines()
               if line and not line.startswith("#"))
    retained = {k: v for k, v in env.items() if not k.startswith("IMBOY_PG_")}
    base = f"http://127.0.0.1:{http}"
    retained.update({"IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES": plugin_trust_file(
                         native_erl, conf / "keys/phase1-plugin-trust.ed25519.pub"),
                     "ERL_EPMD_PORT": str(epmd), "ERL_AFLAGS": "-start_epmd false",
                     "IMBOY_BASE_URL": base, "IMBOY_WS_URL": f"ws://127.0.0.1:{http}/api/v1/ws",
                     "IMBOY_GARAGE_ENDPOINT": f"http://127.0.0.1:{s3_port}",
                     "IMBOY_GARAGE_PUBLIC_ENDPOINT": f"http://127.0.0.1:{s3_port}",
                     "IMBOY_AUTO_MIGRATE": "false"})
    envfile = conf / "backend.private.env"
    prep.write_private(envfile, "".join(f"{k}={v}\n" for k, v in sorted(retained.items())))
    # Only host loopback allows this lab to reach its verified same-host Docker PG.
    # Keep the non-privileged Backend in a fresh disposable runtime unit; no install.
    unit = launch_unit(stack, release, envfile, root / "backend.private.log")
    return unit, envfile


def verify_machine(erl, node, cookie, env, digest, owner):
    # Fixed read-only calls on the already admitted local runtime node only.
    prep.require(re.fullmatch(r"pg30v53_[a-f0-9]{12}@127\.0\.0\.1", node) and
                 re.fullmatch(r"[a-f0-9]{48}", cookie) and prep.HEX64.fullmatch(digest) and
                 re.fullmatch(r"pg30v53-act-[a-f0-9]{16}", owner),
                 "machine verification requires exact owned runtime inputs")
    expr = f"""
    N = '{node}', M = {MACHINE},
    V = rpc:call(N, M, version, [], 3000),
    {{file, _}} = rpc:call(N, code, is_loaded, [M], 3000),
    {{M, Bytes, _}} = rpc:call(N, code, get_object_code, [M], 3000),
    {{ok, {{M, LoadedId}}}} = beam_lib:md5(Bytes),
    LoadedId = rpc:call(N, M, module_info, [md5], 3000),
    SHA = string:lowercase(binary:encode_hex(crypto:hash(sha256, Bytes))),
    {{ok, single}} = rpc:call(N, application, get_env, [imboy_journal, mode], 3000),
    {{ok, {{dedicated, <<"{owner}">>}}}} = rpc:call(N, application, get_env, [imboy, journal_lease_tenant], 3000),
    {{ok, {{imboy_journal, N}} = Server}} = rpc:call(N, imboy_journal, server_id, [], 3000),
    {{ok, [Server], Server}} = rpc:call(N, ra, members, [Server, 3000], 4000),
    {{ok, #{{effective_machine_version := Effective}}, Server}} =
        rpc:call(N, ra, member_overview, [Server, 3000], 4000),
    io:format("~B|~s|~B~n", [V, SHA, Effective]), halt(0).
    """
    args = [str(erl), "-no_dot_erlang", "-noshell", "-start_epmd", "false",
            "-kernel", "inet_dist_use_interface", "{127,0,0,1}", "-name",
            f"pg30_mv_{secrets.token_hex(4)}@127.0.0.1", "-setcookie", cookie,
            "-eval", expr]
    observed = prep.command(args, "owned loaded Journal machine verifier", env=env, timeout=30)
    prep.require(observed == f"{MACHINE_VERSION}|{digest}|{MACHINE_VERSION}\n",
                 "loaded/effective Journal machine versions or BEAM bytes differ")
    return MACHINE_VERSION, MACHINE_VERSION


def validate_public_receipt(raw: IO, pg, candidate):
    # Readiness never attests formal blue-green or outage verdicts; only a
    # real dual-slot attester outside this diagnostic lane may do that.
    expected = {"stage": "NATIVE_PHASE1_LIVE_READINESS", "backend_head": prep.BACKEND,
                "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
                "candidate": {"tar_sha256": candidate["archive_sha256"], "beam_sha256": candidate["archive_beam_sha256"]},
                "pg_container_id": pg["container_id"], "pg_system_identifier": pg["system_identifier"],
                "phase": "phase1_delivery", "owned_app_pg_matches": True, "loopback_only": True,
                "journal_c2g_fixture_groups": 1, "signed_fixture_tokens_minted": 5,
                "journal_loaded_machine_version": MACHINE_VERSION, "journal_effective_machine_version": MACHINE_VERSION,
                "pg_postmaster_unchanged": True,
                "short": "NOT_RUN", "formal_pg30": "NOT_RUN",
                "blue_green_rollback": "NOT_RUN", "a2_a3_a4": "NOT_ATTESTED"}
    observed = json.load(raw)
    prep.require(json.dumps(observed, sort_keys=True) == json.dumps(expected, sort_keys=True),
                 "readiness receipt does not bind exact same-job fixture")
    prep.require(re.fullmatch("[0-9]{1,20}", expected["pg_system_identifier"]) and
                 prep.HEX64.fullmatch(expected["pg_container_id"]) and
                 prep.HEX64.fullmatch(expected["candidate"]["tar_sha256"]) and
                 len(expected["candidate"]["beam_sha256"]) == 9 and
                 all(re.fullmatch("[a-z0-9_]+", module) and prep.HEX64.fullmatch(digest)
                     for module, digest in expected["candidate"]["beam_sha256"].items()),
                 "readiness receipt contains inadmissible public fields")
    return expected


def rtc_seed_sql(psql, pg, admin):
    env = dict(prep.env_clean(), PGSSLMODE="disable", PGPASSFILE="/dev/null", PGCONNECT_TIMEOUT="3")
    base = [str(psql), "-XqAtw", "-v", "ON_ERROR_STOP=1", "-h", "127.0.0.1",
            "-p", str(pg["port"]), "-d", prep.PG_DB, "-U", prep.PG_ADMIN]
    def seed_sql(code, vars=()):
        call = list(base)
        for name, value in vars:
            call += ["-v", f"{name}={value}"]
        return prep.command(call, "fresh owned RTC fixture seed",
                            env=dict(env, PGPASSWORD=admin), data=code + "\n", timeout=60)
    return seed_sql


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check-host-policy", action="store_true")
    parser.add_argument("--confirm-owned-short-95s", action="store_true")
    parser.add_argument("--confirm-owned-formal-1800s", action="store_true")
    inputs = ("repo", "owned", "publisher", "archive", "psql", "otp")
    for name in inputs:
        parser.add_argument("--" + name, type=Path)
    args = parser.parse_args()
    available = sum(getattr(args, name) is not None for name in inputs)
    requested = args.confirm_owned_short_95s or args.confirm_owned_formal_1800s
    if args.confirm_owned_short_95s and args.confirm_owned_formal_1800s:
        parser.error("choose either the sequential diagnostic or the formal blue-green lane")
    if (args.check_host_policy and (available != 0 or requested)) or (
            not args.check_host_policy and available != len(inputs)):
        parser.error("choose host-policy preflight or supply all same-job readiness inputs")
    stage = "host"
    try:
        os.umask(0o077)
        if not args.check_host_policy:
            formal.authorize(requested, os.environ)
        prep.native_actions()
        stage = "loopback_policy"
        prove_backend_cgroup()
        if args.check_host_policy:
            return
        stage = "fixture_binding"
        repo = prep.git_candidate(args.repo)
        mod = prep.admission(repo)
        owned, pg = migration.owned_fixture(args, mod)
        gateway = same_owned_bridge(mod, pg)
        migration_receipt = json.loads(prep.regular(owned / "migration-receipt.json").read_text())
        prep.require(migration_receipt.get("backend_head") == prep.BACKEND and
                     migration_receipt.get("migration_head") == migration_expectation.expected_head(repo) and
                     migration_receipt.get("dirty") is False and
                     migration_receipt.get("runtime_role_non_superuser") is True and
                     migration_receipt.get("runtime_c2g_fence_acl_verified") is True and
                     migration_receipt.get("witness_verifier") == "installed_vector_verified" and
                     migration_receipt.get("system_identifier") == pg["system_identifier"] and
                     migration_receipt.get("container_id") == pg["container_id"] and
                     migration_receipt.get("bridge_id") == pg["bridge_id"],
                     "fixture must pass its exact same-job migration stage first")
        candidate = json.loads(prep.regular(owned / "candidate-binding.json").read_text())
        payload = args.publisher.resolve(strict=True)
        archive = args.archive.resolve(strict=True)
        native = args.otp.resolve(strict=True)
        job = Path(os.environ["PG30_ROOT"]).resolve(strict=True)
        prep.require(native == job / "otp" and payload == job / "publisher-payload" and
                     archive.parent.parent == Path(os.environ["RUNNER_TEMP"]).resolve(strict=True) and
                     archive.parent.name.startswith("pg30-v53-continuation.") and
                     archive.name == "frozen-940ee56d2-relx.tar.gz",
                     "expected verified same-job owned native inputs")
        expect = prep.build_receipt(payload / "payload/backend/delivery-build/build.env")
        prep.require(expect.get("PRODUCT_PROFILE") == "phase1_delivery" and expect.get("BUILD_FORMAT") == "1",
                     "only the publicly built phase1 lab release is expected")
        dep_receipt = prep.regular(payload / "payload/backend/delivery-build/dependency-commits.tsv")
        journal_rows = [line.split("\t") for line in dep_receipt.read_text().splitlines()
                        if line.startswith("imboy_journal\t")]
        prep.require(journal_rows == [["imboy_journal", prep.JOURNAL]],
                     "actual built Journal dependency does not match the frozen source")
        archived = prep.archive_evidence(archive, candidate["archive_sha256"],
                                         (*mod.CANDIDATE_BEAMS, MACHINE))
        machine_digest = archived.pop(MACHINE)
        prep.require(archived == candidate["archive_beam_sha256"] and candidate["backend_head"] == prep.BACKEND
                     and candidate["backend_tree"] == prep.TREE and candidate["journal_head"] == prep.JOURNAL,
                     "expected exact frozen archive/source/BEAM set")
        root = prep.private_run()
        sys.path.insert(0, str(repo / FIXTURE))
        import pg30v52_controller as controller
        os.environ["PSYCOPG_IMPL"] = "python"
        import psycopg
        if requested:
            from websockets.asyncio.client import connect
            prep.require(callable(connect), "missing stock short WebSocket runtime")
        prep.require(psycopg.pq.version() == 180007, "stock SQL runner must use native PG18.7 libpq")
        os.environ.update({"PATH": f"{native}/bin:{NATIVE_OS_PATH}",
                           "ERL_FLAGS": "+S 2:2 +SDcpu 1 +SDio 1", "PGSSLMODE": "disable",
                           "PGPASSFILE": "/dev/null"})
        http, epmd, dist, rpc, s3, admin = portset(mod, pg["port"])
        node = f"pg30v53_{secrets.token_hex(6)}@127.0.0.1"
        cfg = SimpleNamespace(node=node, epmd_port=epmd, cookie_file=str(root / "cookie"),
                              pg_host="127.0.0.1", pg_port=pg["port"], pg_db=prep.PG_DB,
                              pg_owner=pg["owner"], pg_container=pg["owner"] + "-pg",
                              pg_container_id=pg["container_id"], pg_password_file=str(owned / "pg-app-password"),
                              candidate_tar=str(archive), candidate_sha256=candidate["archive_sha256"],
                              http_base=f"http://127.0.0.1:{http}", ws_url=f"ws://127.0.0.1:{http}/api/v1/ws")
        controller.safe_endpoints(cfg)
        env = dict(prep.env_clean(), ERL_EPMD_PORT=str(epmd), ERL_FLAGS=os.environ["ERL_FLAGS"],
                   ERL_EPMD_ADDRESS="127.0.0.1", PGSSLMODE="disable", PGPASSFILE="/dev/null")
        stage = "pg_roles"
        psql = args.psql.resolve(strict=True)
        app, control, projector, sql = attest_pg(owned, pg, psql, gateway,
                                                 head=migration_expectation.expected_head(repo))
        started_query = "SELECT pg_postmaster_start_time()::text"
        postmaster = sql(started_query, NATIVE_USER, app)
        prep.require(len(postmaster.splitlines()) == 1 and bool(postmaster.strip()),
                     "PG uptime witness unavailable")
        stage = "scoped_pg"
        prep.require(scoped_pg_connectivity(psql, job, root, pg, app, projector),
                     "authenticated PG is not available to the owned Backend loopback policy")
        stage = "release_ownership"
        backend = payload / "payload/backend"
        prep.command(["sha256sum", "--quiet", "-c", "BUILD_FILES.sha256"], "fresh frozen publisher hash", cwd=backend)
        release = root / "backend"
        shutil.copytree(backend, release, symlinks=False)
        stage = "loopback_garage"
        pin = json.loads(prep.regular(repo / prep.STOCK_PINS).read_text())["garage"]
        with ExitStack() as stack:
            access, key = setup_garage(stack, payload / "payload/garage/garage", pin["sha256"],
                                       root, rpc, s3, admin, env)
            stage = "loopback_backend"
            proc = foreground(stack, [str(native / "bin/epmd"), "-address", "127.0.0.1", "-port", str(epmd)],
                              env, root / "epmd.private.log", root)
            wait_port(epmd, proc)
            unit, envfile = start_backend(stack, root, node, dist, epmd, http, pg, (app, control, projector),
                                          (access, key, s3), release, repo, native / "bin/erl")
            stage = "readyz"
            if not controller.wait_http_readyz(cfg.http_base, cfg.node, 120):
                # Probing after the original timeout is diagnostic only. It can
                # never relabel this failed attempt or extend its readiness gate.
                record = diag.diagnose(cfg.http_base, cfg.node, unit, root, native / "bin/epmd", epmd, dist, env)
                prep.write_json(job / "live-readyz-diagnostic.private.json", diag.validate(record))
                raise ValueError("candidate /readyz did not prove exact isolated node")
            stage = "live_binding"
            names = prep.command([str(native / "bin/epmd"), "-port", str(epmd), "-names"],
                                 "owned EPMD registration", env=env)
            registered = re.findall(r"(?m)^name ([A-Za-z0-9_]+) at port ([0-9]+)$", names)
            prep.require(registered == [(node.split("@")[0], str(dist))],
                         "owned EPMD does not contain exactly the candidate node")
            seen = bind_stock(controller, cfg, pg, candidate)
            stage = "c2g_cutover"
            cli = ["escript", str(repo / "scripts/imboy_ctl"), "db"]
            ctl_env = dict(env, IMBOY_CTL_NODE=node, IMBOY_CTL_COOKIE=private_value(root / "cookie", 48))
            for action in ("c2g-backfill", "c2g-cutover-check"):
                out = prep.command(cli + [action], action, env=ctl_env, timeout=45)
                prep.require("C2G_CUTOVER=OK groups=1" in out.splitlines(), "C2G committed fence/Ra readback mismatch")
            prep.require(sql(f"SELECT count(*) FROM public.msg_journal_c2g_cutover WHERE group_id={GROUP}") == "1\n",
                         "committed C2G PG fence absent")
            # c2g-cutover-check above verified the exact fixture tenant/group
            # fence in the Journal. This single local Journal server is the
            # same configured server backing that partition.
            stage = "journal_machine_version"
            loaded_machine, effective_machine = verify_machine(
                native / "bin/erl", node, private_value(root / "cookie", 48), env, machine_digest, pg["owner"])
            stage = "live_fixture_tokens"
            token_file(repo, cfg, root, env, controller)
            prep.require(sql(started_query, NATIVE_USER, app) == postmaster and
                         bind_stock(controller, cfg, pg, candidate) == seen,
                         "PG uptime or loaded candidate changed during readiness")
            report = {"stage": "NATIVE_PHASE1_LIVE_READINESS", "backend_head": prep.BACKEND,
                      "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
                      "candidate": seen, "pg_container_id": pg["container_id"],
                      "pg_system_identifier": pg["system_identifier"], "phase": "phase1_delivery",
                      "owned_app_pg_matches": True, "loopback_only": True,
                      "journal_c2g_fixture_groups": 1,
                      "signed_fixture_tokens_minted": len(TARGET_ROLES),
                      "journal_loaded_machine_version": loaded_machine,
                      "journal_effective_machine_version": effective_machine,
                      "pg_postmaster_unchanged": True,
                      "short": "NOT_RUN", "formal_pg30": "NOT_RUN", "a2_a3_a4": "NOT_ATTESTED",
                      "blue_green_rollback": "NOT_RUN"}
            if args.confirm_owned_short_95s:
                tokens = json.loads(prep.regular(root / TOKENS).read_text())
                short.valid_tokens(tokens, controller.decode_token_claims, TARGET_ROLES, time.time())
                bind = lambda: bind_stock(controller, cfg, pg, candidate)
                stage = "sequential_restart_diagnostic"
                # This drill stops one fresh unit before starting another against
                # the same rendered release, node name, port and Journal data
                # directory. It is a SEQUENTIAL-RESTART DIAGNOSTIC only: it
                # cannot attest dual-artifact blue-green, independent Journal,
                # Nginx cutover, drain or A2/A3/A4, and must never release the
                # 95s window, negative controls or long_default.
                def start_unit(label):
                    launched = launch_unit(stack, release, envfile, root / "backend.private.log")
                    prep.require(controller.wait_http_readyz(cfg.http_base, cfg.node, 120),
                                 f"{label} Backend unit did not become ready")
                    return launched
                bg_ctx = SimpleNamespace(
                    controller=controller, cfg=cfg, root=root, env=env, pg=pg,
                    candidate=candidate, seen=seen, group=GROUP, repo=repo,
                    sql=lambda query: sql(query, NATIVE_USER, app),
                    bind=bind,
                    postmaster=lambda: sql(started_query, NATIVE_USER, app),
                    journal_witness=lambda: verify_machine(
                        native / "bin/erl", node, private_value(root / "cookie", 48),
                        env, machine_digest, pg["owner"]),
                    tokens=tokens, signing_key=controller.fixture_signing_key(root / HMAC_PATH),
                    unit=unit, port=http,
                    stop_unit=stop_owned_unit, start_unit=start_unit,
                    failure_path=job / bluegreen.FAILURE)
                bg_evidence = bluegreen.attest(bg_ctx)
                # Keep the private receipt raw: the CI gate re-validates the
                # full diagnostic schema independently and only then projects
                # the bounded public subset for upload.
                bluegreen.validate_diagnostic(bg_evidence)
                prep.write_json(job / bluegreen.DIAGNOSTIC, bg_evidence)
                # Reliable rejection self-check: if the formal gate ever Accepted
                # a diagnostic receipt, fail closed here instead of opening any outage.
                try:
                    formal.validate_bluegreen(bg_evidence, candidate, pg)
                except ValueError:
                    pass
                else:
                    raise ValueError("sequential restart diagnostic was accepted by the formal gate")
                from io import StringIO
                hold_report = validate_public_receipt(
                    StringIO(json.dumps(report, sort_keys=True)), pg, candidate)
                raise DiagnosticHold(hold_report)
            if args.confirm_owned_formal_1800s:
                # Formal lane: only a PASS blue-green admission document derived
                # from the same-job dual-slot rehearsal (never a sequential
                # diagnostic) opens the fixed 95s window, the reviewed negative
                # controls and the 1800s long window on this owned fixture.
                stage = "bluegreen_gate"
                bg_doc = json.loads(prep.regular(job / proof.OUTPUT).read_text())
                gate = formal.validate_bluegreen(bg_doc, candidate, pg)
                prep.require(gate.get("a2_a3_a4") == "PASS"
                             and gate.get("blue_green_rollback") == "PASS",
                             "blue-green admission gate did not pass")
                tokens = json.loads(prep.regular(root / TOKENS).read_text())
                short.valid_tokens(tokens, controller.decode_token_claims, TARGET_ROLES, time.time())
                bind = lambda: bind_stock(controller, cfg, pg, candidate)
                stage = "baseline_membership"
                from io import StringIO
                ready = validate_public_receipt(StringIO(json.dumps(report, sort_keys=True)), pg, candidate)
                prep.write_json(job / "formal-lane-readiness.private.json", ready)
                admit_owned_membership(
                    bind, seen,
                    lambda query: sql(query, NATIVE_USER, app),
                    lambda epoch: membership.journal_roster(native / "bin/erl", cfg, pg, env,
                                                            private_value(root / "cookie", 48), epoch),
                    lambda: membership.self_leave(controller, cfg, tokens["dave"],
                                                  controller.fixture_signing_key(root / HMAC_PATH),
                                                  root / "empty-membership-frames"),
                    lambda record: prep.write_json(job / membership.PROOF, record),
                )
                stage = "fixed_formal"
                formal_proof = formal.run(controller, cfg, root, env, pg, candidate, seen, GROUP,
                                          repo, Path(sys.executable), rtc_seed_sql(psql, pg, control),
                                          TOKENS, HMAC_PATH, bind, job / formal.FORMAL_FAILURE,
                                          bluegreen=bg_doc, short_output=job / short.SHORT_OUTPUT)
                prep.write_json(job / formal.FORMAL_OUTPUT, formal_proof)
        stage = "receipt"
        from io import StringIO
        validated = validate_public_receipt(StringIO(json.dumps(report, sort_keys=True)), pg, candidate)
        prep.write_json(root / "live-readiness.json", validated)
        print(json.dumps(validated, sort_keys=True))
    except DiagnosticHold as hold:
        # Exit code 3 is the dedicated HOLD signal: phase-1 readiness succeeded
        # and a diagnostic receipt exists on disk, but formal admission stays
        # refused. Readiness failures (and every other exception) exit 2.
        prep.write_json(root / "live-readiness.json", hold.receipt)
        print(json.dumps(hold.receipt, sort_keys=True), flush=True)
        parser.exit(EXIT_DIAGNOSTIC_HOLD,
                    "PG30_DIAGNOSTIC_HOLD stage=sequential_restart_diagnostic formal_pg30=NOT_RUN\n")
    except Exception:
        # Native dependency exceptions can contain connection metadata. The CI
        # receipt sees only this fixed operation, never an exception or raw log.
        parser.exit(2, f"PG30_PHASE1_LIVE_REFUSED stage={stage}\n")


if __name__ == "__main__":
    main()
