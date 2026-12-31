#!/usr/bin/env python3
"""Frozen V5.3 prep only. Never starts the app, stops PG or runs an outage."""

import argparse
import hashlib
import importlib.util
import ipaddress
import json
import os
import platform
import re
import secrets
import socket
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path, PurePosixPath

import migration_expectation
from pg_readiness import poll_owned_pg

BACKEND = "940ee56d20882ab1be960268a6bf72e44635eb73"
TREE = "1c66c6b6812c46375798e9deef175422544f75fd"
JOURNAL = "0227e190929ac032f775ee416661b846ae1cec7c"
PG_VERSION = "18.7"
PG_DB = "imboy_pg30_isolated"
PG_ADMIN = "pg30_bootstrap"
EXT_VERSIONS = {"vector": "0.8.7", "postgis": "3.6.4", "timescaledb": "2.32.3", "pg_jieba": "1.1.1"}
HEX64 = re.compile(r"[0-9a-f]{64}")
IMAGE_ID = re.compile(r"sha256:[0-9a-f]{64}")
FIXTURE_ENTRYPOINT = "/usr/local/bin/pg30-fixture-entrypoint"
RUNTIME = {"SOURCE_SHA": BACKEND, "OS_ID": "ubuntu", "OS_VERSION_ID": "24.04",
           "ARCH": "x86_64", "OTP_VERSION": "29.2.1", "ERTS_VERSION": "17.1.4"}
STOCK_PINS = "scripts/ci/native-eunit-pins.json"
SENSITIVE_ENV = ("PGPASSWORD", "PGSERVICE", "PGSERVICEFILE", "PGHOST", "PGPORT",
                 "PGUSER", "PGDATABASE", "PGOPTIONS", "PGPASSFILE", "PGSSLMODE",
                 "POSTGRES_PASSWORD", "COMPOSE_FILE", "COMPOSE_PROJECT_NAME",
                 "COMPOSE_PROFILES", "COMPOSE_ENV_FILES", "COMPOSE_PATH_SEPARATOR",
                 "COMPOSE_IGNORE_ORPHANS", "COMPOSE_REMOVE_ORPHANS", "COMPOSE_DEBUG")


def require(condition, message):
    if not condition:
        raise ValueError(message)


def command(args, label, *, timeout=30, cwd=None, env=None, data=None):
    # Captured stderr may contain ephemeral credentials. Never print it.
    run = subprocess.run(args, cwd=cwd, env=env, input=data, capture_output=True,
                         text=True, timeout=timeout, check=False)
    require(run.returncode == 0, f"{label} exited {run.returncode}")
    return run.stdout


def env_clean():
    return {k: v for k, v in os.environ.items()
            if k not in SENSITIVE_ENV and not k.startswith("PG")}


def regular(path):
    require(not path.is_symlink() and path.is_file(), f"expected a regular non-symlink file: {path.name}")
    return path


def stream_sha256(stream):
    h = hashlib.sha256()
    for chunk in iter(lambda: stream.read(1024 * 1024), b""):
        h.update(chunk)
    return h.hexdigest()


def digest(path):
    with regular(path).open("rb") as stream:
        return stream_sha256(stream)


def write_private(path, value):
    fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as output:
        output.write(value)


def write_json(path, value):
    write_private(path, json.dumps(value, indent=2, sort_keys=True) + "\n")


def git_candidate(repo):
    repo = repo.resolve(strict=True)
    head = command(["git", "-C", str(repo), "rev-parse", "HEAD"], "Git HEAD").strip()
    tree = command(["git", "-C", str(repo), "rev-parse", "HEAD^{tree}"], "Git tree").strip()
    require((head, tree) == (BACKEND, TREE), "checkout is not the frozen Backend commit and tree")
    require(not command(["git", "-C", str(repo), "status", "--porcelain", "--untracked-files=normal"],
                        "checkout status").strip(), "frozen checkout is not clean")
    deps = (repo / "include/deps.mk").read_text()
    rows = [ln.split()[-1] for ln in deps.splitlines() if ln.startswith("dep_imboy_journal = ")]
    require(rows == [JOURNAL], "frozen checkout does not pin the expected Journal")
    return repo


def admission(repo):
    py = repo / "test/acceptance/delivery/pg30v52/pg30v52_admission.py"
    spec = importlib.util.spec_from_file_location("candidate_admission", py)
    mod = importlib.util.module_from_spec(spec)
    sys.dont_write_bytecode = True
    spec.loader.exec_module(mod)
    return mod


def build_receipt(path):
    data = {}
    for line in regular(path).read_text().splitlines():
        if "=" not in line or line.startswith("#"):
            continue
        key, value = line.split("=", 1)
        require(key not in data, f"duplicate build receipt field: {key}")
        data[key] = value
    require(all(data.get(k) == v for k, v in RUNTIME.items()), "native build receipt does not bind frozen source/OTP/platform")
    return data


def archive_evidence(path, reviewed_sha, beams, *, backend_head=BACKEND):
    require(bool(HEX64.fullmatch(reviewed_sha)), "archive SHA must have 64 lowercase hex digits")
    require(digest(path) == reviewed_sha, "release archive SHA differs from reviewed value")
    with tarfile.open(path, "r:gz") as tar:
        entries = tar.getmembers()
        require(all(not PurePosixPath(e.name).is_absolute() and ".." not in PurePosixPath(e.name).parts for e in entries),
                "archive member path escaping")
        require(len({e.name for e in entries}) == len(entries), "archive has duplicate member names")
        def single(matches, name):
            require(len(matches) == 1, f"archive must contain exactly one regular {name}")
            return tar.extractfile(matches[0])
        native = single([m for m in entries if m.isfile() and m.name == "erts-17.1.4/bin/beam.smp"],
                        "erts-17.1.4/bin/beam.smp").read(64)
        require(native[:6] == b"\x7fELF\x02\x01" and native[18:20] == b"\x3e\x00",
                "archive BEAM runtime is not a native Linux x86-64 ELF")
        manifest = {}
        for beam in beams:
            matches = [m for m in entries if m.isfile() and m.name.startswith("lib/")
                       and m.name.endswith(f"/ebin/{beam}.beam")]
            manifest[beam] = stream_sha256(single(matches, f"{beam}.beam"))
        sha_head = [m for m in entries if m.isfile() and m.name == "etc/source-head"]
        if sha_head:
            require(single(sha_head, "etc/source-head").read(42) == (backend_head + "\n").encode(),
                    "archive's etc/source-head disagrees with frozen source")
    return manifest


def release_prep(args, repo, mod):
    receipt = build_receipt(args.build_receipt)
    beams = archive_evidence(args.release, args.release_sha256, mod.CANDIDATE_BEAMS)
    info = {"backend_head": BACKEND, "backend_tree": TREE, "journal_head": JOURNAL,
            "archive_sha256": args.release_sha256, "archive_beam_sha256": beams,
            "build_receipt_sha256": digest(args.build_receipt),
            "architecture": "linux/x86_64", "otp": "29.2.1", "erts": "17.1.4",
            "candidate_binding": "archive_only_not_runtime",
            "migration_head_expected": migration_expectation.expected_head(repo)}
    info["scope"] = args.scope
    if args.scope == "prod-shaped":
        require(args.t6_manifest is not None and args.t6_manifest_sha256 is not None,
                "prod-shaped scope requires separately reviewed genuine T6 Pro manifest and SHA")
        require(digest(args.t6_manifest) == args.t6_manifest_sha256, "reviewed T6 manifest SHA disagrees")
        t6 = json.loads(regular(args.t6_manifest).read_text())
        expect = {k: info[k] for k in ("backend_head", "archive_sha256", "archive_beam_sha256")}
        require(t6.get("profile") == "pro" and all(t6.get(k) == v for k, v in expect.items()),
                "T6 Pro profile or frozen source/archive/BEAM binding differs; phase1 is not Pro")
        require(receipt.get("BUILD_FORMAT") != "1" and receipt.get("PRODUCT_PROFILE") == "pro",
                "native phase1 delivery build.env cannot attest a genuine Pro artifact")
        info["t6_reviewed_manifest_sha256"] = args.t6_manifest_sha256
    return info


def native_actions():
    require(os.environ.get("GITHUB_ACTIONS") == "true" and os.environ.get("RUNNER_OS") == "Linux"
            and os.environ.get("RUNNER_ARCH") == "X64", "fixture startup is restricted to authorized Actions Linux X64")
    require(platform.machine() == "x86_64" and platform.system() == "Linux", "native Linux x86_64 host required")
    osrel = Path("/etc/os-release").read_text()
    require(re.search(r'(?m)^ID="?ubuntu"?$', osrel) and re.search(r'(?m)^VERSION_ID="?24\.04"?$', osrel),
            "Ubuntu 24.04 host required")
    require(not (os.environ.get("DOCKER_CONTEXT") and os.environ.get("DOCKER_HOST")),
            "ambiguous Docker endpoint environment")
    host = os.environ.get("DOCKER_HOST") or command(
        ["docker", "context", "inspect", "--format", "{{.Endpoints.docker.Host}}"],
        "local Docker context").strip()
    require(host.startswith("unix:///"), "only a local Docker Unix socket may own the fixture")
    arch = command(["docker", "info", "--format", "{{.OSType}}/{{.Architecture}}"], "Docker platform").strip()
    require(arch in ("linux/x86_64", "linux/amd64"), "native x64 Docker daemon required")


def fresh_port(reserved):
    for _ in range(10):
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as sock:
            sock.bind(("127.0.0.1", 0))
            port = sock.getsockname()[1]
        if port not in reserved:
            return port
    raise ValueError("no unreserved local IPv4 port")


def compose_spec(owner, port, image, image_cfg, password):
    # Only accept the candidate-bound fixture builder output. No product Docker image substitution.
    volumes = set(image_cfg.get("Volumes") or {})
    require(volumes == {"/var/lib/postgresql"}, "PG image needs one standard PostgreSQL volume (no anonymous mounts)")
    mount = volumes.pop()
    img_env = dict(item.split("=", 1) for item in image_cfg.get("Env", []) if "=" in item)
    pgdata = img_env.get("PGDATA", "")
    require(pgdata == mount or pgdata.startswith(mount + "/"), "image PGDATA must be inside the admitted named volume")
    entry = image_cfg.get("Entrypoint") or []
    require(entry == [FIXTURE_ENTRYPOINT], "image must use the dedicated V5.3 fixture entrypoint")
    labels = image_cfg.get("Labels") or {}
    require(labels.get("org.imboy.pg30.source") == BACKEND and
            bool(HEX64.fullmatch(labels.get("org.imboy.pg30.pg-payload-sha256", ""))),
            "PG fixture image is not bound to this frozen source and pinned native PG payload")
    return {
        "name": owner,
        "services": {
            "pg": {
                "image": image, "platform": "linux/amd64", "pull_policy": "never",
                "container_name": owner + "-pg", "restart": "no", "privileged": False,
                "labels": {"org.imboy.pg30.owner": owner, "org.imboy.pg30.source": BACKEND},
                "environment": {
                    "POSTGRES_USER": PG_ADMIN, "POSTGRES_PASSWORD": password,
                    "POSTGRES_DB": PG_DB, "POSTGRES_HOST_AUTH_METHOD": "scram-sha-256",
                },
                "command": ["postgres", "-c", "shared_preload_libraries=pg_jieba,timescaledb,pg_stat_statements",
                            "-c", "timescaledb.telemetry_level=off", "-c", "timezone=UTC",
                            "-c", "log_statement=none", "-c", "listen_addresses=*"],
                "ports": [{"host_ip": "127.0.0.1", "target": 5432, "published": str(port), "protocol": "tcp"}],
                "networks": ["fixture"],
                "volumes": [{"type": "volume", "source": "pgdata", "target": mount}],
            },
        },
        "volumes": {"pgdata": {"name": owner + "-pgdata", "labels": {"org.imboy.pg30.owner": owner}}},
        "networks": {"fixture": {"name": owner + "-fixture", "driver": "bridge",
                                "labels": {"org.imboy.pg30.owner": owner}}},
    }



def verify_fixture_bridge(owner, network, container_id=None, container=None):
    name = owner + "-fixture"
    labels = network.get("Labels") or {}
    members = (network.get("Containers") or {})
    require(network.get("Name") == name and network.get("Driver") == "bridge"
            and bool(HEX64.fullmatch(str(network.get("Id", ""))))
            and labels.get("org.imboy.pg30.owner") == owner
            and labels.get("com.docker.compose.project") == owner
            and set(members) == ({container_id} if container_id is not None else set()),
            "fixture Docker bridge owner/membership differs")
    configs = (network.get("IPAM") or {}).get("Config") or []
    require(len(configs) == 1, "fixture bridge must have exactly one IPv4 subnet")
    try:
        address = ipaddress.IPv4Address(configs[0]["Gateway"])
        subnet = ipaddress.IPv4Network(configs[0]["Subnet"])
    except (TypeError, ValueError, KeyError):
        raise ValueError("fixture bridge should have one exact IPv4 gateway and subnet") from None
    private = any(subnet.subnet_of(ipaddress.IPv4Network(block))
                  for block in ("10.0.0.0/8", "172.16.0.0/12", "192.168.0.0/16"))
    require(private and address in subnet and address not in (subnet.network_address, subnet.broadcast_address),
            "fixture bridge gateway must belong to the exact private RFC1918 subnet")
    if container_id is not None:
        connections = ((container.get("NetworkSettings") or {}).get("Networks") or {})
        require(set(connections) == {name}, "fixture container must join only its owned bridge")
        attached = connections[name]
        try:
            member = ipaddress.IPv4Address(attached["IPAddress"])
        except (TypeError, ValueError, KeyError):
            raise ValueError("fixture bridge container must have an exact IPv4 assignment") from None
        require(member in subnet and address != member and attached.get("Gateway") == str(address)
                and attached.get("NetworkID") == network.get("Id"),
                "fixture bridge gateway does not bind the exact owned container")
    return str(address)


def prelaunch_fixture_container(raw, owner, image_id, port):
    cid = raw.get("Id", "")
    cfg = raw.get("HostConfig") or {}
    labels = (raw.get("Config") or {}).get("Labels") or {}
    require(HEX64.fullmatch(cid) and raw.get("Name") == "/" + owner + "-pg"
            and raw.get("Image") == image_id and labels.get("org.imboy.pg30.owner") == owner
            and labels.get("org.imboy.pg30.source") == BACKEND
            and (raw.get("State") or {}).get("Status") == "created"
            and (raw.get("State") or {}).get("Running") is False,
            "fixture compose create must precede starting the exact owned image")
    require(cfg.get("NetworkMode") == owner + "-fixture" and cfg.get("Privileged") is False
            and (cfg.get("RestartPolicy") or {}).get("Name") in ("", "no")
            and cfg.get("PortBindings") == {"5432/tcp": [{"HostIp": "127.0.0.1", "HostPort": str(port)}]}
            and [(m.get("Type"), m.get("Name")) for m in (raw.get("Mounts") or [])]
                == [("volume", owner + "-pgdata")],
            "fixture compose create has inadmissible network/mount/host port publication")
    return cid


def pg_route_gateway(routes):
    rows = [parts[2] for row in routes.splitlines() if len(parts := row.split()) >= 8
            and parts[1] == "00000000" and parts[3] == "0003" and parts[7] == "00000000"]
    require(len(rows) == 1 and bool(re.fullmatch(r"[0-9A-F]{8}", rows[0])),
            "fixture container route does not identify a unique IPv4 gateway")
    return str(ipaddress.IPv4Address(bytes.fromhex(rows[0])[::-1]))

def extensions(repo):
    pins = json.loads((repo / STOCK_PINS).read_text())
    exts = pins.get("extensions")
    require(isinstance(exts, list) and len(set(exts)) == len(exts) == 12
            and set(EXT_VERSIONS) <= set(exts)
            and all(re.fullmatch("[a-z0-9_]+", name) for name in exts), "frozen PG extension inventory disagrees")
    return sorted(exts)


def attest_extensions(rows, expected):
    version_rows = [line.split("\t") for line in rows.strip().splitlines()]
    require(len(version_rows) == len(expected) and all(len(row) == 3 for row in version_rows),
            "invalid extension SQL receipt")
    versions = {name: installed for name, installed, default in version_rows
                if installed and installed == default}
    require(len(versions) == len(expected) and set(versions) == set(expected), "extension set or installed/default versions differ")
    require(all(versions[k] == v for k, v in EXT_VERSIONS.items()), "frozen PG third-party extension version mismatch")
    return versions


def private_run():
    temp = Path(os.environ["RUNNER_TEMP"]).resolve(strict=True)
    require(temp.is_dir() and temp.stat().st_uid == os.getuid(), "runner-private user-owned temporary root required")
    return Path(tempfile.mkdtemp(prefix="pg30-v53-prep-", dir=temp))


def pg_fixture(args, repo, mod, artifact):
    require(args.launch_synthetic_fixture, "explicit synthetic fixture launch flag is required")
    native_actions()
    require(bool(IMAGE_ID.fullmatch(args.pg_image)), "supply the explicitly built local native PG fixture image ID")
    pgimg = json.loads(command(["docker", "image", "inspect", args.pg_image], "approved local PG image"))[0]
    require(pgimg.get("Os") == "linux" and pgimg.get("Architecture") == "amd64", "PG image must have linux/amd64 manifest")
    require(pgimg.get("Id") == args.pg_image, "missing immutable resolved PG image ID")
    snap = os.environ.get("PG30_APT_SNAPSHOT", "")
    labels = (pgimg.get("Config") or {}).get("Labels") or {}
    require(re.fullmatch(r"20[0-9]{6}T[0-9]{6}Z", snap) and labels.get("org.imboy.pg30.apt-snapshot") == snap,
            "fixture image provenance differs from the same publisher Ubuntu snapshot")
    # Use the reviewed ELF/runtime receipt host psql path, not a developer shell's PG aliases.
    psql_bin = regular(args.psql.resolve(strict=True))
    require(os.access(psql_bin, os.X_OK) and str(psql_bin).endswith("/psql"), "explicit executable psql required")
    psql_v = command([str(psql_bin), "--version"], "host psql check").strip()
    require(re.search(r"\b18\.7\b", psql_v) is not None, "host psql is not PG18.7")
    port = fresh_port(mod.RESERVED_PORTS)
    owner = f"pg30v53-act-{secrets.token_hex(8)}"
    for noun, expected in (("container", owner + "-pg"), ("volume", owner + "-pgdata"),
                           ("network", owner + "-fixture")):
        labels = {
            "container": ["docker", noun, "ls", "-a", "--format", "{{.Names}}"],
            "volume": ["docker", noun, "ls", "--format", "{{.Name}}"],
            "network": ["docker", noun, "ls", "--format", "{{.Name}}"],
        }
        listed = command(labels[noun], f"fresh PG owner {noun} check").splitlines()
        require(expected not in listed, f"proposed fresh PG {noun} already exists")
    root = private_run()
    password = secrets.token_hex(24)
    env = env_clean()
    write_json(root / "candidate-binding.json", artifact)
    write_private(root / "pg-bootstrap-password", password + "\n")
    prep = {"stage": "PREP_ONLY_NOT_PG30_ACCEPTANCE", "owner": owner,
            "database": PG_DB, "host": "127.0.0.1", "port": port, "backend_head": BACKEND}
    write_json(root / "pending-owner.json", prep)
    cfg = root / "compose.private.json"
    c = compose_spec(owner, port, args.pg_image, pgimg.get("Config") or {}, password)
    write_json(cfg, c)
    label = "PG fixture filesystem ownership gate"
    guard = ["bash", str(repo / "scripts/checks/check_resource_isolation.sh")]
    command(guard + ["compose-check", "-p", owner, "-f", str(cfg)], label, cwd=root, env=env)

    # Separate creation from start; prove the stopped resource's exact owning bridge
    # and gateway before PostgreSQL initializes its SCRAM configuration.
    print(f"owned_prep_directory={root}", flush=True)
    command(["docker", "compose", "-p", owner, "-f", str(cfg), "create", "--pull", "never", "pg"],
            "new synthetic PG fixture compose create", cwd=root, env=env, timeout=90)
    def inspect_container(target):
        return json.loads(command(["docker", "inspect", "--type", "container", target],
                                  "owned PG inspect", env=env))[0]
    def inspect_bridge():
        values = json.loads(command(["docker", "network", "inspect", owner + "-fixture"],
                                    "fixture owned bridge inspect", env=env))
        require(len(values) == 1, "fixture bridge inspect did not identify one exact network")
        return values[0]
    volume = owner + "-pgdata"
    def verify_volume(exact):
        refs = command(["docker", "ps", "-aq", "--no-trunc", "--filter", "volume=" + volume],
                       "exclusive named volume check", env=env)
        require(refs.split() == [exact], "data volume is not exclusive to this fixture")
    exact = prelaunch_fixture_container(inspect_container(owner + "-pg"), owner, pgimg["Id"], port)
    verify_volume(exact)
    initial_bridge = inspect_bridge()
    gateway = verify_fixture_bridge(owner, initial_bridge)
    # Docker start by immutable ID cannot re-resolve a different Compose image.
    command(["docker", "start", exact], "new synthetic PG fixture startup", env=env, timeout=90)
    raw = inspect_container(exact)
    mod.pg_container_identity(raw, exact, "127.0.0.1", port, owner)
    require(raw.get("Image") == pgimg["Id"], "fixture image changed before launch")
    require((raw.get("Config") or {}).get("Labels", {}).get("org.imboy.pg30.source") == BACKEND, "fixture source label mismatch")
    verify_volume(exact)
    active_bridge = inspect_bridge()
    require(initial_bridge.get("Id") == active_bridge.get("Id")
            and verify_fixture_bridge(owner, active_bridge, exact, raw) == gateway,
            "verified owned bridge changed during immutable container start")
    route = command(["docker", "exec", exact, "cat", "/proc/net/route"],
                    "fixture gateway kernel route readback", env=env)
    require(pg_route_gateway(route) == gateway, "fixture kernel route differs from its owned bridge gateway")

    host_env = dict(env, LC_ALL="C", PGPASSWORD=password, PGCONNECT_TIMEOUT="2",
                    PGPASSFILE="/dev/null", PGSSLMODE="disable")
    psql = [str(psql_bin), "-XqAtw", "-F", "\t", "-v", "ON_ERROR_STOP=1",
            "-h", "127.0.0.1", "-p", str(port), "-U", PG_ADMIN]
    def sql(q, *, db=PG_DB, label="owned loopback PG SQL"):
        require(db in ("postgres", PG_DB), "outside fixture database names")
        return command(psql + ["-d", db, "-c", q], label, timeout=30, env=host_env)

    ready = poll_owned_pg(psql + ["-d", "postgres", "-c", "SELECT 1"], host_env, exact, env,
                          lambda record: write_json(root / "pg-readiness-diagnostic.json", record))
    require(ready, "owned PG startup/loopback readiness failed; see the typed diagnostic")
    host_source = sql("SELECT host(inet_client_addr())", db="postgres").strip()
    require(host_source in (gateway, "127.0.0.1"),
            "authenticated SQL source does not match the owned gateway or IPv4 loopback")
    inside = command(["docker", "exec", "--env", "PGPASSWORD", exact, "psql",
                      "-XqAtw", "-v", "ON_ERROR_STOP=1", "-h", "127.0.0.1", "-p", "5432",
                      "-U", PG_ADMIN, "-d", "postgres", "-c", "SELECT host(inet_client_addr())"],
                     "inside fixture password-authenticated loopback readback", env=host_env, timeout=10)
    require(inside == "127.0.0.1\n", "inside fixture password-authenticated loopback differs")
    identity = sql("SELECT current_database(), current_setting('server_version_num'), system_identifier::text FROM pg_control_system()", db="postgres")
    db, vnum, sid = identity.strip().split("\t")
    require(db == "postgres" and vnum == "180007" and sid.isdigit(), "owned PG SQL DB/version/identity mismatch")
    control = command(["docker", "exec", "-e", "LC_ALL=C", exact, "sh", "-c",
                       'test -n "$PGDATA" && exec pg_controldata "$PGDATA"'], "owned PG physical identity")
    require(any(line.partition(":")[0].strip() == "Database system identifier"
                and line.partition(":")[2].strip() == sid for line in control.splitlines()),
            "actual loopback SQL system identifier does not match physical PG container")
    require(sql(f"SELECT count(*) FROM pg_database WHERE datname='{PG_DB}'", db="postgres") == "0\n",
            "fresh fixture already contains a test database")
    sql(f"CREATE DATABASE {PG_DB}", db="postgres")
    require(sql("SELECT current_database()") == PG_DB + "\n", "owned test database not selected")
    names = extensions(repo)
    available = sql("SELECT name, default_version, default_version FROM pg_available_extensions WHERE name IN (" +
                    ",".join("'" + n + "'" for n in names) + ")")
    attest_extensions(available, names)
    sql("BEGIN;" + "".join(f'CREATE EXTENSION IF NOT EXISTS "{name}";' for name in names) + "COMMIT;",
        label="owned PG extension create operation")
    ext_result = sql("SELECT e.extname, e.extversion, a.default_version FROM pg_extension e JOIN pg_available_extensions a "
                     "ON a.name=e.extname WHERE e.extname IN (" + ",".join("'" + n + "'" for n in names) + ") ORDER BY e.extname")
    versions = attest_extensions(ext_result, names)
    # Canonical function use against an owned schema. BEGIN/ROLLBACK retains no probe table.
    check = sql("BEGIN; CREATE TABLE pg30_extension_probe(time TIMESTAMPTZ NOT NULL,v INTEGER); "
                "SELECT hypertable_id > 0 FROM create_hypertable('pg30_extension_probe','time'); "
                "SELECT round('[1,2]'::vector <-> '[1,2]'::vector) = 0, ST_SRID(ST_SetSRID(ST_MakePoint(1,2),4326)) = 4326, "
                "length(encode(digest('pg30-explicit-test','sha256'),'hex')) = 64, "
                "'A'::citext = 'a'::citext, unaccent('á') = 'a', similarity('abc','abc') = 1, "
                "to_tsvector('jiebacfg','中文分词测试') <> ''::tsvector, "
                "sort(ARRAY[2,1]) = ARRAY[1,2], true FROM (SELECT count(*) FROM pg_stat_statements) AS pgss; ROLLBACK;",
                label="owned PG extension functionality probe operation")
    require(check.splitlines() == ["t", "\t".join(["t"] * 9)], "owned PG extension functionality probe failed")
    prep.update({"container_id": exact, "image_id": pgimg["Id"], "pg_version": PG_VERSION, "system_identifier": sid,
                 "ext_versions": versions, "ownership": "PHYSICAL_AND_LOOPBACK_SQL_MATCH", "apt_snapshot": snap,
                 "dedicated_bridge_gateway_and_route_match": True, "bridge_id": active_bridge["Id"],
                 "published_authenticated_client_source": "owned_bridge_gateway" if host_source == gateway else "ipv4_loopback",
                 "container_loopback_authenticated": True,
                 "migration_status": "NOT_RUN", "live_app_binding": "NOT_RUN",
                 "pg30_outage": "NOT_RUN", "a2_a3_a4_s8": "NOT_ATTESTED_BY_THIS_STAGE"})
    write_json(root / "pg-prep-receipt.json", prep)
    print(json.dumps(prep, sort_keys=True))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("archive-check", "fixture"))
    parser.add_argument("--repo", type=Path, required=True)
    parser.add_argument("--release", type=Path, required=True, help="normal exact relx archive, not outer native payload")
    parser.add_argument("--release-sha256", required=True, help="reviewed exact archive SHA from paired native build")
    parser.add_argument("--build-receipt", type=Path, required=True)
    parser.add_argument("--scope", choices=("core-lab", "prod-shaped"), required=True)
    parser.add_argument("--t6-manifest", type=Path)
    parser.add_argument("--t6-manifest-sha256")
    parser.add_argument("--pg-image", help="local fixture image ID from build_pg_fixture.sh; no pulls")
    parser.add_argument("--psql", type=Path)
    parser.add_argument("--launch-synthetic-fixture", action="store_true")
    args = parser.parse_args()
    try:
        os.umask(0o077)
        repo = git_candidate(args.repo)
        mod = admission(repo)
        artifact = release_prep(args, repo, mod)
        if args.action == "archive-check":
            require(not args.launch_synthetic_fixture, "archive-check never starts a fixture")
            print(json.dumps(artifact, sort_keys=True))
        else:
            require(args.pg_image and args.psql, "PG fixture startup requires approved image and host psql")
            pg_fixture(args, repo, mod, artifact)
    except (ValueError, OSError, KeyError, subprocess.TimeoutExpired, tarfile.TarError) as err:
        # OSError details can expose workspace metadata. Only invariant messages are echoed.
        msg = str(err) if isinstance(err, ValueError) else type(err).__name__
        parser.exit(2, f"PREP_REFUSED: {msg}\n")


if __name__ == "__main__":
    main()
