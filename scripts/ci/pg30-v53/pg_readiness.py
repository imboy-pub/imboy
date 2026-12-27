"""Classify disposable fixture boot signals; never emit raw server/client logs."""

import json
import re
import subprocess
import time

BOOT_PHASES = {"entrypoint_admitted", "privilege_drop", "non_root_admitted", "initdb_started",
               "initdb_completed", "existing_major_verified", "postgres_exec"}


def client_code(stderr, rc, stdout):
    if rc == 0:
        return "select_one_ok" if stdout == "1\n" else "unexpected_probe_output"
    checks = (
        ("host_hba_source_unadmitted", r"no pg_hba[.]conf entry"),
        ("host_auth_refused", r"password authentication failed|no password supplied"),
        ("host_server_starting", r"database system is starting up|not yet accepting connections"),
        ("host_database_or_role_missing", r'(database|role) "[^"]+" does not exist'),
        ("host_tcp_refused", r"connection refused"),
        ("host_tcp_timed_out", r"timeout expired|timed out"),
        ("host_transport_denied", r"permission denied|operation not permitted"),
        ("host_client_binary_failed", r"error while loading shared libraries|undefined symbol|exec format error"),
        ("host_connection_closed", r"server closed the connection|connection reset|unexpected eof"),
    )
    for code, pattern in checks:
        if re.search(pattern, stderr, re.I):
            return code
    return "host_client_signalled" if rc < 0 else "host_client_unclassified"


def server_diagnosis(state, logs, inner_rc=None):
    status = state.get("Status")
    if status not in {"created", "running", "paused", "restarting", "removing", "exited", "dead"}:
        status = "unknown"
    phase = "not_observed"
    for line in logs.splitlines():
        marker = re.fullmatch(r"PG30_FIXTURE_BOOT:([a-z_]+)", line.strip())
        if marker and marker[1] in BOOT_PHASES:
            phase = marker[1]
    code = "server_unclassified"
    if state.get("OOMKilled") is True:
        code = "server_oom_killed"
    else:
        checks = (
            ("server_extension_binary_unavailable", r"could not access file [^\n]+(?:pg_jieba|timescaledb|pg_stat_statements)|could not load library|undefined symbol|error while loading shared libraries"),
            ("server_socket_creation_failed", r"could not create (?:any )?(?:TCP/IP|Unix-domain) socket|could not bind (?:IPv4|IPv6)|could not create lock file"),
            ("server_volume_permission", r"wrong ownership|invalid permissions|permission denied|operation not permitted"),
            ("server_storage_full", r"no space left on device"),
            ("server_locale_unavailable", r"invalid locale|locale name is not recognized|locale configuration"),
            ("server_data_dir_rejected", r"directory[^\n]+is not empty|data directory[^\n]+has wrong"),
            ("server_entrypoint_refused", r"PG30_FIXTURE_REFUSED:"),
            ("server_reported_listening", r"database system is ready to accept connections"),
        )
        for item, pattern in checks:
            if re.search(pattern, logs, re.I):
                code = item
                break
    admitted = {0: "accepting", 1: "starting_or_rejecting", 2: "no_response", 3: "invalid_probe"}
    exit_code = state.get("ExitCode")
    return {"container_state": status,
            "container_exit_code": exit_code if type(exit_code) is int and 0 <= exit_code <= 255 else None,
            "container_oom_killed": state.get("OOMKilled") is True,
            "boot_phase": phase, "server_signal": code,
            "container_loopback_pg_isready": admitted.get(inner_rc, "unavailable")}


def run_local(args, env=None, timeout=6):
    # bytes map avoids possible locale decode error; no raw byte is exported.
    return subprocess.run(args, env=env, timeout=timeout, capture_output=True,
                          text=True, encoding="utf-8", errors="replace", check=False)


def observe_container(exact_id, docker_env):
    if not re.fullmatch(r"[a-f0-9]{64}", exact_id):
        raise ValueError("PG readiness diagnosis requires the immutable full owned container ID")
    state, logs, inner_rc = {}, "", None
    try:
        info = run_local(["docker", "inspect", "--type", "container", "--format", "{{json .State}}", exact_id],
                         env=docker_env, timeout=5)
        if info.returncode == 0:
            value = json.loads(info.stdout)
            if isinstance(value, dict):
                state = value
        probe = run_local(["docker", "logs", "--tail", "65", exact_id], env=docker_env, timeout=6)
        if probe.returncode == 0:
            logs = (probe.stdout + "\n" + probe.stderr)[-65536:]
        if state.get("Running") is True:
            probe = run_local(["docker", "exec", "-e", "LC_ALL=C", exact_id, "pg_isready",
                               "-h", "127.0.0.1", "-p", "5432", "-d", "postgres", "-t", "2"],
                              env=docker_env, timeout=5)
            inner_rc = probe.returncode
    except (OSError, ValueError, subprocess.TimeoutExpired):
        pass  # A failed diagnostic must not replace the original readiness verdict.
    return server_diagnosis(state, logs, inner_rc)


def poll_owned_pg(client_args, env, exact_id, docker_env, diagnostic):
    start = time.monotonic()
    last = {"client_signal": "not_attempted", "client_exit_code": None}
    attempts = 0
    for attempts in range(1, 81):  # Same number, cadence and success assertion as the original gate.
        try:
            sample = run_local(client_args, env=env, timeout=6)
            tag = client_code(sample.stderr, sample.returncode, sample.stdout)
            last = {"client_signal": tag, "client_exit_code": sample.returncode}
            if tag == "select_one_ok":
                return True
            if sample.returncode not in (0, 1, 2, 3):
                break
        except subprocess.TimeoutExpired:
            last = {"client_signal": "host_client_timeout", "client_exit_code": None}
            break  # Preserve original timeout refusal.
        except OSError:
            last = {"client_signal": "host_client_exec_failed", "client_exit_code": None}
            break
        time.sleep(0.5)
    record = {"stage": "PG_OWNED_READINESS_FAILED", "tries": attempts,
              "elapsed_seconds": round(time.monotonic() - start, 3), **last,
              **observe_container(exact_id, docker_env)}
    diagnostic(record)
    return False
