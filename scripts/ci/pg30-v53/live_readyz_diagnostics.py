"""Fixed-scope diagnostics for an already-failed frozen live readiness probe."""
import http.client
import json
import os
import re
import stat
import subprocess
from urllib.parse import urlsplit

import prepare_v53 as prep

HTTP_CODES = {"http_unauthorized", "http_not_found", "http_server_error", "http_other", "reply_not_json",
              "connection_refused", "connection_timed_out", "connection_closed", "transport_error",
              "livez_live", "livez_unexpected", "reported_ready_after_deadline", "readyz_degraded",
              "node_mismatch", "readyz_unexpected"}
UNIT_STATES = {"active", "activating", "deactivating", "inactive", "failed", "unknown"}
UNIT_SUB = {"running", "dead", "failed", "start", "start-pre", "stop-sigterm", "exited", "unknown"}
UNIT_RESULT = {"success", "exit-code", "signal", "core-dump", "timeout", "resources", "protocol",
               "start-limit-hit", "oom-kill", "unknown"}
LOAD = {"loaded", "not-found", "error", "bad-setting", "unknown"}
DB = {"up", "down", "unknown"}
TSID = {"ready", "clock_unsafe", "not_initialized", "unknown"}
RUNTIME = {"ready", "starting", "draining", "degraded", "unknown"}
EPMD = {"expected_node_registered", "candidate_absent", "unexpected_node_or_port", "epmd_unavailable"}
LOG_CODES = {
    "otp_loader_or_native_library": r"error while loading shared libraries|undefined symbol|failed to load NIF|nif_library_not_loaded",
    "exec_or_release_file": r"Failed at step EXEC|cannot execute|Exec format error|cannot open .*\.(?:boot|config)|could not find .*start.*boot",
    "epmd_or_distribution": r"Protocol inet_tcp: register/listen error|nodistribution|econnrefused.*epmd|failed to connect to epmd",
    "pg_pool_or_auth": r"pg_unreachable|password authentication failed|password is authentication|role_projector_(?:role|privilege)_mismatch|role_projection_pool_unready",
    "journal_bootstrap": r"journal_(?:start|load)_failed|journal_data_dir_must_be_absolute|journal_identity_mismatch|journal_rekey_in_progress",
    "attachment_registry": r"attachment_registry_(?:invalid|missing)|invalid_attachment_registry|invalid_attachment_storage_registry",
    "runtime_config_or_keys": r"\binvalid_config\b|invalid_secret|missing_required_secret|solidified_key_missing|jwt_key_missing|invalid_secret_length",
    "group_subscription": r"group_subscription_(?:not_ready|failed)",
    "http_listener": r"listener_start_failed|eaddrinuse",
    "supervisor_or_application_exit": r"Kernel pid terminated|application_start_failure|Runtime terminating during boot|reached_max_restart_intensity",
    "filesystem_permissions": r"permission denied|Operation not permitted|\beacces\b|\beperm\b",
    "storage_full": r"No space left on device|\benospc\b",
}


def known(value, options):
    return value if isinstance(value, str) and value in options else "unknown"


def status_payload(path, code, payload, expected_node):
    out = {"signal": "readyz_unexpected" if path == "/readyz" else "livez_unexpected"}
    if code in (401, 403):
        return {"signal": "http_unauthorized"}
    if code == 404:
        return {"signal": "http_not_found"}
    if code != 200 and code != 503:
        return {"signal": "http_server_error" if 500 <= code < 600 else "http_other"}
    if not isinstance(payload, dict):
        return {"signal": "reply_not_json"}
    if path == "/livez":
        return {"signal": "livez_live" if code == 200 and payload.get("status") == "live" else "livez_unexpected"}
    out.update(db=known(payload.get("db"), DB), tsid=known(payload.get("tsid"), TSID),
               runtime=known(payload.get("runtime"), RUNTIME))
    if payload.get("node") != expected_node:
        out["signal"] = "node_mismatch"
    elif code == 503 and payload.get("status") == "degraded":
        out["signal"] = "readyz_degraded"
    elif code == 200 and payload.get("status") == "ok":
        out["signal"] = "reported_ready_after_deadline"
    return out


def sample_http(base, path, expected_node):
    loc = urlsplit(base)
    prep.require(loc.scheme == "http" and loc.hostname == "127.0.0.1" and loc.username is None
                 and loc.password is None and loc.port and 1024 < loc.port <= 65535
                 and re.fullmatch(r"pg30v53_[a-f0-9]{12}@127\.0\.0\.1", expected_node)
                 and path in ("/livez", "/readyz"), "diagnostic requires the exact local lab endpoint")
    conn = http.client.HTTPConnection("127.0.0.1", loc.port, timeout=2)
    try:
        conn.request("GET", path)
        res = conn.getresponse()
        raw = res.read(16385)
        payload = None
        if len(raw) <= 16384 and res.status in (200, 503):
            try:
                payload = json.loads(raw)
            except (ValueError, UnicodeError, RecursionError):
                pass
        return status_payload(path, res.status, payload, expected_node)
    except ConnectionRefusedError:
        return {"signal": "connection_refused"}
    except TimeoutError:
        return {"signal": "connection_timed_out"}
    except (http.client.HTTPException, ConnectionResetError):
        return {"signal": "connection_closed"}
    except OSError:
        return {"signal": "transport_error"}
    finally:
        conn.close()


def unit_summary(load, active, sub, result, exit_status):
    try:
        status = int(exit_status)
    except (TypeError, ValueError):
        status = None
    return {"load": known(load, LOAD), "active": known(active, UNIT_STATES),
            "sub": known(sub, UNIT_SUB), "result": known(result, UNIT_RESULT),
            "exec_status": status if status is not None and 0 <= status <= 255 else None}


def inspect_unit(unit):
    prep.require(re.fullmatch(r"pg30-[a-f0-9]{16}\.service", unit), "require scoped Backend unit")
    try:
        cmd = subprocess.run(["systemctl", "show", unit, "-p", "LoadState", "-p", "ActiveState",
                              "-p", "SubState", "-p", "Result", "-p", "ExecMainStatus"],
                             timeout=4, text=True, capture_output=True, check=False)
        info = dict(row.split("=", 1) for row in cmd.stdout.splitlines() if "=" in row)
    except (OSError, subprocess.TimeoutExpired, UnicodeError):
        info = {}
    return unit_summary(*(info.get(key) for key in ("LoadState", "ActiveState", "SubState", "Result", "ExecMainStatus")))


def tail(path, first=False):
    fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
    with os.fdopen(fd, "rb") as inp:
        st = os.fstat(inp.fileno())
        if not stat.S_ISREG(st.st_mode) or st.st_uid != os.getuid():
            return ""
        inp.seek(0 if first else max(0, st.st_size - 65536), os.SEEK_SET)
        return inp.read(65536).decode("utf-8", "replace")


def log_signals(root):
    codes = set()
    for relpath in ("backend.private.log", "data/backend/log/sasl-error.log", "backend/error.log",
                    "backend/log/error.log", "data/backend/erl_crash.dump"):
        try:
            content = tail(root / relpath, first=relpath.endswith("erl_crash.dump"))
        except OSError:
            continue
        codes.update(key for key, pattern in LOG_CODES.items() if re.search(pattern, content, re.IGNORECASE))
    return sorted(codes)


def epmd_state(binary, port, dist, node, env):
    try:
        names = subprocess.run([str(binary), "-port", str(port), "-names"], env=env, timeout=3,
                               text=True, capture_output=True, check=False)
    except (OSError, subprocess.TimeoutExpired, UnicodeError):
        return "epmd_unavailable"
    if names.returncode:
        return "epmd_unavailable"
    registered = re.findall(r"(?m)^name ([A-Za-z0-9_-]+) at port ([0-9]+)$", names.stdout)
    if not registered:
        return "candidate_absent"
    return ("expected_node_registered" if registered == [(node.split("@")[0], str(dist))]
            else "unexpected_node_or_port")


def diagnose(base, node, unit, root, epmd, port, dist, env):
    return {"stage": "LIVE_READYZ_FAILED_DIAGNOSTIC", "unit": inspect_unit(unit),
            "epmd": epmd_state(epmd, port, dist, node, env),
            "livez": sample_http(base, "/livez", node), "readyz": sample_http(base, "/readyz", node),
            "log_signals": log_signals(root)}


def validate(value):
    prep.require(isinstance(value, dict) and set(value) == {"stage", "unit", "epmd", "livez", "readyz", "log_signals"}
                 and value["stage"] == "LIVE_READYZ_FAILED_DIAGNOSTIC" and value["epmd"] in EPMD,
                 "unexpected diagnostic schema")
    u = value["unit"]
    safe = unit_summary(*(u.get(key) for key in ("load", "active", "sub", "result", "exec_status")))
    prep.require(json.dumps(u, sort_keys=True) == json.dumps(safe, sort_keys=True), "unexpected unit values")
    for name in ("livez", "readyz"):
        body = value[name]
        prep.require(set(body) in ({"signal"}, {"signal", "db", "tsid", "runtime"}) and body["signal"] in HTTP_CODES,
                     "unexpected HTTP readiness field")
        for field, options in (("db", DB), ("tsid", TSID), ("runtime", RUNTIME)):
            prep.require(body.get(field, "unknown") in options, "unexpected application readiness value")
    codes = value["log_signals"]
    prep.require(isinstance(codes, list) and codes == sorted(set(codes)) and all(c in LOG_CODES for c in codes),
                 "unexpected Backend log diagnostic field")
    return value


SCOPED_PG_CODES = {"probe_timeout", "identity_mismatch", "host_hba_source_unadmitted", "host_auth_refused",
                   "host_server_starting", "host_database_or_role_missing", "host_tcp_refused",
                   "host_tcp_timed_out", "host_transport_denied", "host_client_binary_failed",
                   "host_connection_closed", "host_client_signalled", "host_client_unclassified"}


def scoped_pg_failure(job, role, code):
    receipt = {"stage": "LIVE_SCOPED_PG_REFUSED", "role": role, "signal": code}
    prep.write_json(job / "live-readyz-diagnostic.private.json", validate_diag(receipt))
    return False


def validate_diag(value):
    if isinstance(value, dict) and value.get("stage") == "LIVE_SCOPED_PG_REFUSED":
        prep.require(set(value) == {"stage", "role", "signal"}
                     and value["role"] in {"imboy", "pg30_role_projection"}
                     and value["signal"] in SCOPED_PG_CODES, "unexpected scoped PG diagnostic values")
        return value
    return validate(value)
