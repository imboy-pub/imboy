"""Orchestrate one reviewed fixed short outage on the existing synthetic fixture only."""
import json
import math
import os
import re
import signal
import stat
import subprocess
import sys
import time

import prepare_v53 as prep

SHORT_REF = "refs/heads/ci/pg30-v53-x64-20261224-short"
PROFILE = "short_rehearsal"
OUTAGE_S = 95
BUSINESS_UNITS = 112
PRIMARY_SENDS = 154
PRIMARY_STEPS = frozenset({"c2c_send", "c2g_send", "s2c_delete", "c2g_action"})
REQUIRED_TOKEN_S = OUTAGE_S + 300
CLI_BUDGET_S = 600
RUN_SUFFIX = "-short95"
NATIVE_ROLES = ("alice", "bob", "carol", "dave")
SHORT_OUTPUT = "short-proof.private.json"
SHORT_FAILURE = "short-failure.private.json"
FAILURE_PHASES = frozenset({"token_admission", "fixture_admission", "controller_launch",
                            "controller_wait", "controller_result", "candidate_recovery",
                            "ledger_binding", "receipt"})
LEDGER_STATES = frozenset({"NOT_STARTED", "UNAVAILABLE", "BOUND_PREFIX", "UNBOUND_PREFIX"})
MARKS = {"pg_stop_command_started": "stop_command", "pg_down_detected": "pg_down",
         "pg_restart_command_started": "restart_command", "pg_ready": "pg_ready"}
OBSERVED = frozenset({"OBSERVED", "NOT_OBSERVED", "UNKNOWN"})
PG_CHECKS = frozenset({"NOT_CHECKED", "UNVERIFIED", "EXACT_SQL_RUNNING"})
WS_STATUS_CODES = frozenset({400, 401, 403, 404, 409, 429, 500, 502, 503, 504})
REFUSALS = frozenset({"missing_roles", "token_expired", "baseline_rejected", "driver_failed"})
RECEIPT_ASSERTIONS = frozenset({"READ_INPUTS", "IDENTITY", "VERDICT", "RECOVERY", "TIMING",
                                "PLAN_COUNTS", "REPORTED_COUNTS", "LEDGER_COUNTS"})
RECEIPT_COUNTS = ("plan_business_units", "reported_business_units", "reported_primary_sends",
                  "ledger_business_units", "ledger_primary_sends")
RECEIPT_TIMINGS = ("reported_unavailable_ms", "reported_sql_ready_ms", "reported_reconcile_ms")
MAX_DIAGNOSTIC_COUNT = 4096
MAX_DIAGNOSTIC_MS = CLI_BUDGET_S * 1000


def bounded_int(value, maximum):
    return value if type(value) is int and 0 <= value <= maximum else None


def reported_ms(value):
    if type(value) not in (int, float) or not 0 <= value <= CLI_BUDGET_S:
        return None
    return round(value * 1000)


def describe_receipt(receipt, plan, events):
    # These scalar projections are diagnostic claims, not an acceptance proof.
    # Do not export unit records, identity, raw input, errors or any absolute timestamps.
    report = receipt if isinstance(receipt, dict) else {}
    plan = plan if isinstance(plan, dict) else {}
    window = report.get("outage")
    window = window if isinstance(window, dict) else {}
    rows = [r for r in events if r.get("event") == "unit_finished" and r.get("family") != "control"]
    sends = [bounded_int(r.get("sent_count"), MAX_DIAGNOSTIC_COUNT) for r in rows]
    counts = (plan.get("planned_send_total"), report.get("planned_total"), report.get("actual_sent_total"),
              len(rows), sum(sends) if None not in sends else None)
    timings = (window.get("confirmed_unavailability_s"), window.get("outage_measured_seconds"),
               report.get("pg_ready_to_reconcile_s"))
    return {"assertion": "READ_INPUTS",
            **{k: bounded_int(v, MAX_DIAGNOSTIC_COUNT) for k, v in zip(RECEIPT_COUNTS, counts)},
            **{k: reported_ms(v) for k, v in zip(RECEIPT_TIMINGS, timings)}}


def validate_receipt_observation(record):
    prep.require(isinstance(record, dict)
                 and set(record) == {"assertion", *RECEIPT_COUNTS, *RECEIPT_TIMINGS}
                 and isinstance(record["assertion"], str) and record["assertion"] in RECEIPT_ASSERTIONS
                 and all(record[k] is None or bounded_int(record[k], MAX_DIAGNOSTIC_COUNT) is not None
                         for k in RECEIPT_COUNTS)
                 and all(record[k] is None or bounded_int(record[k], MAX_DIAGNOSTIC_MS) is not None
                         for k in RECEIPT_TIMINGS), "unexpected short receipt observation")
    return record


def at_receipt_assertion(observation, name):
    if observation is not None:
        observation["assertion"] = name


def observed_ledger(path, state, pg, candidate):
    initial = dict(ledger="UNAVAILABLE", connected=None, ws_http_codes=[], refusal=None,
                   **{value: "UNKNOWN" for value in MARKS.values()})
    if not state["child_started"]:
        return dict(initial, ledger="NOT_STARTED", connected=0,
                    **{value: "NOT_OBSERVED" for value in MARKS.values()})
    if not state["child_reaped"]:
        return initial
    try:
        fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
        with os.fdopen(fd, "rb") as file:
            info = os.fstat(file.fileno())
            prep.require(stat.S_ISREG(info.st_mode) and info.st_uid == os.getuid()
                         and info.st_mode & 0o077 == 0 and 0 < info.st_size <= 4 * 1024 * 1024,
                         "short ledger missing its private bounded source")
            data = file.read(4 * 1024 * 1024 + 1)
        prep.require(0 < len(data) <= 4 * 1024 * 1024 and data.endswith(b"\n"),
                     "short ledger is incomplete")
        rows = [json.loads(line) for line in data.splitlines()]
        prep.require(all(isinstance(row, dict) and type(row.get("seq")) is int and row["seq"] == i
                         and isinstance(row.get("event"), str) for i, row in enumerate(rows, 1)),
                     "short ledger sequence mismatch")
        start = rows[0]
        prep.require(start["event"] == "run_start" and start.get("profile") == PROFILE
                     and start.get("outage_seconds") == OUTAGE_S
                     and start.get("run_id") == pg["owner"] + RUN_SUFFIX, "wrong short ledger")
        bound = [r for r in rows if r["event"] == "pg_target_bound"]
        if not bound:
            prep.require(all(r["event"] not in MARKS for r in rows), "unbound PG events")
            return dict(initial, ledger="UNBOUND_PREFIX", connected=0,
                        **{value: "NOT_OBSERVED" for value in MARKS.values()})
        prep.require(len(bound) == 1 and bound[0].get("container_id") == pg["container_id"]
                     and bound[0].get("owner") == pg["owner"]
                     and bound[0].get("pg_system_id") == pg["system_identifier"]
                     and bound[0].get("candidate") == candidate
                     and bound[0].get("signed_client_requests") is True, "wrong short target")
        markers = {name: [r for r in rows if r["event"] == name] for name in MARKS}
        stop = markers["pg_stop_command_started"]
        for name, events in markers.items():
            prep.require(len(events) <= 1, "duplicate short milestone")
            if events:
                prep.require(stop and bound[0]["seq"] < stop[0]["seq"] <= events[0]["seq"]
                             and (name not in {"pg_stop_command_started", "pg_restart_command_started"}
                                  or events[0].get("container_id") == pg["container_id"])
                             and (name != "pg_ready" or events[0].get("pg_system_id") == pg["system_identifier"]),
                             "unbound or unordered short milestone")
        roles = {r.get("role") for r in rows if r["event"] == "role_connected"}
        prep.require(roles <= set(NATIVE_ROLES), "unknown short client role")
        ws_codes = {int(m.group(1)) for r in rows if r["event"] == "role_connect_failed"
                    and isinstance(r.get("error"), str) for m in
                    [re.fullmatch(r"InvalidStatus:server rejected WebSocket connection: HTTP ([45][0-9]{2})",
                                  r["error"])] if m}
        codes = {r.get("code") for r in rows if r["event"] == "violation"}
        why = ("missing_roles" if "sender_or_recipient_not_started" in codes
               else "token_expired" if "token_or_lease_expired_early" in codes else None)
        for row in rows:
            if row["event"] == "outage_driver_error" and isinstance(row.get("error"), str):
                why = "baseline_rejected" if row["error"].startswith("RuntimeError:PG stop refused: ") else "driver_failed"
        return dict(ledger="BOUND_PREFIX", connected=len(roles), refusal=why,
                    ws_http_codes=sorted(ws_codes & WS_STATUS_CODES),
                    **{key: "OBSERVED" if markers[name] else "NOT_OBSERVED" for name, key in MARKS.items()})
    except (OSError, ValueError, KeyError, TypeError, IndexError):
        return initial


def validate_failure(record):
    prep.require(isinstance(record, dict) and set(record) == {
        "stage", "phase", "stock_exit", "ledger", "connected", "ws_http_codes", "refusal",
        "pg_check", "fallback_restore", "receipt_observation", *MARKS.values()},
        "unexpected short failure schema")
    code, connected, statuses = record["stock_exit"], record["connected"], record["ws_http_codes"]
    prep.require(record["stage"] == "FIXED_95S_FAILED_NOT_ACCEPTANCE"
                 and record["phase"] in FAILURE_PHASES and record["ledger"] in LEDGER_STATES
                 and record["pg_check"] in PG_CHECKS and type(record["fallback_restore"]) is bool
                 and (code is None or (type(code) is int and -255 <= code <= 255))
                 and (connected is None or (type(connected) is int and 0 <= connected <= len(NATIVE_ROLES)))
                 and isinstance(statuses, list) and len(statuses) <= len(WS_STATUS_CODES)
                 and all(type(i) is int and i in WS_STATUS_CODES for i in statuses)
                 and (record["refusal"] is None or record["refusal"] in REFUSALS)
                 and all(record[key] in OBSERVED for key in MARKS.values()),
                 "unexpected short failure value")
    if record["phase"] == "receipt":
        validate_receipt_observation(record["receipt_observation"])
    else:
        prep.require(record["receipt_observation"] is None, "receipt observation outside receipt phase")
    return record


def authorize_short(requested, env):
    chosen = env.get("GITHUB_REF") == SHORT_REF
    prep.require(requested == chosen, "explicit short mode must match its dedicated review branch")
    if requested:
        prep.require(env.get("GITHUB_EVENT_NAME") == "push" and env.get("GITHUB_RUN_ATTEMPT") == "1",
                     "short proof allows only the first job of an explicit reviewed branch push")


def valid_tokens(tokens, decode, identities, now):
    prep.require(set(tokens) == set(NATIVE_ROLES) | {"bob2"} == set(identities), "five exact devices required")
    for role, (uid, did) in identities.items():
        item = tokens[role]
        claims = decode(item["token"])
        expires = claims.get("exp")
        prep.require(item["uid"] == uid and item["did"] == did and
                     str(claims.get("uid")) == str(uid) and claims.get("did") == did and
                     type(claims.get("ep")) is int and claims["ep"] > 0 and
                     type(expires) in (int, float) and math.isfinite(expires) and expires > now + REQUIRED_TOKEN_S,
                     "all five own fixture device tokens must cover more than 95+300 seconds")


def cli_args(ctrl, cfg, root, pg, candidate, group, tokens_path, key_path, run_dir):
    params = (("matrix", ctrl.with_name("send_matrix.json")), ("http-base", cfg.http_base),
              ("ws-url", cfg.ws_url), ("node", cfg.node), ("epmd-port", cfg.epmd_port),
              ("cookie-file", cfg.cookie_file), ("pg-host", "127.0.0.1"), ("pg-port", pg["port"]),
              ("pg-user", "imboy"), ("pg-db", prep.PG_DB), ("pg-password-file", cfg.pg_password_file),
              ("pg-container", cfg.pg_container), ("pg-container-id", pg["container_id"]),
              ("pg-owner", pg["owner"]), ("candidate-tar", cfg.candidate_tar),
              ("candidate-sha256", candidate["archive_sha256"]), ("tokens-file", root / tokens_path),
              ("sign-key-file", root / key_path), ("run-id", pg["owner"] + RUN_SUFFIX),
              ("run-dir", run_dir), ("group-id", group))
    args = [sys.executable, "-B", str(ctrl), "run", "--profile", PROFILE]
    for key, value in params:
        args.extend(["--" + key, str(value)])
    if candidate.get("migration_head_expected") in (398, 411):
        from rtc_handoff_v53 import core_args
        args.extend(core_args(cfg, run_dir))
    return args  # All other stock options (including probe timeouts) remain unmodified.


def session_records(events, identities, pg, candidate):
    def one(event):
        rows = [row for row in events if row.get("event") == event]
        prep.require(len(rows) == 1, "short ledger omits a unique controller event")
        return rows[0]
    start = one("run_start")
    bound = one("pg_target_bound")
    stop = one("pg_stop_command_started")
    prep.require(start["profile"] == PROFILE and start["outage_seconds"] == OUTAGE_S
                 and bound["container_id"] == stop["container_id"] == pg["container_id"]
                 and bound["owner"] == pg["owner"] and bound["pg_system_id"] == pg["system_identifier"]
                 and bound["pg_database"] == prep.PG_DB and bound["candidate"] == candidate
                 and bound["signed_client_requests"] is True and bound["seq"] < stop["seq"],
                 "short proof no longer matches its exact signed candidate and DB")
    connected = [row for row in events if row.get("event") == "role_connected"]
    ttls = [row for row in events if row.get("event") == "token_check"]
    prep.require(len(connected) == len(ttls) == len(NATIVE_ROLES)
                 and sorted(row["role"] for row in connected) == sorted(NATIVE_ROLES)
                 and sorted(row["role"] for row in ttls) == sorted(NATIVE_ROLES),
                 "all four live WS devices must be actually connected, while Bob2 stays offline")
    for row in connected:
        uid, did = identities[row["role"]]
        prep.require(str(row["uid"]) == str(uid) and row["did"] == did and bound["seq"] < row["seq"] < stop["seq"],
                     "WS device identity/ordering mismatch")
    for row in ttls:
        remaining = row["remaining_s"]
        prep.require(type(remaining) in (int, float) and math.isfinite(remaining)
                     and remaining > REQUIRED_TOKEN_S and bound["seq"] < row["seq"] < stop["seq"],
                     "stock short TTL admission was not positively observed")
    offline = one("offline_catchup")
    prep.require(one("pg_ready")["seq"] < offline["seq"] and
                 all(type(offline.get("expected_" + family)) is int and offline["expected_" + family] > 0
                     and offline.get("missing_" + family) == [] and offline.get("duplicate_" + family) == []
                     for family in ("c2c", "c2g", "s2c")) and offline.get("error") is None and
                 all(offline.get(k) is True for k in ("c2c_ack_ok", "s2c_ack_ok", "c2c_repeat_ack_ok",
                                                      "s2c_repeat_ack_ok", "drained_c2c", "drained_s2c")),
                 "Bob2 actual signed replay/ack evidence did not close all required paths")


def verify_counts(plan, receipt, events, observation=None):
    # Stock planned_total counts logical non-control units. Its actual_sent_total
    # sums primary requests: compound units can have two. ACK-only steps and
    # duplicate replays are checked by stock acceptance, but are not this counter.
    at_receipt_assertion(observation, "PLAN_COUNTS")
    expected = {}
    for unit in plan["units"]:
        if unit["family"] == "control":
            continue
        names = [step["step"] for step in unit["steps"]]
        count = sum(step in PRIMARY_STEPS for step in names)
        key = unit["unit_key"]
        prep.require(key not in expected and count > 0
                     and all(step in PRIMARY_STEPS or step == "device_ack" for step in names),
                     "invalid fixed short unit count")
        expected[key] = count
    at_receipt_assertion(observation, "REPORTED_COUNTS")
    prep.require(len(expected) == receipt["planned_total"] == plan["planned_send_total"] == BUSINESS_UNITS
                 and sum(expected.values()) == receipt["actual_sent_total"] == PRIMARY_SENDS,
                 "stock short business-unit and primary-send totals differ")
    at_receipt_assertion(observation, "LEDGER_COUNTS")
    observed = {}
    for row in events:
        if row.get("event") != "unit_finished" or row.get("family") == "control":
            continue
        key = row["unit_key"]
        count = row.get("sent_count")
        prep.require(key not in observed and key in expected and type(count) is int
                     and count == expected[key], "invalid or incomplete fixed short unit sends")
        observed[key] = count
    prep.require(observed == expected, "fixed short ledger lacks planned primary sends")


def public_short(receipt, receipt_hash, plan, pg, candidate, events, observation=None, *, source=None):
    at_receipt_assertion(observation, "IDENTITY")
    prep.require(receipt["profile"] == PROFILE and receipt["run_id"] == pg["owner"] + RUN_SUFFIX
                 and receipt["candidate"] == candidate and plan["profile"] == PROFILE
                 and plan["outage_seconds"] == OUTAGE_S and plan["matrix_id"] == receipt["matrix_id"]
                 and receipt["planned_digest"] == plan["planned_digest"]
                 and prep.HEX64.fullmatch(plan["planned_digest"]) and prep.HEX64.fullmatch(receipt_hash),
                 "stock short profile or exact input identity differs")
    at_receipt_assertion(observation, "VERDICT")
    prep.require(receipt["verdict"] == "PASS" and receipt["violations"] == [] and receipt["fault"] is None
                 and receipt["lease_check_1800s_continuity"] == "NOT_RUN",
                 "stock short verdict is not a clean short result")
    at_receipt_assertion(observation, "RECOVERY")
    prep.require(receipt["reconcile_ok"] is True and receipt["pre_recovery_missing"] == 0,
                 "stock short recovery or reconciliation did not pass")
    at_receipt_assertion(observation, "TIMING")
    outage = receipt["outage"]
    measured = outage["outage_measured_seconds"]
    down = outage["confirmed_unavailability_s"]
    reconcile = receipt["pg_ready_to_reconcile_s"]
    prep.require(all(type(value) in (int, float) and math.isfinite(value) for value in (down, measured, reconcile))
                 and OUTAGE_S <= down <= measured <= 120 and reconcile >= 0,
                 "stock short measured window differs")
    verify_counts(plan, receipt, events, observation)
    identity = {"backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL}
    if source and source.get("migration_head_expected") in (398, 411):
        identity = {key: source[key] for key in (*identity, "wip398", "controller_sha")}
    return {"stage": "NATIVE_PHASE1_FIXED_95S_SHORT", "profile": PROFILE, "verdict": "PASS",
            **identity,
            "candidate": candidate, "stock_plan_sha256": plan["planned_digest"],
            "observed_live_ws_devices": 4, "observed_online_and_offline_devices": 5, "offline_ack_replay": True,
            "token_remaining_required_more_than_s": REQUIRED_TOKEN_S, "observed_unavailability_s": down,
            "observed_sql_recovery_s": measured, "pg_ready_to_reconcile_s": reconcile,
            "planned_business_units": BUSINESS_UNITS, "observed_business_units": BUSINESS_UNITS,
            "planned_primary_sends": PRIMARY_SENDS, "observed_primary_sends": PRIMARY_SENDS,
            "stock_receipt_sha256": receipt_hash,
            "negative_controls": "NOT_RUN", "formal_pg30": "NOT_RUN", "a2_a3_a4": "NOT_ATTESTED"}


def exact_state(pg, docker_env, original=None):
    cid, owner = pg["container_id"], pg["owner"]
    raw = json.loads(prep.command(["docker", "inspect", "--type", "container", cid],
                                  "owned short PG state", env=docker_env))[0]
    h, c, state = raw["HostConfig"], raw["Config"], raw["State"]
    labels = c["Labels"]
    prep.require(prep.HEX64.fullmatch(cid) and raw["Id"] == cid and raw["Name"] == "/" + owner + "-pg"
                 and raw["Image"] == pg["image_id"] and labels.get("org.imboy.pg30.owner") == owner
                 and labels.get("org.imboy.pg30.source") == prep.BACKEND
                 and h["NetworkMode"] == owner + "-fixture" and h["Privileged"] is False
                 and h["RestartPolicy"]["Name"] in ("", "no") and h["PortBindings"] ==
                 {"5432/tcp": [{"HostIp": "127.0.0.1", "HostPort": str(pg["port"])}]}
                 and [(m.get("Type"), m.get("Name")) for m in raw["Mounts"]] == [("volume", owner + "-pgdata")]
                 and (state["Running"], state["Status"]) in ((True, "running"), (False, "exited")),
                 "short recovery may only target the exact fixture and original publication")
    refs = prep.command(["docker", "ps", "-aq", "--no-trunc", "--filter", "volume=" + owner + "-pgdata"],
                        "owned short PG volume", env=docker_env)
    prep.require(refs.split() == [cid], "short recovery PG volume is not exclusive")
    net = json.loads(prep.command(["docker", "network", "inspect", owner + "-fixture"],
                                  "owned short PG bridge", env=docker_env))[0]
    prep.require(net["Id"] == pg["bridge_id"], "short fixture bridge ID changed")
    if state["Running"]:
        prep.verify_fixture_bridge(owner, net, cid, raw)
    else:
        # Daemon disconnects stopped bridge endpoints; no unrelated participant allowed.
        prep.verify_fixture_bridge(owner, net)
        prep.require(original and state["StartedAt"] == original["StartedAt"],
                     "refusing to recover a changed stopped fixture")
    return state


def stop_child(child):
    if child.poll() is not None:
        return
    try:
        child.send_signal(signal.SIGINT)  # give stock rollback time to finish first
    except ProcessLookupError:
        child.wait(timeout=5)
        return
    try:
        child.wait(timeout=90)
    except subprocess.TimeoutExpired:
        os.killpg(child.pid, signal.SIGTERM)
        try:
            child.wait(timeout=10)
        except subprocess.TimeoutExpired:
            os.killpg(child.pid, signal.SIGKILL)
            child.wait(timeout=10)


def run(ctrl_mod, cfg, root, docker_env, pg, candidate_source, candidate, group, identities,
        tokens_path, key_path, bind, failure_path):
    state = dict(phase="token_admission", stock_exit=None, pg_check="NOT_CHECKED", fallback_restore=False,
                 child_started=False, child_reaped=False)
    run_dir = root / "short.private"
    try:
        return execute(ctrl_mod, cfg, root, docker_env, pg, candidate_source, candidate, group, identities,
                       tokens_path, key_path, bind, state, run_dir)
    except Exception:
        # Diagnostics are observation only. Never emit exception text, raw ledger
        # lines, credentials, filenames, or a successful proof for a failed run.
        try:
            evidence = {key: state[key] for key in ("phase", "stock_exit", "pg_check", "fallback_restore")}
            evidence.update(observed_ledger(run_dir / "ledger.jsonl", state, pg, candidate))
            evidence["receipt_observation"] = state.get("receipt_observation")
            evidence["stage"] = "FIXED_95S_FAILED_NOT_ACCEPTANCE"
            prep.write_json(failure_path, validate_failure(evidence))
        except (OSError, ValueError, KeyError, TypeError):
            pass  # preserve the original failure and all original recovery guards
        raise


def _confirm_restore(ctrl_mod, cfg, pg, docker_env, original, child, state, run_dir):
    state["pg_check"] = "UNVERIFIED"
    if child is not None:
        stop_child(child)
        state.update(child_reaped=child.poll() is not None, stock_exit=child.poll())
    pg_state = exact_state(pg, docker_env, original)
    if pg_state["Running"] is False:
        prep.require(child is not None and state["child_reaped"], "stock child not confirmed reaped")
        events = ctrl_mod.read_ledger(prep.regular(run_dir / "ledger.jsonl"))
        starts = [r for r in events if r.get("event") == "pg_stop_command_started"]
        bound = [r for r in events if r.get("event") == "pg_target_bound"]
        prep.require(len(bound) == 1 and bound[0]["owner"] == pg["owner"]
                     and bound[0]["pg_system_id"] == pg["system_identifier"]
                     and bound[0]["container_id"] == pg["container_id"]
                     and len(starts) == 1 and bound[0]["seq"] < starts[0]["seq"] and starts[0]["container_id"] == pg["container_id"]
                     and starts[0]["container"] == cfg.pg_container,
                     "cannot attribute stopped fixture to our stock controller; not restarting")
        prep.command(["docker", "start", pg["container_id"]], "exact owned fixture fallback restore",
                     env=docker_env, timeout=30)
        state["fallback_restore"] = True
    client = ctrl_mod.PG(cfg.pg_host, cfg.pg_port, "imboy", cfg.pg_db, cfg.pg_password_file)
    deadline = time.monotonic() + 45
    while not client.ready():
        prep.require(time.monotonic() < deadline, "owned test PG did not restore its authenticated SQL")
        time.sleep(.25)
    prep.require(exact_state(pg, docker_env, original)["Running"] is True and
                 client.system_identity() == pg["system_identifier"], "owned test PG identity changed")
    state["pg_check"] = "EXACT_SQL_RUNNING"


def run_owned(ctrl_mod, cfg, pg, docker_env, cli, run_dir, log, timeout, *, state=None, cwd=None):
    """Reap the exact child and confirm the dedicated PG before accepting any exit code."""
    if state is None:
        state = {"fallback_restore": False}
    original = exact_state(pg, docker_env)
    prep.require(original["Running"] is True, "owned fixture must be running")
    run_dir.mkdir(mode=0o700)
    child = None

    def interrupted(_signal, _frame):
        raise InterruptedError("owned controller wrapper interrupted")

    prior = signal.signal(signal.SIGTERM, interrupted)
    try:
        state["phase"] = "controller_launch"
        child = subprocess.Popen(cli, cwd=cwd, env=docker_env, stdout=log, stderr=log, start_new_session=True)
        state.update(phase="controller_wait", child_started=True)
        code = child.wait(timeout=timeout)
        state["stock_exit"] = code
    finally:
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
        old_int = signal.signal(signal.SIGINT, signal.SIG_IGN)
        try:
            _confirm_restore(ctrl_mod, cfg, pg, docker_env, original, child, state, run_dir)
        finally:
            signal.signal(signal.SIGTERM, prior)
            signal.signal(signal.SIGINT, old_int)
    state["phase"] = "controller_result"
    prep.require(not state["fallback_restore"], "controller did not independently restore PG")
    return code


def execute(ctrl_mod, cfg, root, docker_env, pg, candidate_source, candidate, group, identities,
            tokens_path, key_path, bind, state, run_dir):
    tokens = json.loads(prep.regular(root / tokens_path).read_text())
    valid_tokens(tokens, ctrl_mod.decode_token_claims, identities, time.time())
    state["phase"] = "fixture_admission"
    cli = cli_args(ctrl_mod.DEFAULT_MATRIX.with_name("pg30v52_controller.py"), cfg, root, pg, candidate_source,
                   group, tokens_path, key_path, run_dir)
    with (root / "short-controller.private.log").open("x", encoding="utf-8") as log:
        code = run_owned(ctrl_mod, cfg, pg, docker_env, cli, run_dir, log, CLI_BUDGET_S, state=state)
    prep.require(code == 0, "short controller failed")
    state["phase"] = "candidate_recovery"
    transport = {}
    if candidate_source.get("migration_head_expected") in (398, 411):
        from rtc_handoff_v53 import binding
        transport["fixture_tls"] = binding(ctrl_mod, cli, candidate_source)[2]
    prep.require(ctrl_mod.wait_http_readyz(cfg.http_base, cfg.node, 10, **transport) and bind() == candidate,
                 "original candidate node or SQL/BEAM identity did not recover")
    state["phase"] = "ledger_binding"
    events = ctrl_mod.read_ledger(prep.regular(run_dir / "ledger.jsonl"))
    session_records(events, identities, pg, candidate)
    state["phase"] = "receipt"
    observation = describe_receipt(None, None, events)
    state["receipt_observation"] = observation
    file = prep.regular(run_dir / "receipt.json")
    plan = json.loads(prep.regular(run_dir / "plan.json").read_text())
    receipt = json.loads(file.read_text())
    observation.update(describe_receipt(receipt, plan, events))
    return public_short(receipt, prep.digest(file), plan, pg, candidate, events, observation, source=candidate_source)
