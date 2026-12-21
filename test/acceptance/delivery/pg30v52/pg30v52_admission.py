"""Fail-closed evidence rules for the PG30 synthetic outage runner (no I/O)."""
import math
import re

MIN_OUTAGE_S = 1800
MIN_UNITS_PER_PHASE = 20
PROJECTION_BUDGET_S = 600
MAX_PG_PROBE_GAP_S = 6
MAX_HEARTBEAT_GAP_S = 90
CANDIDATE_BEAMS = (
    "imboy_app", "elib_pg", "msg_journal_c2c_delivery", "imboy_journal",
    "websocket_handler", "elib_cnv", "imboy_migrate",
    "webrtc_signal", "webrtc_ws_logic",
)
RESERVED_PORTS = {4323, 15432, 9800, 9801, 9706, 3900, 3901, 63603, 15447}
REQUIRED_LEASE_STAGES = (
    "baseline_before_outage", "outage_start", "outage_mid",
    "outage_boundary_before_restore", "recovery_after_readyz", "final_after_reconcile",
)


def number(value):
    return type(value) in (int, float) and math.isfinite(value)


def pg_container_identity(info, expected_id, host, port, owner=None):
    """Validate the exact local container and the *only* published PG endpoint."""
    cid = info.get("Id", "")
    if not re.fullmatch(r"[0-9a-f]{64}", cid) or cid != expected_id:
        raise ValueError("explicit full PG container ID must match immutable inspected ID")
    if host != "127.0.0.1" or port in RESERVED_PORTS:
        raise ValueError("PG target must be an unreserved IPv4 loopback endpoint")
    name = str(info.get("Name", "")).lstrip("/")
    if not re.fullmatch(r"pg30(?:v[0-9]+)?-[a-z0-9-]+", name):
        raise ValueError("PG container is not a named PG30 fixture")
    if owner is not None:
        if not re.fullmatch(r"pg30(?:v[0-9]+)?-[a-z0-9-]{6,}", owner) or not name.startswith(owner + "-"):
            raise ValueError("PG container name does not bind the explicit isolation owner")
        labels = (info.get("Config") or {}).get("Labels") or {}
        if labels.get("org.imboy.pg30.owner") != owner:
            raise ValueError("PG container lacks the explicit PG30 isolation owner label")
        for mount in info.get("Mounts") or ():
            if mount.get("Type") == "tmpfs":
                continue
            if mount.get("Type") == "volume" and str(mount.get("Name", "")).startswith(owner + "-"):
                continue
            raise ValueError("PG30 refuses a bind or a volume outside its owner namespace")
    elif any(m.get("Type") == "bind" for m in info.get("Mounts") or ()):
        raise ValueError("PG30 refuses a bind-mounted PG fixture")
    state = info.get("State") or {}
    if state.get("Running") is not True or state.get("Paused") or state.get("Restarting"):
        raise ValueError("PG fixture is not in a healthy running container")
    host_cfg = info.get("HostConfig") or {}
    if (host_cfg.get("RestartPolicy") or {}).get("Name", "") not in ("", "no"):
        raise ValueError("PG container restart policy must be disabled")
    for bindings in ((info.get("NetworkSettings") or {}).get("Ports"), host_cfg.get("PortBindings")):
        bindings = bindings or {}
        if bindings.get("5432/tcp") != [{"HostIp": host, "HostPort": str(port)}]:
            raise ValueError("PG endpoint is not the container's exact exclusive loopback publication")
        # Docker can list exposed ports without publishing them to the host.
        if any(key != "5432/tcp" and value not in (None, []) for key, value in bindings.items()):
            raise ValueError("PG fixture publishes an additional host port")
    return cid


def timed_event(records, name, add):
    entries = [r for r in records if r.get("event") == name]
    if len(entries) != 1 or not number(entries[0].get("ts_mono")):
        add("outage_evidence_incomplete", f"expected one monotonic {name} record")
        return {}
    return entries[0]


def check_observation(records, add, minimum=MIN_OUTAGE_S, require_candidate=True):
    bound = timed_event(records, "pg_target_bound", add)
    stop = timed_event(records, "pg_stop_command_started", add)
    down = timed_event(records, "pg_down_detected", add)
    restart = timed_event(records, "pg_restart_command_started", add)
    ready = timed_event(records, "pg_ready", add)
    if not all((bound, stop, down, restart, ready)):
        return None
    t0, t1 = down["ts_mono"], restart["ts_mono"]
    t2 = ready.get("observed_mono")
    if not number(t2) or t2 > ready["ts_mono"] + 0.001:
        add("outage_evidence_incomplete", "SQL-ready event has no verified monotonic observation")
        return None
    if not bound["ts_mono"] <= stop["ts_mono"] <= t0 < t1 < t2:
        add("outage_evidence_incomplete", "invalid PG baseline/stop/down/start/ready order")
    if (not re.fullmatch(r"[0-9]{1,20}", str(bound.get("pg_system_id", "")))
            or bound.get("pg_system_id") != ready.get("pg_system_id")
            or any(bound.get("container_id") != r.get("container_id") for r in (stop, restart))
            or not re.fullmatch(r"[0-9a-f]{64}", str(bound.get("container_id", "")))):
        add("outage_wrong_database", "PG identity or immutable container ID differs or is missing")
    candidate = bound.get("candidate") or {}
    hashes = candidate.get("beam_sha256") or {}
    if require_candidate and (
            bound.get("signed_client_requests") is not True
            or not re.fullmatch(r"[0-9a-f]{64}", str(candidate.get("tar_sha256", "")))
            or set(hashes) != set(CANDIDATE_BEAMS)
            or not all(re.fullmatch(r"[0-9a-f]{64}", str(h)) for h in hashes.values())):
        add("outage_candidate_unbound", "formal outage lacks signed fixture or frozen archive/BEAM identity")
    before = timed_event(records, "pg_stopped_before_sampling", add)
    after = timed_event(records, "pg_stopped_after_sampling", add)
    if before and after:
        if not stop["ts_mono"] <= before["ts_mono"] <= t0 < after["ts_mono"] <= t1:
            add("outage_evidence_incomplete", "stopped container attestations do not bracket samples")
        if (any(before.get(k) != after.get(k) for k in ("container_id", "started_at", "finished_at", "restart_count"))
                or before.get("container_id") != bound.get("container_id")
                or not before.get("started_at") or not before.get("finished_at")
                or type(before.get("restart_count")) is not int):
            add("outage_wrong_database", "container changed/restarted inside the proof window")
    if down.get("pg_status") != "NO_RESPONSE":
        add("outage_evidence_incomplete", "first down observation was not libpq NO_RESPONSE")
    samples = [r for r in records if r.get("event") == "pg_sample"]
    if not samples:
        add("outage_evidence_incomplete", "no PG observations during outage")
    elif any(not number(r.get("ts_mono")) for r in samples):
        add("outage_evidence_incomplete", "PG sample has no monotonic timestamp")
    else:
        stamp = [t0, *(r["ts_mono"] for r in samples), t1]
        if any(not 0 <= b - a < MAX_PG_PROBE_GAP_S for a, b in zip(stamp, stamp[1:])):
            add("outage_sampling_gap", f"non-monotonic samples or at least {MAX_PG_PROBE_GAP_S}s unobserved")
        if any(r.get("pg_status") != "NO_RESPONSE" for r in samples):
            add("outage_pg_reachable", "PG answered or the poll result was inconclusive")
        if samples[-1]["ts_mono"] - t0 < minimum:
            add("outage_below_minimum", f"last verified no-response sample is <{minimum}s after first")
    return t0, t1, t2, restart, ready


def check_leases(records, roles, role_uids, outage, add):
    t0, t1, ready_mono, restart, _ = outage
    end_epoch = restart.get("epoch")
    if not number(end_epoch):
        add("lease_evidence_incomplete", "PG restart wall anchor missing for signed lease expiry")
        return
    for ev in records:
        if ev.get("event") in ("lease_probe_failed", "heartbeat_failed", "baseline_heartbeat_failed",
                               "recovery_heartbeat_failed"):
            add("lease_evidence_incomplete", f"failed observation: {ev.get('stage', ev.get('event'))}")
    for role in roles:
        for stage in ("baseline_heartbeat", "recovery_heartbeat"):
            marks = [r for r in records if r.get("event") == stage and r.get("role") == role]
            if len(marks) != 1 or marks[0].get("pong") is not True:
                add("lease_evidence_incomplete", f"{stage}/{role} missing successful pong")
        stamps = [r["ts_mono"] for r in records if r.get("event") == "heartbeat_ok"
                  and r.get("role") == role and number(r.get("ts_mono"))
                  and t0 <= r["ts_mono"] <= t1]
        gaps = [t0, *stamps, t1]
        if any(not 0 <= b - a <= MAX_HEARTBEAT_GAP_S for a, b in zip(gaps, gaps[1:])):
            add("lease_evidence_incomplete", f"missing heartbeat continuity: {role}")
    snapshots = {}
    for r in records:
        if r.get("event") == "lease_snapshot":
            stage = r.get("stage")
            if stage in snapshots:
                add("lease_evidence_incomplete", f"duplicate {stage} observation")
            snapshots[stage] = r
    stages = [snapshots.get(stage) for stage in REQUIRED_LEASE_STAGES]
    if any(not r or not number(r.get("ts_mono")) for r in stages):
        add("lease_evidence_incomplete", "a required monotonic lease snapshot is missing")
        return
    base, start, mid, boundary, recovery, final = [r["ts_mono"] for r in stages]
    if not (base <= t0 <= start < mid < boundary <= t1 < ready_mono <= recovery <= final
            and start - t0 <= 30 and t0 + 600 <= mid <= t0 + 1200 and t1 - boundary <= 20):
        add("lease_evidence_incomplete", "lease snapshots do not bracket the confirmed outage")
    first_pids = {}
    for r in stages:
        sessions = r.get("sessions", [])
        stage = r["stage"]
        if not isinstance(sessions, list) or sorted(s.get("role", "") for s in sessions) != sorted(roles):
            add("lease_evidence_incomplete", f"{stage} missing or duplicate session roles")
            continue
        for s in sessions:
            role = s["role"]
            if (s.get("present") is not True or s.get("lease_ok") is not True
                    or s.get("uid") != role_uids[role] or not s.get("pid")
                    or not number(s.get("node_now_ms")) or not number(s.get("issued_at_ms"))
                    or not number(s.get("expires_at_ms"))
                    or not 0 < s["issued_at_ms"] <= s["node_now_ms"] < s["expires_at_ms"]):
                add("lease_evidence_incomplete", f"{stage}/{role} missing a valid signed session lease")
                continue
            first_pids.setdefault(role, (s["pid"], s.get("did")))
            if first_pids[role] != (s["pid"], s.get("did")) or not s.get("did"):
                add("lease_evidence_incomplete", f"{stage}/{role} websocket/device identity changed")
            if stage in REQUIRED_LEASE_STAGES[:4]:
                expiry = s["expires_at_ms"]
                if expiry <= end_epoch * 1000 or (stage == "outage_start"
                                                  and expiry - s["node_now_ms"] <= MIN_OUTAGE_S * 1000):
                    add("token_or_lease_expired_early", f"{stage}/{role} inadequate signed session lease")
                if stage in ("outage_mid", "outage_boundary_before_restore") and s.get("restricted") is not True:
                    add("lease_evidence_incomplete", f"{stage}/{role} did not enter restricted mode")
                if role in ("alice", "bob"):
                    other_uid = role_uids["bob" if role == "alice" else "alice"]
                    peers = s.get("peer_leases") or {}
                    peer = peers.get(other_uid, peers.get(str(other_uid), {}))
                    if not number(peer.get("expires_at_ms")) or peer["expires_at_ms"] <= end_epoch * 1000:
                        add("lease_evidence_incomplete", f"{stage}/{role} missing continuous C2C peer lease")


def check_long_evidence(plan, records, reconciliation, pre_recovery, roles, role_uids, add):
    outage = check_observation(records, add)
    if outage is None:
        return
    t0, t1, pg_ready, _, _ = outage
    check_leases(records, roles, role_uids, outage, add)
    pre = timed_event(records, "pre_recovery_check", add)
    if (not pre or not pre_recovery or not t0 <= pre["ts_mono"] <= t1
            or pre.get("pending_unit_count") != 0 or pre_recovery.get("pending_unit_count") != 0
            or pre.get("pending_units") != []):
        add("outage_pending_units", "pre-recovery proof missing or has unfinished business")
    node = timed_event(records, "node_readyz", add)
    if not node or node.get("ok") is not True or node["ts_mono"] < pg_ready:
        add("outage_evidence_incomplete", "candidate readyz after PG recovery was not proved")
    if (not reconciliation or reconciliation.get("ok") is not True
            or not reconciliation.get("journal_domain_partitions")
            or reconciliation.get("checkpoint_lag") != []):
        add("recovery_projection_not_caught_up", "required reconciliation/projection evidence is missing")
    rec = timed_event(records, "reconcile_finished", add)
    if rec and (rec.get("ok") is not True or not 0 <= rec["ts_mono"] - pg_ready <= PROJECTION_BUDGET_S):
        add("recovery_projection_deadline_exceeded", "projection must be proven by actual PG-ready + 600s")
    if reconciliation:
        elapsed = reconciliation.get("pg_ready_to_reconcile_s")
        if not number(elapsed) or not 0 <= elapsed <= PROJECTION_BUDGET_S:
            add("recovery_projection_deadline_exceeded", "missing or out-of-budget PG-ready-to-green duration")
    starts = {r.get("unit_key"): r for r in records if r.get("event") == "unit_started"}
    finishes = {r.get("unit_key"): r for r in records if r.get("event") == "unit_finished"}
    for unit in plan["units"]:
        key, phase = unit["unit_key"], unit["phase"]
        lo, hi = (r.get(key, {}).get("ts_mono") for r in (starts, finishes))
        code = "outage_unit_outside_window"
        if not number(lo) or not number(hi) or lo > hi:
            add(code, f"send/finish timestamps missing or inverted: {key}")
        elif phase.startswith("outage_") and not t0 <= lo <= hi <= t1:
            add(code, f"send/finish not proven while PG was down: {key}")
        elif phase == "baseline" and not hi < t0:
            add(code, f"baseline send completed after PG went down: {key}")
        elif phase in ("recovery_projection", "projection_catchup") and lo < pg_ready:
            add(code, f"recovery send started before PG was SQL-ready: {key}")
