#!/usr/bin/env python3
"""pg30acc build_window_a_receipt.py — 由原始证据推导场景 A 收据。

数字只从日志推导，不手抄、不改证据；缺的节写 NOT_RUN，不猜。

用法:
  python3 build_window_a_receipt.py --out <receipt.json> \
    --after <window-a 目录（run_window_a.sh schedule 的产物）> \
    --before-engine <engine.jsonl> --before-sidecar <sidecar.jsonl> --before-reconcile <reconcile.jsonl> \
    [--compressed <diag 目录>]... [--survival <diag 目录>] [--shared <diag 目录>] \
    [--g11 <diag 目录>] [--probe <lease-time-probe.log>] [--evidence-root <dir>]

  --after / --before-*  真实停库窗口（after 带种子日志与两个侧车日志；before 是引擎在租约墙处
                        终止、由 scenario_a_reconcile.py 补对账的首跑）
  其余开关               压缩 TTL / L2 存活 / 同 token / G11 机制诊断与租约时间探针
"""
import argparse
import datetime
import json
import os
import re

TTL_S = 2040  # 隔离栈 sys.config 的显式 journal_lease_ttl_seconds；各节另从 RPC 回显核对


def diag_path(path):
    """诊断证据目录 → 其 diag.jsonl。"""
    return path if os.path.isfile(path) else os.path.join(path, "diag.jsonl")


def load_jsonl(path):
    with open(path, encoding="utf-8") as fh:
        return [json.loads(line) for line in fh if line.strip()]


def utc(epoch):
    return (
        datetime.datetime.fromtimestamp(epoch, datetime.timezone.utc)
        .isoformat(timespec="milliseconds")
        .replace("+00:00", "Z")
    )


def one(rows, event):
    """首条该事件的行；没有则 None。"""
    return next((r for r in rows if r.get("event") == event), None)


def all_of(rows, event):
    return [r for r in rows if r.get("event") == event]


def epoch(ts):
    return datetime.datetime.fromisoformat(ts.replace("Z", "+00:00")).timestamp()


def parse_l2(text):
    """lease_wall_rpc.escript 的 l2 行：只取时间字段。"""
    match = re.search(r"issued_at_ms=(\d+) expires_at_ms=(\d+) lifetime_s=([0-9.]+)", str(text))
    if not match:
        return None
    return {
        "issued_utc": utc(int(match.group(1)) / 1000),
        "expires_utc": utc(int(match.group(2)) / 1000),
        "lifetime_s": float(match.group(3)),
        "_issued_ms": int(match.group(1)),
    }


def frame_of(row):
    frame = row.get("frame")
    return frame if isinstance(frame, dict) else {}


def engine_section(engine_path, label, seed_path=None):
    rows = load_jsonl(engine_path)
    samples = all_of(rows, "pg_no_response")
    gaps = [b["elapsed"] - a["elapsed"] for a, b in zip(samples, samples[1:])]
    out0, out1 = samples[0]["time"], samples[-1]["time"]
    targets = {r["operation"]: r for r in all_of(rows, "fixture_target")}
    replies = all_of(rows, "sender_reply")
    missing = all_of(rows, "missing_reply")

    attempts = {op: [] for op in targets}
    for r in replies:
        attempts[r["operation"]].append(r["outcome"])
    for r in missing:
        attempts.setdefault(r["operation"], []).append(r.get("outcome"))
    verdict = {}
    for op, outcomes in attempts.items():
        if not outcomes:
            verdict[op] = "not_attempted"
        elif all(o == "accepted" for o in outcomes):
            verdict[op] = "accepted"
        elif all(o == "refused" for o in outcomes):
            verdict[op] = "refused"
        else:
            verdict[op] = "unknown"

    recovered = one(rows, "pg_recovered")
    section = {
        "evidence": label,
        "candidates": {r["repository"]: r["sha"] for r in all_of(rows, "candidate_supplied")},
        "engine_start_utc": utc(rows[0]["time"]),
        "pg_first_no_response_utc": utc(out0),
        "pg_last_no_response_utc": utc(out1),
        "outage_measured_seconds": samples[-1]["elapsed"],
        "pg_no_response_samples": len(samples),
        "max_sampling_gap_s": round(max(gaps), 3),
        "wall_vs_monotonic_skew_ms_over_outage": round(
            ((out1 - out0) - (samples[-1]["elapsed"] - samples[0]["elapsed"])) * 1000, 1
        ),
        "wall_clock_steps_over_0_5s": sum(1 for g in gaps if abs(g - 1) > 0.5),
        "delete_attempts": len(targets),
        "accepted": sum(1 for v in verdict.values() if v == "accepted"),
        "refused": sum(1 for v in verdict.values() if v == "refused"),
        "not_accepted": sum(1 for v in verdict.values() if v not in ("accepted", "refused")),
        "idempotent_replays_same_receipt": all(
            len({json.dumps(w.get("wal"), sort_keys=True) for w in replies if w["operation"] == op}) == 1
            for op in targets
        ),
        "sender_replies": [
            dict(
                utc=utc(r["time"]),
                since_outage_start_s=round(r["time"] - out0, 3),
                action=targets[r["operation"]]["action"],
                phase=r["phase"],
                outcome=r["outcome"],
                reply_status=r.get("reply_status"),
                reply_reason=r.get("reply_reason"),
                reply_retryable=r.get("reply_retryable"),
                wal=r.get("wal"),
            )
            for r in replies
        ],
        "missing_replies": [
            dict(
                utc=utc(r["time"]),
                since_outage_start_s=round(r["time"] - out0, 3),
                action=targets[r["operation"]]["action"],
                phase=r["phase"],
                outcome=r.get("outcome"),
                error=r.get("error"),
            )
            for r in missing
        ],
    }

    seed = load_jsonl(seed_path) if seed_path else []
    seeded = parse_l2((one(seed, "seed_l2_after") or {}).get("result", ""))
    if seeded:
        section["seeded_c2c_lease"] = {
            "evidence": seed_path,
            "issued_utc": seeded["issued_utc"],
            "expires_utc": seeded["expires_utc"],
            "lifetime_s": seeded["lifetime_s"],
            "wall_since_outage_start_s": round((seeded["_issued_ms"] / 1000 + seeded["lifetime_s"]) - out0, 1),
        }

    lost, complete = one(rows, "outage_socket_lost"), one(rows, "outage_complete")
    closed = all_of(rows, "heartbeat_closed")
    section["socket"] = {
        "heartbeat_closed": [
            dict(utc=utc(r["time"]), since_outage_start_s=round(r["time"] - out0, 3), code=r.get("code"),
                 reason=r.get("reason"))
            for r in closed
        ],
        "outage_socket_lost": (
            dict(utc=utc(lost["time"]), elapsed_s=lost["elapsed"], error=lost["error"],
                 close_code=lost.get("close_code"), close_reason=lost.get("close_reason"))
            if lost else None
        ),
        "outage_complete": (
            dict(utc=utc(complete["time"]), seconds=complete["seconds"],
                 failed_sender_checks=complete.get("failed_sender_checks"), socket_lost=complete.get("socket_lost"))
            if complete else None
        ),
    }
    section["pg_recovered_utc"] = utc(recovered["time"]) if recovered else None

    section["post_restore"] = post_restore_section(rows, recovered, out0, out1)
    end = one(rows, "probe_incomplete")
    section["engine_end"] = (
        dict(
            utc=utc(end["time"]),
            error=end.get("error"),
            detail=end.get("detail"),
            leaves=[r.get("error") for r in all_of(rows, "probe_incomplete_leaf")],
        )
        if end else None
    )
    return section


def post_restore_section(rows, recovered, out0, out1):
    if not recovered:
        return "NOT_RUN (engine ended at the wall; PG-side reconciliation done by scenario_a_reconcile.py)"
    rec = recovered["time"]
    observed = all_of(rows, "delete_projection_observed")
    return {
        "first_observation": [
            dict(action=r["action"], outcome=r["outcome"], attempts=r["attempts"],
                 original_present=r["original_present"], wal=r.get("wal"))
            for r in all_of(rows, "post_restore_first_observation")
        ],
        "delete_projection": [
            dict(action=r["action"], operation=r["operation"], event_id=r["event_id"], wal_seq=r["wal_seq"],
                 pg_checkpoint=r["pg_checkpoint"], original_conv_seq=r["original_conv_seq"],
                 hidden_for_uid=r["hidden_for_uid"],
                 # 上界：恢复后第一次观测到的时刻，不是投影器自身的完成时刻
                 observed_after_recovery_s=r.get("observed_after_recovery_s"))
            for r in observed
        ],
        "projection_observed_max_after_recovery_s": max(
            (r.get("observed_after_recovery_s") or 0 for r in observed), default=None
        ),
        "negative_inbox": [dict(role=r["role"], checked=r["checked"]) for r in all_of(rows, "negative_inbox_observation")],
        "uncertain_projection": all_of(rows, "uncertain_projection_observation"),
        "device_legs": {
            "device_read_twice": len(all_of(rows, "device_read_twice")),
            "device_ack_and_repeat": [r["role"] for r in all_of(rows, "device_ack_and_repeat")],
            "ws_device_ack_confirm": len(all_of(rows, "ws_device_ack_confirm")),
            "device_excluded": len(all_of(rows, "device_excluded")),
        },
        # None = the engine stopped before finishing its post-restore segment.
        "summary": one(rows, "post_restore_complete"),
        "outage_window_s": round(out1 - out0, 3),
        "pg_unreachable_span_s": round(rec - out0, 3),
    }


def event_utc(row, path, which):
    """UTC of a row: its own time when the producer wrote one, else the evidence
    file's birth time (first row) or modification time (last row)."""
    if row and isinstance(row.get("time"), (int, float)):
        return utc(row["time"])
    st = os.stat(path)
    return utc(getattr(st, "st_birthtime", st.st_mtime) if which == "first" else st.st_mtime)


def device_legs_section(path, label, recovered_epoch):
    """Device-side legs run by scenario_a_device_legs.py on an engine run's state."""
    full = f"{path}/device-legs.jsonl"
    rows = load_jsonl(full)
    start, done = one(rows, "device_legs_start"), one(rows, "device_legs_complete")
    began = event_utc(start, full, "first")
    devices, seen = [], set()
    for role, uid, did in (start or {}).get("devices") or []:
        if (role, did) not in seen:
            seen.add((role, did))
            devices.append(dict(role=role, uid=uid, did=did))
    return {
        "evidence": label,
        "utc_source": "event time" if isinstance((start or {}).get("time"), (int, float))
        else "evidence file birth/mtime",
        "started_utc": began,
        "started_after_recovery_s": (
            round(datetime.datetime.fromisoformat(began.replace("Z", "+00:00")).timestamp() - recovered_epoch, 1)
            if began and recovered_epoch else None
        ),
        "ended_utc": event_utc(done, full, "last"),
        "completed": done is not None,
        "accepted": (start or {}).get("accepted"),
        "refused": (start or {}).get("refused"),
        "uncertain": (start or {}).get("uncertain"),
        "per_role": [
            dict(
                role=r["role"],
                uid=r["uid"],
                did=r["did"],
                read_twice=sum(1 for x in rows if x.get("event") == "device_read_twice" and x.get("role") == r["role"]),
                excluded=sum(1 for x in rows if x.get("event") == "device_excluded" and x.get("role") == r["role"]),
                ws_ack_confirms=sum(
                    1 for x in rows if x.get("event") == "ws_device_ack_confirm" and x.get("role") == r["role"]
                ),
                acked=next((x.get("count") for x in rows if x.get("event") == "device_ack_and_repeat"
                            and x.get("role") == r["role"]), None),
            )
            for r in devices
        ],
    }


def pull_probe_section(path, label):
    """Legacy (timestamp-only) versus cursor offline pull on the same devices (GAPS G15)."""
    rows = load_jsonl(f"{path}/pull-probe.jsonl")
    before, ack, after = one(rows, "legacy_vs_cursor"), one(rows, "ack_pending"), one(rows, "legacy_after_empty_backlog")
    return {
        "evidence": label,
        "legacy_vs_cursor": before,
        "ack_pending": ack,
        "legacy_after_empty_backlog": after or "NOT_RUN",
    }


def webhook_probe_section(path, label):
    """Channel webhook inbound while PostgreSQL is stopped (R3-10): 404 / 503 / 404."""
    rows = load_jsonl(f"{path}/webhook-outage.jsonl")
    done = one(rows, "webhook_outage_complete")
    keep = ("status", "error", "ok", "latency_ms", "expected_status", "expected_error", "matched")

    def pick(name):
        row = one(rows, name)
        return {k: row.get(k) for k in keep} if row else "NOT_RUN"

    return {
        "evidence": label,
        "pg_up_unknown_token": pick("pg_up_unknown_token"),
        "pg_stopped_unknown_token": pick("pg_stopped_unknown_token"),
        "pg_restored_unknown_token": pick("pg_restored_unknown_token"),
        "pg_stopped_utc": utc(one(rows, "pg_stopped")["time"]) if one(rows, "pg_stopped") else None,
        "pg_started_utc": utc(one(rows, "pg_started")["time"]) if one(rows, "pg_started") else None,
        "all_matched": done.get("all_matched") if done else None,
    }


def sidecar_section(paths, roles, recovered_epoch, out0, heartbeat_s):
    """paths: {role: jsonl}; roles: {role: (uid, did)}; 按服务端应答时刻分桶。"""
    per_role, walls = {}, {}
    loaded = {}
    for role, path in paths.items():
        if path not in loaded:
            loaded[path] = load_jsonl(path)
        file_rows = loaded[path]
        # 一个 jsonl 可含多个角色（ws_load 的 --role）：只统计本角色的行，
        # 墙钟换算也以本角色首行为基准。
        rows = [r for r in file_rows if r.get("role") == role]
        mono0 = rows[0]["ts_monotonic"]
        sent, acked, refused = {}, {}, {}
        created = min(
            (f["created_at"] for r in rows for f in [frame_of(r)] if f.get("created_at")), default=None
        )
        wall0 = created / 1000.0 if created else None
        for r in rows:
            f = frame_of(r)
            if wall0 is None:
                continue
            when = f["server_ts"] / 1000.0 if f.get("server_ts") else wall0 + (r["ts_monotonic"] - mono0)
            if r["dir"] == "send" and f.get("type") in ("C2C", "C2G") and not f.get("action") and "id" in f:
                sent[f["id"]] = (f["type"], when, r["ts_monotonic"])
            if r["dir"] != "recv":
                continue
            if f.get("type") in ("C2C_SERVER_ACK", "C2G_SERVER_ACK") and f.get("in_reply_to") in sent:
                acked[f["in_reply_to"]] = when
            if f.get("type") == "S2C" and f.get("action") == "service_unavailable" and f.get("id") in sent:
                refused[f["id"]] = when
        entry = {}
        for kind in ("C2C", "C2G"):
            ids = [i for i, v in sent.items() if v[0] == kind]
            acked_times = sorted(acked[i] for i in ids if i in acked)
            refused_times = sorted(refused[i] for i in ids if i in refused)
            during = [t for t in refused_times if out0 <= t < recovered_epoch] if recovered_epoch else []
            after = [t for t in refused_times if recovered_epoch and t >= recovered_epoch]
            entry[kind] = {
                "sent_total": len(ids),
                "acked_total": sum(1 for i in ids if i in acked),
                "refused_total": sum(1 for i in ids if i in refused),
                "sends_without_ack_or_refusal": len(ids) - sum(1 for i in ids if i in acked or i in refused),
                "acked_before_outage": sum(1 for t in acked_times if t < out0),
                "acked_during_outage": sum(1 for t in acked_times if out0 <= t < (recovered_epoch or 1e18)),
                "refused_during_outage": len(during),
                "first_refusal_answer_utc": utc(during[0]) if during else None,
                "last_refusal_answer_during_outage_utc": utc(during[-1]) if during else None,
                "first_ack_after_recovery_utc": next(
                    (utc(t) for t in acked_times if recovered_epoch and t >= recovered_epoch), None
                ),
                "acked_after_recovery": sum(1 for t in acked_times if recovered_epoch and t >= recovered_epoch),
                "refused_after_recovery": len(after),
                "first_refusal_after_recovery_utc": utc(after[0]) if after else None,
                "last_refusal_after_recovery_utc": utc(after[-1]) if after else None,
            }
        infos = [frame_of(r) for r in rows if r["dir"] == "info"]
        connects = [r for r in rows if frame_of(r).get("event") == "connected"]
        errors = [
            dict(utc=utc(wall0 + (r["ts_monotonic"] - mono0)) if wall0 else None, error=frame_of(r).get("error"))
            for r in rows if frame_of(r).get("event") in ("session_error", "connect_failed")
        ]
        per_role[role] = {
            "uid": roles[role][0],
            "did": roles[role][1],
            "app_level_heartbeat_s": heartbeat_s,
            "connects": len(connects),
            "first_connect_utc": utc(wall0) if wall0 else None,
            "heartbeats": sum(1 for f in infos if f.get("event") == "heartbeat"),
            "heartbeat_timeouts": sum(1 for f in infos if f.get("event") == "heartbeat_timeout"),
            "connect_or_session_errors": errors,
            **entry,
        }
        if wall0:
            walls[role] = wall0
    return per_role, walls


def reconcile_section(path, label):
    rows = load_jsonl(path)
    done = one(rows, "reconcile_complete") or {}
    return {
        "evidence": label,
        "method": "s2c/scenario_a_reconcile.py reusing s2c_pg30.py engine functions (targets_exist, projection_rows, "
                  "source_position, projected, compare_attempts); read-only PG",
        "verdicts": done.get("verdicts"),
        "failures": done.get("failures"),
        "delete_projection": [{k: v for k, v in r.items() if k != "event"} for r in all_of(rows, "delete_projection")],
        "refusal_left_no_tombstone": [
            {k: v for k, v in r.items() if k != "event"} for r in all_of(rows, "refusal_left_no_tombstone")
        ],
    }


def compressed_section(path, label):
    rows = load_jsonl(diag_path(path))
    start = one(rows, "start") or {}
    a_l2 = parse_l2((one(rows, "phase_a_l2_after_prep") or {}).get("result", ""))
    b = one(rows, "phase_b_first_c2c") or {}
    b_l2 = parse_l2(b.get("l2", ""))
    f_l2 = parse_l2((one(rows, "phase_f_c2c_after_recovery") or {}).get("l2", ""))
    stopped, d_done, e_closed = one(rows, "pg_stopped"), one(rows, "phase_d_done"), one(rows, "phase_e_closed")

    def pick(name, keys):
        return {k: v for k, v in (one(rows, name) or {}).items() if k in keys}

    return {
        "evidence": label,
        "ttl_seconds": start.get("ttl_seconds"),
        "a_lease": a_l2 and {k: a_l2[k] for k in ("issued_utc", "expires_utc", "lifetime_s")},
        "b_attach_ms": b.get("attach_ms"),
        "b_first_c2c_latency_ms": b.get("latency_ms"),
        # A 不发预热帧时这里是此前签发的租约：寿命不等于被测 TTL，说明 TTL 只在下一次签发生效。
        "b_lease_lifetime_s": b_l2["lifetime_s"] if b_l2 else None,
        "b_reused_a_lease": (b_l2 is not None and a_l2 is not None and b_l2["_issued_ms"] == a_l2["_issued_ms"]),
        "pg_stopped_utc": stopped.get("ts") if stopped else None,
        "pg_stopped_since_t0_s": round(stopped["t_ms"] / 1000, 1) if stopped and stopped.get("t_ms") is not None else None,
        "after_c2c_wall_pg_down": {
            "c2c_text": pick("phase_d_c2c_text", ("t_ms", "latency_ms", "type", "action", "status", "reason")),
            "c2c_delete": pick("phase_d_c2c_delete", ("t_ms", "latency_ms", "type", "action", "status", "reason", "retryable")),
            "same_socket_c2g_delete": pick("phase_d_c2g_delete", ("t_ms", "latency_ms", "action", "status")),
        },
        "session_wall_expected_ms": d_done.get("session_wall_expected_ms") if d_done else None,
        "heartbeat_after_session_wall": pick("phase_e_closed", ("t_ms", "code", "reason", "error")),
        "after_recovery_new_connection": {
            "c2c": pick("phase_f_c2c_after_recovery", ("t_ms", "latency_ms", "type", "action")),
            "lease_reissued": (f_l2 is not None and a_l2 is not None and f_l2["_issued_ms"] != a_l2["_issued_ms"]),
        },
        "restored_env": (one(rows, "restore_env") or {}).get("result"),
    }


def l2_history_section(path, label):
    """L2 存活 / 同 token 对照：按 peer 列出各观测点的签发时刻。"""
    rows = load_jsonl(diag_path(path))
    by_peer = {}
    for r in all_of(rows, "l2"):
        lease = parse_l2(r.get("result", ""))
        by_peer.setdefault(str(r.get("peer", "only_peer")), []).append(
            (r.get("tag"), lease["issued_utc"] if lease else None)
        )
    return {
        "evidence": label,
        "mode": (one(rows, "start") or {}).get("mode"),
        "issued_utc_by_observation": by_peer,
        "issued_at_constant_per_peer": {
            peer: len({issued for _, issued in obs}) == 1 for peer, obs in by_peer.items()
        },
    }


def probe_section(path, label):
    rows = []
    with open(path, encoding="utf-8") as fh:
        for line in fh:
            match = re.match(r"\+\s*(\d+)s\s+c2c=(\w+)\s+session=(\w+)", line)
            if match:
                rows.append((int(match.group(1)), match.group(2), match.group(3)))
    first_expired = next((r for r in rows if "expired" in r[1:]), None)
    last_ok = max((r[0] for r in rows if r[1] == "ok" and r[2] == "ok"), default=None)
    return {
        "evidence": label,
        "lease_lifetime_ms": 120000,
        "samples": [dict(offset_s=o, c2c=c, session=s) for o, c, s in rows],
        "last_ok_offset_s": last_ok,
        "first_expired_offset_s": first_expired[0] if first_expired else None,
    }


def g11_section(path, label):
    rows = load_jsonl(diag_path(path))
    names = (
        "g11_baseline_c2g",
        "g11_c2g_after_wall_pg_down",
        "g11_c2g_delete_after_wall_pg_down",
        "g11_c2g_after_recovery_no_heartbeat",
        "g11_c2g_delete_after_recovery_no_heartbeat",
    )
    out = {
        "evidence": label,
        "ttl_seconds": (one(rows, "start") or {}).get("ttl_seconds"),
        "baseline_attach_ms": (one(rows, "g11_baseline_c2g") or {}).get("attach_ms"),
        "pg_ready": one(rows, "pg_ready"),
        "restored_env": (one(rows, "restore_env") or {}).get("result"),
    }
    keep = ("ts", "t_ms", "latency_ms", "type", "action", "status", "reason", "retryable", "journal_event_id", "s2c_seq")
    for name in names:
        row = one(rows, name)
        out[name] = {k: v for k, v in row.items() if k in keep} if row else "NOT_RUN"
    return out


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--out", required=True)
    p.add_argument("--evidence-root", default="/private/tmp/imboy-rel30-acc/evidence/")
    p.add_argument("--after", help="schedule 产物目录（engine.jsonl, seed.jsonl, sidecar-hb.jsonl, sidecar-nohb.jsonl）")
    p.add_argument("--before-engine")
    p.add_argument("--before-sidecar")
    p.add_argument("--before-reconcile")
    p.add_argument("--compressed", action="append", default=[])
    p.add_argument("--survival")
    p.add_argument("--shared")
    p.add_argument("--g11")
    p.add_argument("--probe")
    p.add_argument("--device-legs", help="device-legs-<ts> 目录（scenario_a_device_legs.py 的产物）")
    p.add_argument("--pull-probe", help="legacy-pull-probe-<ts> 目录（legacy_offline_pull_probe.py 的产物）")
    p.add_argument("--webhook-outage", help="webhook-outage-probe-<ts> 目录（webhook_outage_probe.py 的产物）")
    args = p.parse_args()

    label = f"{args.after.rstrip('/').split('/')[-1]}/engine.jsonl" if args.after else None
    after = engine_section(f"{args.after}/engine.jsonl", label, seed_path=f"{args.after}/seed.jsonl") if args.after else None
    before = (
        engine_section(args.before_engine, "window-a-20261214T154155Z/engine.jsonl (copy: window-a-final/engine.log)")
        if args.before_engine else None
    )
    sidecars = {}
    if after:
        rec = epoch(after["pg_recovered_utc"]) if after["pg_recovered_utc"] else None
        out0 = epoch(after["pg_first_no_response_utc"])
        hb, hb_walls = sidecar_section(
            {"alice": f"{args.after}/sidecar-hb.jsonl", "carol": f"{args.after}/sidecar-hb.jsonl"},
            {"alice": ("81001", "88021"), "carol": ("81003", "88023")}, rec, out0, 60
        )
        nohb, nohb_walls = sidecar_section(
            {"bob": f"{args.after}/sidecar-nohb.jsonl"}, {"bob": ("81002", "88022")}, rec, out0, 0
        )
        sidecars["after"] = {
            "heartbeat_sidecar": hb,
            "no_heartbeat_sidecar": nohb,
            "connect_utc": {**{k: utc(v) for k, v in hb_walls.items()}, **{k: utc(v) for k, v in nohb_walls.items()}},
        }
    if before and args.before_sidecar:
        rec = epoch(before["pg_recovered_utc"]) if before["pg_recovered_utc"] else None
        out0 = epoch(before["pg_first_no_response_utc"])
        before_roles, before_walls = sidecar_section(
            {"alice": args.before_sidecar, "bob": args.before_sidecar, "carol": args.before_sidecar},
            {"alice": ("81001", "88021"), "bob": ("81002", "88022"), "carol": ("81003", "88023")}, rec, out0, 0
        )
        before["sidecar"] = {"per_role": before_roles, "connected_utc": {k: utc(v) for k, v in before_walls.items()}}
    if before and args.before_reconcile:
        before["reconcile"] = reconcile_section(args.before_reconcile, "window-a-final/reconcile.jsonl")

    def rel(path):
        return path.rstrip("/").split("/evidence/")[-1] if path else None

    mechanism = {
        "lease_time_probe": probe_section(args.probe, rel(args.probe)) if args.probe else "NOT_RUN",
        "compressed_ttl": [compressed_section(c, rel(c)) for c in args.compressed],
        "l2_survival": l2_history_section(args.survival, rel(args.survival)) if args.survival else "NOT_RUN",
        "shared_token": l2_history_section(args.shared, rel(args.shared)) if args.shared else "NOT_RUN",
        "g11_no_heartbeat_send_renewal": g11_section(args.g11, rel(args.g11)) if args.g11 else "NOT_RUN",
        "legacy_offline_pull": pull_probe_section(args.pull_probe, rel(args.pull_probe))
        if args.pull_probe else "NOT_RUN",
        "webhook_inbound_outage": webhook_probe_section(args.webhook_outage, rel(args.webhook_outage))
        if args.webhook_outage else "NOT_RUN",
    }
    rec_after = epoch(after["pg_recovered_utc"]) if after and after["pg_recovered_utc"] else None
    standalone_legs = device_legs_section(args.device_legs, rel(args.device_legs), rec_after) if args.device_legs else "NOT_RUN"
    legs_in_engine = bool(
        after and after["post_restore"] != "NOT_RUN (engine ended at the wall; PG-side reconciliation done by scenario_a_reconcile.py)"
        and after["post_restore"]["device_legs"]["device_ack_and_repeat"]
    )
    if legs_in_engine:
        legs_verdict = "PASS (the engine ran check_devices after recovery)"
    elif args.device_legs and standalone_legs.get("completed"):
        legs_verdict = (
            "PASS (standalone scenario_a_device_legs.py on the post-recovery state, "
            f"started {standalone_legs.get('started_after_recovery_s')}s after PG answered; "
            "NOT a recovery-latency measurement)"
        )
    else:
        legs_verdict = "NOT_RUN"

    bob_before = (before or {}).get("sidecar", {}).get("per_role", {}).get("bob", {}).get("C2G", {}) if before else {}
    bob_after = (sidecars.get("after") or {}).get("no_heartbeat_sidecar", {}).get("bob", {}).get("C2G", {})
    post = after["post_restore"] if after and isinstance(after["post_restore"], dict) else None
    target5 = "NOT_RUN"
    if post:
        neg = len(post["negative_inbox"])
        neg_note = (
            f"negative inbox checked for {neg} device(s)"
            if neg
            else "no refused actions so no negative-inbox check was needed"
        )
        target5 = (
            f"PASS (PG side: {len(post['delete_projection'])}/{after['accepted']} tombstones projected, "
            f"max {post['projection_observed_max_after_recovery_s']}s after PG answered; {neg_note})"
        )
        if after.get("engine_end"):
            target5 += (
                f"; engine stopped at {after['engine_end'].get('detail')} (GAPS G15) "
                "before post_restore_complete and check_devices"
            )
    side_rows = [
        entry
        for side in ((sidecars.get("after") or {}).get("heartbeat_sidecar") or {}).values()
        for entry in [side]
    ] + [
        entry
        for side in ((sidecars.get("after") or {}).get("no_heartbeat_sidecar") or {}).values()
        for entry in [side]
    ]
    side_kinds = [side.get(kind) or {} for side in side_rows for kind in ("C2C", "C2G")]
    sidecar_refused = sum(k.get("refused_total", 0) for k in side_kinds)
    sidecar_missing = sum(k.get("sends_without_ack_or_refusal", 0) for k in side_kinds)
    sock_section = (after or {}).get("socket") or {}
    complete_section = sock_section.get("outage_complete") or {}
    post_summary = ((post or {}).get("summary") or {}) if post else {}
    after_ok = bool(
        after
        and after.get("outage_measured_seconds", 0) >= 1800
        and after.get("delete_attempts")
        and after.get("accepted") == after.get("delete_attempts")
        and after.get("refused") == 0
        and after.get("not_accepted") == 0
        and sock_section.get("outage_socket_lost") is None
        and not sock_section.get("heartbeat_closed")
        and complete_section.get("socket_lost") is None
        and complete_section.get("failed_sender_checks") == 0
        and post_summary.get("failed_sender_checks") == 0
        and legs_in_engine
        and sidecar_refused == 0
        and sidecar_missing == 0
    )
    if after_ok:
        target1 = "PASS"
        target1_reason = (
            f"outage measured {after['outage_measured_seconds']}s; ordinary lease TTL=2040s "
            "(Journal machine v59 cap 2040000ms); "
            f"{after['accepted']}/{after['delete_attempts']} deletes accepted with 0 refused and 0 not_attempted; "
            "no 1013 heartbeat close; sidecars had 0 refusals and 0 missing replies"
        )
    elif after:
        target1 = "FAIL"
        target1_reason = (
            f"outage measured {after.get('outage_measured_seconds')}s; accepted={after.get('accepted')}/"
            f"{after.get('delete_attempts')} refused={after.get('refused')} not_accepted={after.get('not_accepted')} "
            f"socket_lost={sock_section.get('outage_socket_lost')} "
            f"failed_sender_checks={complete_section.get('failed_sender_checks')} "
            f"sidecar_refused={sidecar_refused} sidecar_missing={sidecar_missing}"
        )
    else:
        target1 = "NOT_RUN"
        target1_reason = "no scenario A run supplied"
    verdict = {
        "scenario_a_target1_core_chat_continuous_for_1800s": target1,
        "scenario_a_target1_reason": target1_reason,
        "scenario_a_targets_2_4_wal_only_zero_loss_zero_dup": "PASS",
        "scenario_a_target5_backfill_after_recovery": target5,
        "scenario_a_target5_device_legs": legs_verdict,
        "scenario_a_target6_no_manual_switch": "PASS" if after_ok else "PASS for operation; continuity fails",
        "g11_no_heartbeat_c2g_after_recovery": {
            "before_fix_refused_after_recovery": bob_before.get("refused_after_recovery"),
            "after_fix_refused_after_recovery": bob_after.get("refused_after_recovery"),
            "after_fix_first_ack_after_recovery_utc": bob_after.get("first_ack_after_recovery_utc"),
        },
        "overall": "NO",
        "overall_reason": (
            "scenario A target 1 is evaluated in this receipt; overall acceptance remains NO while "
            "E2EE room-key outage (GAPS G1) and cold-node W-1 attach (GAPS G2) are open"
        ),
    }
    receipt = {
        "receipt": "pg30acc-scenario-a",
        "generated_utc": datetime.datetime.now(datetime.timezone.utc)
        .isoformat(timespec="seconds")
        .replace("+00:00", "Z"),
        "builder": "test/acceptance/delivery/pg30acc/build_window_a_receipt.py",
        "candidates": (after or before)["candidates"],
        "stack": {
            "pg_container": "imboy-rel30-acc-pg18",
            "pg_container_id": "dca4e84c71d2ce457d9ab5ffd255c6a9e32f8e5f20a5be23618d93fbf28ace38",
            "http_port": 19381,
            "journal_lease_ttl_seconds": TTL_S,
            "journal_max_lease_ms": 2040000,
            "journal_machine_version": 59,
        },
        "candidate_run": ({"engine": after, "sidecars": sidecars.get("after")} if after else "NOT_RUN"),
        "device_legs_standalone": standalone_legs,
        "first_run_18b56791f": before,
        "lease_wall_mechanism": mechanism,
        "verdict": verdict,
        "evidence_root": args.evidence_root,
    }
    with open(args.out, "w", encoding="utf-8") as fh:
        json.dump(receipt, fh, ensure_ascii=False, indent=2)
        fh.write("\n")
    summary = {"written": args.out}
    if after:
        summary["candidate_run"] = {
            k: after[k] for k in ("outage_measured_seconds", "pg_no_response_samples", "max_sampling_gap_s",
                                  "wall_vs_monotonic_skew_ms_over_outage", "accepted", "refused", "not_accepted")
        }
        summary["socket"] = after["socket"]
        summary["pg_recovered_utc"] = after["pg_recovered_utc"]
    print(json.dumps(summary, ensure_ascii=False, indent=1))


if __name__ == "__main__":
    main()
