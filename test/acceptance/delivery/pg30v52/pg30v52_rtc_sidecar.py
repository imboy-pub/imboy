#!/usr/bin/env python3
"""Signed loopback RTC signaling observer for one independent PG30 controller.

The fixture owner seeds rtc_fixture_seed.sql once and supplies a private JSON
file with rtc_a / rtc_b records (uid, did, token) and the native test signing key.
Start this process first, wait for armed.json, then start the controller with
the same run ID and fresh directory within 75 s. It alone controls PG.
Only signaling is exercised: there is no media, device or production verdict.
"""
from __future__ import annotations

import argparse
import asyncio
import hashlib
import json
import os
from pathlib import Path
import re
import time
import uuid

from pg30v52_admission import RESERVED_PORTS, check_observation, number
from pg30v52_controller import (
    DEFAULT_MATRIX, Ledger, WSClient, decode_token_claims, fixture_signing_key,
    load_json, wait_http_readyz,
)

ROLES = {"rtc_a": (900201, "88111"), "rtc_b": (900202, "88112")}
WINDOW = {"short_rehearsal": 95, "long_default": 1800}
MILESTONES = (
    "run_start", "pg_target_bound", "schedule_started", "pg_stop_command_started",
    "pg_down_detected", "pg_restart_command_started", "pg_ready", "node_readyz",
    "run_finished",
)


class Invalid(Exception):
    """Only fixed, non-sensitive reason codes may enter evidence."""


def require(condition, reason):
    if not condition:
        raise Invalid(reason)


def new_run(cfg):
    require(not cfg.run_dir.is_symlink() and (not cfg.run_dir.exists()
            or (cfg.run_dir.is_dir() and not any(cfg.run_dir.iterdir()))), "core_run_not_fresh")


def validate(cfg):
    require(1024 <= cfg.port <= 65535 and cfg.port not in RESERVED_PORTS, "wrong_port")
    require(re.fullmatch(r"pg30[a-zA-Z0-9_-]*@127[.]0[.]0[.]1", cfg.node), "wrong_node")
    require(re.fullmatch(r"[A-Za-z0-9._-]{1,160}", cfg.run_id), "invalid_run_id")
    for identity in (cfg.pg_container_id, cfg.candidate_sha256):
        require(re.fullmatch("[a-f0-9]{64}", identity), "invalid_candidate_or_container")
    require(cfg.out_dir.parent.resolve() == cfg.run_dir.parent.resolve()
            and cfg.run_dir.resolve() != cfg.out_dir.resolve(), "separate_sibling_dirs_required")
    new_run(cfg)
    for path in (cfg.tokens_file, cfg.sign_key_file):
        require(not path.is_symlink() and path.is_file() and path.stat().st_uid == os.getuid()
                and not (path.stat().st_mode & 0o077), "private_fixture_required")
    key = fixture_signing_key(cfg.sign_key_file)
    tokens = load_json(cfg.tokens_file)
    require(set(tokens) == ROLES.keys(), "wrong_roles")
    for role, (uid, did) in ROLES.items():
        info = tokens[role]
        claims = decode_token_claims(info["token"])
        require((info["uid"], info["did"]) == (uid, did)
                and str(claims.get("uid")) == str(uid) and claims.get("did") == did, "wrong_peer")
        require(number(claims.get("exp")) and claims["exp"] > time.time() + WINDOW[cfg.profile]
                + (760 if cfg.profile == "long_default" else 360), "credential_expires_early")
    return key, tokens


class Peer(WSClient):
    async def connect(self):
        from websockets.asyncio.client import connect

        class LocalOnly(connect):
            def process_redirect(self, exc):
                return exc  # do not forward a signed fixture handshake

        self.ws = await LocalOnly(
            self.ws_url, proxy=None, subprotocols=["imboy-json"], additional_headers=self.headers(),
            open_timeout=8, close_timeout=3, ping_interval=None, max_size=128 * 1024,
        )
        self.reader_task = asyncio.create_task(self._reader())

    def raw_record(self, direction, frame, trace_id=None, note=None):
        # Persist only synthetic signaling and heartbeat evidence, not other S2C payloads.
        if isinstance(frame, dict) and str(frame.get("id", "")).startswith("t7rtc-"):
            safe = {k: frame[k] for k in ("id", "type", "action", "in_reply_to", "from", "to")
                    if k in frame}
            payload = frame.get("payload")
            if isinstance(payload, dict):
                safe["call_id"] = payload.get("call_id")
                safe["payload_sha256"] = hashlib.sha256(json.dumps(
                    payload, sort_keys=True, separators=(",", ":")).encode()).hexdigest()
        elif frame == "ping" or frame == {"raw": "pong"}:
            safe = frame
        else:
            return
        super().raw_record(direction, safe)


def ack(frame, mid):
    return (frame.get("type") == "WEBRTC_SERVER_ACK" and frame.get("id") == mid
            and frame.get("in_reply_to") == mid)


def delivered(frame, sent):
    return (frame.get("type") == sent["type"].upper() and frame.get("id") == sent["id"]
            and str(frame.get("from")) == str(sent["from"])
            and str(frame.get("to")) == str(sent["to"])
            and frame.get("payload") == sent["payload"])


def refused(frame, mid):
    return (frame.get("type") == "S2C" and frame.get("action") == "service_unavailable"
            and frame.get("id") == mid)


def verify_refusal(peers, mid):
    # Examine the entire captured stream, including delayed delivery after recovery.
    require(sum(refused(f, mid) for f in peers[0].frames) == 1, "missing_or_duplicate_refusal")
    for peer in peers:
        for f in peer.frames:
            payload = f.get("payload")
            if (f.get("id") == mid or f.get("in_reply_to") == mid
                    or (isinstance(payload, dict) and payload.get("call_id") == mid)):
                require(peer is peers[0] and refused(f, mid), "rejected_offer_ack_or_delivery")


async def signal(sender, recipient, mid, kind, *, reject=False):
    field = "candidate" if kind == "candidate" else "sdp"
    now = time.time_ns() // 1_000_000
    frame = {"type": "webrtc_" + kind, "from": sender.uid, "to": recipient.uid, "id": mid,
             "ts": now, "created_at": now, "msg_type": "rtc",
             "payload": {"call_id": mid, field: "t7-" + uuid.uuid4().hex}}
    start, peer_start = sender.mark(), recipient.mark()
    await sender.send(frame)
    if reject:
        reply = await sender.wait_for(lambda f: refused(f, mid), 15, start)
        require(reply, "correlated_service_unavailable_missing")
        verify_refusal((sender, recipient), mid)
        return
    reply, received = await asyncio.gather(
        sender.wait_for(lambda f: ack(f, mid), 12, start),
        recipient.wait_for(lambda f: delivered(f, frame), 12, peer_start),
    )
    require(reply and received, "fresh_ack_or_delivery_missing")


async def exchange(peers, mid, offer):
    a, b = peers
    await signal(a, b, mid, "offer" if offer else "candidate")
    await signal(b, a, mid, "answer" if offer else "candidate")


async def establish_baseline(peers, mid):
    await exchange(peers, mid, True)
    await exchange(peers, mid, False)  # healthy PG, before any controller action


def verify_positive(peers, mid, candidate_rounds):
    # Every signal on a call reuses the same ID. Fresh frame marks alone
    # cannot exclude a delayed extra ACK from an earlier candidate.
    for peer in peers:
        frames = [f for f in peer.frames if f.get("id") == mid]
        require(sum(ack(f, mid) for f in frames) == 1 + candidate_rounds, "wrong_ack_count")
        require(sum(f.get("type") == "WEBRTC_CANDIDATE" for f in frames) == candidate_rounds,
                "wrong_candidate_count")
        require(not any(f.get("type") == "S2C" for f in frames), "unexpected_rtc_error")


async def heartbeat(peer):
    start = peer.mark()
    await peer.send("ping")
    require(await peer.wait_for(lambda f: f.get("raw") == "pong", 8, start), "heartbeat_failed")


class Core:
    """Tail a single new ledger, preserving and rechecking its exact byte prefix."""

    def __init__(self, cfg, armed):
        self.cfg = cfg
        self.path = cfg.run_dir / "ledger.jsonl"
        self.armed = armed
        self.last = armed
        self.records = []
        self.marks = {}
        self.offset = 0
        self.identity = None
        self.digest = hashlib.sha256()

    def accept(self, row):
        cfg, event, ts = self.cfg, row["event"], row["ts_mono"]
        require(number(ts) and self.last <= ts <= time.monotonic() + 0.001
                and row["seq"] == len(self.records) + 1, "stale_or_discontinuous_ledger")
        self.last = ts
        if not self.records:
            require(event == "run_start", "missing_run_start")
        require("run_finished" not in self.marks, "trailing_events")
        if event in MILESTONES:
            require(event == MILESTONES[len(self.marks)], "wrong_phase_order")
            self.marks[event] = row
        if event == "run_start":
            require(row["run_id"] == cfg.run_id and row["profile"] == cfg.profile
                    and not row.get("fault") and row["outage_seconds"] == WINDOW[cfg.profile]
                    and row["matrix_id"] == load_json(DEFAULT_MATRIX)["matrix_id"], "wrong_run")
        elif event == "pg_target_bound":
            require(row.get("container_id") == cfg.pg_container_id
                    and row.get("signed_client_requests") is True
                    and (row.get("candidate") or {}).get("tar_sha256") == cfg.candidate_sha256,
                    "wrong_target")
        elif event == "schedule_started":
            require(row.get("run_id") == cfg.run_id, "wrong_schedule")
        elif event in ("pg_stop_command_started", "pg_restart_command_started"):
            require(row.get("container_id") == cfg.pg_container_id, "wrong_pg")
        elif event in ("pg_down_detected", "pg_sample"):
            require(row.get("pg_status") == "NO_RESPONSE", "pg_not_confirmed_down")
        elif event == "node_readyz":
            require(row.get("ok") is True, "recovery_not_ready")
        elif event == "run_finished":
            require(row.get("verdict") == "PASS" and row.get("violations") == [], "core_failed")
        self.records.append(row)

    def poll(self):
        require(not self.cfg.run_dir.is_symlink() and not self.path.is_symlink(), "symlink_core")
        if not self.path.exists():
            require(not self.identity, "ledger_disappeared")
            return
        require(self.path.is_file(), "invalid_ledger")
        with self.path.open("rb") as fh:
            stat = os.fstat(fh.fileno())
            identity = stat.st_dev, stat.st_ino
            require(self.identity in (None, identity) and stat.st_size >= self.offset, "ledger_replaced")
            self.identity = identity
            fh.seek(self.offset)
            for line in fh:
                if not line.endswith(b"\n"):
                    break
                self.accept(json.loads(line))
                self.offset += len(line)
                self.digest.update(line)

    def finish(self, spans):
        self.poll()
        with self.path.open("rb") as fh:
            require(hashlib.file_digest(fh, "sha256").digest() == self.digest.digest(),
                    "ledger_changed_or_truncated")
        require("run_finished" in self.marks, "core_unfinished")
        start, bound = self.marks["run_start"], self.marks["pg_target_bound"]
        meta = load_json(self.cfg.run_dir / "meta.json")
        receipt = load_json(self.cfg.run_dir / "receipt.json")
        require(meta["node"] == self.cfg.node and meta["ws_url"] == self.cfg.ws_url
                and meta["pg_container_id"] == self.cfg.pg_container_id
                and meta["run_id"] == self.cfg.run_id, "endpoint_mismatch")
        require(receipt["run_id"] == self.cfg.run_id and receipt["profile"] == self.cfg.profile
                and receipt["planned_digest"] == start["planned_digest"]
                and receipt["candidate"] == bound["candidate"] and receipt["verdict"] == "PASS"
                and receipt["violations"] == [] and not receipt.get("fault"), "receipt_mismatch")
        errors = []
        proof = check_observation(self.records, lambda code, _: errors.append(code),
                                  minimum=WINDOW[self.cfg.profile])
        require(proof and not errors, errors[0] if errors else "missing_observation")
        down, restart, ready = proof[:3]
        verify_spans(spans, self.cfg.profile, self.marks, down, restart, ready)
        return {"core_ledger_sha256": self.digest.hexdigest(), "core_pg_system_id": bound["pg_system_id"],
                "pg_down_mono": down, "pg_restart_mono": restart, "pg_ready_mono": ready}


def outage_phases(profile):
    offsets = load_json(DEFAULT_MATRIX)["profiles"][profile]["phase_offsets_s"]
    return {name: offsets[name] for name in
            ("outage_start", "outage_mid", "outage_tail", "outage_1800_boundary")}


def verify_spans(spans, profile, marks, down, restart, ready):
    phases = outage_phases(profile)
    require(set(spans) == {"baseline", "offer_refused", "recovery", *phases}, "missing_rtc_phase")
    require(all(number(a) and number(b) and a <= b for a, b in spans.values()), "invalid_rtc_time")
    require(spans["baseline"][1] <= marks["pg_stop_command_started"]["ts_mono"], "late_baseline")
    for phase, (low, high) in phases.items():
        a, b = spans[phase]
        require(down + low <= a <= b < min(down + high, restart), "candidate_outside_phase")
    a, b = spans["offer_refused"]
    require(spans["outage_start"][1] <= a <= b < min(restart, spans["outage_mid"][0]),
            "refusal_outside_outage")
    require(spans["recovery"][0] >= max(ready, marks["node_readyz"]["ts_mono"]), "early_recovery")


async def observe(cfg, peers, log):
    spans = {}
    call = "t7rtc-" + uuid.uuid4().hex
    denied = "t7rtc-" + uuid.uuid4().hex
    recovered = "t7rtc-" + uuid.uuid4().hex

    async def measure(phase, mid, probe):
        start = time.monotonic()
        log.emit("probe_start", phase=phase, call_id=mid)
        await probe
        spans[phase] = start, time.monotonic()
        log.emit("probe_complete", phase=phase, call_id=mid, span=spans[phase])

    # A WS upgrade may finish before the candidate has registered the peer.
    # Require fresh application-level readiness on both connections.
    await asyncio.gather(*(heartbeat(peer) for peer in peers))
    log.emit("baseline_peers_pong")
    await measure("baseline", call, establish_baseline(peers, call))
    verify_positive(peers, call, 1)
    new_run(cfg)
    core = Core(cfg, round(time.monotonic(), 3))
    marker = cfg.out_dir / "armed.pending"
    marker.write_text(json.dumps({"run_id": cfg.run_id, "profile": cfg.profile,
                                  "ts_mono": core.armed, "call_id": call}) + "\n")
    marker.rename(cfg.out_dir / "armed.json")
    log.emit("armed", run_id=cfg.run_id)
    next_ping = time.monotonic() + 25

    async def wait_until(predicate, deadline):
        nonlocal next_ping
        while True:
            core.poll()
            require(all(not peer.closed for peer in peers), "rtc_disconnected")
            require(time.monotonic() < deadline, "core_phase_timeout")
            if predicate():
                return
            require("run_finished" not in core.marks, "core_ended_early")
            if time.monotonic() >= next_ping:
                await asyncio.gather(*(heartbeat(peer) for peer in peers))
                log.emit("both_peers_pong")
                next_ping = time.monotonic() + 25
            await asyncio.sleep(0.2)

    await wait_until(lambda: "run_start" in core.marks, core.armed + 76)
    await wait_until(lambda: "pg_down_detected" in core.marks, core.armed + 205)
    down = core.marks["pg_down_detected"]["ts_mono"]
    end = down + WINDOW[cfg.profile]
    for phase, (lo, hi) in outage_phases(cfg.profile).items():
        target = down + (1 if phase == "outage_start" else (lo + hi) / 2)
        await wait_until(lambda: time.monotonic() >= target, down + hi)
        require("pg_restart_command_started" not in core.marks, "premature_pg_restart")
        await measure(phase, call, exchange(peers, call, False))
        if phase == "outage_start":
            core.poll()
            require("pg_restart_command_started" not in core.marks, "premature_pg_restart")
            await measure("offer_refused", denied, signal(*peers, denied, "offer", reject=True))
    await wait_until(lambda: "node_readyz" in core.marks, end + 205)
    await asyncio.gather(*(heartbeat(peer) for peer in peers))
    await asyncio.sleep(1.5)
    await measure("recovery", recovered, exchange(peers, recovered, True))
    await wait_until(lambda: "run_finished" in core.marks, end + 830)
    verify_refusal(peers, denied)
    verify_positive(peers, call, 1 + len(outage_phases(cfg.profile)))
    verify_positive(peers, recovered, 0)
    anchors = core.finish(spans)
    return {"spans_mono": spans, **anchors}


async def run(cfg):
    key, tokens = validate(cfg)
    cfg.ws_url = f"ws://127.0.0.1:{cfg.port}/api/v1/ws"
    cfg.out_dir.mkdir(mode=0o700, exist_ok=False)
    log = Ledger(cfg.out_dir)
    result = {"scope": "rtc_signaling_only", "media": "NOT_RUN", "devices": "NOT_RUN",
              "run_id": cfg.run_id, "profile": cfg.profile, "node": cfg.node,
              "candidate_sha256": cfg.candidate_sha256, "container_id": cfg.pg_container_id,
              "verdict": "FAIL"}
    peers = []
    try:
        require(await asyncio.to_thread(wait_http_readyz, f"http://127.0.0.1:{cfg.port}",
                                        cfg.node, 5), "wrong_node_or_not_ready")
        for role, (uid, did) in ROLES.items():
            peer = Peer(role, uid, did, tokens[role]["token"], cfg.ws_url,
                        cfg.out_dir / "frames", signing_key=key)
            peers.append(peer)
            await peer.connect()
        result.update(await observe(cfg, peers, log))
        result["verdict"] = "PASS"
    except Exception as exc:
        result["reason"] = str(exc) if isinstance(exc, Invalid) else type(exc).__name__
    finally:
        await asyncio.gather(*(peer.close() for peer in peers), return_exceptions=True)
        log.emit("rtc_finished", **result)
        log.close()
        with (cfg.out_dir / "receipt.json").open("x") as fh:
            json.dump(result, fh, indent=2)
    print(json.dumps(result))
    return 0 if result["verdict"] == "PASS" else 1


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("run-dir", "out-dir", "tokens-file", "sign-key-file"):
        parser.add_argument("--" + name, required=True, type=Path)
    for name in ("run-id", "node", "pg-container-id", "candidate-sha256"):
        parser.add_argument("--" + name, required=True)
    parser.add_argument("--profile", choices=WINDOW, required=True)
    parser.add_argument("--port", type=int, required=True)
    cfg = parser.parse_args()
    os.umask(0o077)
    try:
        return asyncio.run(run(cfg))
    except Exception as exc:
        print(json.dumps({"verdict": "FAIL", "reason": str(exc) if isinstance(exc, Invalid)
                          else type(exc).__name__}))
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
