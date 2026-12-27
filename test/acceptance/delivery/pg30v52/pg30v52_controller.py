#!/usr/bin/env python3
"""PG30 V5.2 S8/S9 long-window send matrix controller + recovery reconciliation.

This tool is the executable counterpart of ``send_matrix.json``:
  * materializes the machine-readable matrix into an explicit per-event plan;
  * runs real WebSocket business probes against a real IMBoy node / PG / Journal;
  * stops and restores the explicitly confirmed synthetic PG container;
  * writes structured ledgers (send ledger + per-event trace ids + raw log paths);
  * reconciles Journal partitions, PG projection rows, checkpoints, offline catch-up
    and per-device ACKs after recovery;
  * enforces the automatic failure conditions and supports fault injection for
    acceptance-tool negative controls.

The default long profile (1800 s outage, >=20 events per family per phase) is
materialized/prepared only in this V5.2 round; the short rehearsal profile uses
the same controller, probes and reconciliation with compressed schedule
parameters. Product runtime TTL/contracts are never modified.
"""
from __future__ import annotations

import argparse
import asyncio
import base64
import fcntl
import hashlib
import hmac
import http.client
import json
import os
import re
import shutil
import ssl
import stat
import subprocess
import sys
import tarfile
import tempfile
import time
from datetime import datetime, timezone
from pathlib import Path
from urllib.parse import urlsplit, quote as urlquote, unquote

from pg30v52_admission import (
    CANDIDATE_BEAMS, MIN_OUTAGE_S, MIN_UNITS_PER_PHASE, PROJECTION_BUDGET_S, RESERVED_PORTS,
    check_long_evidence, check_observation, number, pg_container_identity,
)

from pg30v52_loopback_tls import (
    FixtureTLS, TLSRefused, exact_tls_pair, reject_redirect, require_ip_san, secure_offline_path,
)

HERE = Path(__file__).resolve().parent
DEFAULT_MATRIX = HERE / "send_matrix.json"
PROBE = HERE / "pg30v52_journal_probe.escript"

FAMILIES = ["c2c", "c2g", "s2c_notice", "action", "device_ack", "revoke_delete"]
ROLES = ["alice", "bob", "carol", "dave"]
BODY_UID = {"alice": 900101, "bob": 900102, "carol": 900103, "dave": 900104}
BODY_DID = {"alice": "88011", "bob": "88012", "carol": "88013", "dave": "88014"}
BOB_OFFLINE_DID = "88021"


# --------------------------------------------------------------------------- #
# utilities
# --------------------------------------------------------------------------- #
def utc_now() -> str:
    return datetime.now(timezone.utc).isoformat(timespec="milliseconds").replace("+00:00", "Z")


def utc_of(epoch: float) -> str:
    return datetime.fromtimestamp(epoch, timezone.utc).isoformat(timespec="milliseconds").replace("+00:00", "Z")


def sha256_hex(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def sha_short(*parts: str, length: int = 32) -> str:
    return sha256_hex("|".join(parts))[:length]


def canonical_json(obj) -> str:
    return json.dumps(obj, ensure_ascii=False, sort_keys=True, separators=(",", ":"))


def load_json(path: Path):
    with open(path, encoding="utf-8") as fh:
        return json.load(fh)


def read_ledger(path: Path):
    if not path.is_file():
        return []
    out = []
    with open(path, encoding="utf-8") as fh:
        for line in fh:
            line = line.strip()
            if line:
                out.append(json.loads(line))
    return out


class Ledger:
    def __init__(self, run_dir: Path):
        self.run_dir = run_dir
        self.run_dir.mkdir(parents=True, exist_ok=True)
        self.path = run_dir / "ledger.jsonl"
        self.fh = open(self.path, "a", encoding="utf-8")
        self.seq = 0
        self.lock = asyncio.Lock()

    def emit(self, event: str, **fields):
        self.seq += 1
        rec = {
            "seq": self.seq,
            "event": event,
            "ts_utc": utc_now(),
            "ts_mono": round(time.monotonic(), 3),
        }
        rec.update(fields)
        self.fh.write(json.dumps(rec, ensure_ascii=False, default=str) + "\n")
        self.fh.flush()
        return rec

    def close(self):
        try:
            self.fh.close()
        except Exception:
            pass


# --------------------------------------------------------------------------- #
# plan materialization
# --------------------------------------------------------------------------- #
def build_plan(matrix: dict, profile_name: str, run_id: str, group_id: str,
               run_dir: str, counts_override: dict | None = None) -> dict:
    prof = matrix["profiles"][profile_name]
    offsets = prof["phase_offsets_s"]
    counts = dict(prof["counts_per_family_per_phase"])
    if counts_override:
        counts.update(counts_override)
    dup_every = int(prof.get("duplicate_replay_every", 0) or 0)
    ident = matrix["identities"]
    gid = str(group_id)
    alice_uid, bob_uid, carol_uid, dave_uid = (str(BODY_UID[r]) for r in ("alice", "bob", "carol", "dave"))
    alice_did, bob_did, carol_did, dave_did = (BODY_DID[r] for r in ("alice", "bob", "carol", "dave"))
    low, high = sorted((int(alice_uid), int(bob_uid)))
    c2c_partition = f"c2c:{low}:{high}"
    s2cdel_partition = f"s2cdel:{c2c_partition}"
    c2gact_partition = f"c2gact:{gid}"
    ledger_hint = str(Path(run_dir) / "ledger.jsonl")
    family_defs = {f: ident_family(matrix["families"][f]) for f in FAMILIES}

    units = []
    for phase in matrix["phases"]:
        pid = phase["id"]
        start, end = offsets[pid]
        span = max(0.2, float(end) - float(start))
        slot = span / max(1, max(counts.values()))
        for fam in FAMILIES:
            n = int(counts.get(fam, 0))
            famdef = family_defs[fam]
            for i in range(n):
                ukey = f"{run_id}:{fam}:{pid}:{i}"
                trace = f"{run_id}-{fam}-{pid}-{i}"
                off = round(float(start) + min(span - 0.25, (i + 0.5) * slot), 3)
                replay = dup_every > 0 and (i % dup_every == 0)
                base = {
                    "unit_key": ukey,
                    "trace_id": trace,
                    "family": fam,
                    "phase": pid,
                    "phase_outage_relative": bool(phase.get("outage_relative", False)),
                    "planned_offset_s": off,
                    "planned_count": n,
                    "planned_send_count": 1,
                    "idempotency_key": ukey,
                    "expect": "accepted",
                    "duplicate_replay": replay,
                    "raw_log_location": ledger_hint,
                    "raw_frame_log_dir": str(Path(run_dir) / "raw"),
                    "expected_server_ack": famdef["server_ack"],
                    "expected_client_device_ack": famdef["client_device_ack"],
                    "expected_terminal_display": famdef["expected_terminal_display"],
                    "recovery_projection_assertion": famdef["recovery_projection_assertion"],
                    "contract_note": famdef["idempotency"]["replay_policy"],
                }
                if fam == "c2c":
                    mid = sha_short(ukey, "msg")
                    base.update({
                        "kind": "c2c_send",
                        "sender": "alice", "sender_uid": alice_uid, "sender_did": alice_did,
                        "recipient": "bob", "recipient_uid": bob_uid,
                        "recipient_dids": [bob_did], "offline_recipient_dids": [BOB_OFFLINE_DID],
                        "device_identity": {"sender_did": alice_did, "online_recipient_did": bob_did, "offline_recipient_did": BOB_OFFLINE_DID},
                        "event_type": "C2C", "message_or_event_type": "text", "action": None,
                        "msg_id": mid,
                        "content": f"pg30v52/{run_id}/c2c/{pid}/{i}/{mid}",
                        "steps": [{"step": "c2c_send", "msg_id": mid, "from": alice_uid, "to": bob_uid, "content": f"pg30v52/{run_id}/c2c/{pid}/{i}/{mid}"}],
                    })
                elif fam == "c2g":
                    mid = sha_short(ukey, "msg")
                    base.update({
                        "kind": "c2g_send",
                        "sender": "alice", "sender_uid": alice_uid, "sender_did": alice_did,
                        "recipient": "group", "recipient_uid": gid,
                        "recipient_dids": {"bob": bob_did, "carol": carol_did},
                        "device_identity": {"sender_did": alice_did, "recipient_dids": {"bob": bob_did, "carol": carol_did}},
                        "event_type": "C2G", "message_or_event_type": "text", "action": None,
                        "msg_id": mid,
                        "content": f"pg30v52/{run_id}/c2g/{pid}/{i}/{mid}",
                        "steps": [{"step": "c2g_send", "msg_id": mid, "from": alice_uid, "to": gid, "content": f"pg30v52/{run_id}/c2g/{pid}/{i}/{mid}"}],
                    })
                elif fam == "s2c_notice":
                    target = sha_short(ukey, "target")
                    op = sha_short(ukey, "delete")
                    base.update({
                        "kind": "s2c_delete_for_everyone",
                        "sender": "alice", "sender_uid": alice_uid, "sender_did": alice_did,
                        "recipient": "bob", "recipient_uid": bob_uid,
                        "recipient_dids": [bob_did], "offline_recipient_dids": [BOB_OFFLINE_DID],
                        "device_identity": {"sender_did": alice_did, "recipient_dids": [bob_did, BOB_OFFLINE_DID]},
                        "event_type": "S2C", "message_or_event_type": "action=C2C_DEL_EVERYONE",
                        "action": "C2C_DEL_EVERYONE",
                        "target_msg_id": target, "operation_id": op,
                        "msg_id": op,
                        "content": f"pg30v52/{run_id}/s2c_notice/{pid}/{i}/{target}",
                        "steps": [
                            {"step": "c2c_send", "msg_id": target, "from": alice_uid, "to": bob_uid, "content": f"pg30v52/{run_id}/s2c_notice/{pid}/{i}/{target}"},
                            {"step": "s2c_delete", "msg_id": op, "action": "C2C_DEL_EVERYONE", "from": alice_uid, "to": bob_uid, "old_msg_id": target},
                        ],
                    })
                elif fam == "action":
                    target = sha_short(ukey, "target")
                    op = sha_short(ukey, "action")
                    base.update({
                        "kind": "c2g_action_read",
                        "sender": "bob", "sender_uid": bob_uid, "sender_did": bob_did,
                        "recipient": "group", "recipient_uid": gid,
                        "device_identity": {"sender_did": bob_did, "target_author_did": alice_did},
                        "event_type": "C2G", "message_or_event_type": "action=journal_message_read",
                        "action": "journal_message_read",
                        "target_msg_id": target, "operation_id": op,
                        "msg_id": op,
                        "target_content": f"pg30v52/{run_id}/action/{pid}/{i}/{target}",
                        "steps": [
                            {"step": "c2g_send", "msg_id": target, "from": alice_uid, "to": gid, "content": f"pg30v52/{run_id}/action/{pid}/{i}/{target}"},
                            {"step": "c2g_action", "msg_id": op, "action": "journal_message_read", "from": bob_uid, "to": gid, "original_msg_id": target, "msg_ids": [target]},
                        ],
                    })
                elif fam == "device_ack":
                    target = sha_short(ukey, "target")
                    base.update({
                        "kind": "device_ack_c2c",
                        "sender": "alice", "sender_uid": alice_uid, "sender_did": alice_did,
                        "recipient": "bob", "recipient_uid": bob_uid,
                        "recipient_dids": [bob_did], "offline_recipient_dids": [BOB_OFFLINE_DID],
                        "device_identity": {"sender_did": alice_did, "online_recipient_did": bob_did, "offline_recipient_did": BOB_OFFLINE_DID},
                        "event_type": "CLIENT_ACK", "message_or_event_type": "CLIENT_ACK,C2C,<target_msg_id>,88012",
                        "action": None,
                        "target_msg_id": target, "ack_did": bob_did,
                        "content": f"pg30v52/{run_id}/device_ack/{pid}/{i}/{target}",
                        "steps": [
                            {"step": "c2c_send", "msg_id": target, "from": alice_uid, "to": bob_uid, "content": f"pg30v52/{run_id}/device_ack/{pid}/{i}/{target}"},
                            {"step": "device_ack", "msg_id": target, "from": bob_uid, "did": bob_did},
                        ],
                    })
                elif fam == "revoke_delete":
                    target = sha_short(ukey, "target")
                    op = sha_short(ukey, "revoke")
                    base.update({
                        "kind": "c2g_action_revoke",
                        "sender": "alice", "sender_uid": alice_uid, "sender_did": alice_did,
                        "recipient": "group", "recipient_uid": gid,
                        "device_identity": {"sender_did": alice_did},
                        "event_type": "C2G", "message_or_event_type": "action=journal_message_revoke",
                        "action": "journal_message_revoke",
                        "target_msg_id": target, "operation_id": op,
                        "msg_id": op,
                        "target_content": f"pg30v52/{run_id}/revoke_delete/{pid}/{i}/{target}",
                        "steps": [
                            {"step": "c2g_send", "msg_id": target, "from": alice_uid, "to": gid, "content": f"pg30v52/{run_id}/revoke_delete/{pid}/{i}/{target}"},
                            {"step": "c2g_action", "msg_id": op, "action": "journal_message_revoke", "from": alice_uid, "to": gid, "original_msg_id": target},
                        ],
                    })
                units.append(base)

        # expected-reject controls (one pair per phase, kept out of family counts)
        if pid in ("baseline", "outage_start", "outage_mid", "outage_tail", "outage_1800_boundary"):
            for cid, kind in (("revoked_member_c2g_send", "control_revoked_member_c2g"),
                              ("non_author_delete", "control_non_author_delete")):
                ukey = f"{run_id}:control:{cid}:{pid}"
                trace = f"{run_id}-{cid}-{pid}"
                off = round(float(start) + span * 0.8, 3)
                target = sha_short(ukey, "target")
                op = sha_short(ukey, "delete")
                units.append({
                    "unit_key": ukey,
                    "trace_id": trace,
                    "family": "control",
                    "phase": pid,
                    "phase_outage_relative": bool(phase.get("outage_relative", False)),
                    "planned_offset_s": off,
                    "planned_count": 1,
                    "planned_send_count": 1,
                    "idempotency_key": ukey,
                    "expect": "rejected",
                    "control_id": cid,
                    "kind": kind,
                    "duplicate_replay": False,
                    "raw_log_location": ledger_hint,
                    "raw_frame_log_dir": str(Path(run_dir) / "raw"),
                    "expected_server_ack": {"type": "S2C rejection (not accepted)"},
                    "expected_client_device_ack": "NOT_APPLICABLE (rejected request)",
                    "expected_terminal_display": "no delivery/notification for rejected request",
                    "recovery_projection_assertion": "rejected request has no durable projection side effect",
                    "target_msg_id": target if kind == "control_non_author_delete" else None,
                    "operation_id": op if kind == "control_non_author_delete" else sha_short(ukey, "op"),
                    "msg_id": op if kind == "control_non_author_delete" else sha_short(ukey, "msg"),
                    "sender": "dave" if kind == "control_revoked_member_c2g" else "bob",
                    "sender_uid": dave_uid if kind == "control_revoked_member_c2g" else bob_uid,
                    "sender_did": dave_did if kind == "control_revoked_member_c2g" else bob_did,
                    "device_identity": {"sender_did": dave_did if kind == "control_revoked_member_c2g" else bob_did,
                                        "recipient_uid": gid if kind == "control_revoked_member_c2g" else alice_uid},
                    "recipient": "group" if kind == "control_revoked_member_c2g" else "alice",
                    "recipient_uid": gid if kind == "control_revoked_member_c2g" else alice_uid,
                    "event_type": "C2G" if kind == "control_revoked_member_c2g" else "S2C",
                    "message_or_event_type": "text (revoked member must be rejected)" if kind == "control_revoked_member_c2g" else "action=C2C_DEL_EVERYONE (non-author must be rejected)",
                    "action": None if kind == "control_revoked_member_c2g" else "C2C_DEL_EVERYONE",
                    "content": f"pg30v52/{run_id}/control/{cid}/{pid}/{target}",
                })

    units.sort(key=lambda u: (u["planned_offset_s"], u["unit_key"]))
    plan = {
        "schema_version": 1,
        "run_id": run_id,
        "matrix_id": matrix["matrix_id"],
        "profile": profile_name,
        "group_id": gid,
        "outage_seconds": prof["outage_seconds"],
        "phase_offsets_s": offsets,
        "heartbeat_interval_s": prof.get("heartbeat_interval_s", 60),
        "duplicate_replay_every": dup_every,
        "counts_per_family_per_phase": counts,
        "preheat_c2c_leases": bool(prof.get("preheat_c2c_leases", True)),
        "offline_device_dids": prof.get("offline_device_dids", [BOB_OFFLINE_DID]),
        "lease_check": prof.get("lease_check", {}),
        "units": units,
        "planned_send_total": sum(u["planned_send_count"] for u in units if u["family"] != "control"),
        "planned_family_counts": counts,
    }
    payload = canonical_json({"units": units, "counts": counts, "phases": offsets})
    plan["planned_digest"] = sha256_hex(payload)
    return plan


def ident_family(famdef: dict) -> dict:
    return {
        "server_ack": famdef.get("server_ack"),
        "client_device_ack": famdef.get("client_device_ack"),
        "expected_terminal_display": famdef.get("expected_terminal_display"),
        "recovery_projection_assertion": famdef.get("recovery_projection_assertion"),
        "idempotency": famdef.get("idempotency", {}),
    }


# --------------------------------------------------------------------------- #
# PG / docker / node helpers
# --------------------------------------------------------------------------- #
class PG:
    def __init__(self, host: str, port: int, user: str, db: str, password_file: str):
        self.host, self.port, self.user, self.db = host, int(port), user, db
        self.password_file = password_file
        self._pw = None

    @property
    def password(self):
        if self._pw is None:
            self._pw = Path(self.password_file).read_text(encoding="utf-8").strip()
        return self._pw

    def connect(self, connect_timeout=3, read_only=True):
        import psycopg
        opts = "-c statement_timeout=10000"
        if read_only:
            opts += " -c default_transaction_read_only=on"
        return psycopg.connect(
            host=self.host, port=self.port, user=self.user, dbname=self.db,
            password=self.password, connect_timeout=connect_timeout,
            autocommit=True, options=opts,
        )

    def query(self, sql: str, params=()):
        with self.connect() as conn:
            cur = conn.execute(sql, params)
            return cur.fetchall()

    def ping_status(self) -> str:
        from psycopg import pq
        from psycopg.conninfo import make_conninfo
        conninfo = make_conninfo(host=self.host, port=self.port, user=self.user, dbname=self.db,
                                 connect_timeout=2)
        return pq.Ping(pq.PGconn.ping(conninfo.encode())).name

    def system_identity(self) -> str:
        [(sysid, version, db)] = self.query(
            "SELECT system_identifier::text, current_setting('server_version_num'), current_database() "
            "FROM pg_control_system()")
        if not re.fullmatch(r"[0-9]{1,20}", sysid) or int(version) // 10000 != 18 or db != self.db:
            raise RuntimeError("require a readable PG18 system identifier in the target test database")
        return sysid

    def ready(self, timeout=1) -> bool:
        try:
            with self.connect(connect_timeout=timeout) as conn:
                conn.execute("SELECT 1")
            return True
        except Exception:
            return False


def docker_inspect(container: str) -> dict:
    out = subprocess.run(
        ["docker", "inspect", "--type", "container", container],
        check=True, capture_output=True, text=True, timeout=20,
    ).stdout
    data = json.loads(out)
    if not isinstance(data, list) or not data:
        raise RuntimeError(f"docker inspect returned no data for {container}")
    return data[0]


def tls_requested(cfg):
    return (getattr(cfg, "loopback_tls_ca", None) is not None
            or getattr(cfg, "loopback_tls_ca_sha256", None) is not None
            or cfg.http_base.startswith("https:") or cfg.ws_url.startswith("wss:"))


def prod_rendezvous_requested(cfg):
    short_name = cfg.node.partition("@")[0]
    return bool(re.match(r"prod(?:$|[_-])", short_name, re.IGNORECASE)) or any(
        getattr(cfg, name, None) is not None for name in (
            "rtc_production_sidecar", "rtc_release_manifest", "rtc_release_manifest_sha256",
        )
    )


def safe_endpoints(cfg):
    secure = tls_requested(cfg)
    if prod_rendezvous_requested(cfg) and not secure:
        raise TLSRefused("prod_lab_requires_same_run_strict_tls")
    if secure:
        # Secure transport is deliberately narrower than the legacy plain test
        # runner: it participates only in the existing exact owned rendezvous.
        if not (getattr(cfg, "rtc_production_sidecar", None)
                and getattr(cfg, "rtc_release_manifest", None)
                and getattr(cfg, "rtc_release_manifest_sha256", None)
                and getattr(cfg, "pg_owner", None) and getattr(cfg, "pg_container_id", None)
                and getattr(cfg, "candidate_tar", None)
                and re.fullmatch(r"prod_[a-f0-9]{9}@127[.]0[.]0[.]1", cfg.node)):
            raise TLSRefused("tls_exact_owned_prod_lab_rendezvous_required")
        return FixtureTLS.load(cfg.http_base, cfg.ws_url, getattr(cfg, "loopback_tls_ca", None),
                               getattr(cfg, "loopback_tls_ca_sha256", None),
                               owner=cfg.pg_owner, pg_port=cfg.pg_port)
    for url, scheme in ((cfg.http_base, "http"), (cfg.ws_url, "ws")):
        target = urlsplit(url)
        if (target.scheme != scheme or target.hostname != "127.0.0.1" or not target.port
                or target.port in RESERVED_PORTS or target.username or target.password
                or target.port == cfg.pg_port):
            raise RuntimeError("synthetic HTTP and WS must use unreserved loopback ports")
    if urlsplit(cfg.http_base).port != urlsplit(cfg.ws_url).port:
        raise RuntimeError("HTTP/WS probes must target the same candidate port")
    if not re.fullmatch(r"[A-Za-z0-9_-]+@127[.]0[.]0[.]1", cfg.node):
        raise RuntimeError("Journal probe requires a named IPv4 loopback BEAM node")


RTC_PROD_HANDOFF = "pg30v52_rtc_prod_v1"
RTC_PROD_PENDING = "waiting-for-core.json"
RTC_PROD_ARMED = "armed.json"
RTC_PROD_WAIT_S = 76
RTC_PROD_MARKER_LIMIT = 128 * 1024


def rtc_read_object(path, *, private=False, digest=None):
    """Read a bounded local JSON object, never a symlink/FIFO or duplicate key."""
    def unique(pairs):
        result = dict(pairs)
        if len(result) != len(pairs):
            raise ValueError("duplicate_rtc_binding_field")
        return result

    fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
    with os.fdopen(fd, "rb") as fh:
        st = os.fstat(fh.fileno())
        if not stat.S_ISREG(st.st_mode) or not 0 < st.st_size <= RTC_PROD_MARKER_LIMIT:
            raise ValueError("invalid_rtc_binding_file")
        if private and (st.st_uid != os.getuid() or st.st_mode & 0o077):
            raise ValueError("rtc_binding_file_not_private")
        raw = fh.read(RTC_PROD_MARKER_LIMIT + 1)
    if len(raw) > RTC_PROD_MARKER_LIMIT:
        raise ValueError("invalid_rtc_binding_file")
    if digest is not None and hashlib.sha256(raw).hexdigest() != digest:
        raise ValueError("rtc_release_manifest_digest")
    result = json.loads(raw, object_pairs_hook=unique)
    if not isinstance(result, dict):
        raise ValueError("invalid_rtc_binding_object")
    return result


def rtc_pair_identity(doc):
    """Bind a reviewed 398 manifest to the switched-back blue slot, independently of its node alias."""
    def exact(value, length):
        return isinstance(value, str) and re.fullmatch(r"[0-9a-f]{%d}" % length, value)

    def marker(value):
        return hashlib.sha256((json.dumps(value, indent=2, sort_keys=True) + "\n").encode()).hexdigest()

    try:
        pair, desc = doc["wip398"], doc["slot_descriptor"]
        sources, slots = pair["sources"], pair["slot_manifests"]
        blue, green = sources["blue"], sources["green"]
        heads = [doc["controller_sha"], pair["controller_tree"], desc["base_sha"], desc["base_tree"],
                 pair["journal_base"], pair["journal_tree"], blue["bases"]["imboy"], green["bases"]["imboy"],
                 blue["backend_tree"], green["backend_tree"]]
        product = pair["product_contract"]
        hashes = [product["manifest_sha256"], pair["pair_sha256"], pair["journal_files_sha256"], pair["migration_files_sha256"],
                  pair["migration_pair"]["up"], pair["migration_pair"]["down"], desc["build_manifest"],
                  blue["sha256"], green["sha256"], slots["blue"], slots["green"]]
        if not (doc["migration_head_expected"] in (398, 411)
                and doc["migration_head_expected"] == pair.get("migration_head_expected", 398) and doc["journal_machine_version"] == 63
                and all(exact(v, 40) for v in heads) and all(exact(v, 64) for v in hashes)
                and isinstance(product["contract_hash"], str)
                and re.fullmatch(r"sha256:[0-9a-f]{64}", product["contract_hash"])
                and set(sources) == set(slots) == {"blue", "green"} and desc["slot"] == "blue"
                and blue["bases"]["journal"] == green["bases"]["journal"] == pair["journal_base"] == doc["journal_head"]
                and blue["bases"]["imboy"] == doc["backend_head"] and blue["backend_tree"] == doc["backend_tree"]
                and desc["source_sha256"] == blue["sha256"] != green["sha256"] and slots["blue"] != slots["green"]):
            raise ValueError("rtc_pair_identity_mismatch")
    except (KeyError, TypeError) as exc:
        raise ValueError("rtc_pair_identity_incomplete") from exc
    text = f"imboy {doc['backend_head']}\njournal {doc['journal_head']}\n"
    return dict(node_head=desc["base_sha"], pair_sha256=pair["pair_sha256"], marker=marker(pair),
                source=hashlib.sha256(text.encode()).hexdigest(), descriptor=marker(desc), manifest=slots["blue"])


RTC_NEGATIVES = {
    "omit_sender": "omit-sender:alice",
    "drop_family": "drop-family:c2g",
    "drop_recipient_frames": "drop-recipient-frames:bob",
    "wrong_checkpoint": "wrong-checkpoint",
    "skip_sends": "skip-sends",
}


def rtc_release_binding(manifest_path, manifest_sha, archive_sha, run_id, profile,
                        node, http_base, ws_url, pg_owner, container_id, *, fixture_tls=None, fault=None):
    """Compile reviewed package metadata; runtime separately requires strict TLS."""
    def sha256(value):
        return isinstance(value, str) and re.fullmatch(r"[0-9a-f]{64}", value)

    if not sha256(manifest_sha):
        raise ValueError("rtc_reviewed_manifest_digest_required")
    if (not isinstance(run_id, str) or not re.fullmatch(r"[A-Za-z0-9._-]{1,160}", run_id)
            or profile not in ("short_rehearsal", "long_default", "negative_control")):
        raise ValueError("rtc_handoff_run_profile_invalid")
    doc = rtc_read_object(manifest_path, digest=manifest_sha)
    source = doc.get("backend_head")
    pair_fields = "wip398" in doc or "slot_descriptor" in doc or doc.get("migration_head_expected") in (398, 411)
    identity = rtc_pair_identity(doc) if pair_fields else None
    negative = {}
    if profile == "negative_control":
        cases = [name for name, injected in RTC_NEGATIVES.items()
                 if fault == injected and run_id == f"neg-{name}-{pg_owner}"]
        if not identity or len(cases) != 1:
            raise ValueError("rtc_negative_requires_exact_pair_and_case")
        negative = {"negative_case": cases[0], "fault": fault}
    elif fault is not None:
        raise ValueError("rtc_positive_profile_forbids_fault")
    if identity and fixture_tls is None:
        raise ValueError("rtc_pair_requires_strict_tls")
    node_head = identity["node_head"] if identity else source
    if (not isinstance(node_head, str) or not re.fullmatch(r"[0-9a-f]{40}", node_head)
            or node != f"prod_{node_head[:9]}@127.0.0.1"):
        raise ValueError("rtc_release_source_node_mismatch")
    beams = doc.get("archive_beam_sha256")
    if (doc.get("profile") != "pro" or not sha256(archive_sha)
            or doc.get("archive_sha256") != archive_sha or not isinstance(beams, dict)
            or set(beams) != set(CANDIDATE_BEAMS) or not all(sha256(h) for h in beams.values())):
        raise ValueError("rtc_release_archive_or_beams_mismatch")
    if not (isinstance(pg_owner, str) and re.fullmatch(r"pg30(?:v[0-9]+)?-[a-z0-9-]{6,}", pg_owner)
            and sha256(container_id)):
        raise ValueError("rtc_exact_fixture_owner_required")
    transport = {}
    if fixture_tls is not None:
        exact_tls_pair(http_base, ws_url)
        if (http_base, ws_url, pg_owner) != (fixture_tls.http_base, fixture_tls.ws_url, fixture_tls.owner):
            raise TLSRefused("tls_rendezvous_endpoint_mismatch")
        transport = {"tls_transport": fixture_tls.receipt_field()}
    else:
        u = urlsplit(http_base)
        port = u.port
        if (not port or not 1024 <= port <= 65535 or port in RESERVED_PORTS
                or http_base != f"http://127.0.0.1:{port}"
                or ws_url != f"ws://127.0.0.1:{port}/api/v1/ws"):
            raise ValueError("rtc_exact_loopback_pair_required")
    return {
        "protocol": RTC_PROD_HANDOFF, "run_id": run_id, "profile": profile,
        "node": node, "http_base": http_base, "ws_url": ws_url,
        "pg_owner": pg_owner, "container_id": container_id,
        "source_head": source, "manifest_sha256": manifest_sha,
        **({"pair_identity": identity} if identity else {}), **negative,
        "candidate": {"tar_sha256": archive_sha, "beam_sha256": beams},
        **transport,
    }


def rtc_read_pending(directory, run_dir, binding):
    """Accept only a fresh sidecar in a separate private sibling directory."""
    st = directory.lstat()
    if (not stat.S_ISDIR(st.st_mode) or st.st_uid != os.getuid() or st.st_mode & 0o077
            or directory.parent.resolve() != run_dir.parent.resolve()
            or directory.resolve() == run_dir.resolve()
            or (directory / RTC_PROD_ARMED).is_symlink()
            or (directory / RTC_PROD_ARMED).exists()):
        raise ValueError("rtc_sidecar_directory_not_fresh")
    pending = rtc_read_object(directory / RTC_PROD_PENDING, private=True)
    nonce = pending.get("nonce")
    started = pending.get("waiting_mono")
    if (set(pending) != {"binding", "nonce", "waiting_mono"} or pending.get("binding") != binding
            or not isinstance(nonce, str) or not re.fullmatch(r"[0-9a-f]{32}", nonce)
            or not number(started) or not 0 <= time.monotonic() - started < RTC_PROD_WAIT_S):
        raise ValueError("rtc_waiting_handoff_mismatch")
    return pending


def rtc_check_armed(armed, pending, bound_seq, bound_mono, now):
    stamp = armed.get("ts_mono")
    if (set(armed) != {"run_id", "profile", "call_id", "ts_mono", "rtc_binding", "bound_seq"}
            or armed.get("rtc_binding") != pending or armed.get("bound_seq") != bound_seq
            or armed.get("run_id") != pending["binding"]["run_id"]
            or armed.get("profile") != pending["binding"]["profile"]
            or not isinstance(armed.get("call_id"), str)
            or not re.fullmatch(r"t7rtc-[0-9a-f]{32}", armed["call_id"])
            or not number(stamp) or not bound_mono <= stamp <= now + 0.001
            or not 0 <= now - pending["waiting_mono"] < RTC_PROD_WAIT_S):
        raise ValueError("rtc_armed_handoff_mismatch")


async def rtc_wait_armed(directory, pending, bound_seq, bound_mono):
    while time.monotonic() < pending["waiting_mono"] + RTC_PROD_WAIT_S:
        if directory.is_symlink():
            raise ValueError("rtc_sidecar_directory_changed")
        try:
            armed = rtc_read_object(directory / RTC_PROD_ARMED, private=True)
        except FileNotFoundError:
            await asyncio.sleep(0.2)
            continue
        rtc_check_armed(armed, pending, bound_seq, bound_mono, time.monotonic())
        return
    raise ValueError("rtc_production_sidecar_arm_timeout")


def find_pg_target(cfg, pg, long_run):
    endpoint = os.environ.get("DOCKER_HOST")
    if not endpoint:
        endpoint = subprocess.run(
            ["docker", "context", "inspect", "--format", "{{.Endpoints.docker.Host}}"],
            check=True, capture_output=True, text=True, timeout=10,
        ).stdout.strip()
    if not endpoint.startswith("unix:///"):
        raise RuntimeError("outage runner requires a local Docker Unix socket")
    if long_run and not cfg.pg_owner:
        raise RuntimeError("long profile requires an explicit --pg-owner for isolation")
    info = docker_inspect(cfg.pg_container)
    cid = pg_container_identity(info, cfg.pg_container_id, cfg.pg_host, cfg.pg_port, cfg.pg_owner)
    if cfg.pg_owner:
        for mount in info.get("Mounts") or ():
            if mount.get("Type") == "volume":
                result = subprocess.run(
                    ["docker", "ps", "-aq", "--no-trunc", "--filter", "volume=" + mount["Name"]],
                    check=True, capture_output=True, text=True, timeout=10,
                )
                if set(result.stdout.split()) != {cid}:
                    raise RuntimeError("PG fixture volume is not exclusively attached")
    sysid = pg.system_identity()
    control = subprocess.run(
        ["docker", "exec", "-e", "LC_ALL=C", cid, "sh", "-c",
         'test -n "$PGDATA" && exec pg_controldata "$PGDATA"'],
        check=True, capture_output=True, text=True, timeout=10,
    ).stdout
    if not any(line.partition(":")[0].strip() == "Database system identifier"
               and line.partition(":")[2].strip() == sysid for line in control.splitlines()):
        raise RuntimeError("configured PG cluster does not match exact Docker fixture")
    return info, sysid


def probe_candidate_db(cfg, sysid):
    cookie = Path(cfg.cookie_file).read_text(encoding="utf-8").strip()
    if run_probe([cfg.node, cookie, "db_identity"], cfg.epmd_port) != [f"DB_IDENTITY\t{sysid}\t{cfg.pg_db}"]:
        raise RuntimeError("candidate live PG pool differs from isolated PG cluster/database")


def bind_runtime_candidate(cfg):
    if not cfg.candidate_tar:
        return None
    if not cfg.candidate_sha256 or not re.fullmatch(r"[0-9a-f]{64}", cfg.candidate_sha256):
        raise RuntimeError("supply reviewed --candidate-sha256 together with --candidate-tar")
    with open(cfg.candidate_tar, "rb") as fh:
        archive_sha = hashlib.file_digest(fh, "sha256").hexdigest()
        if archive_sha != cfg.candidate_sha256:
            raise RuntimeError("frozen release archive SHA-256 differs")
        fh.seek(0)
        with tarfile.open(fileobj=fh, mode="r:gz") as tar:
            beams = {}
            for name in CANDIDATE_BEAMS:
                entries = [m for m in tar.getmembers() if m.isfile()
                           and m.name.startswith("lib/") and m.name.endswith(f"/ebin/{name}.beam")]
                if len(entries) != 1:
                    raise RuntimeError(f"frozen release must have exactly one {name}.beam")
                beams[name] = hashlib.file_digest(tar.extractfile(entries[0]), "sha256").hexdigest()
    cookie = Path(cfg.cookie_file).read_text(encoding="utf-8").strip()
    lines = run_probe([cfg.node, cookie, "beam_hash", *CANDIDATE_BEAMS], cfg.epmd_port)
    if lines != [f"BEAM_SHA256\t{name}\t{sha}" for name, sha in beams.items()]:
        raise RuntimeError("runtime BEAM object codes do not match the frozen archive")
    return {"tar_sha256": archive_sha, "beam_sha256": beams}


def probe_candidate_pair(cfg, identity):
    cookie = Path(cfg.cookie_file).read_text(encoding="utf-8").strip()
    expected = "RELEASE_PAIR\t" + "\t".join(identity[k] for k in ("marker", "source", "descriptor", "manifest"))
    if run_probe([cfg.node, cookie, "release_pair"], cfg.epmd_port) != [expected]:
        raise RuntimeError("RTC live release differs from the reviewed pair")


def probe_candidate_source_head(cfg, expected):
    cookie = Path(cfg.cookie_file).read_text(encoding="utf-8").strip()
    if run_probe([cfg.node, cookie, "release_source_head"], cfg.epmd_port) != [
            f"RELEASE_SOURCE_HEAD\t{expected}"]:
        raise RuntimeError("RTC live release full Git SHA differs from the reviewed candidate")


def _http_connection(base, timeout, fixture_tls):
    if fixture_tls is not None:
        return fixture_tls.secure_http(base, timeout=timeout)
    u = urlsplit(base)
    if u.scheme != "http":
        raise TLSRefused("tls_explicit_policy_required")
    return http.client.HTTPConnection(u.hostname, u.port, timeout=timeout)


def wait_http_readyz(base: str, node: str, deadline_s: float = 90.0, *, fixture_tls=None) -> bool:
    end = time.monotonic() + deadline_s
    while time.monotonic() < end:
        conn = None
        try:
            conn = _http_connection(base, 3, fixture_tls)
            if fixture_tls is not None:
                conn.connect()
                require_ip_san(conn.sock)
            conn.request("GET", "/readyz")
            resp = conn.getresponse()
            if fixture_tls is not None:
                reject_redirect(resp)
            body = resp.read(16 * 1024)
            if resp.status == 200:
                result = json.loads(body)
                if result.get("status") == "ok" and result.get("node") == node:
                    return True
        except (TLSRefused, ssl.SSLError):
            return False  # a TLS verification/refusal is never retried as HTTP
        except Exception:
            pass
        finally:
            if conn is not None:
                conn.close()
        time.sleep(0.5)
    return False


def run_probe(args: list[str], epmd_port: int, timeout=15) -> list[str]:
    env = dict(os.environ)
    env["ERL_EPMD_PORT"] = str(epmd_port)
    cp = subprocess.run(
        ["escript", str(PROBE), *args],
        capture_output=True, text=True, timeout=timeout, env=env,
    )
    if cp.returncode != 0:
        raise RuntimeError(f"journal probe failed rc={cp.returncode}: {cp.stderr[-400:]}")
    return [line for line in cp.stdout.splitlines() if line.strip()]


def probe_partitions(cfg) -> dict[str, int]:
    cookie = Path(cfg.cookie_file).read_text(encoding="utf-8").strip()
    lines = run_probe([cfg.node, cookie, "partitions"], cfg.epmd_port)
    out = {}
    for line in lines:
        parts = line.split("\t")
        if parts[0] == "PARTITION" and len(parts) >= 3:
            out[parts[1]] = int(parts[2])
    return out


def probe_projector(cfg) -> str:
    cookie = Path(cfg.cookie_file).read_text(encoding="utf-8").strip()
    return "\n".join(run_probe([cfg.node, cookie, "projector"], cfg.epmd_port))


def probe_leases(cfg, pairs: list[tuple[str, str, str]], now_epoch: float | None = None) -> list[dict]:
    cookie = Path(cfg.cookie_file).read_text(encoding="utf-8").strip()
    specs = [f"{role}:{uid}:{did}" for role, uid, did in pairs]
    if not specs:
        return []
    lines = run_probe([cfg.node, cookie, "leases", *specs], cfg.epmd_port)
    out = []
    for line in lines:
        parts = line.split("\t")
        if parts[0] != "SESSION" or len(parts) < 5:
            continue
        if parts[4] == "NONE":
            out.append({"role": parts[1], "uid": int(parts[2]), "did": parts[3], "present": False})
            continue
        if len(parts) < 12:
            continue
        peers = {}
        raw_peers = parts[11].strip()
        if raw_peers:
            for segment in raw_peers.split("|"):
                kv = dict(item.split("=", 1) for item in segment.split(",") if "=" in item)
                peers[int(kv.get("peer", 0))] = {
                    "issued_at_ms": int(kv.get("issued", 0) or 0),
                    "expires_at_ms": int(kv.get("expires", 0) or 0),
                    "remaining_s": int(kv.get("remaining_s", 0) or 0),
                }
        out.append({
            "role": parts[1], "uid": int(parts[2]), "did": parts[3], "pid": parts[4],
            "lease_ok": parts[5] == "true",
            "issued_at_ms": int(parts[6] or 0), "expires_at_ms": int(parts[7] or 0),
            "restricted": parts[8] == "true", "remaining_s": int(parts[9] or 0),
            "node_now_ms": int(parts[10] or 0),
            "peer_leases": peers,
            "present": True,
        })
    return out


# --------------------------------------------------------------------------- #
# WebSocket client + protocol helpers
# --------------------------------------------------------------------------- #
def fixture_signing_key(path):
    if not path:
        return None
    p = Path(path)
    if p.is_symlink() or not p.is_file() or p.stat().st_mode & 0o077:
        raise ValueError("fixture HTTP signing key must be a private regular file")
    key = p.read_bytes().strip()
    if len(key) < 32:
        raise ValueError("fixture HTTP signing key is too short")
    return key


def fixture_headers(token, did, signing_key=None):
    headers = {"authorization": f"Bearer {token}", "did": did, "cos": "mac", "vsn": "1.0.0"}
    if signing_key:
        pkg = "pub.imboy.apk"
        payload = f"{did}|1.0.0|mac|{pkg}".encode()
        sig = base64.b64encode(hmac.digest(signing_key, payload, "sha512")).decode()
        headers.update({"method": "sha512", "sign": sig, "pkg": pkg})
    return headers


async def connect_fixture_ws(url, *, fixture_tls=None, **options):
    from websockets.asyncio.client import connect

    class NoRedirect(connect):
        def process_redirect(self, exc):
            return exc  # preserve original failure, never forward signed handshake

    if fixture_tls is None:
        u = urlsplit(url)
        if u.scheme != "ws":
            raise TLSRefused("tls_explicit_policy_required")
        if (u.hostname != "127.0.0.1" or not u.port or u.port in RESERVED_PORTS
                or u.username or u.password):
            raise RuntimeError("synthetic WS requires unreserved IPv4 loopback")
        return await NoRedirect(url, proxy=None, **options)
    try:
        ws = await NoRedirect(url, **fixture_tls.ws_kwargs(url), **options)
    except ssl.SSLError:
        raise TLSRefused("tls_wss_peer_verification_or_protocol_failed") from None
    try:
        require_ip_san(ws.transport.get_extra_info("ssl_object"))
    except TLSRefused:
        ws.transport.abort()
        raise
    return ws


class WSClient:
    def __init__(self, role: str, uid: int, did: str, token: str, ws_url: str,
                 raw_dir: Path, drop_deliveries: bool = False, signing_key: bytes | None = None,
                 *, fixture_tls=None):
        self.role, self.uid, self.did, self.token = role, int(uid), str(did), token
        self.ws_url = ws_url
        self.fixture_tls = fixture_tls
        self.raw_dir = raw_dir
        self.raw_dir.mkdir(parents=True, exist_ok=True)
        self.raw_path = self.raw_dir / f"{role}-{did}.jsonl"
        self.raw_fh = open(self.raw_path, "a", encoding="utf-8")
        self.frames: list[dict] = []
        self.cond = asyncio.Condition()
        self.ws = None
        self.reader_task = None
        self.closed = False
        self.error = None
        self.drop_deliveries = drop_deliveries
        self.signing_key = signing_key
        self.send_count = 0

    def headers(self):
        return fixture_headers(self.token, self.did, self.signing_key)

    def raw_record(self, direction: str, frame, trace_id=None, note=None):
        rec = {
            "ts_utc": utc_now(), "ts_mono": round(time.monotonic(), 3),
            "role": self.role, "uid": self.uid, "did": self.did,
            "dir": direction, "frame": frame,
        }
        if trace_id:
            rec["trace_id"] = trace_id
        if note:
            rec["note"] = note
        self.raw_fh.write(json.dumps(rec, ensure_ascii=False) + "\n")
        self.raw_fh.flush()

    async def connect(self):
        self.ws = await connect_fixture_ws(
            self.ws_url, fixture_tls=self.fixture_tls,
            subprotocols=["imboy-json"], additional_headers=self.headers(),
            open_timeout=8, ping_interval=None, max_size=10 * 1024 * 1024,
        )
        self.reader_task = asyncio.create_task(self._reader())

    async def _reader(self):
        try:
            async for raw in self.ws:
                if isinstance(raw, bytes):
                    rec = {"raw_bytes": raw[:200].hex()}
                elif raw == "pong":
                    rec = {"raw": "pong"}
                else:
                    try:
                        rec = json.loads(raw)
                    except Exception:
                        rec = {"raw": str(raw)[:300]}
                if not isinstance(rec, dict):
                    rec = {"value": rec}
                if (self.drop_deliveries and "in_reply_to" not in rec
                        and rec.get("type") in ("C2C", "C2G", "S2C")
                        and not str(rec.get("type", "")).endswith("_SERVER_ACK")):
                    self.raw_record("recv_dropped_fault", rec)
                    continue
                self.raw_record("recv", rec)
                async with self.cond:
                    self.frames.append(rec)
                    self.cond.notify_all()
        except Exception as exc:
            self.error = f"{type(exc).__name__}:{exc}"
        finally:
            self.closed = True
            async with self.cond:
                self.cond.notify_all()

    def mark(self) -> int:
        return len(self.frames)

    async def send(self, frame, trace_id=None):
        if isinstance(frame, (dict, list)):
            payload = json.dumps(frame, ensure_ascii=False)
        else:
            payload = frame
        self.raw_record("send", frame, trace_id)
        self.send_count += 1
        await self.ws.send(payload)

    async def wait_for(self, pred, timeout: float, start: int | None = None):
        deadline = time.monotonic() + max(0.05, timeout)
        idx = len(self.frames) if start is None else start
        while True:
            async with self.cond:
                while idx < len(self.frames):
                    frame = self.frames[idx]
                    idx += 1
                    try:
                        if pred(frame):
                            return frame
                    except Exception:
                        pass
                if self.closed:
                    return None
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    return None
                try:
                    await asyncio.wait_for(self.cond.wait(), timeout=remaining)
                except asyncio.TimeoutError:
                    return None

    async def close(self):
        if self.ws is not None:
            try:
                await self.ws.close()
            except Exception:
                pass
        if self.reader_task is not None:
            self.reader_task.cancel()
            try:
                await self.reader_task
            except Exception:
                pass
        try:
            self.raw_fh.close()
        except Exception:
            pass


class RunCtx:
    def __init__(self, cfg, plan, ledger: Ledger, clients: dict, t_stop: float):
        self.cfg = cfg
        self.plan = plan
        self.ledger = ledger
        self.clients = clients
        self.t_stop = t_stop
        self.t_stop_epoch = time.time() + (t_stop - time.monotonic())
        self.recovery_shift = 0.0
        self.outage_shift = 0.0
        self.outage_confirmed = asyncio.Event()
        self.recovery_ready = asyncio.Event()
        self.recovery_ready_epoch = None
        self.violations: list[dict] = []
        self.deliveries: dict[tuple, dict] = {}
        self.unit_deadline = t_stop + max(float(pair[1]) for pair in plan["phase_offsets_s"].values()) + 30.0

    def add_violation(self, code: str, detail: str, **extra):
        rec = {"code": code, "detail": detail, **extra}
        self.violations.append(rec)
        self.ledger.emit("violation", code=code, detail=detail, **extra)

    def offset(self) -> float:
        return round(time.monotonic() - self.t_stop, 3)

    async def sleep_until(self, when: float, label: str = "schedule"):
        delay = when - time.monotonic()
        if delay > 0:
            await asyncio.sleep(delay)


def summarize_reply(frame) -> dict:
    if not isinstance(frame, dict):
        return {"raw": str(frame)[:200]}
    keys = ["type", "action", "status", "id", "in_reply_to", "conv_seq", "action_kind",
            "target_msg_id", "group_seq", "s2c_seq", "journal_event_id", "partition_key",
            "reason", "retryable", "code"]
    out = {k: frame.get(k) for k in keys if k in frame}
    if "payload" in frame and isinstance(frame["payload"], dict):
        out["payload_keys"] = sorted(frame["payload"].keys())
        if "reason" in frame["payload"]:
            out["payload_reason"] = frame["payload"]["reason"]
    return out


def is_accepted_reply(frame, kind: str, expected: dict) -> tuple[bool, str]:
    if not isinstance(frame, dict):
        return False, "no reply"
    if kind == "c2c_send":
        ok = (frame.get("type") == "C2C_SERVER_ACK" and frame.get("in_reply_to") == expected["msg_id"]
              and type(frame.get("conv_seq")) is int and frame.get("conv_seq") > 0)
        return ok, "C2C_SERVER_ACK" if ok else f"unexpected type={frame.get('type')} action={frame.get('action')}"
    if kind == "c2g_send":
        ok = (frame.get("type") == "C2G_SERVER_ACK" and frame.get("in_reply_to") == expected["msg_id"]
              and type(frame.get("conv_seq")) is int and frame.get("conv_seq") > 0)
        return ok, "C2G_SERVER_ACK" if ok else f"unexpected type={frame.get('type')} action={frame.get('action')}"
    if kind == "s2c_delete":
        eid = frame.get("journal_event_id")
        ok = (frame.get("type") == "S2C" and frame.get("action") == "C2C_DEL_EVERYONE"
              and frame.get("status") == "accepted" and frame.get("id") == expected["msg_id"]
              and str(frame.get("to")) == str(expected["to"])
              and frame.get("target_msg_id") == expected["original_msg_id"]
              and isinstance(eid, str) and re.fullmatch(r"s2cdel:[0-9A-F]{64}", eid or "")
              and frame.get("partition_key") == expected["partition_key"]
              and type(frame.get("s2c_seq")) is int and frame.get("s2c_seq") > 0)
        return ok, "S2C accepted" if ok else f"unexpected delete reply {summarize_reply(frame)}"
    if kind == "c2g_action":
        eid = frame.get("journal_event_id")
        ok = (frame.get("type") == "S2C" and frame.get("action") == "journal_action_accepted"
              and frame.get("status") == "accepted" and frame.get("id") == expected["msg_id"]
              and frame.get("action_kind") == expected["action_kind"]
              and frame.get("target_msg_id") == expected["original_msg_id"]
              and frame.get("partition_key") == expected["partition_key"]
              and isinstance(eid, str) and len(eid) > 0
              and type(frame.get("group_seq")) is int and frame.get("group_seq") > 0)
        return ok, f"journal_action_accepted({expected['action_kind']})" if ok else f"unexpected action reply {summarize_reply(frame)}"
    return False, "unknown kind"


def is_rejected_reply(frame) -> bool:
    if not isinstance(frame, dict):
        return False
    if frame.get("type") in ("C2C_SERVER_ACK", "C2G_SERVER_ACK"):
        return False
    if frame.get("type") == "S2C" and frame.get("status") == "accepted":
        return False
    if frame.get("type") in ("C2C", "C2G"):
        return False
    if frame.get("type") in ("S2C", "C2G_ERROR", "C2C_ERROR", "ERROR"):
        return True
    if frame.get("action") in ("service_unavailable", "permission_denied", "not_member",
                                "group_action_denied", "journal_action_rejected", "invalid_msgid"):
        return True
    return False


def is_confirm(frame, mid: str) -> bool:
    return (isinstance(frame, dict) and frame.get("type") == "CLIENT_ACK_CONFIRM"
            and frame.get("action") == "CLIENT_ACK_CONFIRM"
            and frame.get("id") == mid and frame.get("in_reply_to") == mid)


def is_ack_error(frame, mid: str) -> bool:
    return (isinstance(frame, dict) and (frame.get("type") == "CLIENT_ACK_ERROR"
            or frame.get("action") == "CLIENT_ACK_ERROR") and frame.get("id") == mid)


# --------------------------------------------------------------------------- #
# unit execution
# --------------------------------------------------------------------------- #
async def req_reply(client: WSClient, frame: dict, mid: str, timeout: float):
    mark = client.mark()
    await client.send(frame, trace_id=frame.get("trace_id"))
    reply = await client.wait_for(
        lambda f: (f.get("id") == mid or f.get("in_reply_to") == mid)
        and f.get("type") not in ("C2C", "C2G"),
        timeout, start=mark,
    )
    return reply, mark


async def wait_delivery(client: WSClient, mid: str, timeout: float, mark: int,
                        expect_from: str | None = None, expect_to: str | None = None,
                        expect_did: str | None = None):
    def pred(f):
        if f.get("id") != mid or f.get("type") not in ("C2C", "C2G"):
            return False
        if expect_from is not None and str(f.get("from")) != expect_from:
            return False
        if expect_to is not None and str(f.get("to")) != expect_to:
            return False
        if expect_did is not None and str(f.get("sender_did")) != expect_did:
            return False
        return True
    return await client.wait_for(pred, timeout, start=mark)


async def send_client_ack(client: WSClient, direction: str, mid: str, did: str, timeout: float, repeat=False):
    mark = client.mark()
    await client.send(f"CLIENT_ACK,{direction},{mid},{did}")
    conf = await client.wait_for(
        lambda f: is_confirm(f, mid) or is_ack_error(f, mid), timeout, start=mark)
    replay = None
    if repeat and conf is not None and is_confirm(conf, mid):
        mark2 = client.mark()
        await client.send(f"CLIENT_ACK,{direction},{mid},{did}")
        replay = await client.wait_for(
            lambda f: is_confirm(f, mid) or is_ack_error(f, mid), timeout, start=mark2)
    return conf, replay


async def exec_unit(ctx: RunCtx, unit: dict) -> dict:
    """Execute one planned unit; returns result record (also emitted to ledger)."""
    cfg, ledger, clients, gid = ctx.cfg, ctx.ledger, ctx.clients, ctx.plan["group_id"]
    fam, phase = unit["family"], unit["phase"]
    trace = unit["trace_id"]
    timeout = float(cfg.reply_timeout_s)
    result = {
        "unit_key": unit["unit_key"],
        "trace_id": trace,
        "family": fam,
        "phase": phase,
        "planned_offset_s": unit["planned_offset_s"],
        "expect": unit["expect"],
        "control_id": unit.get("control_id"),
        "plan_fingerprint": sha256_hex(canonical_json(unit)),
        "steps": [],
        "messages": [],
        "s2c_deletes": [],
        "actions": [],
        "device_acks": [],
        "c2g_device_acks": [],
        "replays": [],
        "outcome": "error",
        "sent_count": 0,
        "accepted": False,
        "rejected": False,
        "errors": [],
    }
    ledger.emit("unit_started", unit_key=unit["unit_key"], trace_id=trace, family=fam,
                phase=phase, offset_s=ctx.offset(), planned_offset_s=unit["planned_offset_s"])

    if cfg.fault and (cfg.fault.startswith("drop-family:") or cfg.fault.startswith("drop-family=")):
        drop = re.split("[:=]", cfg.fault, maxsplit=1)[1]
        if fam == drop:
            result["outcome"] = "skipped_fault"
            ledger.emit("unit_finished", **result)
            return result
    if cfg.fault in ("skip-sends", "skip_sends"):
        result["outcome"] = "not_sent"
        ledger.emit("unit_finished", **result)
        return result

    nsteps = len(unit.get("steps", []))
    try:
        if fam == "control" or unit.get("kind") in ("control_revoked_member_c2g", "control_non_author_delete"):
            await exec_control(ctx, unit, result, timeout)
            result["outcome"] = "accepted" if result["accepted"] else ("rejected" if result["rejected"] else "unknown")
            ledger.emit("unit_finished", **result)
            return result

        step_results = []
        for idx, step in enumerate(unit["steps"]):
            st = step["step"]
            if st == "c2c_send":
                sender = clients.get(unit.get("sender", "alice"))
                recipient = clients["bob"]
                mid = step["msg_id"]
                content = step["content"]
                bob_mark = recipient.mark()
                frame = {
                    "id": mid, "type": "C2C", "from": step["from"], "to": step["to"],
                    "msg_type": "text", "created_at": int(time.time() * 1000),
                    "payload": {"content": content},
                }
                reply, _ = await req_reply(sender, frame, mid, timeout)
                result["sent_count"] += 1
                ok, why = is_accepted_reply(reply, "c2c_send", {"msg_id": mid})
                conv_seq = reply.get("conv_seq") if isinstance(reply, dict) else None
                step_res = {"step": "c2c_send", "msg_id": mid, "outcome": "accepted" if ok else ("rejected" if is_rejected_reply(reply) else "unknown"),
                            "reason": why, "reply": summarize_reply(reply), "conv_seq": conv_seq}
                if ok:
                    result["accepted"] = True
                    result["messages"].append({"kind": "c2c", "msg_id": mid, "conv_seq": conv_seq,
                                               "from": step["from"], "to": step["to"], "content": content,
                                               "phase": phase, "trace_id": trace})
                    dkey = (unit["unit_key"], mid, "bob")
                    ctx.deliveries[dkey] = {"unit_key": unit["unit_key"], "msg_id": mid, "role": "bob",
                                            "did": recipient.did, "expected_at": time.monotonic(),
                                            "delivered": False, "trace_id": trace}
                    deliv = await wait_delivery(recipient, mid, timeout, bob_mark,
                                                expect_from=step["from"], expect_to=step["to"])
                    step_res["delivery"] = bool(deliv)
                    if deliv is not None:
                        ctx.deliveries[dkey]["delivered"] = True
                        ctx.deliveries[dkey]["delivered_at"] = time.monotonic()
                    if deliv is None:
                        result["errors"].append("delivery_missing")
                        ledger.emit("delivery_missing", trace_id=trace, family=fam, phase=phase,
                                    role="bob", did=recipient.did, msg_id=mid, offset_s=ctx.offset())
                    else:
                        step_res["delivered_conv_seq"] = deliv.get("conv_seq")
                        # recipient CLIENT_ACK (online device)
                        conf, _ = await send_client_ack(recipient, "C2C", mid, recipient.did, timeout)
                        step_res["client_ack_confirm"] = bool(conf and is_confirm(conf, mid))
                        if step_res["client_ack_confirm"]:
                            result["device_acks"].append({"msg_id": mid, "did": recipient.did, "confirmed": True})
                        else:
                            result["errors"].append("client_ack_missing")
                            ledger.emit("ack_missing", trace_id=trace, family=fam, phase=phase,
                                        role="bob", did=recipient.did, msg_id=mid, direction="C2C")
                elif is_rejected_reply(reply):
                    result["rejected"] = True
                if unit.get("duplicate_replay") and ok:
                    replay_frame = dict(frame)
                    mark = sender.mark()
                    await sender.send(replay_frame, trace_id=trace)
                    r2 = await sender.wait_for(
                        lambda f: (f.get("id") == mid or f.get("in_reply_to") == mid)
                        and f.get("type") not in ("C2C", "C2G"), timeout, start=mark)
                    same = (isinstance(r2, dict) and r2.get("type") == "C2C_SERVER_ACK"
                            and r2.get("in_reply_to") == mid and r2.get("conv_seq") == conv_seq)
                    result["replays"].append({"step": "c2c_send", "msg_id": mid, "consistent": same,
                                              "first_conv_seq": conv_seq,
                                              "replay_conv_seq": r2.get("conv_seq") if isinstance(r2, dict) else None,
                                              "replay": summarize_reply(r2)})
                    if not same:
                        result["errors"].append("duplicate_replay_inconsistent")
                step_results.append(step_res)

            elif st == "c2g_send":
                sender = clients["alice"]
                recipients = {"bob": clients["bob"], "carol": clients["carol"]}
                mids = {r: c.mark() for r, c in recipients.items()}
                mid = step["msg_id"]
                content = step["content"]
                frame = {
                    "id": mid, "type": "C2G", "from": step["from"], "to": str(step["to"]),
                    "msg_type": "text", "created_at": int(time.time() * 1000),
                    "payload": {"content": content},
                }
                reply, _ = await req_reply(sender, frame, mid, timeout)
                result["sent_count"] += 1
                ok, why = is_accepted_reply(reply, "c2g_send", {"msg_id": mid})
                conv_seq = reply.get("conv_seq") if isinstance(reply, dict) else None
                step_res = {"step": "c2g_send", "msg_id": mid,
                            "outcome": "accepted" if ok else ("rejected" if is_rejected_reply(reply) else "unknown"),
                            "reason": why, "reply": summarize_reply(reply), "conv_seq": conv_seq}
                if ok:
                    result["accepted"] = True
                    result["messages"].append({"kind": "c2g", "msg_id": mid, "conv_seq": conv_seq,
                                               "from": step["from"], "to": str(step["to"]), "content": content,
                                               "phase": phase, "trace_id": trace})
                    for rc, client in recipients.items():
                        dkey = (unit["unit_key"], mid, rc)
                        ctx.deliveries[dkey] = {"unit_key": unit["unit_key"], "msg_id": mid, "role": rc,
                                                "did": client.did, "expected_at": time.monotonic(),
                                                "delivered": False, "trace_id": trace}
                        deliv = await wait_delivery(client, mid, timeout, mids[rc],
                                                    expect_from=step["from"], expect_to=str(step["to"]))
                        step_res[f"delivery_{rc}"] = bool(deliv)
                        if deliv is not None:
                            ctx.deliveries[dkey]["delivered"] = True
                            ctx.deliveries[dkey]["delivered_at"] = time.monotonic()
                        if deliv is None:
                            result["errors"].append(f"delivery_missing:{rc}")
                            ledger.emit("delivery_missing", trace_id=trace, family=fam, phase=phase,
                                        role=rc, did=client.did, msg_id=mid, offset_s=ctx.offset())
                        else:
                            ev = deliv.get("journal_event_id")
                            conf, _ = await send_client_ack(client, "C2G", mid, client.did, timeout)
                            step_res[f"client_ack_confirm_{rc}"] = bool(conf and is_confirm(conf, mid))
                            if conf and is_confirm(conf, mid):
                                result["c2g_device_acks"].append({"msg_id": mid, "user": rc, "did": client.did,
                                                                  "journal_event_id": ev, "confirmed": True})
                            else:
                                result["errors"].append(f"client_ack_missing:{rc}")
                elif is_rejected_reply(reply):
                    result["rejected"] = True
                if unit.get("duplicate_replay") and ok:
                    mark = sender.mark()
                    await sender.send(dict(frame), trace_id=trace)
                    r2 = await sender.wait_for(
                        lambda f: (f.get("id") == mid or f.get("in_reply_to") == mid)
                        and f.get("type") not in ("C2C", "C2G"), timeout, start=mark)
                    same = (isinstance(r2, dict) and r2.get("type") == "C2G_SERVER_ACK"
                            and r2.get("in_reply_to") == mid and r2.get("conv_seq") == conv_seq)
                    result["replays"].append({"step": "c2g_send", "msg_id": mid, "consistent": same,
                                              "first_conv_seq": conv_seq,
                                              "replay_conv_seq": r2.get("conv_seq") if isinstance(r2, dict) else None})
                    if not same:
                        result["errors"].append("duplicate_replay_inconsistent")
                step_results.append(step_res)

            elif st == "s2c_delete":
                sender = clients["alice"]
                mid = step["msg_id"]
                low, high = sorted((int(BODY_UID["alice"]), int(BODY_UID["bob"])))
                partition = f"s2cdel:c2c:{low}:{high}"
                frame = {
                    "id": mid, "type": "S2C", "action": "C2C_DEL_EVERYONE",
                    "from": step["from"], "to": step["to"],
                    "created_at": int(time.time() * 1000),
                    "payload": {"old_msg_id": step["old_msg_id"]},
                }
                reply, _ = await req_reply(sender, frame, mid, timeout)
                result["sent_count"] += 1
                expected = {"msg_id": mid, "to": step["to"], "original_msg_id": step["old_msg_id"],
                            "partition_key": partition}
                ok, why = is_accepted_reply(reply, "s2c_delete", expected)
                step_res = {"step": "s2c_delete", "msg_id": mid, "target_msg_id": step["old_msg_id"],
                            "outcome": "accepted" if ok else ("rejected" if is_rejected_reply(reply) else "unknown"),
                            "reason": why, "reply": summarize_reply(reply)}
                if ok:
                    result["accepted"] = True
                    receipt = {
                        "operation_id": mid, "target_msg_id": step["old_msg_id"],
                        "event_id": reply.get("journal_event_id"),
                        "partition_key": reply.get("partition_key"),
                        "s2c_seq": reply.get("s2c_seq"),
                        "to": str(reply.get("to")),
                    }
                    result["s2c_deletes"].append(receipt)
                elif is_rejected_reply(reply):
                    result["rejected"] = True
                if unit.get("duplicate_replay") and ok:
                    mark = sender.mark()
                    await sender.send(dict(frame), trace_id=trace)
                    r2 = await sender.wait_for(
                        lambda f: (f.get("id") == mid or f.get("in_reply_to") == mid)
                        and f.get("type") not in ("C2C", "C2G"), timeout, start=mark)
                    same = (isinstance(r2, dict) and r2.get("journal_event_id") == reply.get("journal_event_id")
                            and r2.get("partition_key") == reply.get("partition_key")
                            and r2.get("s2c_seq") == reply.get("s2c_seq"))
                    result["replays"].append({"step": "s2c_delete", "msg_id": mid, "consistent": same,
                                              "replay": summarize_reply(r2)})
                    if not same:
                        result["errors"].append("duplicate_replay_inconsistent")
                step_results.append(step_res)

            elif st == "c2g_action":
                actor = clients["bob"] if step["from"] == str(BODY_UID["bob"]) else clients["alice"]
                mid = step["msg_id"]
                action = step["action"]
                kind_map = {"journal_message_read": "read", "journal_message_revoke": "revoke",
                            "journal_message_edit": "edit"}
                expected = {"msg_id": mid, "action_kind": kind_map[action],
                            "original_msg_id": step["original_msg_id"],
                            "partition_key": f"c2gact:{gid}"}
                payload = {"original_msg_id": step["original_msg_id"]}
                if "msg_ids" in step:
                    payload["msg_ids"] = step["msg_ids"]
                if "content" in step:
                    payload["content"] = step["content"]
                frame = {
                    "id": mid, "type": "C2G", "action": action,
                    "from": step["from"], "to": step["to"], "msg_type": "text",
                    "created_at": int(time.time() * 1000), "payload": payload,
                }
                reply, _ = await req_reply(actor, frame, mid, timeout)
                result["sent_count"] += 1
                ok, why = is_accepted_reply(reply, "c2g_action", expected)
                step_res = {"step": "c2g_action", "msg_id": mid, "action": action,
                            "target_msg_id": step["original_msg_id"],
                            "outcome": "accepted" if ok else ("rejected" if is_rejected_reply(reply) else "unknown"),
                            "reason": why, "reply": summarize_reply(reply)}
                if ok:
                    result["accepted"] = True
                    cap = {
                        "operation_id": mid, "action_kind": kind_map[action],
                        "target_msg_id": step["original_msg_id"],
                        "event_id": reply.get("journal_event_id"),
                        "partition_key": reply.get("partition_key"),
                        "group_seq": reply.get("group_seq"),
                    }
                    if action == "journal_message_revoke":
                        cap["read_from"] = step["from"]
                    result["actions"].append(cap)
                elif is_rejected_reply(reply):
                    result["rejected"] = True
                if unit.get("duplicate_replay") and ok:
                    mark = actor.mark()
                    await actor.send(dict(frame), trace_id=trace)
                    r2 = await actor.wait_for(
                        lambda f: (f.get("id") == mid or f.get("in_reply_to") == mid)
                        and f.get("type") not in ("C2C", "C2G"), timeout, start=mark)
                    same = (isinstance(r2, dict) and r2.get("journal_event_id") == reply.get("journal_event_id")
                            and r2.get("group_seq") == reply.get("group_seq"))
                    result["replays"].append({"step": "c2g_action", "msg_id": mid, "consistent": same,
                                              "replay": summarize_reply(r2)})
                    if not same:
                        result["errors"].append("duplicate_replay_inconsistent")
                step_results.append(step_res)

            elif st == "device_ack":
                recipient = clients["bob"]
                mid = step["msg_id"]
                did = step["did"]
                mark = recipient.mark()
                await recipient.send(f"CLIENT_ACK,C2C,{mid},{did}", trace_id=trace)
                conf = await recipient.wait_for(
                    lambda f: is_confirm(f, mid) or is_ack_error(f, mid), timeout, start=mark)
                ok = bool(conf and is_confirm(conf, mid))
                step_res = {"step": "device_ack", "msg_id": mid, "did": did,
                            "outcome": "accepted" if ok else "unknown",
                            "confirm": summarize_reply(conf) if conf else None}
                if ok:
                    result["accepted"] = True
                    result["device_acks"].append({"msg_id": mid, "did": did, "confirmed": True})
                else:
                    result["errors"].append("device_ack_not_confirmed")
                # replay same ACK once
                mark2 = recipient.mark()
                await recipient.send(f"CLIENT_ACK,C2C,{mid},{did}", trace_id=trace)
                conf2 = await recipient.wait_for(
                    lambda f: is_confirm(f, mid) or is_ack_error(f, mid), timeout, start=mark2)
                same2 = bool(conf2 and is_confirm(conf2, mid))
                result["replays"].append({"step": "device_ack", "msg_id": mid, "consistent": same2,
                                          "replay": summarize_reply(conf2) if conf2 else None})
                if ok and not same2:
                    result["errors"].append("duplicate_replay_inconsistent")
                step_results.append(step_res)
            else:
                result["errors"].append(f"unknown_step:{st}")
                step_results.append({"step": st, "outcome": "error"})
        result["step_results"] = step_results
        if result["errors"]:
            result["outcome"] = "accepted_partial" if result["accepted"] else "error"
        else:
            result["outcome"] = "accepted" if result["accepted"] else ("rejected" if result["rejected"] else "unknown")
    except Exception as exc:
        result["errors"].append(f"exception:{type(exc).__name__}:{exc}")
        result["outcome"] = "error"

    ledger.emit("unit_finished", **result)
    return result


async def exec_control(ctx: RunCtx, unit: dict, result: dict, timeout: float):
    cfg, ledger, clients = ctx.cfg, ctx.ledger, ctx.clients
    kind = unit["kind"]
    trace = unit["trace_id"]
    if kind == "control_revoked_member_c2g":
        dave = clients.get("dave")
        if dave is None:
            result["errors"].append("role_missing:dave")
            result["outcome"] = "error"
            return
        mid = unit["msg_id"]
        frame = {
            "id": mid, "type": "C2G", "from": str(unit["sender_uid"]), "to": str(unit["recipient_uid"]),
            "msg_type": "text", "created_at": int(time.time() * 1000),
            "payload": {"content": unit["content"]},
        }
        reply, _ = await req_reply(dave, frame, mid, timeout)
        result["sent_count"] += 1
        if reply is None:
            result["outcome"] = "unknown"
            result["errors"].append("no_reply_to_revoked_request")
        elif is_rejected_reply(reply):
            result["rejected"] = True
            result["step_results"] = [{"step": "control_revoked_member_c2g", "outcome": "rejected",
                                       "reply": summarize_reply(reply)}]
        elif isinstance(reply, dict) and reply.get("type") == "C2G_SERVER_ACK":
            result["accepted"] = True
            result["step_results"] = [{"step": "control_revoked_member_c2g", "outcome": "accepted",
                                       "reply": summarize_reply(reply)}]
            result["errors"].append("revoked_request_accepted")
            ctx.add_violation("revoked_request_unexpectedly_succeeded",
                              "revoked member C2G send was accepted", trace_id=trace)
        else:
            result["outcome"] = "unknown"
            result["step_results"] = [{"step": "control_revoked_member_c2g", "outcome": "unknown",
                                       "reply": summarize_reply(reply)}]
        ledger.emit("expected_reject_observed", trace_id=trace, control_id=kind,
                    rejected=result["rejected"], accepted=result["accepted"])
        return

    if kind == "control_non_author_delete":
        alice = clients.get("alice")
        bob = clients.get("bob")
        if alice is None or bob is None:
            result["errors"].append("role_missing:alice_or_bob")
            result["outcome"] = "error"
            return
        target = unit["target_msg_id"]
        content = unit["content"]
        # alice sends the target C2C message
        bob_mark = bob.mark()
        tf = {"id": target, "type": "C2C", "from": str(BODY_UID["alice"]), "to": str(BODY_UID["bob"]),
              "msg_type": "text", "created_at": int(time.time() * 1000),
              "payload": {"content": content}}
        treply, _ = await req_reply(alice, tf, target, timeout)
        result["sent_count"] += 1
        tok, _why = is_accepted_reply(treply, "c2c_send", {"msg_id": target})
        if not tok:
            result["outcome"] = "error"
            result["errors"].append("non_author_control_target_not_seeded")
            return
        if tok:
            result["messages"].append({"kind": "c2c", "msg_id": target, "conv_seq": treply.get("conv_seq"),
                                       "from": str(BODY_UID["alice"]), "to": str(BODY_UID["bob"]),
                                       "content": content, "phase": unit["phase"], "trace_id": trace})
            dkey = (unit["unit_key"], target, "bob")
            ctx.deliveries[dkey] = {"unit_key": unit["unit_key"], "msg_id": target, "role": "bob",
                                    "did": bob.did, "expected_at": time.monotonic(), "delivered": False,
                                    "trace_id": trace}
            ddel = await wait_delivery(bob, target, timeout, bob_mark,
                                       expect_from=str(BODY_UID["alice"]), expect_to=str(BODY_UID["bob"]))
            if ddel is not None:
                ctx.deliveries[dkey]["delivered"] = True
                ctx.deliveries[dkey]["delivered_at"] = time.monotonic()
        op = unit["operation_id"]
        frame = {
            "id": op, "type": "S2C", "action": "C2C_DEL_EVERYONE",
            "from": str(BODY_UID["bob"]), "to": str(BODY_UID["alice"]),
            "created_at": int(time.time() * 1000), "payload": {"old_msg_id": target},
        }
        reply, _ = await req_reply(bob, frame, op, timeout)
        result["sent_count"] += 1
        if reply is None:
            result["outcome"] = "unknown"
            result["errors"].append("no_reply_to_non_author_delete")
        elif is_rejected_reply(reply):
            result["rejected"] = True
            result["step_results"] = [{"step": "control_non_author_delete", "outcome": "rejected",
                                       "reply": summarize_reply(reply)}]
        elif isinstance(reply, dict) and reply.get("status") == "accepted":
            result["accepted"] = True
            result["step_results"] = [{"step": "control_non_author_delete", "outcome": "accepted",
                                       "reply": summarize_reply(reply)}]
            result["errors"].append("non_author_delete_accepted")
            ctx.add_violation("revoked_request_unexpectedly_succeeded",
                              "non-author C2C_DEL_EVERYONE was accepted", trace_id=trace)
        else:
            result["outcome"] = "unknown"
            result["step_results"] = [{"step": "control_non_author_delete", "outcome": "unknown",
                                       "reply": summarize_reply(reply)}]
        ledger.emit("expected_reject_observed", trace_id=trace, control_id=kind,
                    rejected=result["rejected"], accepted=result["accepted"])
        return

    result["errors"].append(f"unknown_control:{kind}")
    result["outcome"] = "error"


# --------------------------------------------------------------------------- #
# offline catch-up + API helpers
# --------------------------------------------------------------------------- #
def http_json(base: str, method: str, path: str, token: str, did: str, body=None, timeout=10, *,
              signing_key=None, fixture_tls=None):
    if fixture_tls is not None:
        secure_offline_path(method, path)
    conn = _http_connection(base, timeout, fixture_tls)
    try:
        if fixture_tls is not None:
            conn.connect()  # verify peer and IP identity before writing signed headers
            require_ip_san(conn.sock)
        headers = fixture_headers(token, did, signing_key)
        if body is not None:
            headers["content-type"] = "application/json"
            conn.request(method, path, body=json.dumps(body), headers=headers)
        else:
            conn.request(method, path, headers=headers)
        resp = conn.getresponse()
        if fixture_tls is not None:
            reject_redirect(resp)
        data = resp.read().decode("utf-8", "replace")
    except ssl.SSLError:
        raise TLSRefused("tls_peer_verification_or_protocol_failed") from None
    finally:
        conn.close()
    try:
        parsed = json.loads(data)
    except Exception:
        parsed = None
    return resp.status, parsed, data


def offline_catchup(cfg, plan: dict, ledger_records: list[dict], tokens: dict) -> dict:
    """Reconnect bob's second device logically via the offline REST pull and ACK."""
    bob2 = tokens["bob2"]
    base = cfg.http_base
    did = BOB_OFFLINE_DID
    key = fixture_signing_key(getattr(cfg, "sign_key_file", None))

    def request(method, uri, body=None):
        tls = getattr(cfg, "fixture_tls", None)
        try:
            options = {"fixture_tls": tls} if tls is not None else {}
            return http_json(base, method, uri, bob2["token"], did, body, signing_key=key, **options)
        except TLSRefused:
            return 0, {}, ""  # explicit failed request; never retry via HTTP


    expected_c2c = {}
    for rec in ledger_records:
        if rec.get("event") != "unit_finished":
            continue
        for m in rec.get("messages", []):
            if m.get("kind") == "c2c":
                expected_c2c[m["msg_id"]] = m
    expected_s2c = {}
    for rec in ledger_records:
        if rec.get("event") != "unit_finished":
            continue
        for d in rec.get("s2c_deletes", []):
            event_id = d.get("event_id")
            if event_id:
                nid = "s2c-" + sha256_hex(f"{event_id}|{BODY_UID['bob']}")[:32]
                expected_s2c[nid] = d
    result = {
        "expected_c2c": len(expected_c2c),
        "expected_s2c": len(expected_s2c),
        "missing_c2c": [],
        "duplicate_c2c": [],
        "missing_s2c": [],
        "duplicate_s2c": [],
        "c2c_ack_ok": False,
        "s2c_ack_ok": False,
        "c2c_repeat_ack_ok": False,
        "s2c_repeat_ack_ok": False,
        "drained_c2c": False,
        "drained_s2c": False,
        "error": None,
    }
    try:
        status, page, raw = request("GET", f"/api/v1/msg/offline?limit=200&did={did}&c2c_cursor=wal:start")
        if status != 200 or not isinstance(page, dict) or page.get("code") != 0:
            result["error"] = f"offline_get_failed status={status} code={page.get('code') if isinstance(page,dict) else None}"
            return result
        payload = page.get("payload", {})
        c2c_rows = list((payload.get("c2c") or {}).get("list", []))
        s2c_rows = list((payload.get("s2c") or {}).get("list", []))
        c2g_rows = list((payload.get("c2g") or {}).get("list", []))
        # Follow c2c pagination if the server reports more rows.
        c2c_sec = payload.get("c2c") or {}
        guard = 0
        while c2c_sec.get("has_more") and c2c_sec.get("next_cursor") and guard < 20:
            guard += 1
            cursor = urlquote(str(c2c_sec["next_cursor"]))
            st2, p2, _ = request("GET", f"/api/v1/msg/offline?limit=200&did={did}&c2c_cursor={cursor}")
            if st2 != 200 or not isinstance(p2, dict) or p2.get("code") != 0:
                break
            pl2 = p2.get("payload", {})
            c2c_rows.extend((pl2.get("c2c") or {}).get("list", []))
            c2c_sec = pl2.get("c2c") or {}
        # Follow c2g pagination (c2g_cursor); the first page may stop early.
        c2g_sec = payload.get("c2g") or {}
        guard = 0
        while c2g_sec.get("has_more") and guard < 20:
            nxt = c2g_sec.get("next_cursor")
            if not nxt or nxt in ("wal:0:0",):
                break
            guard += 1
            cursor = urlquote(str(nxt))
            st2, p2, _ = request("GET", f"/api/v1/msg/offline?limit=200&did={did}&c2g_cursor={cursor}")
            if st2 != 200 or not isinstance(p2, dict) or p2.get("code") != 0:
                break
            pl2 = p2.get("payload", {})
            c2g_rows.extend((pl2.get("c2g") or {}).get("list", []))
            c2g_sec = pl2.get("c2g") or {}

        c2c_ids = [r.get("id") for r in c2c_rows]
        for mid, exp in expected_c2c.items():
            rows = [r for r in c2c_rows if r.get("id") == mid]
            if len(rows) == 0:
                result["missing_c2c"].append(mid)
            elif len(rows) > 1:
                result["duplicate_c2c"].append(mid)
            else:
                row = rows[0]
                if (row.get("conv_seq") != exp.get("conv_seq")
                        or str(row.get("from")) != str(exp.get("from"))
                        or str(row.get("to")) != str(exp.get("to"))
                        or (row.get("payload") or {}).get("content") != exp.get("content")):
                    result["missing_c2c"].append(mid)
        dup_ids = [i for i in set(c2c_ids) if c2c_ids.count(i) > 1]
        result["duplicate_c2c"].extend(sorted(set(dup_ids) - set(result["duplicate_c2c"])))

        s2c_ids = [r.get("id") for r in s2c_rows]
        for nid, d in expected_s2c.items():
            rows = [r for r in s2c_rows if r.get("id") == nid]
            if len(rows) == 0:
                result["missing_s2c"].append(nid)
            elif len(rows) > 1:
                result["duplicate_s2c"].append(nid)
            else:
                row = rows[0]
                if (row.get("action") != "C2C_DEL_EVERYONE"
                        or (row.get("payload") or {}).get("old_msg_id") != d.get("target_msg_id")
                        or str(row.get("to")) != str(BODY_UID["bob"])):
                    result["missing_s2c"].append(nid)
        dup_s2c = [i for i in set(s2c_ids) if s2c_ids.count(i) > 1]
        result["duplicate_s2c"].extend(sorted(set(dup_s2c) - set(result["duplicate_s2c"])))

        c2g_ids = [r.get("id") for r in c2g_rows]
        expected_c2g = {}
        for rec in ledger_records:
            if rec.get("event") != "unit_finished":
                continue
            for m in rec.get("messages", []):
                if m.get("kind") == "c2g":
                    expected_c2g[m["msg_id"]] = m
        result["expected_c2g"] = len(expected_c2g)
        result["missing_c2g"] = [mid for mid in expected_c2g if mid not in c2g_ids]
        result["duplicate_c2g"] = sorted({i for i in c2g_ids if c2g_ids.count(i) > 1})

        # Product ACK contract caps each request at 200; a full window
        # has more C2C messages than a single batch. Confirm each batch and replay.
        for family, ids in (("c2c", c2c_ids), ("s2c", s2c_ids)):
            ack_ok = repeat_ok = True
            for offset in range(0, len(ids), 200):
                batch = ids[offset:offset + 200]
                payload = {"type": family, "msg_ids": batch, "did": did}
                replies = [request("POST", "/api/v1/msg/offline_ack", payload)
                           for _ in range(2)]
                ok, repeated = (
                    st == 200 and isinstance(ack, dict) and ack.get("code") == 0
                    and (ack.get("payload") or {}).get("processed_count") == len(batch)
                    for st, ack, _ in replies)
                ack_ok = ack_ok and ok
                repeat_ok = repeat_ok and repeated
            result[f"{family}_ack_ok"] = ack_ok
            result[f"{family}_repeat_ack_ok"] = repeat_ok

        st, page2, _ = request("GET", f"/api/v1/msg/offline?limit=200&did={did}&c2c_cursor=wal:start")
        if st == 200 and isinstance(page2, dict) and page2.get("code") == 0:
            rem_c2c = {r.get("id") for r in (page2["payload"].get("c2c") or {}).get("list", [])}
            rem_s2c = {r.get("id") for r in (page2["payload"].get("s2c") or {}).get("list", [])}
            result["drained_c2c"] = len(set(c2c_ids) & rem_c2c) == 0
            result["drained_s2c"] = len(set(s2c_ids) & rem_s2c) == 0
    except Exception as exc:
        result["error"] = f"{type(exc).__name__}:{exc}"
    return result


# --------------------------------------------------------------------------- #
# reconciliation
# --------------------------------------------------------------------------- #
def reconcile_postgres(cfg, plan: dict, ledger_records: list[dict], meta: dict,
                       wrong_checkpoint: bool = False) -> dict:
    """Reconcile accepted events against PG projection + Journal checkpoints."""
    pg = PG(cfg.pg_host, cfg.pg_port, cfg.pg_user, cfg.pg_db, cfg.pg_password_file)
    gid = str(plan["group_id"])
    finished = [r for r in ledger_records if r.get("event") == "unit_finished"]
    c2c_sends = {}
    c2g_sends = {}
    deletes = []
    actions = []
    device_acks = []
    c2g_device_acks = []
    for rec in finished:
        for m in rec.get("messages", []):
            if m.get("kind") == "c2c":
                c2c_sends[m["msg_id"]] = m
            elif m.get("kind") == "c2g":
                c2g_sends[m["msg_id"]] = m
        deletes.extend(rec.get("s2c_deletes", []))
        actions.extend(rec.get("actions", []))
        device_acks.extend(rec.get("device_acks", []))
        c2g_device_acks.extend(rec.get("c2g_device_acks", []))
    deleted_targets = {d["target_msg_id"] for d in deletes}
    revoked_targets = {a["target_msg_id"] for a in actions if a.get("action_kind") == "revoke"}
    rejected = {r["unit_key"] for r in finished if r.get("family") == "control" and r.get("rejected")}
    rejected_controls = [u for u in plan["units"] if u["unit_key"] in rejected]

    bias = int(cfg.wrong_checkpoint_bias) if wrong_checkpoint else 0
    timeout = float(cfg.projection_timeout_s)
    start = time.monotonic()
    pg_ready_mono = meta.get("pg_ready_mono")
    if cfg.profile == "long_default" and pg_ready_mono is not None:
        timeout = min(timeout, max(0.0, pg_ready_mono + PROJECTION_BUDGET_S - start))
    failures = []
    checks = []
    last_snapshot = {}
    conn = pg.connect()
    def pquery(sql, params=()):
        return conn.execute(sql, params).fetchall()

    def fail(code: str, detail: str):
        if not any(f["code"] == code and f["detail"] == detail for f in failures):
            failures.append({"code": code, "detail": detail})

    while True:
        failures = []
        checks = []
        c2c_counts = {}
        c2g_counts = {}
        # 1. C2C projection rows
        for mid, m in c2c_sends.items():
            rows = pquery(
                "SELECT msg_id, conv_seq, from_id, to_id, payload::text "
                "FROM public.msg_c2c WHERE msg_id=%s AND from_id=%s AND to_id=%s",
                (mid, int(m["from"]), int(m["to"])))
            c2c_counts[mid] = len(rows)
            if mid in deleted_targets:
                if len(rows) != 0:
                    if len(rows) > 1:
                        fail("duplicate_event_executed_twice", f"msg_c2c {mid} rows={len(rows)}")
                    else:
                        fail("message_missing", f"deleted target still present in msg_c2c: {mid}")
            else:
                if len(rows) == 0:
                    fail("message_missing", f"msg_c2c missing: {mid}")
                elif len(rows) > 1:
                    fail("duplicate_event_executed_twice", f"msg_c2c duplicate: {mid} rows={len(rows)}")
                else:
                    row = rows[0]
                    if row[1] != m["conv_seq"]:
                        fail("message_missing", f"msg_c2c conv_seq mismatch {mid}: {row[1]} != {m['conv_seq']}")
                    if m["content"] not in (row[4] or ""):
                        fail("message_missing", f"msg_c2c content mismatch {mid}")
        # 2. C2G projection rows
        for mid, m in c2g_sends.items():
            rows = pquery(
                "SELECT msg_id, payload::text FROM public.msg_c2g "
                "WHERE msg_id=%s AND from_id=%s AND to_id=%s",
                (mid, int(m["from"]), int(m["to"])))
            c2g_counts[mid] = len(rows)
            if len(rows) == 0:
                fail("message_missing", f"msg_c2g missing: {mid}")
            elif len(rows) > 1:
                fail("duplicate_event_executed_twice", f"msg_c2g duplicate: {mid}")
            else:
                payload_text = rows[0][1] or ""
                if mid in revoked_targets:
                    if '"message_revoke_ack"' not in payload_text and "message_revoke" not in payload_text:
                        fail("message_missing", f"revoked c2g target not projected as revoked: {mid}")
                else:
                    if m["content"] not in payload_text:
                        fail("message_missing", f"msg_c2g content mismatch {mid}")
        # 3. Rejected controls must have no recovery projection for the refused action.
        for unit in rejected_controls:
            if unit["kind"] == "control_revoked_member_c2g":
                blocked_id = unit["msg_id"]
                unexpected = pquery("SELECT 1 FROM public.msg_c2g WHERE msg_id=%s LIMIT 1", (blocked_id,))
            else:
                blocked_id = unit["target_msg_id"]
                unexpected = pquery(
                    "SELECT 1 FROM public.msg_s2c_delete_tombstone WHERE msg_id=%s LIMIT 1", (blocked_id,))
            if unexpected:
                fail("revoked_request_unexpectedly_succeeded", f"rejected operation projected: {unit['unit_key']}")
            checks.append({"type": "rejected_control", "unit_key": unit["unit_key"],
                           "projection_absent": not unexpected})
        # 4. S2C delete tombstones + checkpoints
        for d in deletes:
            rows = pquery(
                "SELECT event_id, conv_key, conv_seq, hidden_for_uid FROM public.msg_s2c_delete_tombstone "
                "WHERE msg_id=%s", (d["target_msg_id"],))
            if len(rows) == 0:
                fail("message_missing", f"tombstone missing for {d['target_msg_id']}")
            elif len(rows) > 1:
                fail("duplicate_event_executed_twice", f"tombstone duplicate for {d['target_msg_id']}")
            else:
                event_id, conv_key, conv_seq, hidden = rows[0]
                target = c2c_sends.get(d["target_msg_id"])
                if event_id != d["event_id"]:
                    fail("message_missing", f"tombstone event_id mismatch {d['target_msg_id']}")
                if hidden != 0:
                    fail("message_missing", f"tombstone hidden_for_uid mismatch {d['target_msg_id']}")
                if target and conv_seq != target["conv_seq"]:
                    fail("message_missing", f"tombstone conv_seq mismatch {d['target_msg_id']}")
            cp = pquery(
                "SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint "
                "WHERE partition_key=%s", (d["partition_key"],))
            if not cp or cp[0][0] < int(d["s2c_seq"]) + bias:
                fail("recovery_projection_not_caught_up",
                     f"s2cdel checkpoint {d['partition_key']} < {d['s2c_seq']} (cp={cp[0][0] if cp else None})")
            checks.append({"type": "s2c_delete", "target": d["target_msg_id"],
                           "event_id": d["event_id"], "s2c_seq": d["s2c_seq"], "checkpoint": cp[0][0] if cp else None})
        # 5. C2G action projection rows + checkpoints
        for a in actions:
            rows = pquery(
                "SELECT event_id, action_kind, partition_seq, request_id, target_event_id "
                "FROM public.c2g_action_journal WHERE event_id=%s", (a["event_id"],))
            if len(rows) == 0:
                rows = pquery(
                    "SELECT event_id, action_kind, partition_seq, request_id, target_event_id "
                    "FROM public.c2g_action_journal WHERE request_id=%s", (a["operation_id"],))
            if len(rows) == 0:
                fail("message_missing", f"c2g action projection missing: {a['event_id']}")
            elif len(rows) > 1:
                fail("duplicate_event_executed_twice", f"c2g action duplicate: {a['event_id']}")
            else:
                event_id, kind, seq, req_id, _target = rows[0]
                if event_id != a["event_id"] or kind != a["action_kind"] or seq != a["group_seq"]:
                    fail("message_missing", f"c2g action projection mismatch: {a['event_id']}")
            cp = pquery(
                "SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint "
                "WHERE partition_key=%s", (a["partition_key"],))
            if not cp or cp[0][0] < int(a["group_seq"]) + bias:
                fail("recovery_projection_not_caught_up",
                     f"c2gact checkpoint {a['partition_key']} < {a['group_seq']} (cp={cp[0][0] if cp else None})")
            checks.append({"type": "c2g_action", "operation": a["operation_id"], "event_id": a["event_id"],
                           "group_seq": a["group_seq"], "checkpoint": cp[0][0] if cp else None})
        # 6. C2C device ACK receipts
        seen_ack = set()
        for ack in device_acks:
            key = (ack["msg_id"], ack["did"])
            if key in seen_ack:
                continue
            seen_ack.add(key)
            rows = pquery(
                "SELECT count(*) FROM public.c2c_device_receipt "
                "WHERE user_id=%s AND convert_from(device_id,'UTF8')=%s "
                "AND convert_from(target_event_id,'UTF8') LIKE %s",
                (BODY_UID["bob"], ack["did"], f"%:{ack['msg_id']}"))
            count = rows[0][0]
            if count == 0:
                fail("message_missing", f"c2c device receipt missing: {ack['msg_id']}/{ack['did']}")
            elif count > 1:
                fail("duplicate_event_executed_twice", f"c2c device receipt duplicate: {ack['msg_id']}")
            checks.append({"type": "c2c_device_ack", "msg_id": ack["msg_id"], "did": ack["did"], "rows": count})
        # 6. C2G device ACK receipts
        for ack in c2g_device_acks:
            ev = ack.get("journal_event_id")
            if not ev:
                fail("message_missing", f"c2g device ack missing delivery journal_event_id: {ack['msg_id']}")
                continue
            rows = pquery(
                "SELECT count(*) FROM public.c2g_device_receipt "
                "WHERE group_id=%s AND user_id=%s AND device_id=%s AND target_event_id=%s",
                (int(gid), BODY_UID[ack["user"]], ack["did"], ev))
            count = rows[0][0]
            if count == 0:
                fail("message_missing", f"c2g device receipt missing: {ack['msg_id']}/{ack['did']}")
            elif count > 1:
                fail("duplicate_event_executed_twice", f"c2g device receipt duplicate: {ack['msg_id']}")
            checks.append({"type": "c2g_device_ack", "msg_id": ack["msg_id"], "user": ack["user"],
                           "did": ack["did"], "rows": count})
        # 7. Journal partitions vs PG checkpoints (catch-up proof)
        try:
            part_seq = probe_partitions(cfg)
            last_snapshot["journal_partitions"] = part_seq
        except Exception as exc:
            part_seq = {}
            fail("recovery_projection_not_caught_up", f"journal partition probe failed: {exc}")
        cp_rows = pquery("SELECT partition_key, last_partition_seq FROM public.msg_journal_projector_checkpoint")
        checkpoints = {r[0]: r[1] for r in cp_rows}
        last_snapshot["pg_checkpoints"] = checkpoints
        lag = []
        domain_prefixes = ("c2c:", "c2g:", "c2gctl:", "c2gact:", "c2gack:", "csack:",
                           "c2cack:", "s2cack:", "s2cnotice:", "fenced:", "devack:",
                           "s2cdel:", "c2cmut:", "act:")
        domain_parts = {k: v for k, v in part_seq.items() if k.startswith(domain_prefixes)}
        last_snapshot["journal_domain_partitions"] = domain_parts
        for partition, high_seq in sorted(domain_parts.items()):
            expected = int(high_seq) + bias
            got = checkpoints.get(partition)
            if got is None:
                if expected > 0:
                    lag.append({"partition": partition, "journal_high_seq": high_seq,
                                "pg_checkpoint": None, "expected_min": expected})
            elif got < expected:
                lag.append({"partition": partition, "journal_high_seq": high_seq,
                            "pg_checkpoint": got, "expected_min": expected})
        last_snapshot["lag"] = lag
        if lag:
            fail("recovery_projection_not_caught_up",
                 "journal partitions not caught up: " + ",".join(l["partition"] for l in lag))
        checks.append({"type": "projection_checkpoints", "partitions": len(domain_parts),
                       "ignored_non_domain": sorted(set(part_seq) - set(domain_parts)), "lag": lag})
        if not failures:
            break
        if time.monotonic() - start >= timeout:
            break
        time.sleep(1.0)

    readyz_epoch = meta.get("readyz_epoch")
    wall_s = round(time.time() - readyz_epoch, 3) if readyz_epoch and not failures else None
    try:
        conn.close()
    except Exception:
        pass
    out = {
        "ok": len(failures) == 0,
        "failures": failures,
        "checks": checks,
        "journal_partitions": last_snapshot.get("journal_partitions", {}),
        "journal_domain_partitions": last_snapshot.get("journal_domain_partitions", {}),
        "pg_checkpoints": last_snapshot.get("pg_checkpoints", {}),
        "checkpoint_lag": last_snapshot.get("lag", []),
        "wrong_checkpoint_bias": bias,
        "elapsed_poll_s": round(time.monotonic() - start, 3),
        "projection_catchup_wall_s": wall_s,
        "pg_ready_to_reconcile_s": time.monotonic() - pg_ready_mono
            if pg_ready_mono is not None and not failures else None,
        "timeout_s": timeout,
    }
    return out


# --------------------------------------------------------------------------- #
# acceptance evaluation (pure; unit tested)
# --------------------------------------------------------------------------- #
def evaluate_acceptance(plan: dict, ledger_records: list[dict], reconcile: dict | None,
                        meta: dict, pre_recovery: dict | None = None) -> dict:
    violations = []

    def add(code: str, detail: str, **extra):
        violations.append({"code": code, "detail": detail, **extra})

    # Sender/recipient start is a precondition: short-circuit with a clean receipt.
    missing_roles = list(meta.get("missing_roles", []) or [])
    if not missing_roles:
        started0 = set(meta.get("roles_started", []))
        if (meta.get("fault") or "").startswith("omit-sender:") or (meta.get("fault") or "").startswith("omit_sender"):
            missing_roles = [r for r in ROLES if r not in started0]
        else:
            missing_roles = [r for r in ROLES if r not in started0]
    if missing_roles:
        add("sender_or_recipient_not_started", f"roles not started: {missing_roles}")
        return {"verdict": "FAIL", "violations": violations, "counts": {},
                "planned_total": sum(1 for u in plan.get("units", []) if u.get("family") != "control"),
                "actual_sent_total": 0}

    units = plan.get("units", [])
    planned_by_fp: dict[tuple[str, str], int] = {}
    expected_accept: dict[tuple[str, str], int] = {}
    for u in units:
        if u.get("family") == "control":
            continue
        key = (u["family"], u["phase"])
        planned_by_fp[key] = planned_by_fp.get(key, 0) + 1
        if u.get("expect") == "accepted":
            expected_accept[key] = expected_accept.get(key, 0) + 1

    if not units:
        add("planned_sends_zero", "plan contains no units")
    for fam in FAMILIES:
        for phase in plan.get("phase_offsets_s", {}).keys():
            if planned_by_fp.get((fam, phase), 0) == 0:
                add("planned_sends_zero", f"planned sends zero for {fam}/{phase}", family=fam, phase=phase)

    finished = [r for r in ledger_records if r.get("event") == "unit_finished"]
    finished_by_key = {}
    duplicate_keys = []
    for r in finished:
        k = r.get("unit_key")
        if k in finished_by_key:
            duplicate_keys.append(k)
        finished_by_key[k] = r
    if duplicate_keys:
        add("duplicate_event_executed_twice", f"duplicate ledger unit_finished keys: {duplicate_keys[:5]}")

    planned_keys = {u["unit_key"] for u in units}
    actual_keys = set(finished_by_key.keys())
    missing_units = sorted(planned_keys - actual_keys)
    extra_units = sorted(actual_keys - planned_keys)
    if missing_units:
        add("controller_stopped_scheduling", f"planned units not executed: {missing_units[:8]}", count=len(missing_units))
    if extra_units:
        add("actual_input_differs_from_planned_matrix", f"unplanned units executed: {extra_units[:8]}")

    # actual input fingerprint check
    for u in units:
        rec = finished_by_key.get(u["unit_key"])
        if rec is None:
            continue
        fp = rec.get("plan_fingerprint")
        if fp != sha256_hex(canonical_json(u)):
            add("actual_input_differs_from_planned_matrix",
                f"unit fingerprint differs: {u['unit_key']}", unit_key=u["unit_key"])

    # counts + outcomes
    actual_sends: dict[tuple[str, str], int] = {}
    accepted: dict[tuple[str, str], int] = {}
    for u in units:
        if u.get("family") == "control":
            continue
        key = (u["family"], u["phase"])
        rec = finished_by_key.get(u["unit_key"])
        if rec is None:
            continue
        sent = int(rec.get("sent_count", 0) or 0)
        actual_sends[key] = actual_sends.get(key, 0) + sent
        if sent > 0 and (rec.get("outcome") == "accepted" or rec.get("accepted")):
            accepted[key] = accepted.get(key, 0) + 1
        if rec.get("outcome") == "accepted_partial":
            add("message_missing", f"partial unit outcome: {u['unit_key']} errors={rec.get('errors')}")
        if rec.get("errors"):
            for err in rec["errors"]:
                if err in ("delivery_missing", "client_ack_missing", "device_ack_not_confirmed") \
                        or err.startswith("delivery_missing:") or err.startswith("client_ack_missing:"):
                    add("message_missing", f"{err} at {u['unit_key']}", unit_key=u["unit_key"])
                if err == "duplicate_replay_inconsistent":
                    add("duplicate_event_executed_twice", f"replay inconsistent at {u['unit_key']}", unit_key=u["unit_key"])

    total_planned = sum(planned_by_fp.values())
    total_sent = sum(actual_sends.values())
    if total_planned > 0 and total_sent == 0:
        add("actual_sends_zero", "no actual sends executed")
    for (fam, phase), planned_n in sorted(planned_by_fp.items()):
        if actual_sends.get((fam, phase), 0) == 0:
            add("actual_sends_zero", f"family/phase actual sends zero: {fam}/{phase}", family=fam, phase=phase)
        exp_acc = expected_accept.get((fam, phase), 0)
        acc = accepted.get((fam, phase), 0)
        if acc < exp_acc:
            add("accepted_below_expected", f"{fam}/{phase} accepted {acc} < expected {exp_acc}",
                family=fam, phase=phase, accepted=acc, expected=exp_acc)
        # expected-continue rejected in outage phases
        if stage_is_outage(plan, phase):
            for u in units:
                if u.get("family") != fam or u.get("phase") != phase or u.get("expect") != "accepted":
                    continue
                rec = finished_by_key.get(u["unit_key"])
                if rec is None:
                    continue
                if rec.get("rejected") or rec.get("outcome") in ("rejected", "unknown", "error"):
                    add("expected_continue_rejected",
                        f"expected-continue rejected at {u['unit_key']}: outcome={rec.get('outcome')}",
                        unit_key=u["unit_key"], family=fam, phase=phase)

    # reject controls
    for u in units:
        if u.get("family") != "control":
            continue
        rec = finished_by_key.get(u["unit_key"])
        if rec is None:
            continue
        if rec.get("accepted") or rec.get("outcome") == "accepted":
            code = "revoked_request_unexpectedly_succeeded" if u.get("control_id") == "revoked_member_c2g_send" \
                else "revoked_request_unexpectedly_succeeded"
            add(code, f"rejected control accepted: {u['unit_key']}", unit_key=u["unit_key"])
        if (plan.get("profile") == "long_default" and (rec.get("rejected") is not True
                                                      or int(rec.get("sent_count", 0) or 0) == 0)):
            add("expected_continue_rejected", f"rejected control not proved: {u['unit_key']}")
        if rec.get("outcome") in ("unknown", "error") or rec.get("errors") and any(
                str(e).startswith("no_reply") for e in rec.get("errors", [])):
            add("expected_continue_rejected", f"reject control inconclusive: {u['unit_key']}",
                unit_key=u["unit_key"])

    # token/lease early expiry
    checks = meta.get("checks", {}) or {}
    if checks.get("token_expired_early"):
        add("token_or_lease_expired_early", str(checks["token_expired_early"]))
    if checks.get("lease_expired_early"):
        add("token_or_lease_expired_early", str(checks["lease_expired_early"]))
    if checks.get("controller_stopped"):
        add("controller_stopped_scheduling", str(checks["controller_stopped"]))
    if checks.get("preheat_ok") is False:
        add("expected_continue_rejected", "C2C peer lease preheat failed")
    if checks.get("pg_reachable_during_outage"):
        add("expected_continue_rejected", "PG remained reachable during declared outage")

    # pre-recovery missing detection (negative control expects this before restore)
    if pre_recovery:
        for pr in pre_recovery.get("missing_deliveries", []):
            add("message_missing", f"terminal receive missing before recovery: {pr}", pre_recovery=True)
        for pr in pre_recovery.get("violations", []):
            add(pr.get("code", "expected_continue_rejected"), pr.get("detail", "pre-recovery violation"))
    elif meta.get("pre_recovery_missing"):
        for pr in meta["pre_recovery_missing"]:
            add("message_missing", f"terminal receive missing before recovery: {pr}", pre_recovery=True)

    # offline catch-up
    offline = meta.get("offline_catchup") or {}
    if offline:
        if offline.get("error"):
            add("message_missing", f"offline catch-up error: {offline['error']}")
        for key in ("missing_c2c", "missing_s2c", "missing_c2g", "duplicate_c2c", "duplicate_s2c", "duplicate_c2g"):
            if offline.get(key):
                code = "duplicate_event_executed_twice" if key.startswith("duplicate") else "message_missing"
                add(code, f"offline {key}: {offline[key][:5]}")
        for key in ("c2c_ack_ok", "s2c_ack_ok", "c2c_repeat_ack_ok", "s2c_repeat_ack_ok",
                    "drained_c2c", "drained_s2c"):
            if offline.get(key) is False:
                add("message_missing", f"offline catch-up check failed: {key}")

    # reconciliation failures
    if reconcile is not None:
        for f in reconcile.get("failures", []):
            add(f["code"], f["detail"])
    else:
        add("recovery_projection_not_caught_up", "reconciliation not run")

    if plan.get("profile") == "long_default":
        for group, count in planned_by_fp.items():
            if count < MIN_UNITS_PER_PHASE:
                add("planned_sends_zero", f"insufficient formal matrix units for {group}: {count}")
        if plan.get("outage_seconds", 0) < MIN_OUTAGE_S:
            add("outage_below_minimum", "requested window is below 1800s")
        if not offline or any(offline.get(k) is not True for k in (
                "c2c_ack_ok", "s2c_ack_ok", "c2c_repeat_ack_ok", "s2c_repeat_ack_ok",
                "drained_c2c", "drained_s2c")):
            add("message_missing", "offline outcomes/ACK/drain evidence missing")
        for r in ledger_records:
            if r.get("event") == "violation":
                add(r.get("code", "outage_evidence_incomplete"), r.get("detail", "runtime violation"))
            if r.get("event") in ("baseline_heartbeat", "recovery_heartbeat") and r.get("pong") is not True:
                add("lease_evidence_incomplete", f"{r.get('event')} did not obtain pong")
        check_long_evidence(plan, ledger_records, reconcile, pre_recovery, ROLES, BODY_UID, add)
    elif plan.get("profile") == "short_rehearsal":
        interval = check_observation(ledger_records, add, minimum=plan["outage_seconds"], require_candidate=False)
        if interval and interval[2] - interval[0] > 120:
            add("outage_outside_rehearsal_budget", "short rehearsal exceeded 120s PG recovery window")
        if not pre_recovery or pre_recovery.get("pending_unit_count") != 0:
            add("outage_pending_units", "short rehearsal did not prove all pre-recovery work finished")

    # dedupe violations by (code, detail)
    dedup = {}
    for v in violations:
        dedup[(v["code"], v.get("detail"))] = v
    violations = list(dedup.values())
    verdict = "PASS" if not violations else "FAIL"
    counts = {}
    for key in sorted(planned_by_fp):
        counts[f"{key[0]}/{key[1]}"] = {
            "planned": planned_by_fp[key],
            "expected_accepted": expected_accept.get(key, 0),
            "actual_sent": actual_sends.get(key, 0),
            "accepted": accepted.get(key, 0),
        }
    return {"verdict": verdict, "violations": violations, "counts": counts,
            "planned_total": total_planned, "actual_sent_total": total_sent}


def baseline_failure(plan, ledger_records, preheat_ok):
    if preheat_ok is not True:
        return "bidirectional C2C peer lease preheat failed"
    heartbeats = {r.get("role"): r.get("pong") for r in ledger_records
                  if r.get("event") == "baseline_heartbeat"}
    if any(heartbeats.get(role) is not True for role in ROLES):
        return "one or more required baseline pongs were not observed"
    results = {r.get("unit_key"): r for r in ledger_records if r.get("event") == "unit_finished"}
    for unit in plan["units"]:
        if unit["phase"] != "baseline":
            continue
        observed = results.get(unit["unit_key"], {})
        outcome = "rejected" if unit["family"] == "control" else "accepted"
        if observed.get(outcome) is not True or not observed.get("sent_count") or observed.get("errors"):
            return f"baseline business outcome did not meet its contract: {unit['unit_key']}"
    return None


def stage_is_outage(plan: dict, phase: str) -> bool:
    for ph in plan.get("phase_offsets_s", {}):
        if ph == phase:
            return phase.startswith("outage_")
    return False


# --------------------------------------------------------------------------- #
# run orchestration
# --------------------------------------------------------------------------- #
def parse_fault(fault: str | None) -> dict:
    if not fault:
        return {}
    if "=" in fault:
        name, val = fault.split("=", 1)
    elif ":" in fault:
        name, val = fault.split(":", 1)
    else:
        name, val = fault, None
    return {name.replace("-", "_"): val}


def decode_token_claims(token: str) -> dict:
    try:
        payload = token.split(".")[1]
        return json.loads(base64.urlsafe_b64decode(payload + "=" * (-len(payload) % 4)))
    except Exception:
        return {}


async def heartbeat_loop(ctx: RunCtx, client: WSClient, interval: float, stop_event: asyncio.Event):
    while not stop_event.is_set():
        try:
            await asyncio.wait_for(stop_event.wait(), timeout=interval)
            return
        except asyncio.TimeoutError:
            pass
        if stop_event.is_set():
            return
        mark = client.mark()
        t0 = time.monotonic()
        try:
            await client.send("ping")
            f = await client.wait_for(lambda x: x.get("raw") == "pong", timeout=15.0, start=mark)
        except Exception as exc:
            ctx.ledger.emit("heartbeat_failed", role=client.role, did=client.did,
                            error=f"{type(exc).__name__}:{exc}", offset_s=ctx.offset())
            continue
        if f is None:
            ctx.ledger.emit("heartbeat_failed", role=client.role, did=client.did,
                            error="pong_timeout_or_closed", offset_s=ctx.offset())
        else:
            ctx.ledger.emit("heartbeat_ok", role=client.role, did=client.did,
                            latency_ms=round((time.monotonic() - t0) * 1000, 1),
                            offset_s=ctx.offset())


async def pre_recovery_scan(ctx: RunCtx) -> dict:
    """Inspect live expected deliveries before PG restore for terminal-receive gaps."""
    records = read_ledger(ctx.ledger.path)
    missing = []
    violations = []
    for r in records:
        if r.get("event") != "unit_finished":
            continue
        for err in r.get("errors", []) or []:
            if err == "delivery_missing" or err.startswith("delivery_missing:"):
                missing.append({"unit_key": r.get("unit_key"), "trace_id": r.get("trace_id"),
                                "error": err, "offset_s": ctx.offset()})
        if r.get("outcome") in ("rejected", "unknown", "error") and r.get("expect") == "accepted":
            violations.append({"code": "expected_continue_rejected",
                               "detail": f"unit {r.get('unit_key')} outcome={r.get('outcome')}"})
        if r.get("accepted") and r.get("expect") == "rejected":
            violations.append({"code": "revoked_request_unexpectedly_succeeded",
                               "detail": f"control {r.get('unit_key')} accepted"})
    now = time.monotonic()
    for key, d in list(ctx.deliveries.items()):
        if not d.get("delivered") and now - d.get("expected_at", now) >= 1.0:
            missing.append({"unit_key": d.get("unit_key"), "trace_id": d.get("trace_id"),
                            "msg_id": d.get("msg_id"), "role": d.get("role"), "did": d.get("did"),
                            "error": "expected_delivery_not_observed", "offset_s": ctx.offset()})
    cutoff = float(ctx.plan["outage_seconds"])
    planned = [u for u in ctx.plan["units"]
               if not phase_is_post_recovery(ctx.plan, u["phase"]) and u["planned_offset_s"] < cutoff]
    done = {r.get("unit_key") for r in records if r.get("event") == "unit_finished"}
    pending_units = [u["unit_key"] for u in planned if u["unit_key"] not in done]
    out = {"at_offset_s": ctx.offset(), "missing_deliveries": missing, "violations": violations,
           "pending_units": pending_units, "pending_unit_count": len(pending_units)}
    ctx.ledger.emit("pre_recovery_check", **out)
    return out


def phase_is_post_recovery(plan: dict, phase: str) -> bool:
    return phase in ("recovery_projection", "projection_catchup")


async def lease_probe_task(ctx: RunCtx, stage: str, meta: dict, pairs: list[tuple[str, str, str]]):
    """Run the node lease probe off the event loop; never blocks scheduling."""
    try:
        sessions = await asyncio.to_thread(probe_leases, ctx.cfg, pairs)
    except Exception as exc:
        ctx.ledger.emit("lease_probe_failed", stage=stage, error=f"{type(exc).__name__}:{exc}")
        return []
    ctx.ledger.emit("lease_snapshot", stage=stage, sessions=sessions)
    window_end_ms = int((ctx.t_stop_epoch + float(ctx.plan["outage_seconds"])) * 1000)
    early = []
    for sess in sessions:
        if not sess.get("present"):
            continue
        if sess.get("expires_at_ms") and sess["expires_at_ms"] <= window_end_ms:
            early.append({"role": sess.get("role"), "scope": "session",
                          "expires_at_ms": sess["expires_at_ms"], "window_end_ms": window_end_ms})
        for peer, pl in (sess.get("peer_leases") or {}).items():
            if pl.get("expires_at_ms") and pl["expires_at_ms"] <= window_end_ms:
                early.append({"role": sess.get("role"), "scope": f"peer:{peer}",
                              "expires_at_ms": pl["expires_at_ms"], "window_end_ms": window_end_ms})
    if early:
        meta.setdefault("checks", {})["lease_expired_early"] = early
        ctx.ledger.emit("violation", code="token_or_lease_expired_early",
                        detail=f"lease expires before window end at {stage}: {early[:3]}")
    return sessions


async def run_controller(cfg, plan: dict) -> int:
    run_dir = Path(cfg.run_dir)
    sidecar_dir = getattr(cfg, "rtc_production_sidecar", None)
    checked_early = prod_rendezvous_requested(cfg) or tls_requested(cfg)
    tls = safe_endpoints(cfg) if checked_early else None
    cfg.fixture_tls = tls
    tls_args = {"fixture_tls": tls} if tls is not None else {}
    transport = {"tls_transport": tls.receipt_field()} if tls is not None else {}
    run_dir.mkdir(mode=0o700 if sidecar_dir else 0o777, parents=True, exist_ok=True)
    if sidecar_dir:
        st = run_dir.lstat()
        if (not stat.S_ISDIR(st.st_mode) or st.st_uid != os.getuid()
                or st.st_mode & 0o077 or any(run_dir.iterdir())):
            raise ValueError("RTC production core evidence requires a fresh private directory")
    if (run_dir / "ledger.jsonl").exists() or (run_dir / "receipt.json").exists():
        raise RuntimeError("run evidence directory already used; choose a fresh run ID/directory")
    (run_dir / "raw").mkdir(parents=True, exist_ok=False)
    # plan file
    with (run_dir / "plan.json").open("x", encoding="utf-8") as f:
        json.dump(plan, f, ensure_ascii=False, indent=2)
    tokens = None if sidecar_dir else load_json(Path(cfg.tokens_file))
    ledger = Ledger(run_dir)
    if sidecar_dir:
        os.fchmod(ledger.fh.fileno(), 0o600)
    fault = parse_fault(cfg.fault)
    ledger.emit("run_start", run_id=plan["run_id"], profile=plan["profile"], fault=cfg.fault,
                matrix_id=plan["matrix_id"], planned_digest=plan["planned_digest"],
                planned_total=plan["planned_send_total"], group_id=plan["group_id"],
                outage_seconds=plan["outage_seconds"])

    # Validate plan failure condition (planned_sends_zero) before touching anything.
    if not plan.get("units"):
        ledger.emit("violation", code="planned_sends_zero", detail="empty plan")
        ledger.emit("run_finished", verdict="FAIL")
        ledger.close()
        return 2

    # A packaged early refusal must attest the same target without entering the outage schedule.
    long_run = plan["profile"] == "long_default"
    if not checked_early:
        safe_endpoints(cfg)
    pg = PG(cfg.pg_host, cfg.pg_port, cfg.pg_user, cfg.pg_db, cfg.pg_password_file)
    candidate = None
    key = fixture_signing_key(cfg.sign_key_file)
    manifest_path = getattr(cfg, "rtc_release_manifest", None)
    manifest_sha = getattr(cfg, "rtc_release_manifest_sha256", None)
    if long_run and (cfg.fault or not cfg.candidate_tar or not cfg.confirm_long_outage or not key):
        raise RuntimeError("formal outage requires a frozen archive, local signing key, confirmation, and no injected fault")
    pending = None
    if sidecar_dir or manifest_path or manifest_sha:
        if not (sidecar_dir and manifest_path and manifest_sha and key and cfg.candidate_tar
                and (cfg.fault is None or plan["profile"] == "negative_control")):
            raise RuntimeError("RTC production handoff requires owned signed archive and all binding arguments")
        sidecar_dir = Path(sidecar_dir)
        try:
            binding = rtc_release_binding(
                manifest_path, manifest_sha, cfg.candidate_sha256, plan["run_id"], plan["profile"],
                cfg.node, cfg.http_base, cfg.ws_url, cfg.pg_owner, cfg.pg_container_id, fault=cfg.fault, **tls_args)
            pending = rtc_read_pending(sidecar_dir, run_dir, binding)
        except OSError:
            raise ValueError("RTC manifest or waiting handoff is absent or inaccessible") from None
    if not fault.get("omit_sender") or cfg.candidate_tar:
        if pending:
            container_info, pg_sysid = find_pg_target(cfg, pg, long_run)
        if not await asyncio.to_thread(wait_http_readyz, cfg.http_base, cfg.node, 8.0, **tls_args):
            raise RuntimeError("candidate's local readyz node does not match the exact test node")
        if not pending:
            container_info, pg_sysid = find_pg_target(cfg, pg, long_run)
        probe_candidate_db(cfg, pg_sysid)
        candidate = bind_runtime_candidate(cfg)
        rtc_info = {}
        if pending:
            if candidate != pending["binding"]["candidate"]:
                raise RuntimeError("RTC production handoff differs from verified runtime BEAM/archive identity")
            source = pending["binding"]["source_head"]
            identity = pending["binding"].get("pair_identity")
            if identity:
                probe_candidate_pair(cfg, identity)
                rtc_info["live_pair_identity"] = identity
            else:
                probe_candidate_source_head(cfg, source)
            rtc_info.update(rtc_binding=pending, live_source_head=source)
        bound = ledger.emit("pg_target_bound", container=cfg.pg_container, owner=cfg.pg_owner,
                            container_id=container_info["Id"], pg_system_id=pg_sysid, pg_database=cfg.pg_db,
                            candidate=candidate, signed_client_requests=bool(key), **rtc_info)
        if pending:
            try:
                await rtc_wait_armed(sidecar_dir, pending, bound["seq"], bound["ts_mono"])
            except (OSError, ValueError):
                detail = "sidecar did not prove matched RTC baseline; PG was not touched"
                ledger.emit("violation", code="rtc_sidecar_not_armed", detail=detail)
                ledger.emit("run_finished", verdict="FAIL",
                            violations=[{"code": "rtc_sidecar_not_armed", "detail": detail}])
                ledger.close()
                return 2
            tokens = load_json(Path(cfg.tokens_file))

    roles_started = []
    missing_roles = []
    clients: dict[str, WSClient] = {}
    omit_role = fault.get("omit_sender")
    drop_role = fault.get("drop_recipient_frames")
    for role in ROLES:
        if omit_role == role:
            missing_roles.append(role)
            ledger.emit("role_skipped_fault", role=role, fault=cfg.fault)
            continue
        info = tokens.get(role)
        if not info:
            missing_roles.append(role)
            ledger.emit("role_missing_token", role=role)
            continue
        claims = decode_token_claims(info["token"])
        if str(claims.get("uid")) != str(info["uid"]) or claims.get("did") != info["did"]:
            missing_roles.append(role)
            ledger.emit("role_token_mismatch", role=role)
            continue
        raw_dir = run_dir / "raw"
        clients[role] = WSClient(role, info["uid"], info["did"], info["token"], cfg.ws_url,
                                 raw_dir, drop_deliveries=(drop_role == role), signing_key=key, **tls_args)
        try:
            await clients[role].connect()
            roles_started.append(role)
            ledger.emit("role_connected", role=role, uid=info["uid"], did=info["did"])
        except Exception as exc:
            missing_roles.append(role)
            ledger.emit("role_connect_failed", role=role, error=f"{type(exc).__name__}:{exc}")

    # token expiry check
    now = time.time()
    total_span = (float(plan["outage_seconds"]) + PROJECTION_BUDGET_S + 60 if long_run
                  else float(plan["outage_seconds"]) + 300)
    token_expired = []
    for role in roles_started:
        claims = decode_token_claims(tokens[role]["token"])
        exp = claims.get("exp")
        if not isinstance(exp, (int, float)) or exp <= now + total_span:
            token_expired.append({"role": role, "exp": exp, "now": now})
        ledger.emit("token_check", role=role, exp=exp, remaining_s=round(exp - now, 1) if exp else None)

    meta = {
        "run_id": plan["run_id"], "profile": plan["profile"], "fault": cfg.fault,
        "ws_url": cfg.ws_url, "http_base": cfg.http_base,
        "pg_host": cfg.pg_host, "pg_port": cfg.pg_port, "pg_user": cfg.pg_user, "pg_db": cfg.pg_db,
        "pg_password_file": cfg.pg_password_file,
        "pg_container": cfg.pg_container, "pg_container_id": cfg.pg_container_id,
        "node": cfg.node, "cookie_file": cfg.cookie_file, "epmd_port": cfg.epmd_port,
        "tokens_file": cfg.tokens_file, "group_id": plan["group_id"],
        "roles_started": roles_started, "missing_roles": missing_roles,
        "checks": {"token_expired_early": token_expired or None},
        "offline_device_did": BOB_OFFLINE_DID,
        "candidate": candidate,
        **transport,
    }
    if token_expired and not missing_roles:
        for c in clients.values():
            await c.close()
        ledger.emit("violation", code="token_or_lease_expired_early", detail="token preflight failed")
        ledger.close()
        return 2
    if missing_roles:
        ledger.emit("violation", code="sender_or_recipient_not_started",
                    detail=f"roles not started: {missing_roles}")
        meta["checks"]["controller_stopped"] = f"missing roles: {missing_roles}"
        meta["ended_epoch"] = time.time()
        (run_dir / "meta.json").write_text(json.dumps(meta, indent=2), encoding="utf-8")
        for c in clients.values():
            await c.close()
        records = read_ledger(ledger.path)
        ev = evaluate_acceptance(plan, records, None, meta, None)
        receipt = {
            "run_id": plan["run_id"], "profile": plan["profile"], "matrix_id": plan["matrix_id"],
            "planned_digest": plan["planned_digest"], "fault": cfg.fault,
            "verdict": "FAIL", "violations": ev["violations"], "counts": ev["counts"],
            "planned_total": ev["planned_total"], "actual_sent_total": ev["actual_sent_total"],
            **({"candidate": candidate} if candidate is not None else {}), **transport,
            "outage": {}, "offline_catchup": {}, "reconcile_ok": None,
            "projection_catchup_wall_s": None, "pre_recovery_missing": 0,
            "lease_check_1800s_continuity": "NOT_RUN", "raw_logs": {"ledger": str(ledger.path)},
            "finished_at_utc": utc_now(),
        }
        (run_dir / "receipt.json").write_text(json.dumps(receipt, ensure_ascii=False, indent=2), encoding="utf-8")
        ledger.emit("run_finished", verdict="FAIL", violations=ev["violations"])
        ledger.close()
        print(json.dumps({"run_id": plan["run_id"], "verdict": "FAIL",
                          "violations": [v["code"] for v in ev["violations"]],
                          "receipt": str(run_dir / "receipt.json")}, ensure_ascii=False))
        return 3

    # baseline start / t_stop
    baseline_start, baseline_end = plan["phase_offsets_s"]["baseline"]
    baseline_span = float(baseline_end) - float(baseline_start)
    start_mono = time.monotonic()
    t_stop = start_mono + baseline_span
    ctx = RunCtx(cfg, plan, ledger, clients, t_stop)
    ctx.phase_offsets = plan["phase_offsets_s"]
    ledger.emit("schedule_started", run_id=plan["run_id"], t0_utc=utc_now(),
                t_stop_epoch=ctx.t_stop_epoch)

    # Formal continuity requires both independently signed peer directions.
    if plan.get("preheat_c2c_leases", True) and "skip_sends" not in fault:
        results = []
        for from_role, to_role in (("alice", "bob"), ("bob", "alice")):
            preheat_id = "preheat-" + sha_short(plan["run_id"], from_role, to_role, length=24)
            frame = {"id": preheat_id, "type": "C2C", "from": str(BODY_UID[from_role]),
                     "to": str(BODY_UID[to_role]), "msg_type": "text", "action": "journal_c2c_lease",
                     "created_at": int(time.time() * 1000), "payload": {}}
            reply, _ = await req_reply(clients[from_role], frame, preheat_id, float(cfg.reply_timeout_s))
            ok = isinstance(reply, dict) and reply.get("type") == "C2C_SERVER_ACK"
            results.append(ok)
            ledger.emit("preheat_c2c_lease", from_role=from_role, to_role=to_role,
                        ok=ok, reply=summarize_reply(reply))
            if not ok:
                ctx.add_violation("expected_continue_rejected", f"C2C peer lease preheat failed: {from_role}")
        meta.setdefault("checks", {})["preheat_ok"] = all(results)

    # heartbeat tasks + unit tasks + outage driver start immediately so blocking
    # node probes can never delay baseline scheduling or the outage stop.
    stop_hb = asyncio.Event()
    hb_interval = float(plan.get("heartbeat_interval_s", 60))
    hb_tasks = [asyncio.create_task(heartbeat_loop(ctx, c, hb_interval, stop_hb)) for c in clients.values()]
    pairs = [(r, str(tokens[r]["uid"]), tokens[r]["did"]) for r in roles_started]
    baseline_lease = asyncio.create_task(lease_probe_task(ctx, "baseline_before_outage", meta, pairs))
    lease_tasks = [baseline_lease]

    # baseline heartbeat immediately after connect (lease renewal)
    async def baseline_heartbeats():
        for client in clients.values():
            mark = client.mark()
            try:
                await client.send("ping")
                pong = await client.wait_for(lambda x: x.get("raw") == "pong", timeout=10.0, start=mark)
                ledger.emit("baseline_heartbeat", role=client.role, did=client.did, pong=bool(pong),
                            offset_s=ctx.offset())
            except Exception as exc:
                ledger.emit("baseline_heartbeat_failed", role=client.role, error=str(exc))

    unit_tasks = []
    unit_results = []

    async def unit_wrapper(unit):
        if phase_is_post_recovery(plan, unit["phase"]):
            await ctx.recovery_ready.wait()
            due = ctx.t_stop + float(unit["planned_offset_s"]) + ctx.recovery_shift
        elif unit["phase"].startswith("outage_"):
            await ctx.outage_confirmed.wait()
            due = ctx.t_stop + ctx.outage_shift + float(unit["planned_offset_s"])
        else:
            due = ctx.t_stop + float(unit["planned_offset_s"])
        if "skip_sends" in fault:
            due = min(due, time.monotonic() + 0.05)
        await ctx.sleep_until(due)
        rec = await exec_unit(ctx, unit)
        unit_results.append(rec)
        return rec

    for u in plan["units"]:
        # baseline units run immediately relative to start; all tasks created up front.
        unit_tasks.append(asyncio.create_task(unit_wrapper(u)))
    asyncio.create_task(baseline_heartbeats())

    # outage driver
    pre_recovery_info = {"missing_deliveries": [], "violations": [], "missing_units": []}
    outage_meta = {}

    async def docker_action(*args):
        return await asyncio.to_thread(
            subprocess.run, ["docker", *args], check=True,
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=30)

    async def stopped_uninterrupted(stage):
        info = await asyncio.to_thread(docker_inspect, container_info["Id"])
        old_state, state = container_info["State"], info["State"]
        if (state.get("Running") is not False or state.get("Status") != "exited"
                or old_state.get("StartedAt") != state.get("StartedAt")
                or container_info.get("RestartCount") != info.get("RestartCount")):
            raise RuntimeError("fixture restarted, paused, or was replaced during outage")
        ledger.emit(stage, container_id=info["Id"], started_at=state["StartedAt"],
                    finished_at=state["FinishedAt"], restart_count=info["RestartCount"])

    async def sample_down():
        status = await asyncio.to_thread(pg.ping_status)
        ledger.emit("pg_sample", pg_status=status, reachable=status != "NO_RESPONSE", offset_s=ctx.offset())
        if status != "NO_RESPONSE":
            raise RuntimeError("PG answered or a down probe was inconclusive")

    async def hold_outage(down_mono):
        deadline = down_mono + float(plan["outage_seconds"]) + 0.025
        start = asyncio.create_task(lease_probe_task(ctx, "outage_start", meta, pairs))
        lease_tasks.append(start)
        mid = boundary = None
        while True:
            await sample_down()
            now = time.monotonic()
            if long_run and now >= down_mono + 900 and mid is None:
                mid = asyncio.create_task(lease_probe_task(ctx, "outage_mid", meta, pairs))
                lease_tasks.append(mid)
            if long_run and now >= deadline - 12 and boundary is None:
                boundary = asyncio.create_task(lease_probe_task(
                    ctx, "outage_boundary_before_restore", meta, pairs))
                lease_tasks.append(boundary)
            if now >= deadline and (boundary is None or boundary.done() or now >= deadline + 4):
                break
            await asyncio.sleep(1)

    async def outage_driver():
        nonlocal outage_meta, pre_recovery_info
        await ctx.sleep_until(ctx.t_stop)
        cid = container_info["Id"]
        current = await asyncio.to_thread(docker_inspect, cid)
        pg_container_identity(current, cfg.pg_container_id, cfg.pg_host, cfg.pg_port, cfg.pg_owner)
        if current["State"]["StartedAt"] != container_info["State"]["StartedAt"]:
            raise RuntimeError("fixture restarted after target preflight")
        if await asyncio.to_thread(pg.system_identity) != pg_sysid:
            raise RuntimeError("PG identity changed before stop")
        if plan["profile"] != "negative_control":
            problem = baseline_failure(plan, read_ledger(ledger.path), meta["checks"].get("preheat_ok"))
            if problem:
                raise RuntimeError(f"PG stop refused: {problem}")
        if long_run:
            if not baseline_lease.done():
                raise RuntimeError("synthetic baseline lease probe did not finish before stop")
            initial = baseline_lease.result()
            if sorted(x.get("role") for x in initial) != sorted(ROLES):
                raise RuntimeError("required baseline leases missing; refusing to stop PG")
            required_end = (time.time() + MIN_OUTAGE_S + 30) * 1000
            for session in initial:
                role = session["role"]
                if session.get("lease_ok") is not True or session.get("expires_at_ms", 0) <= required_end:
                    raise RuntimeError(f"baseline lease does not cover the formal window: {role}")
                if role in ("alice", "bob"):
                    other = BODY_UID["bob" if role == "alice" else "alice"]
                    peer = (session.get("peer_leases") or {}).get(other, {})
                    if peer.get("expires_at_ms", 0) <= required_end:
                        raise RuntimeError(f"baseline C2C peer lease does not cover the formal window: {role}")
        outage_meta["stop_command_epoch"] = time.time()
        ledger.emit("pg_stop_command_started", container=cfg.pg_container,
                    container_id=cid, offset_s=ctx.offset())
        stop = asyncio.create_task(docker_action("stop", "--time", "3", cid))
        try:
            await asyncio.shield(stop)
            await stopped_uninterrupted("pg_stopped_before_sampling")
            down_ping = await asyncio.to_thread(pg.ping_status)
            if down_ping != "NO_RESPONSE":
                raise RuntimeError("PG did not stay down on the bound endpoint after container stop")
            down_mono = time.monotonic()
            outage_meta["pg_down_detected_epoch"] = time.time()
            outage_meta["pg_down_offset_s"] = ctx.offset()
            ledger.emit("pg_down_detected", offset_s=ctx.offset(), pg_status=down_ping,
                        epoch=outage_meta["pg_down_detected_epoch"])
            ctx.outage_shift = down_mono - ctx.t_stop
            ctx.outage_confirmed.set()
            await hold_outage(down_mono)
            await stopped_uninterrupted("pg_stopped_after_sampling")
            pre_recovery_info = await pre_recovery_scan(ctx)
            if not long_run:
                lease_tasks.append(asyncio.create_task(lease_probe_task(
                    ctx, "outage_boundary_before_restore", meta, pairs)))
            await sample_down()
        finally:
            # The command can time out after actually stopping the container.
            # Wait for that command, then restore this exact ID before returning.
            await asyncio.gather(stop, return_exceptions=True)
            if not (await asyncio.to_thread(docker_inspect, cid))["State"]["Running"]:
                outage_meta["restore_command_epoch"] = time.time()
                outage_meta["restore_command_mono"] = time.monotonic()
                ledger.emit("pg_restart_command_started", container=cfg.pg_container, container_id=cid,
                            offset_s=ctx.offset(), epoch=outage_meta["restore_command_epoch"])
                await docker_action("start", cid)
        deadline = time.monotonic() + 90
        while not await asyncio.to_thread(pg.ready):
            if time.monotonic() >= deadline:
                raise RuntimeError("PG did not become SQL-ready after restore")
            await asyncio.sleep(0.1)
        ready_mono = time.monotonic()
        if await asyncio.to_thread(pg.system_identity) != pg_sysid:
            raise RuntimeError("PG cluster identity differs after recovery")
        outage_meta["pg_ready_epoch"] = time.time()
        outage_meta["pg_ready_offset_s"] = ctx.offset()
        outage_meta["confirmed_unavailability_s"] = round(
            outage_meta["restore_command_mono"] - down_mono, 3)
        outage_meta["outage_measured_seconds"] = round(ready_mono - down_mono, 3)
        ledger.emit("pg_ready", offset_s=ctx.offset(), epoch=outage_meta["pg_ready_epoch"],
                    pg_system_id=pg_sysid, observed_mono=ready_mono,
                    outage_measured_seconds=outage_meta["outage_measured_seconds"])
        meta["pg_ready_mono"] = ready_mono
        meta["pg_ready_epoch"] = outage_meta["pg_ready_epoch"]
        ready_ok = await asyncio.to_thread(wait_http_readyz, cfg.http_base, cfg.node, 90.0, **tls_args)
        outage_meta["readyz_epoch"] = time.time()
        outage_meta["readyz_offset_s"] = ctx.offset()
        meta["readyz_epoch"] = outage_meta["readyz_epoch"]
        ledger.emit("node_readyz", ok=ready_ok, offset_s=ctx.offset(), **transport)
        if not ready_ok:
            raise RuntimeError("candidate /readyz did not recover after PG restore")
        await asyncio.to_thread(probe_candidate_db, cfg, pg_sysid)
        rec_phase_start = float(plan["phase_offsets_s"]["recovery_projection"][0])
        planned_recovery_at = ctx.t_stop + ctx.outage_shift + rec_phase_start
        ctx.recovery_shift = max(ctx.outage_shift, time.monotonic() - planned_recovery_at + ctx.outage_shift)
        ledger.emit("recovery_schedule_shift", shift_s=round(ctx.recovery_shift, 3),
                    readyz_offset_s=ctx.offset())
        for client in clients.values():
            mark = client.mark()
            t0 = time.monotonic()
            try:
                await client.send("ping")
                pong = await client.wait_for(lambda x: x.get("raw") == "pong", timeout=20.0, start=mark)
                ledger.emit("recovery_heartbeat", role=client.role, did=client.did,
                            pong=bool(pong), latency_ms=round((time.monotonic() - t0) * 1000, 1))
            except Exception as exc:
                ledger.emit("recovery_heartbeat_failed", role=client.role, error=str(exc))
        lease_tasks.append(asyncio.create_task(lease_probe_task(ctx, "recovery_after_readyz", meta, pairs)))
        ctx.recovery_ready_epoch = time.time()
        ctx.recovery_ready.set()

    outage_task = asyncio.create_task(outage_driver())

    # Fail promptly on an outage-driver preflight/error; do not wait for
    # downstream units whose readiness events can no longer arrive.
    units = asyncio.gather(*unit_tasks, return_exceptions=True)
    deadline = ctx.unit_deadline + (90 if long_run else 15)
    try:
        await asyncio.wait_for(asyncio.shield(outage_task), timeout=max(1.0, deadline - time.monotonic()))
        await asyncio.wait_for(units, timeout=max(1.0, deadline - time.monotonic()))
    except Exception as exc:
        ledger.emit("outage_driver_error", error=f"{type(exc).__name__}:{exc}")
        meta["checks"]["controller_stopped"] = f"outage driver/scheduling failure: {exc}"
        outage_task.cancel()
        units.cancel()
        await asyncio.gather(outage_task, units, return_exceptions=True)
    except asyncio.CancelledError:
        outage_task.cancel()
        units.cancel()
        await asyncio.gather(outage_task, units, return_exceptions=True)
        raise

    stop_hb.set()
    for t in hb_tasks:
        t.cancel()
    await asyncio.gather(*hb_tasks, return_exceptions=True)

    # Recovery: offline device catch-up + PG reconciliation (skip if controller aborted before outage)
    offline_result = {}
    reconcile_result = None
    if outage_meta and "pg_ready_epoch" in outage_meta:
        wrong_cp = "wrong_checkpoint" in fault
        ledger.emit("reconcile_started", wrong_checkpoint=wrong_cp)
        reconcile_result = await asyncio.to_thread(
            reconcile_postgres, cfg, plan, read_ledger(ledger.path), meta, wrong_cp)
        (run_dir / "reconcile.json").write_text(json.dumps(reconcile_result, indent=2), encoding="utf-8")
        ledger.emit("reconcile_finished", ok=reconcile_result["ok"],
                    failures=reconcile_result["failures"],
                    projection_catchup_wall_s=reconcile_result.get("projection_catchup_wall_s"))
        ledger.emit("offline_catchup_started")
        offline_result = await asyncio.to_thread(offline_catchup, cfg, plan, read_ledger(ledger.path), tokens)
        ledger.emit("offline_catchup", **offline_result)
        meta["offline_catchup"] = offline_result
        # final lease snapshot
        try:
            final_leases = await asyncio.to_thread(probe_leases, cfg, pairs)
            ledger.emit("lease_snapshot", stage="final_after_reconcile", sessions=final_leases)
        except Exception as exc:
            ledger.emit("lease_probe_failed", stage="final_after_reconcile", error=str(exc))
    for lt in lease_tasks:
        if not lt.done():
            try:
                await asyncio.wait_for(lt, timeout=15)
            except Exception:
                lt.cancel()

    # close clients
    for c in clients.values():
        await c.close()

    # final meta + evaluation
    meta["outage"] = outage_meta
    meta["pre_recovery"] = pre_recovery_info
    meta["reconcile_ok"] = reconcile_result.get("ok") if reconcile_result else None
    meta["ended_epoch"] = time.time()
    (run_dir / "meta.json").write_text(json.dumps(meta, indent=2, ensure_ascii=False), encoding="utf-8")
    records = read_ledger(ledger.path)
    evaluation = evaluate_acceptance(plan, records, reconcile_result, meta, pre_recovery_info)
    receipt = {
        "run_id": plan["run_id"],
        "profile": plan["profile"],
        "matrix_id": plan["matrix_id"],
        "planned_digest": plan["planned_digest"],
        "fault": cfg.fault,
        "verdict": evaluation["verdict"],
        "violations": evaluation["violations"],
        "counts": evaluation["counts"],
        "planned_total": evaluation["planned_total"],
        "actual_sent_total": evaluation["actual_sent_total"],
        "outage": outage_meta,
        "offline_catchup": offline_result,
        "reconcile_ok": reconcile_result.get("ok") if reconcile_result else None,
        "projection_catchup_wall_s": reconcile_result.get("projection_catchup_wall_s") if reconcile_result else None,
        "pre_recovery_missing": len(pre_recovery_info.get("missing_deliveries", [])),
        "lease_check_1800s_continuity": "NOT_RUN" if not long_run
            else ("VERIFIED" if evaluation["verdict"] == "PASS" else "NOT_VERIFIED"),
        "candidate": candidate,
        **transport,
        "pg_ready_to_reconcile_s": reconcile_result.get("pg_ready_to_reconcile_s")
            if reconcile_result else None,
        "raw_logs": {
            "ledger": str(ledger.path),
            "frames_dir": str(run_dir / "raw"),
            "plan": str(run_dir / "plan.json"),
            "meta": str(run_dir / "meta.json"),
            "reconcile": str(run_dir / "reconcile.json"),
        },
        "finished_at_utc": utc_now(),
    }
    (run_dir / "receipt.json").write_text(json.dumps(receipt, ensure_ascii=False, indent=2), encoding="utf-8")
    ledger.emit("run_finished", verdict=evaluation["verdict"], violations=evaluation["violations"],
                planned_total=evaluation["planned_total"], actual_sent_total=evaluation["actual_sent_total"])
    ledger.close()
    print(json.dumps({
        "run_id": plan["run_id"], "verdict": evaluation["verdict"],
        "violations": [v["code"] for v in evaluation["violations"]],
        "planned_total": evaluation["planned_total"],
        "actual_sent_total": evaluation["actual_sent_total"],
        "outage_measured_seconds": outage_meta.get("outage_measured_seconds"),
        "projection_catchup_wall_s": receipt["projection_catchup_wall_s"],
        "receipt": str(run_dir / "receipt.json"),
    }, ensure_ascii=False))
    return 0 if evaluation["verdict"] == "PASS" else 1


# --------------------------------------------------------------------------- #
# CLI
# --------------------------------------------------------------------------- #
def make_cfg(args):
    return argparse.Namespace(
        matrix=args.matrix, profile=args.profile, run_id=args.run_id,
        group_id=str(args.group_id), run_dir=args.run_dir,
        ws_url=args.ws_url, http_base=args.http_base,
        node=args.node, cookie_file=args.cookie_file, epmd_port=args.epmd_port,
        pg_host=args.pg_host, pg_port=args.pg_port, pg_user=args.pg_user, pg_db=args.pg_db,
        pg_password_file=args.pg_password_file,
        pg_container=args.pg_container, pg_container_id=args.pg_container_id,
        pg_owner=args.pg_owner, candidate_tar=args.candidate_tar, candidate_sha256=args.candidate_sha256,
        confirm_long_outage=getattr(args, "confirm_long_outage", False),
        rtc_production_sidecar=getattr(args, "rtc_production_sidecar", None),
        rtc_release_manifest=getattr(args, "rtc_release_manifest", None),
        rtc_release_manifest_sha256=getattr(args, "rtc_release_manifest_sha256", None),
        loopback_tls_ca=getattr(args, "loopback_tls_ca", None),
        loopback_tls_ca_sha256=getattr(args, "loopback_tls_ca_sha256", None),
        tokens_file=args.tokens_file, fault=args.fault, sign_key_file=args.sign_key_file,
        reply_timeout_s=args.reply_timeout_s, projection_timeout_s=args.projection_timeout_s,
        wrong_checkpoint_bias=args.wrong_checkpoint_bias,
    )


def build_parser():
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest="cmd", required=True)
    common = argparse.ArgumentParser(add_help=False)
    common.add_argument("--matrix", default=str(DEFAULT_MATRIX))
    common.add_argument("--profile", default="short_rehearsal")
    common.add_argument("--run-id", default=None)
    common.add_argument("--group-id", default=os.environ.get("PG30V52_GROUP_ID", "900500000001"))
    common.add_argument("--ws-url", default="ws://127.0.0.1:26825/api/v1/ws")
    common.add_argument("--http-base", default="http://127.0.0.1:26825")
    common.add_argument("--node", default=os.environ.get("PG30V52_NODE", "a5reky@127.0.0.1"))
    common.add_argument("--cookie-file", default="/private/tmp/pg30v52-a5/acc/cookie")
    common.add_argument("--epmd-port", type=int, default=27525)
    common.add_argument("--pg-host", default="127.0.0.1")
    common.add_argument("--pg-port", type=int, default=25825)
    common.add_argument("--pg-user", default="imboy_user")
    common.add_argument("--pg-db", default="imboy_v1")
    common.add_argument("--pg-password-file", default="/private/tmp/pg30v52-a5/acc/pg.pw")
    common.add_argument("--pg-container", default="pg30v52-a5-pg18")
    common.add_argument("--pg-container-id", default=None)
    common.add_argument("--pg-owner", default=None, help="explicit org.imboy.pg30.owner label")
    common.add_argument("--candidate-tar", default=None)
    common.add_argument("--candidate-sha256", default=None)
    common.add_argument("--tokens-file", default="/private/tmp/pg30v52-a5/acc/session.json")
    common.add_argument("--sign-key-file", help="private native signing key for this synthetic fixture")
    common.add_argument("--fault", default=None)
    common.add_argument("--reply-timeout-s", type=float, default=8.0)
    common.add_argument("--projection-timeout-s", type=float)
    common.add_argument("--wrong-checkpoint-bias", type=int, default=100000)

    pp = sub.add_parser("plan", parents=[common])
    pp.add_argument("--run-dir", default="/private/tmp/pg30v52-a5/evidence/plan")
    pp.add_argument("--counts", default=None, help="JSON object override for counts_per_family_per_phase")
    pp.add_argument("--out", default=None)

    pr = sub.add_parser("run", parents=[common])
    pr.add_argument("--run-dir", required=True)
    pr.add_argument("--confirm-long-outage", action="store_true",
                    help="confirm interruption of this exact synthetic PG cluster")
    pr.add_argument("--rtc-production-sidecar", type=Path,
                    help="optional private sibling RTC gate for an exact prod-shaped lab release")
    pr.add_argument("--rtc-release-manifest", type=Path, help="reviewed T6 packaged-candidate manifest")
    pr.add_argument("--rtc-release-manifest-sha256", help="reviewed SHA-256 of the T6 manifest")
    pr.add_argument("--loopback-tls-ca", type=Path, help="dedicated reviewed local CA PEM (exact prod-lab RTC only)")
    pr.add_argument("--loopback-tls-ca-sha256", help="operator-reviewed SHA-256 of that CA PEM")

    pc = sub.add_parser("reconcile", parents=[common])
    pc.add_argument("--run-dir", required=True)
    pc.add_argument("--wrong-checkpoint", action="store_true")
    return p


def cmd_plan(args):
    matrix = load_json(Path(args.matrix))
    run_id = args.run_id or f"pg30v52-{args.profile}-{datetime.now(timezone.utc).strftime('%Y%m%dT%H%M%SZ')}"
    counts = json.loads(args.counts) if args.counts else None
    plan = build_plan(matrix, args.profile, run_id, args.group_id, args.run_dir, counts)
    out = Path(args.out) if args.out else Path(args.run_dir) / "plan.json"
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(plan, ensure_ascii=False, indent=2), encoding="utf-8")
    print(json.dumps({
        "out": str(out), "run_id": run_id, "profile": args.profile,
        "units": len(plan["units"]), "planned_send_total": plan["planned_send_total"],
        "counts": plan["counts_per_family_per_phase"],
        "planned_digest": plan["planned_digest"],
    }, ensure_ascii=False))
    return 0


def cmd_reconcile(args):
    cfg = make_cfg(args)
    safe_endpoints(cfg)
    if cfg.pg_host != "127.0.0.1" or cfg.pg_port in RESERVED_PORTS:
        raise RuntimeError("refusing to reconcile against a non-fixture PG endpoint")
    run_dir = Path(args.run_dir)
    plan = load_json(run_dir / "plan.json")
    meta = load_json(run_dir / "meta.json")
    if meta.get("tls_transport") is not None:
        raise TLSRefused("tls_run_uses_its_original_bound_reconciliation")
    records = read_ledger(run_dir / "ledger.jsonl")
    result = reconcile_postgres(cfg, plan, records, meta, bool(args.wrong_checkpoint))
    out = run_dir / "reconcile-rerun.json"
    with out.open("x", encoding="utf-8") as f:
        json.dump(result, f, indent=2)
    print(json.dumps({"ok": result["ok"], "failures": result["failures"],
                      "projection_catchup_wall_s": result.get("projection_catchup_wall_s"),
                      "out": str(out)}, ensure_ascii=False))
    return 0 if result["ok"] else 1


def validate_run_plan(plan, fault):
    profile = plan["profile"]
    if profile == "long_default":
        counts = plan["counts_per_family_per_phase"]
        if (plan["outage_seconds"] != MIN_OUTAGE_S or set(counts) != set(FAMILIES)
                or any(type(n) is not int or n < MIN_UNITS_PER_PHASE for n in counts.values())):
            raise ValueError("formal window requires 1800s and at least 20 units per family per phase")
    elif profile == "short_rehearsal":
        if not 90 <= plan["outage_seconds"] <= 120 or fault:
            raise ValueError("short rehearsal must be 90–120s and cannot inject failures")
    elif profile == "negative_control":
        if not 0 < plan["outage_seconds"] <= 60 or not fault:
            raise ValueError("negative-control profile requires injected failures and at most 60s")
    else:
        raise ValueError("unknown outage run profile")
    shipped = load_json(DEFAULT_MATRIX)
    phases = {phase["id"] for phase in shipped["phases"]}
    if set(plan["phase_offsets_s"]) != phases:
        raise ValueError("outage plan must cover all canonical phase IDs")
    units = plan["units"]
    if len(units) != len({unit["unit_key"] for unit in units}):
        raise ValueError("duplicate unit identity in outage input")
    if profile == "long_default" and any(plan[k] != shipped["profiles"][profile][k] for k in (
            "phase_offsets_s", "lease_check", "heartbeat_interval_s")):
        raise ValueError("formal window must use canonical time/lease/heartbeat controls")


def guarded_run(cfg, plan):
    cid = cfg.pg_container_id or ""
    if not re.fullmatch(r"[0-9a-f]{64}", cid):
        raise ValueError("supply an independently verified full PG container ID; names are not authority")
    # Do not unlink a lock inode while another process can still hold it.
    path = Path(tempfile.gettempdir()) / f"imboy-pg30-{cid}.lock"
    fd = os.open(path, os.O_RDWR | os.O_CREAT | os.O_NOFOLLOW, 0o600)
    try:
        try:
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError as exc:
            raise RuntimeError("another PG30 runner owns this immutable local fixture") from exc
        return asyncio.run(run_controller(cfg, plan))
    finally:
        os.close(fd)


def main(argv=None):
    parser = build_parser()
    args = parser.parse_args(argv)
    if args.projection_timeout_s is None:
        args.projection_timeout_s = PROJECTION_BUDGET_S if args.profile == "long_default" else 90.0
    cfg = make_cfg(args)
    if args.cmd == "plan":
        return cmd_plan(args)
    if args.cmd == "reconcile":
        try:
            return cmd_reconcile(args)
        except TLSRefused as exc:
            print(f"PG30_RECONCILE_REFUSED: {exc}", file=sys.stderr)
            return 2
    if args.cmd == "run":
        if not args.run_id:
            args.run_id = f"pg30v52-{args.profile}-{datetime.now(timezone.utc).strftime('%Y%m%dT%H%M%SZ')}"
        cfg.run_id = args.run_id
        matrix = load_json(Path(args.matrix))
        plan = build_plan(matrix, args.profile, args.run_id, args.group_id, args.run_dir)
        try:
            validate_run_plan(plan, cfg.fault)
            if not cfg.projection_timeout_s > 0:
                parser.error("--projection-timeout-s must be positive")
            return guarded_run(cfg, plan)
        except (RuntimeError, ValueError) as exc:
            print(f"PG30_RUN_REFUSED: {exc}", file=sys.stderr)
            return 2
    return 2


if __name__ == "__main__":
    sys.exit(main())
