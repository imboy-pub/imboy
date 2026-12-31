#!/usr/bin/env python3
"""Non-stop dual-slot blue-green rehearsal for PG30 on a native Ubuntu 24.04 x86_64 runner.

Invoked only by its dedicated GitHub Actions workflow against a disposable owned fixture.
PostgreSQL is never stopped or restarted. The independent Journal node is started once
before both app slots and never restarted during cutover, switchback or drain. App slots
run with journal_transport=remote and never open the Journal data directory or start
imboy_journal / ra locally. This module never runs the 95s short window, the stock
negative controls or the 1800s formal window.
"""

import argparse
import asyncio
import concurrent.futures
import hashlib
import json
import os
import pwd
import re
import secrets
import shutil
import socket
import ssl
import subprocess
import sys
import tempfile
import time
import traceback
import urllib.error
import urllib.request
from urllib.parse import urlsplit
from contextlib import ExitStack
from pathlib import Path
from types import SimpleNamespace

_HERE = Path(__file__).resolve().parent
for _candidate in (_HERE, _HERE.parents[2] / "test/acceptance/delivery/pg30v52"):
    if _candidate.is_dir() and str(_candidate) not in sys.path:
        sys.path.insert(0, str(_candidate))

import prepare_v53 as prep  # noqa: E402
import ci_wip398 as ci  # noqa: E402
import migration_expectation  # noqa: E402
import live_v53 as live  # noqa: E402

try:  # Runner PYTHONPATH or sibling fixture path; resolved from --repo in main as well.
    import pg30v52_controller as controller  # noqa: E402
except ImportError:  # pragma: no cover - offline pure-function tests do not need WS runtime
    controller = None

BLUE_SHA = "940ee56d20882ab1be960268a6bf72e44635eb73"
BLUE_TREE = "1c66c6b6812c46375798e9deef175422544f75fd"
BLUE_NODE = "prod_940ee56d2@127.0.0.1"
GREEN_SHA = "7d0fe85048a24b5a7e15c1c00a8d6b94799aa2d9"
GREEN_TREE = "8529c4d62f4bcb8f73dc1903e2742da46c95d6f8"
GREEN_NODE = "prod_7d0fe8504@127.0.0.1"
JOURNAL_SHA = "0227e190929ac032f775ee416661b846ae1cec7c"
MACHINE_VERSION = 63 if ci.paired() else 65
MACHINE_MODULE = "imboy_journal_decision_machine" if ci.paired() else "imboy_journal_wal_machine"
JOURNAL_NODE = "imboyjournal@127.0.0.1"
STAGE = "PG30_NATIVE_X64_DUALSLOT_REHEARSAL"

ROUNDS = 2
CATCHUP_BUDGET_S = 600.0
RETRY_POLL_TIMEOUT_S = 60.0
SAMPLE_INTERVAL_S = 0.25
SAMPLE_DURATION_S = 6.5
REPLY_TIMEOUT_S = 30.0

EXIT_PASS = 0
EXIT_FAIL = 2
EXIT_HOLD = 3

FIXTURE_REL = "test/acceptance/delivery/pg30v52"
MID_RE = re.compile(r"[A-Za-z0-9._-]{1,40}")
HEX40_RE = re.compile(r"[0-9a-f]{40}")
NODE_RE = re.compile(r"[A-Za-z0-9_]{1,64}@127\.0\.0\.1")
UNIT_RE = re.compile(r"pg30-[0-9a-f]{16}\.service")
SAFE_PATH_RE = re.compile(r"/[A-Za-z0-9_./-]+")
ATOM_BARE_RE = re.compile(r"[a-z][a-zA-Z0-9_]*")
ATOM_QUOTED_RE = re.compile(r"[A-Za-z0-9_@.:-]{1,250}")
RECEIPT_KEY_RE = re.compile(r"(?:[a-z][a-z0-9_]{0,63}|0|[1-5][0-9]{2})")
CONTRACT_KEY_RE = re.compile(r"[a-z0-9_]{1,64}")

PHASES = frozenset({
    "preflight", "fixture_attest", "garage_start", "journal_start", "slot_start",
    "readiness", "tokens_mint", "nginx_start", "hold_after_ready",
    "inflight_persistent", "single_owner_overlap",
    "round_cutover", "round_drain", "round_switchback", "round_business",
    "negative_controls", "final_witness", "receipt", "complete",
})

CHECKPOINT_TABLE = "public.msg_journal_projector_checkpoint"
AUDIT_TABLE = "public.pg30_dsl_ckpt_audit"
AUDIT_FUNCTION = "public.pg30_dsl_ckpt_audit_fn"
AUDIT_TRIGGER = "pg30_dsl_ckpt_audit_trg"
PROJECTOR_CONSUMER = "postgres-projector-v1"
OVERLAP_BURST_MSGS = 4

VERDICT_KINDS = frozenset({
    ("PASS", "DUALSLOT_PASS"), ("FAIL", "READINESS_FAIL"),
    ("FAIL", "STAGE_FAIL"), ("HOLD", "HOLD"),
})

PORT_NAMES = (
    "epmd", "dist_blue", "dist_green", "dist_journal", "http_blue", "http_green",
    "http_nginx", "j_tls", "s3", "garage_rpc", "garage_admin",
)

SHARED_SECRET_SIZES = {
    "JWT_SECRET": 32, "POSTGRE_AES_KEY": 16, "ADM_COOKIE_SECRET": 32,
    "SOLIDIFIED_KEY": 16, "SOLIDIFIED_KEY_IV": 8, "PASSWORD_SALT": 24,
}


class HoldPrecondition(Exception):
    """Explicit admission HOLD precondition; never translated into PASS."""


class Atom(str):
    """Explicit Erlang atom marker for erlang_term (plain str stays an Erlang string)."""


# ---------------------------------------------------------------------------
# Pure helpers (offline unit-testable, no side effects)
# ---------------------------------------------------------------------------

def _atom_text(name):
    prep.require(isinstance(name, str) and name, "empty atom name")
    if ATOM_BARE_RE.fullmatch(name):
        return name
    prep.require(bool(ATOM_QUOTED_RE.fullmatch(name)) and "'" not in name and "\\" not in name,
                 "atom name outside safe bounded charset")
    return "'" + name + "'"


def erlang_term(value):
    """Deterministically serialize Python primitives/containers to safe Erlang syntax.

    Atom(str) -> Erlang atom, str -> double-quoted Erlang string list,
    bytes -> binary, bool -> true/false, None -> undefined, tuple -> tuple,
    list -> list, dict -> map with sorted serialized keys.
    """
    if isinstance(value, Atom):
        return _atom_text(str(value))
    if value is True:
        return "true"
    if value is False:
        return "false"
    if value is None:
        return "undefined"
    if isinstance(value, int):
        return str(value)
    if isinstance(value, bytes):
        if value and all(32 <= b <= 126 and b not in (34, 92) for b in value):
            return '<<"' + value.decode("ascii") + '">>'
        if not value:
            return "<<>>"
        return "<<" + ",".join(str(b) for b in value) + ">>"
    if isinstance(value, str):
        out = []
        for ch in value:
            code = ord(ch)
            if ch == "\\":
                out.append("\\\\")
            elif ch == '"':
                out.append('\\"')
            elif ch == "\n":
                out.append("\\n")
            elif ch == "\r":
                out.append("\\r")
            elif ch == "\t":
                out.append("\\t")
            elif 32 <= code <= 126:
                out.append(ch)
            else:
                out.append("\\x{%x}" % code)
        return '"' + "".join(out) + '"'
    if isinstance(value, tuple):
        return "{" + ",".join(erlang_term(v) for v in value) + "}"
    if isinstance(value, list):
        return "[" + ",".join(erlang_term(v) for v in value) + "]"
    if isinstance(value, dict):
        items = sorted((erlang_term(k), erlang_term(v)) for k, v in value.items())
        return "#{" + ",".join(k + " => " + v for k, v in items) + "}"
    raise ValueError("unsupported erlang_term type: " + type(value).__name__)


def erlang_sys_config(proplist):
    return erlang_term(proplist) + ".\n"


def _replace_once(text, old, new):
    prep.require(text.count(old) == 1, "rendered anchor count mismatch")
    return text.replace(old, new)


def journal_lease_anchor(pg_owner):
    return f'{{journal_lease_tenant, {{dedicated, <<"{pg_owner}">>}}}},\n'


def inject_remote_transport(sys_config_text, pg_owner, j_tls_port, ca_pem, slot_cert, slot_key):
    """Enable remote narrow mTLS transport inside the imboy app env block."""
    prep.require(isinstance(j_tls_port, int) and 1024 < j_tls_port <= 65535, "invalid journal TLS port")
    for path in (ca_pem, slot_cert, slot_key):
        prep.require(isinstance(path, str) and bool(SAFE_PATH_RE.fullmatch(path)),
                     "unsafe path for Erlang sys.config injection")
    prep.require("{journal_transport" not in sys_config_text,
                 "sys.config already declares journal_transport keys")
    anchor = journal_lease_anchor(pg_owner)
    lines = (
        anchor
        + "        {journal_transport, remote},\n"
        + f'        {{journal_transport_remote, #{{host => "127.0.0.1", port => {j_tls_port}, '
        + f'server_name => "localhost", cacertfile => "{ca_pem}", certfile => "{slot_cert}", '
        + f'keyfile => "{slot_key}"}}}},\n'
    )
    out = _replace_once(sys_config_text, anchor, lines)
    projector_kv = '{projector_consumer_id, <<"postgres-projector-v1">>}'
    if "{projector_consumer_id," in out:
        matches = list(re.finditer(r"\{projector_consumer_id,\s*<<\"[^\"]*\">>\}", out))
        prep.require(len(matches) == 1, "unexpected projector_consumer_id occurrences")
        m = matches[0]
        out = out[:m.start()] + projector_kv + out[m.end():]
    else:
        out = _replace_once(out, anchor, anchor + "        " + projector_kv + ",\n")
    return out


def build_vm_args(rendered_vm, node, dist_port):
    prep.require(bool(re.fullmatch(r"[a-zA-Z0-9_]+@127\.0\.0\.1", node)), "unsafe slot node name")
    prep.require(isinstance(dist_port, int) and 1024 < dist_port <= 65535, "invalid dist port")
    vm = _replace_once(rendered_vm, "-name imboy@127.0.0.1", f"-name {node}")
    vm = _replace_once(vm, "inet_dist_listen_min 9100 inet_dist_listen_max 9100",
                       f"inet_dist_listen_min {dist_port} inet_dist_listen_max {dist_port}")
    return vm + "\n-kernel inet_dist_use_interface {127,0,0,1}\n+S 2:2\n+SDcpu 1\n+SDio 1\n"


def allocate_ports(reserved_ports, pg_port, fresh_port_fn):
    blocked = set(reserved_ports) | {int(pg_port), 4369}
    out = {}
    for name in PORT_NAMES:
        port = fresh_port_fn(blocked)
        prep.require(isinstance(port, int) and 1024 < port <= 65535 and port not in blocked,
                     "fresh_port returned an invalid or blocked port")
        blocked.add(port)
        out[name] = port
    return out


def extract_close_code(value, _depth=0):
    """Extract RFC 6455 close code from websockets exceptions/connections/clients."""
    if value is None or _depth > 4 or isinstance(value, bool):
        return None
    if isinstance(value, int):
        return value if 1000 <= value <= 4999 else None
    for attr in ("code", "close_code"):
        try:
            candidate = getattr(value, attr, None)
        except Exception:
            candidate = None
        found = extract_close_code(candidate, _depth + 1)
        if found is not None:
            return found
    for attr in ("rcvd", "close_rcvd", "protocol", "ws", "error"):
        try:
            child = getattr(value, attr, None)
        except Exception:
            child = None
        if child is not None and child is not value:
            found = extract_close_code(child, _depth + 1)
            if found is not None:
                return found
    return None


def _close_code(exc, client):
    for source in (exc, client, getattr(client, "ws", None)):
        code = extract_close_code(source)
        if code is not None:
            return code
    return None


def proc_starttime_from_stat(text):
    """Field 22 (starttime) of /proc/<pid>/stat robust to spaces/parens in comm."""
    rparen = text.rfind(")")
    prep.require(rparen >= 0 and text.startswith(""), "malformed proc stat")
    rest = text[rparen + 1:].split()
    prep.require(len(rest) >= 20, "short proc stat fields")
    value = int(rest[19])
    prep.require(value >= 0, "negative proc starttime")
    return value


def uid_from_status(text):
    for line in text.splitlines():
        if line.startswith("Uid:"):
            parts = line.split()
            prep.require(len(parts) >= 2 and parts[1].isdigit(), "malformed Uid line")
            return int(parts[1])
    raise ValueError("Uid line missing from status")


def contracts_compatible(blue_manifest, green_manifest):
    """Return (compatible, sorted_contract_keys, sha256_of_canonical_contracts)."""
    if not isinstance(blue_manifest, dict) or not isinstance(green_manifest, dict):
        return False, [], ""
    mb, mg = blue_manifest.get("message_contracts"), green_manifest.get("message_contracts")
    if not isinstance(mb, dict) or not isinstance(mg, dict) or not mb or not mg:
        return False, [], ""
    keys_b, keys_g = set(mb), set(mg)
    compatible = (
        keys_b == keys_g
        and "journal_c2c_text" in keys_b
        and all(mb[k] == mg[k] for k in keys_b)
    )
    clean_keys = sorted(k for k in keys_b if isinstance(k, str) and CONTRACT_KEY_RE.fullmatch(k))
    digest = hashlib.sha256(json.dumps(mb, sort_keys=True, separators=(",", ":")).encode()).hexdigest()
    return bool(compatible), clean_keys, digest


def summarize_samples(samples, from_node, to_node):
    """Bound sampler output; unexpected node strings collapse to a fixed label."""
    status_counts = {}
    nodes = set()
    for status, node in samples:
        key = str(int(status)) if 0 <= int(status) <= 999 else "0"
        status_counts[key] = status_counts.get(key, 0) + 1
        if node == from_node:
            nodes.add(from_node)
        elif node == to_node:
            nodes.add(to_node)
    last_node = samples[-1][1] if samples else None
    final_is_target = last_node == to_node
    all_200 = bool(samples) and set(status_counts) == {"200"}
    return {
        "sample_count": len(samples),
        "status_counts": dict(sorted(status_counts.items())),
        "all_200": all_200,
        "from_node_seen": from_node in nodes,
        "to_node_seen": to_node in nodes,
        "final_node_matches_target": final_is_target,
    }


DID_CHARSET_RE = re.compile(r"[A-Za-z0-9._:-]{1,120}")
PART_KEY_RE = re.compile(r"(?:c2c|c2cack|act|devack|csack|s2cack):[A-Za-z0-9_:-]{1,160}")
TARGET_EVENT_RE = re.compile(
    r"c2c:[0-9]{1,18}:[0-9]{1,3}:[A-Za-z0-9._:-]{1,120}:[0-9]{1,2}:[A-Za-z0-9._-]{1,40}")


def expected_ack_target(from_uid, sender_did, mid):
    """Canonical stored C2C event_id matched by c2c_device_receipt.target_event_id.

    Mirrors imboy_journal_c2c_receipt:wire_message_id/4:
    c2c:<SenderUid>:<byte_size(SenderDid)>:<SenderDid>:<byte_size(MsgId)>:<MsgId>.
    """
    prep.require(isinstance(from_uid, int) and not isinstance(from_uid, bool)
                 and 0 < from_uid < 10**18, "sender uid outside positive integer range")
    prep.require(isinstance(sender_did, str) and bool(DID_CHARSET_RE.fullmatch(sender_did)),
                 "sender did outside bounded charset")
    prep.require(isinstance(mid, str) and bool(MID_RE.fullmatch(mid)), "invalid msg_id for target")
    did_len = len(sender_did.encode("utf-8"))
    mid_len = len(mid.encode("utf-8"))
    target = f"c2c:{from_uid}:{did_len}:{sender_did}:{mid_len}:{mid}"
    prep.require(len(target) <= 240 and bool(TARGET_EVENT_RE.fullmatch(target)),
                 "constructed target_event_id outside bounded shape")
    return target


def local_port_unchanged(port_before, port_after):
    return (
        isinstance(port_before, int) and not isinstance(port_before, bool)
        and 1024 < port_before <= 65535 and port_after == port_before
    )


SLOT_PINS = {BLUE_NODE: BLUE_SHA, GREEN_NODE: GREEN_SHA}
ACK_EVENTS = ["delivered_unacked", "reload_started", "reload_completed", "new_ws_observed",
              "new_send_accepted", "drain_checked", "ack_attempt", "confirmed", "replay_attempt", "replay_confirmed", "persistence_checked"]


def _bound_routes(facts):
    old, new = facts.get("old_route", {}), facts.get("new_route", {})
    source, target = facts.get("old_slot_node"), facts.get("target_node")
    if source not in SLOT_PINS or target not in SLOT_PINS or source == target:
        return False
    for route, node in ((old, source), (new, target)):
        if not (route.get("node") == node and route.get("sha") == SLOT_PINS[node]
                and prep.HEX64.fullmatch(route.get("manifest_sha256", ""))
                and re.fullmatch(r"[0-9]+:[0-9]+", route.get("connection_id", ""))
                and route.get("entry_port") == facts.get("entry_port")
                and all(type(route.get(k)) is int and 1024 < route[k] <= 65535
                        for k in ("entry_port", "upstream_port", "local_port"))):
            return False
    return (old["local_port"] == facts.get("local_port_before")
            and all(old[k] != new[k] for k in ("connection_id", "upstream_port", "local_port",
                                              "manifest_sha256")))


def _aggregate_inflight(records):
    expected = [(BLUE_NODE, GREEN_NODE), (GREEN_NODE, BLUE_NODE)] * ROUNDS
    directions = [(row["old_slot_node"], row["target_node"]) for row in records]
    rounds = all(type(row.get("round")) is int and row["round"] == i // 2 + 1
                 for i, row in enumerate(records))
    ok = (rounds and directions == expected and all(row["status"] == "ATTESTED" for row in records)
          and len({row["msg_id"] for row in records}) == len(expected))
    return {"status": "ATTESTED" if ok else "NOT_ATTESTED", "transitions": list(records),
            "via": "nginx_pre_cutover_persistent_socket", "substitutes_new_conn_drain": False,
            "distinct_from_new_conn_drain": True}


def evaluate_inflight_ack(facts):
    """Pure evaluation of pre-cutover Nginx WS in-flight ACK evidence.

    Contradictory server/PG facts (explicit CLIENT_ACK_ERROR, >1 receipt rows, >1 stored
    copies) raise ValueError. Incomplete/transport-lost evidence yields NOT_ATTESTED,
    never PASS. New-connection drain probes are never accepted as input substitutes.
    """
    prep.require(isinstance(facts, dict), "in-flight facts must be a dict")
    if facts.get("ack_error_seen") is True:
        raise ValueError("explicit CLIENT_ACK_ERROR observed on persistent in-flight ACK")
    pg_count = facts.get("pg_receipt_row_count")
    stored = facts.get("stored_message_copies")
    prep.require(isinstance(pg_count, int) and not isinstance(pg_count, bool) and 0 <= pg_count <= 2,
                 "pg receipt row count outside bounded range")
    if pg_count > 1:
        raise ValueError("multiple device receipt rows for same (user, device, target_event_id)")
    prep.require(isinstance(stored, int) and not isinstance(stored, bool) and 0 <= stored <= 2,
                 "stored message copies outside bounded range")
    if stored > 1:
        raise ValueError("multiple stored message rows for in-flight msg_id")
    nginx_before = facts.get("nginx_node_before")
    nginx_after = facts.get("nginx_node_after_cutover")
    prep.require(nginx_before in (BLUE_NODE, GREEN_NODE) and nginx_after in (BLUE_NODE, GREEN_NODE),
                 "unexpected Nginx target node labels in in-flight facts")
    port_before, port_after = facts.get("local_port_before"), facts.get("local_port_after")
    port_ok = local_port_unchanged(port_before, port_after)
    mid = facts.get("msg_id")
    prep.require(isinstance(mid, str) and bool(MID_RE.fullmatch(mid)), "msg_id shape invalid")
    target = expected_ack_target(facts.get("sender_uid"), facts.get("sender_did"), mid)
    checks = {
        "delivered_before_cutover": facts.get("delivered_before_cutover") is True,
        "no_ack_before_drain": (facts.get("no_ack_before_drain") is True
                                and facts.get("pre_ack_receipt_count") == 0),
        "nginx_on_old_before_cutover": nginx_before == facts.get("old_slot_node"),
        "nginx_on_new_after_cutover": nginx_after == facts.get("target_node"),
        "bound_routes": _bound_routes(facts),
        "ordered": facts.get("events") == ACK_EVENTS,
        "target_send_observed": (facts.get("probe_msg_id") != mid
                                 and bool(MID_RE.fullmatch(facts.get("probe_msg_id", "")))
                                 and type(facts.get("probe_conv_seq")) is int
                                 and facts["probe_conv_seq"] > 0),
        "device_ack_sent_twice": (facts.get("device_ack_count") == 2
                                  and bool(DID_CHARSET_RE.fullmatch(facts.get("receiver_device_id", "")))),
        "continuous_reader": facts.get("continuous_reader") is True,
        "independent_live_ws": facts.get("independent_live_ws") is True,
        "old_slot_drain_readyz_503": facts.get("old_slot_drain_readyz_503") is True,
        "socket_open_after_reload_cutover": facts.get("socket_open_after_reload_cutover") is True,
        "socket_open_before_ack": facts.get("socket_open_before_ack") is True,
        "local_port_unchanged": port_ok,
        "ack_confirm_received": facts.get("ack_confirm_received") is True,
        "ack_replay_confirm_received": facts.get("ack_replay_confirm_received") is True,
        "same_msg_id_verified": facts.get("same_msg_id_verified") is True,
        "pg_receipt_exactly_once": pg_count == 1 and facts.get("pg_receipt_target_matches") is True,
        "pg_device_id_matches": facts.get("pg_device_id_matches") is True,
        "stored_message_once": stored == 1,
    }
    attested = all(checks.values())
    out = {
        "status": "ATTESTED" if attested else "NOT_ATTESTED",
        "via": "nginx_pre_cutover_persistent_socket",
        "old_slot_node": facts.get("old_slot_node"),
        "target_node": facts.get("target_node"),
        "old_route": facts.get("old_route"),
        "new_route": facts.get("new_route"),
        "events": facts.get("events", []),
        "probe_msg_id": facts.get("probe_msg_id"),
        "probe_conv_seq": facts.get("probe_conv_seq"),
        "receiver_device_id": facts.get("receiver_device_id"),
        "device_ack_count": facts.get("device_ack_count"),
        "pre_ack_receipt_count": facts.get("pre_ack_receipt_count"),
        "msg_id": mid,
        "expected_target_event_id": target,
        "local_port_before": port_before if isinstance(port_before, int) and not isinstance(port_before, bool) else -1,
        "local_port_after": port_after if isinstance(port_after, int) and not isinstance(port_after, bool) else -1,
        "pg_receipt_row_count": pg_count,
        "stored_message_copies": stored,
        "substitutes_new_conn_drain": False,
        "distinct_from_new_conn_drain": True,
        **checks,
    }
    return out


def parse_projector_snapshot_line(text):
    """Parse bounded pipe-separated projector status probe output (never raw terms)."""
    line = str(text).strip()
    parts = line.split("|")
    prep.require(len(parts) == 8 and parts[0] == "proj_snap", "malformed projector snapshot probe line")
    prep.require(parts[1] in ("0", "1") and all(p in ("0", "1") for p in parts[3:7]),
                 "projector snapshot boolean field not 0/1")
    prep.require(parts[2].isdigit() and len(parts[2]) <= 12 and int(parts[2]) >= 0,
                 "projected_batches counter out of range")
    prep.require(parts[7] in ("ready", "draining"), "projector slot lifecycle label unexpected")
    return {
        "pid_present": parts[1] == "1",
        "projected_batches": int(parts[2]),
        "halted": parts[3] == "1",
        "ownership_verified": parts[4] == "1",
        "running": parts[5] == "1",
        "lease_generation_present": parts[6] == "1",
        "lifecycle": parts[7],
    }


def pg_client_ports_from_proc_tcp(text, inodes, pg_port):
    """Map /proc/net/tcp rows to local client ports for socket inodes to pg_port."""
    prep.require(isinstance(pg_port, int) and not isinstance(pg_port, bool) and 1024 < pg_port <= 65535,
                 "invalid PG server port for socket attribution")
    inode_set = {int(i) for i in inodes if isinstance(i, int) and not isinstance(i, bool) and i > 0}
    ports = set()
    for line in str(text).splitlines()[1:]:
        parts = line.split()
        if len(parts) < 10 or parts[3] == "0A":
            continue
        try:
            inode = int(parts[9])
            local_port = int(parts[1].rsplit(":", 1)[1], 16)
            remote_port = int(parts[2].rsplit(":", 1)[1], 16)
        except (ValueError, IndexError):
            continue
        if remote_port == pg_port and inode in inode_set and 1024 < local_port <= 65535:
            ports.add(local_port)
    return sorted(ports)


def attribute_client_port(port, blue_ports, green_ports):
    """Classify a PG client source port as blue, green, or unattributed (never guess)."""
    if not isinstance(port, int) or isinstance(port, bool) or port < 1024:
        return "unattributed"
    in_blue = port in blue_ports
    in_green = port in green_ports
    if in_blue and not in_green:
        return "blue"
    if in_green and not in_blue:
        return "green"
    return "unattributed"


def parse_checkpoint_audit_lines(text, blue_ports, green_ports, consumer_id=PROJECTOR_CONSUMER):
    """Parse audit SELECT rows and attach non-guessing per-slot port attribution."""
    rows = []
    for line in str(text).splitlines():
        if not line.strip():
            continue
        parts = line.strip().split("|")
        prep.require(len(parts) == 6, "audit row column count mismatch")
        seq_s, cons, part, old_s, new_s, port_s = parts
        prep.require(bool(PART_KEY_RE.fullmatch(part)), "audit partition key outside safe shape")
        prep.require(seq_s.isdigit() and old_s.isdigit() and new_s.isdigit()
                     and (port_s.isdigit() or port_s == "-1"), "audit numeric column malformed")
        port = int(port_s)
        rows.append({
            "seq_id": int(seq_s),
            "consumer_id": cons,
            "partition_key": part,
            "old_seq": int(old_s),
            "new_seq": int(new_s),
            "client_port": port,
            "slot": attribute_client_port(port, blue_ports, green_ports),
            "consumer_matches": cons == consumer_id,
        })
    return rows


def evaluate_overlap_chain(audit_rows, consumer_id=PROJECTOR_CONSUMER, partition_key=None):
    """Verify serialized checkpoint UPDATE chain on one partition and attribute commits.

    Under SELECT ... FOR UPDATE row locking, each UPDATE's OLD.last_partition_seq must
    equal the previous committed new_seq (seq_id allocated inside the trigger while the
    row lock is held). A fork/regression raises ValueError (genuine invariant failure).
    """
    prep.require(isinstance(audit_rows, list), "audit rows must be a list")
    if partition_key is not None:
        prep.require(bool(PART_KEY_RE.fullmatch(partition_key)), "unsafe target partition key")
        selected = [r for r in audit_rows if r.get("partition_key") == partition_key]
    else:
        selected = [r for r in audit_rows if r.get("consumer_id") == consumer_id]
    selected = sorted(selected, key=lambda r: r["seq_id"])
    cur = None
    for r in selected:
        old_seq, new_seq = r["old_seq"], r["new_seq"]
        if cur is not None and old_seq != cur:
            raise ValueError("checkpoint chain non-contiguous (fork or lost lock serialization)")
        if new_seq < old_seq:
            raise ValueError("checkpoint sequence regressed despite monotonic WHERE guard")
        cur = new_seq
    advancing = [r for r in selected if r["new_seq"] > r["old_seq"]]
    touches = len(selected) - len(advancing)
    blue_adv = sum(1 for r in advancing if r.get("slot") == "blue")
    green_adv = sum(1 for r in advancing if r.get("slot") == "green")
    return {
        "chain_contiguous": True,
        "row_count": len(selected),
        "first_old_seq": selected[0]["old_seq"] if selected else 0,
        "last_new_seq": cur if cur is not None else 0,
        "advancing_commits": len(advancing),
        "blue_advancing_commits": blue_adv,
        "green_advancing_commits": green_adv,
        "unattributed_advancing_commits": len(advancing) - blue_adv - green_adv,
        "lock_touch_updates": touches,
    }


def _gap_matches(gap, start, end):
    if start is None:
        return gap is None
    return (isinstance(gap, dict) and gap.get("from_seq") == start and gap.get("through_seq") == end
            and all(type(gap.get(k)) is int and gap[k] >= 0
                    for k in ("previous_commits", "current_commits", "from_seq", "through_seq"))
            and gap["previous_commits"] + gap["current_commits"] == end - start
            and isinstance(gap.get("chain_sha256"), str) and bool(prep.HEX64.fullmatch(gap["chain_sha256"])))


def _window_matches(w, writer, slot):
    other = "green" if slot == "blue" else "blue"
    epoch = writer.get("epoch")
    count = writer.get("receipt_count")
    sample = dict(phase="ACTIVE", generation=epoch, lease_valid=True)
    return (type(epoch) is int and 0 < epoch < 2**63
            and type(w.get("lease_generation")) is int and w["lease_generation"] == epoch
            and w.get("owner398") == [sample, sample]
            and all(type(s["generation"]) is int and s["lease_valid"] is True for s in w["owner398"])
            and w.get("attempts398") == {slot: ["run_ok"]*3, other: ["non_owner"]*3}
            and w.get("run_once_ok_calls") == 3 and w.get("nginx_target_matches_expected") is True
            and w.get("burst_stored_once_count") == w.get("burst_message_count") == OVERLAP_BURST_MSGS
            and type(count) is int and count >= OVERLAP_BURST_MSGS
            and w.get("advancing_commits") == w.get(slot + "_advancing_commits") == count
            and w.get(other + "_advancing_commits") == w.get("unattributed_advancing_commits") == 0
            and isinstance(w.get("audit_commit_chain_sha256"), str)
            and bool(prep.HEX64.fullmatch(w["audit_commit_chain_sha256"])))


def _two_round_writers(windows):
    expected = [("pre_cutover_overlap", "blue", BLUE_NODE)] + [
        ("cutover_overlap", "green", GREEN_NODE), ("switchback_overlap", "blue", BLUE_NODE)
    ] * ROUNDS
    if len(windows) != len(expected) or len({w.get("partition_key") for w in windows}) != 1:
        return False
    # Both identities must survive every handoff, including the inactive slot.
    instances = (windows[0].get("writer398") or {}).get("slot_instances")
    if (not isinstance(instances, dict) or set(instances) != {"blue", "green"}
            or not all(type(v) is str and prep.HEX64.fullmatch(v) for v in instances.values())
            or instances["blue"] == instances["green"]):
        return False
    last_epoch, last_seq, seen = None, None, set()
    for w, (name, slot, node) in zip(windows, expected):
        writer = w.get("writer398")
        if (not writer or w["window_name"] != name or w["nginx_target_node"] != node
                or writer.get("slot_instances") != instances or writer.get("instance_sha256") != instances[slot]
                or type(writer.get("handoff_sha256")) is not str or not prep.HEX64.fullmatch(writer["handoff_sha256"])
                or not _window_matches(w, writer, slot)
                or not all(type(w.get(k)) is int and 0 <= w[k] < 2**63
                           for k in ("checkpoint_seq_before", "checkpoint_seq_after"))
                or not _gap_matches(w.get("handoff_gap398"), last_seq, w["checkpoint_seq_before"])
                or writer["receipt_count"] != w["checkpoint_seq_after"] - w["checkpoint_seq_before"]
                or writer["slot"] != slot or writer["handoff_sha256"] in seen
                or not all(w.get(k) is True for k in ("both_slots_lifecycle_ready", "port_sets_disjoint",
                                                       "checkpoint_advanced", "both_slots_online",
                                                       "chain_contiguous", "no_double_write_observed"))
                or (last_epoch is not None and writer["epoch"] != last_epoch + 1)):
            return False
        seen.add(writer["handoff_sha256"])
        last_epoch, last_seq = writer["epoch"], w["checkpoint_seq_after"]
    return True


def evaluate_single_projection_owner(schema_columns, windows):
    """Window witnesses alone cannot attest OWN-01 through OWN-16."""
    cols = sorted({str(c) for c in schema_columns if isinstance(c, str)})
    owner_col = "owner_node" in cols
    lease_cols = [c for c in cols if c in ("lease_epoch", "lease_generation", "lease_version")]
    lease_col = bool(lease_cols)
    both_ov = bool(windows) and all(
        w["blue_after"]["ownership_verified"] is True and w["green_after"]["ownership_verified"] is True
        for w in windows
    )
    both_online = bool(windows) and all(w.get("both_slots_online") is True for w in windows)
    no_double_write = bool(windows) and all(
        w.get("chain_contiguous") is True and w.get("no_double_write_observed") is True
        for w in windows
    )
    windows_measured = (
        len(windows) >= 3
        and {w.get("window_name") for w in windows} == {
            "pre_cutover_overlap", "cutover_overlap", "switchback_overlap"}
        and both_online and no_double_write
    )
    two_rounds = windows_measured and _two_round_writers(windows)
    reason = "consumer membership and checkpoint progress do not identify the exclusive writer"
    if any("owner398" in w for w in windows):
        samples = [sample for w in windows for sample in w.get("owner398", [])]
        if len(samples) != 2 * len(windows):
            reason = "incomplete migration 398 owner samples"
        elif any(sample["phase"] == "UNREGISTERED" for sample in samples):
            reason = "migration 398 recorded no owner at a sampled boundary"
        elif not all(sample["lease_valid"] for sample in samples):
            reason = "migration 398 lease inactive at a sampled boundary"
        elif two_rounds:
            reason = "two writer rotations observed; full candidate-bound OWN-01 through OWN-16 evidence required"
        else:
            reason = "valid boundary leases do not prove writer identity or non-owner exclusion"
    return {
        "status": "NOT_ATTESTED",
        "reason": reason,
        "exclusive_lease_owner_attested": False,
        "non_owner_exclusion_attested": False,
        "lease_generation_attested": False,
        "lease_generation_column_present": lease_col,
        "owner_node_column_present": owner_col,
        "lease_generation_status_key_present": any(
            w["blue_after"].get("lease_generation_present") or w["green_after"].get("lease_generation_present")
            for w in windows
        ),
        "both_slots_ownership_verified_same_window": both_ov,
        "sequential_ownership_verified_accepted_as_proof": False,
        "both_slots_online_in_all_windows": both_online,
        "no_double_write_observed": no_double_write,
        "same_window_overlap_measured": windows_measured,
        "two_round_writer_binding_observed": two_rounds,
        "schema_columns": cols,
        "windows": windows,
    }


def make_frame(from_uid, to_uid, mid, content):
    prep.require(bool(MID_RE.fullmatch(mid)) and len(mid) <= 40, "msg id outside bounded shape")
    prep.require(isinstance(from_uid, int) and from_uid > 0 and isinstance(to_uid, int) and to_uid > 0,
                 "uids must be positive integers")
    return {
        "id": mid, "type": "C2C", "from": str(from_uid), "to": str(to_uid),
        "msg_type": "text", "created_at": int(time.time() * 1000),
        "payload": {"content": content},
    }


def new_mid(tag="m"):
    return f"dsl{tag}-" + format(time.time_ns(), "x")[-20:]


def nginx_config_text(http_port, upstream_http, user_name, prefix):
    prep.require(isinstance(http_port, int) and isinstance(upstream_http, int), "invalid nginx port")
    return f"""user {user_name};
worker_processes 1;
pid {prefix}/nginx.pid;
error_log {prefix}/logs/error.log notice;
events {{ worker_connections 1024; }}
http {{
    access_log off;
    client_body_temp_path {prefix}/tmp/client_body;
    proxy_temp_path {prefix}/tmp/proxy;
    fastcgi_temp_path {prefix}/tmp/fastcgi;
    uwsgi_temp_path {prefix}/tmp/uwsgi;
    scgi_temp_path {prefix}/tmp/scgi;
    map $http_upgrade $connection_upgrade {{
        default upgrade;
        '' close;
    }}
    upstream backend {{
        server 127.0.0.1:{upstream_http};
    }}
    server {{
        listen 127.0.0.1:{http_port};
        location / {{
            proxy_pass http://backend;
            proxy_hide_header X-PG30-Upstream;
            proxy_hide_header X-PG30-Connection;
            add_header X-PG30-Upstream $upstream_addr always;
            add_header X-PG30-Connection "$pid:$connection" always;
            proxy_http_version 1.1;
            proxy_set_header Upgrade $http_upgrade;
            proxy_set_header Connection $connection_upgrade;
            proxy_set_header Host $host;
            proxy_set_header X-Real-IP 127.0.0.1;
            proxy_read_timeout 3600s;
        }}
    }}
}}
"""


def make_public_receipt(verdict, kind, phase, base, sections=None):
    doc = {"stage": STAGE, "verdict": verdict, "kind": kind, "phase": phase}
    doc.update(base)
    if sections:
        for key, value in sections.items():
            doc[key] = value
    validate_public_receipt(doc)
    return doc


def _walk_public(value):
    if isinstance(value, dict):
        for k, v in value.items():
            prep.require(isinstance(k, str) and bool(RECEIPT_KEY_RE.fullmatch(k)),
                         "public receipt key outside bounded pattern")
            for bad in ("password", "secret", "token", "stderr", "exception", "traceback", "private_key"):
                prep.require(bad not in k, "public receipt key suggests sensitive content")
            _walk_public(v)
    elif isinstance(value, list):
        for item in value:
            _walk_public(item)
    elif isinstance(value, str):
        prep.require(len(value) <= 240 and not any(ord(c) < 32 for c in value),
                     "public receipt string unbounded or contains control characters")
    elif isinstance(value, (bool, int, float)) or value is None:
        return
    else:
        raise ValueError("public receipt contains unsupported value type")


READINESS_CHECKS = frozenset({
    "blue_http", "green_http", "loaded_beams", "blue_isolation", "green_isolation",
    "epmd", "lease_fence", "projector_ownership", "pg_before_contracts",
    "blue_manifest", "green_manifest", "contracts", "pg_after_contracts",
})


def _readiness_slot(state, check, slot):
    state.update(readiness_check=check, checked_slot=slot)
    state.pop("probe_result", None)
    state.pop("timeout_snapshot", None)
    state.pop("startup", None)


def validate_public_receipt(doc):
    prep.require(isinstance(doc, dict) and doc.get("stage") == STAGE, "receipt stage mismatch")
    prep.require((doc.get("verdict"), doc.get("kind")) in VERDICT_KINDS, "invalid verdict/kind pair")
    prep.require(doc.get("phase") in PHASES, "phase is not in bounded vocabulary")
    if "preflight_check" in doc:
        prep.require(doc["phase"] == "preflight" and doc["kind"] == "READINESS_FAIL"
                     and doc["preflight_check"] in PREFLIGHT_CHECKS, "invalid preflight check")
    if "readiness_check" in doc:
        prep.require(doc["phase"] == "readiness" and doc["kind"] == "READINESS_FAIL"
                     and doc["readiness_check"] in READINESS_CHECKS, "invalid readiness check")
    if "checked_slot" in doc or "probe_result" in doc:
        check = doc.get("readiness_check")
        slot = doc.get("checked_slot")
        prep.require(slot in ("blue", "green") and check in (
            slot + "_http", slot + "_isolation", slot + "_manifest", "loaded_beams",
            "lease_fence", "projector_ownership"), "invalid slot for readiness probe")
        if "probe_result" in doc:
            result = doc["probe_result"]
            if check in (slot + "_http", slot + "_manifest"):
                prep.require((type(result) is int and (result == 0 or 100 <= result <= 599))
                             or (check.endswith("_http") and result == "wait_timeout"),
                             "invalid readiness HTTP status")
            else:
                prep.require(check == "projector_ownership" and result in (
                    "rpc_failed", "unverified", "halted", "no_status", "invalid_reply"),
                    "invalid projector observation")
    if "timeout_snapshot" in doc:
        snap = doc["timeout_snapshot"]
        prep.require(doc.get("probe_result") == "wait_timeout" and isinstance(snap, dict)
                     and set(snap) == {"main", "http", "detail"}
                     and snap["main"] in ("beam", "other", "absent", "unknown")
                     and type(snap["http"]) is int and (snap["http"] == 0 or 100 <= snap["http"] <= 599)
                     and snap["detail"] in ("refused", "timeout", "transport", "http_error",
                                            "invalid_json", "not_ok", "wrong_node", "ready", "unknown"),
                     "invalid post-timeout snapshot")
    if "startup" in doc:
        prep.require("timeout_snapshot" in doc and _valid_startup(doc["startup"]),
                     "invalid startup diagnostic")
    if "switch_probe" in doc:
        probe = doc["switch_probe"]
        prep.require(doc["kind"] in ("READINESS_FAIL", "STAGE_FAIL")
                     and doc["phase"] == "inflight_persistent" and isinstance(probe, dict)
                     and set(probe) == {"slot", "status"} and probe["slot"] in ("blue", "green")
                     and type(probe["status"]) is int
                     and (probe["status"] == 0 or 100 <= probe["status"] <= 599),
                     "invalid pre-switch readiness result")
    if "starting_slot" in doc:
        prep.require(doc["phase"] == "slot_start" and doc["kind"] == "READINESS_FAIL"
                     and doc["starting_slot"] in ("blue", "green"), "invalid starting slot")
    if "failure_line" in doc:
        prep.require(doc["verdict"] == "FAIL" and type(doc["failure_line"]) is int
                     and 1 <= doc["failure_line"] <= 100000, "invalid failure line")
    if "failure_class" in doc:
        prep.require(doc["verdict"] == "FAIL" and isinstance(doc["failure_class"], str)
                     and bool(re.fullmatch(r"[A-Za-z][A-Za-z0-9_]{0,39}", doc["failure_class"])),
                     "invalid failure class")
    _walk_public(doc)
    encoded = json.dumps(doc, sort_keys=True, separators=(",", ":"))
    prep.require(len(encoded) <= 65536, "public receipt exceeds 64KiB bound")
    return True


def pins_block():
    return {
        "workflow_pinned_sha": BLUE_SHA,
        "workflow_pinned_tree": BLUE_TREE,
        "updated_candidate_sha": GREEN_SHA,
        "updated_candidate_tree": GREEN_TREE,
        "journal_sha": JOURNAL_SHA,
        "machine_version": MACHINE_VERSION,
        "src_diff_empty": False,
        "tree_identity_differs": BLUE_TREE != GREEN_TREE,
        "candidate_pin_note": "blue 940ee56d2 and green 7d0fe8504 both pin Journal 0227e190 (v66); "
                              "src/ differs in five lint/guard modules with identical message contracts",
    }


# ---------------------------------------------------------------------------
# Private IO, process and RPC helpers (runner-only)
# ---------------------------------------------------------------------------

def _write_private_replace(path, text):
    path = Path(path)
    if path.is_symlink():
        raise ValueError("refusing to replace symlink")
    if path.exists():
        prep.regular(path)
        path.unlink()
    prep.write_private(path, text)


def _write_json_private_replace(path, obj):
    _write_private_replace(path, json.dumps(obj, indent=2, sort_keys=True) + "\n")


def _atomic_write_private(path, text):
    path = Path(path)
    tmp = path.with_name(path.name + ".tmp-" + secrets.token_hex(4))
    fd = os.open(tmp, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(text)
        os.replace(tmp, path)
    except BaseException:
        if tmp.exists():
            tmp.unlink()
        raise


def _http_json(url, timeout=3.0):
    """Return (http_status_int, parsed_json_or_None); 0 on transport failure."""
    try:
        with urllib.request.urlopen(url, timeout=timeout) as resp:
            raw = resp.read(65536)
            status = int(resp.status)
    except urllib.error.HTTPError as err:
        status = int(err.code)
        try:
            raw = err.read(65536)
        except OSError:
            raw = b""
    except (urllib.error.URLError, OSError):
        return 0, None
    try:
        obj = json.loads(raw.decode("utf-8", errors="replace"))
    except ValueError:
        obj = None
    return status, obj if isinstance(obj, dict) else None


def _proc_starttime(pid):
    return proc_starttime_from_stat(Path(f"/proc/{int(pid)}/stat").read_text())


def _proc_uid(pid):
    return uid_from_status(Path(f"/proc/{int(pid)}/status").read_text())


def _unit_main_pid(unit):
    prep.require(bool(UNIT_RE.fullmatch(unit)), "unowned unit name")
    out = prep.command(["systemctl", "show", unit, "-p", "MainPID", "--value"],
                       "owned unit MainPID", timeout=10).strip()
    return int(out) if out.isdigit() else 0


def _unit_cgroup_pids(unit, fallback_pid):
    cg = prep.command(["systemctl", "show", unit, "-p", "ControlGroup", "--value"],
                      "owned unit cgroup", timeout=10).strip()
    procs = Path("/sys/fs/cgroup") / cg.lstrip("/") / "cgroup.procs" if cg.startswith("/") else Path("/nonexistent")
    pids = []
    if procs.is_file():
        for token in procs.read_text().split():
            if token.isdigit():
                pids.append(int(token))
    if fallback_pid and fallback_pid not in pids:
        pids.append(fallback_pid)
    return pids


def _cgroup_path_matches(proc_cgroup_text, unit_cgroup):
    """True when /proc/<pid>/cgroup places the process in the unit's cgroup."""
    if not isinstance(unit_cgroup, str) or not unit_cgroup.startswith("/"):
        return False
    for line in proc_cgroup_text.splitlines():
        parts = line.split(":", 2)
        if len(parts) == 3 and parts[2] == unit_cgroup:
            return True
    return False


def _unit_membership_verified(unit, pid):
    """Prove pid belongs to the launched unit; cgroup.procs may be unreadable to the runner."""
    cg = prep.command(["systemctl", "show", unit, "-p", "ControlGroup", "--value"],
                      "owned unit cgroup", timeout=10).strip()
    prep.require(cg.startswith("/"), "owned unit has no cgroup")
    pids = _unit_cgroup_pids(unit, 0)
    if pids and int(pid) in pids:
        return True
    try:
        text = Path(f"/proc/{int(pid)}/cgroup").read_text()
    except OSError:
        return False
    return _cgroup_path_matches(text, cg)


def _open_journal_data_fds(unit, journal_data_dir):
    base = str(Path(journal_data_dir))
    targets = set()
    main_pid = _unit_main_pid(unit)
    prep.require(main_pid > 0, "missing slot process")
    for pid in _unit_cgroup_pids(unit, main_pid):
        fd_dir = Path(f"/proc/{pid}/fd")
        try:
            entries = list(fd_dir.iterdir())
        except FileNotFoundError:
            prep.require(pid != main_pid, "slot process disappeared")
            continue
        for entry in entries:
            try:
                target = os.readlink(entry)
            except FileNotFoundError:
                continue
            if target == base or target.startswith(base + "/"):
                targets.add(target)
    return sorted(targets)[:16]


def _nonraising_unit_stop(unit, cleanup_notes):
    def stop():
        try:
            subprocess.run(["sudo", "-n", "systemctl", "stop", unit], capture_output=True,
                           timeout=30, check=False)
        except Exception:
            cleanup_notes.append("unit_stop_exception")
    return stop


def launch_unit(stack, argv, cwd, envfile, log_path, cleanup_notes):
    """Launch an owned transient loopback-only systemd unit (live_v53 property pattern)."""
    log_path = Path(log_path)
    if not log_path.exists():
        prep.write_private(log_path, "")
    unit = f"pg30-{secrets.token_hex(8)}.service"
    props = live.loopback_properties() + [
        "Type=exec", f"WorkingDirectory={cwd}", f"EnvironmentFile={envfile}",
        "UMask=0077", "Restart=no", "TimeoutStopSec=20s",
        f"StandardOutput=append:{log_path}", f"StandardError=append:{log_path}",
    ]
    cmd = ["sudo", "-n", "systemd-run", "--quiet", "--collect", "--unit", unit]
    for prop in props:
        cmd += ["-p", prop]
    load = prep.command(["systemctl", "show", unit, "-p", "LoadState", "--value"],
                        "fresh unit existence", timeout=10).strip()
    prep.require(load == "not-found", "fresh unit name collided")
    stack.callback(_nonraising_unit_stop(unit, cleanup_notes))
    prep.command(cmd + ["--"] + [str(a) for a in argv], "owned unit launch", timeout=25)
    scope = prep.command(["systemctl", "show", unit, "-p", "IPAddressDeny", "-p",
                          "IPAddressAllow", "-p", "NoNewPrivileges", "-p", "User"],
                         "owned unit loopback scope", timeout=10).splitlines()
    parsed = dict(row.split("=", 1) for row in scope if "=" in row)
    prep.require("0.0.0.0/0" in parsed.get("IPAddressDeny", "")
                 and "127.0.0.0/8" in parsed.get("IPAddressAllow", "")
                 and parsed.get("NoNewPrivileges") == "yes",
                 "owned unit did not receive loopback-only systemd policy")
    return unit


def erl_probe_env(otp_dir, epmd_port):
    env = {
        "PATH": f"{otp_dir}/bin:/usr/bin:/bin",
        "ERL_EPMD_PORT": str(epmd_port),
        "ERL_AFLAGS": "-start_epmd false",
        "ERL_EPMD_ADDRESS": "127.0.0.1",
        "LANG": "C",
    }
    if os.environ.get("LD_LIBRARY_PATH"):
        env["LD_LIBRARY_PATH"] = os.environ["LD_LIBRARY_PATH"]
    return env


def remote_eval(otp_dir, epmd_port, cookie, target_node, body_expr, ebin_dirs=None, timeout=25):
    """Run a bounded local Erlang RPC probe against target_node; never print raw errors publicly."""
    otp_dir = Path(otp_dir)
    prep.require(bool(re.fullmatch(r"[a-zA-Z0-9_]{1,64}@127\.0\.0\.1", target_node)),
                 "target node outside expected loopback shape")
    prep.require(bool(re.fullmatch(r"[a-f0-9]{48}", cookie)), "cookie shape invalid")
    expr = f"try (begin {body_expr} end) of _ -> halt(0) catch _:_ -> halt(1) end."
    args = [
        str(otp_dir / "bin/erl"), "+S", "2:2", "+SDcpu", "1", "+SDio", "1",
        "-no_dot_erlang", "-noshell", "-start_epmd", "false",
        "-kernel", "inet_dist_use_interface", "{127,0,0,1}",
        "-name", f"dsprobe_{secrets.token_hex(4)}@127.0.0.1",
        "-setcookie", cookie,
    ]
    if ebin_dirs:
        args += ["-pa"] + [str(p) for p in ebin_dirs]
    args += ["-eval", expr]
    out = prep.command(args, "bounded local Erlang RPC probe",
                       env=erl_probe_env(otp_dir, epmd_port), timeout=timeout)
    prep.require(len(out) <= 8192, "RPC probe output exceeded bound")
    prep.require(not out.lstrip().startswith("{badrpc"), "RPC probe returned badrpc")
    return out


def remote_call(node, cookie, epmd_port, otp_dir, mod, fun, args, timeout=20):
    """rpc:call(Node, Mod, Fun, Args) helper serializing Args via erlang_term."""
    mod_atom = Atom(str(mod))
    fun_atom = Atom(str(fun))
    args_list = list(args)
    body = (
        f"Res = rpc:call('{node}', {_atom_text(mod_atom)}, {_atom_text(fun_atom)}, "
        f"{erlang_term(args_list)}, 8000), io:format(\"~w~n\", [Res])"
    )
    out = remote_eval(otp_dir, epmd_port, cookie, node, body, timeout=timeout)
    prep.require(not out.strip().startswith("{badrpc"), "remote_call badrpc")
    return out.strip()


def set_lifecycle(otp_dir, epmd_port, cookie, slot_node, state_name):
    prep.require(state_name in ("ready", "draining"), "lifecycle target outside ready/draining")
    out = remote_call(slot_node, cookie, epmd_port, otp_dir, "application", "set_env",
                      [Atom("imboy"), Atom("lifecycle"), Atom(state_name), 3000])
    prep.require(out == "ok", "application:set_env lifecycle did not return ok")


def slot_remote_isolation_proof(otp_dir, epmd_port, cookie, slot_node, pg_owner, lifecycle="ready"):
    prep.require(re.fullmatch(r"pg30v53-act-[0-9a-f]{16}", pg_owner) is not None, "unsafe pg owner")
    body = (
        f"N = '{slot_node}', "
        "Apps = [element(1, A) || A <- rpc:call(N, application, which_applications, [], 8000)], "
        "false = lists:member(imboy_journal, Apps), "
        "false = lists:member(ra, Apps), "
        "{ok, remote} = rpc:call(N, application, get_env, [imboy, journal_transport], 5000), "
        f"{{ok, {lifecycle}}} = rpc:call(N, application, get_env, [imboy, lifecycle], 5000), "
        f'{{ok, {{dedicated, <<"{pg_owner}">>}}}} = rpc:call(N, application, get_env, [imboy, journal_lease_tenant], 5000), '
        'io:format("isolated~n")'
    )
    out = remote_eval(otp_dir, epmd_port, cookie, slot_node, body)
    prep.require(out == "isolated\n", "slot remote isolation proof failed")
    return {"imboy_journal_app_started": False, "ra_app_started": False, "journal_transport": "remote"}


def journal_witness_body(journal_node=JOURNAL_NODE):
    # Same read-only checks as live_v53.verify_machine, run on the dedicated Journal node
    # (which has no imboy app running and therefore no imboy journal_lease_tenant env).
    return (
        f"N = '{journal_node}', M = {MACHINE_MODULE}, "
        f"{MACHINE_VERSION} = rpc:call(N, M, version, [], 8000), "
        "{file, _} = rpc:call(N, code, is_loaded, [M], 5000), "
        "{M, Bytes, _} = rpc:call(N, code, get_object_code, [M], 5000), "
        'BIN = string:lowercase(binary:encode_hex(crypto:hash(sha256, Bytes))), '
        "{ok, single} = rpc:call(N, application, get_env, [imboy_journal, mode], 5000), "
        "Server = {imboy_journal, N}, "
        "{ok, Server} = rpc:call(N, imboy_journal, server_id, [], 5000), "
        "{ok, [Server], Server} = rpc:call(N, ra, members, [Server, 5000], 8000), "
        f"{{ok, #{{effective_machine_version := {MACHINE_VERSION}}}, Server}} = "
        "rpc:call(N, ra, member_overview, [Server, 5000], 8000), "
        'io:format("~s~n", [BIN])'
    )


def deadline_witness(node):
    if not ci.formal_pair():
        return ""
    prep.require(node in (BLUE_NODE, GREEN_NODE, JOURNAL_NODE), "invalid deadline witness node")
    return f"{{ok,true}} = rpc:call('{node}',application,get_env,[imboy_journal,projection_deadline],5000), "


def verify_journal_witness(otp_dir, epmd_port, cookie, machine_digest, timeout=25):
    out = remote_eval(otp_dir, epmd_port, cookie, JOURNAL_NODE,
                      journal_witness_body(), timeout=timeout).strip()
    prep.require(out == machine_digest, "Journal loaded BEAM sha256 digest differs from pinned release")
    # Confirm loaded and effective version separately (version/0 and member_overview).
    body_v = (
        f"N = '{JOURNAL_NODE}', {MACHINE_VERSION} = rpc:call(N, {MACHINE_MODULE}, version, [], 8000), "
        f"Server = {{imboy_journal, N}}, {{ok, Server}} = rpc:call(N, imboy_journal, server_id, [], 5000), "
        f"{{ok, #{{effective_machine_version := {MACHINE_VERSION}}}, Server}} = rpc:call(N, ra, member_overview, [Server, 5000], 8000), "
        f'io:format("{MACHINE_VERSION}|{MACHINE_VERSION}~n")'
    )
    body_v = deadline_witness(JOURNAL_NODE) + body_v
    out_v = remote_eval(otp_dir, epmd_port, cookie, JOURNAL_NODE, body_v, timeout=timeout)
    prep.require(out_v == f"{MACHINE_VERSION}|{MACHINE_VERSION}\n", "Journal machine versions disagree with candidate")
    return MACHINE_VERSION, MACHINE_VERSION


def journal_server_repr(otp_dir, epmd_port, cookie):
    body = (
        f"N = '{JOURNAL_NODE}', "
        'io:format("~w~n", [rpc:call(N, imboy_journal, server_id, [], 5000)])'
    )
    return remote_eval(otp_dir, epmd_port, cookie, JOURNAL_NODE, body).strip()


def lease_fence_and_projector_proof(otp_dir, epmd_port, cookie, active_node, key_uid, *, state=None):
    if state is not None:
        prep.require(active_node in (BLUE_NODE, GREEN_NODE), "unknown readiness node")
        _readiness_slot(state, "lease_fence", "blue" if active_node == BLUE_NODE else "green")
    prep.require(isinstance(key_uid, int) and 0 < key_uid < 10**9, "synthetic fence uid out of range")
    key = f'{{user, <<"dualslot_rehearsal">>, {key_uid}}}'
    body_fence = (
        f"N = '{active_node}', Key = {key}, "
        "R1 = rpc:call(N, msg_journal_transport_client, call_op, [set_lease_fence, [Key, 1, active, 5000]], 10000), "
        "R2 = rpc:call(N, msg_journal_transport_client, call_op, [set_lease_fence, [Key, 2, active, 5000]], 10000), "
        "R3 = rpc:call(N, msg_journal_transport_client, call_op, [set_lease_fence, [Key, 1, active, 5000]], 10000), "
        f"Leader = {{imboy_journal, '{JOURNAL_NODE}'}}, "
        "{ok, ok, Leader} = R1, {ok, ok, Leader} = R2, "
        "{ok, {error, stale_lease_fence}, Leader} = R3, "
        'io:format("fence_ok~n")'
    )
    prep.require(remote_eval(otp_dir, epmd_port, cookie, active_node, body_fence).strip() == "fence_ok",
                 "lease fence monotonic/stale proof failed")

    if state is not None:
        state["readiness_check"] = "projector_ownership"
    deadline = time.monotonic() + 60.0
    positions = None
    body_proj = (
        f"N = '{active_node}', S = rpc:call(N, msg_journal_projector, status, [], 10000), "
        "case is_map(S) andalso maps:get(halted, S, true) =:= false "
        "andalso maps:get(ownership_verified, S, false) =:= true of "
        "true -> P = maps:get(positions, S, #{}), "
        "C = case is_map(P) of true -> map_size(P); false -> 0 end, "
        'io:format("proj_ok|~B~n", [C]); '
        'false -> case S of #{halted:=true} -> io:format("halted~n"); '
        '#{ownership_verified:=false} -> io:format("unverified~n"); '
        '_ -> io:format("no_status~n") end end'
    )
    while time.monotonic() < deadline:
        try:
            line = remote_eval(otp_dir, epmd_port, cookie, active_node, body_proj, timeout=15).strip()
        except ValueError:
            line = "rpc_failed"
        if state is not None:
            state["probe_result"] = line if line in ("rpc_failed", "unverified", "halted", "no_status") else "invalid_reply"
        if line.startswith("proj_ok|") and line.split("|")[1].isdigit():
            positions = int(line.split("|")[1])
            prep.require(0 <= positions <= 100000, "projector positions count unbounded")
            break
        time.sleep(2.0)
    prep.require(positions is not None, "projector ownership_verified/halted contract not reached")
    if state is not None:
        state.pop("probe_result", None)
    return {
        "lease_fence_monotonic": True,
        "stale_lease_fence_rejected": True,
        "projector_halted": False,
        "projector_ownership_verified": True,
        "projector_checkpoint_positions": positions,
    }


def build_mtls(mtls_dir):
    mtls_dir.mkdir(mode=0o700, parents=True)
    env = {"PATH": "/usr/bin:/bin", "LC_ALL": "C"}
    ca_key, ca_pem = mtls_dir / "ca_key.pem", mtls_dir / "ca.pem"

    def openssl(args, label):
        return prep.command(["/usr/bin/openssl"] + [str(a) for a in args], label,
                            env=env, timeout=30, cwd=mtls_dir)

    openssl(["req", "-x509", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:prime256v1",
             "-noenc", "-days", "1", "-subj", "/CN=imboy-dualslot-local-ca",
             "-addext", "basicConstraints=critical,CA:TRUE",
             "-addext", "keyUsage=critical,keyCertSign,cRLSign",
             "-keyout", ca_key, "-out", ca_pem], "mtls local CA")
    ca_key.chmod(0o600)

    def issue(name, cn, eku):
        key = mtls_dir / f"{name}_key.pem"
        cert = mtls_dir / f"{name}.pem"
        csr = mtls_dir / f"{name}.csr"
        ext = mtls_dir / f"{name}.ext"
        prep.write_private(ext, (
            "basicConstraints=critical,CA:FALSE\n"
            "keyUsage=critical,digitalSignature\n"
            f"extendedKeyUsage={eku}\n"
        ) + ("subjectAltName=DNS:localhost\n" if eku == "serverAuth" else ""))
        openssl(["req", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:prime256v1",
                 "-noenc", "-subj", f"/CN={cn}", "-keyout", key, "-out", csr], f"{name} CSR")
        serial = "0x" + secrets.token_hex(8)
        openssl(["x509", "-req", "-in", csr, "-CA", ca_pem, "-CAkey", ca_key,
                 "-set_serial", serial, "-days", "1", "-sha256", "-extfile", ext, "-out", cert],
                f"{name} certificate sign")
        key.chmod(0o600)
        cert.chmod(0o600)
        der = ssl.PEM_cert_to_DER_cert(cert.read_text(encoding="ascii"))
        fp = hashlib.sha256(der).hexdigest()
        return cert, key, fp

    srv_cert, srv_key, _ = issue("server", "localhost", "serverAuth")
    blue_cert, blue_key, blue_fp = issue("blue", "ds-blue", "clientAuth")
    green_cert, green_key, green_fp = issue("green", "ds-green", "clientAuth")
    ro_cert, ro_key, ro_fp = issue("ro_client", "ds-ro", "clientAuth")
    prep.require(len({blue_fp, green_fp, ro_fp}) == 3, "mTLS client fingerprints must be distinct")
    roles = {blue_fp.encode("ascii"): b"backend", green_fp.encode("ascii"): b"backend",
             ro_fp.encode("ascii"): b"read_only"}
    return {
        "ca": str(ca_pem), "server_cert": str(srv_cert), "server_key": str(srv_key),
        "blue_cert": str(blue_cert), "blue_key": str(blue_key),
        "green_cert": str(green_cert), "green_key": str(green_key),
        "ro_cert": str(ro_cert), "ro_key": str(ro_key),
        "roles": roles, "blue_fp": blue_fp, "green_fp": green_fp, "ro_fp": ro_fp,
    }


class FixtureAuthority:
    """Ephemeral trust for one verified pair, one isolated PG and a fixed C2C key."""

    def __init__(self, directory, otp, pg, sql):
        self.directory = directory
        self.sql = sql
        self.otp = otp
        self.previous = None
        self.key = None
        digest = os.environ["PG30_PAIR_SHA256"]
        prep.require(ci.paired() and prep.HEX64.fullmatch(digest)
                     and SAFE_PATH_RE.fullmatch(str(directory))
                     and sql("SHOW track_commit_timestamp").strip() == "on",
                     "isolated grant prerequisites absent")
        directory.mkdir(mode=0o700)
        work = ci.root() / "wip-blue/build/work/imboy"
        src = work / "test/acceptance/delivery/pg30v52/pg30_slot_authority.erl"
        files = ci.w.archive_inputs(ci.source_archive("blue"), ci.source_sha("blue"))
        prep.require(prep.digest(prep.regular(src)) == files["imboy/" + str(src.relative_to(work))],
                     "authority fixture not bound to the blue archive")
        transport = work / "deps/imboy_journal/src/imboy_journal_transport.erl"
        prep.require(prep.digest(prep.regular(transport)) == "597ee5833968dcc47567b44b9965b6c94e6e5dc0f668b63aea7be7688d414eb4",
                     "Journal operation contract changed")
        ops = transport.read_text().split("-define(OPS, [", 1)[1].split("]).", 1)[0]
        names = re.findall(rb'<<"([a-z0-9_]+)">>', ops.encode())
        names.remove(b"checkpoint")
        self.ops = names + [b"projection_progress", b"projection_submit"]
        prep.command([str(otp / "bin/erlc"), "-Werror", "-o", str(directory), str(src)],
                     "compile isolated grant controller", env=prep.env_clean())
        keys = subprocess.run(
            [str(otp / "bin/erl"), "+S", "2:2", "-noshell", "-no_dot_erlang", "-eval",
             '{P,K}=crypto:generate_key(eddsa,ed25519),io:format("~s",[binary:encode_hex(<<P/binary,K/binary>>)]),halt().'],
            env=prep.env_clean(), stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, timeout=15, check=True)
        prep.require(re.fullmatch(rb"[A-F0-9]{128}", keys.stdout), "invalid fixture key pair")
        material = bytes.fromhex(keys.stdout.decode())
        self.root = ((b"pg30", pg["owner"].encode(), digest.encode()), material[:32])
        writer, reader = secrets.token_hex(24), secrets.token_hex(24)
        sql(f"CREATE ROLE pg30_owner_writer LOGIN NOINHERIT PASSWORD '{writer}';"
            f"CREATE ROLE pg30_owner_reader LOGIN NOINHERIT PASSWORD '{reader}';"
            "GRANT imboy_journal_decision_coordinator TO pg30_owner_writer;"
            "GRANT imboy_journal_decision_reader TO pg30_owner_reader;")
        for node in (BLUE_NODE, GREEN_NODE):
            fields = dict(node=node, root=self.root, key=material[32:], port=pg["port"],
                          writer=writer, reader=reader)
            prep.write_private(self.file(node), erlang_term({Atom(k): v for k, v in fields.items()}) + ".\n")

    def file(self, node):
        prep.require(node in (BLUE_NODE, GREEN_NODE), "unexpected grant target")
        return self.directory / ("blue.config" if node == BLUE_NODE else "green.config")

    def configure(self, text, node, owner):
        anchor = journal_lease_anchor(owner)
        journal = "{imboy_journal, ["
        deadline = "{projection_deadline,true}," if ci.formal_pair() else ""
        text = _replace_once(text, journal, journal + deadline + "\n{projection_authority," + erlang_term(self.root) + "},")
        return _replace_once(text, anchor, anchor +
                             "{projection_grant_provider,msg_journal_grant_coordinator},\n"
                             "{projection_controller,pg30_slot_authority},\n"
                             "{supervised_projection_controller,pg30_slot_authority},\n"
                             "{projection_fixture_file," + erlang_term(str(self.file(node))) + "},\n")

    def install(self, node, key, epmd, cookie):
        path = self.file(node)
        prep.require(re.fullmatch(r"c2c:[0-9]+:[0-9]+", key) and self.key in (None, key),
                     "unexpected grant partition")
        instance = remote_eval(self.otp, epmd, cookie, node,
                               f"#{{managed:=true,callback_is_owned:=true,halted:=false,instance:=I}}="
                               f"rpc:call('{node}',msg_journal_projector,status,[],5000),"
                               'io:format("~s",[I])').strip()
        prep.require(re.fullmatch("[A-F0-9]{32}", instance), "bad projector identity")
        if self.previous is None:
            _, tenant, lineage = self.root[0]
            self.sql("INSERT INTO public.msg_journal_projector_scope VALUES "
                     f"('{PROJECTOR_CONSUMER}','{key}','pg30','{tenant.decode()}','{lineage.decode()}')")
            self.key = key
        epoch = 1 if self.previous is None else self.previous[Atom("epoch")] + 1
        grant = {Atom("instance"): instance.encode(), Atom("epoch"): epoch,
                 Atom("authority"): self.root, Atom("handoff"): secrets.token_hex(16).encode(),
                 Atom("capability"): secrets.token_hex(32).encode()}
        plan = (node, (PROJECTOR_CONSUMER.encode(), key.encode()), self.previous or Atom("none"), grant)
        _write_private_replace(str(path) + ".plan", erlang_term(plan) + ".\n")
        result = remote_eval(self.otp, epmd, cookie, node,
                             f"ok=rpc:call('{node}',pg30_slot_authority,sync,[],65000),"
                             'io:format("ok")', timeout=75)
        prep.require(result.strip() == "ok", "grant installation unconfirmed")
        seen = [_remote_owner(self.otp, epmd, cookie, target, key) for target in (BLUE_NODE, GREEN_NODE)]
        prep.require(all(seen), "installed grant missing from a live slot")
        expected = (hashlib.sha256(instance.encode()).hexdigest(), epoch,
                    hashlib.sha256(grant[Atom("handoff")]).hexdigest())
        prep.require(seen[0][1:4] == expected, "installed grant differs from plan")
        require_live_owner(self.sql, key, node, seen, seen[0][4])
        self.previous = grant


def start_journal(stack, job_root, otp_dir, blue_release, ports, cookie, certs, cleanup_notes):
    j_root = job_root / "journal"
    j_data = job_root / "journal-store"
    j_root.mkdir(mode=0o700, parents=True)
    j_data.mkdir(mode=0o700, parents=True)
    cfg_path = j_root / "journal_sys.config"
    proplist = [(Atom("imboy_journal"), [
        (Atom("mode"), Atom("single")),
        (Atom("cluster_name"), Atom("imboy_journal")),
        (Atom("ra_system"), Atom("imboy_journal")),
        (Atom("data_dir"), str(j_data)),
        (Atom("required_consumers"), [b"postgres-projector-v1"]),
        (Atom("transport"), {
            Atom("enabled"): True,
            Atom("port"): ports["j_tls"],
            Atom("listen_ip"): (127, 0, 0, 1),
            Atom("certfile"): certs["server_cert"],
            Atom("keyfile"): certs["server_key"],
            Atom("cacertfile"): certs["ca"],
            Atom("roles"): certs["roles"],
        }),
    ])]
    if certs.get("authority"):
        authority = certs["authority"]
        proplist[0][1][-1][1][Atom("role_ops")] = {b"backend": authority.ops}
        proplist[0][1].append((Atom("projection_authority"), authority.root))
        if ci.formal_pair():
            proplist[0][1].append((Atom("projection_deadline"), True))
    # erlang_term treats dict keys via Atom -> map keys become atoms (enabled/port/...).
    prep.write_private(cfg_path, erlang_sys_config(proplist))

    ebins = sorted(p for p in Path(blue_release).glob("lib/*/ebin") if p.is_dir())
    prep.require(any((p / "imboy_journal.app").is_file() for p in ebins),
                 "blue release lacks imboy_journal ebin for dedicated Journal")
    envfile = j_root / "journal.private.env"
    env_lines = [
        f"PATH={otp_dir}/bin:/usr/bin:/bin",
        f"ERL_EPMD_PORT={ports['epmd']}",
        "ERL_AFLAGS=-start_epmd false",
        "ERL_EPMD_ADDRESS=127.0.0.1",
    ]
    if os.environ.get("LD_LIBRARY_PATH"):
        env_lines.append(f"LD_LIBRARY_PATH={os.environ['LD_LIBRARY_PATH']}")
    prep.write_private(envfile, "\n".join(env_lines) + "\n")

    eval_expr = (
        "case application:ensure_all_started(imboy_journal) of "
        "{ok, _} -> ok; {error, _} -> init:stop(1) end, "
        "F = fun Self() -> receive stop -> ok after 5000 -> "
        "case whereis(imboy_journal_sup) of undefined -> init:stop(1); _ -> Self() end end end, F()."
    )
    cfg_base = str(cfg_path)[:-len(".config")]
    argv = [
        str(otp_dir / "bin/erl"), "+S", "2:2", "+SDcpu", "1", "+SDio", "1",
        "-no_dot_erlang", "-noshell", "-name", JOURNAL_NODE, "-setcookie", cookie,
        "-kernel", "inet_dist_use_interface", "{127,0,0,1}",
        "-kernel", "inet_dist_listen_min", str(ports["dist_journal"]),
        "-kernel", "inet_dist_listen_max", str(ports["dist_journal"]),
        "-pa"] + [str(p) for p in ebins] + [
        "-config", cfg_base, "-eval", eval_expr,
    ]
    unit = launch_unit(stack, argv, j_root, envfile, j_root / "journal.private.log", cleanup_notes)
    deadline = time.monotonic() + 60.0
    while time.monotonic() < deadline:
        pid = _unit_main_pid(unit)
        if pid > 0:
            try:
                with socket.create_connection(("127.0.0.1", ports["j_tls"]), timeout=1):
                    return unit, j_data, pid
            except OSError:
                pass
        state = prep.command(["systemctl", "show", unit, "-p", "ActiveState", "--value"],
                             "journal unit active state", timeout=10).strip()
        prep.require(state not in ("failed", "inactive"), "dedicated Journal unit exited during startup")
        time.sleep(0.5)
    raise ValueError("dedicated Journal mTLS listener did not become reachable")


def _find_garage(repo, blue_source):
    pins = json.loads(prep.regular(repo / prep.STOCK_PINS).read_text())["garage"]
    expected = pins["sha256"]
    prep.require(bool(prep.HEX64.fullmatch(expected)), "garage pin sha256 malformed")
    roots = []
    if os.environ.get("PG30_ROOT"):
        roots.append(Path(os.environ["PG30_ROOT"]))
    candidates = [
        *(r / "publisher-payload/payload/garage/garage" for r in roots),
        *(r / "backend-out/garage/garage" for r in roots),
        blue_source.parent / "garage/garage",
        blue_source.parent.parent / "garage/garage",
    ]
    which = shutil.which("garage")
    if which:
        candidates.append(Path(which))
    for cand in candidates:
        if cand.is_file() and not cand.is_symlink():
            if prep.digest(cand) == expected:
                return cand
    raise ValueError("pinned Garage binary not found for loopback S3")


def _machine_beam_sha(release_dir):
    matches = list(Path(release_dir).glob(f"lib/imboy_journal-*/ebin/{MACHINE_MODULE}.beam"))
    prep.require(len(matches) == 1, "release must contain exactly one selected Journal machine beam")
    return prep.digest(matches[0])


def prepare_slot(stack, job_root, label, source_release, sha, node, http_port, dist_port,
                 j_tls_port, pg, pg_keys, garage, slot_cert_key, ca_pem, shared, otp_dir):
    slot_root = job_root / label
    slot_root.mkdir(mode=0o700)
    prep.regular(source_release / "BUILD_FILES.sha256")
    prep.command(["sha256sum", "--quiet", "-c", "BUILD_FILES.sha256"],
                 f"{label} release BUILD_FILES manifest", cwd=source_release,
                 env={"PATH": "/usr/bin:/bin"}, timeout=120)
    pair = shared.get("wip398")
    if pair:
        prep.require(sha == ci.PINS[label][0] and node == f"prod_{sha[:9]}@127.0.0.1",
                     "WIP slot naming base mismatch")
        ci.check_slot(source_release, label, pair["slot_manifests"][label])
    else:
        source_lines = prep.regular(source_release / "delivery-build/source.txt").read_text().splitlines()
        prep.require(bool(source_lines) and source_lines[0] == sha,
                     f"{label} release delivery-build source.txt does not bind expected commit")
        build_env = dict(line.split("=", 1) for line in
                         prep.regular(source_release / "delivery-build/build.env").read_text().splitlines()
                         if "=" in line and not line.startswith("#"))
        prep.require(build_env.get("SOURCE_SHA") == sha
                     and build_env.get("PRODUCT_PROFILE") == "phase1_delivery",
                     f"{label} release delivery-build build.env SOURCE_SHA/profile mismatch")
    release = slot_root / "release"
    shutil.copytree(source_release, release, symlinks=False)
    if pair:
        ci.w.check_release(release)
        prep.require(prep.digest(release / "BUILD_FILES.sha256") == pair["slot_manifests"][label],
                     "copied WIP release changed")

    conf = slot_root / "conf"
    keys_dir = conf / "keys"
    for directory in (keys_dir, slot_root / "data/backend/log/sasl", slot_root / "data/backend/mnesia"):
        directory.mkdir(mode=0o700, parents=True)
    for fname in ("login_rsa_priv.pem", "login_rsa_pub.pem"):
        dest = keys_dir / fname
        shutil.copyfile(shared["rsa_dir"] / fname, dest)
        dest.chmod(0o600)

    app_key, control_key, projector_key = pg_keys
    access, secret, s3_port = garage
    render_env = {
        "PATH": live.NATIVE_OS_PATH,
        "CONF_DIR": str(conf),
        "DATA_DIR": str(slot_root / "data"),
        "API_DOMAIN": "api.pg30.invalid",
        "S3_DOMAIN": "s3.pg30.invalid",
        "FILES_DOMAIN": "files.pg30.invalid",
        "HTTP_PORT": str(http_port),
        "PG_PORT": str(pg["port"]),
        "PG_USER": live.NATIVE_USER,
        "PG_DATABASE": prep.PG_DB,
        "PG_PASSWORD": app_key,
        "GARAGE_ACCESS_KEY": access,
        "GARAGE_SECRET_KEY": secret,
        "GARAGE_REGION": live.REGION,
        "ERLANG_COOKIE": shared["cookie"],
        "APP_TIMEZONE": "Etc/UTC",
        "PRIVATE_BUCKET": live.BUCKETS[0],
        "PUBLIC_BUCKET": live.BUCKETS[1],
        **shared["secrets"],
    }
    renderer = prep.regular(Path(shared["repo"]) / "deploy/native-shell/lib/render.sh")
    prep.command(["bash", "-c", 'source "$1"; render_backend_config "$2" "$3"',
                  "pg30", str(renderer), str(release), str(conf)],
                 f"{label} guarded native renderer", env=render_env, timeout=120)

    version_meta = prep.regular(release / "releases/start_erl.data").read_text().split()
    prep.require(len(version_meta) == 2 and re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9._-]*", version_meta[1]),
                 "copied native release start_erl.data malformed")
    rel_conf = release / "releases" / version_meta[1]
    rendered = prep.regular(conf / "sys.config").read_text()
    prep.require(rendered.count("\n        {listen_ip, {127, 0, 0, 1}},") == 1,
                 "renderer did not bind HTTP to IPv4 loopback")
    scoped = live.scoped_config(rendered, slot_root / "data", pg, app_key, control_key,
                                projector_key, shared["signing"], s3_port)
    scoped = inject_remote_transport(scoped, pg["owner"], j_tls_port, ca_pem,
                                     slot_cert_key[0], slot_cert_key[1])
    authority = shared.get("authority")
    if authority:
        scoped = authority.configure(scoped, node, pg["owner"])
    sys_path = rel_conf / "sys.config"
    prep.regular(sys_path)
    sys_path.unlink()
    prep.write_private(sys_path, scoped)

    vm = build_vm_args(prep.regular(conf / "vm.args").read_text(), node, dist_port)
    if authority:
        vm += f"\n-pa {authority.directory}\n"
    vm_path = rel_conf / "vm.args"
    prep.regular(vm_path)
    vm_path.unlink()
    prep.write_private(vm_path, vm)
    (release / "etc").mkdir(mode=0o700, exist_ok=True)
    if pair:
        prep.write_json(release / "etc/wip398.json", pair)
    else:
        _write_private_replace(release / "etc/source-head", sha + "\n")

    env_lines = (conf / "backend.env").read_text().splitlines()
    parsed = dict(line.split("=", 1) for line in env_lines if line and not line.startswith("#") and "=" in line)
    prep.require(parsed.get("IMBOY_JWT_KEY") == shared["secrets"]["JWT_SECRET"]
                 and parsed.get("IMBOY_POSTGRE_AES_KEY") == shared["secrets"]["POSTGRE_AES_KEY"],
                 "rendered shared secrets do not match backend.env")
    retained = {k: v for k, v in parsed.items() if not k.startswith("IMBOY_PG_")}
    base = f"http://127.0.0.1:{http_port}"
    trust_path = conf / "keys/phase1-plugin-trust.ed25519.pub"
    retained.update({
        "IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES": live.plugin_trust_file(otp_dir / "bin/erl", trust_path),
        "ERL_EPMD_PORT": str(shared["epmd_port"]),
        "ERL_AFLAGS": "-start_epmd false",
        "IMBOY_BASE_URL": base,
        "IMBOY_WS_URL": f"ws://127.0.0.1:{http_port}/api/v1/ws",
        "IMBOY_GARAGE_ENDPOINT": f"http://127.0.0.1:{s3_port}",
        "IMBOY_GARAGE_PUBLIC_ENDPOINT": f"http://127.0.0.1:{s3_port}",
        "IMBOY_AUTO_MIGRATE": "false",
    })
    envfile = conf / "backend.private.env"
    prep.write_private(envfile, "".join(f"{k}={v}\n" for k, v in sorted(retained.items())))

    unit = launch_unit(stack, [release / "bin/imboy", "foreground"], release, envfile,
                       slot_root / "backend.private.log", shared["cleanup_notes"])
    return {
        "slot": label, "node": node, "unit": unit, "release": release, "wip398": pair,
        "manifest_sha256": prep.digest(source_release / "BUILD_FILES.sha256"),
        "http_port": http_port, "base_url": base,
        "ws_url": f"ws://127.0.0.1:{http_port}/api/v1/ws",
    }


# ---------------------------------------------------------------------------
# Business, drain and sampler coroutines (stock controller primitives only)
# ---------------------------------------------------------------------------

async def _safe_close_client(client):
    if client is None:
        return
    try:
        await client.close()
    except BaseException:
        pass  # cleanup-only: WSClient.close re-awaits cancelled reader tasks


async def _ws_handshake_rejection_status(controller_mod, ws_url, tok, signing_key):
    headers = controller_mod.fixture_headers(tok["token"], tok["did"], signing_key)
    client = None
    try:
        client = await controller_mod.connect_fixture_ws(
            ws_url, fixture_tls=None, subprotocols=["imboy-json"],
            additional_headers=headers, open_timeout=8, ping_interval=None,
        )
    except Exception as err:  # handshake refused: inspect status without leaking text
        response = getattr(err, "response", None)
        code = getattr(response, "status_code", None)
        if code is None:
            code = getattr(err, "status_code", None)
        return int(code) if isinstance(code, int) else 0
    if client is not None:
        try:
            await client.close()
        except Exception:
            pass
    return 101


async def _business_async(controller_mod, ws_url, tokens, signing_key, raw_dir, tag):
    alice_tok, bob_tok = tokens["alice"], tokens["bob"]
    mid = new_mid(tag)
    frame = make_frame(alice_tok["uid"], bob_tok["uid"], mid, f"dualslot {tag} text proof")
    alice = bob = alice2 = None
    try:
        alice = controller_mod.WSClient("alice", alice_tok["uid"], alice_tok["did"], alice_tok["token"],
                                        ws_url, raw_dir, signing_key=signing_key)
        bob = controller_mod.WSClient("bob", bob_tok["uid"], bob_tok["did"], bob_tok["token"],
                                      ws_url, raw_dir, signing_key=signing_key)
        await alice.connect()
        await bob.connect()
        mark_b = bob.mark()
        reply, _ = await controller_mod.req_reply(alice, frame, mid, REPLY_TIMEOUT_S)
        ok, _why = controller_mod.is_accepted_reply(reply, "c2c_send", {"msg_id": mid})
        prep.require(ok, "A2 C2C send not accepted via Nginx domain")
        conv_seq = reply.get("conv_seq")
        deliv = await controller_mod.wait_delivery(bob, mid, REPLY_TIMEOUT_S, mark_b,
                                                   expect_from=str(alice_tok["uid"]),
                                                   expect_to=str(bob_tok["uid"]))
        prep.require(deliv is not None, "A2 delivery did not reach bob via Nginx domain")
        conf, _ = await controller_mod.send_client_ack(bob, "C2C", mid, bob.did, REPLY_TIMEOUT_S)
        ack_ok = bool(conf and controller_mod.is_confirm(conf, mid)
                      and not controller_mod.is_ack_error(conf, mid))
        prep.require(ack_ok, "A4 client ACK not confirmed")
        # Retry the identical frame on a genuinely different WS connection.
        await _safe_close_client(alice)
        alice2 = controller_mod.WSClient("alice_retry", alice_tok["uid"], alice_tok["did"], alice_tok["token"],
                                         ws_url, raw_dir, signing_key=signing_key)
        await alice2.connect()
        again, _ = await controller_mod.req_reply(alice2, dict(frame), mid, REPLY_TIMEOUT_S)
        replayed, _why2 = controller_mod.is_accepted_reply(again, "c2c_send", {"msg_id": mid})
        same_seq = bool(replayed and again.get("conv_seq") == conv_seq)
        idem_rej = controller_mod.is_rejected_reply(again)
        prep.require(same_seq or idem_rej, "same-msg_id retry neither idempotent nor replay-equal")
        return frame, conv_seq, {
            "a2_send_ok": True, "a3_attempts": 2, "a4_ack_confirmed": True,
            "same_conv_seq": same_seq, "idempotent_rejected": idem_rej,
            "a2_message_id": mid,
        }
    finally:
        for c in (alice, bob, alice2):
            await _safe_close_client(c)


async def _cross_slot_retry_async(controller_mod, ws_url, tokens, signing_key, raw_dir, frame, pre_conv_seq, tag):
    tok = tokens["alice"]
    mid = frame["id"]
    safe_role = re.sub(r"[^a-zA-Z0-9_]", "_", tag)[:24] or "x"
    client = controller_mod.WSClient(f"alice_{safe_role}", tok["uid"], tok["did"], tok["token"],
                                     ws_url, raw_dir, signing_key=signing_key)
    try:
        await client.connect()
        try:
            again, _ = await controller_mod.req_reply(client, dict(frame), mid, REPLY_TIMEOUT_S)
        except Exception:
            again = None
        replayed = bool(again and controller_mod.is_accepted_reply(again, "c2c_send", {"msg_id": mid})[0])
        same_seq = bool(replayed and isinstance(pre_conv_seq, int)
                        and again.get("conv_seq") == pre_conv_seq)
        idem_rej = controller_mod.is_rejected_reply(again)
        prep.require(same_seq or idem_rej, "cross-slot retry neither same conv_seq nor idempotently rejected")
        return {"cross_slot_retry_ok": True, "same_conv_seq": same_seq,
                "idempotent_rejected": idem_rej}
    finally:
        await _safe_close_client(client)


async def _drain_async(controller_mod, slot_node, direct_ws, direct_http, tokens,
                       signing_key, raw_dir, otp_dir, epmd_port, cookie, tag):
    alice_tok, bob_tok = tokens["alice"], tokens["bob"]
    alice = bob = None
    try:
        alice = controller_mod.WSClient("alice_drain", alice_tok["uid"], alice_tok["did"], alice_tok["token"],
                                        direct_ws, raw_dir, signing_key=signing_key)
        bob = controller_mod.WSClient("bob_drain", bob_tok["uid"], bob_tok["did"], bob_tok["token"],
                                      direct_ws, raw_dir, signing_key=signing_key)
        await alice.connect()
        await bob.connect()
        mid_ack = new_mid(tag + "a")
        pre_frame = make_frame(alice_tok["uid"], bob_tok["uid"], mid_ack, "pre-drain in-flight ack message")
        mark_b = bob.mark()
        reply, _ = await controller_mod.req_reply(alice, pre_frame, mid_ack, REPLY_TIMEOUT_S)
        ok, _ = controller_mod.is_accepted_reply(reply, "c2c_send", {"msg_id": mid_ack})
        prep.require(ok, "pre-drain message was not accepted")
        deliv = await controller_mod.wait_delivery(bob, mid_ack, REPLY_TIMEOUT_S, mark_b,
                                                   expect_from=str(alice_tok["uid"]),
                                                   expect_to=str(bob_tok["uid"]))
        prep.require(deliv is not None, "pre-drain delivery did not reach established direct socket")

        # Drain via lifecycle env only: listeners stay up, unit is never stopped.
        await asyncio.to_thread(set_lifecycle, otp_dir, epmd_port, cookie, slot_node, "draining")

        st_rz, body_rz = await asyncio.to_thread(_http_json, direct_http + "/readyz", 5.0)
        readyz_503 = (st_rz == 503 and isinstance(body_rz, dict) and body_rz.get("node") == slot_node)
        st_mw, _body_mw = await asyncio.to_thread(_http_json, direct_http + "/api/v1/app/manifest", 5.0)
        http_503 = (st_mw == 503)
        hs_status = await _ws_handshake_rejection_status(controller_mod, direct_ws, tokens["carol"], signing_key)

        conf, _ = await controller_mod.send_client_ack(bob, "C2C", mid_ack, bob.did, REPLY_TIMEOUT_S)
        ack_confirmed = bool(conf and controller_mod.is_confirm(conf, mid_ack)
                             and not controller_mod.is_ack_error(conf, mid_ack))

        mid_new = new_mid(tag + "w")
        new_frame = make_frame(alice_tok["uid"], bob_tok["uid"], mid_new, "post-drain non-ack write")
        exc = None
        try:
            await controller_mod.req_reply(alice, new_frame, mid_new, 8)
        except Exception as err:
            exc = err
        deadline = time.monotonic() + 8.0
        while not alice.closed and time.monotonic() < deadline:
            await asyncio.sleep(0.1)
        close_code = _close_code(exc, alice)
        write_1012 = (close_code == 1012)

        result = {
            "old_drain_readyz_503": readyz_503,
            "old_drain_http_503": http_503,
            "old_drain_new_ws_refused_503": hs_status == 503,
            "old_drain_ack_confirmed": ack_confirmed,
            "old_drain_new_write_1012": write_1012,
        }
        prep.require(all(v is True for v in result.values()), "slot drain contract failed")
        return result
    finally:
        for c in (alice, bob):
            await _safe_close_client(c)


# ---------------------------------------------------------------------------
# Owned Nginx ingress (loopback only, master PID/starttime witness across reloads)
# ---------------------------------------------------------------------------

class NginxIngress:
    def __init__(self, job_root, http_port):
        self.http_port = http_port
        self.prefix = job_root / "nginx-prefix"
        self.conf_path = self.prefix / "nginx.conf"
        for sub in ("logs", "tmp/client_body", "tmp/proxy", "tmp/fastcgi", "tmp/uwsgi", "tmp/scgi"):
            (self.prefix / sub).mkdir(mode=0o755, parents=True)
        self.user_name = pwd.getpwuid(os.getuid()).pw_name
        prep.require(bool(re.fullmatch(r"[a-z_][a-z0-9_-]*", self.user_name)), "unsafe nginx user name")
        self.master_pid = None
        self.master_starttime = None

    def _base_args(self, conf):
        return ["sudo", "-n", "nginx", "-c", str(conf), "-p", str(self.prefix) + "/"]

    def test_conf(self, conf=None):
        target = conf or self.conf_path
        run = subprocess.run(self._base_args(target) + ["-t"], capture_output=True,
                             timeout=20, check=False)
        return run.returncode

    def start(self, stack, initial_http):
        prep.write_private(self.conf_path, nginx_config_text(self.http_port, initial_http, self.user_name, self.prefix))
        prep.require(self.test_conf() == 0, "initial owned nginx -t failed")
        prep.command(self._base_args(self.conf_path), "owned nginx start", timeout=20)
        pid_file = self.prefix / "nginx.pid"
        pid = 0
        for _ in range(40):
            if pid_file.is_file():
                text = pid_file.read_text().strip()
                if text.isdigit():
                    pid = int(text)
                    break
            time.sleep(0.25)
        prep.require(pid > 0 and Path(f"/proc/{pid}").is_dir(), "nginx master PID not observed")
        self.master_pid = pid
        self.master_starttime = _proc_starttime(pid)

        def stop_nginx():
            try:
                if pid_file.is_file() and pid_file.read_text().strip() == str(self.master_pid):
                    subprocess.run(self._base_args(self.conf_path) + ["-s", "quit"],
                                   capture_output=True, timeout=20, check=False)
            except Exception:
                pass
        stack.callback(stop_nginx)
        return self.master_pid

    def switch(self, target_http):
        new_text = nginx_config_text(self.http_port, target_http, self.user_name, self.prefix)
        _atomic_write_private(self.conf_path, new_text)
        prep.require(self.test_conf() == 0, "cutover nginx -t failed")
        prep.command(self._base_args(self.conf_path) + ["-s", "reload"], "owned nginx reload", timeout=20)

    def assert_master_unchanged(self):
        pid_file = self.prefix / "nginx.pid"
        current_pid = int(pid_file.read_text().strip()) if pid_file.is_file() and pid_file.read_text().strip().isdigit() else 0
        unchanged = (
            current_pid == self.master_pid and self.master_pid is not None
            and Path(f"/proc/{self.master_pid}").is_dir()
            and _proc_starttime(self.master_pid) == self.master_starttime
        )
        prep.require(unchanged, "owned Nginx master PID or starttime changed across reloads")
        return True


def require_negative_controls(controls):
    required = {"cutover_negative_nginx_t_refused", "ingress_preserved",
                "read_only_op_allowed_contract_false", "read_only_mtls_write_rejected"}
    prep.require(isinstance(controls, dict) and set(controls) == required
                 and all(value is True for value in controls.values()), "dual negative controls incomplete")


def _bad_nginx_negative(ingress, domain_base, expected_active_node):
    bad_conf = ingress.prefix / "bad-cutover.private.conf"
    bad_text = nginx_config_text(ingress.http_port, 1, ingress.user_name, ingress.prefix)
    _atomic_write_private(bad_conf, bad_text.replace(
        "server 127.0.0.1:1;", "server 127.0.0.1:1 invalid_directive;"))
    run = subprocess.run(ingress._base_args(bad_conf) + ["-t"], capture_output=True,
                         timeout=20, check=False)
    refused = (run.returncode != 0)
    st, body = _http_json(domain_base + "/readyz", 5.0)
    preserved = (st == 200 and isinstance(body, dict) and body.get("node") == expected_active_node)
    ingress.assert_master_unchanged()
    prep.require(refused and preserved, "bad Nginx config negative control failed")
    return {"cutover_negative_nginx_t_refused": True, "ingress_preserved": True}


def _read_only_mtls_negative(otp_dir, blue_release, ports, certs):
    ebins = sorted(p for p in Path(blue_release).glob("lib/*/ebin") if p.is_dir())
    port = ports["j_tls"]
    body = (
        "application:ensure_all_started(ssl), "
        f"Opts = [{{verify, verify_peer}}, {{cacertfile, {erlang_term(certs['ca'])}}}, "
        f"{{certfile, {erlang_term(certs['ro_cert'])}}}, {{keyfile, {erlang_term(certs['ro_key'])}}}, "
        '{server_name_indication, "localhost"}, {versions, [\'tlsv1.3\', \'tlsv1.2\']}, '
        "{active, false}, {packet, raw}, {mode, binary}], "
        f"{{ok, Sock}} = ssl:connect(\"127.0.0.1\", {port}, Opts, 8000), "
        'Key = {user, <<"dualslot_ro_neg">>, 990777}, '
        'Line = msg_journal_transport_codec:request(<<"ro-neg-1">>, set_lease_fence, [Key, 99, active, 2000]), '
        "ok = ssl:send(Sock, Line), "
        "{ok, Resp} = ssl:recv(Sock, 0, 8000), "
        "Decoded = json:decode(Resp), "
        'case Decoded of #{<<"ok">> := false, <<"error">> := <<"forbidden_for_role">>} -> ok; '
        "_ -> erlang:error(unexpected_read_only_reply) end, "
        "catch ssl:close(Sock), "
        'false = imboy_journal_transport:op_allowed(<<"read_only">>, <<"set_lease_fence">>, #{}), '
        'io:format("ro_negative_ok~n"), halt(0)'
    )
    env = erl_probe_env(otp_dir, ports["epmd"])
    args = [str(Path(otp_dir) / "bin/erl"), "+S", "2:2", "-noshell", "-pa"] + [str(p) for p in ebins] + ["-eval", body]
    out = prep.command(args, "read-only mTLS role wire write negative", env=env, timeout=25)
    prep.require(out.strip() == "ro_negative_ok", "read-only mTLS write was not rejected on the wire")
    return {"read_only_op_allowed_contract_false": True, "read_only_mtls_write_rejected": True}


def _stored_copies(sql_run, mid, from_uid, to_uid):
    prep.require(bool(MID_RE.fullmatch(mid)), "invalid message id for count query")
    q = (f"SELECT count(*) FROM public.msg_c2c WHERE msg_id='{mid}' "
         f"AND from_id={int(from_uid)} AND to_id={int(to_uid)}")
    lines = [ln.strip() for ln in str(sql_run(q)).splitlines() if ln.strip()]
    prep.require(len(lines) == 1 and lines[0].isdigit() and len(lines[0]) <= 8,
                 "stored count query did not return one bounded integer")
    return int(lines[0])


def _poll_stored_once(sql_run, mid, from_uid, to_uid, timeout_s=RETRY_POLL_TIMEOUT_S):
    started = time.monotonic()
    deadline = started + timeout_s
    while True:
        stored = _stored_copies(sql_run, mid, from_uid, to_uid)
        prep.require(stored in (0, 1), f"stored copies exceeded 1 for {mid}")
        if stored == 1:
            elapsed = time.monotonic() - started
            prep.require(elapsed <= CATCHUP_BUDGET_S, "projection catch-up exceeded 600s budget")
            return {"a3_stored_copies": 1, "catchup_wall_s": round(elapsed, 3)}
        prep.require(time.monotonic() < deadline, "stored copy count did not reach 1 within bounded poll")
        time.sleep(0.25)


# ---------------------------------------------------------------------------
# Evidence 1: pre-cutover Nginx persistent socket in-flight device ACK
# ---------------------------------------------------------------------------

def _ws_is_open(client):
    return bool(client is not None and not client.closed and client.ws is not None
                and getattr(client.ws, "close_code", None) is None)


def _ws_local_port(client):
    ws = getattr(client, "ws", None)
    transport = getattr(ws, "transport", None)
    if transport is None:
        transport = getattr(getattr(ws, "protocol", None), "transport", None)
    if transport is None:
        return None
    sockname = transport.get_extra_info("sockname")
    if isinstance(sockname, tuple) and len(sockname) >= 2 and isinstance(sockname[1], int):
        return sockname[1]
    return None


def _live_identity(client, identity):
    ws, transport, reader = identity
    return (_ws_is_open(client) and client.ws is ws and ws.transport is transport
            and not transport.is_closing() and client.reader_task is reader
            and reader.get_loop() is asyncio.get_running_loop() and not reader.done())


def _identity(client):
    return client.ws, client.ws.transport, client.reader_task


def _product_probe(binding):
    if not ci.formal_pair():
        return ""
    contract = (binding or {}).get("product_contract", {})
    expected = contract.get("contract_hash")
    prep.require(contract.get("manifest_sha256") == ci.pro_manifest_pin()
                 and isinstance(expected, str) and re.fullmatch(r"sha256:[0-9a-f]{64}", expected),
                 "missing reviewed runtime feature contract")
    # compiled(rtc) may be true for an unselected runtime domain.
    return (f', <<"{expected}">> = rpc:call(N, imboy_feature, manifest_hash, [], 5000), '
            'Fs = rpc:call(N, imboy_feature, compiled_features, [], 5000), '
            'true = lists:member(rtc, Fs)')


def _loaded_beam_body(node, modules):
    return (f"N = '{node}', "
            "lists:foreach(fun(M) -> "
            "{file, Path} = rpc:call(N, code, is_loaded, [M], 5000), "
            "{M, Bytes, Path} = rpc:call(N, code, get_object_code, [M], 5000), "
            "{ok, {M, MD}} = beam_lib:md5(Bytes), "
            "MD = rpc:call(N, M, module_info, [md5], 5000), "
            'io:format("~s~n", [binary:encode_hex(crypto:hash(sha256, Bytes), lowercase)]) '
            "end, [" + ",".join(modules) + "])")


FORMAL_JOURNAL_MODULES = ("imboy_journal_decision_machine", "imboy_journal_projection_decision",
                          "imboy_journal_wal_machine")


def loaded_journal_beams(blue, green, otp_dir, epmd_port, cookie):
    """After the first projection, verify the delegated decision and WAL code as well as v63."""
    modules = FORMAL_JOURNAL_MODULES
    expected = {}
    for release in (blue, green):
        for mod in modules:
            paths = list(Path(release).glob(f"lib/imboy_journal-*/ebin/{mod}.beam"))
            prep.require(len(paths) == 1, f"missing or ambiguous Journal module {mod}")
            sha = prep.digest(prep.regular(paths[0]))
            prep.require(expected.setdefault(mod, sha) == sha, f"Journal module differs between slots: {mod}")
    body = _loaded_beam_body(JOURNAL_NODE, modules)
    observed = remote_eval(otp_dir, epmd_port, cookie, JOURNAL_NODE, body).splitlines()
    prep.require(len(observed) == len(modules), "incomplete Journal runtime evidence")
    for mod, sha in zip(modules, observed):
        prep.require(expected[mod] == sha, f"loaded Journal module differs: {mod}")
    return expected


def _loaded_wip(slot, otp_dir, epmd_port, cookie):
    modules = ci.runtime_modules()
    library = slot["release"] / "lib"
    expected = {}
    for mod in modules:
        paths = list(library.glob(f"imboy-*/ebin/{mod}.beam"))
        prep.require(len(paths) == 1, "missing WIP runtime module")
        expected[mod] = prep.digest(paths[0])
    body = _loaded_beam_body(slot["node"], modules)
    body += _product_probe(slot.get("wip398"))
    observed = remote_eval(otp_dir, epmd_port, cookie, slot["node"], body).splitlines()
    prep.require(observed == list(expected.values()), "loaded WIP BEAM mismatch")
    return expected


def _slot_artifact(slot, otp_dir, epmd_port, cookie):
    """Bind the observed Nginx upstream listener to the running release, not /readyz."""
    node = slot["node"]
    prep.require(node in SLOT_PINS, "unexpected slot")
    body = (f"N = '{node}', N = rpc:call(N, erlang, node, [], 5000), "
            "Pid = rpc:call(N, os, getpid, [], 5000), "
            "Beam = rpc:call(N, code, which, [imboy_app], 5000), "
            'io:format("~s|~s~n", [Pid, Beam])')
    pid, beam = remote_eval(otp_dir, epmd_port, cookie, node, body).strip().split("|")
    prep.require(pid.isdigit() and _unit_membership_verified(slot["unit"], int(pid)),
                 "slot node is not in the launched service")
    release = slot["release"].resolve()
    path = Path(beam)
    if not path.is_absolute():
        path = Path(f"/proc/{pid}/cwd") / path
    prep.require(path.resolve(strict=True).is_relative_to(release / "lib")
                 and path.name == "imboy_app.beam", "running code outside bound release")
    addr = f"0100007F:{slot['http_port']:04X}"
    listeners = [row[9] for row in map(str.split, Path("/proc/net/tcp").read_text().splitlines())
                 if len(row) >= 10 and row[1] == addr and row[3] == "0A"]
    prep.require(len(listeners) == 1, "ambiguous loopback listener")
    for fd in Path(f"/proc/{pid}/fd").iterdir():
        try:
            if os.readlink(fd) == f"socket:[{listeners[0]}]":
                break
        except FileNotFoundError:
            continue
    else:
        raise ValueError("observed upstream not owned by node")
    if slot.get("wip398"):
        desc = json.loads(prep.regular(release / "delivery-build/slot.json").read_text())
        sha = desc["base_sha"]
        row = slot["wip398"]["slot_manifests"][slot["slot"]]
        prep.require(row == slot["manifest_sha256"] and desc["slot"] == slot["slot"]
                     and desc["source_sha256"] == ci.source_sha(slot["slot"])
                     and slot["wip398"]["sources"] == ci.sources(), "WIP runtime identity mismatch")
    else:
        sha = prep.regular(release / "delivery-build/source.txt").read_text().splitlines()[0]
    digest = prep.digest(release / "BUILD_FILES.sha256")
    prep.require(sha == SLOT_PINS[node] and digest == slot["manifest_sha256"],
                 "running slot artifact differs from verified build")
    return {"node": node, "sha": sha, "manifest_sha256": digest, "pid": int(pid)}


async def _ws_route(client, slots, attest):
    # Both headers are set by our Nginx on this specific Upgrade response.
    headers = client.ws.response.headers
    upstream = headers["X-PG30-Upstream"]
    cid = headers["X-PG30-Connection"]
    matches = [s for s in slots if upstream == f"127.0.0.1:{s['http_port']}"]
    prep.require(len(matches) == 1 and re.fullmatch(r"[0-9]+:[0-9]+", cid),
                 "missing or ambiguous Nginx WebSocket binding")
    peer = client.ws.transport.get_extra_info("peername")
    prep.require(peer[0] == "127.0.0.1", "WS left loopback")
    proof = await asyncio.to_thread(attest, matches[0])
    return {**proof, "upstream_port": matches[0]["http_port"], "connection_id": cid,
            "entry_port": peer[1], "local_port": _ws_local_port(client)}


async def _inflight_transition(mod, url, tokens, key, raw_dir, tag, old, new,
                               switch, drain, attest, sql_run, tenant):
    """One loop, two one-shot connects. No reconnect iterator or retry on disconnect."""
    bob = probe = None
    events = []
    try:
        bob, mid, facts = await _inflight_open_and_deliver_async(
            mod, url, tokens, key, raw_dir, tag)
        original = facts.pop("identity")
        events.append("delivered_unacked")
        before = await _ws_route(bob, (old, new), attest)
        intact = _live_identity(bob, original)
        events.append("reload_started")
        summary = await switch()
        events.append("reload_completed")
        facts["socket_open_after_reload_cutover"] = _live_identity(bob, original)
        tok = tokens["alice"]
        probe = mod.WSClient("cutover_probe", tok["uid"], tok["did"], tok["token"],
                             url, raw_dir, signing_key=key)
        await probe.connect()
        other = _identity(probe)
        after = await _ws_route(probe, (old, new), attest)
        events.append("new_ws_observed")
        # A 101 or pong alone does not demonstrate an authenticated business path.
        probe_mid = new_mid(tag + "new")
        frame = make_frame(tok["uid"], tokens["bob"]["uid"], probe_mid, "post-reload route probe")
        reply, _ = await mod.req_reply(probe, frame, probe_mid, REPLY_TIMEOUT_S)
        accepted, _ = mod.is_accepted_reply(reply, "c2c_send", {"msg_id": probe_mid})
        if accepted:
            events.append("new_send_accepted")
            facts.update(probe_msg_id=probe_mid, probe_conv_seq=reply["conv_seq"])
        both_live = _live_identity(bob, original) and _live_identity(probe, other)
        # Release Alice before the independent overlap burst uses her device.
        await _safe_close_client(probe)
        probe = None
        facts.update(old_route=before, new_route=after, old_slot_node=old["node"],
                     target_node=new["node"], nginx_node_before=before["node"],
                     nginx_node_after_cutover=after["node"], events=events,
                     independent_live_ws=both_live, entry_port=urlsplit(url).port)
        facts["old_slot_drain_readyz_503"] = await drain()
        events.append("drain_checked")
        target = expected_ack_target(tokens["alice"]["uid"], tokens["alice"]["did"], mid)
        count, _ = await asyncio.to_thread(_query_receipt, sql_run, tokens["bob"], target, tenant)
        facts["pre_ack_receipt_count"] = count
        premature = any(mod.is_confirm(f, mid) or mod.is_ack_error(f, mid) for f in bob.frames)
        facts["no_ack_before_drain"] &= count == 0 and bob.send_count == 0 and not premature
        facts["continuous_reader"] = intact and _live_identity(bob, original)
        facts = await _complete_inflight_ack_async(mod, bob, mid, facts, tokens, sql_run, tenant)
        stored = await asyncio.to_thread(_poll_stored_once, sql_run, mid,
                                         tokens["alice"]["uid"], tokens["bob"]["uid"])
        facts["stored_message_copies"] = stored["a3_stored_copies"]
        facts["continuous_reader"] &= _live_identity(bob, original)
        facts["ack_error_seen"] |= any(mod.is_ack_error(f, mid) for f in bob.frames)
        events.append("persistence_checked")
        return summary, evaluate_inflight_ack(facts)
    finally:
        await _safe_close_client(probe)
        await _safe_close_client(bob)


def _query_receipt(sql_run, tok, target, tenant):
    # Migration 324 stores the three identifiers as bytea. Count all matching
    # targets, then require the sole row to match this fixture and device.
    did = str(tok["did"])
    prep.require(DID_CHARSET_RE.fullmatch(did) and TARGET_EVENT_RE.fullmatch(target)
                 and re.fullmatch(r"pg30v53-act-[0-9a-f]{16}", tenant), "invalid receipt identity")
    q = ("SELECT count(*),count(*) FILTER (WHERE "
         f"device_id=convert_to('{did}','UTF8') AND tenant_id=convert_to('{tenant}','UTF8')) "
         f"FROM public.c2c_device_receipt WHERE user_id={int(tok['uid'])} "
         f"AND target_event_id=convert_to('{target}','UTF8')")
    result = str(sql_run(q)).strip()
    prep.require(re.fullmatch(r"[0-9]{1,6}\|[0-9]{1,6}", result), "malformed receipt counts")
    count, matched = map(int, result.split("|"))
    prep.require(matched <= count, "inconsistent receipt counts")
    return count, matched == 1


async def _inflight_open_and_deliver_async(controller_mod, domain_ws, tokens,
                                           signing_key, raw_dir, tag):
    """Open Bob via Nginx and transfer the unacknowledged socket to the same loop."""
    prep.require(domain_ws.startswith("ws://127.0.0.1:"), "in-flight WS must use loopback Nginx URL")
    alice_tok, bob_tok = tokens["alice"], tokens["bob"]
    sender = bob = None
    try:
        sender = controller_mod.WSClient("inflight_sender", alice_tok["uid"], alice_tok["did"],
                                         alice_tok["token"], domain_ws, raw_dir, signing_key=signing_key)
        bob = controller_mod.WSClient("inflight_bob_nginx", bob_tok["uid"], bob_tok["did"],
                                      bob_tok["token"], domain_ws, raw_dir, signing_key=signing_key)
        await sender.connect()
        await bob.connect()
        identity = _identity(bob)
        mid = new_mid(tag)
        frame = make_frame(alice_tok["uid"], bob_tok["uid"], mid, "pre-cutover in-flight ACK target")
        mark_b = bob.mark()
        reply, _ = await controller_mod.req_reply(sender, frame, mid, REPLY_TIMEOUT_S)
        ok, _ = controller_mod.is_accepted_reply(reply, "c2c_send", {"msg_id": mid})
        prep.require(ok, "in-flight pre-cutover message not accepted via Nginx")
        deliv = await controller_mod.wait_delivery(bob, mid, REPLY_TIMEOUT_S, mark_b,
                                                   expect_from=str(alice_tok["uid"]),
                                                   expect_to=str(bob_tok["uid"]))
        prep.require(deliv is not None, "in-flight message was not delivered before cutover")
        no_ack = not any(
            controller_mod.is_confirm(f, mid) or controller_mod.is_ack_error(f, mid)
            for f in bob.frames
        )
        prep.require(no_ack, "in-flight message unexpectedly ACKed before cutover")
        local_port = _ws_local_port(bob)
        prep.require(isinstance(local_port, int) and local_port > 1024,
                     "could not read local TCP port of persistent Nginx WS")
        result = (bob, mid, {
            "delivered_before_cutover": True,
            "no_ack_before_drain": True,
            "local_port_before": local_port,
            "identity": identity,
            "msg_id": mid,
            "sender_uid": alice_tok["uid"],
            "sender_did": alice_tok["did"],
            "receiver_device_id": bob_tok["did"],
        })
        bob = None  # ownership transferred to caller; caller closes in finally
        return result
    finally:
        for c in (sender, bob):
            await _safe_close_client(c)


async def _complete_inflight_ack_async(controller_mod, bob, mid, facts, tokens, sql_run, tenant):
    """On the SAME pre-cutover Nginx socket, while the old slot is draining, ACK msg."""
    bob_tok = tokens["bob"]
    bob_did = str(bob_tok["did"])
    prep.require(bool(DID_CHARSET_RE.fullmatch(bob_did)), "bob device id outside safe charset")
    out = dict(facts)
    out["socket_open_before_ack"] = _ws_is_open(bob)
    out["local_port_after"] = _ws_local_port(bob)
    conf = replay = None
    if (out["socket_open_before_ack"] and out["local_port_after"] == out["local_port_before"]
            and out["continuous_reader"] and out["independent_live_ws"] and _bound_routes(out)
            and out.get("probe_conv_seq") and out["probe_msg_id"] != mid
            and out["old_slot_drain_readyz_503"] and out["no_ack_before_drain"]):
        from websockets.exceptions import ConnectionClosed
        try:
            out["events"].append("ack_attempt")
            conf, _ = await controller_mod.send_client_ack(bob, "C2C", mid, bob_did, REPLY_TIMEOUT_S)
            if controller_mod.is_confirm(conf, mid):
                out["events"].append("confirmed")
                out["events"].append("replay_attempt")
                replay, _ = await controller_mod.send_client_ack(bob, "C2C", mid, bob_did, REPLY_TIMEOUT_S)
                if controller_mod.is_confirm(replay, mid):
                    out["events"].append("replay_confirmed")
        except (ConnectionClosed, OSError, asyncio.TimeoutError):
            pass  # Unconfirmed attempts cannot attest a socket.
    out["device_ack_count"] = bob.send_count
    out["ack_error_seen"] = any(controller_mod.is_ack_error(f, mid) for f in bob.frames)
    out["ack_confirm_received"] = bool(conf and controller_mod.is_confirm(conf, mid))
    out["ack_replay_confirm_received"] = bool(replay and controller_mod.is_confirm(replay, mid))
    out["same_msg_id_verified"] = bool(
        out["ack_confirm_received"] and out["ack_replay_confirm_received"]
        and conf.get("id") == mid and conf.get("in_reply_to") == mid
        and replay.get("id") == mid and replay.get("in_reply_to") == mid
    )
    target = expected_ack_target(tokens["alice"]["uid"], tokens["alice"]["did"], mid)
    # Poll c2c_device_receipt for exact canonical target (projector c2cack lane commits async).
    count, dev_ok = 0, False
    deadline = time.monotonic() + RETRY_POLL_TIMEOUT_S
    while True:
        count, dev_ok = await asyncio.to_thread(_query_receipt, sql_run, bob_tok, target, tenant)
        if count or not out["ack_confirm_received"] or time.monotonic() >= deadline:
            break
        await asyncio.sleep(0.5)
    out["pg_receipt_row_count"] = count
    out["pg_receipt_target_matches"] = count == 1
    out["pg_device_id_matches"] = dev_ok if count == 1 else False
    return out


# ---------------------------------------------------------------------------
# Evidence 2: overlap-window projector commit attribution and lease-owner probe
# ---------------------------------------------------------------------------

def projector_slot_snapshot(otp_dir, epmd_port, cookie, slot_node):
    body = (
        f"N = '{slot_node}', "
        "Pid = rpc:call(N, erlang, whereis, [msg_journal_projector], 5000), "
        "S = rpc:call(N, msg_journal_projector, status, [], 10000), "
        "{ok, Lc} = rpc:call(N, application, get_env, [imboy, lifecycle], 5000), "
        "IsMap = is_map(S), "
        "B = case IsMap of true -> maps:get(projected_batches, S, 0); false -> 0 end, "
        "B0 = case is_integer(B) andalso B >= 0 of true -> B; false -> 0 end, "
        "H = case IsMap andalso maps:get(halted, S, true) of true -> 1; false -> 0 end, "
        "OV = case IsMap andalso maps:get(ownership_verified, S, false) of true -> 1; false -> 0 end, "
        "Rn = case IsMap andalso maps:get(running, S, false) of true -> 1; false -> 0 end, "
        "LK = case IsMap andalso (maps:is_key(lease_generation, S) orelse maps:is_key(lease_epoch, S) "
        "orelse maps:is_key(owner_node, S)) of true -> 1; false -> 0 end, "
        "P1 = case is_pid(Pid) of true -> 1; false -> 0 end, "
        'io:format("proj_snap|~B|~B|~B|~B|~B|~B|~s~n", [P1, B0, H, OV, Rn, LK, Lc])'
    )
    return parse_projector_snapshot_line(remote_eval(otp_dir, epmd_port, cookie, slot_node, body))


def _projector_attempt(otp_dir, epmd_port, cookie, slot_node, partition_key):
    prep.require(bool(PART_KEY_RE.fullmatch(partition_key)), "unsafe partition for run_partition_once")
    body = (
        f"N = '{slot_node}', P = <<\"{partition_key}\">>, "
        "R = rpc:call(N, msg_journal_projector, run_partition_once, [P], 20000), "
        "case R of ok -> io:format(\"run_ok~n\"); {ok, _} -> io:format(\"run_ok~n\"); "
        '{error, not_projection_owner} -> io:format("non_owner~n"); '
        "Other -> io:format(\"run_err~n\", []) end"
    )
    try:
        out = remote_eval(otp_dir, epmd_port, cookie, slot_node, body, timeout=35).strip()
    except ValueError:
        return "unconfirmed"
    return out if out in ("run_ok", "non_owner") else "unconfirmed"


def slot_pg_client_ports(unit, fallback_pid, pg_port):
    """Collect established TCP local ports to pg_port belonging to a slot unit's processes."""
    inodes = set()
    for pid in _unit_cgroup_pids(unit, fallback_pid or _unit_main_pid(unit)):
        fd_dir = Path(f"/proc/{pid}/fd")
        try:
            entries = list(fd_dir.iterdir())
        except OSError:
            continue
        for entry in entries:
            try:
                target = os.readlink(entry)
            except OSError:
                continue
            if target.startswith("socket:[") and target.endswith("]"):
                digits = target[8:-1]
                if digits.isdigit():
                    inodes.add(int(digits))
    if not inodes:
        return []
    try:
        tcp_text = Path("/proc/net/tcp").read_text()
    except OSError:
        return []
    return pg_client_ports_from_proc_tcp(tcp_text, inodes, pg_port)


def _install_checkpoint_audit(admin_sql):
    admin_sql(f"""
DROP TRIGGER IF EXISTS {AUDIT_TRIGGER} ON {CHECKPOINT_TABLE};
DROP FUNCTION IF EXISTS {AUDIT_FUNCTION}();
DROP TABLE IF EXISTS {AUDIT_TABLE};
CREATE TABLE {AUDIT_TABLE} (
  seq_id bigserial PRIMARY KEY,
  consumer_id text NOT NULL,
  partition_key text NOT NULL,
  old_seq bigint NOT NULL,
  new_seq bigint NOT NULL,
  client_port integer,
  commit_xid xid8 NOT NULL DEFAULT pg_current_xact_id()
);
CREATE FUNCTION {AUDIT_FUNCTION}() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, public AS $$
BEGIN
  INSERT INTO {AUDIT_TABLE}
    (consumer_id, partition_key, old_seq, new_seq, client_port)
  VALUES (NEW.consumer_id, NEW.partition_key, OLD.last_partition_seq,
          NEW.last_partition_seq, inet_client_port());
  RETURN NEW;
END;
$$;
CREATE TRIGGER {AUDIT_TRIGGER} AFTER UPDATE ON {CHECKPOINT_TABLE}
  FOR EACH ROW EXECUTE FUNCTION {AUDIT_FUNCTION}();
""")


def _drop_checkpoint_audit(admin_sql):
    admin_sql(f"""
DROP TRIGGER IF EXISTS {AUDIT_TRIGGER} ON {CHECKPOINT_TABLE};
DROP FUNCTION IF EXISTS {AUDIT_FUNCTION}();
DROP TABLE IF EXISTS {AUDIT_TABLE};
""")
    left = admin_sql(f"SELECT CASE WHEN to_regclass('{AUDIT_TABLE}') IS NULL THEN 'clean' ELSE 'dirty' END")
    prep.require(left.strip() == "clean", "audit table cleanup not verified")


def _checkpoint_max_seq(admin_sql):
    out = admin_sql(f"SELECT COALESCE(MAX(seq_id), 0) FROM {AUDIT_TABLE}").strip()
    prep.require(out.isdigit() and len(out) <= 18, "audit max seq query malformed")
    return int(out)


def _remote_owner(otp, epmd, cookie, node, key):
    prep.require(node in (BLUE_NODE, GREEN_NODE) and PART_KEY_RE.fullmatch(key), "invalid owner target")
    body = deadline_witness(node) + (
        f'N = \'{node}\', K = {{<<"{PROJECTOR_CONSUMER}">>, <<"{key}">>}}, '
        'S = rpc:call(N,msg_journal_projector,status,[],5000), '
        'Root = rpc:call(N,application,get_env,[imboy_journal,projection_authority],5000), '
        'Grant = rpc:call(N,erlang,whereis,[msg_journal_grant_coordinator],5000), '
        'Lane = rpc:call(N,erlang,whereis,[msg_journal_owned_lane],5000), '
        'Provider = rpc:call(N,application,get_env,[imboy,projection_grant_provider],5000), '
        'case {S,Root,Grant,Lane,Provider} of '
        '{#{managed:=true,callback_is_owned:=true,instance:=I,consumer_id:=C,halted:=false},'
        '{ok,A},G,L,{ok,msg_journal_grant_coordinator}} '
        'when C =:= element(1,K), is_pid(G), is_pid(L), G =/= L -> '
        'case rpc:call(N,msg_journal_projection_remote,progress,[K],10000) of '
        '{ok,{A,{active,{O,E,H},J},J,R,J},remote} when R =< J -> '
        'Hash = fun(X) -> binary:encode_hex(crypto:hash(sha256,X),lowercase) end, '
        'io:format("~s|~s|~B|~s|~B~n",[Hash(I),Hash(O),E,Hash(H),J]); '
        '_ -> io:format("unknown~n") end; _ -> io:format("unknown~n") end'
    )
    raw = remote_eval(otp, epmd, cookie, node, body).strip()
    if raw == "unknown":
        return None
    digest = r"[0-9a-f]{64}"
    prep.require(re.fullmatch(fr"{digest}\|{digest}\|[1-9][0-9]{{0,18}}\|{digest}\|[0-9]{{1,19}}", raw),
                 "invalid remote owner witness")
    local, owner, epoch, handoff, pos = raw.split("|")
    return local, owner, int(epoch), handoff, int(pos)


def require_live_owner(sql, key, target, snapshots, position):
    """Match the actual owner in this PG to both live remote observations."""
    prep.require(target in (BLUE_NODE, GREEN_NODE) and PART_KEY_RE.fullmatch(key)
                 and len(snapshots) == 2 and all(snapshots), "live controller witness missing")
    blue, green = snapshots
    actor = blue[0] if target == BLUE_NODE else green[0]
    prep.require(blue[0] != green[0] and blue[1:] == green[1:] and blue[1] == actor
                 and blue[4] == position, "slot authority or progress mismatch")
    row = sql(
        "SELECT encode(sha256(convert_to(o.instance_id,'UTF8')),'hex'),o.epoch,"
        "encode(sha256(convert_to(o.handoff_id,'UTF8')),'hex'),s.committed_p "
        "FROM public.msg_journal_projector_owner o CROSS JOIN LATERAL "
        "public.fn_msg_journal_owner_status(o.consumer_id,o.partition_key) s "
        f"WHERE o.consumer_id='{PROJECTOR_CONSUMER}' AND o.partition_key='{key}' "
        "AND s.phase='ACTIVE' AND s.generation=o.epoch AND s.lease_valid "
        "AND current_setting('track_commit_timestamp')='on' AND NOT pg_is_in_recovery()")
    prep.require(row.strip() == "|".join(map(str, blue[1:])), "live primary grant mismatch")


def bind_formal_owner(bind, doc, cfg, sql, otp):
    """Pin the last switchback grant and retain a per-run progress floor between online checks."""
    last = doc["single_projection_owner"]["windows"][-1]
    key = last["partition_key"]
    alice, bob = sorted(live.TARGET_ROLES[name][0] for name in ("alice", "bob"))
    prep.require(key == f"c2c:{alice}:{bob}", "unexpected formal projection partition")
    writer = last["writer398"]
    actors = tuple(writer["slot_instances"][slot] for slot in ("blue", "green"))
    grant = (actors[0], writer["epoch"], writer["handoff_sha256"])
    floor = last["checkpoint_seq_after"]

    def checked():
        nonlocal floor
        result = bind()
        cookie = live.private_value(Path(cfg.cookie_file), 48)
        pair = [_remote_owner(otp, cfg.epmd_port, cookie, node, key) for node in (BLUE_NODE, GREEN_NODE)]
        prep.require(all(pair) and tuple(row[0] for row in pair) == actors
                     and pair[0][1:4] == grant and pair[0][4] >= floor,
                     "formal switchback identity or progress changed")
        require_live_owner(sql, key, BLUE_NODE, pair, pair[0][4])
        floor = pair[0][4]
        return result

    return checked


def _writer_receipts(sql, key, start, end):
    prep.require(PART_KEY_RE.fullmatch(key) and type(start) is type(end) is int and 0 <= start <= end,
                 "invalid writer audit bounds")
    raw = sql(f"""
SELECT a.seq_id, encode(sha256(convert_to(d.instance_id,'UTF8')),'hex'), d.epoch,
       encode(sha256(convert_to(d.handoff_id,'UTF8')),'hex')
FROM {AUDIT_TABLE} a JOIN public.msg_journal_projector_decision d
  ON (d.consumer_id,d.partition_key,d.from_seq,d.through_seq,d.commit_xid)
   = (a.consumer_id,a.partition_key,a.old_seq,a.new_seq,a.commit_xid)
WHERE a.consumer_id='{PROJECTOR_CONSUMER}' AND a.partition_key='{key}' AND d.protocol=2
  AND a.seq_id>{start} AND a.seq_id<={end} ORDER BY a.seq_id""")
    result = {}
    for line in raw.splitlines():
        prep.require(re.fullmatch(r"[0-9]{1,19}\|[0-9a-f]{64}\|[0-9]{1,19}\|[0-9a-f]{64}", line),
                     "invalid projection receipt")
        idx, actor, epoch, handoff = line.split("|")
        prep.require(int(idx) not in result, "duplicate writer receipt")
        result[int(idx)] = (actor, int(epoch), handoff)
    return result


def _handoff_gap(sql, key, previous, writer, position, audit_id, ports):
    """Account for advances between bursts, including traffic during each Nginx reload."""
    if not previous or not previous["writer"] or not writer:
        return None
    start, lo = previous["audit_id"], previous["position"]
    if audit_id < start or position < lo or not PART_KEY_RE.fullmatch(key):
        return None
    stable = [a & b for a, b in zip(previous["ports"], ports)]
    if (previous["ports"][0] | ports[0]) & (previous["ports"][1] | ports[1]):
        return None
    raw = sql(f"SELECT seq_id, consumer_id, partition_key, old_seq, new_seq, COALESCE(client_port,-1) "
              f"FROM {AUDIT_TABLE} WHERE consumer_id='{PROJECTOR_CONSUMER}' AND partition_key='{key}' "
              f"AND seq_id>{start} AND seq_id<={audit_id} ORDER BY seq_id")
    rows = parse_checkpoint_audit_lines(raw, *stable)
    receipts = _writer_receipts(sql, key, start, audit_id)
    if len(receipts) != position - lo:
        return None
    grants = (previous["writer"], writer)
    identities = [(g["instance_sha256"], g["epoch"], g["handoff_sha256"]) for g in grants]
    phase, cursor, prior_id = 0, lo, start
    counts, chain = [0, 0], []
    for row in rows:
        idx = row["seq_id"]
        if (not prior_id < idx <= audit_id or not row["consumer_matches"] or row["partition_key"] != key
                or row["old_seq"] != cursor or row["new_seq"] not in (cursor, cursor + 1)):
            return None
        prior_id = idx
        if row["new_seq"] == cursor:
            continue
        decision = receipts.get(idx)
        if decision not in identities or identities.index(decision) < phase:
            return None
        phase = identities.index(decision)
        if row["slot"] != grants[phase]["slot"]:
            return None
        counts[phase] += 1
        cursor += 1
        chain.append((idx, cursor, decision, row["slot"]))
    if cursor != position:
        return None
    return dict(from_seq=lo, through_seq=position, previous_commits=counts[0], current_commits=counts[1],
                chain_sha256=hashlib.sha256(json.dumps(chain, separators=(",", ":")).encode()).hexdigest())


def _writer_binding(before, after, first, last, lo, hi, rows, receipts, ports, attempts):
    # One window is only a witness. It cannot satisfy the sixteen ownership gates.
    if not all(before + after) or first != last or not first["lease_valid"] or hi <= lo:
        return None
    actors = [x[0] for x in before]
    binding = before[0][1:4]
    if (actors != [x[0] for x in after] or len(set(actors)) != 2 or binding[0] not in actors
            or binding[1] != first["generation"] or ports[0] & ports[1]):
        return None
    for snapshots, pos in ((before, lo), (after, hi)):
        if any(s[1:4] != binding or s[4] != pos for s in snapshots):
            return None
    index = actors.index(binding[0])
    writer, other = ("blue", "green") if index == 0 else ("green", "blue")
    if attempts[writer] != ["run_ok"] * 3 or attempts[other] != ["non_owner"] * 3:
        return None
    advances = [r for r in rows if r["new_seq"] > r["old_seq"]]
    if len(advances) != hi - lo or len(receipts) != len(advances):
        return None
    for pos, row in enumerate(advances, lo):
        if (row["old_seq"] != pos or row["new_seq"] != pos + 1 or row["slot"] != writer
                or row["client_port"] not in ports[index] or receipts.get(row["seq_id"]) != binding):
            return None
    return {"slot": writer, "epoch": binding[1], "instance_sha256": binding[0],
            "slot_instances": {"blue": actors[0], "green": actors[1]},
            "handoff_sha256": binding[2], "receipt_count": len(advances)}


def _projection_sample(admin_sql, partition_key, pair):
    if not pair:
        return _partition_checkpoint_seq(admin_sql, partition_key), None
    prep.require(bool(PART_KEY_RE.fullmatch(partition_key)), "unsafe owner partition key")
    out = admin_sql(
        "SELECT phase, committed_p, generation, lease_valid::int "
        f"FROM public.fn_msg_journal_owner_status('{PROJECTOR_CONSUMER}','{partition_key}')"
    ).strip()
    match = re.fullmatch(r"(UNREGISTERED|HANDOFF|ACTIVE|FROZEN)\|([0-9]{1,19})\|([0-9]{1,19})\|([01])", out)
    prep.require(match, "malformed owner status")
    phase, seq, epoch, valid = match.groups()
    seq, epoch = int(seq), int(epoch)
    prep.require(max(seq, epoch) < 2**63 and (phase == "UNREGISTERED") == (epoch == 0)
                 and (valid == "0" or phase == "ACTIVE"), "inconsistent owner status")
    return seq, {"phase": phase, "generation": epoch, "lease_valid": valid == "1"}


def _partition_checkpoint_seq(admin_sql, partition_key):
    prep.require(bool(PART_KEY_RE.fullmatch(partition_key)), "unsafe partition key for checkpoint query")
    out = admin_sql(
        f"SELECT last_partition_seq FROM {CHECKPOINT_TABLE} "
        f"WHERE consumer_id='{PROJECTOR_CONSUMER}' AND partition_key='{partition_key}'").strip()
    if not out:
        return 0
    prep.require(out.isdigit() and len(out) <= 18, "checkpoint seq query malformed")
    return int(out)


def _schema_columns(admin_sql):
    out = admin_sql(
        "SELECT column_name FROM information_schema.columns "
        "WHERE table_schema='public' AND table_name='msg_journal_projector_checkpoint' "
        "ORDER BY column_name")
    cols = sorted({ln.strip() for ln in out.splitlines() if ln.strip()})
    prep.require(cols and all(re.fullmatch(r"[a-z_]{1,64}", c) for c in cols),
                 "checkpoint schema column names outside bounded shape")
    return cols


async def _nginx_burst_async(controller_mod, domain_ws, tokens, signing_key, raw_dir, count, tag):
    """Send `count` distinct C2C messages alice->bob via Nginx (no device ACK sent)."""
    alice_tok, bob_tok = tokens["alice"], tokens["bob"]
    alice = controller_mod.WSClient("overlap_sender", alice_tok["uid"], alice_tok["did"],
                                    alice_tok["token"], domain_ws, raw_dir, signing_key=signing_key)
    mids = []
    try:
        await alice.connect()
        for i in range(count):
            mid = new_mid(f"{tag}{i}")
            frame = make_frame(alice_tok["uid"], bob_tok["uid"], mid, f"overlap window burst {tag} {i}")
            reply, _ = await controller_mod.req_reply(alice, frame, mid, REPLY_TIMEOUT_S)
            ok, _ = controller_mod.is_accepted_reply(reply, "c2c_send", {"msg_id": mid})
            prep.require(ok, "overlap burst message not accepted via Nginx")
            mids.append(mid)
        return mids
    finally:
        await _safe_close_client(alice)


def _run_overlap_window(window_name, partition_key, nginx_expected_node, blue, green,
                        admin_sql, sql_run, otp_dir, epmd_port, cookie, pg_port,
                        controller_mod, domain_ws, domain_base, tokens, signing_key, raw_dir, tag, previous):
    prep.require(window_name in ("pre_cutover_overlap", "cutover_overlap", "switchback_overlap"),
                 "unexpected overlap window name")
    blue_ports_pre = set(slot_pg_client_ports(blue["unit"], None, pg_port))
    green_ports_pre = set(slot_pg_client_ports(green["unit"], None, pg_port))
    blue_before = projector_slot_snapshot(otp_dir, epmd_port, cookie, BLUE_NODE)
    green_before = projector_slot_snapshot(otp_dir, epmd_port, cookie, GREEN_NODE)
    st_b, body_b = _http_json(blue["base_url"] + "/readyz", 5.0)
    st_g, body_g = _http_json(green["base_url"] + "/readyz", 5.0)
    both_online = (st_b == 200 and isinstance(body_b, dict) and body_b.get("node") == BLUE_NODE
                   and st_g == 200 and isinstance(body_g, dict) and body_g.get("node") == GREEN_NODE
                   and blue_before["lifecycle"] == "ready" and green_before["lifecycle"] == "ready")
    seq_start = _checkpoint_max_seq(admin_sql)
    pair = blue.get("wip398")
    prep.require(pair == green.get("wip398"), "owner sample pair mismatch")
    seq_before, owner_before = _projection_sample(admin_sql, partition_key, pair)

    def witness():
        if pair:
            return [_remote_owner(otp_dir, epmd_port, cookie, node, partition_key)
                    for node in (BLUE_NODE, GREEN_NODE)]

    prior = witness()
    if pair:
        require_live_owner(admin_sql, partition_key, nginx_expected_node, prior, seq_before)

    mids = asyncio.run(_nginx_burst_async(
        controller_mod, domain_ws, tokens, signing_key, raw_dir, OVERLAP_BURST_MSGS, tag))

    # Concurrent explicit projector runs from BOTH slots on the SAME partition, racing
    # with each slot's own background poll loop on the shared FOR UPDATE row lock.
    run_ok_count = 0
    attempts = {"blue": [], "green": []}
    with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
        for k in range(3):
            futs = [
                pool.submit(_projector_attempt, otp_dir, epmd_port, cookie, BLUE_NODE, partition_key),
                pool.submit(_projector_attempt, otp_dir, epmd_port, cookie, GREEN_NODE, partition_key),
            ]
            for slot, fut in zip(("blue", "green"), futs):
                outcome = fut.result()
                attempts[slot].append(outcome)
                if outcome == "run_ok":
                    run_ok_count += 1

    stored_once_count = 0
    alice_uid, bob_uid = tokens["alice"]["uid"], tokens["bob"]["uid"]
    for m in mids:
        res = _poll_stored_once(sql_run, m, alice_uid, bob_uid, timeout_s=RETRY_POLL_TIMEOUT_S)
        if res["a3_stored_copies"] == 1:
            stored_once_count += 1
    time.sleep(1.2)  # bounded settle for background 1s poll touch updates inside window

    seq_end = _checkpoint_max_seq(admin_sql)
    seq_after, owner_after = _projection_sample(admin_sql, partition_key, pair)
    post = witness()
    if pair:
        require_live_owner(admin_sql, partition_key, nginx_expected_node, post, seq_after)
    blue_after = projector_slot_snapshot(otp_dir, epmd_port, cookie, BLUE_NODE)
    green_after = projector_slot_snapshot(otp_dir, epmd_port, cookie, GREEN_NODE)
    blue_post = set(slot_pg_client_ports(blue["unit"], None, pg_port))
    green_post = set(slot_pg_client_ports(green["unit"], None, pg_port))
    blue_ports = blue_ports_pre | blue_post
    green_ports = green_ports_pre | green_post
    st_d, body_d = _http_json(domain_base + "/readyz", 5.0)
    nginx_node = body_d.get("node") if st_d == 200 and isinstance(body_d, dict) else None

    raw_audit = admin_sql(
        f"SELECT seq_id, consumer_id, partition_key, old_seq, new_seq, COALESCE(client_port, -1) "
        f"FROM {AUDIT_TABLE} WHERE consumer_id='{PROJECTOR_CONSUMER}' "
        f"AND seq_id > {seq_start} AND seq_id <= {seq_end} ORDER BY seq_id ASC")
    rows = parse_checkpoint_audit_lines(raw_audit, blue_ports, green_ports, PROJECTOR_CONSUMER)
    target_chain = evaluate_overlap_chain(rows, PROJECTOR_CONSUMER, partition_key)
    win_adv = [r for r in rows if r["consumer_matches"] and r["new_seq"] > r["old_seq"]]
    win_blue = sum(1 for r in win_adv if r["slot"] == "blue")
    win_green = sum(1 for r in win_adv if r["slot"] == "green")
    target_rows = sorted((r for r in rows if r["consumer_matches"] and r["partition_key"] == partition_key), key=lambda r: r["seq_id"])
    chain_digest = hashlib.sha256(json.dumps(
        [[r["seq_id"], r["old_seq"], r["new_seq"], r["client_port"]] for r in target_rows],
        separators=(",", ":")).encode()).hexdigest()
    no_double = (
        target_chain["chain_contiguous"] is True
        and stored_once_count == len(mids) and len(mids) == OVERLAP_BURST_MSGS
        and seq_after >= seq_before + OVERLAP_BURST_MSGS
    )
    evidence = {}
    if pair:
        receipts = _writer_receipts(admin_sql, partition_key, seq_start, seq_end)
        stable = (blue_ports_pre & blue_post, green_ports_pre & green_post)
        evidence = {"owner398": [owner_before, owner_after], "attempts398": attempts,
                    "writer398": _writer_binding(prior, post, owner_before, owner_after, seq_before,
                                                 seq_after, target_rows, receipts, stable, attempts)}
        evidence["handoff_gap398"] = _handoff_gap(admin_sql, partition_key, previous, evidence["writer398"],
                                                   seq_before, seq_start, (blue_ports_pre, green_ports_pre))
        previous.update(writer=evidence["writer398"], position=seq_after, audit_id=seq_end,
                        ports=(blue_post, green_post))
    return {
        "window_name": window_name,
        "partition_key": partition_key,
        "nginx_target_node": nginx_node if nginx_node in (BLUE_NODE, GREEN_NODE) else None,
        "nginx_target_matches_expected": nginx_node == nginx_expected_node,
        "both_slots_online": bool(both_online),
        "both_slots_lifecycle_ready": all(
            s["lifecycle"] == "ready" for s in (blue_before, blue_after, green_before, green_after)),
        "lease_generation": (evidence.get("writer398") or {}).get("epoch"),
        **evidence,
        "blue_before": blue_before, "blue_after": blue_after,
        "green_before": green_before, "green_after": green_after,
        "blue_projected_batches_delta": max(0, blue_after["projected_batches"] - blue_before["projected_batches"]),
        "green_projected_batches_delta": max(0, green_after["projected_batches"] - green_before["projected_batches"]),
        "run_once_ok_calls": run_ok_count,
        "checkpoint_seq_before": seq_before,
        "checkpoint_seq_after": seq_after,
        "checkpoint_advanced": seq_after >= seq_before + OVERLAP_BURST_MSGS,
        **target_chain,
        "window_blue_advancing_total": win_blue,
        "window_green_advancing_total": win_green,
        "port_sets_disjoint": not (blue_ports & green_ports),
        "burst_message_count": len(mids),
        "burst_stored_once_count": stored_once_count,
        "no_double_write_observed": bool(no_double),
        "audit_commit_chain_sha256": chain_digest,
    }


def _new_conn_drain_record(round_no, slot_label, drain):
    return {
        "round": int(round_no), "slot_label": slot_label,
        "probe_kind": "post_cutover_new_direct_connection",
        "is_persistent_nginx_inflight_ack": False,
        "substitutes_persistent_ack": False,
        "old_drain_readyz_503": drain.get("old_drain_readyz_503") is True,
        "old_drain_http_503": drain.get("old_drain_http_503") is True,
        "old_drain_new_ws_refused_503": drain.get("old_drain_new_ws_refused_503") is True,
        "old_drain_ack_confirmed": drain.get("old_drain_ack_confirmed") is True,
        "old_drain_new_write_1012": drain.get("old_drain_new_write_1012") is True,
    }


def _slot_fd_and_app_witness(slot_info, journal_data_dir, otp_dir, epmd_port, cookie, pg_owner):
    fds = _open_journal_data_fds(slot_info["unit"], journal_data_dir)
    prep.require(fds == [], f"{slot_info['slot']} process holds open fd inside Journal data dir")
    rpc_flags = slot_remote_isolation_proof(otp_dir, epmd_port, cookie, slot_info["node"], pg_owner, "ready")
    return {
        "open_journal_data_fds": fds,
        "imboy_journal_app_started": rpc_flags["imboy_journal_app_started"],
        "ra_app_started": rpc_flags["ra_app_started"],
        "journal_transport": rpc_flags["journal_transport"],
    }


# Only publish categories. Neither the system manager message nor application text is public.
_UNIT_RESULTS = ("success", "exit-code", "signal", "core-dump", "timeout", "resources",
                 "oom-kill", "protocol", "watchdog", "start-limit-hit", "unknown")
_BOOT_HINTS = {
    "loader": (b"error while loading shared libraries", b"cannot open shared object file"),
    "permission": (b"permission denied", b"eacces"),
    "port_busy": (b"eaddrinuse", b"address already in use"),
    "distribution": (b"failed to register with epmd", b"nodistribution"),
    "configuration": (b"invalid_env", b"error in config file", b"invalid configuration"),
    "application": (b"application_start_failure", b"failed_to_start_child", b"application_controller"),
    "vm": (b"kernel pid terminated", b"init terminating in do_boot", b"failed to create scheduler"),
}


def _valid_startup(info):
    return (isinstance(info, dict) and set(info) == {"result", "code", "status", "hint"}
            and info["result"] in _UNIT_RESULTS
            and info["hint"] in (*_BOOT_HINTS, "empty", "unclassified", "unknown")
            and ((info["code"] == "unknown" and info["status"] is None)
                 or (info["code"] in ("exited", "killed", "dumped")
                     and type(info["status"]) is int and 0 <= info["status"] <= 255)))


def _startup_snapshot(slot):
    info = dict(result="unknown", code="unknown", status=None, hint="unknown")
    unit = slot.get("unit", "")
    if not UNIT_RE.fullmatch(unit):
        return info
    # --collect may have unloaded this unit. Only PID 1 records for this random unit.
    try:
        rows = prep.command(["sudo", "-n", "journalctl", "-b", "--no-pager", "-n", "32",
                             "-o", "json", "--output-fields=UNIT,UNIT_RESULT,EXIT_CODE,EXIT_STATUS",
                             "_PID=1", f"UNIT={unit}"], "owned slot exit fields", timeout=3)
        for line in rows.splitlines():
            row = json.loads(line)
            if not isinstance(row, dict) or row.get("UNIT") != unit:
                continue
            if row.get("UNIT_RESULT") in _UNIT_RESULTS:
                info["result"] = row["UNIT_RESULT"]
            status = row.get("EXIT_STATUS")
            if (row.get("EXIT_CODE") in ("exited", "killed", "dumped")
                    and isinstance(status, str) and re.fullmatch("[0-9]{1,3}", status)
                    and int(status) <= 255):
                info.update(code=row["EXIT_CODE"], status=int(status))
    except (ValueError, OSError, subprocess.TimeoutExpired):
        pass
    try:
        path = prep.regular(slot["release"].parent / "backend.private.log")
        with path.open("rb") as stream:
            stream.seek(max(0, os.fstat(stream.fileno()).st_size - 65536))
            tail = stream.read(65536).lower()
        info["hint"] = next((name for name, marks in _BOOT_HINTS.items()
                             if any(mark in tail for mark in marks)), "unclassified" if tail else "empty")
    except (ValueError, OSError, KeyError):
        pass
    return info


def _timeout_snapshot(controller_mod, slot):
    """One fresh observation after failure. Never authorize readiness or export raw errors."""
    snap = {"main": "unknown", "http": 0, "detail": "unknown"}
    try:
        pid = _unit_main_pid(slot["unit"])
        if pid == 0:
            snap["main"] = "absent"
        else:
            name = Path(f"/proc/{pid}/comm").read_text().strip()
            snap["main"] = "beam" if name in ("beam.smp", "beam") else "other"
    except Exception:
        pass  # systemd or /proc unavailable
    conn = None
    try:
        conn = controller_mod._http_connection(slot["base_url"], 2, None)
        conn.request("GET", "/readyz")
        response = conn.getresponse()
        if not 100 <= response.status <= 599:
            return snap
        snap["http"] = response.status
        if response.status != 200:
            snap["detail"] = "http_error"
            return snap
        body = json.loads(response.read(16 * 1024))
        if not isinstance(body, dict) or body.get("status") != "ok":
            snap["detail"] = "not_ok"
        else:
            snap["detail"] = "ready" if body.get("node") == slot["node"] else "wrong_node"
    except ConnectionRefusedError:
        snap["detail"] = "refused"
    except TimeoutError:
        snap["detail"] = "timeout"
    except OSError:
        snap["detail"] = "transport"
    except (json.JSONDecodeError, UnicodeError):
        snap["detail"] = "invalid_json"
    except Exception:
        pass  # diagnostics must not replace the original failure
    finally:
        if conn is not None:
            try:
                conn.close()
            except Exception:
                pass
    return snap


def _wait_slot_ready(controller_mod, slot_info, state=None):
    ok = controller_mod.wait_http_readyz(slot_info["base_url"], slot_info["node"], 180.0)
    if state is not None and ok is not True:
        state["probe_result"] = "wait_timeout"
        state["timeout_snapshot"] = _timeout_snapshot(controller_mod, slot_info)
        state["startup"] = _startup_snapshot(slot_info)
    prep.require(ok is True, f"{slot_info['slot']} direct /readyz did not become ready")
    st, body = _http_json(slot_info["base_url"] + "/readyz", 5.0)
    if state is not None:
        state["probe_result"] = st
    prep.require(st == 200 and isinstance(body, dict) and body.get("node") == slot_info["node"],
                 f"{slot_info['slot']} /readyz node identity mismatch")
    return True


def _joint_ready(blue, green, state=None):
    """Fresh concurrent probes. An earlier sequential ready result cannot satisfy this gate."""
    with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
        probes = [(slot, pool.submit(_http_json, slot["base_url"] + "/readyz", 5.0))
                  for slot in (blue, green)]
        for slot, probe in probes:
            if state is not None:
                _readiness_slot(state, slot["slot"] + "_http", slot["slot"])
            status, body = probe.result()
            if state is not None:
                state["probe_result"] = status
            prep.require(status == 200 and isinstance(body, dict) and body.get("node") == slot["node"],
                         "joint readiness unconfirmed")


PREFLIGHT_CHECKS = frozenset({
    "controller", "otp_prefix", "otp_erl", "otp_escript", "checkout", "pg_receipt",
    "migration_receipt", "pair", "migration_binding", "candidate", "slots", "journal_machine",
})


def _otp_entry(prefix, name):
    """Accept OTP 29 make/install_bin links only at the public entry point."""
    entry = prefix / "bin" / name
    prep.require(not entry.parent.is_symlink(), "unexpected OTP bin link")
    target = entry
    if entry.is_symlink():
        prep.require(os.readlink(entry) == f"../lib/erlang/bin/{name}", "unexpected OTP link")
        target = prefix / "lib/erlang/bin" / name
        prep.require(target.parent.resolve(strict=True) == target.parent, "redirected OTP directory")
    prep.regular(target)
    prep.require(os.access(target, os.X_OK), "OTP entry is not executable")


def _rehearse_inner(args, job_root, stack, state, base):
    global controller
    state["preflight_check"] = "controller"
    if not ci.public_legacy_formal():
        ci.check_formal_selection()
    repo = args.repo.resolve(strict=True)
    if controller is None:
        sys.path.insert(0, str(repo / FIXTURE_REL))
        import importlib
        controller = importlib.import_module("pg30v52_controller")
    controller_mod = controller
    state["preflight_check"] = "otp_prefix"
    otp_dir = args.otp.resolve(strict=True)
    state["preflight_check"] = "otp_erl"
    _otp_entry(otp_dir, "erl")
    state["preflight_check"] = "otp_escript"
    _otp_entry(otp_dir, "escript")
    state["preflight_check"] = "checkout"
    prep.regular(repo / "deploy/native-shell/lib/render.sh")
    prep.regular(repo / "scripts/imboy_ctl")
    prep.regular(repo / "test/acceptance/delivery/pg30acc/mint_token.escript")
    prep.git_candidate(repo)
    prep.require(prep.BACKEND == BLUE_SHA and prep.TREE == BLUE_TREE and prep.JOURNAL == JOURNAL_SHA,
                 "module pins differ from frozen checkout pins")
    mod = prep.admission(repo)

    state["preflight_check"] = "pg_receipt"
    owned = args.owned.resolve(strict=True)
    pg_raw = json.loads(prep.regular(owned / "pg-prep-receipt.json").read_text())
    pg = dict(pg_raw)
    prep.require(isinstance(pg.get("port"), int) and 1024 < pg["port"] <= 65535
                 and isinstance(pg.get("container_id"), str) and bool(prep.HEX64.fullmatch(pg["container_id"]))
                 and isinstance(pg.get("owner"), str)
                 and re.fullmatch(r"pg30v53-act-[0-9a-f]{16}", pg["owner"])
                 and str(pg.get("system_identifier", "")).isdigit(), "owned PG receipt fields malformed")
    pg["system_identifier"] = str(pg["system_identifier"])
    base["pg_container_id"] = pg["container_id"]
    base["pg_system_identifier"] = pg["system_identifier"]

    state["preflight_check"] = "migration_receipt"
    mig = json.loads(prep.regular(owned / "migration-receipt.json").read_text())
    state["preflight_check"] = "pair"
    pair = ci.verify_pair() if ci.active() else None
    state["preflight_check"] = "migration_binding"
    head = ci.migration_head() if pair else migration_expectation.expected_head(repo)
    if pair:
        ci.check_migration(mig, pair)
        if ci.paired():
            base["isolated_owner_receipt_sha256"] = ci.check_owner_evidence(pg["image_id"])
        base["wip398"] = ci.binding(pair)
        base["pins"]["candidate_pin_note"] = "slot commit pins are naming bases only; runtime identity is wip398"
        base["pins"]["fixture_journal_pin"] = base["pins"].pop("journal_sha")
    prep.require(mig.get("migration_head") == head and mig.get("dirty") is False
                 and str(mig.get("system_identifier")) == pg["system_identifier"]
                 and mig.get("container_id") == pg["container_id"], "migration receipt binding mismatch")
    state["preflight_check"] = "candidate"
    cand_binding_path = prep.regular(owned / "candidate-binding.json")
    cand_binding = json.loads(cand_binding_path.read_text())
    prep.require(cand_binding.get("backend_head") == BLUE_SHA
                 and cand_binding.get("backend_tree") == BLUE_TREE
                 and cand_binding.get("journal_head") == JOURNAL_SHA,
                 "candidate-binding.json does not bind blue and journal SHAs")

    cleanup_notes = []
    state["preflight_check"] = "slots"
    blue_src = args.blue_release.resolve(strict=True)
    green_src = args.green_release.resolve(strict=True)
    prep.require(blue_src != green_src and blue_src.is_dir() and green_src.is_dir(),
                 "blue and green release directories must differ and exist")

    if pair:
        prep.require(set(pair["slots"]) == {"blue", "green"}
                     and blue_src == ci.root() / "wip-blue/build/slot"
                     and green_src == ci.root() / "wip-green/build/slot", "wrong WIP releases")
    state["preflight_check"] = "journal_machine"
    machine_digest = _machine_beam_sha(blue_src)
    prep.require(_machine_beam_sha(green_src) == machine_digest,
                 "blue and green Journal machine BEAM sha256 differ")

    state["phase"] = "fixture_attest"
    psql = Path("/opt/imboy/runtime/postgresql/bin/psql")
    prep.require(args.psql.resolve(strict=True) == psql, "psql must be native fixture psql path")
    gateway = live.same_owned_bridge(mod, pg)
    app_key, control_key, projector_key, admin_sql = live.attest_pg(owned, pg, psql, gateway, head=head)
    probe_root = job_root / "pg-probe"
    probe_root.mkdir(mode=0o700)
    prep.require(live.scoped_pg_connectivity(psql, job_root, probe_root, pg, app_key, projector_key) is True,
                 "scoped PG connectivity failed under unit loopback policy")
    sql_run = lambda query: admin_sql(query, live.NATIVE_USER, app_key)
    postmaster_q = "SELECT pg_postmaster_start_time()::text"
    initial_postmaster = admin_sql(postmaster_q, live.NATIVE_USER, app_key).strip()
    prep.require(initial_postmaster and "\n" not in initial_postmaster, "PG postmaster start witness missing")

    state["phase"] = "garage_start"
    garage_bin = _find_garage(repo, blue_src)
    pin = json.loads(prep.regular(repo / prep.STOCK_PINS).read_text())["garage"]
    ports = allocate_ports(controller_mod.RESERVED_PORTS, pg["port"], prep.fresh_port)
    base_env = dict(prep.env_clean(), PATH=f"{otp_dir}/bin:/usr/bin:/bin",
                    ERL_EPMD_PORT=str(ports["epmd"]), ERL_EPMD_ADDRESS="127.0.0.1")
    epmd_proc = live.foreground(stack, [str(otp_dir / "bin/epmd"), "-address", "127.0.0.1",
                                        "-port", str(ports["epmd"])],
                                base_env, job_root / "epmd.private.log", job_root)
    live.wait_port(ports["epmd"], epmd_proc)

    access, secret = live.setup_garage(stack, garage_bin, pin["sha256"], job_root / "s3",
                                       ports["garage_rpc"], ports["s3"], ports["garage_admin"], base_env)
    garage_tuple = (access, secret, ports["s3"])

    state["phase"] = "journal_start"
    certs = build_mtls(job_root / "mtls")
    authority = None
    if ci.paired():
        # ExitStack stops both slots before removing their private plans and keys.
        private = stack.enter_context(tempfile.TemporaryDirectory(prefix="grant-", dir=job_root))
        authority = FixtureAuthority(Path(private) / "authority", otp_dir, pg, admin_sql)
    certs["authority"] = authority
    cookie = secrets.token_hex(24)
    signing = secrets.token_hex(24)
    prep.write_private(job_root / "cookie", cookie + "\n")
    prep.write_private(job_root / live.HMAC_PATH, signing + "\n")
    shared_rsa_dir = job_root / "shared-rsa"
    shared_rsa_dir.mkdir(mode=0o700)
    pem, pub = shared_rsa_dir / "login_rsa_priv.pem", shared_rsa_dir / "login_rsa_pub.pem"
    openssl_env = {"PATH": "/usr/bin:/bin"}
    prep.command(["/usr/bin/openssl", "genpkey", "-algorithm", "RSA", "-pkeyopt",
                  "rsa_keygen_bits:2048", "-out", str(pem)], "shared fixture RSA key", env=openssl_env)
    prep.command(["/usr/bin/openssl", "pkey", "-in", str(pem), "-pubout", "-out", str(pub)],
                 "shared fixture RSA public key", env=openssl_env)
    pem.chmod(0o600)
    pub.chmod(0o600)

    journal_unit, journal_data_dir, journal_pid0 = start_journal(
        stack, job_root, otp_dir, blue_src, ports, cookie, certs, cleanup_notes)
    j_witness_initial = None
    j_deadline = time.monotonic() + 120.0
    while time.monotonic() < j_deadline:
        try:
            j_witness_initial = verify_journal_witness(otp_dir, ports["epmd"], cookie, machine_digest, timeout=20)
            break
        except ValueError:
            time.sleep(3.0)
    prep.require(j_witness_initial == (MACHINE_VERSION, MACHINE_VERSION), "Journal machine witness not ready")
    j_pid0 = _unit_main_pid(journal_unit)
    prep.require(j_pid0 > 0 and j_pid0 == journal_pid0, "Journal MainPID not stable after readiness")
    j_starttime0 = _proc_starttime(j_pid0)
    j_storage_uid0 = Path(journal_data_dir).stat().st_uid
    j_proc_uid0 = _proc_uid(j_pid0)
    j_server_repr0 = journal_server_repr(otp_dir, ports["epmd"], cookie)
    state["journal_identity"] = {
        "unit": journal_unit, "node": JOURNAL_NODE, "pid": j_pid0,
        "storage_uid": j_storage_uid0, "machine_version": MACHINE_VERSION,
        "server_repr": j_server_repr0[:120],
    }

    state["phase"] = "slot_start"
    shared = {
        "authority": authority, "cookie": cookie, "signing": signing, "repo": repo, "wip398": base.get("wip398"), "rsa_dir": shared_rsa_dir,
        "secrets": {k: secrets.token_hex(sz) for k, sz in SHARED_SECRET_SIZES.items()},
        "cleanup_notes": cleanup_notes, "epmd_port": ports["epmd"],
    }
    pg_keys = (app_key, control_key, projector_key)
    state["starting_slot"] = "blue"
    blue = prepare_slot(stack, job_root, "blue", blue_src, BLUE_SHA, BLUE_NODE,
                        ports["http_blue"], ports["dist_blue"], ports["j_tls"],
                        pg, pg_keys, garage_tuple,
                        (certs["blue_cert"], certs["blue_key"]), certs["ca"], shared, otp_dir)
    state["starting_slot"] = "green"
    green = prepare_slot(stack, job_root, "green", green_src, GREEN_SHA, GREEN_NODE,
                         ports["http_green"], ports["dist_green"], ports["j_tls"],
                         pg, pg_keys, garage_tuple,
                         (certs["green_cert"], certs["green_key"]), certs["ca"], shared, otp_dir)

    state["phase"] = "readiness"
    _readiness_slot(state, "blue_http", "blue")
    _wait_slot_ready(controller_mod, blue, state)
    _readiness_slot(state, "green_http", "green")
    _wait_slot_ready(controller_mod, green, state)
    _joint_ready(blue, green, state)
    if pair:
        base["loaded_wip_beams"] = {}
        for slot in (blue, green):
            _readiness_slot(state, "loaded_beams", slot["slot"])
            base["loaded_wip_beams"][slot["slot"]] = _loaded_wip(slot, otp_dir, ports["epmd"], cookie)
    _readiness_slot(state, "blue_isolation", "blue")
    blue_iso = _slot_fd_and_app_witness(blue, journal_data_dir, otp_dir, ports["epmd"], cookie, pg["owner"])
    _readiness_slot(state, "green_isolation", "green")
    green_iso = _slot_fd_and_app_witness(green, journal_data_dir, otp_dir, ports["epmd"], cookie, pg["owner"])
    blue_initial_fds, green_initial_fds = blue_iso["open_journal_data_fds"], green_iso["open_journal_data_fds"]

    _readiness_slot(state, "epmd", None)
    epmd_out = prep.command([str(otp_dir / "bin/epmd"), "-port", str(ports["epmd"]), "-names"],
                            "owned EPMD registrations", env=base_env, timeout=10)
    epmd_pairs = set(re.findall(r"(?m)^name ([A-Za-z0-9_]+) at port ([0-9]+)$", epmd_out))
    expected_epmd = {
        (BLUE_NODE.split("@", 1)[0], str(ports["dist_blue"])),
        (GREEN_NODE.split("@", 1)[0], str(ports["dist_green"])),
        ("imboyjournal", str(ports["dist_journal"])),
    }
    prep.require(expected_epmd.issubset(epmd_pairs), "EPMD does not have both app slots and Journal registered")

    lease_initial = lease_fence_and_projector_proof(otp_dir, ports["epmd"], cookie, BLUE_NODE, 990001, state=state)
    lease_green = lease_fence_and_projector_proof(otp_dir, ports["epmd"], cookie, GREEN_NODE, 990002, state=state)
    _readiness_slot(state, "pg_before_contracts", None)
    prep.require(admin_sql(postmaster_q, live.NATIVE_USER, app_key).strip() == initial_postmaster,
                 "PG postmaster restarted before readiness completion")

    _readiness_slot(state, "blue_manifest", "blue")
    st_bm, bm = _http_json(blue["base_url"] + "/api/v1/app/manifest", 5.0)
    state["probe_result"] = st_bm
    prep.require(st_bm == 200, "blue manifest endpoint not HTTP 200")
    _readiness_slot(state, "green_manifest", "green")
    st_gm, gm = _http_json(green["base_url"] + "/api/v1/app/manifest", 5.0)
    state["probe_result"] = st_gm
    prep.require(st_gm == 200, "green manifest endpoint not HTTP 200")
    _readiness_slot(state, "contracts", None)
    mc_b, mc_g = (bm or {}).get("message_contracts"), (gm or {}).get("message_contracts")
    if not isinstance(mc_b, dict) or "journal_c2c_text" not in mc_b or not isinstance(mc_g, dict) or "journal_c2c_text" not in mc_g:
        state["phase"] = "readiness"
        raise HoldPrecondition("optional journal_c2c_text contract missing from manifest")
    compat, contract_keys, contracts_sha = contracts_compatible(bm, gm)
    prep.require(compat is True and contract_keys, "blue/green message contracts incompatible")
    state["readiness_check"] = "pg_after_contracts"
    prep.require(admin_sql(postmaster_q, live.NATIVE_USER, app_key).strip() == initial_postmaster,
                 "PG postmaster restarted during contract comparison")

    state["phase"] = "tokens_mint"
    mint_env = dict(prep.env_clean(), PATH=f"{otp_dir}/bin:/usr/bin:/bin",
                    ERL_EPMD_PORT=str(ports["epmd"]), ERL_FLAGS="+S 2:2 +SDcpu 1 +SDio 1",
                    ERL_EPMD_ADDRESS="127.0.0.1", PGSSLMODE="disable", PGPASSFILE="/dev/null")
    live.token_file(repo, SimpleNamespace(node=BLUE_NODE), job_root, mint_env, controller_mod)
    tokens = json.loads(prep.regular(job_root / live.TOKENS).read_text())
    prep.require(all(r in tokens for r in ("alice", "bob", "carol")), "minted token roles missing")
    signing_key = controller_mod.fixture_signing_key(job_root / live.HMAC_PATH)
    raw_dir = job_root / "ws-frames.private"
    raw_dir.mkdir(mode=0o700, exist_ok=True)

    state["phase"] = "nginx_start"
    ingress = NginxIngress(job_root, ports["http_nginx"])
    ingress.start(stack, blue["http_port"])
    domain_base = f"http://127.0.0.1:{ports['http_nginx']}"
    domain_ws = f"ws://127.0.0.1:{ports['http_nginx']}/api/v1/ws"
    ingress_ready = False
    for _ in range(60):
        st, body = _http_json(domain_base + "/readyz", 3.0)
        if st == 200 and isinstance(body, dict) and body.get("node") == BLUE_NODE:
            ingress_ready = True
            break
        time.sleep(0.5)
    prep.require(ingress_ready, "domain /readyz did not serve blue via Nginx")
    ingress.assert_master_unchanged()

    alice_uid, bob_uid = tokens["alice"]["uid"], tokens["bob"]["uid"]
    partition_key = f"c2c:{min(alice_uid, bob_uid)}:{max(alice_uid, bob_uid)}"
    if authority:
        authority.install(BLUE_NODE, partition_key, ports["epmd"], cookie)
    init_frame, _init_seq, init_biz = asyncio.run(
        _business_async(controller_mod, domain_ws, tokens, signing_key, raw_dir, "init"))
    init_poll = _poll_stored_once(sql_run, init_frame["id"], alice_uid, bob_uid)
    initial_business = {**init_biz, "a3_stored_copies": init_poll["a3_stored_copies"],
                        "a4_catchup_wall_s": init_poll["catchup_wall_s"]}
    _require_business_summary(initial_business)
    if ci.formal_pair():
        base["loaded_journal_beams"] = loaded_journal_beams(
            blue_src, green_src, otp_dir, ports["epmd"], cookie)

    if args.hold_after_ready:
        prep.require(admin_sql(postmaster_q, live.NATIVE_USER, app_key).strip() == initial_postmaster,
                     "PG postmaster changed before HOLD")
        ingress.assert_master_unchanged()
        state["phase"] = "hold_after_ready"
        state["hold_facts"] = {
            "blue_readyz_200": True, "green_readyz_200": True, "journal_ready": True,
            "journal_machine_version_loaded": MACHINE_VERSION,
            "journal_machine_version_effective": MACHINE_VERSION,
            "pg_postmaster_unchanged": True, "cutover_attempted": False,
            "contracts_compatible": True,
        }
        raise HoldPrecondition("explicit --hold-after-ready flag")

    current_upstream = blue["http_port"]
    rounds_public = []
    state["rounds_public"] = rounds_public
    ne = state["native_evidence"]
    new_conn_drains = ne["separate_new_conn_drain"]
    overlap_windows = ne["windows_list"]
    schema_columns = _schema_columns(admin_sql)
    ne["schema_columns"] = schema_columns
    prep.require(bool(PART_KEY_RE.fullmatch(partition_key)), "partition key outside safe shape")
    inflight_public = None
    single_owner_public = None
    transitions = []

    previous_window = {}

    def overlap(name, node, tag):
        state["phase"] = "single_owner_overlap"
        overlap_windows.append(_run_overlap_window(
            name, partition_key, node, blue, green, admin_sql, sql_run,
            otp_dir, ports["epmd"], cookie, pg["port"], controller_mod, domain_ws,
            domain_base, tokens, signing_key, raw_dir, tag, previous_window))

    def transition(old, new, round_no):
        nonlocal inflight_public, current_upstream
        forward = old is blue
        lease = {}

        async def switch():
            observation = {}
            try:
                await asyncio.to_thread(_joint_ready, old, new, observation)
            except ValueError:
                if "probe_result" in observation:
                    state["switch_probe"] = {"slot": observation["checked_slot"],
                                             "status": observation["probe_result"]}
                raise
            if round_no == 1 and forward:
                await asyncio.to_thread(overlap, "pre_cutover_overlap", BLUE_NODE, "ovpre")
            state["phase"] = "round_cutover" if forward else "round_switchback"
            if authority:
                await asyncio.to_thread(authority.install, new["node"], partition_key, ports["epmd"], cookie)
            state["cutover_started"] = True
            summary = await _switch_and_sample_async(
                controller_mod, ingress, domain_base, domain_ws, tokens, signing_key, raw_dir,
                old["node"], new["http_port"], new["node"])
            await asyncio.to_thread(_wait_domain_node, domain_base, new["node"])
            await asyncio.to_thread(ingress.assert_master_unchanged)
            return summary

        async def drain():
            if round_no == 1 or base.get("wip398"):
                await asyncio.to_thread(overlap, "cutover_overlap" if forward else "switchback_overlap",
                                        new["node"], ("ovcut" if forward else "ovsb") + str(round_no))
            if forward:
                lease.update(await asyncio.to_thread(
                    lease_fence_and_projector_proof, otp_dir, ports["epmd"], cookie,
                    GREEN_NODE, 990010 + round_no))
            state["phase"] = "inflight_persistent"
            await asyncio.to_thread(set_lifecycle, otp_dir, ports["epmd"], cookie,
                                    old["node"], "draining")
            status, body = await asyncio.to_thread(_http_json, old["base_url"] + "/readyz", 5.0)
            return status == 503 and isinstance(body, dict) and body.get("node") == old["node"]

        def attest(slot):
            return _slot_artifact(slot, otp_dir, ports["epmd"], cookie)

        state["phase"] = "inflight_persistent"
        try:
            summary, record = asyncio.run(_inflight_transition(
                controller_mod, domain_ws, tokens, signing_key, raw_dir,
                f"if{round_no}{old['slot']}", old, new, switch, drain, attest, sql_run, pg["owner"]))
            current_upstream = new["http_port"]
            transitions.append({"round": round_no, **record})
            inflight_public = _aggregate_inflight(transitions)
            ne["inflight_persistent_ack"] = inflight_public
            return summary, lease
        finally:
            set_lifecycle(otp_dir, ports["epmd"], cookie, old["node"], "ready")
            _wait_slot_ready(controller_mod, old)

    audit_cleanup_verified = False
    _install_checkpoint_audit(admin_sql)
    try:
        for r in range(1, ROUNDS + 1):
            # Round invariant: blue active & both slots lifecycle=ready before cutover.
            if current_upstream != blue["http_port"]:
                set_lifecycle(otp_dir, ports["epmd"], cookie, BLUE_NODE, "ready")
                ingress.switch(blue["http_port"])
                current_upstream = blue["http_port"]
                _wait_domain_node(domain_base, BLUE_NODE)
            for slot in (blue, green):
                set_lifecycle(otp_dir, ports["epmd"], cookie, slot["node"], "ready")
                _wait_slot_ready(controller_mod, slot)

            # Message committed on blue before cutover (for cross-slot same-ID retry).
            pre_frame, pre_seq, _pre_biz = asyncio.run(
                _business_async(controller_mod, domain_ws, tokens, signing_key, raw_dir, f"r{r}pre"))
            _poll_stored_once(sql_run, pre_frame["id"], alice_uid, bob_uid)

            cut_summary, green_lease = transition(blue, green, r)
            state["phase"] = "round_drain"
            try:
                drain_blue = asyncio.run(_drain_async(
                    controller_mod, BLUE_NODE, blue["ws_url"], blue["base_url"], tokens,
                    signing_key, raw_dir, otp_dir, ports["epmd"], cookie, f"db{r}"))
            finally:
                set_lifecycle(otp_dir, ports["epmd"], cookie, BLUE_NODE, "ready")
                _wait_slot_ready(controller_mod, blue)
            new_conn_drains.append(_new_conn_drain_record(r, "blue", drain_blue))

            state["phase"] = "round_business"
            g_frame, _g_seq, g_biz = asyncio.run(
                _business_async(controller_mod, domain_ws, tokens, signing_key, raw_dir, f"r{r}g"))
            g_poll = _poll_stored_once(sql_run, g_frame["id"], alice_uid, bob_uid)
            active_green_business = {**g_biz, "a3_stored_copies": g_poll["a3_stored_copies"],
                                     "a4_catchup_wall_s": g_poll["catchup_wall_s"]}
            _require_business_summary(active_green_business)

            x_res = asyncio.run(_cross_slot_retry_async(
                controller_mod, domain_ws, tokens, signing_key, raw_dir,
                pre_frame, pre_seq, f"xs{r}t"))
            x_poll = _poll_stored_once(sql_run, pre_frame["id"], alice_uid, bob_uid)
            cross_retry = {**x_res, "stored_copies": x_poll["a3_stored_copies"],
                           "catchup_wall_s": x_poll["catchup_wall_s"]}
            prep.require(cross_retry["stored_copies"] == 1, "cross-slot retry changed stored copy count")

            state["phase"] = "round_switchback"
            set_lifecycle(otp_dir, ports["epmd"], cookie, BLUE_NODE, "ready")
            _wait_slot_ready(controller_mod, blue)
            sb_summary, _ = transition(green, blue, r)
            switchback = {**sb_summary, "switchback_readyz_200": True,
                          "switchback_domain_node_blue": True}

            state["phase"] = "round_drain"
            try:
                drain_green = asyncio.run(_drain_async(
                    controller_mod, GREEN_NODE, green["ws_url"], green["base_url"], tokens,
                    signing_key, raw_dir, otp_dir, ports["epmd"], cookie, f"dg{r}"))
            finally:
                set_lifecycle(otp_dir, ports["epmd"], cookie, GREEN_NODE, "ready")
                _wait_slot_ready(controller_mod, green)
            new_conn_drains.append(_new_conn_drain_record(r, "green", drain_green))

            state["phase"] = "round_business"
            sb_b_frame, _sb_seq, sb_biz = asyncio.run(
                _business_async(controller_mod, domain_ws, tokens, signing_key, raw_dir, f"r{r}sb"))
            sb_b_poll = _poll_stored_once(sql_run, sb_b_frame["id"], alice_uid, bob_uid)
            switchback_business = {**sb_biz, "a3_stored_copies": sb_b_poll["a3_stored_copies"],
                                   "a4_catchup_wall_s": sb_b_poll["catchup_wall_s"]}
            _require_business_summary(switchback_business)
            prep.require(admin_sql(postmaster_q, live.NATIVE_USER, app_key).strip() == initial_postmaster,
                         "PG postmaster restarted during dual-slot round")

            rounds_public.append({
                "round": r,
                "cutover": cut_summary,
                "drain_old_blue": drain_blue,
                "active_green_business": active_green_business,
                "cross_slot_retry": cross_retry,
                "switchback": switchback,
                "drain_green": drain_green,
                "switchback_business": switchback_business,
                "green_lease_fence_monotonic": green_lease["lease_fence_monotonic"],
                "green_stale_lease_fence_rejected": green_lease["stale_lease_fence_rejected"],
            })
            state["rounds_completed"] = r
        single_owner_public = evaluate_single_projection_owner(schema_columns, overlap_windows)
        ne["single_projection_owner"] = single_owner_public
    finally:
        _drop_checkpoint_audit(admin_sql)
        audit_cleanup_verified = True
    ne["audit_cleanup_verified"] = audit_cleanup_verified

    state["phase"] = "negative_controls"
    neg_nginx = _bad_nginx_negative(ingress, domain_base, BLUE_NODE)
    neg_ro = _read_only_mtls_negative(otp_dir, blue_src, ports, certs)
    controls = {**neg_ro, **neg_nginx}
    require_negative_controls(controls)

    state["phase"] = "final_witness"
    final_postmaster = admin_sql(postmaster_q, live.NATIVE_USER, app_key).strip()
    pg_pm_unchanged = (final_postmaster == initial_postmaster)
    final_sysid = admin_sql("SELECT system_identifier::text FROM pg_control_system()",
                            live.NATIVE_USER, app_key).strip()
    pg_sysid_unchanged = (final_sysid == pg["system_identifier"])
    cid_out = prep.command(["docker", "inspect", "--type", "container", "--format", "{{.Id}}",
                            pg["container_id"]], "read-only PG container id witness",
                           env={"PATH": "/usr/bin:/bin"}, timeout=15).strip()
    pg_cid_unchanged = (cid_out == pg["container_id"])
    prep.require(pg_pm_unchanged and pg_sysid_unchanged and pg_cid_unchanged,
                 "final PostgreSQL identity/uptime witness changed")

    j_pid_final = _unit_main_pid(journal_unit)
    j_pid_unchanged = (j_pid_final == j_pid0 and Path(f"/proc/{j_pid0}").is_dir()
                       and _proc_starttime(j_pid0) == j_starttime0)
    j_storage_unchanged = (Path(journal_data_dir).stat().st_uid == j_storage_uid0
                           and _proc_uid(j_pid0) == j_proc_uid0)
    w_loaded, w_eff = verify_journal_witness(otp_dir, ports["epmd"], cookie, machine_digest)
    j_server_final = journal_server_repr(otp_dir, ports["epmd"], cookie)
    j_server_unchanged = (j_server_final == j_server_repr0)
    prep.require(j_pid_unchanged and j_storage_unchanged and j_server_unchanged
                 and w_loaded == MACHINE_VERSION and w_eff == MACHINE_VERSION,
                 "final independent Journal witness changed")

    blue_final_iso = _slot_fd_and_app_witness(blue, journal_data_dir, otp_dir, ports["epmd"], cookie, pg["owner"])
    green_final_iso = _slot_fd_and_app_witness(green, journal_data_dir, otp_dir, ports["epmd"], cookie, pg["owner"])
    open_fds = sorted(set(blue_final_iso["open_journal_data_fds"] + green_final_iso["open_journal_data_fds"]))
    imboy_journal_started = (blue_final_iso["imboy_journal_app_started"]
                             or green_final_iso["imboy_journal_app_started"])
    prep.require(open_fds == [] and imboy_journal_started is False, "final slot Journal isolation failed")
    ingress.assert_master_unchanged()

    witnesses = {
        "pg_postmaster_unchanged": True, "pg_system_identifier_unchanged": True,
        "pg_container_id_unchanged": True, "journal_pid_unchanged": True,
        "journal_restarted": False, "journal_storage_uid_unchanged": True,
        "journal_server_id_unchanged": True,
        "journal_machine_version_loaded": w_loaded,
        "journal_machine_version_effective": w_eff,
        "nginx_master_unchanged": True, "nginx_master_pid": ingress.master_pid,
        "journal_pid": j_pid0, "journal_storage_uid": j_storage_uid0,
        "open_journal_data_fds": [], "imboy_journal_app_started": False,
    }
    summary = {
        "pg_postmaster_unchanged": True, "journal_pid_unchanged": True, "journal_restarted": False,
        "journal_machine_version_loaded": w_loaded, "journal_machine_version_effective": w_eff,
        "journal_server_id_unchanged": True, "contracts_compatible": True,
        "lease_fence_monotonic": True, "stale_lease_fence_rejected": True,
        "a2_send_ok": True, "a3_stored_copies": 1, "a4_ack_confirmed": True,
        "old_drain_readyz_503": True, "old_drain_ack_confirmed": True,
        "old_drain_new_write_1012": True, "nginx_master_unchanged": True,
        "cutover_all_200": all(rd["cutover"]["all_200"] and rd["switchback"]["all_200"] for rd in rounds_public),
        "cross_slot_stored_once": all(rd["cross_slot_retry"]["stored_copies"] == 1 for rd in rounds_public),
        "open_journal_data_fds": [], "imboy_journal_app_started": False,
        "inflight_persistent_ack_attested": bool(inflight_public and inflight_public.get("status") == "ATTESTED"),
        "single_projection_owner_attested": bool(single_owner_public and single_owner_public.get("status") == "ATTESTED"),
    }
    prep.require(summary["cutover_all_200"] and summary["cross_slot_stored_once"],
                 "aggregate summary invariants failed")

    state["phase"] = "receipt"
    bindings = {
        "blue_sha": BLUE_SHA, "blue_tree": BLUE_TREE, "green_sha": GREEN_SHA, "green_tree": GREEN_TREE,
        "journal_sha": JOURNAL_SHA, "journal_beam_sha256": machine_digest,
        "candidate_binding_sha256": prep.digest(cand_binding_path),
        "migration_head": head, "pg_container_id": pg["container_id"],
        "pg_system_identifier": pg["system_identifier"], "contracts_compatible": True,
        "manifest_contract_sha256": contracts_sha, "manifest_contract_keys": contract_keys,
    }
    if pair:
        bindings["fixture_journal_pin"] = bindings.pop("journal_sha")
        bindings["fixture_binding_sha256"] = bindings.pop("candidate_binding_sha256")
        bindings["pair_sha256"] = base["wip398"]["pair_sha256"]
        ci.clean_schema(admin_sql, head)
        if ci.formal_pair():
            prep.require(loaded_journal_beams(blue_src, green_src, otp_dir, ports["epmd"], cookie)
                         == base["loaded_journal_beams"], "Journal modules changed after switching")
        for slot in (blue, green):
            prep.require(_loaded_wip(slot, otp_dir, ports["epmd"], cookie)
                         == base["loaded_wip_beams"][slot["slot"]], "WIP modules changed")
    slots_public = {
        "blue": {"node": BLUE_NODE, "http_port": blue["http_port"], "unit": blue["unit"],
                 "open_journal_data_fds": blue_initial_fds, "imboy_journal_app_started": False,
                 "ra_app_started": False},
        "green": {"node": GREEN_NODE, "http_port": green["http_port"], "unit": green["unit"],
                  "open_journal_data_fds": green_initial_fds, "imboy_journal_app_started": False,
                  "ra_app_started": False},
        "loopback_only": True, "auto_migrate": False, "epmd_expected_registrations": True,
    }
    journal_public = {
        "unit": journal_unit, "node": JOURNAL_NODE, "pid": j_pid0,
        "storage_uid": j_storage_uid0, "machine_version_loaded": MACHINE_VERSION,
        "machine_version_effective": MACHINE_VERSION, "journal_lease_tenant_owner_match": True,
    }
    lease_public = {
        **lease_initial, "green_initial": lease_green,
        "initial_business": initial_business,
        "blue_open_journal_data_fds": blue_initial_fds,
        "green_open_journal_data_fds": green_initial_fds,
    }
    both_ev_attested = (inflight_public is not None and inflight_public.get("status") == "ATTESTED"
                        and single_owner_public is not None and single_owner_public.get("status") == "ATTESTED")
    missing_ev = (
        ([] if inflight_public is not None and inflight_public.get("status") == "ATTESTED" else ["inflight_persistent_ack"])
        + ([] if single_owner_public is not None and single_owner_public.get("status") == "ATTESTED" else ["single_projection_owner"])
    )
    sections = {
        "bindings": bindings, "slots": slots_public, "journal": journal_public,
        "lease_and_projector": lease_public, "rounds": rounds_public,
        "witnesses": witnesses, "summary": summary,
        "negative_controls": controls,
        "inflight_persistent_ack": inflight_public if inflight_public is not None else _unmeasured_inflight_ack(),
        "single_projection_owner": (
            single_owner_public if single_owner_public is not None
            else evaluate_single_projection_owner(schema_columns, overlap_windows)),
        "separate_new_conn_drain": new_conn_drains,
        "evidence_status": "COMPLETE_ATTESTED" if both_ev_attested else "EVIDENCE_INCOMPLETE_HOLD",
        "missing_evidence": missing_ev, "audit_cleanup_verified": audit_cleanup_verified,
        "cutover_attempted": True,
        "short_window": "NOT_RUN", "formal_window": "NOT_RUN", "long_default": "NOT_RUN",
        "formal_pg30": "NOT_RUN",
        "pg_stopped_or_restarted": False, "journal_stopped_or_restarted_during_rehearsal": False,
    }
    if both_ev_attested:
        doc = make_public_receipt("PASS", "DUALSLOT_PASS", "complete", base, sections)
    else:
        doc = make_public_receipt("HOLD", "HOLD", "complete", base, {
            **sections,
            "cutover_completed": True, "dualslot_integration_rehearsed": True,
            "hold_reason": "native_evidence_incomplete_not_attested",
        })
    return doc, {
        "job_root": str(job_root), "journal_data_dir": str(journal_data_dir),
        "blue_log": str(job_root / "blue/backend.private.log"),
        "green_log": str(job_root / "green/backend.private.log"),
        "journal_log": str(job_root / "journal/journal.private.log"),
        "nginx_log": str(ingress.prefix / "logs/error.log"),
    }


def _require_business_summary(biz):
    prep.require(biz.get("a2_send_ok") is True and biz.get("a4_ack_confirmed") is True
                 and biz.get("a3_attempts", 0) >= 2 and biz.get("a3_stored_copies") == 1,
                 "business A2/A3/A4 summary invariant failed")
    catchup = biz.get("catchup_wall_s", biz.get("a4_catchup_wall_s"))
    prep.require(isinstance(catchup, (int, float)) and 0.0 <= catchup <= CATCHUP_BUDGET_S,
                 "business catchup_wall_s outside budget")
    return True


def _wait_domain_node(domain_base, expected_node, timeout_s=20.0):
    deadline = time.monotonic() + timeout_s
    while time.monotonic() < deadline:
        st, body = _http_json(domain_base + "/readyz", 2.0)
        if st == 200 and isinstance(body, dict) and body.get("node") == expected_node:
            return True
        time.sleep(0.2)
    raise ValueError("domain /readyz did not converge to expected slot node")


async def _switch_and_sample_async(controller_mod, ingress, domain_base, domain_ws, tokens,
                                   signing_key, raw_dir, from_node, to_http, to_node):
    persistent = controller_mod.WSClient("persistent_domain", tokens["carol"]["uid"],
                                         tokens["carol"]["did"], tokens["carol"]["token"],
                                         domain_ws, raw_dir, signing_key=signing_key)
    await persistent.connect()
    try:
        async def delayed_switch():
            await asyncio.sleep(0.6)
            await asyncio.to_thread(ingress.switch, to_http)

        switch_task = asyncio.create_task(delayed_switch())
        samples = []
        start = time.monotonic()
        next_tick = start
        while time.monotonic() - start < SAMPLE_DURATION_S:
            st, body = await asyncio.to_thread(_http_json, domain_base + "/readyz", 2.0)
            node = body.get("node") if isinstance(body, dict) and isinstance(body.get("node"), str) else None
            samples.append((st, node))
            next_tick += SAMPLE_INTERVAL_S
            delay = next_tick - time.monotonic()
            if delay > 0:
                await asyncio.sleep(delay)
        await switch_task

        prep.require(ingress.assert_master_unchanged() is True, "Nginx master changed on reload")
        # Bounded convergence confirmation on top of the continuous sample window.
        deadline = time.monotonic() + 20.0
        converged = False
        while time.monotonic() < deadline:
            st, body = await asyncio.to_thread(_http_json, domain_base + "/readyz", 2.0)
            if st == 200 and isinstance(body, dict) and body.get("node") == to_node:
                converged = True
                break
            await asyncio.sleep(0.2)
        prep.require(converged, "domain /readyz did not flip to target node")

        persistent_connected = (not persistent.closed and persistent.ws is not None
                                and getattr(persistent.ws, "close_code", None) is None)
        pong_ok = False
        if persistent_connected:
            try:
                pong = await persistent.ws.ping()
                await asyncio.wait_for(pong, 5.0)
                pong_ok = True
            except Exception:
                pong_ok = False

        summary = summarize_samples(samples, from_node, to_node)
        prep.require(summary["all_200"] and summary["from_node_seen"] and summary["to_node_seen"]
                     and summary["final_node_matches_target"],
                     "continuous sampler observed non-200 or missing slot transition")
        prep.require(persistent_connected and pong_ok, "persistent domain WS dropped during cutover")
        summary["persistent_ws_connected"] = True
        summary["domain_node_flipped"] = True
        return summary
    finally:
        await _safe_close_client(persistent)


def _public_base():
    return {
        "blue_node": BLUE_NODE, "green_node": GREEN_NODE, "journal_node": JOURNAL_NODE,
        "pins": pins_block(),
    }


def _unmeasured_inflight_ack():
    return {
        "status": "NOT_ATTESTED", "via": "nginx_pre_cutover_persistent_socket",
        "measured": False, "substitutes_new_conn_drain": False,
        "distinct_from_new_conn_drain": True,
    }


def _native_evidence_doc(verdict, kind, phase, base, state):
    ne = state.get("native_evidence", {})
    inflight = ne.get("inflight_persistent_ack") or _unmeasured_inflight_ack()
    single = ne.get("single_projection_owner") or evaluate_single_projection_owner(
        ne.get("schema_columns", ["consumer_id", "last_partition_seq", "partition_key", "updated_at"]),
        ne.get("windows_list", []))
    missing = (
        ([] if inflight.get("status") == "ATTESTED" else ["inflight_persistent_ack"])
        + ([] if single.get("status") == "ATTESTED" else ["single_projection_owner"])
    )
    evidence_status = (
        "COMPLETE_ATTESTED" if not missing
        else ("EVIDENCE_INCOMPLETE_HOLD" if state.get("cutover_started") else "NOT_RUN")
    )
    return make_public_receipt(verdict, kind, phase, base, {
        "inflight_persistent_ack": inflight,
        "single_projection_owner": single,
        "separate_new_conn_drain": ne.get("separate_new_conn_drain", []),
        "evidence_status": evidence_status,
        "missing_evidence": missing,
        "audit_cleanup_verified": ne.get("audit_cleanup_verified") is True,
        "journal_identity": state.get("journal_identity", {}),
        "cutover_attempted": bool(state.get("cutover_started")),
        "pg_stopped_or_restarted": False,
        "short_window": "NOT_RUN", "long_default": "NOT_RUN", "formal_pg30": "NOT_RUN",
    })


def _run(args):
    tmp_parent = os.environ.get("RUNNER_TEMP")
    if not (tmp_parent and Path(tmp_parent).is_dir()):
        tmp_parent = None
    job_root = Path(tempfile.mkdtemp(prefix="pg30-dualslot-", dir=tmp_parent))
    job_root.chmod(0o700)
    out = args.out.resolve()
    out.mkdir(parents=True, exist_ok=True)
    state = {
        "phase": "preflight", "cutover_started": False, "rounds_completed": 0,
        "rounds_public": [], "hold_facts": {}, "journal_identity": {},
        "native_evidence": {
            "inflight_persistent_ack": None, "single_projection_owner": None,
            "separate_new_conn_drain": [], "windows_list": [],
            "audit_cleanup_verified": False,
        },
    }
    base = _public_base()
    private_info = {}
    doc = None
    rc = EXIT_FAIL
    try:
        with ExitStack() as stack:
            doc, private_info = _rehearse_inner(args, job_root, stack, state, base)
        if doc.get("verdict") == "HOLD":
            proof_path = out / "dualslot-hold.json"
            _write_json_private_replace(proof_path, doc)
            _write_json_private_replace(out / "dualslot-native-evidence.json",
                                        _native_evidence_doc("HOLD", "HOLD", "complete", base, state))
            _write_json_private_replace(job_root / "dualslot-receipt.private.json",
                                        {**doc, "private_paths": private_info})
            print(json.dumps({"verdict": "HOLD", "kind": "HOLD",
                              "receipt": str(proof_path)}, sort_keys=True))
            return EXIT_HOLD
        proof_path = out / "dualslot-proof.json"
        _write_json_private_replace(proof_path, doc)
        _write_json_private_replace(out / "dualslot-native-evidence.json",
                                    _native_evidence_doc("PASS", "DUALSLOT_PASS", "complete", base, state))
        _write_json_private_replace(job_root / "dualslot-receipt.private.json",
                                    {**doc, "private_paths": private_info})
        print(json.dumps({"verdict": "PASS", "kind": "DUALSLOT_PASS",
                          "receipt": str(proof_path)}, sort_keys=True))
        return EXIT_PASS
    except HoldPrecondition as err:
        private_info["hold_exception_type"] = type(err).__name__
        sections = {
            "hold": {
                "reason": "hold_after_ready_flag" if args.hold_after_ready else "optional_contract_precondition",
                "cutover_attempted": False,
                **state.get("hold_facts", {}),
            },
            "rounds_completed": state["rounds_completed"], "rounds": state["rounds_public"],
            "cutover_attempted": False, "formal_pg30": "NOT_RUN",
            "short_window": "NOT_RUN", "formal_window": "NOT_RUN",
        }
        phase = state["phase"] if state["phase"] in PHASES else "hold_after_ready"
        doc = make_public_receipt("HOLD", "HOLD", phase, base, sections)
        rc = EXIT_HOLD
        try:
            _write_json_private_replace(out / "dualslot-native-evidence.json",
                                        _native_evidence_doc("HOLD", "HOLD", phase, base, state))
        except Exception:
            pass
        try:
            _write_json_private_replace(out / "dualslot-hold.json", doc)
            _write_json_private_replace(job_root / "dualslot-receipt.private.json",
                                        {**doc, "private_debug": private_info})
        except Exception:
            pass
        print(json.dumps({"verdict": doc["verdict"], "kind": doc["kind"],
                          "phase": doc["phase"]}, sort_keys=True))
        return rc
    except Exception as err:
        try:
            _write_private_replace(job_root / "dualslot-private-failure.log",
                                   traceback.format_exc()[-20000:] + "\n")
        except Exception:
            pass
        private_info["failure_exception_type"] = type(err).__name__
        sections = {
            "rounds_completed": state["rounds_completed"], "rounds": state["rounds_public"],
            "cutover_attempted": bool(state["cutover_started"]), "formal_pg30": "NOT_RUN",
            "short_window": "NOT_RUN", "formal_window": "NOT_RUN",
        }
        phase = state["phase"] if state["phase"] in PHASES else "preflight"
        kind = "STAGE_FAIL" if state["cutover_started"] else "READINESS_FAIL"
        if phase == "readiness" and state.get("readiness_check") in READINESS_CHECKS:
            sections["readiness_check"] = state["readiness_check"]
            if state.get("checked_slot") in ("blue", "green"):
                sections["checked_slot"] = state["checked_slot"]
                if "probe_result" in state:
                    sections["probe_result"] = state["probe_result"]
                if "timeout_snapshot" in state:
                    sections["timeout_snapshot"] = state["timeout_snapshot"]
                    if "startup" in state:
                        sections["startup"] = state["startup"]
        if phase == "inflight_persistent" and "switch_probe" in state:
            sections["switch_probe"] = state["switch_probe"]
        if phase == "slot_start" and state.get("starting_slot") in ("blue", "green"):
            sections["starting_slot"] = state["starting_slot"]
        if phase == "preflight" and state.get("preflight_check") in PREFLIGHT_CHECKS:
            sections["preflight_check"] = state["preflight_check"]
        line = None
        tb = err.__traceback__
        while tb is not None:
            if Path(tb.tb_frame.f_code.co_filename).name == "dualslot_x64.py":
                line = tb.tb_lineno
            tb = tb.tb_next
        if isinstance(line, int) and 1 <= line <= 100000:
            sections["failure_line"] = line
        exc_name = type(err).__name__
        if re.fullmatch(r"[A-Za-z][A-Za-z0-9_]{0,39}", exc_name):
            sections["failure_class"] = exc_name
        try:
            doc = make_public_receipt("FAIL", kind, phase, base, sections)
        except Exception:
            # Bounded fallback without any dynamic fields beyond pinned constants.
            doc = {
                "stage": STAGE, "verdict": "FAIL",
                "kind": "STAGE_FAIL" if state["cutover_started"] else "READINESS_FAIL",
                "phase": phase if phase in PHASES else "preflight",
                "blue_node": BLUE_NODE, "green_node": GREEN_NODE,
            }
        rc = EXIT_FAIL

    try:
        _write_json_private_replace(out / "dualslot-failure.json", doc)
        _write_json_private_replace(out / "dualslot-native-evidence.json",
                                    _native_evidence_doc(doc["verdict"], doc["kind"], phase, base, state))
        _write_json_private_replace(job_root / "dualslot-receipt.private.json",
                                    {**doc, "private_debug": private_info})
    except Exception:
        pass
    print(json.dumps({"verdict": doc["verdict"], "kind": doc["kind"],
                      "phase": doc["phase"]}, sort_keys=True))
    return rc


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("repo", "blue-release", "green-release", "owned", "otp", "psql", "out"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--hold-after-ready", action="store_true",
                        help="after blue+green+Journal readiness, emit HOLD (exit 3) before any cutover")
    parser.add_argument("--prepare-formal-review", action="store_true",
                        help="write private T6 inputs after successful no-outage formal dual-slot rehearsal")
    args = parser.parse_args(argv)
    os.umask(0o077)
    if args.prepare_formal_review:
        prep.require(ci.formal_pair() and not args.hold_after_ready,
                     "T6 preparation requires a full no-outage formal pair rehearsal")
        ci.check_formal_selection()
    rc = _run(args)
    if rc == 0 and args.prepare_formal_review:
        _, candidate = ci.prepare_formal_review(controller, args.out.resolve())
        prep.write_json(ci.root() / "formal-review-pending.private.json", candidate)
    return rc


if __name__ == "__main__":
    sys.exit(main())
