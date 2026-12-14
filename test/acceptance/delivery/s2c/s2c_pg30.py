#!/usr/bin/env python3
"""Test a dedicated IMBoy instance. Stops/starts the named test PG Docker container.

Use a native token bound to each UID/DID. Fresh WS targets and registered device
identities are checked before stopping PG. JSONL on stdout. No runtime flags on IMBoy.
"""
import argparse
import asyncio
import base64
from dataclasses import asdict, dataclass, field
import hashlib
import http.client
import json
import os
from pathlib import Path
import re
import shutil
import tempfile
import signal
import subprocess
import sys
import time
from urllib.parse import urlencode, urlsplit
import uuid


def emit(event, **fields):
    print(json.dumps({"event": event, "time": time.time(), **fields}), flush=True)


def check(ok, message):
    if not ok:
        raise ValueError(message)


@dataclass(frozen=True)
class Device:
    role: str
    uid: str
    did: str
    token: str = field(repr=False)


def device(role, uid_role=None):
    uid = os.environ[(uid_role or role) + "_UID"]
    did = os.environ[role + "_DID"]
    token = os.environ[role + "_TOKEN"]
    payload = token.split(".")[1]
    claims = json.loads(base64.urlsafe_b64decode(payload + "=" * (-len(payload) % 4)))
    check(uid == str(claims["uid"]) and did == claims["did"] and claims["sub"] == "tk",
          "wrong fixture identity for " + role)
    return Device(role, uid, did, token)


def isolated_pg_container(info, expected_id):
    """Validate the *specific* dedicated container before sending any fixture write.

    TEST_PG_CONTAINER_ID is the operator's explicit confirmation of this target.
    The exact full ID and a disabled restart policy bind the outage observation.
    pg_control_system is checked later, before fixture writes and docker stop.
    """
    cid = info.get("Id", "")
    check(isinstance(cid, str) and re.fullmatch(r"[0-9a-f]{64}", cid),
          "Docker inspect returned no immutable container ID")
    check(isinstance(expected_id, str) and expected_id == cid,
          "TEST_PG_CONTAINER_ID does not match inspected full ID")
    check(info.get("State", {}).get("Running") is True,
          "dedicated test PG container is not running")
    restart_policy = info.get("HostConfig", {}).get("RestartPolicy") or {}
    check(restart_policy.get("Name", "no") in ("", "no"),
          "test PG Docker container auto-restarts and invalidates outage evidence")
    return cid


def pg_rows(sql, params=()):
    import psycopg
    with psycopg.connect(connect_timeout=3, autocommit=True,
                         options="-c default_transaction_read_only=on -c statement_timeout=5000") as conn:
        return conn.execute(sql, params).fetchall()


def docker(*args):
    return subprocess.run(["docker", *args], check=True, text=True, capture_output=True,
                          timeout=45).stdout.strip()


async def eventually(probe, timeout, description):
    try:
        async with asyncio.timeout(timeout):
            while True:
                value = await probe()
                if value:
                    return value
                await asyncio.sleep(.5)
    except TimeoutError:
        raise ValueError("observation timed out: " + description) from None


def headers(d):
    return {"authorization": "Bearer " + d.token, "did": d.did, "cos": "mac", "vsn": "1.0.0"}


def ws(url, d):
    from websockets.asyncio.client import connect
    return connect(url, subprotocols=["imboy-json"], additional_headers=headers(d),
                   open_timeout=10, close_timeout=3)


async def reply(sock, mid, confirm=False):
    async with asyncio.timeout(12):
        while True:
            raw = await sock.recv()
            try:
                frame = json.loads(raw)
            except (ValueError, UnicodeError):
                continue
            if isinstance(frame, dict) and mid in (frame.get("id"), frame.get("in_reply_to")):
                if confirm and frame.get("type") not in ("CLIENT_ACK_CONFIRM", "CLIENT_ACK_ERROR"):
                    continue
                return frame


@dataclass(frozen=True)
class Action:
    kind: str
    target: str
    to: str
    mid: str
    private: bool = False
    author: str | None = None

    @property
    def action(self):
        return self.kind + ("_DEL_FOR_ME" if self.private else "_DEL_EVERYONE")

    def source_partition(self, actor):
        if self.kind == "C2G":
            return "c2g:" + self.to
        low, high = sorted((int(actor.uid), int(self.to)))
        return f"c2c:{low}:{high}"

    def recipient(self, actor, device):
        if self.private:
            return device.uid == actor.uid
        return self.kind == "C2G" or device.uid in (actor.uid, self.to)

    def request(self, sender):
        return {"type": "S2C", "id": self.mid, "action": self.action, "from": sender.uid,
                "to": self.to, "payload": {"old_msg_id": self.target}}


async def heartbeat_until(sock, deadline):
    from websockets.exceptions import ConnectionClosed
    while deadline > time.monotonic():
        await asyncio.sleep(min(20, max(0, deadline - time.monotonic())))
        await sock.send("ping")
        try:
            async with asyncio.timeout(8):
                while await sock.recv() != "pong":
                    pass
        except ConnectionClosed as err:
            # A server-side close while PG is down is the fail-closed lease wall:
            # the session lease can neither be renewed nor verified. Keep the wire
            # evidence (close code/reason) instead of only an ExceptionGroup leaf.
            emit("heartbeat_closed", code=err.rcvd.code if err.rcvd else None,
                 reason=err.rcvd.reason if err.rcvd else None)
            raise


def leaves(err):
    """Flatten nested ExceptionGroups down to their leaf exception objects."""
    if isinstance(err, BaseExceptionGroup):
        for child in err.exceptions:
            yield from leaves(child)
    else:
        yield err


async def confirm_device_ack(socket, d, mid, attempt):
    await socket.send(f"CLIENT_ACK,S2C,{mid},{d.did}")
    ack = await reply(socket, mid, confirm=True)
    check(ack.get("type") == "CLIENT_ACK_CONFIRM" and ack.get("action") == "CLIENT_ACK_CONFIRM"
          and ack.get("id") == mid and ack.get("in_reply_to") == mid, "missing correlated device ACK confirm")
    emit("ws_device_ack_confirm", role=d.role, did=d.did, notification=mid, attempt=attempt)


async def make_targets(sock, sender, bob, gid, n, bob_socket=None):
    actions = []
    batch = [("C2C", bob.uid, sender, sock, False), ("C2G", gid, sender, sock, False)]
    if bob_socket:
        batch.append(("C2G", gid, bob, bob_socket, True))
    for _ in range(n):
        for kind, to, author, origin, private in batch:
            target, mid = uuid.uuid4().hex, uuid.uuid4().hex
            frame = {"type": kind, "id": target, "from": author.uid, "to": to,
                     "msg_type": "text", "payload": {"content": "s2c223/" + target},
                     "created_at": int(time.time() * 1000)}
            await origin.send(json.dumps(frame))
            ack = await reply(origin, target)
            check(ack.get("type") == kind + "_SERVER_ACK" and ack.get("in_reply_to") == target,
                  "fixture message was not accepted")
            a = Action(kind, target, to, mid, private, author.uid)
            actions.append(a)
            emit("fixture_target", action=a.action, operation=a.mid, target=a.target,
                 original_author=author.uid, operator=sender.uid, scope=to)
    return actions


async def targets_exist(actions, owner, count):
    for a in actions:
        # kind is chosen only by make_targets above.
        rows = await asyncio.to_thread(pg_rows, "SELECT count(*) FROM public.msg_" + a.kind.lower()
                                      + " WHERE msg_id=%s AND from_id=%s AND to_id=%s",
                                      (a.target, int(a.author or owner.uid), int(a.to)))
        if rows != [(count,)]:
            return False
    return True


async def check_warmup_content(actions, owner):
    sequences = {}
    for a in actions:
        # msg_c2g has no conv_seq. The source projector commits its sequence in
        # the existing recipient snapshot, bound to the original author/group.
        if a.kind == "C2G":
            sql = ("SELECT m.msg_type,m.payload,s.conv_seq FROM public.msg_c2g m "
                   "JOIN public.msg_c2g_recipient_snapshot s "
                   "ON s.msg_id=m.msg_id AND s.from_id=m.from_id AND s.to_gid=m.to_id "
                   "AND s.created_at=m.created_at "
                   "WHERE m.msg_id=%s AND m.from_id=%s AND m.to_id=%s")
        else:
            sql = ("SELECT msg_type,payload,conv_seq FROM public.msg_c2c "
                   "WHERE msg_id=%s AND from_id=%s AND to_id=%s")
        rows = await asyncio.to_thread(pg_rows, sql,
                                      (a.target, int(a.author or owner.uid), int(a.to)))
        check(len(rows) == 1 and rows[0][0] == "text", "ambiguous fixture original")
        body = rows[0][1]
        if isinstance(body, str):
            body = json.loads(body)
        check(isinstance(body, dict) and body.get("content") == "s2c223/" + a.target,
              "stored fixture content differs from WS warm-up")
        seq = rows[0][2]
        check(isinstance(seq, int) and seq > 0, "missing source conversation sequence")
        sequences[a] = seq
    return sequences


@dataclass(frozen=True)
class Receipt:
    event_id: str
    partition: str
    seq: int


def classify_reply(resp, a, actor):
    """Current product receipt contract (#281/#283): the accepted reply keeps the
    client's action at the top level and carries journal_event_id / partition_key /
    s2c_seq / status="accepted" / target_msg_id as flat frame fields; explicit
    refusals keep the action with status="rejected" and a reason."""
    if resp.get("id") != a.mid or resp.get("type") != "S2C":
        return "unknown", None
    if resp.get("action") == a.action and resp.get("status") == "accepted":
        eid = resp.get("journal_event_id")
        part = resp.get("partition_key")
        seq = resp.get("s2c_seq")
        if (str(resp.get("to")) == a.to and resp.get("target_msg_id") == a.target
                and isinstance(eid, str)
                and re.fullmatch(r"s2cdel:[0-9A-F]{64}", eid)
                and part == "s2cdel:" + a.source_partition(actor)
                and type(seq) is int and seq > 0):
            return "accepted", Receipt(eid, part, seq)
        return "invalid_receipt", None
    if resp.get("status") == "rejected":
        return "refused", None
    return "unknown", None


async def delete(sock, sender, a, phase):
    await sock.send(json.dumps(a.request(sender)))
    resp = await reply(sock, a.mid)
    verdict, receipt = classify_reply(resp, a, sender)
    # Refusal detail is scalar protocol data (never a credential): record it so a
    # lease-wall refusal is attributable from the receipt alone.
    emit("sender_reply", phase=phase, action=a.action, operation=a.mid, target=a.target,
         returned_action=resp.get("action"), outcome=verdict, wal=asdict(receipt) if receipt else None,
         reply_status=resp.get("status"), reply_reason=resp.get("reason"),
         reply_retryable=resp.get("retryable"))
    return verdict, receipt


def compare_attempts(results):
    receipts = [r for _, r in results if r is not None]
    if receipts:
        return ("accepted" if len(set(receipts)) == 1 else "receipt_conflict"), receipts[0]
    if results and all(status == "refused" for status, _ in results):
        return "refused", None
    return "unknown", None


def mark_unattempted(actions, attempts, error):
    """Record every wave phase never sent on the outage socket as not attempted.

    compare_attempts still classifies such an action as unknown: an absent reply is
    no evidence either way, and reconciliation reports it instead of inferring.
    """
    for a in actions:
        while len(attempts[a]) < 2:
            phase = ("outage", "same_id_replay")[len(attempts[a])]
            attempts[a].append(("not_attempted", None))
            emit("missing_reply", phase=phase, operation=a.mid, target=a.target,
                 outcome="not_attempted", error=error)


def failed_checks(attempts):
    return sum(1 for results in attempts.values() for status, _ in results if status != "accepted")


async def outage_waves(sock, sender, actions, attempts, start, step):
    """Run the fixed waves and the closing heartbeat on the single outage socket.

    Returns the exception that ended use of the socket (the fail-closed lease wall
    closes it with 1013), or None when every wave ran. Nothing is raised: PG
    sampling must continue to the end of the window and reconciliation must run
    after recovery either way.
    """
    from websockets.exceptions import ConnectionClosed
    try:
        for i, offset in enumerate((0, 900, 1710)):
            await heartbeat_until(sock, start + offset)
            for a in actions[i*step:(i+1)*step]:
                for phase in ("outage", "same_id_replay"):
                    try:
                        attempts[a].append(await delete(sock, sender, a, phase))
                    # A late reply leaves the socket usable (TimeoutError is an
                    # OSError, so it must be matched first); a closed one does not.
                    except TimeoutError as err:
                        attempts[a].append(("unknown", None))
                        emit("missing_reply", phase=phase, operation=a.mid, target=a.target,
                             outcome="unknown", error=type(err).__name__)
                    except (OSError, EOFError, ConnectionClosed) as err:
                        attempts[a].append(("unknown", None))
                        emit("missing_reply", phase=phase, operation=a.mid, target=a.target,
                             outcome="unknown", error=type(err).__name__)
                        raise
        # The final action wave starts at 1710 s. Keep the same socket alive
        # through the remaining outage window without concurrent recv.
        await heartbeat_until(sock, start + 1800)
    except (OSError, EOFError, ConnectionClosed) as err:
        close = getattr(err, "rcvd", None)
        emit("outage_socket_lost", elapsed=round(time.monotonic()-start, 3), error=type(err).__name__,
             close_code=close.code if close else None, close_reason=close.reason if close else None)
        mark_unattempted(actions, attempts, type(err).__name__)
        return err
    return None


def timeline_readers(a):
    rows = pg_rows("SELECT to_uid FROM public.msg_c2g_timeline WHERE msg_id=%s AND to_gid=%s",
                   (a.target, int(a.to)))
    return {row[0] for row in rows}


def projection_rows(a, actor, consumer):
    source = a.source_partition(actor)
    return pg_rows("SELECT t.event_id,t.conv_seq,t.hidden_for_uid,c.last_partition_seq "
                   "FROM public.msg_s2c_delete_tombstone t LEFT JOIN public.msg_journal_projector_checkpoint c "
                   "ON c.consumer_id=%s AND c.partition_key=%s WHERE t.conv_key=%s AND t.msg_id=%s",
                   (consumer, "s2cdel:" + source, source, a.target))


def source_position(a, actor, consumer, conv_seq):
    source = a.source_partition(actor)
    if a.kind == "C2C":
        mapping = pg_rows("SELECT cutover_epoch,%s::bigint-conv_start_seq+journal_start_seq "
                          "FROM public.msg_journal_c2c_cutover WHERE partition_key=%s AND state='active'",
                          (conv_seq, source))
    else:
        mapping = pg_rows("SELECT cutover_epoch,%s::bigint-pg_high_water_seq "
                          "FROM public.msg_journal_c2g_cutover WHERE group_id=%s", (conv_seq, int(a.to)))
    if len(mapping) != 1:
        return None
    epoch, position = mapping[0]
    cursor = pg_rows("SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint "
                     "WHERE consumer_id=%s AND partition_key=%s AND last_partition_seq >= %s",
                     (consumer, source, position))
    return (epoch, position, cursor[0][0]) if position > 0 and cursor else None


def projected(rows, receipt, actor, a, original_seq):
    return (len(rows) == 1 and rows[0][:3] == (receipt.event_id, original_seq, int(actor.uid) if a.private else 0)
            and isinstance(rows[0][3], int) and rows[0][3] >= receipt.seq)


def notification_id(receipt, uid):
    digest = hashlib.sha256((receipt.event_id + "|" + str(int(uid))).encode("ascii")).hexdigest()
    return "s2c-" + digest[:32]


def offline(url, d, ids=None):
    u = urlsplit(url)
    conn = (http.client.HTTPSConnection if u.scheme == "wss" else http.client.HTTPConnection)(
        u.hostname, u.port, timeout=8)
    try:
        h = headers(d)
        if ids is None:
            # Pull the way the supported client does (message_offline.dart sends
            # c2c_cursor=wal:start). A timestamp-only pull is answered 503 for a
            # busy device whose first scan budget is all acknowledged references
            # (msg_journal_c2c_offline:response/3, legacy clause), which also hides
            # the S2C section; that behaviour is tracked as GAPS G15, not bypassed
            # silently. The S2C assertions below are the same for both pull styles.
            conn.request("GET", "/api/v1/msg/offline?" + urlencode(
                {"did": d.did, "limit": 100, "c2c_cursor": "wal:start"}), headers=h)
        else:
            h["content-type"] = "application/json"
            conn.request("POST", "/api/v1/msg/offline_ack", json.dumps(
                {"type": "s2c", "msg_ids": ids, "did": d.did}), headers=h)
        resp = conn.getresponse()
        check(resp.status == 200, "offline API HTTP " + str(resp.status))
        body = json.load(resp)
        check(body["code"] == 0, "offline API error " + str(body["code"]))
        if ids is not None:
            check(body["payload"]["processed_count"] == len(ids), "ACK count differs")
            return
        page = body["payload"]["s2c"]
        check(page["has_more"] is False, "dedicated device backlog exceeds one page")
        return page["list"]
    finally:
        conn.close()


def index_rows(rows, actions, sender, d):
    targets = {a.target: a for a in actions}
    seen = {}
    for row in rows:
        key = row["payload"]["old_msg_id"]
        check(key in targets, "unexpected target in dedicated S2C inbox")
        a = targets[key]
        check(a.recipient(sender, d) and row["action"] == a.action and str(row["from"]) == sender.uid
              and str(row["to"]) == d.uid, "notification scope differs")
        if a.kind == "C2G":
            group = row["payload"].get("to")  # Flutter MessageS2CService consumes this exact field
            check(str(group) == a.to and str(row["payload"].get("gid")) == a.to,
                  "notification lacks the authorized group in Flutter payload.to")
        else:
            check(row["payload"].get("peer_id") == a.to,
                  "direct notification lacks its original peer scope")
        mid = row["id"]
        check(isinstance(mid, str) and mid and key not in seen and mid not in seen.values(),
              "duplicate or missing notification identity")
        seen[key] = mid
    return seen


def flutter_patch_fingerprint(root):
    # Record both staged and unstaged changes in addition to HEAD. A committed
    # candidate is valid: an empty diff has the standard SHA-256 empty digest.
    diff = subprocess.check_output(
        ["git", "diff", "--binary", "HEAD", "--"], cwd=root, timeout=15,
    )
    return hashlib.sha256(diff).hexdigest()


def flutter_candidate(root, expected):
    root = Path(root).resolve()
    check(shutil.which("flutter") is not None, "Flutter executable required for host application check")
    for path in ("test/unit_test/service", "test/fixtures/sqlite_migration", ".dart_tool/package_config.json"):
        check((root / path).exists(), "candidate Flutter checkout needs pub get and " + path)
    sha = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=root, text=True,
                                  timeout=15).strip()
    check(sha == expected, "Flutter checkout and supplied FLUTTER_SHA differ")
    diff_sha = flutter_patch_fingerprint(root)
    check(Path(__file__).with_name("s2c_observed_apply_test.dart").is_file(), "missing bundled Flutter test")
    emit("flutter_candidate_worktree_verified", head_sha=sha,
         tracked_diff_sha256=diff_sha)
    return root


def apply_with_flutter(root, d, original, observations, repeated, expected):
    # Use only this run's synthetic rows. Never pass account/DB credentials to the test.
    with tempfile.TemporaryDirectory(prefix="s2c223-host-") as scratch:
        temp = Path(scratch)
        nonce = uuid.uuid4().hex
        input_path, result_path = temp/"input.json", temp/"result.json"
        with tempfile.NamedTemporaryFile(mode="w", dir=root/"test/unit_test/service",
                                         prefix="s2c223_", suffix="_test.dart", delete=False) as test:
            test.write(Path(__file__).with_name("s2c_observed_apply_test.dart").read_text())
        test_path = Path(test.name)
        try:
            input_path.write_text(json.dumps(dict(nonce=nonce, role=d.role, did=d.did, uid=d.uid,
                                                  originals=original, observed=observations,
                                                  redelivered=repeated)))
            env = {key: value for key, value in os.environ.items()
                   if not key.startswith(("PG", "BOB", "ALICE", "CAROL")) and
                   not any(word in key for word in ("SECRET", "PASSWORD", "TOKEN", "CREDENTIAL"))}
            env.update(S2C223_INPUT=str(input_path), S2C223_RESULT=str(result_path),
                       S2C223_DEVICE_DB=str(temp/"device.sqlite"))
            cp = subprocess.run(["flutter", "test", "--no-pub", "--concurrency=1", str(test_path.relative_to(root))],
                                cwd=root, env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                text=True, timeout=240)
            if cp.returncode:
                sys.stderr.write(cp.stdout[-7000:] + "\n")
                raise ValueError("candidate Flutter application check failed before device ACK: " + d.role)
            check(result_path.is_file(), "Flutter completed without an application receipt")
            receipt = json.loads(result_path.read_text())
            check(receipt == dict(nonce=nonce, role=d.role, applied=expected),
                  "Flutter receipt differs from exact expected target/notification pairs")
            for target, notification in expected.items():
                emit("host_flutter_sqlite_applied_before_ack", role=d.role, target=target,
                     notification=notification)
        finally:
            test_path.unlink(missing_ok=True)


async def check_devices(url, sender, devices, accepted, flutter_root=None, uncertain=()):
    first = {}
    uncertain_targets = {a.target for a in uncertain}
    async def observed_rows(d):
        rows = await asyncio.to_thread(offline, url, d)
        return [r for r in rows if r["payload"]["old_msg_id"] not in uncertain_targets]
    for d in devices:
        expected = [a for a in accepted if a.recipient(sender, d)]
        excluded = [a for a in accepted if not a.recipient(sender, d)]
        if not expected:
            check((await observed_rows(d)) == [], "unexpected device notifications")
            for a in excluded:
                emit("device_excluded", role=d.role, uid=d.uid, did=d.did, action=a.action, target=a.target)
            continue
        async def complete():
            rows = await observed_rows(d)
            mapping = index_rows(rows, expected, sender, d)
            return (rows, mapping) if len(mapping) == len(expected) else None
        observed, current = await eventually(complete, 90, d.role)
        for a in excluded:
            emit("device_excluded", role=d.role, uid=d.uid, did=d.did, action=a.action, target=a.target)
        # Lose the first ACK on purpose. Same DID pulls its unacknowledged items again.
        repeated = await observed_rows(d)
        again = index_rows(repeated, expected, sender, d)
        check(again == current, "ACK loss did not preserve all notification identities")
        for a in expected:
            reference = first.setdefault((d.uid, a.target), current[a.target])
            check(current[a.target] == reference, "recipient devices saw different notification identities")
            check(reference == notification_id(accepted[a], d.uid), "notice not bound to WAL event and recipient")
            emit("device_read_twice", role=d.role, uid=d.uid, did=d.did, action=a.action,
                 operation=a.mid, target=a.target, event_id=accepted[a].event_id, notification=reference)
        if flutter_root:
            originals = {a.target: dict(kind=a.kind, to=a.to, actor=sender.uid,
                                        **{"from": a.author or sender.uid}) for a in expected}
            await asyncio.to_thread(apply_with_flutter, flutter_root, d, originals, observed, repeated, current)
        ids = list(current.values())
        if d.role == "BOB":
            async with ws(url, d) as socket:
                check(socket.subprotocol == "imboy-json", "device WS protocol differs")
                for mid in ids:
                    await confirm_device_ack(socket, d, mid, 1)
                    await confirm_device_ack(socket, d, mid, 2)
                async def drained():
                    return (await observed_rows(d)) == []
                await eventually(drained, 20, "WS ACKs clear only Bob's first device")
        else:
            await asyncio.to_thread(offline, url, d, ids)
            await asyncio.to_thread(offline, url, d, ids)
        remaining = await observed_rows(d)
        check(remaining == [], "device-scoped ACK did not clear checked items")
        emit("device_ack_and_repeat", role=d.role, uid=d.uid, did=d.did, count=len(ids))
    for a in accepted:
        expected_uids = {d.uid for d in devices if a.recipient(sender, d)}
        actual = {uid: mid for (uid, target), mid in first.items() if target == a.target}
        check(set(actual) == expected_uids and len(set(actual.values())) == len(expected_uids),
              "each eligible UID, including the operator, needs its own notification identity")


async def run(args):
    from psycopg import pq
    from websockets.exceptions import ConnectionClosed
    sender, bob, bob2, carol = device("ALICE"), device("BOB"), device("BOB2", "BOB"), device("CAROL")
    gid = str(int(os.environ["TEST_GID"]))
    members = {int(d.uid) for d in (sender, bob, carol)}
    check(len(members) == 3 and bob.did != bob2.did, "need 3 distinct UIDs and two Bob devices")
    alice2 = device("ALICE2", "ALICE")
    check(sender.did != alice2.did, "durable deletion needs two distinct Alice devices")
    devices = (bob, bob2, carol, sender, alice2)
    info = json.loads(docker("inspect", "--type", "container", args.pg_container))[0]
    cid = isolated_pg_container(info, os.environ.get("TEST_PG_CONTAINER_ID"))
    sysid = pg_rows("SELECT system_identifier::text FROM pg_control_system()")[0][0]
    version = int(pg_rows("SHOW server_version_num")[0][0])
    check(version // 10000 == 18, "requires PostgreSQL 18")
    control_data = docker("exec", "-e", "LC_ALL=C", cid, "pg_controldata", info_data_dir(info))
    check(any(line.partition(":")[0].strip() == "Database system identifier"
              and line.partition(":")[2].strip() == sysid for line in control_data.splitlines()),
          "test container and configured PG cluster differ")
    check(set(r[0] for r in pg_rows("SELECT user_id FROM public.group_member WHERE group_id=%s "
                                    "AND status=1", (int(gid),))) == members, "dedicated three-user group required")
    days = int(os.environ.get("TEST_DEVICE_ACTIVE_DAYS", "30"))
    check(days >= 1, "positive device active window required for this fixture")
    emit("device_active_days_supplied", days=days)
    for d in devices:
        check(pg_rows("SELECT COUNT(*) FROM public.user_device WHERE user_id=%s AND device_id=%s "
                      "AND status=1 AND last_active_at >= now() + interval '35 minutes' - make_interval(days=>%s)",
                      (int(d.uid), d.did, days)) == [(1,)], "device must be active: " + d.role)
        # Offline GET can persist per-device suppression receipts. Use SQL here
        # so --preflight-only remains read-only; exercise REST after preflight.
        check(pg_rows("SELECT COUNT(*) FROM public.msg_s2c WHERE to_id=%s", (int(d.uid),)) == [(0,)],
              "dedicated S2C inbox must start empty: " + d.role)
    for name in ("BACKEND_SHA","JOURNAL_SHA","FLUTTER_SHA"):
        value = os.environ[name]
        check(len(value) == 40 and all(x in '0123456789abcdef' for x in value), name + " must be a commit SHA")
        emit("candidate_supplied", repository=name, sha=value)
    flutter_root = flutter_candidate(args.flutter_root, os.environ["FLUTTER_SHA"]) if args.flutter_root else None
    consumer = os.environ.get("TEST_PROJECTOR_CONSUMER", "postgres-projector-v1")
    check(consumer, "missing PG projector consumer")
    # Validate deployment of the candidate read model and grants while PG is healthy.
    pg_rows("SELECT event_id,conv_key,conv_seq,hidden_for_uid FROM public.msg_s2c_delete_tombstone LIMIT 0")
    pg_rows("SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint LIMIT 0")
    if args.preflight_only:
        emit("preflight_pass", pg_container=cid, pg_system_identifier=sysid,
             runtime_candidate_sha_attestation="NOT_RUN", fixture_writes=0,
             session_authentication="NOT_RUN", container_stop_attempted=False)
        return
    for d in devices:
        check(offline(args.ws, d) == [], "dedicated device offline inbox differs: " + d.role)
    async with ws(args.ws, sender) as sock:
        check(sock.subprotocol == "imboy-json", "IMBoy JSON protocol required")
        if args.include_for_me:
            async with ws(args.ws, bob) as bob_socket:
                check(bob_socket.subprotocol == "imboy-json", "Bob fixture WS requires IMBoy JSON protocol")
                actions = await make_targets(sock, sender, bob, gid, 3, bob_socket)
        else:
            actions = await make_targets(sock, sender, bob, gid, 3)
        await eventually(lambda: targets_exist(actions, sender, 1), 90, "fixtures reach named PG")
        original_sequences = await check_warmup_content(actions, sender)
        timelines = {}
        for a in actions:
            epoch, position, source_cursor = await eventually(
                lambda: asyncio.to_thread(source_position, a, sender, consumer, original_sequences[a]),
                90, "fixture in active Journal source mapping and contiguous PG checkpoint")
            emit("source_projection_observed", action=a.action, operation=a.mid, target=a.target,
                 partition=a.source_partition(sender), epoch=epoch, source_seq=position,
                 original_conv_seq=original_sequences[a], pg_checkpoint=source_cursor, consumer=consumer)
            if a.private:
                async def ready():
                    readers = await asyncio.to_thread(timeline_readers, a)
                    return readers if {int(sender.uid), int(carol.uid)} <= readers else None
                timelines[a] = await eventually(ready, 90, "private fixture reaches Alice and Carol timelines")
        emit("fixture_bound_to_pg", pg_container=cid, system_identifier=sysid, server_version_num=version)
        failures = 0
        attempts = {a: [] for a in actions}
        stop = asyncio.create_task(asyncio.to_thread(docker, "stop", "--time", "15", cid))
        try:
            await asyncio.shield(stop)
            async def quiet():
                return await asyncio.to_thread(pq.PGconn.ping, b"connect_timeout=2") == pq.Ping.NO_RESPONSE
            await eventually(quiet, 20, "PG stop")
            start = last = time.monotonic()
            async def sample():
                nonlocal last
                while True:
                    check(await quiet(), "PG reachable during outage")
                    now = time.monotonic()
                    check(now-last < 6, "unobserved PG sampling gap")
                    last = now
                    emit("pg_no_response", elapsed=round(now-start, 3))
                    if now-start >= 1800:
                        return
                    await asyncio.sleep(1)
            async with asyncio.TaskGroup() as group:
                group.create_task(sample())
                socket_lost = await outage_waves(sock, sender, actions, attempts, start,
                                                 3 if args.include_for_me else 2)
            failures = failed_checks(attempts) + int(socket_lost is not None)
            emit("outage_complete", seconds=round(last-start, 3), failed_sender_checks=failures,
                 socket_lost=type(socket_lost).__name__ if socket_lost else None)
        finally:
            # Even a stop timeout can follow a successful stop. Restore this exact test container.
            await asyncio.gather(stop, return_exceptions=True)
            await asyncio.to_thread(docker, "start", cid)
            async def healthy():
                return await asyncio.to_thread(pq.PGconn.ping, b"connect_timeout=2") == pq.Ping.OK
            await eventually(healthy, 120, "PG recovery")
            emit("pg_recovered", pg_container=cid)
            recovered_at = time.monotonic()
        accepted, refused, uncertain = {}, [], []
        for a, results in attempts.items():
            outcome, receipt = compare_attempts(results)
            present = await targets_exist([a], sender, 1)
            rows = await asyncio.to_thread(projection_rows, a, sender, consumer)
            emit("post_restore_first_observation", action=a.action, target=a.target, operation=a.mid,
                 outcome=outcome, attempts=[s for s, _ in results], original_present=present,
                 projection_rows=rows, consumer=consumer, wal=asdict(receipt) if receipt else None)
            if outcome == "accepted":
                accepted[a] = receipt
            elif outcome == "refused":
                refused.append(a)
            else:
                failures += 1
                uncertain.append(a)
        check(len({r.event_id for r in accepted.values()}) == len(accepted)
              and len({(r.partition, r.seq) for r in accepted.values()}) == len(accepted),
              "distinct deletes share one WAL identity or position")
        for a, receipt in accepted.items():
            async def applied():
                rows = await asyncio.to_thread(projection_rows, a, sender, consumer)
                return rows[0] if projected(rows, receipt, sender, a, original_sequences[a]) else None
            event_id, conv_seq, hidden, cursor = await eventually(applied, 180, "matching tombstone and PG checkpoint")
            check(await targets_exist([a], sender, int(a.private)), "original row differs after delete projection")
            if a.private:
                readers = await asyncio.to_thread(timeline_readers, a)
                check(readers == timelines[a] - {int(sender.uid)}, "private delete affected the wrong group timeline")
                emit("private_timeline_observed", target=a.target, before=sorted(timelines[a]), after=sorted(readers))
            emit("delete_projection_observed", target=a.target, operation=a.mid, action=a.action,
                 hidden_for_uid=hidden, original_conv_seq=conv_seq, event_id=event_id, partition=receipt.partition,
                 wal_seq=receipt.seq, pg_checkpoint=cursor, consumer=consumer, original_present=a.private,
                 # Upper bound only: the first observation after PG answered, not the
                 # projector's own completion time.
                 observed_after_recovery_s=round(time.monotonic() - recovered_at, 3))
        if refused:
            for a in refused:
                check(await targets_exist([a], sender, 1) and not await asyncio.to_thread(projection_rows, a, sender, consumer),
                      "explicit refusal changed its original or tombstone")
                if a.private:
                    check(await asyncio.to_thread(timeline_readers, a) == timelines[a], "refused private delete changed timeline")
            for d in devices:
                rows = await asyncio.to_thread(offline, args.ws, d)
                leaked = {a.target for a in refused} & {r["payload"]["old_msg_id"] for r in rows}
                check(not leaked, "explicit refusal produced a device notification")
                emit("negative_inbox_observation", role=d.role, checked=len(refused))
        for a in uncertain:
            rows = await asyncio.to_thread(projection_rows, a, sender, consumer)
            emit("uncertain_projection_observation", target=a.target, operation=a.mid, projection_rows=rows,
                 original_present=await targets_exist([a], sender, 1))
        if accepted:
            await check_devices(args.ws, sender, devices, accepted, flutter_root, uncertain)
        emit("post_restore_complete", accepted=len(accepted), refused=len(refused), uncertain=len(uncertain),
             failed_sender_checks=failures, socket_lost=type(socket_lost).__name__ if socket_lost else None)
        check(socket_lost is None, "server closed the outage socket before the window ended (lease wall)")
        check(failures == 0, "one or more outage operations lacked a successful correlated reply")
        emit("protocol_probe_pass", duration=last-start, action_count=len(actions),
             coverage="wire replies / physical PG rows / per-DID offline and repeated ACK",
             host_flutter_sqlite="PASS" if flutter_root else "NOT_RUN",
             physical_device_ui="NOT_RUN", production_wal_receipt="PASS", pg_delete_checkpoint="PASS",
             raw_raft_quorum_audit="NOT_RUN", raft_consumer_checkpoint="NOT_RUN", leave_before_delivery="NOT_RUN",
             everyone_operator_two_devices="PASS",
             private_two_devices="PASS" if args.include_for_me else "NOT_RUN",
             all_three_delete_actions="PASS" if args.include_for_me else "NOT_RUN",
             all_durable_s2c_actions="NOT_RUN", deployment_sha_attestation="NOT_RUN",
             issue_223_release_acceptance="BLOCKED")


def info_data_dir(info):
    for var in info["Config"].get("Env",[]):
        if var.startswith("PGDATA="):
            return var.split("=",1)[1]
    raise ValueError("named container lacks PGDATA")


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--ws",required=True,help="test Backend websocket URL")
    p.add_argument("--pg-container",required=True,help="dedicated test PG18 container to stop")
    p.add_argument("--flutter-root", help="prepared local candidate checkout for apply-before-ACK checks")
    p.add_argument("--include-for-me", action="store_true",
                   help="also send a private group delete each wave; both Alice devices are always required")
    p.add_argument("--preflight-only", action="store_true",
                   help="check container identity, devices, schema, candidates without fixtures or docker stop")
    parsed = p.parse_args()
    async def guarded():
        task = asyncio.current_task()
        loop = asyncio.get_running_loop()
        loop.add_signal_handler(signal.SIGTERM, task.cancel)
        await run(parsed)
    try:
        asyncio.run(guarded())
    except (Exception, KeyboardInterrupt, asyncio.CancelledError) as err:
        # Avoid exposing credentials from failed network/subprocess command representations.
        emit("probe_incomplete", error=type(err).__name__,
             detail=str(err) if isinstance(err, ValueError) else "see preceding stage receipts")
        # ExceptionGroup hides the failing stage behind "ExceptionGroup"; name each
        # leaf type only (messages stay suppressed for the same reason as above).
        for leaf in leaves(err):
            emit("probe_incomplete_leaf", error=type(leaf).__name__)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
