import json
import hashlib
from pathlib import Path
import subprocess
import sys
import tempfile
import types
import unittest
from unittest.mock import ANY, AsyncMock, MagicMock, patch
from urllib.parse import parse_qs, urlsplit
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "acceptance/delivery/s2c"))
from s2c_pg30 import (Action, Device, Receipt, classify_reply, compare_attempts,
                      confirm_device_ack, delete, failed_checks, heartbeat_until, index_rows, leaves,
                      mark_unattempted, notification_id, offline, outage_waves, projected,
                      source_position, isolated_pg_container, flutter_patch_fingerprint,
                      check_warmup_content)


class DeviceOracleTests(unittest.TestCase):
    def setUp(self):
        self.a = Action("C2G", "fixture-1", "90", "op-1")
        self.alice = Device("ALICE", "10", "A", "")
        self.bob = Device("BOB", "20", "B", "")
        self.row = {"id": "notice-B", "action": self.a.action, "from": "10", "to": "20",
                    "payload": {"old_msg_id": self.a.target, "to": self.a.to, "gid": self.a.to}}

    def observe(self, rows):
        return index_rows(rows, [self.a], self.alice, self.bob)

    def test_correct_target_and_recipient(self):
        self.assertEqual({"fixture-1": "notice-B"}, self.observe([self.row]))

    def test_two_ids_for_same_business_action_are_rejected(self):
        with self.assertRaises(ValueError):
            self.observe([self.row, dict(self.row, id="unexpected-second-id")])

    def test_another_recipient_or_target_cannot_satisfy_delivery(self):
        for row in [dict(self.row, to="30"), dict(self.row, payload={"old_msg_id": "other"}),
                    dict(self.row, payload={"old_msg_id": self.a.target, "gid": "999"}),
                    dict(self.row, payload={"old_msg_id": self.a.target, "gid": self.a.to})]:
            with self.assertRaises(ValueError):
                self.observe([row])

    def test_private_group_notice_is_allowed_on_both_actor_devices_only(self):
        a = Action("C2G", "from-bob", "90", "op-private", private=True, author=self.bob.uid)
        payload = dict(old_msg_id=a.target, gid="90", to="90")
        row = dict(action=a.action, id="same-notice", payload=payload, **{"from": "10", "to": "10"})
        for device in (self.alice, Device("ALICE2", "10", "A2", "")):
            self.assertEqual({a.target: row["id"]}, index_rows([row], [a], self.alice, device))
        with self.assertRaises(ValueError):
            index_rows([dict(row, to=self.bob.uid)], [a], self.alice, self.bob)

    def test_everyone_reaches_both_operator_devices_and_each_peer(self):
        alice2 = Device("ALICE2", "10", "A2", "")
        direct = Action("C2C", "direct-original", "20", "op-direct")
        for action in (direct, self.a):
            payload = {"old_msg_id": action.target}
            payload.update({"peer_id": "20"} if action.kind == "C2C" else {"gid": "90", "to": "90"})
            for device in (self.alice, alice2, self.bob):
                row = dict(id="notice-" + device.uid, action=action.action, payload=payload,
                           **{"from": "10", "to": device.uid})
                with self.subTest(action=action.action, device=device.role):
                    self.assertTrue(action.recipient(self.alice, device))
                    self.assertEqual({action.target: row["id"]}, index_rows([row], [action], self.alice, device))
        outsider = Device("CAROL", "30", "C", "")
        self.assertFalse(direct.recipient(self.alice, outsider))
        with self.assertRaises(ValueError):
            index_rows([dict(id="wrong-recipient", action=direct.action,
                             payload={"old_msg_id": direct.target, "peer_id": "20"},
                             **{"from": "10", "to": "30"})], [direct], self.alice, outsider)

    def test_operator_direct_notice_requires_the_original_peer_scope(self):
        action = Action("C2C", "direct-original", "20", "op-direct")
        row = dict(id="operator-notice", action=action.action,
                   **{"from": "10", "to": "10"})
        for peer in (None, "10", "30", 20, "020"):
            with self.subTest(peer=peer):
                with self.assertRaisesRegex(ValueError, "original peer scope"):
                    index_rows([dict(row, payload={"old_msg_id": action.target, "peer_id": peer})],
                               [action], self.alice, self.alice)


class WalOracleTests(unittest.TestCase):
    def setUp(self):
        self.actor = Device("ALICE", "101", "A", "")
        self.a = Action("C2C", "fixture", "20", "op")
        self.wal = dict(event_id="s2cdel:" + "A4" * 32, partition="s2cdel:c2c:20:101", seq=12)
        self.frame = dict(type="S2C", id="op", action=self.a.action, status="accepted",
                          target_msg_id="fixture", to="20",
                          journal_event_id=self.wal["event_id"],
                          partition_key=self.wal["partition"], s2c_seq=self.wal["seq"])

    def observe(self, **fields):
        return classify_reply(dict(self.frame, **fields), self.a, self.actor)

    def test_correlated_receipt_uses_numeric_c2c_order_and_exact_wal_fields(self):
        self.assertEqual(("accepted", Receipt(**self.wal)), self.observe())
        for override in (dict(journal_event_id="A"*64), dict(journal_event_id="s2cdel:"+"ab"*32),
                         dict(partition_key="s2cdel:c2c:101:20"), dict(s2c_seq="12"),
                         dict(s2c_seq=True), dict(s2c_seq=0), dict(target_msg_id="other"),
                         dict(to="90")):
            self.assertEqual(("invalid_receipt", None), self.observe(**override))
        self.assertEqual(("unknown", None), self.observe(**{"status": None}))
        self.assertEqual(("invalid_receipt", None), self.observe(journal_event_id=None))
        self.assertEqual(("unknown", None), self.observe(id="another-request"))

    def test_submit_timeout_and_explicit_pre_submit_refusal_are_distinct(self):
        self.assertEqual(("unknown", None), self.observe(action="internal_error"))
        self.assertEqual(("unknown", None), self.observe(status="error", reason="internal_error"))
        self.assertEqual(("refused", None), self.observe(status="rejected", reason="service_unavailable"))
        self.assertEqual(("refused", None), self.observe(status="rejected", reason="permission_denied"))
        self.assertEqual(("refused", None), self.observe(status="rejected", reason="not_deletable"))

    def test_ambiguous_attempt_cannot_be_inferred_negative_from_later_refusal(self):
        denied = ("refused", None)
        self.assertEqual(denied, compare_attempts([denied, denied]))
        for kind in ("unknown", "invalid_receipt"):
            self.assertEqual(("unknown", None), compare_attempts([(kind, None), denied]))

    def test_duplicate_keeps_position_including_after_ambiguous_first_reply(self):
        accepted = self.observe()
        self.assertEqual(accepted, compare_attempts([accepted, accepted]))
        self.assertEqual(accepted, compare_attempts([("unknown", None), accepted]))
        changed = ("accepted", Receipt(**dict(self.wal, seq=13)))
        self.assertEqual(("receipt_conflict", accepted[1]), compare_attempts([accepted, changed]))

    def test_tombstone_requires_same_event_scope_source_seq_and_advanced_checkpoint(self):
        r = Receipt(**self.wal)
        self.assertTrue(projected([(r.event_id, 135, 0, 13)], r, self.actor, self.a, 135))
        for rows in ([], [(r.event_id, 135, 0, 11)], [(r.event_id, 135, 0, None)],
                     [("other", 135, 0, 13)], [(r.event_id, 135, 101, 13)], [(r.event_id, 12, 0, 13)]):
            self.assertFalse(projected(rows, r, self.actor, self.a, 135))
        private = Action("C2G", "from-bob", "90", "op", True, "20")
        self.assertTrue(projected([(r.event_id, 135, 101, 12)], r, self.actor, private, 135))
        self.assertFalse(projected([(r.event_id, 135, 0, 12)], r, self.actor, private, 135))

    def test_notification_identity_binds_event_and_recipient_across_devices(self):
        r = Receipt(**self.wal)
        self.assertEqual("s2c-7f7dfd5f74465f3627b4a49401969d11", notification_id(r, "20"))
        self.assertEqual("s2c-c2fb96f906f08a9f699a28a66e3cebb8", notification_id(r, "30"))

    def test_only_projected_wal_source_mappings_can_enter_outage(self):
        for action in (self.a, Action("C2G", "from-bob", "90", "op", True, "20")):
            with patch("s2c_pg30.pg_rows", side_effect=[[(9, 12)], [(13,)]]) as sql:
                self.assertEqual((9, 12, 13), source_position(action, self.actor, "reader", 135))
                self.assertEqual(sql.call_args.args[1], ("reader", action.source_partition(self.actor), 12))
            with patch("s2c_pg30.pg_rows", return_value=[]):
                self.assertIsNone(source_position(action, self.actor, "reader", 135))
            with patch("s2c_pg30.pg_rows", side_effect=[[(9, 12)], []]):
                self.assertIsNone(source_position(action, self.actor, "reader", 135))

class RefusalEvidenceTests(unittest.IsolatedAsyncioTestCase):
    async def test_refusal_reply_keeps_status_reason_and_retryable(self):
        a = Action("C2C", "fixture", "20", "op")
        sender = Device("ALICE", "10", "A", "")
        reply = {"type": "S2C", "id": "op", "action": "C2C_DEL_EVERYONE", "status": "rejected",
                 "reason": "service_unavailable", "retryable": True}
        with patch("s2c_pg30.reply", new=AsyncMock(return_value=reply)), patch("s2c_pg30.emit") as emit:
            self.assertEqual(("refused", None), await delete(AsyncMock(), sender, a, "outage"))
        sent = emit.call_args.kwargs
        self.assertEqual(("rejected", "service_unavailable", True),
                         (sent["reply_status"], sent["reply_reason"], sent["reply_retryable"]))
        self.assertEqual(("refused", "outage"), (sent["outcome"], sent["phase"]))

    async def test_server_close_during_heartbeat_is_recorded_before_raising(self):
        class Closed(Exception):
            def __init__(self):
                super().__init__("closed")
                self.rcvd = types.SimpleNamespace(code=1013, reason="session_check_unavailable")

        class Sock:
            async def send(self, frame):
                return None

            async def recv(self):
                raise Closed()

        modules = {"websockets": types.ModuleType("websockets"),
                   "websockets.exceptions": types.SimpleNamespace(ConnectionClosed=Closed)}
        with patch.dict(sys.modules, modules), patch("s2c_pg30.emit") as emit, \
                patch("s2c_pg30.asyncio.sleep", new=AsyncMock()):
            with self.assertRaises(Closed):
                await heartbeat_until(Sock(), sys.float_info.max)
        emit.assert_called_once_with("heartbeat_closed", code=1013, reason="session_check_unavailable")

    def test_leaves_flatten_nested_groups_down_to_the_failing_exceptions(self):
        first, second = ValueError("a"), KeyError("b")
        group = ExceptionGroup("outer", [first, ExceptionGroup("inner", [second])])
        self.assertEqual([ValueError, KeyError], [type(leaf) for leaf in leaves(group)])
        self.assertEqual([first], list(leaves(first)))


class OutageSurvivalTests(unittest.IsolatedAsyncioTestCase):
    """The server closes a socket at its session-lease wall; the window must survive it."""

    class Closed(Exception):
        def __init__(self):
            super().__init__("closed")
            self.rcvd = types.SimpleNamespace(code=1013, reason="session_check_unavailable")

    def setUp(self):
        self.sender = Device("ALICE", "10", "A", "")
        # make_targets order: per round C2C then C2G, so wave i is actions[2i:2i+2].
        self.actions = [Action(kind, f"{kind.lower()}-{i}", "90" if kind == "C2G" else "20", f"op-{kind}-{i}")
                        for i in range(3) for kind in ("C2C", "C2G")]
        self.attempts = {a: [] for a in self.actions}
        self.receipts = {a: Receipt("s2cdel:" + "A" * 64, "s2cdel:" + a.source_partition(self.sender), 7)
                         for a in self.actions}
        modules = {"websockets": types.ModuleType("websockets"),
                   "websockets.exceptions": types.SimpleNamespace(ConnectionClosed=self.Closed)}
        patcher = patch.dict(sys.modules, modules)
        patcher.start()
        self.addCleanup(patcher.stop)

    def accepting(self):
        """delete() stand-in: both phases of one action return that action's WAL receipt."""
        async def delete(sock, sender, a, phase):
            return "accepted", self.receipts[a]
        return delete

    async def run_waves(self, heartbeat, delete_reply):
        with patch("s2c_pg30.heartbeat_until", new=heartbeat), \
                patch("s2c_pg30.delete", new=delete_reply), patch("s2c_pg30.emit") as emit:
            lost = await outage_waves(None, self.sender, self.actions, self.attempts, 1000.0, 2)
        events = [call.args[0] for call in emit.call_args_list]
        return lost, events, emit

    async def test_close_at_the_closing_heartbeat_keeps_every_attempt_and_reports_the_code(self):
        async def heartbeat(sock, deadline):
            if deadline == 2800.0:
                raise self.Closed()

        lost, events, emit = await self.run_waves(heartbeat, self.accepting())
        self.assertIsInstance(lost, self.Closed)
        self.assertEqual(0, failed_checks(self.attempts))
        first = self.actions[0]
        self.assertEqual([("accepted", self.receipts[first])] * 2, self.attempts[first])
        emit.assert_any_call("outage_socket_lost", elapsed=ANY, error="Closed",
                             close_code=1013, close_reason="session_check_unavailable")
        self.assertNotIn("missing_reply", events)

    async def test_close_between_waves_marks_the_rest_not_attempted_instead_of_raising(self):
        async def heartbeat(sock, deadline):
            if deadline == 1900.0:
                raise self.Closed()

        lost, events, emit = await self.run_waves(heartbeat, self.accepting())
        self.assertIsInstance(lost, self.Closed)
        for a in self.actions[:2]:
            self.assertEqual(("accepted", self.receipts[a]), compare_attempts(self.attempts[a]))
        for a in self.actions[2:]:
            self.assertEqual([("not_attempted", None)] * 2, self.attempts[a])
            # An absent reply is no evidence: it must not read as accepted or refused.
            self.assertEqual(("unknown", None), compare_attempts(self.attempts[a]))
        self.assertEqual(8, failed_checks(self.attempts))
        marked = [call.kwargs for call in emit.call_args_list if call.args[0] == "missing_reply"]
        self.assertEqual(8, len(marked))
        self.assertEqual({a.mid for a in self.actions[2:]}, {m["operation"] for m in marked})
        for a in self.actions[2:]:
            self.assertEqual(("outage", "same_id_replay"),
                             tuple(m["phase"] for m in marked if m["operation"] == a.mid))
        self.assertTrue(all(m["outcome"] == "not_attempted" and m["error"] == "Closed" for m in marked))

    async def test_close_inside_a_delete_records_that_reply_as_unknown_then_stops_sending(self):
        calls = []
        accepted = self.accepting()

        async def delete(sock, sender, a, phase):
            calls.append(a.mid)
            if len(calls) == 3:
                raise self.Closed()
            return await accepted(sock, sender, a, phase)

        lost, events, emit = await self.run_waves(AsyncMock(), delete)
        self.assertIsInstance(lost, self.Closed)
        self.assertEqual(3, len(calls), "nothing may be sent on a closed socket")
        first, second = self.actions[0], self.actions[1]
        self.assertEqual([("accepted", self.receipts[first])] * 2, self.attempts[first])
        self.assertEqual([("unknown", None), ("not_attempted", None)], self.attempts[second])
        self.assertEqual(("unknown", None), compare_attempts(self.attempts[second]))
        self.assertEqual(10, failed_checks(self.attempts))

    async def test_late_reply_does_not_end_the_waves(self):
        replies = 0
        accepted = self.accepting()

        async def delete(sock, sender, a, phase):
            nonlocal replies
            replies += 1
            if replies == 1:
                raise TimeoutError("late")
            return await accepted(sock, sender, a, phase)

        lost, events, emit = await self.run_waves(AsyncMock(), delete)
        self.assertIsNone(lost)
        self.assertNotIn("outage_socket_lost", events)
        self.assertEqual(1, failed_checks(self.attempts))
        self.assertEqual(12, replies)

    def test_mark_unattempted_never_exceeds_the_two_phases(self):
        with patch("s2c_pg30.emit") as emit:
            mark_unattempted(self.actions[:1], self.attempts, "Closed")
            mark_unattempted(self.actions[:1], self.attempts, "Closed")
        self.assertEqual([("not_attempted", None)] * 2, self.attempts[self.actions[0]])
        self.assertEqual(2, emit.call_count)


class DestructiveSafetyTests(unittest.TestCase):
    def info(self):
        return {
            "Id": "a" * 64,
            "State": {"Running": True},
            "HostConfig": {"RestartPolicy": {"Name": "no"}},
        }

    def test_test_pg_requires_explicit_full_target_id(self):
        valid = self.info()
        self.assertEqual("a" * 64, isolated_pg_container(
            valid, "a" * 64))
        for expected in ("a" * 12, "b" * 64, None):
            with self.assertRaises(ValueError):
                isolated_pg_container(valid, expected)

    def test_autorestarting_and_stopped_containers_fail_closed(self):
        for changed in (
            {"HostConfig": {"RestartPolicy": {"Name": "always"}}},
            {"HostConfig": {"RestartPolicy": {"Name": "unless-stopped"}}},
            {"State": {"Running": False}},
            {"Id": "a" * 12},
        ):
            with self.subTest(changed=changed):
                with self.assertRaises(ValueError):
                    isolated_pg_container({**self.info(), **changed}, "a" * 64)

    def test_committed_candidate_and_uncommitted_patch_both_have_fingerprints(self):
        with tempfile.TemporaryDirectory(prefix="s2c-probe-git-") as tmp:
            def git(*args):
                subprocess.run(["git", "-C", tmp, "-c", "user.name=S2C test",
                                "-c", "user.email=s2c@example.invalid", *args],
                               check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            git("init")
            source = Path(tmp) / "candidate.dart"
            source.write_text("first\n")
            git("add", "candidate.dart")
            git("commit", "-m", "synthetic baseline")
            clean = hashlib.sha256(b"").hexdigest()
            self.assertEqual(clean, flutter_patch_fingerprint(tmp))
            source.write_text("changed\n")
            changed = flutter_patch_fingerprint(tmp)
            self.assertNotEqual(clean, changed)
            git("add", "candidate.dart")
            self.assertEqual(changed, flutter_patch_fingerprint(tmp))
            git("commit", "-m", "synthetic candidate")
            self.assertEqual(clean, flutter_patch_fingerprint(tmp))


class OfflinePullTests(unittest.TestCase):
    def setUp(self):
        self.d = Device("ALICE2", "10", "A2", "test-token")
        self.conn = MagicMock()
        self.resp = MagicMock(status=200)
        self.resp.read.return_value = json.dumps(
            {"code": 0, "payload": {"s2c": {"has_more": False, "list": []}}}).encode()
        self.conn.getresponse.return_value = self.resp
        factory = patch("s2c_pg30.http.client.HTTPConnection", return_value=self.conn)
        factory.start()
        self.addCleanup(factory.stop)

    def test_pull_sends_the_cursor_the_supported_client_sends(self):
        self.assertEqual([], offline("http://127.0.0.1:19381", self.d))
        method, path = self.conn.request.call_args.args[:2]
        query = parse_qs(urlsplit(path).query)
        self.assertEqual(("GET", "/api/v1/msg/offline"), (method, urlsplit(path).path))
        self.assertEqual("wal:start", query["c2c_cursor"][0])
        self.assertEqual(("A2", "100"), (query["did"][0], query["limit"][0]))
        self.conn.close.assert_called_once()

    def test_device_ack_is_a_post_without_the_cursor(self):
        self.resp.read.return_value = json.dumps(
            {"code": 0, "payload": {"processed_count": 1}}).encode()
        offline("http://127.0.0.1:19381", self.d, ["notice-1"])
        method, path, body = self.conn.request.call_args.args[:3]
        self.assertEqual(("POST", "/api/v1/msg/offline_ack"), (method, path))
        self.assertNotIn("c2c_cursor", path)
        self.assertEqual({"type": "s2c", "msg_ids": ["notice-1"], "did": "A2"}, json.loads(body))

    def test_a_refused_pull_still_fails_the_check(self):
        self.resp.status = 503
        with self.assertRaisesRegex(ValueError, "offline API HTTP 503"):
            offline("http://127.0.0.1:19381", self.d)
        self.conn.close.assert_called_once()


class WarmupOracleTests(unittest.IsolatedAsyncioTestCase):
    async def test_group_sequence_comes_from_original_author_recipient_snapshot(self):
        actor = Device("ALICE", "10", "A", "")
        a = Action("C2G", "from-bob", "90", "op", private=True, author="20")
        with patch("s2c_pg30.pg_rows", return_value=[("text", {"content": "s2c223/from-bob"}, 135)]) as sql:
            self.assertEqual({a: 135}, await check_warmup_content([a], actor))
            statement, params = sql.call_args.args
            self.assertIn("s.conv_seq", statement)
            self.assertIn("public.msg_c2g_recipient_snapshot", statement)
            self.assertNotIn("m.conv_seq", statement)
            self.assertEqual(("from-bob", 20, 90), params)

    async def test_missing_or_ambiguous_original_and_mismatched_content_rejected(self):
        actor = Device("ALICE", "10", "A", "")
        a = Action("C2C", "fixture", "20", "op")
        valid = ("text", {"content": "s2c223/fixture"}, 9)
        for rows in ([], [valid, valid], [("text", {}, 9)], [("text", valid[1], None)]):
            with patch("s2c_pg30.pg_rows", return_value=rows):
                with self.assertRaises(ValueError):
                    await check_warmup_content([a], actor)


class AckOracleTests(unittest.IsolatedAsyncioTestCase):
    async def test_each_ack_waits_for_its_own_confirmation(self):
        sock = AsyncMock()
        mid = "notif"
        confirm = dict(id=mid, in_reply_to=mid, type="CLIENT_ACK_CONFIRM", action="CLIENT_ACK_CONFIRM")
        sock.recv.side_effect = [json.dumps(dict(confirm, id="other", in_reply_to="other")),
                                 json.dumps(dict(type="S2C", id=mid)), json.dumps(confirm),
                                 json.dumps(dict(confirm, type="CLIENT_ACK_ERROR"))]
        d = Device("BOB", "20", "B", "")
        with patch("s2c_pg30.emit"):
            await confirm_device_ack(sock, d, mid, 1)
            with self.assertRaisesRegex(ValueError, "missing correlated"):
                await confirm_device_ack(sock, d, mid, 2)
        self.assertEqual(sock.send.await_count, 2)
        self.assertEqual(sock.recv.await_count, 4)


if __name__ == "__main__":
    unittest.main()
