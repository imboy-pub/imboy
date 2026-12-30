#!/usr/bin/env python3
"""Offline regression tests for the diagnostic-only sequential-restart drill.

No services, no Docker, no database and no stop commands. Fresh unit identity
comes from the real live_v53.launch_unit name shape (secrets.token_hex(8));
the mocked context only records stop/start calls.
"""
import json
import os
import re
import secrets
import sys
import tempfile
import unittest
from contextlib import ExitStack
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
import bluegreen_v53 as bg
import formal_v53 as formal
import live_v53 as live
import prepare_v53 as prep

WORKFLOW = Path(__file__).resolve().parents[3] / ".github" / "workflows" / "pg30-v53-native-preflight.yml"

UNIT_RE = re.compile(r"pg30-[0-9a-f]{16}\.service")
NODE_RE = re.compile(r"pg30v53_[0-9a-f]{12}@127\.0\.0\.1")
CANDIDATE_BEAMS = ("imboy_app", "elib_pg", "msg_journal_c2c_delivery", "imboy_journal",
                   "websocket_handler", "elib_cnv", "imboy_migrate", "webrtc_signal", "webrtc_ws_logic")
FORMAL_PASS_KEYS = ("a2_send", "a3_idempotent", "a4_ack_projection", "a2_a3_a4_PASS")


def fresh_unit():
    return f"pg30-{secrets.token_hex(8)}.service"


def candidate_param():
    return {"archive_sha256": "a" * 64,
            "archive_beam_sha256": {name: "b" * 64 for name in CANDIDATE_BEAMS}}


def pg_param():
    return {"container_id": "d" * 64, "system_identifier": "7394859305218624571",
            "port": 25801, "owner": "pg30x"}


def find_value(doc, key):
    """Locate a bounded nested field without assuming its parent container name."""
    if isinstance(doc, dict):
        if key in doc:
            return doc[key]
        for value in doc.values():
            found = find_value(value, key)
            if found is not _MISSING:
                return found
    elif isinstance(doc, (list, tuple)):
        for value in doc:
            found = find_value(value, key)
            if found is not _MISSING:
                return found
    return _MISSING


_MISSING = object()


class FreshUnitCtx:
    """Mock ctx reproducing live_v53.launch_unit's fresh-name identity semantics.

    Each start_unit(label) obtains a NEW pg30-<16hex>.service name; stop/start
    are in-memory bookkeeping only (never a real systemctl or PG stop).
    """

    def __init__(self, root, *, unit_sequence=None, first_unit=None, port=26801, node=None):
        self.root = Path(root)
        self.failure_path = self.root / "bluegreen-failure.private.json"
        self._queue = list(unit_sequence or [])
        self.unit = first_unit or self._next("blue")
        self.active = self.unit
        self.port = port
        self.launches = []
        self.stops = []
        self.candidate = candidate_param()
        self.seen = {"tar_sha256": self.candidate["archive_sha256"],
                     "beam_sha256": dict(self.candidate["archive_beam_sha256"])}
        self.pg = pg_param()
        self.cfg = SimpleNamespace(node=node or f"pg30v53_{secrets.token_hex(6)}@127.0.0.1",
                                   http_base=f"http://127.0.0.1:{port}",
                                   ws_url=f"ws://127.0.0.1:{port}/api/v1/ws")
        self.controller = SimpleNamespace()
        self.env = {}
        self.tokens = {}
        self.signing_key = b"s" * 32
        self.sql = lambda query: "1\n"
        self.group = "diagnostic-group-1"
        self.repo = self.root
        self.postmaster_start = "2026-12-25 00:00:00+00"
        self.journal_witness_value = (65, 65)

    def _next(self, label):
        return self._queue.pop(0) if self._queue else fresh_unit()

    def start_unit(self, label):
        if self.active is not None:
            raise ValueError("start_unit called while another unit is active (no dual owner)")
        unit = self._next(label)
        self.launches.append((label, unit))
        self.active = unit
        return unit

    def stop_unit(self, unit):
        if self.active != unit:
            raise ValueError("stop_unit called with a non-active unit")
        self.stops.append(unit)
        self.active = None

    def bind(self):
        return self.seen

    def postmaster(self):
        return self.postmaster_start

    def journal_witness(self):
        return self.journal_witness_value


def call_attest(ctx, *, business=("bgv53-diagnostic-1", 2, 1.25)):
    """Run attest offline; the network/SQL business probe is stubbed with bounded telemetry."""
    with mock.patch.object(bg, "business_proofs", return_value=business, create=True):
        return bg.attest(ctx)


def diagnostic_units(doc):
    instances = doc["instances"]
    return (instances["blue_unit"], instances["green_unit"], instances["switchback_unit"])


def assert_diagnostic_bounds(test, doc, ctx=None):
    test.assertIsInstance(doc, dict)
    test.assertEqual(doc["stage"], "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC")
    test.assertEqual(doc["verdict"], "DIAGNOSTIC_ONLY")
    for key, want in (("diagnostic_only", True), ("same_package_sequential_restart", True),
                      ("dual_artifact_blue_green", False), ("independent_journal", False),
                      ("nginx_cutover", False), ("drain_observed", False)):
        test.assertIs(doc[key], want, f"{key} must be strictly {want}")
    for key, want in (("a2_a3_a4", "NOT_ATTESTED"), ("blue_green_rollback", "NOT_RUN"),
                      ("formal_pg30", "NOT_RUN")):
        test.assertEqual(doc[key], want)
    for key in FORMAL_PASS_KEYS:
        test.assertNotIn(key, doc)
    test.assertNotIn("PASS", json.dumps(doc), "diagnostic receipt must not carry any PASS-shaped claim")
    if "journal_pin" in doc:
        pin = doc["journal_pin"]
        test.assertIs(pin["upgraded"], False)
        test.assertIs(pin["rolled_back"], False)
        test.assertIs(pin["server_id_unchanged"], True)

    # Logical slots are labels; instances are the real disposable unit identities.
    logical = doc["logical_slots"]
    instances = doc["instances"]
    test.assertIsInstance(logical, dict)
    test.assertIsInstance(instances, dict)
    test.assertEqual(set(logical), {"blue", "green", "switchback"})
    blue, green, switchback = diagnostic_units(doc)
    for unit in (blue, green, switchback):
        test.assertRegex(unit, UNIT_RE)
        test.assertNotIn(unit, logical.values(), "logical slots must not be instance unit names")
    test.assertEqual(len({blue, green, switchback}), 3, "all three launch unit names must be distinct")
    test.assertEqual(instances["port"], ctx.port if ctx else 26801)
    test.assertEqual(instances["node"], ctx.cfg.node if ctx else doc["instances"]["node"])
    test.assertRegex(instances["node"], NODE_RE)
    test.assertEqual(ctx.unit if ctx else blue, blue)

    ident = doc["instance_identity"]
    test.assertIsInstance(ident, dict)
    for key in ("fresh_unit_name_per_launch", "all_unit_names_distinct",
                "single_active_owner_at_a_time", "shared_node_and_port"):
        test.assertIs(ident[key], True, f"instance_identity.{key} must be True")

    biz = doc["diagnostic_business_entry"]
    test.assertIsInstance(biz, dict)
    test.assertIs(type(biz["send_attempts"]), int)
    test.assertGreaterEqual(biz["send_attempts"], 1)
    test.assertIs(type(biz["stored_copies"]), int)
    test.assertGreaterEqual(biz["stored_copies"], 1)
    test.assertIn(type(biz["catchup_wall_s"]), (int, float))
    test.assertGreaterEqual(biz["catchup_wall_s"], 0)
    test.assertLessEqual(biz["catchup_wall_s"], 600.0)


class DiagnosticConstants(unittest.TestCase):
    def test_diagnostic_constants_are_pinned_and_proof_is_reserved(self):
        self.assertEqual(bg.DIAGNOSTIC_STAGE, "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC")
        self.assertEqual(bg.DIAGNOSTIC, "bluegreen-diagnostic.private.json")
        self.assertEqual(bg.PROOF, "bluegreen-proof.private.json")
        self.assertEqual(bg.STAGE, "PG30_SAME_PACKAGE_BLUEGREEN")
        self.assertNotEqual(bg.DIAGNOSTIC, bg.PROOF)


class DiagnosticAttest(unittest.TestCase):
    """Real fresh launch_unit name semantics must produce a bounded DIAGNOSTIC_ONLY receipt."""

    def test_attest_with_real_fresh_names_succeeds_as_diagnostic_only(self):
        with tempfile.TemporaryDirectory() as tmp:
            ctx = FreshUnitCtx(tmp)
            doc = call_attest(ctx)
            assert_diagnostic_bounds(self, doc, ctx)
            self.assertEqual([label for label, _ in ctx.launches], ["green", "blue"])
            self.assertEqual(ctx.stops, [ctx.unit, diagnostic_units(doc)[1]])
            self.assertEqual(ctx.active, diagnostic_units(doc)[2],
                             "exactly one active unit at a time; switchback leaves one live")
            self.assertEqual(len({ctx.unit, *[u for _, u in ctx.launches]}), 3)
            self.assertFalse((ctx.root / bg.PROOF).exists(), "formal PROOF is reserved and never written")
            self.assertFalse((ctx.root / bg.DIAGNOSTIC).exists(), "attest returns the receipt; caller writes DIAGNOSTIC")

    def test_validate_diagnostic_accepts_exact_bounded_shape_only(self):
        with tempfile.TemporaryDirectory() as tmp:
            doc = call_attest(FreshUnitCtx(tmp))
            projected = bg.validate_diagnostic(doc)
            self.assertIsInstance(projected, dict)
            self.assertEqual(projected["stage"], bg.DIAGNOSTIC_STAGE)
            self.assertEqual(projected["verdict"], "DIAGNOSTIC_ONLY")
            self.assertNotIn("PASS", json.dumps(projected))
            self.assertTrue(set(projected).issubset(set(doc)))
            for key, want in (("diagnostic_only", True), ("same_package_sequential_restart", True),
                              ("dual_artifact_blue_green", False), ("independent_journal", False),
                              ("nginx_cutover", False), ("drain_observed", False)):
                self.assertIs(projected[key], want)
            self.assertEqual(projected["a2_a3_a4"], "NOT_ATTESTED")
            self.assertEqual(projected["blue_green_rollback"], "NOT_RUN")
            self.assertEqual(projected["formal_pg30"], "NOT_RUN")
            self.assertEqual(projected["instances"], doc["instances"])
            self.assertEqual(projected["logical_slots"], doc["logical_slots"])
            self.assertEqual(projected["instance_identity"], doc["instance_identity"])

            mutations = []
            for key in doc:
                mutations.append((f"missing {key}", {k: v for k, v in doc.items() if k != key}))
            for key in ("diagnostic_only", "same_package_sequential_restart"):
                mutations.append((f"{key}=False", doc | {key: False}))
            for key in ("dual_artifact_blue_green", "independent_journal", "nginx_cutover", "drain_observed"):
                mutations.append((f"{key}=True", doc | {key: True}))
            for key, bad in (("verdict", "PASS"), ("a2_a3_a4", "PASS"),
                             ("blue_green_rollback", "PASS"), ("formal_pg30", "PASS"),
                             ("stage", bg.STAGE)):
                mutations.append((f"{key}={bad}", doc | {key: bad}))
            mutations.append(("added formal field", doc | {"a2_send": {"ok": True}}))
            mutations.append(("added unknown field", doc | {"extra_private": "value"}))
            mutations.append(("added PASS-shaped a3", doc | {"a3_idempotent": {"ok": True}}))
            mutations.append(("added PASS-shaped a4", doc | {"a4_ack_projection": {"ack_ok": True}}))
            for key, want in (("fresh_unit_name_per_launch", False), ("all_unit_names_distinct", False),
                              ("single_active_owner_at_a_time", False), ("shared_node_and_port", False)):
                mutations.append((f"identity {key}=False",
                                  doc | {"instance_identity": {**doc["instance_identity"], key: want}}))
            mutations.append(("identity added key",
                              doc | {"instance_identity": {**doc["instance_identity"], "extra": 1}}))
            mutations.append(("duplicate switchback unit",
                              doc | {"instances": {**doc["instances"],
                                                   "switchback_unit": doc["instances"]["blue_unit"]}}))
            mutations.append(("non-fresh unit name",
                              doc | {"instances": {**doc["instances"], "green_unit": "pg30-old.service"}}))
            mutations.append(("logical slot equals unit name",
                              doc | {"logical_slots": {**doc["logical_slots"],
                                                       "blue": doc["instances"]["blue_unit"]}}))
            mutations.append(("business added key",
                              doc | {"diagnostic_business_entry": {**doc["diagnostic_business_entry"],
                                                                   "a2_send": True}}))
            mutations.append(("business stored_copies=0",
                              doc | {"diagnostic_business_entry": {**doc["diagnostic_business_entry"],
                                                                   "stored_copies": 0}}))
            mutations.append(("business catchup negative",
                              doc | {"diagnostic_business_entry": {**doc["diagnostic_business_entry"],
                                                                   "catchup_wall_s": -1}}))
            for label, bad in mutations:
                with self.subTest(case=label), self.assertRaises(ValueError):
                    bg.validate_diagnostic(bad)
            for bad_doc in (None, [], "diagnostic", {}, {"stage": bg.DIAGNOSTIC_STAGE}):
                with self.subTest(case=f"non-receipt {bad_doc!r}"), self.assertRaises(ValueError):
                    bg.validate_diagnostic(bad_doc)


class IdentityValidationRetained(unittest.TestCase):
    """Reusing a unit name (previous or first blue) must fail and emit only bounded phase evidence."""

    def _assert_rejected(self, unit_sequence):
        with tempfile.TemporaryDirectory() as tmp:
            ctx = FreshUnitCtx(tmp, unit_sequence=unit_sequence)
            with self.assertRaises(ValueError):
                call_attest(ctx)
            failure = ctx.failure_path
            self.assertTrue(failure.exists(), "bounded failure evidence must be written")
            text = failure.read_text()
            record = json.loads(text)
            self.assertEqual(set(record), {"phase"}, "failure evidence must contain only {'phase'}")
            self.assertIn(record["phase"], bg.FAILURE_PHASES)
            for unit in set(unit_sequence):
                self.assertNotIn(unit, text)
            self.assertNotIn("private", text)
            self.assertNotIn("switch-back", text)
            self.assertFalse((ctx.root / bg.PROOF).exists(), "formal PROOF is never written on failure")
            self.assertFalse((ctx.root / bg.DIAGNOSTIC).exists(), "no diagnostic receipt on failure")

    def test_reusing_first_blue_unit_on_switchback_raises(self):
        blue = fresh_unit()
        self._assert_rejected([blue, fresh_unit(), blue])

    def test_reusing_previous_green_unit_on_switchback_raises(self):
        green = fresh_unit()
        self._assert_rejected([fresh_unit(), green, green])

    def test_green_reusing_blue_unit_raises(self):
        blue = fresh_unit()
        self._assert_rejected([blue, blue, fresh_unit()])


class LiveLaunchUnitIdentity(unittest.TestCase):
    """Exercise the real live_v53.launch_unit generator with only prep.command/subprocess mocked."""

    def test_launch_unit_generates_fresh_distinct_unit_names_on_every_call(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            calls = []

            def fake_command(args, label, **kwargs):
                calls.append(list(args))
                if args[:2] == ["systemctl", "show"] and "-p" in args and args[args.index("-p") + 1] == "LoadState":
                    return "not-found\n"
                if args[:3] == ["sudo", "-n", "systemd-run"]:
                    return ""
                if args[:2] == ["systemctl", "show"]:
                    return "\n".join(("IPAddressDeny=0.0.0.0/0", "IPAddressAllow=127.0.0.0/8",
                                      "NoNewPrivileges=yes", f"User={os.getuid()}")) + "\n"
                raise AssertionError(f"unexpected prep.command call: {args}")

            with ExitStack() as stack:
                stack.enter_context(mock.patch.object(live.prep, "command", side_effect=fake_command))
                stack.enter_context(mock.patch.object(live.subprocess, "run",
                                                      return_value=SimpleNamespace(returncode=0)))
                units = []
                for index in range(3):
                    log = root / f"backend-{index}.private.log"
                    units.append(live.launch_unit(stack, root / "release", root / "env", log))
            self.assertEqual(len(set(units)), 3, "launch_unit must never recycle a unit name")
            for unit in units:
                self.assertRegex(unit, UNIT_RE)
            systemd_run_units = [args[args.index("--unit") + 1] for args in calls
                                 if args[:3] == ["sudo", "-n", "systemd-run"]]
            self.assertEqual(systemd_run_units, units)
            # 4 calls per launch (LoadState, systemd-run, scope, plus LoadState in the ExitStack stop callback).
            self.assertEqual(len(calls), 3 * 4)
            self.assertEqual(sum(1 for args in calls if args[:2] == ["systemctl", "show"]
                                 and "-p" in args and args[args.index("-p") + 1] == "LoadState"), 6)
            self.assertNotIn("stop", " ".join(" ".join(args) for args in calls),
                             "no real stop command may be executed in this offline test")


class DiagnosticHandoffTests(unittest.TestCase):
    """The private diagnostic stays raw so the CI gate re-validates it before projecting."""

    def test_attested_diagnostic_is_raw_and_the_projection_is_not_revalidated(self):
        import ast
        import inspect
        with tempfile.TemporaryDirectory() as tmp:
            raw = call_attest(FreshUnitCtx(tmp))
            self.assertIn("pg_container_id", raw)
            projected = bg.validate_diagnostic(raw)
            self.assertNotIn("pg_container_id", projected)
            with self.assertRaises(ValueError):
                bg.validate_diagnostic(projected)
        tree = ast.parse(inspect.getsource(live.main))
        writes = [node for node in ast.walk(tree) if isinstance(node, ast.Call)
                  and ast.unparse(node.func).endswith("write_json")
                  and "bluegreen.DIAGNOSTIC" in ast.unparse(node)]
        self.assertEqual(len(writes), 1)
        self.assertEqual(ast.unparse(writes[0].args[1]), "bg_evidence",
                         "live_v53 must write the raw attested diagnostic, not its projection")


if __name__ == "__main__":
    unittest.main()
