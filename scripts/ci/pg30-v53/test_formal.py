#!/usr/bin/env python3
"""Offline contract tests for formal lane authorization, the dual-slot gate and the no-outage hold."""
import ast
import inspect
import io
import json
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
import formal_v53 as formal
import live_v53 as live

WORKFLOW = Path(__file__).resolve().parents[3] / ".github" / "workflows" / "pg30-v53-native-preflight.yml"

BACKEND = "1334e93955c86e865aaf2f69363545864bda7555"
TREE = "e3252d499285fa972a1a3558e7ec9810fff7631e"
JOURNAL = "d42b0928c64e9d2f778400c574891b42493c0c12"
CANDIDATE_BEAMS = ("imboy_app", "elib_pg", "msg_journal_c2c_delivery", "imboy_journal",
                   "websocket_handler", "elib_cnv", "imboy_migrate", "webrtc_signal", "webrtc_ws_logic")


def candidate_param():
    return {"archive_sha256": "a" * 64,
            "archive_beam_sha256": {name: "b" * 64 for name in CANDIDATE_BEAMS}}


def pg_param():
    return {"container_id": "d" * 64, "system_identifier": "7394859305218624571"}


def candidate():
    return {"archive_sha256": "a" * 64,
            "archive_beam_sha256": {name: "b" * 64 for name in ("imboy_app", "imboy_journal")}}


def good_receipt(outage_s=1800, wall=120.0):
    doc = candidate()
    return {"verdict": "PASS", "violations": [], "planned_total": 840, "actual_sent_total": 840,
            "reconcile_ok": True, "lease_check_1800s_continuity": "VERIFIED",
            "pre_recovery_missing": 0,
            "outage": {"confirmed_unavailability_s": outage_s, "outage_measured_seconds": outage_s + 0.5},
            "projection_catchup_wall_s": wall, "candidate": {"tar_sha256": doc["archive_sha256"],
                                                             "beam_sha256": doc["archive_beam_sha256"]}}


def dual_slot_doc():
    """Fully evidenced dual-artifact blue-green receipt (the only shape allowed to open the formal window)."""
    cand = candidate_param()
    beams = dict(cand["archive_beam_sha256"])
    return {"stage": "PG30_SAME_PACKAGE_BLUEGREEN", "verdict": "PASS",
            "diagnostic_only": False, "same_package_sequential_restart": False,
            "dual_artifact_blue_green": True, "independent_journal": True,
            "nginx_cutover": True, "drain_observed": True, "single_side_effect_owner": True,
            "backend_head": BACKEND, "backend_tree": TREE, "journal_head": JOURNAL,
            "candidate": {"tar_sha256": cand["archive_sha256"], "beam_sha256": beams},
            "artifacts": {
                "blue": {"backend_head": "0" * 40, "backend_tree": "1" * 40,
                         "release_tar_sha256": "e" * 64, "release_beam_sha256": beams,
                         "single_side_effect_owner": True, "app_journal_data_dir_open": False},
                "green": {"backend_head": BACKEND, "backend_tree": TREE,
                          "release_tar_sha256": cand["archive_sha256"], "release_beam_sha256": beams,
                          "single_side_effect_owner": True, "app_journal_data_dir_open": False}},
            "pg_container_id": "d" * 64, "pg_system_identifier": "7394859305218624571",
            "journal_loaded_machine_version": 62, "journal_effective_machine_version": 62,
            "switch": {"blue_identity": "pg30-aaaa.service:26801",
                       "green_identity": "pg30-bbbb.service:26801",
                       "node": "pg30v53_abc123def456@127.0.0.1", "rounds": 2,
                       "green_readyz": True, "green_binding": True,
                       "switchback_readyz": True, "pg_postmaster_unchanged": True,
                       "drain": {"inflight_ack_confirmed": True, "new_write_1012": True}},
            "a2_send": {"ok": True, "message_id": "m1"},
            "a3_idempotent": {"ok": True, "attempts": 2, "stored": 1},
            "a4_ack_projection": {"ack_ok": True, "projection_ok": True, "catchup_wall_s": 12.5},
            "journal_pin": {"upgraded": False, "rolled_back": False, "server_id_unchanged": True}}


def diagnostic_doc():
    """Diagnostic-only sequential-restart receipt; never evidence for formal A2/A3/A4."""
    return {"stage": "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC", "verdict": "DIAGNOSTIC_ONLY",
            "diagnostic_only": True, "same_package_sequential_restart": True,
            "dual_artifact_blue_green": False, "independent_journal": False,
            "nginx_cutover": False, "drain_observed": False,
            "a2_a3_a4": "NOT_ATTESTED", "blue_green_rollback": "NOT_RUN", "formal_pg30": "NOT_RUN",
            "logical_slots": {"blue": "blue", "green": "green", "switchback": "switchback"},
            "instances": {"blue_unit": "pg30-1111111111111111.service",
                          "green_unit": "pg30-2222222222222222.service",
                          "switchback_unit": "pg30-3333333333333333.service",
                          "port": 26801, "node": "pg30v53_abc123def456@127.0.0.1"},
            "instance_identity": {"fresh_unit_name_per_launch": True, "all_unit_names_distinct": True,
                                  "single_active_owner_at_a_time": True, "shared_node_and_port": True},
            "diagnostic_business_entry": {"send_attempts": 2, "stored_copies": 1, "catchup_wall_s": 1.25}}


def breakage_cases():
    """(label, mutate(doc, cand, pg) -> doc | (doc, cand, pg)) for every frozen-contract violation."""
    cases = []

    def add(label, mutate):
        cases.append((label, mutate))

    def drop_key(key):
        return lambda d, c, p: {k: v for k, v in d.items() if k != key}

    def bump_head(key):
        return lambda d, c, p: {**d, key: ("0" if d[key][0] != "0" else "1") + d[key][1:]}

    def set_nested(outer, key, value):
        return lambda d, c, p: {**d, outer: {**d[outer], key: value}}

    def drop_nested(outer, key):
        return lambda d, c, p: {**d, outer: {k: v for k, v in d[outer].items() if k != key}}

    add("doc is not a dict", lambda d, c, p: ["not", "a", "dict"])
    for key in ("stage", "verdict", "backend_head", "backend_tree", "journal_head", "candidate",
                "pg_container_id", "pg_system_identifier", "journal_loaded_machine_version",
                "journal_effective_machine_version", "switch", "a2_send", "a3_idempotent",
                "a4_ack_projection", "journal_pin", "diagnostic_only",
                "same_package_sequential_restart", "dual_artifact_blue_green", "independent_journal",
                "nginx_cutover", "drain_observed", "artifacts", "single_side_effect_owner"):
        add(f"missing key {key}", drop_key(key))
    add("verdict FAIL", lambda d, c, p: {**d, "verdict": "FAIL"})
    add("verdict DIAGNOSTIC_ONLY", lambda d, c, p: {**d, "verdict": "DIAGNOSTIC_ONLY"})
    add("stage diagnostic", lambda d, c, p: {**d, "stage": "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC"})
    for key in ("diagnostic_only", "same_package_sequential_restart"):
        add(f"{key}=True (diagnostic/sequential)", lambda d, c, p, k=key: {**d, k: True})
    for key in ("dual_artifact_blue_green", "independent_journal", "nginx_cutover",
                "drain_observed", "single_side_effect_owner"):
        add(f"{key}=False (missing dual-slot evidence)", lambda d, c, p, k=key: {**d, k: False})
    add("artifacts empty", lambda d, c, p: {**d, "artifacts": {}})
    add("artifacts has only one slot", lambda d, c, p: {**d, "artifacts": {"blue": d["artifacts"]["blue"]}})
    add("artifacts tar drift (both slots bind the same release and source)",
        lambda d, c, p: {**d, "artifacts": {**d["artifacts"],
                                            "blue": {**d["artifacts"]["blue"],
                                                     "backend_head": d["artifacts"]["green"]["backend_head"],
                                                     "backend_tree": d["artifacts"]["green"]["backend_tree"],
                                                     "release_tar_sha256": d["artifacts"]["green"]["release_tar_sha256"]}}})
    add("artifacts beam drift (malformed digest)",
        lambda d, c, p: {**d, "artifacts": {**d["artifacts"],
                                            "green": {**d["artifacts"]["green"],
                                                      "release_beam_sha256": {"imboy_app": "not-a-digest"}}}})
    add("artifacts app_journal_data_dir_open=True on blue",
        lambda d, c, p: {**d, "artifacts": {**d["artifacts"],
                                            "blue": {**d["artifacts"]["blue"], "app_journal_data_dir_open": True}}})
    add("artifacts app_journal_data_dir_open=True on green",
        lambda d, c, p: {**d, "artifacts": {**d["artifacts"],
                                            "green": {**d["artifacts"]["green"], "app_journal_data_dir_open": True}}})
    add("switch.drain missing", lambda d, c, p: {**d, "switch": {k: v for k, v in d["switch"].items()
                                                                if k != "drain"}})
    add("switch.drain incomplete (one observation)",
        set_nested("switch", "drain", {"inflight_ack_confirmed": True}))
    add("switch.drain false", set_nested("switch", "drain", {"inflight_ack_confirmed": False,
                                                             "new_write_1012": True}))
    add("switch.rounds=1 (no switch-back)", set_nested("switch", "rounds", 1))
    add("switch.rounds=0", set_nested("switch", "rounds", 0))
    add("switch.rounds missing", drop_nested("switch", "rounds"))
    for head in ("backend_head", "backend_tree", "journal_head"):
        add(f"stale {head} (one hex digit drifted)", bump_head(head))
    add("wrong package: doc tar_sha256 differs from candidate archive",
        lambda d, c, p: {**d, "candidate": {**d["candidate"], "tar_sha256": "c" * 64}})
    add("wrong package: candidate archive_sha256 swapped under the same doc",
        lambda d, c, p: (d, {**c, "archive_sha256": "c" * 64}, p))
    add("beam_sha256 missing a reviewed module",
        lambda d, c, p: {**d, "candidate": {**d["candidate"],
                                            "beam_sha256": {k: v for k, v in d["candidate"]["beam_sha256"].items()
                                                            if k != "imboy_migrate"}}})
    add("wrong pg instance: doc pg_container_id differs",
        lambda d, c, p: {**d, "pg_container_id": "e" * 64})
    add("wrong pg instance: param container_id swapped under the same doc",
        lambda d, c, p: (d, c, {**p, "container_id": "e" * 64}))
    add("pg system_identifier mismatch",
        lambda d, c, p: {**d, "pg_system_identifier": "9" * 19})
    add("pg system_identifier param mismatch",
        lambda d, c, p: (d, c, {**p, "system_identifier": "9" * 19}))
    for key in ("journal_loaded_machine_version", "journal_effective_machine_version"):
        for bad in (61, 63, "62", 62.0):
            add(f"{key}={bad!r}", lambda d, c, p, k=key, b=bad: {**d, k: b})
    add("green_identity equals blue_identity",
        lambda d, c, p: {**d, "switch": {**d["switch"], "green_identity": d["switch"]["blue_identity"]}})
    add("empty blue_identity", set_nested("switch", "blue_identity", ""))
    add("empty green_identity", set_nested("switch", "green_identity", ""))
    add("missing switch node", drop_nested("switch", "node"))
    add("empty switch node", set_nested("switch", "node", ""))
    add("green_readyz=1 (truthy but not is True)", set_nested("switch", "green_readyz", 1))
    add("a2_send ok=False", set_nested("a2_send", "ok", False))
    add("a3_idempotent attempts=1 (no duplicate delivery observed)",
        set_nested("a3_idempotent", "attempts", 1))
    add("a3_idempotent stored=2 (duplicate stored)",
        set_nested("a3_idempotent", "stored", 2))
    add("a4 catchup_wall_s=600.5 (over CATCHUP_BUDGET_S)",
        set_nested("a4_ack_projection", "catchup_wall_s", 600.5))
    add("a4 catchup_wall_s=-1 (negative wall)",
        set_nested("a4_ack_projection", "catchup_wall_s", -1))
    add("a4 catchup_wall_s='12' (string type)",
        set_nested("a4_ack_projection", "catchup_wall_s", "12"))
    add("journal_pin upgraded=True", set_nested("journal_pin", "upgraded", True))
    add("journal_pin rolled_back=True", set_nested("journal_pin", "rolled_back", True))
    add("diagnostic receipt itself", lambda d, c, p: diagnostic_doc())
    add("diagnostic receipt relabelled PASS",
        lambda d, c, p: {**diagnostic_doc(), "stage": "PG30_SAME_PACKAGE_BLUEGREEN", "verdict": "PASS"})
    return cases


class Authorize(unittest.TestCase):
    def test_exact_reviewed_branch_first_push_only(self):
        good = {"GITHUB_REF": formal.FORMAL_REF, "GITHUB_EVENT_NAME": "push", "GITHUB_RUN_ATTEMPT": "1"}
        formal.authorize(True, good)
        with self.assertRaises(ValueError):
            formal.authorize(False, good)
        for env in ({**good, "GITHUB_REF": "refs/heads/main"},
                    {**good, "GITHUB_EVENT_NAME": "workflow_dispatch"},
                    {**good, "GITHUB_RUN_ATTEMPT": "2"},
                    {"GITHUB_REF": formal.FORMAL_REF}):
            with self.subTest(env=env.get("GITHUB_REF", env)):
                with self.assertRaises(ValueError):
                    formal.authorize(True, env)


class ControllerReceipt(unittest.TestCase):
    def test_accepts_only_the_full_formal_verdict(self):
        proof = formal.validate_controller_receipt(good_receipt(), candidate())
        self.assertEqual(proof["stage"], "PG30_FORMAL_LONG_WINDOW")
        self.assertEqual(proof["outage_confirmed_seconds"], 1800)
        self.assertEqual(proof["lease_check_1800s_continuity"], "VERIFIED")
        self.assertEqual(proof["a2_a3_a4"], "NOT_ATTESTED")

    def test_rejects_missing_or_below_minimum_evidence(self):
        base = good_receipt()
        changes = ({"verdict": "FAIL"}, {"violations": [{"code": "x"}]}, {"planned_total": 0},
                   {"actual_sent_total": 0}, {"reconcile_ok": False},
                   {"lease_check_1800s_continuity": "NOT_VERIFIED"}, {"pre_recovery_missing": 1},
                   {"outage": {"confirmed_unavailability_s": 1799.9, "outage_measured_seconds": 1800.4}},
                   {"projection_catchup_wall_s": 600.5},
                   {"candidate": {"tar_sha256": "c" * 64}}, {"outage": None},
                   {"projection_catchup_wall_s": None}, {"candidate": None})
        for change in changes:
            doc = {**base, **change}
            with self.subTest(change=change):
                with self.assertRaises(ValueError):
                    formal.validate_controller_receipt(doc, candidate())

    def test_rejects_out_of_bound_scalar_types(self):
        base = good_receipt()
        for change in ({"planned_total": "840"}, {"projection_catchup_wall_s": True},
                       {"outage": {"confirmed_unavailability_s": float("inf"),
                                   "outage_measured_seconds": 1801}}):
            doc = {**base, **change}
            with self.subTest(change=change):
                with self.assertRaises(ValueError):
                    formal.validate_controller_receipt(doc, candidate())


class SidecarAndNegatives(unittest.TestCase):
    def test_sidecar_receipt_binds_run_and_profile(self):
        formal.validate_sidecar_receipt({"verdict": "PASS", "run_id": "x" + formal.FORM_SUFFIX,
                                         "profile": formal.PROFILE}, "x" + formal.FORM_SUFFIX)
        for doc in ({"verdict": "FAIL", "run_id": "x" + formal.FORM_SUFFIX, "profile": formal.PROFILE},
                    {"verdict": "PASS", "run_id": "other", "profile": formal.PROFILE},
                    {"verdict": "PASS", "run_id": "x" + formal.FORM_SUFFIX, "profile": "short_rehearsal"}):
            with self.subTest(doc=doc):
                with self.assertRaises(ValueError):
                    formal.validate_sidecar_receipt(doc, "x" + formal.FORM_SUFFIX)

    def test_negative_summary_requires_all_five_fail_closed(self):
        cases = {name: {"pass": True} for name in
                 ("omit_sender", "drop_family", "drop_recipient_frames", "wrong_checkpoint", "skip_sends")}
        formal.validate_negative_summary({"all_pass": True, "failures": [], "cases": cases})
        renamed = dict(cases)
        renamed["not_reviewed"] = renamed.pop("drop_family")
        for change in ({"all_pass": False}, {"failures": ["skip_sends"]}, {"cases": renamed},
                       {"cases": {k: {"pass": True} for k in list(cases)[:-1]}},
                       {"cases": {**cases, "skip_sends": {"pass": False}}}):
            doc = {**{"all_pass": True, "failures": [], "cases": cases}, **change}
            with self.subTest(change=change):
                with self.assertRaises(ValueError):
                    formal.validate_negative_summary(doc)


class BoundRunTests(unittest.TestCase):
    def test_signed_omit_sender_produces_bound_early_refusal(self):
        import asyncio
        from contextlib import redirect_stdout
        directory = WORKFLOW.parents[2] / "test/acceptance/delivery/pg30v52"
        with mock.patch.object(sys, "path", [str(directory), *sys.path]):
            import pg30v52_controller as stock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            run = root / "omit_sender"
            pg = dict(pg_param(), port=25825, owner="pg30v53-isolated")
            cfg = SimpleNamespace(run_dir=str(run), node="test@127.0.0.1", epmd_port=27525,
                                  pg_owner=pg["owner"], pg_container="fixture", pg_container_id=pg["container_id"],
                                  pg_host="127.0.0.1", pg_port=pg["port"], pg_db=formal.prep.PG_DB, pg_user="imboy",
                                  pg_password_file="unused", cookie_file="unused", candidate_tar="unused",
                                  candidate_sha256="a"*64, sign_key_file=str(root / "key"),
                                  tokens_file=str(root / "tokens"), fault="omit-sender:alice",
                                  http_base="http://127.0.0.1:26825", ws_url="ws://127.0.0.1:26825/api/v1/ws")
            (root / "key").write_bytes(b"x"*48)
            (root / "key").chmod(0o600)
            claims = dict(uid=1, did="test", exp=4102444800)
            (root / "tokens").write_text(json.dumps({r: dict(claims, token="fixture") for r in stock.ROLES}))
            seen = dict(tar_sha256=cfg.candidate_sha256, beam_sha256={"app": "b"*64})
            run_id = "neg-omit_sender-" + pg["owner"]
            plan = stock.build_plan(stock.load_json(stock.DEFAULT_MATRIX), "negative_control", run_id, "1", str(run))
            target = ({"Id": pg["container_id"]}, pg["system_identifier"])
            client = SimpleNamespace(connect=mock.AsyncMock(), close=mock.AsyncMock())
            with (mock.patch.object(stock, "PG"), mock.patch.object(stock, "WSClient", return_value=client),
                  mock.patch.object(stock, "decode_token_claims", return_value=claims),
                  mock.patch.object(stock, "wait_http_readyz", return_value=True),
                  mock.patch.object(stock, "find_pg_target", return_value=target),
                  mock.patch.object(stock, "probe_candidate_db") as probe,
                  mock.patch.object(stock, "bind_runtime_candidate", return_value=seen),
                  mock.patch.object(stock, "RunCtx", side_effect=AssertionError("unexpected schedule")),
                  redirect_stdout(io.StringIO())):
                self.assertEqual(asyncio.run(stock.run_controller(cfg, plan)), 3)
            doc, _, events, meta = formal._bound_run(stock, run, "negative_control", run_id, "1", cfg, pg, seen, cfg.fault)
            probe.assert_called_once_with(cfg, pg["system_identifier"])
            formal._omitted_sender(doc, events, meta, seen)
            for item, changes in ((doc, {"candidate": None}), (meta, {"missing_roles": ["alice", "bob"]}),
                                  (meta["checks"], {"token_expired_early": ["bob"]})):
                with mock.patch.dict(item, changes), self.assertRaises(ValueError):
                    formal._omitted_sender(doc, events, meta, seen)
            self.assertEqual(meta["missing_roles"], ["alice"])
            self.assertEqual(doc["candidate"], seen)
            self.assertEqual([r["role"] for r in events if r["event"] == "role_skipped_fault"], ["alice"])
            self.assertNotIn("pg_stop_command_started", [r["event"] for r in events])

    def test_signed_target_and_canonical_ledger_required_even_for_early_refusal(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            cfg = SimpleNamespace(node="blue", pg_container="fixture", epmd_port=25050,
                                  ws_url="ws://127.0.0.1", http_base="http://127.0.0.1")
            pg = dict(container_id="d"*64, system_identifier="721", owner="fixture", port=25150)
            seen = dict(tar_sha256="a"*64, beam_sha256={"app": "b"*64})
            fault = "omit-sender:alice"
            plan = dict(profile="negative_control", run_id="neg-omit_sender-fixture", group_id="1",
                        matrix_id="matrix", planned_digest="c"*64, outage_seconds=30)
            meta = dict(plan, **vars(cfg), fault=fault, candidate=seen, pg_host="127.0.0.1",
                        pg_port=pg["port"], pg_db=formal.prep.PG_DB, pg_user="imboy", pg_container_id="d"*64)
            for name, data in (("plan", plan), ("meta", meta), ("receipt", dict(plan, fault=fault, verdict="FAIL"))):
                (root / (name + ".json")).write_text(json.dumps(data))
            (root / "ledger.jsonl").touch()
            rows = [dict(plan, event="run_start", seq=1, fault=fault),
                    dict(event="pg_target_bound", seq=2, candidate=seen, signed_client_requests=True,
                         owner="fixture", container="fixture", container_id="d"*64, pg_system_id="721",
                         pg_database=formal.prep.PG_DB), dict(event="run_finished", seq=3, verdict="FAIL")]
            controller = mock.Mock()
            controller.read_ledger.return_value = rows
            controller.build_plan.return_value = plan

            def check():
                formal._bound_run(controller, root, plan["profile"], plan["run_id"], "1", cfg, pg, seen, fault)

            check()
            for field, value in (("container_id", "e"*64), ("pg_system_id", "722"), ("candidate", {}),
                                 ("signed_client_requests", False), ("seq", 3)):
                with mock.patch.dict(rows[1], {field: value}), self.assertRaises(ValueError):
                    check()
            with mock.patch.dict(rows[0], {"fault": "skip-sends"}), self.assertRaises(ValueError):
                check()
            controller.read_ledger.return_value = rows[:2] + [
                dict(event="pg_stop_command_started", seq=3), dict(rows[-1], seq=4)]
            with self.assertRaises(ValueError):
                check()

    def test_wrong_negative_cause_is_rejected(self):
        cases = {name: {"pass": True, "rc": 3, "verdict": "FAIL", "codes": ["other"]}
                 for name in formal.NEGATIVES}
        with mock.patch.object(formal, "_bound_run", return_value=(
                {"violations": [{"code": "other"}]}, {}, [], {})), self.assertRaisesRegex(ValueError, "wrong reason"):
            formal._validate_negatives(None, Path("."), dict(all_pass=True, failures=[], cases=cases),
                                       None, {"owner": "fixture"}, {}, "1")


class ArgvAndMarker(unittest.TestCase):
    def test_controller_argv_swaps_profile_and_adds_confirmation(self):
        cfg = SimpleNamespace(http_base="http://127.0.0.1:26825", ws_url="ws://127.0.0.1:26825/api/v1/ws",
                              node="pg30v53_abc123def456@127.0.0.1", epmd_port=27525,
                              cookie_file="/tmp/cookie", pg_password_file="/tmp/pg.pw",
                              pg_container="pg30x-pg", candidate_tar="/tmp/rel.tar.gz")
        pg = {"port": 25825, "container_id": "d" * 64, "owner": "pg30x"}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            args = formal.controller_argv(Path("/tmp/ctrl.py"), cfg, root, pg, candidate(),
                                          "900500000001", root / "formal.private",
                                          "session.private.json", "native-signing-key")
        self.assertEqual(args[1:6], ["-B", "/tmp/ctrl.py", "run", "--profile", "long_default"])
        self.assertEqual(args[args.index("--confirm-long-outage")], "--confirm-long-outage")
        idx = args.index("--run-id")
        self.assertEqual(args[idx + 1], "pg30x" + formal.FORM_SUFFIX)
        tokens = args[args.index("--tokens-file") + 1]
        self.assertEqual(tokens, str(root / "session.private.json"))
        key = args[args.index("--sign-key-file") + 1]
        self.assertEqual(key, str(root / "native-signing-key"))

    def test_wait_armed_reads_only_a_matching_marker(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            self.assertIsNone(formal.wait_armed(out, 0.01))
            marker = out / "armed.json"
            marker.write_text(json.dumps({"run_id": "x" + formal.FORM_SUFFIX,
                                          "profile": formal.PROFILE, "ts_mono": 12.5}))
            doc = formal.wait_armed(out, 0.01)
            self.assertEqual(doc["ts_mono"], 12.5)
            marker.write_text(json.dumps({"run_id": "x", "profile": "short_rehearsal"}))
            with self.assertRaises(ValueError):
                formal.wait_armed(out, 0.01)

    def test_stop_sidecar_without_process(self):
        self.assertEqual(formal.stop_sidecar(None), 0)


class BluegreenGateDefaults(unittest.TestCase):
    """Without a blue-green gate receipt the formal proof must stay honestly NOT_ATTESTED/NOT_RUN."""

    def test_missing_gate_defaults_are_honest(self):
        proof = formal.validate_controller_receipt(good_receipt(), candidate())
        self.assertEqual(proof["a2_a3_a4"], "NOT_ATTESTED")
        if "blue_green_rollback" not in proof:
            raise unittest.SkipTest("blue_green_rollback default not landed in "
                                    "validate_controller_receipt yet (parallel lane)")
        self.assertEqual(proof["blue_green_rollback"], "NOT_RUN")


class FormalBluegreenGate(unittest.TestCase):
    """validate_bluegreen accepts only real dual-slot evidence and fails closed otherwise."""

    def test_frozen_constants_are_pinned(self):
        for name, want in (("BLUEGREEN_STAGE", "PG30_SAME_PACKAGE_BLUEGREEN"),
                           ("MACHINE_VERSION", 62),
                           ("CATCHUP_BUDGET_S", 600.0)):
            got = getattr(formal, name, None)
            if got is None:
                raise unittest.SkipTest(f"formal_v53.{name} not landed yet (parallel lane)")
            with self.subTest(constant=name):
                self.assertEqual(got, want)

    def test_dual_slot_doc_projects_the_exact_contract_proof(self):
        if getattr(formal, "validate_bluegreen", None) is None:
            raise unittest.SkipTest("formal_v53.validate_bluegreen not landed yet")
        cand, pg = candidate_param(), pg_param()
        proof = formal.validate_bluegreen(dual_slot_doc(), cand, pg)
        self.assertEqual(proof, {"stage": "PG30_SAME_PACKAGE_BLUEGREEN", "verdict": "PASS",
                                 "backend_head": BACKEND, "backend_tree": TREE, "journal_head": JOURNAL,
                                 "candidate": {"tar_sha256": cand["archive_sha256"]},
                                 "pg_container_id": pg["container_id"],
                                 "pg_system_identifier": str(pg["system_identifier"]),
                                 "journal_effective_machine_version": 62,
                                 "a2_a3_a4": "PASS", "blue_green_rollback": "PASS"})

    def test_rejects_diagnostic_and_sequential_restart_receipts(self):
        if getattr(formal, "validate_bluegreen", None) is None:
            raise unittest.SkipTest("formal_v53.validate_bluegreen not landed yet")
        doc = diagnostic_doc()
        with self.assertRaises(ValueError):
            formal.validate_bluegreen(doc, candidate_param(), pg_param())
        for changed in (doc | {"stage": formal.BLUEGREEN_STAGE, "verdict": "PASS"},
                        doc | {"stage": formal.BLUEGREEN_STAGE, "verdict": "PASS",
                               "diagnostic_only": False},
                        doc | {"stage": formal.BLUEGREEN_STAGE, "verdict": "PASS",
                               "same_package_sequential_restart": False}):
            with self.subTest(changed=changed["verdict"], diag=changed["diagnostic_only"],
                              seq=changed["same_package_sequential_restart"]), self.assertRaises(ValueError):
                formal.validate_bluegreen(changed, candidate_param(), pg_param())

    def test_rejects_every_contract_violation(self):
        if getattr(formal, "validate_bluegreen", None) is None:
            raise unittest.SkipTest("formal_v53.validate_bluegreen not landed yet")
        base = (dual_slot_doc(), candidate_param(), pg_param())
        for label, mutate in breakage_cases():
            with self.subTest(case=label):
                mutated = mutate(*base)
                doc, cand, pg = mutated if isinstance(mutated, tuple) else (mutated, base[1], base[2])
                with self.assertRaises(ValueError):
                    formal.validate_bluegreen(doc, cand, pg)


class FormalHoldSequencing(unittest.TestCase):
    """formal.run must hold behind the gate: zero negative_controls, zero controller_window."""

    def setUp(self):
        if getattr(formal, "validate_bluegreen", None) is None:
            raise unittest.SkipTest("formal_v53.validate_bluegreen not landed yet (parallel lane)")
        try:
            sig = inspect.signature(formal.run)
        except (TypeError, ValueError):
            raise unittest.SkipTest("formal_v53.run signature unreadable")
        if "bluegreen" not in sig.parameters:
            raise unittest.SkipTest("formal_v53.run does not accept bluegreen yet (wiring pending)")
        for name in ("negative_controls", "controller_window"):
            if not hasattr(formal, name):
                raise unittest.SkipTest(f"formal_v53.{name} not present yet")

    def _run_args(self, root, env=None):
        cfg = SimpleNamespace(http_base="http://127.0.0.1:26825", ws_url="ws://127.0.0.1:26825/api/v1/ws",
                              node="pg30v53_abc123def456@127.0.0.1", epmd_port=27525,
                              cookie_file=str(root / "cookie"), pg_password_file=str(root / "pg.pw"),
                              pg_container="pg30x-pg", candidate_tar=str(root / "rel.tar.gz"))
        pg = {"port": 25825, "container_id": "d" * 64, "owner": "pg30x",
              "system_identifier": "7394859305218624571"}
        env = env or {"GITHUB_REF": formal.FORMAL_REF, "GITHUB_EVENT_NAME": "push", "GITHUB_RUN_ATTEMPT": "1"}
        return [Path("/tmp/ctrl.py"), cfg, root, env, pg, candidate_param(), set(), "pg30v53",
                WORKFLOW.parent.parent, "python3", root / "seed.sql", root / "session.private.json",
                root / "native-signing-key", "127.0.0.1", root / "bluegreen-failure.json"]

    def _assert_holds(self, receipt, *, env=None):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            args = self._run_args(root, env)
            failure_path = args[-1]
            neg = mock.MagicMock(name="negative_controls")
            win = mock.MagicMock(name="controller_window")
            with mock.patch.object(formal, "negative_controls", neg), \
                 mock.patch.object(formal, "controller_window", win):
                with self.assertRaises(ValueError):
                    formal.run(*args, bluegreen=receipt)
            self.assertEqual(neg.call_count, 0, "negative controls must not run behind a held gate")
            self.assertEqual(win.call_count, 0, "controller window must not run behind a held gate")
            failure = json.loads(failure_path.read_text())
            self.assertEqual(failure["phase"], "bluegreen_gate")
            self.assertTrue({"phase", "armed", "controller_rc", "sidecar_rc"}.issubset(failure),
                            f"failure evidence keys drifted: {sorted(failure)}")

    def test_diagnostic_and_broken_receipts_block_negatives_and_controller_window(self):
        broken_dual = dual_slot_doc()
        broken_dual["backend_head"] = ("0" if broken_dual["backend_head"][0] != "0" else "1") + broken_dual["backend_head"][1:]
        cross_artifact = dual_slot_doc()
        cross_artifact["candidate"]["tar_sha256"] = "c" * 64
        cross_instance = dual_slot_doc()
        cross_instance["pg_container_id"] = "e" * 64
        failed = dual_slot_doc() | {"verdict": "FAIL"}
        cases = [("diagnostic_receipt", diagnostic_doc()),
                 ("diagnostic_relabelled", diagnostic_doc() | {"stage": formal.BLUEGREEN_STAGE,
                                                               "verdict": "PASS"}),
                 ("missing_evidence", {k: v for k, v in dual_slot_doc().items() if k != "artifacts"}),
                 ("cross_artifact", cross_artifact),
                 ("cross_instance", cross_instance),
                 ("failed_result", failed),
                 ("broken_field", broken_dual),
                 ("none", None)]
        for label, receipt in cases:
            with self.subTest(case=label):
                self._assert_holds(receipt)

    def test_short_failure_precedes_all_other_windows(self):
        with tempfile.TemporaryDirectory() as tmp:
            args = self._run_args(Path(tmp))
            args[6] = dual_slot_doc()["candidate"]
            args[-2] = lambda: args[6]
            with (mock.patch.dict(formal.os.environ, args[3]), mock.patch.object(formal.prep, "native_actions"),
                  mock.patch.object(formal, "_short_gate", side_effect=ValueError("short refused")),
                  mock.patch.object(formal, "negative_controls") as neg,
                  mock.patch.object(formal, "controller_window") as window,
                  self.assertRaisesRegex(ValueError, "short refused")):
                formal.run(*args, bluegreen=dual_slot_doc())
            neg.assert_not_called()
            window.assert_not_called()
            self.assertEqual(json.loads(args[-1].read_text())["phase"], "short_rehearsal")

    def test_bluegreen_none_is_rejected_without_side_effects(self):
        self._assert_holds(None)


class NoOutageAuthorization(unittest.TestCase):
    """Diagnostic receipts, ordinary pushes, reruns and manual triggers cannot release an outage."""

    def test_public_receipt_never_reports_formal_pass_or_outage(self):
        cand = candidate_param()
        pg = {"container_id": "d" * 64, "system_identifier": "7394859305218624571"}
        report = {"stage": "NATIVE_PHASE1_LIVE_READINESS", "backend_head": live.prep.BACKEND,
                  "backend_tree": live.prep.TREE, "journal_head": live.prep.JOURNAL,
                  "candidate": {"tar_sha256": cand["archive_sha256"],
                                "beam_sha256": cand["archive_beam_sha256"]},
                  "pg_container_id": pg["container_id"], "pg_system_identifier": pg["system_identifier"],
                  "phase": "phase1_delivery", "owned_app_pg_matches": True, "loopback_only": True,
                  "journal_c2g_fixture_groups": 1, "signed_fixture_tokens_minted": 5,
                  "journal_loaded_machine_version": 62, "journal_effective_machine_version": 62,
                  "pg_postmaster_unchanged": True,
                  "short": "NOT_RUN", "formal_pg30": "NOT_RUN",
                  "a2_a3_a4": "NOT_ATTESTED", "blue_green_rollback": "NOT_RUN"}
        got = live.validate_public_receipt(io.StringIO(json.dumps(report)), pg, cand)
        self.assertEqual(got["a2_a3_a4"], "NOT_ATTESTED")
        self.assertEqual(got["blue_green_rollback"], "NOT_RUN")
        self.assertEqual(got["short"], "NOT_RUN")
        self.assertEqual(got["formal_pg30"], "NOT_RUN")
        for key, bad in (("a2_a3_a4", "PASS"), ("blue_green_rollback", "PASS"),
                         ("short", "PASS"), ("formal_pg30", "PASS")):
            with self.subTest(doctored=key), self.assertRaises(ValueError):
                live.validate_public_receipt(io.StringIO(json.dumps(report | {key: bad})),
                                             pg, cand)

    def test_live_main_diagnostic_stage_holds_before_membership_short_and_formal(self):
        tree = ast.parse(inspect.getsource(live.main))
        blocks = [node for node in ast.walk(tree) if isinstance(node, ast.If)
                  and "confirm_owned_short_95s" in ast.unparse(node.test)
                  and "sequential_restart_diagnostic" in ast.unparse(node.body)
                  and not node.orelse]
        self.assertEqual(len(blocks), 1, "expected one diagnostic stage hold block in live.main")
        body = blocks[0]
        source = ast.unparse(body)
        self.assertIn("bluegreen.attest", source)
        self.assertIn("formal.validate_bluegreen", source)
        if hasattr(live, "bluegreen") and hasattr(live.bluegreen, "validate_diagnostic"):
            self.assertIn("validate_diagnostic", source)
        for forbidden in ("short.run", "formal.run", "admit_owned_membership"):
            self.assertNotIn(forbidden, source,
                             f"diagnostic stage must hold before {forbidden}")
        for node in ast.walk(body):
            if isinstance(node, ast.Assign) and isinstance(node.value, ast.Constant) and node.value.value == "PASS":
                for target in node.targets:
                    if isinstance(target, ast.Subscript) and isinstance(target.slice, ast.Constant):
                        self.assertNotIn(target.slice.value,
                                         {"a2_a3_a4", "blue_green_rollback", "short", "formal_pg30"},
                                         "diagnostic stage must not set a formal PASS verdict")

    def test_workflow_has_no_pass_translation_no_dispatch_and_only_branch_first_push(self):
        text = WORKFLOW.read_text()
        self.assertNotIn("workflow_dispatch", text)
        self.assertNotIn("a2_a3_a4=PASS", text, "diagnostic verdict must never be translated to a2_a3_a4=PASS")
        self.assertNotIn("blue_green_rollback=PASS", text,
                         "diagnostic verdict must never be translated to blue_green_rollback=PASS")
        self.assertNotIn("short_window=PASS", text)
        self.assertNotIn("negative_controls=PASS", text)
        self.assertNotIn("formal_pg30=PASS", text)
        self.assertIn("refs/heads/ci/pg30-latest-main-x64-formal", text)
        self.assertIn("GITHUB_RUN_ATTEMPT", text)
        self.assertIn("a2_a3_a4=NOT_ATTESTED", text)
        self.assertIn("blue_green_rollback=NOT_RUN", text)
        self.assertIn("short_window=NOT_RUN", text)
        self.assertIn("formal_pg30=NOT_RUN", text)
        trigger = text.split("on:", 1)[1].split("jobs:", 1)[0]
        self.assertNotIn("workflow_dispatch", trigger)
        self.assertIn("push:", trigger)
        self.assertIn("branches: [ci/pg30-latest-main-x64-formal, ci/pg30-wip398-native-r2]", trigger)


class PairedFormalAdmission(unittest.TestCase):
    def test_stock_parser_enforces_tls_before_any_prod_shaped_run(self):
        import dualslot_x64 as dual
        directory = WORKFLOW.parents[2] / "test/acceptance/delivery/pg30v52"
        with mock.patch.object(sys, "path", [str(directory), *sys.path]):
            import pg30v52_controller as controller
        cfg = SimpleNamespace(http_base="http://127.0.0.1:26825", ws_url="ws://127.0.0.1:26825/api/v1/ws",
                              node=dual.BLUE_NODE, epmd_port=27525, cookie_file="/tmp/cookie",
                              pg_password_file="/tmp/pg.pw", pg_container="pg30x-pg", candidate_tar="/tmp/rel.tar.gz")
        pg = dict(pg_param(), port=25825, owner="pg30v53-isolated")
        with self.assertRaisesRegex(controller.TLSRefused, "prod_lab_requires_same_run_strict_tls"):
            formal._stock_preflight(controller, cfg, Path("/tmp"), pg, candidate(), "900500000001", "t", "k")

    def test_rehearsal_continuity_and_migration(self):
        import dualslot_x64 as dual
        pg = pg_param()
        binding = dict(pair_sha256="b"*64)
        native = dict(stage=dual.STAGE, kind="DUALSLOT_PASS", verdict="PASS", phase="complete",
                      audit_cleanup_verified=True, cutover_attempted=True, evidence_status="COMPLETE_ATTESTED",
                      missing_evidence=[], pg_stopped_or_restarted=False, wip398=binding, formal_pg30="NOT_RUN",
                      short_window="NOT_RUN", long_default="NOT_RUN")
        witnesses = dict(journal_machine_version_loaded=63, journal_machine_version_effective=63,
                         journal_restarted=False, open_journal_data_fds=[], imboy_journal_app_started=False,
                         pg_postmaster_unchanged=True, journal_pid_unchanged=True, journal_server_id_unchanged=True,
                         nginx_master_unchanged=True)
        summary = dict(witnesses, contracts_compatible=True, lease_fence_monotonic=True,
                       stale_lease_fence_rejected=True, cutover_all_200=True, cross_slot_stored_once=True,
                       a2_send_ok=True, a4_ack_confirmed=True, inflight_persistent_ack_attested=True,
                       single_projection_owner_attested=True, a3_stored_copies=1)
        native["loaded_journal_beams"] = dict.fromkeys(dual.FORMAL_JOURNAL_MODULES, "7"*64)
        pins = dict(binding, migration_head=398, journal_beam_sha256="7"*64, pg_container_id=pg["container_id"],
                    pg_system_identifier=pg["system_identifier"])
        doc = dict(native, bindings=pins, formal_window="NOT_RUN", journal_stopped_or_restarted_during_rehearsal=False,
                   witnesses=witnesses, summary=summary,
                   negative_controls=dict(cutover_negative_nginx_t_refused=True, ingress_preserved=True,
                                          read_only_op_allowed_contract_false=True, read_only_mtls_write_rejected=True))
        with mock.patch.object(formal, "_rounds") as rounds:
            formal._pair_receipts(doc, native, pg, binding, dual)
            controls = doc["negative_controls"]
            for key in controls:
                for value in (False, 1, "true", None):
                    with self.subTest(key=key, value=value), mock.patch.dict(controls, {key: value}):
                        with self.assertRaisesRegex(ValueError, "dual negative"):
                            formal._pair_receipts(doc, native, pg, binding, dual)
            for partial in (None, {}, {"ingress_preserved": True}):
                with mock.patch.dict(doc, negative_controls=partial), self.assertRaisesRegex(ValueError, "dual negative"):
                    formal._pair_receipts(doc, native, pg, binding, dual)
            rounds.assert_called_once()
        for obj, key, value in ((pins, "migration_head", 397), (pins, "pg_container_id", "e"*64),
                                (pins, "pair_sha256", "e"*64), (native, "audit_cleanup_verified", False),
                                (pins, "journal_beam_sha256", "8"*64),
                                (native, "loaded_journal_beams", {}),
                                (doc, "loaded_journal_beams", {"imboy_journal_decision_machine": "7"*64}),
                                (witnesses, "journal_machine_version_effective", 62),
                                (summary, "journal_machine_version_loaded", 62),
                                (summary, "journal_restarted", True), (witnesses, "pg_postmaster_unchanged", False)):
            with self.subTest(key=key), mock.patch.dict(obj, {key: value}), self.assertRaises(ValueError):
                formal._pair_receipts(doc, native, pg, binding, dual)

    def test_pair_selector_requires_exact_ref_and_opt_in(self):
        import ci_wip398 as ci
        for ref, selector, expected in ((ci.PAIR_REF, "398-v63", False), (formal.FORMAL_REF, "", False),
                                        (formal.FORMAL_REF, "398-v63", True)):
            with mock.patch.dict(formal.os.environ, GITHUB_REF=ref, PG30_FORMAL_PAIR=selector):
                self.assertEqual(ci.formal_pair(), expected)
                self.assertEqual(ci.paired(), expected or ref == ci.PAIR_REF)

    def test_legacy_rejects_mixed_bindings(self):
        for field in (dict(migration_head_expected=398), dict(wip398={}), dict(migration_head_expected=396)):
            with self.assertRaises(ValueError):
                formal.validate_bluegreen(dual_slot_doc(), dict(candidate_param(), **field), pg_param())
        with self.assertRaises(ValueError):
            formal.validate_bluegreen(dict(dual_slot_doc(), wip398={}), candidate_param(), pg_param())

    def test_missing_pair_inputs_never_launch(self):
        with tempfile.TemporaryDirectory() as tmp, mock.patch.object(formal, "_short_gate") as short, \
                mock.patch.object(formal, "negative_controls") as negatives, \
                mock.patch.object(formal, "controller_window") as window:
            args = FormalHoldSequencing()._run_args(Path(tmp))
            args[5]["migration_head_expected"] = 398
            with self.assertRaisesRegex(ValueError, "pair inputs"):
                formal.run(*args, bluegreen=dual_slot_doc())
            short.assert_not_called()
            negatives.assert_not_called()
            window.assert_not_called()

    def test_archive_matches_manifest_exactly(self):
        import tarfile
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            manifest = root / "BUILD_FILES.sha256"
            original = b"blue"
            manifest.write_text(formal.hashlib.sha256(original).hexdigest() + "  ./app\n")
            path = root / "slot.tar.gz"
            for members in ([("app", original)], [], [("app", b"green")], [("app", original)] * 2,
                            [("../app", original)], [("app", original), ("extra", b"")]):
                with tarfile.open(path, "w:gz") as archive:
                    archive.add(manifest, arcname=manifest.name)
                    for name, contents in members:
                        item = tarfile.TarInfo(name)
                        item.size = len(contents)
                        archive.addfile(item, io.BytesIO(contents))
                args = (path, formal.prep.digest(path), root, formal.prep.digest(manifest))
                if members == [("app", original)]:
                    formal._check_archive(*args)
                    with self.assertRaises(ValueError):
                        formal._check_archive(path, "0"*64, *args[2:])
                else:
                    with self.assertRaises(ValueError):
                        formal._check_archive(*args)

    def test_rounds_recompute_ack_and_refuse_self_declared_owner(self):
        import test_dualslot_x64 as fixtures
        dual = fixtures.dsl
        transitions, drains, rounds = [], [], []
        for i in range(4):
            facts = fixtures.NativeEvidenceTests()._base_inflight_facts()
            facts.update(msg_id=f"ack-{i}", sender_did="a:b")
            if i % 2:
                for x, y in (("old_route", "new_route"), ("old_slot_node", "target_node"),
                             ("nginx_node_before", "nginx_node_after_cutover")):
                    facts[x], facts[y] = facts[y], facts[x]
                facts["local_port_before"] = facts["local_port_after"] = facts["old_route"]["local_port"]
            transitions.append(dict(dual.evaluate_inflight_ack(facts), round=i//2+1))
        drain = dict.fromkeys(("old_drain_readyz_503", "old_drain_http_503", "old_drain_new_ws_refused_503",
                               "old_drain_ack_confirmed", "old_drain_new_write_1012"), True)
        biz = dict(a2_send_ok=True, a4_ack_confirmed=True, a3_attempts=2, a3_stored_copies=1, catchup_wall_s=1)
        for i in (1, 2):
            rounds.append(dict(round=i, cutover=dict(all_200=True), switchback=dict(all_200=True),
                               cross_slot_retry=dict(stored_copies=1), green_lease_fence_monotonic=True,
                               green_stale_lease_fence_rejected=True, active_green_business=biz,
                               switchback_business=biz, drain_old_blue=drain, drain_green=drain))
            drains.extend(dual._new_conn_drain_record(i, label, drain) for label in ("blue", "green"))
        owner = dict(dual.evaluate_single_projection_owner([], []), status="ATTESTED")
        doc = dict(rounds=rounds, separate_new_conn_drain=drains, single_projection_owner=owner,
                   wip398=dict(slot_manifests=dict(blue="a"*64, green="b"*64)),
                   inflight_persistent_ack=dual._aggregate_inflight(transitions))
        with self.assertRaisesRegex(ValueError, "exclusive writer"):
            formal._rounds(doc, doc, dual)
        for wrong in (True, 2, None):
            with mock.patch.dict(transitions[1], round=wrong), self.assertRaisesRegex(ValueError, "ACK transitions"):
                formal._rounds(doc, doc, dual)
        with mock.patch.dict(transitions[1], unexpected=True), self.assertRaisesRegex(ValueError, "in-flight ACK"):
            formal._rounds(doc, doc, dual)
        transitions[1]["ack_replay_confirm_received"] = False
        with self.assertRaisesRegex(ValueError, "in-flight ACK"):
            formal._rounds(doc, doc, dual)
        doc["wip398"]["slot_manifests"]["blue"] = "c"*64
        with self.assertRaisesRegex(ValueError, "manifest mismatch"):
            formal._rounds(doc, doc, dual)
        drain["old_drain_http_503"] = False
        with self.assertRaisesRegex(ValueError, "incomplete drain"):
            formal._rounds(doc, doc, dual)


if __name__ == "__main__":
    unittest.main()
