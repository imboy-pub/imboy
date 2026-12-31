"""Test guard and section rendering without live credentials or any outage."""

import io
import json
import os
import sys
import shutil
import stat
import subprocess
import tempfile
import unittest
from unittest.mock import patch
from pathlib import Path
from types import SimpleNamespace

import live_v53 as live
import short_v53 as short

TEXT = '''[
 {imboy, [
  {journal_native_http_signing_keys, #{}},
  {garage, #{
            endpoint => <<"http://127.0.0.1:3900">>}},
  {pg_conf, #{primary => #{host => "127.0.0.1", username => "imboy", password => "",
                           database => "imboy_pg30_isolated", port => 23450, ssl => false}}},
  {super_account, #{host => "127.0.0.1", username => "imboy", password => "",
                   database => "imboy_pg30_isolated", port => 23450, ssl => false}}
 ]},
 {imboy_journal, [{data_dir, "/var/lib/imboy/journal"}]}
].
'''
PG = {"port": 23450, "host": "127.0.0.1", "database": "imboy_pg30_isolated",
      "owner": "pg30v53-act-" + "a" * 16}
KEYS = tuple(c * 48 for c in "bdef")


class LiveConfig(unittest.TestCase):
    def render(self, text=TEXT, pg=PG, keys=KEYS):
        return live.scoped_config(text, Path("/tmp/test-pg30"), pg, *keys, 23451)

    def test_split_app_control_projector_and_native_signer(self):
        result = self.render()
        app, control = result.split("{super_account, #{")
        self.assertIn('username => "imboy", password => "' + KEYS[0], app)
        self.assertIn('username => "pg30_bootstrap", password => "' + KEYS[1], control)
        self.assertNotIn(KEYS[1], app)
        self.assertIn('username => "pg30_role_projection", password => "' + KEYS[2], app)
        self.assertIn('<<"pub.imboy.apk">>,<<"mac">>,<<"1.0.0">>', app)
        self.assertIn('<<"' + KEYS[3] + '">>', app)
        self.assertIn('/tmp/test-pg30/journal', control)
        self.assertIn('http://127.0.0.1:23451', app)

    def test_production_or_shared_endpoint_refuses(self):
        for wrong in ({"host": "prod.invalid"}, {"database": "imboy_pro"}, {"owner": "imboy_pg18"}):
            with self.subTest(wrong=wrong), self.assertRaises(ValueError):
                self.render(pg=PG | wrong)

    def test_multi_control_or_mismatched_port_refuses(self):
        for text in (TEXT + "{super_account, #{", TEXT.replace("port => 23450", "port => 4323", 1)):
            with self.subTest(), self.assertRaises(ValueError):
                self.render(text=text)

    def test_private_values_must_not_be_reused_or_escaped(self):
        for keys in (("x" * 48,) + KEYS[1:], (KEYS[0], KEYS[0]) + KEYS[2:]):
            with self.subTest(), self.assertRaises(ValueError):
                self.render(keys=keys)

    def test_cli_never_admits_outage_flags_or_unbound_run(self):
        for flags in ((), ("--short", "--confirm-owned-short"), ("--confirm-owned-short-95s",),
                      ("--diagnose-owned-baseline",), ("--repo", "/tmp/no-such")):
            with self.subTest(flags=flags):
                p = subprocess.run([sys.executable, "-B", live.__file__, *flags], capture_output=True, check=False)
                self.assertEqual(p.returncode, 2)
                self.assertNotIn(b'NATIVE_PHASE1_LIVE_READINESS', p.stdout)
                self.assertNotIn(b'PG30_PHASE1_LIVE_REFUSED', p.stderr)  # Refused before any host/fixture operation.

    def test_public_receipt_rejects_added_data_wrong_identity_and_claims(self):
        candidate = {"archive_sha256": "a" * 64,
                     "archive_beam_sha256": {f"fake_module_{i}": "f" * 64 for i in range(9)}}
        pg = {"container_id": "d" * 64, "system_identifier": "50123"}
        report = {"stage": "NATIVE_PHASE1_LIVE_READINESS", "backend_head": live.prep.BACKEND,
                  "backend_tree": live.prep.TREE, "journal_head": live.prep.JOURNAL,
                  "candidate": {"tar_sha256": candidate["archive_sha256"],
                                "beam_sha256": candidate["archive_beam_sha256"]},
                  "pg_container_id": pg["container_id"], "pg_system_identifier": pg["system_identifier"],
                  "phase": "phase1_delivery", "owned_app_pg_matches": True, "loopback_only": True,
                  "journal_c2g_fixture_groups": 1, "signed_fixture_tokens_minted": 5,
                  "journal_loaded_machine_version": 65, "journal_effective_machine_version": 65,
                  "pg_postmaster_unchanged": True,
                  "short": "NOT_RUN", "formal_pg30": "NOT_RUN", "a2_a3_a4": "NOT_ATTESTED",
                  "blue_green_rollback": "NOT_RUN"}
        self.assertEqual(live.validate_public_receipt(io.StringIO(json.dumps(report)), pg, candidate), report)
        for changed in ({"private_token": "never-upload"}, {"formal_pg30": "PASS"}, {"short": "PASS"},
                        {"pg_container_id": "9" * 64}, {"signed_fixture_tokens_minted": 5.0},
                        {"owned_app_pg_matches": False}, {"journal_loaded_machine_version": 61}, {"journal_effective_machine_version": 61},
                        {"pg_postmaster_unchanged": False}, {"blue_green_rollback": "PASS"},
                        {"a2_a3_a4": "PASS"}):
            with self.subTest(changed=changed), self.assertRaises(ValueError):
                live.validate_public_receipt(io.StringIO(json.dumps(report | changed)), pg, candidate)

    def test_public_receipt_stays_diagnostic_only_and_never_publishes_formal_pass(self):
        import inspect
        candidate = {"archive_sha256": "a" * 64,
                     "archive_beam_sha256": {f"fake_module_{i}": "f" * 64 for i in range(9)}}
        pg = {"container_id": "d" * 64, "system_identifier": "50123"}
        report = {"stage": "NATIVE_PHASE1_LIVE_READINESS", "backend_head": live.prep.BACKEND,
                  "backend_tree": live.prep.TREE, "journal_head": live.prep.JOURNAL,
                  "candidate": {"tar_sha256": candidate["archive_sha256"],
                                "beam_sha256": candidate["archive_beam_sha256"]},
                  "pg_container_id": pg["container_id"], "pg_system_identifier": pg["system_identifier"],
                  "phase": "phase1_delivery", "owned_app_pg_matches": True, "loopback_only": True,
                  "journal_c2g_fixture_groups": 1, "signed_fixture_tokens_minted": 5,
                  "journal_loaded_machine_version": 65, "journal_effective_machine_version": 65,
                  "pg_postmaster_unchanged": True,
                  "short": "NOT_RUN", "formal_pg30": "NOT_RUN",
                  "a2_a3_a4": "NOT_ATTESTED", "blue_green_rollback": "NOT_RUN"}
        got = live.validate_public_receipt(io.StringIO(json.dumps(report)), pg, candidate)
        self.assertEqual((got["a2_a3_a4"], got["blue_green_rollback"], got["short"], got["formal_pg30"]),
                         ("NOT_ATTESTED", "NOT_RUN", "NOT_RUN", "NOT_RUN"))
        for key in ("a2_a3_a4", "blue_green_rollback", "short", "formal_pg30"):
            with self.subTest(doctored=key), self.assertRaises(ValueError):
                live.validate_public_receipt(io.StringIO(json.dumps(report | {key: "PASS"})),
                                             pg, candidate)
        diagnostic = report | {"stage": "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC",
                               "verdict": "DIAGNOSTIC_ONLY", "diagnostic_only": True}
        with self.assertRaises(ValueError):
            live.validate_public_receipt(io.StringIO(json.dumps(diagnostic)), pg, candidate)

    def test_live_machine_must_match_v65_and_archive_bytes(self):
        args = (Path("/tmp/unused-erl"), "pg30v53_123456abcdef@127.0.0.1", "a" * 48,
                {}, "b" * 64, "pg30v53-act-" + "c" * 16)
        good = "65|" + "b" * 64 + "|65\n"
        for seen in (good, "64|" + "b" * 64 + "|65\n", "65|" + "c" * 64 + "|65\n",
                     "65|" + "b" * 64 + "|64\n", "65|" + "b" * 64 + "\n"):
            with self.subTest(seen=seen), patch.object(live.prep, "command", return_value=seen):
                if seen == good:
                    self.assertEqual(live.verify_machine(*args), (65, 65))
                else:
                    with self.assertRaises(ValueError):
                        live.verify_machine(*args)

    def test_exact_stock_template_consults(self):
        repo = os.getenv("PG30_CONFIG_FROZEN_CHECKOUT")
        if not repo:
            return  # A real renderer integration smoke is also run explicitly below.
        repo = Path(repo)
        self.assertEqual(live.prep.git_candidate(repo), repo.resolve())
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            case = root / "release/releases"
            (case / "1.0").mkdir(parents=True)
            (case / "start_erl.data").write_text("17.1.4 1.0\n")
            shutil.copyfile(repo / "config/sys.config.example", case / "1.0/sys.config")
            render_env = dict(os.environ, CONF_DIR=str(root / "conf"), DATA_DIR=str(root / "data"),
                              API_DOMAIN="api.pg30.invalid", S3_DOMAIN="s3.pg30.invalid",
                              FILES_DOMAIN="f.pg30.invalid", HTTP_PORT="23454", PG_PORT="23450",
                              PG_DATABASE=PG["database"], PG_USER="imboy", PG_PASSWORD=KEYS[0],
                              JWT_SECRET="1" * 64, POSTGRE_AES_KEY="2" * 32, ADM_COOKIE_SECRET="3" * 64,
                              SOLIDIFIED_KEY="4" * 32, SOLIDIFIED_KEY_IV="5" * 16, PASSWORD_SALT="6" * 64,
                              ERLANG_COOKIE="7" * 48, GARAGE_ACCESS_KEY="8" * 24, GARAGE_SECRET_KEY="9" * 64)
            subprocess.run(["bash", "-c", 'source "$1"; render_backend_config "$2" "$3"',
                            "pg30-test", str(repo / "deploy/native-shell/lib/render.sh"),
                            str(root / "release"), str(root / "conf")], check=True, env=render_env)
            result = root / "sys.config"
            result.write_text(self.render(text=(root / "conf/sys.config").read_text()))
            subprocess.run(["erl", "+S", "2:2", "-noshell", "-eval",
                            '{ok, [Conf]} = file:consult(os:getenv("TEST_PG30_CONFIG")), '
                            'I = proplists:get_value(imboy, Conf), '
                            '#{username := "pg30_bootstrap"} = proplists:get_value(super_account, I), '
                            '#{username := "pg30_role_projection"} = proplists:get_value(journal_role_pg_conf, I), '
                            'halt().'],
                           env=dict(os.environ, TEST_PG30_CONFIG=str(result)), check=True,
                           capture_output=True, timeout=15)
            self.check_stock_plugin_trust(repo, root, result)

    def check_stock_plugin_trust(self, repo, root, result):
        # Exercise the unchanged real phase1 startup guard, not just syntax:
        # no/invalid trust must fail, one generated public-only key must pass.
        paths = ("src/lib/imboy_env.erl", "src/lib/imboy_env_overrides.erl",
                 "src/lib/imboy_policy_normalize.erl", "src/lib/imboy_policy_codec.erl", "src/lib/imboy_login_test_config.erl",
                 "src/lib/imboy_boot_config.erl", "src/lib/imboy_secret_policy.erl",
                 "src/lib/imboy_plugin_signature.erl", "src/ds/config_ds.erl", "src/logic/payment_gateway.erl")
        sources = [repo / path for path in paths]
        beams = root / "boot-ebin"
        beams.mkdir(mode=0o700)
        subprocess.run(["erlc", "-I", str(repo / "include"), "-o", str(beams), *map(str, sources)],
                       env=dict(os.environ, ERL_FLAGS="+S 2:2 +SDcpu 1 +SDio 1"),
                       check=True, capture_output=True, timeout=30)
        conf = root / "conf"
        conf_keys = conf / "keys"
        conf_keys.mkdir(mode=0o700)
        pem, pub = conf_keys / "login_rsa_priv.pem", conf_keys / "login_rsa_pub.pem"
        subprocess.run(["openssl", "genpkey", "-algorithm", "RSA", "-pkeyopt", "rsa_keygen_bits:2048", "-out", str(pem)],
                       check=True, capture_output=True, timeout=10)
        subprocess.run(["openssl", "pkey", "-in", str(pem), "-pubout", "-out", str(pub)],
                       check=True, capture_output=True, timeout=10)
        pem.chmod(0o600)
        pub.chmod(0o600)
        original = dict(line.split("=", 1) for line in (conf / "backend.env").read_text().splitlines()
                        if line and not line.startswith("#"))
        env = {k: v for k, v in original.items() if not k.startswith("IMBOY_PG_")}
        env.update(PATH=os.environ["PATH"], ERL_CRASH_DUMP=str(root / "guard-private-crash.dump"))
        check = ("ok = application:load({application,imboy,[{vsn,\"1.0\"},{modules,[]},{env,[]}]}), "
                 "ok = imboy_env:override_from_env(), "
                 "phase1_delivery = application:get_env(imboy, product_profile, unexpected), "
                 "false = application:get_env(imboy, plugin_lifecycle_enabled, unexpected), "
                 "true = imboy_plugin_signature:signature_required(), "
                 "case os:getenv(\"PG30_TRUST_EXPECTED\") of "
                 "\"ready\" -> ok = imboy_boot_config:validate_runtime_config(); "
                 "\"refused\" -> try imboy_boot_config:validate_runtime_config() of "
                 "_ -> erlang:error(expected_missing_trust_to_refuse) "
                 "catch error:{invalid_plugin_signature_config,no_trusted_keys} -> ok end end, halt(0).")
        args = ["erl", "+S", "2:2", "-noshell", "-pa", str(beams), "-config", str(result.with_suffix("")), "-eval", check]
        subprocess.run(args, env=dict(env, PG30_TRUST_EXPECTED="refused"), check=True, capture_output=True, timeout=15)
        generated = conf_keys / "fixture-plugin-trust.ed25519.pub"
        erl = Path(shutil.which("erl"))
        self.assertEqual(live.plugin_trust_file(erl, generated), str(generated))
        self.assertEqual(stat.S_IMODE(generated.stat().st_mode), 0o600)
        self.assertEqual(generated.stat().st_size, 32)
        self.assertEqual(set(conf_keys.iterdir()), {pem, pub, generated})
        with self.assertRaises(ValueError):
            live.plugin_trust_file(erl, generated)
        subprocess.run(args, env=dict(env, PG30_TRUST_EXPECTED="ready",
                                     IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES=str(generated)),
                       check=True, capture_output=True, timeout=15)
        generated.write_bytes(b"x" * 31)
        subprocess.run(args, env=dict(env, PG30_TRUST_EXPECTED="refused",
                                     IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES=str(generated)),
                       check=True, capture_output=True, timeout=15)


class ShortScope(unittest.TestCase):
    def test_ref_first_attempt_and_opt_in_required(self):
        authorized = {"GITHUB_REF": short.SHORT_REF, "GITHUB_EVENT_NAME": "push", "GITHUB_RUN_ATTEMPT": "1"}
        short.authorize_short(True, authorized)
        short.authorize_short(False, authorized | {"GITHUB_REF": "refs/heads/ci/readiness"})
        for args in ((True, {}), (False, authorized), (True, authorized | {"GITHUB_RUN_ATTEMPT": "2"}),
                     (True, authorized | {"GITHUB_EVENT_NAME": "workflow_dispatch"})):
            with self.subTest(args=args), self.assertRaises(ValueError):
                short.authorize_short(*args)

    def test_all_tokens_including_bob2_require_strict_395s(self):
        now = 20000
        keys = {role: {"token": role, "uid": uid, "did": did}
                for role, (uid, did) in live.TARGET_ROLES.items()}
        claims = {role: {"uid": info["uid"], "did": info["did"], "ep": 3, "exp": now + 395.01}
                  for role, info in keys.items()}
        short.valid_tokens(keys, claims.__getitem__, live.TARGET_ROLES, now)
        for wrong in (now + 395, now + 394, float("inf"), True, None):
            with self.subTest(wrong=wrong), self.assertRaises(ValueError):
                claims["bob2"]["exp"] = wrong
                short.valid_tokens(keys, claims.__getitem__, live.TARGET_ROLES, now)

    def test_stock_cli_fixed_has_no_durations_faults_or_threshold_changes(self):
        cfg = SimpleNamespace(http_base="http://127.0.0.1:51321", ws_url="ws://127.0.0.1:51321/api/v1/ws",
                              node="pg30_v53@127.0.0.1", epmd_port=43121, cookie_file="/tmp/demo/cookie",
                              pg_password_file="/tmp/demo/pg-pw", pg_container="pg30-isolated-pg",
                              candidate_tar="/tmp/demo/candidate.tar.gz")
        path = Path("/tmp/demo/pg30v52_controller.py")
        args = short.cli_args(path, cfg, path.parent,
                              {"owner": "pg30v53-act-" + "a" * 16, "port": 52342, "container_id": "b" * 64},
                              {"archive_sha256": "c" * 64}, live.GROUP, live.TOKENS, live.HMAC_PATH, path.parent)
        self.assertEqual(args[2:8], [str(path), "run", "--profile", "short_rehearsal",
                                     "--matrix", str(path.with_name("send_matrix.json"))])
        for forbidden in ("--counts", "--fault", "--reply-timeout-s", "--projection-timeout-s", "--confirm-long-outage"):
            self.assertNotIn(forbidden, args)

    def test_receipt_binds_distinct_stock_unit_and_primary_send_counts(self):
        pg = {"owner": "pg30v53-act-" + "a" * 16}
        candidate = {"tar_sha256": "c" * 64, "beam_sha256": {}}
        plan = {"matrix_id": "fixed", "profile": "short_rehearsal", "outage_seconds": 95,
                "planned_send_total": 112, "planned_digest": "f" * 64, "units": []}
        events = []
        for i in range(112):
            family, steps = (("s2c_notice", ("c2c_send", "s2c_delete")) if i < 42
                             else ("device_ack", ("c2c_send", "device_ack")))
            plan["units"].append({"unit_key": str(i), "family": family,
                                  "steps": [{"step": step} for step in steps]})
            events.append({"event": "unit_finished", "unit_key": str(i), "family": family,
                           "sent_count": 2 if i < 42 else 1})
        # Stock deliberately excludes control units and ACK-only requests
        # from this counter; other stock evidence still guards them.
        plan["units"].append({"unit_key": "control", "family": "control"})
        events.append({"event": "unit_finished", "unit_key": "control", "family": "control", "sent_count": 1})
        receipt = {"run_id": pg["owner"] + short.RUN_SUFFIX, "profile": plan["profile"],
                   "verdict": "PASS", "violations": [], "fault": None, "reconcile_ok": True,
                   "pre_recovery_missing": 0, "lease_check_1800s_continuity": "NOT_RUN", "candidate": candidate,
                   "matrix_id": plan["matrix_id"], "planned_digest": plan["planned_digest"],
                   "actual_sent_total": 154, "planned_total": 112, "pg_ready_to_reconcile_s": 3.0,
                   "outage": {"outage_measured_seconds": 96.0, "confirmed_unavailability_s": 95.4}}
        success = short.public_short(receipt, "d" * 64, plan, pg, candidate, events)
        self.assertEqual(success["formal_pg30"], "NOT_RUN")
        self.assertEqual(success["observed_business_units"], 112)
        self.assertEqual(success["observed_primary_sends"], 154)
        for bad, expected_assertion in (
            ({"actual_sent_total": 112}, "REPORTED_COUNTS"),
            ({"actual_sent_total": 153}, "REPORTED_COUNTS"),
            ({"actual_sent_total": 155}, "REPORTED_COUNTS"),
            ({"planned_total": 111}, "REPORTED_COUNTS"),
            ({"lease_check_1800s_continuity": "VERIFIED"}, "VERDICT"),
            ({"candidate": {}}, "IDENTITY"),
            ({"reconcile_ok": False}, "RECOVERY"),
            ({"outage": {"outage_measured_seconds": 120.1, "confirmed_unavailability_s": 95.4}}, "TIMING"),
            ({"outage": {"outage_measured_seconds": 96.0, "confirmed_unavailability_s": 94.999}}, "TIMING"),
        ):
            with self.subTest(bad=bad):
                observed = short.describe_receipt(receipt | bad, plan, events)
                with self.assertRaises(ValueError):
                    short.public_short(receipt | bad, "d" * 64, plan, pg, candidate, events, observed)
                self.assertEqual(observed["assertion"], expected_assertion)
                self.assertIs(short.validate_receipt_observation(observed), observed)
        for bad in (events[1:], [events[0]] + events,
                    [events[0] | {"sent_count": 1}] + events[1:42] +
                    [events[42] | {"sent_count": 2}] + events[43:]):
            observed = short.describe_receipt(receipt, plan, bad)
            with self.assertRaises(ValueError):
                short.public_short(receipt, "d" * 64, plan, pg, candidate, bad, observed)
            self.assertEqual(observed["assertion"], "LEDGER_COUNTS")

    def test_five_observed_devices_not_just_minted_tokens(self):
        def event(name, seq, **kv):
            return {"event": name, "seq": seq} | kv
        pg = {"owner": "pg30v53-act-" + "a" * 16, "container_id": "b" * 64, "system_identifier": "5145"}
        candidate = {"tar_sha256": "d" * 64, "beam_sha256": {}}
        events = [event("run_start", 1, profile=short.PROFILE, outage_seconds=95),
                  event("pg_target_bound", 2, owner=pg["owner"], container_id=pg["container_id"],
                        pg_system_id=pg["system_identifier"], pg_database=live.prep.PG_DB,
                        candidate=candidate, signed_client_requests=True)]
        for i, role in enumerate(short.NATIVE_ROLES):
            uid, did = live.TARGET_ROLES[role]
            events += [event("role_connected", 3 + i, role=role, uid=uid, did=did),
                       event("token_check", 7 + i, role=role, remaining_s=7200)]
        events += [event("pg_stop_command_started", 12, container_id=pg["container_id"]), event("pg_ready", 13),
                   event("offline_catchup", 14, expected_c2c=2, expected_c2g=3, expected_s2c=1,
                         duplicate_c2c=[], duplicate_c2g=[], duplicate_s2c=[], missing_c2c=[], missing_c2g=[],
                         missing_s2c=[], error=None, c2c_ack_ok=True, s2c_ack_ok=True, c2c_repeat_ack_ok=True,
                         s2c_repeat_ack_ok=True, drained_c2c=True, drained_s2c=True)]
        short.session_records(events, live.TARGET_ROLES, pg, candidate)
        for bad in (events[:-1], events[:2] + events[3:],
                    events[:-1] + [events[-1] | {"expected_s2c": 0}],
                    events[:-1] + [events[-1] | {"c2c_repeat_ack_ok": False}],
                    events[:-1] + [events[-1] | {"seq": 11}],
                    events + [event("role_connected", 11, role="bob2", uid=900102, did="88021")]):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                short.session_records(bad, live.TARGET_ROLES, pg, candidate)


class ShortFailureDiagnostics(unittest.TestCase):
    pg = {"owner": "pg30v53-act-0123456789abcdef", "container_id": "a" * 64,
          "system_identifier": "7722450000000000000"}
    candidate = {"tar_sha256": "b" * 64}
    state = {"child_started": True, "child_reaped": True}

    def with_ledger(self, directory, events):
        start = {"event": "run_start", "profile": short.PROFILE,
                 "outage_seconds": short.OUTAGE_S, "run_id": self.pg["owner"] + short.RUN_SUFFIX}
        prefix = [start, {"event": "pg_target_bound", "container_id": self.pg["container_id"],
                          "owner": self.pg["owner"], "pg_system_id": self.pg["system_identifier"],
                          "candidate": self.candidate, "signed_client_requests": True}]
        path = Path(directory) / "ledger.jsonl"
        path.write_text("".join(json.dumps(row | {"seq": i}) + "\n"
                                for i, row in enumerate(prefix + events, 1)))
        path.chmod(0o600)
        return path

    def test_baseline_refusal_distinguishes_no_stop_and_does_not_publish_raw(self):
        with tempfile.TemporaryDirectory() as t:
            path = self.with_ledger(t, [{"event": "role_connected", "role": "alice"},
                                        {"event": "role_connect_failed",
                                         "error": "InvalidStatus:server rejected WebSocket connection: HTTP 403"},
                                        {"event": "outage_driver_error",
                                         "error": "RuntimeError:PG stop refused: private-detail-never-published"}])
            d = short.observed_ledger(path, self.state, self.pg, self.candidate)
            self.assertEqual((d["ledger"], d["connected"], d["refusal"], d["stop_command"]),
                             ("BOUND_PREFIX", 1, "baseline_rejected", "NOT_OBSERVED"))
            self.assertEqual(d["ws_http_codes"], [403])
            self.assertNotIn("private-detail", json.dumps(d))

    def test_stop_and_down_are_independent_and_exact_owner_bound(self):
        with tempfile.TemporaryDirectory() as t:
            stop = {"event": "pg_stop_command_started", "container_id": self.pg["container_id"]}
            for rows, want in (([stop], ("OBSERVED", "NOT_OBSERVED", "NOT_OBSERVED")),
                               ([stop, {"event": "pg_down_detected"}],
                                ("OBSERVED", "OBSERVED", "NOT_OBSERVED")),
                               ([stop | {"container_id": "c" * 64}], ("UNKNOWN", "UNKNOWN", "UNKNOWN"))):
                path = self.with_ledger(t, rows)
                d = short.observed_ledger(path, self.state, self.pg, self.candidate)
                self.assertEqual(tuple(d[key] for key in ("stop_command", "pg_down", "pg_ready")), want)
            path.chmod(0o644)
            self.assertEqual(short.observed_ledger(path, self.state, self.pg, self.candidate)["ledger"],
                             "UNAVAILABLE")

    def test_pre_child_token_refusal_emits_only_typed_failure_and_preserves_failure(self):
        with tempfile.TemporaryDirectory() as t:
            path = Path(t)
            (path / "tokens.private.json").write_text('{"private-token": "arbitrary-should-not-leak"}')
            output = path / "short-failure.private.json"
            with self.assertRaisesRegex(ValueError, "five exact devices"):
                short.run(SimpleNamespace(decode_token_claims=lambda t: {}), None, path, {}, self.pg,
                          self.candidate, self.candidate, "group", live.TARGET_ROLES,
                          "tokens.private.json", "key", None, output)
            receipt = short.validate_failure(json.loads(output.read_text()))
            self.assertEqual((receipt["phase"], receipt["pg_check"], receipt["stop_command"]),
                             ("token_admission", "NOT_CHECKED", "NOT_OBSERVED"))
            self.assertNotIn("arbitrary", json.dumps(receipt))
            with self.assertRaises(ValueError):
                short.validate_failure(receipt | {"raw": "forbidden"})


    def test_receipt_observation_is_bounded_and_only_emitted_on_failure(self):
        from unittest.mock import patch

        def fail_after_receipt(_mod, _cfg, _root, _env, _pg, _source, _candidate,
                               _group, _ids, _tokens, _key, _bind, state, _run_dir):
            state["phase"] = "receipt"
            state["stock_exit"] = 0
            state["pg_check"] = "EXACT_SQL_RUNNING"
            detail = short.describe_receipt(
                {"actual_sent_total": 154, "planned_total": 112, "raw": "never-export-mark",
                 "outage": {"confirmed_unavailability_s": 95.125, "outage_measured_seconds": 120.1234},
                 "pg_ready_to_reconcile_s": "not-an-allowed-number"},
                {"planned_send_total": 112},
                [{"event": "unit_finished", "family": "c2c", "sent_count": 1, "uid": 900000007},
                 {"event": "unit_finished", "family": "c2c", "sent_count": 1 << 31},
                 {"event": "unit_finished", "family": "control", "sent_count": 2}],
            )
            detail["assertion"] = "TIMING"
            state["receipt_observation"] = detail
            raise ValueError("private-error-mark")

        with tempfile.TemporaryDirectory() as t, patch.object(short, "execute", fail_after_receipt):
            path = Path(t)
            output = path / "short-failure.private.json"
            with self.assertRaises(ValueError):
                short.run(None, None, path, {}, self.pg, self.candidate, self.candidate,
                          None, None, None, None, None, output)
            exported = output.read_text()
            info = short.validate_failure(json.loads(exported))
            obs = info["receipt_observation"]
            self.assertEqual(info["stage"], "FIXED_95S_FAILED_NOT_ACCEPTANCE")
            self.assertEqual(obs, {"assertion": "TIMING",
                                   "plan_business_units": 112, "reported_business_units": 112,
                                   "reported_primary_sends": 154, "ledger_business_units": 2,
                                   "ledger_primary_sends": None, "reported_unavailable_ms": 95125,
                                   "reported_sql_ready_ms": 120123, "reported_reconcile_ms": None})
            self.assertNotIn("never-export-mark", exported)
            self.assertNotIn("private-error-mark", exported)
            self.assertNotIn("900000007", exported)
            for bad in ({"assertion": "private/path"}, {"raw": "cannot export"},
                        {"reported_unavailable_ms": -1}, {"reported_reconcile_ms": 600001},
                        {"reported_primary_sends": True}, {"reported_business_units": 4097}):
                with self.subTest(bad=bad), self.assertRaises(ValueError):
                    short.validate_failure(info | {"receipt_observation": obs | bad})
            with self.assertRaises(ValueError):
                short.validate_failure(info | {"phase": "token_admission"})



class BaselineDiagnostics(unittest.TestCase):
    def plan(self, baseline):
        return {"profile": "short_rehearsal", "outage_seconds": 95,
                "phase_offsets_s": {"baseline": [-10, 0]}, "preheat_c2c_leases": True,
                "heartbeat_interval_s": 5, "run_id": "synthetic-test",
                "units": [dict(phase="baseline", family=f, unit_key=f"{f}-{i}", planned_offset_s=-8,
                               control_id=baseline.CONTROL_IDS[i] if f == "control" else None)
                          for f, n in baseline.FAMILIES.items() for i in range(n)]}

    def witness(self, baseline):
        units = baseline.baseline_units(self.plan(baseline))
        w = baseline.Witness(units)
        w.connected = dict.fromkeys(baseline.ROLES, True)
        w.preheat = dict.fromkeys(baseline.PEERS, "EXPECTED")
        w.timing_at(0.5, 100.5, 110)
        for role in baseline.ROLES:
            w.emit("baseline_heartbeat", role=role, pong=True, details="must not expose")
        for unit in units:
            f, k = unit["family"], unit["unit_key"]
            w.emit("unit_started", unit_key=k)
            w.emit("unit_finished", unit_key=k, sent_count=1, accepted=f != "control",
                   rejected=f == "control", token="raw-field-must-not-expose")
        return w, units

    def test_explicit_separate_ref_and_cli_mutual_exclusion(self):
        import baseline_v53 as baseline
        env = {"GITHUB_REF": baseline.REF, "GITHUB_EVENT_NAME": "push", "GITHUB_RUN_ATTEMPT": "1"}
        baseline.authorize(True, env)
        short.authorize_short(False, env)
        for requested, value in ((False, env), (True, env | {"GITHUB_REF": short.SHORT_REF}),
                                 (True, env | {"GITHUB_RUN_ATTEMPT": "2"})):
            with self.assertRaises(ValueError):
                baseline.authorize(requested, value)
        p = subprocess.run([sys.executable, "-B", live.__file__, "--diagnose-owned-baseline",
                            "--confirm-owned-short-95s"], capture_output=True)
        self.assertEqual(p.returncode, 2)
        self.assertIn(b"unrecognized arguments", p.stderr)

    def test_restricts_stock_window_and_typed_receipt(self):
        import baseline_v53 as baseline
        plan = self.plan(baseline)
        for change in ({"phase_offsets_s": {"baseline": [-11, 0]}}, {"outage_seconds": 96},
                       {"units": plan["units"][:-1]}):
            with self.assertRaises(ValueError):
                baseline.baseline_units(plan | change)
        w, units = self.witness(baseline)
        r = baseline.receipt(w, units, True)
        self.assertEqual((r["outcome"], r["short_outage"], r["formal_pg30"]),
                         ("BASELINE_MET", "NOT_RUN", "NOT_RUN"))
        self.assertNotIn("must-not-expose", json.dumps(r))
        for change in ({"raw": "not exported"}, {"short_outage": "PASS"},
                       {"business": [r["business"][0]] * len(r["business"])},
                       {"pongs": {**r["pongs"], "bob": "private wrong reply"}}):
            with self.assertRaises(ValueError):
                baseline.validate(r | change)
        with self.assertRaises(ValueError):
            baseline.receipt(w, units, False)

    def test_separates_preheat_pong_and_pending_business(self):
        import baseline_v53 as baseline
        w, units = self.witness(baseline)
        w.preheat["alice"] = "MISMATCH"
        self.assertEqual(baseline.receipt(w, units, False)["outcome"], "PREHEAT")
        w.preheat["alice"] = "EXPECTED"
        w.pongs["carol"] = "NOT_OBSERVED"
        self.assertEqual(baseline.receipt(w, units, False)["outcome"], "PONG")
        w.pongs["carol"] = "EXPECTED"
        del w.finished[units[0]["unit_key"]]
        w.timing_at(10.5, 110.5, 110)
        r = baseline.receipt(w, units, False)
        self.assertEqual((r["outcome"], r["business"][0]["state"], r["preheat_elapsed"],
                          r["units_scheduled_after_window"]), ("BUSINESS_UNIT", "PENDING", "GE_10S", True))

    def test_observes_only_selected_control_failure_without_raw_fields(self):
        import baseline_v53 as baseline

        w, units = self.witness(baseline)
        key = w.control_key
        self.assertEqual(key, "control-1")
        w.emit("unit_finished", unit_key="control-0", sent_count=1, errors=["private-case-value"])
        self.assertEqual(w.control, baseline.CONTROL_EXPECTED)
        cases = [
            ("no_reply_to_revoked_request", ("NO_REPLY", "NO_REPLY_OR_CLOSED")),
            ("exception:RawException:private-case-value", ("EXECUTION_EXCEPTION", "NOT_OBSERVED")),
            ("private-case-value", ("UNCLASSIFIED", "NOT_OBSERVED")),
        ]
        for tag, expected in cases:
            with self.subTest(case=expected[0]):
                w.emit("unit_finished", unit_key=key, sent_count=1, errors=[tag])
                report = baseline.receipt(w, units, False)
                self.assertEqual(report["control1_detail"], {"name": baseline.CONTROL_IDS[1],
                                                            **dict(zip(baseline.CONTROL_FIELDS, expected))})
                self.assertNotIn("private-case-value", json.dumps(report))
                stock = next(row for row in w.stock_rows() if row.get("unit_key") == key)
                self.assertEqual(stock, {"event": "unit_finished", "unit_key": key, "accepted": False,
                                        "rejected": False, "sent_count": True, "errors": True})
        for bad in ({"name": baseline.CONTROL_IDS[0]},
                    {"class": "NO_ERROR", "reply": "EXPECTED_REFUSAL"},
                    {"class": "private-case-value"},
                    {"raw": "private-case-value"}):
            with self.assertRaises(ValueError):
                baseline.validate(report | {"control1_detail": report["control1_detail"] | bad})

    def test_requires_original_running_pg_without_restarts(self):
        import baseline_v53 as baseline
        owner = "pg30v53-act-" + "a" * 16
        cid = "a" * 64
        state = {"Running": True, "Status": "running", "StartedAt": "same"}
        old = {"Id": cid, "State": state, "RestartCount": 0}
        pg = {"container_id": cid, "system_identifier": "123"}
        cfg = SimpleNamespace(pg_container_id=cid, pg_host="127.0.0.1", pg_port=23450, pg_owner=owner)
        sql = SimpleNamespace(system_identity=lambda: "123")
        for new, ok in ((old, True), (old | {"State": state | {"StartedAt": "changed"}}, False),
                        (old | {"RestartCount": 1}, False), (old | {"Id": "b" * 64}, False),
                        (old | {"State": state | {"Running": False}}, False)):
            ctrl = SimpleNamespace(docker_inspect=lambda _cid: new, pg_container_identity=lambda *_a: None)
            if ok:
                baseline.verify_unchanged(ctrl, cfg, sql, pg, old)
            else:
                with self.assertRaises(ValueError):
                    baseline.verify_unchanged(ctrl, cfg, sql, pg, old)

    def test_baseline_exec_calls_only_stock_probe_primitives(self):
        import asyncio
        import baseline_v53 as baseline

        activity = []

        class FakeClient:
            def __init__(self, role, *_args, **_kwargs):
                self.role = role

            async def connect(self):
                activity.append(("connect", self.role))

            def raw_record(self, *_args, **_kwargs):
                raise AssertionError("the diagnostic must not record raw frames")

            def mark(self):
                return 0

            async def send(self, _frame):
                self.raw_record("test-no-raw")

            async def wait_for(self, accept, **_kwargs):
                frame = dict(raw="pong")
                return frame if accept(frame) else None

            async def close(self):
                activity.append(("close", self.role))

        class FakeContext:
            def __init__(self, cfg, plan, ledger, clients, t_stop):
                self.ledger = ledger
                self.t_stop = t_stop

            async def sleep_until(self, when):
                # The fake clock is deterministic: unit tasks yield a few turns,
                # while the main window waits until every scheduled unit emitted.
                for _ in range(3 if when < self.t_stop else 1000):
                    if when >= self.t_stop and len(self.ledger.finished) >= len(self.ledger.keys):
                        break
                    await asyncio.sleep(0)

        async def preheat(client, frame, _msg_id, timeout):
            self.assertEqual((frame["action"], timeout), ("journal_c2c_lease", 8.0))
            activity.append(("preheat", client.role))
            return {"type": "C2C_SERVER_ACK"}, 0

        async def exec_unit(ctx, unit):
            activity.append(("exec_unit", unit["family"]))
            ctx.ledger.emit("unit_started", unit_key=unit["unit_key"])
            ctx.ledger.emit("unit_finished", unit_key=unit["unit_key"], sent_count=1,
                            accepted=unit["family"] != "control", rejected=unit["family"] == "control")

        async def quiet(*_args):
            pass

        ctrl = SimpleNamespace(WSClient=FakeClient, RunCtx=FakeContext, req_reply=preheat,
                               BODY_UID={r: i for i, r in enumerate(baseline.ROLES)},
                               sha_short=lambda *_a, **_k: "id", exec_unit=exec_unit,
                               heartbeat_loop=quiet, lease_probe_task=quiet,
                               decode_token_claims=lambda _token: {"exp": 4102444800},
                               baseline_failure=lambda _plan, rows, ok: None if ok and len(rows) == 22 else "bad")
        cfg = SimpleNamespace(ws_url="ws://127.0.0.1:42100/api/v1/ws", reply_timeout_s=8.0)
        tokens = {r: {"uid": i, "did": r, "token": "fake"}
                  for i, r in enumerate((*baseline.ROLES, "bob2"))}
        plan = self.plan(baseline)
        units = baseline.baseline_units(plan)
        witness = baseline.Witness(units)
        got = asyncio.run(baseline.baseline(ctrl, cfg, plan, tokens, b"fake", Path("/unused"), units,
                                            witness, lambda: activity.append(("check_pg", None))))
        self.assertIs(got, True)
        self.assertEqual([r for name, r in activity if name == "connect"], list(baseline.ROLES))
        self.assertEqual([r for name, r in activity if name == "preheat"], list(baseline.PEERS))
        self.assertEqual(sum(name == "exec_unit" for name, _ in activity), 18)
        self.assertEqual(sum(name == "check_pg" for name, _ in activity), 1)
        self.assertEqual(sum(name == "close" for name, _ in activity), 4)
        self.assertEqual(baseline.receipt(witness, units, got)["outcome"], "BASELINE_MET")

class BaselineFixtureMembership(unittest.TestCase):
    def test_one_self_leave_only_after_exact_initial_membership(self):
        import baseline_fixture_v53 as fixture

        a = "900101,900102,900103,900104"
        b = "900101,900102,900103"
        reads = iter([f"7|{a}|{a}\n", f"7|{a}|{b}\n"])
        initial = dict.fromkeys(fixture.USERS, ("active", 1))
        final = initial | {fixture.REMOVED: ("revoked", 2)}
        journal = iter([initial, final])
        calls = []

        def sql(statement):
            self.assertTrue(statement.strip().startswith("BEGIN READ ONLY"))
            return next(reads)

        def read(epoch):
            self.assertEqual(epoch, 7)
            return next(journal)

        published = []
        receipt = fixture.prepare(sql, read, lambda: calls.append("ordinary self-leave"), published.append)
        self.assertEqual(calls, ["ordinary self-leave"])
        self.assertEqual(published, [receipt])
        self.assertEqual(receipt, {"stage": "COMPLETE", "class": "READY",
                                   "before": {"pg": True, "journal": True},
                                   "after": {"cutover": True, "pg": True, "journal": True}})

    def test_live_admission_binds_before_preparation_and_after_receipt(self):
        import baseline_fixture_v53 as fixture

        a = "900101,900102,900103,900104"
        b = "900101,900102,900103"
        initial = dict.fromkeys(fixture.USERS, ("active", 1))
        final = initial | {fixture.REMOVED: ("revoked", 2)}
        for bound, expected_trace in (
            ((True, True), ["bind", "leave", "READY", "bind"]),
            ((False,), ["bind"]),
            ((True, False), ["bind", "leave", "READY", "bind"]),
        ):
            with self.subTest(bound=bound):
                state = iter(bound)
                reads = iter([f"7|{a}|{a}\n", f"7|{a}|{b}\n"])
                journal = iter([initial, final])
                trace = []

                def bind():
                    trace.append("bind")
                    return {"binding_unchanged": next(state)}

                def admit():
                    live.admit_owned_membership(
                        bind, {"binding_unchanged": True}, lambda _: next(reads),
                        lambda _: next(journal), lambda: trace.append("leave"),
                        lambda report: trace.append(report["class"]),
                    )

                if all(bound):
                    admit()
                else:
                    with self.assertRaises(ValueError):
                        admit()
                self.assertEqual(trace, expected_trace)

    def test_refuses_conflicting_initial_or_projected_membership(self):
        import baseline_fixture_v53 as fixture

        a = "900101,900102,900103,900104"
        b = "900101,900102,900103"
        initial = dict.fromkeys(fixture.USERS, ("active", 1))
        revoked = initial | {fixture.REMOVED: ("revoked", 2)}
        cases = [([f"7|{a}|{b}\n"], [initial], 0, "BEFORE_PG"),
                 ([f"7|{a}|{a}\n"], [revoked], 0, "BEFORE_JOURNAL"),
                 ([f"7|{a}|{a}\n", f"8|{a}|{b}\n"], [initial], 1, "AFTER_PG"),
                 ([f"7|{a}|{a}\n", f"7|{b}|{b}\n"], [initial], 1, "AFTER_PG"),
                 ([f"7|{a}|{a}\n", f"7|{a}|{b}\n"], [initial, initial], 1, "AFTER_JOURNAL")]
        for rows, journal, expected_calls, phase in cases:
            with self.subTest(phase=phase):
                sql_rows, journal_rows = iter(rows), iter(journal)
                calls, published = [], []
                with self.assertRaises(ValueError):
                    fixture.prepare(lambda _: next(sql_rows), lambda _: next(journal_rows),
                                    lambda: calls.append(True), published.append)
                self.assertEqual(len(calls), expected_calls)
                self.assertEqual(len(published), 1)
                self.assertEqual((published[0]["stage"], published[0]["class"]),
                                 (phase, "SHAPE_MISMATCH"))

    def test_transport_unavailable_is_not_refused_and_never_exports_exception_text(self):
        import baseline_fixture_v53 as fixture

        a = "900101,900102,900103,900104"
        initial = dict.fromkeys(fixture.USERS, ("active", 1))
        reports = []

        def unexpected_unavailable():
            raise RuntimeError("sensitive source text")

        with self.assertRaises(RuntimeError):
            fixture.prepare(lambda _: f"7|{a}|{a}\n", lambda _: initial,
                            unexpected_unavailable, reports.append)
        self.assertEqual(reports, [{"stage": "SELF_LEAVE", "class": "UNAVAILABLE",
                                   "before": {"pg": True, "journal": True},
                                   "after": {"cutover": False, "pg": False, "journal": False}}])
        self.assertNotIn("sensitive source text", json.dumps(reports[0]))

    def test_projection_timeout_has_distinct_finite_receipt(self):
        from unittest.mock import patch
        import baseline_fixture_v53 as fixture

        a = "900101,900102,900103,900104"
        reports = []
        initial = dict.fromkeys(fixture.USERS, ("active", 1))
        with patch.object(fixture.time, "monotonic", side_effect=(0, 21)):
            with self.assertRaises(fixture.FixtureRefused):
                fixture.prepare(lambda _: f"7|{a}|{a}\n", lambda _: initial, lambda: None, reports.append)
        self.assertEqual(reports, [{"stage": "AFTER_PG", "class": "PROJECTION_TIMEOUT",
                                   "before": {"pg": True, "journal": True},
                                   "after": {"cutover": True, "pg": False, "journal": False}}])

    def test_receipt_rejects_non_booleans_unknown_labels_and_false_ready(self):
        import baseline_fixture_v53 as fixture

        valid = {"stage": "AFTER_PG", "class": "SHAPE_MISMATCH",
                 "before": {"pg": True, "journal": True},
                 "after": {"cutover": False, "pg": False, "journal": False}}
        self.assertIs(fixture.validate_receipt(valid), valid)
        for change in ({"stage": "private"}, {"class": "READY"}, {"raw": "ignored"},
                       {"after": {"cutover": 0, "pg": False, "journal": False}},
                       {"after": {"cutover": False, "pg": True, "journal": False}},
                       {"class": "PROJECTION_TIMEOUT"}):
            with self.assertRaises(ValueError):
                fixture.validate_receipt(valid | change)

    def test_self_leave_makes_only_one_own_membership_request_with_synthetic_transport(self):
        import baseline_fixture_v53 as fixture

        actions = []

        class DummyClient:
            def __init__(self, *_args, **_kwargs):
                pass

            async def connect(self):
                actions.append("connect")

            def mark(self):
                return 0

            async def send(self, frame):
                if frame != "ping":
                    raise AssertionError("only ordinary session readiness traffic is allowed here")

            async def wait_for(self, accept, **_kwargs):
                return {"raw": "pong"} if accept({"raw": "pong"}) else None

            async def close(self):
                actions.append("close")

        def http(base, method, path, _token, did, body, *, signing_key):
            self.assertEqual((method, did, body["member_uids"]), ("POST", "88014", [fixture.REMOVED]))
            actions.append("one authorized self-leave")
            return 200, {"code": 0}, None

        ctrl = SimpleNamespace(safe_endpoints=lambda _: None, WSClient=DummyClient, http_json=http)
        cfg = SimpleNamespace(http_base="http://127.0.0.1:25200", ws_url="ws://127.0.0.1:25200/api/v1/ws")
        fixture.self_leave(ctrl, cfg, {"uid": fixture.REMOVED, "did": "88014", "token": "local-fake"},
                           b"local-fake", Path("/unused"))
        self.assertEqual(actions, ["connect", "one authorized self-leave", "close"])
        with self.assertRaises(ValueError):
            fixture.self_leave(ctrl, cfg, {"uid": fixture.USERS[0], "did": "88014", "token": "local-fake"},
                               b"local-fake", Path("/unused"))
        self.assertEqual(len(actions), 3)

if __name__ == "__main__":
    unittest.main()
