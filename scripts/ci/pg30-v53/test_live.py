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
        for flags in ((), ("--short", "--confirm-owned-short"), ("--repo", "/tmp/no-such")):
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
                  "short": "NOT_RUN", "formal_pg30": "NOT_RUN", "a2_a3_a4": "NOT_ATTESTED"}
        self.assertEqual(live.validate_public_receipt(io.StringIO(json.dumps(report)), pg, candidate), report)
        for changed in ({"private_token": "never-upload"}, {"formal_pg30": "PASS"}, {"short": "PASS"},
                        {"pg_container_id": "9" * 64}, {"signed_fixture_tokens_minted": 5.0},
                        {"owned_app_pg_matches": False}):
            with self.subTest(changed=changed), self.assertRaises(ValueError):
                live.validate_public_receipt(io.StringIO(json.dumps(report | changed)), pg, candidate)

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
                 "src/lib/imboy_policy_normalize.erl", "src/lib/imboy_login_test_config.erl",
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

    def test_receipt_bounds_fixed_stock_run_and_no_formal_pass(self):
        pg = {"owner": "pg30v53-act-" + "a" * 16}
        candidate = {"tar_sha256": "c" * 64, "beam_sha256": {}}
        plan = {"matrix_id": "fixed", "profile": "short_rehearsal", "outage_seconds": 95,
                "planned_send_total": 112, "planned_digest": "f" * 64}
        receipt = {"run_id": pg["owner"] + short.RUN_SUFFIX, "profile": plan["profile"],
                   "verdict": "PASS", "violations": [], "fault": None, "reconcile_ok": True,
                   "pre_recovery_missing": 0, "lease_check_1800s_continuity": "NOT_RUN", "candidate": candidate,
                   "matrix_id": plan["matrix_id"], "planned_digest": plan["planned_digest"],
                   "actual_sent_total": 112, "planned_total": 112, "pg_ready_to_reconcile_s": 3.0,
                   "outage": {"outage_measured_seconds": 96.0, "confirmed_unavailability_s": 95.4}}
        success = short.public_short(receipt, "d" * 64, plan, pg, candidate)
        self.assertEqual(success["formal_pg30"], "NOT_RUN")
        for bad in ({"actual_sent_total": 111}, {"lease_check_1800s_continuity": "VERIFIED"},
                    {"outage": {"outage_measured_seconds": 120.1, "confirmed_unavailability_s": 95.4}},
                    {"outage": {"outage_measured_seconds": 96.0, "confirmed_unavailability_s": 94.999}}):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                short.public_short(receipt | bad, "d" * 64, plan, pg, candidate)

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



class BaselineDiagnostics(unittest.TestCase):
    def plan(self, baseline):
        return {"profile": "short_rehearsal", "outage_seconds": 95,
                "phase_offsets_s": {"baseline": [-10, 0]}, "preheat_c2c_leases": True,
                "heartbeat_interval_s": 5, "run_id": "synthetic-test",
                "units": [dict(phase="baseline", family=f, unit_key=f"{f}-{i}", planned_offset_s=-8)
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
        self.assertIn(b"not allowed with argument", p.stderr)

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

            async def sleep_until(self, _when):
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
if __name__ == "__main__":
    unittest.main()
