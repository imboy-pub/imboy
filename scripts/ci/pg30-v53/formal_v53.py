#!/usr/bin/env python3
"""Formal PG30 admission lane: reviewed negative controls then the fixed 1800s window.

Only the dedicated reviewed branch may run this lane. The window itself is the
stock controller's long_default profile with the reviewed RTC sidecar; nothing
here relaxes controller assertions or re-implements its verdict. Like the short
lane, this module only orchestrates, observes bounded evidence and refuses on
any missing proof.
"""
import json
import re
import subprocess
import time
from pathlib import Path

import prepare_v53 as prep

FORMAL_REF = "refs/heads/ci/pg30-latest-main-x64-formal"
PROFILE = "long_default"
OUTAGE_S = 1800
PROJECTION_BUDGET_S = 600.0
BLUEGREEN_STAGE = "PG30_SAME_PACKAGE_BLUEGREEN"
DIAGNOSTIC_STAGE = "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC"  # same source as bluegreen_v53.DIAGNOSTIC_STAGE
MACHINE_VERSION = 62          # same source as live_v53.MACHINE_VERSION; never imported here (cycle guard)
CATCHUP_BUDGET_S = 600.0      # same value as PROJECTION_BUDGET_S; own name for a distinct semantic
FORM_SUFFIX = "-formal1800"
RUN_ID_RE = re.compile(r"[A-Za-z0-9._-]{1,160}")
HEX40 = re.compile(r"[0-9a-f]{40}")
CLI_BUDGET_S = 3300
ARMED_BUDGET_S = 70
SIDECAR_REAP_S = 60
RTC_TOKENS = "rtc-session.private.json"
FORMAL_OUTPUT = "formal-proof.private.json"
FORMAL_FAILURE = "formal-failure.private.json"
NEG_SCRIPT = "test/acceptance/delivery/pg30v52/run_negative_controls.sh"
RTC_SEED = "test/acceptance/delivery/pg30v52/rtc_fixture_seed.sql"
SIDECAR_SCRIPT = "test/acceptance/delivery/pg30v52/pg30v52_rtc_sidecar.py"
MINT_SCRIPT = "test/acceptance/delivery/pg30acc/mint_token.escript"
RTC_ROLES = {"rtc_a": (900201, "88111"), "rtc_b": (900202, "88112")}
FAILURE_PHASES = frozenset({"bluegreen_gate", "negative_controls", "rtc_fixture_seed", "rtc_tokens",
                            "sidecar_arm", "controller_launch", "controller_result", "sidecar_result",
                            "receipt"})


def authorize(requested, env):
    chosen = env.get("GITHUB_REF") == FORMAL_REF
    prep.require(requested == chosen, "formal mode must match its dedicated review branch")
    if requested:
        prep.require(env.get("GITHUB_EVENT_NAME") == "push" and env.get("GITHUB_RUN_ATTEMPT") == "1",
                     "formal window allows only the first job of an explicit reviewed branch push")


def bounded_seconds(value, maximum=CLI_BUDGET_S):
    return round(value, 3) if type(value) in (int, float) and 0 <= value <= maximum else None


def validate_controller_receipt(doc, candidate, outage_s=OUTAGE_S):
    # Only fixed scalar projections of the stock controller receipt enter evidence.
    planned = doc.get("planned_total") if isinstance(doc, dict) else None
    sent = doc.get("actual_sent_total") if isinstance(doc, dict) else None
    prep.require(isinstance(doc, dict) and doc.get("verdict") == "PASS" and
                 doc.get("violations") == [] and type(planned) is int and planned > 0 and
                 type(sent) is int and sent > 0 and doc.get("reconcile_ok") is True and
                 doc.get("lease_check_1800s_continuity") == "VERIFIED" and
                 doc.get("pre_recovery_missing") == 0, "controller refused the formal verdict")
    outage = doc.get("outage")
    prep.require(isinstance(outage, dict) and
                 bounded_seconds(outage.get("confirmed_unavailability_s"), 2 * outage_s) is not None and
                 outage["confirmed_unavailability_s"] >= outage_s and
                 bounded_seconds(outage.get("outage_measured_seconds"), 2 * outage_s) is not None and
                 outage["outage_measured_seconds"] >= outage_s,
                 "confirmed outage window is below the formal minimum")
    wall = doc.get("projection_catchup_wall_s")
    prep.require(bounded_seconds(wall, 2 * PROJECTION_BUDGET_S) is not None and
                 wall <= PROJECTION_BUDGET_S, "projection catch-up exceeded the formal budget")
    seen = doc.get("candidate")
    prep.require(isinstance(seen, dict) and seen.get("tar_sha256") == candidate["archive_sha256"] and
                 seen.get("beam_sha256") == candidate["archive_beam_sha256"],
                 "formal window ran against a different candidate")
    return {"stage": "PG30_FORMAL_LONG_WINDOW", "profile": PROFILE,
            "outage_planned_seconds": outage_s,
            "outage_confirmed_seconds": round(outage["confirmed_unavailability_s"], 3),
            "outage_measured_seconds": round(outage["outage_measured_seconds"], 3),
            "projection_catchup_wall_s": round(wall, 3),
            "planned_total": doc["planned_total"], "actual_sent_total": doc["actual_sent_total"],
            "lease_check_1800s_continuity": "VERIFIED",
            "candidate": {"tar_sha256": seen["tar_sha256"]},
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
            "negative_controls": "NOT_RUN", "rtc_sidecar": "NOT_RUN",
            "a2_a3_a4": "NOT_ATTESTED", "blue_green_rollback": "NOT_RUN"}


def _digest_map(value):
    return (isinstance(value, dict) and bool(value) and
            all(type(name) is str and type(digest) is str and prep.HEX64.fullmatch(digest)
                for name, digest in value.items()))


def _validate_dual_artifacts(artifacts):
    prep.require(isinstance(artifacts, dict) and set(artifacts) == {"blue", "green"},
                 "formal blue-green requires two explicitly bound app artifacts (blue and green)")
    heads, trees, tars, beams = {}, {}, {}, {}
    for slot in ("blue", "green"):
        art = artifacts[slot]
        prep.require(isinstance(art, dict) and art.get("single_side_effect_owner") is True and
                     art.get("app_journal_data_dir_open") is False,
                     f"formal blue-green {slot} artifact must own its side effects without opening the Journal data dir")
        head, tree = art.get("backend_head"), art.get("backend_tree")
        if head is not None or tree is not None:
            prep.require(type(head) is str and bool(HEX40.fullmatch(head)) and
                         type(tree) is str and bool(HEX40.fullmatch(tree)),
                         f"formal blue-green {slot} artifact backend head/tree is not bounded")
            heads[slot], trees[slot] = head, tree
        tar = art.get("release_tar_sha256", art.get("tar_sha256"))
        beam = art.get("release_beam_sha256", art.get("beam_sha256"))
        if tar is not None or beam is not None:
            prep.require(type(tar) is str and bool(prep.HEX64.fullmatch(tar)) and _digest_map(beam),
                         f"formal blue-green {slot} artifact release tar/beam digests are not bounded")
            tars[slot], beams[slot] = tar, beam
    distinct_source = len(heads) == 2 and (heads["blue"] != heads["green"] or trees["blue"] != trees["green"])
    distinct_release = len(tars) == 2 and (tars["blue"] != tars["green"] or beams["blue"] != beams["green"])
    prep.require(distinct_source or distinct_release,
                 "formal blue-green artifacts must bind two distinct app versions to their slots")


def _validate_switch_drain(switch):
    drain = switch.get("drain")
    if isinstance(drain, dict):
        prep.require(len(drain) >= 2 and all(value is True for value in drain.values()),
                     "formal blue-green drain observations are not all attested")
        return
    keys = [key for key in switch if "drain" in key]
    prep.require(len(keys) >= 2 and all(switch[key] is True for key in keys),
                 "formal blue-green drain observations are not all attested")


def validate_bluegreen(doc, candidate, pg):
    # Admission gate of this lane: only genuine dual-slot blue-green evidence
    # binds this backend tree, candidate archive (tar + beam set), PG instance,
    # loaded/effective Journal machine version and A2/A3/A4 attestations. A
    # sequential-restart diagnostic can never satisfy this gate and fails
    # closed before anything is allowed to run.
    prep.require(isinstance(doc, dict), "bluegreen evidence is missing or not a mapping")
    prep.require(isinstance(candidate, dict) and type(candidate.get("archive_sha256")) is str and
                 candidate["archive_sha256"], "candidate does not carry an archive digest")
    prep.require(isinstance(pg, dict) and isinstance(pg.get("container_id"), str) and
                 pg["container_id"] and "system_identifier" in pg,
                 "PG instance binding is missing the container or system identifier")
    prep.require(not (doc.get("diagnostic_only") is True or
                      doc.get("same_package_sequential_restart") is True or
                      doc.get("stage") == DIAGNOSTIC_STAGE or
                      doc.get("verdict") == "DIAGNOSTIC_ONLY" or
                      doc.get("dual_artifact_blue_green") is False or
                      doc.get("independent_journal") is False or
                      doc.get("a2_a3_a4") == "NOT_ATTESTED"),
                 "sequential restart diagnostic cannot attest formal blue-green")
    prep.require(doc.get("diagnostic_only") is False and
                 doc.get("same_package_sequential_restart") is False and
                 doc.get("dual_artifact_blue_green") is True and
                 doc.get("independent_journal") is True and
                 doc.get("nginx_cutover") is True and
                 doc.get("drain_observed") is True and
                 doc.get("single_side_effect_owner") is True,
                 "formal blue-green requires dual-artifact, independent-journal, nginx-cutover, "
                 "single-side-effect-owner and drain evidence")
    prep.require(doc.get("stage") == BLUEGREEN_STAGE and doc.get("verdict") == "PASS",
                 "bluegreen evidence is not a PASS verdict for this stage")
    prep.require(doc.get("backend_head") == prep.BACKEND and doc.get("backend_tree") == prep.TREE and
                 doc.get("journal_head") == prep.JOURNAL,
                 "bluegreen evidence is stale against this backend or journal")
    seen = doc.get("candidate")
    prep.require(isinstance(seen, dict) and type(seen.get("tar_sha256")) is str and seen["tar_sha256"],
                 "bluegreen evidence does not bind a candidate archive")
    beams = seen.get("beam_sha256")
    if isinstance(candidate.get("archive_beam_sha256"), dict) and candidate["archive_beam_sha256"]:
        prep.require(seen["tar_sha256"] == candidate["archive_sha256"] and
                     beams == candidate["archive_beam_sha256"],
                     "formal lane refuses to run against a different candidate package")
    else:
        # Defensive: without the reviewed beam set, demand a non-empty map of
        # full 64-hex digests and still bind the archive digest exactly.
        prep.require(isinstance(beams, dict) and beams and
                     all(type(digest) is str and prep.HEX64.fullmatch(digest)
                         for digest in beams.values()) and
                     seen["tar_sha256"] == candidate["archive_sha256"],
                     "bluegreen evidence carries a malformed or mismatched candidate package")
    prep.require(doc.get("pg_container_id") == pg["container_id"] and
                 str(doc.get("pg_system_identifier")) == str(pg["system_identifier"]),
                 "bluegreen evidence was collected against a different PG instance")
    prep.require(type(doc.get("journal_loaded_machine_version")) is int and
                 doc["journal_loaded_machine_version"] == MACHINE_VERSION,
                 f"journal loaded machine version is not {MACHINE_VERSION}")
    prep.require(type(doc.get("journal_effective_machine_version")) is int and
                 doc["journal_effective_machine_version"] == MACHINE_VERSION,
                 f"journal effective machine version is not {MACHINE_VERSION}")
    switch = doc.get("switch")
    prep.require(isinstance(switch, dict) and
                 type(switch.get("blue_identity")) is str and switch["blue_identity"] and
                 type(switch.get("green_identity")) is str and switch["green_identity"] and
                 switch["green_identity"] != switch["blue_identity"] and
                 type(switch.get("node")) is str and switch["node"] and
                 switch.get("green_readyz") is True and switch.get("green_binding") is True and
                 switch.get("switchback_readyz") is True and
                 switch.get("pg_postmaster_unchanged") is True,
                 "bluegreen switch did not prove both identities, the shared node, the bind-back "
                 "and the unchanged PG postmaster")
    prep.require(type(switch.get("rounds")) is int and switch["rounds"] >= 2,
                 "formal blue-green requires two rounds of cutover and switchback")
    _validate_switch_drain(switch)
    _validate_dual_artifacts(doc.get("artifacts"))
    a2 = doc.get("a2_send")
    prep.require(isinstance(a2, dict) and a2.get("ok") is True and
                 type(a2.get("message_id")) is str and a2["message_id"],
                 "A2 send was not attested with a message id")
    a3 = doc.get("a3_idempotent")
    prep.require(isinstance(a3, dict) and a3.get("ok") is True and
                 type(a3.get("attempts")) is int and a3["attempts"] >= 2 and
                 type(a3.get("stored")) is int and a3["stored"] == 1,
                 "A3 idempotent redelivery was not attested as exactly one stored row")
    a4 = doc.get("a4_ack_projection")
    prep.require(isinstance(a4, dict) and a4.get("ack_ok") is True and a4.get("projection_ok") is True and
                 bounded_seconds(a4.get("catchup_wall_s"), CATCHUP_BUDGET_S) is not None,
                 "A4 ack projection is unattested or exceeded the catch-up budget")
    pin = doc.get("journal_pin")
    prep.require(isinstance(pin, dict) and pin.get("upgraded") is False and
                 pin.get("rolled_back") is False and pin.get("server_id_unchanged") is True,
                 "journal pin moved during the bluegreen switch")
    return {"stage": BLUEGREEN_STAGE, "verdict": "PASS",
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
            "candidate": {"tar_sha256": candidate["archive_sha256"]},
            "pg_container_id": pg["container_id"],
            "pg_system_identifier": str(pg["system_identifier"]),
            "journal_effective_machine_version": MACHINE_VERSION,
            "a2_a3_a4": "PASS", "blue_green_rollback": "PASS"}


def validate_sidecar_receipt(doc, run_id):
    prep.require(isinstance(doc, dict) and doc.get("verdict") == "PASS" and
                 doc.get("run_id") == run_id and doc.get("profile") == PROFILE,
                 "sidecar refused its formal observation")
    return {"verdict": "PASS", "profile": PROFILE}


def validate_negative_summary(doc):
    prep.require(isinstance(doc, dict) and doc.get("all_pass") is True and
                 doc.get("failures") == [] and isinstance(doc.get("cases"), dict) and
                 len(doc["cases"]) == 5 and
                 all(isinstance(case, dict) and case.get("pass") is True
                     for case in doc["cases"].values()),
                 "negative controls did not fail closed in all five reviewed cases")
    return {"all_pass": True, "cases": sorted(doc["cases"])}


def seed_rtc_fixture(repo, seed_sql, pg):
    # The reviewed seed aborts on any mismatch or existing RTC pair; apply it once.
    output = seed_sql(prep.regular(repo / RTC_SEED).read_text(),
                      vars=(("expected_db", prep.PG_DB),
                            ("expected_system_id", pg["system_identifier"])))
    prep.require("ERROR" not in output and "ERROR:" not in output, "RTC fixture seed was refused")
    return True


def rtc_token_file(repo, cfg, root, env, controller):
    mint = repo / MINT_SCRIPT
    output = {}
    for name, (uid, did) in RTC_ROLES.items():
        val = prep.command(["escript", str(mint), cfg.node, prep.private_value(root / "cookie", 48),
                            str(uid), did], "owned RTC token mint", env=env).strip().splitlines()
        prep.require(len(val) == 1 and re.fullmatch(r"[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+", val[0]),
                     "candidate did not mint a single synthetic RTC token")
        claim = controller.decode_token_claims(val[0])
        prep.require(str(claim.get("uid")) == str(uid) and claim.get("did") == did and
                     type(claim.get("ep")) is int and claim["ep"] >= 1 and
                     claim.get("exp", 0) > time.time() + OUTAGE_S + 760,
                     "synthetic RTC token does not bind UID/DID or expires inside the window")
        output[name] = {"uid": uid, "did": did, "token": val[0]}
    prep.write_json(root / RTC_TOKENS, output)
    return root / RTC_TOKENS


def controller_argv(ctrl, cfg, root, pg, candidate, group, run_dir, tokens_path, key_path):
    # Reuse the reviewed short-lane argv builder; swap only the formal profile fields.
    import short_v53 as short
    args = short.cli_args(ctrl, cfg, root, pg, candidate, group, tokens_path, key_path, run_dir)
    prep.require(args[1:6] == ["-B", str(ctrl), "run", "--profile", short.PROFILE], "argv builder drifted")
    idx = args.index("--profile")
    args[idx + 1] = PROFILE
    idx = args.index("--run-id")
    args[idx + 1] = pg["owner"] + FORM_SUFFIX
    args.append("--confirm-long-outage")
    return args


def wait_armed(out_dir, deadline):
    marker = out_dir / "armed.json"
    end = time.monotonic() + deadline
    while time.monotonic() < end:
        try:
            doc = json.loads(prep.regular(marker).read_text())
        except (OSError, ValueError):
            time.sleep(0.5)
            continue
        prep.require(doc.get("profile") == PROFILE and RUN_ID_RE.fullmatch(str(doc.get("run_id", ""))),
                     "armed marker has unexpected fields")
        return doc
    return None


def run_sidecar(python, repo, cfg, pg, candidate, run_dir, out_dir, tokens, key_path, log):
    port = re.sub(r".*:(\d+)/?$", r"\1", cfg.http_base)
    args = [str(python), "-B", str(repo / SIDECAR_SCRIPT),
            "--run-dir", str(run_dir), "--out-dir", str(out_dir),
            "--tokens-file", str(tokens), "--sign-key-file", str(Path(key_path)),
            "--run-id", pg["owner"] + FORM_SUFFIX, "--node", cfg.node,
            "--pg-container-id", pg["container_id"], "--candidate-sha256", candidate["archive_sha256"],
            "--profile", PROFILE, "--port", port]
    return subprocess.Popen(args, stdout=log, stderr=subprocess.STDOUT, cwd=str(repo), close_fds=True)


def stop_sidecar(proc):
    if proc is None:
        return 0
    if proc.poll() is not None:
        return proc.wait()
    proc.terminate()
    try:
        proc.wait(timeout=SIDECAR_REAP_S)
    except subprocess.TimeoutExpired:
        proc.kill()
        proc.wait()
    return proc.returncode


def negative_controls(env, python, repo, cfg, pg, root, tokens_path, key_path):
    # The reviewed stock script owns every case assertion and the summary verdict.
    ev = root / "negative.private"
    extra = []
    for key, value in (("--cookie-file", cfg.cookie_file), ("--epmd-port", str(cfg.epmd_port)),
                       ("--pg-port", str(pg["port"])), ("--pg-user", "imboy"), ("--pg-db", prep.PG_DB),
                       ("--pg-password-file", cfg.pg_password_file), ("--pg-owner", pg["owner"]),
                       ("--tokens-file", str(root / tokens_path)), ("--sign-key-file", str(root / key_path)),
                       ("--http-base", cfg.http_base), ("--ws-url", cfg.ws_url)):
        extra += [key, str(value)]
    script_env = dict(env, PY=str(python), EV_DIR=str(ev), PG30V52_CONTAINER=cfg.pg_container,
                      PG30V52_CONTAINER_ID=pg["container_id"], PG30V52_NODE=cfg.node)
    prep.command(["bash", str(repo / NEG_SCRIPT), *extra], "reviewed negative controls",
                 env=script_env, timeout=1500)
    return validate_negative_summary(json.loads(prep.regular(ev / "summary.json").read_text()))


def controller_window(controller, cfg, root, env, pg, candidate, seen, group, repo, python,
                      run_dir, out_dir, log_dir, tokens_path, key_path, rtc_tokens, bind):
    # One sidecar, one controller, one immutable fixture: the reviewed handoff.
    sidecar = None
    key_file = Path(root) / key_path
    with (log_dir / "sidecar.private.log").open("wb") as slog:
        try:
            sidecar = run_sidecar(python, repo, cfg, pg, candidate, run_dir, out_dir,
                                  rtc_tokens, key_file, slog)
            armed = wait_armed(out_dir, ARMED_BUDGET_S)
            prep.require(armed is not None and armed.get("run_id") == pg["owner"] + FORM_SUFFIX,
                         "sidecar never armed the formal handoff")
            args = controller_argv(controller, cfg, root, pg, candidate, group,
                                   run_dir, tokens_path, key_path)
            run = subprocess.run(args, cwd=str(repo), env=env, capture_output=True,
                                 text=True, timeout=CLI_BUDGET_S, check=False)
            prep.require(run.returncode == 0, f"controller exited {run.returncode}")
            receipt = json.loads(prep.regular(run_dir / "receipt.json").read_text())
            proof = validate_controller_receipt(receipt, candidate)
            sidecar_rc = stop_sidecar(sidecar)
            sidecar = None
            prep.require(sidecar_rc == 0, f"sidecar exited {sidecar_rc}")
            validate_sidecar_receipt(json.loads(prep.regular(out_dir / "receipt.json").read_text()),
                                     pg["owner"] + FORM_SUFFIX)
            prep.require(bind() == seen, "candidate binding changed during the formal window")
            return proof
        finally:
            stop_sidecar(sidecar)


def run(controller, cfg, root, env, pg, candidate, seen, group, repo, python, seed_sql,
        tokens_path, key_path, bind, failure_path, *, bluegreen=None):
    state = dict(phase="bluegreen_gate", armed=False, controller_rc=None, sidecar_rc=None)
    try:
        # HOLD gate: without a PASS same-package bluegreen receipt bound to this
        # tree, package and PG instance, nothing runs and no side effect happens.
        prep.require(bluegreen is not None, "formal lane runs only with same-package bluegreen evidence")
        gate = validate_bluegreen(bluegreen, candidate, pg)
        run_dir = root / "formal.private"
        out_dir = root / "rtc-formal.private"
        log_dir = root / "formal-logs.private"
        state["phase"] = "negative_controls"
        log_dir.mkdir(mode=0o700)
        negatives = negative_controls(env, python, repo, cfg, pg, root, tokens_path, key_path)
        state["phase"] = "rtc_fixture_seed"
        seed_rtc_fixture(repo, seed_sql, pg)
        state["phase"] = "rtc_tokens"
        rtc_tokens = rtc_token_file(repo, cfg, root, env, controller)
        state["phase"] = "sidecar_arm"
        prep.require(bind() == seen, "candidate binding changed before the formal window")
        state["phase"] = "controller_launch"
        proof = controller_window(controller, cfg, root, env, pg, candidate, seen, group, repo,
                                  python, run_dir, out_dir, log_dir, tokens_path, key_path,
                                  rtc_tokens, bind)
        proof["negative_controls"] = "PASS" if negatives["all_pass"] else "FAIL"
        proof["rtc_sidecar"] = "PASS"
        proof["a2_a3_a4"] = gate["a2_a3_a4"]
        proof["blue_green_rollback"] = gate["blue_green_rollback"]
        return proof
    except Exception:
        # Bounded observation only. Never emit exception text, raw ledger lines,
        # credentials, or a successful proof for a failed run.
        try:
            prep.write_json(failure_path, {key: state[key] for key in
                                           ("phase", "armed", "controller_rc", "sidecar_rc")})
        except (OSError, ValueError, TypeError):
            pass
        raise
