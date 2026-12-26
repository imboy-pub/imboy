"""Strict TLS rendezvous for the reviewed dual-slot short and formal profiles."""
from contextlib import contextmanager
from pathlib import Path
import hashlib
import json
import os
import subprocess
import time
from urllib.parse import urlsplit

import prepare_v53 as prep


def review_pin(controller, cfg, candidate):
    """The reviewed job supplies this digest separately from the packaging step."""
    pin = os.environ.get("PG30_T6_REVIEWED_SHA256", "")
    prep.require(prep.HEX64.fullmatch(pin) and pin == cfg.rtc_release_manifest_sha256,
                 "missing or mismatched independent T6 digest")
    reviewed = controller.rtc_read_object(cfg.rtc_release_manifest, digest=pin)
    prep.require(reviewed == candidate, "reviewed T6 candidate changed")
    return pin


def tls_args(cfg):
    return ["--rtc-release-manifest", str(cfg.rtc_release_manifest),
            "--rtc-release-manifest-sha256", cfg.rtc_release_manifest_sha256,
            "--loopback-tls-ca", str(cfg.loopback_tls_ca),
            "--loopback-tls-ca-sha256", cfg.loopback_tls_ca_sha256]


def observer_dir(run_dir):
    if run_dir.parent.name == "negative.private":
        from formal_v53 import NEGATIVES
        prep.require(run_dir.name in NEGATIVES, "unrecognized RTC control directory")
    else:
        prep.require(run_dir.name in ("short.private", "formal.private"), "unrecognized RTC run directory")
    return run_dir.with_name("rtc-" + run_dir.name)


def core_args(cfg, run_dir):
    return ["--rtc-production-sidecar", str(observer_dir(run_dir)), *tls_args(cfg)]


def binding(controller, argv, candidate):
    actual = controller.make_cfg(controller.build_parser().parse_args(argv[3:]))
    tls = controller.safe_endpoints(actual)
    prep.require(tls is not None and actual.rtc_production_sidecar == observer_dir(Path(actual.run_dir)),
                 "strict RTC rendezvous required")
    reviewed = controller.rtc_read_object(actual.rtc_release_manifest, digest=actual.rtc_release_manifest_sha256)
    prep.require(reviewed == candidate, "RTC manifest does not match formal candidate")
    expected = controller.rtc_release_binding(
        actual.rtc_release_manifest, actual.rtc_release_manifest_sha256, actual.candidate_sha256,
        actual.run_id, actual.profile, actual.node, actual.http_base, actual.ws_url, actual.pg_owner,
        actual.pg_container_id, fixture_tls=tls, fault=actual.fault)
    prep.require("pair_identity" in expected, "missing paired RTC identity")
    return actual, expected, tls


def observer_args(python, script, actual, tokens):
    args = [str(python), "-B", str(script), "--run-dir", str(actual.run_dir),
            "--out-dir", str(actual.rtc_production_sidecar), "--tokens-file", str(tokens),
            "--sign-key-file", str(actual.sign_key_file), "--run-id", actual.run_id,
            "--node", actual.node, "--pg-container-id", actual.pg_container_id,
            "--candidate-sha256", actual.candidate_sha256, "--profile", actual.profile,
            "--port", str(urlsplit(actual.http_base).port), "--pg-owner", actual.pg_owner, *tls_args(actual)]
    return args + (["--fault", actual.fault] if actual.fault else [])


def wait_pending(controller, proc, actual, expected, budget=60):
    # The core must bind the target before the observer can arm.
    deadline = time.monotonic() + budget
    while time.monotonic() < deadline:
        prep.require(proc.poll() is None, "RTC exited before handoff")
        try:
            return controller.rtc_read_pending(actual.rtc_production_sidecar, Path(actual.run_dir), expected)
        except FileNotFoundError:
            time.sleep(.1)
    raise ValueError("RTC did not publish a fresh waiting marker")


def verify_receipt(controller, actual, expected, pending):
    path = actual.rtc_production_sidecar / "receipt.json"
    receipt = controller.rtc_read_object(path, private=True)
    fields = ("profile", "run_id", "node", "container_id", "pg_owner", "tls_transport", "pair_identity")
    verdict = "NEGATIVE_OBSERVED" if actual.profile == "negative_control" else "PASS"
    prep.require(receipt.get("verdict") == verdict and receipt.get("fault") == actual.fault
                 and receipt.get("scope") == "rtc_signaling_only"
                 and all(receipt.get(key) == expected[key] for key in fields)
                 and receipt.get("candidate_sha256") == expected["candidate"]["tar_sha256"]
                 and receipt.get("release_source_head") == expected["source_head"]
                 and receipt.get("release_manifest_sha256") == expected["manifest_sha256"],
                 "RTC receipt does not match the exact handoff")
    events = controller.read_ledger(prep.regular(Path(actual.run_dir) / "ledger.jsonl"))
    targets = [event for event in events if event["event"] == "pg_target_bound"]
    prep.require(len(targets) == 1 and targets[0].get("rtc_binding") == pending
                 and targets[0].get("live_pair_identity") == expected["pair_identity"]
                 and targets[0].get("live_source_head") == expected["source_head"],
                 "RTC ledger belongs to another handoff")
    armed = controller.rtc_read_object(actual.rtc_production_sidecar / controller.RTC_PROD_ARMED, private=True)
    target = targets[0]
    controller.rtc_check_armed(armed, pending, target["seq"], target["ts_mono"], armed["ts_mono"])
    schedules = [e for e in events if e["event"] == "schedule_started"]
    if actual.fault == "omit-sender:alice":
        prep.require(not schedules, "omitted sender unexpectedly scheduled")
        schedules = [e for e in events if e["event"] == "role_skipped_fault"]
    prep.require(len(schedules) == 1 and target["seq"] < schedules[0]["seq"]
                 and pending["waiting_mono"] <= target["ts_mono"] + .001
                 and armed["ts_mono"] <= schedules[0]["ts_mono"] + .001,
                 "RTC was not armed before scheduling")
    return prep.digest(path)


@contextmanager
def observe(controller, argv, candidate, python, script, tokens, log):
    actual, expected, _ = binding(controller, argv, candidate)
    out = actual.rtc_production_sidecar
    prep.require(not out.exists() and not out.is_symlink(), "RTC evidence already exists")
    args = observer_args(python, script, actual, tokens)
    proc = subprocess.Popen(args, stdout=log, stderr=subprocess.STDOUT, close_fds=True)
    try:
        pending = wait_pending(controller, proc, actual, expected)
        proof = {}
        yield proof
        prep.require(proc.wait(timeout=60) == 0, "RTC observer failed after core completion")
        proof["receipt_sha256"] = verify_receipt(controller, actual, expected, pending)
    finally:
        if proc.poll() is None:
            proc.terminate()
            try:
                proc.wait(timeout=10)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait()


def slot_marker(dual, otp, cfg, cookie, node, binding):
    body = (f"N = '{node}', "
            "Root = rpc:call(N, code, root_dir, [], 5000), "
            'File = filename:join([Root, "etc", "wip398.json"]), '
            "{ok, Info} = rpc:call(N, file, read_link_info, [File], 5000), "
            "regular = element(3, Info), "
            "{ok, Bytes} = rpc:call(N, file, read_file, [File], 5000), "
            'io:format("~s~n", [binary:encode_hex(crypto:hash(sha256, Bytes), lowercase)])')
    marker = (json.dumps(binding, indent=2, sort_keys=True) + "\n").encode()
    prep.require(dual.remote_eval(otp, cfg.epmd_port, cookie, node, body).strip()
                 == hashlib.sha256(marker).hexdigest(), "running WIP marker changed")

def negative_argv(controller, rehearsal, candidate, root, owner):
    from formal_v53 import NEGATIVES
    prep.require(controller.RTC_NEGATIVES == {name: case[0] for name, case in NEGATIVES.items()},
                 "negative contract differs from stock")
    cases = {}
    for name, fault in controller.RTC_NEGATIVES.items():
        run = root / "negative.private" / name
        args = list(rehearsal)
        for flag, value in (("--profile", "negative_control"), ("--run-id", f"neg-{name}-{owner}"),
                            ("--run-dir", str(run)), ("--rtc-production-sidecar", str(observer_dir(run)))):
            args[args.index(flag)+1] = value
        args.extend(["--fault", fault, "--projection-timeout-s", "4" if name == "wrong_checkpoint" else "30"])
        actual, expected, _ = binding(controller, args, candidate)
        prep.require(expected["negative_case"] == name and not actual.confirm_long_outage,
                     "negative case identity differs")
        plan = controller.build_plan(controller.load_json(controller.DEFAULT_MATRIX), actual.profile,
                                     actual.run_id, actual.group_id, actual.run_dir)
        controller.validate_run_plan(plan, fault)
        prep.require(plan["outage_seconds"] == 5, "negative profile drift")
        cases[name] = args
    return cases


def paired_negatives(controller, cases, candidate, python, repo, root, env, tokens, bind, seen, pg):
    from short_v53 import run_owned
    from formal_v53 import SIDECAR_SCRIPT
    ev = root / "negative.private"
    ev.mkdir(mode=0o700)
    proofs = {}
    with (ev / "rc.tsv").open("x") as codes:
        for name, args in cases.items():
            prep.require(bind() == seen, "pair drift before negative")
            with (ev / f"{name}.rtc.log").open("xb") as log, (ev / f"{name}.controller.out").open("xb") as output:
                with observe(controller, args, candidate, python, repo / SIDECAR_SCRIPT, tokens, log) as proof:
                    cfg = controller.make_cfg(controller.build_parser().parse_args(args[3:]))
                    code = run_owned(controller, cfg, pg, env, args, ev / name, output, 360, cwd=repo)
                    prep.require(code == (3 if name == "omit_sender" else 1),
                                 "unexpected negative process result")
            prep.require(bind() == seen, "pair drift after negative")
            proofs[name] = proof["receipt_sha256"]
            codes.write(f"{name}\t{controller.RTC_NEGATIVES[name]}\t{code}\n")
    summary = repo / "test/acceptance/delivery/pg30v52/pg30v52_negative_summary.py"
    prep.command([str(python), "-B", str(summary), str(ev)], "reviewed paired negative summary", env=env, timeout=30)
    return proofs
