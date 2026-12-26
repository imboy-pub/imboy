"""Strict TLS rendezvous for the reviewed dual-slot short and formal profiles."""
from contextlib import contextmanager
from pathlib import Path
import hashlib
import json
import subprocess
import time
from urllib.parse import urlsplit

import prepare_v53 as prep


def tls_args(cfg):
    return ["--rtc-release-manifest", str(cfg.rtc_release_manifest),
            "--rtc-release-manifest-sha256", cfg.rtc_release_manifest_sha256,
            "--loopback-tls-ca", str(cfg.loopback_tls_ca),
            "--loopback-tls-ca-sha256", cfg.loopback_tls_ca_sha256]


def observer_dir(run_dir):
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
        actual.pg_container_id, fixture_tls=tls)
    prep.require("pair_identity" in expected, "missing paired RTC identity")
    return actual, expected, tls


def observer_args(python, script, actual, tokens):
    return [str(python), "-B", str(script), "--run-dir", str(actual.run_dir),
            "--out-dir", str(actual.rtc_production_sidecar), "--tokens-file", str(tokens),
            "--sign-key-file", str(actual.sign_key_file), "--run-id", actual.run_id,
            "--node", actual.node, "--pg-container-id", actual.pg_container_id,
            "--candidate-sha256", actual.candidate_sha256, "--profile", actual.profile,
            "--port", str(urlsplit(actual.http_base).port), "--pg-owner", actual.pg_owner, *tls_args(actual)]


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
    prep.require(receipt.get("verdict") == "PASS" and receipt.get("scope") == "rtc_signaling_only"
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
