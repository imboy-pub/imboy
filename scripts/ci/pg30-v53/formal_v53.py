#!/usr/bin/env python3
"""Formal PG30 admission lane: reviewed negative controls then the fixed 1800s window.

Only the dedicated reviewed branch may run this lane. The window itself is the
stock controller's long_default profile with the reviewed RTC sidecar.
The stock verdict and complete supporting evidence are both required.
"""
from contextlib import contextmanager
import hashlib
import tarfile
import json
import os
import re
import subprocess
import time
from pathlib import Path

import prepare_v53 as prep
import migration_expectation

FORMAL_REF = "refs/heads/ci/pg30-latest-main-x64-formal"
PROFILE = "long_default"
OUTAGE_S = 1800
PROJECTION_BUDGET_S = 600.0
BLUEGREEN_STAGE = "PG30_SAME_PACKAGE_BLUEGREEN"
DIAGNOSTIC_STAGE = "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC"  # same source as bluegreen_v53.DIAGNOSTIC_STAGE
MACHINE_VERSION = 65          # same source as live_v53.MACHINE_VERSION; never imported here (cycle guard)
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
FAILURE_PHASES = frozenset({"bluegreen_gate", "short_rehearsal", "negative_controls", "rtc_fixture_seed", "rtc_tokens",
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


def _check_archive(path, digest, release, manifest_sha):
    manifest = prep.regular(release / "BUILD_FILES.sha256")
    prep.require(prep.digest(manifest) == manifest_sha, "blue manifest changed")
    expected = {row[68:]: row[:64] for row in manifest.read_text().splitlines()}
    expected[manifest.name] = manifest_sha
    names = set()
    with prep.regular(Path(path)).open("rb") as stream:
        prep.require(hashlib.file_digest(stream, "sha256").hexdigest() == digest, "blue archive changed")
        stream.seek(0)
        with tarfile.open(fileobj=stream, mode="r:gz") as archive:
            for item in archive:
                name = item.name
                prep.require(name and name == Path(name).as_posix() and not name.startswith("/")
                             and ".." not in Path(name).parts and name not in names, "invalid archive path")
                names.add(name)
                if item.isdir():
                    prep.require((release / name).is_dir(), "unexpected archive directory")
                    continue
                prep.require(item.isfile() and name in expected, "unexpected archive member")
                with archive.extractfile(item) as data:
                    prep.require(hashlib.file_digest(data, "sha256").hexdigest() == expected.pop(name),
                                 "archive differs from blue release")
    prep.require(not expected, "incomplete blue archive")


def _check_transition(row, manifests, dual):
    old, new = row["old_slot_node"], row["target_node"]
    target = row["expected_target_event_id"].split(":", 3)
    prep.require(len(target) == 4 and target[0] == "c2c" and target[1].isdigit() and target[2].isdigit(),
                 "invalid ACK target")
    names = {dual.BLUE_NODE: "blue", dual.GREEN_NODE: "green"}
    for route, node in ((row["old_route"], old), (row["new_route"], new)):
        prep.require(route["manifest_sha256"] == manifests[names[node]], "ACK slot manifest mismatch")
    facts = dict(row, sender_uid=int(target[1]), sender_did=target[3][:int(target[2])],
                 nginx_node_before=old, nginx_node_after_cutover=new,
                 entry_port=row["old_route"]["entry_port"],
                 pg_receipt_target_matches=row["pg_receipt_exactly_once"])
    prep.require(row == dict(dual.evaluate_inflight_ack(facts), round=row["round"]) and row["status"] == "ATTESTED",
                 "inconsistent in-flight ACK")


def _rounds(doc, native, dual):
    drains = []
    prep.require(len(doc["rounds"]) == 2, "two complete rounds required")
    for index, row in enumerate(doc["rounds"], 1):
        prep.require(row["round"] == index and row["cutover"]["all_200"] is True
                     and row["switchback"]["all_200"] is True and row["cross_slot_retry"]["stored_copies"] == 1
                     and row["green_lease_fence_monotonic"] is True
                     and row["green_stale_lease_fence_rejected"] is True, "incomplete switch or fence")
        for key in ("active_green_business", "switchback_business"):
            dual._require_business_summary(row[key])
        for label, key in (("blue", "drain_old_blue"), ("green", "drain_green")):
            record = dual._new_conn_drain_record(index, label, row[key])
            prep.require(all(v is True for k, v in record.items() if k.startswith("old_drain_")),
                         "incomplete drain")
            drains.append(record)
    prep.require(doc["separate_new_conn_drain"] == native["separate_new_conn_drain"] == drains,
                 "drain records disagree")
    ack = doc["inflight_persistent_ack"]
    prep.require(ack == native["inflight_persistent_ack"] == dual._aggregate_inflight(ack["transitions"])
                 and ack["status"] == "ATTESTED", "missing persistent ACK transitions")
    for row in ack["transitions"]:
        _check_transition(row, doc["wip398"]["slot_manifests"], dual)
    owner = doc["single_projection_owner"]
    # Never promote boundary samples to exclusive writer evidence.
    prep.require(owner == native["single_projection_owner"]
                 and owner == dual.evaluate_single_projection_owner(owner["schema_columns"], owner["windows"])
                 and owner["status"] == "ATTESTED"
                 and all(owner[k] is True for k in ("exclusive_lease_owner_attested",
                         "non_owner_exclusion_attested", "lease_generation_attested",
                         "two_round_writer_binding_observed")), "exclusive writer proof incomplete")


def _pair_receipts(doc, native, pg, binding, dual):
    for receipt in (doc, native):
        dual.validate_public_receipt(receipt)
        prep.require(receipt["stage"] == dual.STAGE and receipt["kind"] == "DUALSLOT_PASS"
                     and receipt["phase"] == "complete" and receipt["verdict"] == "PASS"
                     and receipt["audit_cleanup_verified"] is True and receipt["cutover_attempted"] is True
                     and receipt["evidence_status"] == "COMPLETE_ATTESTED" and receipt["missing_evidence"] == []
                     and receipt["pg_stopped_or_restarted"] is False and receipt["wip398"] == binding
                     and all(receipt[k] == "NOT_RUN" for k in ("formal_pg30", "short_window", "long_default")),
                     "native pair not fully attested")
    pins = doc["bindings"]
    modules = doc.get("loaded_journal_beams")
    prep.require(_digest_map(modules) and set(modules) == set(dual.FORMAL_JOURNAL_MODULES)
                 and native.get("loaded_journal_beams") == modules
                 and modules.get("imboy_journal_decision_machine") == pins["journal_beam_sha256"],
                 "Journal runtime receipts disagree")
    prep.require(doc["formal_window"] == "NOT_RUN" and pins["migration_head"] == binding.get("migration_head_expected", 398)
                 and pins["pg_container_id"] == pg["container_id"]
                 and str(pins["pg_system_identifier"]) == str(pg["system_identifier"])
                 and pins["pair_sha256"] == binding["pair_sha256"]
                 and doc["journal_stopped_or_restarted_during_rehearsal"] is False,
                 "native fixture drift")
    for section in (doc["summary"], doc["witnesses"]):
        prep.require(section["journal_machine_version_loaded"] == section["journal_machine_version_effective"] == 63
                     and section["journal_restarted"] is False and section["open_journal_data_fds"] == []
                     and section["imboy_journal_app_started"] is False
                     and all(section[k] is True for k in ("pg_postmaster_unchanged", "journal_pid_unchanged",
                             "journal_server_id_unchanged", "nginx_master_unchanged")), "continuity not proven")
    prep.require(all(doc["summary"][k] is True for k in ("contracts_compatible", "lease_fence_monotonic",
                 "stale_lease_fence_rejected", "cutover_all_200", "cross_slot_stored_once", "a2_send_ok",
                 "a4_ack_confirmed", "inflight_persistent_ack_attested", "single_projection_owner_attested"))
                 and doc["summary"]["a3_stored_copies"] == 1, "incomplete rehearsal")
    dual.require_negative_controls(doc.get("negative_controls"))
    _rounds(doc, native, dual)


def _runtime398(doc, cfg, candidate, binding, ci, dual):
    from live_v53 import private_value
    from rtc_handoff_v53 import slot_marker
    otp = ci.root() / "otp"
    cookie = private_value(Path(cfg.cookie_file), 48)
    machine = doc["bindings"]["journal_beam_sha256"]
    journal = doc["journal"]
    prep.require(cfg.node == dual.BLUE_NODE and cfg.candidate_sha256 == candidate["archive_sha256"]
                 and journal["node"] == dual.JOURNAL_NODE and journal["machine_version_loaded"] == 63
                 and journal["machine_version_effective"] == 63
                 and dual._unit_main_pid(journal["unit"]) == journal["pid"] == doc["witnesses"]["journal_pid"]
                 and dual.verify_journal_witness(otp, cfg.epmd_port, cookie, machine) == (63, 63),
                 "live Journal or active slot changed")
    prep.require(dual.loaded_journal_beams(ci.root() / "wip-blue/build/slot",
                                           ci.root() / "wip-green/build/slot", otp, cfg.epmd_port, cookie)
                 == doc["loaded_journal_beams"], "live Journal modules changed")
    for label, node in (("blue", dual.BLUE_NODE), ("green", dual.GREEN_NODE)):
        release = ci.root() / f"wip-{label}/build/slot"
        slot_marker(dual, otp, cfg, cookie, node, binding)
        slot = doc["slots"][label]
        prep.require(slot["node"] == node and slot["open_journal_data_fds"] == []
                     and slot["imboy_journal_app_started"] is False and slot["ra_app_started"] is False
                     and dual._machine_beam_sha(release) == machine
                     and dual._loaded_wip(dict(node=node, release=release, wip398=binding), otp, cfg.epmd_port, cookie)
                     == doc["loaded_wip_beams"][label], "live slot changed")
    _check_archive(cfg.candidate_tar, cfg.candidate_sha256, ci.root() / "wip-blue/build/slot",
                   binding["slot_manifests"]["blue"])


def _pair_gate(controller, doc, native, candidate, pg, cfg, sql):
    from rtc_handoff_v53 import review_pin
    import ci_wip398 as ci
    import dualslot_x64 as dual
    prep.require(ci.formal_pair() and candidate.get("migration_head_expected") == 411
                 and isinstance(native, dict) and callable(sql), "formal 411 pair inputs required")
    pin = review_pin(controller, cfg, candidate)
    pair = ci.verify_pair()
    binding = ci.binding(pair)
    blue = binding["sources"]["blue"]
    prep.require(candidate["wip398"] == binding and candidate["controller_sha"] == os.environ["GITHUB_SHA"]
                 and candidate["backend_head"] == blue["bases"]["imboy"]
                 and candidate["backend_tree"] == blue["backend_tree"]
                 and candidate["journal_head"] == binding["journal_base"], "formal source mismatch")
    descriptor = prep.regular(ci.root() / "wip-blue/build/slot/delivery-build/slot.json")
    prep.require(candidate.get("journal_machine_version") == 63 and candidate.get("profile") == "pro"
                 and candidate.get("slot_descriptor") == json.loads(descriptor.read_text()),
                 "reviewed RTC slot descriptor differs from verified blue slot")
    ci.check_verdict(doc, native, pair)
    _pair_receipts(doc, native, pg, binding, dual)
    path = prep.regular(Path(os.environ["PG30_OWNED_DIR"]) / "migration-receipt.json")
    mig = json.loads(path.read_text())
    ci.check_migration(mig, pair)
    prep.require(mig["container_id"] == pg["container_id"]
                 and str(mig["system_identifier"]) == str(pg["system_identifier"])
                 and doc["isolated_owner_receipt_sha256"] == ci.check_owner_evidence(pg["image_id"]),
                 "fixture or owner receipt mismatch")
    ci.clean_schema(sql, 411)
    _runtime398(doc, cfg, candidate, binding, ci, dual)
    raw = json.dumps([doc, native, candidate, mig], sort_keys=True, allow_nan=False).encode()
    return dict(wip398=binding, controller_sha=candidate["controller_sha"], migration_head=411,
                t6_reviewed_manifest_sha256=pin,
                journal_effective_machine_version=63, admission_sha256=hashlib.sha256(raw).hexdigest(),
                pg_container_id=pg["container_id"], pg_system_identifier=str(pg["system_identifier"]),
                a2_a3_a4="PASS", blue_green_rollback="PASS")


def validate_bluegreen(doc, candidate, pg):
    prep.require(isinstance(candidate, dict) and candidate.get("migration_head_expected", 413) in migration_expectation.ADMITTED_HEADS
                 and "wip398" not in candidate and isinstance(doc, dict) and "wip398" not in doc,
                 "legacy gate cannot admit WIP398")
    # Require dual-slot evidence for this release, PG instance, Journal and A2/A3/A4.
    # Sequential restart diagnostics cannot satisfy this gate.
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


NEGATIVES = {
    "omit_sender": ("omit-sender:alice", {"sender_or_recipient_not_started"}),
    "drop_family": ("drop-family:c2g", {"actual_sends_zero", "accepted_below_expected"}),
    "drop_recipient_frames": ("drop-recipient-frames:bob", {"message_missing"}),
    "wrong_checkpoint": ("wrong-checkpoint", {"recovery_projection_not_caught_up"}),
    "skip_sends": ("skip-sends", {"actual_sends_zero", "accepted_below_expected"}),
}


def _one(events, name):
    rows = [row for row in events if row.get("event") == name]
    prep.require(len(rows) == 1, "missing or repeated stock ledger marker: " + name)
    return rows[0]


def _bound_run(controller, directory, profile, run_id, group, cfg, pg, seen, fault=None):
    """Read only the original run directory and rebuild its canonical plan."""
    prep.require(directory.is_dir() and not directory.is_symlink(), "invalid stock evidence directory")
    plan = json.loads(prep.regular(directory / "plan.json").read_text())
    receipt = json.loads(prep.regular(directory / "receipt.json").read_text())
    events = controller.read_ledger(prep.regular(directory / "ledger.jsonl"))
    matrix = controller.load_json(controller.DEFAULT_MATRIX)
    expected = controller.build_plan(matrix, profile, run_id, group, str(directory))
    prep.require(plan == expected and all(type(r.get("seq")) is int and r["seq"] == n
                                         for n, r in enumerate(events, 1)), "stock plan or ledger changed")
    controller.validate_run_plan(plan, fault)
    start, bound, end = (_one(events, k) for k in ("run_start", "pg_target_bound", "run_finished"))
    verdict = "FAIL" if fault else "PASS"
    prep.require(start is events[0] and end is events[-1] and end["verdict"] == receipt["verdict"] == verdict
                 and start["outage_seconds"] == plan["outage_seconds"] and start["group_id"] == plan["group_id"]
                 and all(row.get("fault") == fault and all(row.get(k) == plan[k] for k in
                         ("run_id", "profile", "matrix_id", "planned_digest")) for row in (start, receipt)),
                 "stock run, profile, fault or verdict mismatch")
    prep.require(bound["candidate"] == seen and bound["signed_client_requests"] is True
                 and bound["container"] == cfg.pg_container and bound["container_id"] == pg["container_id"]
                 and bound["owner"] == pg["owner"] and bound["pg_database"] == prep.PG_DB
                 and bound["pg_system_id"] == pg["system_identifier"], "stock target drift")
    meta = json.loads(prep.regular(directory / "meta.json").read_text())
    live = dict(run_id=run_id, profile=profile, fault=fault, candidate=seen, node=cfg.node,
                http_base=cfg.http_base, ws_url=cfg.ws_url, epmd_port=cfg.epmd_port, group_id=str(group),
                pg_host="127.0.0.1", pg_port=pg["port"], pg_db=prep.PG_DB, pg_user="imboy",
                pg_container=cfg.pg_container, pg_container_id=pg["container_id"])
    prep.require(all(meta[k] == value for k, value in live.items()), "run metadata belongs to another target")
    if fault == "omit-sender:alice":
        prep.require(not any(r["event"] in ("pg_stop_command_started", "pg_restart_command_started")
                             for r in events), "missing sender must fail before outage")
    else:
        stop, down, restart, ready = (_one(events, k) for k in (
            "pg_stop_command_started", "pg_down_detected", "pg_restart_command_started", "pg_ready"))
        prep.require(receipt.get("candidate") == seen and bound["seq"] < stop["seq"] < down["seq"]
                     < restart["seq"] < ready["seq"] < end["seq"] and down["pg_status"] == "NO_RESPONSE"
                     and ready["pg_system_id"] == pg["system_identifier"]
                     and all(row["container_id"] == pg["container_id"] and row["container"] == cfg.pg_container
                             for row in (stop, restart)), "stock outage target or order mismatch")
    return receipt, plan, events, meta


def _omitted_sender(doc, events, meta, seen):
    skipped = _one(events, "role_skipped_fault")
    others = ["bob", "carol", "dave"]
    prep.require(doc.get("candidate") == seen and doc.get("outage") == {}
                 and meta["missing_roles"] == ["alice"] and meta["roles_started"] == others
                 and meta["checks"]["token_expired_early"] is None
                 and skipped["role"] == "alice" and skipped["fault"] == "omit-sender:alice"
                 and _one(events, "pg_target_bound")["seq"] < skipped["seq"]
                 and [e["role"] for e in events if e["event"] == "role_connected"] == others
                 and not any(e["event"] in ("schedule_started", "role_connect_failed", "role_missing_token",
                                             "role_token_mismatch", "pg_down_detected") for e in events),
                 "unexpected failure alongside intentionally omitted sender")


def _validate_negatives(controller, ev, summary, cfg, pg, seen, group):
    proof = validate_negative_summary(summary)
    receipts = {}
    for name, (fault, codes) in NEGATIVES.items():
        directory = ev / name
        run_id = "neg-" + name + "-" + pg["owner"]
        doc, _, events, meta = _bound_run(controller, directory, "negative_control", run_id, group, cfg, pg, seen, fault)
        case = summary["cases"][name]
        observed = {v["code"] for v in doc["violations"]}
        prep.require(case["rc"] == (3 if name == "omit_sender" else 1) and case["verdict"] == "FAIL"
                     and sorted(observed) == case["codes"] and codes <= observed,
                     "negative control failed for the wrong reason")
        if name == "omit_sender":
            _omitted_sender(doc, events, meta, seen)
        if name == "drop_recipient_frames":
            pre = _one(events, "pre_recovery_check")
            prep.require(pre["missing_deliveries"] and pre["seq"] < _one(events, "pg_restart_command_started")["seq"],
                         "negative loss was not detected before recovery")
        if name == "wrong_checkpoint":
            rec = json.loads(prep.regular(directory / "reconcile.json").read_text())
            prep.require(rec["ok"] is False and rec["wrong_checkpoint_bias"] > 0, "checkpoint negative missing")
        if name == "drop_family":
            prep.require(any(v.get("family") == "c2g" for v in doc["violations"]), "C2G negative missing")
        if name == "skip_sends":
            prep.require(doc["actual_sent_total"] == 0 and
                         sum(r["event"] == "role_connected" for r in events) == 4, "skip-sends negative missing")
        receipts[name] = prep.digest(directory / "receipt.json")
    return dict(proof, receipt_sha256=receipts)


def _verify_success(controller, directory, profile, run_id, group, cfg, pg, seen):
    doc, plan, events, meta = _bound_run(controller, directory, profile, run_id, group, cfg, pg, seen)
    rec = json.loads(prep.regular(directory / "reconcile.json").read_text())
    pre = _one(events, "pre_recovery_check")
    prep.require(pre["seq"] < _one(events, "pg_restart_command_started")["seq"]
                 and not pre["missing_deliveries"] and rec["ok"] is True and doc["fault"] is None,
                 "missing pre-recovery or reconciliation proof")
    errors = []
    timing = controller.check_observation(events, lambda *args: errors.append(args),
                                          minimum=plan["outage_seconds"], require_candidate=True)
    prep.require(not errors and timing is not None and doc["outage"] == meta["outage"]
                 and rec["failures"] == [] and rec["checkpoint_lag"] == [] and rec["journal_domain_partitions"]
                 and doc["pg_ready_to_reconcile_s"] == rec["pg_ready_to_reconcile_s"]
                 and bounded_seconds(rec["pg_ready_to_reconcile_s"], PROJECTION_BUDGET_S) is not None,
                 "unconfirmed continuous outage or incomplete recovery")
    checked = controller.evaluate_acceptance(plan, events[:-1], rec, meta, meta["pre_recovery"])
    prep.require(checked["verdict"] == "PASS" and all(doc[k] == v for k, v in checked.items())
                 and doc["planned_total"] == plan["planned_send_total"]
                 and doc["projection_catchup_wall_s"] == rec["projection_catchup_wall_s"],
                 "stock verdict cannot be reproduced")
    return doc, plan, events


def validate_negative_summary(doc):
    prep.require(isinstance(doc, dict) and doc.get("all_pass") is True and
                 doc.get("failures") == [] and isinstance(doc.get("cases"), dict) and
                 set(doc["cases"]) == set(NEGATIVES) and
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


def rtc_token_file(repo, cfg, root, env, controller, filename=RTC_TOKENS):
    from live_v53 import private_value
    mint = repo / MINT_SCRIPT
    output = {}
    for name, (uid, did) in RTC_ROLES.items():
        val = prep.command(["escript", str(mint), cfg.node, private_value(Path(cfg.cookie_file), 48),
                            str(uid), did], "owned RTC token mint", env=env).strip().splitlines()
        prep.require(len(val) == 1 and re.fullmatch(r"[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+\.[A-Za-z0-9_-]+", val[0]),
                     "candidate did not mint a single synthetic RTC token")
        claim = controller.decode_token_claims(val[0])
        prep.require(str(claim.get("uid")) == str(uid) and claim.get("did") == did and
                     type(claim.get("ep")) is int and claim["ep"] >= 1 and
                     claim.get("exp", 0) > time.time() + OUTAGE_S + 760,
                     "synthetic RTC token does not bind UID/DID or expires inside the window")
        output[name] = {"uid": uid, "did": did, "token": val[0]}
    prep.write_json(root / filename, output)
    return root / filename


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


def negative_controls(env, python, repo, cfg, pg, root, tokens_path, key_path, controller, seen, group):
    # The reviewed stock script owns every case assertion and the summary verdict.
    ev = root / "negative.private"
    extra = ["--candidate-tar", str(cfg.candidate_tar), "--candidate-sha256", seen["tar_sha256"],
             "--group-id", str(group)]
    for key, value in (("--cookie-file", cfg.cookie_file), ("--epmd-port", str(cfg.epmd_port)),
                       ("--pg-port", str(pg["port"])), ("--pg-user", "imboy"), ("--pg-db", prep.PG_DB),
                       ("--pg-password-file", cfg.pg_password_file), ("--pg-owner", pg["owner"]),
                       ("--tokens-file", str(root / tokens_path)), ("--sign-key-file", str(root / key_path)),
                       ("--http-base", cfg.http_base), ("--ws-url", cfg.ws_url)):
        extra += [key, str(value)]
    script_env = dict(env, PY=str(python), PG30V52_NEG_SUFFIX=pg["owner"], EV_DIR=str(ev), PG30V52_CONTAINER=cfg.pg_container,
                      PG30V52_CONTAINER_ID=pg["container_id"], PG30V52_NODE=cfg.node)
    prep.command(["bash", str(repo / NEG_SCRIPT), *extra], "reviewed negative controls",
                 env=script_env, timeout=1500)
    summary = json.loads(prep.regular(ev / "summary.json").read_text())
    return _validate_negatives(controller, ev, summary, cfg, pg, seen, group)


@contextmanager
def _legacy_observer(python, repo, cfg, pg, candidate, run_dir, out_dir, tokens, key, log):
    proc = run_sidecar(python, repo, cfg, pg, candidate, run_dir, out_dir, tokens, key, log)
    try:
        armed = wait_armed(out_dir, ARMED_BUDGET_S)
        prep.require(armed is not None and armed.get("run_id") == pg["owner"] + FORM_SUFFIX,
                     "sidecar never armed the formal handoff")
        proof = {}
        yield proof
        prep.require(proc.wait(timeout=SIDECAR_REAP_S) == 0, "RTC observer failed")
        path = prep.regular(out_dir / "receipt.json")
        validate_sidecar_receipt(json.loads(path.read_text()), pg["owner"] + FORM_SUFFIX)
        proof["receipt_sha256"] = prep.digest(path)
    finally:
        stop_sidecar(proc)


def controller_window(controller, cfg, root, env, pg, candidate, seen, group, repo, python,
                      run_dir, out_dir, log_dir, tokens_path, key_path, rtc_tokens, bind):
    ctrl = controller.DEFAULT_MATRIX.with_name("pg30v52_controller.py")
    args = controller_argv(ctrl, cfg, root, pg, candidate, group, run_dir, tokens_path, key_path)
    with (log_dir / "sidecar.private.log").open("xb") as log:
        if candidate.get("migration_head_expected") in (398, 411):
            from rtc_handoff_v53 import observe
            observer = observe(controller, args, candidate, python, repo / SIDECAR_SCRIPT, rtc_tokens, log)
        else:
            observer = _legacy_observer(python, repo, cfg, pg, candidate, run_dir, out_dir,
                                        rtc_tokens, root / key_path, log)
        from short_v53 import run_owned
        with observer as rtc, (log_dir / "controller.private.log").open("xb") as output:
            code = run_owned(controller, cfg, pg, env, args, run_dir, output, CLI_BUDGET_S, cwd=repo)
            prep.require(code == 0, f"controller exited {code}")
    receipt, _, _ = _verify_success(controller, run_dir, PROFILE, pg["owner"] + FORM_SUFFIX,
                                    group, cfg, pg, seen)
    proof = validate_controller_receipt(receipt, candidate)
    prep.require(bind() == seen, "candidate binding changed during the formal window")
    proof["stock_receipt_sha256"] = prep.digest(run_dir / "receipt.json")
    proof["rtc_receipt_sha256"] = rtc["receipt_sha256"]
    return proof


def _short_gate(controller, cfg, root, env, pg, candidate, seen, group, tokens_path, key_path, bind,
                out=None):
    import short_v53 as short
    from live_v53 import TARGET_ROLES
    result = short.run(controller, cfg, root, env, pg, candidate, seen, group, TARGET_ROLES,
                       tokens_path, key_path, bind, root / short.SHORT_FAILURE)
    directory = root / "short.private"
    receipt, plan, events = _verify_success(controller, directory, short.PROFILE, pg["owner"] + short.RUN_SUFFIX,
                                            group, cfg, pg, seen)
    short.session_records(events, TARGET_ROLES, pg, seen)
    digest = prep.digest(directory / "receipt.json")
    prep.require(result == short.public_short(receipt, digest, plan, pg, seen, events, source=candidate),
                 "short summary differs from original signed run")
    if out is not None:
        prep.write_json(out, result)
    return digest


def _stock_preflight(controller, cfg, root, pg, candidate, group, tokens_path, key_path):
    import short_v53 as short
    from rtc_handoff_v53 import binding, negative_argv
    ctrl = controller.DEFAULT_MATRIX.with_name("pg30v52_controller.py")
    rehearsal = short.cli_args(ctrl, cfg, root, pg, candidate, group, tokens_path, key_path, root / "short.private")
    window = controller_argv(ctrl, cfg, root, pg, candidate, group, root / "formal.private", tokens_path, key_path)
    for argv in (rehearsal, window):
        binding(controller, argv, candidate)
    return rehearsal, negative_argv(controller, rehearsal, candidate, root, pg["owner"])


def run(controller, cfg, root, env, pg, candidate, seen, group, repo, python, seed_sql,
        tokens_path, key_path, bind, failure_path, *, bluegreen=None, native=None, schema_sql=None,
        short_output=None):
    state = dict(phase="bluegreen_gate", armed=False, controller_rc=None, sidecar_rc=None)
    try:
        prep.require(bluegreen is not None, "formal lane runs only with same-package bluegreen evidence")
        import ci_wip398 as ci
        prep.require("PG30_FORMAL_PAIR" not in os.environ or ci.formal_pair(), "invalid pair selection")
        paired = ci.formal_pair() or native is not None or candidate.get("migration_head_expected") in (398, 411)
        if paired:
            gate = _pair_gate(controller, bluegreen, native, candidate, pg, cfg, schema_sql)
            rehearsal, cases = _stock_preflight(controller, cfg, root, pg, candidate, group, tokens_path, key_path)
            import dualslot_x64 as dual
            original_bind = dual.bind_formal_owner(bind, bluegreen, cfg, schema_sql, ci.root() / "otp")

            def bind():
                prep.require(_pair_gate(controller, bluegreen, native, candidate, pg, cfg, schema_sql) == gate,
                             "paired admission changed")
                from live_v53 import bind_database_and_beams
                actual = bind_database_and_beams(controller, cfg, pg, candidate)
                prep.require(actual == original_bind(), "runtime binding mismatch")
                return actual
        else:
            gate = validate_bluegreen(bluegreen, candidate, pg)
        authorize(True, os.environ)
        prep.native_actions()
        prep.require(seen == {"tar_sha256": candidate["archive_sha256"],
                              "beam_sha256": candidate["archive_beam_sha256"]} and bind() == seen,
                     "live candidate differs before rehearsal")
        state["phase"] = "short_rehearsal"
        short_args = (controller, cfg, root, env, pg, candidate, seen, group, tokens_path, key_path, bind,
                      short_output)
        if paired:
            from rtc_handoff_v53 import observe
            seed_rtc_fixture(repo, seed_sql, pg)
            tokens = rtc_token_file(repo, cfg, root, env, controller, "rtc-short-session.private.json")
            with (root / "rtc-short.private.log").open("xb") as log:
                with observe(controller, rehearsal, candidate, python, repo / SIDECAR_SCRIPT, tokens, log) as rtc:
                    short_digest = _short_gate(*short_args)
        else:
            short_digest = _short_gate(*short_args)
        run_dir = root / "formal.private"
        out_dir = root / "rtc-formal.private"
        log_dir = root / "formal-logs.private"
        state["phase"] = "negative_controls"
        log_dir.mkdir(mode=0o700)
        prep.require(bind() == seen, "candidate drift before negative controls")
        if paired:
            from rtc_handoff_v53 import paired_negatives
            negative_rtc = paired_negatives(controller, cases, candidate, python, repo, root, env, tokens, bind, seen, pg)
            ev = root / "negative.private"
            summary = json.loads(prep.regular(ev / "summary.json").read_text())
            negatives = _validate_negatives(controller, ev, summary, cfg, pg, seen, group)
        else:
            negatives = negative_controls(env, python, repo, cfg, pg, root, tokens_path, key_path,
                                          controller, seen, group)
        prep.require(bind() == seen, "candidate drift after negative controls")
        if not paired:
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
        proof.update(short_receipt_sha256=short_digest, negative_receipts=negatives["receipt_sha256"],
                     negative_controls="PASS", short_window="PASS")
        if paired:
            proof["negative_rtc_receipts"] = negative_rtc
            proof["short_rtc_receipt_sha256"] = rtc["receipt_sha256"]
            proof.update(gate)
            proof.update({key: candidate[key] for key in ("backend_head", "backend_tree", "journal_head")})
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
