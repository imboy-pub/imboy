#!/usr/bin/env python3
"""Derive the formal PG30_SAME_PACKAGE_BLUEGREEN admission document from a
non-stop dual-slot rehearsal evidence pair.

The formal window gate (formal_v53.validate_bluegreen) asks for dual-artifact,
independent-Journal, real Nginx cutover, drain, two-round switch and A2/A3/A4
evidence bound to this candidate, Journal, PG instance and machine version.
This module maps only observations that the dual-slot receipt and its native
evidence document both attest; it refuses any missing, contradictory or
diagnostic-only observation and never invents a value.

OWN-01 through OWN-16 protocol attestation is a separate product gate. Its
observed status is copied from the receipt and never upgraded here.
"""
import argparse
import json
import os
import re
import sys
from pathlib import Path

_HERE = Path(__file__).resolve().parent
if str(_HERE) not in sys.path:
    sys.path.insert(0, str(_HERE))

import formal_v53 as formal
import prepare_v53 as prep
import migration_expectation

STAGE = "PG30_SAME_PACKAGE_BLUEGREEN"
DUALSLOT_STAGE = "PG30_NATIVE_X64_DUALSLOT_REHEARSAL"
MACHINE_VERSION = 65
OUTPUT = "bluegreen-proof.private.json"
MID_RE = re.compile(r"[A-Za-z0-9._-]{1,40}")
HEX40 = re.compile(r"[0-9a-f]{40}")
HEX64 = re.compile(r"[0-9a-f]{64}")
VERDICT_KINDS = {("PASS", "DUALSLOT_PASS"), ("HOLD", "HOLD")}
DRAIN_FLAGS = ("old_drain_readyz_503", "old_drain_http_503", "old_drain_new_ws_refused_503",
               "old_drain_ack_confirmed", "old_drain_new_write_1012")
SUMMARY_FLAGS = ("pg_postmaster_unchanged", "journal_pid_unchanged", "contracts_compatible",
                 "lease_fence_monotonic", "stale_lease_fence_rejected", "a2_send_ok",
                 "a4_ack_confirmed", "old_drain_readyz_503", "old_drain_ack_confirmed",
                 "old_drain_new_write_1012", "nginx_master_unchanged", "cutover_all_200",
                 "cross_slot_stored_once", "inflight_persistent_ack_attested")
WITNESS_FLAGS = ("pg_postmaster_unchanged", "journal_pid_unchanged", "journal_server_id_unchanged",
                 "nginx_master_unchanged")


def _business(biz, label):
    prep.require(isinstance(biz, dict), f"{label} business summary is missing")
    mid = biz.get("a2_message_id")
    prep.require(biz.get("a2_send_ok") is True and biz.get("a4_ack_confirmed") is True
                 and type(biz.get("a3_attempts")) is int and biz["a3_attempts"] >= 2
                 and biz.get("a3_stored_copies") == 1
                 and isinstance(mid, str) and bool(MID_RE.fullmatch(mid)),
                 f"{label} business A2/A3/A4 observation is incomplete")
    catchup = biz.get("catchup_wall_s", biz.get("a4_catchup_wall_s"))
    prep.require(isinstance(catchup, (int, float)) and not isinstance(catchup, bool)
                 and 0.0 <= catchup <= formal.CATCHUP_BUDGET_S,
                 f"{label} catch-up wall is outside the formal budget")
    return {"message_id": mid, "attempts": biz["a3_attempts"],
            "stored": biz["a3_stored_copies"], "catchup_wall_s": round(float(catchup), 3)}


def _drain(record, label):
    prep.require(isinstance(record, dict) and all(record.get(key) is True for key in DRAIN_FLAGS),
                 f"{label} drain observation is not fully attested")
    return {key: True for key in DRAIN_FLAGS}


def build_proof(receipt, native, candidate, pg):
    """Return the formal blue-green admission document for this candidate and PG."""
    prep.require(isinstance(receipt, dict) and receipt.get("stage") == DUALSLOT_STAGE
                 and (receipt.get("verdict"), receipt.get("kind")) in VERDICT_KINDS
                 and receipt.get("phase") == "complete", "dual-slot receipt is missing or not complete")
    prep.require(receipt.get("cutover_attempted") is True and receipt.get("audit_cleanup_verified") is True
                 and receipt.get("pg_stopped_or_restarted") is False
                 and receipt.get("journal_stopped_or_restarted_during_rehearsal") is False
                 and all(receipt.get(key) == "NOT_RUN" for key in ("formal_pg30", "short_window", "long_default")),
                 "dual-slot receipt does not describe a completed no-outage rehearsal")
    prep.require(isinstance(native, dict) and native.get("stage") == DUALSLOT_STAGE
                 and native.get("verdict") == receipt["verdict"] and native.get("kind") == receipt["kind"]
                 and native.get("phase") == "complete", "native evidence receipt disagrees")
    # The native evidence document is the bounded projection of the same
    # rehearsal state: it carries the pins, the two-round native sections and
    # the Journal identity, not a copy of the public receipt.
    prep.require(native.get("pins") == receipt.get("pins")
                 and native.get("blue_node") == receipt.get("blue_node")
                 and native.get("green_node") == receipt.get("green_node")
                 and native.get("journal_node") == receipt.get("journal_node"),
                 "native evidence does not bind the same rehearsal pins")
    for key in ("inflight_persistent_ack", "single_projection_owner", "separate_new_conn_drain"):
        prep.require(native.get(key) == receipt.get(key), f"native evidence disagrees on {key}")
    prep.require(native.get("cutover_attempted") is True and native.get("audit_cleanup_verified") is True
                 and native.get("pg_stopped_or_restarted") is False
                 and receipt.get("evidence_status") in ("COMPLETE_ATTESTED", "EVIDENCE_INCOMPLETE_HOLD")
                 and isinstance(receipt.get("missing_evidence"), list)
                 and native.get("evidence_status") == receipt["evidence_status"]
                 and native.get("missing_evidence") == receipt["missing_evidence"],
                 "native evidence does not attest the completed no-outage rehearsal")

    witnesses = receipt["witnesses"]
    prep.require(isinstance(witnesses, dict)
                 and all(witnesses.get(key) is True for key in WITNESS_FLAGS)
                 and witnesses.get("journal_restarted") is False
                 and witnesses.get("open_journal_data_fds") == []
                 and witnesses.get("imboy_journal_app_started") is False
                 and witnesses.get("journal_machine_version_loaded") == MACHINE_VERSION
                 and witnesses.get("journal_machine_version_effective") == MACHINE_VERSION,
                 "Journal or PG uptime witnesses are not attested")
    summary = receipt["summary"]
    prep.require(isinstance(summary, dict)
                 and all(summary.get(key) is True for key in SUMMARY_FLAGS)
                 and summary.get("journal_restarted") is False and summary.get("a3_stored_copies") == 1
                 and summary.get("open_journal_data_fds") == []
                 and summary.get("imboy_journal_app_started") is False
                 and summary.get("journal_machine_version_loaded") == MACHINE_VERSION
                 and summary.get("journal_machine_version_effective") == MACHINE_VERSION,
                 "dual-slot summary invariants are not attested")

    bindings = receipt["bindings"]
    prep.require(isinstance(bindings, dict), "dual-slot bindings are missing")
    blue_sha, blue_tree = bindings.get("blue_sha"), bindings.get("blue_tree")
    green_sha, green_tree = bindings.get("green_sha"), bindings.get("green_tree")
    for value in (blue_sha, blue_tree, green_sha, green_tree):
        prep.require(isinstance(value, str) and bool(HEX40.fullmatch(value)), "artifact pin is not bounded")
    prep.require(blue_sha != green_sha or blue_tree != green_tree, "artifacts are not two distinct versions")
    prep.require(bindings.get("journal_sha") == prep.JOURNAL
                 and bindings.get("migration_head") in migration_expectation.ADMITTED_HEADS,
                 "dual-slot bindings are stale against this Journal or migration head")
    prep.require(bindings.get("pg_container_id") == pg["container_id"]
                 and str(bindings.get("pg_system_identifier")) == str(pg["system_identifier"]),
                 "dual-slot evidence was collected against a different PG instance")
    paired = "pair_sha256" in bindings

    inflight = receipt["inflight_persistent_ack"]
    prep.require(isinstance(inflight, dict) and inflight.get("status") == "ATTESTED"
                 and isinstance(inflight.get("transitions"), list) and len(inflight["transitions"]) >= 4,
                 "in-flight persistent ACK evidence is not attested")
    owner = receipt["single_projection_owner"]
    # The 411 pair additionally observes writer398 handoffs across both rounds;
    # the legacy 413 lane measures same-window overlap only. Both keep OWN-01..16
    # status observed and never accept sequential ownership as a substitute.
    prep.require(isinstance(owner, dict) and owner.get("status") in ("ATTESTED", "NOT_ATTESTED")
                 and owner.get("no_double_write_observed") is True
                 and owner.get("both_slots_ownership_verified_same_window") is True
                 and owner.get("same_window_overlap_measured") is True
                 and owner.get("sequential_ownership_verified_accepted_as_proof") is False
                 and owner.get("two_round_writer_binding_observed") is paired,
                 "same-window projection ownership observations are incomplete")

    slots = receipt["slots"]
    for label in ("blue", "green"):
        slot = slots.get(label)
        prep.require(isinstance(slot, dict) and slot.get("open_journal_data_fds") == []
                     and slot.get("imboy_journal_app_started") is False
                     and type(slot.get("http_port")) is int and type(slot.get("node")) is str
                     and bool(slot["node"]), f"{label} slot side-effect ownership is not attested")
    journal = receipt["journal"]
    prep.require(isinstance(journal, dict)
                 and journal.get("machine_version_loaded") == MACHINE_VERSION
                 and journal.get("machine_version_effective") == MACHINE_VERSION,
                 "independent Journal machine version is not pinned")
    identity = native.get("journal_identity")
    prep.require(isinstance(identity, dict) and identity.get("unit") == journal.get("unit")
                 and identity.get("node") == journal.get("node")
                 and identity.get("pid") == journal.get("pid")
                 and identity.get("machine_version") == MACHINE_VERSION
                 and str(identity.get("storage_uid")) == str(journal.get("storage_uid")),
                 "native Journal identity disagrees with the receipt")
    prep.require((blue_sha, blue_tree) == (prep.BACKEND, prep.TREE)
                 or (green_sha, green_tree) == (prep.BACKEND, prep.TREE),
                 "neither artifact binds the frozen candidate commit")

    rounds = receipt["rounds"]
    drains = receipt["separate_new_conn_drain"]
    prep.require(isinstance(rounds, list) and len(rounds) >= 2, "two switch rounds are required")
    prep.require(isinstance(drains, list) and len(drains) == 2 * len(rounds), "drain records are incomplete")
    drain_flags = {"old_drain_readyz_503": summary.get("old_drain_readyz_503") is True,
                   "old_drain_ack_confirmed": summary.get("old_drain_ack_confirmed") is True,
                   "old_drain_new_write_1012": summary.get("old_drain_new_write_1012") is True}
    a2 = a3 = a4 = None
    for index, row in enumerate(rounds, 1):
        prep.require(isinstance(row, dict) and row.get("round") == index
                     and row["cutover"].get("all_200") is True
                     and row["switchback"].get("all_200") is True
                     and row["cutover"].get("domain_node_flipped") is True
                     and row["switchback"].get("switchback_readyz_200") is True
                     and row["switchback"].get("switchback_domain_node_blue") is True
                     and row["cross_slot_retry"].get("stored_copies") == 1
                     and row["green_lease_fence_monotonic"] is True
                     and row["green_stale_lease_fence_rejected"] is True,
                     f"round {index} switch, fence or cross-slot retry is incomplete")
        green_biz = _business(row["active_green_business"], f"round {index} green")
        back_biz = _business(row["switchback_business"], f"round {index} switchback")
        blue_drain = _drain(row["drain_old_blue"], f"round {index} blue")
        green_drain = _drain(row["drain_green"], f"round {index} green")
        for label, slot, record in (("blue", "blue", blue_drain), ("green", "green", green_drain)):
            drained = [item for item in drains
                       if isinstance(item, dict) and item.get("round") == index
                       and item.get("slot_label") == label]
            prep.require(len(drained) == 1 and all(drained[0].get(key) is True for key in DRAIN_FLAGS),
                         f"round {index} {slot} new-connection drain record is incomplete")
        if a2 is None:
            a2 = {"ok": True, "message_id": green_biz["message_id"]}
            a3 = {"ok": True, "attempts": green_biz["attempts"], "stored": green_biz["stored"]}
            a4 = {"ack_ok": True, "projection_ok": True,
                  "catchup_wall_s": max(green_biz["catchup_wall_s"], back_biz["catchup_wall_s"])}

    blue_identity = f"{slots['blue']['node']}:{slots['blue']['http_port']}"
    green_identity = f"{slots['green']['node']}:{slots['green']['http_port']}"
    prep.require(blue_identity != green_identity, "slot identities are not distinct")

    # Every admission flag is derived from observed rehearsal facts, never a literal.
    green_readyz = all(row["cutover"].get(key) is True for row in rounds
                       for key in ("all_200", "to_node_seen", "final_node_matches_target",
                                   "persistent_ws_connected", "domain_node_flipped"))
    switchback_readyz = all(row["switchback"].get(key) is True for row in rounds
                            for key in ("all_200", "to_node_seen", "final_node_matches_target",
                                        "persistent_ws_connected"))
    routes = {}
    for row in inflight["transitions"]:
        for side in ("old_route", "new_route"):
            route = row.get(side)
            if isinstance(route, dict):
                routes.setdefault(route.get("node"), set()).add(route.get("sha"))
    pins = native["pins"]
    green_binding = (green_readyz and switchback_readyz
                     and routes.get(slots["green"]["node"]) == {green_sha}
                     and routes.get(slots["blue"]["node"]) == {blue_sha}
                     and slots["blue"]["node"] == native.get("blue_node")
                     and slots["green"]["node"] == native.get("green_node")
                     and pins.get("workflow_pinned_sha") == blue_sha
                     and pins.get("workflow_pinned_tree") == blue_tree
                     and pins.get("updated_candidate_sha") == green_sha
                     and pins.get("updated_candidate_tree") == green_tree)
    pg_postmaster_unchanged = (witnesses.get("pg_postmaster_unchanged") is True
                               and witnesses.get("pg_container_id_unchanged") is True
                               and witnesses.get("pg_system_identifier_unchanged") is True
                               and summary.get("pg_postmaster_unchanged") is True)
    dual_artifact_blue_green = ((blue_sha, blue_tree) != (green_sha, green_tree)
                                and blue_identity != green_identity)
    independent_journal = (journal.get("node") == native.get("journal_node")
                           and witnesses.get("open_journal_data_fds") == []
                           and witnesses.get("imboy_journal_app_started") is False
                           and all(slots[label].get("open_journal_data_fds") == []
                                   and slots[label].get("imboy_journal_app_started") is False
                                   and slots[label].get("ra_app_started") is False
                                   for label in ("blue", "green")))
    single_side_effect_owner = (independent_journal
                                and summary.get("open_journal_data_fds") == []
                                and summary.get("imboy_journal_app_started") is False
                                and witnesses.get("journal_restarted") is False
                                and summary.get("journal_restarted") is False)
    nginx_cutover = (green_readyz and switchback_readyz
                     and witnesses.get("nginx_master_unchanged") is True
                     and summary.get("nginx_master_unchanged") is True
                     and summary.get("cutover_all_200") is True
                     and summary.get("cross_slot_stored_once") is True)
    drain_observed = (len(drains) == 2 * len(rounds)
                      and all(all(item.get(key) is True for key in DRAIN_FLAGS) for item in drains)
                      and all(drain_flags[key] is True for key in drain_flags))
    diagnostic_only = not (receipt.get("stage") == DUALSLOT_STAGE
                           and (receipt.get("verdict"), receipt.get("kind")) in VERDICT_KINDS)
    same_package_sequential_restart = not (
        receipt.get("cutover_attempted") is True
        and receipt.get("journal_stopped_or_restarted_during_rehearsal") is False)
    prep.require(dual_artifact_blue_green and independent_journal and nginx_cutover and drain_observed
                 and single_side_effect_owner and not diagnostic_only
                 and not same_package_sequential_restart,
                 "rehearsal observations do not support the formal blue-green flags")

    loaded = witnesses["journal_machine_version_loaded"]
    candidate_release = {"release_tar_sha256": candidate["archive_sha256"],
                         "release_beam_sha256": dict(candidate["archive_beam_sha256"])}
    artifacts = {}
    for label, (head, tree) in (("blue", (blue_sha, blue_tree)), ("green", (green_sha, green_tree))):
        open_fds = slots[label].get("open_journal_data_fds")
        entry = {"backend_head": head, "backend_tree": tree,
                 "single_side_effect_owner": (open_fds == []
                                              and slots[label].get("imboy_journal_app_started") is False),
                 "app_journal_data_dir_open": bool(open_fds)}
        if (head, tree) == (prep.BACKEND, prep.TREE):
            entry.update(candidate_release)
        artifacts[label] = entry

    doc = {
        "stage": STAGE, "verdict": "PASS",
        "diagnostic_only": diagnostic_only,
        "same_package_sequential_restart": same_package_sequential_restart,
        "dual_artifact_blue_green": dual_artifact_blue_green, "independent_journal": independent_journal,
        "nginx_cutover": nginx_cutover, "drain_observed": drain_observed,
        "single_side_effect_owner": single_side_effect_owner,
        "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
        "candidate": {"tar_sha256": candidate["archive_sha256"],
                      "beam_sha256": dict(candidate["archive_beam_sha256"])},
        "artifacts": artifacts,
        "pg_container_id": pg["container_id"], "pg_system_identifier": str(pg["system_identifier"]),
        "journal_loaded_machine_version": MACHINE_VERSION,
        "journal_effective_machine_version": MACHINE_VERSION,
        "switch": {"blue_identity": blue_identity, "green_identity": green_identity,
                   "node": slots["green"]["node"], "rounds": len(rounds),
                   "green_readyz": green_readyz, "green_binding": green_binding,
                   "switchback_readyz": switchback_readyz,
                   "pg_postmaster_unchanged": pg_postmaster_unchanged, "drain": drain_flags},
        "a2_send": a2, "a3_idempotent": a3, "a4_ack_projection": a4,
        "journal_pin": {"upgraded": loaded > MACHINE_VERSION,
                        "rolled_back": loaded < MACHINE_VERSION,
                        "server_id_unchanged": (witnesses.get("journal_server_id_unchanged") is True
                                                and witnesses.get("journal_pid_unchanged") is True)},
        "own_01_16": owner["status"],
        "single_projection_owner_status": owner["status"],
        "source_receipt_verdict": receipt["verdict"],
    }
    formal.validate_bluegreen(doc, candidate, pg)
    return doc


def public_projection(doc):
    """Bounded public subset for evidence upload (no private paths)."""
    return {"stage": doc["stage"], "verdict": doc["verdict"],
            "backend_head": doc["backend_head"], "backend_tree": doc["backend_tree"],
            "journal_head": doc["journal_head"],
            "candidate": {"tar_sha256": doc["candidate"]["tar_sha256"]},
            "journal_loaded_machine_version": doc["journal_loaded_machine_version"],
            "journal_effective_machine_version": doc["journal_effective_machine_version"],
            "a2_a3_a4": "PASS", "blue_green_rollback": "PASS",
            "own_01_16": doc["own_01_16"],
            "rounds": doc["switch"]["rounds"],
            "artifacts": {slot: {"backend_head": art["backend_head"],
                                 "backend_tree": art["backend_tree"]}
                          for slot, art in doc["artifacts"].items()}}


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("receipt", "native", "owned", "out"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--public-out", type=Path)
    args = parser.parse_args(argv)
    os.umask(0o077)
    receipt = json.loads(prep.regular(args.receipt).read_text())
    native = json.loads(prep.regular(args.native).read_text())
    owned = args.owned.resolve()
    candidate = json.loads(prep.regular(owned / "candidate-binding.json").read_text())
    pg = json.loads(prep.regular(owned / "pg-prep-receipt.json").read_text())
    doc = build_proof(receipt, native, candidate, pg)
    prep.write_json(args.out, doc)
    if args.public_out is not None:
        prep.write_json(args.public_out, public_projection(doc))
    print(json.dumps({"stage": STAGE, "verdict": "PASS", "own_01_16": doc["own_01_16"],
                      "rounds": doc["switch"]["rounds"]}, sort_keys=True))
    return 0


if __name__ == "__main__":
    sys.exit(main())
