#!/usr/bin/env python3
"""Validate the formal lane receipts and emit the bounded public verdict.

The formal lane (live_v53 --confirm-owned-formal-1800s) writes three private
receipts: the blue-green admission proof derived from the dual-slot rehearsal,
the fixed 95s short proof and the 1800s formal window proof. This module
re-validates all three against the same owned candidate/PG binding before any
PASS line can enter the public verdict. A diagnostic receipt, a missing proof
or a lane failure can never produce a PASS verdict.
"""
import argparse
import json
import os
import sys
import tempfile
from pathlib import Path

_HERE = Path(__file__).resolve().parent
if str(_HERE) not in sys.path:
    sys.path.insert(0, str(_HERE))

import bluegreen_proof_v53 as proof
import formal_v53 as formal
import prepare_v53 as prep
import short_v53 as short

FORMAL_OUTPUT = formal.FORMAL_OUTPUT
SHORT_OUTPUT = short.SHORT_OUTPUT
BLUEGREEN_OUTPUT = proof.OUTPUT
PUBLIC_FILES = {"formal": "formal-proof.json", "short": "short-proof.json",
                "bluegreen": "bluegreen-proof.json"}
VERDICT = "verdict.txt"
HEX64 = prep.HEX64
PASS_KEYS = ("phase1_live_readiness", "short_window", "negative_controls", "formal_pg30",
             "blue_green_rollback", "a2_a3_a4")
FAILURE_LINES = ("phase1_live_readiness=FAIL", "short_window=NOT_RUN", "negative_controls=NOT_RUN",
                 "formal_pg30=NOT_RUN", "blue_green_rollback=NOT_RUN", "a2_a3_a4=NOT_ATTESTED",
                 "formal_lane=FAIL")


def _seconds(value, low, high):
    return (type(value) in (int, float) and low <= value <= high)


def validate_short(doc, candidate):
    prep.require(isinstance(doc, dict) and doc.get("stage") == "NATIVE_PHASE1_FIXED_95S_SHORT"
                 and doc.get("profile") == short.PROFILE and doc.get("verdict") == "PASS"
                 and doc.get("candidate") == {"tar_sha256": candidate["archive_sha256"],
                                              "beam_sha256": candidate["archive_beam_sha256"]}
                 and doc.get("backend_head") == prep.BACKEND and doc.get("backend_tree") == prep.TREE
                 and doc.get("journal_head") == prep.JOURNAL,
                 "short proof does not bind this candidate")
    prep.require(_seconds(doc.get("observed_unavailability_s"), short.OUTAGE_S, 120.0)
                 and _seconds(doc.get("observed_sql_recovery_s"), short.OUTAGE_S, 120.0)
                 and doc["observed_sql_recovery_s"] >= doc["observed_unavailability_s"]
                 and _seconds(doc.get("pg_ready_to_reconcile_s"), 0.0, formal.PROJECTION_BUDGET_S)
                 and doc.get("planned_business_units") == short.BUSINESS_UNITS
                 and doc.get("observed_business_units") == short.BUSINESS_UNITS
                 and doc.get("planned_primary_sends") == short.PRIMARY_SENDS
                 and doc.get("observed_primary_sends") == short.PRIMARY_SENDS
                 and doc.get("observed_live_ws_devices") == 4
                 and doc.get("observed_online_and_offline_devices") == 5
                 and doc.get("offline_ack_replay") is True
                 and isinstance(doc.get("stock_receipt_sha256"), str)
                 and bool(HEX64.fullmatch(doc["stock_receipt_sha256"])),
                 "short proof is not the fixed reviewed 95s window")
    return {"stage": doc["stage"], "profile": short.PROFILE, "verdict": "PASS",
            "observed_unavailability_s": round(float(doc["observed_unavailability_s"]), 3),
            "observed_sql_recovery_s": round(float(doc["observed_sql_recovery_s"]), 3),
            "pg_ready_to_reconcile_s": round(float(doc["pg_ready_to_reconcile_s"]), 3),
            "planned_business_units": short.BUSINESS_UNITS,
            "observed_business_units": short.BUSINESS_UNITS,
            "planned_primary_sends": short.PRIMARY_SENDS,
            "observed_primary_sends": short.PRIMARY_SENDS,
            "observed_live_ws_devices": 4, "observed_online_and_offline_devices": 5,
            "offline_ack_replay": True,
            "stock_receipt_sha256": doc["stock_receipt_sha256"],
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL}


def validate_formal(doc, candidate, gate):
    prep.require(isinstance(doc, dict) and doc.get("stage") == "PG30_FORMAL_LONG_WINDOW"
                 and doc.get("profile") == formal.PROFILE
                 and doc.get("outage_planned_seconds") == formal.OUTAGE_S
                 and _seconds(doc.get("outage_confirmed_seconds"), formal.OUTAGE_S, 2 * formal.OUTAGE_S)
                 and _seconds(doc.get("outage_measured_seconds"), formal.OUTAGE_S, 2 * formal.OUTAGE_S)
                 and doc["outage_measured_seconds"] >= doc["outage_confirmed_seconds"]
                 and _seconds(doc.get("projection_catchup_wall_s"), 0.0, formal.PROJECTION_BUDGET_S)
                 and doc.get("lease_check_1800s_continuity") == "VERIFIED"
                 and type(doc.get("planned_total")) is int and doc["planned_total"] > 0
                 and type(doc.get("actual_sent_total")) is int and doc["actual_sent_total"] > 0
                 and doc.get("negative_controls") == "PASS" and doc.get("short_window") == "PASS"
                 and doc.get("rtc_sidecar") == "PASS"
                 and doc.get("a2_a3_a4") == gate["a2_a3_a4"] == "PASS"
                 and doc.get("blue_green_rollback") == gate["blue_green_rollback"] == "PASS"
                 and doc.get("backend_head") == prep.BACKEND and doc.get("backend_tree") == prep.TREE
                 and doc.get("journal_head") == prep.JOURNAL
                 and doc.get("candidate") == {"tar_sha256": candidate["archive_sha256"]},
                 "formal window proof does not attest the 1800s verdict")
    receipts = doc.get("negative_receipts")
    prep.require(isinstance(receipts, dict) and set(receipts) == set(formal.NEGATIVES)
                 and all(isinstance(v, str) and bool(HEX64.fullmatch(v)) for v in receipts.values()),
                 "negative control receipts are incomplete")
    for key in ("short_receipt_sha256", "rtc_receipt_sha256", "stock_receipt_sha256"):
        prep.require(isinstance(doc.get(key), str) and bool(HEX64.fullmatch(doc[key])),
                     f"formal proof {key} is missing")
    return {"stage": doc["stage"], "profile": formal.PROFILE, "verdict": "PASS",
            "outage_planned_seconds": formal.OUTAGE_S,
            "outage_confirmed_seconds": round(float(doc["outage_confirmed_seconds"]), 3),
            "outage_measured_seconds": round(float(doc["outage_measured_seconds"]), 3),
            "projection_catchup_wall_s": round(float(doc["projection_catchup_wall_s"]), 3),
            "planned_total": doc["planned_total"], "actual_sent_total": doc["actual_sent_total"],
            "lease_check_1800s_continuity": "VERIFIED",
            "negative_controls": "PASS", "short_window": "PASS", "rtc_sidecar": "PASS",
            "a2_a3_a4": "PASS", "blue_green_rollback": "PASS",
            "candidate": {"tar_sha256": candidate["archive_sha256"]},
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
            "negative_receipts": dict(sorted(receipts.items())),
            "short_receipt_sha256": doc["short_receipt_sha256"],
            "rtc_receipt_sha256": doc["rtc_receipt_sha256"],
            "stock_receipt_sha256": doc["stock_receipt_sha256"]}


def build_verdict(short_doc, formal_doc, bg_doc, candidate, pg):
    """Re-validate all three receipts; return (verdict map, bounded public docs)."""
    gate = formal.validate_bluegreen(bg_doc, candidate, pg)
    short_public = validate_short(short_doc, candidate)
    formal_public = validate_formal(formal_doc, candidate, gate)
    own = bg_doc.get("own_01_16")
    prep.require(own in ("ATTESTED", "NOT_ATTESTED"), "OWN-01..16 status is not observed")
    verdict = {"phase1_live_readiness": "PASS", "short_window": "PASS", "negative_controls": "PASS",
               "formal_pg30": "PASS", "blue_green_rollback": "PASS", "a2_a3_a4": "PASS",
               "own_01_16": own}
    return verdict, {"short": short_public, "formal": formal_public,
                     "bluegreen": proof.public_projection(bg_doc)}


def verdict_text(verdict, digests):
    lines = [f"{key}={verdict[key]}" for key in PASS_KEYS]
    lines.append("own_01_16=" + verdict["own_01_16"])
    for name in ("formal", "short", "bluegreen"):
        lines.append(f"{name}_receipt_sha256={digests[name]}")
    return "\n".join(lines) + "\n"


def failure_text():
    return "\n".join(FAILURE_LINES) + "\n"


def write_public_file(target, text):
    """Atomically publish a validated public artifact into the evidence dir.

    Step 16 already writes bluegreen-proof.json into the same directory via
    exclusive O_EXCL creation; atomic replacement keeps one consistent public
    copy without ever truncating or failing on a pre-existing file.
    """
    fd, tmp = tempfile.mkstemp(dir=str(target.parent), prefix=f".{target.name}.", suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as output:
            output.write(text)
        os.replace(tmp, target)
    except BaseException:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise


def write_public_json(target, doc):
    write_public_file(target, json.dumps(doc, indent=2, sort_keys=True) + "\n")


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--owned", type=Path, required=True)
    parser.add_argument("--evidence", type=Path, required=True)
    parser.add_argument("--lane-rc", type=int, required=True)
    for name in ("short", "formal", "bluegreen"):
        parser.add_argument("--" + name, type=Path)
    args = parser.parse_args(argv)
    os.umask(0o077)
    evidence = args.evidence.resolve(strict=True)
    verdict_path = evidence / VERDICT
    if args.lane_rc != 0:
        write_public_file(verdict_path, failure_text())
        print(failure_text(), end="")
        return 2
    try:
        owned = args.owned.resolve(strict=True)
        candidate = json.loads(prep.regular(owned / "candidate-binding.json").read_text())
        pg = json.loads(prep.regular(owned / "pg-prep-receipt.json").read_text())
        docs = {}
        for name, path in (("short", args.short), ("formal", args.formal), ("bluegreen", args.bluegreen)):
            prep.require(path is not None, f"missing {name} receipt input")
            docs[name] = json.loads(prep.regular(path).read_text())
        verdict, public = build_verdict(docs["short"], docs["formal"], docs["bluegreen"], candidate, pg)
        digests = {}
        for name, doc in public.items():
            target = evidence / PUBLIC_FILES[name]
            write_public_json(target, doc)
            digests[name] = prep.digest(target)
        write_public_file(verdict_path, verdict_text(verdict, digests))
        print(verdict_text(verdict, digests), end="")
        return 0
    except (ValueError, OSError, KeyError, TypeError):
        # Fail closed: never publish a PASS line from an invalid or partial lane.
        write_public_file(verdict_path, failure_text())
        print(failure_text(), end="")
        return 2


if __name__ == "__main__":
    sys.exit(main())
