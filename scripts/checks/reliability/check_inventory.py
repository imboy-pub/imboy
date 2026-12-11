"""Check discovered wire action names against the reviewed per-action matrix."""
import argparse
import csv
from pathlib import Path
import subprocess
import sys

CLASSES = {"durable", "ephemeral", "durable_or_ephemeral", "security_control", "sync_response"}


# These exact expressions were traced through their producers/decoders. New
# dynamic expressions and new call sites require their own review.
REVIEW = {
    ("src/logic/msg_c2c_logic.erl#stage_and_send_c2c/11", "elib_cnv:safe_to_binary(StageError)"):
        ("sync_response", ["<StageError>"]),
    ("src/logic/user_server.erl#handle_cast/2", "ToState"):
        ("ephemeral", ["online", "hide", "busy", "away", "offline"]),
    ("src/msg_s2c_delete_projection.erl#project_verified/4", "Action"):
        ("durable", ["C2C_DEL_EVERYONE", "C2G_DEL_EVERYONE", "C2G_DEL_FOR_ME"]),
}

def verify(rows, sites):
    errors = []
    names = set()
    for row in rows:
        action = row["action"]
        if not action or action in names or row["class"] not in CLASSES or not all(row.values()):
            errors.append(f"invalid action row {action!r}")
        names.add(action)
    if not names or not sites:
        errors.append("missing matrix or production sites")
    classes = {r["action"]: r["class"] for r in rows}
    for line in sites:
        site, pos, wire = line.split("\t")
        if wire.startswith("UNRESOLVED:"):
            classified = REVIEW.get((site, wire.removeprefix("UNRESOLVED:")))
            if classified and all(classes.get(a) == classified[0] for a in classified[1]):
                continue
        if wire not in names:
            errors.append(f"{site}:{pos}: {wire}")
    return errors


def main():
    p = argparse.ArgumentParser()
    p.add_argument("backend", type=Path)
    p.add_argument("matrix", type=Path)
    args = p.parse_args()
    scanner = Path(__file__).with_name("scan_s2c.escript")
    scan = subprocess.run(["escript", str(scanner), str(args.backend.resolve())],
                          check=True, text=True, capture_output=True)
    sites = scan.stdout.splitlines()
    with args.matrix.open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream, delimiter="\t"))
    failures = verify(rows, sites)
    print(f"matrix_rows={len(rows)} observed_sites={len(sites)} unresolved_or_invalid={len(failures)}")
    for line in sites:
        site, pos, wire = line.split("\t")
        classification = REVIEW.get((site, wire.removeprefix("UNRESOLVED:"))) if wire.startswith("UNRESOLVED:") else None
        if classification:
            print(f"reviewed_dynamic {site}:{pos} {wire} -> {classification}")
    for issue in failures:
        print(issue)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
