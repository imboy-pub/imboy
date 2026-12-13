"""Check discovered wire action names against the reviewed per-action matrix."""
import argparse
import csv
import os
from pathlib import Path
import subprocess
import sys

CLASSES = {"durable", "ephemeral", "durable_or_ephemeral", "security_control", "sync_response"}

DELETE_ACTIONS = ["C2C_DEL_EVERYONE", "C2G_DEL_EVERYONE", "C2G_DEL_FOR_ME"]
CHANNEL_FEED_ACTIONS = [
    "channel_message_deleted", "channel_message_revoked",
    "channel_message_edited", "channel_message",
]
NOTICE_ACTIONS = [
    "channel_admin_added", "channel_admin_removed", "channel_admin_role_updated",
    "channel_deleted", "channel_message_deleted", "channel_message_revoked", "channel_message_edited", "channel_message",
    "moment_new", "moment_deleted", "moment_at", "schedule_remind", "group_notice_published",
    "group_dissolve", "group_member_leave", "group_member_tenure", "group_member_alias",
    "group_member_mute", "group_member_role", "group_transfer", "moment_comment",
    "apply_friend", "apply_friend_confirm", "channel_invitation_created", "group_edit",
]

# The scanner tags the incoming request at the two S2C dispatch calls.
# Their literal routes and replies are inventoried independently.
INBOUND = {
    ("src/logic/message_router_logic.erl#route_normal_message/5",
     'maps:get(<<"action">>, Data, <<>>)'),
}

# These exact expressions were traced through their producers/decoders. New
# dynamic expressions and new call sites require their own review.
REVIEW = {
    ("src/logic/msg_c2c_logic.erl#stage_and_send_c2c/11", "elib_cnv:safe_to_binary(StageError)"):
        ("sync_response", ["<StageError>"]),
    ("src/logic/user_server.erl#handle_cast/2", "ToState"):
        ("ephemeral", ["online", "hide", "busy", "away", "offline"]),
    ("src/msg_s2c_delete_projection.erl#project_verified/4", "Action"):
        ("durable", DELETE_ACTIONS),
    ("src/ds/channel_message_ds.erl#stage_message_notice/5", "Action"):
        ("durable", CHANNEL_FEED_ACTIONS),
    # feed_notice_details/4 maps the four committed feed kinds to these actions.
    ("src/ds/channel_message_ds.erl#stage_feed_notice/5", "Action"):
        ("durable", CHANNEL_FEED_ACTIONS),
    # The delete envelope consumes the committed Journal delete event.
    ("src/msg_journal_s2c_delete.erl#envelope/2", "Action"):
        ("durable", DELETE_ACTIONS),
    # Both notice paths call delivery_payload/3 before assembling the frame.
    ("src/msg_journal_s2c_delete_offline.erl#event_row/7", "Action"):
        ("durable", NOTICE_ACTIONS),
    ("src/msg_journal_s2c_notice.erl#deliver/2", "Action"):
        ("durable", NOTICE_ACTIONS),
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
        if wire.startswith("DURABLE:"):
            if classes.get(wire.removeprefix("DURABLE:")) != "durable":
                errors.append(f"{site}:{pos}: {wire}")
            continue
        if wire.startswith("INBOUND:") and (site, wire.removeprefix("INBOUND:")) in INBOUND:
            continue
        if wire.startswith("UNRESOLVED:"):
            key = (site, wire.removeprefix("UNRESOLVED:"))
            classified = REVIEW.get(key)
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
    backend = args.backend.resolve()
    env = os.environ.copy()
    # Preprocessing fallback must resolve include_lib in the Backend deps.
    deps = str(backend / "deps")
    existing_libs = env.get("ERL_LIBS")
    env["ERL_LIBS"] = os.pathsep.join([deps, existing_libs]) if existing_libs else deps
    scan = subprocess.run(["escript", str(scanner), str(backend)],
                          check=True, text=True, capture_output=True, env=env)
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
        elif wire.startswith("INBOUND:") and (site, wire.removeprefix("INBOUND:")) in INBOUND:
            print(f"reviewed_inbound {site}:{pos} {wire}")
    for issue in failures:
        print(issue)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
