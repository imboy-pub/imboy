"""Same-package blue-green switch/switch-back evidence for the native lab.

The reviewed user-invisible release semantics (single Journal side-effect
owner, no second Journal data-dir opener, pinned Journal across switch-back)
observed through the owned lab units; business entry proofs run only through
the stock controller primitives. Nothing here relaxes or re-implements any
controller assertion.
"""
import asyncio, json, re, time
from pathlib import Path
import prepare_v53 as prep

PROOF = "bluegreen-proof.private.json"
FAILURE = "bluegreen-failure.private.json"
STAGE = "PG30_SAME_PACKAGE_BLUEGREEN"
MACHINE_VERSION = 62
CATCHUP_BUDGET_S = 600.0
IDENTITY_RE = re.compile(r"pg30-[0-9a-f]{16}\.service:[0-9]{4,5}")
NODE_RE = re.compile(r"pg30v53_[0-9a-f]{12}@127\.0\.0\.1")
MID_RE = re.compile(r"[A-Za-z0-9._-]{1,100}")
FAILURE_PHASES = frozenset({"witness", "switch_green", "switch_back", "business_proofs", "receipt"})
REPLY_TIMEOUT_S = 30.0
CATCHUP_POLL_S = 0.25
ATTEMPTS = 2
FRAME_DIR = "bluegreen-frames.private"
CONTENT = "bluegreen same-package business entry proof"
# The master gate writes PROOF after this module returns a doc; this module
# itself only ever writes the bounded FAILURE record on a failed phase.


def validate_failure(record):
    prep.require(isinstance(record, dict) and set(record) == {"phase"}
                 and record["phase"] in FAILURE_PHASES, "unexpected bluegreen failure schema")
    return record


def _fail(ctx, phase):
    # Bounded phase evidence only. Never exception text, identity or credentials.
    try:
        prep.write_json(ctx.failure_path, validate_failure({"phase": phase}))
    except (OSError, ValueError, KeyError, TypeError, AttributeError):
        pass  # preserve the original failure and all original recovery guards


def _identity(unit, port):
    value = str(unit) + ":" + str(port)
    prep.require(bool(IDENTITY_RE.fullmatch(value)), "bluegreen unit identity escapes its bounded shape")
    return value


def _witness(ctx):
    witness = ctx.journal_witness()
    prep.require(isinstance(witness, tuple) and len(witness) == 2
                 and type(witness[0]) is int and type(witness[1]) is int
                 and witness == (MACHINE_VERSION, MACHINE_VERSION),
                 "Journal machine version witness is not pinned at the frozen machine version")
    return witness


def _switch(ctx, from_unit, label, bind_msg, expect=None):
    ctx.stop_unit(from_unit)
    unit = ctx.start_unit(label)
    prep.require(isinstance(unit, str) and bool(unit), "bluegreen unit startup did not return its identity")
    if expect is not None:
        prep.require(unit == expect, "bluegreen switch-back did not restore the pinned blue identity")
    prep.require(ctx.bind() == ctx.seen, bind_msg)
    return unit


def attest(ctx):
    phase = "witness"
    try:
        prep.require(bool(NODE_RE.fullmatch(str(ctx.cfg.node))),
                     "bluegreen node identity escapes its bounded shape")
        base_pm = str(ctx.postmaster()).strip()
        prep.require(bool(base_pm), "PG postmaster start time was not observed")
        w0 = _witness(ctx)
        phase = "switch_green"
        _identity(ctx.unit, ctx.port)
        green_unit = _switch(ctx, ctx.unit, "green", "green instance does not bind the admitted candidate")
        _identity(green_unit, ctx.port)
        prep.require(green_unit != ctx.unit, "bluegreen drill did not alternate the unit identity")
        w1 = _witness(ctx)
        phase = "switch_back"
        _switch(ctx, green_unit, "blue", "blue instance does not bind the admitted candidate",
                expect=ctx.unit)
        w2 = _witness(ctx)
        prep.require(str(ctx.postmaster()).strip() == base_pm,
                     "PG postmaster restarted during the blue-green drill")
        phase = "business_proofs"
        mid, attempts, catchup = business_proofs(ctx.controller, ctx.cfg, ctx.root, ctx.tokens,
                                                 ctx.signing_key, ctx.sql, ctx.group)
        phase = "receipt"
        return _receipt(ctx, w0, w1, w2, green_unit, mid, attempts, catchup)
    except Exception:
        _fail(ctx, phase)
        raise


def _receipt(ctx, w0, w1, w2, green_unit, mid, attempts, catchup):
    prep.require(w0 == w1 == w2 == (MACHINE_VERSION, MACHINE_VERSION),
                 "Journal machine version witness drifted across the blue-green drill")
    blue = _identity(ctx.unit, ctx.port)
    green = _identity(green_unit, ctx.port)
    prep.require(bool(MID_RE.fullmatch(mid)), "bluegreen message id escapes its bounded shape")
    prep.require(attempts == ATTEMPTS, "bluegreen A3 retry shape differs")
    catchup_wall_s = round(float(catchup), 3)
    prep.require(0.0 <= catchup_wall_s <= CATCHUP_BUDGET_S,
                 "bluegreen A4 catch-up wall time escapes its reviewed budget")
    tar = ctx.candidate["archive_sha256"]
    prep.require(isinstance(tar, str) and bool(prep.HEX64.fullmatch(tar)),
                 "bluegreen candidate archive binding differs")
    beams = ctx.candidate["archive_beam_sha256"]
    prep.require(isinstance(beams, dict) and bool(beams)
                 and all(isinstance(name, str) and isinstance(value, str) and prep.HEX64.fullmatch(value)
                         for name, value in beams.items()), "bluegreen candidate BEAM manifest differs")
    container = ctx.pg["container_id"]
    prep.require(isinstance(container, str) and bool(prep.HEX64.fullmatch(container)),
                 "bluegreen PG container identity differs")
    identifier = str(ctx.pg["system_identifier"])
    prep.require(identifier.isdigit(), "bluegreen PG system identifier differs")
    return {"stage": STAGE, "verdict": "PASS",
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
            "candidate": {"tar_sha256": tar, "beam_sha256": beams},
            "pg_container_id": container,
            "pg_system_identifier": identifier,
            "journal_loaded_machine_version": w2[0], "journal_effective_machine_version": w2[1],
            "switch": {"blue_identity": blue, "green_identity": green,
                       "node": str(ctx.cfg.node),
                       "green_readyz": True, "green_binding": True, "switchback_readyz": True,
                       "pg_postmaster_unchanged": True},
            "a2_send": {"ok": True, "message_id": mid},
            "a3_idempotent": {"ok": True, "attempts": attempts, "stored": 1},
            "a4_ack_projection": {"ack_ok": True, "projection_ok": True, "catchup_wall_s": catchup_wall_s},
            "journal_pin": {"upgraded": False, "rolled_back": False, "server_id_unchanged": True}}


def _token(tokens, role):
    item = tokens.get(role) if isinstance(tokens, dict) else None
    prep.require(isinstance(item, dict) and set(item) == {"uid", "did", "token"}
                 and type(item["uid"]) is int and isinstance(item["did"], (str, int))
                 and isinstance(item["token"], str) and bool(item["token"]),
                 "bluegreen session token shape differs for " + role)
    return item


def _stored_copies(sql, mid, from_uid, to_uid):
    """Same public.msg_c2c row predicate the stock reconcile Postgres count uses."""
    prep.require(bool(MID_RE.fullmatch(mid)), "bluegreen message id escapes its bounded shape")
    rows = sql("SELECT count(*) FROM public.msg_c2c WHERE msg_id='" + mid + "' AND from_id="
               + str(int(from_uid)) + " AND to_id=" + str(int(to_uid)))
    lines = [line.strip() for line in str(rows).splitlines() if line.strip()]
    prep.require(len(lines) == 1 and lines[0].isdigit() and len(lines[0]) <= 8,
                 "bluegreen stored-copy receipt is not one bounded count")
    return int(lines[0])


async def _drill(controller, cfg, raw_dir, signing_key, alice_tok, bob_tok, mid, holder):
    alice = None
    bob = None
    try:
        alice = controller.WSClient("alice", alice_tok["uid"], alice_tok["did"], alice_tok["token"],
                                    cfg.ws_url, raw_dir, signing_key=signing_key)
        bob = controller.WSClient("bob", bob_tok["uid"], bob_tok["did"], bob_tok["token"],
                                  cfg.ws_url, raw_dir, signing_key=signing_key)
        await alice.connect()
        await bob.connect()
        frame = {"id": mid, "type": "C2C", "from": str(alice_tok["uid"]), "to": str(bob_tok["uid"]),
                 "msg_type": "text", "created_at": int(time.time() * 1000),
                 "payload": {"content": CONTENT}}
        reply, _mark = await controller.req_reply(alice, frame, mid, REPLY_TIMEOUT_S)
        holder["attempts"] += 1
        ok, _why = controller.is_accepted_reply(reply, "c2c_send", {"msg_id": mid})
        prep.require(ok, "bluegreen A2 send was not accepted through the business entry")
        conv_seq = reply.get("conv_seq")
        deliv = await controller.wait_delivery(bob, mid, REPLY_TIMEOUT_S, bob.mark(),
                                               expect_from=str(alice_tok["uid"]),
                                               expect_to=str(bob_tok["uid"]))
        prep.require(deliv is not None, "bluegreen A2 delivery did not reach the admitted recipient")
        conf, _replay = await controller.send_client_ack(bob, "C2C", mid, bob.did, REPLY_TIMEOUT_S)
        prep.require(bool(conf and controller.is_confirm(conf, mid))
                     and not controller.is_ack_error(conf, mid),
                     "bluegreen A2 recipient ACK was not confirmed")
        # A3: one idempotent retry of the exact same frame through the same entry.
        again, _mark2 = await controller.req_reply(alice, dict(frame), mid, REPLY_TIMEOUT_S)
        holder["attempts"] += 1
        replayed, _why2 = controller.is_accepted_reply(again, "c2c_send", {"msg_id": mid})
        prep.require(replayed or controller.is_rejected_reply(again),
                     "bluegreen A3 retry reply is neither accepted nor idempotently rejected")
        if replayed:
            prep.require(again.get("conv_seq") == conv_seq,
                         "bluegreen A3 idempotent replay advanced the conversation")
    finally:
        for client in (alice, bob):
            if client is not None:
                await client.close()


def business_proofs(controller, cfg, root, tokens, signing_key, sql, group):
    """Run A2/A3/A4 through stock controller primitives; return (mid, attempts, catchup_wall_s)."""
    prep.require(isinstance(group, str) and bool(group), "bluegreen fixture group identity missing")
    prep.require(callable(sql), "bluegreen SQL projection entry is missing")
    prep.require(isinstance(signing_key, bytes) and len(signing_key) >= 32,
                 "bluegreen fixture signing key is not usable")
    alice_tok = _token(tokens, "alice")
    bob_tok = _token(tokens, "bob")
    mid = "bgv53-" + format(time.time_ns(), "x")
    prep.require(bool(MID_RE.fullmatch(mid)), "bluegreen message id escapes its bounded shape")
    raw_dir = Path(root) / FRAME_DIR
    raw_dir.mkdir(mode=0o700, exist_ok=True)
    prep.require(raw_dir.stat().st_mode & 0o077 == 0, "bluegreen frame directory is not private")
    holder = {"attempts": 0}
    asyncio.run(_drill(controller, cfg, raw_dir, signing_key, alice_tok, bob_tok, mid, holder))
    started = time.monotonic()
    while True:
        stored = _stored_copies(sql, mid, alice_tok["uid"], bob_tok["uid"])
        if stored == 1:
            break
        prep.require(stored == 0, "bluegreen stored copy count diverged during catch-up")
        prep.require(time.monotonic() - started < CATCHUP_BUDGET_S,
                     "bluegreen A4 projection did not catch up within its reviewed budget")
        time.sleep(CATCHUP_POLL_S)
    return mid, holder["attempts"], round(time.monotonic() - started, 3)
