"""Sequential-restart diagnostic collector for the native lab.

The reviewed user-invisible release semantics (single Journal side-effect
owner, no second Journal data-dir opener, pinned Journal across switch-back)
observed through the owned lab units; business entry proofs run only through
the stock controller primitives. Nothing here relaxes or re-implements any
controller assertion.

This drill stops one fresh unit before starting another against the same
rendered release, the same BEAM node, the same HTTP port and the same Journal
data directory. It is diagnostic only: it can never attest formal blue-green
(A2/A3/A4 PASS, dual-artifact cutover, independent journals or the formal
window). PROOF is reserved for the master gate and never written here.
"""
import asyncio, json, re, time
from pathlib import Path
import prepare_v53 as prep

PROOF = "bluegreen-proof.private.json"          # RESERVED: never written by this module
DIAGNOSTIC = "bluegreen-diagnostic.private.json"
FAILURE = "bluegreen-failure.private.json"
STAGE = "PG30_SAME_PACKAGE_BLUEGREEN"           # formal gate stage, never emitted here
DIAGNOSTIC_STAGE = "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC"
MACHINE_VERSION = 62
CATCHUP_BUDGET_S = 600.0
UNIT_RE = re.compile(r"pg30-[0-9a-f]{16}\.service")
IDENTITY_RE = re.compile(r"pg30-[0-9a-f]{16}\.service:[0-9]{4,5}")
NODE_RE = re.compile(r"pg30v53_[0-9a-f]{12}@127\.0\.0\.1")
MID_RE = re.compile(r"[A-Za-z0-9._-]{1,100}")
FAILURE_PHASES = frozenset({"witness", "switch_green", "switch_back", "business_proofs", "receipt"})
REPLY_TIMEOUT_S = 30.0
CATCHUP_POLL_S = 0.25
ATTEMPTS = 2
FRAME_DIR = "bluegreen-frames.private"
CONTENT = "bluegreen same-package business entry proof"
LOGICAL_SLOTS = {"blue": "blue", "green": "green", "switchback": "blue"}
INSTANCE_IDENTITY = {"fresh_unit_name_per_launch": True, "all_unit_names_distinct": True,
                     "single_active_owner_at_a_time": True, "shared_node_and_port": True}
DIAGNOSTIC_KEYS = frozenset({"stage", "verdict", "diagnostic_only", "same_package_sequential_restart",
                             "dual_artifact_blue_green", "independent_journal", "nginx_cutover",
                             "drain_observed", "a2_a3_a4", "blue_green_rollback", "formal_pg30",
                             "backend_head", "backend_tree", "journal_head", "candidate",
                             "pg_container_id", "pg_system_identifier", "journal_loaded_machine_version",
                             "journal_effective_machine_version", "logical_slots", "instances",
                             "instance_identity", "switch", "pg_postmaster_unchanged",
                             "diagnostic_business_entry", "journal_pin"})
INSTANCE_KEYS = frozenset({"blue_unit", "green_unit", "switchback_unit", "port", "node"})
SWITCH_KEYS = frozenset({"blue_identity", "green_identity", "switchback_identity", "node",
                         "green_readyz", "green_binding", "switchback_readyz",
                         "pg_postmaster_unchanged"})
BUSINESS_KEYS = frozenset({"send_attempts", "stored_copies", "catchup_wall_s"})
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


def _unit(unit):
    prep.require(isinstance(unit, str) and bool(UNIT_RE.fullmatch(unit)),
                 "bluegreen unit identity escapes its bounded shape")
    return unit


def _identity(unit, port):
    _unit(unit)
    value = str(unit) + ":" + str(port)
    prep.require(bool(IDENTITY_RE.fullmatch(value)), "bluegreen unit identity escapes its bounded shape")
    return value


def _flags(value, expected, label):
    prep.require(isinstance(value, dict) and set(value) == set(expected)
                 and all(value[key] is flag for key, flag in expected.items()), label)
    return dict(value)


def _witness(ctx):
    witness = ctx.journal_witness()
    prep.require(isinstance(witness, tuple) and len(witness) == 2
                 and type(witness[0]) is int and type(witness[1]) is int
                 and witness == (MACHINE_VERSION, MACHINE_VERSION),
                 "Journal machine version witness is not pinned at the frozen machine version")
    return witness


def _switch(ctx, from_unit, label, bind_msg, observed):
    # The real launcher mints a fresh unit name on every start; stop the
    # current owner first and never reuse any unit seen in this drill.
    ctx.stop_unit(from_unit)
    unit = _unit(ctx.start_unit(label))
    prep.require(unit != from_unit and unit not in observed,
                 "bluegreen switch did not launch a fresh unit identity")
    observed.add(unit)
    prep.require(ctx.bind() == ctx.seen, bind_msg)
    return unit


def validate_diagnostic(doc):
    """Accept only the bounded sequential-restart diagnostic schema; return a CI projection."""
    prep.require(isinstance(doc, dict) and set(doc) == DIAGNOSTIC_KEYS,
                 "unexpected sequential-restart diagnostic schema")
    prep.require(doc["stage"] == DIAGNOSTIC_STAGE and doc["verdict"] == "DIAGNOSTIC_ONLY" and
                 doc["diagnostic_only"] is True and doc["same_package_sequential_restart"] is True and
                 doc["dual_artifact_blue_green"] is False and doc["independent_journal"] is False and
                 doc["nginx_cutover"] is False and doc["drain_observed"] is False and
                 doc["a2_a3_a4"] == "NOT_ATTESTED" and doc["blue_green_rollback"] == "NOT_RUN" and
                 doc["formal_pg30"] == "NOT_RUN",
                 "sequential restart diagnostic cannot attest formal blue-green")
    prep.require(doc["backend_head"] == prep.BACKEND and doc["backend_tree"] == prep.TREE and
                 doc["journal_head"] == prep.JOURNAL,
                 "diagnostic binds a different backend or journal")
    seen = doc["candidate"]
    prep.require(isinstance(seen, dict) and set(seen) == {"tar_sha256", "beam_sha256"} and
                 type(seen["tar_sha256"]) is str and bool(prep.HEX64.fullmatch(seen["tar_sha256"])) and
                 isinstance(seen["beam_sha256"], dict) and bool(seen["beam_sha256"]) and
                 all(isinstance(name, str) and isinstance(value, str) and prep.HEX64.fullmatch(value)
                     for name, value in seen["beam_sha256"].items()),
                 "diagnostic candidate binding differs")
    prep.require(type(doc["pg_container_id"]) is str and bool(prep.HEX64.fullmatch(doc["pg_container_id"])) and
                 type(doc["pg_system_identifier"]) is str and doc["pg_system_identifier"].isdigit() and
                 type(doc["journal_loaded_machine_version"]) is int and
                 doc["journal_loaded_machine_version"] == MACHINE_VERSION and
                 type(doc["journal_effective_machine_version"]) is int and
                 doc["journal_effective_machine_version"] == MACHINE_VERSION,
                 "diagnostic PG or Journal machine version binding differs")
    prep.require(doc["logical_slots"] == LOGICAL_SLOTS,
                 "diagnostic logical slots are not the fixed slot labels")
    inst = doc["instances"]
    prep.require(isinstance(inst, dict) and set(inst) == INSTANCE_KEYS and
                 all(isinstance(inst[key], str) and bool(UNIT_RE.fullmatch(inst[key]))
                     for key in ("blue_unit", "green_unit", "switchback_unit")) and
                 len({inst["blue_unit"], inst["green_unit"], inst["switchback_unit"]}) == 3 and
                 type(inst["port"]) is int and 1000 <= inst["port"] <= 65535 and
                 isinstance(inst["node"], str) and bool(NODE_RE.fullmatch(inst["node"])),
                 "diagnostic instances do not carry three distinct bounded unit identities")
    units = {inst[key] for key in ("blue_unit", "green_unit", "switchback_unit")}
    prep.require(set(LOGICAL_SLOTS.values()).isdisjoint(units),
                 "diagnostic logical slots must not be confused with unit identities")
    _flags(doc["instance_identity"], INSTANCE_IDENTITY, "diagnostic instance identity semantics differ")
    switch = doc["switch"]
    prep.require(isinstance(switch, dict) and set(switch) == SWITCH_KEYS and
                 switch["blue_identity"] == _identity(inst["blue_unit"], inst["port"]) and
                 switch["green_identity"] == _identity(inst["green_unit"], inst["port"]) and
                 switch["switchback_identity"] == _identity(inst["switchback_unit"], inst["port"]) and
                 switch["node"] == inst["node"] and
                 switch["green_readyz"] is True and switch["green_binding"] is True and
                 switch["switchback_readyz"] is True and switch["pg_postmaster_unchanged"] is True and
                 doc["pg_postmaster_unchanged"] is True,
                 "diagnostic switch identities or bounded observations differ")
    entry = doc["diagnostic_business_entry"]
    prep.require(isinstance(entry, dict) and set(entry) == BUSINESS_KEYS and
                 type(entry["send_attempts"]) is int and entry["send_attempts"] == ATTEMPTS and
                 type(entry["stored_copies"]) is int and entry["stored_copies"] == 1 and
                 type(entry["catchup_wall_s"]) in (int, float) and
                 0.0 <= entry["catchup_wall_s"] <= CATCHUP_BUDGET_S,
                 "diagnostic business entry observation is not bounded")
    _flags(doc["journal_pin"], {"upgraded": False, "rolled_back": False,
                                "server_id_unchanged": True}, "diagnostic journal pin moved")
    return {"stage": DIAGNOSTIC_STAGE, "verdict": "DIAGNOSTIC_ONLY",
            "diagnostic_only": True, "same_package_sequential_restart": True,
            "dual_artifact_blue_green": False, "independent_journal": False,
            "nginx_cutover": False, "drain_observed": False,
            "a2_a3_a4": "NOT_ATTESTED", "blue_green_rollback": "NOT_RUN", "formal_pg30": "NOT_RUN",
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
            "journal_loaded_machine_version": MACHINE_VERSION,
            "journal_effective_machine_version": MACHINE_VERSION,
            "pg_postmaster_unchanged": True,
            "logical_slots": dict(LOGICAL_SLOTS), "instance_identity": dict(INSTANCE_IDENTITY),
            "instances": dict(inst)}


def attest(ctx):
    phase = "witness"
    try:
        node = str(ctx.cfg.node)
        port = ctx.port
        prep.require(bool(NODE_RE.fullmatch(node)) and type(port) is int and 1000 <= port <= 65535,
                     "bluegreen node or port identity escapes its bounded shape")
        blue_unit = _unit(ctx.unit)
        observed = {blue_unit}
        base_pm = str(ctx.postmaster()).strip()
        prep.require(bool(base_pm), "PG postmaster start time was not observed")
        w0 = _witness(ctx)
        phase = "switch_green"
        _identity(blue_unit, port)
        green_unit = _switch(ctx, blue_unit, "green",
                             "green instance does not bind the admitted candidate", observed)
        _identity(green_unit, port)
        w1 = _witness(ctx)
        phase = "switch_back"
        switchback_unit = _switch(ctx, green_unit, "blue",
                                  "blue instance does not bind the admitted candidate", observed)
        _identity(switchback_unit, port)
        w2 = _witness(ctx)
        prep.require(str(ctx.postmaster()).strip() == base_pm,
                     "PG postmaster restarted during the diagnostic drill")
        phase = "business_proofs"
        _, attempts, catchup = business_proofs(ctx.controller, ctx.cfg, ctx.root, ctx.tokens,
                                               ctx.signing_key, ctx.sql, ctx.group)
        phase = "receipt"
        doc = _receipt(ctx, w0, w1, w2, blue_unit, green_unit, switchback_unit, attempts, catchup)
        validate_diagnostic(doc)
        return doc
    except Exception:
        _fail(ctx, phase)
        raise


def _receipt(ctx, w0, w1, w2, blue_unit, green_unit, switchback_unit, attempts, catchup):
    prep.require(w0 == w1 == w2 == (MACHINE_VERSION, MACHINE_VERSION),
                 "Journal machine version witness drifted across the diagnostic drill")
    port = ctx.port
    node = str(ctx.cfg.node)
    blue = _identity(blue_unit, port)
    green = _identity(green_unit, port)
    switchback = _identity(switchback_unit, port)
    prep.require(attempts == ATTEMPTS, "diagnostic retry shape differs")
    catchup_wall_s = round(float(catchup), 3)
    prep.require(0.0 <= catchup_wall_s <= CATCHUP_BUDGET_S,
                 "diagnostic catch-up wall time escapes its reviewed budget")
    tar = ctx.candidate["archive_sha256"]
    prep.require(isinstance(tar, str) and bool(prep.HEX64.fullmatch(tar)),
                 "diagnostic candidate archive binding differs")
    beams = ctx.candidate["archive_beam_sha256"]
    prep.require(isinstance(beams, dict) and bool(beams)
                 and all(isinstance(name, str) and isinstance(value, str) and prep.HEX64.fullmatch(value)
                         for name, value in beams.items()), "diagnostic candidate BEAM manifest differs")
    container = ctx.pg["container_id"]
    prep.require(isinstance(container, str) and bool(prep.HEX64.fullmatch(container)),
                 "diagnostic PG container identity differs")
    identifier = str(ctx.pg["system_identifier"])
    prep.require(identifier.isdigit(), "diagnostic PG system identifier differs")
    return {"stage": DIAGNOSTIC_STAGE, "verdict": "DIAGNOSTIC_ONLY",
            "diagnostic_only": True, "same_package_sequential_restart": True,
            "dual_artifact_blue_green": False, "independent_journal": False,
            "nginx_cutover": False, "drain_observed": False,
            "a2_a3_a4": "NOT_ATTESTED", "blue_green_rollback": "NOT_RUN", "formal_pg30": "NOT_RUN",
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
            "candidate": {"tar_sha256": tar, "beam_sha256": beams},
            "pg_container_id": container, "pg_system_identifier": identifier,
            "journal_loaded_machine_version": w2[0], "journal_effective_machine_version": w2[1],
            "logical_slots": dict(LOGICAL_SLOTS),
            "instances": {"blue_unit": blue_unit, "green_unit": green_unit,
                          "switchback_unit": switchback_unit, "port": port, "node": node},
            "instance_identity": dict(INSTANCE_IDENTITY),
            "switch": {"blue_identity": blue, "green_identity": green,
                       "switchback_identity": switchback, "node": node,
                       "green_readyz": True, "green_binding": True, "switchback_readyz": True,
                       "pg_postmaster_unchanged": True},
            "pg_postmaster_unchanged": True,
            "diagnostic_business_entry": {"send_attempts": attempts, "stored_copies": 1,
                                          "catchup_wall_s": catchup_wall_s},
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
