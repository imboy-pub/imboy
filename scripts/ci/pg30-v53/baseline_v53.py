"""Diagnose the stock phase1 baseline on an owned fixture, without an outage."""

import asyncio
import time
from pathlib import Path

import prepare_v53 as prep

REF = "refs/heads/ci/pg30-v53-x64-20261224-baseline"
OUTPUT = "baseline-diagnostic.private.json"
STAGE = "NATIVE_PHASE1_BASELINE_DIAGNOSTIC"
ROLES = ("alice", "bob", "carol", "dave")
PEERS = ROLES[:2]
FAMILIES = {"action": 2, "c2c": 4, "c2g": 3, "control": 2, "device_ack": 3,
            "revoke_delete": 2, "s2c_notice": 2}
PHASE_S = 10
PROFILE = "short_rehearsal"
PREHEAT_TIMES = ("NOT_RUN", "LT_2S", "2_TO_5S", "5_TO_10S", "GE_10S")
UNIT_STATES = ("NOT_STARTED", "PENDING", "ERROR", "UNSENT", "WRONG_RESULT", "EXPECTED")
REPLIES = ("NOT_OBSERVED", "MISMATCH", "EXPECTED")
OUTCOMES = ("CLIENT_CONNECT", "PREHEAT", "PONG", "BUSINESS_UNIT", "BASELINE_MET")
# Frozen plans sort units before assigning the diagnostic family ordinal.
CONTROL_IDS = ("non_author_delete", "revoked_member_c2g_send")
CONTROL_NO_OBSERVATION = ("NOT_OBSERVED", "NOT_OBSERVED")
CONTROL_KNOWN = {
    "no_reply_to_revoked_request": ("NO_REPLY", "NO_REPLY_OR_CLOSED"),
    "revoked_request_accepted": ("UNEXPECTED_ACCEPTANCE", "UNEXPECTED_ACCEPTANCE"),
}
CONTROL_EXPECTED = ("NO_ERROR", "EXPECTED_REFUSAL")
CONTROL_FIELDS = ("class", "reply")


def authorize(requested, env):
    chosen = env.get("GITHUB_REF") == REF
    prep.require(requested == chosen, "baseline diagnostic requires its own exact CI ref")
    if requested:
        prep.require(env.get("GITHUB_EVENT_NAME") == "push" and env.get("GITHUB_RUN_ATTEMPT") == "1",
                     "baseline diagnostic permits one first job on its dedicated ref")


def baseline_units(plan):
    units = [u for u in plan["units"] if u["phase"] == "baseline"]
    prep.require(plan["profile"] == PROFILE and plan["outage_seconds"] == 95
                 and plan["phase_offsets_s"]["baseline"] == [-PHASE_S, 0]
                 and plan["preheat_c2c_leases"] is True and plan["heartbeat_interval_s"] == 5
                 and len({u["unit_key"] for u in units}) == len(units) == sum(FAMILIES.values())
                 and all(-PHASE_S <= u["planned_offset_s"] < 0 for u in units)
                 and {f: sum(u["family"] == f for u in units) for f in FAMILIES} == FAMILIES
                 and tuple(u.get("control_id") for u in units if u["family"] == "control") == CONTROL_IDS,
                 "frozen baseline contract changed")
    return units


def observe_control(row):
    # Completed stock result only. Do not inspect replies or keep error text.
    errors = row.get("errors", ())
    if not errors and row.get("rejected") is True:
        return CONTROL_EXPECTED
    if len(errors) == 1 and isinstance(errors[0], str):
        known = CONTROL_KNOWN.get(errors[0])
        if known is not None:
            return known
        if errors[0].startswith("exception:"):
            return ("EXECUTION_EXCEPTION", "NOT_OBSERVED")
    return ("UNCLASSIFIED", "NOT_OBSERVED")


class Witness:
    """Keep stock predicate fields and one typed control observation in memory."""

    def __init__(self, units):
        self.keys = {u["unit_key"] for u in units}
        self.control_key = next(u["unit_key"] for u in units if u.get("control_id") == CONTROL_IDS[1])
        self.control = CONTROL_NO_OBSERVATION
        self.connected = dict.fromkeys(ROLES, False)
        self.preheat = dict.fromkeys(PEERS, "NOT_OBSERVED")
        self.pongs = dict.fromkeys(ROLES, "NOT_OBSERVED")
        self.started = set()
        self.finished = {}
        self.timing = "NOT_RUN"
        self.late_schedule = False
        self.sealed = False

    def emit(self, event, **row):
        if self.sealed:
            return
        if event == "baseline_heartbeat" and row.get("role") in ROLES:
            self.pongs[row["role"]] = "EXPECTED" if row.get("pong") is True else "MISMATCH"
        elif event == "unit_started" and row.get("unit_key") in self.keys:
            self.started.add(row["unit_key"])
        elif event == "unit_finished" and row.get("unit_key") in self.keys:
            self.finished[row["unit_key"]] = dict(
                event=event, unit_key=row["unit_key"], accepted=row.get("accepted") is True,
                rejected=row.get("rejected") is True,
                sent_count=bool(row.get("sent_count")), errors=bool(row.get("errors")),
            )
            if row["unit_key"] == self.control_key:
                self.control = observe_control(row)

    def timing_at(self, elapsed, now, deadline):
        self.late_schedule = now >= deadline
        self.timing = ("GE_10S" if self.late_schedule else "LT_2S" if elapsed < 2
                       else "2_TO_5S" if elapsed < 5 else "5_TO_10S")

    def stock_rows(self):
        return ([dict(event="baseline_heartbeat", role=role, pong=state == "EXPECTED")
                 for role, state in self.pongs.items() if state != "NOT_OBSERVED"]
                + list(self.finished.values()))

    def units_report(self, units):
        index = dict.fromkeys(FAMILIES, 0)
        for u in units:
            family, key = u["family"], u["unit_key"]
            row = self.finished.get(key)
            state = ("PENDING" if key in self.started else "NOT_STARTED") if row is None else (
                "ERROR" if row["errors"] else "UNSENT" if not row["sent_count"] else
                "EXPECTED" if row["rejected" if family == "control" else "accepted"] else "WRONG_RESULT")
            yield dict(family=family, index=index[family], state=state)
            index[family] += 1


def outcome(connection, preheat, pongs, units):
    if not all(connection.values()):
        return "CLIENT_CONNECT"
    if set(preheat.values()) != {"EXPECTED"}:
        return "PREHEAT"
    if set(pongs.values()) != {"EXPECTED"}:
        return "PONG"
    if any(row["state"] != "EXPECTED" for row in units):
        return "BUSINESS_UNIT"
    return "BASELINE_MET"


def receipt(witness, units, outcome_stock):
    rows = list(witness.units_report(units))
    result = outcome(witness.connected, witness.preheat, witness.pongs, rows)
    if result != "CLIENT_CONNECT":
        prep.require((result == "BASELINE_MET") is outcome_stock,
                     "typed diagnostic contradicts the unmodified baseline predicate")
    return validate(dict(stage=STAGE, backend_head=prep.BACKEND, backend_tree=prep.TREE,
                         journal_head=prep.JOURNAL, window_s=PHASE_S, outcome=result,
                         connected=witness.connected, preheat=witness.preheat, pongs=witness.pongs,
                         preheat_elapsed=witness.timing, units_scheduled_after_window=witness.late_schedule,
                         business=rows, control1_detail={"name": CONTROL_IDS[1],
                                                        **dict(zip(CONTROL_FIELDS, witness.control))},
                         pg_lifecycle="UNCHANGED", short_outage="NOT_RUN",
                         formal_pg30="NOT_RUN"))


def validate(d):
    fixed = dict(stage=STAGE, backend_head=prep.BACKEND, backend_tree=prep.TREE,
                 journal_head=prep.JOURNAL, window_s=PHASE_S, pg_lifecycle="UNCHANGED",
                 short_outage="NOT_RUN", formal_pg30="NOT_RUN")
    extra = {"outcome", "connected", "preheat", "pongs", "preheat_elapsed",
             "units_scheduled_after_window", "business", "control1_detail"}
    prep.require(isinstance(d, dict) and set(d) == set(fixed) | extra
                 and all(d[k] == v for k, v in fixed.items())
                 and type(d["window_s"]) is int and type(d["units_scheduled_after_window"]) is bool
                 and d["outcome"] in OUTCOMES and d["preheat_elapsed"] in PREHEAT_TIMES,
                 "invalid baseline diagnostic header")
    for field, roles in (("connected", ROLES), ("preheat", PEERS), ("pongs", ROLES)):
        row = d[field]
        prep.require(isinstance(row, dict) and set(row) == set(roles)
                     and all(type(v) is bool if field == "connected" else v in REPLIES
                             for v in row.values()), "invalid baseline role observations")
    pairs = {(f, i) for f, n in FAMILIES.items() for i in range(n)}
    business = d["business"]
    prep.require(isinstance(business, list) and len(business) == len(pairs),
                 "invalid baseline business observations")
    for row in business:
        prep.require(isinstance(row, dict) and set(row) == {"family", "index", "state"}
                     and isinstance(row["family"], str) and type(row["index"]) is int
                     and row["state"] in UNIT_STATES and (row["family"], row["index"]) in pairs,
                     "invalid baseline business observation")
        pairs.remove((row["family"], row["index"]))
    validate_control(d["control1_detail"], next(row["state"] for row in business
                                               if (row["family"], row["index"]) == ("control", 1)))
    prep.require(outcome(d["connected"], d["preheat"], d["pongs"], business) == d["outcome"]
                 and (d["preheat_elapsed"] == "NOT_RUN") is (d["outcome"] == "CLIENT_CONNECT")
                 and (not d["units_scheduled_after_window"] or d["preheat_elapsed"] == "GE_10S"),
                 "inconsistent baseline diagnostic")
    return d


def validate_control(detail, state):
    prep.require(isinstance(detail, dict) and set(detail) == {"name", *CONTROL_FIELDS}
                 and detail["name"] == CONTROL_IDS[1], "invalid control observation keys")
    witness = tuple(detail[key] for key in CONTROL_FIELDS)
    if state in ("NOT_STARTED", "PENDING"):
        allowed = (CONTROL_NO_OBSERVATION,)
    elif state == "EXPECTED":
        allowed = (CONTROL_EXPECTED,)
    else:
        allowed = (("UNCLASSIFIED", "NOT_OBSERVED"),)
        if state == "ERROR":
            allowed += (*CONTROL_KNOWN.values(), ("EXECUTION_EXCEPTION", "NOT_OBSERVED"))
    prep.require(witness in allowed, "invalid control observation values")


def verify_unchanged(ctrl, cfg, sql, pg, initial):
    current = ctrl.docker_inspect(initial["Id"])
    ctrl.pg_container_identity(current, cfg.pg_container_id, cfg.pg_host, cfg.pg_port, cfg.pg_owner)
    old, now = initial["State"], current["State"]
    prep.require(old["Running"] is True and now["Running"] is True
                 and current["Id"] == initial["Id"] == pg["container_id"]
                 and old["StartedAt"] == now["StartedAt"] and now["Status"] == "running"
                 and current["RestartCount"] == initial["RestartCount"]
                 and sql.system_identity() == str(pg["system_identifier"]),
                 "baseline requires its original running authenticated PostgreSQL")


async def baseline(ctrl, cfg, plan, tokens, secret, raw_dir, units, witness, check_pg):
    """Only baseline stock operations are reachable. No controller run/outage task."""
    class ProbeClient(ctrl.WSClient):
        def raw_record(self, *_args, **_kwargs):
            pass  # stock protocol and in-memory matching, no raw transcript

    clients, tasks = {}, []
    try:
        for role in ROLES:
            item = tokens[role]
            client = ProbeClient(role, item["uid"], item["did"], item["token"], cfg.ws_url, raw_dir,
                                 signing_key=secret)
            clients[role] = client
            try:
                await client.connect()
                witness.connected[role] = True
            except Exception:
                pass  # fixed role boolean, never a raw exception or URL
        if not all(witness.connected.values()):
            return None
        now = time.time()
        prep.require(all(ctrl.decode_token_claims(tokens[r]["token"])["exp"] > now + 95 + 300
                         for r in ROLES), "baseline token ran out of the stock admission margin")

        # Mirror the frozen stock order: clock starts BEFORE both sequential
        # preheats. This entry observes that behavior without correcting it.
        start = time.monotonic()
        ctx = ctrl.RunCtx(cfg, plan, witness, clients, start + PHASE_S)
        ctx.phase_offsets = plan["phase_offsets_s"]
        for origin, peer in (PEERS, PEERS[::-1]):
            msg_id = "preheat-" + ctrl.sha_short(plan["run_id"], origin, peer, length=24)
            frame = {"id": msg_id, "type": "C2C", "from": str(ctrl.BODY_UID[origin]),
                     "to": str(ctrl.BODY_UID[peer]), "msg_type": "text", "action": "journal_c2c_lease",
                     "created_at": int(time.time() * 1000), "payload": {}}
            result, _ = await ctrl.req_reply(clients[origin], frame, msg_id, cfg.reply_timeout_s)
            witness.preheat[origin] = ("EXPECTED" if isinstance(result, dict)
                                       and result.get("type") == "C2C_SERVER_ACK" else "MISMATCH")
        scheduled_at = time.monotonic()
        witness.timing_at(scheduled_at - start, scheduled_at, ctx.t_stop)

        async def immediate_pongs():
            for client in clients.values():
                mark = client.mark()
                try:
                    await client.send("ping")
                    pong = await client.wait_for(lambda f: f.get("raw") == "pong", timeout=10.0, start=mark)
                    witness.emit("baseline_heartbeat", role=client.role, pong=bool(pong))
                except Exception:
                    pass  # stock writes no affirmative pong in this case

        async def run_unit(unit):
            await ctx.sleep_until(ctx.t_stop + float(unit["planned_offset_s"]))
            await ctrl.exec_unit(ctx, unit)

        stop_hb = asyncio.Event()
        tasks.extend(asyncio.create_task(ctrl.heartbeat_loop(ctx, client, 5, stop_hb))
                     for client in clients.values())
        pairs = [(r, str(tokens[r]["uid"]), tokens[r]["did"]) for r in ROLES]
        tasks.append(asyncio.create_task(ctrl.lease_probe_task(ctx, "baseline_before_outage", {}, pairs)))
        tasks.extend(asyncio.create_task(run_unit(u)) for u in units)
        tasks.append(asyncio.create_task(immediate_pongs()))
        await ctx.sleep_until(ctx.t_stop)
        # The stock gate inspects Docker/SQL identity after the clock and then
        # reads the ledger. Preserve that ordering without any lifecycle action.
        await asyncio.to_thread(check_pg)
        witness.sealed = True
        preheat_ok = set(witness.preheat.values()) == {"EXPECTED"}
        return ctrl.baseline_failure(plan, witness.stock_rows(), preheat_ok) is None
    finally:
        for task in tasks:
            task.cancel()
        await asyncio.gather(*tasks, return_exceptions=True)
        await asyncio.gather(*(client.close() for client in clients.values()))


def run(ctrl, cfg, pg, tokens):
    prep.require(cfg.profile == PROFILE and cfg.fault is None and cfg.sign_key_file
                 and not cfg.confirm_long_outage and not cfg.rtc_production_sidecar
                 and tuple(ctrl.ROLES) == ROLES and cfg.reply_timeout_s == 8.0,
                 "only stock signed short baseline settings are admissible")
    prep.require(ctrl.safe_endpoints(cfg) is None, "only the phase1 owned loopback profile is supported")
    secret = ctrl.fixture_signing_key(cfg.sign_key_file)
    prep.require(bool(secret), "baseline requires the private synthetic signer")
    sql = ctrl.PG(cfg.pg_host, cfg.pg_port, cfg.pg_user, cfg.pg_db, cfg.pg_password_file)
    initial, system = ctrl.find_pg_target(cfg, sql, False)
    prep.require(system == str(pg["system_identifier"]), "baseline fixture SQL identity mismatch")

    def check_pg():
        verify_unchanged(ctrl, cfg, sql, pg, initial)
    check_pg()
    directory = Path(cfg.run_dir)
    directory.mkdir(mode=0o700)
    plan = ctrl.build_plan(ctrl.load_json(Path(cfg.matrix)), PROFILE, cfg.run_id, cfg.group_id, cfg.run_dir)
    units = baseline_units(plan)
    witness = Witness(units)

    async def observed():
        return await asyncio.wait_for(baseline(ctrl, cfg, plan, tokens, secret, directory / "empty-private",
                                                units, witness, check_pg), timeout=90)
    met = asyncio.run(observed())
    check_pg()
    return receipt(witness, units, met)
