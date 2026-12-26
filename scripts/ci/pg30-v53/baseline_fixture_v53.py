"""Prepare the documented baseline-only membership on one owned synthetic group."""

import asyncio
import re
import secrets
import time

import prepare_v53 as prep

GROUP = 900500000001
USERS = (900101, 900102, 900103, 900104)
REMOVED = USERS[-1]
ACTIVE = USERS[:-1]
PROOF = "baseline-membership.private.json"
ROSTER_SQL = f"""
BEGIN READ ONLY;
SELECT c.cutover_epoch,
       array_to_string(ARRAY(SELECT k::bigint FROM jsonb_object_keys(c.member_baseline) AS members(k)
                             ORDER BY k::bigint), ','),
       array_to_string(ARRAY(SELECT g.user_id FROM public.group_member g
                             WHERE g.group_id=c.group_id AND g.status=1 AND g.role>=1
                               AND public.fn_msg_journal_c2g_current_member(g.group_id,g.user_id)
                             ORDER BY g.user_id), ',')
  FROM public.msg_journal_c2g_cutover c WHERE c.group_id={GROUP};
ROLLBACK;
"""


def projected_roster(sql):
    rows = sql(ROSTER_SQL).splitlines()
    prep.require(len(rows) == 1 and re.fullmatch(r"[1-9][0-9]{0,18}\|[0-9,]+\|[0-9,]*", rows[0]),
                 "malformed exact fixture membership readback")
    epoch, baseline, current = rows[0].split("|")
    return int(epoch), tuple(map(int, baseline.split(","))), tuple(map(int, current.split(","))) if current else ()


def journal_roster(erl, cfg, pg, env, cookie, epoch):
    # Fixed read-only MFA in the already-bound test node; no shell or dynamic
    # module/function input. Never publish the private node cookie or raw rows.
    prep.require(re.fullmatch(r"pg30v53_[a-f0-9]{12}@127\.0\.0\.1", cfg.node)
                 and re.fullmatch(r"pg30v53-act-[a-f0-9]{16}", pg["owner"])
                 and type(epoch) is int and 0 < epoch < 2**63
                 and re.fullmatch(r"[a-f0-9]{48}", cookie),
                 "membership readback must be bound to the synthetic loopback node")
    node = cfg.node
    tenant = pg["owner"]
    expression = f'''
    N = '{node}', Tenant = <<"{tenant}">>,
    {{ok, {{dedicated, Tenant}}}} = rpc:call(N, application, get_env, [imboy, journal_lease_tenant], 3000),
    lists:foreach(fun(U) ->
        case rpc:call(N, imboy_journal, group_member_status, [{GROUP}, Tenant, {epoch}, U, 3000], 4000) of
            {{ok, {{ok, S, V}}, _}} when (S =:= active orelse S =:= revoked),
                                      is_integer(V), V > 0 ->
                io:format("~B|~s|~B~n", [U, atom_to_list(S), V]);
            _ -> halt(2)
        end
    end, {list(USERS)}), halt(0).
    '''
    args = [str(erl), "-no_dot_erlang", "-noshell", "-start_epmd", "false",
            "-kernel", "inet_dist_use_interface", "{127,0,0,1}", "-name",
            f"pg30_roster_{secrets.token_hex(4)}@127.0.0.1", "-setcookie", cookie, "-eval", expression]
    out = prep.command(args, "safe owned Journal membership readback", env=env, timeout=20)
    rows = [re.fullmatch(r"([1-9][0-9]{0,18})\|(active|revoked)\|([1-9][0-9]{0,18})", l)
            for l in out.splitlines()]
    prep.require(len(rows) == len(USERS) and all(rows)
                 and tuple(int(m[1]) for m in rows) == USERS, "invalid Journal membership readback")
    return {int(m[1]): (m[2], int(m[3])) for m in rows}


# The prefix length is the number of contiguous successful observations,
# in the order defined by the before/after shape fields.
RECEIPT_PHASES = {
    "BEFORE_PG": ((0,), ("UNAVAILABLE", "SHAPE_MISMATCH")),
    "BEFORE_JOURNAL": ((1,), ("UNAVAILABLE", "SHAPE_MISMATCH")),
    "SELF_LEAVE": ((2,), ("UNAVAILABLE", "OPERATION_REFUSED")),
    "AFTER_PG": ((2, 3), ("UNAVAILABLE", "SHAPE_MISMATCH", "PROJECTION_TIMEOUT")),
    "AFTER_JOURNAL": ((4,), ("UNAVAILABLE", "SHAPE_MISMATCH")),
    "COMPLETE": ((5,), ("READY",)),
}


class FixtureRefused(ValueError):
    def __init__(self, classification):
        self.classification = classification
        super().__init__(classification)


def require(observed, classification):
    if not observed:
        raise FixtureRefused(classification)


def validate_receipt(record):
    prep.require(isinstance(record, dict) and set(record) == {"stage", "class", "before", "after"},
                 "invalid membership receipt keys")
    stage, classification = record["stage"], record["class"]
    prep.require(isinstance(stage, str) and stage in RECEIPT_PHASES
                 and isinstance(classification, str), "invalid membership receipt phase")
    before, after = record["before"], record["after"]
    prep.require(isinstance(before, dict) and set(before) == {"pg", "journal"}
                 and isinstance(after, dict) and set(after) == {"cutover", "pg", "journal"},
                 "invalid membership receipt shape keys")
    flags = [before["pg"], before["journal"], after["cutover"], after["pg"], after["journal"]]
    prep.require(all(type(v) is bool for v in flags), "receipt state must be boolean")
    observed = sum(flags)
    prefix_lengths, classes = RECEIPT_PHASES[stage]
    prep.require(flags == [True] * observed + [False] * (len(flags) - observed)
                 and observed in prefix_lengths and classification in classes
                 and (classification != "PROJECTION_TIMEOUT" or after["cutover"]),
                 "inconsistent membership receipt")
    return record


def prepare(read_sql, read_journal, self_leave, write_receipt):
    # False is not verified (a mismatch or a check not reached), not an
    # inference about an unread product state.
    record = {"stage": "BEFORE_PG", "class": "UNAVAILABLE",
              "before": {"pg": False, "journal": False},
              "after": {"cutover": False, "pg": False, "journal": False}}
    try:
        epoch, baseline, before = projected_roster(read_sql)
        require(baseline == before == USERS, "SHAPE_MISMATCH")
        record["before"]["pg"] = True
        record["stage"] = "BEFORE_JOURNAL"
        require(read_journal(epoch) == dict.fromkeys(USERS, ("active", 1)), "SHAPE_MISMATCH")
        record["before"]["journal"] = True
        record["stage"] = "SELF_LEAVE"
        self_leave()  # exactly once, by the synthetic active member themself
        record["stage"] = "AFTER_PG"
        deadline = time.monotonic() + 20
        while True:
            current_epoch, initial_baseline, current = projected_roster(read_sql)
            record["after"]["cutover"] = (current_epoch, initial_baseline) == (epoch, USERS)
            require(record["after"]["cutover"], "SHAPE_MISMATCH")
            if current == ACTIVE:
                break
            require(current == USERS, "SHAPE_MISMATCH")
            require(time.monotonic() < deadline, "PROJECTION_TIMEOUT")
            time.sleep(.25)
        record["after"]["pg"] = True
        record["stage"] = "AFTER_JOURNAL"
        expected = dict.fromkeys(ACTIVE, ("active", 1)) | {REMOVED: ("revoked", 2)}
        require(read_journal(epoch) == expected, "SHAPE_MISMATCH")
        record["after"]["journal"] = True
        record["stage"], record["class"] = "COMPLETE", "READY"
    except FixtureRefused as exc:
        record["class"] = exc.classification
        raise
    finally:
        # Persist exactly once, including failures. The underlying exception
        # remains private and is never copied to the public-safe receipt.
        write_receipt(validate_receipt(record))
    return record


def self_leave(ctrl, cfg, member, signing_key, empty_frames_dir):
    # This is the existing fixture member's authorized lifecycle, not the
    # negative control: do not send, retry, or construct any group message.
    prep.require(member["uid"] == REMOVED and member["did"] == "88014" and signing_key
                 and ctrl.safe_endpoints(cfg) is None, "only this synthetic member may leave this group")

    class SetupClient(ctrl.WSClient):
        def raw_record(self, *_args, **_kwargs):
            pass

    async def leave_once():
        client = SetupClient("dave", member["uid"], member["did"], member["token"], cfg.ws_url,
                             empty_frames_dir, signing_key=signing_key)
        try:
            await client.connect()
            mark = client.mark()
            await client.send("ping")
            prep.require(bool(await client.wait_for(lambda frame: frame.get("raw") == "pong",
                                                   timeout=8.0, start=mark)),
                         "ordinary synthetic member session did not become ready")
            status, obj, _ = await asyncio.to_thread(
                ctrl.http_json, cfg.http_base, "POST", "/api/v1/group_member/leave",
                member["token"], member["did"], {"gid": GROUP, "member_uids": [REMOVED]},
                signing_key=signing_key,
            )
            require(status == 200 and isinstance(obj, dict)
                    and type(obj.get("code")) is int and obj["code"] == 0, "OPERATION_REFUSED")
        finally:
            await client.close()
    asyncio.run(asyncio.wait_for(leave_once(), timeout=25))
