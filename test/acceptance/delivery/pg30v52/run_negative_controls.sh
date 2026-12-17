#!/usr/bin/env bash
# PG30 V5.2 S9 验收工具负对照（5 项，必须全部 FAIL 且触发指定失败条件）。
# 使用 negative_control 压缩档（仅工具自检，不作为产品验收/长窗证据）。
# 环境变量：PY（python 解释器，需 websockets+psycopg）、EV_DIR（输出目录）、
#           PG30V52_CONTAINER_ID（本车道 PG 容器全 ID，强制校验）。
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PY="${PY:-python3}"
EV_DIR="${EV_DIR:-/private/tmp/pg30v52-a5/evidence/negative-controls}"
CONTAINER="${PG30V52_CONTAINER:-pg30v52-a5-pg18}"
CID="${PG30V52_CONTAINER_ID:-$(docker inspect --format '{{.Id}}' "$CONTAINER")}"
PROFILE="${PG30V52_NEG_PROFILE:-negative_control}"
NODE="${PG30V52_NODE:-a5reky@127.0.0.1}"
RUN_SUFFIX="${PG30V52_NEG_SUFFIX:-$(date -u +%H%M%S)}"
mkdir -p "$EV_DIR"

run_case() {
  local name="$1" fault="$2" proj_timeout="${3:-30}"
  local rd="$EV_DIR/$name"
  rm -rf "$rd"
  set +e
  "$PY" "$HERE/pg30v52_controller.py" run \
    --profile "$PROFILE" --run-id "neg-$name-$RUN_SUFFIX" --run-dir "$rd" \
    --node "$NODE" --pg-container "$CONTAINER" --pg-container-id "$CID" \
    --fault "$fault" --projection-timeout-s "$proj_timeout" \
    > "$EV_DIR/$name.controller.out" 2>&1
  local rc=$?
  set -e
  printf '%s\t%s\t%s\n' "$name" "$fault" "$rc" >> "$EV_DIR/rc.tsv"
  echo "$name fault=$fault rc=$rc"
}

: > "$EV_DIR/rc.tsv"
run_case omit_sender 'omit-sender:alice'
run_case drop_family 'drop-family:c2g'
run_case drop_recipient_frames 'drop-recipient-frames:bob'
run_case wrong_checkpoint 'wrong-checkpoint' 4
run_case skip_sends 'skip-sends'

"$PY" - "$EV_DIR" <<'PY'
import json, os, sys
from pathlib import Path

ev = Path(sys.argv[1])
rcs = {}
for line in (ev / "rc.tsv").read_text().splitlines():
    name, fault, rc = line.split("\t")
    rcs[name] = {"fault": fault, "rc": int(rc)}

def load(rd, f):
    return json.loads((rd / f).read_text())

results = {}
failures = []

# 1) omit sender
r1 = ev / "omit_sender"
receipt = load(r1, "receipt.json")
ledger = [json.loads(l) for l in (r1 / "ledger.jsonl").read_text().splitlines() if l.strip()]
codes = {v["code"] for v in receipt["violations"]}
ok1 = (rcs["omit_sender"]["rc"] != 0 and "sender_or_recipient_not_started" in codes
       and not any(e["event"] == "pg_stop_command_started" for e in ledger))
results["omit_sender"] = {"rc": rcs["omit_sender"]["rc"], "verdict": receipt["verdict"],
                          "codes": sorted(codes), "outage_touched": False,
                          "pass": ok1}
if not ok1:
    failures.append("omit_sender")

# 2) drop family c2g
r2 = ev / "drop_family"
receipt = load(r2, "receipt.json")
codes = {v["code"] for v in receipt["violations"]}
c2g_viol = [v for v in receipt["violations"] if v.get("family") == "c2g"]
ok2 = (rcs["drop_family"]["rc"] != 0
       and {"actual_sends_zero", "accepted_below_expected"} <= codes
       and len(c2g_viol) > 0)
results["drop_family"] = {"rc": rcs["drop_family"]["rc"], "verdict": receipt["verdict"],
                          "codes": sorted(codes), "c2g_violations": len(c2g_viol),
                          "pass": ok2}
if not ok2:
    failures.append("drop_family")

# 3) terminal missing receive must be identified BEFORE recovery
r3 = ev / "drop_recipient_frames"
receipt = load(r3, "receipt.json")
ledger = [json.loads(l) for l in (r3 / "ledger.jsonl").read_text().splitlines() if l.strip()]
pre = [e for e in ledger if e["event"] == "pre_recovery_check"]
restart = [e for e in ledger if e["event"] == "pg_restart_command_started"]
pre_missing = len(pre[0].get("missing_deliveries", [])) if pre else 0
ordered = bool(pre and restart and pre[0]["seq"] < restart[0]["seq"])
codes = {v["code"] for v in receipt["violations"]}
ok3 = (rcs["drop_recipient_frames"]["rc"] != 0 and "message_missing" in codes
       and pre_missing > 0 and ordered)
results["drop_recipient_frames"] = {
    "rc": rcs["drop_recipient_frames"]["rc"], "verdict": receipt["verdict"],
    "codes": sorted(codes), "pre_recovery_missing": pre_missing,
    "pre_recovery_seq": pre[0]["seq"] if pre else None,
    "pg_restart_seq": restart[0]["seq"] if restart else None,
    "identified_before_recovery": ordered, "pass": ok3}
if not ok3:
    failures.append("drop_recipient_frames")

# 4) wrong checkpoint expectation
r4 = ev / "wrong_checkpoint"
receipt = load(r4, "receipt.json")
rec = load(r4, "reconcile.json")
codes = {v["code"] for v in receipt["violations"]}
ok4 = (rcs["wrong_checkpoint"]["rc"] != 0 and "recovery_projection_not_caught_up" in codes
       and rec["ok"] is False and rec.get("wrong_checkpoint_bias", 0) > 0)
results["wrong_checkpoint"] = {
    "rc": rcs["wrong_checkpoint"]["rc"], "verdict": receipt["verdict"],
    "codes": sorted(codes), "reconcile_ok": rec["ok"],
    "bias": rec.get("wrong_checkpoint_bias"), "pass": ok4}
if not ok4:
    failures.append("wrong_checkpoint")

# 5) connections only, no actual message accepted
r5 = ev / "skip_sends"
receipt = load(r5, "receipt.json")
ledger = [json.loads(l) for l in (r5 / "ledger.jsonl").read_text().splitlines() if l.strip()]
roles_connected = len([e for e in ledger if e["event"] == "role_connected"])
codes = {v["code"] for v in receipt["violations"]}
ok5 = (rcs["skip_sends"]["rc"] != 0 and receipt["actual_sent_total"] == 0
       and {"actual_sends_zero", "accepted_below_expected"} <= codes
       and roles_connected == 4)
results["skip_sends"] = {"rc": rcs["skip_sends"]["rc"], "verdict": receipt["verdict"],
                         "codes": sorted(codes), "roles_connected": roles_connected,
                         "actual_sent_total": receipt["actual_sent_total"], "pass": ok5}
if not ok5:
    failures.append("skip_sends")

summary = {"all_pass": not failures, "failures": failures, "cases": results}
(ev / "summary.json").write_text(json.dumps(summary, ensure_ascii=False, indent=2))
print(json.dumps(summary, ensure_ascii=False))
sys.exit(0 if not failures else 1)
PY
