"""Validate observed native OWN case receipts, without modifying historical C17."""
import argparse
import csv
import hashlib
import json
import re
from pathlib import Path

APP_MODULES = {
    "msg_journal_projector", "msg_journal_grant_coordinator", "msg_journal_owned_lane",
    "msg_journal_decision_relay", "msg_journal_projection_supply", "msg_journal_projection_pg",
    "msg_journal_member_receipt", "msg_journal_projection_witness", "msg_journal_witness_transport",
    "msg_journal_c2c_projector_callback",
}
CLIENT_JOURNAL_MODULES = {"imboy_journal_local_signer"}
JOURNAL_MODULES = {
    "imboy_journal_decision_machine", "imboy_journal_decision_v66",
    "imboy_journal_member_receipt", "imboy_journal_witness_wire",
}
BINDING = re.compile(r"^BINDING slot=(blue|green|journal) module=([a-z0-9_]+) sha256=([0-9a-f]{64})$", re.M)

def digest(p):
    h=hashlib.sha256()
    with p.open("rb") as f:
        for block in iter(lambda:f.read(1<<20),b""):h.update(block)
    return h.hexdigest()

def expected_modules(release, modules, package_prefix):
    result={}
    for mod in modules:
        matches=list(release.glob(f"lib/{package_prefix}-*/ebin/{mod}.beam"))
        if len(matches)!=1 or not matches[0].is_file() or matches[0].is_symlink():
            raise ValueError(f"missing or ambiguous artifact beam: {mod}")
        result[mod]=digest(matches[0])
    return result

def audit(manifest, rows_file, logs, identity, blue, green):
    with rows_file.open() as handle:
        rows=list(csv.DictReader(handle,delimiter="\t"))
    if len(rows)!=len(manifest) or {r["case"] for r in rows}!=set(manifest):
        raise ValueError("native case inventory incomplete, duplicate, or extra")
    expected={"blue":dict(expected_modules(blue, APP_MODULES, "imboy"),**expected_modules(blue,CLIENT_JOURNAL_MODULES,"imboy_journal")),
              "green":dict(expected_modules(green, APP_MODULES, "imboy"),**expected_modules(green,CLIENT_JOURNAL_MODULES,"imboy_journal")),
              "journal":expected_modules(blue, JOURNAL_MODULES, "imboy_journal")}
    cases=[]
    pg_identifiers=set()
    for row in rows:
        name=row["case"]; spec=manifest[name]
        source=logs/f"{name}.log"
        if not source.is_file() or source.is_symlink() or digest(source)!=row["log_sha256"]:
            raise ValueError(f"native case receipt hash mismatch: {name}")
        text=source.read_text()
        finish=len(re.findall(spec["required_finish"],text,re.M))==1
        observed={}
        bindings=True
        # head values admitted here mirror scripts/ci/pg30-v53/migration_expectation.py
        # ADMITTED_HEADS (legacy 413 corpus and unified 414 corpus); capture group 1
        # stays the system identifier.
        pg=re.findall(r"^PG_BINDING database=imboy_pg30_isolated system_identifier=([0-9]+) migration=(?:413|414) vector=OK$",text,re.M)
        if name!="coldmix":
            if len(pg)!=1 or pg[0] in pg_identifiers:
                bindings=False
            elif pg:
                pg_identifiers.add(pg[0])
        elif pg:
            bindings=False
        for slot,mod,value in BINDING.findall(text):
            if mod not in expected[slot] or value!=expected[slot][mod]:bindings=False
            if mod in observed.get(slot,{}) and observed[slot][mod]!=value:bindings=False
            observed.setdefault(slot,{})[mod]=value
        if name!="coldmix":
            slots={"blue","journal"} if name=="renew_same" else {"blue","green","journal"}
            bindings=bindings and set(observed)==slots and all(set(observed[k])==set(expected[k]) for k in slots)
        else:
            bindings=bindings and not observed
        status="PASS" if row["status"]=="PASS" and row["exit"]=="0" and finish and bindings else "FAIL"
        cases.append({"case":name,"scope":spec["scope"],"status":status,
                      "binding_checked":bindings,"pg_system_identifier":pg[0] if len(pg)==1 else None,
                      "log_sha256":row["log_sha256"]})
    scopes={}
    for c in cases:
        for i in c["scope"]:scopes.setdefault(i,[]).append(c["status"]=="PASS")
    if set(scopes)!={f"OWN-{i:02}" for i in range(1,17)}:
        raise ValueError("OWN criteria inventory mismatch")
    matrix={i:("PASS" if all(v) else "FAIL") for i,v in sorted(scopes.items())}
    all_pass=all(x=="PASS" for x in matrix.values())
    identical=(identity.get("verdict")=="IDENTICAL_ARTIFACT_DIGESTS"
               and identity.get("matched")=={"blue_manifest":True,"green_manifest":True,"blue_archive":True})
    # This is a separate native receipt. No code writes or relabels C17.
    return {"stage":"NATIVE_OWN_RECHECK_ONLY","matrix":matrix,"cases":cases,
            "native_ownership":"PASS" if all_pass else "FAIL",
            "original_artifact_identity":"MATCH" if identical else "NOT_MATCHED",
            "candidate_artifact_binding":identity,
            "formal_1800s":"NOT_RUN_BY_THIS_JOB",
            "verdict":"NATIVE_OWN_EXACT_C17_ARTIFACT_PASS" if all_pass and identical else "HOLD"}

def main():
    p=argparse.ArgumentParser()
    for name in ("manifest","rows","logs","identity","blue","green"):
        p.add_argument("--"+name,type=Path,required=True)
    a=p.parse_args()
    try:
        result=audit(json.loads(a.manifest.read_text()),a.rows,a.logs,json.loads(a.identity.read_text()),a.blue,a.green)
    except (OSError,ValueError,KeyError,TypeError) as e:
        print(json.dumps({"stage":"NATIVE_OWN_RECHECK_ONLY","verdict":"HOLD","reason":str(e)},sort_keys=True))
        return 2
    print(json.dumps(result,sort_keys=True))
    return 0 if result["verdict"]=="NATIVE_OWN_EXACT_C17_ARTIFACT_PASS" else 2

if __name__=="__main__":
    raise SystemExit(main())
