#!/usr/bin/env python3
"""数据引导（FIXTURE_PLAN：优先 HTTP 建数据；seed 单列来源）。

1. HTTP 注册+登录 20 个合成用户（--prefix 轮换保证轮间独立）
2. RPC 种子：integration system + organization + org binding + issue ibs_ key（唯一 seed，来源单列）
3. 凭证写入受控 cred 文件（chmod 600），逐用户持久化可续跑
"""
from __future__ import annotations

import json
import os
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
from aa_auth import AuthManager, Credentials  # noqa: E402

BASE = os.environ.get("AA_BASE_URL", "http://127.0.0.1:25980")
DATA = Path("/private/tmp/imboy-full-http-api-acceptance/data")
CRED = DATA / "aa_cred.json"
REL_BIN = "/private/tmp/imboy-full-http-api-acceptance/imboy/_rel/imboy/bin/imboy"

SEED_EVAL = (
    'try '
    '{ok, Pc} = application:get_env(imboy, pg_conf), '
    '{_M, _F, Args} = maps:get(start_mfa, Pc), CM = hd(Args), '
    'Host = maps:get(host, CM), Port = maps:get(port, CM), '
    'User = maps:get(username, CM), Pwd = maps:get(password, CM), Db = maps:get(database, CM), '
    '{ok, Conn} = epgsql:connect(CM), '
    'Q = fun(Sql) -> case epgsql:equery(Conn, Sql, []) of {error, _R} -> {error, skipped}; _ -> ok end end, '
    'ok = file:write_file("/private/tmp/imboy-full-http-api-acceptance/data/seed_progress.txt", <<"step1\n">>, [append]), '
    'case epgsql:equery(Conn, <<"SELECT 1 FROM \\"user\\" WHERE id=996901">>, []) of {ok, _, [_|_]} -> ok; _ -> Q(<<"INSERT INTO \\"user\\" (id, password, account, reg_ip, reg_cosv) VALUES (996901,\'x\',\'fhaa_org_owner\',\'127.0.0.1\',\'x\')">>) end, '
    'case epgsql:equery(Conn, <<"SELECT 1 FROM organization WHERE id=996902">>, []) of {ok, _, [_|_]} -> ok; _ -> Q(<<"INSERT INTO organization (id, name, owner_id, status, branding, settings, created_at, updated_at) VALUES (996902,\'fhaa-org-1\',996901,\'active\',\'{}\'::jsonb,\'{}\'::jsonb,CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)">>) end, '
    'case epgsql:equery(Conn, <<"SELECT 1 FROM enterprise_integration_system WHERE id=996903">>, []) of {ok, _, [_|_]} -> ok; _ -> Q(<<"INSERT INTO enterprise_integration_system (id, name, display_name, status, configuration_version, created_at, updated_at) VALUES (996903,\'fhaa-sys\',\'fhaa-sys-display\',\'active\',1,CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)">>) end, '
    'ok = file:write_file("/private/tmp/imboy-full-http-api-acceptance/data/seed_progress.txt", <<"step4\n">>, [append]), '
    'case epgsql:equery(Conn, <<"SELECT 1 FROM enterprise_integration_org_binding WHERE system_id=996903 AND external_organization_id=\'EXT-FHAA-ORG1\'">>, []) of {ok, _, [_|_]} -> ok; _ -> Q(<<"INSERT INTO enterprise_integration_org_binding (system_id, external_organization_id, organization_id, enabled, authorization_expires_at, confirmed_owner_user_id, confirmed_at) VALUES (996903,\'EXT-FHAA-ORG1\',996902,true,CURRENT_TIMESTAMP + INTERVAL \'30 days\',996901,CURRENT_TIMESTAMP)">>) end, '
    'ok = file:write_file("/private/tmp/imboy-full-http-api-acceptance/data/seed_progress.txt", <<"step5-issue\n">>, [append]), '
    'case epgsql:equery(Conn, <<"SELECT 1 FROM adm_user WHERE id=996904">>, []) of {ok, _, [_|_]} -> ok; _ -> AdmHash = elib_password:generate("FhaaAdmSeed2026!"), epgsql:equery(Conn, <<"INSERT INTO adm_user (id, account, password, nickname, status) VALUES (996904, $1, $2, $3, 1)">>, [<<"fhaa_adm_seed">>, AdmHash, <<"fhaa-adm-seed">>]) end, '
    'ok = file:write_file("/private/tmp/imboy-full-http-api-acceptance/data/seed_progress.txt", <<"step5b-admuser\n">>, [append]), '
    '_ = enterprise_directory_source_repo:sync_binding_projection_tx(Conn, 996903, <<"EXT-FHAA-ORG1">>, 996902, 996904), '
    'ok = file:write_file("/private/tmp/imboy-full-http-api-acceptance/data/seed_progress.txt", <<"step5c-dirsrc\n">>, [append]), '
    '{ok, Key} = enterprise_integration_ops:issue_key_tx(Conn, 996903, <<"fhaa_sys_key_secret_0123456789abcdef">>, undefined, null), '
    'Cred = maps:get(credential, Key), '
    'ok = file:write_file("/private/tmp/imboy-full-http-api-acceptance/data/ibs_credential.txt", Cred), '
    'ok = file:write_file("/private/tmp/imboy-full-http-api-acceptance/data/seed_progress.txt", <<"step6-done\n">>, [append]) '
    'catch C:R:ST -> file:write_file("/private/tmp/imboy-full-http-api-acceptance/data/seed_progress.txt", ["ERR ", io_lib:format("~p", [{C, R}]), " AT ", io_lib:format("~p", [lists:sublist(ST, 3)]), "\n"], [append]) '
    'end.'
)


def seed_ibs() -> str:
    import subprocess
    prog = DATA / "seed_progress.txt"
    if prog.exists():
        prog.unlink()
    r = subprocess.run([REL_BIN, "eval", SEED_EVAL], capture_output=True, text=True, timeout=120)
    out = (r.stdout or "") + (r.stderr or "")
    txt = prog.read_text() if prog.exists() else "(no progress)"
    if "step6-done" not in txt:
        raise RuntimeError(f"seed eval failed; progress={txt!r} out={out[-300:]!r}")
    return (DATA / "ibs_credential.txt").read_text().strip()


def main():
    import argparse
    ap = argparse.ArgumentParser()
    ap.add_argument("--prefix", default="r1", help="轮次前缀（轮间独立数据）")
    ap.add_argument("--users", type=int, default=20)
    args = ap.parse_args()

    creds = Credentials(str(CRED))
    if CRED.exists():
        existing = json.loads(CRED.read_text())
        if existing.get("seed_prefix") == args.prefix and existing.get("ibs_credential"):
            print("already bootstrapped for", args.prefix)
            return

    master = os.environ.get("AA_MASTER_CODE", "fhaa-master-2026")
    creds.set("master_code", master)
    am = AuthManager(BASE, creds)
    actors = []
    for i in range(1, args.users + 1):
        actors.append({
            "actor": f"u{i}",
            "account": f"fhaa_{args.prefix}_u{i:02d}@test.imboy.local",
            "password": f"Fhaa{i:02d}Pwd-{args.prefix}",
            "nickname": f"fhaa-{args.prefix}-user{i:02d}",
        })
    for spec in actors:
        am.signup_and_login(spec["actor"], spec["account"], spec["password"], spec["nickname"])
        print(f"user {spec['actor']} uid={am.tokens[spec['actor']]['uid']}")
        tokens = {a: {**am.tokens[a], "password": s["password"], "account": s["account"]}
                  for a, s in zip(am.tokens, actors) if a in am.tokens}
        creds.set("user_tokens", tokens)  # 逐用户持久化：重跑可续
    tokens = {a: {**am.tokens[a], "password": s["password"], "account": s["account"]}
              for a, s in zip(am.tokens, actors) if a in am.tokens}
    ibs = seed_ibs()
    creds.set("ibs_credential", ibs)
    creds.set("ibs_organization", "EXT-FHAA-ORG1")
    creds.set("owner_user_id", "996901")
    creds.set("user_tokens", tokens)
    creds.set("seed_prefix", args.prefix)
    print(f"BOOTSTRAP OK users={len(tokens)} ibs_prefix={ibs.split('.')[0]}")


if __name__ == "__main__":
    main()
