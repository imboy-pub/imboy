#!/usr/bin/env python3
"""运行时路由发现与 method 探测（API-00）。

1. dump-routes：从运行节点 RPC dump cowboy 路由表（path+handler），冻结 routes.json
2. probe：对 (method,path) 分母逐项发未认证请求，按响应分类 method 支持真相
"""
from __future__ import annotations

import json
import re
import subprocess
import sys
import time
import urllib.error
import urllib.request
from pathlib import Path

REL_BIN = "/private/tmp/imboy-full-http-api-acceptance/imboy/_rel/imboy/bin/imboy"
OUT = Path("/private/tmp/imboy-full-http-api-acceptance/data")

DUMP_EVAL = ("L = element(2, hd(imboy_router:get_routes())), Dump = [ begin {PC, H, O} = X, PB = if is_binary(PC) -> PC; is_list(PC) -> list_to_binary(PC); true -> list_to_binary(io_lib:format(\"~p\", [PC])) end, HB = if is_atom(H) -> atom_to_binary(H, utf8); true -> list_to_binary(io_lib:format(\"~p\", [H])) end, OB = if is_map(O) -> list_to_binary(io_lib:format(\"~p\", [maps:to_list(O)])); true -> <<>> end, #{path => PB, handler => HB, opts => OB} end || X <- L ], ok = file:write_file(\"/private/tmp/imboy-full-http-api-acceptance/data/runtime_routes_raw.json\", jsone:encode(#{node => atom_to_binary(node(), utf8), count => length(Dump), routes => Dump})), io:format(\"dumped\").")


def dump_routes() -> int:
    r = subprocess.run([REL_BIN, "eval", DUMP_EVAL], capture_output=True, text=True, timeout=120)
    print("eval rc=", r.returncode)
    print((r.stdout or "")[-500:])
    if r.returncode != 0:
        print((r.stderr or "")[-800:])
        return 1
    raw = json.loads((OUT / "runtime_routes_raw.json").read_text())
    routes = []
    seen = set()
    for item in raw["routes"]:
        p = item["path"]
        if p not in seen:
            seen.add(p)
            routes.append({"path": p, "handler": item["handler"], "opts": item.get("opts", "")})
    frozen = {
        "dumped_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "node": raw["node"],
        "raw_count": raw["count"],
        "unique_paths": len(routes),
        "routes": routes,
    }
    (OUT / "routes_runtime.json").write_text(json.dumps(frozen, ensure_ascii=False, indent=1))
    print(f"unique paths: {len(routes)} (raw {raw['count']})")
    return 0


def normalize(path: str) -> str:
    """cowboy :param → <param>；nginx 风格 {param} → <param>。"""
    import re
    p = re.sub(r":([A-Za-z0-9_]+)", r"<\1>", path)
    p = re.sub(r"\{([A-Za-z0-9_]+)\}", r"<\1>", p)
    return p


def instantiate(path: str) -> str:
    return re.sub(r"<[A-Za-z0-9_]+>", "fhaaprobe", path)


def probe(method: str, base: str, path: str, timeout: int = 15) -> dict:
    url = base + instantiate(path)
    req = urllib.request.Request(url, method=method)
    req.add_header("Accept", "application/json")
    t0 = time.monotonic()
    try:
        with urllib.request.urlopen(req, data=b"{}" if method in ("POST", "PUT", "PATCH") else None, timeout=timeout) as resp:  # nosemgrep:python.lang.security.audit.dynamic-urllib-use-detected.dynamic-urllib-use-detected — acceptance tool intentionally fetches operator-provided target URLs
            status = resp.status
            try:
                body = resp.read(2048).decode("utf-8", "replace")
            except Exception:
                body = ""
            headers = {k.lower(): v for k, v in resp.headers.items()}
    except urllib.error.HTTPError as exc:
        status = exc.code
        try:
            body = exc.read(2048).decode("utf-8", "replace")
        except Exception:
            body = ""
        headers = {k.lower(): v for k, v in (exc.headers or {}).items()}
    except Exception as exc:
        return {"status": 0, "verdict": "NO_RESPONSE", "detail": f"{type(exc).__name__}",
                "dur_ms": int((time.monotonic() - t0) * 1000)}
    dur = int((time.monotonic() - t0) * 1000)
    if status == 405:
        verdict = "METHOD_UNSUPPORTED"
    elif status == 500:
        verdict = "INDETERMINATE_500"
    elif status in (401, 403):
        verdict = "SUPPORTED_AUTH_GATE"
    elif status == 404:
        verdict = "SUPPORTED_OR_404"
    elif status == 503:
        verdict = "SUPPORTED_GATE_CLOSED"
    elif status == 429:
        verdict = "SUPPORTED_RATE_LIMIT"
    else:
        verdict = "SUPPORTED"
    return {"status": status, "verdict": verdict, "dur_ms": dur,
            "body_head": body[:200]}


def run_probe(denominator_file: str, base: str) -> int:
    """denominator: [{"method","path"}]（<param> 形态）。输出 probe_results.jsonl。"""
    with open(denominator_file, encoding="utf-8") as fh:
        ops = json.load(fh)
    out = (OUT / "probe_results.jsonl").open("w", encoding="utf-8")
    stats: dict[str, int] = {}
    for i, op in enumerate(ops):
        m, p = op["method"], normalize(op["path"])
        if m == "HEAD":
            r = probe("HEAD", base, p)
        else:
            r = probe(m, base, p)
        rec = {"method": m, "path": p, **r}
        out.write(json.dumps(rec, ensure_ascii=False) + "\n")
        out.flush()
        stats[r["verdict"]] = stats.get(r["verdict"], 0) + 1
        if (i + 1) % 100 == 0:
            print(f"probed {i + 1}/{len(ops)} {json.dumps(stats)}")
    out.close()
    print("PROBE STATS:", json.dumps(stats))
    return 0


if __name__ == "__main__":
    cmd = sys.argv[1] if len(sys.argv) > 1 else ""
    if cmd == "dump-routes":
        sys.exit(dump_routes())
    elif cmd == "probe":
        sys.exit(run_probe(sys.argv[2], sys.argv[3]))
    else:
        print("usage: aa_discover.py dump-routes | probe <ops.json> <base_url>")
        sys.exit(2)
