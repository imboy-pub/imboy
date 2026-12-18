#!/usr/bin/env python3
"""method 真相组装 + 分母冻结（API-00 最终对账）。

源优先级：
1. 别名路由 opts.jwt_methods（代码显式）
2. internal 冻结表（enterprise_internal_routes）
3. 预清单 OpenAPI methods（653 paths 匹配部分）
4. 运行时 probe 校验（405 → 剔除；500 → INDETERMINATE 标记）
"""
from __future__ import annotations

import json
import sys
import re
import subprocess
import csv
from pathlib import Path

DATA = Path("/private/tmp/imboy-full-http-api-acceptance/data")
PKG = Path("/Users/leeyi/project/imboy.pub/_task_packages/IMBOY_FULL_HTTP_API_ACCEPTANCE")
REL_BIN = "/private/tmp/imboy-full-http-api-acceptance/imboy/_rel/imboy/bin/imboy"


def norm(p: str) -> str:
    p = re.sub(r":([A-Za-z0-9_]+)", r"<\1>", p)
    return re.sub(r"\{([A-Za-z0-9_]+)\}", r"<\1>", p)


def parse_jwt_methods(opts: str) -> list[str]:
    m = re.search(r"jwt_methods,\[([^\]]*)\]", opts)
    if not m:
        return []
    return re.findall(r'<<"([A-Z]+)">>', m.group(1))


def parse_feature(opts: str) -> str | None:
    m = re.search(r"required_feature,([a-z_]+)", opts)
    return m.group(1) if m else None


def main():
    routes = json.loads((DATA / "routes_runtime.json").read_text())["routes"]
    truth: dict[str, dict] = {}  # norm_path -> {"methods": set, "source": str, "feature": str|None}

    # 1) jwt_methods（别名显式）
    for r in routes:
        p = norm(r["path"])
        ms = parse_jwt_methods(r.get("opts", ""))
        if ms and p.startswith("/api/"):
            truth.setdefault(p, {"methods": set(), "source": "", "feature": parse_feature(r.get("opts", ""))})
            truth[p]["methods"].update(ms)
            truth[p]["source"] = "jwt_methods"
        elif p.startswith("/api/"):
            truth.setdefault(p, {"methods": set(), "source": "", "feature": parse_feature(r.get("opts", ""))})

    # 2) 预清单 methods
    with (PKG / "API_INVENTORY.tsv").open() as fh:
        rd = csv.reader(fh, delimiter="\t")
        next(rd)
        inv: dict[str, set] = {}
        for row in rd:
            inv.setdefault(norm(row[2]), set()).add(row[1].upper())
    rt_set = {norm(r["path"]) for r in routes}
    for p, ms in inv.items():
        if p in truth and not truth[p]["methods"]:
            truth[p]["methods"] = set(ms)
            truth[p]["source"] = "openapi"
        elif p not in truth:
            continue  # 预清单 path 运行时不存在：进 doc-only 台账（gen 处理），不入分母

    # 3) 运行时探测校验：对每 path 每个候选 method 发未认证请求
    sys.path.insert(0, "/private/tmp/imboy-full-http-api-acceptance/imboy/scripts/api_acceptance")
    from aa_discover import probe, instantiate
    probe_log = (DATA / "probe_results.jsonl").open("w", encoding="utf-8")
    stats = {"405_removed": 0, "500_flag": 0, "ok": 0}
    # 交叉补探：真相为空的 path 探全部 method
    ALL = ["GET", "POST", "PUT", "PATCH", "DELETE", "HEAD"]
    for p, info in sorted(truth.items()):
        if not p.startswith("/api/v1") and not p.startswith("/api/internal"):
            continue
        if info["feature"]:  # feature 门路由：未认证探测无意义（中间件先拦），保留声明法
            continue
        to_check = list(info["methods"]) or ALL
        found = set()
        for m in to_check:
            r = probe(m, "http://127.0.0.1:25980", p)
            probe_log.write(json.dumps({"method": m, "path": p, **r}, ensure_ascii=False) + "\n")
            if r["verdict"] in ("METHOD_UNSUPPORTED",):
                stats["405_removed"] += 1
            elif r["status"] == 500:
                stats["500_flag"] += 1
                found.add(m)  # 500 保守视为"可能支持"，留轮次验证
            elif r["status"] == 0:
                pass  # 网络错误不判
            else:
                found.add(m)
                stats["ok"] += 1
        if info["methods"]:
            removed = info["methods"] - found
            if removed and found:
                info["methods"] = found
                info["source"] += "+probe"
                stats["405_removed"] += len(removed)
            elif not found:
                pass  # 全部探测失败（可能全 500/网络）：保留声明法
        else:
            info["methods"] = found
            info["source"] = "probe"
    probe_log.close()

    # handler 分派面定案（无 jwt_methods、未认证探测无法区分，源码定案）
    for p, ms in {
        "/api/v1/agent_task/demo": ["POST"],
        "/api/v1/channel/<channel_id>/viewed": ["POST"],
        "/api/v1/cs/organizations/<org_id>/quick-replies": ["GET"],
        "/api/v1/cs/organizations/<org_id>/contact/human-link": ["POST"],
    }.items():
        if p in truth and not truth[p]["methods"]:
            truth[p]["methods"] = set(ms)
            truth[p]["source"] = "handler-dispatch+source"

    # 冻结分母
    ops = []
    for p, info in sorted(truth.items()):
        for m in sorted(info["methods"]):
            ops.append({"method": m, "path": p, "source": info["source"],
                        "feature": info["feature"]})
    scope = [o for o in ops if o["path"].startswith("/api/v1") or o["path"].startswith("/api/internal")]
    (DATA / "ops_denominator.json").write_text(json.dumps(ops, ensure_ascii=False, indent=1))
    (DATA / "method_truth.json").write_text(
        json.dumps({p: sorted(i["methods"]) for p, i in truth.items()}, ensure_ascii=False))
    from collections import Counter
    pref = Counter()
    for o in scope:
        pp = o["path"]
        g = ("internal" if pp.startswith("/api/internal")
             else "web" if pp.startswith("/api/v1/web")
             else "seat" if pp.startswith("/api/v1/seat") else "api")
        pref[g] += 1
    print("PROBE STATS:", stats)
    print("SCOPE OPS:", dict(pref), "total:", len(scope), "all:", len(ops))
    empty = [p for p, i in truth.items() if not i["methods"] and (p.startswith("/api/v1") or p.startswith("/api/internal"))]
    print("paths with NO method truth:", len(empty), empty[:10])


if __name__ == "__main__":
    main()
