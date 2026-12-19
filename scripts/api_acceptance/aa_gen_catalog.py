#!/usr/bin/env python3
"""用例目录生成器（API-02..19 的机械部分）。

输入：
  data/routes_runtime.json        — 运行时冻结路由（cowboy dump，:param 形态）
  data/method_truth.json          — method 真相（静态真源 + probe 校验后的分母）
  api/openapi-*.yaml + paths/**   — 请求 schema（required 字段合成值）
  override_chains.tsv             — 链式用例覆盖表（人工维护，含 depends_on/param_sources）
输出：
  data/CASE_CATALOG.tsv（13 列，与 aa_executor.py 对齐）
"""
from __future__ import annotations

import json
import re
import sys
from pathlib import Path

REPO = Path("/private/tmp/imboy-full-http-api-acceptance/imboy")
OUT = Path("/private/tmp/imboy-full-http-api-acceptance/data")

HEADER = ["case_id", "task_id", "method", "path", "scenario", "fixture_ref",
          "depends_on", "param_sources", "expected_http", "expected_business",
          "assertions", "evidence_required", "applicability"]

OVERRIDE_HEADER = ["method", "path", "auth_domain", "actor", "scenario", "depends_on",
                   "param_sources", "expected_http", "expected_business", "assertions",
                   "applicability", "notes"]


def norm(p: str) -> str:
    """形状归一化键：:name / {name} / {{name}} / <name> 全部 → <*>。"""
    p = re.sub(r"\{\{[A-Za-z0-9_]+\}\}", "<p>", p)
    p = re.sub(r"\{([A-Za-z0-9_]+)\}", "<p>", p)
    p = re.sub(r"<[A-Za-z0-9_]+>", "<p>", p)
    p = re.sub(r":([A-Za-z0-9_]+)", "<p>", p)
    return p


def raw_vars(p: str) -> str:
    """保留原始命名的模板形态（<x>→{{x}}，{{x}}/{x} 原样）。"""
    p = re.sub(r"<([A-Za-z0-9_]+)>", r"{{\1}}", p)
    return p


def tpl(p: str) -> str:
    """路径模板化：<x> → {{x}}（执行器上下文渲染）。"""
    return re.sub(r"<([A-Za-z0-9_]+)>", r"{{\1}}", p)


def load_openapi_ops() -> dict:
    """method+norm(path) -> {requestBody schema, path_params, leaf}。"""
    import yaml
    ops = {}
    for bundle in ("openapi-api.yaml", "openapi-internal.yaml"):
        bp = REPO / "api" / bundle
        if not bp.exists():
            continue
        root = yaml.safe_load(bp.read_text())
        for path, ref in root["paths"].items():
            leaf_path = REPO / "api" / ref["$ref"].lstrip("./") if isinstance(ref, dict) and "$ref" in ref else None
            if leaf_path is None:
                leaf = ref if isinstance(ref, dict) else {}
                leaf = {k: v for k, v in leaf.items() if k in ("get", "post", "put", "patch", "delete", "head", "parameters")}
            else:
                leaf = yaml.safe_load(leaf_path.read_text())
            common_params = leaf.get("parameters", []) if isinstance(leaf, dict) else []
            for m, op in (leaf or {}).items():
                if m.lower() not in ("get", "post", "put", "patch", "delete", "head") or not isinstance(op, dict):
                    continue
                key = (m.upper(), norm(path))
                params = list(common_params) + list(op.get("parameters", []))
                path_params = [p for p in params if isinstance(p, dict) and p.get("in") == "path"]
                body = None
                rb = op.get("requestBody")
                if isinstance(rb, dict):
                    content = rb.get("content", {})
                    for ct in ("application/json", "application/x-www-form-urlencoded"):
                        if ct in content:
                            body = content[ct].get("schema")
                            break
                ops[key] = {"path_params": path_params, "body_schema": body,
                            "op_id": op.get("operationId", ""), "leaf": str(leaf_path or "inline"),
                            "security": op.get("security", "inherit")}
    return ops


def synth_value(prop: dict, ctx: dict) -> str:
    """按 schema 合成参数值；返回 {{var}} 或字面量。"""
    t = prop.get("type", "string")
    fmt = prop.get("format", "")
    enum = prop.get("enum")
    name = ctx.get("prop_name", "")
    if enum:
        return str(enum[0])
    if fmt in ("int64", "int32") or t == "integer":
        # TSID 类：引用上下文变量（链上由上游填充）；未知名用种子 literal
        if name in ctx.get("chain_vars", set()):
            return "{{%s}}" % name
        return "{{%s}}" % (name if name else "some_id")
    if t == "boolean":
        return "true" if "skip" not in name else "false"
    if t == "array":
        item = synth_value(prop.get("items", {"type": "string"}), {**ctx, "prop_name": name})
        return "[%s]" % item
    pat = prop.get("pattern")
    minl = prop.get("minLength", 0)
    if pat:
        # 已知 pattern 的常用语义值
        if "43" in str(minl) or ("[A-Za-z0-9_-]" in pat and (minl or 0) >= 40):
            return "f" + "a" * 20 + "verifier12345678901234567890"  # 43+ chars
        return "fhaa_" + re.sub(r"[^A-Za-z0-9_]", "", pat)[:24]
    if "email" in name.lower() or fmt == "email":
        return "fhaa_%s@test.imboy.local" % name
    if "phone" in name.lower() or fmt == "mobile":
        return "13800000000"
    if minl or prop.get("maxLength"):
        n = max(minl or 0, 1)
        n = max(n, 4)
        return ("fhaa_%s_" % name + "x" * n)[:max(n, prop.get("maxLength") or n)]
    if t == "object":
        req = prop.get("required", [])
        props = prop.get("properties", {})
        inner = {k: synth_value(props[k], {**ctx, "prop_name": k}) for k in req if k in props}
        for k, v in props.items():
            if k not in inner and v.get("type") in ("string", "integer"):
                inner[k] = synth_value(v, {**ctx, "prop_name": k})
        return json.dumps(inner, ensure_ascii=False)
    return "fhaa_%s" % (name or "value")


def build_body(schema: dict, chain_vars: set) -> str:
    """scenario JSON（{{var}} 引用上游）。"""
    if not schema:
        return ""
    required = schema.get("required", []) or []
    props = schema.get("properties", {}) or {}
    obj = {}
    for k in required:
        if k in props:
            obj[k] = synth_value(props[k], {"prop_name": k, "chain_vars": chain_vars})
    # 关键可选字段（分页/排序）加入以提高正例质量
    for k, v in props.items():
        if k in obj:
            continue
        if k in ("page", "page_size", "size", "limit", "page_num"):
            obj[k] = 1
    return json.dumps(obj, ensure_ascii=False)


def load_overrides(path: Path) -> dict:
    """(method, norm_path) -> override dict；path 也可以是目录（合并全部 .tsv）。"""
    table = {}
    files = []
    if path.is_dir():
        files = sorted(path.glob("*.tsv"))
    elif path.exists():
        files = [path]
    for f in files:
        with open(f, encoding="utf-8") as fh:
            rows = [line.rstrip("\n").split("\t") for line in fh if line.strip()]
        if not rows:
            continue
        hdr = rows[0]
        if hdr[0] == "method":
            for r in rows[1:]:
                r = (r + [""] * len(hdr))[:len(hdr)]
                d = dict(zip(hdr, r))
                key = (d["method"].upper(), norm(d["path"]))
                d["_src"] = f.name
                table.setdefault(key, []).append(d)
    return table


def resolve_dep(dep: str, by_op: dict, catalog_by_id: dict) -> str:
    """depends_on 条目："METHOD <path>" → 该 op 首个可执行 case_id；已是 case_id 原样；
    不可解析的链步标签（C01/M01/D-org-01 等）丢弃为软依赖——链序由文件行序与
    param_sources 变量流承载，上游失败会在下游以 PARAM_UNRESOLVED 如实暴露。"""
    out = []
    for d in split_field(dep):
        d = d.strip()
        if d in ("", "-", "none", "N/A", "n/a", "无"):
            continue
        if d in catalog_by_id:
            out.append(d)
            continue
        parts = d.split(" ", 1)
        if len(parts) == 2 and parts[0].isupper() and len(parts[0]) <= 7:
            cid = by_op.get((parts[0], norm(parts[1])))
            if cid:
                out.append(cid)
        # 其余标签：丢弃（不阻塞）
    return "|".join(out)


def split_field(value: str, sep: str = "|") -> list:
    return [v.strip() for v in value.split(sep) if v.strip()]


def gen():
    openapi_ops = load_openapi_ops()
    overrides = load_overrides(Path("/Users/leeyi/project/imboy.pub/_task_packages/IMBOY_FULL_HTTP_API_ACCEPTANCE/run/notes/overrides"))
    denominator = json.loads((OUT / "ops_denominator.json").read_text())
    covered = {(o["method"], norm(o["path"])) for o in denominator
               if o["path"].startswith("/api/v1") or o["path"].startswith("/api/internal")}
    covered = sorted(covered)

    # 分母 = ops_denominator（已冻结）+ 预清单中 runtime 无 path 的 doc-only 台账
    inv = {}
    inv_path = Path("/Users/leeyi/project/imboy.pub/_task_packages/IMBOY_FULL_HTTP_API_ACCEPTANCE/API_INVENTORY.tsv")
    if inv_path.exists():
        import csv
        with open(inv_path, encoding="utf-8") as fh:
            rd = csv.reader(fh, delimiter="\t")
            next(rd)
            for row in rd:
                inv[(row[1].upper(), norm(row[2]))] = row[0]  # group

    rows = []
    seen = set()
    counters: dict[str, int] = {}

    def case_id_for(group: str, method: str, path: str, suffix: str = "") -> str:
        base = re.sub(r"[^A-Za-z0-9]", "", path.replace("/api/v1/", "A").replace("/api/internal/v1/", "I"))[:22]
        key = base
        counters[key] = counters.get(key, 0) + 1
        tag = "INT" if group == "internal" else "API"
        return f"{tag}-{base}-{method[:4]}{counters[key]}{suffix}"

    # 0.5) 非分母 override（evidence-only 证据链 case 等）直接成行
    for (om, onp_), ovl in sorted(overrides.items()):
        if (om, onp_) in covered or (om, onp_) in inv:
            continue
        for extra_ov in ovl:
            for _k, _v in list(extra_ov.items()):
                if isinstance(_v, str) and _v.strip() == "-":
                    extra_ov[_k] = ""
            ad = extra_ov.get("auth_domain", "human").strip()
            actor = (extra_ov.get("actor") or "").strip()
            xr = f"human:{actor or 'u1'}" if ad == "human" else (ad or "human:u1")
            rows.append([case_id_for(extra_ov.get("task_id", "api"), om, onp_),
                         extra_ov.get("task_id", "api"), om, tpl(onp_),
                         extra_ov.get("scenario", ""), xr,
                         extra_ov.get("depends_on", ""), extra_ov.get("param_sources", ""),
                         extra_ov.get("expected_http", ""), extra_ov.get("expected_business", ""),
                         extra_ov.get("assertions", "status=200"),
                         extra_ov.get("notes", "evidence-only"), "evidence-only"])

    # 1) 预清单里 runtime 无 path → doc-only 台账（CONDITIONAL_FEATURE_OFF / DOC_ONLY-RETIRED）
    rt_paths = {norm(r["path"]) for r in json.loads((OUT / "routes_runtime.json").read_text())["routes"]}
    for (m, np_), grp in sorted(inv.items()):
        if np_ not in rt_paths and (m, np_) not in covered:
            rows.append([case_id_for(grp, m, np_), grp, m, tpl(np_), "", "none",
                         "", "", "", "", "status=404",
                         "CONDITIONAL:运行时路由表无此path(产品特性未选或已退役)", "doc-only"])

    # 2) 逐 op 生成正例（covered 为形状键；原文取 denominator 原始路径）
    shape_to_raw = {}
    for o in denominator:
        pp = o["path"]
        if pp.startswith("/api/v1") or pp.startswith("/api/internal"):
            shape_to_raw[(o["method"], norm(pp))] = pp
    for (m, shape) in sorted(covered):
        np_ = shape_to_raw.get((m, shape), shape)
        grp = inv.get((m, np_), guess_group(np_))
        ov_list = overrides.get((m, norm(np_))) or []
        # Preserve historical case IDs while testing the native method contract.
        allowed = {"/api/v1/channel/order/confirm": "POST",
                   "/api/v1/conversation/manual_pending": "POST",
                   "/api/v1/conversation/manual_pending/list": "GET"}.get(np_)
        if allowed and m != allowed:
            ov_list = [dict(path=np_, auth_domain="human", actor="u1", scenario="{}",
                            expected_http="405", assertions="status=405",
                            applicability="applicable-negative") for _ in ov_list or [None]]
        ov = ov_list[0] if ov_list else None
        oa = openapi_ops.get((m, np_))
        cid = case_id_for(grp, m, np_)
        chain_vars = set()
        for p in (oa or {}).get("path_params", []):
            chain_vars.add(p.get("name", ""))
        scenario = build_body((oa or {}).get("body_schema"), chain_vars) if oa else ""
        fixture_ref = {"api": "human:u1", "internal": "internal", "adm": "adm"}[grp] if grp in ("api", "internal", "adm") else "human:u1"
        if np_.startswith("/api/v1/passport/") or np_ in OPEN_PATHS:
            fixture_ref = "open"
        assertions = "status_in=200,201,204|json:code=0"
        expected_http, expected_biz = "", ""
        depends, psrc, appl = "", "", "applicable"
        if ov:
            for _k, _v in list(ov.items()):
                if isinstance(_v, str) and _v.strip() == "-":
                    ov[_k] = ""
            ad = ov.get("auth_domain", fixture_ref).strip()
            if "human" in ad.lower():
                ad = "human"
            actor = (ov.get("actor") or "").strip()
            if ad == "human":
                fixture_ref = f"human:{actor or 'u1'}"
            else:
                fixture_ref = ad or fixture_ref
            scenario = ov.get("scenario") or scenario
            depends = ov.get("depends_on", "")
            psrc = ov.get("param_sources", "")
            expected_http = ov.get("expected_http", "")
            expected_biz = ov.get("expected_business", "")
            assertions = ov.get("assertions") or assertions
            appl = ov.get("applicability", appl)
        ev = (oa or {}).get("leaf", "") + (" +override" if ov else "")
        row_path = raw_vars(ov["path"]) if ov else tpl(np_)
        rows.append([cid, grp, m, row_path, scenario, fixture_ref, depends, psrc,
                     expected_http, expected_biz, assertions, ev, appl])
        # 同 op 的其余 override 场景 → 追加用例行（枚举/多角色场景）
        for extra_ov in (ov_list[1:] if ov_list else []):
            for _k, _v in list(extra_ov.items()):
                if isinstance(_v, str) and _v.strip() == "-":
                    extra_ov[_k] = ""
            ad = extra_ov.get("auth_domain", fixture_ref).strip()
            actor = (extra_ov.get("actor") or "").strip()
            xr = f"human:{actor or 'u1'}" if ad == "human" else (ad or fixture_ref)
            rows.append([case_id_for(grp, m, np_), grp, m, raw_vars(extra_ov["path"]),
                         extra_ov.get("scenario", ""), xr,
                         extra_ov.get("depends_on", ""), extra_ov.get("param_sources", ""),
                         extra_ov.get("expected_http", ""), extra_ov.get("expected_business", ""),
                         extra_ov.get("assertions") or assertions,
                         ev + " +override-extra", extra_ov.get("applicability", appl)])

    # 3) 负例子集：仅认证保护面生成；probe 200 的实际 open 面 skip
    probe_open = set()
    probe_path = OUT / "probe_results.jsonl"
    if probe_path.exists():
        for line in probe_path.open(encoding="utf-8"):
            pr = json.loads(line)
            if pr.get("status") == 200 and pr.get("verdict") == "SUPPORTED":
                probe_open.add((pr["method"], pr["path"]))
    neg_rows = []
    for r in [x for x in rows if x[12] == "applicable" and x[5] == "human:u1"]:
        oa = openapi_ops.get((r[2], untpl(r[3])))
        sec = (oa or {}).get("security", "inherit")
        if sec == [] or sec == "inherit" and (oa or {}).get("leaf", "").endswith("inline") and not oa:
            pass_or_skip = sec == []
        else:
            pass_or_skip = sec == []
        if pass_or_skip:
            continue  # 显式开放面：无凭证拒绝语义不适用
        probe_key = (r[2], norm(r[3]))
        if probe_key in probe_open or (r[2], r[3]) in probe_open:
            continue  # 运行时未认证探测 200：实为 open 面
        cid = case_id_for(r[1], r[2], untpl(r[3]), "N")
        neg_rows.append([cid, r[1], r[2], r[3], r[4], "open", "", "",
                         "", "", "status_in=400,401,403|json:code=__exists__", "无凭证拒绝面（400=先于鉴权的参数校验）", "applicable-negative"])
    # 3.5) depends_on "METHOD <path>" → case_id 解析
    by_op = {}
    for r in rows:
        if r[12] in ("applicable", "evidence-only", "applicable-negative", "ready"):
            by_op.setdefault((r[2], norm(r[3])), r[0])
    catalog_by_id = {r[0] for r in rows}
    for r in rows:
        if r[6]:
            r[6] = resolve_dep(r[6], by_op, catalog_by_id)

    with open(OUT / "CASE_CATALOG.tsv", "w", encoding="utf-8") as fh:
        fh.write("\t".join(HEADER) + "\n")
        for r in rows + neg_rows:
            fh.write("\t".join(r) + "\n")
    print(f"catalog rows: {len(rows)} positive + {len(neg_rows)} negative")


def untpl(p: str) -> str:
    return re.sub(r"\{\{([A-Za-z0-9_]+)\}\}", r"<\1>", p)


def guess_group(np_: str) -> str:
    if np_.startswith("/api/internal/v1"):
        return "internal"
    if np_.startswith("/api/adm"):
        return "adm"
    return "api"


OPEN_PATHS = {
    "/api/v1/init", "/api/v1/refreshtoken", "/api/v1/passport/login",
    "/api/v1/passport/signup", "/api/v1/passport/getcode", "/api/v1/passport/findpassword",
    "/api/v1/passport/quick_login", "/api/v1/passport/alipay_login", "/api/v1/passport/alipay_authinfo",
    "/api/v1/passport/qr_login/create", "/api/v1/passport/qr_login/status",
    "/api/v1/passport/qr_login/cancel", "/api/v1/passport/qr_login/subscribe",
    "/api/v1/brand", "/api/v1/attachment/gateway/<session_key>",
}

if __name__ == "__main__":
    gen()
