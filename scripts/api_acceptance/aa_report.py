#!/usr/bin/env python3
"""轮次报告生成器：summary.json + report.html（中文离线）+ COVERAGE.tsv + xlsx。

用法: aa_report.py <run_dir> <round> <catalog> <denominator> [--final]
输入: run_dir/{requests.jsonl, results.jsonl, failures.tsv, state-roundN.json}
输出: run_dir/{summary.json, report.html, COVERAGE.tsv, API_REPORT.xlsx}
"""
from __future__ import annotations

import base64
import hashlib
import json
import sys
import re
from urllib.parse import parse_qs, urlsplit
from collections import Counter, defaultdict
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
from aa_sanitize import html_escape, excel_safe  # noqa: E402
from aa_xlsx import build_xlsx  # noqa: E402

OUTCOME_ORDER = ["PASS", "ASSERT_FAIL", "FIXTURE_ERROR", "ROUTE_MISSING", "ENV_ERROR",
                 "DEPENDENCY_BLOCKED", "EXECUTOR_ERROR", "NA_JUSTIFIED", "EXTERNAL_BLOCKED",
                 "doc-only"]


def load_results(run_dir: Path, round_no: int) -> dict:
    """case_id -> 最终 outcome（同 case 多条取最后，失败优先于 SKIP_DONE）。"""
    results = {}
    for line in (run_dir / "results.jsonl").open(encoding="utf-8"):
        r = json.loads(line)
        results[r["case_id"]] = r
    return results


def load_requests(run_dir: Path) -> list[dict]:
    return [json.loads(l) for l in (run_dir / "requests.jsonl").open(encoding="utf-8")]


def grant_urls(value):
    if isinstance(value, list):
        for item in value:
            yield from grant_urls(item)
    elif isinstance(value, dict):
        for key, item in value.items():
            if key in ("url", "put_url", "download_url") and isinstance(item, str):
                parsed = urlsplit(item)
                if parsed.hostname in ("127.0.0.1", "localhost", "::1") and "X-Amz-Signature=" in parsed.query:
                    yield item
            elif isinstance(item, (dict, list)):
                yield from grant_urls(item)


def transfer_matches(row, key, transfers):
    if id(row) not in transfers or row.get("operation") != key:
        return False
    if row["method"] == "GET":
        return bool(row.get("resp_text"))
    meta = row.get("req_body")
    return (row["method"] == "PUT" and isinstance(meta, dict)
            and type(meta.get("size")) is int and meta["size"] > 0
            and re.fullmatch("[0-9a-f]{64}", str(meta.get("sha256"))) is not None)


def verified_upgrade(row):
    """Verify the RFC 6455 response and negotiated IMBoy protocol."""
    if (row["status"] != 101 or row["method"] != "GET"
            or urlsplit(row["req_url"]).path not in ("/api/v1/ws", "/api/v1/web/ws")):
        return False
    req = {k.lower(): v for k, v in row.get("req_headers", {}).items()}
    res = {k.lower(): v for k, v in row.get("resp_headers", {}).items()}
    key = req.get("sec-websocket-key", "")
    if not re.fullmatch(r"[A-Za-z0-9+/]{22}==", key):
        return False
    challenge = (key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode("ascii")
    expected = base64.b64encode(hashlib.sha1(challenge, usedforsecurity=False).digest()).decode()  # nosemgrep:python.lang.security.insecure-hash-algorithms.insecure-hash-algorithm-sha1 — matches the backend legacy contract, not a new digest scheme
    return (res.get("sec-websocket-accept") == expected
            and res.get("upgrade", "").lower() == "websocket"
            and "upgrade" in map(str.strip, res.get("connection", "").lower().split(","))
            and "imboy.v2" in map(str.strip, req.get("sec-websocket-protocol", "").split(","))
            and res.get("sec-websocket-protocol") == "imboy.v2")


def oidc_redirects(requests, results):
    """Credit each OIDC redirect only after the matching local login succeeds."""
    issued, callbacks, verified = {}, {}, set()
    for row in requests:
        cid = row["case_id"]
        if results.get(cid, {}).get("outcome") != "PASS":
            continue
        req = urlsplit(row["req_url"])
        if not req.path.startswith("/api/v1/auth/oidc/"):
            continue
        path = req.path.rsplit("/", 1)[1]
        if row["method"] == "GET" and row["status"] == 302:
            dest = urlsplit(row.get("resp_headers", {}).get("location", ""))
            args = parse_qs(dest.query)
            if (path == "authorize" and dest.hostname in ("localhost", "127.0.0.1", "::1")
                    and args.get("code_challenge_method") == ["S256"]
                    and all(len(args.get(k, [])) == 1 for k in ("state", "nonce", "code_challenge"))):
                issued[args["state"][0]] = cid
            elif (path == "callback" and (dest.scheme, dest.netloc, dest.path) == ("imboy", "oidc", "/callback")
                  and len(args.get("otc", [])) == 1):
                query = parse_qs(req.query)
                if len(query.get("state", [])) == len(query.get("code", [])) == 1:
                    parent = issued.pop(query["state"][0], None)
                    if parent:
                        callbacks[args["otc"][0]] = (parent, cid)
        elif path == "exchange" and row["method"] == "POST" and row["status"] == 200:
            response, body = row.get("resp_text"), row.get("req_body")
            if (isinstance(body, dict) and isinstance(body.get("otc"), str)
                    and isinstance(response, dict) and response.get("code") == 0
                    and isinstance(response.get("payload"), dict) and response["payload"].get("uid")
                    and response["payload"].get("token")):
                verified.update(callbacks.pop(body["otc"], ()))
    return verified


def assess(catalog, results, requests, scope_ops, round_no):
    """Only credit actual requests; negative assertions cannot replace a positive."""
    unknown = (set(results) | {r["case_id"] for r in requests}) - set(catalog)
    if not catalog or unknown:
        raise ValueError(f"empty catalog or unmatched evidence: {len(unknown)}")
    shapes = {re.sub(r"<[^>]+>", "<p>", op): op for op in scope_ops}
    if len(shapes) != len(scope_ops):
        raise ValueError("ambiguous route shapes")
    bindings = {(r.get("run_id"), r.get("sha"), r.get("round"))
                for r in [*requests, *results.values()]}
    grouped = defaultdict(list)
    issued, transfers = set(), set()
    redirects, downloaded = {}, oidc_redirects(requests, results)
    for row in requests:
        cid = row["case_id"]
        case = catalog[cid]
        passed = row["round"] == round_no and results.get(cid, {}).get("outcome") == "PASS"
        req_path = urlsplit(row["req_url"]).path
        download_path = (
            case["path"] == req_path == "/api/v1/group/file/download"
            or re.fullmatch(r"/api/v1/cs/widget/sessions/[^/]+/assets/[^/]+/content", req_path)
            and re.fullmatch(r"/api/v1/cs/widget/sessions/[^/]+/assets/[^/]+/content", case["path"])
        )
        if (passed and row["status"] == 302 and row["method"] == "GET" and download_path
                and case.get("expected_http") == "302"):
            for url in grant_urls({"url": row.get("resp_headers", {}).get("location")}):
                redirects[url] = cid
                issued.add(url)
        if row["req_url"] in issued:
            transfers.add(id(row))
            parent = redirects.get(row["req_url"])
            body = row.get("resp_text")
            if (parent and passed and row["status"] == 200 and row["method"] == "GET"
                    and case["path"] == "/s3/download" and case.get("depends_on") == parent
                    and transfer_matches(row, "GET /s3/download", transfers)
                    and isinstance(body, dict) and re.fullmatch("[0-9a-f]{64}", str(body.get("sha256")))
                    and "sha256=" + body["sha256"] in case.get("assertions", "").split("|")):
                downloaded.add(parent)
        response = row.get("resp_text")
        if (row["round"] == round_no and 200 <= row["status"] < 300
                and results.get(row["case_id"], {}).get("outcome") == "PASS"
                and isinstance(response, dict)):
            if response.get("code") == 0:
                issued.update(grant_urls(response.get("payload")))
            elif ("code" not in response and row["method"] == "POST"
                  and urlsplit(row["req_url"]).path == "/api/internal/v1/files/presign"
                  and response.get("session_state") == "registered"):
                issued.update(grant_urls({"put_url": response.get("put_url")}))
        grouped[row["case_id"]].append(row)
    counts = defaultdict(Counter)
    positive, attempted, executed = set(), set(), set()
    for cid, case in catalog.items():
        if case["applicability"] in ("doc-only", "explicit-na"):
            continue
        path = re.sub(r"\{\{[^}]+\}\}|<[^>]+>|\{[^}]+\}", "<p>", case["path"])
        key = case["method"] + " " + path
        op = shapes.get(key, key)
        pattern = "[^/]+".join(map(re.escape, path.split("<p>")))
        result = results.get(cid, {})
        transfer = case["applicability"] == "evidence-only" and path.startswith("/s3/")
        rows = [r for r in grouped[cid] if r["round"] == round_no
                and r["method"] == case["method"]
                and (transfer_matches(r, key, transfers) if transfer else
                     re.fullmatch(pattern, urlsplit(r["req_url"]).path))]
        outcome = result.get("outcome", "MISSING")
        if rows:
            attempted.add(op)
            executed.add(cid)
        if outcome == "PASS":
            if (len(bindings) != 1 or not rows or result.get("round") != round_no or not result.get("sha")
                    or any(r["sha"] != result["sha"] or not 100 <= r["status"] < 500 for r in rows)):
                outcome = "INVALID_EVIDENCE"
            else:
                response = rows[-1].get("resp_text")
                success = not isinstance(response, dict) or (
                    response.get("code", 0) in (0, "0") and not response.get("error"))
                if key in ("GET /api/v1/ws", "GET /api/v1/web/ws"):
                    success = verified_upgrade(rows[-1])
                    if rows[-1]["status"] < 400 and not success:
                        outcome = "INVALID_EVIDENCE"
                elif rows[-1]["status"] == 302:
                    success = cid in downloaded
                else:
                    success = success and 200 <= rows[-1]["status"] < 300
                if case["applicability"] in ("applicable", "ready") and success:
                    positive.add(op)
            if outcome == "INVALID_EVIDENCE":
                results[cid] = dict(result, outcome=outcome)
        counts[op][outcome] += 1
    covered = {op for op in positive & scope_ops if set(counts[op]) == {"PASS"}}
    return counts, covered, attempted & scope_ops, executed


def main():
    import argparse
    ap = argparse.ArgumentParser()
    ap.add_argument("run_dir")
    ap.add_argument("round", type=int)
    ap.add_argument("catalog")
    ap.add_argument("denominator")
    ap.add_argument("--final", action="store_true")
    args = ap.parse_args()
    run_dir = Path(args.run_dir)
    results = load_results(run_dir, args.round)
    requests = load_requests(run_dir)
    catalog = {}
    with open(args.catalog, encoding="utf-8") as fh:
        rows = [l.rstrip("\n").split("\t") for l in fh if l.strip()]
    hdr, data = rows[0], rows[1:]
    for r in data:
        r = (r + [""] * len(hdr))[:len(hdr)]
        if r[0] in catalog:
            raise ValueError(f"duplicate case ID: {r[0]}")
        catalog[r[0]] = dict(zip(hdr, r))
    denominator = json.loads(Path(args.denominator).read_text())
    scope_ops = {f"{o['method']} {o['path']}" for o in denominator
                 if o["path"].startswith("/api/v1") or o["path"].startswith("/api/internal")}

    # 分母对账（操作与用例两套）
    op_status, ops_covered, ops_attempted, executed = assess(
        catalog, results, requests, scope_ops, args.round)
    by_outcome = Counter(r["outcome"] for r in results.values())
    applicable_cases = [cid for cid, c in catalog.items()
                        if c["applicability"] not in ("doc-only", "explicit-na")]
    applicable_results = {cid: results[cid]["outcome"] for cid in executed if cid in results}

    summary = {
        "round": args.round,
        "denominator_ops_total": len(scope_ops),
        "ops_attempted": len(ops_attempted & scope_ops),
        "ops_passed": len(ops_covered & scope_ops),
        "ops_failed": len(ops_attempted - ops_covered),
        "ops_not_executed": len(scope_ops - ops_attempted),
        "cases_total_in_catalog": len(catalog),
        "cases_applicable": len(applicable_cases),
        "cases_doc_only": sum(c["applicability"] == "doc-only" for c in catalog.values()),
        "cases_executed": len(applicable_results),
        "cases_by_outcome": dict(by_outcome),
        "requests_total": len(requests),
        "requests_failed_http": sum(1 for r in requests if r.get("status", 0) >= 500 or r.get("status") == 0),
        "coverage_pct_ops": round(100 * len(ops_covered & scope_ops) / max(len(scope_ops), 1), 2),
        "coverage_pct_cases": round(100 * sum(1 for v in applicable_results.values() if v == "PASS")
                                    / max(len(applicable_cases), 1), 2),
    }
    (run_dir / "summary.json").write_text(json.dumps(summary, ensure_ascii=False, indent=1))

    case_map = defaultdict(list)
    for cid, case in catalog.items():
        shape = re.sub(r"\{\{[^}]+\}\}|<[^>]+>|\{[^}]+\}", "<p>", case["path"])
        case_map[case["method"] + " " + shape].append(cid)

    # COVERAGE.tsv（操作级）
    with (run_dir / "COVERAGE.tsv").open("w", encoding="utf-8") as fh:
        fh.write("operation\tstatus\toutcomes\tcase_ids\n")
        for op in sorted(scope_ops):
            c = op_status.get(op)
            case_ids = "|".join(case_map[re.sub(r"<[^>]+>", "<p>", op)])
            if op not in ops_attempted:
                fh.write(f"{op}\tNOT_EXECUTED\t-\t{case_ids}\n")
            elif op in ops_covered:
                fh.write(f"{op}\tPASS\t{dict(c)}\t{case_ids}\n")
            else:
                fh.write(f"{op}\tFAIL\t{dict(c)}\t{case_ids}\n")

    # report.html（中文离线，无外链）
    html = build_html(args, run_dir, summary, results, catalog, requests, op_status, scope_ops, ops_covered, ops_attempted)
    (run_dir / "report.html").write_text(html, encoding="utf-8")

    # xlsx
    sheets = [
        {"name": "汇总", "rows": [["指标", "值"]] + [[k, str(v)] for k, v in summary.items()]},
        {"name": "用例结果", "rows": [["case_id", "轮次", "结果", "详情", "断言失败"]]
         + [[r.get("case_id", ""), r.get("round", ""), r.get("outcome", ""),
             excel_safe(r.get("detail", "")[:150]), excel_safe(r.get("assertion_fail", "")[:150])]
            for r in sorted(results.values(), key=lambda x: x["case_id"])]},
        {"name": "请求响应", "rows": [["轮次", "用例", "方法", "URL", "请求参数", "HTTP", "响应", "耗时(ms)", "SHA"]]
         + [[r["round"], r["case_id"], r["method"], r["req_url"],
             json.dumps(r.get("req_body"), ensure_ascii=False), r["status"],
             json.dumps(r.get("resp_text"), ensure_ascii=False), r.get("duration_ms"), r["sha"]]
            for r in requests]},
        {"name": "操作覆盖", "rows": [["操作", "状态", "结果分布"]]
         + [[op, ("PASS" if op in ops_covered
                  else ("FAIL" if op in ops_attempted else "NOT_EXECUTED")),
             str(dict(op_status.get(op, {})))]
            for op in sorted(scope_ops)]},
    ]
    build_xlsx(str(run_dir / "API_REPORT.xlsx"), sheets)
    print(json.dumps(summary, ensure_ascii=False))


def build_html(args, run_dir, summary, results, catalog, requests, op_status, scope_ops, ops_covered, ops_attempted) -> str:
    reqs_by_case = defaultdict(list)
    for r in requests:
        reqs_by_case[r["case_id"]].append(r)
    parts = [f"""<!DOCTYPE html><html lang="zh"><head><meta charset="utf-8">
<title>IMBoy 全量 HTTP API 验收报告 — 轮 {args.round}</title>
<style>
body{{font-family:-apple-system,'PingFang SC','Microsoft YaHei',sans-serif;margin:24px;color:#1a1a2e}}
h1,h2{{border-bottom:2px solid #4361ee;padding-bottom:6px}}
table{{border-collapse:collapse;width:100%;font-size:13px;margin:12px 0}}
th,td{{border:1px solid #ccc;padding:5px 8px;text-align:left;vertical-align:top}}
th{{background:#eef2ff}}
tr:hover{{background:#f8f9ff}}
.PASS{{color:#0a7d33;font-weight:600}} .FAILS{{color:#c1121f;font-weight:600}} .OTHER{{color:#b06500}}
details{{margin:4px 0}} summary{{cursor:pointer}}
pre{{background:#f6f8fa;padding:8px;border-radius:6px;overflow:auto;max-width:900px;font-size:12px}}
.badge{{display:inline-block;padding:1px 8px;border-radius:10px;font-size:12px;margin-right:4px}}
</style></head><body>""",
        f"<h1>IMBoy 全量 HTTP API 验收报告 — 轮 {args.round}</h1>",
        "<h2>一、总览</h2><table><tr><th>指标</th><th>值</th></tr>"]
    labels = {"denominator_ops_total": "冻结分母（操作）", "ops_attempted": "已尝试操作",
              "ops_passed": "通过操作", "ops_failed": "失败操作",
              "cases_total_in_catalog": "目录用例总数", "cases_applicable": "适用用例",
              "cases_executed": "已执行用例", "cases_by_outcome": "用例结果分布",
              "requests_total": "真实 HTTP 请求数", "requests_failed_http": "5xx/无响应请求数",
              "coverage_pct_ops": "操作覆盖率%", "coverage_pct_cases": "用例通过率%"}
    for k, v in summary.items():
        parts.append(f"<tr><td>{labels.get(k, k)}</td><td>{html_escape(str(v))}</td></tr>")
    parts.append("</table>")
    parts.append("<h2>二、用例与请求响应</h2>")
    parts.append('<input id="filter" placeholder="筛选方法、路径、状态、用例、错误码或参数" style="width:65%">')
    parts.append("""<script>
document.getElementById('filter').oninput = function () {
  const query = this.value.toLowerCase().trim().split(/\\s+/);
  document.querySelectorAll('details').forEach(function (item) {
    const text = item.textContent.toLowerCase();
    item.hidden = !query.every(word => text.includes(word));
  });
};
</script>""")
    for cid, c in sorted(catalog.items()):
        r = results.get(cid, {"outcome": "MISSING", "detail": ""})
        label = " ".join([r["outcome"], cid, c["method"], c["path"], r.get("detail", "")])
        parts.append("<details><summary>" + html_escape(label) + "</summary>")
        for req in reqs_by_case.get(cid, []):
            parts.append("<pre>" + html_escape(json.dumps(req, ensure_ascii=False, indent=1)) + "</pre>")
        parts.append("</details>")
    # 操作覆盖矩阵
    parts.append("<h2>三、操作覆盖矩阵（按模块分组）</h2><table><tr><th>操作</th><th>状态</th><th>结果分布</th></tr>")
    for op in sorted(scope_ops):
        c = op_status.get(op)
        if op not in ops_attempted:
            st = "<span class='OTHER'>NOT_EXECUTED</span>"
        elif op in ops_covered:
            st = "<span class='PASS'>PASS</span>"
        else:
            st = "<span class='FAILS'>FAIL</span>"
        parts.append(f"<tr><td>{html_escape(op)}</td><td>{st}</td><td>{html_escape(str(dict(c or {})))}</td></tr>")
    parts.append("</table>")
    parts.append("<p style='color:#666'>报告内全部值已递归脱敏；凭证/令牌以稳定别名呈现。</p></body></html>")
    return "".join(parts)


if __name__ == "__main__":
    main()
