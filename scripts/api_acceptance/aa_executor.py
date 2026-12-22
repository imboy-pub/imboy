#!/usr/bin/env python3
"""IMBoy 全量 HTTP API 验收执行器（核心引擎）。

数据驱动：routes.json（冻结路由）+ CASE_CATALOG.tsv（用例）+ context（参数链）。
语义（EXECUTION.md）：逐次落盘（含重试，不覆盖首次失败）、单例失败不中断、
DEPENDENCY_BLOCKED 独立记录、断点续跑、写盘前递归脱敏。

子命令：
  selftest  — 脱敏/xlsx/断言引擎自检（API-01）
  run       — 执行一轮：--round N --catalog TSV --routes JSON --outdir DIR [--only id,id] [--fresh]
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import sys
import time
import threading
import urllib.error
import urllib.parse
import urllib.request
import uuid
from pathlib import Path
from typing import Any

sys.path.insert(0, str(Path(__file__).parent))
from aa_sanitize import sanitize_headers, sanitize_request, sanitize_text, sanitize_tree, sanitize_url  # noqa: E402
from aa_xlsx import build_xlsx  # noqa: E402

CATALOG_COLUMNS = ["case_id", "task_id", "method", "path", "scenario", "fixture_ref",
                   "depends_on", "param_sources", "expected_http", "expected_business",
                   "assertions", "evidence_required", "applicability"]


def load_catalog(path: str) -> list[dict]:
    with open(path, encoding="utf-8") as fh:
        rows = [line.rstrip("\n").split("\t") for line in fh if line.strip()]
    header, data = rows[0], rows[1:]
    if header[:len(CATALOG_COLUMNS)] != CATALOG_COLUMNS:
        raise SystemExit(f"catalog header mismatch: {header}")
    out = []
    for r in data:
        r = (r + [""] * len(CATALOG_COLUMNS))[:len(CATALOG_COLUMNS)]
        out.append(dict(zip(CATALOG_COLUMNS, r)))
    return out


def split_field(value: str, sep: str = "|") -> list[str]:
    return [v.strip() for v in value.split(sep) if v.strip()]


class Context:
    """参数链上下文：变量来自上游响应提取或 fixture 种子。"""

    def __init__(self, seeds: dict[str, Any] | None = None):
        self.vars: dict[str, Any] = dict(seeds or {})

    def apply_param_sources(self, param_sources: str, response_body: Any,
                            response_headers: dict[str, str], status: int,
                            md5_hint: dict | None = None) -> None:
        for rule in split_field(param_sources.replace(";", "|")):
            if not rule or "=" not in rule:
                continue
            var, expr = rule.split("=", 1)
            var, expr = var.strip(), expr.strip()
            if expr.startswith("$resp."):
                self.vars[var] = jsonpath(expr[len("$resp."):], response_body)
            elif expr.startswith("$hdr."):
                self.vars[var] = response_headers.get(expr[len("$hdr."):].lower())
            elif expr == "$md5":
                self.vars[var] = md5_hint.get("resp_md5") or md5_hint.get("sent_md5")
            elif expr.startswith("$status"):
                self.vars[var] = status
            elif expr.startswith("$lit:"):
                self.vars[var] = expr[len("$lit:"):]

    def render(self, template: str, *, query: bool = False) -> str:
        """{{var}} 替换；未定义变量保留原样并追加 __unresolved__ 标记。"""
        unresolved: list[str] = []

        def sub(m: "re.Match[str]") -> str:
            var = m.group(1).strip()
            if var in self.vars and self.vars[var] is not None:
                v = self.vars[var]
                value = v if isinstance(v, str) else json.dumps(v, ensure_ascii=False)
                return urllib.parse.quote(value, safe="") if query else value
            unresolved.append(var)
            return m.group(0)
        out = re.sub(r"\{\{([^}]+)\}\}", sub, template)
        if query:
            out = urllib.parse.quote(out, safe="%&=+/:?@!$()*,-.;~")
        if unresolved:
            out = out + f"\x00__unresolved__={','.join(sorted(set(unresolved)))}"
        return out


def jsonpath(path: str, body: Any) -> Any:
    """极简 JSON 路径：a.b.c / a[0].b。"""
    if body is None:
        return None
    cur = body
    for part in path.split("."):
        if cur is None:
            return None
        m = part
        idx = None
        if "[" in m and m.endswith("]"):
            m, idx_s = m[:-1].split("[", 1)
            idx = int(idx_s)
        if m == "*" or m == "":
            if isinstance(cur, list):
                cur = cur[0] if cur else None
            continue
        if isinstance(cur, dict):
            cur = cur.get(m)
        elif isinstance(cur, list) and idx is not None:
            cur = cur[idx] if idx < len(cur) else None
        else:
            return None
        if idx is not None and isinstance(cur, list):
            cur = cur[idx] if idx < len(cur) else None
    return cur


def check_assertion(spec: str, status: int, body: Any,
                    headers: dict[str, str], text: str) -> tuple[bool, str]:
    spec = spec.strip()
    if spec.startswith("status="):
        want = spec[len("status="):]
        return (str(status) == want, f"status want={want} got={status}")
    if spec.startswith("status_in="):
        wants = spec[len("status_in="):].split(",")
        return (str(status) in wants, f"status want∈{wants} got={status}")
    if spec.startswith("json:"):
        predicate = spec[len("json:"):]
        length = re.fullmatch(r"([^=]+?)\s*=?__len(>=|=)([0-9]+)__", predicate)
        if length:
            path, op, value = length.groups()
            items = jsonpath(path.strip(), body)
            size = len(items) if isinstance(items, list) else None
            expected = int(value)
            ok = size is not None and (size >= expected if op == ">=" else size == expected)
            return ok, f"json:{path} len={size} expected{op}{expected}"
        if predicate.endswith("__exists__") and "=" not in predicate:
            predicate = predicate[:-10] + "=__exists__"
        expr, _, want = predicate.partition("=")
        expr = expr.strip()
        got = jsonpath(expr, body)
        if isinstance(got, str):
            got_s = got
        else:
            got_s = "null" if got is None else json.dumps(got, ensure_ascii=False)
        if want in ("true", "false", "null"):
            if got is None:
                parent, _, name = expr.rpartition(".")
                obj = jsonpath(parent, body) if parent else body
                if not isinstance(obj, dict) or name not in obj:
                    return False, f"json:{expr} missing"
            return got is json.loads(want), f"json:{expr} expected JSON {want}"
        if want == "__decimal_id__":
            valid = (isinstance(got, str) and re.fullmatch(r"[1-9][0-9]{0,18}", got) is not None
                     and int(got) <= 2**63 - 1)
            return valid, f"json:{expr} expected positive int64 string"
        if want == "__positive_id__":
            return type(got) is int and got > 0, f"json:{expr} expected positive integer"
        if expr.endswith(".code") and want != "__exists__":
            return got_s == want, f"json:{expr} code mismatch"
        if want == "__exists__":
            # 字段在场语义：父对象（或列表）含该键即真（null 值也算在场）
            present = got is not None
            if not present and isinstance(body, dict):
                if "." in expr:
                    parent_path, _, leaf = expr.rpartition(".")
                    parent = jsonpath(parent_path, body)
                else:
                    parent, leaf = body, expr
                if isinstance(parent, dict):
                    present = leaf in parent
                elif isinstance(parent, list):
                    present = all(isinstance(e, dict) and leaf in e for e in parent) if parent else False
            return (present, f"json:{expr} exists={present}")
        return (got_s == want, f"json:{expr} want={want} got={got_s[:80]}")
    if spec.startswith("header:"):
        expr, _, want = spec[len("header:"):].partition("=")
        got = headers.get(expr.strip().lower())
        return (got is not None and (got == want or want == "__exists__"),
                f"header:{expr} want={want} got={got}")
    if spec.startswith("contains:"):
        needle = spec[len("contains:"):]
        return (needle in text, f"contains:{needle[:40]}")
    if spec.startswith("not_contains:"):
        needle = spec[len("not_contains:"):]
        return (needle not in text, f"not_contains:{needle[:40]}")
    if spec.startswith("body_nonempty"):
        return (bool(text), f"body_nonempty len={len(text)}")
    return (False, f"unknown assertion spec: {spec}")


def route_shape(key: str) -> str:
    """Match declared placeholders by segment, preserving method and static segments."""
    return re.sub(r"(?<=/)<[A-Za-z0-9_]+>(?=/|$)", "<p>", key)


def first_sse_data(stream, *, mcp=False) -> bytes:
    """Read one complete SSE data event, or the initial MCP heartbeat on an idle stream."""
    remaining = 65536
    data = []
    while remaining:
        line = stream.readline(remaining)
        if not line:
            break
        remaining -= len(line)
        if line in (b"\n", b"\r\n") and data:
            return b"\n".join(data)
        if mcp and not data and line in (b": heartbeat\n", b": heartbeat\r\n"):
            if stream.readline(remaining) not in (b"\n", b"\r\n"):
                raise ValueError("incomplete MCP heartbeat")
            return b": heartbeat"
        if line.startswith(b"data:"):
            data.append(line[5:].removeprefix(b" ").rstrip(b"\r\n"))
    raise ValueError("missing complete SSE event within 64 KiB")


class _NoRedirect(urllib.request.HTTPRedirectHandler):
    """Record the endpoint response. A download must be a separate request."""

    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None


class Executor:
    def __init__(self, base_url: str, outdir: Path, run_id: str, round_no: int,
                 candidate_sha: str, catalog_path: str, routes_path: str,
                 auth_mod: Any = None, fresh: bool = False, seeds: dict | None = None):
        self.base_url = base_url.rstrip("/")
        self.outdir = Path(outdir)
        self.outdir.mkdir(parents=True, exist_ok=True)
        self.run_id = run_id
        self.round = round_no
        self.sha = candidate_sha
        self.auth_mod = auth_mod
        self.cases = load_catalog(catalog_path)
        with open(routes_path, encoding="utf-8") as fh:
            self.routes = {route_shape(r["key"]): r for r in json.load(fh)["routes"]}
        self.ctx = Context(seeds)
        self.state_path = self.outdir / f"state-round{round_no}.json"
        binding = [run_id, round_no, candidate_sha, self.base_url,
                   hashlib.sha256(Path(catalog_path).read_bytes()).hexdigest(),
                   hashlib.sha256(Path(routes_path).read_bytes()).hexdigest()]
        self.receipt_lock = threading.RLock()
        self.state = {"done": [], "results": {}, "binding": binding}
        if self.state_path.exists():
            self.state = json.loads(self.state_path.read_text(encoding="utf-8"))
            if fresh or self.state.get("binding") != binding:
                raise ValueError("different run or candidate: use a new output directory")
            if self.state.get("pending_write"):
                raise ValueError("unresolved write: " + self.state["pending_write"])
        elif any((self.outdir / file).exists() for file in ("requests.jsonl", "results.jsonl")):
            raise ValueError("unbound evidence: use a new output directory")
        self.requests_fp = (self.outdir / "requests.jsonl").open("a", encoding="utf-8")
        self.results_fp = (self.outdir / "results.jsonl").open("a", encoding="utf-8")
        self.failures: list[dict] = []
        self.alias_abv: dict[str, str] = {}

    # ---- 记录 ----

    def log_request(self, rec: dict) -> None:
        rec["sanitized"] = True
        rec["req_url"] = sanitize_url(rec["req_url"], self.alias_abv)
        rec["req_headers"] = sanitize_headers(rec["req_headers"], self.alias_abv)
        rec["resp_headers"] = sanitize_headers(rec["resp_headers"], self.alias_abv)
        for k in ("req_body", "resp_text"):
            if k in rec and isinstance(rec[k], str) and rec[k]:
                try:
                    redact = sanitize_request if k == "req_body" else sanitize_tree
                    rec[k] = redact(json.loads(rec[k]), self.alias_abv)
                    rec[k + "_is_json"] = True
                except Exception:
                    rec[k] = sanitize_text(rec[k], self.alias_abv)
        if rec.get("error"):
            rec["error"] = sanitize_text(str(rec["error"]), self.alias_abv)
        self.requests_fp.write(json.dumps(rec, ensure_ascii=False) + "\n")
        self.requests_fp.flush()

    def record_result(self, case_id: str, outcome: str, detail: str,
                      attempts: int, duration_ms: int, assertion_fail: str = "") -> None:
        with self.receipt_lock:
            res = {"run_id": self.run_id, "round": self.round, "case_id": case_id,
                   "outcome": outcome, "detail": sanitize_text(detail, self.alias_abv)[:400],
                   "attempts": attempts, "duration_ms": duration_ms,
                   "assertion_fail": sanitize_text(assertion_fail, self.alias_abv)[:400],
                   "sha": self.sha, "ts": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())}
            self.results_fp.write(json.dumps(res, ensure_ascii=False) + "\n")
            self.results_fp.flush()
            self.state["results"][case_id] = {"outcome": outcome, "detail": res["detail"]}
            if self.state.get("pending_write") == case_id:
                self.state.pop("pending_write")
                if outcome in ("NO_RESPONSE", "EXECUTOR_ERROR"):
                    self.state.setdefault("unknown_writes", []).append(case_id)
            self.state["done"].append(case_id)
            if outcome not in ("PASS", "NA_JUSTIFIED", "DOC_ONLY_LEDGER"):
                self.failures.append(res)
                with (self.outdir / "failures.tsv").open("a", encoding="utf-8") as fp:
                    fp.write("\t".join([self.run_id, str(self.round), case_id, outcome,
                                        res["detail"], res["assertion_fail"], self.sha]) + "\n")
            self._save_state()

    def _save_state(self) -> None:
        with self.receipt_lock:
            tmp = self.state_path.with_suffix(".tmp")
            tmp.write_text(json.dumps(self.state, ensure_ascii=False), encoding="utf-8")
            os.replace(tmp, self.state_path)

    # ---- HTTP ----

    def _resolve_path(self, path: str) -> str:
        rendered = self.ctx.render(path)
        return rendered.split("\x00")[0]

    def do_attempt(self, case: dict) -> dict:
        """执行一次 HTTP 尝试并脱敏落盘。"""
        method = case["method"].upper()
        for template in (case["path"], case["scenario"]):
            rendered = self.ctx.render(template)
            if "\x00" in rendered:
                return {"error": "PARAM_UNRESOLVED", "detail": rendered.partition("\x00")[2]}
        raw_path = self._resolve_path(case["path"])
        body: dict | None = None
        headers = {"Accept": "application/json"}
        # 链式 scenario：指令段以 | 相接（仅在前缀处切开，JSON 内的 | 不受影响）。
        # 段类型：query: / hdr:(kv 分号分隔) / idem:KEY[|{json}] / s3put: / s3get: /
        # 其余（裸 { 开头 JSON）为请求体。多段允许组合（hdr:Origin=...|hdr:did=...|{json}）。
        import re as _sre
        segs = (
            _sre.split(r"\|(?=(?:query:|hdr:|idem:|s3put:|s3get:|\{))", case["scenario"])
            if case["scenario"]
            else []
        )
        scenario = ""
        for seg in segs:
            seg = seg.strip()
            if not seg:
                continue
            if seg.startswith("idem:"):
                # 固定幂等键：idem:KEY|{json}（rest 空 = 纯幂等冲突负例）
                idem_part, _, rest = seg[5:].partition("|")
                case = dict(case)
                case["idem_key"] = idem_part.strip()
                rest = rest.strip()
                if not rest:
                    continue
                seg = rest
            if seg.startswith("query:"):
                q = self.ctx.render(seg[6:].strip(), query=True).split("\x00")[0]
                raw_path = raw_path + ("&" if "?" in raw_path else "?") + q.lstrip("?")
            elif seg.startswith("hdr:"):
                for kv in seg[4:].split(";"):
                    if "=" in kv:
                        hk, hv = kv.split("=", 1)
                        headers[hk.strip()] = self.ctx.render(hv.strip()).split("\x00")[0]
            elif seg.startswith(("s3put:", "s3get:")):
                scenario = seg  # 终段：交给下方 S3 分支
            else:
                rendered = self.ctx.render(seg)
                if "\x00__unresolved__" in rendered:
                    return {"error": "PARAM_UNRESOLVED", "detail": rendered.split("\x00")[1]}
                try:
                    body = json.loads(rendered)
                except json.JSONDecodeError as exc:
                    return {"error": "SCENARIO_BAD_JSON", "detail": str(exc)}
                headers["Content-Type"] = "application/json"
        if self.auth_mod:
            auth_err = self.auth_mod.apply(case, method, raw_path, headers, body)
            if auth_err:
                return {"error": "AUTH_SETUP_FAILED", "detail": auth_err}
        import hashlib as _h
        sent_raw: bytes | None = None
        sent_md5 = ""
        url = f"{self.base_url}{raw_path}"
        if scenario and scenario.startswith("s3get:"):
            # S3 预签下载：scenario "s3get:{{dl_url}}" → GET 原始字节
            url = self.ctx.render(scenario[6:].strip()).split("\x00")[0]
            method = "GET"
            body = None
            headers.pop("Content-Type", None)
        elif scenario and scenario.startswith("s3put:"):
            # S3 直传：scenario "s3put:{{presigned_url}}|<正文文本>"
            url_part, _, raw_body = scenario[6:].partition("|")
            url = self.ctx.render(url_part.strip()).split("\x00")[0]
            if raw_body.startswith("bytes:"):
                sent_raw = self.ctx.vars.get(raw_body[6:])
                if not isinstance(sent_raw, bytes) or not sent_raw:
                    return {"error": "PARAM_UNRESOLVED", "detail": "binary fixture unavailable"}
            else:
                sent_raw = raw_body.encode("utf-8")
            sent_md5 = _h.md5(sent_raw).hexdigest()  # nosemgrep:python.lang.security.insecure-hash-algorithms-md5.insecure-hash-algorithm-md5 — matches the backend legacy contract, not a new digest scheme
            headers.setdefault("Content-Type", "application/octet-stream")
            method = "PUT"
            body = None
        attempt_id = uuid.uuid4().hex[:12]
        t0 = time.monotonic()
        if method not in ("GET", "HEAD"):
            self.state["pending_write"] = case["case_id"]
            self._save_state()
        status, resp_headers, resp_text, err, resp_bytes = self._http(method, url, headers, body, raw=sent_raw)
        dur = int((time.monotonic() - t0) * 1000)
        resp_md5 = _h.md5(resp_bytes).hexdigest() if resp_bytes else ""  # nosemgrep:python.lang.security.insecure-hash-algorithms-md5.insecure-hash-algorithm-md5 — matches the backend legacy contract, not a new digest scheme
        try:
            resp_json = json.loads(resp_text) if resp_text else None
        except Exception:
            resp_json = None
        rec = {"run_id": self.run_id, "round": self.round, "attempt_id": attempt_id,
               "case_id": case["case_id"], "operation": f"{method} {case['path']}",
               "sha": self.sha, "ts": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
               "duration_ms": dur, "method": method, "req_url": url,
               "req_headers": headers,
               "req_body": json.dumps(body, ensure_ascii=False) if body is not None else None,
               "status": status, "resp_headers": resp_headers, "resp_text": resp_text,
               "error": err}
        digest = _h.sha256(resp_bytes).hexdigest()
        mime = next((v for k, v in resp_headers.items() if k.lower() == "content-type"), "")
        media = mime.partition(";")[0].strip().lower()
        if resp_bytes and (case["path"] == "/s3/download" or
                           media.startswith(("audio/", "video/", "image/")) or
                           media in ("application/octet-stream", "application/zip", "application/pdf")):
            rec["resp_text"] = {"size": len(resp_bytes), "type": media, "sha256": digest}
        if sent_raw is not None:
            rec["req_body"] = {"size": len(sent_raw), "sha256": _h.sha256(sent_raw).hexdigest(),
                               "type": headers["Content-Type"]}
        self.log_request(rec)
        return {"status": status, "headers": {k.lower(): v for k, v in resp_headers.items()},
                "body": resp_json, "text": resp_text, "dur": dur, "error": err,
                "sent_md5": sent_md5, "resp_md5": resp_md5, "resp_sha256": digest}

    def _http(self, method: str, url: str, headers: dict, body: dict | None,
              raw: bytes | None = None):
        req = urllib.request.Request(url, method=method)
        for k, v in headers.items():
            req.add_header(k, v)
        data = raw if raw is not None else (
            json.dumps(body, ensure_ascii=False).encode("utf-8") if body is not None else None)
        try:
            opener = urllib.request.build_opener(_NoRedirect)
            # MCP first emits an idle heartbeat after 30 seconds.
            mcp = method == "GET" and urllib.parse.urlsplit(url).path == "/api/v1/mcp"
            with opener.open(req, data=data, timeout=40 if mcp else 30) as resp:
                sse = resp.headers.get_content_type() == "text/event-stream"
                payload = first_sse_data(resp, mcp=mcp) if sse else resp.read()
                return resp.status, dict(resp.headers), payload.decode("utf-8", "replace"), None, payload
        except urllib.error.HTTPError as exc:
            with exc:
                payload = exc.read() or b""
            return exc.code, dict(exc.headers or {}), payload.decode("utf-8", "replace"), None, payload
        except Exception as exc:
            return 0, {}, "", f"NO_RESPONSE {type(exc).__name__}: {exc}", b""

    # ---- 用例 ----

    def run_case(self, case: dict) -> str:
        case_id = case["case_id"]
        if case_id in self.state["done"]:
            return self.state["results"].get(case_id, {}).get("outcome", "SKIP_DONE")
        if case["applicability"] == "doc-only":
            self.record_result(case_id, "DOC_ONLY_LEDGER",
                               (case.get("evidence_required") or "")[:200], 0, 0)
            return "DOC_ONLY_LEDGER"
        deps = split_field(case["depends_on"])
        missing = [d for d in deps
                   if self.state["results"].get(d, {}).get("outcome") not in ("PASS", "NA_JUSTIFIED")]
        if missing:
            self.record_result(case_id, "DEPENDENCY_BLOCKED",
                               f"deps not passed: {','.join(missing)}", 0, 0)
            return "DEPENDENCY_BLOCKED"
        key_path = re.sub(r"\{\{([A-Za-z0-9_]+)\}\}", r"<\1>", case["path"])
        key = f"{case['method'].upper()} {key_path}"
        if route_shape(key) not in self.routes and case["applicability"] != "evidence-only":
            self.record_result(case_id, "ROUTE_MISSING", f"{key} not in runtime routes", 0, 0)
            return "ROUTE_MISSING"
        attempts = 0
        t0 = time.monotonic()
        last_fail = ""
        outcome, detail = "FAIL", ""
        # A business failure must never replay a write. Retry transport failures only on reads.
        max_attempts = 2 if case["method"].upper() in ("GET", "HEAD") else 1
        for _ in range(max_attempts):
            attempts += 1
            r = self.do_attempt(case)
            if (r.get("error") or "").startswith("NO_RESPONSE"):
                outcome, detail = "NO_RESPONSE", "transport failed"
                continue
            detail = ""
            if r.get("error") in ("PARAM_UNRESOLVED", "SCENARIO_BAD_JSON", "AUTH_SETUP_FAILED"):
                outcome, detail = "FIXTURE_ERROR", f"{r['error']}: {str(r.get('detail', ''))[:200]}"
                last_fail = detail
                break
            specs = [t.strip() for t in case["assertions"].replace(";", "|").split("|") if t.strip()] \
                or [f"status={case['expected_http'] or '200'}"]
            fails = []
            for spec in specs:
                spec = self.ctx.render(spec)
                if "\x00" in spec:
                    fails.append("assertion variable missing")
                    continue
                if spec.startswith("sha256="):
                    expected_hash = spec.partition("=")[2]
                    ok = bool(re.fullmatch("[0-9a-f]{64}", expected_hash)) and expected_hash == r.get("resp_sha256")
                    m = "response SHA-256 mismatch"
                elif spec.startswith("md5_eq:"):
                    expect_var = spec[len("md5_eq:"):]
                    expect = self.ctx.vars.get(expect_var)
                    ok = expect is not None and expect == r.get("resp_md5")
                    m = f"md5_eq:{expect_var} expect={expect} got={r.get('resp_md5')}"
                else:
                    ok, m = check_assertion(spec, r["status"], r["body"], r["headers"], r["text"])
                if not ok:
                    fails.append(m)
            expected = case["expected_business"].strip()
            if expected.isdecimal() and isinstance(r["body"], dict) and "code" in r["body"]:
                if str(r["body"]["code"]) != expected:
                    fails.append(f"business code expected {expected}, got {r['body']['code']}")
            if fails:
                last_fail = "; ".join(fails)
                outcome = "ASSERT_FAIL"
            else:
                self.ctx.apply_param_sources(case["param_sources"], r["body"], r["headers"],
                                             r["status"], md5_hint=r)
                outcome, detail = "PASS", f"status={r['status']} dur={r['dur']}ms"
            break
        detail = detail or last_fail
        self.record_result(case_id, outcome, detail, attempts,
                           int((time.monotonic() - t0) * 1000),
                           assertion_fail=last_fail if outcome != "PASS" else "")
        return outcome

    def run_all(self, only: list[str] | None = None) -> dict:
        order = topo_sort(self.cases)
        if not order or (only is not None and (not only or set(only) - {c["case_id"] for c in order})):
            raise ValueError("empty or unknown case selection")
        stats: dict[str, int] = {}
        for case in order:
            if only and case["case_id"] not in only:
                continue
            if case["case_id"] in self.state["results"]:
                oc = self.state["results"][case["case_id"]]["outcome"]
                stats[oc] = stats.get(oc, 0) + 1
                continue
            if case["applicability"] == "explicit-na":
                self.record_result(case["case_id"], "NA_REVIEW", case["scenario"][:200], 0, 0)
                stats["NA_REVIEW"] = stats.get("NA_REVIEW", 0) + 1
                continue
            try:
                oc = self.run_case(case)
            except Exception as exc:
                self.record_result(case["case_id"], "EXECUTOR_ERROR",
                                   f"{type(exc).__name__}: {exc}", 0, 0)
                oc = "EXECUTOR_ERROR"
            stats[oc] = stats.get(oc, 0) + 1
        return stats


def topo_sort(cases: list[dict]) -> list[dict]:
    by_id = {c["case_id"]: c for c in cases}
    if len(by_id) != len(cases):
        raise ValueError("duplicate case IDs")
    visiting = set()
    seen: set[str] = set()
    out: list[dict] = []

    def visit(c: dict) -> None:
        if c["case_id"] in seen:
            return
        if c["case_id"] in visiting:
            raise ValueError("cyclic dependency: " + c["case_id"])
        visiting.add(c["case_id"])
        for dep in split_field(c.get("depends_on", "")):
            if dep in by_id:
                visit(by_id[dep])
        visiting.remove(c["case_id"])
        seen.add(c["case_id"])
        out.append(c)
    for c in cases:
        visit(c)
    return out


def load_binary_fixtures(value: str, seeds: dict[str, Any]) -> None:
    """Read explicit local fixture files for bytes: upload scenarios."""
    manifest = json.loads(value)
    if not isinstance(manifest, dict):
        raise ValueError("AA_BINARY_FIXTURES must be a JSON object")
    for name, filename in manifest.items():
        if not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]*", name) or name in seeds:
            raise ValueError(f"Invalid or duplicate binary fixture name: {name}")
        if not isinstance(filename, str) or not Path(filename).is_file():
            raise ValueError(f"Binary fixture unavailable: {name}")
        content = Path(filename).read_bytes()
        if not content:
            raise ValueError(f"Binary fixture is empty: {name}")
        seeds[name] = content


def main() -> int:
    ap = argparse.ArgumentParser()
    sub = ap.add_subparsers(dest="cmd", required=True)
    st = sub.add_parser("selftest")
    st.add_argument("--outdir", default="/tmp/aa-selftest")
    run = sub.add_parser("run")
    run.add_argument("--round", type=int, required=True)
    run.add_argument("--catalog", required=True)
    run.add_argument("--routes", required=True)
    run.add_argument("--outdir", required=True)
    run.add_argument("--base-url", default=os.environ.get("AA_BASE_URL", "http://127.0.0.1:9080"))
    run.add_argument("--sha", default=os.environ.get("AA_SHA", "unknown"))
    run.add_argument("--only")
    run.add_argument("--fresh", action="store_true")
    args = ap.parse_args()
    if args.cmd == "selftest":
        return selftest(args.outdir)
    auth_mod = None
    seeds = json.loads(os.environ.get("AA_SEEDS", "{}"))
    cred_path = os.environ.get("AA_CRED_FILE", "")
    if cred_path and os.path.exists(cred_path):
        from aa_auth import AuthManager, Credentials
        creds = Credentials(cred_path)
        auth_mod = AuthManager(args.base_url, creds)
        auth_mod.tokens = {a: dict(info) for a, info in (creds._data.get("user_tokens") or {}).items()}
        for actor, info in (creds._data.get("user_tokens") or {}).items():
            seeds[f"uid_{actor}"] = info.get("uid")
            seeds[f"did_{actor}"] = info.get("did")
            if info.get("refreshtoken"):
                seeds[f"rtk_{actor}"] = info["refreshtoken"]
        if creds._data.get("owner_user_id"):
            seeds["owner_user_id"] = creds._data["owner_user_id"]
    load_binary_fixtures(os.environ.get("AA_BINARY_FIXTURES", "{}"), seeds)
    ex = Executor(args.base_url, Path(args.outdir), os.environ.get("AA_RUN_ID", "fhaa-dev"),
                  args.round, args.sha, args.catalog, args.routes,
                  auth_mod=auth_mod, fresh=args.fresh, seeds=seeds)
    only = [s.strip() for s in args.only.split(",") if s.strip()] if args.only is not None else None
    stats = ex.run_all(only)
    print(json.dumps({"round": args.round, "stats": stats}, ensure_ascii=False))
    return 0 if stats.get("PASS") and set(stats) <= {"PASS", "DOC_ONLY_LEDGER"} else 3


def selftest(outdir: str) -> int:
    """API-01 自检：脱敏、断言引擎、xlsx、参数上下文。"""
    out = Path(outdir)
    out.mkdir(parents=True, exist_ok=True)
    abv: dict[str, str] = {}
    sample = {"token": "eyJhbGciOiJI.abc.def", "user_id": 123456789012345678,
              "phone": "13812345678", "code": "1234", "nested": {"authorization": "Bearer xyz"}}
    sanitized = sanitize_tree(sample, abv)
    assert sanitized["token"].startswith("<secret-"), sanitized
    assert sanitized["phone"].startswith("<phone-"), sanitized
    assert sanitized["nested"]["authorization"].startswith("<secret-"), sanitized
    assert "13812345678" not in json.dumps(sanitized)
    url = sanitize_url("http://x/api?token=secretvalue123&ok=1", abv)
    assert "secretvalue123" not in url and "ok=1" in url, url
    ok, msg = check_assertion("json:data.list=__len>=1__", 200,
                              {"data": {"list": [1]}}, {}, "")
    assert ok, msg
    ok, _ = check_assertion("json:code=200", 200, {"code": 200}, {}, "")
    assert ok
    ok2, _ = check_assertion("status=200", 404, None, {}, "")
    assert not ok2
    xlsx = out / "selftest.xlsx"
    build_xlsx(str(xlsx), [{"name": "自检", "rows": [["case", "状态"], ["=cmd()", "PASS"]]}])
    assert xlsx.stat().st_size > 500
    ctx = Context({"a": "1"})
    assert ctx.render("x={{a}}") == "x=1"
    assert "\x00__unresolved__" in ctx.render("y={{b}}")
    jp = jsonpath("data.list[0]", {"data": {"list": [{"k": "v"}]}})
    assert jp == {"k": "v"}, jp
    print("SELFTEST PASS: sanitize/assert/xlsx/context/jsonpath")
    return 0


if __name__ == "__main__":
    sys.exit(main())
