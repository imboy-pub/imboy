#!/usr/bin/env python3
"""API 验收执行器 — 认证域实现。

三个认证域（契约证据见任务包 run/notes/auth_contracts.json）：
1. human_jwt   — /api/v1 人类面：POST /passport/login → Authorization: Bearer <token>
2. internal_hmac — /api/internal/v1：ibs_ 凭证逐请求 HMAC（IMBOY-INTERNAL-V1 canonical 12 行）
3. adm_cookie  — /api/adm：RSA-OAEP-SHA256(md5(pwd)) + captcha + csrf_token → Cookie 会话

执行器通过 Executor(auth_mod=...) 注入；apply(case, method, path, headers, body)
按 case 的 fixture_ref/auth 域选择凭证并改写 headers。
"""
from __future__ import annotations

import base64
import hashlib
import hmac
import json
import os
import secrets
import time
import urllib.parse
import urllib.request
from typing import Any


class Credentials:
    """受控凭证存储：仅内存 + 受控临时文件（AA_CRED_FILE，chmod 600）。"""

    def __init__(self, cred_file: str | None = None):
        self._data: dict[str, Any] = {}
        self.path = cred_file or os.environ.get("AA_CRED_FILE", "")
        if self.path and os.path.exists(self.path):
            with open(self.path, encoding="utf-8") as fh:
                self._data = json.load(fh)

    def get(self, key: str) -> str | None:
        return os.environ.get("AA_" + key.upper()) or self._data.get(key)

    def set(self, key: str, value: Any) -> None:
        self._data[key] = value
        path = self.path
        if path:
            os.makedirs(os.path.dirname(path) or ".", exist_ok=True)
            fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
            with os.fdopen(fd, "w", encoding="utf-8") as fh:
                json.dump(self._data, fh)


class AuthManager:
    def __init__(self, base_url: str, creds: Credentials):
        self.base_url = base_url.rstrip("/")
        self.creds = creds
        self.tokens: dict[str, dict] = {}  # actor -> {token, uid, did, refreshtoken}
        self.web_tokens: dict[str, dict] = {}
        self.adm_cookies: dict[str, str] = {}

    # ---------- human JWT ----------

    def signup_and_login(self, actor: str, account: str, password: str,
                         nickname: str | None = None) -> dict:
        """注册+登录（local 万能码）。返回 token 组。

        did 必须走 HTTP header（passport_handler:login 用 cowboy_req:header
        取设备身份；只放表单会拿到 <<>> → 签出 legacy 无 did/ep claims 的
        token，native journal 路由（role/transfer/mute/offline 等）必 706）。
        """
        master = self.creds.get("master_code") or "abc12345"
        did = "fhaa-device-" + actor
        dname = nickname or actor
        dev_headers = {"did": did, "dname": dname, "cos": "ios"}
        r = self._post_form("/api/v1/passport/signup",
                            {"type": "email", "account": account, "pwd": password,
                             "rsa_encrypt": "0", "code": master,
                             "nickname": dname, "did": did, "cos": "ios"},
                            extra_headers=dev_headers)
        # 已注册（重复引导/竞争）不视为失败：登录才是硬要求
        if r.get("code") not in (0, "0"):
            self._signup_note = f"signup code={r.get('code')} (proceed to login)"
        r2 = self._post_form("/api/v1/passport/login",
                             {"type": "email", "account": account, "pwd": password,
                              "rsa_encrypt": "0", "cos": "ios"},
                             extra_headers=dev_headers)
        payload = r2.get("payload") or {}
        if not payload.get("token"):
            raise RuntimeError(f"login failed: {json.dumps(r2, ensure_ascii=False)[:200]}")
        info = {"token": payload["token"], "refreshtoken": payload.get("refreshtoken", ""),
                "uid": payload.get("uid") or payload.get("user_id"), "did": did,
                "account": account}
        self.tokens[actor] = info
        return info

    def apply_web(self, actor: str, headers: dict) -> None:
        """Use the Web login contract and a separate device for the same fixture."""
        info = self.tokens.get(actor)
        if not info:
            raise RuntimeError(f"missing Web actor {actor}")
        device = {"did": f"fhaa-web-{actor}", "cos": "web", "dname": "FHAA Web",
                  "Origin": "http://localhost:8082"}
        if actor not in self.web_tokens:
            reply = self._post_form("/api/v1/web/passport/login", {
                "type": "email", "account": info["account"], "pwd": info["password"],
                "rsa_encrypt": "0", "cos": "web",
            }, extra_headers=device)
            data = reply.get("payload") or {}
            if (reply.get("code") != 0 or not data.get("token") or not info.get("uid")
                    or str(data.get("uid")) != str(info["uid"])):
                raise RuntimeError(f"Web fixture login failed for {actor}: {reply.get('code')}")
            self.web_tokens[actor] = data
        headers.update(device)
        headers["Authorization"] = "Bearer " + self.web_tokens[actor]["token"]

    def apply_human(self, actor: str, headers: dict) -> None:
        info = self.tokens.get(actor)
        if not info:
            raise RuntimeError(f"no token for actor {actor}; bootstrap first")
        headers["Authorization"] = "Bearer " + info["token"]
        headers.setdefault("did", info["did"])
        headers.setdefault("cos", "ios")
        headers.setdefault("vsn", "4.9.9")
        headers.setdefault("pkg", "pub.imboy")
        key = self.creds.get("native_test_sign_key")
        if key and not any(k.lower() == "sign" for k in headers):
            plain = "|".join(headers[k] for k in ("did", "vsn", "cos", "pkg"))
            signature = hmac.digest(key.encode(), plain.encode(), "sha256")
            headers.update(sign=base64.b64encode(signature).decode(), method="sha256")

    # ---------- internal HMAC ----------

    def sign_internal(self, method: str, path: str, headers: dict,
                      body: bytes | None, idem_key: str | None) -> None:
        """按 IMBOY-INTERNAL-V1 canonical 签名（契约：auth_contracts.json）。"""
        cred = self.creds.get("ibs_credential") or ""
        if "." not in cred:
            raise RuntimeError("ibs_credential missing or malformed (need ibs_<id>.<secret>)")
        prefix, secret = cred.split(".", 1)
        org = self.creds.get("ibs_organization") or ""
        parsed = urllib.parse.urlsplit(path)
        p, q = parsed.path, parsed.query
        ts = str(int(time.time()))
        nonce = "".join(secrets.choice("0123456789abcdefghijklmnopqrstuvwxyz"
                                       "ABCDEFGHIJKLMNOPQRSTUVWXYZ_-") for _ in range(24))
        body_bytes = body or b""
        body_hash = hashlib.sha256(body_bytes).hexdigest()
        canonical = "\n".join([
            "IMBOY-INTERNAL-V1", "sha256", prefix, org, method.upper(), p, q,
            headers.get("Content-Type", ""), idem_key or "", body_hash, ts, nonce,
        ])
        sig = hmac.new(secret.encode(), canonical.encode(), hashlib.sha256).hexdigest()
        headers["x-imboy-credential"] = prefix
        headers["x-imboy-timestamp"] = ts
        headers["x-imboy-nonce"] = nonce
        headers["x-imboy-signature"] = "sha256=" + sig
        headers["x-imboy-organization"] = org
        if idem_key:
            headers["idempotency-key"] = idem_key
        headers.pop("Authorization", None)  # 契约禁止

    # ---------- adm ----------

    def adm_login(self, account: str, password: str, adm_client: Any = None) -> str:
        """需要 RSA 公钥加密；由引导脚本注入 adm_client（不阻塞执行器主面）。"""
        meta = self._get_json("/api/adm/passport/meta")
        csrf = (meta.get("payload") or {}).get("csrf_token", "")
        if adm_client is None:
            raise RuntimeError("adm_login needs adm_client (RSA pwd encoder)")
        pwd_b64 = adm_client(password, (meta.get("payload") or {}).get("public_key", ""))
        body = urllib.parse.urlencode({"account": account, "pwd": pwd_b64,
                                       "captcha": "1234", "csrf_token": csrf}).encode()
        req = urllib.request.Request(self.base_url + "/api/adm/passport/do_login", data=body,
                                     headers={"Content-Type": "application/x-www-form-urlencoded"})
        resp = urllib.request.urlopen(req, timeout=15)  # nosemgrep:python.lang.security.audit.dynamic-urllib-use-detected.dynamic-urllib-use-detected — acceptance tool intentionally fetches operator-provided target URLs
        jar = {}
        for c in (resp.headers.get_all("Set-Cookie") or []):
            first = c.split(";", 1)[0]
            k, _, v = first.partition("=")
            jar[k.strip()] = v.strip()
        cookie = "; ".join(f"{k}={v}" for k, v in jar.items())
        self.adm_cookies[account] = cookie
        return cookie

    def apply_adm(self, headers: dict) -> None:
        account = self.creds.get("adm_account") or "adm"
        if account not in self.adm_cookies:
            self.adm_login(account, self.creds.get("adm_password") or "")
        headers["Cookie"] = self.adm_cookies[account]

    # ---------- executor 接口 ----------

    def apply(self, case: dict, method: str, path: str, headers: dict,
              body: dict | None) -> str | None:
        """按 fixture_ref 选择认证域：human:<actor> / internal / adm / open。"""
        ref = (case.get("fixture_ref") or "").strip()
        domain = ref.split(":", 1)[0] if ref else "human"
        if domain in ("jwt", "jwt_human"):
            # auto-scenario 行的 OpenAPI security 映射写作裸 jwt/jwt_human；
            # 执行器 fixture_ref 合同为 human:<actor>，缺省 u1。
            domain = "human"
        body_bytes = json.dumps(body, ensure_ascii=False).encode() if body is not None else None
        if domain == "human":
            if case.get("idem_key"):
                headers["idempotency-key"] = case["idem_key"]
            actor = ref.split(":", 1)[1] if ":" in ref else "u1"
            if path.startswith("/api/v1/web/"):
                self.apply_web(actor, headers)
            else:
                self.apply_human(actor, headers)
        elif domain == "internal":
            is_mutation = method.upper() not in ("GET", "HEAD")
            idem = None
            if is_mutation:
                idem = (case.get("idem_key")
                        or f"fhaa-{method.lower()}-{int(time.time() * 1000)}-{secrets.token_hex(4)}")
            self.sign_internal(method, path, headers, body_bytes, idem)
        elif domain == "adm":
            self.apply_adm(headers)
        elif domain in ("none", "open", ""):
            pass
        else:
            return f"unknown auth domain: {ref}"
        return None

    # ---------- http helpers ----------

    def _post_form(self, path: str, form: dict, extra_headers: dict | None = None) -> dict:
        data = urllib.parse.urlencode(form).encode()
        headers = {"Content-Type": "application/x-www-form-urlencoded"}
        if extra_headers:
            headers.update(extra_headers)
        req = urllib.request.Request(self.base_url + path, data=data, headers=headers)
        try:
            with urllib.request.urlopen(req, timeout=15) as resp:  # nosemgrep:python.lang.security.audit.dynamic-urllib-use-detected.dynamic-urllib-use-detected — acceptance tool intentionally fetches operator-provided target URLs
                return json.loads(resp.read().decode())
        except urllib.error.HTTPError as exc:
            try:
                return json.loads(exc.read().decode())
            except Exception:
                return {"code": exc.code, "msg": "http error"}

    def _get_json(self, path: str) -> dict:
        req = urllib.request.Request(self.base_url + path)
        try:
            with urllib.request.urlopen(req, timeout=15) as resp:  # nosemgrep:python.lang.security.audit.dynamic-urllib-use-detected.dynamic-urllib-use-detected — acceptance tool intentionally fetches operator-provided target URLs
                return json.loads(resp.read().decode())
        except urllib.error.HTTPError as exc:
            try:
                return json.loads(exc.read().decode())
            except Exception:
                return {"code": exc.code, "msg": "http error"}


def bootstrap_users(base_url: str, creds: Credentials, actors: list[dict]) -> dict:
    """合成用户引导：HTTP 注册+登录（seed 不得代替创建接口验收——此处仅造数据）。"""
    am = AuthManager(base_url, creds)
    for spec in actors:
        am.signup_and_login(spec["actor"], spec["account"], spec["password"],
                            spec.get("nickname"))
    creds.set("user_tokens", am.tokens)
    return am.tokens
