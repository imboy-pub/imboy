#!/usr/bin/env python3
"""API 验收执行器 — 递归脱敏模块。

脱敏对象：URL、headers、请求/响应正文、异常文本、服务日志。
脱敏面：密钥、令牌、密码、验证码、Cookie、签名、签名链接、个人数据（手机号/邮箱/证件号）。
用稳定别名保持报告内关联（alias_by_value）。
"""
from __future__ import annotations

import hashlib
import re
from typing import Any
from urllib.parse import unquote

# 命中这些 key（不区分大小写）的值整体替换。
SENSITIVE_SUBSTRINGS = (
    "authinfo", "code_verifier", "assertion", "stream_key", "upload_key",
    "password", "passwd", "secret", "token", "signature", "credential",
    "authorization", "cookie", "apikey", "api_key", "pwd", "mobile", "phone", "ticket",
)
# 验证码类 key（不命中业务 code 字段）
VERIFY_CODE_KEYS = {"otc", "tk", "code_sent", "verify_code", "verification_code", "vcode",
                    "captcha", "otp", "sms_code", "email_code", "auth_code"}
HEADER_ALWAYS_REDACT = {
    "x-cs-shop-key", "x-cs-visit-token", "mcp-session-id",
    "authorization", "cookie", "set-cookie", "x-auth-token", "x-api-key",
    "sign", "x-imboy-token", "x-request-signature", "x-signature", "x-timestamp", "x-nonce",
    "x-client-secret", "proxy-authorization",
}

PERSON_PATTERNS = [
    ("phone", re.compile(r"(?<!\d)1[0-9]\d{9}(?!\d)")),
    ("email", re.compile(r"[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\.[A-Za-z]{2,}")),
    ("idcard", re.compile(r"(?<!\d)\d{17}[\dXx](?!\d)")),
]

ID_KEY_PATTERNS = {"user_id", "id", "group_id", "target_id", "owner_id", "sender_id",
                   "receiver_id", "to_id", "from_id", "friend_id", "device_id",
                   "org_id", "dept_id", "workspace_id", "project_id", "channel_id",
                   "message_id", "conversation_id", "file_id", "attach_id"}


def _alias(value: str, alias_by_value: dict[str, str], prefix: str = "v") -> str:
    """对同一原始值生成稳定短别名（报告内关联）。"""
    if value not in alias_by_value:
        digest = hashlib.sha256(value.encode("utf-8")).hexdigest()[:10]
        alias_by_value[value] = f"<{prefix}-{digest}>"
    return alias_by_value[value]


def _is_sensitive_key(key: str) -> bool:
    k = key.strip().lower()
    if k in HEADER_ALWAYS_REDACT or k in VERIFY_CODE_KEYS:
        return True
    return any(p in k for p in SENSITIVE_SUBSTRINGS)


def _is_credentialish(value: str) -> bool:
    """值形态像凭证：JWT / 长随机串 / 平台凭证前缀。"""
    if not isinstance(value, str) or len(value) < 20:
        return False
    if re.fullmatch(r"[A-Za-z0-9-_]+\.[A-Za-z0-9-_]+\.[A-Za-z0-9-_]+", value):
        return True  # JWT 形态
    if re.fullmatch(r"ibs_[A-Za-z0-9_-]+(?:\.[A-Za-z0-9_-]+)?", value):
        return True
    if re.fullmatch(r"[A-Za-z0-9+/_=-]{48,}", value):
        return True
    return False


def sanitize_value(key: str, value: Any, alias_by_value: dict[str, str]) -> Any:
    if value is None:
        return None
    if isinstance(value, str):
        out = value
        if key.lower() in ("phone", "mobile"):
            return _alias(out, alias_by_value, "phone")
        if _is_sensitive_key(key) or _is_credentialish(out):
            return _alias(out, alias_by_value, "secret")
        if out.startswith(("imboy://", "https://", "http://", "/")):
            return sanitize_url(out, alias_by_value)
        out = _mask_query_values(out, alias_by_value)
        for kind, pat in PERSON_PATTERNS:
            out = pat.sub(lambda m, kd=kind: _alias(m.group(0), alias_by_value, kd), out)
        return out
    if isinstance(value, (int, float, bool)):
        if isinstance(value, int) and key in ID_KEY_PATTERNS and value > 100000:
            return _alias(str(value), alias_by_value, "id")
        if isinstance(value, int) and 10000000000 <= value <= 19999999999:
            return _alias(str(value), alias_by_value, "phone")
        return value
    if isinstance(value, dict):
        return {k: sanitize_value(str(k), v, alias_by_value) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [sanitize_value(key, v, alias_by_value) for v in value]
    return value


def sanitize_tree(obj: Any, alias_by_value: dict[str, str] | None = None) -> Any:
    abv = alias_by_value if alias_by_value is not None else {}
    if isinstance(obj, dict) and "payload" in obj:
        # Payload codes can grant membership. Keep the envelope business code visible.
        return {k: sanitize_request(v, abv) if k == "payload" and isinstance(v, (list, dict))
                else sanitize_value(k, v, abv) for k, v in obj.items()}
    return sanitize_value("", obj, abv)


def sanitize_request(obj: Any, aliases: dict[str, str]) -> Any:
    if isinstance(obj, dict):
        return {k: (_alias(str(v), aliases, "code") if k == "code" else
                    sanitize_request(v, aliases) if isinstance(v, (list, dict)) else
                    sanitize_value(k, v, aliases)) for k, v in obj.items()}
    if isinstance(obj, list):
        return [sanitize_request(v, aliases) for v in obj]
    return sanitize_tree(obj, aliases)


def _mask_webhook_path(value: str, aliases: dict[str, str]) -> str:
    return re.sub(r"(/api/v1/webhook/channel/)([^/?#\s]+)",
                  lambda m: m[1] + _alias(m[2], aliases, "secret"), value)


def _mask_query_values(text: str, aliases: dict[str, str]) -> str:
    def redact(match: re.Match) -> str:
        raw_key, value = match.group(2), match.group(3)
        key = unquote(raw_key).lower()
        if (
            key in {"code", "account", "state", "nonce"}
            or _is_sensitive_key(key)
            or _is_credentialish(value)
            or len(value) > 32
        ):
            return f"{match.group(1)}{raw_key}={_alias(value, aliases, 'q')}"
        return match.group(0)

    return re.sub(r"""([?&])([A-Za-z0-9_.%-]+)=([^&\s"'<>#\x5c]+)""", redact, text)


def sanitize_url(url: str, alias_by_value: dict[str, str]) -> str:
    out = _mask_webhook_path(url, alias_by_value)
    for kind, pat in PERSON_PATTERNS:
        out = pat.sub(lambda m: _alias(m.group(0), alias_by_value, kind), out)

    out = _mask_query_values(out, alias_by_value)
    out = re.sub(r"/ibs_[A-Za-z0-9_-]{12,}",
                 lambda m: "/" + _alias(m.group(0)[1:], alias_by_value, "cred"), out)
    return out


def sanitize_headers(headers: "dict[str, str] | list[tuple[str, str]]",
                     alias_by_value: dict[str, str]) -> dict[str, str]:
    items = headers.items() if isinstance(headers, dict) else headers
    out: dict[str, str] = {}
    for k, v in items:
        kk, vv = str(k), str(v)
        if kk.lower() == "sec-websocket-protocol":
            out[kk] = ", ".join(x if x == "imboy.v2" else _alias(x, alias_by_value, "hdr")
                                for x in map(str.strip, vv.split(",")))
        elif kk.lower() in HEADER_ALWAYS_REDACT or _is_credentialish(vv):
            out[kk] = _alias(vv, alias_by_value, "hdr")
        else:
            out[kk] = sanitize_value(kk, vv, alias_by_value)
    return out


def sanitize_text(text: str, alias_by_value: dict[str, str]) -> str:
    out = _mask_query_values(_mask_webhook_path(text, alias_by_value), alias_by_value)
    for kind, pat in PERSON_PATTERNS:
        out = pat.sub(lambda m: _alias(m.group(0), alias_by_value, kind), out)
    out = re.sub(r"[A-Za-z0-9-_]+\.[A-Za-z0-9-_]+\.[A-Za-z0-9-_]+",
                 lambda m: _alias(m.group(0), alias_by_value, "jwt"), out)
    out = re.sub(r"ibs_[A-Za-z0-9_-]+(?:\.[A-Za-z0-9_-]+)?",
                 lambda m: _alias(m.group(0), alias_by_value, "cred"), out)
    return out


def html_escape(text: str) -> str:
    return (text.replace("&", "&amp;").replace("<", "&lt;")
                .replace(">", "&gt;").replace('"', "&quot;").replace("'", "&#39;"))


def excel_safe(text: str) -> str:
    """防公式执行：前导 =+-@ 加撇号。"""
    if isinstance(text, str) and text[:1] in ("=", "+", "-", "@"):
        return "'" + text
    return text
