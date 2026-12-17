"""Test-only exact IPv4 loopback HTTPS/WSS trust for an owned PG30 fixture."""
from __future__ import annotations

from dataclasses import dataclass, field
import hashlib
import http.client
import os
import re
import ssl
import stat
from urllib.parse import urlsplit

from pg30v52_admission import RESERVED_PORTS

IP = "127.0.0.1"
MAX_CA_BYTES = 64 * 1024
CA_PREFIX = "IMBoy PG30 "
OWNER = re.compile(r"pg30(?:v[0-9]+)?-[a-z0-9-]{6,47}")
CERT_PEM = re.compile(rb"-----BEGIN CERTIFICATE-----\r?\n(?:[A-Za-z0-9+/=]{1,80}\r?\n)+"
                      rb"-----END CERTIFICATE-----(?:\r?\n)?")
HTTPS = re.compile(r"https://127[.]0[.]0[.]1:([1-9][0-9]{3,4})")


class TLSRefused(ValueError):
    """Do not emit local path, certificate details or request data."""


def require(ok, reason):
    if not ok:
        raise TLSRefused(reason)


def exact_tls_pair(base, ws_url, pg_port=None):
    match = HTTPS.fullmatch(base) if isinstance(base, str) else None
    require(match is not None, "tls_https_literal_loopback_required")
    port = int(match.group(1))
    require(1024 <= port <= 65535 and port not in RESERVED_PORTS and port != pg_port,
            "tls_owned_unreserved_port_required")
    require(ws_url == f"wss://{IP}:{port}/api/v1/ws", "tls_exact_same_port_wss_required")
    return port


def reviewed_ca(path, sha256):
    require(path and isinstance(sha256, str) and re.fullmatch("[0-9a-f]{64}", sha256),
            "tls_reviewed_ca_and_digest_required")
    try:
        fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
        with os.fdopen(fd, "rb") as fh:
            info = os.fstat(fh.fileno())
            require(stat.S_ISREG(info.st_mode) and info.st_uid == os.getuid()
                    and not (info.st_mode & 0o022) and 0 < info.st_size <= MAX_CA_BYTES,
                    "tls_owner_regular_ca_required")
            raw = fh.read(MAX_CA_BYTES + 1)
    except OSError:
        raise TLSRefused("tls_ca_unreadable_or_not_regular") from None
    require(len(raw) <= MAX_CA_BYTES and hashlib.sha256(raw).hexdigest() == sha256,
            "tls_reviewed_ca_digest_mismatch")
    require(CERT_PEM.fullmatch(raw), "tls_exactly_one_public_pem_ca_required")
    return raw.decode("ascii")


@dataclass(frozen=True, slots=True)
class FixtureTLS:
    """Immutable local trust input; use a fresh verified SSLContext per connection."""

    http_base: str
    ws_url: str
    port: int
    ca_sha256: str
    owner: str
    _ca_pem: str = field(repr=False)

    def __post_init__(self):
        require(exact_tls_pair(self.http_base, self.ws_url) == self.port
                and isinstance(self.owner, str) and OWNER.fullmatch(self.owner),
                "tls_exact_owner_and_endpoints_required")
        try:
            pem = self._ca_pem.encode("ascii")
        except (AttributeError, UnicodeError):
            raise TLSRefused("tls_exactly_one_public_pem_ca_required") from None
        require(len(pem) <= MAX_CA_BYTES and CERT_PEM.fullmatch(pem)
                and hashlib.sha256(pem).hexdigest() == self.ca_sha256,
                "tls_reviewed_ca_digest_mismatch")

    @classmethod
    def load(cls, base, ws_url, path, digest, *, owner, pg_port=None):
        port = exact_tls_pair(base, ws_url, pg_port)
        policy = cls(base, ws_url, port, digest, owner, reviewed_ca(path, digest))
        policy.context()  # reject trust-root problems before any probe/credential
        return policy

    def context(self):
        # No create_default_context/load_default_certs: peer must chain only to
        # the pinned, dedicated local CA, not to environment/OS/global trust.
        ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
        ctx.verify_mode = ssl.CERT_REQUIRED
        ctx.check_hostname = True
        ctx.hostname_checks_common_name = False
        ctx.minimum_version = ssl.TLSVersion.TLSv1_2
        try:
            ctx.load_verify_locations(cadata=self._ca_pem)
        except (ValueError, ssl.SSLError):
            raise TLSRefused("tls_ca_invalid") from None
        counts = ctx.cert_store_stats()
        require(counts.get("x509") == counts.get("x509_ca") == 1, "tls_single_ca_certificate_required")
        roots = ctx.get_ca_certs()
        require(len(roots) == 1 and roots[0].get("subject") == roots[0].get("issuer"),
                "tls_self_issued_local_ca_required")
        names = [value for rdn in roots[0]["subject"] for key, value in rdn if key == "commonName"]
        require(names == [CA_PREFIX + self.owner], "tls_ca_owner_scope_mismatch")
        return ctx

    def secure_http(self, base, *, timeout):
        require(base == self.http_base, "tls_wrong_bound_http_origin")
        return http.client.HTTPSConnection(IP, self.port, timeout=timeout, context=self.context())

    def ws_kwargs(self, url):
        require(url == self.ws_url, "tls_wrong_bound_ws_origin")
        return {"ssl": self.context(), "server_hostname": IP, "proxy": None}

    def receipt_field(self):
        return {"mode": "https_wss_exact_loopback", "ca_sha256": self.ca_sha256}


def require_ip_san(ssl_peer):
    # PROTOCOL_TLS_CLIENT also enforced chain and numeric hostname verification
    # during TLS setup. This explicit check rejects DNS SAN or CN as fallback.
    peer = ssl_peer.getpeercert() if ssl_peer is not None else None
    names = peer.get("subjectAltName") if isinstance(peer, dict) else None
    require(isinstance(names, (tuple, list)) and ("IP Address", IP) in names,
            "tls_exact_ipv4_san_required")


def reject_redirect(response):
    require(not 300 <= response.status < 400, "tls_redirect_refused")


def secure_offline_path(method, uri):
    require(isinstance(uri, str) and not any(ord(ch) < 33 or ord(ch) > 126 for ch in uri)
            and not uri.startswith("//"), "tls_invalid_request_target")
    parts = urlsplit(uri)
    require(not parts.scheme and not parts.netloc and not parts.fragment
            and ((method == "GET" and parts.path == "/api/v1/msg/offline")
                 or (method == "POST" and parts.path == "/api/v1/msg/offline_ack" and not parts.query)),
            "tls_offline_request_route_refused")
