#!/usr/bin/env python3
"""Read-only Docker Hub repository and token-scope preflight for IMBoy production."""
import base64
import datetime as dt
import json
import os
from pathlib import Path
import re
import sys
from urllib.error import HTTPError, URLError
from urllib.parse import urlencode
from urllib.request import Request, urlopen

COMPONENTS = ("backend", "pg18", "admin", "widget")
GHCR_REFS = {
    "backend": re.compile(r"^ghcr\.io/imboy-pub/imboy-backend@sha256:[0-9a-f]{64}$"),
    "pg18": re.compile(r"^ghcr\.io/imboy-pub/imboy-pg18@sha256:[0-9a-f]{64}$"),
    "admin": re.compile(r"^ghcr\.io/imboy-pub/imboy-admin@sha256:[0-9a-f]{64}$"),
    "widget": re.compile(r"^ghcr\.io/imboy-pub/imboy-widget@sha256:[0-9a-f]{64}$"),
}
VERSION_RE = re.compile(r"^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)(-[0-9A-Za-z-]+(\.[0-9A-Za-z-]+)*)?$")


def jwt_payload(token):
    parts = token.split(".")
    if len(parts) != 3:
        raise ValueError("Docker Hub authorization response is not a verifiable JWT")
    encoded = parts[1] + "=" * (-len(parts[1]) % 4)
    try:
        value = json.loads(base64.urlsafe_b64decode(encoded.encode("ascii")))
    except (ValueError, UnicodeError, json.JSONDecodeError) as error:
        raise ValueError("Docker Hub authorization token payload is invalid") from error
    if not isinstance(value, dict):
        raise ValueError("Docker Hub authorization token payload is not an object")
    return value


def granted_actions(payload, repository):
    access = payload.get("access")
    if not isinstance(access, list):
        raise ValueError("Docker Hub token does not expose verifiable repository scopes")
    for item in access:
        if isinstance(item, dict) and item.get("type") == "repository" and item.get("name") == repository:
            actions = item.get("actions")
            return set(actions) if isinstance(actions, list) else set()
    return set()


def validate_inputs(version, refs):
    if not VERSION_RE.fullmatch(version):
        raise ValueError("invalid semantic release version")
    if set(refs) != set(COMPONENTS):
        raise ValueError("exactly four image references are required")
    for component in COMPONENTS:
        if not isinstance(refs[component], str) or not GHCR_REFS[component].fullmatch(refs[component]):
            raise ValueError(f"{component}: expected immutable GHCR image@sha256 reference")


def request_token(username, password, repository):
    query = urlencode({"service": "registry.docker.io", "scope": f"repository:{repository}:pull,push"})
    credentials = base64.b64encode(f"{username}:{password}".encode()).decode("ascii")
    request = Request(f"https://auth.docker.io/token?{query}",
                      headers={"Authorization": f"Basic {credentials}", "Accept": "application/json"})
    try:
        with urlopen(request, timeout=20) as response:  # nosemgrep:python.lang.security.audit.dynamic-urllib-use-detected.dynamic-urllib-use-detected — acceptance tool intentionally fetches operator-provided target URLs
            payload = json.loads(response.read(1024 * 1024))
    except (HTTPError, URLError, TimeoutError, OSError, json.JSONDecodeError) as error:
        raise RuntimeError(f"Docker Hub authorization failed for {repository}: {type(error).__name__}") from error
    token = payload.get("token") or payload.get("access_token")
    if not isinstance(token, str) or not token:
        raise RuntimeError(f"Docker Hub did not issue a token for {repository}")
    return token


def verify_repository(token, repository):
    request = Request(f"https://registry-1.docker.io/v2/imboy/{repository}/tags/list?n=1",
                      headers={"Authorization": f"Bearer {token}", "Accept": "application/json"})
    try:
        with urlopen(request, timeout=20) as response:  # nosemgrep:python.lang.security.audit.dynamic-urllib-use-detected.dynamic-urllib-use-detected — acceptance tool intentionally fetches operator-provided target URLs
            payload = json.loads(response.read(1024 * 1024))
    except HTTPError as error:
        raise RuntimeError(f"Docker Hub repository imboy/{repository} is not readable (HTTP {error.code})") from error
    except (URLError, TimeoutError, OSError, json.JSONDecodeError) as error:
        raise RuntimeError(f"Docker Hub repository check failed for imboy/{repository}: {type(error).__name__}") from error
    if payload.get("name") != repository or not isinstance(payload.get("tags"), list):
        raise RuntimeError(f"Docker Hub repository response is invalid for imboy/{repository}")


def verify_release_tag(token, repository, version, expected_digest):
    request = Request(
        f"https://registry-1.docker.io/v2/imboy/{repository}/manifests/{version}",
        headers={
            "Authorization": f"Bearer {token}",
            "Accept": ", ".join((
                "application/vnd.oci.image.index.v1+json",
                "application/vnd.docker.distribution.manifest.list.v2+json",
                "application/vnd.oci.image.manifest.v1+json",
                "application/vnd.docker.distribution.manifest.v2+json",
            )),
        },
        method="HEAD",
    )
    try:
        with urlopen(request, timeout=20) as response:  # nosemgrep:python.lang.security.audit.dynamic-urllib-use-detected.dynamic-urllib-use-detected — acceptance tool intentionally fetches operator-provided target URLs
            actual = response.headers.get("Docker-Content-Digest", "")
    except HTTPError as error:
        if error.code == 404:
            try:
                payload = json.loads(error.read(1024 * 64))
            except (OSError, json.JSONDecodeError):
                payload = {}
            codes = {item.get("code") for item in payload.get("errors", [])
                     if isinstance(item, dict)}
            if "MANIFEST_UNKNOWN" in codes:
                return "missing"
        raise RuntimeError(
            f"Docker Hub release tag check failed for imboy/{repository}:{version} (HTTP {error.code})"
        ) from error
    except (URLError, TimeoutError, OSError) as error:
        raise RuntimeError(
            f"Docker Hub release tag check failed for imboy/{repository}:{version}: {type(error).__name__}"
        ) from error
    if actual != expected_digest:
        raise RuntimeError(
            f"conflicting Docker Hub release tag imboy/{repository}:{version}: "
            f"{actual or 'missing Docker-Content-Digest'} != {expected_digest}"
        )
    return "same-digest"


def main():
    username = os.environ.get("DOCKERHUB_USERNAME", "")
    password = os.environ.get("DOCKERHUB_TOKEN", "")
    if not username.strip() or not password:
        raise RuntimeError("DOCKERHUB_USERNAME / DOCKERHUB_TOKEN missing from dockerhub-production Environment")
    version = os.environ.get("VERSION", "")
    refs = {name: os.environ.get(f"{name.upper()}_REF", "") for name in COMPONENTS}
    validate_inputs(version, refs)
    results = []
    for component in COMPONENTS:
        repository = f"imboy/{component}"
        token = request_token(username, password, repository)
        actions = granted_actions(jwt_payload(token), repository)
        missing = {"pull", "push"} - actions
        if missing:
            raise RuntimeError(f"{repository}: missing Docker Hub authorization actions: {', '.join(sorted(missing))}")
        verify_repository(token, component)
        target_state = verify_release_tag(
            token, component, version, refs[component].split("@", 1)[1]
        )
        results.append({"component": component, "repository": component,
                        "ghcr_digest": refs[component].split("@", 1)[1],
                        "dockerhub_repository_exists": True, "granted_actions": ["pull", "push"],
                        "release_tag_state": target_state, "registry_write_performed": False})
        print(f"PASS imboy/{component}: repository exists; pull/push scope granted (read-only check)")
    receipt = {"schema_version": 1, "version": version,
               "verified_at_utc": dt.datetime.now(dt.timezone.utc).isoformat(),
               "registries": ["ghcr.io/imboy-pub", "docker.io/imboy"], "repositories": results,
               "all_repositories_ready": len(results) == 4, "registry_write_performed": False,
               "limitations": ["Push scope is an authorization preflight; it does not perform or guarantee a successful image upload.",
                               "This receipt does not prove dual-registry digest parity or AMD64/ARM64 runtime acceptance."]}
    output = Path(os.environ.get("PREFLIGHT_RECEIPT", "dockerhub-production-preflight.json"))
    output.parent.mkdir(parents=True, exist_ok=True)
    output.write_text(json.dumps(receipt, indent=2) + "\n", encoding="utf-8")
    print(f"PASS read-only Docker Hub production preflight; receipt: {output}")


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except (RuntimeError, ValueError) as error:
        print(f"BLOCKED Docker Hub production preflight: {error}", file=sys.stderr)
        raise SystemExit(1)
