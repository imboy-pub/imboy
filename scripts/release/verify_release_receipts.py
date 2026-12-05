#!/usr/bin/env python3
"""Cross-check dual-registry digest and platform receipts before release artifact upload."""
import json
import re
import sys
from pathlib import Path

COMPONENTS = ("backend", "pg18", "admin", "widget")
REGISTRIES = ("ghcr.io/imboy-pub", "docker.io/imboy")
PLATFORMS = ("linux/amd64", "linux/arm64")
DIGEST_RE = re.compile(r"^sha256:[0-9a-f]{64}$")


def load(path):
    try:
        value = json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as error:
        raise ValueError(f"cannot read valid receipt {path}: {error}") from error
    if not isinstance(value, dict):
        raise ValueError(f"receipt must be a JSON object: {path}")
    return value


def validate(digest, platform, expected_version):
    if (
        type(digest.get("schema_version")) is not int
        or digest.get("schema_version") != 1
        or type(platform.get("schema_version")) is not int
        or platform.get("schema_version") != 1
    ):
        raise ValueError("receipt schema_version is missing or unsupported")
    if platform.get("required_platforms") != list(PLATFORMS):
        raise ValueError("platform receipt required_platforms contract is unexpected")
    if digest.get("version") != expected_version or platform.get("version") != expected_version:
        raise ValueError("receipt versions do not match the requested release version")
    if digest.get("all_digests_match") is not True:
        raise ValueError("digest receipt does not assert all_digests_match=true")
    if platform.get("all_platforms_present") is not True:
        raise ValueError("platform receipt does not assert all_platforms_present=true")
    if digest.get("registries") != list(REGISTRIES):
        raise ValueError("digest receipt registry list is unexpected")

    digest_images = digest.get("images")
    if not isinstance(digest_images, list) or len(digest_images) != 4:
        raise ValueError("digest receipt must contain exactly four images")
    digest_seen = set()
    for item in digest_images:
        if not isinstance(item, dict):
            raise ValueError("digest receipt contains a malformed image entry")
        component = item.get("component")
        if component not in COMPONENTS or component in digest_seen:
            raise ValueError(f"digest receipt component is unexpected or duplicated: {component}")
        digest_seen.add(component)
        expected_ghcr = f"ghcr.io/imboy-pub/imboy-{component}:{expected_version}"
        expected_hub = f"docker.io/imboy/{component}:{expected_version}"
        if item.get("ghcr_ref") != expected_ghcr or item.get("docker_hub_ref") != expected_hub:
            raise ValueError(f"digest receipt references do not match component {component}")
        digest_value = item.get("digest")
        if item.get("digest_match") is not True or not isinstance(digest_value, str) or not DIGEST_RE.fullmatch(digest_value):
            raise ValueError(f"digest receipt contains an unverified image: {component}")
    if digest_seen != set(COMPONENTS):
        raise ValueError("digest receipt component set is incomplete")

    platform_images = platform.get("images")
    if not isinstance(platform_images, list) or len(platform_images) != 8:
        raise ValueError("platform receipt must contain exactly eight registry references")
    seen = set()
    for item in platform_images:
        if not isinstance(item, dict):
            raise ValueError("platform receipt contains a malformed image entry")
        key = (item.get("component"), item.get("registry"))
        if key in seen:
            raise ValueError(f"duplicate platform receipt entry: {key}")
        seen.add(key)
        component, registry = key
        if component not in COMPONENTS or registry not in REGISTRIES:
            raise ValueError(f"unexpected component or registry in platform receipt: {key}")
        expected_name = f"imboy-{component}" if registry == "ghcr.io/imboy-pub" else component
        expected_reference = f"{registry}/{expected_name}:{expected_version}"
        if item.get("reference") != expected_reference:
            raise ValueError(f"platform receipt reference does not match {key}")
        if item.get("platforms") != list(PLATFORMS):
            raise ValueError(f"required platforms missing for {expected_reference}")
    expected = {(component, registry) for component in COMPONENTS for registry in REGISTRIES}
    if seen != expected:
        raise ValueError("platform receipt does not cover all eight component/registry pairs")
    return True


def main():
    if len(sys.argv) != 4:
        raise SystemExit("usage: verify_release_receipts.py VERSION DIGEST_RECEIPT PLATFORM_RECEIPT")
    version, digest_path, platform_path = sys.argv[1:]
    validate(load(digest_path), load(platform_path), version)
    print(f"PASS both release receipts agree for {version}: four digest matches and eight dual-platform references")


if __name__ == "__main__":
    try:
        main()
    except ValueError as error:
        print(f"release receipt validation failed: {error}", file=sys.stderr)
        raise SystemExit(1)
