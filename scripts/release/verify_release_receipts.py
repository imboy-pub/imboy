#!/usr/bin/env python3
"""Cross-check dual-registry digest and platform receipts before release artifact upload."""
import json
import os
from pathlib import Path
import sys

COMPONENTS = ("backend", "pg18", "admin", "widget")
REGISTRIES = ("ghcr.io/imboy-pub", "docker.io/imboy")
PLATFORMS = ("linux/amd64", "linux/arm64")


def load(path):
    try:
        value = json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as error:
        raise ValueError(f"cannot read valid receipt {path}: {error}") from error
    if not isinstance(value, dict):
        raise ValueError(f"receipt must be a JSON object: {path}")
    return value


def validate(digest, platform, expected_version):
    if digest.get("version") != expected_version or platform.get("version") != expected_version:
        raise ValueError("receipt versions do not match the requested release version")
    if digest.get("all_digests_match") is not True:
        raise ValueError("digest receipt does not assert all_digests_match=true")
    if platform.get("all_platforms_present") is not True:
        raise ValueError("platform receipt does not assert all_platforms_present=true")
    digest_images = digest.get("images")
    if not isinstance(digest_images, list) or len(digest_images) != 4:
        raise ValueError("digest receipt must contain exactly four images")
    digest_components = [item.get("component") for item in digest_images if isinstance(item, dict)]
    if len(digest_components) != 4 or set(digest_components) != set(COMPONENTS):
        raise ValueError("digest receipt component set is incomplete or duplicated")
    for item in digest_images:
        digest_value = item.get("digest")
        if (item.get("digest_match") is not True or not isinstance(digest_value, str)
                or len(digest_value) != 71 or not digest_value.startswith("sha256:")
                or any(char not in "0123456789abcdef" for char in digest_value[7:])):
            raise ValueError(f"digest receipt contains an unverified image: {item.get('component')}")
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
        if key[0] not in COMPONENTS or key[1] not in REGISTRIES:
            raise ValueError(f"unexpected component or registry in platform receipt: {key}")
        if item.get("platforms") != list(PLATFORMS):
            raise ValueError(f"required platforms missing for {item.get('reference')}")
    expected = {(component, registry) for component in COMPONENTS for registry in REGISTRIES}
    if seen != expected:
        raise ValueError("platform receipt does not cover all eight component/registry pairs")
    if digest.get("registries") != list(REGISTRIES):
        raise ValueError("digest receipt registry list is unexpected")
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
