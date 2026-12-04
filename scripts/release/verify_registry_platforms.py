#!/usr/bin/env python3
"""Verify both required platforms exist in all four images in both registries."""
import datetime
import json
import os
from pathlib import Path
import subprocess
import sys

COMPONENTS = ("backend", "pg18", "admin", "widget")
REGISTRIES = ("ghcr.io/imboy-pub", "docker.io/imboy")
REQUIRED = {("linux", "amd64"), ("linux", "arm64")}


def inspect_index(reference):
    result = subprocess.run(
        ["docker", "buildx", "imagetools", "inspect", "--raw", reference],
        capture_output=True, text=True, check=False,
    )
    if result.returncode:
        raise RuntimeError(f"manifest inspection failed for {reference}: {result.stderr.strip()}")
    try:
        document = json.loads(result.stdout)
    except json.JSONDecodeError as error:
        raise RuntimeError(f"invalid manifest index for {reference}: {error}") from error
    manifests = document.get("manifests")
    if not isinstance(manifests, list):
        raise RuntimeError(f"image is not a multi-platform manifest index: {reference}")
    platforms = {
        (item.get("platform", {}).get("os"), item.get("platform", {}).get("architecture"))
        for item in manifests if isinstance(item, dict)
    }
    missing = REQUIRED - platforms
    if missing:
        names = ", ".join(f"{os}/{arch}" for os, arch in sorted(missing))
        raise RuntimeError(f"{reference} missing required platforms: {names}")
    return platforms


def main():
    if len(sys.argv) != 2:
        raise SystemExit("usage: verify_registry_platforms.py VERSION")
    version = sys.argv[1]
    checked = 0
    images = []
    output = Path(os.environ.get("IMBOY_REGISTRY_PLATFORM_RECEIPT", "registry-platform-receipt.json"))
    output.unlink(missing_ok=True)
    for component in COMPONENTS:
        for registry in REGISTRIES:
            name = f"{registry}/imboy-{component}:{version}" if registry.startswith("ghcr") else f"{registry}/{component}:{version}"
            platforms = inspect_index(name)
            platform_names = [f"{os}/{arch}" for os, arch in sorted(platforms & REQUIRED)]
            print(f"PASS {name}: " + ", ".join(platform_names))
            images.append({"component": component, "registry": registry, "reference": name, "platforms": platform_names})
            checked += 1
    if checked != 8:
        raise SystemExit("incomplete platform verification")
    receipt = {"schema_version": 1, "version": version, "verified_at_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(), "required_platforms": ["linux/amd64", "linux/arm64"], "images": images, "all_platforms_present": True}
    output.parent.mkdir(parents=True, exist_ok=True)
    output.write_text(json.dumps(receipt, indent=2) + chr(10), encoding="utf-8")
    print(f"PASS all eight registry references contain both platforms; receipt: {output}")


if __name__ == "__main__":
    try:
        main()
    except RuntimeError as error:
        print(f"platform verification failed: {error}", file=sys.stderr)
        raise SystemExit(1)
