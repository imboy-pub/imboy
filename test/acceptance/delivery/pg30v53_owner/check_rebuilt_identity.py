"""Read-only identity check; never updates a formal or outage receipt."""
import argparse
import hashlib
import json
from pathlib import Path

def digest(path):
    if not path.is_file() or path.is_symlink():
        raise ValueError(f"missing/non-regular file: {path.name}")
    value = hashlib.sha256()
    with path.open("rb") as src:
        for block in iter(lambda: src.read(1024 * 1024), b""):
            value.update(block)
    return value.hexdigest()

def check(artifact_binding, native_binding, blue, green, archive):
    paths = {"blue_manifest": blue / "BUILD_FILES.sha256",
             "green_manifest": green / "BUILD_FILES.sha256",
             "blue_archive": archive}
    expect = {"blue_manifest": artifact_binding["blue"]["manifest_sha256"],
              "green_manifest": artifact_binding["green"]["manifest_sha256"],
              "blue_archive": native_binding["archive_sha256"]}
    observed = {}
    for name, path in paths.items():
        observed[name] = digest(path)
    matched = {name: observed[name] == expect[name] for name in expect}
    return {"stage": "NATIVE_REPRODUCED_ARTIFACT_IDENTITY_ONLY",
            "expected": expect, "observed": observed, "matched": matched,
            "verdict": "IDENTICAL_ARTIFACT_DIGESTS" if all(matched.values()) else "DIFFERENT_ARTIFACTS",
            "ownership_status": "NOT_ATTESTED",
            "formal_window": "NOT_RUN_BY_THIS_CHECK"}

def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--artifact-binding", type=Path, required=True)
    parser.add_argument("--native-binding", type=Path, required=True)
    parser.add_argument("--blue-release", type=Path, required=True)
    parser.add_argument("--green-release", type=Path, required=True)
    parser.add_argument("--blue-archive", type=Path, required=True)
    args = parser.parse_args()
    try:
        result = check(json.loads(args.artifact_binding.read_text()),
                       json.loads(args.native_binding.read_text()),
                       args.blue_release, args.green_release, args.blue_archive)
    except (ValueError, KeyError, OSError, json.JSONDecodeError) as exc:
        print(json.dumps({"stage": "NATIVE_REPRODUCED_ARTIFACT_IDENTITY_ONLY",
                          "verdict": "NOT_VERIFIED", "reason": str(exc)},
                         sort_keys=True))
        return 2
    print(json.dumps(result, sort_keys=True))
    return 0 if result["verdict"] == "IDENTICAL_ARTIFACT_DIGESTS" else 2

if __name__ == "__main__":
    raise SystemExit(main())
