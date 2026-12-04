#!/usr/bin/env python3
"""Safely unpack an operator-reviewed release evidence bundle.

The archive must contain exactly one release-evidence.json and regular evidence
files referenced relative to that JSON. Symlinks, hardlinks, traversal paths,
duplicate members and oversized archives are rejected.
"""
import argparse
import json
import os
from pathlib import Path, PurePosixPath
import tarfile

MAX_TOTAL_BYTES = 100 * 1024 * 1024
MAX_MEMBERS = 2048


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("archive")
    parser.add_argument("destination")
    args = parser.parse_args()
    archive = Path(args.archive)
    destination = Path(args.destination).resolve()
    destination.mkdir(parents=True, exist_ok=True)
    total = 0
    evidence_files = []
    seen = set()
    with tarfile.open(archive, "r:gz") as bundle:
        members = bundle.getmembers()
        if not members or len(members) > MAX_MEMBERS:
            raise SystemExit("invalid evidence bundle member count")
        for member in members:
            path = PurePosixPath(member.name)
            if path.is_absolute() or not path.parts or any(part in ("", ".", "..") for part in path.parts):
                raise SystemExit("unsafe evidence bundle path")
            if member.name in seen:
                raise SystemExit("duplicate evidence bundle path")
            seen.add(member.name)
            if not (member.isdir() or member.isfile()) or member.issym() or member.islnk():
                raise SystemExit("evidence bundle may contain only regular files and directories")
            total += member.size
            if total > MAX_TOTAL_BYTES:
                raise SystemExit("evidence bundle exceeds 100 MiB")
            target = (destination / Path(*path.parts)).resolve()
            try:
                target.relative_to(destination)
            except ValueError:
                raise SystemExit("evidence bundle path escapes destination")
            if member.isdir():
                target.mkdir(parents=True, exist_ok=True)
                continue
            target.parent.mkdir(parents=True, exist_ok=True)
            source = bundle.extractfile(member)
            if source is None:
                raise SystemExit("unable to read evidence bundle member")
            with source, target.open("xb") as output:
                while True:
                    chunk = source.read(65536)
                    if not chunk:
                        break
                    output.write(chunk)
            if path.name == "release-evidence.json":
                evidence_files.append(target)
    if len(evidence_files) != 1:
        raise SystemExit("bundle must contain exactly one release-evidence.json")
    evidence = evidence_files[0]
    try:
        payload = json.loads(evidence.read_text(encoding="utf-8"))
    except (OSError, ValueError) as error:
        raise SystemExit(f"invalid release evidence JSON: {error}")
    if not isinstance(payload, dict) or payload.get("schema_version") != 1:
        raise SystemExit("unsupported release evidence schema")
    print(evidence)


if __name__ == "__main__":
    main()
