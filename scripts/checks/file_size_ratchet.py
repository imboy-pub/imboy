#!/usr/bin/env python3
"""Enforce Backend Erlang file-size limits as a per-file PR ratchet."""
from __future__ import annotations

import argparse
from pathlib import PurePosixPath
import subprocess
import sys

PRODUCTION_LIMIT = 1200
TEST_LIMIT = 2000
EXCLUDED = {"imboy_pb.erl", "textguard_pb.erl"}


def git(root: str, *args: str, check: bool = True) -> str:
    result = subprocess.run(
        ["git", "-C", root, *args],
        check=False,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    if check and result.returncode:
        raise RuntimeError(result.stderr.strip() or f"git {' '.join(args)} failed")
    return result.stdout


def included(path: str) -> bool:
    p = PurePosixPath(path)
    return (
        p.suffix == ".erl"
        and p.name not in EXCLUDED
        and (p.parts[0] == "src" or p.parts[0] == "test")
    )


def line_count(root: str, revision: str, path: str) -> int:
    content = git(root, "show", f"{revision}:{path}")
    return len(content.splitlines())


def check(root: str, base_ref: str) -> list[str]:
    base = git(root, "rev-parse", "--verify", f"{base_ref}^{{commit}}").strip()
    head = git(root, "rev-parse", "HEAD").strip()
    changed = git(
        root, "diff", "--name-only", "--diff-filter=ACMR", f"{base}...{head}"
    ).splitlines()
    errors: list[str] = []
    for path in changed:
        if not included(path):
            continue
        current = line_count(root, head, path)
        is_test = PurePosixPath(path).parts[0] == "test"
        limit = TEST_LIMIT if is_test else PRODUCTION_LIMIT
        if current <= limit:
            continue
        exists_in_base = subprocess.run(
            ["git", "-C", root, "cat-file", "-e", f"{base}:{path}"],
            check=False,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        ).returncode == 0
        previous = line_count(root, base, path) if exists_in_base else 0
        if current > previous:
            errors.append(
                f"{path}: {previous} -> {current} lines (limit {limit}); "
                "oversized files may only shrink"
            )
    return errors


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", default=".")
    parser.add_argument("--base-ref", required=True)
    args = parser.parse_args()
    try:
        errors = check(args.root, args.base_ref)
    except RuntimeError as exc:
        print(f"BLOCKED: {exc}", file=sys.stderr)
        return 2
    if errors:
        for error in errors:
            print(f"ERROR: {error}", file=sys.stderr)
        return 1
    print(
        f"PASS: changed Erlang files respect {PRODUCTION_LIMIT}/"
        f"{TEST_LIMIT}-line ratchet against {args.base_ref}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
