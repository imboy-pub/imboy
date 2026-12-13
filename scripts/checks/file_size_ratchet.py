#!/usr/bin/env python3
"""Enforce Backend Erlang file-size limits as a per-file PR ratchet."""
from __future__ import annotations

import argparse
import os
from pathlib import PurePosixPath
import subprocess
import sys

PRODUCTION_LIMIT = 1200
TEST_LIMIT = 2000
EXCLUDED = {"imboy_pb.erl", "textguard_pb.erl"}
# Ceilings for named pre-existing files whose size the generic limit cannot hold
# (owner decision 2026-12-13). A listed file may grow up to its ceiling instead
# of "may only shrink"; every other file keeps the strict rule.
INHERITED_CEILINGS = {
    "src/api/websocket_handler.erl": 1800,
    "src/features/enterprise_business/infrastructure/eb_pg_store.erl": 1300,
}


def git(root: str, *args: str) -> bytes:
    result = subprocess.run(
        ["git", "-C", root, *args],
        check=False,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    if result.returncode:
        raise RuntimeError(os.fsdecode(result.stderr).strip() or f"git {' '.join(args)} failed")
    return result.stdout


def limit_for(path: str) -> int | None:
    p = PurePosixPath(path)
    if p.suffix != ".erl" or p.name in EXCLUDED:
        return None
    return {"src": PRODUCTION_LIMIT, "test": TEST_LIMIT}.get(p.parts[0])


def line_count(root: str, revision: str, path: str) -> int:
    content = git(root, "cat-file", "blob", f"{revision}:{path}")
    return len(content.decode("utf-8", errors="surrogateescape").splitlines())


def check(root: str, base_ref: str, pr_head: str | None = None) -> list[str]:
    base = git(
        root, "rev-parse", "--verify", "--end-of-options", f"{base_ref}^{{commit}}"
    ).decode().strip()
    head = git(root, "rev-parse", "--verify", "HEAD^{commit}").decode().strip()
    if pr_head is not None:
        if head == pr_head:
            # A source checkout can be behind the target. Check the prospective
            # merge tree, so changes on both sides count toward the ceiling.
            head = git(root, "merge-tree", "--write-tree", base, pr_head).decode().strip()
        elif git(root, "show", "-s", "--format=%P", head).decode().split() != [base, pr_head]:
            raise RuntimeError("checkout is neither the event PR head nor its exact test merge")
    changes = git(
        root, "diff", "--name-status", "-z", "--find-renames",
        "--diff-filter=ACMRT", base, head, "--",
    )
    fields = iter(os.fsdecode(changes).split("\0")[:-1])
    errors: list[str] = []
    for status in fields:
        old_path = next(fields)
        path = next(fields) if status[0] in ("R", "C") else old_path
        limit = limit_for(path)
        if limit is None:
            continue
        current = line_count(root, head, path)
        if current <= limit:
            continue
        # A copy or a move into another policy class has no inherited allowance.
        inherited = status[0] in ("M", "R", "T") and limit_for(old_path) == limit
        previous = line_count(root, base, old_path) if inherited else 0
        allowed = max(previous, INHERITED_CEILINGS.get(path, 0)) if inherited else previous
        if current > allowed:
            errors.append(
                f"{path}: {previous} -> {current} lines (limit {limit}); "
                "oversized files may only shrink"
            )
    return errors


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", default=".")
    parser.add_argument("--base-ref", required=True)
    parser.add_argument("--pr-head", help="immutable PR head from the event")
    args = parser.parse_args()
    try:
        errors = check(args.root, args.base_ref, args.pr_head)
    except (OSError, RuntimeError) as exc:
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
