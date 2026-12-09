#!/usr/bin/env python3
"""Fail when a server-to-client action exists in code but not in the contract.

Issue #223 requires a machine-readable S2C inventory where an unclassified
action is a hard failure. This gate reads the matrix out of
`docs/reference/engineering/message-reliability-contracts.yml` and compares it
with the actions the code actually produces.

Two things are checked:

* every action literal a producer passes to `assemble_s2c/3`,
  `message_ds:assemble_msg(<<"S2C">>, ...)`, `msg_s2c_ds:send/*` or
  `msg_s2c_ds:send_tx/*` must be listed under `MSG-S2C.actions`;
* every call site that forwards a *variable* action must belong to a module
  already declared under `MSG-S2C.dynamic_emitters`. A new forwarding module is
  therefore a gate failure instead of a silent blind spot.

Exit codes: 0 clean, 1 unclassified action or undeclared emitter, 2 bad input.
"""

from __future__ import annotations

import argparse
import os
import re
import sys

SECTION = re.compile(r"^  MSG-S2C:\s*$", re.M)
NEXT_SECTION = re.compile(r"^  [A-Z][A-Z0-9_-]*:\s*$", re.M)
ACTION = re.compile(r'\{action:\s*"([^"]+)"')
EMITTER = re.compile(r'^\s*-\s*"([^":]+\.erl):', re.M)
DYNAMIC = re.compile(r"^    dynamic_emitters:\s*$", re.M)
# A producer that binds the action first and forwards the variable. Matching the
# binding keeps the inventory honest without pretending to do dataflow analysis.
BOUND_ACTION = re.compile(r'\bAction\d*\s*=\s*<<"([A-Za-z0-9_.:-]+)">>')


def s2c_block(text: str) -> str:
    m = SECTION.search(text)
    if not m:
        sys.exit("gate: MSG-S2C section not found")
    rest = text[m.end() :]
    nxt = NEXT_SECTION.search(rest)
    return rest[: nxt.start()] if nxt else rest


def split_top(body: str) -> list[str]:
    out, depth, cur, quote = [], 0, [], False
    for ch in body:
        if ch == '"':
            quote = not quote
        if not quote:
            if ch in "([":
                depth += 1
            elif ch in ")]":
                depth -= 1
            elif ch == "," and depth == 0:
                out.append("".join(cur))
                cur = []
                continue
        cur.append(ch)
    out.append("".join(cur))
    return [x.strip() for x in out]


def call_body(src: str, start: int) -> str:
    depth, quote, i = 1, False, start
    while i < len(src) and depth > 0:
        ch = src[i]
        if ch == '"':
            quote = not quote
        if not quote:
            if ch in "([":
                depth += 1
            elif ch in ")]":
                depth -= 1
        i += 1
    return src[start : i - 1]


def literal(arg: str) -> str | None:
    m = re.fullmatch(r'<<"([A-Za-z0-9_.:-]+)">>', arg)
    return m.group(1) if m else None


def scan(root: str):
    produced: dict[str, set[str]] = {}
    forwarders: dict[str, str] = {}
    targets = [
        ("assemble_s2c(", 1),
        ("msg_s2c_ds:send(", 2),
        ("msg_s2c_ds:send_tx(", 3),
    ]
    for dirpath, _, files in os.walk(root):
        for name in files:
            if not name.endswith(".erl"):
                continue
            path = os.path.join(dirpath, name)
            src = open(path, errors="ignore").read()
            for needle, idx in targets:
                for m in re.finditer(re.escape(needle), src):
                    args = split_top(call_body(src, m.end()))
                    if len(args) <= idx:
                        continue
                    action = literal(args[idx])
                    if action:
                        produced.setdefault(action, set()).add(path)
                    else:
                        forwarders[path] = args[idx]
            for m in BOUND_ACTION.finditer(src):
                produced.setdefault(m.group(1), set()).add(path)
            # message_ds:assemble_msg(<<"S2C">>, From, To, Payload, MsgId, MsgType, Action, E2ee)
            for m in re.finditer(r"assemble_msg\(\s*<<\"S2C\">>", src):
                args = split_top(call_body(src, m.end()))
                if len(args) < 7:
                    continue
                action = literal(args[6])
                if action:
                    produced.setdefault(action, set()).add(path)
                else:
                    forwarders[path] = args[6]
    return produced, forwarders


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--contracts",
        default="docs/reference/engineering/message-reliability-contracts.yml",
    )
    parser.add_argument("--src", default="src")
    parser.add_argument("--verbose", action="store_true")
    args = parser.parse_args()

    if not os.path.isfile(args.contracts):
        sys.exit(f"gate: missing contract file {args.contracts}")
    text = open(args.contracts).read()
    block = s2c_block(text)

    declared = set(ACTION.findall(block))
    dyn_at = DYNAMIC.search(block)
    declared_emitters = set()
    if dyn_at:
        declared_emitters = set(EMITTER.findall(block[dyn_at.end() :]))

    produced, forwarders = scan(args.src)

    unclassified = sorted(set(produced) - declared)
    stale = sorted(declared - set(produced))
    undeclared = sorted(set(forwarders) - declared_emitters)

    if args.verbose:
        print(f"declared actions: {len(declared)}")
        print(f"produced literals: {len(produced)}")
        print(f"forwarding call sites: {len(forwarders)}")

    if unclassified:
        print("FAIL unclassified S2C actions (add them to MSG-S2C.actions):")
        for action in unclassified:
            for path in sorted(produced[action]):
                print(f"  {action:34s} {path}")
    if undeclared:
        print("FAIL undeclared dynamic emitters (add them to dynamic_emitters):")
        for path in undeclared:
            print(f"  {path}  forwards {forwarders[path]}")

    if stale and args.verbose:
        print("note: declared but no literal found (may be emitted dynamically):")
        for action in stale:
            print(f"  {action}")

    if unclassified or undeclared:
        return 1
    print(f"OK S2C inventory: {len(produced)} produced actions all classified")
    return 0


if __name__ == "__main__":
    sys.exit(main())
