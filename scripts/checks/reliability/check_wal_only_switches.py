"""Fail when the PG30 WAL-only lane reintroduces a runtime switch.

PG30 owner rule (2026-12-10): no switch like `imboy.c2g_action_wal=true`.
Write paths are selected by cutover records (PostgreSQL fence + Ra ownership),
never by a runtime flag; the C2G cutover prerequisite is enforced by the
pre-start `imboy c2g-backfill` command and the startup health gate.

Switch-shaped env reads this gate rejects:

  * application:get_env(imboy, <key>_wal, ...)
  * application:get_env(imboy, journal...enabled, ...)
  * application:get_env(imboy_journal, enabled, ...)

Worker/ops toggles (`*_worker_enabled`, `*_cleanup_enabled`, ...) are outside
this lane and intentionally not matched. Reviewed exceptions live in ALLOW and
must carry a justification; the expected steady state is an empty dict.
"""
import argparse
from pathlib import Path
import re
import sys

PATTERNS = (
    re.compile(r"get_env\(\s*imboy\s*,\s*([a-z0-9_]*_wal)\s*,"),
    re.compile(r"get_env\(\s*imboy\s*,\s*(journal[a-z0-9_]*enabled)\s*,"),
    re.compile(r"get_env\(\s*imboy_journal\s*,\s*(enabled)\s*,"),
)

# key -> why a reviewed exception exists. Keep empty unless the owner signs off.
ALLOW: dict[str, str] = {}


def scan(root: Path) -> list[tuple[str, int, str]]:
    hits = []
    src = root / "src"
    for path in sorted(src.rglob("*.erl")):
        for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
            for pattern in PATTERNS:
                for key in pattern.findall(line):
                    hits.append((str(path.relative_to(root)), number, key))
    return hits


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", nargs="?", default=".", help="repository root")
    args = parser.parse_args(argv)
    root = Path(args.root)
    if not (root / "src").is_dir():
        print(f"FAIL wal-switch-check: {root}/src not found")
        return 1
    hits = [hit for hit in scan(root) if hit[2] not in ALLOW]
    if hits:
        print("FAIL wal-switch-check: PG30 WAL-only lane reintroduced a runtime switch:")
        for path, number, key in hits:
            print(f"  {path}:{number}: {key}")
        print(
            "Select write paths by cutover records, never by a flag. "
            "Backfill with `imboy c2g-backfill` and rely on the startup health gate."
        )
        return 1
    print("OK wal-switch-check: no WAL switch-shaped env reads in src/")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
