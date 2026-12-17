#!/usr/bin/env python3
"""Standalone wrapper: reproduce post-recovery reconciliation for a controller run dir.

Usage: python3 pg30v52_reconcile.py --run-dir <run_dir> [common lane options]
Reads plan.json / ledger.jsonl / meta.json from the run dir, queries PG projection
rows and Journal partition checkpoints, and writes a new reconcile-rerun.json without replacing the original. Read-only
towards the database and node.
"""
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from pg30v52_controller import main  # noqa: E402

if __name__ == "__main__":
    sys.exit(main(["reconcile", *sys.argv[1:]]))
