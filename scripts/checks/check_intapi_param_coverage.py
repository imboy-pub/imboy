#!/usr/bin/env python3
"""INTAPI 参数级覆盖率门禁（RUN intapi-cov-20261208T1250Z / P11）。

断言（fail-fast，任一不过 exit 1）：
  1. CASE_CATALOG.tsv 零占位：status 列无 IMPL/PENDING，receipt 列全非空；
  2. op 覆盖 = 57/57：目录中 DISTINCT (method, path) 计数对齐
     ENDPOINT_MATRIX 的 57 operation 口径（GI-31 + INT-01..56）；
  3. 状态门（前缀语义）：EXECUTED_PASS* 通过；既定让位行白名单
     （GI-31-PARAM-004 BLOCKED*、GI-31-PARAM-021 NOT_APPLICABLE*——IDEFC-004
     缺陷让位；INT-52-PARAM-007 IDEFC-003_REPRO——缺陷复现钉真值，
     见 CONTRACT_DRIFT）。

用法: python3 scripts/checks/check_intapi_param_coverage.py [repo_root]
"""
import csv
import sys
from pathlib import Path

EXPECTED_OPS = 57
# (case_id, status 前缀) 白名单——既定缺陷让位/复现行（CONTRACT_DRIFT 对账）
ALLOWED_NON_PASS_PREFIXES = {
    "GI-31-PARAM-004": "BLOCKED",
    "GI-31-PARAM-021": "NOT_APPLICABLE",
    "INT-52-PARAM-007": "IDEFC-003_REPRO",
}


def main() -> int:
    repo = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(".")
    catalog = repo / "test/api/internal-api-coverage/CASE_CATALOG.tsv"
    if not catalog.exists():
        print(f"FAIL: catalog missing: {catalog}")
        return 1

    with catalog.open(encoding="utf-8") as fh:
        rows = list(csv.reader(fh, delimiter="\t"))
    header, data = rows[0], rows[1:]
    assert header[:2] == ["# case_id", "api_id"], f"bad header: {header[:2]}"

    # 1) 零占位
    placeholders = [
        r[0]
        for r in data
        if len(r) < 8 or not r[7].strip() or r[6] in ("IMPL", "PENDING")
    ]
    if placeholders:
        print(f"FAIL: {len(placeholders)} placeholder rows: {placeholders[:5]}")
        return 1

    # 2) op 覆盖数（method+path 去重）
    ops = {(r[2], r[3]) for r in data}
    if len(ops) != EXPECTED_OPS:
        print(f"FAIL: op coverage {len(ops)}/{EXPECTED_OPS}（对照 ENDPOINT_MATRIX 查缺）")
        return 1

    # 3) 状态门（前缀语义）
    def row_ok(row):
        status = row[6]
        if status.startswith("EXECUTED_PASS"):
            return True
        prefix = ALLOWED_NON_PASS_PREFIXES.get(row[0])
        return prefix is not None and status.startswith(prefix)

    bad = [(r[0], r[6]) for r in data if not row_ok(r)]
    if bad:
        print(f"FAIL: non-pass rows: {bad[:5]}")
        return 1

    passed = sum(1 for r in data if r[6] == "EXECUTED_PASS")
    print(
        f"OK: {len(data)} rows, {len(ops)}/{EXPECTED_OPS} ops covered, "
        f"{passed} EXECUTED_PASS*, {len(data) - passed} exempt (BLOCKED/NA/REPRO), "
        f"zero placeholders"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
