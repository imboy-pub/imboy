#!/usr/bin/env python3
"""INTAPI 参数级覆盖率门禁（RUN intapi-cov-20261208T1250Z / P11）。

断言（fail-fast，任一不过 exit 1）：
  1. CASE_CATALOG.tsv 零占位：status 列无 IMPL/PENDING，receipt 列全非空；
  2. op 覆盖 = 58/58：目录中 DISTINCT (method, path) 计数对齐
     ENDPOINT_MATRIX 的 58 operation 口径（GI-31 + INT-01..57，P06 追加 INT-57）；
  3. 状态门（前缀语义）：EXECUTED_PASS* 通过；既定让位行白名单
     （GI-31-PARAM-004 BLOCKED*、GI-31-PARAM-021 NOT_APPLICABLE*——IDEFC-004
     缺陷让位；INT-52-PARAM-007 IDEFC-003_REPRO——缺陷复现钉真值，
     见 CONTRACT_DRIFT）。
  4. 新 API 自动发现（D-14/P08 补强）：manifest.yaml 的 INT/GI 操作集、
     OpenAPI internal 根+叶子的操作集、CASE_CATALOG 的操作集三者必须相等——
     新增端点漏登记台账/漏写测试会直接红，而不是等人工发现；
  5. Case ID 唯一，且 impl_file 指向的测试模块在工作区 test/ 下真实存在。

用法: python3 scripts/checks/check_intapi_param_coverage.py [repo_root]
"""
import csv
import sys
from pathlib import Path

import yaml

EXPECTED_OPS = 58
# (case_id, status 前缀) 白名单——既定缺陷让位/复现行（CONTRACT_DRIFT 对账）
ALLOWED_NON_PASS_PREFIXES = {
    "GI-31-PARAM-004": "BLOCKED",
    "GI-31-PARAM-021": "NOT_APPLICABLE",
    "INT-52-PARAM-007": "IDEFC-003_REPRO",
}
HTTP_METHODS = {"get", "post", "put", "patch", "delete", "head", "options"}


def manifest_ops(repo: Path) -> set:
    document = yaml.safe_load((repo / "api/internal/v1/manifest.yaml").read_text(encoding="utf-8"))
    return {
        (route["method"].upper(), route["path"])
        for route in document["routes"]
        if str(route["id"]).startswith(("INT-", "GI-"))
    }


def openapi_ops(repo: Path) -> set:
    api_dir = repo / "api"
    root = yaml.safe_load((api_dir / "openapi-internal.yaml").read_text(encoding="utf-8"))
    operations = set()
    for path, ref in root["paths"].items():
        # $ref 形如 ./paths/internal/v1/...，相对 api/ 目录解析。
        leaf = yaml.safe_load((api_dir / ref["$ref"]).read_text(encoding="utf-8"))
        for method in leaf:
            if method.lower() in HTTP_METHODS:
                operations.add((method.upper(), path))
    return operations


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

    # 4) 新 API 自动发现：manifest == OpenAPI == catalog
    declared = manifest_ops(repo)
    documented = openapi_ops(repo)
    if len(declared) != EXPECTED_OPS:
        print(f"FAIL: manifest ops {len(declared)}/{EXPECTED_OPS}")
        return 1
    if declared != documented:
        print(
            "FAIL: manifest vs OpenAPI operation set: "
            f"only_manifest={sorted(declared - documented)[:5]} "
            f"only_openapi={sorted(documented - declared)[:5]}"
        )
        return 1
    if declared != ops:
        print(
            "FAIL: manifest vs CASE_CATALOG operation set: "
            f"uncovered={sorted(declared - ops)[:5]} stale={sorted(ops - declared)[:5]}"
        )
        return 1

    # 5) Case ID 唯一 + impl_file 实存
    ids = [r[0] for r in data]
    duplicates = sorted({i for i in ids if ids.count(i) > 1})
    if duplicates:
        print(f"FAIL: duplicate case ids: {duplicates[:5]}")
        return 1
    test_files = {p.name for p in (repo / "test").rglob("*.erl")}
    missing_impl = sorted({r[5] for r in data if r[5] not in test_files})
    if missing_impl:
        print(f"FAIL: impl modules missing under test/: {missing_impl[:5]}")
        return 1

    passed = sum(1 for r in data if r[6] == "EXECUTED_PASS")
    print(
        f"OK: {len(data)} rows, {len(ops)}/{EXPECTED_OPS} ops covered, "
        f"{passed} EXECUTED_PASS*, {len(data) - passed} exempt (BLOCKED/NA/REPRO), "
        f"zero placeholders, manifest==OpenAPI==catalog, impl files present"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
