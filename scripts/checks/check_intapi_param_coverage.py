#!/usr/bin/env python3
"""INTAPI 参数级覆盖率门禁（R13 派生集口径 / IMBOY_Internal_API_ROOT）。

断言（fail-fast，任一不过 exit 1）：
  1. 真源集合派生（不再硬编码 op 数量）：运行时冻结路由表
     (src/api/enterprise_internal_routes.erl) == manifest.yaml (INT/GI 路由)
     == OpenAPI internal (根 + 叶子) == CASE_CATALOG.tsv DISTINCT (method, path)；
     任何一侧新增/移除端点都会直接红，而不是等人工发现；
  2. 逐 id：manifest 的 method/path 与运行时注册表一致；
  3. 目录零占位：receipt 列非空，status 非 IMPL/PENDING；
  4. 状态门（前缀语义）：EXECUTED_PASS* 通过；仅允许已登记的模块有意缺省行
     （GI-31-PARAM-004 BLOCKED*、GI-31-PARAM-021 NOT_APPLICABLE*，见
     gen_intapi_case_catalog.py EXTRA_ROWS）；
  5. api_id 列 == case_id 前缀（INT-52-PARAM-007 → INT-52；GI-31-… → GI-31）；
  6. Case ID 唯一，且 impl_file 指向的测试模块在工作区 test/ 下真实存在。

用法: python3 scripts/checks/check_intapi_param_coverage.py [repo_root]
"""
import csv
import re
import sys
from pathlib import Path

import yaml

# 模块有意缺省的豁免行（gen_intapi_case_catalog.py EXTRA_ROWS 之一）：
# (case_id, status 前缀)。BLOCKED / NOT_APPLICABLE 必须保持可见，不算 PASS。
# GI-31-PARAM-004（IDEFC-004）已于第二轮修复并转为真实用例。
ALLOWED_NON_PASS_PREFIXES = {
    "GI-31-PARAM-021": "NOT_APPLICABLE",
}
HTTP_METHODS = {"get", "post", "put", "patch", "delete", "head", "options"}


def runtime_routes(repo: Path) -> dict:
    """从冻结路由表提取 id -> (method, path)。"""
    source = (repo / "src/api/enterprise_internal_routes.erl").read_text(encoding="utf-8")
    blocks = re.findall(
        r'#\{\s*(?:%%[^\n]*\n\s*)*id\s*=>\s*<<"((?:INT|GI)-\d+)">>(.*?)\n\s*\}',
        source,
        re.S,
    )
    routes = {}
    for ident, block in blocks:
        method = re.search(r'method\s*=>\s*<<"([A-Z]+)">>', block)
        path = re.search(r'path\s*=>\s*<<"([^"]+)">>', block)
        if not method or not path:
            raise AssertionError(f"incomplete runtime route {ident}")
        if ident in routes:
            raise AssertionError(f"duplicate runtime route {ident}")
        routes[ident] = (method.group(1), path.group(1))
    declared = re.findall(r'id\s*=>\s*<<"((?:INT|GI)-\d+)">>', source)
    if sorted(routes) != sorted(declared):
        raise AssertionError("runtime route extraction missed a registered route")
    return routes


def manifest_routes(repo: Path) -> dict:
    document = yaml.safe_load((repo / "api/internal/v1/manifest.yaml").read_text(encoding="utf-8"))
    routes = {}
    for route in document["routes"]:
        ident = str(route["id"])
        if not ident.startswith(("INT-", "GI-")):
            continue
        if ident in routes:
            raise AssertionError(f"duplicate manifest route {ident}")
        routes[ident] = (route["method"], route["path"])
    return routes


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

    runtime = runtime_routes(repo)
    declared = manifest_routes(repo)
    runtime_ops = set(runtime.values())
    declared_ops = set(declared.values())

    # 1) 运行时注册表 == manifest（逐 id 与集合）
    if set(runtime) != set(declared):
        print(
            "FAIL: runtime vs manifest route ids: "
            f"only_runtime={sorted(set(runtime) - set(declared))[:5]} "
            f"only_manifest={sorted(set(declared) - set(runtime))[:5]}"
        )
        return 1
    drift = [ident for ident in sorted(runtime) if runtime[ident] != declared[ident]]
    if drift:
        print(f"FAIL: runtime vs manifest method/path drift: {[(i, runtime[i], declared[i]) for i in drift[:5]]}")
        return 1

    with catalog.open(encoding="utf-8") as fh:
        rows = list(csv.reader(fh, delimiter="\t"))
    header, data = rows[0], rows[1:]
    assert header[:2] == ["# case_id", "api_id"], f"bad header: {header[:2]}"

    # 2) 目录零占位
    placeholders = [
        r[0]
        for r in data
        if len(r) < 8 or not r[7].strip() or r[6] in ("IMPL", "PENDING")
    ]
    if placeholders:
        print(f"FAIL: {len(placeholders)} placeholder rows: {placeholders[:5]}")
        return 1

    # 3) api_id 列 == case_id 前缀
    wrong_api_ids = [
        (r[0], r[1])
        for r in data
        if r[1] != "-".join(r[0].split("-")[:2])
    ]
    if wrong_api_ids:
        print(f"FAIL: api_id column does not match case_id prefix: {wrong_api_ids[:5]}")
        return 1

    # 4) op 覆盖 == 派生真源集合（非硬编码数量）
    ops = {(r[2], r[3]) for r in data}
    if ops != runtime_ops:
        print(
            f"FAIL: op coverage {len(ops)}/{len(runtime_ops)}: "
            f"uncovered={sorted(runtime_ops - ops)[:5]} stale={sorted(ops - runtime_ops)[:5]}"
        )
        return 1

    # 5) 状态门（前缀语义）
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

    # 6) OpenAPI == 运行时注册表
    documented = openapi_ops(repo)
    if declared_ops != documented:
        print(
            "FAIL: manifest vs OpenAPI operation set: "
            f"only_manifest={sorted(declared_ops - documented)[:5]} "
            f"only_openapi={sorted(documented - declared_ops)[:5]}"
        )
        return 1

    # 7) Case ID 唯一 + impl_file 实存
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

    passed = sum(1 for r in data if r[6] == "EXECUTED_PASS" or r[6].startswith("EXECUTED_PASS_"))
    print(
        f"OK: {len(data)} rows, {len(ops)}/{len(runtime_ops)} ops covered (derived from runtime), "
        f"{passed} EXECUTED_PASS*, {len(data) - passed} documented exempt (BLOCKED/NA), "
        f"zero placeholders, runtime==manifest==OpenAPI==catalog, impl files present"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
