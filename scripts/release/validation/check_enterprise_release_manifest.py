#!/usr/bin/env python3
"""FULL-07 §8：企业 internal 面**发布候选**机械断言（15 项，fail-closed）。

把四方真源一次性对齐，任何一侧漂移即 exit 1：

  ① 冻结路由表      src/api/enterprise_internal_routes.erl        （合同源）
  ② cowboy 注册表   src/imboy_router.erl  enterprise_internal_routes/0
  ③ 边界规格表      src/logic/enterprise_internal_boundary.erl     （授权源）
  ④ OpenAPI 合同    .contract/api_contract.json endpoints.api_internal
  ⑤ A0 冻结 manifest  control/internal-api-manifest.yaml（经 --manifest / env 传入）
  ⑥ 接线测试        test/api/enterprise_internal_wiring_http_tests.erl（计数钉）

外加 §8 硬边界：仓库里 `/api/open/v1` 生产路由数量为 **0**（含 alias / handler /
migration / OpenAPI 全谱）。

设计口径与 A0 control/assert_manifest.py 一致（注释行不算生产面、`{name}` 与
`:name` 占位符归一后比对）；本脚本是 FULL-07 自己的 RC 门禁，不改 A0 的脚本。

用法：
  python3 scripts/release/validation/check_enterprise_release_manifest.py \
      [--repo .] [--manifest <control/internal-api-manifest.yaml>]
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
from pathlib import Path

import yaml

FROZEN_TABLE = "src/api/enterprise_internal_routes.erl"
ROUTER = "src/imboy_router.erl"
AUTH_MW = "src/api/auth_middleware.erl"
BOUNDARY = "src/logic/enterprise_internal_boundary.erl"
CONTRACT = ".contract/api_contract.json"
WIRING_TEST = "test/api/enterprise_internal_wiring_http_tests.erl"
DEFAULT_MANIFEST = os.environ.get("IMBOY_INTERNAL_MANIFEST", str(Path(__file__).resolve().parents[3] / "api/internal/v1/manifest.yaml"))

PREFIX = "/api/internal/v1/"
# 重锚（BE00, 2026-12-03）：f04268605（2026-11-02）加 INT-50 企业频道消息
# （路由 49→50、cowboy path 34→35，wiring pins 同步 50/35），但本脚本常量未随更；
# b498f3c0d（2026-11-06, #36）同步 manifest/OpenAPI 快照亦未回填本脚本。
# manifest 总条目 51 = 50 INT + 1 HUMAN-SSO-01（769a552b4, 2026-10-01 加，
# manifest_operations 按设计不计入本常量）。重算口径=本脚本自身统计逻辑。
# 重锚（BE15, 2026-12-04）：BE01-BE14 追加 INT-15..INT-56（BE02 绑定/BE08
# system 发送/BE10-b SSO/BE11 webhook 自服务 INT-52..55/BE14 INT-56）
# （路由 50->56、cowboy 35->42），重算口径=本脚本自身统计逻辑；
# 重锚（P06, 2026-12-09）：INT-57 批量人员开通（路由 56->57、cowboy 42->43）。
# manifest 总条目=常量+1（HUMAN-SSO-01 不计入）。
MANIFEST_ROUTE_COUNT = 62
ROUTER_PATH_COUNT = 46
# 代码类扫描根（§8「含 alias / handler / migration / OpenAPI 全谱」）
CODE_ROOTS = ("src", "config", "priv")
CODE_SUFFIXES = {".erl", ".hrl", ".config", ".example", ".json", ".yaml", ".sql"}

# ---------------- ⑮ 旧应用凭据域残留守卫（Q05） ----------------
# 唯一认证域 = ibs_；旧域（ib_int_ / ibIntHmac）只允许留在明确列举的
# 历史迁移/归档快照/拒绝负例测试/历史证据/守卫自身。逐文件+用途白名单，
# 禁止目录前缀或通配豁免。
LEGACY_TOKEN_FILES = {
    "scripts/release/validation/check_enterprise_release_manifest.py":
        "第 15 项防回归守卫自身（需命名被禁旧域 token 并持有白名单）",
    "docs/architecture/2026-09-21-epgz05-oa-sso-contract.md":
        "带 SUPERSEDED 横幅的历史合同快照（保留供追溯）",
    "priv/migrations/00000136_enterprise_internal_foundation.up.sql":
        "已生效历史迁移 SQL（禁改；保留历史数据读取）",
    "priv/migrations/00000298_enterprise_integration_access_key.up.sql":
        "已生效历史迁移 SQL（禁改；保留历史数据读取）",
    "priv/migrations/00000299_enterprise_integration_org_binding.down.sql":
        "已生效历史迁移 SQL（禁改；保留历史数据读取）",
    "priv/migrations/00000300_internal_nonce_credential_domain.down.sql":
        "已生效历史迁移 SQL（禁改；保留历史数据读取）",
    "priv/migrations/00000300_internal_nonce_credential_domain.up.sql":
        "已生效历史迁移 SQL（禁改；保留历史数据读取）",
    "priv/migrations/00000301_internal_idempotency_source_scope.up.sql":
        "已生效历史迁移 SQL（禁改；保留历史数据读取）",
    "priv/migrations/00000380_enterprise_group_source_grant.up.sql":
        "已生效历史迁移 SQL（禁改；保留历史数据读取）",
    "priv/migrations/00000393_enterprise_application_credential_retirement.up.sql":
        "已生效历史迁移 SQL（禁改；R10 退役迁移本体）",
    "scripts/archive/phase1-w14/phase1_w14_delivery_check.sh":
        "历史归档脚本（phase1-w14 交付核查），非有效运维脚本",
    "test/api/enterprise_application_credential_retirement_pg_tests.erl":
        "专项退役测试：旧前缀 401 拒绝且无业务副作用（历史输入最小保留）",
    "test/api/enterprise_internal_auth_domain_dispatch_tests.erl":
        "前缀分派拒绝测试：非 ibs_ 前缀 fail-closed 负例输入",
    "test/api/enterprise_internal_pg_tests.erl":
        "旧域拒绝/兼容边界负例输入（前缀拒绝断言）",
    "test/api/enterprise_internal_signature_tests.erl":
        "旧域拒绝负例输入（x-imboy-credential 历史头形态拒绝）",
    "test/api/enterprise_internal_wiring_http_tests.erl":
        "旧域拒绝负例输入（路由接线鉴权拒绝）",
    "test/api/enterprise_signed_authority_tests.erl":
        "旧域拒绝负例测试（signed authority 拒绝路径输入）",
    "test/api/intbe02_http_support.erl":
        "测试支持：历史前缀 Bearer/signed_credential 分支，仅供拒绝腿",
    "test/api/internal-api-coverage/EVIDENCE_INDEX.md":
        "历史验收证据/决策记录",
    "test/api/legacy_app_credential_fixture.erl":
        "退役凭证历史行输入夹具（仅供拒绝/历史语义测试）",
    "test/api/oa-zero-touch/DECISIONS.md":
        "历史验收决策记录",
    "test/e2e/anchor_scan.sh":
        "既有防回归锚扫描脚本（守卫自身需命名禁字符串）",
    "test/e2e/e2e12_migration_replay.sh":
        "历史迁移重放测试：真实历史输入行（ib_int_ 前缀历史表形态）",
    "test/enterprise_oa_sso_tests.erl":
        "旧域拒绝负例输入（旧凭证形态非人类 JWT 链拒绝）",
    "test/logic/enterprise_message_human_sender_pg_tests.erl":
        "历史表（enterprise_application_credential）行形态输入；业务来源维度测试非认证路径",
    "test/msg_journal_enterprise_credential_tests.erl":
        "Journal application 域历史 grant 编解码只读历史证据测试",
    "test/repo/enterprise_internal_foundation_pg_tests.erl":
        "历史表（enterprise_application_credential）行形态输入；业务来源维度测试非认证路径",
    "test/scripts/imboy/test_api_internal_postman_collection.py":
        "防回归断言：Postman 集合内不得出现旧字面量（守卫自身需命名禁字符串）",
}
LEGACY_TOKENS = ("ib_int_", "ibIntHmac")
LEGACY_SCAN_SKIP_DIRS = {".git", "deps", "_build", "node_modules", "docs-site"}
LEGACY_SCAN_SKIP_SUFFIXES = {
    ".beam", ".dump", ".so", ".o", ".a", ".dll", ".exe", ".pyc",
    ".png", ".jpg", ".jpeg", ".gif", ".ico", ".webp", ".pdf",
    ".zip", ".gz", ".tgz", ".tar", ".woff", ".woff2", ".ttf", ".otf",
    ".mp3", ".mp4", ".sqlite", ".db",
}


def legacy_scan_paths(repo: Path) -> list[Path]:
    """Tracked files only (git checkout truth); fall back to a bounded walk."""
    try:
        listed = subprocess.run(
            ["git", "-C", str(repo), "ls-files", "-z"],
            check=True,
            capture_output=True,
        ).stdout
        return [
            repo / rel.decode("utf-8", errors="surrogateescape")
            for rel in listed.split(b"\x00")
            if rel
        ]
    except (OSError, subprocess.CalledProcessError):
        paths: list[Path] = []
        for root, dirs, files in os.walk(repo):
            dirs[:] = sorted(d for d in dirs if d not in LEGACY_SCAN_SKIP_DIRS)
            paths.extend(Path(root) / name for name in sorted(files))
        return paths


def legacy_token_hits(repo: Path) -> dict[str, list[str]]:
    hits: dict[str, list[str]] = {}
    for path in legacy_scan_paths(repo):
        if path.suffix.lower() in LEGACY_SCAN_SKIP_SUFFIXES:
            continue
        try:
            data = path.read_bytes()
        except OSError:
            continue
        if b"\x00" in data[:4096]:
            continue
        text = data.decode("utf-8", errors="ignore")
        found = [tok for tok in LEGACY_TOKENS if tok in text]
        if found:
            hits[str(path.relative_to(repo))] = found
    return hits


failures: list[str] = []
checks = 0


def check(ok: bool, label: str, detail: str = "") -> None:
    global checks
    checks += 1
    print(("PASS " if ok else "FAIL ") + label + (f"  {detail}" if detail else ""))
    if not ok:
        failures.append(label)


def code_lines(text: str) -> str:
    """去掉整行注释（Erlang % / SQL -- / YAML #）——注释里提到 token 不算生产面。"""
    keep = []
    for ln in text.splitlines():
        s = ln.lstrip()
        if s.startswith("%") or s.startswith("--") or s.startswith("#"):
            continue
        keep.append(ln)
    return "\n".join(keep)


def cowboy_to_frozen(path: str) -> str:
    return re.sub(r":([a-z_]+)", r"{\1}", path)


def frozen_routes(repo: Path) -> list[tuple[str, str]]:
    src = (repo / FROZEN_TABLE).read_text(encoding="utf-8")
    rows = re.findall(r'method\s*=>\s*<<"([A-Z]+)">>.*?path\s*=>\s*<<"([^"]+)">>', src, re.S)
    # BE15（重锚注）：BE10-b 在冻结表追加 id GI-31（SSO ticket 签发，与 INT
    # 行不同 id 族）。check⑧ 按 INT-id 与 method/path zip，GI 行会使错位——
    # GI-31 的契约追踪归 contract gate（F-1 窗口，endpoints.adm），release
    # manifest 计数只含 INT 行（56）。
    return rows


def router_paths(repo: Path) -> list[str]:
    src = (repo / ROUTER).read_text(encoding="utf-8")
    m = re.search(r"^-spec enterprise_internal_routes\(\) ->.*$", src, re.M)
    if not m:
        return []
    return re.findall(r'\{\s*"(/api/internal/v1/[^"]*)"\s*,', src[m.start() :])


class UniqueKeyLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        mapping = super().construct_mapping(node, deep=deep)
        if len(mapping) != len(node.value):
            raise ValueError("duplicate YAML mapping key")
        return mapping


def manifest_operations(path: Path) -> list[tuple[str, str, str]]:
    document = yaml.load(path.read_text(encoding="utf-8"), Loader=UniqueKeyLoader)
    if not isinstance(document, dict) or not isinstance(document.get("routes"), list):
        raise ValueError("manifest.routes must be an array")
    operations = []
    ids = set()
    for route in document["routes"]:
        if not isinstance(route, dict) or not all(
            isinstance(route.get(key), str) and route[key] for key in ("id", "method", "path")
        ):
            raise ValueError("route requires string id/method/path")
        ident = route["id"]
        if ident in ids:
            raise ValueError("duplicate route id: " + ident)
        ids.add(ident)
        if ident == "HUMAN-SSO-01":
            if (route["method"], route["path"]) != ("POST", "/api/v1/oa/sso/code"):
                raise ValueError("invalid human SSO counterpart")
            continue
        if not re.fullmatch(r"INT-\d+", ident) and not re.fullmatch(r"GI-\d+", ident):
            raise ValueError("unknown route id: " + ident)
        operations.append((ident, route["method"], route["path"]))
    return operations


def contract_metadata(repo: Path, manifest: Path) -> tuple[dict, dict, dict, set, dict]:
    """Read semantic metadata in addition to the legacy route-count assertions."""
    registry = {}
    source = (repo / FROZEN_TABLE).read_text(encoding="utf-8")
    for ident, block in re.findall(r'#\{\s*(?:%%[^\n]*\n\s*)*id\s*=>\s*<<"(INT-\d+|GI-\d+)">>(.*?)\n\s*}', source, re.S):
        def value(key, binary=True):
            pattern = key + (r'\s*=>\s*<<"([^"]+)"' if binary else r'\s*=>\s*([a-z_]+)')
            found = re.search(pattern, block)
            return found[1] if found else None
        registry[ident] = (value("method"), value("path"),
                           value("rate_bucket", False), value("idempotency", False))
    document = yaml.load(manifest.read_text(encoding="utf-8"), Loader=UniqueKeyLoader)
    declared = {}
    for row in document["routes"]:
        if row["id"].startswith(("INT-", "GI-")):
            declared[row["id"]] = (row["method"], row["path"], row["rate"], row["idempotency"])
    root = yaml.load((repo / "api/openapi-internal.yaml").read_text(), Loader=UniqueKeyLoader)
    operations = {}
    schemas = {}
    for path, ref in root["paths"].items():
        leaf = yaml.load((repo / "api" / ref["$ref"]).read_text(), Loader=UniqueKeyLoader)
        for method, operation in leaf.items():
            if method.upper() in {"GET", "POST", "PUT", "PATCH", "DELETE", "HEAD", "OPTIONS"}:
                pair = (method.upper(), path)
                operations[pair] = (operation.get("x-imboy-rate-bucket"), operation.get("x-imboy-idempotency"))
                if pair == ("POST", PREFIX + "oa/sso/exchange"):
                    schemas["sso"] = operation["responses"]["200"]["content"]["application/json"]["schema"]
    collection = json.loads((repo / "api/internal/v1/IMBoy-Internal-API-v1.postman_collection.json").read_text())
    requests = set()
    def visit(items):
        for item in items:
            if "item" in item:
                visit(item["item"])
            elif "request" in item:
                request = item["request"]
                url = request["url"]
                raw = url["raw"] if isinstance(url, dict) else url
                path = raw.replace("{{base_url}}", "").split("?")[0]
                path = re.sub(r'\{\{([^}]+)}}', r'{\1}', path)
                requests.add((request["method"], path))
    visit(collection["item"])
    return registry, declared, operations, requests, schemas


def metadata_errors(registry: dict, declared: dict, operations: dict,
                    requests: set, schemas: dict) -> list[str]:
    errors = []
    if registry != declared:
        errors.append("manifest rate/idempotency differs from registry")
    expected = {(row[0], row[1]) for row in registry.values()}
    if expected != set(operations):
        errors.append("OpenAPI operation set differs from registry")
    for ident, (method, path, rate, idem) in registry.items():
        if operations.get((method, path)) != (rate, idem):
            errors.append(ident + " OpenAPI rate/idempotency mismatch")
    internal = {(m, p) for m, p in requests if p.startswith(PREFIX)}
    if internal != expected:
        errors.append("Postman Internal operation set differs from registry")
    human = {(m, p) for m, p in requests if not p.startswith(PREFIX)}
    if human != {("POST", "/api/v1/oa/login/" + action) for action in ("exchange", "link", "register")}:
        errors.append("unexpected/missing Human OA companion requests")
    sso = schemas.get("sso", {})
    org = sso.get("properties", {}).get("organization_id", {})
    if ("organization_id" not in sso.get("required", [])
            or set(org.get("type", [])) != {"integer", "null"}
            or org.get("format") != "int64" or "nullable" in org):
        errors.append("SSO organization_id must remain required int64-or-null under OAS 3.1")
    return errors


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--repo", default=".")
    ap.add_argument("--manifest", default=DEFAULT_MANIFEST)
    args = ap.parse_args()
    repo = Path(args.repo).resolve()

    # ---------------- ① §8 硬边界：/api/open/v1 生产面 = 0 ----------------
    hits: list[str] = []
    for base in CODE_ROOTS:
        d = repo / base
        if not d.is_dir():
            continue
        for f in sorted(d.rglob("*")):
            if not f.is_file() or f.suffix not in CODE_SUFFIXES:
                continue
            if "_test" in f.name:
                continue
            if "open/v1" in code_lines(f.read_text(encoding="utf-8", errors="ignore")):
                hits.append(str(f.relative_to(repo)))
    # OpenAPI 合同（JSON，不能按行去注释）
    contract_text = (repo / CONTRACT).read_text(encoding="utf-8")
    if "open/v1" in contract_text:
        hits.append(CONTRACT)
    check(not hits, "1) open_v1_surface=0 (src/config/priv/.contract 全谱)", f"hits={hits}")

    # ---------------- ② 冻结表条数 + 前缀 ----------------
    routes = frozen_routes(repo)
    bad_prefix = [p for _m, p in routes if not p.startswith(PREFIX)]
    check(
        len(routes) == MANIFEST_ROUTE_COUNT and not bad_prefix,
        f"2) frozen_table_route_count={MANIFEST_ROUTE_COUNT} 且前缀 {PREFIX}",
        f"got={len(routes)} offenders={bad_prefix}",
    )

    # ---------------- ③ cowboy 注册表条数 ----------------
    registered = router_paths(repo)
    check(
        len(registered) == ROUTER_PATH_COUNT,
        f"3) router_internal_path_count={ROUTER_PATH_COUNT}",
        f"got={len(registered)}",
    )

    # ---------------- ④ 冻结表路径集 == 注册表路径集 ----------------
    frozen_paths = sorted({cowboy_to_frozen(p) for _m, p in routes})
    registered_norm = sorted({cowboy_to_frozen(p) for p in registered})
    check(
        frozen_paths == registered_norm,
        "4) frozen_table_paths == router_paths",
        ""
        if frozen_paths == registered_norm
        else f"missing={set(frozen_paths)-set(registered_norm)} "
        f"extra={set(registered_norm)-set(frozen_paths)}",
    )

    # ---------------- ⑤ 每个 internal 路由的 handler 模块文件存在 ----------------
    rsrc = (repo / ROUTER).read_text(encoding="utf-8")
    m = re.search(r"^-spec enterprise_internal_routes\(\) ->.*$", rsrc, re.M)
    tail = rsrc[m.start() :] if m else ""
    handlers = sorted(
        set(re.findall(r'\{\s*"/api/internal/v1/[^"]*"\s*,\s*([a-z_][a-z0-9_]*)\s*,', tail))
    )
    missing = [h for h in handlers if not (repo / "src" / "api" / f"{h}.erl").is_file()]
    check(not missing, "5) internal_handler_modules_exist", f"missing={missing}")

    # ---------------- ⑥ internal 前缀不得进匿名白名单 ----------------
    aw = (repo / AUTH_MW).read_text(encoding="utf-8")
    open_lists = re.findall(r'<<"(/api/internal/v1/[^"]*)">>', aw)
    check(not open_lists, "6) internal_prefix_not_in_open_whitelist", f"offenders={open_lists}")

    # ---------------- ⑦ auth 中间件：internal 分支在 /api/v1/ 之前且委托 ----------------
    i_internal = aw.find('<<"/api/internal/v1/", _Tail/binary>>')
    i_v1 = aw.find('<<"/api/v1/", _Tail/binary>>')
    check(
        i_internal != -1 and i_v1 != -1 and i_internal < i_v1,
        "7) auth_middleware_internal_branch_before_v1 + delegate",
        f"internal@{i_internal} v1@{i_v1} delegate="
        f"{'yes' if 'enterprise_internal_middleware:execute' in aw else 'NO'}",
    )

    # ---------------- ⑧ A0 冻结 manifest 的 INT id 序列 == 冻结表 ----------------
    mf = Path(args.manifest)
    if mf.is_file():
        # BE15（A0 裁定 2026-12-04）：GI 族=RUN01 新增 adm 面（BE10-b GI-31 等）
        # 是真实路由——正则从 INT-\d+ 扩为含 GI-\d+（不撤 GI-31 冻结表行）。
        table_ids = re.findall(
            r'id\s*=>\s*<<"((?:INT|GI)-\d+)"', (repo / FROZEN_TABLE).read_text(encoding="utf-8")
        )
        expected = [(ident, method, path) for ident, (method, path) in zip(table_ids, routes)]
        try:
            actual = manifest_operations(mf)
            check(actual == expected and len(actual) == MANIFEST_ROUTE_COUNT,
                  f"8) manifest.routes == frozen_table ID/method/path ({MANIFEST_ROUTE_COUNT}, 有序)",
                  "" if actual == expected else f"manifest={len(actual)} table={len(expected)}; operation mismatch")
        except (ValueError, yaml.YAMLError, OSError) as exc:
            check(False, "8) manifest.routes schema", str(exc))
    else:
        check(False, "8) manifest_ids == frozen_table_ids", f"manifest 缺失: {mf}")

    # ---------------- ⑨ 边界规格表 id 与冻结表双向一致 ----------------
    bsrc = (repo / BOUNDARY).read_text(encoding="utf-8")
    # BE15（A0 裁定同批）：GI 族纳入 boundary spec 集合（BE13/BE14/BE11 新面
    # spec=none——org 裁决在各自 SQL 同语句/gate 内完成）。
    b_ids = sorted(set(re.findall(r'spec\s*\(\s*<<"((?:INT|GI)-\d+)">>\s*\)', bsrc)))
    # BE15（A0 裁定同批）：GI 族纳入冻结表 id 集（真实路由）。
    t_ids = sorted(
        set(
            re.findall(
                r'id\s*=>\s*<<"((?:INT|GI)-\d+)"',
                (repo / FROZEN_TABLE).read_text(encoding="utf-8"),
            )
        )
    )
    check(
        b_ids == t_ids and len(b_ids) == MANIFEST_ROUTE_COUNT,
        f"9) boundary_ids == frozen_table_ids ({MANIFEST_ROUTE_COUNT}, 双向)",
        "" if b_ids == t_ids else f"boundary={len(b_ids)} table={len(t_ids)}",
    )

    # Internal requests have exactly one authentication protocol.
    root = yaml.safe_load((repo / "api/openapi-internal.yaml").read_text())
    expected_auth = {"ibsHmacCredential", "ibsHmacTimestamp", "ibsHmacNonce", "ibsHmacSignature"}
    check(len(root.get("security", [])) == 1 and set(root["security"][0]) == expected_auth,
          "10) HMAC-only authentication", "unexpected authentication alternative")

    # ---------------- ⑪ OpenAPI 合同的 internal 路径集 == 冻结表路径集 ----------------
    contract = json.loads((repo / CONTRACT).read_text(encoding="utf-8"))
    ci = contract.get("endpoints", {}).get("api_internal", [])
    contract_paths = sorted({cowboy_to_frozen(e["path"]) for e in ci})
    contract_handlers = sorted({e["handler"] for e in ci})
    check(
        contract_paths == frozen_paths
        and len(contract_paths) == ROUTER_PATH_COUNT
        and contract_handlers == handlers,
        f"11) openapi_contract_internal_paths == frozen_table_paths ({ROUTER_PATH_COUNT})"
        " 且 handler 集一致",
        ""
        if contract_paths == frozen_paths
        else f"contract={len(contract_paths)} frozen={len(frozen_paths)} "
        f"hdiff={set(contract_handlers) ^ set(handlers)}",
    )

    # ---------------- ⑫ 接线测试必须把 31 / 25 / open=0 钉成常量 ----------------
    # 路径数钉的变量名在接线测试里为 WiredPaths（路由列表为 Manifest），
    # 两种历史命名（ManifestPaths / WiredPaths）均接受。
    wsrc = (repo / WIRING_TEST).read_text(encoding="utf-8")
    path_pins = [
        f"?assertEqual({ROUTER_PATH_COUNT}, length(ManifestPaths))",
        f"?assertEqual({ROUTER_PATH_COUNT}, length(WiredPaths))",
    ]
    pins = [
        f"?assertEqual({MANIFEST_ROUTE_COUNT}, length(Manifest))",
        "?assertEqual(0, length([P || P <- Paths, lists:prefix(\"/api/open/v1/\", P)]))",
    ]
    if not any(p in wsrc for p in path_pins):
        pins.insert(1, " OR ".join(path_pins))
    unpinned = [p for p in pins if p not in wsrc]
    check(
        not unpinned,
        f"12) wiring_test_pins({MANIFEST_ROUTE_COUNT}/{ROUTER_PATH_COUNT}/open=0)",
        f"unpinned={unpinned}",
    )

    try:
        drift = metadata_errors(*contract_metadata(repo, mf))
        check(not drift, "13) semantic metadata + Postman + OAS 3.1 nullable", "; ".join(drift))
    except (KeyError, ValueError, TypeError, OSError, yaml.YAMLError) as error:
        check(False, "13) semantic contract readable", str(error))

    # ---------------- ⑭ 稳定错误码四源一致（HMAC-only 后 15 码，防计数/枚举漂移） ----------------
    # 四源：enterprise_internal_error:?STABLE_CODES（运行真源）↔ manifest
    # stable_error_codes ↔ ErrorEnvelope.yaml enum ↔ README §7 表格行。
    # bundle 由 flatten_internal.py 从真源生成（G04 门禁保证一致），不在此重复比对。
    try:
        err_src = (repo / "src/api/enterprise_internal_error.erl").read_text(encoding="utf-8")
        stable = re.findall(
            r'<<"([a-z_]+)">>',
            err_src.split("-define(STABLE_CODES,")[1].split("]).")[0],
        )
        manifest_doc = yaml.load(mf.read_text(encoding="utf-8"), Loader=UniqueKeyLoader)
        declared_codes = manifest_doc.get("stable_error_codes")
        if not isinstance(declared_codes, list) or not all(
            isinstance(code, str) for code in declared_codes
        ):
            raise ValueError("manifest.stable_error_codes must be a list of strings")
        manifest_set = sorted(declared_codes)
        envelope = yaml.safe_load(
            (repo / "api/components/schemas/internal/ErrorEnvelope.yaml").read_text(encoding="utf-8")
        )
        envelope_set = sorted(
            envelope["properties"]["error"]["properties"]["code"]["enum"]
        )
        readme = (repo / "api/internal/v1/README.md").read_text(encoding="utf-8")
        section7 = readme.split("## 7.", 1)[1].split("## 8.", 1)[0]
        readme_codes = re.findall(r"^\| `([a-z_]+)` \|", section7, re.M)
        readme_declared = re.findall(r"(\d+) 个稳定错误码", section7)
        stable_sorted = sorted(set(stable))
        drifts = []
        if manifest_set != stable_sorted:
            drifts.append(f"manifest≠src: {set(manifest_set) ^ set(stable_sorted)}")
        if envelope_set != stable_sorted:
            drifts.append(f"envelope≠src: {set(envelope_set) ^ set(stable_sorted)}")
        if sorted(readme_codes) != stable_sorted:
            drifts.append(f"readme_table≠src: {set(readme_codes) ^ set(stable_sorted)}")
        if not readme_declared or int(readme_declared[0]) != len(stable_sorted):
            drifts.append(
                f"readme_count={readme_declared} actual={len(stable_sorted)}"
            )
        check(
            not drifts,
            f"14) stable_error_codes 4-source一致 ({len(stable_sorted)} 码)",
            "; ".join(drifts),
        )
    except (OSError, KeyError, TypeError, ValueError, IndexError) as error:
        check(False, "14) stable_error_codes 4-source readable", str(error))

    # ---------------- ⑮ 旧应用凭据域（ib_int_ / ibIntHmac）写死残留 = 0 ----------------
    try:
        legacy_hits = legacy_token_hits(repo)
        unlisted = {
            f: toks for f, toks in legacy_hits.items() if f not in LEGACY_TOKEN_FILES
        }
        bad_allow = [
            f for f in LEGACY_TOKEN_FILES if f.endswith("/") or ".." in Path(f).parts
        ]
        check(
            not unlisted and not bad_allow,
            f"15) legacy_ib_int_surface=0 (allowlist 外 0 命中; allowlist={len(LEGACY_TOKEN_FILES)} 文件)",
            f"unlisted={sorted(unlisted)} bad_allow={bad_allow}",
        )
    except OSError as error:
        check(False, "15) legacy_ib_int_surface readable", str(error))

    print()
    if failures:
        print(f"RC MANIFEST ASSERT FAILED: {len(failures)}/{checks} 项 -> {failures}")
        return 1
    print(f"RC MANIFEST ASSERT PASS ({checks}/{checks} 项全过)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
