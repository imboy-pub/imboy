#!/usr/bin/env python3
"""Validate script placement, inventory coverage, archive isolation and active references."""
from __future__ import annotations

import os
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
INVENTORY = ROOT / "scripts" / "registry" / "INVENTORY.yml"
INVENTORY_REL = "scripts/registry/INVENTORY.yml"

ROOT_ALLOWLIST = {
    "scripts/.env.deploy.example",
    "scripts/README.md",
    "scripts/backup_garage.sh",
    "scripts/backup_pg.sh",
    "scripts/check_scripts_registry.py",
    "scripts/dev_setup.sh",
    "scripts/imboy-deploy.sh",
    "scripts/imboy_ctl",
    "scripts/quality.escript",
    "scripts/restore_pg.sh",
    "scripts/start_node.sh",
    "scripts/stop_node.sh",
    # Temporary compatibility aliases; new callers must use test/.
    "scripts/smoke",
    "scripts/test",
}
MANAGED_PREFIXES = (
    "scripts/",
    "test/scripts/imboy/",
    "test/smoke/",
    "test/bench/",
    "test/acceptance/",
)
SCRIPT_SUFFIXES = (".sh", ".py", ".erl", ".escript", ".sql", ".mjs", ".dart", ".bash")
# Only validate explicit executable command arguments. Arbitrary mentions,
# fixture strings and glob patterns are not proof of a runnable repository path.
COMMAND_REF_RX = re.compile(
    r"""(?<![A-Za-z0-9_.-])(?:bash|sh|escript|python(?:3(?:\.\d+)?)?|node|dart)\s+"""
    r"""(?:(?:"|')?(?:\$\{?[A-Za-z_][A-Za-z0-9_]*\}?/|\./)?)"""
    r"""((?:scripts|test/(?:scripts|smoke|bench|acceptance|fixtures))/[A-Za-z0-9_./-]+)"""
    r"""(?=$|[\s"'\x60;,)])"""
)

HISTORY_RX = re.compile(
    r"^docs/design/|^docs/plans/|^docs/qa/|^scripts/archive/README\.md$"
    r"|^docs/architecture/.*/evidence/|^docs/architecture/cache-v2\.2\.1/(?:closeout-v1|w0)/"
    r"|^docs/architecture/cache-v2\.2\.1/w1-w5-report-20261011\.md$"
    r"|^docs/business/poc-single-node-acceptance-matrix-2026-08\.md$"
    r"|^docs/engineering/(?:erlang-runtime-review|r0-capacity-remediation-design|r0-capacity-remediation-report)\.md$"
    r"|^docs/engineering/r0-capacity-status\.json$"
    r"|^docs/security/LEE-5-qr-login-claim-audit-and-fix\.md$"
    r"|^docs/engineering/r0-capacity-remediation-report-2026-10-15\.md$"
    r"|/materials-index\.json$|^docs/engineering/.*(audit|gap-analysis)"
)
EXPECTED_REL = {
    # The backend Makefile documents a command executed in the sibling Flutter repository.
    ("Makefile", "scripts/generate_error_code.dart"):
        "sibling imboyapp command, not a backend script",
    ("CONTRIBUTING.md", "scripts/generate_error_code.dart"):
        "imboyapp 仓内命令，文档上下文为并排双仓工作目录",
    # NEW-10 provenance inventory records the regeneration commands of the
    # sibling repositories verbatim; those scripts live in imboyapp, not here.
    ("docs/reference/engineering/generated-code-provenance.yml", "scripts/generate_error_code.dart"):
        "sibling imboyapp generator command recorded verbatim by the NEW-10 inventory",
    ("docs/reference/engineering/generated-code-provenance.yml", "scripts/regen_protobuf.sh"):
        "sibling imboyapp generator command recorded verbatim by the NEW-10 inventory",
    ("docker/admin_Dockerfile", "scripts/ts6-sidecar.sh"):
        "admin image build-context helper supplied by the sibling imboyadmin repository",
    ("docs/architecture/hird-poc/IMBOY_HIRD_AUTH_REPLAY_POC_V1.md", "scripts/hird_poc_v1"):
        "历史步骤记录保留旧目录名，同句已注明归档路径",
    # NEW-09 consumer checks execute the linked Flutter candidate's own scripts
    # inside that checkout (working-directory: flutter-candidate), never in this repository.
    (".github/workflows/contract-gate.yml", "scripts/generate_error_code.dart"):
        "imboy-flutter script re-run inside the linked Flutter candidate checkout",
    (".github/workflows/contract-gate.yml", "scripts/regen_protobuf.sh"):
        "imboy-flutter script re-run inside the linked Flutter candidate checkout",
    (".github/workflows/contract-gate.yml", "scripts/check_sdk_compatibility.py"):
        "imboy-flutter script re-run inside the linked Flutter candidate checkout",
}


def tracked(prefix: str) -> list[str]:
    out = subprocess.run(
        ["git", "-C", str(ROOT), "ls-files", "-z", prefix],
        capture_output=True, check=True
    ).stdout
    return [p.decode("utf-8", "replace") for p in out.split(b"\0") if p]


def glob_tracked(pattern: str) -> list[str]:
    out = subprocess.run(
        ["git", "-C", str(ROOT), "ls-files", "-z", "--", pattern],
        capture_output=True, check=True
    ).stdout
    return [p.decode("utf-8", "replace") for p in out.split(b"\0") if p]


def parse_inventory() -> dict[str, dict[str, str]]:
    entries: dict[str, dict[str, str]] = {}
    for line in INVENTORY.read_text(encoding="utf-8").splitlines():
        line = line.rstrip()
        if line.startswith("- path: "):
            path = line[len("- path: "):].strip().strip('"')
            if path in entries:
                raise ValueError(f"duplicate inventory path: {path}")
            entries[path] = {}
        elif entries and line.startswith("  ") and ": " in line:
            key, _, value = line.strip().partition(": ")
            entries[path][key] = value.strip().strip('"')
    return entries


def script_source_files() -> set[str]:
    """Active first-party scripts whose literal repository paths must resolve."""
    source_paths: set[str] = set()
    for prefix in ("scripts/", "test/scripts/", "test/smoke/", "test/bench/", "test/acceptance/"):
        source_paths.update(tracked(prefix))
    return {
        path for path in source_paths
        if not path.startswith("scripts/archive/")
        and path != INVENTORY_REL
        and path != "scripts/check_scripts_registry.py"
        and not (ROOT / path).is_symlink()
        and (Path(path).suffix in SCRIPT_SUFFIXES or path.endswith("imboy_ctl"))
    }


def broken_script_references(path: str, content: str, root: Path = ROOT) -> list[str]:
    """Return unresolved paths used as explicit executable command arguments.

    Test sources are inventoried, but not parsed as production command sources:
    they intentionally contain missing fixture paths and command strings.
    """
    broken: list[str] = []
    if path.endswith((".sh", ".bash")):
        content = "\n".join(
            line for line in content.splitlines()
            if not line.lstrip().startswith("#")
            and (not line.lstrip() or line.lstrip().split(None, 1)[0] not in ("echo", "printf"))
        )
    elif path.endswith(".escript"):
        content = "\n".join(
            line for line in content.splitlines()
            if not line.lstrip().startswith("%")
            and "用法:" not in line
        )
    for match in COMMAND_REF_RX.finditer(content):
        ref = match.group(1).rstrip(".,;:）)]、）/")
        if (path, ref) in EXPECTED_REL:
            continue
        candidate = root / ref
        if candidate.exists():
            continue
        if any((root / (ref + suffix)).exists()
               for suffix in (".sh", ".py", ".erl", ".escript")):
            continue
        broken.append(ref)
    return sorted(set(broken))


def main() -> int:
    errors: list[str] = []
    if not INVENTORY.exists():
        print(f"FAIL: {INVENTORY_REL} 不存在")
        return 1
    try:
        inventory = parse_inventory()
    except (OSError, ValueError) as exc:
        print(f"FAIL: inventory parse error: {exc}")
        return 1

    # 1) Root is an allowlisted public-entrypoint layer only.
    root_entries = [p for p in tracked("scripts/") if p.count("/") == 1]
    for path in sorted(set(root_entries) - ROOT_ALLOWLIST):
        errors.append(f"scripts 根目录不允许该文件：{path}（移入所属目录并登记）")
    aliases = {
        "scripts/smoke": "../test/smoke",
        "scripts/test": "../test/scripts/imboy",
    }
    for path, target in aliases.items():
        item = ROOT / path
        if not item.is_symlink() or os.readlink(item) != target:
            errors.append(f"兼容别名错误：{path} 应为指向 {target} 的符号链接")

    # 2) Every managed asset must be registered, and every inventory path must exist.
    managed: set[str] = set()
    for prefix in MANAGED_PREFIXES:
        managed.update(tracked(prefix))
    for path in sorted(managed):
        if path == INVENTORY_REL:
            continue
        if path not in inventory:
            errors.append(f"未登记脚本资产：{path}（更新 {INVENTORY_REL}）")
    for path in inventory:
        if not (ROOT / path).exists():
            errors.append(f"登记簿条目不存在：{path}")
    if "scripts/cleanup_test_data.sh" in inventory:
        errors.append("已退役的 cleanup_test_data.sh 不应继续登记")

    # 3) Archive is isolated from default build, CI, install and deployment flows.
    flow_patterns = (
        "Makefile", "include/*.mk", ".github/workflows/*.yml",
        ".github/workflows/*.yaml", ".gitcode/workflows/*.yml",
        "deploy/install.sh", "deploy/preflight.sh", "deploy/cron/*",
        "deploy/helm/templates/*.yaml", "Dockerfile*", "docker/*_Dockerfile",
        "docker-compose*.yml",
    )
    flow_files: set[str] = set()
    for pattern in flow_patterns:
        flow_files.update(glob_tracked(pattern))
    for path in sorted(flow_files):
        try:
            content = (ROOT / path).read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        if "scripts/archive/" in content:
            errors.append(f"默认流程引用归档工具：{path}")
    script_files = set(tracked("scripts/"))
    for path in sorted(script_files):
        if path.startswith("scripts/archive/") or path == INVENTORY_REL:
            continue
        if path in ("scripts/check_scripts_registry.py", "test/scripts/imboy/test_scripts_registry.py"):
            continue
        item = ROOT / path
        if item.is_symlink() or item.suffix not in SCRIPT_SUFFIXES and not path.endswith("imboy_ctl"):
            continue
        try:
            content = item.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        if "scripts/archive/" in content:
            errors.append(f"非归档脚本引用归档工具：{path}")

    # 4) Active docs and execution entrypoints must not contain broken script paths.
    scan_files = set(tracked("docs/")) | set(tracked("deploy/"))
    scan_files.update(glob_tracked("*.md"))
    scan_files.update(glob_tracked("scripts/*.md"))
    scan_files.update(glob_tracked("test/*.md"))
    scan_files.update(flow_files)
    # Scan active source scripts as well as docs/flows. This catches a moved
    # validator/helper whose caller still contains the pre-move path.
    scan_files.update(path for path in script_source_files() if not path.startswith('test/'))
    for path in sorted(scan_files):
        if HISTORY_RX.search(path):
            continue
        item = ROOT / path
        try:
            content = item.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        for ref in broken_script_references(path, content):
            errors.append(f"失效脚本引用：{path} → {ref}")

    if errors:
        for error in errors:
            print(f"FAIL: {error}")
        print(f"\ncheck_scripts_registry: {len(errors)} error(s)")
        return 1
    print(
        "check_scripts_registry: OK "
        f"(inventory={len(inventory)}, managed={len(managed)}, "
        f"root_allowlist={len(ROOT_ALLOWLIST)}, flow_files={len(flow_files)}, "
        f"reference_scan={len(scan_files)})"
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
