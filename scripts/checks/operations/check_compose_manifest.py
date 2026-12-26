#!/usr/bin/env python3
"""P2-05 Compose 与受控清单一致性门禁 / Compose manifest consistency gate.

Parses `docker compose config --format json` for a canonical set of profile
combinations, extracts structural fields (services / ports / volumes /
resource limits / security posture / container names / networks / volumes /
configs), and compares them against the controlled fixture
`test/scripts/imboy/fixtures/compose_manifest.json`.

* Any structural drift (new/removed service, changed port, volume, limit,
  security field, container name) fails the gate until the fixture is
  regenerated deliberately (`--regenerate`).
* The optional top-level `services_doc_inventory` list is the hook for the
  docs lane (A2): when non-empty it must equal the union of all rendered
  service names -- so compose-services.md can be gated against reality.

Only Python stdlib is used. Render-only; no containers, no image pulls.

Usage:
    python3 scripts/checks/operations/check_compose_manifest.py               # gate check
    python3 scripts/checks/operations/check_compose_manifest.py --regenerate  # refresh fixture
Exit codes: 0 = consistent; 1 = drift/error; 77 = docker compose unusable.
"""
import argparse
import json
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = next((p for p in Path(__file__).resolve().parents if (p / "Makefile").is_file() and (p / "src").is_dir() and (p / "scripts").is_dir()), None)
if ROOT is None:
    raise RuntimeError("cannot locate repository root from " + str(__file__))
sys.path.insert(0, str(ROOT / "test" / "scripts" / "imboy"))
from compose_test_support import compose_command, hermetic_env, make_env_file  # noqa: E402

COMPOSE_FILE = ROOT / "docker-compose.yml"
FIXTURE = ROOT / "test" / "scripts" / "imboy" / "fixtures" / "compose_manifest.json"

# Canonical combos (name -> (env example, profiles)). They deliberately cover
# every service defined in the file at least once.
COMBOS = {
    "dev_base": (".env.example", ["dev"]),
    "dev_full": (".env.example", ["dev", "gateway", "api", "admin", "widget", "livekit", "docs"]),
    "test_full": (".env.example", ["test", "test-rtc", "test-monitoring", "test-uptrace"]),
    "prod_base": ("deploy/.env.example", ["prod"]),
    "prod_full": ("deploy/.env.example", ["prod", "rtc", "monitoring", "uptrace", "enterprise-direct"]),
    "prod_turn": ("deploy/.env.example", ["prod", "prod-turn"]),
    "prod_sni": ("deploy/.env.example", ["prod", "prod-sni"]),
}
DISARM = {"IMBOY_PROD_DEFAULT_GATEWAY_PROFILE": "prod-default-gateway"}


def render_combo(env_file, profiles):
    args = compose_command() + [
        "--project-directory", str(ROOT),
        "--env-file", str(env_file),
        "-f", str(COMPOSE_FILE),
    ]
    for profile in profiles:
        args += ["--profile", profile]
    # Fixed project name keeps ${COMPOSE_PROJECT_NAME}-derived container names
    # stable across checkouts/mirrors.
    result = subprocess.run(args + ["config", "--format", "json"], text=True,
                            capture_output=True, timeout=120,
                            env=hermetic_env(COMPOSE_PROJECT_NAME="imboy_manifest", **DISARM))
    if result.returncode != 0:
        raise RuntimeError(f"compose config failed: {result.stderr[:2000]}")
    return json.loads(result.stdout)


def normalize(value):
    """Make repo-location-dependent strings stable across checkouts."""
    if isinstance(value, str):
        return value.replace(str(ROOT), "<REPO_ROOT>")
    return value


def extract(model):
    """Reduce a rendered model to the stable structural fields."""
    services = {}
    for name, svc in sorted(model.get("services", {}).items()):
        limits = (svc.get("deploy") or {}).get("resources", {}).get("limits") or {}
        services[name] = {
            "image": svc.get("image"),
            "container_name": normalize(svc.get("container_name")),
            "profiles": sorted(svc.get("profiles", [])),
            "ports": sorted(
                f"{p.get('host_ip', '')}:{p.get('published', '')}:{p.get('target', '')}"
                f"/{p.get('protocol', 'tcp')}"
                for p in svc.get("ports", []) if p.get("published")
            ),
            "volumes": sorted(
                f"{normalize(v.get('source', ''))}->{v.get('target', '')}"
                f"{'#ro' if v.get('read_only') else ''}"
                for v in svc.get("volumes", [])
            ),
            "mem_limit": limits.get("memory") or svc.get("mem_limit"),
            "cap_drop": sorted(svc.get("cap_drop", [])),
            "security_opt": sorted(svc.get("security_opt", [])),
            "read_only": bool(svc.get("read_only", False)),
            "pid": svc.get("pid"),
            "user": svc.get("user"),
            "privileged": bool(svc.get("privileged", False)),
            "healthcheck": bool(svc.get("healthcheck")),
        }
    return {
        "services": services,
        "networks": sorted(model.get("networks", {}).keys()),
        "volumes": sorted(model.get("volumes", {}).keys()),
        "configs": sorted(model.get("configs", {}).keys()),
    }


def build_fixture():
    combos = {}
    with tempfile.TemporaryDirectory(prefix="imboy-manifest-gate-") as tmp:
        env_cache = {}
        for name, (example, profiles) in COMBOS.items():
            if example not in env_cache:
                env_cache[example] = make_env_file(tmp, example)
            combos[name] = extract(render_combo(env_cache[example], profiles))
    return {
        "fixture_version": 2,
        "notes": [
            "Controlled manifest for scripts/checks/operations/check_compose_manifest.py (P2-05).",
            "Regenerate deliberately after intentional compose changes: "
            "python3 scripts/checks/operations/check_compose_manifest.py --regenerate",
            "services_doc_inventory is the docs-lane (A2) hook: when non-empty, "
            "it must equal the union of all rendered service names.",
        ],
        "combos": combos,
        "services_doc_inventory": [],
    }


def diff(fix, live):
    problems = []
    for combo, expected in fix["combos"].items():
        actual = live[combo]
        for section in ("services", "networks", "volumes", "configs"):
            exp, act = expected[section], actual[section]
            if section == "services":
                missing = sorted(set(exp) - set(act))
                extra = sorted(set(act) - set(exp))
                if missing:
                    problems.append(f"{combo}: services missing from render: {missing}")
                if extra:
                    problems.append(f"{combo}: unexpected new services: {extra}")
                for name in sorted(set(exp) & set(act)):
                    if exp[name] != act[name]:
                        changed = {k: (exp[name].get(k), act[name].get(k))
                                   for k in set(exp[name]) | set(act[name])
                                   if exp[name].get(k) != act[name].get(k)}
                        problems.append(f"{combo}: service {name} changed: {changed}")
            elif sorted(exp) != sorted(act):
                problems.append(f"{combo}: {section} changed: "
                                f"missing={sorted(set(exp) - set(act))} extra={sorted(set(act) - set(exp))}")
    inventory = fix.get("services_doc_inventory") or []
    union = sorted({name for combo in live.values() for name in combo["services"]})
    if inventory and sorted(inventory) != union:
        # Only enforced once the docs lane (A2) starts maintaining the list;
        # an empty list means the hook is not wired yet.
        problems.append("services_doc_inventory diverges from rendered union; "
                        f"doc={sorted(inventory)} render={union}")
    return problems


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--regenerate", action="store_true",
                        help="overwrite the fixture with the current render")
    args = parser.parse_args()
    if args.regenerate:
        FIXTURE.parent.mkdir(parents=True, exist_ok=True)
        FIXTURE.write_text(json.dumps(build_fixture(), indent=2, sort_keys=True) + "\n")
        print(f"fixture regenerated: {FIXTURE}")
        return 0
    if shutil.which("docker") is None and not __import__("os").environ.get("COMPOSE_BIN"):
        print("docker compose unavailable", file=sys.stderr)
        return 77
    try:
        fix = json.loads(FIXTURE.read_text())
        with tempfile.TemporaryDirectory(prefix="imboy-manifest-gate-") as tmp:
            env_cache = {}
            live = {}
            for name, (example, profiles) in COMBOS.items():
                if example not in env_cache:
                    env_cache[example] = make_env_file(tmp, example)
                live[name] = extract(render_combo(env_cache[example], profiles))
    except (OSError, RuntimeError, json.JSONDecodeError) as error:
        print(f"GATE-ERROR: {error}")
        return 1
    problems = diff(fix, live)
    if problems:
        print("== FAIL: compose manifest drift ==")
        for problem in problems:
            print(f"  - {problem}")
        print("  Intentional change? Regenerate: python3 scripts/checks/operations/check_compose_manifest.py --regenerate")
        return 1
    print(f"== PASS: compose manifest matches fixture ({len(COMBOS)} combos, "
          f"{sum(len(c['services']) for c in live.values())} service entries) ==")
    return 0


if __name__ == "__main__":
    sys.exit(main())
