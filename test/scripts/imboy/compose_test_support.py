"""Shared helpers for compose governance tests (P2 lane, A1).

Mirrors the fixture style of test_dev_compose.py: temp-dir env file + real
`docker compose config` rendering. No third-party Python deps; no containers
are started (render only).
"""

import os
import re
import shutil
import subprocess
from pathlib import Path

# Locate the repo root by layout, not by a fixed parents[] index: this file is
# also copied by test_compose_manifest_gate into a work/scripts/test mirror,
# where the fixed index would point outside the mirror.
ROOT = next(
    (p for p in Path(__file__).resolve().parents
     if (p / "Makefile").is_file() and (p / "src").is_dir() and (p / "scripts").is_dir()),
    None,
)
if ROOT is None:
    raise RuntimeError("cannot locate repository root from " + str(__file__))
COMPOSE_FILE = ROOT / "docker-compose.yml"

# Synthetic fixture credentials only (never real secrets); appended to the
# copied .env.example so placeholder values never leak into rendered output.
FIXTURE_VALUES = {
    "IMBOY_PG_PASSWORD": "ci_only_pg_password",
    "IMBOY_PG_PRO_PASSWORD": "ci_only_pro_password",
    "GARAGE_RPC_SECRET": "01" * 32,
    "IMBOY_GARAGE_ACCESS_KEY": "GK" + "02" * 16,
    "IMBOY_GARAGE_SECRET_KEY": "03" * 32,
    "LIVEKIT_API_SECRET": "05" * 32,
}


def compose_command():
    if os.environ.get("COMPOSE_BIN"):
        return [os.environ["COMPOSE_BIN"]]
    docker = shutil.which("docker") or "docker"
    return [docker, "compose"]


def hermetic_env(**overrides):
    """OS env with every compose-referenced variable stripped (hermetic render)."""
    env = os.environ.copy()
    names = re.findall(r"\$\{([A-Za-z_][A-Za-z0-9_]*)", COMPOSE_FILE.read_text())
    for key in set(names) | {k for k in env if k.startswith(("IMBOY_", "COMPOSE_"))}:
        env.pop(key, None)
    env.update(overrides)
    return env


def make_env_file(directory, example_name):
    """Copy the given .env.example into directory/.env with fixture secrets."""
    directory = Path(directory)
    source = ROOT / example_name
    text = source.read_text()
    # Skip duplicate keys: the deploy example defines some of the same names.
    existing = {line.split("=", 1)[0] for line in text.splitlines() if "=" in line and not line.startswith("#")}
    extra = "\n" + "\n".join(
        f"{key}='{value}'" for key, value in FIXTURE_VALUES.items() if key not in existing
    )
    (directory / ".env").write_text(text + extra + "\n")
    return directory / ".env"


def render(*profiles, env_file, extra_env=None, expect_success=True):
    """Run docker compose config --format json; return parsed model."""
    args = compose_command() + [
        "--project-directory", str(ROOT),
        "--env-file", str(env_file),
        "-f", str(COMPOSE_FILE),
    ]
    for profile in profiles:
        args += ["--profile", profile]
    result = subprocess.run(
        args + ["config", "--format", "json"],
        text=True, capture_output=True, timeout=120,
        env=hermetic_env(**(extra_env or {})),
    )
    if expect_success:
        assert result.returncode == 0, f"compose config failed: {result.stderr[:2000]}"
        import json
        return json.loads(result.stdout)
    return result


def published_ports(model):
    """service -> set of published host ports (tcp only)."""
    result = {}
    for name, svc in model.get("services", {}).items():
        ports = set()
        for port in svc.get("ports", []):
            if port.get("protocol", "tcp") == "tcp" and port.get("published"):
                ports.add(port["published"])
        result[name] = ports
    return result
