# Backend scripts

This directory contains stable operator/developer entrypoints and their private implementations. It is intentionally not the home for tests, smoke checks or benchmarks.

Production deployment procedures live in [deploy/README.md](../deploy/README.md) and [the deployment runbooks](../docs/guides/operations/deployment/). This page is an index, not a duplicate runbook.

## Stable root entrypoints

| Command | Responsibility |
|---|---|
| `imboy-deploy.sh` | Deployment, migration and rollback entrypoint |
| `imboy_ctl` | Node and database administration CLI |
| `dev_setup.sh` | Local Compose environment lifecycle |
| `start_node.sh` / `stop_node.sh` | BEAM node lifecycle |
| `backup_pg.sh` / `restore_pg.sh` | PostgreSQL backup and restore |
| `backup_garage.sh` | Garage object-storage backup |
| `quality.escript` | Unified quality CLI |
| `check_scripts_registry.py` | Script layout and inventory guard |

Do not add one-off commands to this root list. New tools must be placed in the owning directory below and registered.

## Directory map

| Directory | Responsibility |
|---|---|
| `ops/` | Production operations: database, migrations, backup, storage, diagnostics, scheduled jobs, workers and post-release verification |
| `dev/` | Local development, dependency management, plugins, mocks, onboarding and seed data |
| `checks/` | Static repository, architecture, contract, security, compliance and release checks |
| `ci/` | CI-only orchestration and adapters |
| `lib/` | Private implementation shared by operator entrypoints; not a public CLI |
| `release/` | Delivery packaging, release validation, SBOM and evidence |
| `registry/` | Machine-readable script inventory |
| `archive/` | Retired historical tools; never called by default flows |

Tests and verification runners live under the repository-level `test/` tree:

- `test/smoke/`: fast smoke checks.
- `test/bench/`: manually invoked performance benchmarks.
- `test/acceptance/`: business acceptance and end-to-end runners.
- `test/scripts/imboy/`: tests and fixtures migrated from the former `scripts/test/`.
- `test/performance/` and `test/stress/`: automated performance and stress tests.

The former `scripts/smoke` and `scripts/test` paths are temporary compatibility symlinks. Do not add new callers; use the `test/` paths.

## Common commands

```bash
# Inspect the deployment configuration without deploying.
bash scripts/imboy-deploy.sh --help

# Run the unified quality CLI.
escript scripts/quality.escript --help

# Validate script layout, registry coverage and active references.
python3 scripts/check_scripts_registry.py

# Run the Tier-0 smoke group (requires the documented test environment).
make smoke
```

## Inventory and change rules

The source of truth is [registry/INVENTORY.yml](registry/INVENTORY.yml). Every maintained script and managed fixture has one entry describing its purpose and evidence. Update it in the same change as any addition, move, archive or deletion.

Read [AGENTS.md](../AGENTS.md#scripts-and-test-assets-governance-mandatory-for-humans-and-ai-agents) before changing script placement. The guard enforces root allowlisting, inventory completeness, archive isolation and active path references.
