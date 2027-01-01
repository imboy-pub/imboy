"""Single source of truth for the expected PG30 schema-migration state.

The V5.3-RC unified corpus is {412_billing_group_id, 413_projection_witness,
414_c2c_attachment_ref}; its head is 414. Rehearsal controllers, fixture
reset/attest helpers and binding producers derive the expected head from the
candidate's own priv/migrations corpus instead of a hardcoded literal, so a
unified-tree rehearsal (head 414) and any future corpus bump fail loudly here
first, not in a distant gate.

Historical lanes keep validating their pinned corpora: every helper takes the
repo root explicitly, and lanes that must keep the legacy 413-only fixture
contract pass head=413 (LEGACY_HEAD) explicitly. Nothing here rewrites
historical fixtures, unit tests or frozen artifacts (frozen-identity.json
stays migration_head 413).

Not imported by the Joint/advisory-lock acceptance cases; the 530413919-style
pg_advisory constants are unrelated to migration versions.
"""
import re
from pathlib import Path

LEGACY_HEAD = 413                      # pre-unify V5.3 rehearsal fixture contract
UNIFIED_VERSIONS = frozenset({412, 413, 414})
UNIFIED_HEAD = 414
SUPPORTED_UNIFIED_HEADS = (UNIFIED_HEAD, 415, 416, 417)
ADMITTED_HEADS = (LEGACY_HEAD, *SUPPORTED_UNIFIED_HEADS)  # legacy proofs keep exact pins
_UP_NAME = re.compile(r"(\d{8})_.+\.up\.sql")


def corpus_versions(repo_root):
    """Every migration version present in <repo_root>/priv/migrations, as ints."""
    versions = set()
    for path in (Path(repo_root) / "priv" / "migrations").glob("*.up.sql"):
        found = _UP_NAME.fullmatch(path.name)
        if found:
            versions.add(int(found.group(1)))
    if not versions:
        raise ValueError(f"no migration corpus under {Path(repo_root) / 'priv' / 'migrations'}")
    return versions


def expected_head(repo_root):
    """Max migration version of the candidate tree under test (int, e.g. 414)."""
    return max(corpus_versions(repo_root))


def require_unified_corpus(repo_root, require):
    """Require the unified V5.3-RC corpus and consecutive admitted successor migrations."""
    versions = corpus_versions(repo_root)
    head = max(versions)
    required = UNIFIED_VERSIONS | frozenset(v for v in SUPPORTED_UNIFIED_HEADS if UNIFIED_HEAD < v <= head)
    require(head in SUPPORTED_UNIFIED_HEADS and required <= versions,
            "candidate migration corpus is not the unified V5.3-RC set")
    return head
