"""Verify an Admin contract receipt against an exact Backend/Admin source pair."""

import argparse
import hashlib
import io
import json
import re
import sys
import zipfile
from pathlib import Path

ADMIN = "imboy-pub/imboy-admin-frontend"
SHA = re.compile(r"[0-9a-f]{40}")
MAX_RECEIPT = 128 * 1024
ARTIFACT_NAME = "admin-contract-receipt"
JOB_NAME = "lint-and-build"


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def one(rows, name):
    matches = [row for row in rows if row.get("name") == name]
    require(len(matches) == 1, f"missing or ambiguous: {name}")
    return matches[0]


def verified_archive(directory, artifact):
    path = directory / f"{ARTIFACT_NAME}.zip"
    raw = path.read_bytes()
    require(len(raw) <= MAX_RECEIPT, "oversized Admin receipt archive")
    digest = "sha256:" + hashlib.sha256(raw).hexdigest()
    require(artifact.get("digest") == digest, "Admin receipt archive digest mismatch")
    with zipfile.ZipFile(io.BytesIO(raw)) as archive:
        members = archive.infolist()
        names = {member.filename for member in members}
        require(
            len(members) == 2
            and names == {"admin-contract-receipt.json", "cross-repo-contract.xml"}
            and all(member.file_size <= MAX_RECEIPT for member in members),
            "unexpected Admin receipt archive contents",
        )
        receipt = json.loads(archive.read("admin-contract-receipt.json"))
        report = archive.read("cross-repo-contract.xml")
    return receipt, report


def verify(directory, run_id, expected):
    """Verify API metadata and artifact bytes fetched read-only from GitHub."""
    for role, (commit, tree) in expected.items():
        require(SHA.fullmatch(commit) and SHA.fullmatch(tree), f"invalid {role} candidate")

    def metadata(name):
        return json.loads((directory / f"{name}.json").read_text(encoding="utf-8"))

    admin_sha = expected["admin"][0]
    run = metadata("admin-run")
    repo = run.get("repository") or {}
    head_repo = run.get("head_repository") or {}
    require(
        (run.get("id"), run.get("run_attempt"), run.get("head_sha"))
        == (run_id, 1, admin_sha)
        and (repo.get("full_name"), head_repo.get("full_name")) == (ADMIN, ADMIN)
        and (run.get("path"), run.get("event"), run.get("head_branch"), run.get("status"), run.get("conclusion"))
        == (".github/workflows/ci.yml", "workflow_dispatch", "main", "completed", "success"),
        "wrong Admin workflow, candidate, event, branch, status, or attempt",
    )
    jobs = [job for page in metadata("admin-jobs") for job in page["jobs"]]
    job = one(jobs, JOB_NAME)
    require(
        (job.get("run_id"), job.get("run_attempt"), job.get("head_sha"),
         job.get("status"), job.get("conclusion"))
        == (run_id, 1, admin_sha, "completed", "success"),
        "Admin required job did not pass for this candidate",
    )
    artifacts = [item for page in metadata("admin-artifacts") for item in page["artifacts"]]
    artifact = one(artifacts, ARTIFACT_NAME)
    source = artifact.get("workflow_run") or {}
    require(
        artifact.get("expired") is False
        and (source.get("id"), source.get("head_sha"), source.get("head_branch"))
        == (run_id, admin_sha, "main")
        and source.get("repository_id") == source.get("head_repository_id") == repo.get("id"),
        "wrong or expired Admin receipt artifact",
    )
    receipt, report = verified_archive(directory, artifact)
    require(
        (receipt.get("schema_version"), receipt.get("scope"), receipt.get("status"))
        == (1, "admin-backend-cross-repo-contract", "PASS"),
        "invalid Admin receipt schema or status",
    )
    require(
        (receipt.get("workflow"), receipt.get("event"), receipt.get("branch"),
         receipt.get("run_id"), receipt.get("run_attempt"))
        == (".github/workflows/ci.yml", "workflow_dispatch", "main", run_id, 1),
        "Admin receipt run identity mismatch",
    )
    repositories = receipt.get("repositories") or {}
    require(set(repositories) == {"admin", "backend"}, "Admin receipt source inventory mismatch")
    for role, (commit, tree) in expected.items():
        state = repositories[role]
        require(
            (state.get("full_name"), state.get("commit"), state.get("tree"))
            == (ADMIN if role == "admin" else "imboy-pub/imboy", commit, tree),
            f"{role} exact SHA/tree mismatch in Admin receipt",
        )
    check = receipt.get("check") or {}
    require(
        (check.get("job"), check.get("step"), check.get("outcome"),
         check.get("collected"), check.get("passed"), check.get("failed"), check.get("skipped"))
        == (JOB_NAME, "Cross-repo contract (7 required tests)", "success", 7, 7, 0, 0),
        "Admin cross-repo contract check is not a complete PASS",
    )
    require(
        check.get("report_sha256") == hashlib.sha256(report).hexdigest(),
        "Admin cross-repo test report digest mismatch",
    )
    return {
        "scope": "admin-backend-cross-repo-contract",
        "run_id": run_id,
        "run_attempt": 1,
        "candidates": {
            role: {"commit": pair[0], "tree": pair[1]} for role, pair in expected.items()
        },
        "check": {"job_id": job["id"], "artifact_id": artifact["id"], "digest": artifact["digest"]},
        "tests": {"collected": 7, "passed": 7, "failed": 0, "skipped": 0},
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidence", type=Path, required=True)
    parser.add_argument("--run-id", type=int, required=True)
    for role in ("backend", "admin"):
        parser.add_argument(f"--{role}-sha", required=True)
        parser.add_argument(f"--{role}-tree", required=True)
    args = parser.parse_args()
    try:
        result = verify(args.evidence, args.run_id, {
            "backend": (args.backend_sha, args.backend_tree),
            "admin": (args.admin_sha, args.admin_tree),
        })
    except (AttributeError, KeyError, TypeError, ValueError, OSError, zipfile.BadZipFile) as exc:
        print(f"ADMIN_CONTRACT_EVIDENCE_BLOCKED: {exc}", file=sys.stderr)
        return 2
    print(json.dumps(result, indent=2))
    return 0


if __name__ == "__main__":
    sys.exit(main())
