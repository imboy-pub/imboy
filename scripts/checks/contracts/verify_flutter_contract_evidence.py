"""Audit Flutter contract evidence for an exact Backend/Flutter source pair."""

import argparse
import hashlib
import io
import json
import re
import sys
import zipfile
from pathlib import Path

FLUTTER = "imboy-pub/imboy-flutter"
CHECKS = {
    "error-code-source-checkout": "contract-gates / Error code contract (hrl ↔ generated dart)",
    "proto-source-checkout": "contract-gates / Proto regen drift (imboy.proto ↔ lib/service/protocol)",
}
SHA = re.compile(r"[0-9a-f]{40}")
EMPTY_DIFF = hashlib.sha256(b"").hexdigest()
MAX_RECEIPT = 64 * 1024


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def one(rows, name):
    matches = [row for row in rows if row.get("name") == name]
    require(len(matches) == 1, f"missing or ambiguous: {name}")
    return matches[0]


def verified_receipt(directory, name, artifact):
    path = directory / f"{name}.zip"
    with path.open("rb") as stream:
        archive = stream.read(MAX_RECEIPT + 1)
    require(len(archive) <= MAX_RECEIPT, f"oversized archive: {name}")
    digest = "sha256:" + hashlib.sha256(archive).hexdigest()
    require(artifact.get("digest") == digest, f"archive digest mismatch: {name}")
    with zipfile.ZipFile(io.BytesIO(archive)) as zipped:
        members = zipped.infolist()
        require(
            len(members) == 1
            and members[0].filename == f"{name}.json"
            and members[0].file_size <= MAX_RECEIPT,
            f"unexpected archive contents: {name}",
        )
        with zipped.open(members[0]) as data:
            receipt = json.loads(data.read(MAX_RECEIPT + 1))
    require(
        (receipt.get("schema_version"), receipt.get("scope"), receipt.get("status"))
        == (1, "source-checkout-only", "BOUND"),
        f"invalid source receipt: {name}",
    )
    return receipt


def verify(directory, run_id, expected):
    """Metadata in directory must come directly from GitHub's read-only API."""
    for role, (commit, tree) in expected.items():
        require(SHA.fullmatch(commit) and SHA.fullmatch(tree), f"invalid {role} candidate")

    def metadata(name):
        return json.loads((directory / f"{name}.json").read_text(encoding="utf-8"))

    app = expected["app"][0]
    run = metadata("api-run")
    repo = run["repository"]
    head_repo = run["head_repository"]
    require(
        (run.get("id"), run.get("run_attempt"), run.get("head_sha"))
        == (run_id, 1, app)
        and (repo.get("full_name"), head_repo.get("full_name")) == (FLUTTER, FLUTTER)
        and (run.get("path"), run.get("event"), run.get("head_branch"), run.get("status"))
        == (".github/workflows/ci.yml", "push", "main", "completed"),
        "wrong Flutter workflow, candidate, event, or attempt (only main push attempt 1)",
    )
    jobs = [job for page in metadata("api-jobs") for job in page["jobs"]]
    artifacts = [entry for page in metadata("api-artifacts") for entry in page["artifacts"]]
    verified = {}
    for name, title in CHECKS.items():
        job = one(jobs, title)
        require(
            (job.get("run_id"), job.get("run_attempt"), job.get("head_sha"),
             job.get("status"), job.get("conclusion"))
            == (run_id, 1, app, "completed", "success"),
            f"required job did not pass for this candidate: {title}",
        )
        artifact = one(artifacts, name)
        source = artifact["workflow_run"]
        require(
            artifact.get("expired") is False
            and (source.get("id"), source.get("head_sha"), source.get("head_branch"))
            == (run_id, app, "main")
            and source.get("repository_id") == source.get("head_repository_id") == repo["id"],
            f"wrong or expired artifact: {name}",
        )
        receipt = verified_receipt(directory, name, artifact)
        require(set(receipt["repositories"]) == set(expected), f"wrong source inventory: {name}")
        for role, (commit, tree) in expected.items():
            state = receipt["repositories"][role]
            require(
                (state.get("head"), state.get("tree"), state.get("changed_paths"),
                 state.get("diff_sha256")) == (commit, tree, [], EMPTY_DIFF),
                f"{role} candidate mismatch or checkout not clean: {name}",
            )
        verified[name] = {
            "job_id": job["id"], "artifact_id": artifact["id"], "digest": artifact["digest"],
        }
    return {
        "scope": "flutter-proto-and-error-code-only",
        "run_id": run_id,
        "run_attempt": 1,
        "candidates": {role: {"commit": pair[0], "tree": pair[1]} for role, pair in expected.items()},
        "checks": verified,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidence", type=Path, required=True)
    parser.add_argument("--run-id", type=int, required=True)
    for role in ("backend", "app"):
        parser.add_argument(f"--{role}-sha", required=True)
        parser.add_argument(f"--{role}-tree", required=True)
    args = parser.parse_args()
    try:
        result = verify(args.evidence, args.run_id, {
            "backend": (args.backend_sha, args.backend_tree),
            "app": (args.app_sha, args.app_tree),
        })
    except (AttributeError, KeyError, TypeError, ValueError, OSError, zipfile.BadZipFile) as exc:
        print(f"FLUTTER_CONTRACT_EVIDENCE_BLOCKED: {exc}", file=sys.stderr)
        return 2
    print(json.dumps(result, indent=2))
    return 0


if __name__ == "__main__":
    sys.exit(main())
