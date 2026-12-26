"""Same-job WIP398 build, fixture and runtime bindings. No deployment privileges."""
import hashlib
import tarfile
import json
import os
from pathlib import Path
import shutil
import subprocess

import prepare_v53 as p
import wip398 as w

FROZEN = os.environ.get("PG30_WIP398_SHA256", "")
CONTENT = "209c706bc5a0831445ccb89a043223eafb93c707f24bfe5387d3693ae734808d"
PUBLIC_PARENT = "5fd5303f2273ace65db4cb5a6834276586d5e5db"
PRE_REBASE = "9788374e9de7d92de9d477f6a5407162a1e21e79"
BASE_TREE = "3a97843375f77f74d21c03df23df831d12b7924c"
REFS = {"refs/heads/ci/pg30-wip398-native-r2": ("blue",),
        "refs/heads/ci/pg30-wip398-dualslot": ("blue", "green")}
# These are the real naming bases, never a Git identity for uncommitted bytes.
PINS = {"blue": (p.BACKEND, p.TREE),
        "green": ("6ea04775699d5cf07d79f57e8a3fdb0f2f10b2d2", "fa8db3253e4408ecb756f8e3ce7d78c33af19b07")}


def active():
    return os.getenv("GITHUB_REF") in REFS


def root():
    return Path(os.environ["PG30_ROOT"]).resolve(strict=True)


def admission():
    p.native_actions()
    env = os.environ
    p.require(active() and env["GITHUB_REPOSITORY"] == "imboy-pub/imboy"
              and env["GITHUB_EVENT_NAME"] == "push" and env["GITHUB_RUN_ATTEMPT"] == "1",
              "expected dedicated first push")
    event = json.loads(Path(env["GITHUB_EVENT_PATH"]).read_text())
    p.require(event.get("created") is True and event.get("forced") is False
              and event.get("deleted") is False and event["after"] == env["GITHUB_SHA"]
              and event["ref"] == env["GITHUB_REF"], "wrong push identity")
    return REFS[env["GITHUB_REF"]]


def content_digest(archive):
    # The controller contains this pin. Check its bytes directly against the
    # reviewed checkout. INPUTS.sha256 also contains the controller digest.
    rows, sums = [], []
    controller = "imboy/scripts/ci/pg30-v53/ci_wip398.py"
    with tarfile.open(archive, "r:") as tar:
        for item in tar:
            p.require(item.isfile() or item.issym(), "unexpected archive member")
            value = item.linkname if item.issym() else hashlib.sha256(tar.extractfile(item).read()).hexdigest()
            if item.name == "INPUTS.sha256":
                p.require(tar.extractfile(item).read() == "".join(sums).encode(), "input manifest mismatch")
            elif item.isfile() and item.name != "BASES":
                sums.append(f"{value}  {item.name}\n")
            if item.name == controller:
                p.require(item.isfile() and value == p.digest(Path(__file__)), "controller mismatch")
                value = "checked-against-controller"
            if item.name != "INPUTS.sha256":
                rows.append((item.name, item.mode, item.issym(), value))
    return hashlib.sha256(json.dumps(rows, ensure_ascii=True).encode()).hexdigest()


def source_check(repo, archive, slots):
    files = w.archive_inputs(archive, FROZEN)
    p.require(content_digest(archive) == CONTENT, "unreviewed WIP content")
    for path in ("deploy/native-shell/tools/build-backend.sh", "deploy/native-shell/tools/lib-payload.sh",
                 "scripts/ci/pg30-v53/diagnostics.sh", "scripts/ci/pg30-v53/publish_in_pinned_root.sh",
                 "scripts/ci/pg30-v53/wip398.py", "scripts/ci/pg30-v53/prepare_v53.py",
                 "scripts/ci/pg30-v53/pg_readiness.py", "scripts/ci/pg30-v53/dualslot_x64.py",
                 "scripts/ci/pg30-v53/live_v53.py", "scripts/ci/pg30-v53/migrate_v53.py",
                 ".github/workflows/pg30-v53-native-preflight.yml",
                 ".github/workflows/pg30-x64-dualslot-rehearsal.yml"):
        p.require(p.digest(repo / path) == files["imboy/" + path], "frozen build tool mismatch")
    base = w.BASES["imboy"]
    p.require(w.git(repo, "rev-parse", base + "^{tree}") == BASE_TREE, "rebased tree changed")
    paths = ("include", "priv", "config", "deploy/native-shell", "Makefile", "erlang.mk",
             "relx.config", "VERSION", "scripts/imboy_ctl")
    p.require(not w.git(repo, "diff", "--name-only", PRE_REBASE, base, "--", *paths),
              "unexpected rebase outside reviewed source changes")
    for label in slots:
        sha, tree = PINS[label]
        p.require(w.git(repo, "rev-parse", sha + "^{tree}") == tree, "slot base tree changed")
        diff = w.git(repo, "diff", "--name-only", sha, PRE_REBASE, "--", "src", *paths)
        p.require(not diff, "slot naming bases have different runtime sources")


def build_slot(repo, label, image):
    # Identical in-container paths prevent source path drift in Journal debug info.
    r = root()
    dest = r / ("wip-" + label)
    dest.mkdir(mode=0o700)
    pg = "/opt/imboy/runtime"
    args = ["docker", "run", "--rm", "--pull=never", "--platform", "linux/amd64",
            "--user", f"{os.getuid()}:{os.getgid()}"]
    for src, target in [(repo, "/controller"), (r / "candidate.tar", "/candidate.tar"),
                        (r / "otp", r / "otp"), (pg, pg)]:
        args += ["--mount", f"type=bind,src={src},dst={target},readonly"]
    args += ["--mount", f"type=bind,src={dest},dst=/job", "-e", "HOME=/job",
             "-e", f"PATH={r}/otp/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin",
             "-e", f"LD_LIBRARY_PATH={pg}/postgresql/lib", image, "bash",
             "/controller/deploy/native-shell/tools/build-backend.sh",
             "--wip-tar", "/candidate.tar", "--wip-sha256", FROZEN, "--out", "/job/build", "--jobs", "3"]
    subprocess.run(args, check=True)
    return dest / "build"


def slot_manifest(release, label):
    """Keep original BUILD_FILES immutable and bind the separate deployment identity."""
    return {"base_sha": PINS[label][0], "base_tree": PINS[label][1],
            "source_sha256": FROZEN, "slot": label,
            "build_manifest": p.digest(release / "BUILD_FILES.sha256")}


def deploy_copy(out, label):
    # Only this private test copy contains the slot descriptor.
    dest = out / "slot"
    shutil.copytree(out / "backend", dest, symlinks=True)
    descriptor = dest / "delivery-build/slot.json"
    p.write_json(descriptor, slot_manifest(out / "backend", label))
    with (dest / "BUILD_FILES.sha256").open("a") as stream:
        stream.write(f"{p.digest(descriptor)}  ./delivery-build/slot.json\n")
    return p.digest(dest / "BUILD_FILES.sha256")


def check_slot(release, label, expected):
    p.require(p.digest(release / "BUILD_FILES.sha256") == expected, "slot manifest mismatch")
    w.check_release(release)
    original = release.parent / "backend"
    desc = p.regular(release / "delivery-build/slot.json")
    p.require(json.loads(desc.read_text()) == slot_manifest(original, label), "wrong slot identity")
    suffix = f"{p.digest(desc)}  ./delivery-build/slot.json\n".encode()
    p.require((release / "BUILD_FILES.sha256").read_bytes() ==
              (original / "BUILD_FILES.sha256").read_bytes() + suffix, "slot differs from verified build")


def context():
    return {"run_id": os.environ["GITHUB_RUN_ID"], "run_attempt": os.environ["GITHUB_RUN_ATTEMPT"],
            "controller_sha": os.environ["GITHUB_SHA"], "ref": os.environ["GITHUB_REF"],
            "wip_sha256": FROZEN, "migration_head_expected": 398}


def receipt_path():
    return root() / "evidence/wip398-binding.json"


def distinct_artifacts(slots):
    p.require(len({r["build"]["manifest_sha256"] for r in slots.values()}) == len(slots),
              "identical raw builds cannot be distinguished by slot labels")
    p.require(len({r["slot_manifest"] for r in slots.values()}) == len(slots),
              "duplicate slot manifests")


def verify_pair():
    labels = admission()
    path = p.regular(receipt_path())
    p.require(p.digest(path) == os.environ["PG30_PAIR_SHA256"], "pair receipt digest mismatch")
    doc = json.loads(path.read_text())
    p.require(doc["context"] == context() and set(doc["slots"]) == set(labels),
              "wrong workflow or slot set")
    p.require(doc["image"] == p.regular(root() / "publisher-image-id").read_text().strip(),
              "publisher image binding changed")
    for label in labels:
        out = root() / ("wip-" + label) / "build"
        row = doc["slots"][label]
        verified = w.verify(out, FROZEN, row["build"]["manifest_sha256"])
        p.require(verified == row["build"], "WIP build changed")
        check_slot(out / "slot", label, row["slot_manifest"])
    distinct_artifacts(doc["slots"])
    if len(labels) == 2:
        def journal(label):
            matches = list((root() / f"wip-{label}/build/slot/lib").glob("imboy_journal-*/ebin"))
            p.require(len(matches) == 1, "expected one Journal per slot")
            return matches[0]
        w.check_beams(journal("blue"), journal("green"))
    return doc


def main():
    os.umask(0o077)
    labels = admission()
    repo = Path(__file__).resolve().parents[3]
    p.require(w.git(repo, "rev-parse", "HEAD") == os.environ["GITHUB_SHA"]
              and w.git(repo, "show", "-s", "--format=%P", "HEAD") == PUBLIC_PARENT
              and not w.git(repo, "status", "--porcelain", "--untracked-files=normal"),
              "wrong or dirty controller checkout")
    source_check(repo, root() / "candidate.tar", labels)
    image = p.regular(root() / "publisher-image-id").read_text().strip()
    p.require(image.startswith("sha256:") and p.HEX64.fullmatch(image[7:]), "unbound publisher")
    slots = {}
    for label in labels:
        out = build_slot(repo, label, image)
        build = w.verify(out, FROZEN, p.digest(out / "backend/BUILD_FILES.sha256"))
        slots[label] = {"build": build, "slot_manifest": deploy_copy(out, label)}
    distinct_artifacts(slots)
    p.write_json(receipt_path(), {"context": context(), "slots": slots, "image": image})
    os.environ["PG30_PAIR_SHA256"] = p.digest(receipt_path())
    verify_pair()
    with Path(os.environ["GITHUB_ENV"]).open("a") as stream:
        stream.write("PG30_PAIR_SHA256=" + os.environ["PG30_PAIR_SHA256"] + "\n")


def clean_schema(sql, head):
    p.require(head in (397, 398), "unrecognized migration head")
    state = sql("SELECT version || '|' || dirty FROM public.schema_migrations")
    p.require(state in (f"{head}|false\n", f"{head}|f\n"), f"fixture migration not clean {head}")
    if head == 398:
        for name in ("scope", "owner", "decision"):
            table = "msg_journal_projector_" + name
            p.require(sql(f"SELECT to_regclass('public.{table}') IS NOT NULL") == "t\n",
                      "migration 398 table absent")


def binding(pair):
    migration = pair["slots"]["blue"]["build"]["migration_pair"]
    sides = {side: migration[f"imboy/priv/migrations/{w.MIGRATION}.{side}.sql"]
             for side in ("up", "down")}
    p.require(len(migration) == 2 and all(p.HEX64.fullmatch(v) for v in sides.values()),
              "invalid migration pair")
    return {"wip_sha256": FROZEN, "pair_sha256": os.environ["PG30_PAIR_SHA256"],
            "slot_manifests": {k: v["slot_manifest"] for k, v in pair["slots"].items()},
            "migration_pair": sides,
            "backend_base": w.BASES["imboy"], "journal_base": w.BASES["journal"]}


def check_migration(mig, pair):
    p.require(mig.get("fixture_base_sha") == p.BACKEND and mig.get("migration_head") == 398 and mig.get("dirty") is False
              and mig.get("wip398") == binding(pair)
              and mig.get("stage") == "MIGRATED_AND_SEEDED_FIXTURE_ONLY"
              and mig.get("runtime_role_non_superuser") is True
              and mig.get("runtime_sql_matches") is True and mig.get("runtime_c2g_fence_acl_verified") is True,
              "migration does not belong to this WIP pair")


def check_verdict(doc, native, pair):
    expected = binding(pair)
    if doc.get("verdict") == "PASS" or doc.get("cutover_completed"):
        data = doc.get("bindings", {})
        p.require(data.get("migration_head") == 398 and data.get("pair_sha256") == expected["pair_sha256"]
                  and all(data.get(k) == doc.get(k) for k in ("pg_system_identifier", "pg_container_id")),
                  "cutover bindings disagree with fixture or pair")
    loaded = doc.get("loaded_wip_beams", {})
    p.require(set(loaded) == {"blue", "green"} and native.get("loaded_wip_beams") == loaded,
              "missing running slot attestations")
    for slot, hashes in loaded.items():
        p.require(set(hashes) == {"imboy_app", "imboy_sup", "msg_journal_projector"},
                  "missing WIP module")
        for mod, value in hashes.items():
            candidates = list((root() / f"wip-{slot}/build/slot/lib").glob(f"imboy-*/ebin/{mod}.beam"))
            p.require(len(candidates) == 1 and p.digest(candidates[0]) == value,
                      "running module differs from slot")
    p.require(set(pair["slots"]) == {"blue", "green"} and doc.get("wip398") == expected
              and native.get("wip398") == expected and doc.get("pg_system_identifier")
              and doc.get("pg_system_identifier") == native.get("pg_system_identifier")
              and doc.get("pg_container_id") and doc.get("pg_container_id") == native.get("pg_container_id"),
              "wrong double-slot evidence")


if __name__ == "__main__":
    main()
