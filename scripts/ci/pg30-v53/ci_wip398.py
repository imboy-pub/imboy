"""Same-job WIP398 build, fixture and runtime bindings. No deployment privileges."""
import gzip
import hashlib
import tempfile
import sys
import tarfile
import json
import os
from pathlib import Path
import shutil
import subprocess

import prepare_v53 as p
import migration_expectation
import wip398 as w

FROZEN = os.environ.get("PG30_WIP398_SHA256", "")
CONTENT = "edc4d114ccc66a812b74751035d5bed671b0f4220212bb5cbb4245faec5072e7"
PUBLIC_PARENT = "bd83f6723508ceb6e8ca1a8c814f258e069c436a"
PRE_REBASE = "9788374e9de7d92de9d477f6a5407162a1e21e79"
BASE_TREE = "3a97843375f77f74d21c03df23df831d12b7924c"
LEGACY_PACK = "ea1ec7c79c96043883a9fc27b4cbbbc1c7d325c979c2cd42ed867771c021ad9d"
PRIVATE_REPO = "imboy-pub/pg30-ci"
PUBLIC_REPO = "imboy-pub/imboy"
PRIVATE_ID = 1513367854
REVIEW_REF = "refs/heads/ci/pg30-411-v63-dualslot"
PAIR_REF = "refs/heads/ci/pg30-wip398-dualslot-r5"
REFS = {"refs/heads/ci/pg30-wip398-native-r2": ("blue",),
        PAIR_REF: ("blue", "green")}
# These are the real naming bases, never a Git identity for uncommitted bytes.
PINS = {"blue": (p.BACKEND, p.TREE),
        "green": ("6ea04775699d5cf07d79f57e8a3fdb0f2f10b2d2", "fa8db3253e4408ecb756f8e3ce7d78c33af19b07")}


ARCHIVES = {"blue": w.BLUE_SHA256,
            "green": w.GREEN_SHA256}
JOURNAL_DIGEST = "6c2d0bde7c539d30bac3833592e380cbc3bfd7009cf00999c4cc595c9121527a"
SQL_DIGEST = "09242ab53054acc1a654bae0501d21d12abfb760d13d2a30b6032172b94e7a0e"
SQL398 = {
    f"imboy/priv/migrations/{w.MIGRATION}.up.sql": "c563ef8cceff25ae617bae086b6bddddd61e366e0bdb34ef34a4dec08d05f018",
    f"imboy/priv/migrations/{w.MIGRATION}.down.sql": "bede1bc14ff648087f4a148a2feb4b844222e094377bff79be1d930f1cf1412d",
}
SOURCE_TREES = {"blue": "1aa977a01783283fb27597c0077474a0361fd24a", "green": "e00994e084eaffe0de6773eb4bf9e8840df1348e"}


def formal_pair():
    from formal_v53 import FORMAL_REF
    return os.getenv("GITHUB_REF") in (FORMAL_REF, REVIEW_REF) and os.getenv("PG30_FORMAL_PAIR") == "411-v63"


def migration_head():
    return 411 if formal_pair() else 398


def public_legacy_formal():
    """The public repository's formal branch runs the legacy 413 lane, not the 411 pair."""
    from formal_v53 import FORMAL_REF
    return (os.getenv("GITHUB_REF") == FORMAL_REF
            and os.getenv("GITHUB_REPOSITORY") == PUBLIC_REPO
            and os.getenv("PG30_FORMAL_PAIR") in (None, ""))


def check_formal_selection():
    from formal_v53 import FORMAL_REF
    selected = os.getenv("GITHUB_REF") in (FORMAL_REF, REVIEW_REF)
    marker = os.getenv("PG30_FORMAL_PAIR")
    p.require(formal_pair() if selected else marker in (None, ""),
              "formal branch and 411-v63 pair marker must agree")
    if selected:
        pro_manifest_pin()
        # Current legacy archives must not enter the formal lane.
        pair_identity()


def paired():
    return os.environ.get("GITHUB_REF") == PAIR_REF or formal_pair()


def archives():
    if formal_pair():
        return {label: row[0] for label, row in w.formal_slots().items()}
    return ARCHIVES


def source_sha(label):
    return archives()[label] if paired() else FROZEN


def source_archive(label):
    return root() / (f"candidate-{label}.tar" if paired() else "candidate.tar")


def sources():
    return {label: {"sha256": digest, "bases": w.bases_for(digest),
                    "backend_tree": w.formal_slots()[label][2] if formal_pair() else SOURCE_TREES[label]}
            for label, digest in archives().items()}


def shared_inputs(files):
    return {key: value for key, value in files.items()
            if key.startswith(("journal/", "imboy/priv/", "imboy/include/", "imboy/config/"))
            or key in ("imboy/Makefile", "imboy/erlang.mk", "imboy/relx.config", "imboy/VERSION",
                       "imboy/scripts/ops/migration/drill_migrate.escript")}


def shared_pins():
    if formal_pair():
        return w.FORMAL_JOURNAL_DIGEST, w.FORMAL_SQL411_DIGEST, w.FORMAL_SQL411
    return JOURNAL_DIGEST, SQL_DIGEST, SQL398


def journal_base():
    return w.FORMAL_JOURNAL if formal_pair() else w.PAIR_BASES["journal"]


def check_shared_files(files):
    if formal_pair():
        return w.check_formal_corpus(files)
    w.check_corpus(files, *shared_pins())


def check_formal_journal_tree(repo):
    if formal_pair():
        p.require(w.git(repo, "rev-parse", "--verify", w.FORMAL_JOURNAL + "^{tree}")
                  == w.FORMAL_JOURNAL_TREE, "formal Journal source tree mismatch")


def check_archives(repo):
    check_formal_journal_tree(repo)
    inputs = {}
    for label, digest in archives().items():
        archive = p.regular(source_archive(label))
        files = w.archive_inputs(archive, digest)
        p.require(w.bases_for(digest)["journal"] == journal_base(), "wrong Journal archive base")
        base = w.bases_for(digest)["imboy"]
        p.require(w.git(repo, "rev-parse", base + "^{tree}") == sources()[label]["backend_tree"],
                  "source tree mismatch")
        for path in ("deploy/native-shell/tools/build-backend.sh", "deploy/native-shell/tools/lib-payload.sh",
                     "scripts/ci/pg30-v53/prepare_v53.py", "scripts/ci/pg30-v53/pg_readiness.py"):
            p.require(p.digest(repo / path) == files["imboy/" + path], "frozen build tool mismatch")
        if formal_pair():
            p.require(files.get("imboy/config/product-feature-manifest.json") == pro_manifest_pin(),
                      "frozen Pro feature manifest mismatch")
        check_shared_files(files)
        inputs[label] = shared_inputs(files)
        w.check_sql([Path(key).name for key in files
                     if key.startswith("imboy/priv/migrations/") and key.endswith(".sql")],
                    migration=w.MIGRATION411 if formal_pair() else w.MIGRATION)
    p.require(inputs["blue"] == inputs["green"], "Journal, migration or runtime inputs differ")
    return inputs["blue"]


def active():
    return os.getenv("GITHUB_REF") in REFS or formal_pair()


def root():
    return Path(os.environ["PG30_ROOT"]).resolve(strict=True)


def admission():
    check_formal_selection()
    p.native_actions()
    env = os.environ
    review = env.get("GITHUB_REF") == REVIEW_REF
    expected_repo = PRIVATE_REPO if review else "imboy-pub/imboy"
    p.require(active() and env["GITHUB_REPOSITORY"] == expected_repo
              and env["GITHUB_EVENT_NAME"] == "push" and env["GITHUB_RUN_ATTEMPT"] == "1",
              "expected dedicated first push")
    event = json.loads(Path(env["GITHUB_EVENT_PATH"]).read_text())
    if review:
        repo = event.get("repository", {})
        p.require(env.get("GITHUB_REPOSITORY_ID") == str(PRIVATE_ID) and repo.get("id") == PRIVATE_ID
                  and repo.get("private") is True and repo.get("full_name") == PRIVATE_REPO,
                  "expected private controller identity")
    p.require(event.get("created") is True and event.get("forced") is False
              and event.get("deleted") is False and event["after"] == env["GITHUB_SHA"]
              and event["ref"] == env["GITHUB_REF"], "wrong push identity")
    return REFS[PAIR_REF if formal_pair() else env["GITHUB_REF"]]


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


def source_check(repo, slots):
    if paired():
        p.require(tuple(slots) == ("blue", "green"), "incomplete slot pair")
        check_archives(repo)
    else:
        single_source_check(repo, source_archive("blue"))
    check_history(repo, slots)


def single_source_check(repo, archive):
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


def check_history(repo, slots):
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


def pro_manifest_pin():
    pin = os.environ.get("PG30_PRO_MANIFEST_SHA256", "")
    p.require(p.HEX64.fullmatch(pin), "independently reviewed Pro feature manifest required")
    return pin


def build_slot(repo, label, image):
    # Identical in-container paths prevent source path drift in Journal debug info.
    r = root()
    recipe = pro_manifest_pin() if formal_pair() else None
    dest = r / ("wip-" + label)
    pg = "/opt/imboy/runtime"
    cid = r / f"build-{label}.cid"
    p.require(not cid.exists() and not cid.is_symlink(), "stale build invocation")
    dest.mkdir(mode=0o700)
    args = ["docker", "run", "--cidfile", str(cid), "--rm", "--pull=never", "--platform", "linux/amd64",
            "--user", f"{os.getuid()}:{os.getgid()}"]
    for src, target in [(repo, "/controller"), (source_archive(label), "/candidate.tar"),
                        (r / "otp", r / "otp"), (pg, pg)]:
        args += ["--mount", f"type=bind,src={src},dst={target},readonly"]
    args += ["--mount", f"type=bind,src={dest},dst=/job", "-e", "HOME=/job",
             "-e", f"PATH={r}/otp/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin",
             "-e", f"LD_LIBRARY_PATH={pg}/postgresql/lib", image, "bash",
             "/controller/deploy/native-shell/tools/build-backend.sh",
             "--wip-tar", "/candidate.tar", "--wip-sha256", source_sha(label), "--out", "/job/build", "--jobs", "3"]
    if recipe:
        args += ["--pro-manifest-sha256", recipe]
    subprocess.run(args, check=True)
    return dest / "build"


def slot_manifest(release, label):
    """Keep original BUILD_FILES immutable and bind the separate deployment identity."""
    return {"base_sha": PINS[label][0], "base_tree": PINS[label][1],
            "source_sha256": source_sha(label), "slot": label,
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


def pair_identity():
    journal, sql, _ = shared_pins()
    inputs = sources()
    p.require(all(src["bases"]["journal"] == journal_base() for src in inputs.values()),
              "wrong Journal source identity")
    identity = {"sources": inputs, "journal_files_sha256": journal,
                "migration_files_sha256": sql, "controller_tree": os.environ["PG30_CONTROLLER_TREE"]}
    if formal_pair():
        identity["journal_tree"] = w.FORMAL_JOURNAL_TREE
        identity["migration_head_expected"] = migration_head()
    return identity


def context():
    identity = pair_identity() if paired() else {"wip_sha256": FROZEN}
    return {**identity, "run_id": os.environ["GITHUB_RUN_ID"], "run_attempt": os.environ["GITHUB_RUN_ATTEMPT"],
            "controller_sha": os.environ["GITHUB_SHA"], "ref": os.environ["GITHUB_REF"],
            "migration_head_expected": migration_head()}


def receipt_path():
    return root() / "evidence/wip398-binding.json"


def origin_path(label):
    return receipt_path().with_name(f"wip398-origin-{label}.json")


def build_origin(repo, image, label, row):
    # The Docker client writes this outside the writable job mount. Never add
    # invocation identity to the release or use it to satisfy raw distinctness.
    cid = p.regular(root() / f"build-{label}.cid").read_text().strip()
    p.require(p.HEX64.fullmatch(cid), "invalid build invocation")
    out = root() / f"wip-{label}" / "build"
    p.require(p.digest(p.regular(out / "input.tar")) == source_sha(label), "build origin mismatch")
    backend = out / "backend"
    raw = p.regular(backend / "BUILD_FILES.sha256")
    p.require(p.digest(raw) == row["build"]["manifest_sha256"], "raw manifest mismatch")
    payload = sorted(line for line in raw.read_text().splitlines()
                     if not line[68:].startswith("delivery-build/"))
    p.require(payload, "empty release payload")
    return {"context": context(), "image": image, "slot": label,
            "source_bases": w.bases_for(source_sha(label)), "platform": "linux/amd64",
            "builder_sha256": p.digest(repo / "deploy/native-shell/tools/build-backend.sh"),
            "invocation_sha256": hashlib.sha256(cid.encode()).hexdigest(),
            "dependencies_sha256": p.digest(p.regular(backend / "delivery-build/dependency-commits.tsv")),
            "payload_sha256": hashlib.sha256(json.dumps(payload).encode()).hexdigest(),
            "raw_manifest": row["build"]["manifest_sha256"],
            "slot_manifest": row["slot_manifest"]}


def verify_origins(repo, image, slots):
    origins = []
    for label, row in slots.items():
        path = p.regular(origin_path(label))
        origin = build_origin(repo, image, label, row)
        p.require(p.digest(path) == row["origin_sha256"] and json.loads(path.read_text()) == origin,
                  "build origin mismatch")
        origins.append(origin)
    p.require(len({o["invocation_sha256"] for o in origins}) == len(slots),
              "duplicate build invocation")
    distinct_artifacts(slots)
    p.require(len({o["payload_sha256"] for o in origins}) == len(slots),
              "identical release payloads")


def distinct_artifacts(slots):
    p.require(len({r["build"]["manifest_sha256"] for r in slots.values()}) == len(slots),
              "identical raw builds cannot be distinguished by slot labels")
    p.require(len({r["slot_manifest"] for r in slots.values()}) == len(slots),
              "duplicate slot manifests")


def check_backend_pair(libraries):
    for module in ("message_ds", "msg_journal_device_ack", "msg_journal_transport_client", "msg_journal_projector",
                   "msg_journal_decision_relay", "msg_journal_grant_coordinator",
                   "msg_journal_owned_lane", "msg_journal_route_dispatch", "msg_journal_transport_ops",
                   "msg_journal_projection_remote"):
        hashes = set()
        for label in ARCHIVES:
            paths = list(libraries[label].glob(f"imboy-*/ebin/{module}.beam"))
            p.require(len(paths) == 1, "missing or ambiguous business module")
            hashes.add(p.digest(p.regular(paths[0])))
        distinct = module in ("message_ds", "msg_journal_device_ack", "msg_journal_transport_client")
        p.require(len(hashes) == (2 if distinct else 1), "backend compatibility mismatch")


def check_controller(repo):
    p.require(w.git(repo, "rev-parse", "HEAD") == os.environ["GITHUB_SHA"]
              and w.git(repo, "show", "-s", "--format=%P", "HEAD") == PUBLIC_PARENT
              and not w.git(repo, "status", "--porcelain", "--untracked-files=normal"),
              "wrong or dirty controller checkout")
    if paired():
        p.require(w.git(repo, "rev-parse", "HEAD^{tree}") == os.environ["PG30_CONTROLLER_TREE"],
                  "controller tree mismatch")


def verify_slot_build(out, label, manifest_sha):
    # The reviewed lane selects the required profile, never the supplied RTC manifest.
    profile = "pro" if formal_pair() else "phase1_delivery"
    build = w.verify(out, source_sha(label), manifest_sha, profile=profile)
    if profile == "pro":
        build["product_contract"] = w.pro_contract(out, pro_manifest_pin(), root() / "otp/bin/erl")
    return build


def verify_pair():
    labels = admission()
    if paired():
        repo = Path(__file__).resolve().parents[3]
        check_controller(repo)
        source_check(repo, labels)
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
        verified = verify_slot_build(out, label, row["build"]["manifest_sha256"])
        p.require(verified == row["build"], "WIP build changed")
        check_slot(out / "slot", label, row["slot_manifest"])
    verify_origins(Path(__file__).resolve().parents[3], doc["image"], doc["slots"])
    if len(labels) == 2:
        check_pair_builds(doc["slots"])
        def journal(label):
            matches = list((root() / f"wip-{label}/build/slot/lib").glob("imboy_journal-*/ebin"))
            p.require(len(matches) == 1, "expected one Journal per slot")
            return matches[0]
        p.require(w.check_beams(journal("blue"), journal("green")) == 28, "wrong Journal module count")
        check_backend_pair({k: root() / f"wip-{k}/build/slot/lib" for k in labels})
    return doc


def _review_archive(release, manifest_sha, target):
    """Publish exact slot files once. Reuse an existing archive only after full verification."""
    from formal_v53 import _check_archive

    def verify(path):
        st = p.regular(path).stat()
        p.require(st.st_uid == os.getuid() and not st.st_mode & 0o077, "review archive must be private")
        digest = p.digest(path)
        _check_archive(path, digest, release, manifest_sha)
        return digest

    if target.exists():
        return verify(target)
    manifest = p.regular(release / "BUILD_FILES.sha256")
    p.require(p.digest(manifest) == manifest_sha, "review manifest changed")
    names = [manifest.name] + [line[68:] for line in manifest.read_text().splitlines()]
    with tempfile.TemporaryDirectory(dir=target.parent) as tmp:
        path = Path(tmp) / "slot.tar.gz"
        with path.open("xb") as raw, gzip.GzipFile(filename="", fileobj=raw, mode="wb", mtime=0) as gz:
            os.fchmod(raw.fileno(), 0o600)
            with tarfile.open(fileobj=gz, mode="w|") as archive:
                for name in sorted(names):
                    p.require(name and not Path(name).is_absolute() and ".." not in Path(name).parts,
                              "invalid review path")
                    source = release / name
                    p.require(source.resolve(strict=True).is_relative_to(release.resolve())
                              and source.is_file() and not source.is_symlink(), "invalid review source")
                    info = archive.gettarinfo(str(source), arcname=name)
                    p.require(info.isfile(), "unexpected review member")
                    info.uid = info.gid = info.mtime = 0
                    info.uname = info.gname = ""
                    with source.open("rb") as stream:
                        archive.addfile(info, stream)
        digest = verify(path)
        os.link(path, target)
    return digest


def check_review_receipts(evidence, pair, pins):
    from formal_v53 import _pair_receipts
    import dualslot_x64 as dual

    doc = json.loads(p.regular(evidence / "dualslot-proof.json").read_text())
    native = json.loads(p.regular(evidence / "dualslot-native-evidence.json").read_text())
    owned = Path(os.environ["PG30_OWNED_DIR"])
    pg = json.loads(p.regular(owned / "pg-prep-receipt.json").read_text())
    check_verdict(doc, native, pair)
    _pair_receipts(doc, native, pg, pins, dual)


def prepare_formal_review(controller, evidence):
    """Return private inputs for independent T6 review. This grants no execution approval."""
    p.require(formal_pair(), "formal pair required for review")
    pair = verify_pair()
    pins = binding(pair)
    check_review_receipts(evidence, pair, pins)
    blue = pins["sources"]["blue"]
    release = root() / "wip-blue/build/slot"
    target = root() / "formal-blue.private.tar.gz"
    digest = _review_archive(release, pins["slot_manifests"]["blue"], target)
    beams = p.archive_evidence(target, digest, controller.CANDIDATE_BEAMS, backend_head=blue["bases"]["imboy"])
    candidate = dict(profile="pro", migration_head_expected=migration_head(), journal_machine_version=63,
                     wip398=pins, backend_head=blue["bases"]["imboy"], backend_tree=blue["backend_tree"],
                     journal_head=pins["journal_base"], controller_sha=os.environ["GITHUB_SHA"],
                     slot_descriptor=json.loads(p.regular(release / "delivery-build/slot.json").read_text()),
                     archive_sha256=digest, archive_beam_sha256=beams)
    controller.rtc_pair_identity(candidate)
    return target, candidate


def owner_gate():
    from types import SimpleNamespace
    import migrate_v53

    p.require(paired(), "owner rehearsal requires both slots")
    pair = verify_pair()
    repo = p.git_candidate(Path(os.environ["GITHUB_WORKSPACE"]) / "backend-frozen")
    owned, receipt = migrate_v53.owned_fixture(
        SimpleNamespace(owned=Path(os.environ["PG30_OWNED_DIR"])), p.admission(repo))
    migration = json.loads(p.regular(owned / "migration-receipt.json").read_text())
    check_migration(migration, pair)
    p.require(all(migration[k] == receipt[k] for k in ("container_id", "system_identifier")),
              "unrelated fixture receipt")
    blue = root() / "wip-blue/build"
    source = blue / "work/imboy"
    script = source / "test/acceptance/delivery/pg30v52/owner_remote.sh"
    files = w.archive_inputs(source_archive("blue"), source_sha("blue"))
    for path in (script, script.with_suffix(".erl"), script.with_name("pg30_slot_authority.erl")):
        p.require(p.digest(p.regular(path)) == files["imboy/" + str(path.relative_to(source))],
                  "owner fixture drift")
    args = ["bash", script, source / "deps/imboy_journal", blue / "slot/lib",
            root() / "wip-green/build/slot/lib", receipt["image_id"]]
    if formal_pair():
        args.append("--signed-deadline")
    result = subprocess.run(args, check=True, stdout=subprocess.PIPE, text=True, timeout=300)
    p.require(result.stdout.splitlines()[-1:] == ["REMOTE_SIGNED_HANDOFF_OK"]
              and verify_pair() == pair, "incomplete owner gate")
    if formal_pair():
        require_expiry_refusal(args)
        p.require(verify_pair() == pair, "pair changed during delayed checkpoint control")
    path = root() / "evidence/owner-handoff.json"
    p.write_json(path, owner_evidence(receipt["image_id"]))
    with Path(os.environ["GITHUB_ENV"]).open("a") as stream:
        stream.write("PG30_HANDOFF_SHA256=" + p.digest(path) + "\n")


def require_expiry_refusal(args):
    result = subprocess.run([*args, "--lease-apply"], check=False, stdout=subprocess.PIPE,
                            text=True, timeout=300)
    stages = result.stdout.splitlines()
    p.require("lease_stage=expired_checkpoint_advanced" not in stages, "expired checkpoint advanced")
    p.require(result.returncode == 0 and stages[-2:] == ["lease_stage=relay_refused_expired",
              "lease_stage=journal_refused_expired"], "incomplete delayed checkpoint control")


def owner_evidence(image):
    expiry = {"delayed_checkpoint_refused": True} if formal_pair() else {}
    return {**expiry, "pair_sha256": os.environ["PG30_PAIR_SHA256"], "fixture_image": image,
            "journal_base": journal_base(), "effective_machine_version": 63,
            "migration_files_sha256": shared_pins()[1], "same_epoch_renewal": "PASS",
            "isolated_business_outbox_handoff": "PASS", "ownership_contract": "NOT_ATTESTED"}


def check_owner_evidence(image):
    path = p.regular(root() / "evidence/owner-handoff.json")
    expected = os.environ.get("PG30_HANDOFF_SHA256")
    p.require(paired() and p.digest(path) == expected and json.loads(path.read_text()) == owner_evidence(image),
              "owner proof does not match this pair and fixture image")
    return expected


def review_pins():
    p.require(os.getenv("GITHUB_REF") == REVIEW_REF and formal_pair(), "expected no-outage review branch")
    check_formal_selection()
    p.require(p.HEX64.fullmatch(w.FORMAL_PACK_SHA256) and w.FORMAL_PACK_SHA256 != LEGACY_PACK, "reviewed 411 history pack required")
    return {"PG30_411_PACK": w.FORMAL_PACK_SHA256, "PG30_411_BLUE": source_sha("blue"),
            "PG30_411_GREEN": source_sha("green"), "PG30_411_JOURNAL": journal_base()}


def main():
    os.umask(0o077)
    labels = admission()
    repo = Path(__file__).resolve().parents[3]
    check_controller(repo)
    if sys.argv[1:] == ["--review-pins"]:
        for name, value in review_pins().items():
            print(f"{name}={value}")
        return
    source_check(repo, labels)
    if sys.argv[1:] == ["--prepare-formal-review"]:
        sys.path.insert(0, str(repo / "test/acceptance/delivery/pg30v52"))
        import pg30v52_controller as controller
        _, candidate = prepare_formal_review(controller, Path(os.environ["PG30_EVIDENCE"]))
        p.write_json(root() / "formal-review-pending.private.json", candidate)
        return
    if sys.argv[1:] == ["--owner-gate"]:
        return owner_gate()
    if sys.argv[1:] == ["--check-pair"]:
        p.require(paired(), "pair preflight requires dedicated branch")
        return
    p.require(not sys.argv[1:], "unexpected controller arguments")
    image = p.regular(root() / "publisher-image-id").read_text().strip()
    p.require(image.startswith("sha256:") and p.HEX64.fullmatch(image[7:]), "unbound publisher")
    slots = {}
    for label in labels:
        out = build_slot(repo, label, image)
        build = verify_slot_build(out, label, p.digest(out / "backend/BUILD_FILES.sha256"))
        slots[label] = {"build": build, "slot_manifest": deploy_copy(out, label)}
        check_slot(out / "slot", label, slots[label]["slot_manifest"])
        path = origin_path(label)
        p.write_json(path, build_origin(repo, image, label, slots[label]))
        slots[label]["origin_sha256"] = p.digest(path)
    verify_origins(repo, image, slots)
    if paired():
        check_pair_builds(slots)
    p.write_json(receipt_path(), {"context": context(), "slots": slots, "image": image})
    os.environ["PG30_PAIR_SHA256"] = p.digest(receipt_path())
    verify_pair()
    with Path(os.environ["GITHUB_ENV"]).open("a") as stream:
        stream.write("PG30_PAIR_SHA256=" + os.environ["PG30_PAIR_SHA256"] + "\n")


def clean_schema(sql, head):
    p.require(head in (397, 398, 411, migration_expectation.LEGACY_HEAD, migration_expectation.UNIFIED_HEAD),
              "unrecognized migration head")
    state = sql("SELECT version || '|' || dirty FROM public.schema_migrations")
    p.require(state in (f"{head}|false\n", f"{head}|f\n"), f"fixture migration not clean {head}")
    if head in (398, 411, migration_expectation.LEGACY_HEAD, migration_expectation.UNIFIED_HEAD):
        for name in ("scope", "owner", "decision"):
            table = "msg_journal_projector_" + name
            p.require(sql(f"SELECT to_regclass('public.{table}') IS NOT NULL") == "t\n",
                      "projector ownership migration table absent")
    if head in (migration_expectation.LEGACY_HEAD, migration_expectation.UNIFIED_HEAD):
        for table in ("msg_journal_witness_root", "msg_journal_projection_witness"):
            p.require(sql(f"SELECT to_regclass('public.{table}') IS NOT NULL") == "t\n",
                      "projection witness migration table absent")


def check_pair_builds(slots):
    p.require(set(slots) == set(ARCHIVES), "incomplete slot pair")
    for label, digest in archives().items():
        build = slots[label]["build"]
        p.require(build.get("wip_sha256") == digest and build.get("bases") == w.bases_for(digest)
                  and build.get("migration_head_expected") == migration_head() and build.get("sql_files") == (770 if formal_pair() else 768),
                  "wrong slot source or migration count")
        p.require(build["bases"]["journal"] == journal_base(), "wrong Journal build base")
        p.require(build.get("migration_pair") == shared_pins()[2],
                  "slot migration mismatch")


def binding(pair):
    if paired():
        check_pair_builds(pair["slots"])
    migration = pair["slots"]["blue"]["build"]["migration_pair"]
    migration_name = w.MIGRATION411 if formal_pair() else w.MIGRATION
    sides = {side: migration[f"imboy/priv/migrations/{migration_name}.{side}.sql"]
             for side in ("up", "down")}
    p.require(len(migration) == 2 and all(p.HEX64.fullmatch(v) for v in sides.values()),
              "invalid migration pair")
    identity = {"wip_sha256": FROZEN, "backend_base": w.BASES["imboy"]}
    if paired():
        identity = pair_identity()
        if formal_pair():
            blue, green = (pair["slots"][label]["build"]["product_contract"] for label in ("blue", "green"))
            p.require(blue == green and blue["manifest_sha256"] == pro_manifest_pin(), "different Pro contracts")
            identity["product_contract"] = blue
    return {**identity, "pair_sha256": os.environ["PG30_PAIR_SHA256"],
            "slot_manifests": {k: v["slot_manifest"] for k, v in pair["slots"].items()},
            "migration_pair": sides,
            "journal_base": journal_base() if paired() else w.BASES["journal"]}


def check_migration(mig, pair):
    p.require(mig.get("fixture_base_sha") == p.BACKEND and mig.get("migration_head") == migration_head() and mig.get("dirty") is False
              and mig.get("wip398") == binding(pair)
              and mig.get("stage") == "MIGRATED_AND_SEEDED_FIXTURE_ONLY"
              and mig.get("runtime_role_non_superuser") is True
              and mig.get("runtime_sql_matches") is True and mig.get("runtime_c2g_fence_acl_verified") is True,
              "migration does not belong to this WIP pair")


def runtime_modules():
    base = ("imboy_app", "imboy_sup", "msg_journal_projector", "msg_journal_transport_client")
    return base + ("imboy_feature",) if formal_pair() else base


def check_verdict(doc, native, pair):
    expected = binding(pair)
    if doc.get("verdict") == "PASS" or doc.get("cutover_completed"):
        data = doc.get("bindings", {})
        p.require(data.get("migration_head") == migration_head() and data.get("pair_sha256") == expected["pair_sha256"]
                  and all(data.get(k) == doc.get(k) for k in ("pg_system_identifier", "pg_container_id")),
                  "cutover bindings disagree with fixture or pair")
    loaded = doc.get("loaded_wip_beams", {})
    p.require(set(loaded) == {"blue", "green"} and native.get("loaded_wip_beams") == loaded,
              "missing running slot attestations")
    if paired():
        key = "msg_journal_transport_client"
        p.require(loaded["blue"].get(key) != loaded["green"].get(key), "duplicate running client")
    for slot, hashes in loaded.items():
        p.require(set(hashes) == set(runtime_modules()),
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
