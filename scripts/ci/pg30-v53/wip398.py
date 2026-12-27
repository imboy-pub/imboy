#!/usr/bin/env python3
"""Freeze reviewed PG30 worktrees or verify a native build on its trusted runner."""

import argparse
import hashlib
import io
import importlib.util
import json
import os
import re
import subprocess
import tarfile
import tempfile
from pathlib import Path

import prepare_v53 as prep
from prepare_v53 import digest, require

BASES = {"imboy": "3435b00e95e6ecad5f5b9b5e06c694ddc7f11f76",
         "journal": "2da48f114220e55537737cacca58da4db885d281"}
MIGRATION = "00000398_msg_journal_projector_owner"
MIGRATION411 = "00000411_msg_journal_projector_owner"


# Shared source pins for the signed-deadline lane. Archive pins remain separate.
FORMAL_JOURNAL = "afac0b2fba1ddd8c62d1252782708f0b56547b7b"
FORMAL_JOURNAL_TREE = "f598bf86765c1fea19ec1a91f957d826dd451673"
FORMAL_JOURNAL_DIGEST = "c5aabf7da19ac9f25f89c43806e8338c179d595dd0c9a4db93f01f0c29253536"
FORMAL_SQL_DIGEST = "ad3e965b14d3673465518d497fe8177d71992e8306a594c79088db4541091487"
FORMAL_SQL398 = {
    f"imboy/priv/migrations/{MIGRATION}.up.sql": "c0e73a44641f633f5e7566df973af408db3430f9292d49f4687b2edbc891b0c6",
    f"imboy/priv/migrations/{MIGRATION}.down.sql": "b653c7167cfb4d3baaf4376f46d95c483f86cded1a9684a89f3e5f2734142dca",
}

FORMAL_RELAY_DIGEST = "8611bd14f1c3cddee454444fd7624ab492b2fea2fb4739aa38cd7173b0392072"
FORMAL_SQL411_DIGEST = "ab6862b6c1543cc539128281c4ef7c0e23c28df83bbc83a2b903ba08b9e1a06e"
FORMAL_SQL411 = {name.replace(MIGRATION, MIGRATION411): digest for name, digest in FORMAL_SQL398.items()}


def check_corpus(files, journal_digest, sql_digest, migration, *, sql_count=768):
    for prefix, count, expected in (("journal/", 112, journal_digest),
                                    ("imboy/priv/migrations/", sql_count, sql_digest)):
        subset = {name: sha for name, sha in files.items() if name.startswith(prefix)}
        actual = hashlib.sha256(json.dumps(subset, sort_keys=True).encode()).hexdigest()
        require(len(subset) == count and actual == expected, f"shared source corpus mismatch: {prefix}")
    require(all(files.get(name) == sha for name, sha in migration.items()), "wrong migration pair")


def check_formal_sources(roots, bases, files):
    require(bases["journal"] == FORMAL_JOURNAL and
            git(roots["journal"], "rev-parse", "HEAD^{tree}") == FORMAL_JOURNAL_TREE,
            "unexpected formal Journal revision")
    check_formal_corpus({k: value for k, (value, mode) in files.items() if mode is not None})


def check_formal_corpus(files):
    check_corpus(files, FORMAL_JOURNAL_DIGEST, FORMAL_SQL411_DIGEST, FORMAL_SQL411, sql_count=770)
    require(files.get("imboy/src/msg_journal_decision_relay.erl") == FORMAL_RELAY_DIGEST,
            "unreviewed transactional receipt relay")


def git(root, *args):
    return subprocess.check_output(["git", "-C", root, *args]).decode().rstrip("\n")


def committed_journal(root, rev):
    """Read the reviewed Git blobs, never experimental files in the working copy."""
    require(rev == FORMAL_JOURNAL and git(root, "rev-parse", rev + "^{tree}") == FORMAL_JOURNAL_TREE,
            "unexpected committed Journal tree")
    entries = []
    for record in git(root, "ls-tree", "-rz", rev).split("\0"):
        if not record:
            continue
        meta, path = record.split("\t", 1)
        mode, kind, oid = meta.split()
        require(kind == "blob" and mode in ("100644", "100755") and
                not any(c in path for c in "\r\n\t\\") and ".." not in Path(path).parts
                and not Path(path).is_absolute(), "invalid Journal tree entry")
        entries.append(("journal/" + path, mode == "100755", oid))
    batch = "".join(oid + "\n" for _, _, oid in entries).encode()
    stream = io.BytesIO(subprocess.check_output(["git", "-C", root, "cat-file", "--batch"], input=batch))
    blobs = {}
    for key, executable, oid in entries:
        actual, kind, length = stream.readline().decode().split()
        require(actual == oid and kind == "blob", "unexpected Journal blob")
        data = stream.read(int(length))
        require(len(data) == int(length) and stream.read(1) == b"\n", "truncated Journal blob")
        blobs[key] = (data, executable)
    require(not stream.read(1) and len(blobs) == len(entries), "ambiguous Journal input")
    return blobs


def integration_blobs(root, head, main, tree):
    """Overlay only unchanged checkout paths from an explicitly reviewed merge preview."""
    require(all(re.fullmatch("[0-9a-f]{40}", v) for v in (head, main, tree))
            and git(root, "rev-parse", "HEAD") == head and git(root, "rev-parse", "main") == main
            and not git(root, "diff", "--cached", "--name-only", head)
            and git(root, "merge-tree", "--write-tree", main, head) == tree,
            "integration preview mismatch")
    diff = git(root, "diff-tree", "--no-commit-id", "-r", "--raw", "--no-abbrev",
               "--no-renames", "-z", head, tree).split("\0")
    blobs = {}
    for meta, path in zip(diff[:-1:2], diff[1::2], strict=True):
        old, new, before, after, status = meta[1:].split()
        require(status in ("A", "M") and new in ("100644", "100755")
                and old in ("000000", "100644", "100755")
                and not any(c in path for c in "\r\n\t\\")
                and not Path(path).is_absolute() and ".." not in Path(path).parts,
                "unsupported integration change")
        src = root / path
        require(src.parent.resolve() == src.parent and not src.is_symlink()
                and (not src.exists() if status == "A" else
                     src.is_file() and bool(src.stat().st_mode & 0o111) == (old == "100755")
                     and src.read_bytes() == subprocess.check_output(["git", "-C", root, "cat-file", "blob", before])),
                "integration overlaps local edits")
        data = subprocess.check_output(["git", "-C", root, "cat-file", "blob", after])
        blobs["imboy/" + path] = (data, new == "100755")
    return blobs


def inputs(roots, approved, bases=BASES, *, formal=False, journal_blobs=None, overlay=None):
    files, extras = {}, set()
    for name, root in roots.items():
        require(git(root, "rev-parse", "--show-toplevel") == str(root)
                and git(root, "rev-parse", "HEAD") == bases[name], f"unexpected {name} base")
        if name == "journal" and journal_blobs is not None:
            require(formal, "committed Journal requires formal freeze")
            files.update({k: (hashlib.sha256(data).hexdigest(), executable)
                          for k, (data, executable) in journal_blobs.items()})
            continue
        for flag in ("--cached", "--others"):
            for rel in git(root, "ls-files", "-z", flag, "--exclude-standard").split("\0"):
                if not rel:
                    continue
                key, src = f"{name}/{rel}", root / rel
                require(not any(c in key for c in "\r\n\\") and src.parent.resolve() == src.parent,
                        "invalid input path")
                if flag == "--others":
                    extras.add(key)
                    require(not src.is_symlink(), "untracked link")
                if src.is_symlink():
                    require(not Path(os.readlink(src)).is_absolute()
                            and src.resolve(strict=True).is_relative_to(root), "external link")
                    files[key] = (os.readlink(src), None)
                else:
                    files[key] = (digest(src), bool(src.stat().st_mode & 0o111))
    if overlay:
        require(formal, "integration requires formal freeze")
        files.update({k: (hashlib.sha256(data).hexdigest(), executable)
                      for k, (data, executable) in overlay.items()})
    require(extras == approved, "untracked paths differ from reviewed list")
    require(not any(k.startswith(("imboy/deps/", "imboy/_rel/", "journal/ebin/"))
                    for k in files), "prebuilt inputs refused")
    require("imboy/config/sys.config" not in files, "local configuration refused")
    sql = {k.split("/")[-1] for k in files if k.startswith("imboy/priv/migrations/") and k.endswith(".sql")}
    if formal:
        check_sql(sql, migration=MIGRATION411)
    else:
        check_sql(sql)
    return files


def check_sql(names, *, migration=MIGRATION):
    latest = {f"{migration}.{side}.sql" for side in ("up", "down")}
    if migration == MIGRATION411:
        expected = latest | {f"00000410_direct_staging_reclaim.{side}.sql" for side in ("up", "down")}
        require(len(names) == 770 and all(re.match(r"^[0-9]{8}_", n) for n in names)
                and {n for n in names if n[:8] > "00000397"} == expected,
                "expected exact 410 and 411 pairs after migration 397")
        return
    require(len(names) > 700 and all(re.match(r"^[0-9]{8}_", n) for n in names)
            and {n for n in names if n[:8] >= "00000398"} == latest,
            "expected exact 398 pair and no newer migration")


def add_bytes(tar, name, data, executable=False):
    entry = tarfile.TarInfo(name)
    entry.size = len(data)
    entry.mode = 0o755 if executable else 0o644
    tar.addfile(entry, io.BytesIO(data))


BLUE_DELTA = "211519db140e8edc3605122fcfb0566a0c248c28813cc802aa5435064a672a6e"


def merge_blue(current, base, historical):
    with tempfile.TemporaryDirectory() as tmp:
        paths = [Path(tmp) / name for name in ("current", "base", "historical")]
        for path, data in zip(paths, (current, base, historical)):
            path.write_bytes(data)
        return subprocess.check_output(["git", "merge-file", "-p", *paths])


def historical_blue(directory, root, files, overlay):
    """Reuse only the reviewed Erlang delta. Never copy old SQL, Journal or build files."""
    path = directory / "candidate-blue.tar"
    blue = archive_inputs(path, BLUE_SHA256)
    green = archive_inputs(directory / "candidate-green.tar", GREEN_SHA256)
    delta = sorted(k for k in blue.keys() | green.keys() if blue.get(k) != green.get(k))
    require(len(delta) == 91, "unexpected historical delta")
    changes, hashes = {}, {}
    with tarfile.open(path, "r:") as archive:
        for key in delta:
            require(re.fullmatch(r"imboy/src/(?:[A-Za-z0-9_]+/)*[A-Za-z0-9_]+[.]erl", key)
                    and key in green and key in files and files[key][1] is False,
                    "unexpected historical source")
            base = prep.regular(root / key.removeprefix("imboy/")).read_bytes()
            require(hashlib.sha256(base).hexdigest() == green[key], "green source drift")
            if key not in blue:
                require(key not in overlay, "deleted blue source changed in integration")
                hashes[key] = "absent"
                continue
            data = archive.extractfile(key).read()
            require(hashlib.sha256(data).hexdigest() == blue[key], "historical blob mismatch")
            if key in overlay:
                data = merge_blue(overlay[key][0], base, data)
            hashes[key] = hashlib.sha256(data).hexdigest()
            changes[key] = (data, False)
    require(hashlib.sha256(json.dumps(hashes, sort_keys=True).encode()).hexdigest() == BLUE_DELTA,
            "unreviewed blue integration result")
    return changes, hashes


def slot_inputs(roots, files, overlay, blue_history):
    files = files.copy()
    pinned_backend = overlay.copy()
    if blue_history:
        changes, hashes = historical_blue(blue_history, roots["imboy"], files, overlay)
        pinned_backend.update(changes)
        for name, value in hashes.items():
            if value == "absent":
                del files[name]
            else:
                files[name] = (value, False)
    return files, pinned_backend


def freeze(roots, approved, output, *, formal=None, journal_from_commit=False, integration=None, blue_history=None):
    bases = BASES
    if formal is not None:
        backend, journal, pin = formal
        bases = {"imboy": backend, "journal": journal}
        require(all(re.fullmatch("[0-9a-f]{40}", sha) for sha in bases.values()),
                "full formal Git commits required")
        require(prep.HEX64.fullmatch(pin), "reviewed Pro manifest digest required")
    require(all(not output.resolve().is_relative_to(root) for root in roots.values()),
            "archive must be outside both repositories")
    require(not journal_from_commit or formal is not None, "committed Journal requires formal freeze")
    blobs = committed_journal(roots["journal"], bases["journal"]) if journal_from_commit else None
    require(not integration or journal_from_commit, "integration requires committed Journal")
    overlay = integration_blobs(roots["imboy"], bases["imboy"], *integration) if integration else {}
    files = inputs(roots, approved, bases, formal=formal is not None, journal_blobs=blobs, overlay=overlay)
    original = files
    require(not blue_history or integration, "blue history requires reviewed integration")
    files, pinned_backend = slot_inputs(roots, original, overlay, blue_history)
    if formal is not None:
        check_formal_sources(roots, bases, files)
        contract = pro_inputs(roots["imboy"], pin)
        for rel in ("config/product-feature-manifest.json", "include/generated/imboy_product_features.hrl",
                    "include/generated/imboy_product_features_erlc.mk", "src/lib/imboy_feature.erl",
                    "src/lib/imboy_plugin_registry.erl", "src/lib/imboy_policy_catalog.erl"):
            require(files.get("imboy/" + rel, (None,))[0] == digest(roots["imboy"] / rel),
                    "missing or changed Pro source input")
    sums = []
    with tarfile.open(output, "x") as tar:
        add_bytes(tar, "BASES", "".join(f"{k} {v}\n" for k, v in bases.items()).encode())
        for name, (value, executable) in sorted(files.items()):
            if executable is None:
                link = tarfile.TarInfo(name)
                link.type, link.linkname = tarfile.SYMTYPE, value
                tar.addfile(link)
                continue
            repo, rel = name.split("/", 1)
            pinned = pinned_backend if repo == "imboy" else blobs
            data = pinned[name][0] if pinned and name in pinned else (roots[repo] / rel).read_bytes()
            require(hashlib.sha256(data).hexdigest() == value, "input changed during freeze")
            add_bytes(tar, name, data, executable)
            sums.append(f"{value}  {name}\n")
        add_bytes(tar, "INPUTS.sha256", "".join(sums).encode())
    if integration:
        require(overlay == integration_blobs(roots["imboy"], bases["imboy"], *integration),
                "integration changed during freeze")
    require(original == inputs(roots, approved, bases, formal=formal is not None, journal_blobs=blobs, overlay=overlay),
            "worktrees changed during freeze")
    result = {"stage": "SOURCE_ONLY", "sha256": digest(output), "files": len(files), "bases": bases}
    if formal is not None:
        result.update(manifest_sha256=pin, contract_hash=contract["manifest_hash"], migration_head_expected=411)
    if blue_history:
        result.update(blue_delta_sha256=BLUE_DELTA)
    if integration:
        result.update(integration_main=integration[0], integration_tree=integration[1])
    return result


PAIR_BASES = {"imboy": "d1190f3f9d86ac9116fadf4797b748fbec500fee",
              "journal": "b6174e0b84ed4ed5f66df698814c2b948d373e58"}
GREEN_SHA256 = "82fe5768d9150f17343c21c07013add796dda8550a181dca2e76593fd0e85f69"
BLUE_SHA256 = "d5ee01bc32bbcd82774bc753c81e42400650e302a0797c2793ef98618e9222b1"
BLUE_BASE = "9788374e9de7d92de9d477f6a5407162a1e21e79"


# Filled in the isolated controller only after independent Pro review and freeze.
# label -> (archive SHA-256, Backend commit, Backend tree). Never infer from a URL.
FORMAL_SLOTS = {}
FORMAL_PACK_SHA256 = ""


def formal_slots():
    require(set(FORMAL_SLOTS) == {"blue", "green"}, "missing reviewed 411 Journal source identity")
    seen = {BLUE_SHA256, GREEN_SHA256}
    for digest, commit, tree in FORMAL_SLOTS.values():
        require(prep.HEX64.fullmatch(digest) and digest not in seen
                and all(re.fullmatch("[0-9a-f]{40}", v) for v in (commit, tree)),
                "invalid or duplicate formal slot identity")
        seen.add(digest)
    return FORMAL_SLOTS


def bases_for(expected):
    if any(row[0] == expected for row in FORMAL_SLOTS.values()):
        commit, = [rev for digest, rev, _ in formal_slots().values() if digest == expected]
        return {"imboy": commit, "journal": FORMAL_JOURNAL}
    if expected == BLUE_SHA256:
        return dict(PAIR_BASES, imboy=BLUE_BASE)
    return dict(PAIR_BASES if expected == GREEN_SHA256 else BASES)


def base_text(expected):
    return "".join(f"{k} {v}\n" for k, v in bases_for(expected).items())


def archive_inputs(path, expected):
    require(prep.HEX64.fullmatch(expected) and digest(path) == expected, "untrusted archive")
    with tarfile.open(path, "r:") as tar:
        require(tar.extractfile("BASES").read().decode() == base_text(expected), "base mismatch")
        rows = tar.extractfile("INPUTS.sha256").read().decode().splitlines()
        regular = {m.name for m in tar if m.isfile()} - {"BASES", "INPUTS.sha256"}
    files = {row[66:]: row[:64] for row in rows}
    require(len(files) == len(rows) and files.keys() == regular, "incomplete source manifest")
    return files


def verify_sql(files, directory, *, migration=MIGRATION):
    prefix = "imboy/priv/migrations/"
    expected = {k.removeprefix(prefix): v for k, v in files.items()
                if k.startswith(prefix) and k.endswith(".sql")}
    check_sql(expected, migration=migration)
    require(expected == {f.name: digest(f) for f in directory.glob("*.sql")},
            "migration corpus mismatch")
    return len(expected)


def check_receipt(receipt, expected, *, profile="phase1_delivery"):
    require(profile in ("phase1_delivery", "pro"), "unknown native build profile")
    fields = {}
    for line in receipt.splitlines():
        key, value = line.split("=", 1)
        require(key not in fields, "duplicate receipt field")
        fields[key] = value
    required = dict(prep.RUNTIME, BUILD_FORMAT="PG30_WIP_411" if profile == "pro" else "PG30_WIP_398", WIP_SHA256=expected,
                    BUILD_TEST_STATUS="NOT_RUN")
    del required["SOURCE_SHA"]
    require(fields.get("PRODUCT_PROFILE") == profile, "native WIP product profile mismatch")
    require("SOURCE_SHA" not in fields and required.items() <= fields.items(),
            "not a matching native WIP receipt")
    version = fields["BACKEND_VERSION"]
    require(re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9._-]*", version), "bad release version")
    return version


def check_beams(compiled, packaged):
    expected = {p.name: digest(p) for p in compiled.glob("*.beam")}
    require(expected and expected == {p.name: digest(p) for p in packaged.glob("*.beam")},
            "packaged BEAM set differs from build")
    return len(expected)


def check_release(release):
    manifest = prep.regular(release / "BUILD_FILES.sha256")
    rows = manifest.read_text().splitlines()
    require(all(re.fullmatch(r"[0-9a-f]{64}  \./[^\r\n]+", line) for line in rows), "bad manifest")
    paths = list(release.rglob("*"))
    require(not any(p.is_symlink() for p in paths), "unexpected release link")
    present = {p.relative_to(release).as_posix() for p in paths if p.is_file() and p != manifest}
    require(len(rows) == len(present) and {r[68:] for r in rows} == present, "release file set changed")
    subprocess.run(["sha256sum", "--quiet", "-c", manifest.name], cwd=release, check=True)
    with prep.regular(release / "erts-17.1.4/bin/beam.smp").open("rb") as stream:
        header = stream.read(20)
    require(header[:6] == b"\x7fELF\x02\x01" and header[18:] == b"\x3e\x00", "expected x64 ERTS")


def check_work(work, files, archive):
    with tarfile.open(archive, "r:") as tar:
        for entry in tar:
            path = work / entry.name
            if entry.issym():
                require(path.is_symlink() and os.readlink(path) == entry.linkname, "link changed")
            elif entry.name in files:
                require(digest(path) == files[entry.name] and
                        bool(path.stat().st_mode & 0o111) == bool(entry.mode & 0o111), "input drift")
    for prefix in ("imboy/src/", "journal/src/", "imboy/include/"):
        current = {p.relative_to(work).as_posix() for p in (work / prefix).rglob("*")
                   if p.suffix in (".erl", ".hrl")}
        require(current == {k for k in files if k.startswith(prefix) and k.endswith((".erl", ".hrl"))},
                "source set changed")


def build(archive, expected, out):
    prep.native_actions()
    files = archive_inputs(archive, expected)
    repo = Path(__file__).resolve().parents[3]
    tools = repo / "deploy/native-shell/tools"
    require(not out.is_relative_to(repo), "output must be outside the controller checkout")
    for script in (Path(__file__).resolve(), Path(prep.__file__).resolve(),
                   Path(__file__).resolve().with_name("pg_readiness.py"),
                   tools / "build-backend.sh", tools / "lib-payload.sh"):
        require(digest(script) == files["imboy/" + script.relative_to(repo).as_posix()],
                "controller differs from frozen input")
    subprocess.run(["bash", tools / "build-backend.sh", "--wip-tar", archive,
                    "--wip-sha256", expected, "--out", out], check=True, stdout=sys.stderr)
    return verify(out, expected, digest(out / "backend/BUILD_FILES.sha256"))


def feature_generator():
    path = Path(__file__).resolve().parents[2] / "checks/features/generate_product_features.py"
    spec = importlib.util.spec_from_file_location("pg30_features", prep.regular(path))
    generator = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(generator)
    return generator


def pro_inputs(source, pin):
    recipe = source / "config/product-feature-manifest.json"
    require(digest(recipe) == pin, "unreviewed Pro recipe")
    generator = feature_generator()
    manifest = generator.read_manifest(recipe)
    generator.require_profile(manifest, "pro")
    contract = generator.validate(manifest, generator.source_catalog(source))
    require("rtc" in contract["compiled_features"], "Pro acceptance requires RTC")
    rendered = generator.render(contract)
    for name in ("imboy_product_features.hrl", "imboy_product_features_erlc.mk"):
        rel = Path("include/generated") / name
        require(prep.regular(source / rel).read_bytes() == rendered[generator.ROOT / rel].encode(),
                "generated Pro compiler input mismatch")
    return contract


def pro_contract(out, pin, erl):
    """Verify the frozen feature recipe, compiler inputs and packaged OTP module independently."""
    source = out / "work/imboy"
    release = out / "backend"
    meta = release / "delivery-build"
    require(digest(meta / "product-feature-manifest.json") == pin, "unreviewed Pro recipe")
    contract = pro_inputs(source, pin)
    require(digest(source / "include/generated/imboy_product_features.hrl")
            == digest(meta / "imboy_product_features.hrl"), "packaged Pro header mismatch")
    beams = list(release.glob("lib/imboy-*/ebin/imboy_feature.beam"))
    require(len(beams) == 1, "expected one packaged feature module")
    module = prep.regular(beams[0]).with_suffix("")
    probe = ('[Path] = init:get_plain_arguments(), {module,imboy_feature} = code:load_abs(Path), '
             'Fs = [atom_to_binary(F) || F <- imboy_feature:compiled_features()], '
             'io:put_chars(json:encode([imboy_feature:manifest_hash(),Fs])), halt().')
    result = prep.command([str(erl), "+S", "2:2", "-noshell", "-noinput", "-eval", probe, "-extra", str(module)],
                          "packaged Pro feature probe", cwd=out, env=prep.env_clean())
    require(json.loads(result) == [contract["manifest_hash"], contract["compiled_features"]],
            "compiled Pro contract differs from reviewed manifest")
    return {"manifest_sha256": pin, "contract_hash": contract["manifest_hash"]}


def verify_migrations(files, source, app, profile):
    require(profile in ("phase1_delivery", "pro"), "unknown migration profile")
    migration = MIGRATION411 if profile == "pro" else MIGRATION
    verify_sql(files, source / "priv/migrations", migration=migration)
    count = verify_sql(files, app / "priv/migrations", migration=migration)
    return migration, count


def verify(out, expected, manifest_sha, *, profile="phase1_delivery"):
    prep.native_actions()
    require(digest(out / "backend/BUILD_FILES.sha256") == manifest_sha, "unexpected artifact manifest")
    files = archive_inputs(out / "input.tar", expected)
    release, work = out / "backend", out / "work"
    source = work / "imboy"
    meta = release / "delivery-build"
    require((meta / "source.txt").read_text() == base_text(expected), "receipt base mismatch")
    version = check_receipt(prep.regular(meta / "build.env").read_text(), expected, profile=profile)
    require(digest(source / "VERSION") == files["imboy/VERSION"]
            and (source / "VERSION").read_text().strip() == version, "release version mismatch")
    check_release(release)
    pins = (meta / "dependency-commits.tsv").read_text().splitlines()
    require([line for line in pins if line.startswith("imboy_journal\t")] ==
            [f"imboy_journal\twip-archive-sha256:{expected}"], "unbound Journal dependency")
    app = release / "lib" / f"imboy-{version}"
    journals = list((release / "lib").glob("imboy_journal-*"))
    require(len(journals) == 1, "expected one Journal")
    check_work(work, files, out / "input.tar")
    migration, sql_count = verify_migrations(files, source, app, profile)
    actual = source / "deps/imboy_journal"
    require({p.name for p in (actual / "src").glob("*.erl")} ==
            {Path(k).name for k in files if k.startswith("journal/src/") and k.endswith(".erl")},
            "unexpected Journal source set")
    for path, value in files.items():
        if path.startswith("journal/src/") and path.endswith(".erl"):
            require(digest(actual / path.removeprefix("journal/")) == value
                    and (actual / "ebin" / Path(path).with_suffix(".beam").name).is_file(),
                    "Journal source or module mismatch")
    critical = ("msg_journal_grant_coordinator", "msg_journal_decision_relay",
                "msg_journal_owned_lane", "msg_journal_projector")
    for module in critical:
        prep.regular(app / "ebin" / f"{module}.beam")
    return {"stage": "NATIVE_WIP_BUILD_ONLY", "bases": bases_for(expected), "wip_sha256": expected,
            "migration_pair": {k: v for k, v in files.items() if k.startswith(f"imboy/priv/migrations/{migration}.")},
            "migration_head_expected": int(migration[:8]), "migration_applied": "NOT_RUN",
            "sql_files": sql_count,
            "backend_beams": check_beams(source / "ebin", app / "ebin"),
            "journal_beams": check_beams(actual / "ebin", journals[0] / "ebin"),
            "manifest_sha256": digest(release / "BUILD_FILES.sha256"), "formal_pg30": "NOT_RUN"}


def main():
    os.umask(0o077)
    cli = argparse.ArgumentParser(description=__doc__)
    commands = cli.add_subparsers(dest="command", required=True)
    pack = commands.add_parser("freeze")
    for name in ("repo", "journal", "approved", "output"):
        pack.add_argument("--" + name, type=Path, required=True)
    pack.add_argument("--journal-from-commit", action="store_true",
                      help="freeze only the pinned Journal commit, leaving local test edits untouched")
    pack.add_argument("--blue-history", type=Path, help="verified historical pair directory for blue only")
    pack.add_argument("--integration", nargs=2, metavar=("MAIN_SHA", "PREVIEW_TREE"))
    pack.add_argument("--formal", nargs=3, metavar=("BACKEND_SHA", "JOURNAL_SHA", "PRO_SHA256"))
    native = commands.add_parser("build")
    native.add_argument("--archive", type=Path, required=True)
    native.add_argument("--sha256", required=True)
    native.add_argument("--out", type=Path, required=True)
    check = commands.add_parser("verify")
    check.add_argument("--out", type=Path, required=True)
    check.add_argument("--sha256", required=True)
    check.add_argument("--manifest-sha256", required=True)
    args = cli.parse_args()
    try:
        if args.command == "freeze":
            roots = {"imboy": args.repo.resolve(), "journal": args.journal.resolve()}
            result = freeze(roots, set(args.approved.read_text().splitlines()), args.output,
                            formal=args.formal, journal_from_commit=args.journal_from_commit, integration=args.integration,
                            blue_history=args.blue_history)
        elif args.command == "build":
            result = build(args.archive, args.sha256, args.out.resolve())
        else:
            result = verify(args.out.resolve(), args.sha256, args.manifest_sha256)
    except (OSError, ValueError, KeyError, tarfile.TarError, subprocess.CalledProcessError) as exc:
        cli.exit(2, f"WIP_REFUSED: {exc}\n")
    print(json.dumps(result, sort_keys=True))


if __name__ == "__main__":
    main()
