"""Offline GHCR adapter. Prepare/verify one digest-pinned OCI image per transfer.
No registry credentials, network operations or image execution.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import tarfile
import tempfile

from prepare_v53 import digest, regular, require

NAMES = {"blue": "candidate-blue.tar", "green": "candidate-green.tar",
         "bases": "bases.pack", "t6": "t6.age"}
MEDIA = "application/vnd.oci.image."
MANIFEST = MEDIA + "manifest.v1+json"
CONFIG = MEDIA + "config.v1+json"
LAYER = MEDIA + "layer.v1.tar"
AGE = b"age-encryption.org/v1\n"
LAYOUT = b'{"imageLayoutVersion":"1.0.0"}'


def canonical(value):
    return json.dumps(value, sort_keys=True, separators=(",", ":")).encode()


def descriptor(kind, data):
    return dict(mediaType=kind, digest="sha256:" + hashlib.sha256(data).hexdigest(), size=len(data))


def metadata(role, sha, layer, pair, controller):
    require(role in NAMES and re.fullmatch("[0-9a-f]{64}", sha), "invalid input binding")
    labels = {"imboy.pg30.role": role, "imboy.pg30.sha256": sha, "imboy.pg30.migration": "411"}
    if role == "t6":
        require(re.fullmatch("[0-9a-f]{64}", pair) and re.fullmatch("[0-9a-f]{40}", controller),
                "missing T6 binding")
        labels.update({"imboy.pg30.pair": pair, "imboy.pg30.controller": controller})
    else:
        require(not pair and not controller, "unexpected T6 binding")
    config = canonical(dict(architecture="amd64", os="linux", config={"Labels": labels},
                            rootfs=dict(type="layers", diff_ids=[layer["digest"]])))
    manifest = canonical(dict(schemaVersion=2, mediaType=MANIFEST, config=descriptor(CONFIG, config),
                              layers=[layer]))
    pin = descriptor(MANIFEST, manifest)
    index = canonical(dict(schemaVersion=2, manifests=[
        dict(pin, annotations={"org.opencontainers.image.ref.name": role})]))
    return config, manifest, index, pin["digest"]


def blob(root, sha):
    require(re.fullmatch("sha256:[0-9a-f]{64}", sha), "invalid OCI digest")
    directory = root / "blobs" / "sha256"
    require(not root.is_symlink() and not directory.parent.is_symlink() and not directory.is_symlink(),
            "invalid layout")
    return directory / sha[7:]


def header(role, size):
    require(0 < size <= (4 * 1024**3 if role == "t6" else 134217728), "invalid payload size")
    item = tarfile.TarInfo(NAMES[role])
    item.size, item.mode = size, 0o600
    return item.tobuf(format=tarfile.USTAR_FORMAT)


def check_payload(path, role, sha):
    require(digest(path) == sha, "payload mismatch")
    if role == "t6":
        with path.open("rb") as stream:
            require(stream.read(len(AGE)) == AGE, "only sealed T6 accepted")


def pack(source, output, role, sha, pair="", controller=""):
    require(not output.exists() and not output.is_symlink(), "destination exists")
    src = regular(source / NAMES[role])
    size = src.stat().st_size
    prefix = header(role, size)
    check_payload(src, role, sha)
    with tempfile.TemporaryDirectory(dir=output.parent) as tmp:
        root = Path(tmp) / "image"
        (root / "blobs" / "sha256").mkdir(parents=True)
        layer = root / "layer"
        with layer.open("xb") as target, src.open("rb") as stream:
            target.write(prefix)
            shutil.copyfileobj(stream, target, 1024 * 1024)
            target.write(bytes((-size % 512) + 1024))
        ref = dict(mediaType=LAYER, digest="sha256:" + digest(layer), size=layer.stat().st_size)
        layer.rename(blob(root, ref["digest"]))
        config, manifest, index, pin = metadata(role, sha, ref, pair, controller)
        for data in (config, manifest):
            blob(root, "sha256:" + hashlib.sha256(data).hexdigest()).write_bytes(data)
        (root / "oci-layout").write_bytes(LAYOUT)
        (root / "index.json").write_bytes(index)
        verify(root, role, sha, pin, pair, controller)
        root.rename(output)
    return pin


def small(path):
    require(regular(path).stat().st_size <= 16384, "oversize metadata")
    return path.read_bytes()


def verify(root, role, sha, pin, pair="", controller="", output=None):
    require(json.loads(small(root / "oci-layout")) == json.loads(LAYOUT), "wrong layout")
    manifest = small(blob(root, pin))
    layer, = json.loads(manifest)["layers"]
    path = regular(blob(root, layer["digest"]))
    size = path.stat().st_size
    require(size <= (4 * 1024**3 if role == "t6" else 134217728) + 2048, "oversize layer")
    ref = dict(mediaType=LAYER, digest=layer["digest"], size=size)
    config, expected, index, actual = metadata(role, sha, ref, pair, controller)
    require(pin == actual and manifest == expected and small(blob(root, descriptor(CONFIG, config)["digest"])) == config,
            "wrong manifest or binding")
    entry, = json.loads(small(root / "index.json"))["manifests"]
    require(all(entry[k] == v for k, v in descriptor(MANIFEST, manifest).items())
            and entry["annotations"]["org.opencontainers.image.ref.name"] == role, "wrong index")
    with path.open("rb") as stream:
        prefix = stream.read(512)
        length = tarfile.TarInfo.frombuf(prefix, "utf-8", "strict").size
        require(prefix == header(role, length), "invalid header")
        h, payload = hashlib.sha256(prefix), hashlib.sha256()
        remaining = length
        while remaining:
            chunk = stream.read(min(remaining, 1024 * 1024))
            require(chunk and (remaining != length or role != "t6" or chunk.startswith(AGE)), "invalid layer")
            h.update(chunk)
            payload.update(chunk)
            if output is not None:
                output.write(chunk)
            remaining -= len(chunk)
        tail = stream.read(2049)
        require(tail == bytes((-length % 512) + 1024), "unexpected layer data")
        h.update(tail)
        require("sha256:" + h.hexdigest() == ref["digest"] and payload.hexdigest() == sha, "content mismatch")


def unpack(root, output, role, sha, pin, pair="", controller=""):
    with tempfile.TemporaryDirectory(dir=output) as tmp:
        path = Path(tmp) / NAMES[role]
        with path.open("xb") as stream:
            verify(root, role, sha, pin, pair, controller, stream)
        os.link(path, output / NAMES[role])


def package_for(role):
    require(role in NAMES, "unknown role")
    return "ghcr.io/imboy-pub/" + ("pg30-t6" if role == "t6" else "pg30-inputs")


def transfer_plan(package, role, pin, layout, incoming):
    """Produce argv for later review only. Never contact the registry."""
    require(package == package_for(role)
            and role in NAMES and re.fullmatch("sha256:[0-9a-f]{64}", pin), "invalid GHCR binding")
    require(not incoming.exists() and not incoming.is_symlink(), "download destination exists")
    require(all(not any(c in str(path.resolve()) for c in ":\r\n") for path in (layout, incoming)),
            "invalid layout path")
    return {"status": "REVIEW_ONLY",
            "publish": ["oras", "cp", "--from-oci-layout", f"{layout.resolve()}:{role}",
                        f"{package}:{role}-{pin[7:]}"],
            "readback": ["oras", "cp", "--to-oci-layout", f"{package}@{pin}", f"{incoming.resolve()}:{role}"]}


def main():
    os.umask(0o077)
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["pack", "unpack", "plan"])
    parser.add_argument("role", choices=NAMES)
    parser.add_argument("source", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--sha256", required=True)
    parser.add_argument("--manifest", default="")
    parser.add_argument("--package", default="")
    parser.add_argument("--pair", default="")
    parser.add_argument("--controller", default="")
    a = parser.parse_args()
    try:
        require(bool(a.package) == (a.action == "plan"), "package for plan only")
        if a.action == "plan":
            verify(a.source, a.role, a.sha256, a.manifest, a.pair, a.controller)
            print(json.dumps(transfer_plan(a.package, a.role, a.manifest, a.source, a.output)))
        elif a.action == "pack":
            require(not a.manifest, "unexpected manifest")
            print(pack(a.source, a.output, a.role, a.sha256, a.pair, a.controller))
        else:
            unpack(a.source, a.output, a.role, a.sha256, a.manifest, a.pair, a.controller)
    except (OSError, KeyError, TypeError, ValueError, tarfile.TarError):
        parser.exit(2, "GHCR layout refused\n")


if __name__ == "__main__":
    main()
