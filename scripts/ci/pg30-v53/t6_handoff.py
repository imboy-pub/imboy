"""Local T6 transport only. Never uploads, signs or authorizes an outage."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

from prepare_v53 import digest, regular, require

REVIEW = "formal-review-pending.private.json"
BLUE = "formal-blue.private.tar.gz"
MAGIC = b"IMBOY-T6-411-v1\n"
MAX_JSON = 4 * 1024 * 1024


def validate(raw, pair, controller):
    doc = json.loads(raw)
    require(re.fullmatch("[0-9a-f]{64}", pair) and re.fullmatch("[0-9a-f]{40}", controller)
            and doc["controller_sha"] == controller and doc["wip398"]["pair_sha256"] == pair
            and doc["migration_head_expected"] == doc["wip398"]["migration_head_expected"] == 411
            and doc["profile"] == "pro" and doc["journal_machine_version"] == 63
            and re.fullmatch("[0-9a-f]{64}", doc["archive_sha256"]), "wrong T6 binding")
    return doc["archive_sha256"]


def recipient_pin(recipient):
    """Validate the public recipient with age, without accessing its private identity."""
    require(re.fullmatch("age1[a-z0-9]{58}", recipient), "expected one age X25519 recipient")
    result = subprocess.run(["age", "-r", recipient], input=b"", stdout=subprocess.DEVNULL,
                            stderr=subprocess.DEVNULL, timeout=10)
    require(result.returncode == 0, "invalid age recipient")
    return hashlib.sha256(recipient.encode("ascii")).hexdigest()


def seal(root, output, recipient, pair, controller):
    require(re.fullmatch("age1[a-z0-9]{58}", recipient), "expected one age X25519 recipient")
    review = regular(root / REVIEW)
    require(0 < review.stat().st_size <= MAX_JSON, "invalid review size")
    raw = review.read_bytes()
    expected = validate(raw, pair, controller)
    with tempfile.TemporaryDirectory(dir=output.parent) as tmp:
        target = Path(tmp) / "sealed"
        with regular(root / BLUE).open("rb") as src, target.open("xb") as dest:
            h = hashlib.sha256()
            with subprocess.Popen(["age", "-r", recipient], stdin=subprocess.PIPE,
                                  stdout=dest, stderr=subprocess.DEVNULL) as proc:
                with proc.stdin as stream:
                    stream.write(MAGIC + len(raw).to_bytes(4, "big") + raw)
                    for chunk in iter(lambda: src.read(1024 * 1024), b""):
                        h.update(chunk)
                        stream.write(chunk)
                require(proc.wait() == 0, "encryption failed")
            require(h.hexdigest() == expected, "wrong blue digest")
        os.link(target, output)
    return digest(output)


def receive(source, output, identity, expected, pair, controller):
    require(digest(source) == expected, "wrong ciphertext digest")
    require(not output.exists() and not output.is_symlink(), "destination already exists")
    with tempfile.TemporaryDirectory(dir=output.parent) as tmp:
        stage = Path(tmp) / "pending"
        stage.mkdir(mode=0o700)
        with regular(source).open("rb") as src, subprocess.Popen(
                ["age", "-d", "-i", str(regular(identity))], stdin=src, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL) as proc:
            with proc.stdout as stream:
                require(stream.read(len(MAGIC)) == MAGIC, "invalid T6 envelope")
                size = int.from_bytes(stream.read(4), "big")
                require(0 < size <= MAX_JSON, "invalid review size")
                raw = stream.read(size)
                require(len(raw) == size, "truncated review")
                archive = validate(raw, pair, controller)
                with (stage / BLUE).open("xb") as dest:
                    shutil.copyfileobj(stream, dest, 1024 * 1024)
            require(proc.wait() == 0 and digest(stage / BLUE) == archive, "invalid transfer")
        require(digest(source) == expected, "ciphertext changed")
        (stage / REVIEW).write_bytes(raw)
        stage.rename(output)
    return hashlib.sha256(raw).hexdigest()


def main():
    os.umask(0o077)
    cli = argparse.ArgumentParser(description=__doc__)
    commands = cli.add_subparsers(dest="command", required=True)
    commands.add_parser("recipient-pin").add_argument("recipient")
    send = commands.add_parser("seal")
    read = commands.add_parser("receive")
    for cmd in (send, read):
        cmd.add_argument("source", type=Path)
        cmd.add_argument("output", type=Path)
        cmd.add_argument("--pair", required=True)
        cmd.add_argument("--controller", required=True)
    send.add_argument("--recipient", required=True)
    read.add_argument("--identity", type=Path, required=True)
    read.add_argument("--sha256", required=True)
    args = cli.parse_args()
    try:
        if args.command == "recipient-pin":
            print(recipient_pin(args.recipient))
        elif args.command == "seal":
            print("ciphertext_sha256=" + seal(args.source, args.output, args.recipient, args.pair, args.controller))
        else:
            print("pending_review_sha256=" + receive(args.source, args.output, args.identity, args.sha256,
                                                     args.pair, args.controller))
    except (KeyError, TypeError, OSError, ValueError, subprocess.TimeoutExpired):
        cli.exit(2, "T6 transfer refused. No approval granted.\n")


if __name__ == "__main__":
    main()
