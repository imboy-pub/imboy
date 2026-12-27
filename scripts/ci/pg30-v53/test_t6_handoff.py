"""Synthetic transfers, no network and no release identities."""
import json
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

import t6_handoff as t


@unittest.skipUnless(shutil.which("age") and shutil.which("age-keygen"), "requires local age tools")
class Transfer(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.key = self.root / "id"
        self.out = self.root / "review"
        self.file = self.root / "sealed"
        self.pair, self.head = "a"*64, "b"*40
        self.recipient = self.generate(self.key)
        (self.root / t.BLUE).write_bytes(b"synthetic" * 150000)
        self.doc = dict(profile="pro", controller_sha=self.head, migration_head_expected=411,
                        journal_machine_version=63, archive_sha256=t.digest(self.root / t.BLUE),
                        wip398=dict(migration_head_expected=411, pair_sha256=self.pair))
        self.write()

    def generate(self, path):
        subprocess.run(["age-keygen", "-o", path], check=True, capture_output=True)
        return subprocess.check_output(["age-keygen", "-y", path], text=True).strip()

    def write(self):
        (self.root / t.REVIEW).write_text(json.dumps(self.doc, indent=2) + "\n")

    def seal(self):
        return t.seal(self.root, self.file, self.recipient, self.pair, self.head)

    def test_recipient_pin_requires_a_valid_public_key(self):
        self.assertEqual(t.recipient_pin(self.recipient), t.hashlib.sha256(self.recipient.encode()).hexdigest())
        for value in ("age1" + "a"*58, self.recipient + " ", str(self.key)):
            with self.assertRaises(ValueError):
                t.recipient_pin(value)

    def test_exact_bytes_and_no_overwrite(self):
        pin = self.seal()
        self.assertNotIn(b"synthetic", self.file.read_bytes())
        self.assertEqual(t.receive(self.file, self.out, self.key, pin, self.pair, self.head),
                         t.digest(self.root / t.REVIEW))
        for name in (t.BLUE, t.REVIEW):
            self.assertEqual(t.digest(self.root / name), t.digest(self.out / name))
        with self.assertRaises(FileExistsError):
            self.seal()
        with self.assertRaises(ValueError):
            t.receive(self.file, self.out, self.key, pin, self.pair, self.head)

    def test_mismatches_never_publish(self):
        pin = self.seal()
        other = self.root / "other"
        self.generate(other)
        for key, sha, pair, head in [(other, pin, self.pair, self.head), (self.key, "0"*64, self.pair, self.head),
                                     (self.key, pin, "0"*64, self.head), (self.key, pin, self.pair, "0"*40)]:
            with self.assertRaises(ValueError):
                t.receive(self.file, self.out, key, sha, pair, head)
            self.assertFalse(self.out.exists())
        self.file.write_bytes(self.file.read_bytes()[:-1])
        with self.assertRaises(ValueError):
            t.receive(self.file, self.out, self.key, t.digest(self.file), self.pair, self.head)
        self.assertFalse(self.out.exists())

    def test_reject_legacy_or_wrong_archive(self):
        for head in (398, 411):
            self.doc["migration_head_expected"] = head
            self.write()
            if head == 411:
                (self.root / t.BLUE).write_bytes(b"changed")
            with self.assertRaises(ValueError):
                self.seal()
            self.assertFalse(self.file.exists())
