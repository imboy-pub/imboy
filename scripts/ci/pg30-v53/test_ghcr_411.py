"""Offline only. No registry, Docker daemon or release material."""
import json
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

import ghcr_411 as g
import t6_handoff as t


class OfflineLayout(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.layout = self.root / "layout"
        self.dest = self.root / "received"
        self.dest.mkdir()
        self.pair, self.controller = "b"*64, "c"*40
        self.blue = self.root / g.NAMES["blue"]
        self.blue.write_bytes(b"blue" * 300001)
        self.sha = g.digest(self.blue)

    def layer(self, pin):
        entry, = json.loads(g.blob(self.layout, pin).read_bytes())["layers"]
        return g.blob(self.layout, entry["digest"])

    def test_all_inputs_independent_tar_reader(self):
        for role in ("blue", "green", "bases"):
            src = self.root / g.NAMES[role]
            if role != "blue":
                src.write_bytes(role.encode() * 512)
            sha = g.digest(src)
            layout = self.root / role
            pin = g.pack(self.root, layout, role, sha)
            self.assertEqual(pin, g.pack(self.root, self.root / (role + "-again"), role, sha))
            self.layout = layout
            data = subprocess.check_output(["tar", "-xOf", self.layer(pin), g.NAMES[role]])
            self.assertEqual(data, src.read_bytes())
            g.unpack(layout, self.dest, role, sha, pin)
            self.assertEqual(g.digest(self.dest / g.NAMES[role]), sha)
            with self.assertRaises(FileExistsError):
                g.unpack(layout, self.dest, role, sha, pin)

    def test_plan_never_uses_mutable_readback(self):
        pin = g.pack(self.root, self.layout, "blue", self.sha)
        package = "ghcr.io/imboy-pub/pg30-inputs"
        incoming = self.root / "new"
        plan = g.transfer_plan(package, "blue", pin, self.layout, incoming)
        self.assertEqual(plan["readback"][-2], package + "@" + pin)
        self.assertEqual(plan["publish"][-1], package + ":blue-" + pin[7:])
        self.assertFalse(incoming.exists())
        with self.assertRaises(ValueError):
            g.transfer_plan(package, "t6", pin, self.layout, incoming)
        for invalid in ("ghcr.io/imboy-pub/pg30-t6", "ghcr.io/imboy-pub/imboy-backend", package + ":latest", "other/pg30-demo"):
            with self.assertRaises(ValueError):
                g.transfer_plan(invalid, "blue", pin, self.layout, incoming)

    def test_mixed_role_and_pins(self):
        pin = g.pack(self.root, self.layout, "blue", self.sha)
        for role, sha, ref in [("green", self.sha, pin), ("blue", "0"*64, pin),
                               ("blue", self.sha, "latest"), ("blue", self.sha, "sha256:" + "0"*64)]:
            with self.assertRaises(ValueError):
                g.unpack(self.layout, self.dest, role, sha, ref)
        self.assertFalse(list(self.dest.iterdir()))

    def test_invalid_layer(self):
        pin = g.pack(self.root, self.layout, "blue", self.sha)
        path = self.layer(pin)
        raw = path.read_bytes()
        for data in (raw[:-1], raw + b"extra", raw[:512] + b"X" + raw[513:]):
            path.write_bytes(data)
            with self.assertRaises(ValueError):
                g.unpack(self.layout, self.dest, "blue", self.sha, pin)
            self.assertFalse(list(self.dest.iterdir()))

    def test_invalid_config_or_symlink(self):
        pin = g.pack(self.root, self.layout, "blue", self.sha)
        config = g.blob(self.layout, json.loads(g.blob(self.layout, pin).read_bytes())["config"]["digest"])
        config.write_bytes(b"{}")
        with self.assertRaises(ValueError):
            g.unpack(self.layout, self.dest, "blue", self.sha, pin)
        (self.root / g.NAMES["green"]).symlink_to(self.blue)
        with self.assertRaises(ValueError):
            g.pack(self.root, self.root / "other", "green", self.sha)

    def test_no_plain_t6(self):
        (self.root / g.NAMES["t6"]).write_bytes(self.blue.read_bytes())
        with self.assertRaises(ValueError):
            g.pack(self.root, self.layout, "t6", self.sha, self.pair, self.controller)

    @unittest.skipUnless(shutil.which("age") and shutil.which("age-keygen"), "requires age")
    def test_t6_real_age_round_trip(self):
        self.t6_round_trip(False)

    @unittest.skipUnless(all(shutil.which(x) for x in ("oras", "age", "age-keygen")), "requires ORAS and age")
    def test_oras_offline_digest_readback(self):
        for role in ("blue", "green", "bases"):
            src = self.root / g.NAMES[role]
            src.write_bytes(role.encode() * 1031)
            sha = g.digest(src)
            layout = self.root / role
            pin = g.pack(self.root, layout, role, sha)
            received = self.oras_copy(layout, role, pin)
            g.unpack(received, self.dest, role, sha, pin)
            self.assertEqual(g.digest(self.dest / g.NAMES[role]), sha)
        self.t6_round_trip(True)

    def oras_copy(self, layout, role, pin):
        store = self.root / "offline-store"
        received = self.root / ("incoming-" + role)
        plan = g.transfer_plan(g.package_for(role), role, pin, layout, received)
        tag = plan["publish"][-1].split(":")[-1]
        for src, dst in [(plan["publish"][-2], f"{store}:{tag}"),
                         (f"{store}@{pin}", plan["readback"][-1])]:
            subprocess.run(["oras", "cp", "--from-oci-layout", "--to-oci-layout", src, dst],
                           check=True, stdout=subprocess.DEVNULL, timeout=30)
        return received

    def t6_round_trip(self, via_oras):
        key = self.root / "local"
        subprocess.run(["age-keygen", "-o", key], check=True, capture_output=True)
        recipient = subprocess.check_output(["age-keygen", "-y", key], text=True).strip()
        (self.root / t.BLUE).write_bytes(b"synthetic archive")
        (self.root / t.REVIEW).write_text(json.dumps(dict(profile="pro", migration_head_expected=411,
            journal_machine_version=63, controller_sha=self.controller, archive_sha256=g.digest(self.root / t.BLUE),
            wip398=dict(pair_sha256=self.pair, migration_head_expected=411))))
        sha = t.seal(self.root, self.root / "t6.age", recipient, self.pair, self.controller)
        pin = g.pack(self.root, self.layout, "t6", sha, self.pair, self.controller)
        if via_oras:
            self.layout = self.oras_copy(self.layout, "t6", pin)
        for pair, head in [("0"*64, self.controller), (self.pair, "0"*40)]:
            with self.assertRaises(ValueError):
                g.unpack(self.layout, self.dest, "t6", sha, pin, pair, head)
        g.unpack(self.layout, self.dest, "t6", sha, pin, self.pair, self.controller)
        out = self.root / "pending"
        review = t.receive(self.dest / "t6.age", out, key, sha, self.pair, self.controller)
        self.assertEqual(review, g.digest(self.root / t.REVIEW))
        self.assertEqual(g.digest(out / t.BLUE), g.digest(self.root / t.BLUE))
