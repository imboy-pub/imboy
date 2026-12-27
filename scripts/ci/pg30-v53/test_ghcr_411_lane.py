"""Exercise the workflow shell locally. The registry and GitHub metadata are synthetic."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

import ghcr_411 as g

LANE = Path(__file__).with_name("ghcr_411_lane.sh")
GH = """#!/bin/sh
set -eu
case "$*" in
  *"GET repos/imboy-pub/pg30-ci") printf '{"id":1513367854,"private":%s,"full_name":"imboy-pub/pg30-ci","fork":false}' "$PRIVATE";;
  *"GET orgs/imboy-pub/packages/container/$PACKAGE")
    printf '{"owner":{"login":"imboy-pub"},"name":"%s","visibility":"%s","package_type":"container","repository":%s}' \
      "$PACKAGE" "$VISIBILITY" "$LINK";;
  *) exit 21;;
esac
"""
# Never pass a remote reference to the real client.
ORAS = """#!/bin/sh
set -eu
case "$1" in
 login) test "$2" = --registry-config; read -r supplied || test "$supplied" = dummy
        test "$supplied" = dummy; touch "$3"; exit 0;;
 cp) test -f "$3"; test -z "${GH_TOKEN:-}";;
 *) exit 22;;
esac
case "$2:$4" in
 --from-registry-config:--to-oci-layout)
    test "$5" = "ghcr.io/imboy-pub/$PACKAGE@${5#*@}"
    src="$RUNNER_TEMP/store@${5#*@}"; dst="$6";;
 --to-registry-config:--from-oci-layout)
    test "$PACKAGE" = pg30-t6
    test "$6" = "ghcr.io/imboy-pub/pg30-t6:t6-${T6_OCI#sha256:}"
    src="$5"; dst="$RUNNER_TEMP/store:t6";;
 *) exit 23;;
esac
exec "$REAL_ORAS" cp --from-oci-layout --to-oci-layout "$src" "$dst"
"""


@unittest.skipUnless(all(shutil.which(x) for x in ("oras", "age", "age-keygen", "jq", "sha256sum")),
                     "requires offline lane tools")
class Lane(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        for name, data in (("pg30-oras", ORAS), ("gh", GH)):
            path = self.root / name
            path.write_text(data)
            path.chmod(0o700)
        self.env = dict(PATH=str(self.root) + os.pathsep + os.environ["PATH"], REAL_ORAS=shutil.which("oras"),
                        RUNNER_TEMP=str(self.root), GITHUB_REPOSITORY="imboy-pub/pg30-ci", PG30_FORMAL_PAIR="411-v63",
                        GITHUB_REF="refs/heads/ci/pg30-411-v63-dualslot", GITHUB_EVENT_NAME="push",
                        GITHUB_RUN_ATTEMPT="1", GITHUB_ACTOR="initiator", GITHUB_REPOSITORY_ID="1513367854",
                        PRIVATE="true", PG30_APPROVED_SHA="b"*40, GITHUB_SHA="b"*40, GH_TOKEN="dummy",
                        GITHUB_JOB="dualslot-rehearsal", PACKAGE="pg30-inputs", VISIBILITY="private", LINK="null",
                        PG30_ORAS_SHA256=g.digest(self.root / "pg30-oras"))

    def lane(self, role, **extra):
        return subprocess.run(["bash", LANE, role], env={**self.env, **extra}, capture_output=True, timeout=30)

    def test_inputs_and_refusals(self):
        for role in ("blue", "green", "bases"):
            src = self.root / g.NAMES[role]
            src.write_bytes(role.encode())
            sha = g.digest(src)
            pin = g.pack(self.root, self.root / role, role, sha)
            self.env[role.upper()+"_OCI"] = pin
            self.env["PG30_411_" + ("PACK" if role == "bases" else role.upper())] = sha
            subprocess.run([self.env["REAL_ORAS"], "cp", "--from-oci-layout", "--to-oci-layout",
                            f"{self.root / role}:{role}", f"{self.root}/store:{role}"], check=True,
                           stdout=subprocess.DEVNULL)
        for bad in (dict(GITHUB_JOB="publish-t6"), dict(PRIVATE="false"),
                    dict(GITHUB_REPOSITORY="imboy-pub/imboy"), dict(GITHUB_REPOSITORY_ID="0"),
                    dict(VISIBILITY="public"),
                    dict(LINK="{}"), dict(GITHUB_RUN_ATTEMPT="2"), dict(PG30_ORAS_SHA256="0"*64)):
            self.assertNotEqual(self.lane("inputs", **bad).returncode, 0)
            self.assertFalse((self.root / "pg30-verified").exists())
        result = self.lane("inputs")
        self.assertEqual(result.returncode, 0, result.stderr)
        for role in ("blue", "green", "bases"):
            self.assertEqual((self.root / "pg30-verified" / g.NAMES[role]).read_bytes(), role.encode())

    def test_sealed_publication_and_readback(self):
        key = self.root / "identity"
        subprocess.run(["age-keygen", "-o", key], check=True, capture_output=True)
        pub = subprocess.check_output(["age-keygen", "-y", key], text=True).strip()
        sealed = self.root / "t6.age"
        sealed.write_bytes(subprocess.check_output(["age", "-r", pub], input=b"synthetic"))
        sha = g.digest(sealed)
        pin = g.pack(self.root, self.root / "t6.oci", "t6", sha, "a"*64, "b"*40)
        self.env.update(PACKAGE="pg30-t6", GITHUB_JOB="publish-t6", T6_OCI=pin, PG30_ROOT=str(self.root),
                        PG30_PAIR_SHA256="a"*64, GITHUB_SHA="b"*40, SEALED_SHA=sha)
        for bad in (dict(GITHUB_JOB="dualslot-rehearsal"), dict(VISIBILITY="public"),
                    dict(PRIVATE="false"), dict(PG30_APPROVED_SHA="0"*40), dict(PG30_PAIR_SHA256="0"*64)):
            self.assertNotEqual(self.lane("t6", **bad).returncode, 0)
            self.assertFalse((self.root / "store").exists())
        result = self.lane("t6")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn(pin.encode(), result.stdout)
        self.assertNotIn(b"dummy", result.stdout + result.stderr)
        self.assertFalse(list(self.root.glob("pg30-auth-*/config.json")))
