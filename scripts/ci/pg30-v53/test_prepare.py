#!/usr/bin/env python3
import io
import json
import os
import tarfile
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

import prepare_v53 as s

BEAMS=("imboy_app", "elib_pg", "msg_journal_c2c_delivery", "imboy_journal", "websocket_handler",
       "elib_cnv", "imboy_migrate", "webrtc_signal", "webrtc_ws_logic")
EXTS=sorted(set(s.EXT_VERSIONS) | {"pgcrypto", "pg_trgm", "btree_gin", "btree_gist",
                                   "citext", "unaccent", "intarray", "pg_stat_statements"})


class PrepTest(unittest.TestCase):
    def setUp(self):
        self.d = tempfile.TemporaryDirectory()
        self.addCleanup(self.d.cleanup)
        self.root = Path(self.d.name)

    def fixture_tar(self, *, duplicate=False, safe=True, x64=True):
        dst = self.root / "app.tar.gz"
        head = b"\x7fELF\x02\x01"+b"\x00"*12+(b"\x3e" if x64 else b"\xb7")+b"\x00"*45
        members = [("erts-17.1.4/bin/beam.smp", head)]
        members.extend((f"lib/demo/ebin/{n}.beam", n.encode()) for n in BEAMS)
        if duplicate:
            members.append(("lib/other/ebin/imboy_app.beam", b"duplicate"))
        if not safe:
            members.append(("../wrong", b"bad"))
        with tarfile.open(dst, "w:gz") as tar:
            for name, payload in members:
                info = tarfile.TarInfo(name)
                info.size = len(payload)
                tar.addfile(info, io.BytesIO(payload))
        return dst

    def test_archive_validates_nine_unique_beams(self):
        f = self.fixture_tar()
        self.assertEqual(set(s.archive_evidence(f, s.digest(f), BEAMS)), set(BEAMS))

    def test_archive_rejects_arm64_and_invalid_digest(self):
        f = self.fixture_tar(x64=False)
        with self.assertRaisesRegex(ValueError, "x86-64"):
            s.archive_evidence(f, s.digest(f), BEAMS)
        with self.assertRaisesRegex(ValueError, "archive SHA differs"):
            s.archive_evidence(f, "0"*64, BEAMS)

    def test_archive_rejects_duplicate_beam_and_traversal(self):
        for kw, expectation in [({"duplicate": True}, "exactly one"), ({"safe":False},"escaping")]:
            with self.subTest(kw=kw), self.assertRaisesRegex(ValueError, expectation):
                f = self.fixture_tar(**kw)
                s.archive_evidence(f, s.digest(f), BEAMS)

    def test_receipt_no_local_profile_substitution(self):
        f = self.fixture_tar()
        r = self.root / "build.env"
        r.write_text("\n".join(f"{k}={v}" for k,v in dict(s.RUNTIME, BUILD_FORMAT="1", PRODUCT_PROFILE="phase1_delivery").items()))
        info = s.archive_evidence(f, s.digest(f), BEAMS)
        m = self.root / "reviewed.json"
        m.write_text(json.dumps({"profile":"pro","backend_head":s.BACKEND,"archive_sha256":s.digest(f),
                                 "archive_beam_sha256":info}))
        # release_prep derives migration_head_expected from the repo corpus
        # (migration_expectation.expected_head); synthetic unified corpus here.
        (self.root / "priv" / "migrations").mkdir(parents=True)
        for _name in ("00000412_billing_group_id", "00000413_projection_witness",
                      "00000414_c2c_attachment_ref"):
            (self.root / "priv" / "migrations" / f"{_name}.up.sql").write_text("-- synthetic corpus\n")
        args = SimpleNamespace(build_receipt=r, release=f, release_sha256=s.digest(f), scope="prod-shaped",
                               t6_manifest=m,t6_manifest_sha256=s.digest(m))
        with self.assertRaisesRegex(ValueError, "phase1"):
            s.release_prep(args, self.root, SimpleNamespace(CANDIDATE_BEAMS=BEAMS))
        args.scope = "core-lab"
        self.assertEqual("archive_only_not_runtime",
                         s.release_prep(args, self.root, SimpleNamespace(CANDIDATE_BEAMS=BEAMS))["candidate_binding"])

    def test_fixture_never_reuses_any_existing_volume_profile(self):
        good = {"Volumes": {"/var/lib/postgresql":{}}, "Env":["PGDATA=/var/lib/postgresql/18/docker"],
                "Entrypoint":[s.FIXTURE_ENTRYPOINT],
                "Labels":{"org.imboy.pg30.source": s.BACKEND, "org.imboy.pg30.pg-payload-sha256":"4"*64}}
        owner="pg30v53-act-"+"a"*16
        out=s.compose_spec(owner,27412,"sha256:"+"b"*64,good,"synthetic-not-a-live-secret")
        pg=out["services"]["pg"]
        self.assertEqual([{"host_ip":"127.0.0.1","target":5432,"published":"27412","protocol":"tcp"}],pg["ports"])
        self.assertEqual("no",pg["restart"])
        self.assertFalse(pg["privileged"])
        self.assertEqual(owner+"-pgdata", out["volumes"]["pgdata"]["name"])
        self.assertEqual(["volume"],[m["type"] for m in pg["volumes"]])
        bad=dict(good, Volumes={"/var/lib/postgresql":{},"/var/lib/postgresql/data":{}})
        with self.assertRaisesRegex(ValueError,"one standard"):
            s.compose_spec(owner,27412,"irrelevant",bad,"ephemeral")

    def test_exact_bridge_is_verified_before_and_after_start(self):
        owner = "pg30v53-act-" + "a"*16
        ident = "b"*64
        netid = "c"*64
        bridge = owner + "-fixture"
        network = {"Name": bridge, "Driver": "bridge", "Id": netid,
                   "Labels": {"org.imboy.pg30.owner": owner, "com.docker.compose.project": owner},
                   "IPAM": {"Config": [{"Gateway": "172.26.1.1", "Subnet": "172.26.1.0/24"}]},
                   "Containers": {}}
        self.assertEqual(s.verify_fixture_bridge(owner, network), "172.26.1.1")
        raw = {"NetworkSettings": {"Networks": {bridge: {"IPAddress":"172.26.1.2",
                                                         "Gateway":"172.26.1.1", "NetworkID":netid}}}}
        network["Containers"] = {ident: {}}
        self.assertEqual(s.verify_fixture_bridge(owner, network, ident, raw), "172.26.1.1")
        with self.assertRaisesRegex(ValueError, "membership"):
            s.verify_fixture_bridge(owner, network)  # Already occupied is not prelaunch.
        with self.assertRaisesRegex(ValueError, "membership"):
            s.verify_fixture_bridge(owner, dict(network, Containers={ident:{}, "foreign":{}}), ident, raw)
        route = ("Iface Destination Gateway Flags RefCnt Use Metric Mask\n"
                 "eth0 00000000 01011AAC 0003 0 0 0 00000000\n")
        self.assertEqual(s.pg_route_gateway(route), "172.26.1.1")
        with self.assertRaisesRegex(ValueError, "unique"):
            s.pg_route_gateway(route + route.splitlines()[1] + "\n")

    def test_created_image_and_only_loopback_mount_are_bound_before_start(self):
        owner = "pg30v53-act-" + "a"*16
        ident = "b"*64
        image = "sha256:" + "c"*64
        check = {"Id": ident, "Name": "/" + owner + "-pg", "Image": image,
                 "Config": {"Labels":{"org.imboy.pg30.owner":owner,"org.imboy.pg30.source":s.BACKEND}},
                 "State":{"Status":"created","Running":False},
                 "HostConfig": {"NetworkMode":owner+"-fixture", "Privileged":False,
                                "RestartPolicy":{"Name":"no"},
                                "PortBindings":{"5432/tcp":[{"HostIp":"127.0.0.1","HostPort":"27642"}]}},
                 "Mounts": [{"Type":"volume","Name":owner+"-pgdata"}]}
        self.assertEqual(s.prelaunch_fixture_container(check, owner, image, 27642), ident)
        with self.assertRaisesRegex(ValueError, "compose create"):
            s.prelaunch_fixture_container(dict(check, State={"Status":"running","Running":True}), owner, image, 27642)
        with self.assertRaisesRegex(ValueError, "port publication"):
            s.prelaunch_fixture_container(check, owner, image, 27643)

    def test_runtime_needs_genuine_actions_x64_context_first(self):
        with patch.dict(os.environ, {}, clear=True):
            with self.assertRaisesRegex(ValueError, "authorized Actions"):
                s.native_actions()

    def test_extensions_refuse_version_or_self_inconsistency(self):
        def rows(change):
            return "\n".join(f"{name}\t{a}\t{b}" for name in EXTS
                             for a,b in [change.get(name,(s.EXT_VERSIONS.get(name,"1.0"),)*2)])
        self.assertEqual("0.8.7",s.attest_extensions(rows({}),EXTS)["vector"])
        for bad in (("1.0.0","1.0.0"),("0.8.7","1.0.0")):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                s.attest_extensions(rows({"vector":bad}),EXTS)
        with self.assertRaises(ValueError):
            s.attest_extensions(rows({})+"\n"+rows({}).splitlines()[0],EXTS)


    def test_pg_temporary_elevation_demotes_after_failed_migration(self):
        from migrate_v53 import temporary_migration_privilege
        calls = []
        def sql(query, *, db):
            calls.append((query, db))
        with self.assertRaisesRegex(RuntimeError, "migration failed"):
            with temporary_migration_privilege(sql):
                raise RuntimeError("migration failed")
        self.assertEqual(calls[0], ("ALTER ROLE imboy SUPERUSER", "postgres"))
        self.assertEqual(calls[1], ("ALTER ROLE imboy NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION NOBYPASSRLS", "postgres"))

    def test_pg_demotes_if_promotion_response_was_lost(self):
        from migrate_v53 import temporary_migration_privilege
        calls = []
        def sql(query, *, db):
            calls.append(query)
            if query == "ALTER ROLE imboy SUPERUSER":
                raise OSError("unknown result")
        with self.assertRaisesRegex(OSError, "unknown result"):
            with temporary_migration_privilege(sql):
                self.fail("controller ran after promotion acknowledgement was lost")
        self.assertEqual(len(calls), 2)
        self.assertTrue(calls[-1].startswith("ALTER ROLE imboy NOSUPERUSER"))

    def test_pg_c2g_reader_binds_existing_role_and_checks_actual_login(self):
        from migrate_v53 import bind_runtime_c2g_reader
        calls = []
        def sql(query, *login):
            calls.append((query, login))
            return "t\n"
        bind_runtime_c2g_reader(sql, "synthetic")
        self.assertEqual(len(calls), 3)
        self.assertIn("rolcanlogin", calls[0][0])
        self.assertEqual(calls[1], ("GRANT v5_app_runtime TO imboy", ()))
        self.assertEqual(calls[2][1], ("imboy", "synthetic"))
        for term in ("SELECT", "INSERT,UPDATE,DELETE,TRUNCATE", "v5_fn_owner", "imboy_journal_role_projector"):
            self.assertIn(term, calls[2][0])

    def test_pg_c2g_reader_rejects_role_or_acl_mismatch(self):
        from migrate_v53 import bind_runtime_c2g_reader
        for before, after, expected_calls in [("f\n", "t\n", 1), ("t\n", "f\n", 3)]:
            with self.subTest(before=before, after=after):
                calls = []
                def sql(query, *login):
                    calls.append(query)
                    return before if len(calls) == 1 else after
                with self.assertRaisesRegex(ValueError, "fixture C2G runtime ACL"):
                    bind_runtime_c2g_reader(sql, "synthetic")
                self.assertEqual(len(calls), expected_calls)


if __name__ == "__main__":
    unittest.main()
