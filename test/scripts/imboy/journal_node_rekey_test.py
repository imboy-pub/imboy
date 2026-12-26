#!/usr/bin/env python3
"""End-to-end contract tests for scripts/release/journal_node_rekey.escript.

Uses real ra_log_snapshot:write/4 and ra_log_snapshot:recover/1 to build and
independently verify Ra snapshot (.dat) files. Target tool path can be overridden
with REKEY_TOOL so both the imboy copy and the authoritative imboy-journal/tools
copy run the exact same contract suite.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
IMBOY_ROOT = HERE.parent.parent.parent
DEFAULT_TOOL = IMBOY_ROOT / "scripts/release/journal_node_rekey.escript"
TOOL = Path(os.environ.get("REKEY_TOOL", str(DEFAULT_TOOL))).resolve()
RA_EBIN = Path(
    os.environ.get("RA_EBIN", str(IMBOY_ROOT / "deps/ra/ebin"))
).resolve()


def run_cmd(args, env=None, timeout=120):
    merged = dict(os.environ)
    if env:
        merged.update(env)
    return subprocess.run(
        args, capture_output=True, text=True, env=merged, timeout=timeout
    )


class JournalNodeRekeyTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RA_EBIN / "ra_log_snapshot.beam").is_file():
            raise unittest.SkipTest(f"missing compiled ra_log_snapshot.beam in {RA_EBIN}")

    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="jnr-varlen-test-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)

    def make_store(self, old_node: str, name: str, bodies, cluster="imboy_journal"):
        """Build a single-member wal-v1 store using real dets + ra_log_snapshot."""
        store = self.tmp / name / "store"
        expected_dir = self.tmp / name / "expected"
        store.mkdir(parents=True)
        expected_dir.mkdir(parents=True)
        uid = "UIDVARLEN1"
        snap_dirs = []
        for i, body in enumerate(bodies):
            snap_dir = store / "ra" / uid / "snapshots" / str(100 + i)
            snap_dir.mkdir(parents=True)
            snap_dirs.append(snap_dir)
            (expected_dir / f"body-{i}.bin").write_bytes(body)

        # Erlang terms passed base64-encoded to avoid shell/quoting ambiguity.
        import base64

        old_b64 = base64.b64encode(old_node.encode()).decode()
        snap_dirs_erl = "[" + ",".join(f'"{str(d)}"' for d in snap_dirs) + "]"
        body_paths = [
            str(self.tmp / name / "expected" / f"body-{i}.bin")
            for i in range(len(bodies))
        ]
        paths_erl = "[" + ",".join(f'"{p}"' for p in body_paths) + "]"
        expr = f'''
            Dir = "{store}",
            Uid = <<"UIDVARLEN1">>,
            OldNode = binary_to_list(base64:decode("{old_b64}")),
            Cl = {cluster},
            OldA = list_to_atom(OldNode),
            Cfg = #{{id => {{Cl, OldA}}, cluster_name => Cl, uid => Uid,
                    initial_members => [{{Cl, OldA}}]}},
            ok = filelib:ensure_dir(filename:join([Dir, "ra", Uid, "config"])),
            ok = file:write_file(filename:join([Dir, "ra", Uid, "config"]),
                                 io_lib:format("~p.~n", [Cfg])),
            IdPath = filename:join([Dir, "identity", atom_to_list(Cl) ++ ".term"]),
            ok = filelib:ensure_dir(IdPath),
            ok = file:write_file(IdPath, term_to_binary(
                #{{schema_version => 1, server_id => {{Cl, OldA}},
                  cluster => Cl, uid => Uid, members => [OldA]}})),
            MetaPath = filename:join([Dir, "ra", "meta.dets"]),
            {{ok, M}} = dets:open_file(jnr_fixture, [{{file, MetaPath}}]),
            ok = dets:insert(M, {{Uid, #{{v => 1}}, {{Cl, OldA}}, 1}}),
            ok = dets:sync(M),
            ok = dets:close(M),
            ok = file:write_file(filename:join(Dir, ".imboy_journal_storage_format"),
                                 <<"wal-v1">>),
            BodyPaths = {paths_erl},
            SnapDirs = {snap_dirs_erl},
            lists:foreach(fun({{SnapDir, Idx}}) ->
                Bin = element(2, file:read_file(lists:nth(Idx, BodyPaths))),
                Meta = #{{index => Idx, term => 1,
                          cluster => #{{{{Cl, OldA}} => []}},
                          machine_version => 62}},
                {{ok, _}} = ra_log_snapshot:write(SnapDir, Meta, Bin, true)
            end, lists:zip(SnapDirs, lists:seq(1, length(SnapDirs)))),
            io:format("FIXTURE_OK~n"),
            init:stop().
        '''
        res = run_cmd(["erl", "-noshell", "-pa", str(RA_EBIN), "-eval", expr])
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertIn("FIXTURE_OK", res.stdout)
        return store, expected_dir, uid, cluster

    def run_tool(self, args, fault_before=None, fault_after=None):
        env = {}
        if fault_before is not None:
            env["JNR_FAULT_BEFORE"] = fault_before
        if fault_after is not None:
            env["JNR_FAULT_AFTER"] = fault_after
        return run_cmd(["escript", str(TOOL)] + [str(a) for a in args], env=env)

    def assert_snapshot_intact(self, store, expected_dir, count, expected_node, cluster="imboy_journal"):
        snap_dirs = sorted(
            str(p.parent)
            for p in (store / "ra" / "UIDVARLEN1" / "snapshots").glob("*/snapshot.dat")
        )
        self.assertEqual(len(snap_dirs), count)
        dirs_erl = "[" + ",".join(f'"{d}"' for d in snap_dirs) + "]"
        exp_erl = (
            "["
            + ",".join(
                f'"{expected_dir / f"body-{i}.bin"}"' for i in range(count)
            )
            + "]"
        )
        expr = f'''
            Cl = {cluster},
            NewA = list_to_atom("{expected_node}"),
            SnapDirs = {dirs_erl},
            ExpPaths = {exp_erl},
            lists:foreach(fun({{SnapDir, Idx}}) ->
                ok = ra_log_snapshot:validate(SnapDir),
                {{ok, Meta, MacState}} = ra_log_snapshot:recover(SnapDir),
                [{{Cl, NewA}}] = maps:keys(maps:get(cluster, Meta)),
                ExpBin = element(2, file:read_file(lists:nth(Idx, ExpPaths))),
                true = (MacState =:= ExpBin)
            end, lists:zip(SnapDirs, lists:seq(1, length(SnapDirs)))),
            io:format("SNAP_INTACT_OK~n"),
            init:stop().
        '''
        res = run_cmd(["erl", "-noshell", "-pa", str(RA_EBIN), "-eval", expr])
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertIn("SNAP_INTACT_OK", res.stdout)
        # Cross-check tool strict verify on the full data directory.
        v = self.run_tool(["verify", store, expected_node])
        self.assertEqual(v.returncode, 0, v.stdout + v.stderr)
        self.assertIn("VERIFY_OK", v.stdout)

    def test_equal_length_with_rasn_inplace_still_works(self):
        """Characterization: equal-length path keeps working unchanged."""
        old = "prod_aaaaaaaaa@127.0.0.1"
        new = "prod_bbbbbbbbb@127.0.0.1"
        store, exp_dir, _, cl = self.make_store(old, "eq", [b"x" * 4096])
        r = self.run_tool(["apply", store, new])
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assert_snapshot_intact(store, exp_dir, 1, new, cl)

    def test_varlen_shorter_to_longer_with_rasn_and_large_body(self):
        old = "old1@127.0.0.1"  # 15 chars
        new = "prod_1f21788dd@127.0.0.1"  # 24 chars
        body = os.urandom(9 * 1024 * 1024 + 777)  # crosses 8 MiB CRC chunk boundary
        body2 = os.urandom(4096)
        store, exp_dir, _, cl = self.make_store(old, "short2long", [body, body2])

        pf = self.run_tool(["preflight", store, new])
        self.assertEqual(pf.returncode, 0, pf.stdout + pf.stderr)
        self.assertIn("PREFLIGHT_OK", pf.stdout)

        plan = self.run_tool(["plan", store, new])
        self.assertEqual(plan.returncode, 0, plan.stdout + plan.stderr)

        r = self.run_tool(["apply", store, new])
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("APPLY_OK", r.stdout)
        self.assert_snapshot_intact(store, exp_dir, 2, new, cl)
        st = self.run_tool(["status", store])
        self.assertIn("REKEY_TXN=COMPLETE", st.stdout)

    def test_varlen_longer_to_shorter_with_rasn(self):
        old = "legacy_long_journal_member_name_001122334455@127.0.0.1"
        new = "jnl2@127.0.0.1"
        body = os.urandom(2 * 1024 * 1024 + 13)
        store, exp_dir, _, cl = self.make_store(old, "long2short", [body])
        r = self.run_tool(["apply", store, new])
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("APPLY_OK", r.stdout)
        self.assert_snapshot_intact(store, exp_dir, 1, new, cl)
        # Reverse rekey (back to longer old name) must also succeed on same dir.
        rev = self.run_tool(["reverse-rekey", store, old])
        self.assertEqual(rev.returncode, 0, rev.stdout + rev.stderr)
        self.assert_snapshot_intact(store, exp_dir, 1, old, cl)

    def test_varlen_crash_mid_dat_write_then_resume(self):
        old = "n1@127.0.0.1"
        new = "prod_deadbeef01@127.0.0.1"
        store, exp_dir, _, cl = self.make_store(
            old, "crash-mid", [os.urandom(5 * 1024 * 1024), os.urandom(1024 * 1024)]
        )
        crash = self.run_tool(
            ["apply", store, new], fault_after="dat:/ra/UIDVARLEN1/snapshots/100/snapshot.dat:pwrite"
        )
        self.assertEqual(crash.returncode, 9, crash.stdout + crash.stderr)
        st = self.run_tool(["status", store])
        self.assertIn("REKEY_TXN=INCOMPLETE", st.stdout)
        v = self.run_tool(["verify", store, new])
        self.assertNotEqual(v.returncode, 0)

        res = self.run_tool(["resume", store])
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertIn("RESUME_OK", res.stdout)
        self.assert_snapshot_intact(store, exp_dir, 2, new, cl)
        st2 = self.run_tool(["status", store])
        self.assertIn("REKEY_TXN=COMPLETE", st2.stdout)

    def test_varlen_crash_before_meta_dets_then_resume(self):
        """Crash when all .dat files may already be New but meta.dets is still Old."""
        old = "jnl_old@127.0.0.1"
        new = "dedicated_journal_member_name@127.0.0.1"
        store, exp_dir, _, cl = self.make_store(
            old, "crash-before-dets", [os.urandom(1024 * 1024 + 99)]
        )
        crash = self.run_tool(
            ["apply", store, new], fault_before="meta_dets:insert"
        )
        self.assertEqual(crash.returncode, 9, crash.stdout + crash.stderr)
        st = self.run_tool(["status", store])
        self.assertIn("REKEY_TXN=INCOMPLETE", st.stdout)

        res = self.run_tool(["resume", store])
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertIn("RESUME_OK", res.stdout)
        self.assert_snapshot_intact(store, exp_dir, 1, new, cl)

    def test_node_name_length_over_128_up_to_255_accepted(self):
        # 245 + len("@127.0.0.1")=10 => 255 chars total (BEAM atom physical limit).
        old = "a" * 150 + "@127.0.0.1"  # 160 chars, > old 128 soft cap
        new = "b" * 245 + "@127.0.0.1"  # 255 chars
        store, exp_dir, _, cl = self.make_store(old, "long-names", [os.urandom(8192)])
        r = self.run_tool(["apply", store, new])
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assert_snapshot_intact(store, exp_dir, 1, new, cl)

    def test_varlen_preserves_snapshot_file_mode(self):
        old = "m1@127.0.0.1"
        new = "journal_mode_preserve_test@127.0.0.1"
        store, exp_dir, _, cl = self.make_store(old, "mode-keep", [os.urandom(32768)])
        dat = store / "ra" / "UIDVARLEN1" / "snapshots" / "100" / "snapshot.dat"
        os.chmod(dat, 0o640)
        r = self.run_tool(["apply", store, new])
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(dat.stat().st_mode & 0o7777, 0o640)
        self.assert_snapshot_intact(store, exp_dir, 1, new, cl)
        rev = self.run_tool(["reverse-rekey", store, old])
        self.assertEqual(rev.returncode, 0, rev.stdout + rev.stderr)
        self.assertEqual(dat.stat().st_mode & 0o7777, 0o640)

    def test_node_name_length_256_still_refused(self):
        old = "a" * 10 + "@127.0.0.1"
        too_long = "b" * 246 + "@127.0.0.1"  # 256 chars > 255 atom limit
        store, _, _, _ = self.make_store(old, "over-255", [os.urandom(4096)])
        r = self.run_tool(["apply", store, too_long])
        self.assertEqual(r.returncode, 3, r.stdout + r.stderr)
        self.assertIn("invalid_node_name", r.stdout)

    def _fake_df_env(self, script_body: str):
        fake_bin = self.tmp / ("fake-df-" + os.urandom(4).hex())
        fake_bin.mkdir(parents=True)
        df = fake_bin / "df"
        df.write_text("#!/bin/sh\n" + script_body + "\n")
        df.chmod(0o755)
        return {"PATH": str(fake_bin) + os.pathsep + os.environ.get("PATH", "")}

    def test_varlen_insufficient_disk_space_refused_before_mutation(self):
        old = "oldnode@127.0.0.1"
        new = "prod_123456789@127.0.0.1"
        store, _, _, cl = self.make_store(old, "low-disk", [os.urandom(64 * 1024)])
        env = self._fake_df_env(
            "echo 'Filesystem 1024-blocks Used Available Capacity Mounted on'\n"
            "echo 'fake 1000 999 1 99% /data'"
        )
        for sub in ("preflight", "apply"):
            r = run_cmd(
                ["escript", str(TOOL), sub, str(store), new],
                env=env,
            )
            self.assertEqual(r.returncode, 3, r.stdout + r.stderr)
            self.assertIn("insufficient_disk_space_for_varlen_rekey", r.stdout)
        # Store must still be completely bound to old node (no mutation on refusal).
        v = self.run_tool(["verify", store, old])
        self.assertEqual(v.returncode, 0, v.stdout + v.stderr)
        self.assertIn("VERIFY_OK", v.stdout)

    def test_varlen_df_failure_and_bad_output_refused_fail_closed(self):
        old = "oldnode@127.0.0.1"
        new = "prod_123456789@127.0.0.1"
        store, _, _, _ = self.make_store(old, "bad-df", [os.urandom(8192)])
        fail_env = self._fake_df_env("echo boom >&2; exit 7")
        r1 = run_cmd(["escript", str(TOOL), "preflight", str(store), new], env=fail_env)
        self.assertEqual(r1.returncode, 3, r1.stdout + r1.stderr)
        self.assertIn("disk_free_space_unverifiable", r1.stdout)
        self.assertIn("df_exit_nonzero", r1.stdout)

        garbage_env = self._fake_df_env("echo 'not-a-df-table'")
        r2 = run_cmd(["escript", str(TOOL), "preflight", str(store), new], env=garbage_env)
        self.assertEqual(r2.returncode, 3, r2.stdout + r2.stderr)
        self.assertIn("disk_free_space_unverifiable", r2.stdout)

    def test_varlen_corrupt_target_after_crash_refuses_resume(self):
        old = "oldnode@127.0.0.1"
        new = "much_longer_journal_member_name@127.0.0.1"
        store, _, _, _ = self.make_store(old, "tampered-resume", [os.urandom(65536)])
        crash = self.run_tool(
            ["apply", store, new], fault_before="meta_dets:insert"
        )
        self.assertEqual(crash.returncode, 9, crash.stdout + crash.stderr)
        # Tamper target header (valid file size, wrong header bytes -> unknown state).
        dat = store / "ra" / "UIDVARLEN1" / "snapshots" / "100" / "snapshot.dat"
        raw = bytearray(dat.read_bytes())
        raw[5] ^= 0xFF  # flip a byte in stored CRC field
        dat.write_bytes(bytes(raw))

        res = self.run_tool(["resume", store])
        self.assertEqual(res.returncode, 3, res.stdout + res.stderr)
        self.assertIn("backup_target_unknown_state", res.stdout)


if __name__ == "__main__":
    unittest.main(verbosity=2)
