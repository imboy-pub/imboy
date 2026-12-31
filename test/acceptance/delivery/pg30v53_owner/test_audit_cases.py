"""Offline fail-closed checks; no native ownership status is minted by these tests."""
import csv
import hashlib
import json
import tempfile
import sys
import unittest
from unittest.mock import patch
import fixture_pause
from pathlib import Path
import audit_cases
import check_rebuilt_identity

class AuditTests(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        root=Path(self.tmp.name)
        self.blue=root/"blue";self.green=root/"green";self.logs=root/"logs";self.logs.mkdir()
        for rel in (self.blue,self.green):
            for prefix,modules in (("imboy",audit_cases.APP_MODULES),("imboy_journal",audit_cases.JOURNAL_MODULES|audit_cases.CLIENT_JOURNAL_MODULES)):
                directory=rel/"lib"/(prefix+"-test")/"ebin";directory.mkdir(parents=True)
                for mod in modules:(directory/(mod+".beam")).write_text(f"{rel.name}:{mod}")
        self.expected={"blue":dict(audit_cases.expected_modules(self.blue,audit_cases.APP_MODULES,"imboy"),**audit_cases.expected_modules(self.blue,audit_cases.CLIENT_JOURNAL_MODULES,"imboy_journal")),
                       "green":dict(audit_cases.expected_modules(self.green,audit_cases.APP_MODULES,"imboy"),**audit_cases.expected_modules(self.green,audit_cases.CLIENT_JOURNAL_MODULES,"imboy_journal")),
                       "journal":audit_cases.expected_modules(self.blue,audit_cases.JOURNAL_MODULES,"imboy_journal")}
        self.manifest={"probe":{"scope":[f"OWN-{i:02}" for i in range(1,17)],"required_finish":"^FINISH ok$"}}
        self.log=self.logs/"probe.log"
        self.rows=root/"cases.tsv"
        self.identical={"verdict":"IDENTICAL_ARTIFACT_DIGESTS","matched":{"blue_manifest":True,"green_manifest":True,"blue_archive":True}}
        self.write_good()
    def write_good(self):
        self.log.write_text("PG_BINDING database=imboy_pg30_isolated system_identifier=123456 migration=413 vector=OK\n"+"".join(f"BINDING slot={slot} module={mod} sha256={value}\n" for slot,mods in self.expected.items() for mod,value in mods.items())+"FINISH ok\n")
        self.write_rows()
    def write_rows(self,status="PASS",rc="0"):
        self.rows.write_text(f"case\texit\tstatus\tlog_sha256\nprobe\t{rc}\t{status}\t{audit_cases.digest(self.log)}\n")
    def run_audit(self,identity=None):
        return audit_cases.audit(self.manifest,self.rows,self.logs,identity or self.identical,self.blue,self.green)
    def test_all_bindings_positive(self):
        self.assertEqual(self.run_audit()["verdict"],"NATIVE_OWN_EXACT_C17_ARTIFACT_PASS")
    def test_unified_head_414_binding_positive(self):
        self.log.write_text("PG_BINDING database=imboy_pg30_isolated system_identifier=654321 migration=414 vector=OK\n"+"".join(f"BINDING slot={slot} module={mod} sha256={value}\n" for slot,mods in self.expected.items() for mod,value in mods.items())+"FINISH ok\n")
        self.write_rows()
        self.assertEqual(self.run_audit()["verdict"],"NATIVE_OWN_EXACT_C17_ARTIFACT_PASS")
    def test_missing_binding(self):
        self.log.write_text(self.log.read_text().split("\n",1)[1]);self.write_rows()
        self.assertEqual(self.run_audit()["verdict"],"HOLD")
    def test_missing_beam_binding(self):
        lines=self.log.read_text().splitlines()
        self.log.write_text("\n".join(lines[:1]+lines[2:])+"\n");self.write_rows()
        self.assertEqual(self.run_audit()["verdict"],"HOLD")
    def test_changed_hash(self):
        self.log.write_text("tampered\n")
        with self.assertRaises(ValueError):self.run_audit()
    def test_different_artifact_identity(self):
        got=self.run_audit({"verdict":"DIFFERENT_ARTIFACTS","matched":{}})
        self.assertEqual(got["native_ownership"],"PASS");self.assertEqual(got["verdict"],"HOLD")
    def test_case_nonzero(self):
        self.write_rows("PASS","2")
        self.assertEqual(self.run_audit()["verdict"],"HOLD")
    def test_missing_case(self):
        self.rows.write_text("case\texit\tstatus\tlog_sha256\n")
        with self.assertRaises(ValueError):self.run_audit()
    def test_missing_actual_archive_not_identity(self):
        with self.assertRaises(ValueError):check_rebuilt_identity.digest(self.blue/"missing")
    def test_wrong_loaded_beam(self):
        text=self.log.read_text()
        value=next(iter(self.expected["blue"].values()))
        self.log.write_text(text.replace(value,"0"*64,1));self.write_rows()
        self.assertEqual(self.run_audit()["verdict"],"HOLD")

class PauseGuardTests(unittest.TestCase):
    def test_wrong_owned_root_never_signals(self):
        with tempfile.TemporaryDirectory() as tmp:
            data=Path(tmp)
            (data/"postmaster.pid").write_text("55\n")
            with patch.object(sys,"argv",["fixture_pause.py","pause",str(data),sys.executable,"56",str(data/"receipt")]), patch.object(fixture_pause.os,"kill") as kill:
                with self.assertRaises(ValueError):fixture_pause.main()
                kill.assert_not_called()

    def test_resume_refuses_reused_pid(self):
        with tempfile.TemporaryDirectory() as tmp:
            data=Path(tmp); receipt=data/"receipt"
            receipt.write_text("56 123\n57 123\n")
            exe=Path("/bin/false")
            def observed(pid):
                return (0,"123" if pid==56 else "other-start",exe)
            with patch.object(sys,"argv",["fixture_pause.py","resume",str(data),str(exe),"56",str(receipt)]), patch.object(fixture_pause,"exact_root",return_value=exe), patch.object(fixture_pause,"proc",side_effect=observed), patch.object(fixture_pause.os,"kill") as kill:
                fixture_pause.main()
                kill.assert_called_once_with(56,fixture_pause.signal.SIGCONT)

if __name__=="__main__":
    unittest.main()
