#!/usr/bin/env python3
"""Security regression tests for release evidence bundle extraction."""
import io
import json
from pathlib import Path
import subprocess
import tarfile
import tempfile
import unittest
ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / 'scripts/release/prepare_release_evidence_bundle.py'
class EvidenceBundleTest(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory(); self.addCleanup(self.tmp.cleanup); self.root=Path(self.tmp.name)
  self.archive=self.root/'bundle.tar.gz'; self.destination=self.root/'out'
 def write_bundle(self,members):
  with tarfile.open(self.archive,'w:gz') as tar:
   for name,kind,data in members:
    info=tarfile.TarInfo(name)
    if kind=='file': info.size=len(data); tar.addfile(info,io.BytesIO(data))
    elif kind=='symlink': info.type=tarfile.SYMTYPE; info.linkname=data.decode(); tar.addfile(info)
 def run_unpack(self,success):
  r=subprocess.run(['python3',str(SCRIPT),str(self.archive),str(self.destination)],capture_output=True,text=True)
  self.assertEqual(r.returncode==0,success,r.stdout+r.stderr); return r
 def test_valid_bundle_extracts_evidence_and_attachment(self):
  self.write_bundle([('release-evidence.json','file',b'{"schema_version":1}'),('attachments/review.txt','file',b'reviewed')])
  r=self.run_unpack(True); self.assertTrue(Path(r.stdout.strip()).is_file()); self.assertEqual((self.destination/'attachments/review.txt').read_bytes(),b'reviewed')
 def test_path_traversal_is_rejected(self):
  self.write_bundle([('../escape.txt','file',b'no')]); self.run_unpack(False); self.assertFalse((self.root/'escape.txt').exists())
 def test_symlink_is_rejected(self):
  self.write_bundle([('release-evidence.json','file',b'{"schema_version":1}'),('attachments/link','symlink',b'../../outside')]); self.run_unpack(False)
 def test_missing_evidence_json_is_rejected(self):
  self.write_bundle([('attachments/review.txt','file',b'reviewed')]); self.run_unpack(False)
 def test_invalid_evidence_schema_is_rejected(self):
  self.write_bundle([('release-evidence.json','file',b'{"schema_version":2}')]); self.run_unpack(False)
 def test_repository_template_is_rejected_by_production_evidence_validator(self):
  validator=ROOT/'scripts/release/validation/validate_release_evidence.py'
  template=ROOT/'docs/release/release-evidence.template.json'
  refs=['ghcr.io/imboy-pub/imboy-backend@sha256:REPLACE_WITH_64_HEX',
        'ghcr.io/imboy-pub/imboy-admin@sha256:REPLACE_WITH_64_HEX',
        'ghcr.io/imboy-pub/imboy-widget@sha256:REPLACE_WITH_64_HEX',
        'ghcr.io/imboy-pub/imboy-pg18@sha256:REPLACE_WITH_64_HEX']
  # Satisfy the new public-disclosure gate in this isolated fixture so this
  # test continues to prove that the untouched PENDING review template is rejected.
  evidence=json.loads(template.read_text(encoding='utf-8'))
  evidence['public_disclosure']={'status':'APPROVED','reviewer':'test-reviewer',
                                 'approved_on':'2026-12-05',
                                 'scope':'Synthetic fixture only; no real evidence is published'}
  candidate=self.root/'release-evidence.json'
  candidate.write_text(json.dumps(evidence),encoding='utf-8')
  result=subprocess.run(['python3',str(validator),str(candidate),'REPLACE_WITH_VERSION',*refs],
                        capture_output=True,text=True)
  self.assertNotEqual(result.returncode,0)
  self.assertIn('review pending or expired',result.stderr)
if __name__=='__main__': unittest.main(verbosity=2)
