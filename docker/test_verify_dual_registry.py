#!/usr/bin/env python3
"""Offline behavioral tests for the four-image dual-registry verifier."""
import json, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / 'scripts/release/verify_dual_registry.sh'
VERSION = '2.4.0-rc.1'
COMPONENTS = ('backend', 'pg18', 'admin', 'widget')
MOCK = r'''#!/usr/bin/env python3
import os, sys
a = sys.argv[1:]
if a[:3] != ['buildx','imagetools','inspect'] or len(a) != 6 or a[4] != '--format' or a[5] != '{{.Manifest.Digest}}': sys.exit(90)
ref = a[3]
if not ref.endswith(':' + os.environ['TEST_VERSION']): sys.exit(91)
component = ref.rsplit('/',1)[-1].split(':',1)[0].removeprefix('imboy-')
if component not in ('backend','pg18','admin','widget'): sys.exit(92)
i = ('backend','pg18','admin','widget').index(component) + 1
digest = 'sha256:' + format(i,'064x')
if os.environ.get('TEST_SCENARIO') == 'mismatch' and ref.startswith('docker.io/') and component == 'widget': digest = 'sha256:' + 'f'*64
if os.environ.get('TEST_SCENARIO') == 'missing' and ref.startswith('docker.io/') and component == 'admin': print('manifest unknown',file=sys.stderr); sys.exit(1)
print(digest)
'''
class VerifyDualRegistryTest(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory(); self.addCleanup(self.tmp.cleanup); self.root=Path(self.tmp.name)
  (self.root/'scripts/release').mkdir(parents=True); (self.root/'bin').mkdir()
  shutil.copy2(SCRIPT,self.root/'scripts/release/verify_dual_registry.sh')
  (self.root/'VERSION').write_text(VERSION+'\n')
  d=self.root/'bin/docker'; d.write_text(MOCK); d.chmod(0o755)
  self.receipt=self.root/'receipt.json'
  self.env=dict(os.environ,PATH=str(self.root/'bin')+os.pathsep+os.environ['PATH'],TEST_VERSION=VERSION,TEST_SCENARIO='',IMBOY_DUAL_REGISTRY_RECEIPT=str(self.receipt))
 def run_script(self,version=VERSION,scenario='',success=True):
  r=subprocess.run(['bash',str(self.root/'scripts/release/verify_dual_registry.sh'),version],env=dict(self.env,TEST_SCENARIO=scenario),capture_output=True,text=True)
  self.assertEqual(r.returncode==0,success,r.stdout+r.stderr); return r
 def test_four_matching_digests_emit_receipt(self):
  r=self.run_script(); self.assertIn('PASS all four',r.stdout); p=json.loads(self.receipt.read_text()); self.assertTrue(p['all_digests_match']); self.assertEqual([x['component'] for x in p['images']],list(COMPONENTS)); self.assertEqual(len(p['images']),4)
 def test_digest_mismatch_fails_without_receipt(self):
  self.run_script(scenario='mismatch',success=False); self.assertFalse(self.receipt.exists())
 def test_missing_hub_image_fails_without_receipt(self):
  self.run_script(scenario='missing',success=False); self.assertFalse(self.receipt.exists())
 def test_invalid_version_fails_before_registry_access(self):
  r=self.run_script(version='latest',success=False); self.assertIn('invalid semver',r.stderr); self.assertFalse(self.receipt.exists())
 def test_checkout_version_mismatch_fails(self):
  r=self.run_script(version='2.4.1',success=False); self.assertIn('checked-out release VERSION mismatch',r.stderr); self.assertFalse(self.receipt.exists())
 def test_verify_workflow_keeps_receipt_path_and_version_in_one_env_block(self):
  workflow=(ROOT/'.github/workflows/verify-dockerhub.yml').read_text(encoding='utf-8')
  step=workflow.split('      - name: Verify all four production tags and create receipt',1)[1]
  step=step.split('      - uses: actions/upload-artifact@',1)[0]
  self.assertEqual(step.count('        env:'),1)
  self.assertIn('          IMBOY_DUAL_REGISTRY_RECEIPT: ${{ runner.temp }}/dual-registry-receipt.json',step)
  self.assertIn('          VERSION: ${{ inputs.version }}',step)
  self.assertIn('        run: bash scripts/release/verify_dual_registry.sh "$VERSION"',step)

if __name__=='__main__': unittest.main(verbosity=2)
