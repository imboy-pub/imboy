import importlib.util,json,os,tempfile,unittest
from pathlib import Path
ROOT=Path(__file__).resolve().parents[2]
def load():
 s=importlib.util.spec_from_file_location('producer',ROOT/'scripts/ci/receipt_producer.py');m=importlib.util.module_from_spec(s);s.loader.exec_module(m);return m
class ReceiptProducerTests(unittest.TestCase):
 def test_main_schedule_receipt_is_bound_to_artifact_and_commit(self):
  m=load()
  with tempfile.TemporaryDirectory() as d:
   p=Path(d);(p/'artifact').write_text('report');(p/'workflow').write_text('workflow');old=dict(os.environ)
   try:
    os.environ.update({'CI_JOB_STATUS':'success','GITHUB_SHA':'a'*40,'GITHUB_RUN_ID':'123','GITHUB_EVENT_NAME':'schedule','GITHUB_REF':'refs/heads/main'})
    import contextlib,io
    m.sys.argv=['producer','--scope','impact-analysis','--artifact',str(p/'artifact'),'--workflow',str(p/'workflow'),'--toolchain','python3','--output',str(p/'receipt')]
    with contextlib.redirect_stdout(io.StringIO()):m.main()
    r=json.loads((p/'receipt').read_text());self.assertEqual('inherited-from-trusted-main',r['provenance']);self.assertEqual('a'*40,r['source_commit']);self.assertEqual(m.file_sha(p/'artifact'),r['artifact_digest'])
   finally:os.environ.clear();os.environ.update(old)
 def test_pr_receipt_is_not_trusted_for_inheritance(self):
  m=load()
  with tempfile.TemporaryDirectory() as d:
   p=Path(d);(p/'artifact').write_text('report');(p/'workflow').write_text('workflow');old=dict(os.environ)
   try:
    os.environ.update({'CI_JOB_STATUS':'success','GITHUB_SHA':'b'*40,'GITHUB_RUN_ID':'123','GITHUB_EVENT_NAME':'pull_request','GITHUB_REF':'refs/pull/1/merge'})
    import contextlib,io
    m.sys.argv=['producer','--scope','impact-analysis','--artifact',str(p/'artifact'),'--workflow',str(p/'workflow'),'--toolchain','python3','--output',str(p/'receipt')]
    with contextlib.redirect_stdout(io.StringIO()):m.main()
    self.assertEqual('untrusted-pr',json.loads((p/'receipt').read_text())['provenance'])
   finally:os.environ.clear();os.environ.update(old)
 def test_failure_cannot_issue_pass_receipt(self):
  m=load()
  with tempfile.TemporaryDirectory() as d:
   p=Path(d);(p/'artifact').write_text('report');(p/'workflow').write_text('workflow');old=dict(os.environ)
   try:
    os.environ.update({'CI_JOB_STATUS':'failure','GITHUB_SHA':'c'*40,'GITHUB_RUN_ID':'123'})
    import contextlib,io
    m.sys.argv=['producer','--scope','x','--artifact',str(p/'artifact'),'--workflow',str(p/'workflow'),'--toolchain','python3']
    with contextlib.redirect_stderr(io.StringIO()):
     with self.assertRaises(SystemExit):m.main()
   finally:os.environ.clear();os.environ.update(old)
if __name__=='__main__':unittest.main()
