#!/usr/bin/env python3
"""Create a provenance-bound receipt for one successfully produced CI artifact."""
import argparse, datetime, hashlib, json, os, re, subprocess, sys
from pathlib import Path
SHA=re.compile(r'^[0-9a-f]{40}$')
def file_sha(path):
 h=hashlib.sha256()
 with open(path,'rb') as f:
  for chunk in iter(lambda:f.read(1024*1024),b''): h.update(chunk)
 return 'sha256:'+h.hexdigest()
def main():
 p=argparse.ArgumentParser();p.add_argument('--scope',required=True);p.add_argument('--artifact',required=True);p.add_argument('--workflow',required=True);p.add_argument('--toolchain',required=True);p.add_argument('--output',default='ci-receipt.json');p.add_argument('--input',action='append',default=[]);a=p.parse_args()
 status=os.getenv('CI_JOB_STATUS','success'); commit=os.getenv('GITHUB_SHA',''); run=os.getenv('GITHUB_RUN_ID',''); event=os.getenv('GITHUB_EVENT_NAME',''); ref=os.getenv('GITHUB_REF','')
 if status!='success': raise SystemExit('refusing to issue PASS receipt for non-success job')
 if not SHA.fullmatch(commit): raise SystemExit('invalid or missing GITHUB_SHA')
 if not run.isdigit(): raise SystemExit('invalid or missing GITHUB_RUN_ID')
 artifact=Path(a.artifact); workflow=Path(a.workflow)
 if not artifact.is_file() or not workflow.is_file(): raise SystemExit('artifact/workflow input missing')
 input_hash=hashlib.sha256()
 for name in sorted(set(a.input+[str(workflow)])):
  path=Path(name)
  if not path.is_file(): raise SystemExit('missing fingerprint input: '+name)
  input_hash.update(name.encode()+b'\\0'+bytes.fromhex(file_sha(path).split(':',1)[1]))
 provenance='inherited-from-trusted-main' if event in {'push','schedule','workflow_dispatch'} and ref=='refs/heads/main' else 'untrusted-pr'
 now=datetime.datetime.now(datetime.timezone.utc)
 receipt={'schema_version':1,'scope':a.scope,'status':'PASS','input_fingerprint':'sha256:'+input_hash.hexdigest(),'workflow_fingerprint':file_sha(workflow),'toolchain':a.toolchain,'source_commit':commit,'run_id':run,'artifact_digest':file_sha(artifact),'artifact_path':str(artifact),'provenance':provenance,'event':event,'ref':ref,'created_at':now.isoformat(),'expires_at':(now+datetime.timedelta(days=30)).isoformat()}
 Path(a.output).write_text(json.dumps(receipt,indent=2)+'\\n');print(json.dumps(receipt,indent=2))
if __name__=='__main__':main()
