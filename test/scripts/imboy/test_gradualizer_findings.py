"""Pure classifier/metadata fixture regression; never runs full analyzer."""
import contextlib
import importlib.util
import io
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import types
import unittest
from unittest.mock import patch

ROOT=Path(__file__).resolve().parents[3]
SPEC=importlib.util.spec_from_file_location('gradualizer_findings',ROOT/'.qa/gradualizer-findings.py')
G=importlib.util.module_from_spec(SPEC);SPEC.loader.exec_module(G)
SOURCE='src/main.erl'; TEXT='-module(main).\nf() -> bad.\ng() -> ok.\n'
D1=f'{SOURCE}:2:8: Expected ok but found bad\n\nf() -> bad.\n       ^^^\n'
D2=D1.replace('Expected ok but found bad','Expected number but found bad')
EXC='escript: exception error: no function clause matching\n    gradualizer_lib:pick_value(none, env)\n'

class Fixture(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory();self.root=Path(self.tmp.name);self.repo=self.root/'repo';self.repo.mkdir();(self.repo/'src').mkdir();(self.repo/SOURCE).write_text(TEXT)
        for a in [('init','-q'),('add','src'),('-c','user.name=Fixture','-c','user.email=fixture@invalid','commit','-qm','fixture')]:subprocess.run(['git','-C',str(self.repo),*a],check=True)
        self.run=self.root/'run';self.run.mkdir();(self.run/'logs').mkdir();self.outer=self.root/'outer.log';self.baseline=self.root/'baseline.json'
        self.profile=dict(pin=G.PIN,tool_source_sha256='a'*64,extra_specs_sha256='b'*64,otp='28',erts='16.4',architecture='aarch64-unknown-linux-gnu',os='Linux',cli=G.CLI_PROFILE,tool_build_flags=G.TOOL_FLAGS)
        rev,tree=G.clean_revision(self.repo)
        self.context=dict(schema=1,profile=self.profile,revision=rev,tree=tree,cli_args=['-pa','ebin','-I','include'],tool_binary_sha256='c'*64,deps_source_sha256='d'*64,deps_beams_sha256='e'*64,app_beams_sha256='f'*64,deps_pin_sha256='0'*64,tool_build_sha256='2'*64,dependency_provenance_sha256='3'*64)
        self.mock=patch.object(G,'audit_context',return_value=self.context);self.mock.start()
    def tearDown(self):self.mock.stop();self.tmp.cleanup()
    def write_run(self,body,rc=1,budget=9999):
        (self.run/'logs/main.log').write_text(body);(self.run/'roster.txt').write_text(SOURCE+'\n');(self.run/'status.tsv').write_text(f'{SOURCE}\t{rc}\n')
        sm=(f'❌ {SOURCE}\n' if rc else '')+f'== gradualize-audit: modules=1 failing={int(bool(rc))} budget={budget}\n';(self.run/'summary.txt').write_text(sm);self.outer.write_text(sm)
        meta=dict(self.context,source_sha256=G.digest(G.encode(G.manifest(self.repo,[SOURCE]))),roster_sha256=G.sha_file(self.run/'roster.txt'),status_sha256=G.sha_file(self.run/'status.tsv'),summary_sha256=G.sha_file(self.run/'summary.txt'),logs_sha256=G.digest(G.encode(G.manifest(self.run/'logs',['main.log']))),budget=budget,failed=int(bool(rc)),modules=1)
        (self.run/'run.json').write_text(json.dumps(meta))
    def enroll_fixture(self,policy='block'):
        meta,counts,raw=G.snapshot(self.repo,self.run,self.outer);rows=[]
        for (kind,p,anchor,anchor_sha,h),n in sorted(counts.items()):
            key=kind,p,anchor,anchor_sha,h;rows.append(dict(kind=kind,path=p,anchor=anchor,anchor_sha256=anchor_sha,diagnostic_sha256=h,raw_sha256=sorted(raw[key]),count=n,disposition={'type':'reviewed_inherited_type','include':'reviewed_include_warning','exception':'reviewed_tool_not_analyzed'}[kind]))
        self.base=dict(schema=1,unregistered_policy='block',profiles=[dict(profile=self.profile,canonical_revision=meta['revision'],canonical_tree=meta['tree'],receipt_sha256='1'*64,run_sha256=G.sha_file(self.run/'run.json'),exception_policy=policy,findings=rows)])
        self.baseline.write_text(json.dumps(self.base))
    def classify(self,gate_rc=0):
        args=types.SimpleNamespace(repo=self.repo,audit_dir=self.run,log=self.outer,baseline=self.baseline,gate_rc=gate_rc,gh_output=None);out=io.StringIO()
        with contextlib.redirect_stdout(out):result=G.classify(args)
        return result,out.getvalue()
    def test_source_context_encoding_is_reversible_and_exact(self):
        source='-module(main).\nf() ->\n    %% 消息测试\n    bad.\n'
        body='    %% 消息测试\n    bad.\n    ^^^'
        header=f'{SOURCE}:4:5: Expected ok but found bad\n\n'
        original=header+body
        encoded=header+body.encode('utf8').decode('latin1')
        self.assertEqual(G.anchor(SOURCE,source,'type',original),G.anchor(SOURCE,source,'type',encoded))
        # Original raw document remains distinct, diagnostic types and source
        # context changes must not be hidden by the encoding adapter.
        self.assertNotEqual(G.digest(original.encode()),G.digest(encoded.encode()))
        self.assertNotEqual(G.anchor(SOURCE,source,'type',original),G.anchor(SOURCE,source,'type',encoded.replace('found bad','found new')))
        self.assertNotEqual(G.anchor(SOURCE,source,'type',original),G.anchor(SOURCE,source,'type',(header+body.replace('测试','改变').encode('utf8').decode('latin1'))))
        log=self.root/'encoding.log';log.write_text(encoded+'\n')
        self.assertEqual([('type',encoded)],G.findings(log,SOURCE))
        multi='    %% 消息测试\n    ^^^\n\n    bad.\n    ^^^'
        self.assertEqual(G.anchor(SOURCE,source,'type',header+multi),G.anchor(SOURCE,source,'type',header+multi.encode('utf8').decode('latin1')))
        self.assertNotEqual(G.anchor(SOURCE,source,'type',header+multi),G.anchor(SOURCE,source,'type',header+multi.encode('utf8').decode('latin1').replace('^^^','^^')))

    def test_following_spec_not_part_of_current_function(self):
        source='-module(main).\n-spec f() -> atom().\nf() -> bad.\n\n%% next old\n-spec g() -> atom().\ng() -> ok.\n'
        changed=source.replace('%% next old\n-spec g() -> atom().','%% next rewritten\n-spec g() ->\n    atom() | integer().')
        diagnostic=f'{SOURCE}:3:8: Expected ok but found bad\n\nf() -> bad.\n       ^^^'
        self.assertEqual(G.anchor(SOURCE,source,'type',diagnostic),G.anchor(SOURCE,changed,'type',diagnostic))
        self.assertNotEqual(G.anchor(SOURCE,source,'type',diagnostic),G.anchor(SOURCE,changed.replace('f() -> bad.','f() -> new.'),'type',diagnostic))

    def test_same_module_new_changed_and_multiple_block(self):
        self.write_run(D1);self.enroll_fixture();self.assertIn('NEW=0 KNOWN=1',self.classify()[1]);self.assertEqual(0,self.classify()[0])
        self.write_run(D2);self.assertIn('NEW=1',self.classify()[1]);self.assertEqual(1,self.classify()[0])
        self.write_run(D1+D1);self.assertIn('NEW=1 KNOWN=1',self.classify()[1]);self.assertEqual(1,self.classify()[0])
    def test_fixed_and_budget(self):
        self.write_run(D1);self.enroll_fixture();self.write_run('',0);self.assertIn('FIXED=1',self.classify()[1]);self.assertEqual(0,self.classify()[0])
        self.write_run(D1,budget=0);self.assertEqual(1,self.classify(1)[0]);self.assertIn('BUDGET_FAILURE',self.classify(1)[1])
    def test_reviewed_exception_not_analyzed(self):
        self.write_run(EXC);self.enroll_fixture();self.assertEqual(1,self.classify()[0]);self.assertIn('TOOL_EXCEPTION',self.classify()[1])
        self.enroll_fixture('reviewed_known_not_analyzed');result,out=self.classify();self.assertEqual(0,result);self.assertIn('KNOWN_TOOL_DEBT',out);self.assertIn('TOOL_NOT_ANALYZED=1',out);self.assertNotIn('VERDICT=PASS',out)
        self.write_run(EXC.replace('none','different'));self.assertEqual(1,self.classify()[0]);self.assertIn('NEW_FAILURE',self.classify()[1])
    def test_missing_and_malformed_log(self):
        self.write_run(D1);self.enroll_fixture();(self.run/'logs/main.log').unlink()
        with self.assertRaises(ValueError):self.classify()
        self.write_run('unknown output\n')
        with self.assertRaises(ValueError):self.classify()
        self.write_run(D1,-15)
        with self.assertRaises(ValueError):self.classify()
    def test_mixed_attempt_and_profile_mismatch(self):
        self.write_run(D1);self.enroll_fixture();self.outer.write_text('== gradualize-audit: modules=1 failing=0 budget=9999\n')
        with self.assertRaises(ValueError):self.classify()
        self.write_run(D1);changed=dict(self.context,profile=dict(self.profile,erts='changed'))
        with patch.object(G,'audit_context',return_value=changed), self.assertRaises(ValueError):self.classify()
        self.base['profiles'][0]['profile']=dict(self.profile,erts='other');self.baseline.write_text(json.dumps(self.base))
        with self.assertRaises(ValueError):self.classify()
    def test_duplicate_and_unreviewed_manifest(self):
        self.write_run(D1);self.enroll_fixture();rows=self.base['profiles'][0]['findings'];rows.append(rows[0]);self.baseline.write_text(json.dumps(self.base))
        with self.assertRaises(ValueError):self.classify()
        rows.pop();rows[0]['disposition']='unreviewed';self.baseline.write_text(json.dumps(self.base))
        with self.assertRaises(ValueError):self.classify()
    def test_include_timestamp_only_not_new(self):
        body=f'=WARNING REPORT==== 1-Jan-2027::01:00:00 ===\nFailed to find the following include files for "{SOURCE}":\n["one.hrl"]\n'
        self.write_run(body,0);self.enroll_fixture();self.write_run(body.replace('01:00:00','02:00:00'),0);self.assertEqual(0,self.classify()[0]);self.assertIn('INCLUDE_WARNINGS=1',self.classify()[1])
        self.write_run(body.replace('one.hrl','two.hrl'),0);self.assertEqual(1,self.classify()[0])
    def test_registered_requires_provenance(self):
        self.write_run(D1);self.enroll_fixture();self.context['dependency_provenance_sha256']=None;self.write_run(D1)
        with self.assertRaises(ValueError):self.classify()
    def test_explicit_unregistered_x64_only(self):
        self.write_run(D1);self.enroll_fixture();self.base['unregistered_policy']='legacy_linux_x86_64_otp28_until_reviewed';self.baseline.write_text(json.dumps(self.base))
        self.context['profile']=dict(self.profile,architecture='x86_64-pc-linux-gnu',erts='16.5');self.context['dependency_provenance_sha256']=None;self.write_run(D1)
        result,out=self.classify();self.assertEqual(4,result);self.assertIn('FINDING_PROFILE_NOT_RUN=1',out);self.assertNotIn('VERDICT=PASS',out)
        self.context['profile']=dict(self.profile,erts='changed');self.write_run(D1)
        with self.assertRaises(ValueError):self.classify()
        self.context['profile']=dict(self.profile,architecture='x86_64-pc-linux-gnu',tool_source_sha256='9'*64);self.write_run(D1)
        with self.assertRaises(ValueError):self.classify()
    def test_private_index_exact_tree_only(self):
        path=self.repo/SOURCE;path.write_text(TEXT+'% candidate\n')
        subprocess.run(['git','-C',str(self.repo),'add',SOURCE],check=True)
        rev=self.context['revision'];tree=G.git(self.repo,'write-tree').decode().strip();proof=self.root/'projection.json'
        proof.write_text(json.dumps(dict(revision=rev,tree=tree)))
        with patch.dict(os.environ,{},clear=True),self.assertRaises(ValueError):G.clean_revision(self.repo)
        with patch.dict(os.environ,{'GRADUALIZER_DEPENDENCY_PROVENANCE':str(proof)}),self.assertRaises(ValueError):
            G.clean_revision(self.repo)
        with patch.dict(os.environ,{'GRADUALIZER_DEPENDENCY_PROVENANCE':str(proof),'GRADUALIZER_DEPENDENCY_PROVENANCE_SHA256':G.sha_file(proof)}),patch.object(G.os,'statvfs',return_value=types.SimpleNamespace(f_flag=G.os.ST_RDONLY)):
            self.assertEqual((rev,tree),G.clean_revision(self.repo))
            path.write_text(TEXT+'% dirty\n')
            with self.assertRaises(ValueError):G.clean_revision(self.repo)
    def test_untracked_headers_denied(self):
        (self.repo/'include').mkdir();(self.repo/'include/extra.hrl').write_text('extra')
        with self.assertRaises(ValueError):G.source_roster(self.repo)
    def test_linked_source_header_and_directory_denied(self):
        directory=self.repo/'include';directory.mkdir()
        linked=directory/'linked.hrl';linked.symlink_to(self.repo/SOURCE)
        with self.assertRaises(ValueError):G.source_roster(self.repo)
        linked.unlink();linked=directory/'external';linked.symlink_to(self.repo/'src',target_is_directory=True)
        with self.assertRaises(ValueError):G.source_roster(self.repo)
    def test_clean_revision_staged_worktree_cancellation_denied(self):
        path=self.repo/SOURCE;path.write_text(TEXT+'% staged')
        subprocess.run(['git','-C',str(self.repo),'add',SOURCE],check=True)
        path.write_text(TEXT)
        with patch.dict(os.environ,{},clear=True),self.assertRaises(ValueError):G.clean_revision(self.repo)
    def test_exact_approved_rc0_tool_warning_only(self):
        import collections
        source=self.repo/SOURCE;source.write_text('-include("fixture.hrl").\n'+TEXT)
        (self.repo/'include').mkdir();header=self.repo/'include/fixture.hrl';header.write_text('-define(X, ok).\n')
        h='a'*64;key=('include',SOURCE,'absolute',G.digest(SOURCE.encode()),h)
        row=dict(path=SOURCE,source_sha256=G.sha_file(source),diagnostic_sha256=h,raw_log_sha256='b'*64,count=1,
                 headers=[dict(path='include/fixture.hrl',sha256=G.sha_file(header),source_line=1)])
        approval=self.root/'warnings.json';approval.write_text(json.dumps(dict(schema=1,profiles=[dict(profile=self.profile,receipt_sha256='c'*64,approvals=[row])])))
        current=collections.Counter({key:2,('type',SOURCE,'absolute',key[3],h):1})
        accepted=G.approved_tool_warnings(approval,self.repo,self.profile,current,{SOURCE:0})
        self.assertEqual(collections.Counter({key:1}),accepted)
        self.assertEqual({},G.approved_tool_warnings(approval,self.repo,self.profile,current,{SOURCE:1}))
        header.write_text('-define(X, changed).\n')
        self.assertEqual({},G.approved_tool_warnings(approval,self.repo,self.profile,current,{SOURCE:0}))
        header.write_text('-define(X, ok).\n');source.write_text(TEXT)
        self.assertEqual({},G.approved_tool_warnings(approval,self.repo,self.profile,current,{SOURCE:0}))
    def test_source_change_invalidates_raw_snapshot(self):
        self.write_run(D1);self.enroll_fixture();(self.repo/SOURCE).write_text(TEXT+'\n')
        with self.assertRaises(ValueError):self.classify()

class PureAnchors(unittest.TestCase):
    def test_exact_clause_shift_and_changed_context(self):
        a=G.anchor(SOURCE,TEXT,'type',D1.strip());shift=TEXT.replace('-module(main).\n','-module(main).\n% inserted before clause\n');b=G.anchor(SOURCE,shift,'type',D1.replace(':2:8',':3:8').strip());self.assertEqual(a,b)
        changed=shift.replace('f() -> bad.','f() -> bad. % changed');self.assertNotEqual(a,G.anchor(SOURCE,changed,'type',D1.replace(':2:8',':3:8').strip()))
    def test_reviewed_absolute_expression_exact_only(self):
        source='-module(main).\nf() ->\n    bad.\n';payload=f'{SOURCE}:3:5: Expected ok but found bad'
        context=G.digest('\n'.join(source.split('\n')[:3]).encode())
        rule={(SOURCE,3,5):(G.digest(payload.encode()),context)}
        with patch.object(G,'REVIEWED_ABSOLUTE_EXPRESSIONS',rule):
            self.assertEqual('reviewed_absolute_expression',G.anchor(SOURCE,source,'type',payload)[2])
            self.assertNotEqual('reviewed_absolute_expression',G.anchor(SOURCE,source.replace('bad.','other.'),'type',payload)[2])
            self.assertNotEqual('reviewed_absolute_expression',G.anchor(SOURCE,source,'type',payload.replace('found bad','found other'))[2])
            self.assertNotEqual('reviewed_absolute_expression',G.anchor(SOURCE,source,'type',payload.replace(':3:5',':3:6'))[2])
    def test_pick_value_exact_term_map_order_only(self):
        def payload(mapping,stack="\n  in function  gradualizer_lib:pick_values/2"):
            tail=','.join(['none']*8+['false','false'])
            return G.PICK_VALUE_PREFIX+'{type,0,none,[]},{env,'+mapping+','+tail+'}'+G.PICK_VALUE_SUFFIX+stack
        a=payload('#{a=>1,b=>#{x=>2,y=>3}}')
        b=payload('#{b=>#{y=>3,x=>2},a=>1}')
        self.assertNotEqual(a,b)
        self.assertEqual(G.exception_fingerprint(a),G.exception_fingerprint(b))
        self.assertNotEqual(G.exception_fingerprint(a),G.exception_fingerprint(payload('#{a=>2,b=>#{x=>2,y=>3}}')))
        self.assertNotEqual(G.exception_fingerprint(a),G.exception_fingerprint(payload('#{a=>1,b=>#{x=>2,y=>3}}',stack="\n  in function  gradualizer_lib:changed/2")))
        self.assertNotEqual(G.anchor(SOURCE,TEXT,'exception',a),G.anchor(SOURCE,TEXT+'% changed','exception',b))
        with self.assertRaises(ValueError):G.exception_fingerprint(payload('#{a=>1,a=>1}'))
        with self.assertRaises(ValueError):G.exception_fingerprint(payload('#{a=>1,broken}'))
    def test_exact_spec_roster_and_no_symlink(self):
        with tempfile.TemporaryDirectory() as tmp:
            root=Path(tmp);directory=root/'priv/extra_specs';directory.mkdir(parents=True)
            for name in ('epp','erl_anno','timer'):(directory/(name+'.specs.erl')).write_text(name)
            self.assertEqual(3,len(G.spec_files(root)))
            extra=directory/'extra.specs.erl';extra.write_text('extra')
            with self.assertRaises(ValueError):G.spec_files(root)
            extra.unlink();timer=directory/'timer.specs.erl';timer.unlink();timer.symlink_to(directory/'epp.specs.erl')
            with self.assertRaises(ValueError):G.spec_files(root)
    def test_cli_has_exact_pinned_options(self):
        make=shutil.which('gmake') or shutil.which('make');self.assertIsNotNone(make)
        for target in ('gradualize','gradualize-layer','gradualize-audit'):
            out=subprocess.check_output([make,'-n','--no-print-directory','-f',str(ROOT/'include/quality.mk'),target,'FILE=src/lib/elib_cnv.erl','LAYER=lib','GRADUALIZE_BUDGET=9999'],cwd=ROOT,text=True)
            self.assertEqual(1,out.count(f'--specs_override_dir {ROOT}/tools/gradualizer/priv/extra_specs'))
            self.assertIn('tools/gradualizer/bin/gradualizer',out)
            self.assertIn('--no_color --fmt_location brief',out)
        hook=(ROOT/'lefthook.yml').read_text();self.assertIn('--specs_override_dir "$PWD/tools/gradualizer/priv/extra_specs"',hook);self.assertIn(G.PIN,hook)

class ShellContracts(unittest.TestCase):
    def test_missing_snapshot_and_legacy_enrollment_refuse(self):
        with tempfile.TemporaryDirectory() as tmp:
            log=Path(tmp)/'raw.log';log.write_text('== gradualize-audit: modules=1 failing=0 budget=9999\n')
            shell=ROOT/'.qa/classify-gradualizer.sh'
            r=subprocess.run(['bash',str(shell),'gradualizer',str(log)],capture_output=True,text=True)
            self.assertEqual(3,r.returncode);self.assertIn('VERDICT=PARSE_ERROR',r.stdout)
            r=subprocess.run(['bash',str(shell),'gradualizer',str(log),'--emit-known'],capture_output=True,text=True)
            self.assertEqual(2,r.returncode);self.assertNotIn('known_failures:',r.stdout)

    def test_nightly_retry_has_separate_snapshot_and_does_not_waive_first(self):
        with tempfile.TemporaryDirectory() as tmp:
            work=Path(tmp);q=work/'.qa';q.mkdir();shutil.copy2(ROOT/'.qa/nightly-gate.sh',q/'nightly-gate.sh')
            classifier=q/'classify.sh';classifier.write_text("#!/bin/bash\nset -eu\nlog=$2; shift 2; rc=0; while [ $# -gt 0 ]; do if [ \"$1\" = --gate-rc ]; then rc=$2; shift; fi; shift; done\ntest \"$(cat \"${log}.gradualizer/sentinel\")\" = \"$log\"\nif [ \"$rc\" = 0 ]; then echo 'QA_CLASSIFY gate=gradualizer NEW=0 KNOWN=1 FIXED=0 FLAKY=0 INFRA=0 VERDICT=PASS'; else echo 'QA_CLASSIFY gate=gradualizer NEW=1 KNOWN=0 FIXED=0 FLAKY=0 INFRA=0 VERDICT=NEW_FAILURE'; exit 1; fi\n");classifier.chmod(0o700)
            gate=work/'gate.sh';gate.write_text("#!/bin/bash\nset -eu\nmkdir \"$GRADUALIZER_AUDIT_DIR\"\nprintf '%s' \"${GRADUALIZER_AUDIT_DIR%.gradualizer}\" > \"$GRADUALIZER_AUDIT_DIR/sentinel\"\ncase \"$GRADUALIZER_AUDIT_DIR\" in *.retry.gradualizer) exit 0;; *) exit 2;; esac\n");gate.chmod(0o700)
            r=subprocess.run(['bash',str(q/'nightly-gate.sh'),'gradualizer','audit.log','--',str(gate)],cwd=work,capture_output=True,text=True)
            self.assertEqual(1,r.returncode);self.assertIn('VERDICT=NEW_FAILURE',r.stdout)
            self.assertEqual('audit.log',(work/'audit.log.gradualizer/sentinel').read_text())
            self.assertEqual('audit.log.retry',(work/'audit.log.retry.gradualizer/sentinel').read_text())

if __name__=='__main__':unittest.main()
