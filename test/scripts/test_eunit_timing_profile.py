"""Contract for scripts/ci/eunit_timing_profile.py.

The end-to-end cases replace the owned-stack wrapper, the root inventory and
the prepare step with doubles, so no VM, database or credential is involved.
"""
import importlib.util
import io
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / 'scripts/ci/eunit_timing_profile.py'

spec = importlib.util.spec_from_file_location('eunit_timing_profile', SCRIPT)
profile_tool = importlib.util.module_from_spec(spec)
spec.loader.exec_module(profile_tool)

PREPARED = {'maint_db': 'imboy_quality_talk_owned_maint_t1', 'system_id': '77',
            'garage_config': '/synthetic/owned/talk_owned/garage_t1.json',
            'aac_fixture': '/synthetic/owned/talk_owned/runtime/fixtures/synthetic_440hz_1s.aac'}

# A stand-in for `eunit_owned_pg.sh run -- make eunit ...`: acts as the VM.
HELPER = '''
import json, os, sys, time
args = sys.argv[1:]
table = json.loads(os.environ['FAKE_TABLE'])
roots = []
for arg in args:
    if arg.startswith('EUNIT_MODS='):
        roots = arg[len('EUNIT_MODS='):].split(',')
    elif arg.startswith('t='):
        roots = [arg[2:]]
plan = [table[root] for root in roots]
out = os.environ['IMBOY_EUNIT_PROFILE_OUT']
names = sorted(k for k in os.environ if k.startswith('TALK_OWNED_') or k in (
    'TALK_RECORD_PRIVATE_GARAGE_CONFIG', 'TALK_HTTP_AAC_FIXTURE', 'IMBOYENV', 'ERL_FLAGS',
    'TEXTGUARD_TEST_BINARY', 'IMBOY_HIRD_BIN', 'IMBOY_TEST_CONFIG', 'IMBOY_EUNIT_MARKER_TEMPLATE',
    'AG31_PG_DB', 'TEST_HTTP_PORT', 'IMBOY_EUNIT_ATTV5_MODULE'))
dump = {k: os.environ[k] for k in names}
# What make was told on its command line: the private config and the selection.
dump['ARGS'] = {'EUNIT_CONFIG': next((a[len('EUNIT_CONFIG='):] for a in args if a.startswith('EUNIT_CONFIG=')), None),
                'selection': [a for a in args if a.startswith('t=') or a.startswith('EUNIT_MODS=')]}
json.dump(dump, open(os.environ['FAKE_ENV_DIR'] + '/' + os.path.basename(out), 'w'))
if 'sleep' in plan:
    time.sleep(30)
    sys.exit(0)
if 'wrap' in plan:
    # The entry wrapper passed but hid the root from the listener.
    print('EUNIT_TIMING modules=0 unattributed=1')
    sys.exit(0)
if 'quiet' in plan:
    # EUNIT_MODS carries no nonempty guard: EUnit itself exits 0 with nothing run.
    print('  There were no tests to run.')
    sys.exit(0)
if all(step == 'zero' for step in plan):
    print('EUNIT_EMPTY_SELECTION: There were no tests to run.')
    sys.exit(2)
if 'fail' in plan:
    print('Failed: 1')
    sys.exit(2)
json.dump({'schema': 1, 'audio_window': 'short_20s', 'unattributed': 0,
           'root_ms': {r: table[r] for r in roots if table[r] != 'zero'}}, open(out, 'w'))
print('All tests passed.')
'''


class PureLogicTests(unittest.TestCase):
    def test_idle_cleanup_keeps_preprovisioned_attachment_clones(self):
        self.assertNotIn('attv5', profile_tool.DROP_IDLE_DBS)
        self.assertIn('inttest', profile_tool.DROP_IDLE_DBS)

    def test_parse_listener_keeps_only_integer_milliseconds_of_schema_1(self):
        path = Path(tempfile.mkdtemp()) / 't.json'
        self.addCleanup(shutil.rmtree, path.parent, ignore_errors=True)
        for document, expected in [
                ({'schema': 1, 'root_ms': {'a': 10, 'b': 'x'}, 'audio_window': 'short_20s'}, {'a': 10}),
                ({'schema': 2, 'root_ms': {'a': 10}}, {}),
                ({'schema': 1, 'root_ms': [1, 2]}, {})]:
            with self.subTest(document=document):
                path.write_text(json.dumps(document), encoding='utf-8')
                self.assertEqual(expected, profile_tool.parse_listener(path))
        path.write_text('{not json', encoding='utf-8')
        self.assertEqual({}, profile_tool.parse_listener(path))

    def test_outcome_blames_no_root_for_a_failed_batch(self):
        self.assertEqual({'a': 'ok', 'b': 'ok'},
                         profile_tool.outcome(['a', 'b'], 0, False, {'a': 5, 'b': 6}, ''))
        self.assertEqual({'a': 'ok', 'b': 'zero_cases'},
                         profile_tool.outcome(['a', 'b'], 0, False, {'a': 5}, ''))
        # A lone root that passed without listener timing is measured by wall-clock.
        self.assertEqual({'a': 'passed_unattributed'}, profile_tool.outcome(['a'], 0, False, {}, ''))
        self.assertEqual({'a': 'batch_failed', 'b': 'batch_failed'},
                         profile_tool.outcome(['a', 'b'], 2, False, {}, 'Failed: 1'))
        self.assertEqual({'a': 'failed'}, profile_tool.outcome(['a'], 2, False, {}, 'Failed: 1'))
        self.assertEqual({'a': 'zero_cases'}, profile_tool.outcome(
            ['a'], 2, False, {}, 'EUNIT_EMPTY_SELECTION: There were no tests to run.'))
        self.assertEqual({'a': 'timeout', 'b': 'timeout'},
                         profile_tool.outcome(['a', 'b'], -9, True, {}, ''))
        self.assertEqual({'a': 'vm_lost'}, profile_tool.outcome(['a'], 137, False, {}, ''))
        # make gave up before EUnit concluded (a compile error, the wrapper's refusal).
        self.assertEqual({'a': 'vm_lost'}, profile_tool.outcome(['a'], 2, False, {}, 'make: *** Error 2'))
        self.assertEqual({'a': 'batch_failed', 'b': 'batch_failed'},
                         profile_tool.outcome(['a', 'b'], 2, False, {}, 'Failed: 0'))
        # An unreadable log leaves an exit 0 without a verdict; a cancelled run is a failure.
        self.assertEqual({'a': 'vm_lost'}, profile_tool.outcome(['a'], 0, False, {'a': 5}, None))
        self.assertEqual({'a': 'failed'},
                         profile_tool.outcome(['a'], 2, False, {}, 'Failed: 0.  Skipped: 0.  Passed: 3.\n'
                                              'One or more tests were cancelled.'))

    def test_a_root_that_ran_nothing_in_a_lone_batch_is_not_a_pass(self):
        # EUNIT_MODS has no nonempty guard, so a lone zero-test root exits 0 like a pass.
        quiet = 'All tests passed.\n  There were no tests to run.\n'
        self.assertEqual({'a': 'zero_cases'}, profile_tool.outcome(['a'], 0, False, {}, quiet))
        self.assertEqual({'a': 'zero_cases', 'b': 'zero_cases'},
                         profile_tool.outcome(['a', 'b'], 0, False, {}, quiet))

    def test_load_records_skips_only_a_torn_last_line(self):
        out = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, out, ignore_errors=True)
        good = json.dumps({'id': 'b000'})
        (out / 'records.jsonl').write_text(good + '\n' + good + '\n{"id": "b001", "roo', encoding='utf-8')
        self.assertEqual(['b000', 'b000'], [record['id'] for record in profile_tool.load_records(out)])
        (out / 'records.jsonl').write_text(good + '\n{"id": "b001", "roo\n' + good + '\n', encoding='utf-8')
        with self.assertRaises(json.JSONDecodeError):
            profile_tool.load_records(out)
        (out / 'records.jsonl').write_text(good + '\n\n', encoding='utf-8')
        self.assertEqual(1, len(profile_tool.load_records(out)))

    def test_the_profile_is_labelled_with_the_window_the_vms_inherit(self):
        with mock.patch.dict(os.environ, {'IMBOY_EUNIT_AUDIO_WINDOW': 'original'}):
            self.assertEqual('original', profile_tool.audio_window_label())
        with mock.patch.dict(os.environ):
            os.environ.pop('IMBOY_EUNIT_AUDIO_WINDOW', None)
            self.assertEqual('short_20s', profile_tool.audio_window_label())

    def test_lpt_balances_the_longest_roots_first(self):
        # 100+40+30 | 90+60: every sum is preserved and the max load is minimal.
        self.assertEqual([150, 170], sorted(profile_tool.lpt([30, 100, 60, 90, 40], 2)))
        self.assertEqual(120, max(profile_tool.lpt([30, 100, 60, 90, 40], 3)))
        self.assertEqual([0, 0, 0, 0], profile_tool.lpt([], 4))

    def test_more_workers_never_make_the_lpt_lane_slower(self):
        times = list(range(1, 60))
        for workers in (1, 2, 4, 8, 16):
            self.assertLessEqual(max(profile_tool.lpt(times, workers + 1)),
                                 max(profile_tool.lpt(times, workers)))

    def test_batches_and_family(self):
        self.assertEqual([['a', 'b'], ['c']], profile_tool.batches(['a', 'b', 'c'], 2))
        self.assertEqual([], profile_tool.batches([], 2))
        self.assertEqual('talk_record', profile_tool.family('talk_record_gateway_http_tests'))
        self.assertEqual('elib_tsid', profile_tool.family('elib_tsid'))

    def test_a_primer_is_neither_judged_nor_retried(self):
        self.assertEqual({'b': 'failed'},
                         profile_tool.outcome(['boot', 'b'], 2, False, {}, 'Failed: 1', 'boot'))
        self.assertEqual({'b': 'ok'}, profile_tool.outcome(['boot', 'b'], 0, False, {'boot': 9, 'b': 4}, '', 'boot'))
        self.assertEqual({'a': 'batch_failed', 'b': 'batch_failed'},
                         profile_tool.outcome(['a', 'b'], 2, False, {}, 'Failed: 2', 'zzz'))
        records = [{'id': 'b000', 'roots': ['boot', 'b'], 'kind': 'batch', 'lane': 0, 'pass': 1, 'at': 1,
                    'primer': 'boot', 'wall_ms': 9000, 'status': {'b': 'ok'}, 'timed': {'boot': 8000, 'b': 700}}]
        merged = profile_tool.merge(records, {'ordinary': ['boot', 'b'], 'excluded': []}, {})
        self.assertEqual({'b': {'status': 'ok', 'kind': 'ordinary', 'ms': 700, 'via': 'listener',
                                'wall_ms': 9000, 'lane': 0, 'pass': 1, 'item': 'b000'}}, merged['roots'])
        self.assertEqual(['boot'], merged['buckets']['not_run'])

    def test_merge_never_trades_a_measurement_for_a_later_failure(self):
        def record(item, roots, kind, status, timed, pass_no):
            return {'id': item, 'roots': roots, 'kind': kind, 'lane': 0, 'pass': pass_no, 'at': 1,
                    'wall_ms': 1000, 'status': {root: status for root in roots}, 'timed': timed}
        records = [
            record('b000', ['a', 'b'], 'batch', 'ok', {'a': 100, 'b': 100}, 1),
            record('b001', ['c', 'd'], 'batch', 'batch_failed', {}, 1),
            record('r-c', ['c'], 'single', 'ok', {'c': 300}, 2),
            record('r-d', ['d'], 'single', 'failed', {}, 2),
            # The rebatch of c and d fails again: c keeps its measurement, d its verdict.
            record('q000', ['c', 'd'], 'batch', 'batch_failed', {}, 3)]
        merged = profile_tool.merge(records, {'ordinary': ['a', 'b', 'c', 'd'], 'excluded': []}, {})
        self.assertEqual(('r-c', 300), (merged['roots']['c']['item'], merged['roots']['c']['ms']))
        self.assertEqual(('r-d', 'failed'), (merged['roots']['d']['item'], merged['roots']['d']['status']))
        self.assertEqual(['a', 'b', 'c'], merged['buckets']['ok'])
        self.assertEqual(['d'], merged['buckets']['failed'])

    def test_budgeted_roots_come_from_the_fixture_budget_table(self):
        budgeted = profile_tool.budgeted_roots()
        self.assertIn('talk_record_client_audio_http_pg_tests', budgeted)
        self.assertIn('talk_record_gateway_http_tests', budgeted)
        self.assertEqual(len(budgeted), len(set(budgeted)))
        self.assertTrue(all(re.fullmatch(r'\w+', root) for root in budgeted))
        with mock.patch('pathlib.Path.read_text', return_value='budgets() ->\n    [\n        {a_tests, 5},\n        {b_tests, 1260}\n    ].\n'):
            self.assertEqual(['a_tests', 'b_tests'], profile_tool.budgeted_roots())


class ProfileTests(unittest.TestCase):
    UNIVERSE = {'ordinary': ['r1', 'r2', 'r3', 'r4', 'r5', 'r6'], 'excluded': ['e1', 'e2']}

    def record(self, item, roots, kind, status, timed, pass_no=1, lane=0, wall_ms=1000):
        return {'id': item, 'roots': roots, 'kind': kind, 'lane': lane, 'pass': pass_no,
                'wall_ms': wall_ms, 'exit': 0, 'timed_out': False, 'timed': timed,
                'status': {root: status for root in roots}}

    def merge(self):
        records = [
            self.record('b000', ['r1', 'r2'], 'batch', 'ok', {'r1': 100, 'r2': 200}),
            self.record('b001', ['r3', 'r4'], 'batch', 'batch_failed', {}),
            self.record('r-r3', ['r3'], 'single', 'failed', {}, pass_no=2),
            self.record('r-r4', ['r4'], 'single', 'ok', {'r4': 300}, pass_no=2, wall_ms=4000),
            self.record('x-e1', ['e1'], 'single', 'ok', {'e1': 5000}, lane=1),
            self.record('x-e2', ['e2'], 'single', 'ok', {'e2': 2000}, lane=1, wall_ms=6500),
            self.record('s-r6', ['r6'], 'single', 'passed_unattributed', {}, wall_ms=9000)]
        meta = {'system_id': '77', 'audio_window': 'short_20s', 'batch': 2, 'universe': self.UNIVERSE}
        return profile_tool.merge(records, self.UNIVERSE, meta)

    def test_merge_prefers_the_retry_pass_and_measures_hidden_roots_by_wall_clock(self):
        merged = self.merge()
        self.assertEqual({'status': 'ok', 'kind': 'ordinary', 'ms': 300, 'via': 'listener',
                          'wall_ms': 4000, 'lane': 0, 'pass': 2, 'item': 'r-r4'}, merged['roots']['r4'])
        # 9000ms wall minus the fastest single VM (1000ms) is the boot baseline.
        self.assertEqual({'status': 'passed_unattributed', 'kind': 'ordinary', 'ms': 8000,
                          'via': 'wall', 'wall_ms': 9000, 'lane': 0, 'pass': 1, 'item': 's-r6'},
                         merged['roots']['r6'])
        self.assertEqual(1000, merged['boot_ms'])
        self.assertEqual('exclusive', merged['roots']['e1']['kind'])
        self.assertNotIn('wall_ms', merged['roots']['r1'])
        self.assertEqual('failed', merged['roots']['r3']['status'])
        self.assertEqual({'ok': ['r1', 'r2', 'r4', 'e1', 'e2'], 'passed_unattributed': ['r6'],
                          'failed': ['r3'], 'zero_cases': [], 'timeout': [], 'vm_lost': [],
                          'batch_failed': [], 'not_run': ['r5']}, merged['buckets'])
        self.assertEqual(8, merged['total_roots'])
        self.assertEqual('IMBOY_EUNIT_TIMING_PROFILE', merged['kind'])

    def test_root_times_feeds_the_listener_schema_with_timed_roots_only(self):
        # e2's serial cost is its wall-clock: the exclusive lane pays one VM start per root.
        self.assertEqual({'schema': 1, 'audio_window': 'short_20s', 'unattributed': 0,
                          'root_ms': {'e1': 5000, 'e2': 6500, 'r1': 100, 'r2': 200, 'r4': 300, 'r6': 8000}},
                         profile_tool.root_times(self.merge()))

    def test_ranking_and_worker_model(self):
        merged = self.merge()
        self.assertEqual([('r6', 8000), ('e1', 5000), ('e2', 2000), ('r4', 300), ('r2', 200), ('r1', 100)],
                         profile_tool.ranked(merged))
        model = profile_tool.worker_model(merged)
        self.assertEqual([4, 6, 8], [row['workers'] for row in model])
        for row in model:
            self.assertEqual((8000, 11500), (row['ordinary_ms'], row['exclusive_ms']))
        # Like the perf gate, every root costs at least half a second in its lane:
        # five tiny roots over four lanes put two of them together (1000, not 50).
        tiny = dict(merged, roots={name: {'status': 'ok', 'kind': 'ordinary', 'ms': ms}
                                   for name, ms in zip('abcde', (10, 20, 30, 40, 50))})
        self.assertEqual([1000, 500, 500], [row['ordinary_ms'] for row in profile_tool.worker_model(tiny)])
        self.assertIn('floored at 500ms like the gate', profile_tool.render_markdown(merged, 3))

    def test_markdown_report_lists_top_roots_and_untimed_roots(self):
        report = profile_tool.render_markdown(self.merge(), 3)
        self.assertIn('lanes: 2; batch: 2; boot baseline 1000ms', report)
        self.assertIn('ordinary 6, exclusive 2', report)
        self.assertIn('timed: 6 (1 by wall-clock), serial total 15.6s', report)
        self.assertIn('| 1 | r6 | 8000 | wall | ordinary | 51.3% | 51.3% |', report)
        self.assertIn('| 2 | e1 | 5000 | listener | exclusive | 32.1% | 83.3% |', report)
        self.assertIn('| 3 | e2 | 2000 | listener | exclusive | 12.8% | 96.2% |', report)
        self.assertNotIn('| 4 |', report.split('## By family')[0])
        self.assertIn('- failed (1): r3', report)
        self.assertIn('- not_run (1): r5', report)
        self.assertIn('| 8 | 8.0 | 11.5 | 19.5 |', report)
        self.assertIn('- exclusive roots: 2 timed, in-VM 7.0s, serial-equivalent wall 11.5s (VM startup 4.5s); '
                      'measured across lanes, so this sum is what they cost, not how long they took', report)


class CollectTests(unittest.TestCase):
    def setUp(self):
        self.dir = Path(tempfile.mkdtemp(prefix='eunit-timing-test.'))
        self.addCleanup(shutil.rmtree, self.dir, ignore_errors=True)
        self.stack = self.dir / 'stack'
        self.out = self.dir / 'out'
        self.env_dir = self.dir / 'env'
        for path in (self.stack, self.env_dir):
            path.mkdir()
        helper = self.dir / 'fake_vm.py'
        helper.write_text(HELPER, encoding='utf-8')
        wrapper = self.dir / 'fake_owned.sh'
        wrapper.write_text('#!/usr/bin/env bash\nexec python3 "$FAKE_HELPER" "$@"\n', encoding='utf-8')

        self.prepared = dict(PREPARED)

        def fake_prepare(root, out, repo=profile_tool.REPO, lanes=4, timeout=900):
            (root / 'talk_owned').mkdir(parents=True, exist_ok=True)
            self.lanes = lanes
            return dict(self.prepared)

        # No host binary may leak into the doubles' environment; no real build runs.
        self.builds = []
        for patch in [mock.patch.object(profile_tool, 'OWNED', wrapper),
                      mock.patch.object(profile_tool, 'prepare', fake_prepare),
                      mock.patch.object(profile_tool, 'find_binary', lambda repo, *relative: None),
                      mock.patch.object(profile_tool, 'build', lambda cfg: self.builds.append(cfg.out)),
                      mock.patch.dict(os.environ, FAKE_HELPER=str(helper), FAKE_ENV_DIR=str(self.env_dir))]:
            patch.start()
            self.addCleanup(patch.stop)

    def collect(self, universe, table, *extra):
        with mock.patch.object(profile_tool, 'inventory', lambda repo=profile_tool.REPO: universe), \
                mock.patch.object(profile_tool, 'budgeted_roots', lambda repo=profile_tool.REPO: ['r4']), \
                mock.patch.dict(os.environ, FAKE_TABLE=json.dumps(table)), \
                mock.patch('sys.stdout', new_callable=io.StringIO) as stdout:
            code = profile_tool.main(['collect', '--root', str(self.stack), '--out', str(self.out),
                                      '--lanes', '2', '--batch', '2', '--cleanup-every', '100',
                                      *extra])
        return code, stdout.getvalue()

    def read(self, name):
        return json.loads((self.out / name).read_text(encoding='utf-8'))

    def test_collect_times_roots_retries_a_failed_batch_and_reports(self):
        # r4 is budgeted (wrapped), so it runs alone and is measured by wall-clock;
        # r3 fails inside batch b001 and again alone; r5 only yields.
        code, report = self.collect(
            ProfileTests.UNIVERSE,
            {'r1': 100, 'r2': 200, 'r3': 'fail', 'r4': 'wrap', 'r5': 'zero', 'r6': 50,
             'e1': 5000, 'e2': 'fail'},
            '--timeout-s', '30', '--textguard-bin', '/synthetic/imboy-textguard')
        self.assertEqual(0, code)
        merged = self.read('profile.json')
        self.assertEqual(['r1', 'r2', 'r6', 'e1'], merged['buckets']['ok'])
        self.assertEqual(['r4'], merged['buckets']['passed_unattributed'])
        self.assertEqual(['r3', 'e2'], merged['buckets']['failed'])
        self.assertEqual(['r5'], merged['buckets']['zero_cases'])
        self.assertEqual([], merged['buckets']['batch_failed'])
        self.assertEqual(('wall', 's-r4'), (merged['roots']['r4']['via'], merged['roots']['r4']['item']))
        self.assertGreaterEqual(merged['roots']['r4']['ms'], 0)
        self.assertEqual('r-r3', merged['roots']['r3']['item'])
        self.assertEqual({'e1', 'r1', 'r2', 'r4', 'r6'}, set(self.read('root-times.json')['root_ms']))
        self.assertEqual('# EUnit timing profile', (self.out / 'REPORT.md').read_text(
            encoding='utf-8').splitlines()[0])
        self.assertEqual('# EUnit timing profile', report.splitlines()[0])

    def test_collect_wires_the_runner_base_env_into_every_vm(self):
        self.collect({'ordinary': ['r1'], 'excluded': ['e1']}, {'r1': 10, 'e1': 20})
        self.assertEqual([self.out.resolve()], self.builds, 'one serial test-build precedes every VM')
        single = json.loads((self.env_dir / 'x-e1.json').read_text(encoding='utf-8'))
        batch = json.loads((self.env_dir / 'b000.json').read_text(encoding='utf-8'))
        # make keeps `local`; every VM alone is switched to `test` through the erl flags.
        self.assertEqual(['-env IMBOYENV test', '-env IMBOYENV test'],
                         [single.pop('ERL_FLAGS'), batch.pop('ERL_FLAGS')])
        # Without lane clones the stack's own config stays the VM config for every VM.
        self.assertEqual([None, None], [single.pop('ARGS')['EUNIT_CONFIG'], batch.pop('ARGS')['EUNIT_CONFIG']])
        self.assertEqual(['t=e1', 'EUNIT_MODS=r1'],
                         [self.vm('x-e1')['ARGS']['selection'][0], self.vm('b000')['ARGS']['selection'][0]])
        self.assertEqual({'TALK_OWNED_MAINT_DB': 'imboy_quality_talk_owned_maint_t1',
                          'TALK_OWNED_PG_MARKER': 'IMBOY_ERLANG_QUALITY:talk_owned:maint',
                          'TALK_OWNED_PG_SYSTEM_ID': '77',
                          'TALK_OWNED_RUN_ROOT': str(self.stack.resolve() / 'talk_owned') + '/run',
                          'TALK_OWNED_SCRATCH_ROOT': str(self.stack.resolve() / 'talk_owned'),
                          'TALK_RECORD_PRIVATE_GARAGE_CONFIG': PREPARED['garage_config'],
                          'TALK_HTTP_AAC_FIXTURE': PREPARED['aac_fixture'], 'IMBOYENV': 'local',
                          'TEST_HTTP_PORT': '0'},
                         single)
        self.assertEqual(single, batch)

    def vm(self, item):
        return json.loads((self.env_dir / (item + '.json')).read_text(encoding='utf-8'))

    def test_collect_gives_every_vm_its_lane_clone_config_and_the_template_binding(self):
        # prepare provisions one fresh clone per lane; a VM's config is the same file for
        # make and the tests, which is what unlocks the candidate-template clone path.
        timing = str(self.stack.resolve() / 'talk_owned' / 'timing')
        self.prepared.update(binding='77:abc012def345', workers={
            '0': timing + '/w0', '1': timing + '/w1'})
        self.collect(ProfileTests.UNIVERSE, {'r1': 10, 'r2': 10, 'r3': 10, 'r4': 10, 'r5': 10, 'r6': 10,
                                             'e1': 10, 'e2': 10})
        # Exclusive roots take lanes like ordinary ones; an uncontracted one keeps
        # its lane's clone config.
        for item, lane in (('b000', 0), ('b001', 1), ('b002', 0), ('s-r4', 0),
                           ('x-e1', 0), ('x-e2', 1)):
            with self.subTest(item=item):
                vm = self.vm(item)
                self.assertEqual(timing + '/w%d' % lane, vm['IMBOY_TEST_CONFIG'])
                self.assertEqual(vm['IMBOY_TEST_CONFIG'], vm['ARGS']['EUNIT_CONFIG'])
                self.assertEqual('77:abc012def345', vm['IMBOY_EUNIT_MARKER_TEMPLATE'])
        self.assertEqual('EUNIT_MODS=r1,r2', self.vm('b000')['ARGS']['selection'][0])
        self.assertEqual(2, self.lanes)

    def test_provision_hands_every_written_config_its_own_port_pair(self):
        # The contract tables' slot indices overlap between families (attv5 starts
        # at 20, isolated at 40), which is what kept the exclusive lane serial. One
        # counter from 100 on makes every written HTTP/adm pair unique, so roots
        # can share lanes; the slot the tables pass in is ignored.
        write = re.search(r'Write = fun\(Name, _Slot, Binding\) ->(.*?)\n    end,',
                          profile_tool.PROVISION_ERL, re.S).group(1)
        self.assertIn('put(port_index, 100)', write)
        self.assertIn('put(port_index, K + 1)', write)
        self.assertIn('config_bytes(Repo, Base, Index, Binding)', write)
        self.assertNotIn('config_bytes(Repo, Base, K, Binding)', write)
        # ... and collect sends the exclusive jobs across the configured lanes.
        source = SCRIPT.read_text(encoding='utf-8')
        block = re.search(r'if not cfg\.skip_exclusive:\n(.*?)\n\n    records', source, re.S).group(1)
        self.assertIn("index % cfg.lanes", block)
        self.assertNotIn('lanes=1', block)

    def test_collect_refuses_a_private_config_outside_the_owned_root(self):
        self.prepared['workers'] = {'0': '/synthetic/elsewhere/w0'}
        with self.assertRaises(SystemExit):
            self.collect({'ordinary': ['r1'], 'excluded': []}, {'r1': 10})

    def test_only_the_manifest_owner_gets_the_attachment_binding(self):
        path = str(self.stack.resolve() / 'talk_owned' / 'timing' / 'e1')
        self.prepared['contracts'] = {'e1': {'config': path,
                                             'env': {'W403_RESOURCE_MANIFEST': path + '.json'}}}
        with mock.patch.dict(os.environ, {'IMBOY_EUNIT_ATTV5_MODULE': 'stale'}):
            self.collect({'ordinary': ['r1'], 'excluded': ['e1', 'e2']}, {'r1': 10, 'e1': 10, 'e2': 10})
        self.assertEqual(self.vm('x-e1')['IMBOY_EUNIT_ATTV5_MODULE'], 'e1')
        self.assertNotIn('IMBOY_EUNIT_ATTV5_MODULE', self.vm('x-e2'))

    def test_collect_applies_the_exclusive_contract_of_a_root(self):
        # A contracted exclusive root runs on its own clone and config with its env;
        # its uncontracted neighbour keeps the lane clone.
        timing = str(self.stack.resolve() / 'talk_owned' / 'timing')
        self.prepared.update(workers={'0': timing + '/w0', '1': timing + '/w1'},
                             contracts={'e1': {'config': timing + '/e1',
                                               'env': {'AG31_PG_DB': 'imboy_quality_ag31_grant_t1'}}})
        self.collect({'ordinary': ['r1'], 'excluded': ['e1', 'e2']}, {'r1': 10, 'e1': 10, 'e2': 10})
        contracted, neighbour = self.vm('x-e1'), self.vm('x-e2')
        self.assertEqual(('imboy_quality_ag31_grant_t1', timing + '/e1', timing + '/e1'),
                         (contracted['AG31_PG_DB'], contracted['IMBOY_TEST_CONFIG'],
                          contracted['ARGS']['EUNIT_CONFIG']))
        self.assertEqual(timing + '/w1', neighbour['IMBOY_TEST_CONFIG'])
        self.assertNotIn('AG31_PG_DB', neighbour)
        # The VM still gets the values; --out, which people copy and quote from, keeps names only.
        written = (self.out / 'prepared.json').read_text(encoding='utf-8')
        self.assertEqual({'e1': {'config': timing + '/e1', 'env': ['AG31_PG_DB']}},
                         self.read('prepared.json')['contracts'])
        self.assertNotIn('imboy_quality_ag31_grant_t1', written)

    def test_collect_never_records_a_lone_root_that_ran_nothing_as_a_pass(self):
        # A one-root batch goes through EUNIT_MODS, where an empty selection exits 0.
        code, report = self.collect({'ordinary': ['r1'], 'excluded': []}, {'r1': 'quiet'})
        self.assertEqual(0, code)
        self.assertEqual(['r1'], self.read('profile.json')['buckets']['zero_cases'])
        self.assertEqual({}, self.read('root-times.json')['root_ms'])
        self.assertIn('- zero_cases (1): r1', report)

    def test_resume_runs_again_a_single_vm_the_host_could_not_start(self):
        real_popen = subprocess.Popen
        def exhausted_table(cmd, *args, **kwargs):
            if cmd[0] == 'bash':
                raise OSError(23, 'Too many open files in system')
            return real_popen(cmd, *args, **kwargs)
        with mock.patch('subprocess.Popen', side_effect=exhausted_table):
            self.collect({'ordinary': [], 'excluded': ['e1']}, {'e1': 10})
        self.assertEqual(['e1'], self.read('profile.json')['buckets']['vm_lost'])
        # Same --out: the lost exclusive VM has no verdict, so it is started again.
        code, report = self.collect({'ordinary': [], 'excluded': ['e1']}, {'e1': 10})
        self.assertEqual(0, code)
        self.assertEqual(['e1'], self.read('profile.json')['buckets']['ok'])
        self.assertEqual(['x-e1', 'x-e1'],
                         [json.loads(line)['id'] for line in
                          (self.out / 'records.jsonl').read_text(encoding='utf-8').splitlines()])

    def test_collect_rebatches_roots_that_only_a_single_vm_timed(self):
        # r3 fails inside b001 and again alone; r5 passes alone, so it only has a
        # single-VM measurement (inflated for HTTP roots) and is batched once more.
        code, _ = self.collect({'ordinary': ['r1', 'r2', 'r3', 'r5'], 'excluded': []},
                               {'r1': 10, 'r2': 10, 'r3': 'fail', 'r5': 300})
        self.assertEqual(0, code)
        roots = self.read('profile.json')['roots']
        self.assertEqual(('q000', 300), (roots['r5']['item'], roots['r5']['ms']))
        self.assertEqual('r-r3', roots['r3']['item'])
        self.assertEqual(['r5'], json.loads((self.out / 'records.jsonl').read_text().splitlines()[-1])['roots'])
        self.assertEqual({'r1', 'r2', 'r5'}, set(self.read('root-times.json')['root_ms']))

    def test_collect_marks_a_vm_that_exceeds_the_timeout(self):
        code, report = self.collect({'ordinary': ['s1'], 'excluded': []}, {'s1': 'sleep'}, '--timeout-s', '1')
        self.assertEqual(0, code)
        self.assertEqual(['s1'], self.read('profile.json')['buckets']['timeout'])
        self.assertEqual({}, self.read('root-times.json')['root_ms'])
        self.assertIn('- timeout (1): s1', report)

    def test_collect_survives_a_failing_idle_database_sweep(self):
        # The sweep is best effort; a full system file table must not end a collection.
        with mock.patch.object(profile_tool, 'drop_idle_dbs', side_effect=OSError(23, 'Too many open files in system')):
            code, report = self.collect({'ordinary': ['r1', 'r2'], 'excluded': []}, {'r1': 10, 'r2': 20},
                                        '--batch', '1', '--cleanup-every', '1')
        self.assertEqual(0, code)
        self.assertEqual(['r1', 'r2'], self.read('profile.json')['buckets']['ok'])

    def test_collect_records_a_vm_it_could_not_start_and_goes_on(self):
        real_popen = subprocess.Popen
        # Only the VM spawn may hit the exhausted system file table (it is the
        # only Popen that starts with bash); the make probe and the inventory
        # must still reach the real Popen or the collection cannot start.
        def exhausted_table(cmd, *args, **kwargs):
            if cmd[0] == 'bash':
                raise OSError(23, 'Too many open files in system')
            return real_popen(cmd, *args, **kwargs)
        with mock.patch('subprocess.Popen', side_effect=exhausted_table) as spawn:
            code, report = self.collect({'ordinary': ['r1'], 'excluded': []}, {'r1': 10})
        self.assertGreaterEqual(spawn.call_count, 2, 'the retry pass gets its own chance to start the VM')
        self.assertEqual(0, code)
        self.assertEqual(['r1'], self.read('profile.json')['buckets']['vm_lost'])
        self.assertIn('- vm_lost (1): r1', report)

    def test_collect_refuses_roots_outside_the_universe(self):
        universe = {'ordinary': ['r1'], 'excluded': []}
        with mock.patch.object(profile_tool, 'inventory', lambda repo=profile_tool.REPO: universe), \
                self.assertRaises(SystemExit):
            profile_tool.main(['collect', '--root', str(self.stack), '--out', str(self.out),
                               '--only', 'nope'])

    def test_merge_folds_a_rerun_over_the_first_run(self):
        first = self.dir / 'first'
        self.out = first
        self.collect({'ordinary': ['r1', 'r2', 'r3'], 'excluded': []},
                     {'r1': 100, 'r2': 'fail', 'r3': 'zero'}, '--batch', '2')
        second = self.dir / 'second'
        self.out = second
        self.collect({'ordinary': ['r2', 'r3'], 'excluded': []}, {'r2': 'wrap', 'r3': 'zero'}, '--batch', '1')
        self.out = self.dir / 'merged'
        with mock.patch('sys.stdout', new_callable=io.StringIO) as stdout:
            code = profile_tool.main(['merge', '--out', str(self.out), str(first), str(second)])
        self.assertEqual(0, code)
        merged = self.read('profile.json')
        self.assertEqual(['r2'], merged['buckets']['passed_unattributed'])
        self.assertEqual(['r3'], merged['buckets']['zero_cases'])
        self.assertEqual(['r1'], merged['buckets']['ok'])
        self.assertEqual(100, self.read('root-times.json')['root_ms']['r1'])
        self.assertIn('r2', self.read('root-times.json')['root_ms'])
        self.assertEqual(['first', 'second'], [Path(path).name for path in merged['merged_from']])
        self.assertIn('merged from: first, second', stdout.getvalue())
        self.assertNotIn('measured wall', stdout.getvalue())

    def test_report_command_rerenders_from_a_saved_profile(self):
        self.collect({'ordinary': ['r1'], 'excluded': ['e1']}, {'r1': 10, 'e1': 2000})
        (self.out / 'REPORT.md').unlink()
        with mock.patch('sys.stdout', new_callable=io.StringIO) as stdout:
            code = profile_tool.main(['report', '--out', str(self.out), '--top', '1'])
        self.assertEqual(0, code)
        self.assertIn('| 1 | e1 | 2000 | listener | exclusive |', stdout.getvalue())
        self.assertTrue((self.out / 'REPORT.md').is_file())

    def test_script_lists_its_commands(self):
        result = subprocess.run([sys.executable, str(SCRIPT), '--help'], text=True, capture_output=True)
        self.assertEqual(0, result.returncode, result.stderr)
        for command in ['collect', 'report']:
            self.assertIn(command, result.stdout)


if __name__ == '__main__':
    unittest.main()
