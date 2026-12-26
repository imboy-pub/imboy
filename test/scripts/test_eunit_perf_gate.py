"""Contract for scripts/ci/eunit_perf_gate.escript on synthetic profiles.

The gate is model based (ordinary roots under LPT + the serial exclusive lane),
so real root names from the inventory stand in for synthetic ones.
"""
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / 'scripts/ci/eunit_perf_gate.escript'
EBIN = ROOT / '.erlang.mk/quality-test-ebin/imboy_quality_full.beam'
ORDINARY = ['organization_direct_conversation_%s_pg_tests' % suffix
            for suffix in ('isolation', 'lease', 'audit', 'message_action')]
# elib_tsid is exclusive in imboy_quality_full:excluded/0 and never joins the lanes.
EXCLUSIVE = 'elib_tsid'
# What a ratchet is measured with is sealed into it.
CONTEXT = {'audio_window': 'short_20s', 'workers': 4}


def budget(target, ceiling, ordinary=0, exclusive=0, **context):
    return {'schema': 1, 'target_ms': target, 'ceiling_ms': ceiling,
            'ordinary_ms': ordinary, 'exclusive_ms': exclusive, **context}


@unittest.skipUnless(shutil.which('erl') and EBIN.exists(), 'erl and the quality beams are required')
class EunitPerfGateTests(unittest.TestCase):
    def setUp(self):
        self.dir = Path(tempfile.mkdtemp(prefix='eunit-perf-gate.'))
        self.addCleanup(shutil.rmtree, self.dir, ignore_errors=True)

    def write(self, name, document):
        path = self.dir / name
        path.write_text(json.dumps(document), encoding='utf-8')
        return str(path)

    def read(self, path):
        return json.loads(Path(path).read_text(encoding='utf-8'))

    def profile(self, ordinary_ms=2000):
        return self.write('profile.json', {
            'schema': 1, 'audio_window': 'short_20s', 'unattributed': 0,
            'root_ms': {**{root: ordinary_ms for root in ORDINARY}, EXCLUSIVE: 1000}})

    def escript(self, *args, window='short'):
        # The window the VMs inherited is part of the ratchet: pin it, whatever
        # the shell running the tests exports.
        env = dict(os.environ, IMBOY_EUNIT_AUDIO_WINDOW=window)
        return subprocess.run(['escript', str(SCRIPT), *args], text=True, capture_output=True,
                              cwd=ROOT, env=env, timeout=120)

    def unmeasured(self, result):
        return int(re.search(r'unmeasured=(\d+)', result.stdout).group(1))

    def test_profile_inside_the_ratchet_passes_and_reports_the_target_gap(self):
        result = self.escript('--budget', self.write('b.json', budget(600000, 4000)), self.profile())
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertRegex(
            result.stdout,
            r'verdict=ok ordinary=2\.0s exclusive=1\.0s total=3\.0s limit=4\.4s '
            r'target=600\.0s gap=597\.0s unmeasured=[1-9]\d*')
        self.assertNotIn('EUNIT_PERF_GATE', result.stderr)

    def test_profile_above_the_ratchet_fails_with_the_measured_and_limit_values(self):
        result = self.escript('--budget', self.write('b.json', budget(600000, 5000)), self.profile())
        self.assertEqual(0, result.returncode, result.stderr)
        result = self.escript('--budget', self.write('b.json', budget(600000, 2500)), self.profile())
        self.assertEqual(1, result.returncode)
        self.assertIn('verdict={fail,[{over_ceiling,3000,2750}]}', result.stdout)

    def test_more_workers_shorten_the_ordinary_lane(self):
        # Four 2s roots: two workers need 4s, four workers 2s; the exclusive second is added.
        tight = self.write('b.json', budget(600000, 3500))
        self.assertEqual(1, self.escript('--workers', '2', '--budget', tight, self.profile()).returncode)
        passed = self.escript('--workers', '4', '--budget', tight, self.profile())
        self.assertEqual(0, passed.returncode, passed.stdout)
        self.assertIn('ordinary=2.0s', passed.stdout)

    def test_accept_only_lowers_the_committed_ratchet(self):
        path = self.write('b.json', budget(600000, 4000))
        result = self.escript('--accept', '--budget', path, self.profile())
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertIn('accepted ceiling_ms=4000', result.stdout)
        sealed = budget(600000, 3000, 2000, 1000, unmeasured=self.unmeasured(result), **CONTEXT)
        self.assertEqual(sealed, self.read(path))
        result = self.escript('--accept', '--budget', path, self.profile(ordinary_ms=3000))
        self.assertEqual(1, result.returncode)
        self.assertIn('refused {ratchet_would_increase,4000,3000}', result.stderr)
        self.assertEqual(sealed, self.read(path))

    def test_a_refused_accept_inside_the_noise_band_still_exits_1(self):
        # 3200 is within 3000 x 1.10, so the model passes; a refused accept is no pass.
        path = self.write('b.json', budget(600000, 3000, 2000, 1000))
        result = self.escript('--accept', '--budget', path, self.profile(ordinary_ms=2200))
        self.assertEqual(1, result.returncode)
        self.assertIn('verdict=ok', result.stdout)
        self.assertIn('refused {ratchet_would_increase,3200,3000}', result.stderr)
        self.assertEqual(budget(600000, 3000, 2000, 1000), self.read(path))

    def test_the_ratchet_is_compared_only_with_the_window_and_workers_it_was_sealed_with(self):
        path = self.write('b.json', budget(600000, 4000, 2000, 1000, **CONTEXT))
        self.assertEqual(0, self.escript('--budget', path, self.profile()).returncode)
        self.assertEqual(0, self.escript('--workers', '4', '--budget', path, self.profile()).returncode)
        other_window = self.escript('--budget', path, self.profile(), window='original')
        self.assertEqual(2, other_window.returncode, other_window.stdout)
        self.assertIn(
            'budget_context_mismatch audio_window: sealed with <<"short_20s">>, '
            'this run has <<"original">>', other_window.stderr)
        other_workers = self.escript('--workers', '8', '--budget', path, self.profile())
        self.assertEqual(2, other_workers.returncode, other_workers.stdout)
        self.assertIn(
            'budget_context_mismatch workers: sealed with 4, this run has 8', other_workers.stderr)
        self.assertNotIn('EUNIT_PERF_GATE', other_workers.stdout)

    def test_accept_refuses_a_profile_that_timed_fewer_roots_than_the_ratchet(self):
        path = self.write('b.json', budget(600000, 4000))
        self.escript('--accept', '--budget', path, self.profile())
        sealed = self.read(path)
        # Dropping the exclusive root reads as a 1s gain that nobody earned.
        fewer = self.write('fewer.json', {
            'schema': 1, 'audio_window': 'short_20s', 'unattributed': 0,
            'root_ms': {root: 2000 for root in ORDINARY}})
        result = self.escript('--accept', '--budget', path, fewer)
        self.assertEqual(1, result.returncode)
        self.assertIn(
            'refused {unmeasured_grew,%d,%d}' % (sealed['unmeasured'] + 1, sealed['unmeasured']),
            result.stderr)
        self.assertEqual(sealed, self.read(path))

    def test_accept_bootstraps_a_missing_budget_file_with_the_600s_target(self):
        path = str(self.dir / 'test' / 'quality' / 'eunit_perf_budget.json')
        Path(path).parent.mkdir(parents=True)
        result = self.escript('--accept', '--budget', path, self.profile())
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual(budget(600000, 3000, 2000, 1000, unmeasured=self.unmeasured(result), **CONTEXT),
                         self.read(path))
        self.assertEqual(0, self.escript('--budget', path, self.profile()).returncode)

    def test_usage_and_input_errors_exit_2(self):
        good = self.write('good.json', budget(600000, 4000))
        direct = [[], ['--workers'], ['a', 'b'], ['--bogus', 'x']]
        with_profile = [
            # Flags only: no profile was named, so the error names the input, not the usage.
            [good],
            ['--budget', str(self.dir / 'missing.json')],
            ['--budget', self.write('bad.json', budget(0, 4000))],
            ['--workers', '0'],
        ]
        for args in direct:
            with self.subTest(args=args):
                result = self.escript(*args)
                self.assertEqual(2, result.returncode, result.stdout)
                self.assertIn('usage: eunit_perf_gate.escript', result.stderr)
        for args in with_profile:
            with self.subTest(args=args):
                result = self.escript(*args, self.profile())
                self.assertEqual(2, result.returncode, result.stdout)

    def test_a_budget_with_an_unknown_sealed_context_is_an_input_error(self):
        for context in ({'audio_window': 'forever'}, {'workers': 0}, {'workers': 'four'},
                        {'unmeasured': -1}):
            with self.subTest(context=context):
                path = self.write('b.json', budget(600000, 4000, **context))
                result = self.escript('--budget', path, self.profile())
                self.assertEqual(2, result.returncode, result.stdout)


if __name__ == '__main__':
    unittest.main()
