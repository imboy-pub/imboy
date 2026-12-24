#!/usr/bin/env python3
"""Tests for scripts/ci/ensure_marker_template.sh and its CI full-run wiring."""
from pathlib import Path
import os
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / 'scripts' / 'ci' / 'ensure_marker_template.sh'
NIGHTLY = ROOT / '.github' / 'workflows' / 'nightly.yml'
NATIVE_RUNNER = ROOT / 'scripts' / 'ci' / 'native-eunit-run.sh'


class EnsureMarkerTemplateTests(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix='imboy-marker-tpl-test.'))
        self.addCleanup(shutil.rmtree, self.tmp, ignore_errors=True)
        self.bin = self.tmp / 'bin'
        self.bin.mkdir()
        self.config_base = self.tmp / 'work' / 'sys'
        self.config_base.parent.mkdir()
        (self.config_base.parent / 'sys.config').write_text('[].', encoding='utf-8')
        self.log_file = self.tmp / 'template.log'

    def run_script(self, extra_env=None, config_base=None, make_bin='gmake'):
        env = {k: v for k, v in os.environ.items()
               if not k.startswith('IMBOY_EUNIT_MARKER_TEMPLATE')}
        env['PATH'] = str(self.bin) + os.pathsep + os.environ['PATH']
        env.update(extra_env or {})
        return subprocess.run(
            ['bash', str(SCRIPT), str(config_base or self.config_base),
             str(self.log_file), make_bin],
            env=env, text=True, capture_output=True, timeout=30)

    def stub(self, name, body):
        path = self.bin / name
        path.write_text('#!/usr/bin/env bash\n' + body, encoding='utf-8')
        path.chmod(0o755)

    def test_valid_binding_printed_only_on_strict_match(self):
        self.stub('gmake', 'printf "make ok\\n"\nexit 0\n')
        self.stub('erl', 'printf "7722406834813968428:abcdef012345\\n"\n')
        result = self.run_script()
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual('7722406834813968428:abcdef012345\n', result.stdout)
        self.assertTrue(self.log_file.exists())

    def test_malformed_binding_returns_empty_stdout_and_exit_zero(self):
        self.stub('gmake', 'exit 0\n')
        for bad in ('', 'not-a-binding', '123:ABCDEF012345', '123:abcdef01234',
                    '123:abcdef012345 extra', 'x7722406834813968428:abcdef012345'):
            self.stub('erl', 'printf "%s\\n"\n' % bad)
            result = self.run_script()
            self.assertEqual(0, result.returncode, result.stderr)
            self.assertEqual('', result.stdout, bad)

    def test_prerequisite_failure_never_invokes_erl(self):
        marker = self.tmp / 'erl-called'
        self.stub('gmake', 'printf "compile failed\\n"\nexit 1\n')
        self.stub('erl', 'touch "%s"\nprintf "7722406834813968428:abcdef012345\\n"\n' % marker)
        result = self.run_script()
        self.assertEqual(0, result.returncode)
        self.assertEqual('', result.stdout)
        self.assertFalse(marker.exists(), 'erl must not run when prerequisites fail')
        self.assertIn('compile failed', self.log_file.read_text(encoding='utf-8'))

    def test_explicit_binding_is_preserved_without_probing(self):
        binding = '7722406834813968428:abcdef012345'
        self.stub('gmake', 'exit 99\n')
        self.stub('erl', 'exit 99\n')
        result = self.run_script(extra_env={'IMBOY_EUNIT_MARKER_TEMPLATE': binding})
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual(binding + '\n', result.stdout)

    def test_missing_config_is_usage_error(self):
        result = self.run_script(config_base=self.tmp / 'missing')
        self.assertEqual(2, result.returncode)

    def test_nightly_wires_only_nonempty_binding_into_full_eunit(self):
        text = NIGHTLY.read_text(encoding='utf-8')
        self.assertIn('bash scripts/ci/ensure_marker_template.sh config/sys', text)
        self.assertIn('export IMBOY_EUNIT_MARKER_TEMPLATE="$template_binding"', text)
        self.assertIn('env IMBOYENV=local make eunit-local EUNIT_CONFIG=config/sys EUNIT_USE_RELAY=0',
                      text)

    def test_nightly_eb_proof_env_reaches_gate_command(self):
        text = NIGHTLY.read_text(encoding='utf-8')
        start = text.index('EB_PROOF_PG_HOST=127.0.0.1')
        end = text.index('bash test/scripts/imboy/enterprise_asset_garage_gate.sh --with-eb-proof --')
        # A comment or unrelated statement between the env prefix and the gate
        # command terminates the continuation and drops EB_PROOF_PG_* from the
        # child environment (nightly run 51541666161, step 11 failed in 13s).
        for line in text[start:end].splitlines():
            stripped = line.strip()
            if stripped:
                self.assertRegex(stripped, r'^EB_PROOF_PG_[A-Z_]+=.*\\$', stripped)


if __name__ == '__main__':
    unittest.main()
