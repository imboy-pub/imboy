"""Contract for scripts/ci/eunit_owned_pg.sh: argument, ownership and secret handling.

Everything here runs on synthetic roots. No docker daemon, real database or real
credential is involved, and no assertion ever needs a secret value.
"""
import json
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import unittest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / 'scripts/ci/eunit_owned_pg.sh'
SOURCE = SCRIPT.read_text(encoding='utf-8')

OWNER = 'ab' * 16
PROJECT = 'imboy-eunit-owned-' + OWNER[:12]
RESERVED_PORTS = {4323, 15432, 9800, 9801, 9706, 3900, 3901, 63603, 15447, 5432}


def canary(tag):
    """A synthetic, obviously non-real value that must never reach stdout/stderr."""
    return 'SYNTH-CANARY-' + tag + '-0001'

IDENTITY = {
    'kind': 'IMBOY_EUNIT_OWNED_STACK', 'created_at': '2026-12-23T00:00:00+00:00',
    'run_root': '/synthetic/root', 'project': PROJECT,
    'pg': {'container_id': '0123456789abcdef0123', 'image': 'imboy/pg18@sha256:0', 'host': '127.0.0.1',
           'port': 15499, 'database': 'imboy_v1', 'user': 'imboy_user',
           'system_identifier': '7722406834813968428', 'host_loopback_sql': 'VERIFIED'},
    'garage': {'container_id': 'fedcba9876543210fedc', 'image': 'garage@sha256:0', 'host': '127.0.0.1',
               'port': 15498},
}


def definitions_only():
    """Everything before the dispatcher: the argument parser plus every function."""
    return SOURCE[:SOURCE.index('\ncase "$CMD" in')]


def extract_heredoc(anchor):
    start = SOURCE.index(anchor)
    start = SOURCE.index('\n', start) + 1
    return SOURCE[start:SOURCE.index('\nPY\n', start)]


class EunitOwnedPgTests(unittest.TestCase):
    def run_script(self, *args, env=None):
        merged = dict(os.environ)
        for name in list(merged):
            if name.startswith('IMBOY_EUNIT_'):
                del merged[name]
        merged.update(env or {})
        return subprocess.run(['bash', str(SCRIPT), *args], env=merged,
                              text=True, capture_output=True, timeout=120)

    def make_root(self, secret=True, identity=True):
        root = Path(tempfile.mkdtemp(prefix='imboy-eunit-owned-test.'))
        self.addCleanup(shutil.rmtree, root, ignore_errors=True)
        (root / 'owner').write_text(OWNER + '\n', encoding='utf-8')
        (root / 'project').write_text(PROJECT + '\n', encoding='utf-8')
        if identity:
            (root / 'identity.json').write_text(json.dumps(IDENTITY), encoding='utf-8')
        if secret:
            (root / 'secret.env').write_text(
                'EUNIT_OWNED_OWNER=%s\nEUNIT_OWNED_PROJECT=%s\nEUNIT_OWNED_ROOT=%s\n'
                'EUNIT_OWNED_PG_PORT=15499\nEUNIT_OWNED_PG_PASSWORD=%s\n'
                'EUNIT_OWNED_GARAGE_PORT=15498\nEUNIT_OWNED_GARAGE_ACCESS_KEY=GKID123\n'
                'EUNIT_OWNED_GARAGE_SECRET_KEY=%s\n'
                % (OWNER, PROJECT, root, canary('PG'), canary('GARAGE')), encoding='utf-8')
        return root

    # ------------------------------------------------------------------ usage
    def test_usage_exits_2_and_lists_every_command(self):
        for args in [[], ['--help'], ['-h'], ['bogus'], ['-x'], ['up', '--root'],
                     ['up', 'down'], ['extra', 'up']]:
            with self.subTest(args=args):
                result = self.run_script(*args)
                self.assertEqual(2, result.returncode, result.stderr)
                for command in ['up', 'run', 'status', 'down']:
                    self.assertIn('eunit_owned_pg.sh ' + command, result.stdout)

    def test_root_is_required_for_run_status_and_down(self):
        for command in ['run', 'status', 'down']:
            with self.subTest(command=command):
                result = self.run_script(command, env={'IMBOY_EUNIT_OWNED_ROOT': ''})
                self.assertEqual(2, result.returncode)
                self.assertIn('run root required', result.stderr)
                self.assertEqual('', result.stdout)

    def test_explicitly_empty_root_is_refused_instead_of_falling_back(self):
        # `down --root "$UNSET"` must never resolve to whichever stack the environment names.
        root = self.make_root()
        for command in ['run', 'status', 'down']:
            with self.subTest(command=command):
                result = self.run_script(command, '--root', '', env={'IMBOY_EUNIT_OWNED_ROOT': str(root)})
                self.assertEqual(2, result.returncode)
                self.assertIn('--root needs a non-empty run root directory', result.stderr)
                self.assertEqual('', result.stdout)
        self.assertTrue((root / 'secret.env').exists())

    def test_up_refuses_to_reuse_an_existing_root(self):
        result = self.run_script('up', '--root=' + str(self.make_root()))
        self.assertEqual(2, result.returncode)
        self.assertIn('refusing to reuse an existing run root', result.stderr)

    def test_directory_without_owner_file_is_refused(self):
        root = Path(tempfile.mkdtemp(prefix='imboy-eunit-owned-foreign.'))
        self.addCleanup(shutil.rmtree, root, ignore_errors=True)
        for command in ['run', 'status', 'down']:
            with self.subTest(command=command):
                result = self.run_script(command, '--root', str(root))
                self.assertEqual(2, result.returncode)
                self.assertIn('not an owned run root', result.stderr)

    # ---------------------------------------------------------------- secrets
    def test_status_prints_identity_but_never_secrets(self):
        result = self.run_script('status', '--root', str(self.make_root()))
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertIn('project    : ' + PROJECT, result.stdout)
        self.assertIn('system_identifier=7722406834813968428', result.stdout)
        self.assertIn('host_loopback_sql=VERIFIED', result.stdout)
        for secret in [canary('PG'), canary('GARAGE'), 'GKID123']:
            self.assertNotIn(secret, result.stdout + result.stderr)

    def test_status_without_identity_exits_2(self):
        result = self.run_script('status', '--root', str(self.make_root(identity=False)))
        self.assertEqual(2, result.returncode)
        self.assertIn('identity.json missing', result.stderr)

    def test_run_without_secret_env_exits_2(self):
        result = self.run_script('run', '--root', str(self.make_root(secret=False)), '--', 'true')
        self.assertEqual(2, result.returncode)
        self.assertIn('secret.env missing', result.stderr)
        self.assertEqual('', result.stdout)

    def test_identity_generator_emits_only_non_secret_fields(self):
        generator = extract_heredoc('<<\'PY\' >"$ROOT/identity.json"')
        argv = ['/synthetic/root', PROJECT, '0123456789abcdef', 'fedcba9876543210',
                'imboy/pg18@sha256:0', 'garage@sha256:0', '15499', '15498',
                '7722406834813968428', 'VERIFIED']
        result = subprocess.run([sys.executable, '-', *argv], input=generator + '\n',
                                text=True, capture_output=True)
        self.assertEqual(0, result.returncode, result.stderr)
        document = json.loads(result.stdout)
        self.assertEqual(
            {'kind', 'created_at', 'run_root', 'project', 'pg', 'garage'}, set(document))
        self.assertEqual(
            {'container_id', 'image', 'host', 'port', 'database', 'user', 'system_identifier',
             'host_loopback_sql'}, set(document['pg']))
        self.assertNotRegex(result.stdout.lower(), r'password|secret|access_key')
        self.assertEqual('7722406834813968428', document['pg']['system_identifier'])

    # ------------------------------------------------------------------- run
    RUN_ENV = ['PGHOST', 'PGPORT', 'PGUSER', 'PGDATABASE', 'EUNIT_CONFIG', 'EUNIT_USE_RELAY',
               'EUNIT_RELAY_TARGET', 'IMBOY_AUTO_MIGRATE', 'IMBOY_EUNIT_AUDIO_WINDOW',
               'IMBOY_PG_HOST', 'IMBOY_PG_PORT', 'IMBOY_PG_USERNAME', 'IMBOY_PG_USER',
               'IMBOY_PG_DATABASE', 'IMBOY_PG_DB', 'IMBOY_PG_PASSWORD',
               'IMBOY_GARAGE_PUBLIC_ENDPOINT', 'IMBOY_ATTACHMENT_REGISTRY', 'IMBOY_ALLOW_SHARED_PG',
               'HIRDPOC_PG_PORT', 'HIRDPOC_PG_DB', 'DIRECTORY_SYNC_INTTEST_PG_DB',
               'IMBOY_GARAGE_ENDPOINT', 'IMBOY_GARAGE_BUCKET', 'IMBOY_GARAGE_PUBLIC_BUCKET',
               'IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE', 'IMBOY_TEST_ENDPOINT',
               'TALK_OWNED_PG_HOST', 'TALK_OWNED_PG_PORT', 'TALK_OWNED_PG_USER',
               'TALK_OWNED_PG_PASSWORD', 'TALK_OWNED_MAINT_DB', 'A0_ENDPOINT', 'A0_AK', 'A0_SK',
               'W202_GARAGE_ENDPOINT', 'W202_GARAGE_BUCKET', 'W202_GARAGE_ACCESS_KEY',
               'W202_GARAGE_SECRET_KEY', 'EB_TEST_PROOF_NAMESPACE', 'EB_TEST_PROOF_QUEUE']

    def talk_owned_contract(self, root, **changes):
        contract = {
            'TALK_OWNED_MAINT_DB': 'imboy_quality_talk_owned_maint_x',
            'TALK_OWNED_PG_MARKER': 'IMBOY_ERLANG_QUALITY:talk_owned:maint',
            'TALK_OWNED_PG_SYSTEM_ID': IDENTITY['pg']['system_identifier'],
            'TALK_OWNED_RUN_ROOT': str(root) + '/talk_owned/run',
            'TALK_OWNED_SCRATCH_ROOT': str(root) + '/talk_owned'}
        contract.update(changes)
        return {name: value for name, value in contract.items() if value is not None}

    def run_env_probe(self, env=None):
        root = self.make_root()
        code = ('import json,os; print(json.dumps({n: os.environ.get(n) for n in %r}))'
                % self.RUN_ENV)
        return root, self.run_script('run', '--root', str(root), '--', sys.executable, '-c', code,
                                     env=env)

    def test_run_wires_the_owned_stack_into_the_test_environment(self):
        root, result = self.run_env_probe()
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual({
            'PGHOST': '127.0.0.1', 'PGPORT': '15499', 'PGUSER': 'imboy_user',
            'PGDATABASE': 'imboy_v1',
            'EUNIT_CONFIG': os.path.realpath(str(root)) + '/sys', 'EUNIT_USE_RELAY': '0',
            'EUNIT_RELAY_TARGET': '15499', 'IMBOY_AUTO_MIGRATE': 'false',
            # imboy_env:override_from_env/0 lets these outrank the derived config at app start.
            'IMBOY_PG_HOST': '127.0.0.1', 'IMBOY_PG_PORT': '15499', 'IMBOY_PG_USERNAME': 'imboy_user',
            'IMBOY_PG_USER': 'imboy_user', 'IMBOY_PG_DATABASE': 'imboy_v1', 'IMBOY_PG_DB': 'imboy_v1',
            'IMBOY_PG_PASSWORD': canary('PG'),
            'IMBOY_GARAGE_PUBLIC_ENDPOINT': 'http://127.0.0.1:15498',
            'IMBOY_ATTACHMENT_REGISTRY': None, 'IMBOY_ALLOW_SHARED_PG': None,
            'IMBOY_EUNIT_AUDIO_WINDOW': 'short', 'HIRDPOC_PG_PORT': '15499',
            'HIRDPOC_PG_DB': 'imboy_v1', 'DIRECTORY_SYNC_INTTEST_PG_DB': 'imboy_v1',
            'IMBOY_GARAGE_ENDPOINT': 'http://127.0.0.1:15498', 'IMBOY_GARAGE_BUCKET': 'imboy',
            'IMBOY_GARAGE_PUBLIC_BUCKET': 'imboy-public',
            'IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE': 'true',
            'IMBOY_TEST_ENDPOINT': 'http://127.0.0.1:15498',
            'TALK_OWNED_PG_HOST': None, 'TALK_OWNED_PG_PORT': None, 'TALK_OWNED_PG_USER': None,
            'TALK_OWNED_PG_PASSWORD': None, 'TALK_OWNED_MAINT_DB': None,
            'A0_ENDPOINT': 'http://127.0.0.1:15498', 'A0_AK': 'GKID123',
            'A0_SK': canary('GARAGE'),
            # The real-Garage gate chains read either set; both name this stack.
            'W202_GARAGE_ENDPOINT': 'http://127.0.0.1:15498', 'W202_GARAGE_BUCKET': 'imboy',
            'W202_GARAGE_ACCESS_KEY': 'GKID123', 'W202_GARAGE_SECRET_KEY': canary('GARAGE'),
            # A run root without the EB proof login exports nothing for that fixture.
            'EB_TEST_PROOF_NAMESPACE': None, 'EB_TEST_PROOF_QUEUE': None},
            json.loads(result.stdout))
        self.assertNotIn(canary('GARAGE'), result.stderr)

    def test_run_pins_inherited_data_plane_overrides_to_the_owned_stack(self):
        # A deploy-style shell may still export these. Left alone they would send the
        # application pool to another instance and silence the shared-PG guard.
        inherited = {
            'IMBOY_PG_HOST': '10.9.8.7', 'IMBOY_PG_PORT': '4323', 'IMBOY_PG_USER': 'dev',
            'IMBOY_PG_USERNAME': 'dev', 'IMBOY_PG_DB': 'imboy_dev', 'IMBOY_PG_DATABASE': 'imboy_dev',
            'IMBOY_PG_PASSWORD': canary('INHERITED'),
            'IMBOY_GARAGE_PUBLIC_ENDPOINT': 'http://127.0.0.1:3900',
            'IMBOY_ATTACHMENT_REGISTRY': '{"synthetic":true}', 'IMBOY_ALLOW_SHARED_PG': '1'}
        result = self.run_env_probe(inherited)[1]
        self.assertEqual(0, result.returncode, result.stderr)
        probes = json.loads(result.stdout)
        self.assertEqual({
            'IMBOY_PG_HOST': '127.0.0.1', 'IMBOY_PG_PORT': '15499', 'IMBOY_PG_USER': 'imboy_user',
            'IMBOY_PG_USERNAME': 'imboy_user', 'IMBOY_PG_DB': 'imboy_v1',
            'IMBOY_PG_DATABASE': 'imboy_v1', 'IMBOY_PG_PASSWORD': canary('PG'),
            'IMBOY_GARAGE_PUBLIC_ENDPOINT': 'http://127.0.0.1:15498',
            'IMBOY_ATTACHMENT_REGISTRY': None, 'IMBOY_ALLOW_SHARED_PG': None},
            {name: probes[name] for name in inherited})
        self.assertNotIn(canary('INHERITED'), result.stdout + result.stderr)

    def test_run_fills_the_talk_owned_pg_values_from_the_stack_when_opted_in(self):
        root = self.make_root()
        contract = self.talk_owned_contract(root)
        result = self.run_env_probe(contract)[1]
        self.assertEqual(0, result.returncode, result.stderr)
        probes = json.loads(result.stdout)
        self.assertEqual({'TALK_OWNED_PG_HOST': '127.0.0.1', 'TALK_OWNED_PG_PORT': '15499',
                          'TALK_OWNED_PG_USER': 'imboy_user',
                          'TALK_OWNED_PG_PASSWORD': canary('PG'),
                          'TALK_OWNED_MAINT_DB': 'imboy_quality_talk_owned_maint_x'},
                         {name: probes[name] for name in probes if name.startswith('TALK_OWNED')})
        self.assertNotIn(canary('PG'), result.stderr)

    def test_run_refuses_a_partial_or_foreign_talk_owned_contract(self):
        root = self.make_root()
        partial = self.talk_owned_contract(root, TALK_OWNED_PG_MARKER=None)
        for name, contract in [('TALK_OWNED_PG_MARKER', partial),
                               ('TALK_OWNED_PG_SYSTEM_ID', self.talk_owned_contract(
                                   root, TALK_OWNED_PG_SYSTEM_ID='1'))]:
            with self.subTest(name=name):
                result = self.run_env_probe(contract)[1]
                self.assertEqual(2, result.returncode)
                self.assertIn(name, result.stderr)
                self.assertEqual('', result.stdout)

    def test_run_keeps_an_explicit_audio_window_and_rejects_unknown_values(self):
        result = self.run_env_probe({'IMBOY_EUNIT_AUDIO_WINDOW': 'original'})[1]
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual('original', json.loads(result.stdout)['IMBOY_EUNIT_AUDIO_WINDOW'])
        result = self.run_env_probe({'IMBOY_EUNIT_AUDIO_WINDOW': 'forever'})[1]
        self.assertEqual(2, result.returncode)
        self.assertIn('IMBOY_EUNIT_AUDIO_WINDOW', result.stderr)

    # ------------------------------------------------------ marker template
    def template_probe(self, make_rc, erl_out, env=None):
        """Run ensure_marker_template against stub make/erl on a synthetic root."""
        stub = Path(tempfile.mkdtemp(prefix='imboy-eunit-owned-stub.'))
        self.addCleanup(shutil.rmtree, stub, ignore_errors=True)
        (stub / 'gmake').write_text(
            '#!/usr/bin/env bash\nexit %d\n' % make_rc, encoding='utf-8')
        (stub / 'erl').write_text(
            '#!/usr/bin/env bash\nprintf "%s\\n"\n' % erl_out, encoding='utf-8')
        for name in ('gmake', 'erl'):
            (stub / name).chmod(0o755)
        root = self.make_root()
        body = definitions_only() + '''
ROOT="$1"; EUNIT_CONFIG="$ROOT/sys"
ensure_marker_template gmake
printf 'binding=%s\\n' "${IMBOY_EUNIT_MARKER_TEMPLATE:-}"
'''
        merged = {k: v for k, v in os.environ.items()
                  if not k.startswith('IMBOY_EUNIT_MARKER_TEMPLATE')}
        merged['PATH'] = str(stub) + os.pathsep + os.environ['PATH']
        merged.update(env or {})
        result = subprocess.run(['bash', '-c', body, str(SCRIPT), 'run', str(root)],
                                env=merged, text=True, capture_output=True, timeout=120)
        return root, result

    def test_marker_template_binding_is_exported_only_when_well_formed(self):
        root, result = self.template_probe(0, '7722406834813968428:abcdef012345')
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertIn('candidate template binding: 7722406834813968428:abcdef012345',
                      result.stdout)
        self.assertIn('binding=7722406834813968428:abcdef012345', result.stdout)
        self.assertTrue((root / 'template.log').exists())

        root, result = self.template_probe(0, 'not-a-binding')
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertIn('candidate template unavailable', result.stdout)
        self.assertIn('binding=\n', result.stdout)

    def test_marker_template_prerequisite_failure_falls_back_to_fresh(self):
        _, result = self.template_probe(1, '7722406834813968428:abcdef012345')
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertIn('candidate template prerequisites failed', result.stdout)
        self.assertIn('binding=\n', result.stdout)

    def test_marker_template_respects_an_explicit_binding(self):
        binding = '7722406834813968428:abcdef012345'
        _, result = self.template_probe(1, 'should-not-run',
                                        env={'IMBOY_EUNIT_MARKER_TEMPLATE': binding})
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertIn('binding=' + binding, result.stdout)
        self.assertNotIn('candidate template', result.stdout)

    # ------------------------------------------------------ EB proof worker
    # The enterprise direct-asset fixture fails closed without EB_TEST_PROOF_QUEUE /
    # EB_TEST_PROOF_NAMESPACE and a proof worker on its own restricted login. The command
    # under test only enqueues asset IDs: the proof login stays with the worker (the
    # same boundary as the nightly --with-eb-proof wrapper).
    EB_PROBE = '''
import json, os
queue = os.environ['EB_TEST_PROOF_QUEUE']
pid = int(open(os.path.join(queue, 'worker.pid')).read())
# A proof killed mid-run leaves its task directory behind; cleanup must take it too.
task = os.path.join(queue, 'imboy-worker-1-abc', 'worker.task')
os.makedirs(os.path.dirname(task), exist_ok=True)
open(task, 'w').write('synthetic task')
try:
    os.kill(pid, 0)
    alive = True
except ProcessLookupError:
    alive = False
print(json.dumps({
    'queue': queue, 'namespace': os.environ.get('EB_TEST_PROOF_NAMESPACE'), 'worker_pid': pid,
    'worker_alive': alive, 'proof_env': sorted(n for n in os.environ if n.startswith('EB_PROOF_')),
    'login': os.environ.get('EUNIT_OWNED_EB_PROOF_PASSWORD')}))
'''

    def make_eb_root(self):
        root = self.make_root()
        with (root / 'secret.env').open('a', encoding='utf-8') as handle:
            handle.write('EUNIT_OWNED_EB_PROOF_PASSWORD=%s\n' % canary('EBPROOF'))
        return root

    def test_owned_attv5_matches_manifest_and_rejects_wrong_clone(self):
        root = self.make_eb_root().resolve()
        tag, module = 'p123abc', 'attachment_lifecycle_v5_w601_w2_pending_tests'
        db = 'attv5_chain_imboy_quality_w601w2p_' + tag
        manifest = root / 'talk_owned/runtime/attv5' / tag / (module + '.json')
        config = root / 'talk_owned' / ('timing_' + tag) / ('attv5_' + module + '.config')
        for path in (manifest, config):
            path.parent.mkdir(parents=True)
        manifest.write_text(json.dumps({'database': db}))
        config.write_text('[].')
        env = {'IMBOY_EUNIT_ATTV5_MODULE': module, 'V5_INTTEST_DB': db,
               'W403_RESOURCE_MANIFEST': str(manifest), 'W403_CONFIG_PATH': str(config)}
        probe = ('test "$W601_PROOF_QUEUE" = "$EB_TEST_PROOF_QUEUE" && '
                 'test -d "$W601_PROOF_QUEUE" && '
                 'echo "$PGDATABASE $IMBOY_PG_DATABASE $IMBOY_PG_DB $W202_GARAGE_BUCKET"')
        result = self.run_script('run', '--root', str(root), '--', 'bash', '-c', probe, env=env)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), f'{db} {db} {db} imboy-w403-{tag}')
        for key, bad in [('V5_INTTEST_DB', 'imboy_v1'), ('W403_CONFIG_PATH', str(manifest)),
                         ('W403_RESOURCE_MANIFEST', str(config))]:
            denied = self.run_script('run', '--root', str(root), '--', 'true', env={**env, key: bad})
            self.assertNotEqual(denied.returncode, 0, key)

    def test_run_gives_tests_the_proof_queue_and_worker_but_never_the_login(self):
        root = self.make_eb_root()
        result = self.run_script('run', '--root', str(root), '--',
                                 sys.executable, '-c', self.EB_PROBE)
        self.assertEqual(0, result.returncode, result.stderr)
        seen = json.loads(result.stdout)
        self.assertEqual('w403-garage', seen['namespace'])
        # The queue lives in the run root: a killed run leaves nothing outside it.
        queue = Path(seen['queue'])
        self.assertEqual(os.path.realpath(root), str(queue.parent))
        self.assertTrue(queue.name.startswith('eb-proof.'), queue.name)
        self.assertTrue(seen['worker_alive'])
        self.assertEqual([], seen['proof_env'])
        self.assertIsNone(seen['login'])
        self.assertNotIn(canary('EBPROOF'), result.stdout + result.stderr)
        # Worker and queue (nested task directory included) live exactly as long as the command.
        self.assertFalse(queue.exists())
        with self.assertRaises(ProcessLookupError):
            os.kill(seen['worker_pid'], 0)

    def test_run_keeps_the_command_status_and_still_stops_the_worker(self):
        root = self.make_eb_root()
        result = self.run_script('run', '--root', str(root), '--',
                                 'sh', '-c', 'echo "$EB_TEST_PROOF_QUEUE"; exit 7')
        self.assertEqual(7, result.returncode)
        queue = Path(result.stdout.strip())
        self.assertEqual(os.path.realpath(root), str(queue.parent))
        self.assertTrue(queue.name.startswith('eb-proof.'))
        self.assertFalse(queue.exists())
        self.assertNotIn(canary('EBPROOF'), result.stdout + result.stderr)

    def await_queue(self, root):
        deadline = time.monotonic() + 20
        while time.monotonic() < deadline:
            for path in root.glob('eb-proof.*'):
                if (path / 'worker.pid').exists():
                    return path
            time.sleep(0.05)
        self.fail('the proof queue never appeared')

    def test_run_passes_a_signal_sent_to_the_wrapper_on_to_the_command_and_cleans_up(self):
        # With `exec` the signalled pid was the command itself. Now the wrapper is the
        # parent, so a signal that reaches only its pid must still stop the command -
        # and must not orphan the worker or leave the queue behind.
        for sig, status in [(signal.SIGTERM, 143), (signal.SIGINT, 130)]:
            with self.subTest(signal=sig.name):
                root = self.make_eb_root()
                merged = {k: v for k, v in os.environ.items() if not k.startswith('IMBOY_EUNIT_')}
                proc = subprocess.Popen(['bash', str(SCRIPT), 'run', '--root', str(root), '--',
                                         'sh', '-c', 'echo $$; exec sleep 30'],
                                        env=merged, text=True, stdout=subprocess.PIPE,
                                        stderr=subprocess.PIPE, start_new_session=True)
                self.addCleanup(proc.kill)
                queue = self.await_queue(root)
                worker = int((queue / 'worker.pid').read_text(encoding='utf-8'))
                proc.send_signal(sig)
                out, err = proc.communicate(timeout=30)
                self.assertEqual(status, proc.returncode, err)
                with self.assertRaises(ProcessLookupError):
                    os.kill(int(out.strip()), 0)
                with self.assertRaises(ProcessLookupError):
                    os.kill(worker, 0)
                self.assertEqual([], [p for p in root.glob('eb-proof.*')])
                self.assertNotIn(canary('EBPROOF'), out + err)

    # ------------------------------------------------------------- up: EB
    def stub_docker_sql(self, role='eb_direct_proof_worker'):
        """A docker that owns the pg container and records every exec: its argv, and
        the statement fed on stdin when `-i`; `-Atc` queries are answered with `role`."""
        stub = Path(tempfile.mkdtemp(prefix='imboy-eunit-owned-sql.'))
        self.addCleanup(shutil.rmtree, stub, ignore_errors=True)
        sql = stub / 'sql'
        sql.mkdir()
        (stub / 'docker').write_text(
            '#!/usr/bin/env bash\n'
            'case "$1" in\n'
            '  ps) printf \'0123456789abcdef0123\\n\' ;;\n'
            '  exec)\n'
            '    n=$(ls "$STUB_SQL_DIR" | wc -l | tr -d " ")\n'
            '    printf \'%s\\n\' "$*" > "$STUB_SQL_DIR/$n.argv"\n'
            '    case "$*" in *-Atc*) printf \'%s\' "$STUB_ROLE" ;; *) [ "$2" != -i ] || cat > "$STUB_SQL_DIR/$n.stdin" ;; esac ;;\n'
            'esac\n'
            'exit 0\n', encoding='utf-8')
        (stub / 'docker').chmod(0o755)
        return {'PATH': str(stub) + os.pathsep + os.environ['PATH'],
                'STUB_SQL_DIR': str(sql), 'STUB_ROLE': role}, sql

    def up_function(self, call, env):
        """Run one `up` helper against the stub docker on a synthetic root."""
        body = definitions_only() + '\nROOT="$1"\n' + call + '\n'
        root = self.make_root()
        result = subprocess.run(['bash', '-c', body, str(SCRIPT), 'run', str(root)],
                                env=env, text=True, capture_output=True, timeout=120)
        return root, result

    def test_up_provisions_the_restricted_eb_proof_login_off_the_command_line(self):
        env, sql = self.stub_docker_sql()
        root, result = self.up_function('provision_eb_proof_login', env)
        self.assertEqual(0, result.returncode, result.stderr)
        password = re.search(r'^EUNIT_OWNED_EB_PROOF_PASSWORD=([0-9a-f]{64})$',
                             (root / 'secret.env').read_text(encoding='utf-8'), re.M).group(1)
        statements = [path.read_text(encoding='utf-8') for path in sql.glob('*.stdin')]
        self.assertEqual(1, len(statements))
        self.assertEqual(
            "CREATE ROLE imboy_eb_proof_worker LOGIN NOINHERIT PASSWORD '%s';\n"
            'GRANT eb_direct_proof_worker TO imboy_eb_proof_worker;\n' % password,
            statements[0])
        # The password travels on stdin only: never in an argv, stdout or stderr.
        for path in sql.glob('*.argv'):
            self.assertNotIn(password, path.read_text(encoding='utf-8'), path.name)
        self.assertNotIn(password, result.stdout + result.stderr)
        self.assertIn('EB proof worker login provisioned', result.stdout)

    def test_up_leaves_the_eb_proof_login_out_without_the_migrated_role(self):
        env, sql = self.stub_docker_sql(role='')
        root, result = self.up_function('provision_eb_proof_login', env)
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual([], list(sql.glob('*.stdin')))
        self.assertNotIn('EUNIT_OWNED_EB_PROOF_PASSWORD',
                         (root / 'secret.env').read_text(encoding='utf-8'))
        self.assertIn('not provisioned', result.stdout)

    def test_up_creates_the_bucket_the_enterprise_garage_checks_name(self):
        env, sql = self.stub_docker_sql()
        _, result = self.up_function('ensure_enterprise_bucket fedcba9876543210fedc', env)
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual(
            ['exec fedcba9876543210fedc /garage bucket allow synthetic-enterprise-assets '
             '--read --write --key eunit-owned-rw',
             'exec fedcba9876543210fedc /garage bucket create synthetic-enterprise-assets'],
            sorted(path.read_text(encoding='utf-8').strip() for path in sql.glob('*.argv')))

    # -------------------------------------------------------------- teardown
    SECRET_PATHS = ['secret.env', 'compose.json', 'sys.config', 'garage/garage.toml']
    # Garage writes its node key and its key table under its state directory.
    GARAGE_STATE = 'garage/lib'

    def stub_docker(self, containers='', known='', project=PROJECT):
        """A docker that owns nothing (or `containers` leftovers) and has the containers
        `known` (space-separated IDs). It inspects like the real CLI: an unknown container
        gets a bare newline on stdout and a non-zero exit."""
        stub = Path(tempfile.mkdtemp(prefix='imboy-eunit-owned-docker.'))
        self.addCleanup(shutil.rmtree, stub, ignore_errors=True)
        (stub / 'docker').write_text(
            '#!/usr/bin/env bash\n'
            'case "$1" in\n'
            '  inspect)\n'
            '    for id in $STUB_KNOWN; do\n'
            '      [ "$id" = "$2" ] && { printf \'%s\\n\' "$STUB_PROJECT"; exit 0; }\n'
            '    done\n'
            '    printf \'\\n\'; exit 1 ;;\n'
            '  ps) printf \'%s\' "$STUB_CONTAINERS" ;;\n'
            'esac\n'
            'exit 0\n', encoding='utf-8')
        (stub / 'docker').chmod(0o755)
        return {'PATH': str(stub) + os.pathsep + os.environ['PATH'], 'STUB_PROJECT': project,
                'STUB_CONTAINERS': containers, 'STUB_KNOWN': known}

    def test_down_refuses_a_recorded_container_that_belongs_to_another_project(self):
        root = self.make_root()
        self.write_secret_files(root)
        ids = IDENTITY['pg']['container_id'] + ' ' + IDENTITY['garage']['container_id']
        result = self.run_script('down', '--root', str(root),
                                 env=self.stub_docker(known=ids, project='someone-else'))
        self.assertEqual(2, result.returncode)
        self.assertIn('refusing to remove container', result.stderr)
        for name in self.SECRET_PATHS + [self.GARAGE_STATE]:
            self.assertTrue((root / name).exists(), name)

    def write_secret_files(self, root):
        for name in self.SECRET_PATHS + [self.GARAGE_STATE + '/meta/node_key']:
            (root / name).parent.mkdir(parents=True, exist_ok=True)
            (root / name).write_text(canary('PG'), encoding='utf-8')

    def test_down_removes_every_file_holding_the_stack_password(self):
        root = self.make_root()
        self.write_secret_files(root)
        env = self.stub_docker()
        result = self.run_script('down', '--root', str(root), env=env)
        self.assertEqual(0, result.returncode, result.stderr)
        receipt = json.loads((root / 'cleanup.json').read_text(encoding='utf-8'))
        self.assertEqual({'containers_remaining': 0, 'volumes_remaining': 0,
                          'secret_files_removed': True},
                         {key: receipt[key] for key in
                          ['containers_remaining', 'volumes_remaining', 'secret_files_removed']})
        for name in self.SECRET_PATHS + [self.GARAGE_STATE]:
            self.assertFalse((root / name).exists(), name)
        self.assertNotIn(canary('PG'), result.stdout + result.stderr)
        # compose.json is gone now; a repeated down stays a no-op instead of failing.
        again = self.run_script('down', '--root', str(root), env=env)
        self.assertEqual(0, again.returncode, again.stderr)

    def test_down_sweeps_a_proof_queue_left_by_a_killed_run(self):
        # SIGKILL runs no trap: the worker's queue (also its IMBOY_WORKER_TMPDIR, holding a
        # task file with the throwaway Garage key) stays in the run root until down.
        root = self.make_root()
        self.write_secret_files(root)
        task = root / 'eb-proof.AbC12345' / 'imboy-worker-1-abc' / 'worker.task'
        task.parent.mkdir(parents=True)
        task.write_text(canary('EBPROOF'), encoding='utf-8')
        result = self.run_script('down', '--root', str(root), env=self.stub_docker())
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertFalse((root / 'eb-proof.AbC12345').exists())
        self.assertNotIn(canary('EBPROOF'), result.stdout + result.stderr)

    def test_down_keeps_what_a_retry_needs_when_resources_remain(self):
        root = self.make_root()
        self.write_secret_files(root)
        result = self.run_script('down', '--root', str(root), env=self.stub_docker('leftover\n'))
        self.assertEqual(1, result.returncode)
        self.assertIn('still present after down', result.stderr)
        receipt = json.loads((root / 'cleanup.json').read_text(encoding='utf-8'))
        self.assertEqual(1, receipt['containers_remaining'])
        self.assertFalse(receipt['secret_files_removed'])
        # A container that still runs may be using the mounted Garage state.
        for name in ['compose.json', 'garage/garage.toml', 'sys.config', self.GARAGE_STATE]:
            self.assertTrue((root / name).exists(), name)

    def test_failed_up_removes_its_partial_stack_and_the_password_files(self):
        base = Path(tempfile.mkdtemp(prefix='imboy-eunit-owned-base.'))
        self.addCleanup(shutil.rmtree, base, ignore_errors=True)
        env = dict(self.stub_docker(), IMBOY_EUNIT_OWNED_BASE=str(base))
        result = self.run_script('up', env=env)
        self.assertEqual(1, result.returncode)
        self.assertIn("'up' failed", result.stderr)
        self.assertIn('removed the partial stack of project', result.stderr)
        roots = [path for path in base.iterdir() if path.is_dir()]
        self.assertEqual(1, len(roots))
        for name in ['secret.env', 'compose.json', 'garage/garage.toml', self.GARAGE_STATE]:
            self.assertFalse((roots[0] / name).exists(), name)

    # ------------------------------------------------------------------ ports
    def test_free_port_never_returns_a_reserved_or_shared_port(self):
        body = re.search(r'^free_port\(\) \{\n(.*?)^\}\n', SOURCE, re.S | re.M).group(1)
        listed = {int(p) for p in re.search(r'reserved = \{([^}]*)\}', body).group(1).split(',')}
        self.assertEqual(RESERVED_PORTS, listed)
        probe = definitions_only() + '\nfree_port() {\n' + body + '}\nfor n in $(seq 1 20); do free_port; done\n'
        # $0 must stay the script path: REPO and usage() are derived from it.
        result = subprocess.run(['bash', '-c', probe, str(SCRIPT), 'run'],
                                text=True, capture_output=True, timeout=120)
        self.assertEqual(0, result.returncode, result.stderr)
        ports = [int(line) for line in result.stdout.split()]
        self.assertEqual(20, len(ports))
        for port in ports:
            self.assertTrue(1024 < port < 65536, port)
            self.assertNotIn(port, RESERVED_PORTS)

    # ----------------------------------------------------------------- config
    def test_derived_sys_config_points_only_at_the_owned_stack(self):
        if not shutil.which('erl'):
            self.skipTest('erl is required to consult the derived config')
        root = Path(tempfile.mkdtemp(prefix='imboy-eunit-owned-cfg.'))
        self.addCleanup(shutil.rmtree, root, ignore_errors=True)
        body = definitions_only() + '''
ROOT="$1"; mkdir -p "$ROOT"
PG_PORT=15499 PG_PASSWORD=synth-pg GARAGE_PORT=15498
g_key_id=GKID123; g_secret=GSEC456
derive_sys_config
'''
        # $0 = script path so that REPO resolves to this checkout; the argument
        # parser consumes "run", leaving the root as $1.
        result = subprocess.run(['bash', '-c', body, str(SCRIPT), 'run', str(root)],
                                text=True, capture_output=True, timeout=120)
        self.assertEqual(0, result.returncode, result.stderr)
        derived = (root / 'sys.config').read_text(encoding='utf-8')
        for expected in ['password => "synth-pg"', '{test_db_host, "127.0.0.1"}',
                         '{test_db_port, 15499}', '{test_db_password, "synth-pg"}',
                         'endpoint => <<"http://127.0.0.1:15498">>',
                         'public_base_url => <<"http://127.0.0.1:15498">>',
                         'access_key => <<"GKID123">>', 'secret_key => <<"GSEC456">>']:
            self.assertIn(expected, derived)
        self.assertGreaterEqual(derived.count('port => 15499'), 2, 'pg_conf and super_account')
        shared = re.compile(r'port => 4323|port => 15432|127\.0\.0\.1:3900|127\.0\.0\.1:3901|s3\.imboy\.pub')
        for line in derived.splitlines():
            if not line.strip().startswith('%'):
                self.assertIsNone(shared.search(line), line)
        self.assertEqual(0o600, (root / 'sys.config').stat().st_mode & 0o777)


if __name__ == '__main__':
    unittest.main()
