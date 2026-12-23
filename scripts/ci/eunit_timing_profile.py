#!/usr/bin/env python3
"""Per-root EUnit timing profile on a disposable owned stack.

`quality.escript eunit --full` is bound to a signed STATE.json and a native
postgres toolchain, so the sharded runner cannot be pointed at the docker owned
stack. This tool measures the same root universe -- every module of
imboy_quality_full:inventory/1 -- through the legacy single-VM track instead:

  * ordinary roots run in batches (EUNIT_MODS) of N per fresh VM, the way a
    sharded worker VM hosts many roots;
  * exclusive roots run one per fresh VM (t=ROOT) through
    talk_record_owned_eunit_fixture:entry/1, like the exclusive lane;
  * imboy_quality_timing supplies the in-VM milliseconds of each root; the exit
    code and wall-clock are kept for roots it cannot time.

Measurement only: no acceptance verdict, nothing written outside --out, and no
credential is ever read here -- every VM starts through
`eunit_owned_pg.sh run`, which sources the stack's secrets itself.
"""
import argparse
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
import json
import os
import re
import signal
import subprocess
import sys
import threading
import time
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
OWNED = REPO / 'scripts' / 'ci' / 'eunit_owned_pg.sh'
TALK_MARKER = 'IMBOY_ERLANG_QUALITY:talk_owned:maint'
TALK_BUCKET = 'talk-record-relay'
QUALITY_EBIN = '.erlang.mk/quality-test-ebin'
# Overrides the erlang.mk spec macro on the make command line. $1 is the module
# list make substitutes, so it has to reach make as a single dollar.
ENTRY_SPEC = '[talk_record_owned_eunit_fixture:entry(M) || M <- $1]'
EMPTY_SELECTION = 'EUNIT_EMPTY_SELECTION'
STATUSES = ('ok', 'passed_unattributed', 'zero_cases', 'failed', 'timeout', 'vm_lost', 'batch_failed', 'not_run')
WORKER_MODELS = (4, 6, 8)
LOCK = threading.Lock()

INVENTORY_ERL = '''
io:format("~s~n", [fun() ->
    %% os:getcwd/0 is a NIF that is not loaded this early in a -eval boot.
    {ok, Cwd} = file:get_cwd(),
    #{ordinary := O, excluded := E} = imboy_quality_full:inventory(Cwd),
    json:encode(#{ordinary => [atom_to_binary(M) || M <- O],
                 excluded => [atom_to_binary(M) || M <- E]})
end()]),
halt(0).
'''

PREPARE_ERL = '''
try
    Repo = os:getenv("EUNIT_TIMING_REPO"),
    Tag = os:getenv("EUNIT_TIMING_TAG"),
    Scratch = os:getenv("EUNIT_TIMING_SCRATCH"),
    [code:add_patha(filename:join([Repo, "deps", Dep, "ebin"])) || Dep <- ["epgsql", "erlang_migrate"]],
    {ok, _} = application:ensure_all_started(epgsql),
    Args = imboy_quality_fixture:pg_args_from_config(os:getenv("EUNIT_CONFIG") ++ ".config"),
    {ok, C} = imboy_quality_fixture:connect(Args#{database => "postgres"}),
    Sys = imboy_quality_fixture:system_identifier(C),
    Maint = "imboy_quality_talk_owned_maint_" ++ Tag,
    ok = imboy_quality_fixture:ensure_marked_database(C, Maint, os:getenv("EUNIT_TIMING_MARKER")),
    ok = imboy_quality_fixture:connect_db(Args, Maint, fun imboy_quality_fixture:ensure_marker/1),
    %% What talk_garage_env/4 provisions for the talk_record roots: the AAC fixture and
    %% a private Garage config. The key material comes from this VM's own environment
    %% and only ever lands inside the owned run root.
    {ok, Aac} = imboy_quality_resources:ensure_aac_fixture(Scratch),
    Spool = filename:join(Scratch, "spool_" ++ Tag),
    ok = file:make_dir(Spool),
    Garage = filename:join(Scratch, "garage_" ++ Tag ++ ".json"),
    ok = file:write_file(Garage, json:encode(#{
        endpoint => list_to_binary(os:getenv("IMBOY_GARAGE_ENDPOINT")),
        bucket => <<"talk-record-relay">>,
        region => <<"garage">>,
        access_key => list_to_binary(os:getenv("IMBOY_GARAGE_ACCESS_KEY")),
        secret_key => list_to_binary(os:getenv("IMBOY_GARAGE_SECRET_KEY")),
        spool_dir => list_to_binary(Spool)}), [exclusive]),
    io:format("EUNIT_TIMING_PREPARED ~s~n", [json:encode(#{
        maint_db => list_to_binary(Maint), system_id => list_to_binary(Sys),
        garage_config => list_to_binary(Garage), aac_fixture => list_to_binary(Aac)})]),
    halt(0)
catch
    Class:Reason ->
        io:format(standard_error, "EUNIT_TIMING_PREPARE_FAILED ~p ~p~n", [Class, Reason]),
        halt(1)
end.
'''

DROP_IDLE_DBS = (
    "select format('DROP DATABASE IF EXISTS %I;', datname) from pg_database d "
    "where (datname like 'inttest\\_%' or datname like 'attv5\\_%') "
    "and not exists (select 1 from pg_stat_activity a where a.datname = d.datname)")


# ------------------------------------------------------------------ pure logic
def parse_listener(path):
    """root -> in-VM ms from an imboy_quality_timing file; {} when it wrote nothing."""
    try:
        document = json.loads(Path(path).read_text(encoding='utf-8'))
    except (OSError, ValueError):
        return {}
    if not isinstance(document, dict) or document.get('schema') != 1:
        return {}
    times = document.get('root_ms', {})
    if not isinstance(times, dict):
        return {}
    return {root: ms for root, ms in times.items() if isinstance(ms, int)}


def outcome(roots, code, timed_out, timed, tail, primer=None):
    """Per-root status of one VM. The listener only writes when the whole run passed.

    A primer only boots the application for the root behind it; it is judged and
    timed elsewhere, so the remaining root keeps single-VM semantics.
    """
    if primer and roots and roots[0] == primer:
        return outcome(roots[1:], code, timed_out, timed, tail)
    if timed_out:
        return {root: 'timeout' for root in roots}
    if code == 0:
        if len(roots) == 1:
            # A lone root that exited 0 ran and passed. Without listener timing the
            # entry wrapper hid it, so its wall-clock stands in (see merge).
            return {roots[0]: 'ok' if roots[0] in timed else 'passed_unattributed'}
        return {root: 'ok' if root in timed else 'zero_cases' for root in roots}
    if code == 2 and EMPTY_SELECTION in tail:
        return {root: 'zero_cases' for root in roots}
    if code == 2:
        # A failed batch cannot blame one root; the retry pass runs them singly.
        return {root: 'batch_failed' if len(roots) > 1 else 'failed' for root in roots}
    return {root: 'vm_lost' for root in roots}


def budgeted_roots(repo=REPO):
    """Roots wrapped in a timeout by talk_record_owned_eunit_fixture:entry/1.

    Their top-level test id is the wrapper's fun, so the listener never attributes
    them; they run alone and are measured by wall-clock.
    """
    source = (repo / 'test/common/talk_record_owned_eunit_fixture.erl').read_text(encoding='utf-8')
    block = re.search(r'budgets\(\) ->\s*\[(.*?)\]\.', source, re.S)
    if block is None:
        raise SystemExit('cannot find budgets() in talk_record_owned_eunit_fixture.erl')
    return re.findall(r'\{(\w+),\s*\d+\}', block.group(1))


def batches(roots, size):
    return [roots[i:i + size] for i in range(0, len(roots), size)]


def lpt(times, workers):
    """Longest-processing-time-first: the per-worker sums for `workers` lanes."""
    loads = [0] * workers
    for ms in sorted(times, reverse=True):
        loads[loads.index(min(loads))] += ms
    return loads


def family(root):
    return '_'.join(root.split('_')[:2])


def merge(records, universe, meta):
    """Fold item records into one profile; a later record for a root wins.

    A single VM's fastest wall-clock is the boot baseline. Roots the listener could
    not attribute are ranked by wall-clock minus that baseline and flagged as such.
    """
    ordinary = set(universe['ordinary'])
    roots = {}
    boot = min([record['wall_ms'] for record in records if len(record['roots']) == 1] or [0])
    first = [record for record in records if record.get('at') and record['pass'] == 1]
    collection_ms = (
        max(record['at'] * 1000 + record['wall_ms'] for record in first) -
        min(record['at'] * 1000 for record in first)) if first else 0
    for record in records:
        single = len(record['roots']) == 1 or bool(record.get('primer'))
        for root, status in record['status'].items():
            if record.get('primer') == root and len(record['roots']) > 1:
                continue  # the primer only boots the application; its own run times it
            entry = {'status': status, 'kind': 'ordinary' if root in ordinary else 'exclusive',
                     'lane': record['lane'], 'pass': record['pass'], 'item': record['id']}
            if single:
                entry['wall_ms'] = record['wall_ms']
            if status == 'ok':
                entry['ms'], entry['via'] = record['timed'][root], 'listener'
            elif status == 'passed_unattributed':
                entry['ms'], entry['via'] = max(0, record['wall_ms'] - boot), 'wall'
            roots[root] = entry
    buckets = {status: [] for status in STATUSES}
    for root in universe['ordinary'] + universe['excluded']:
        buckets[roots.get(root, {}).get('status', 'not_run')].append(root)
    return dict(meta, schema=1, kind='IMBOY_EUNIT_TIMING_PROFILE', boot_ms=boot,
                collection_ms=collection_ms, collection_items=len(first),
                roots=roots, buckets=buckets, total_roots=sum(len(v) for v in buckets.values()))


def root_times(profile):
    """The listener schema, so the profile can feed IMBOY_EUNIT_PROFILE_IN."""
    return {'schema': 1, 'audio_window': profile['audio_window'], 'unattributed': 0,
            'root_ms': {root: entry['ms'] for root, entry in sorted(profile['roots'].items())
                        if entry['status'] in ('ok', 'passed_unattributed')}}


TIMED = ('ok', 'passed_unattributed')


def ranked(profile):
    return sorted(((root, entry['ms']) for root, entry in profile['roots'].items()
                   if entry['status'] in TIMED), key=lambda item: (-item[1], item[0]))


def worker_model(profile):
    """Ordinary lane under LPT, and the exclusive lane's serial sum (both from timed roots)."""
    times = [ms for root, ms in ranked(profile) if profile['roots'][root]['kind'] == 'ordinary']
    exclusive = sum(ms for root, ms in ranked(profile) if profile['roots'][root]['kind'] == 'exclusive')
    return [{'workers': workers, 'ordinary_ms': max(lpt(times, workers)),
             'exclusive_ms': exclusive} for workers in WORKER_MODELS]


def render_markdown(profile, top):
    top_roots = ranked(profile)[:top]
    total = sum(ms for _, ms in ranked(profile))
    buckets = profile['buckets']
    lanes = max((entry['lane'] for entry in profile['roots'].values()), default=-1) + 1

    def count(status):
        return len(buckets.get(status, []))

    def share(ms):
        return 100 * ms / total if total else 0

    lines = [
        '# EUnit timing profile', '',
        '- stack system_identifier: %s; audio_window: %s; lanes: %s; batch: %s; boot baseline %dms' % (
            profile['system_id'], profile['audio_window'], lanes, profile['batch'],
            profile.get('boot_ms', 0)),
        '- roots: %s (ordinary %s, exclusive %s); timed: %s (%s by wall-clock), serial total %.1fs' % (
            profile['total_roots'], len(profile['universe']['ordinary']),
            len(profile['universe']['excluded']), count('ok') + count('passed_unattributed'),
            count('passed_unattributed'), total / 1000),
        *(['- measured wall: %.0fs across %s first-pass items' % (
            profile['collection_ms'] / 1000, profile['collection_items'])]
          if profile.get('collection_items') else []),
        *(['- merged from: %s' % ', '.join(Path(path).name for path in profile['merged_from'])]
          if profile.get('merged_from') else []),
        '- untimed: ' + ', '.join('%s %s' % (status, count(status)) for status in STATUSES[2:]
                                  if count(status)), '',
        '## Top %s slow roots (in-VM ms)' % len(top_roots), '',
        '| # | root | ms | via | kind | share | cumulative |', '|---:|---|---:|---|---|---:|---:|']
    cumulative = 0
    for index, (root, ms) in enumerate(top_roots, 1):
        cumulative += ms
        lines.append('| %d | %s | %d | %s | %s | %.1f%% | %.1f%% |' % (
            index, root, ms, profile['roots'][root]['via'], profile['roots'][root]['kind'],
            share(ms), share(cumulative)))

    families = defaultdict(lambda: [0, 0, 0, ''])
    for root, ms in ranked(profile):
        slot = families[family(root)]
        slot[0] += 1
        slot[1] += ms
        if ms > slot[2]:
            slot[2], slot[3] = ms, root
    lines += ['', '## By family (timed roots)', '', '| family | roots | total ms | max ms | slowest root |',
              '|---|---:|---:|---:|---|']
    for name, (roots, ms, peak, slowest) in sorted(families.items(), key=lambda item: -item[1][1])[:25]:
        lines.append('| %s | %d | %d | %d | %s |' % (name, roots, ms, peak, slowest))

    lines += ['', '## Worker model (LPT over timed ordinary roots; exclusive lane serial)', '',
              '| workers | ordinary lane s | exclusive serial s | serial upper bound s |',
              '|---:|---:|---:|---:|']
    for row in worker_model(profile):
        lines.append('| %d | %.1f | %.1f | %.1f |' % (
            row['workers'], row['ordinary_ms'] / 1000, row['exclusive_ms'] / 1000,
            (row['ordinary_ms'] + row['exclusive_ms']) / 1000))

    lines += ['', '## Untimed roots', '']
    for status in STATUSES[2:]:
        roots = buckets.get(status, [])
        if roots:
            lines.append('- %s (%d): %s' % (status, len(roots), ', '.join(sorted(roots)[:40]) +
                                             (' …' if len(roots) > 40 else '')))
    return '\n'.join(lines) + '\n'


# ------------------------------------------------------------------ live stack
def inventory(repo=REPO):
    cmd = ['erl', '-noshell', '-pa', 'ebin', '-pa', QUALITY_EBIN, '-eval', INVENTORY_ERL]
    # No crash dump in the checkout when a probe dies during boot.
    result = subprocess.run(cmd, cwd=repo, env=dict(os.environ, ERL_CRASH_DUMP_BYTES='0'),
                            text=True, capture_output=True, timeout=300)
    line = next((l for l in result.stdout.splitlines() if l.startswith('{"ordinary"')), None)
    if result.returncode != 0 or line is None:
        raise SystemExit('inventory failed (rc=%s): %s' % (result.returncode, result.stderr[-600:]))
    return json.loads(line)


def garage(root, *words):
    identity = root / 'identity.json'
    container = json.loads(identity.read_text(encoding='utf-8'))['garage']['container_id']
    return subprocess.run(['docker', 'exec', container, '/garage', *words],
                          capture_output=True, text=True, timeout=120)


def prepare(root, out, repo=REPO):
    """TALK_OWNED maint DB, AAC fixture and private Garage config, via library calls only."""
    scratch = root / 'talk_owned'
    (scratch / 'run').mkdir(parents=True, exist_ok=True)
    # The key name is eunit_owned_pg.sh's single read-write key.
    garage(root, 'bucket', 'create', TALK_BUCKET)
    granted = garage(root, 'bucket', 'allow', TALK_BUCKET, '--read', '--write', '--key', 'eunit-owned-rw')
    tag = 'p%d' % int(time.time())
    env = dict(os.environ, ERL_CRASH_DUMP_BYTES='0', EUNIT_TIMING_REPO=str(repo),
               EUNIT_TIMING_TAG=tag, EUNIT_TIMING_MARKER=TALK_MARKER, EUNIT_TIMING_SCRATCH=str(scratch))
    cmd = ['bash', str(OWNED), 'run', '--root', str(root), '--',
           'erl', '-noshell', '-pa', 'ebin', '-pa', QUALITY_EBIN, '-eval', PREPARE_ERL]
    result = subprocess.run(cmd, cwd=repo, env=env, text=True, capture_output=True, timeout=600)
    line = next((l for l in result.stdout.splitlines() if l.startswith('EUNIT_TIMING_PREPARED ')), None)
    if result.returncode != 0 or line is None or granted.returncode != 0:
        # Keep the failure text with the stack (0700) rather than echoing it.
        report = root / 'timing-prepare.err'
        report.write_text(result.stderr, encoding='utf-8')
        raise SystemExit('prepare failed (rc=%s, grant rc=%s); diagnostics: %s' % (
            result.returncode, granted.returncode, report))
    (root / 'timing-prepare.err').unlink(missing_ok=True)
    return json.loads(line[len('EUNIT_TIMING_PREPARED '):])


def build(cfg):
    """One serial test-build first: parallel makes racing the same stamps corrupt the ebin."""
    result = subprocess.run([cfg.make, 'test-build'], cwd=REPO,
                            env=dict(os.environ, IMBOYENV='local', ERL_CRASH_DUMP_BYTES='0'),
                            text=True, capture_output=True, timeout=3600)
    log = cfg.out / 'logs' / 'test-build.log'
    log.write_text(result.stdout + result.stderr, encoding='utf-8')
    if result.returncode != 0:
        raise SystemExit('test-build failed (rc=%s); see %s' % (result.returncode, log))


def find_binary(repo, *relative):
    for base in [repo, *repo.parents]:
        candidate = base.joinpath(*relative)
        if candidate.is_file():
            return candidate
    return None


def base_env(cfg, prepared):
    """What the sharded runner hands every worker: the TALK_OWNED contract and its fixtures.

    IMBOY_EUNIT_MARKER_TEMPLATE is deliberately absent: the clone path insists on a
    worker -config file, which the legacy track never has, so opted-in roots migrate
    fresh here (slightly more than they cost under the sharded runner).
    """
    scratch = str(cfg.root / 'talk_owned')
    # make stays on IMBOYENV=local (test changes its build behaviour and the lanes
    # then race on ebin/imboy.app); only the VM sees `test`, the way the sharded
    # runner starts its workers -- the HTTP suites assert os:getenv("IMBOYENV").
    env = {'IMBOYENV': 'local', 'ERL_CRASH_DUMP_BYTES': '0',
           'ERL_FLAGS': ' '.join(filter(None, ['-env IMBOYENV ' + cfg.imboyenv, cfg.erl_flags]))}
    if prepared.get('maint_db'):
        env.update({
            'TALK_OWNED_MAINT_DB': prepared['maint_db'], 'TALK_OWNED_PG_MARKER': TALK_MARKER,
            'TALK_OWNED_PG_SYSTEM_ID': prepared['system_id'],
            'TALK_OWNED_RUN_ROOT': scratch + '/run', 'TALK_OWNED_SCRATCH_ROOT': scratch,
            'I03_TEST_ROOT': scratch, 'TALK_RECORD_PRIVATE_GARAGE_CONFIG': prepared['garage_config'],
            'TALK_HTTP_AAC_FIXTURE': prepared['aac_fixture']})
    fixture = REPO / 'test/fixtures/geo_regions/consumer_path.json'
    if fixture.is_file():
        env['I03_TEST_FIXTURE'] = str(fixture)
    return env


def single_env(cfg, item):
    """Overlays the exclusive lane normally provisions per root (binary roots only)."""
    env = {}
    if cfg.hird_bin:
        out = cfg.out / 'hird' / item
        out.mkdir(parents=True, exist_ok=True)
        env.update({'IMBOY_HIRD_BIN': str(cfg.hird_bin), 'IMBOY_HIRD_OUT_ROOT': str(out),
                    'IMBOY_HIRD_FORCE_REBUILD': '1'})
    if cfg.textguard_bin:
        env['TEXTGUARD_TEST_BINARY'] = str(cfg.textguard_bin)
    return env


def drop_idle_dbs(root):
    """Drop leftover one-shot marker databases that no backend is using."""
    identity = root / 'identity.json'
    if not identity.is_file():
        return
    container = json.loads(identity.read_text(encoding='utf-8'))['pg']['container_id']
    psql = ['docker', 'exec', '-i', container, 'psql', '-X', '-q', '-U', 'imboy_user', '-d', 'postgres']
    listing = subprocess.run(psql + ['-At', '-c', DROP_IDLE_DBS], text=True, capture_output=True, timeout=60)
    if listing.returncode == 0 and listing.stdout.strip():
        subprocess.run(psql, input=listing.stdout, text=True, capture_output=True, timeout=120)


def kill_group(proc):
    try:
        os.killpg(proc.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


def run_item(item, roots, kind, cfg, env, lane, pass_no, note):
    """One fresh VM (or batch) through eunit_owned_pg.sh run; appends one record."""
    log = cfg.out / 'logs' / (item + '.log')
    profile = cfg.out / 'timing' / (item + '.json')
    if profile.exists():
        profile.unlink()
    # Every root goes through talk_record_owned_eunit_fixture:entry/1, batch or not:
    # without the wrapper the budgeted talk_record roots yield zero cases.
    args = ['EUNIT_MODS=' + ','.join(roots) if kind == 'batch' else 't=' + roots[0],
            'EUNIT_TEST_SPEC=' + ENTRY_SPEC]
    merged = dict(os.environ)
    merged.update(env)
    if len(roots) == 1:
        merged.update(single_env(cfg, item))
    merged['IMBOY_EUNIT_PROFILE_OUT'] = str(profile)
    started = time.monotonic()
    at = time.time()  # start of the VM, epoch seconds
    with open(log, 'w', encoding='utf-8') as stream:
        proc = subprocess.Popen(['bash', str(OWNED), 'run', '--root', str(cfg.root), '--',
                                 cfg.make, 'eunit', *args], cwd=REPO, env=merged,
                                stdout=stream, stderr=subprocess.STDOUT, start_new_session=True)
        try:
            code, timed_out = proc.wait(timeout=cfg.timeout_s), False
        except subprocess.TimeoutExpired:
            kill_group(proc)
            code, timed_out = proc.wait(), True
    wall_ms = int((time.monotonic() - started) * 1000)
    with open(log, 'rb') as stream:
        stream.seek(max(0, os.path.getsize(log) - 8192))
        tail = stream.read().decode('utf-8', 'replace')
    timed = parse_listener(profile)
    record = {'id': item, 'roots': roots, 'kind': kind, 'lane': lane, 'pass': pass_no, 'at': at,
              'primer': cfg.primer, 'wall_ms': wall_ms, 'exit': code, 'timed_out': timed_out,
              'timed': timed, 'status': outcome(roots, code, timed_out, timed, tail, cfg.primer)}
    with LOCK:
        with open(cfg.out / 'records.jsonl', 'a', encoding='utf-8') as stream:
            stream.write(json.dumps(record) + '\n')
        done = note()
        if done % cfg.cleanup_every == 0:
            drop_idle_dbs(cfg.root)
    statuses = sorted(set(record['status'].values()))
    print('%-46s %6dms exit=%s %s' % (item, wall_ms, code, ','.join(statuses)), file=sys.stderr, flush=True)
    return record


def load_records(out):
    path = out / 'records.jsonl'
    if not path.is_file():
        return []
    return [json.loads(line) for line in path.read_text(encoding='utf-8').splitlines() if line.strip()]


def collect(cfg):
    cfg.root = Path(cfg.root).resolve()
    cfg.out = Path(cfg.out).resolve()
    for name in ('logs', 'timing'):
        (cfg.out / name).mkdir(parents=True, exist_ok=True)
    build(cfg)
    universe = inventory()
    if cfg.primer and cfg.primer not in universe['ordinary']:
        raise SystemExit('--primer must name an ordinary root of the universe')
    if cfg.batches:
        universe['ordinary'] = universe['ordinary'][:cfg.batches * cfg.batch]
    if cfg.only:
        wanted = set(cfg.only.split(','))
        unknown = wanted - set(universe['ordinary']) - set(universe['excluded'])
        if unknown:
            raise SystemExit('roots not in the universe: %s' % ', '.join(sorted(unknown)))
        universe = {key: [root for root in roots if root in wanted] for key, roots in universe.items()}
    cfg.hird_bin = cfg.hird_bin or find_binary(REPO, 'hird', 'target', 'release', 'hird')
    cfg.textguard_bin = cfg.textguard_bin or find_binary(
        REPO, 'imboy-textguard', 'target', 'release', 'imboy-textguard')
    prepared = prepare(cfg.root, cfg.out)
    env = base_env(cfg, prepared)
    (cfg.out / 'prepared.json').write_text(json.dumps(prepared, indent=2, sort_keys=True), encoding='utf-8')

    done = load_records(cfg.out)
    finished = {record['id'] for record in done}
    counter = [len(done)]

    def note():
        counter[0] += 1
        return counter[0]

    def execute(jobs, pass_no):
        pending = [job for job in jobs if job['id'] not in finished]
        with ThreadPoolExecutor(cfg.lanes) as pool:
            list(pool.map(lambda job: run_item(
                job['id'], job['roots'], job['kind'], cfg, env, job['lane'], pass_no, note), pending))

    # Budgeted talk_record roots run alone: the entry wrapper hides them from the
    # listener, so only a lone VM's wall-clock can speak for them.
    wrapped = set(budgeted_roots())
    jobs = []
    if not cfg.skip_ordinary:
        batchable = [root for root in universe['ordinary'] if root not in wrapped]
        jobs += [{'id': 'b%03d' % index, 'roots': roots, 'kind': 'batch', 'lane': index % cfg.lanes}
                 for index, roots in enumerate(batches(batchable, cfg.batch))]
        if cfg.primer:
            # Roots that expect an already-running application get its boot for free.
            for job in jobs:
                job['roots'] = [cfg.primer] + job['roots']
        jobs += [{'id': 's-' + root, 'roots': [root], 'kind': 'single', 'lane': index % cfg.lanes}
                 for index, root in enumerate(universe['ordinary']) if root in wrapped]
    if not cfg.skip_exclusive:
        jobs += [{'id': 'x-' + root, 'roots': [root], 'kind': 'single', 'lane': index % cfg.lanes}
                 for index, root in enumerate(universe['excluded'])]
    execute(jobs, 1)

    # Roots a failed or timed-out batch could not speak for run once more alone.
    unresolved = sorted({root for record in load_records(cfg.out)
                         if record['kind'] == 'batch' and not record.get('primer')
                         for root, status in record['status'].items()
                         if status in ('batch_failed', 'timeout', 'vm_lost')})
    execute([{'id': 'r-' + root, 'roots': [root], 'kind': 'single', 'lane': index % cfg.lanes}
             for index, root in enumerate(unresolved)], 2)

    records = load_records(cfg.out)
    meta = {'created_at': time.strftime('%Y-%m-%dT%H:%M:%S%z'), 'system_id': prepared['system_id'],
            'audio_window': 'short_20s', 'batch': cfg.batch, 'universe': universe,
            'lanes_requested': cfg.lanes}
    profile = merge(records, universe, meta)
    (cfg.out / 'profile.json').write_text(json.dumps(profile, indent=1, sort_keys=True), encoding='utf-8')
    (cfg.out / 'root-times.json').write_text(json.dumps(root_times(profile), indent=1, sort_keys=True),
                                             encoding='utf-8')
    return profile


def merge_runs(out, sources):
    """Fold reruns over the first run: a root measured again wins, the rest stay."""
    records, base = [], None
    for source in sources:
        records += load_records(Path(source))
        profile = json.loads((Path(source) / 'profile.json').read_text(encoding='utf-8'))
        base = base or profile
    meta = {key: base[key] for key in ('system_id', 'audio_window', 'batch', 'universe')}
    meta.update(created_at=time.strftime('%Y-%m-%dT%H:%M:%S%z'),
                merged_from=[str(Path(source)) for source in sources], lanes_requested=base.get('lanes_requested'))
    profile = merge(records, base['universe'], meta)
    # Wall-clock spans of separate runs do not add up to one measurement.
    profile.update(collection_ms=0, collection_items=0)
    out = Path(out)
    out.mkdir(parents=True, exist_ok=True)
    (out / 'profile.json').write_text(json.dumps(profile, indent=1, sort_keys=True), encoding='utf-8')
    (out / 'root-times.json').write_text(json.dumps(root_times(profile), indent=1, sort_keys=True),
                                         encoding='utf-8')
    return profile


def report(out, top):
    profile = json.loads((Path(out) / 'profile.json').read_text(encoding='utf-8'))
    markdown = render_markdown(profile, top)
    (Path(out) / 'REPORT.md').write_text(markdown, encoding='utf-8')
    return markdown


def make_binary():
    probe = subprocess.run(['make', '--version'], text=True, capture_output=True)
    return 'make' if probe.returncode == 0 and 'GNU Make 4' in probe.stdout.splitlines()[0] else 'gmake'


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(dest='command', required=True)
    collect_parser = commands.add_parser('collect', help='time every root on an owned stack')
    collect_parser.add_argument('--root', required=True, help='run root of eunit_owned_pg.sh up')
    collect_parser.add_argument('--out', required=True, help='profile directory (resumable)')
    collect_parser.add_argument('--lanes', type=int, default=4, help='parallel VMs (default 4)')
    collect_parser.add_argument('--batch', type=int, default=20, help='ordinary roots per VM (default 20)')
    collect_parser.add_argument('--timeout-s', type=float, default=300, help='per-VM wall-clock limit')
    collect_parser.add_argument('--cleanup-every', type=int, default=10, help='drop idle one-shot DBs every N VMs')
    collect_parser.add_argument('--only', help='comma-separated roots to profile')
    collect_parser.add_argument('--batches', type=int, help='only the first N ordinary batches (lane experiments)')
    collect_parser.add_argument('--primer', help='ordinary root that boots the app ahead of every batch')
    collect_parser.add_argument('--skip-ordinary', action='store_true')
    collect_parser.add_argument('--skip-exclusive', action='store_true')
    collect_parser.add_argument('--erl-flags', default='', help='extra ERL_FLAGS for every VM (e.g. "+S 2")')
    collect_parser.add_argument('--imboyenv', default='test', choices=['test', 'local'],
                                help='IMBOYENV for every VM (default test, like the sharded runner)')
    collect_parser.add_argument('--hird-bin', help='hird binary for the exclusive lane')
    collect_parser.add_argument('--textguard-bin', help='TextGuard binary for the exclusive lane')
    report_parser = commands.add_parser('report', help='render REPORT.md from a profile directory')
    report_parser.add_argument('--out', required=True)
    report_parser.add_argument('--top', type=int, default=50)
    merge_parser = commands.add_parser('merge', help='fold reruns over the first run')
    merge_parser.add_argument('--out', required=True)
    merge_parser.add_argument('sources', nargs='+', help='profile directories, earliest first')
    cfg = parser.parse_args(argv)
    if cfg.command == 'merge':
        merge_runs(cfg.out, cfg.sources)
        sys.stdout.write(report(cfg.out, 50))
        return 0
    if cfg.command == 'report':
        sys.stdout.write(report(cfg.out, cfg.top))
        return 0
    cfg.make = make_binary()
    collect(cfg)
    sys.stdout.write(report(cfg.out, 50))
    return 0


if __name__ == '__main__':
    sys.exit(main())
