#!/usr/bin/env python3
"""Generate CASE_CATALOG.tsv from real param-matrix test modules.

Source of truth = the test modules themselves: every eunit test name that
starts with a case id pattern <OP>-<SCENARIO>-<NNN> becomes one catalog row.
The status column is filled by the operator per executed receipt (never
auto-PASS): IMPLEMENTED -> EXECUTED_PASS only after EVIDENCE_INDEX has the
run receipt for the module.
"""
import re
import sys
from pathlib import Path

REPO = Path(sys.argv[1]) if len(sys.argv) > 1 else Path('.')
TEST_DIR = REPO / 'test' / 'api'
OUT = TEST_DIR.parent / 'api' / 'internal-api-coverage' / 'CASE_CATALOG.tsv'

CASE_RE = re.compile(r'<<"((?:GI-\d+|INT-\d+)-(?:PARAM|COMB|SEC|IDEM|DB|AUTH)-\d+)[^"]*"')
METHOD_PATH = {
    'GI-31': ('POST', '/api/internal/v1/sso/login/tickets'),
}

rows = []
seen = set()
for f in sorted(TEST_DIR.glob('*_param_http_tests.erl')):
    src = f.read_text()
    for m in CASE_RE.finditer(src):
        cid = m.group(1)
        if cid in seen:
            continue
        seen.add(cid)
        op = 'GI-31' if cid.startswith('GI-') else cid.split('-')[0]
        method, path = METHOD_PATH.get(op, ('?', '?'))
        scenario = cid.split('-')[1]
        rows.append((cid, op, method, path, scenario, f.name, 'IMPL'))

OUT.write_text(
    '# case_id\tapi_id\tmethod\tpath\tscenario\timpl_file\tstatus\treceipt\n'
)
with OUT.open('a') as fh:
    for r in rows:
        fh.write('\t'.join(r) + '\n')
print(f'wrote {len(rows)} rows to {OUT}')
