#!/usr/bin/env python3
"""Generate CASE_CATALOG.tsv from real param-matrix test modules.

Source of truth = the test modules themselves: every eunit test name that
starts with a case id pattern <OP>-<SCENARIO>-<NNN> becomes one catalog row.

Merge semantics (v2): the generator is regen-safe —
  * existing rows keep their operator-filled method/path/scenario/status/
    receipt columns (never auto-PASS; status only moves via real receipts);
  * duplicate rows in the existing file are dropped (first occurrence wins);
  * rows for cases that are intentionally absent from modules (BLOCKED /
    NOT_APPLICABLE) are kept via EXTRA_ROWS so a regen cannot silently
    hide blocked coverage;
  * genuinely new module cases are appended as IMPL with '?' placeholders.
"""
import re
import sys
from pathlib import Path

REPO = Path(sys.argv[1]) if len(sys.argv) > 1 else Path('.')
TEST_DIR = REPO / 'test' / 'api'
OUT = TEST_DIR / 'internal-api-coverage' / 'CASE_CATALOG.tsv'

CASE_RE = re.compile(r'<<"((?:GI-\d+|INT-\d+)-(?:PARAM|COMB|SEC|IDEM|DB|AUTH)-\d+)[^"]*"')
def load_route_index():
    """api_id -> (method, path) 从冻结 manifest 派生（不手工维护映射表）。"""
    import yaml
    document = yaml.safe_load((REPO / 'api/internal/v1/manifest.yaml').read_text(encoding='utf-8'))
    return {
        row['id']: (row['method'], row['path'])
        for row in document['routes']
        if str(row['id']).startswith(('INT-', 'GI-'))
    }


ROUTE_INDEX = load_route_index()

# Intentionally module-absent rows: BLOCKED / NOT_APPLICABLE must stay visible
# in the catalog even though no test descriptor exists for them (BLOCKED is
# better than silent omission; skip must not count as PASS).
EXTRA_ROWS = [
    (
        'GI-31-PARAM-004',
        (
            'GI-31-PARAM-004\tGI-31\tPOST\t/api/internal/v1/sso/login/tickets\tMISSING\t'
            'enterprise_sso_issue_param_http_tests.erl\tBLOCKED_IDEFC-004\t'
            't12a_final7.log crash report'
        ),
    ),
    (
        'GI-31-PARAM-021',
        (
            'GI-31-PARAM-021\tGI-31\tPOST\t/api/internal/v1/sso/login/tickets\tDUPLICATE\t'
            'enterprise_sso_issue_param_http_tests.erl\tNOT_APPLICABLE_CON-NA-001\t'
            'migrations/00000304 uq_eei_source_org_ext'
        ),
    ),
]

HEADER = '# case_id\tapi_id\tmethod\tpath\tscenario\timpl_file\tstatus\treceipt\n'


def load_existing():
    rows = {}
    order = []
    if not OUT.exists():
        return rows, order
    for line in OUT.read_text().splitlines():
        if line.startswith('#') or not line.strip():
            continue
        cid = line.split('\t', 1)[0]
        if cid in rows:
            continue  # dedupe: first occurrence wins
        rows[cid] = line
        order.append(cid)
    return rows, order


def main():
    existing, order = load_existing()
    seen = set()
    for f in sorted(TEST_DIR.glob('*_param_http_tests.erl')):
        src = f.read_text()
        for m in CASE_RE.finditer(src):
            cid = m.group(1)
            if cid in seen:
                continue
            seen.add(cid)
            if cid in existing:
                continue  # preserve operator-filled row verbatim
            op = '-'.join(cid.split('-')[:2])
            method, path = ROUTE_INDEX.get(op, ('?', '?'))
            scenario = cid.split('-')[1]
            row = '\t'.join([cid, op, method, path, scenario, f.name, 'IMPL', ''])
            existing[cid] = row
            order.append(cid)
    extra_ids = []
    for cid, row in EXTRA_ROWS:
        if cid not in existing:
            existing[cid] = row
            extra_ids.append(cid)
    with OUT.open('w') as fh:
        fh.write(HEADER)
        for cid in order + extra_ids:
            fh.write(existing[cid] + '\n')
    total = len(order) + len(extra_ids)
    print(f'wrote {total} rows to {OUT}')


if __name__ == '__main__':
    main()
