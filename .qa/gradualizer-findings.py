#!/usr/bin/env python3
"""Gradualizer finding-level audit/classifier. No network or baseline writes.

The audit runs the pinned CLI on the existing source roster, writes exact raw
per-module status/logs, and seals the observed tool/source/BEAM context. The
classifier compares only reviewed canonical-main findings in a matching tool
profile. A tool exception is never a successfully analyzed module.
"""
import argparse
from collections import Counter
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import platform
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
import tarfile

PIN = '23533d7eb7541d8a146a507e837fdfff6499a202'
TIMER_SHA = '3ceab96a8c9fd1b159d0ec3c8649dc819f2494115e82fa0a5bdaf051a6a5662f'
PATH = re.compile(r'^src/[^\s:]+[.]erl$')
DIAG = re.compile(r'^(src/[^\s:]+[.]erl):([0-9]+)(?::([0-9]+))?:\s+.+$')
FAIL = re.compile(r'^❌ (src/[^\s:]+[.]erl)$')
SUMMARY = re.compile(r'^== gradualize-audit: modules=(\d+) failing=(\d+) budget=(\d+)$')
WARNING = re.compile(r'^=WARNING REPORT==== [^\n]+ ===$')
INCLUDE = re.compile(r'^Failed to find the following include files for "(src/[^\s:]+[.]erl)":$')
EXCEPTION = re.compile(r'^escript: exception (?:error|exit|throw):.*$')
HEAD = re.compile(r'^[a-z][a-zA-Z0-9_@]*\(')
SHA = re.compile(r'^[0-9a-f]{64}$')
GIT_SHA = re.compile(r'^[0-9a-f]{40}$')
CLI_PROFILE = ['-pa','ebin','-pa','<ordered dependency ebin roster>','-I','include',
    '--no_color','--fmt_location','brief','--specs_override_dir','tools/gradualizer/priv/extra_specs']
EXCLUDES = frozenset(('src/imboy_pb.erl', 'src/lib/elib_str.erl',
    'src/mcp/barrel_mcp_protocol.erl', 'src/mcp/barrel_mcp_registry.erl',
    'src/mcp/barrel_mcp_session.erl', 'src/mcp/barrel_mcp_tasks.erl',
    'src/mcp/barrel_mcp_schema.erl', 'src/mcp/barrel_mcp_uri_template.erl'))
TOOL_FLAGS = ['-I','include','-I','src','-pa','ebin','+debug_info','+nowarn_match_alias_pats']
PROFILE_KEYS = {'pin','tool_source_sha256','extra_specs_sha256','otp','erts','architecture','os','cli','tool_build_flags'}
RUN_KEYS = {'schema','profile','revision','tree','tool_binary_sha256','deps_source_sha256',
    'deps_beams_sha256','app_beams_sha256','deps_pin_sha256','source_sha256','roster_sha256',
    'status_sha256','logs_sha256','summary_sha256','budget','failed','modules','cli_args','tool_build_sha256','dependency_provenance_sha256'}
ROW_KEYS = {'kind','path','anchor','anchor_sha256','diagnostic_sha256','raw_sha256','count','disposition'}
BASE_KEYS = {'profile','canonical_revision','canonical_tree','receipt_sha256','run_sha256','exception_policy','findings'}


def require(ok, message):
    if not ok:
        raise ValueError(message)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def encode(value):
    return json.dumps(value, sort_keys=True, separators=(',', ':'), ensure_ascii=False).encode('utf-8')


def read_json(path):
    def pairs(values):
        obj = dict(values)
        require(len(obj) == len(values), f'duplicate JSON key in {path.name}')
        return obj
    return json.loads(path.read_text(encoding='utf-8'), object_pairs_hook=pairs)


def sha_file(path):
    require(path.is_file() and not path.is_symlink(), f'missing or linked input {path}')
    return digest(path.read_bytes())


def relative_path(path):
    pure = PurePosixPath(path)
    return not pure.is_absolute() and '..' not in pure.parts and '\\' not in path and str(pure) == path


def manifest(root, paths):
    values = sorted(set(paths))
    require(values and all(relative_path(p) for p in values), 'invalid empty or unsafe manifest roster')
    return {p: sha_file(root / p) for p in values}


def regular_paths(root, prefix, suffix=None, skip=()):
    result = []
    for current, dirs, files in os.walk(root / prefix, followlinks=False):
        dirs[:] = sorted(d for d in dirs if d not in skip and not (Path(current)/d).is_symlink())
        for name in files:
            p = Path(current)/name
            if not p.is_symlink() and p.is_file() and (suffix is None or p.suffix in suffix):
                result.append(p.relative_to(root).as_posix())
    return sorted(result)


def git(root, *args):
    return subprocess.check_output(['git','-C',str(root),*args], env=dict(os.environ,GIT_OPTIONAL_LOCKS='0'))


def verified_proof_path(supplied):
    path=Path(supplied)
    expected=os.environ.get('GRADUALIZER_DEPENDENCY_PROVENANCE_SHA256','')
    require(SHA.fullmatch(expected) and sha_file(path)==expected,'missing/mismatched approved dependency proof SHA')
    require(os.statvfs(path).f_flag & os.ST_RDONLY,'dependency proof must be on read-only evidence mount')
    return path.resolve()


def clean_revision(repo):
    rev, tree = git(repo,'rev-parse','HEAD','HEAD^{tree}').decode().splitlines()
    require(GIT_SHA.fullmatch(rev) and GIT_SHA.fullmatch(tree), 'invalid Git revision')
    env=dict(os.environ,GIT_OPTIONAL_LOCKS='0')
    if (subprocess.run(['git','-C',str(repo),'diff','--cached','--quiet','HEAD','--'],env=env).returncode == 0
        and subprocess.run(['git','-C',str(repo),'diff','--quiet','--'],env=env).returncode == 0):
        return rev,tree
    # Official immutable private build volumes retain a historical Git HEAD
    # but have the exact accepted candidate staged as a complete index tree.
    # Only a separately sealed cold proof can bind such a projection; never
    # treat a dirty ordinary checkout as accepted.
    proof=os.environ.get('GRADUALIZER_DEPENDENCY_PROVENANCE')
    require(proof,'tracked source changed during audit without sealed projection proof')
    data=read_json(verified_proof_path(proof))
    require(GIT_SHA.fullmatch(data['revision']) and GIT_SHA.fullmatch(data['tree']),'invalid projected candidate identity')
    require(subprocess.run(['git','-C',str(repo),'diff','--quiet','--'],env=env).returncode == 0,'projected working tree differs from exact index')
    indexed=git(repo,'write-tree').decode().strip()
    require(indexed==data['tree'],'private index tree differs from sealed candidate')
    # dependency_provenance subsequently validates the full source/cold receipt
    # chain and exact role archives against this independently bound identity.
    return data['revision'],indexed


def source_roster(repo):
    for prefix in ('src','include'):
        root=repo/prefix
        require(not root.is_symlink(),'linked analyzer source/include root')
        for current,dirs,files in os.walk(root,followlinks=False):
            require(not any((Path(current)/d).is_symlink() for d in dirs),'linked analyzer source/include directory')
            require(not any((Path(current)/f).suffix in ('.erl','.hrl') and (Path(current)/f).is_symlink() for f in files),'linked analyzer source/header')
    paths = [p for p in regular_paths(repo,'src',{'.erl'}) if p not in EXCLUDES and not p.endswith('_tests.erl')]
    require(paths and all(PATH.fullmatch(p) and relative_path(p) for p in paths), 'invalid source roster')
    require(len({Path(p).stem for p in paths}) == len(paths), 'duplicate module basename')
    # Reject untracked source being mixed into a clean HEAD audit.
    tracked = set(git(repo,'ls-files','-z','--','src','include').decode().split('\0'))
    headers=set(regular_paths(repo,'src',{'.hrl'}))|set(regular_paths(repo,'include',{'.hrl'}))
    require(set(paths)|headers <= tracked, 'untracked source/header in official roster')
    return paths


def spec_files(tool_root):
    expected={'priv/extra_specs/epp.specs.erl','priv/extra_specs/erl_anno.specs.erl','priv/extra_specs/timer.specs.erl'}
    directory=tool_root/'priv/extra_specs'
    require(not directory.is_symlink() and not directory.parent.is_symlink() and not tool_root.is_symlink(),'linked upstream extra spec directory')
    actual={p.relative_to(tool_root).as_posix() for p in directory.glob('*.specs.erl')}
    require(actual==expected,'unknown/missing upstream extra spec')
    return manifest(tool_root, sorted(expected))


def tool_source(tool_root):
    # Official CI clone/cache has Git history. The private exact archive lane
    # may instead provide the independently sealed pinned source manifest.
    if (tool_root/'.git').exists():
        require(git(tool_root,'rev-parse','HEAD').decode().strip()==PIN, 'Gradualizer source pin mismatch')
        require(subprocess.run(['git','-C',str(tool_root),'diff','--quiet','HEAD','--']).returncode == 0,
                'Gradualizer tracked source dirty')
        paths = [p for p in git(tool_root,'ls-files','-z').decode().split('\0') if p]
        return manifest(tool_root, paths)
    supplied = os.environ.get('GRADUALIZER_SOURCE_MANIFEST')
    require(supplied, 'Gradualizer archive requires exact pinned source manifest')
    expected = {}
    for line in Path(supplied).read_text().splitlines():
        h, sep, p = line.partition('  ')
        require(sep and SHA.fullmatch(h) and relative_path(p) and p not in expected, 'bad tool manifest')
        expected[p] = h
    require(expected and manifest(tool_root,expected)==expected, 'pinned tool manifest mismatch')
    return expected


def tool_context(repo, flags, built=False):
    root=repo/'tools/gradualizer';require(flags==TOOL_FLAGS,'unsupported pinned tool compile flags')
    require((root/'PINNED').read_text().strip()==PIN,'missing/wrong pinned tool')
    specs=spec_files(root);require(specs['priv/extra_specs/timer.specs.erl']==TIMER_SHA,'pinned timer spec mismatch')
    sources=tool_source(root);require(all(sources.get(k)==v for k,v in specs.items()),'extra specs not pinned source inputs')
    otp,erts,arch=subprocess.check_output(['erl','-noshell','-eval',
       'io:format("~s~n~s~n~s~n",[erlang:system_info(otp_release),erlang:system_info(version),erlang:system_info(system_architecture)]),halt().'],text=True).splitlines()
    profile={'pin':PIN,'tool_source_sha256':digest(encode(sources)),
      'extra_specs_sha256':digest(encode(specs)),'otp':otp,'erts':erts,'architecture':arch,'os':platform.system(),
      'cli':CLI_PROFILE,'tool_build_flags':TOOL_FLAGS}
    if not built:return profile
    executable=root/'bin/gradualizer';require(os.access(executable,os.X_OK),'missing built Gradualizer')
    expected={'ebin/'+Path(p).stem+'.beam' for p in sources if re.fullmatch(r'src/[^/]+[.]erl',p)}|{'ebin/gradualizer.app'}
    actual=set(regular_paths(root,'ebin',{'.beam','.app'}));require(actual==expected,'stale/missing Gradualizer build outputs')
    return dict(profile=profile,binary_sha256=sha_file(executable),tool_beams_sha256=digest(encode(manifest(root,actual))))


def checksum_rows(path):
    rows={}
    for line in path.read_text().splitlines():
        h,sep,name=line.partition('  ');name=name.removeprefix('./')
        require(sep and SHA.fullmatch(h) and relative_path(name) and name not in rows,'malformed/duplicate receipt manifest')
        rows[name]=h
    require(rows,'empty receipt manifest');return rows


def dependency_provenance(repo, context, app_beams, deps_beams):
    supplied=os.environ.get('GRADUALIZER_DEPENDENCY_PROVENANCE')
    if not supplied:return None  # explicit unregistered legacy profile; registered profiles require proof below
    proof=verified_proof_path(supplied);data=read_json(proof)
    keys={'schema','revision','tree','deps_pin_sha256','source_receipt','source_inputs','binding','source_deps','backend_archive','build_receipt','build_inputs','postbuild_deps','beams','roles'}
    require(set(data)==keys and data['schema']==1 and all(data[k]==context[k] for k in ('revision','tree','deps_pin_sha256')),'dependency proof does not bind current source/pins')
    def checked(entry):
        require(isinstance(entry,dict) and set(entry)=={'path','sha256'} and SHA.fullmatch(entry['sha256']),'bad dependency receipt reference')
        path=(proof.parent/entry['path']).resolve();require(sha_file(path)==entry['sha256'],'dependency receipt hash mismatch');return path
    source_receipt_path=checked(data['source_receipt']);build_receipt_path=checked(data['build_receipt'])
    source_receipt=checksum_rows(source_receipt_path);source_inputs=checksum_rows(checked(data['source_inputs']))
    def successful(path, rows, names):
        for name in names:
            marker=path.parent/name
            require(rows.get(name)==sha_file(marker) and marker.read_text().strip()=='0','failed source/cold terminal receipt')
    successful(source_receipt_path,source_receipt,('source.exit','source-watch.exit'))
    require(source_receipt.get('INPUTS-SHA256SUMS')==data['source_inputs']['sha256'] and source_receipt.get('source-deps.sha')==data['source_deps']['sha256'] and source_inputs.get('binding')==data['binding']['sha256'],'source receipt chain mismatch')
    require(checked(data['binding']).read_text().split()==[context['revision'],context['tree']],'source binding mismatch')
    archive_path=checked(data['backend_archive'])
    require(source_inputs.get('b-source.tar')==data['backend_archive']['sha256'],'Backend source archive receipt mismatch')
    with tarfile.open(archive_path) as backend_archive:
        require(backend_archive.pax_headers.get('comment')==context['revision'],'Backend archive revision mismatch')
    source=checksum_rows(checked(data['source_deps']));build_receipt=checksum_rows(build_receipt_path)
    successful(build_receipt_path,build_receipt,('build.exit','build-watch.exit'))
    build_inputs=checksum_rows(checked(data['build_inputs']))
    require(build_receipt.get('INPUTS-SHA256SUMS')==data['build_inputs']['sha256'] and build_inputs.get('source-deps.sha')==data['source_deps']['sha256'],'cold input source receipt mismatch')
    require(build_receipt.get('postbuild-deps.sha')==data['postbuild_deps']['sha256'] and build_receipt.get('cold-beams.sha')==data['beams']['sha256'],'cold build receipt chain mismatch')
    built=checksum_rows(checked(data['postbuild_deps']));beams=checksum_rows(checked(data['beams']))
    require(set(deps_beams)<=built.keys() and {p for p in app_beams if p.endswith('.beam')}<=beams.keys(),'cold dependency/BEAM roster incomplete')
    require(all(sha_file(repo/path)==h for path,h in built.items()) and all(sha_file(repo/path)==h for path,h in beams.items()),'current dependency/BEAM bytes differ from sealed cold build')
    pins=(repo/'include/deps.mk').read_text();roles=data['roles'];require(set(roles)=={'imboy_journal','erlang_migrate'},'required dependency role proof missing')
    for role,item in roles.items():
        require(set(item)=={'pin','archive','prefix','generated'} and GIT_SHA.fullmatch(item['pin']),'bad role proof')
        match=re.search(r'^dep_'+role+r'\s*=\s*git\s+\S+\s+([0-9a-f]{40})\s*$',pins,re.M)
        require(match and match[1]==item['pin'],'role pin differs from declared dependency')
        prefix=item['prefix'];require(prefix in ('',role+'/'),'invalid role archive prefix')
        generated=item['generated'];require(isinstance(generated,dict) and (not generated or role=='erlang_migrate' and set(generated)=={'src/erlang_migrate.app.src'}),'unapproved generated role adapter')
        for name,sha in generated.items():
            require(sha==source_inputs.get('erlang_migrate.app.src.generated')==build_inputs.get('erlang_migrate.app.src.generated') and built.get('deps/'+role+'/'+name)==sha,'generated adapter evidence mismatch')
        with tarfile.open(checked(item['archive'])) as archive:
            require(archive.pax_headers.get('comment')==item['pin'],'archive Git pin mismatch');seen=set()
            for member in archive:
                if member.isdir():continue
                require(member.isfile() and member.name.startswith(prefix),'unexpected role archive entry')
                name=member.name[len(prefix):];require(relative_path(name) and name not in seen,'unsafe/duplicate role source path');seen.add(name)
                digest_value=digest(archive.extractfile(member).read())
                path='deps/'+role+'/'+name
                require(source.get(path)==digest_value and built.get(path)==generated.get(name,digest_value),'role source/build not bound to declared archive/adapter')
            role_source={name[len('deps/'+role+'/'):] for name in source if name.startswith('deps/'+role+'/')}
            # Erlang.mk generates one exact Makefile per rebar-style role;
            # both bytes are frozen by the independent cold source receipt.
            require(seen and set(generated)<=seen and role_source==seen|{'Makefile'},'incomplete/excess role source inventory')
    return sha_file(proof)


def audit_context(repo, tool, pin, args):
    require(pin == PIN and tool == 'tools/gradualizer/bin/gradualizer', 'unsupported official tool path/pin')
    build=tool_context(repo,TOOL_FLAGS,built=True);root=repo/'tools/gradualizer'
    receipt=root/'.imboy-build-receipt.json'
    require(read_json(receipt)==build,'stale/unverified Gradualizer build receipt; run make gradualizer-setup')
    profile=build['profile']
    dep_dirs=sorted(p.relative_to(repo).as_posix() for p in (repo/'deps').glob('*/ebin') if p.is_dir())
    require(dep_dirs, 'missing built dependencies')
    expected=['-pa','ebin']+[x for p in dep_dirs for x in ('-pa',p)]+[
      '-I',str(repo/'include'),'--no_color','--fmt_location','brief',
      '--specs_override_dir',str(repo/'tools/gradualizer/priv/extra_specs')]
    require(args==expected, 'unsupported/changed Gradualizer CLI options')
    deps_source=regular_paths(repo,'deps',skip=('.git','ebin','_build','.erlang.mk'))
    deps_beams=[p for d in dep_dirs for p in regular_paths(repo,d,{'.beam','.app'})]
    app_beams=regular_paths(repo,'ebin',{'.beam','.app'})
    rev,tree=clean_revision(repo)
    context=dict(schema=1,profile=profile,revision=rev,tree=tree,tool_build_sha256=sha_file(receipt),
      cli_args=[a[len(str(repo))+1:] if a in (str(repo/'include'),str(repo/'tools/gradualizer/priv/extra_specs')) else a for a in args],tool_binary_sha256=build['binary_sha256'],
      deps_source_sha256=digest(encode(manifest(repo,deps_source))),
      deps_beams_sha256=digest(encode(manifest(repo,deps_beams))),
      app_beams_sha256=digest(encode(manifest(repo,app_beams))),deps_pin_sha256=sha_file(repo/'include/deps.mk'))
    context['dependency_provenance_sha256']=dependency_provenance(repo,context,app_beams,deps_beams)
    return context


def findings(log, source):
    output=[]; block=[]; kind=None
    def flush():
        nonlocal block
        if not block:
            require(kind is None,f'{source}: empty diagnostic block');return
        if kind=='include':
            require(len(block)>=2 and INCLUDE.fullmatch(block[0]) and INCLUDE.fullmatch(block[0])[1]==source
                    and block[1].startswith('['), f'{source}: malformed include warning')
        payload='\n'.join(block).strip('\n')
        output.append((kind,payload));block=[]
    for line in log.read_text(encoding='utf-8').split('\n'):
        if WARNING.fullmatch(line):
            flush();kind='include';continue
        match=DIAG.fullmatch(line)
        if match:
            require(match[1]==source,f'{source}: foreign diagnostic source');flush();kind='type';block=[line];continue
        if EXCEPTION.fullmatch(line):
            flush();kind='exception';block=[line];continue
        require(not line.startswith('escript: exception') and not re.match(r'^src/[^\s:]+[.]erl:',line),f'{source}: malformed diagnostic header')
        require(kind is not None or not line.strip(),f'{source}: unparsed log prefix')
        if kind is not None:
            require(not line.startswith(('=ERROR REPORT','=INFO REPORT','=NOTICE REPORT','=WARNING REPORT')),f'{source}: unexpected logger report')
            block.append(line)
    flush();return output


def source_verified_context(text, n, rest):
    # Tool stdout may print source UTF-8 bytes as Latin-1 code points.
    # Decode only source context, never the diagnostic's expected/actual type
    # or caret. A reversible transform must match the exact source at its line.
    # The first diagnostic line was already partitioned by anchor().
    # A leading LF is the context boundary for a one-line diagnostic; do
    # not mistake a later blank source display line for that boundary.
    if rest.startswith('\n'):
        diagnostic, sep, context = '', '\n', rest[1:]
    else:
        diagnostic, sep, context = rest.partition('\n\n')
        if not sep:
            return rest
    if not context:
        return rest
    rows=context.split('\n')
    if not rows or not re.fullmatch(r'[ \t]*\^+\s*',rows[-1]):
        return rest
    code_indices=[i for i,row in enumerate(rows) if not re.fullmatch(r'[ \t]*\^+\s*',row)]
    body=[rows[i] for i in code_indices]
    if not body or not (0 <= n < len(text.split('\n'))):
        return rest
    source=text.split('\n')
    # The pinned formatter can display fewer preceding lines near file start,
    # and may display following lines. Require an exact contiguous source
    # slice covering the reported line, preserving indentation and contents.
    def exact(values):
        # Formatter may insert blank display separators. They remain in the
        # fingerprint; only for source authentication compare all nonblank
        # bytes with one contiguous source slice (allow blank lines in either).
        wanted=[v for v in values if v.strip()]
        if not wanted:
            return False
        matches=0
        for i in range(max(0,n-len(values)*2),n+1):
            if source[i]!=wanted[0]:
                continue
            got=[];j=i
            while j<len(source) and len(got)<len(wanted):
                if source[j].strip():
                    got.append(source[j])
                j+=1
            if got==wanted and i<=n<j:
                matches+=1
        return matches==1
    if exact(body):
        return rest
    try:
        recovered=[line.encode('latin1').decode('utf8') for line in body]
    except UnicodeError:
        return rest
    if (recovered==body or not exact(recovered)
        or [line.encode('utf8').decode('latin1') for line in recovered]!=body):
        return rest
    for i,row in zip(code_indices,recovered):
        rows[i]=row
    return diagnostic+sep+'\n'.join(rows)


def clause_span(lines, lo, hi):
    # HEAD boundaries include trailing inter-function documentation and the
    # following function's -spec. Trim only an exact suffix after a completed
    # Erlang form and before a subsequent top-level -spec or next HEAD.
    # Never truncate at a comment or period inside a function body.
    end=hi
    next_specs=[i for i in range(lo+1,hi) if lines[i].startswith('-spec ')]
    if len(next_specs)==1:
        start=next_specs[0]
        suffix=''.join(lines[start:hi]).strip()
        if '->' in suffix and suffix.endswith('.'):
            end=start
    while end>lo+1 and (not lines[end-1].strip() or lines[end-1].startswith('%')):
        end-=1
    if end<hi and lines[end-1].rstrip().endswith('.'):
        return end
    return hi


# Only the exact known pinned pick_value exception prints an Erlang literal
# env whose maps have unordered display. Parse the complete arguments, reject
# duplicate map keys before term normalization, and keep all values/stack.
PICK_VALUE_PREFIX = ('escript: exception error: no function clause matching \n'
                     '                 gradualizer_lib:pick_value(')
PICK_VALUE_SUFFIX = ') (src/gradualizer_lib.erl:168)'
PICK_VALUE_LITERAL = r"""
{ok,B}=file:read_file(os:getenv("GRADUALIZER_LITERAL_FILE")),
{ok,Tokens,_}=erl_scan:string(unicode:characters_to_list(B)),
{ok,[Expr]}=erl_parse:parse_exprs(Tokens),
Unique=fun Walk({map,_,Fields}) ->
    true=lists:all(fun({map_field_assoc,_,K,V})->Walk(K) andalso Walk(V);(_)->false end,Fields),
    Ks=[erl_parse:normalise(K)||{map_field_assoc,_,K,_}<-Fields],
    length(Ks)=:=map_size(maps:from_list([{K,true}||K<-Ks]));
  Walk(T) when is_tuple(T) -> lists:all(Walk,tuple_to_list(T));
  Walk(L) when is_list(L) -> lists:all(Walk,L);
  Walk(_) -> true
end,
true=Unique(Expr),
{ok,Term}=erl_parse:parse_term(Tokens),
{{type,0,none,[]},Env}=Term,
true=is_tuple(Env), true=(tuple_size(Env)=:=12), env=element(1,Env),
true=is_map(element(2,Env)),
io:put_chars(base64:encode(term_to_binary(Term,[deterministic,{minor_version,2}]))),
halt().
"""


def exception_fingerprint(payload):
    raw=digest(payload.encode())
    if not payload.startswith(PICK_VALUE_PREFIX):return raw
    args,sep,stack=payload[len(PICK_VALUE_PREFIX):].partition(PICK_VALUE_SUFFIX)
    require(sep and stack.startswith('\n  in function  gradualizer_lib:') and PICK_VALUE_SUFFIX not in stack,
            'malformed pinned pick_value exception')
    # Parse only a literal, never evaluate diagnostic text. Preserve source
    # hash in anchor(), exact raw hash in reviewed_rows and complete stack here.
    with tempfile.NamedTemporaryFile() as f:
        f.write(('{'+args+'}.\n').encode());f.flush()
        env=dict(os.environ,GRADUALIZER_LITERAL_FILE=f.name,ERL_CRASH_DUMP="/dev/null")
        result=subprocess.run(['erl','+S','1:1','+SDcpu','1','+SDio','1','-noshell','-eval',PICK_VALUE_LITERAL],
                              env=env,capture_output=True,timeout=10)
    require(result.returncode==0 and re.fullmatch(rb'[A-Za-z0-9+/]+={0,2}',result.stdout),
            'unparseable/ambiguous pinned pick_value literal')
    return digest(encode(['pinned_pick_value_literal_v1',PICK_VALUE_PREFIX,
                          result.stdout.decode('ascii'),PICK_VALUE_SUFFIX,stack]))


# Canonical-only reviewed secondary anchors, exact three source expressions.
# Proof SHA256 5948457e4682a975bbb32e4100923b0b98d758d24af5254d8edbeaeb01101666.
# No general same-diagnostic fallback: the full raw diagnostic and all three
# physical source lines ending on the exact absolute line/column must match.
REVIEWED_ABSOLUTE_EXPRESSIONS = {
    ('src/adm/adm_finance_handler.erl',391,34):
        ('f172514d49053649bd2a08f4f93614a3af05467a325ecd03b7643bdb3369a726','4b284f845a7966d3323ef9241e4d79f45e593d3e28f1ae2c5e8c6f4170046db0'),
    ('src/ds/message_ds.erl',710,13):
        ('4c7b1addbc3b685d1d3533c43aef5c41b3b0eccb3c4a2970d9222b7adc2615f8','bad0800d01858f8068cdcc69c2b0c9b0e72d08034f33c887d9556662a1128e2b'),
    ('src/logic/enterprise_group_logic.erl',614,52):
        ('522bea0b72e111c5bd4a49f8f817f4bdab9e452493f09cfa6b6f8bc806b287a1','eb81256bba37d64f525e0976df3144f1bd3dd4f92bd9d1abc2b3452408cb22b4'),
}


def anchor(source, text, kind, payload):
    raw=digest(payload.encode())
    if kind!='type':return kind,source,'absolute',digest((text if kind=='exception' else source).encode()),exception_fingerprint(payload) if kind=='exception' else raw
    first,sep,rest=payload.partition('\n');m=DIAG.fullmatch(first);n=int(m[2])-1
    physical=text.split('\n')
    reviewed=REVIEWED_ABSOLUTE_EXPRESSIONS.get((source,n+1,int(m[3]))) if m[3] else None
    if reviewed and 2<=n<len(physical):
        diagnostic_sha,context_sha=reviewed
        if raw==diagnostic_sha and digest('\n'.join(physical[n-2:n+1]).encode())==context_sha:
            return kind,source,'reviewed_absolute_expression',context_sha,raw
    rest=source_verified_context(text,n,rest)
    lines=text.splitlines(keepends=True);starts=[i for i,line in enumerate(lines) if HEAD.match(line)]
    if 0<=n<len(lines):
        candidates=[i for i in starts if i<=n]
        if candidates:
            lo=candidates[-1];hi=clause_span(lines,lo,next((i for i in starts if i>lo),len(lines)))
            span=''.join(lines[lo:hi]); occurrences=sum(''.join(lines[i:clause_span(lines,i,(starts[j+1] if j+1<len(starts) else len(lines)))])==span for j,i in enumerate(starts))
            if n<hi and occurrences==1:
                normalized=first[:m.start(2)]+str(n-lo+1)+first[m.end(2):]+sep+rest
                return kind,source,'clause',digest(span.encode()),digest(normalized.encode())
    # Module-level/ambiguous diagnostics cannot inherit a shifted anchor. Exact
    # payload/path/absolute position still match, including all diagnostic text.
    return kind,source,'absolute',digest(text.encode()),digest((first+sep+rest).encode())


def summary(text):
    lines=text.splitlines(); stats=[SUMMARY.fullmatch(l) for l in lines if SUMMARY.fullmatch(l)]
    require(len(stats)==1,'missing/duplicate terminal Gradualizer summary')
    rows=[FAIL.fullmatch(l) for l in lines if l.startswith('❌')];require(all(rows),'malformed failure rows')
    failed=[r[1] for r in rows];count,fail,budget=map(int,stats[0].groups())
    require(fail==len(set(failed))==len(failed),'failure count mismatch')
    return count,fail,budget,failed


def validate_profile(profile):
    require(isinstance(profile,dict) and set(profile)==PROFILE_KEYS and profile['pin']==PIN,'bad tool profile schema')
    require(all(isinstance(profile[k],str) and SHA.fullmatch(profile[k]) for k in ('tool_source_sha256','extra_specs_sha256')),'bad profile digest')
    require(all(isinstance(profile[k],str) and profile[k] for k in ('otp','erts','architecture','os')) and profile['cli']==CLI_PROFILE and profile['tool_build_flags']==TOOL_FLAGS,'unsupported tool profile')


def snapshot(repo, directory, outer_log=None):
    meta=read_json(directory/'run.json');require(set(meta)==RUN_KEYS and meta['schema']==1,'bad run metadata schema')
    validate_profile(meta['profile'])
    require(all(type(meta[k]) is int and meta[k]>=0 for k in ('budget','failed','modules')) and meta['modules']>0,'bad run counts')
    require(isinstance(meta['cli_args'],list) and all(isinstance(a,str) for a in meta['cli_args']),'bad actual CLI arguments')
    actual_args=[str(repo/a) if a in ('include','tools/gradualizer/priv/extra_specs') else a for a in meta['cli_args']]
    observed=audit_context(repo,'tools/gradualizer/bin/gradualizer',PIN,actual_args)
    require(all(meta.get(k)==v for k,v in observed.items()),'current tool/source/dependency/BEAM metadata mismatch')
    for k in RUN_KEYS:
        if k.endswith('_sha256') and not (k=='dependency_provenance_sha256' and meta[k] is None):require(isinstance(meta[k],str) and SHA.fullmatch(meta[k]),'bad run digest '+k)
    paths=(directory/'roster.txt').read_text().splitlines();require(paths==source_roster(repo),'wrong current source roster')
    require(digest(encode(manifest(repo,paths)))==meta['source_sha256'],'source fingerprint mismatch')
    rev,tree=clean_revision(repo);require((rev,tree)==(meta['revision'],meta['tree']),'current revision/tree mismatch')
    for file,field in [('roster.txt','roster_sha256'),('status.tsv','status_sha256'),('summary.txt','summary_sha256')]:
        require(sha_file(directory/file)==meta[field],f'{file} digest mismatch')
    logs=directory/'logs';expected={Path(p).stem+'.log' for p in paths}
    require({p.name for p in logs.iterdir()}==expected,'incomplete/excess logs')
    require(digest(encode(manifest(logs,sorted(expected))))==meta['logs_sha256'],'raw log digest mismatch')
    rows=(directory/'status.tsv').read_text().splitlines();require(len(rows)==len(paths),'status length mismatch')
    statuses={}
    for row in rows:
        fields=row.split('\t');require(len(fields)==2 and fields[0] in paths and fields[0] not in statuses and re.fullmatch(r'-?[0-9]+',fields[1]),'invalid module status')
        statuses[fields[0]]=int(fields[1]);require(0<=statuses[fields[0]]<=255,'interrupted/invalid module exit')
    sm=summary((directory/'summary.txt').read_text());require(sm[:3]==(len(paths),meta['failed'],meta['budget']) and meta['modules']==len(paths),'summary metadata mismatch')
    require(set(sm[3])=={p for p,r in statuses.items() if r!=0},'summary/status mismatch')
    if outer_log is not None:require(summary(outer_log.read_text())==sm,'outer log not same audit attempt')
    counts=Counter();raws={}
    for p in paths:
        records=findings(logs/(Path(p).stem+'.log'),p)
        require(any(k in ('type','exception') for k,_ in records)==(statuses[p]!=0),f'{p}: incomplete/unknown analyzer status')
        text=(repo/p).read_text()
        for kind,payload in records:
            k=anchor(p,text,kind,payload);counts[k]+=1;raws.setdefault(k,set()).add(digest(payload.encode()))
    return meta,counts,raws


def reviewed_rows(entry):
    require(isinstance(entry['findings'],list),'bad finding list')
    counts=Counter()
    for row in entry['findings']:
        require(isinstance(row,dict) and set(row)==ROW_KEYS,'bad finding row schema')
        kind,p,mode=row['kind'],row['path'],row['anchor'];n=row['count'];key=kind,p,mode,row['anchor_sha256'],row['diagnostic_sha256']
        require(kind in ('type','include','exception') and PATH.fullmatch(p) and relative_path(p) and mode in ('absolute','clause','reviewed_absolute_expression') and (kind=='type' or mode=='absolute'),'bad finding identity')
        require(all(isinstance(row[x],str) and SHA.fullmatch(row[x]) for x in ('anchor_sha256','diagnostic_sha256')) and isinstance(row['raw_sha256'],list) and row['raw_sha256'] and all(isinstance(h,str) and SHA.fullmatch(h) for h in row['raw_sha256']) and len(set(row['raw_sha256']))==len(row['raw_sha256']),'bad finding digest')
        require(type(n) is int and n>0 and key not in counts,'duplicate/nonpositive finding count')
        require(row['disposition']==({'type':'reviewed_inherited_type','include':'reviewed_include_warning','exception':'reviewed_tool_not_analyzed'}[kind]),'unreviewed finding')
        counts[key]=n
    return counts


def baseline(path,profile):
    data=read_json(path);require(set(data)=={'schema','profiles','unregistered_policy'} and data['schema']==1 and data['unregistered_policy'] in ('block','legacy_linux_x86_64_otp28_until_reviewed') and isinstance(data['profiles'],list),'bad baseline schema')
    matches=[];seen=set()
    for entry in data['profiles']:
        require(isinstance(entry,dict) and set(entry)==BASE_KEYS,'bad baseline profile schema')
        validate_profile(entry['profile'])
        profile_hash=digest(encode(entry['profile']));require(profile_hash not in seen,'duplicate baseline profile');seen.add(profile_hash)
        require(GIT_SHA.fullmatch(entry['canonical_revision']) and GIT_SHA.fullmatch(entry['canonical_tree']) and SHA.fullmatch(entry['receipt_sha256']) and SHA.fullmatch(entry['run_sha256']),'invalid canonical provenance')
        require(entry['exception_policy'] in ('block','reviewed_known_not_analyzed'),'invalid exception policy')
        counts=reviewed_rows(entry)
        if entry['profile']==profile:matches.append((entry,counts))
    if len(matches)==1:return matches[0]
    # Explicit legacy policy applies only to a still-unregistered Linux x64 OTP28
    # profile with identical pinned source/CLI/flags. Never on known platform drift.
    def platform_family(p):
        architecture=p['architecture']
        family='x86_64-linux' if re.fullmatch(r'x86_64-.*linux-gnu',architecture) else architecture
        return family,p['os'],p['otp']
    same_platform=lambda p: platform_family(p)==platform_family(profile)
    identical_tool=lambda p: all(p[k]==profile[k] for k in ('pin','tool_source_sha256','extra_specs_sha256','cli','tool_build_flags'))
    if (data['unregistered_policy']=='legacy_linux_x86_64_otp28_until_reviewed'
        and profile['os']=='Linux' and profile['otp']=='28'
        and re.fullmatch(r'x86_64-.*linux-gnu',profile['architecture'])
        and not any(same_platform(e['profile']) for e in data['profiles'])
        and any(identical_tool(e['profile']) for e in data['profiles'])):return None
    raise ValueError('missing/mismatched reviewed canonical tool profile')


def audit(args):
    repo=args.repo.resolve();require(set(args.exclude)==EXCLUDES,'changed audit exclusions')
    require(args.budget>=0,'invalid budget');opts=shlex.split(args.opts)
    context=audit_context(repo,args.tool,args.pin,opts);paths=source_roster(repo);source=manifest(repo,paths)
    # Each nightly attempt writes to its own never-overwritten snapshot. Local
    # manual audit retains generated legacy logs/metrics for existing tooling.
    root=repo/'.gradualizer';root.mkdir(exist_ok=True);require(root.is_dir() and not root.is_symlink(),'invalid generated audit root')
    requested=os.environ.get('GRADUALIZER_AUDIT_DIR')
    directory=Path(requested).absolute() if requested else Path(tempfile.mkdtemp(prefix='run-',dir=root))
    if requested:
        require(directory.resolve().is_relative_to(repo), 'audit snapshot must stay inside checkout')
        directory.mkdir(mode=0o700,parents=False,exist_ok=False)
    logs=directory/'logs';logs.mkdir();status=[];output=[]
    for p in paths:
        with (logs/(Path(p).stem+'.log')).open('wb') as f:
            result=subprocess.run([str(repo/args.tool),*opts,p],cwd=repo,stdout=f,stderr=subprocess.STDOUT)
        status.append(f'{p}\t{result.returncode}\n')
        if result.returncode:line=f'❌ {p}';output.append(line);print(line,flush=True)
    failed=len(output);line=f'== gradualize-audit: modules={len(paths)} failing={failed} budget={args.budget}';output.append(line);print(line,flush=True)
    require(source==manifest(repo,paths) and context==audit_context(repo,args.tool,args.pin,opts),'source/build/tool changed during audit')
    (directory/'roster.txt').write_text('\n'.join(paths)+'\n');(directory/'status.tsv').write_text(''.join(status));(directory/'summary.txt').write_text('\n'.join(output)+'\n')
    context.update(source_sha256=digest(encode(source)),roster_sha256=sha_file(directory/'roster.txt'),status_sha256=sha_file(directory/'status.tsv'),summary_sha256=sha_file(directory/'summary.txt'),logs_sha256=digest(encode(manifest(logs,[p.name for p in logs.iterdir()]))),budget=args.budget,failed=failed,modules=len(paths))
    (directory/'run.json').write_bytes(encode(context)+b'\n')
    legacy=root/'logs';legacy.mkdir(exist_ok=True);require(legacy.is_dir() and not legacy.is_symlink(),'invalid generated log directory')
    for old in legacy.glob('*.log'):old.unlink()
    for file in logs.iterdir():shutil.copy2(file,legacy/file.name)
    (root/'metrics.txt').write_text(f'gradualizer_failing {failed}\n')
    return int(failed>args.budget)


def approved_tool_warnings(path,repo,profile,raw_new,statuses):
    """Separate exact reviewed rc0 secondary-import warnings; never type debt."""
    accepted=Counter()
    if path is None or not path.exists():return accepted
    data=read_json(path)
    require(set(data)=={'schema','profiles'} and data['schema']==1 and isinstance(data['profiles'],list),'bad tool warning approval schema')
    seen_profiles=set()
    for entry in data['profiles']:
        require(set(entry)=={'profile','receipt_sha256','approvals'} and isinstance(entry['approvals'],list),'bad tool warning profile')
        validate_profile(entry['profile']);ph=digest(encode(entry['profile']))
        require(ph not in seen_profiles and SHA.fullmatch(entry['receipt_sha256']),'duplicate/invalid tool warning profile')
        seen_profiles.add(ph);seen=set()
        for row in entry['approvals']:
            require(set(row)=={'path','source_sha256','diagnostic_sha256','raw_log_sha256','count','headers'},'bad tool warning approval')
            p=row['path'];h=row['diagnostic_sha256']
            require(PATH.fullmatch(p) and relative_path(p) and all(SHA.fullmatch(row[k]) for k in ('source_sha256','diagnostic_sha256','raw_log_sha256')) and type(row['count']) is int and row['count']>0,'bad warning identity')
            key=('include',p,'absolute',digest(p.encode()),h)
            require(key not in seen and isinstance(row['headers'],list) and row['headers'],'duplicate/missing warning approval fields')
            seen.add(key);names=set()
            for header in row['headers']:
                require(set(header)=={'path','sha256','source_line'} and re.fullmatch(r'include/[^/]+[.]hrl',header['path']) and SHA.fullmatch(header['sha256']) and type(header['source_line']) is int and header['source_line']>0,'bad warning header binding')
                require(header['path'] not in names,'duplicate warning header');names.add(header['path'])
            if entry['profile']!=profile or not raw_new[key]:continue
            # Changed source/header/status does not inherit this approval.
            if statuses.get(p)!=0 or sha_file(repo/p)!=row['source_sha256']:continue
            lines=(repo/p).read_text().split('\n')
            verified=all(sha_file(repo/header['path'])==header['sha256']
                         and header['source_line']<=len(lines)
                         and lines[header['source_line']-1].strip()=='-include("'+Path(header['path']).name+'").'
                         for header in row['headers'])
            if verified:accepted[key]=min(raw_new[key],row['count'])
    return accepted


def classify(args):
    repo=args.repo.resolve();meta,current,_=snapshot(repo,args.audit_dir,args.log)
    selected=baseline(args.baseline,meta['profile'])
    exceptions=sum(n for k,n in current.items() if k[0]=='exception')
    includes=sum(n for k,n in current.items() if k[0]=='include')
    # Never permit a flaky flag to waive a finding. A raw budget failure is a
    # failure regardless of known rows. Exact reviewed canonical exceptions can
    # be nonblocking only under explicit baseline policy, still NOT_ANALYZED.
    require((args.gate_rc!=0)==(meta['failed']>meta['budget']),'raw budget exit mismatch')
    if selected is None:
        print(f'QA_GRADUALIZER FINDING_PROFILE_NOT_RUN=1 TOOL_NOT_ANALYZED={exceptions} INCLUDE_WARNINGS={includes}')
        return 1 if args.gate_rc else 4
    require(meta['dependency_provenance_sha256'] is not None,'registered profile requires sealed dependency provenance')
    entry,known=selected;raw_new=current-known;fixed=known-current
    statuses={p:int(rc) for p,rc in (args.audit_dir/'status.tsv').read_text().splitlines() and
              (line.split('	') for line in (args.audit_dir/'status.tsv').read_text().splitlines())}
    warning_path=getattr(args,'warning_approvals',None) or repo/'.qa/gradualizer-tool-warnings.json'
    tool_warnings=approved_tool_warnings(warning_path,repo,meta['profile'],raw_new,statuses)
    new=raw_new-tool_warnings
    blocked=bool(new) or bool(args.gate_rc) or (exceptions>0 and entry['exception_policy']!='reviewed_known_not_analyzed')
    verdict='NEW_FAILURE' if new else 'TOOL_EXCEPTION' if exceptions and entry['exception_policy']!='reviewed_known_not_analyzed' else 'BUDGET_FAILURE' if args.gate_rc else 'KNOWN_TOOL_DEBT' if exceptions else 'TOOL_WARNING_NOT_CLEAN' if tool_warnings else 'RATCHET' if fixed else 'PASS'
    machine=f'QA_CLASSIFY gate=gradualizer NEW={sum(new.values())} KNOWN={sum((current&known).values())} FIXED={sum(fixed.values())} FLAKY=0 INFRA=0 VERDICT={verdict}'
    emit(machine,args.gh_output)
    print(f'QA_GRADUALIZER TOOL_NOT_ANALYZED={exceptions} INCLUDE_WARNINGS={includes} TOOL_WARNING_NOT_CLEAN={sum(tool_warnings.values())} REVIEWED_PROFILE={digest(encode(meta["profile"]))}')
    if new:
        print('-- NEW (kind / path / diagnostic fingerprint / count):')
        for (kind,p,_,_,h),n in sorted(new.items()):print(f'   {kind} {p} {h} +{n}')
    for (_,p,_,_,h),n in sorted(tool_warnings.items()):print(f'-- TOOL_WARNING_NOT_CLEAN {p} {h} +{n}')
    if fixed:print(f'-- FIXED: {sum(fixed.values())} prior findings disappeared; review only, no automatic enrollment')
    return int(blocked)


def emit(line,gh):
    print(line)
    if gh:
        with gh.open('a') as f:f.write(line+'\n')


def main():
    ap=argparse.ArgumentParser();sub=ap.add_subparsers(dest='command',required=True)
    a=sub.add_parser('audit');a.add_argument('--repo',type=Path,required=True);a.add_argument('--tool',required=True);a.add_argument('--pin',required=True);a.add_argument('--opts',required=True);a.add_argument('--budget',type=int,required=True);a.add_argument('--exclude',nargs='+',required=True)
    c=sub.add_parser('classify');c.add_argument('--repo',type=Path,required=True);c.add_argument('--audit-dir',type=Path,required=True);c.add_argument('--log',type=Path,required=True);c.add_argument('--baseline',type=Path,required=True);c.add_argument('--gate-rc',type=int,default=0);c.add_argument('--gh-output',type=Path);c.add_argument('--warning-approvals',type=Path)
    for command in ('verify-tool-inputs','record-tool-build'):
        t=sub.add_parser(command);t.add_argument('--repo',type=Path,required=True);t.add_argument('--flags',required=True)
    args=ap.parse_args()
    try:
        if args.command=='audit':return audit(args)
        if args.command=='classify':return classify(args)
        built=args.command=='record-tool-build';repo=args.repo.resolve()
        result=tool_context(repo,shlex.split(args.flags),built)
        if built:
            target=repo/'tools/gradualizer/.imboy-build-receipt.json'
            require(not target.is_symlink(),'invalid tool build receipt path')
            target.write_bytes(encode(result)+b'\n')
        return 0
    except (ValueError,OSError,KeyError,TypeError,UnicodeError,subprocess.SubprocessError) as exc:
        if args.command=='classify':emit('QA_CLASSIFY gate=gradualizer NEW=0 KNOWN=0 FIXED=0 FLAKY=0 INFRA=0 VERDICT=PARSE_ERROR',args.gh_output)
        print(f'ERROR: Gradualizer audit/classification refused: {exc}',file=sys.stderr);return 3


if __name__=='__main__':sys.exit(main())
