#!/usr/bin/env bash
# Build isolated A5 test inputs only. No running database or release is touched.
# 仅构建隔离演练输入，不启动服务或修改已有数据库。
set -euo pipefail
umask 077
cd "$(dirname "$0")/../../.."
[[ $# == 3 && $1 == /* && $2 == /* && $3 == /* ]] || {
    echo 'Usage: prepare_prefix_a5.sh JOURNAL_REPO COMPILED_DEPS NEW_DIRECTORY' >&2
    exit 2
}
backend=3f4768caf660da50d886eed78813fe02e56b996d
journal=d42b0928c64e9d2f778400c574891b42493c0c12
out=$3
git show "$backend:include/deps.mk" | grep "^dep_imboy_journal = .* $journal$" >/dev/null
git -C "$1" cat-file -e "$journal^{commit}"
for dep in ra aten gen_batch_server seshat; do
    test -s "$2/$dep/ebin/$dep.app"
done
mkdir "$out"
mkdir "$out"/{wt,journal-lib,bin,logs,evidence}
git archive "$backend" | tar -xf - -C "$out/wt"
mkdir -p "$out/wt/deps/imboy_journal"
git -C "$1" archive "$journal" | tar -xf - -C "$out/wt/deps/imboy_journal"
rsync -a --safe-links --exclude=.git --exclude=/imboy_journal/ "$2/" "$out/wt/deps/"
cd "$out/wt"
j=deps/imboy_journal
mkdir "$j/ebin"
ERL_LIBS="$PWD/deps" erlc +debug_info -o "$j/ebin" "$j"/src/*.erl
cp "$j/src/imboy_journal.app.src" "$j/ebin/imboy_journal.app"
for dep in imboy_journal ra aten gen_batch_server seshat; do
    mkdir "../journal-lib/$dep"
    cp -R "deps/$dep/ebin" "../journal-lib/$dep/"
done
ERL_FLAGS='+S 4' gmake -j3 SKIP_DEPS=1 compile
test -s ebin/imboy.app
test -s ebin/msg_journal_route_dispatch.beam
test -s ../journal-lib/imboy_journal/ebin/imboy_journal_wal_machine.beam
