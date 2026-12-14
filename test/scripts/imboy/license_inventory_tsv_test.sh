#!/usr/bin/env bash
# NEW-11 回归：license_inventory.sh --tsv 的机器可读输出契约。
#
# 只验三件事（--tsv 是给 check_license_policy.py 消费的数据面，破坏列结构
# 或 scope 判定就是静默假绿）：
#   1. 列契约：表头 + 每行 6 列，scope/license/evidence 枚举合法；
#   2. scope 判定：DEPS/BUILD_DEPS/TEST_DEPS/DOC_DEPS/未声明(transitive)
#      与沙箱 Makefile 声明一一对应（真仓 deps/ 在 CI 不存在，不能依赖它）；
#   3. 既有模式不被破坏：--selftest 仍 10/10，report 仍是 Markdown 表头，
#      --check 对强 copyleft 沙箱仍退出 1。
set -uo pipefail
ROOT="$(cd "$(dirname "$0")/../../.." && pwd)"
SCRIPT="$ROOT/scripts/release/compliance/license_inventory.sh"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

fail() { echo "FAIL: $*" >&2; exit 1; }

# ---- 沙箱仓：_find_repo_root 认 Makefile+src+scripts ----
mkdir -p "$TMP/repo/src" "$TMP/repo/scripts/release/compliance" "$TMP/repo/deps"
cp "$SCRIPT" "$TMP/repo/scripts/release/compliance/license_inventory.sh"
cat > "$TMP/repo/Makefile" <<'MAKE'
DEPS = alpha beta
DEPS += gamma  # trailing comment must not break scope detection
BUILD_DEPS = buildtool
TEST_DEPS += testtool
DOC_DEPS = doctool
MAKE

mk_dep() { # name license-file license-body|NONE
  mkdir -p "$TMP/repo/deps/$1/src"
  [ "$2" != "NONE" ] && printf '%s\n' "$3" > "$TMP/repo/deps/$1/$2"
  printf '{application, %s, [{vsn, "1.0.0"}, {licenses, []}]}.\n' "$1" \
    > "$TMP/repo/deps/$1/src/$1.app.src"
}
mk_dep alpha LICENSE 'MIT License

Copyright (c) 2026'
mk_dep beta LICENSE 'Copyright 2026'          # LICENSE 实存但正文不识别 -> UNKNOWN 仍记 license_body
mk_dep gamma LICENSE 'Apache License
Version 2.0'
mk_dep buildtool LICENSE 'GNU GENERAL PUBLIC LICENSE
Version 3'
mk_dep testtool LICENSE 'GNU AFFERO GENERAL PUBLIC LICENSE
Version 3'
mk_dep doctool COPYING 'Permission is hereby granted, free of charge'
mk_dep straysrv LICENSE 'ISC License

Permission to use, copy, modify, and/or dist'  # 未在 Makefile 声明 -> transitive
mk_dep nolicense NONE ''                       # 无 LICENSE 文件 + licenses 为空 -> UNKNOWN/none/note
# 双许可布局（LICENSE-APACHE + LICENSE-MIT）：两份正文都能判别才拼成
# "Apache-2.0 OR MIT"；任一份判不出来就整体按未知处理，不凭文件名放行。
mk_dep dualok NONE ''
printf 'Apache License\nVersion 2.0\n' > "$TMP/repo/deps/dualok/LICENSE-APACHE"
printf 'MIT License\n\nCopyright (c) 2026\n' > "$TMP/repo/deps/dualok/LICENSE-MIT"
mk_dep dualbad NONE ''
printf 'Proprietary text that matches no known license\n' \
  > "$TMP/repo/deps/dualbad/LICENSE-APACHE"
printf 'MIT License\n\nCopyright (c) 2026\n' > "$TMP/repo/deps/dualbad/LICENSE-MIT"

# ---- 1) 列契约 ----
TSV="$(cd "$TMP/repo" && bash scripts/release/compliance/license_inventory.sh --tsv)" \
  || fail "--tsv exited non-zero"
# 单个 awk 校验头一行 + 每行列数 + scope/evidence 枚举（不用 grep -vc：
# 计数为 0 时它退出 1，在 pipefail 下会把断言误判成失败）。
printf '%s\n' "$TSV" | awk -F'\t' '
  NR == 1 && $0 != "# name\tversion\tscope\tlicense\tevidence\tnote" {
    print "FAIL unexpected TSV header: " $0; bad = 1 }
  /^#/ { next }
  NF != 6 { printf "FAIL row without 6 tab-separated fields: %s\n", $0; bad = 1 }
  $3 !~ /^(runtime|build|test|doc|transitive)$/ {
    printf "FAIL illegal scope: %s\n", $0; bad = 1 }
  $5 !~ /^(license_body|app_metadata|none)$/ {
    printf "FAIL illegal evidence: %s\n", $0; bad = 1 }
  END { exit bad }' || fail "TSV column contract broken"

# ---- 2) scope/license/evidence 判定 ----
row_of() { printf '%s\n' "$TSV" | grep -v '^#' | awk -F'\t' -v n="$1" '$1==n'; }
check_row() { # name expected-scope expected-license expected-evidence
  local row; row="$(row_of "$1")"
  [ -n "$row" ] || fail "no row for dependency $1"
  printf '%s\n' "$row" | awk -F'\t' -v n="$1" -v s="$2" -v l="$3" -v e="$4" '
    $2!="1.0.0" || $3!=s || $4!=l || $5!=e {
      printf "FAIL %s: got scope=%s license=%s evidence=%s want %s/%s/%s\n",
             n, $3, $4, $5, s, l, e; bad=1 }
    END { exit bad }' || fail "row mismatch for $1"
}
check_row alpha     runtime    MIT         license_body
check_row beta      runtime    UNKNOWN     license_body
check_row gamma     runtime    Apache-2.0  license_body
check_row buildtool build      GPL         license_body
check_row testtool  test       AGPL-3.0    license_body
check_row doctool   doc        MIT         license_body
check_row straysrv  transitive ISC         license_body
check_row nolicense transitive UNKNOWN     none
check_row dualok    transitive "Apache-2.0 OR MIT" license_body
check_row dualbad   transitive UNKNOWN     none
row_of nolicense | grep -q "既无 LICENSE 正文也无元数据声明" \
  || fail "no-license-file row lost its note column"

# ---- 3) 既有模式不回归 ----
( cd "$TMP/repo" && bash scripts/release/compliance/license_inventory.sh --selftest ) \
  | grep -q "自检 10/10" || fail "--selftest broke"
REPORT="$( ( cd "$TMP/repo" && bash scripts/release/compliance/license_inventory.sh ) )" \
  || fail "report mode exited non-zero"
printf '%s\n' "$REPORT" | head -1 | grep -q "^## Erlang 后端运行时依赖" \
  || fail "report mode is no longer Markdown"
printf '%s\n' "$REPORT" | grep -q '^| 依赖 | 版本 | 许可证 | 备注 |$' \
  || fail "report mode lost its table header"
printf '%s\n' "$REPORT" | grep -q '⛔' || fail "report mode lost the strong-copyleft marker"
( cd "$TMP/repo" && bash scripts/release/compliance/license_inventory.sh --check ) >/dev/null 2>&1 \
  && fail "--check must exit 1 when a strong-copyleft dep exists"

echo "license_inventory --tsv regression: OK (10 scope rows, column contract, legacy modes intact)"
