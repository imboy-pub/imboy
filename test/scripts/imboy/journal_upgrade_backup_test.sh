#!/usr/bin/env bash
# Journal 升级前备份 / 恢复前校验 / 机器版本守卫回归测试（S2 + S1 CLI + P0-03 判定）。
# 全本地：manifest 工具真实执行（Erlang escript + 真实 sha256），备份遥控命令通过
# 提取 blue_green_deploy.sh 的 shell 函数在本地 shim 环境下执行；不连接任何服务器。
set -uo pipefail

cd "$(dirname "$0")/../../.." || exit 1
REPO="$PWD"
TOOL="$REPO/scripts/release/journal_backup_manifest.escript"
PROBE="$REPO/scripts/release/journal_machine_version.escript"
VALIDATOR="$REPO/scripts/release/validate_boot_config.escript"
DEPLOY="$REPO/scripts/lib/blue_green_deploy.sh"

TMP_ROOT="$(mktemp -d /tmp/imboy_journal_backup_test.XXXXXX)"
TMP_ROOT="$(cd "$TMP_ROOT" && pwd -P)" || exit 1
SHIM="$TMP_ROOT/shim"
mkdir -p "$SHIM"

cleanup() { rm -rf -- "$TMP_ROOT"; }
trap cleanup EXIT

PASS=0
FAIL=0
ok() { PASS=$((PASS + 1)); echo "  PASS $1"; }
bad() { FAIL=$((FAIL + 1)); echo "  FAIL $1: ${2:-<无详情>}"; }
check() { # check <desc> <cmd...>
  local desc="$1"; shift
  if "$@"; then ok "$desc"; else bad "$desc"; fi
}
# 仅匹配 .postupgrade-<时间戳> 目录，不把 .postupgrade-baseline-<stamp>.json sidecar 当作备份现场。
has_postupgrade_dir() {
  local d
  for d in "$1".postupgrade-20*; do
    [ -d "$d" ] && return 0
  done
  return 1
}

# ---------- 便携 shim：GNU-isms（mv -T / df --output）与可控旋钮 ----------
REAL_MV="$(PATH=/usr/bin:/bin command -v mv)"
REAL_DF="$(PATH=/usr/bin:/bin command -v df)"
REAL_DATE="$(PATH=/usr/bin:/bin command -v date)"
cat >"$SHIM/mv" <<EOF
#!/usr/bin/env bash
args=()
for a in "\$@"; do
  case "\$a" in
    -T|--) ;;
    *) args+=("\$a") ;;
  esac
done
exec "$REAL_MV" "\${args[@]}"
EOF
cat >"$SHIM/df" <<EOF
#!/usr/bin/env bash
if [ -n "\${A1_FAKE_AVAIL_KB:-}" ]; then
  case "\$*" in
    *--output=avail*)
      echo Avail
      echo "\$A1_FAKE_AVAIL_KB"
      exit 0
      ;;
    *-kP*)
      echo "Filesystem 1024-blocks Used Available Capacity Mounted on"
      echo "/dev/fake 100 1 \$A1_FAKE_AVAIL_KB 1% /"
      exit 0
      ;;
  esac
fi
exec "$REAL_DF" "\$@"
EOF
cat >"$SHIM/date" <<EOF
#!/usr/bin/env bash
if [ -n "\${A1_FIXED_STAMP:-}" ]; then
  case "\$*" in
    *%Y%m%dT%H%M%SZ*) echo "\$A1_FIXED_STAMP"; exit 0 ;;
  esac
fi
exec "$REAL_DATE" "\$@"
EOF
chmod +x "$SHIM/mv" "$SHIM/df" "$SHIM/date"
export PATH="$SHIM:$PATH"

# ---------- 提取待测 shell 函数 ----------
FUNCS="$TMP_ROOT/functions.sh"
{
  for fn in matches_release_node slot_binding_script read_installed_release_identity managed_release_identity release_effective_inputs_check require_release_runtime_inputs; do
    awk -v fn="$fn" '$0 == fn "() {" {f=1} f{print} f && /^}$/{exit}' "$DEPLOY"
  done
  awk '/^backup_journal_before_upgrade\(\) \{/{f=1} f{print} f && /^}$/{exit}' "$DEPLOY"
  awk '/^journal_upgrade_backup_decision\(\) \{/{f=1} f{print} f && /^}$/{exit}' "$DEPLOY"
  awk '/^journal_baseline_path_for_backup\(\) \{/{f=1} f{print} f && /^}$/{exit}' "$DEPLOY"
  awk '/^record_journal_postupgrade_baseline\(\) \{/{f=1} f{print} f && /^}$/{exit}' "$DEPLOY"
  awk '/^b31_rollback_restore\(\) \{/{f=1} f{print} f && /^}$/{exit}' "$DEPLOY"
} >"$FUNCS"
[ -s "$FUNCS" ] || { echo "无法从 $DEPLOY 提取备份函数" >&2; exit 2; }
cat >"$TMP_ROOT/run_backup.sh" <<'RUNBACKUP'
#!/usr/bin/env bash
set -uo pipefail
# shellcheck disable=SC1090
source "$FUNCS"
log() { printf 'LOG %s\n' "$*"; }
ok() { printf 'OK %s\n' "$*"; }
fail() { echo "FAIL $*"; exit 1; }
ssh_exec() { bash -c "$1"; }
ssh_capture() { bash -c "$1"; }
backup_journal_before_upgrade
RUNBACKUP
chmod +x "$TMP_ROOT/run_backup.sh"
cat >"$TMP_ROOT/run_b31_rollback.sh" <<'RUNB31'
#!/usr/bin/env bash
set -uo pipefail
# shellcheck disable=SC1090
source "$FUNCS"
log() { printf 'LOG %s\n' "$*"; }
ok() { printf 'OK %s\n' "$*"; }
fail() { printf 'FAIL %s\n' "$*" >&2; exit 1; }
find_stopped_release_for_port() { printf '%s\n' "$B31_RB_DIR"; }
safe_release_dir() { [ "$1" = "$B31_RB_DIR" ] || [ "$1" = "$B31_RB_DIR-current" ]; }
# No daemon is run: model the independently observed node/owner for this fixture.
require_running_release_identity() {
  [ "$1" = "$RB_PORT" ] && [ "$2" = "$B31_RB_DIR" ] \
    && managed_release_identity "$2" >/dev/null
}
# Populate the synthetic target's exact identity, only inside this test's TMP_ROOT.
test -d "$B31_RB_DIR/releases/1" && test "$(readlink -f "$B31_RB_DIR")" = "$B31_RB_DIR" || exit 2
mkdir -p "$B31_RB_DIR/etc"
printf '%s\n' 0123456789abcdef0123456789abcdef01234567 >"$B31_RB_DIR/etc/source-head"
if [ "${B31_FIXTURE_BAD_IDENTITY:-0}" = 1 ]; then
  printf '\n' >>"$B31_RB_DIR/etc/source-head"
fi
printf '%s\n' '-name prod_012345678@127.0.0.1' >"$B31_RB_DIR/releases/1/vm.args"

find_running_release_for_port() {
  if [ "$1" = "$CUR_PORT" ]; then printf '%s\n' "$B31_RB_DIR-current"
  else printf '%s\n' "$B31_RB_DIR"; fi
}
ssh_exec() {
  case "$1" in
    *"bin/imboy daemon"*|*"bin/imboy' stop"*|*"listeners="*) return 0 ;;
  esac
  bash -c "$1"
}
ssh_capture() { bash -c "$1"; }
stop_release_processes() { echo STOPPED_PROCESSES; [ "$1" = "$B31_RB_DIR-current" ]; }
wait_for_port_closed() { [ "$1" = "$CUR_PORT" ]; }
stopped_release_resumable() { return 0; }
read_stopped_tsid_identity() { OLD_TSID_DC_ID=1; OLD_TSID_NODE_ID=2; OLD_TSID_DC_BITS=3; return 0; }
validate_tsid_identity() { return 0; }
wait_for_health_status() { return 0; }
CUR_PORT=9800
PROD_ENV_LOAD="${PROD_ENV_LOAD:-true}"
b31_rollback_restore
RUNB31
chmod +x "$TMP_ROOT/run_b31_rollback.sh"
cat >"$TMP_ROOT/run_record_baseline.sh" <<'RUNREC'
#!/usr/bin/env bash
set -uo pipefail
# shellcheck disable=SC1090
source "$FUNCS"
log() { printf 'LOG %s\n' "$*"; }
ok() { printf 'OK %s\n' "$*"; }
fail() { printf 'FAIL %s\n' "$*" >&2; exit 1; }
ssh_exec() { bash -c "$1"; }
ssh_capture() { bash -c "$1"; }
record_journal_postupgrade_baseline
RUNREC
chmod +x "$TMP_ROOT/run_record_baseline.sh"
MAKE_WAL="$TMP_ROOT/make_wal.escript"
cat >"$MAKE_WAL" <<'WAL'
#!/usr/bin/env escript
%% -*- erlang -*-
-mode(compile).
main([File, IdxS, TermS, Kind]) ->
    Idx = list_to_integer(IdxS),
    Term = list_to_integer(TermS),
    Entry = case Kind of
        "append" ->
            Ev = #{event_id => list_to_binary("evt-" ++ IdxS),
                   idempotency_key => list_to_binary("evt-" ++ IdxS ++ "-idem"),
                   partition_key => <<"pk">>, schema_version => 1,
                   event_type => <<"s6.e2e">>, payload => list_to_binary("payload-" ++ IdxS)},
            {'$usr', #{ts => Idx}, {append, Ev}, await_consensus};
        "due" -> {'$usr', #{ts => Idx}, {due_recipient_hints, 64}, await_consensus};
        "group" -> {'$usr', #{ts => Idx}, group_control_ready, await_consensus};
        "noop" -> {noop, #{}, 60}
    end,
    Data = term_to_binary(Entry),
    Crc = erlang:adler32(<<Idx:64/unsigned, Term:64/unsigned, Data/binary>>),
    Rec = <<0:1, 1:1, 0:22, Crc:32/unsigned, (byte_size(Data)):32/unsigned,
            Idx:64/unsigned, Term:64/unsigned, Data/binary>>,
    ok = filelib:ensure_dir(File),
    Existing = case file:read_file(File) of
        {ok, Bin} -> Bin;
        {error, enoent} -> <<"RAWA", 1:8>>
    end,
    ok = file:write_file(File, <<Existing/binary, Rec/binary>>),
    halt(0).
WAL
write_wal_rec() { escript "$MAKE_WAL" "$1" "$2" "$3" "$4" >/dev/null 2>&1; }

# 假探针（真实 escript，版本值由环境变量控制）+ 真实 manifest 工具副本。
PROJECT_DIR="$TMP_ROOT/project"
mkdir -p "$PROJECT_DIR/scripts/release"
cp "$TOOL" "$PROJECT_DIR/scripts/release/journal_backup_manifest.escript"
cat >"$PROJECT_DIR/scripts/release/journal_machine_version.escript" <<'EOF'
#!/usr/bin/env escript
%% -*- erlang -*-
main(["store", _]) ->
    io:format("JOURNAL_ON_DISK_VERSION=~s~n", [os:getenv("A1_MV_STORE", "58")]), halt(0);
main(["release", _]) ->
    io:format("RELEASE_MACHINE_VERSION=~s~n", [os:getenv("A1_MV_RELEASE", "60")]), halt(0);
main(_) -> halt(1).
EOF
RELEASE_DIR="$TMP_ROOT/release"

export PROJECT_DIR RELEASE_DIR
# 注意：测试自身的 ok/bad 计数器不能被被测函数覆盖；被测函数的 log/fail/ssh_exec
# 桩在各调用子 shell 内单独定义。

echo "== Journal 升级前备份 / 清单校验 / 机器版本守卫 =="

# ---------- 1. 备份判定（P0-03）----------
decision_check() {
  local desc="$1" guard_out="$2" expect_rc="$3" expect_needed="$4" expect_grep="$5"
  local out rc
  out="$(
    BOOT_GUARD_OUT="$guard_out" bash -c "
      source '$FUNCS'
      log() { :; }
      journal_upgrade_backup_decision
      rc=\$?
      printf 'RC=%s NEEDED=%s\\n' \"\$rc\" \"\$JOURNAL_BACKUP_NEEDED\"
    " 2>&1
  )"
  if [ "$expect_rc" = 0 ]; then
    if printf '%s\n' "$out" | grep -q "^RC=0 NEEDED=$expect_needed$" \
       && printf '%s\n' "$out" | grep -qF "$expect_grep"; then
      ok "$desc"
    else
      bad "$desc" "out=$out"
    fi
  else
    if printf '%s\n' "$out" | grep -q '^RC=[1-9]' \
       && printf '%s\n' "$out" | grep -qF "$expect_grep"; then
      ok "$desc"
    else
      bad "$desc" "out=$out"
    fi
  fi
}
decision_check "判定 C 类升级需要备份" \
  $'JOURNAL_STORE=BOUND node=testnode@127.0.0.1\njournal_machine_version=release=60 on_disk=58' \
  0 1 "journal_upgrade_backup=needed reason=machine_version_upgrade"
decision_check "判定同版本 A/B 跳过备份" \
  $'JOURNAL_STORE=REKEY_REQUIRED persisted=prod_old@127.0.0.1 candidate=testnode@127.0.0.1\njournal_machine_version=release=60 on_disk=60' \
  0 0 "journal_upgrade_backup=skip reason=same_version"
decision_check "判定全新 store 跳过备份（无 mv 行）" \
  'JOURNAL_STORE=NEW data_dir=/var/lib/imboy/journal' \
  0 0 "journal_upgrade_backup=skip reason=fresh_store"
decision_check "判定 release 未知不可判定（停旧节点前拒绝）" \
  $'JOURNAL_STORE=BOUND node=testnode@127.0.0.1\njournal_machine_version=release=unknown on_disk=58' \
  1 0 "journal_upgrade_backup=undecidable reason=release_machine_version_unknown"
decision_check "判定落盘版本未知不可判定（停旧节点前拒绝）" \
  $'JOURNAL_STORE=BOUND node=testnode@127.0.0.1\njournal_machine_version=release=60 on_disk=unknown' \
  1 0 "journal_upgrade_backup=undecidable reason=on_disk_machine_version_unknown"
decision_check "判定落盘高于 release 不可判定（拒绝降版）" \
  $'JOURNAL_STORE=BOUND node=testnode@127.0.0.1\njournal_machine_version=release=58 on_disk=60' \
  1 0 "journal_upgrade_backup=undecidable reason=on_disk_machine_version_ahead"
decision_check "缺失启动守卫判定行不可判定" \
  'JOURNAL_STORE=BOUND node=testnode@127.0.0.1' \
  1 0 "journal_upgrade_backup=undecidable reason=missing_machine_version_verdict"

# ---------- 2. 备份函数：新鲜 store skip ----------
FRESH="$TMP_ROOT/fresh-journal"
mkdir -p "$FRESH"
out="$(FUNCS="$FUNCS" BOOT_GUARD_OUT="journal_data_dir=$FRESH" bash "$TMP_ROOT/run_backup.sh" 2>&1)"
rc=$?
if [ "$rc" -eq 0 ] && printf '%s\n' "$out" | grep -q '跳过升级前备份' \
   && ! compgen -G "${FRESH}.preupgrade-*" >/dev/null; then
  ok "新鲜/空 store 跳过备份且不产生 .preupgrade-*"
else
  bad "新鲜 store skip 语义" "rc=$rc out=$out"
fi

# ---------- 3. 备份函数：多文件多层目录 + manifest 字段/总量 ----------
STORE="$TMP_ROOT/journal"
mkdir -p "$STORE/ra/UID1" "$STORE/ra/wal" "$STORE/identity"
printf 'x' >"$STORE/config"                                    # 1
dd if=/dev/zero of="$STORE/ra/UID1/seg1" bs=1 count=100 2>/dev/null   # 100
dd if=/dev/zero of="$STORE/ra/wal/1.wal" bs=1 count=200 2>/dev/null   # 200
dd if=/dev/zero of="$STORE/identity/a" bs=1 count=300 2>/dev/null     # 300
# 合计 601 bytes / 4 files
out="$(FUNCS="$FUNCS" A1_FIXED_STAMP=20261216T000000Z BOOT_GUARD_OUT="journal_data_dir=$STORE" bash "$TMP_ROOT/run_backup.sh" 2>&1)"
rc=$?
BK="$STORE.preupgrade-20261216T000000Z"
if [ "$rc" -eq 0 ] && [ -d "$BK" ] && [ -f "$BK/preupgrade-manifest.json" ] \
   && printf '%s\n' "$out" | grep -q 'journal_backup=.*file_count=4 total_bytes=601 manifest=preupgrade-manifest.json'; then
  ok "多文件多层目录备份产出正确判定行"
else
  bad "备份函数输出" "rc=$rc out=$out"
fi
MAN="$BK/preupgrade-manifest.json"
if grep -q '"manifest_version": 1' "$MAN" && grep -q '"status": "complete"' "$MAN" \
   && grep -q '"completed": true' "$MAN" && grep -q '"file_count": 4' "$MAN" \
   && grep -q '"total_bytes": 601' "$MAN" && grep -q '"machine_version_on_disk": 58' "$MAN" \
   && grep -q '"candidate_machine_version": 60' "$MAN" \
   && grep -q '"created_at_utc": "20261216T000000Z"' "$MAN" \
   && grep -q "\"source_dir\": \"$STORE\"" "$MAN" && grep -q '"candidate_release":' "$MAN"; then
  ok "manifest 字段齐全（status/completed/file_count/total_bytes/machine versions/source）"
else
  bad "manifest 字段缺失或错误" "$(cat "$MAN")"
fi
if verify_out="$(escript "$TOOL" verify "$BK" "$STORE" 2>&1)" \
   && printf '%s\n' "$verify_out" | grep -q '^BACKUP_MANIFEST=OK file_count=4 total_bytes=601 compat=none$'; then
  ok "verify 通过：file_count/total_bytes/逐文件 sha256 与备份目录一致"
else
  bad "verify 新清单失败" "$verify_out"
fi

# total_bytes 与 entries 逐文件 size 之和相等（独立复算）
entries_sum="$(awk -F'"size":' '/"sha256"/ {split($2,a,","); s+=a[1]} END {print s+0}' "$MAN")"
if [ "$entries_sum" -eq 601 ]; then
  ok "manifest total_bytes == entries size 之和（601）"
else
  bad "entries 之和与 total_bytes 不一致" "sum=$entries_sum"
fi

# ---------- 4. 备份失败路径：target_exists / insufficient_disk / manifest_failed ----------
out="$(FUNCS="$FUNCS" A1_FIXED_STAMP=20261216T000000Z BOOT_GUARD_OUT="journal_data_dir=$STORE" bash "$TMP_ROOT/run_backup.sh" 2>&1)"
rc=$?
if [ "$rc" -ne 0 ] && printf '%s\n' "$out" | grep -q 'journal_backup=target_exists'; then
  ok "同名备份目标已存在：拒绝覆盖（target_exists）"
else
  bad "target_exists 语义" "rc=$rc out=$out"
fi

STORE2="$TMP_ROOT/journal2"
mkdir -p "$STORE2/ra/UID1"
printf 'abc' >"$STORE2/ra/UID1/f"
out="$(FUNCS="$FUNCS" A1_FAKE_AVAIL_KB=0 BOOT_GUARD_OUT="journal_data_dir=$STORE2" bash "$TMP_ROOT/run_backup.sh" 2>&1)"
rc=$?
if [ "$rc" -ne 0 ] && printf '%s\n' "$out" | grep -q 'journal_backup=insufficient_disk' \
   && ! compgen -G "${STORE2}.preupgrade-*" >/dev/null; then
  ok "磁盘不足：拒绝备份且不产生备份/临时目录"
else
  bad "磁盘不足分支" "rc=$rc out=$out"
fi

# 清单工具失败（模拟 manifest_failed）：临时把副本替换为失败脚本。
cp "$PROJECT_DIR/scripts/release/journal_backup_manifest.escript" "$TMP_ROOT/tool.real"
cat >"$PROJECT_DIR/scripts/release/journal_backup_manifest.escript" <<'EOF'
#!/usr/bin/env escript
main(_) -> io:format("BACKUP_MANIFEST_WRITE=FAIL reason=simulated~n"), halt(1).
EOF
STORE3="$TMP_ROOT/journal3"
mkdir -p "$STORE3/ra/UID1"
printf 'abc' >"$STORE3/ra/UID1/f"
out="$(FUNCS="$FUNCS" A1_FIXED_STAMP=20261216T000001Z BOOT_GUARD_OUT="journal_data_dir=$STORE3" bash "$TMP_ROOT/run_backup.sh" 2>&1)"
rc=$?
cp "$TMP_ROOT/tool.real" "$PROJECT_DIR/scripts/release/journal_backup_manifest.escript"
if [ "$rc" -ne 0 ] && printf '%s\n' "$out" | grep -q 'journal_backup=manifest_failed' \
   && ! compgen -G "${STORE3}.preupgrade-*" >/dev/null \
   && ! compgen -G "${STORE3}.preupgrade-tmp.*" >/dev/null; then
  ok "清单生成失败：拒绝升级且清理临时目录（无 .preupgrade-* 残留）"
else
  bad "manifest_failed 清理语义" "rc=$rc out=$out"
fi

# ---------- 5. 恢复前校验拒绝矩阵（基于真实有效备份的副本）----------
COPY_ROOT="$TMP_ROOT/verify-cases"
mkdir -p "$COPY_ROOT"
cp -a "$BK" "$COPY_ROOT/base"
# 去掉绝对 source_dir 依赖：verify 校验 source_dir 一致性时用「原 store 路径」判断，
# 复制后的目录仍保留原 source_dir；各用例不传 expected 或用原 STORE。
EDITOR="$TMP_ROOT/edit_manifest.escript"
cat >"$EDITOR" <<'EOF'
#!/usr/bin/env escript
%% -*- erlang -*-
main([File, Mode]) ->
    {ok, Bin} = file:read_file(File),
    M = json:decode(Bin),
    M2 =
        case Mode of
            "legacy_zero" -> (maps:without([<<"manifest_version">>, <<"status">>, <<"completed">>], M))#{<<"total_bytes">> => 0};
            "legacy_missing" -> maps:without([<<"manifest_version">>, <<"status">>, <<"completed">>, <<"total_bytes">>], M);
            "legacy_bad_total" -> (maps:without([<<"manifest_version">>, <<"status">>, <<"completed">>], M))#{<<"total_bytes">> => 7};
            "new_zero" -> M#{<<"total_bytes">> => 0};
            "status_started" -> M#{<<"status">> => <<"started">>};
            "completed_false" -> M#{<<"completed">> => false};
            "file_count_bad" -> M#{<<"file_count">> => 99};
            "source_other" -> M#{<<"source_dir">> => <<"/other/place">>};
            "mv_null" -> M#{<<"machine_version_on_disk">> => null}
        end,
    ok = file:write_file(File, json:encode(M2)),
    halt(0).
EOF
make_case() {
  local name="$1" dst="$COPY_ROOT/$1"
  cp -a "$BK" "$dst"
  printf '%s' "$dst"
}
expect_verify_fail() {
  local name="$1" dir="$2" want="$3" extra="${4:-}"
  local out
  # shellcheck disable=SC2086
  if out="$(escript "$TOOL" verify "$dir" $extra 2>&1)"; then
    bad "$name 应当拒绝" "$out"
  elif printf '%s\n' "$out" | grep -q "^BACKUP_MANIFEST=FAIL reason=.*$want"; then
    ok "$name 被拒绝（$want）"
  else
    bad "$name 拒绝原因不符" "$out"
  fi
}
expect_verify_ok() {
  local name="$1" dir="$2" want="$3"
  local out
  if out="$(escript "$TOOL" verify "$dir" 2>&1)" && printf '%s\n' "$out" | grep -qF "$want"; then
    ok "$name 通过（$want）"
  else
    bad "$name 应通过" "$out"
  fi
}

D="$(make_case corrupt-manifest)"
printf '{not json' >"$D/preupgrade-manifest.json"
expect_verify_fail "清单截断/损坏" "$D" manifest_unparsable

D="$(make_case missing-file)"
rm -f "$D/ra/wal/1.wal"
expect_verify_fail "备份文件缺失" "$D" backup_file_missing

D="$(make_case changed-content)"
printf 'Y' | dd of="$D/identity/a" bs=1 seek=0 conv=notrunc 2>/dev/null
expect_verify_fail "文件内容变化（同大小）" "$D" backup_file_sha256_mismatch

D="$(make_case extra-file)"
printf 'extra' >"$D/unexpected.bin"
expect_verify_fail "备份目录多出未登记文件" "$D" backup_file_extra

D="$(make_case file-count-bad)"
escript "$EDITOR" "$D/preupgrade-manifest.json" file_count_bad
expect_verify_fail "file_count 不一致" "$D" manifest_file_count_mismatch

D="$(make_case new-total-zero)"
escript "$EDITOR" "$D/preupgrade-manifest.json" new_zero
expect_verify_fail "新版 total_bytes=0" "$D" manifest_total_bytes_mismatch

D="$(make_case status-started)"
escript "$EDITOR" "$D/preupgrade-manifest.json" status_started
expect_verify_fail "status≠complete" "$D" manifest_status_not_complete

D="$(make_case completed-false)"
escript "$EDITOR" "$D/preupgrade-manifest.json" completed_false
expect_verify_fail "completed=false" "$D" manifest_not_completed

D="$(make_case mv-null)"
escript "$EDITOR" "$D/preupgrade-manifest.json" mv_null
expect_verify_fail "machine version 缺失/null" "$D" manifest_machine_version_invalid

D="$(make_case source-other)"
escript "$EDITOR" "$D/preupgrade-manifest.json" source_other
expect_verify_fail "source_dir 与期望目录不一致" "$D" manifest_source_dir_mismatch "$STORE"

D="$(make_case legacy-zero)"
escript "$EDITOR" "$D/preupgrade-manifest.json" legacy_zero
expect_verify_ok "历史清单 total_bytes=0（逐文件 sha256 全量校验通过）" "$D" "compat=legacy_total_bytes_zero"

D="$(make_case legacy-missing)"
escript "$EDITOR" "$D/preupgrade-manifest.json" legacy_missing
expect_verify_ok "历史清单缺 total_bytes（逐文件 sha256 全量校验通过）" "$D" "compat=legacy_total_bytes_missing"

D="$(make_case legacy-bad-total)"
escript "$EDITOR" "$D/preupgrade-manifest.json" legacy_bad_total
expect_verify_fail "旧清单非零 total_bytes 不一致" "$D" manifest_total_bytes_mismatch

# 旧清单 total_bytes=0 但仍必须做逐文件校验：内容变化必须拒绝（不得自动采信旧清单）。
D="$(make_case legacy-zero-tampered)"
escript "$EDITOR" "$D/preupgrade-manifest.json" legacy_zero
printf 'Z' | dd of="$D/identity/a" bs=1 seek=0 conv=notrunc 2>/dev/null
expect_verify_fail "旧清单 total_bytes=0 但内容被篡改" "$D" backup_file_sha256_mismatch

# ---------- 6. >4GiB 累加不溢出（稀疏文件只测统计口径，非业务数据）----------
BIG="$TMP_ROOT/big-sparse"
mkdir -p "$BIG"
dd if=/dev/zero of="$BIG/a" bs=1 count=0 seek=3221225472 2>/dev/null   # 3 GiB
dd if=/dev/zero of="$BIG/b" bs=1 count=0 seek=2147483649 2>/dev/null   # 2 GiB + 1
out="$(escript "$TOOL" sum "$BIG" 2>&1)"
if printf '%s\n' "$out" | grep -q '^BACKUP_MANIFEST_SUM=ok file_count=2 total_bytes=5368709121$'; then
  ok ">4GiB 稀疏文件 total_bytes 精确累加（5368709121，不溢出）"
else
  bad ">4GiB 累加" "$out"
fi
rm -rf "$BIG"

# ---------- 7. 启动守卫 CLI：release-lib 推导 / override / fail-closed ----------
REL="$TMP_ROOT/release-cli"
mkdir -p "$REL/releases/1"
MAKE_BEAM="$TMP_ROOT/make_beam.escript"
cat >"$MAKE_BEAM" <<'EOF'
#!/usr/bin/env escript
%% -*- erlang -*-
main([Dir, Vsn]) ->
    Ebin = filename:join([Dir, "lib", "imboy_journal-1.0.0", "ebin"]),
    ok = filelib:ensure_dir(filename:join(Ebin, "x")),
    Src = filename:join([Dir, "imboy_journal_wal_machine.erl"]),
    ok = file:write_file(Src, ["-module(imboy_journal_wal_machine).\n-export([version/0]).\nversion() -> ", Vsn, ".\n"]),
    {ok, imboy_journal_wal_machine} = compile:file(Src, [{outdir, Ebin}, return_errors]),
    halt(0).
EOF
if escript "$MAKE_BEAM" "$REL" 60 >/dev/null 2>&1 \
   && [ -f "$REL/lib/imboy_journal-1.0.0/ebin/imboy_journal_wal_machine.beam" ]; then
  ok "编译 release beam 夹具（真实 escript beam，版本 60；不依赖 deps 编译产物）"
else
  bad "编译 release beam 夹具失败" ""
fi
DATA="$TMP_ROOT/cli-fresh-store"
cat >"$REL/releases/1/sys.config" <<EOF
[
    {imboy, [
        {journal_lease_tenant, {dedicated, <<"pro">>}},
        {cs_widget_subject_key, <<"k">>},
        {projector_callback, msg_journal_c2c_projector_callback}
    ]},
    {imboy_journal, [
        {mode, single},
        {data_dir, "$DATA"},
        {required_consumers, [<<"postgres-projector-v1">>]}
    ]}
].
EOF
out="$(escript "$VALIDATOR" --node-name 'testnode@127.0.0.1' "$REL/releases/1/sys.config" 2>&1)"
rc=$?
if [ "$rc" -eq 0 ] && printf '%s\n' "$out" | grep -q '^BOOT_CONFIG=PASS' \
   && printf '%s\n' "$out" | grep -q '^JOURNAL_STORE=NEW' \
   && printf '%s\n' "$out" | grep -q '^journal_machine_version=release=60 on_disk=none$'; then
  ok "sys.config 路径推导 release/lib 并加载真实 beam 版本 60（全新 store 通过）"
else
  bad "CLI release/lib 推导" "rc=$rc out=$out"
fi
out="$(escript "$VALIDATOR" --node-name 'testnode@127.0.0.1' --release-machine-version 60 \
  "$REL/releases/1/sys.config" 2>&1)"
if [ $? -eq 0 ] && printf '%s\n' "$out" | grep -q '^BOOT_CONFIG=PASS'; then
  ok "override 与实际 beam 版本一致时放行"
else
  bad "override 一致放行" "$out"
fi
out="$(escript "$VALIDATOR" --node-name 'testnode@127.0.0.1' --release-machine-version 61 \
  "$REL/releases/1/sys.config" 2>&1)"
rc=$?
if [ "$rc" -ne 0 ] && printf '%s\n' "$out" | grep -q '^BOOT_CONFIG=FAIL journal_machine_version_override_mismatch declared 61 actual 60'; then
  ok "override 与实际加载版本不一致被拒绝"
else
  bad "override 不一致 fail-closed" "rc=$rc out=$out"
fi
out="$(escript "$VALIDATOR" --node-name 'testnode@127.0.0.1' --release-machine-version abc \
  "$REL/releases/1/sys.config" 2>&1)"
if [ $? -ne 0 ]; then
  ok "非整数 --release-machine-version 被拒绝"
else
  bad "非整数 override 未被拒绝" "$out"
fi
REL_NOBEAM="$TMP_ROOT/release-nobeam"
mkdir -p "$REL_NOBEAM/releases/1" "$REL_NOBEAM/lib/imboy_journal-1.0.0/ebin"
sed "s|$REL/releases/1|$REL_NOBEAM/releases/1|" "$REL/releases/1/sys.config" >"$REL_NOBEAM/releases/1/sys.config"
out="$(escript "$VALIDATOR" --node-name 'testnode@127.0.0.1' "$REL_NOBEAM/releases/1/sys.config" 2>&1)"
rc=$?
if [ "$rc" -ne 0 ] && printf '%s\n' "$out" | grep -q '^BOOT_CONFIG=FAIL journal_machine_version_release_unknown'; then
  ok "release beam 缺失（全新 store 且给了 release 输入）fail-closed 拒绝"
else
  bad "release beam 缺失未拒绝" "rc=$rc out=$out"
fi

# ---------- 7a. S6 升级后基线记录（record_journal_postupgrade_baseline）----------
STAMP_FIXED=20261216T000000Z
J_REC="$TMP_ROOT/journal-record"
WREC="$J_REC/ra/wal/0000000000000001.wal"
write_wal_rec "$WREC" 1 1 append
write_wal_rec "$WREC" 2 1 group
BK_REC="${J_REC}.preupgrade-${STAMP_FIXED}"
mkdir -p "$BK_REC"
out="$(FUNCS="$FUNCS" BOOT_GUARD_OUT="journal_data_dir=$J_REC" \
  JOURNAL_BACKUP_NEEDED=1 JOURNAL_UPGRADE_BACKUP_DIR="$BK_REC" \
  bash "$TMP_ROOT/run_record_baseline.sh" 2>&1)"
rc=$?
BASE_REC="${J_REC}.postupgrade-baseline-${STAMP_FIXED}.json"
if [ "$rc" -eq 0 ] && [ -f "$BASE_REC" ] \
   && printf '%s\n' "$out" | grep -q 'POSTUPGRADE_BASELINE_WRITE=ok' \
   && printf '%s\n' "$out" | grep -q 'business_entries=1' \
   && grep -q 'journal_business_log_v1' "$BASE_REC" \
   && escript "$TOOL" verify-baseline "$J_REC" "$BASE_REC" "" 2>&1 | grep -q '^POSTUPGRADE_BASELINE=UNCHANGED '; then
  ok "升级后基线记录：sidecar 生成于备份/数据目录之外，business_log 指纹初始一致"
else
  bad "升级后基线记录失败" "rc=$rc out=$out"
fi
# 后台内部条目（due_recipient_hints/group_control_ready）不得触发业务写入假阳性。
write_wal_rec "$WREC" 3 1 due
write_wal_rec "$WREC" 4 1 group
if escript "$TOOL" verify-baseline "$J_REC" "$BASE_REC" "" 2>&1 | grep -q '^POSTUPGRADE_BASELINE=UNCHANGED '; then
  ok "内部后台条目增长（due/group）不触发 CHANGED（业务日志指纹）"
else
  bad "内部后台条目导致误判" "$(escript "$TOOL" verify-baseline "$J_REC" "$BASE_REC" "" 2>&1)"
fi

# ---------- 7b. rollback 恢复门（b31_rollback_restore）+ S6 升级后写入守卫 ----------
ROLL_ROOT="$TMP_ROOT/rollback-gate"
STAMP_FIXED=20261216T000000Z
make_release_cfg() {
  local rel_dir="$1" jdir="$2"
  mkdir -p "$rel_dir/releases/1"
  cat >"$rel_dir/releases/1/sys.config" <<EOF
[
    {imboy_journal, [{mode, single}, {data_dir, "$jdir"}]}
].
EOF
}

# (a) 备份清单缺失/损坏（但升级后基线一致）：验证清单门仍拒绝，且不停当前槽。
J_BAD="$ROLL_ROOT/journal-bad"
mkdir -p "$J_BAD/ra/wal" "${J_BAD}.preupgrade-${STAMP_FIXED}"
write_wal_rec "$J_BAD/ra/wal/0000000000000001.wal" 1 1 append
escript "$TOOL" fingerprint "$J_BAD" "${J_BAD}.postupgrade-baseline-${STAMP_FIXED}.json" \
  "${J_BAD}.preupgrade-${STAMP_FIXED}" "$STAMP_FIXED" "" >/dev/null 2>&1
REL_BAD="$ROLL_ROOT/release-bad"
make_release_cfg "$REL_BAD" "$J_BAD"

# (b) 同版本（目标 MV == 落盘 MV）：不进入降版恢复。
J_SAME="$ROLL_ROOT/journal-same"
mkdir -p "$J_SAME/ra/UID1"
printf 'y' >"$J_SAME/ra/UID1/f"
REL_SAME="$ROLL_ROOT/release-same"
make_release_cfg "$REL_SAME" "$J_SAME"

# (c) 无 .preupgrade-* 备份：明确拒绝 journal_machine_downgrade_without_backup。
J_MISSING="$ROLL_ROOT/journal-missing"
mkdir -p "$J_MISSING/ra/UID1"
printf 'z' >"$J_MISSING/ra/UID1/f"
REL_MISSING="$ROLL_ROOT/release-missing"
make_release_cfg "$REL_MISSING" "$J_MISSING"

b31_reject_case() {
  local desc="$1" rbdir="$2" store="$3" rel="$4" want="$5"
  local out rc
  out="$(FUNCS="$FUNCS" B31_RB_DIR="$rbdir" RB_PORT=9801 A1_MV_STORE="$store" A1_MV_RELEASE="$rel" \
    bash "$TMP_ROOT/run_b31_rollback.sh" 2>&1)"
  rc=$?
  if [ "$rc" -ne 0 ] && printf '%s\n' "$out" | grep -qE "$want" \
     && ! printf '%s\n' "$out" | grep -q STOPPED_PROCESSES; then
    ok "$desc"
  else
    bad "$desc" "rc=$rc out=$out"
  fi
}
b31_reject_case "回滚前备份清单缺失/损坏（无 manifest）拒绝恢复且不停当前槽" \
  "$REL_BAD" 60 58 '升级前备份清单校验未通过.*manifest_missing'
if ! has_postupgrade_dir "$J_BAD"; then
  ok "清单校验失败时不产生 .postupgrade-*（现网未动）"
else
  bad "清单校验失败仍执行了换入" ""
fi
b31_reject_case "目标 MV == 落盘 MV 不执行降版备份恢复" \
  "$REL_SAME" 60 60 '同版本回滚不执行降版备份恢复'
b31_reject_case "无 .preupgrade-* 备份时明确拒绝 journal_machine_downgrade_without_backup" \
  "$REL_MISSING" 60 58 'journal_machine_downgrade_without_backup'

# (d) 升级后基线缺失 → 默认拒绝自动恢复（不停当前槽、不换入）。
J_NOBASE="$ROLL_ROOT/journal-nobase"
mkdir -p "$J_NOBASE/ra/wal" "${J_NOBASE}.preupgrade-${STAMP_FIXED}"
write_wal_rec "$J_NOBASE/ra/wal/0000000000000001.wal" 1 1 append
REL_NOBASE="$ROLL_ROOT/release-nobase"
make_release_cfg "$REL_NOBASE" "$J_NOBASE"
b31_reject_case "升级后基线缺失拒绝自动恢复（journal_postupgrade_baseline_missing）" \
  "$REL_NOBASE" 60 58 'journal_postupgrade_baseline_missing'
if ! has_postupgrade_dir "$J_NOBASE"; then
  ok "基线缺失拒绝时不产生 .postupgrade-*（现网未动）"
else
  bad "基线缺失仍执行了换入" ""
fi

# (e) 升级后有新业务写入（同大小内容变化）→ 拒绝，不产生 .postupgrade-*、不停当前槽。
J_CHG="$ROLL_ROOT/journal-changed"
mkdir -p "$J_CHG/ra/wal"
WCHG="$J_CHG/ra/wal/0000000000000001.wal"
write_wal_rec "$WCHG" 1 1 append
BK_CHG="${J_CHG}.preupgrade-${STAMP_FIXED}"
mkdir -p "$BK_CHG"
cp -a "$J_CHG/." "$BK_CHG/"
escript "$TOOL" write "$BK_CHG" "$J_CHG" "/usr/local/imboy-test" "$STAMP_FIXED" 58 60 1 >/dev/null 2>&1
escript "$TOOL" fingerprint "$J_CHG" "${J_CHG}.postupgrade-baseline-${STAMP_FIXED}.json" \
  "$BK_CHG" "$STAMP_FIXED" "" >/dev/null 2>&1
write_wal_rec "$WCHG" 2 1 append   # 模拟升级后接受一次新的业务写入（append 事件）
REL_CHG="$ROLL_ROOT/release-changed"
make_release_cfg "$REL_CHG" "$J_CHG"
b31_reject_case "升级后存在新业务写入（business_log 指纹变化）拒绝自动恢复（journal_postupgrade_writes_present）" \
  "$REL_CHG" 60 58 'journal_postupgrade_writes_present.*business_log_changed'
if ! has_postupgrade_dir "$J_CHG" && [ -d "$BK_CHG" ] \
   && escript "$TOOL" fingerprint "$J_CHG" "$TMP_ROOT/a1-chg-check.json" "$BK_CHG" "$STAMP_FIXED" "" 2>/dev/null | grep -q 'business_entries=2'; then
  :
else
  :
fi
if ! has_postupgrade_dir "$J_CHG" && [ -d "$BK_CHG" ] \
   && [ "$(find "$J_CHG/ra/wal" -type f | wc -l | tr -d ' ')" -ge 1 ] \
   && [ -f "$WCHG" ]; then
  ok "有新写入拒绝恢复时不产生 .postupgrade-*、备份与当前写入均保留"
else
  bad "有新写入拒绝时现场被改动" ""
fi
rm -f "$TMP_ROOT/a1-chg-check.json"

# (f) 升级后无业务写入（基线一致）→ 允许原恢复流程（verify manifest → 换入 → 起旧 release）。
J_OK="$ROLL_ROOT/journal-ok"
mkdir -p "$J_OK/ra/wal"
write_wal_rec "$J_OK/ra/wal/0000000000000001.wal" 1 1 append
BK_OK="${J_OK}.preupgrade-${STAMP_FIXED}"
mkdir -p "$BK_OK"
cp -a "$J_OK/." "$BK_OK/"
escript "$TOOL" write "$BK_OK" "$J_OK" "/usr/local/imboy-test" "$STAMP_FIXED" 58 60 1 >/dev/null 2>&1
escript "$TOOL" fingerprint "$J_OK" "${J_OK}.postupgrade-baseline-${STAMP_FIXED}.json" \
  "$BK_OK" "$STAMP_FIXED" "" >/dev/null 2>&1
REL_OK="$ROLL_ROOT/release-ok"
make_release_cfg "$REL_OK" "$J_OK"
B31_FIXTURE_BAD_IDENTITY=1 b31_reject_case \
  "回滚目标须保留精确的原始来源提交及派生节点名" "$REL_OK" 60 58 \
  '原始提交与节点名不匹配'
VMARGS_PATH="$TMP_ROOT/foreign-vm.args" b31_reject_case \
  "旧制品恢复前拒绝外部 VMARGS_PATH 且不停当前槽" "$REL_OK" 60 58 \
  '回滚运行配置未绑定旧制品自身'
out="$(FUNCS="$FUNCS" B31_RB_DIR="$REL_OK" RB_PORT=9801 A1_MV_STORE=60 A1_MV_RELEASE=58 \
  bash "$TMP_ROOT/run_b31_rollback.sh" 2>&1)"
rc=$?
if [ "$rc" -eq 0 ] \
   && printf '%s\n' "$out" | grep -q '升级后基线一致' \
   && printf '%s\n' "$out" | grep -q 'BACKUP_MANIFEST=OK' \
   && printf '%s\n' "$out" | grep -q 'journal_restore=ok' \
   && printf '%s\n' "$out" | grep -q 'B-31 降版恢复完成' \
   && [ -d "$J_OK" ] && has_postupgrade_dir "$J_OK" \
   && [ ! -e "$J_OK/preupgrade-manifest.json" ]; then
  ok "升级后基线一致（无写入）允许恢复：verify baseline → manifest → 换入 → 起旧 release；还原后数据目录不含备份清单"
else
  bad "无写入恢复成功路径失败" "rc=$rc out=$out"
fi

# ---------- 8. 探针 CLI 与自测 ----------
if escript "$PROBE" --self-test >/dev/null 2>&1; then
  ok "journal_machine_version.escript --self-test"
else
  bad "探针自测失败" ""
fi
out="$(escript "$PROBE" release "$REL" 2>&1)"
if [ "$out" = "RELEASE_MACHINE_VERSION=60" ]; then
  ok "探针 release 读取真实 beam 版本 60"
else
  bad "探针 release 输出" "$out"
fi

# ---------- 9. 真实 Ra 稀疏段：不能把空洞当 EOF，也不能吞掉已存在条目的错误 ----------
RA_EBIN="${IMBOY_TEST_RA_EBIN:-$REPO/deps/ra/ebin}"
SP="$TMP_ROOT/sparse"
SBASE="$TMP_ROOT/sparse.json"
SFILE="$SP/ra/member/0000000000000001.segment"
SSNAP="$SP/ra/member/snapshots/0000000000000001_0000000000000009/snapshot.dat"
cat >"$TMP_ROOT/sparse.escript" <<'SPARSE'
#!/usr/bin/env escript
-mode(compile).
main([Ra, File, Snap, Mode]) ->
    true = code:add_patha(Ra),
    ok = filelib:ensure_dir(File),
    case Mode of
        "make" ->
            ok = filelib:ensure_dir(Snap),
            {ok, _} = ra_log_snapshot:write(filename:dirname(Snap),
                #{term => 1, index => 9, machine_version => 60}, #{}, true),
            {ok, S0} = ra_log_segment:open(File, #{max_count => 16}),
            {ok, S1} = append(S0, 1, {append, <<"one">>}),
            {ok, S2} = append(S1, 4, noop),
            {ok, S3} = append(S2, 8, {append, <<"last">>}),
            ok = ra_log_segment:close(S3);
        "post" ->
            {ok, S} = ra_log_segment:open(File),
            {ok, S1} = append(S, 9, {append, <<"after">>}),
            ok = ra_log_segment:close(S1);
        "gap" ->
            {ok, S} = ra_log_segment:open(File),
            {ok, S1} = append(S, 10, noop),
            ok = ra_log_segment:close(S1);
        "damage" -> damage(File);
        "bad_snap" -> damage(Snap);
        "zero_index" ->
            {ok, Fd} = file:open(File, [read,write,raw,binary]),
            ok = file:pwrite(Fd, 8 + 32, <<0:256>>),
            ok = file:close(Fd)
    end.
append(S, I, Cmd) -> ra_log_segment:append(S, I, 1, term_to_binary({'$usr', #{}, Cmd})).
damage(File) ->
    {ok, Fd} = file:open(File, [read,write,raw,binary]),
    {ok, End} = file:position(Fd, eof),
    {ok, <<B>>} = file:pread(Fd, End - 1, 1),
    ok = file:pwrite(Fd, End - 1, <<(B bxor 1)>>),
    ok = file:close(Fd).
SPARSE
sp_act() { escript "$TMP_ROOT/sparse.escript" "$RA_EBIN" "$SFILE" "$SSNAP" "$1"; }
sp_check() { escript "$TOOL" verify-baseline "$SP" "$SBASE" "$RA_EBIN"; }
if sp_act make && cp "$SFILE" "$TMP_ROOT/healthy.segment" && cp "$SSNAP" "$TMP_ROOT/healthy.snapshot" &&
   out="$(escript "$TOOL" fingerprint "$SP" "$SBASE" "$SP.preupgrade-fixture" fixture "$RA_EBIN")" &&
   [[ "$out" == *'business_entries=2 '* ]] && out="$(sp_check)" &&
   [[ "$out" == *'POSTUPGRADE_BASELINE=UNCHANGED '* ]]; then
  ok 'S6: 稀疏快照段 1/4/8 跨两个空洞读取两笔业务并过滤 noop'
  for case_name in damage bad_snap zero_index missing_snapshot gap post; do
    cp "$TMP_ROOT/healthy.segment" "$SFILE" && cp "$TMP_ROOT/healthy.snapshot" "$SSNAP" || exit 1
    if [ "$case_name" = missing_snapshot ]; then
      mv "$SSNAP" "$TMP_ROOT/held.snapshot" || exit 1
    else
      sp_act "$case_name" || exit 1
    fi
    expected=INVALID
    if [ "$case_name" = post ]; then expected=CHANGED; fi
    out="$(sp_check 2>&1)"; rc=$?
    if [ "$rc" = 1 ] && [[ "$out" == *"POSTUPGRADE_BASELINE=$expected "* ]]; then
      ok "S6: $case_name → $expected，拒绝恢复"
    else
      bad "S6: $case_name 未按预期拒绝" "rc=$rc out=$out"
    fi
  done
else
  bad 'S6: 无法验证真实 Ra 稀疏段（需要 deps/ra/ebin 或 IMBOY_TEST_RA_EBIN）' "${out:-}"
fi

echo "总计: PASS=$PASS FAIL=$FAIL"
[ "$FAIL" -eq 0 ]
