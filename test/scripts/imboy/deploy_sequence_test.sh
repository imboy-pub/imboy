#!/usr/bin/env bash
# 蓝绿部署控制流测试：用本地 ssh 桩记录事件，不连接任何服务器。
set -uo pipefail

cd "$(dirname "$0")/../../.." || exit 1

DEPLOY="scripts/lib/blue_green_deploy.sh"
TEST_VSN="$(tr -d '[:space:]' < VERSION)"
TEST_SOURCE_HEAD=0123456789abcdef0123456789abcdef01234567
TEST_ACTIVE_HEAD=fedcba9876543210fedcba9876543210fedcba98
TEST_CANDIDATE_NODE="prod_${TEST_SOURCE_HEAD:0:10}"
TEST_ACTIVE_NODE="prod_${TEST_ACTIVE_HEAD:0:9}"
TEST_ACTIVE_DIR="/usr/local/imboy-0.9.0-$TEST_ACTIVE_NODE"
TEST_CANDIDATE_DIR="/usr/local/imboy-$TEST_VSN-$TEST_CANDIDATE_NODE"
export TEST_SOURCE_HEAD TEST_ACTIVE_HEAD TEST_CANDIDATE_NODE TEST_ACTIVE_NODE TEST_ACTIVE_DIR TEST_CANDIDATE_DIR
TMP_ROOT="$(mktemp -d /tmp/imboy_deploy_sequence.XXXXXX)"
TMP_ROOT="$(cd "$TMP_ROOT" && pwd -P)" || exit 1
MOCK_BIN="$TMP_ROOT/bin"
MOCK_LOG="$TMP_ROOT/events.log"
TEST_PLUGIN_KEY="$TMP_ROOT/plugin-signing-public.raw"
mkdir -p "$MOCK_BIN"
mkdir -p "$TMP_ROOT/remote-project"
export MOCK_PROJECT_DIR="$TMP_ROOT/remote-project"
mkdir -p "$MOCK_PROJECT_DIR/_rel/imboy/log"
mkdir -p "$MOCK_PROJECT_DIR/scripts"
cp scripts/imboy_ctl "$MOCK_PROJECT_DIR/scripts/imboy_ctl"
echo foreign >"$MOCK_PROJECT_DIR/_rel/imboy/log/historical.log"
printf '0123456789abcdef0123456789abcdef' >"$TEST_PLUGIN_KEY"

cleanup() {
  rm -rf -- "$TMP_ROOT"
}
trap cleanup EXIT

cat >"$MOCK_BIN/ssh" <<'MOCK'
#!/usr/bin/env bash
set -u

for last_arg in "$@"; do :; done
cmd="${last_arg:-}"
active_dir="${MOCK_ACTIVE_RELEASE_DIR:-$TEST_ACTIVE_DIR}"
candidate_dir="$TEST_CANDIDATE_DIR"
active_head="${MOCK_ACTIVE_HEAD:-$TEST_ACTIVE_HEAD}"
active_node="${MOCK_ACTIVE_NODE:-$TEST_ACTIVE_NODE}"
if [ "$active_dir" = "$candidate_dir" ]; then
  active_head="${MOCK_ACTIVE_HEAD:-$TEST_SOURCE_HEAD}"
  active_node="${MOCK_ACTIVE_NODE:-$TEST_CANDIDATE_NODE}"
fi

case "$cmd" in
  *": imboy-read-release-identity"*)
    echo READ_RELEASE_IDENTITY >>"$MOCK_LOG"
    dir=${cmd##*"read_release_identity '"}
    dir=${dir%%"'"*}
    if [ "${MOCK_IDENTITY_MALFORMED:-0}" = 1 ] && [ "$dir" = "$active_dir" ]; then
      printf '%s %s@127.0.0.1\n' "${active_head:0:9}" "$active_node"
    elif [ "$dir" = "$active_dir" ]; then
      printf '%s %s@127.0.0.1\n' "$active_head" "$active_node"
    else
      printf '%s %s@127.0.0.1\n' "$TEST_SOURCE_HEAD" "${MOCK_CANDIDATE_VM_NODE:-$TEST_CANDIDATE_NODE}"
    fi
    exit 0
    ;;
  *": imboy-release-name-collision"*)
    echo NAME_COLLISION_CHECK >>"$MOCK_LOG"
    # Run the actual read-only collision gate against real synthetic metadata.
    root=$(mktemp -d "$MOCK_PROJECT_DIR/collision.XXXXXX") || exit 2
    if [ -n "${MOCK_COLLISION_KIND:-}" ]; then
      dir="$root/imboy-fixture-$TEST_CANDIDATE_NODE"
      mkdir -p "$dir/etc" "$dir/releases/$TEST_VSN"
      case "$MOCK_COLLISION_KIND" in
        same) printf '%s\n' "$TEST_SOURCE_HEAD" >"$dir/etc/source-head" ;;
        prefix) printf '%s\n' "${TEST_SOURCE_HEAD:0:10}000000000000000000000000000000" >"$dir/etc/source-head" ;;
        multiline) printf '%s\n\n' "$TEST_SOURCE_HEAD" >"$dir/etc/source-head" ;;
        *) exit 2 ;;
      esac
      printf '%s\n' "-name $TEST_CANDIDATE_NODE@127.0.0.1" >"$dir/releases/$TEST_VSN/vm.args"
    fi
    cmd="${cmd//\/usr\/local\/imboy-/$root/imboy-}"
    bash -c "$cmd"
    exit
    ;;
  *": imboy-release-effective-runtime"*|*": imboy-stopped-release-runtime"*)
    echo EFFECTIVE_RUNTIME_CHECK >>"$MOCK_LOG"
    [ "${MOCK_EFFECTIVE_RUNTIME_FAIL:-0}" = 0 ]
    exit
    ;;
  *"curl -fsS"*"/readyz"*)
    echo READY_NODE_CHECK >>"$MOCK_LOG"
    if [ "${MOCK_ROLLBACK:-0}" = 1 ]; then
      actual=$TEST_ACTIVE_NODE
    elif grep -qx DAEMON "$MOCK_LOG" || [ "$active_dir" = "$candidate_dir" ]; then
      actual=$TEST_CANDIDATE_NODE
    else
      actual=$active_node
    fi
    printf '{"status":"ok","node":"%s@127.0.0.1"}\n' "${MOCK_READY_WRONG_NODE:-$actual}"
    exit 0
    ;;
  *": imboy-active-rpc-node"*)
    printf "'%s'\n" "${MOCK_RPC_NODE_FULL:-$active_node@127.0.0.1}"
    exit 0
    ;;
  *"mindepth 1 -type d 2>/dev/null | sort -V"*)
    # 恢复点守卫：定位被拉起目录的版本目录（桩返回该目录自己的 $TEST_VSN）。
    dir=$(printf '%s\n' "$cmd" | sed -n "s/.*find '\([^']*\)'.*/\1/p")
    printf '%s\n' "$dir/releases/$TEST_VSN"
    exit 0
    ;;
  *": imboy-journal-store-gate"*)
    # 续跑前核对 Journal 落盘成员身份（只读）：默认与候选节点名一致；旋钮打开时报不一致。
    echo STORE_GATE >>"$MOCK_LOG"
    printf '%s\n' CONFIG_KEYS_OK
    if [ -n "${MOCK_JOURNAL_STORE_FAIL:-}" ]; then
      printf '%s\n' 'BOOT_CONFIG=FAIL journal_member_node_mismatch persisted '"$TEST_ACTIVE_NODE"'@127.0.0.1 candidate '"$TEST_CANDIDATE_NODE"'@127.0.0.1'
    else
      printf '%s\n' 'BOOT_CONFIG=PASS mode=single' "JOURNAL_STORE=BOUND node=$TEST_CANDIDATE_NODE@127.0.0.1"
    fi
    exit 0
    ;;
  *": imboy-recovery-point-guard"*)
    # 恢复点守卫（txn/身份两点）：默认 PASS；旋钮注入未完成事务或名字不一致。
    if [ "${MOCK_RECOVERY_TXN_FAIL:-0}" = 1 ]; then
      printf '%s\n' CONFIG_KEYS_OK 'BOOT_CONFIG=FAIL journal_rekey_txn_incomplete lock_present'         'journal_data_dir=/var/lib/imboy/journal' 'JOURNAL_STORE=REKEY_TXN_PENDING'
    elif [ "${MOCK_RECOVERY_NAME_MISMATCH:-0}" = 1 ]; then
      printf '%s\n' CONFIG_KEYS_OK         'BOOT_CONFIG=FAIL journal_member_node_mismatch persisted '"$TEST_ACTIVE_NODE"'@127.0.0.1 candidate prod_other@127.0.0.1'
    else
      printf '%s\n' CONFIG_KEYS_OK 'BOOT_CONFIG=PASS mode=single'         'journal_data_dir=/var/lib/imboy/journal' "JOURNAL_STORE=BOUND node=$TEST_CANDIDATE_NODE@127.0.0.1"
    fi
    exit 0
    ;;
  *": imboy-post-rekey-strict-gate"*)
    # 重签后、启动前的严格复核（不带 --rekey-pending）：桩返回候选同名 BOUND PASS。
    candidate=$(printf '%s\n' "$cmd" | sed -n "s/.*--node-name '\([^']*\)'.*/\1/p" | head -1)
    printf '%s\n' CONFIG_KEYS_OK 'BOOT_CONFIG=PASS mode=single' \
      'journal_data_dir=/var/lib/imboy/journal' "JOURNAL_STORE=BOUND node=$candidate"
    exit 0
    ;;
  *validate_boot_config.escript*)
    # 启动前守卫（boot_guard_run）：默认落盘 BOUND + release=60/on_disk=58（C 类升级，
    # 需要升级前备份）；旋钮可模拟同版本（A/B）、全新 store、fail-closed 判定行。
    echo BOOT_GUARD >>"$MOCK_LOG"
    printf '%s\n' CONFIG_KEYS_OK
    if [ -n "${MOCK_JOURNAL_GUARD_FAIL:-}" ]; then
      printf '%s\n' "$MOCK_JOURNAL_GUARD_FAIL"
      exit 1
    fi
    printf '%s\n' 'BOOT_CONFIG=PASS mode=single'
    printf 'journal_data_dir=%s\n' "${MOCK_JOURNAL_DIR:-/var/lib/imboy/journal}"
    [ -z "${MOCK_JOURNAL_STORE_LINE:-}" ] || printf '%s\n' "$MOCK_JOURNAL_STORE_LINE"
    [ -z "${MOCK_JOURNAL_MV_LINE:-}" ] || printf '%s\n' "$MOCK_JOURNAL_MV_LINE"
    exit 0
    ;;
  *": imboy-journal-preupgrade-backup"*)
    # 备份遥控命令：记录事件并按旋钮返回成功/失败判定行（不真正复制数据）。
    echo JOURNAL_BACKUP >>"$MOCK_LOG"
    if [ "${MOCK_JOURNAL_BACKUP_FAIL:-0}" = 1 ]; then
      exit 1
    fi
    printf '%s\n' "${MOCK_JOURNAL_BACKUP_OUT:-journal_backup=/var/lib/imboy/journal.preupgrade-20261216T000000Z machine_version=58 file_count=1 total_bytes=10 manifest=preupgrade-manifest.json}"
    exit 0
    ;;
  *": imboy-journal-postupgrade-baseline"*)
    # S6：升级后基线记录（候选健康就绪、切流前）；默认成功。
    echo POSTUPGRADE_BASELINE >>"$MOCK_LOG"
    if [ "${MOCK_POSTUPGRADE_BASELINE_FAIL:-0}" = 1 ]; then
      exit 1
    fi
    printf '%s\n' "${MOCK_POSTUPGRADE_BASELINE_OUT:-POSTUPGRADE_BASELINE_WRITE=ok path=/var/lib/imboy/journal.postupgrade-baseline-20261216T000000Z.json business_entries=1 business_log_sha256=abc ignored_internal=1 max_log_index=1}"
    exit 0
    ;;
  *journal_machine_version.escript*store*)
    printf '%s\n' "${MOCK_RB_MV_STORE:-}"
    exit 0
    ;;
  *journal_machine_version.escript*release*)
    printf '%s\n' "${MOCK_RB_MV_REL:-}"
    exit 0
    ;;
  *"ls -dt"*".preupgrade-"*)
    [ -z "${MOCK_RB_BACKUP:-}" ] || printf '%s\n' "$MOCK_RB_BACKUP"
    exit 0
    ;;
  *journal_backup_manifest.escript*verify-baseline*)
    printf '%s\n' "${MOCK_RB_BASELINE_OUT:-POSTUPGRADE_BASELINE=UNCHANGED business_entries=1 business_log_sha256=abc}"
    exit 0
    ;;
  *journal_backup_manifest.escript*verify*)
    printf '%s\n' "${MOCK_RB_MANIFEST_OUT:-BACKUP_MANIFEST=OK file_count=1 total_bytes=10 compat=none}"
    exit 0
    ;;
  *"journal_restore=ok"*)
    echo ROLLBACK_RESTORE >>"$MOCK_LOG"
    printf '%s\n' "journal_restore=ok backup='${MOCK_RB_BACKUP:-}' kept=${MOCK_RB_JDIR:-/var/lib/imboy/journal}.postupgrade-test"
    exit 0
    ;;
  *journal_node_rekey.escript*" apply "*|*journal_node_rekey.escript*" resume "*)
    echo JOURNAL_REKEY_MUTATION >>"$MOCK_LOG"
    exit 0
    ;;
  *journal_node_rekey.escript*status*)
    printf '%s\n' "${MOCK_REKEY_TXN:-NONE}"
    exit 0
    ;;
  *": imboy-offline-reader-proof-clear"*)
    rm -f -- "$MOCK_LOG.reader"
    exit 0
    ;;
  *": imboy-offline-reader-proof-read"*)
    [ -s "$MOCK_LOG.reader" ] && cat "$MOCK_LOG.reader"
    exit
    ;;
  *": imboy-offline-reader-proof-write"*)
    payload=${cmd#*"printf '%s\n' '"}
    payload=${payload%%"'"*}
    [[ "$payload" =~ ^[0-9a-f]{64}\| ]] || exit 1
    printf '%s\n' "$payload" >"$MOCK_LOG.reader"
    echo OFFLINE_READER_PROOF_WRITE >>"$MOCK_LOG"
    exit 0
    ;;
  *": imboy-offline-state"*)
    if [ -f "$MOCK_LOG.upgrade" ]; then cat "$MOCK_LOG.upgrade"; fi
    exit 0
    ;;
  *"IMBOY_OFFLINE_CANDIDATE="*)
    case "$cmd" in
      *"IMBOY_OFFLINE_PHASE='probe'"*)
        echo DB_PROBE >>"$MOCK_LOG"
        [ "${MOCK_FAIL_AT:-}" != offline_probe ] ;;
      *"IMBOY_OFFLINE_PHASE='migrate'"*)
        echo DB_BACKUP >>"$MOCK_LOG"
        [ "${MOCK_FAIL_AT:-}" != offline_backup ] || exit 1
        key=${cmd#*"IMBOY_OFFLINE_KEY='"}; printf '%s\n' "${key%%\'*}" >"$MOCK_LOG.upgrade"
        echo OFFLINE_MIGRATE >>"$MOCK_LOG"
        [ "${MOCK_FAIL_AT:-}" != offline_migrate ] ;;
      *"IMBOY_OFFLINE_PHASE='verify'"*) echo DB_VERIFY >>"$MOCK_LOG" ;;
      *) exit 2 ;;
    esac
    exit
    ;;
  *"flock -n '/srv/imboy/.imboy-offline-upgrade.lock' test ! -e"*)
    [ ! -e "$MOCK_LOG.upgrade" ]
    exit
    ;;
  *"rm -- '/srv/imboy/.imboy-offline-upgrade'"*)
    rm -- "$MOCK_LOG.upgrade"
    rm -f -- "$MOCK_LOG.reader"
    exit
    ;;
  *": imboy-deploy-lock"*)
    cmd="${cmd//\/srv\/imboy/$MOCK_PROJECT_DIR}"
    cmd="${cmd//\/www\/wwwroot\/imboy-api/$MOCK_PROJECT_DIR}"
    printf() {
      if [ "$1" = 'LOCKED\n' ]; then echo LOCK_ACQUIRED >>"$MOCK_LOG"; fi
      builtin printf "$@"
      if [ "${MOCK_FAIL_AT:-}" = lock_drop ]; then exit 0; fi
    }
    export -f printf
    # 真实执行锁协议；只有路径和 SSH 被替换，flock 使用内核锁。
    bash -c "trap 'echo LOCK_RELEASED >>\"\$MOCK_LOG\"' EXIT; $cmd"
    exit
    ;;
  *"mktemp -d '/srv/imboy/_rel/deploy."*)
    if [ "${MOCK_FAIL_AT:-}" = build_dir ]; then echo /etc/foreign; exit 0; fi
    echo /srv/imboy/_rel/deploy.fixture
    exit 0
    ;;
  *": imboy-prod-relx-config-guard"*)
    echo RELX_GUARD >>"$MOCK_LOG"
    [ "${MOCK_FAIL_AT:-}" != relx_mismatch ] || exit 2
    [[ "$cmd" = *"--verify-relx '$TEST_VSN' '$TEST_SOURCE_RELX_SHA' '/srv/imboy/_rel/deploy.fixture/relx.checked.config'"* ]] || exit 2
    printf 'relxpro.config %s\n' "$TEST_EFFECTIVE_RELX_SHA"
    exit 0
    ;;
  *"make rel RELX_TAR=0 RELX_OUTPUT_DIR="*)
    [[ "$cmd" = *"RELX_CONFIG='/srv/imboy/_rel/deploy.fixture/relx.checked.config'"* ]] || exit 2
    [[ "$cmd" = *"RELX_CONFIG_SCRIPT='/srv/imboy/_rel/deploy.fixture/relx.disabled.script'"* ]] || exit 2
    echo BUILD >>"$MOCK_LOG"
    if [ "${MOCK_FAIL_AT:-}" = hold_build ]; then
      echo "$PPID" >"$MOCK_LOG.deploy-pid"
      for ((i=0; i<100; i++)); do
        [ ! -f "$MOCK_LOG.unblock" ] || break
        sleep 0.05
      done
    fi
    [ "${MOCK_FAIL_AT:-}" != build ] || exit 1
    release="$MOCK_PROJECT_DIR/_rel/deploy.fixture/imboy"
    mkdir -p "$release/bin" "$release/releases/$TEST_VSN" "$release/erts-fixture/bin"
    printf '#!/bin/sh\nexit 0\n' >"$release/bin/imboy"
    chmod +x "$release/bin/imboy"
    echo runtime >"$release/erts-fixture/bin/beam.smp"
    echo '[{imboy, [{http_port, 9800}]}].' >"$release/releases/$TEST_VSN/sys.config"
    exit 0
    ;;
  *"cp -a '/srv/imboy/_rel/deploy.fixture/imboy/.'"*)
    echo INSTALL >>"$MOCK_LOG"
    [ "${MOCK_FAIL_AT:-}" != install ] || exit 1
    # Assert the real installer records both exact digests even though its
    # Linux-only configuration commands below are outside this local mock.
    [[ "$cmd" = *"'$TEST_SOURCE_RELX_SHA source:relx.config' '$TEST_EFFECTIVE_RELX_SHA effective:relxpro.config'"*"/etc/release-relx-inputs.sha256'"* ]] || exit 2
    echo RELX_PROVENANCE >>"$MOCK_LOG"
    # 真正执行安装前置校验与复制，只截去随后的 Linux 配置命令。
    cmd="${cmd%%REL_VSN_DIR=*}"
    cmd="${cmd//\/srv\/imboy/$MOCK_PROJECT_DIR}"
    cmd="${cmd//\/usr\/local\/imboy-/$MOCK_PROJECT_DIR/install-}"
    bash -c "$cmd"
    exit
    ;;
  *"imboy-tsid-runtime-identity"*)
    [ "${MOCK_FAIL_AT:-}" != tsid_runtime ] || exit 1
    if [ -n "${MOCK_TSID_RUNTIME_IDENTITY:-}" ]; then printf '%s\n' "$MOCK_TSID_RUNTIME_IDENTITY"
    elif [ "${MOCK_CURRENT_COLOR:-blue}" = green ] || [ "${MOCK_NGINX_COLOR:-}" = green ]; then echo '{1,2,3}'
    else echo '{1,1,3}'; fi
    exit 0
    ;;
  *"imboy-tsid-stored-identity"*)
    [ "${MOCK_FAIL_AT:-}" != tsid_stored ] || exit 1
    if [ -n "${MOCK_TSID_STORED_IDENTITY:-}" ]; then printf '%s\n' "$MOCK_TSID_STORED_IDENTITY"
    else echo '{1,2,3}'; fi
    exit 0
    ;;
  *"imboy-tsid-persist-identity"*)
    [ "${MOCK_FAIL_AT:-}" != tsid_persist ] || exit 1
    identity=$(printf '%s\n' "$cmd" | sed -n 's/^    # identity://p')
    printf 'TSID_PERSISTED %s\n' "$identity" >>"$MOCK_LOG"
    exit 0
    ;;
  *"cd '/srv/imboy' && git rev-parse --verify HEAD^{commit}"*)
    printf '%s\n' "${MOCK_REMOTE_SOURCE_HEAD:-$TEST_SOURCE_HEAD}"
    exit 0
    ;;
  *"git show '$TEST_SOURCE_HEAD:relx.config'"*)
    printf '%s\n' "$TEST_SOURCE_RELX_SHA"
    exit 0
    ;;
  *"git status --porcelain --untracked-files=normal"*)
    [ "${MOCK_REMOTE_DIRTY:-0}" = 0 ]
    exit
    ;;
  *"head -n1 '/srv/imboy/VERSION'"*)
    printf '%s\n' "$TEST_VSN"
    exit 0
    ;;
  *": imboy-pin-release"*|*": imboy-find-release"*)
    if [[ "$cmd" = *": imboy-pin-release"* ]]; then
      [ "${MOCK_FAIL_AT:-}" != pin_failed ] || exit 2
    else
      [ "${MOCK_FAIL_AT:-}" != ambiguous_slot ] || exit 2
      [ "${MOCK_FIND_RELEASE_FAIL:-0}" != 1 ] || exit 0
      printf '%s\n' "${MOCK_ACTIVE_RELEASE_DIR:-$TEST_ACTIVE_DIR}"
    fi
    exit 0
    ;;
  *": imboy-candidate-timeout-preflight"*)
    [ "${MOCK_FAIL_AT:-}" != missing_launch_timeout ] || exit 2
    printf '%s\n' gnu
    exit 0
    ;;
  *": imboy-candidate-binding"*)
    case "${MOCK_FAIL_AT:-}" in
      launch_unknown|launch_no_attempt) grep -qx DAEMON "$MOCK_LOG" && exit 2 ;;
    esac
    printf '%s\n' 0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef
    exit 0
    ;;
  *": imboy-bounded-launch"*)
    printf '%s\n' "$cmd" | sed -n "s/.*HTTP_PORT='\\([0-9]*\\)'.*/\\1/p" | head -1 >"$MOCK_LOG.candidate"
    printf '%s\n' DAEMON >>"$MOCK_LOG"
    case "${MOCK_FAIL_AT:-}" in launch_timeout|launch_unknown|launch_no_attempt) exit 124 ;; esac
    case "$cmd" in
      *"IMBOY_AUTO_MIGRATE='true'"*) printf '%s\n' AUTO_TRUE >>"$MOCK_LOG" ;;
      *) printf '%s\n' AUTO_FALSE >>"$MOCK_LOG" ;;
    esac
    case "$cmd" in
      *"IMBOY_E2EE_MODE='required'"*) printf '%s\n' E2EE_REQUIRED >>"$MOCK_LOG" ;;
      *"IMBOY_E2EE_MODE='disabled'"*) printf '%s\n' E2EE_DISABLED >>"$MOCK_LOG" ;;
    esac
    case "$cmd" in
      *"IMBOY_FEATURE_E2EE='false'"*) printf '%s\n' FEATURE_E2EE_OFF >>"$MOCK_LOG" ;;
      *"IMBOY_FEATURE_E2EE='true'"*) printf '%s\n' FEATURE_E2EE_ON >>"$MOCK_LOG" ;;
    esac
    case "$cmd" in
      *"IMBOY_TEXTGUARD_MODE='legacy'"*) printf '%s\n' TEXTGUARD_OFF >>"$MOCK_LOG" ;;
      *"IMBOY_TEXTGUARD_MODE='rust'"*) printf '%s\n' TEXTGUARD_RUST >>"$MOCK_LOG" ;;
    esac
    case "$cmd" in
      *"IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES="*) printf '%s\n' PLUGIN_KEY_CONFIGURED >>"$MOCK_LOG" ;;
    esac
    case "$cmd" in
      *"IMBOY_TSID_DC_BITS="*"IMBOY_TSID_NODE_ID='1'"*) printf '%s\n' TSID_BLUE_CONFIGURED >>"$MOCK_LOG" ;;
      *"IMBOY_TSID_DC_BITS="*"IMBOY_TSID_NODE_ID='2'"*) printf '%s\n' TSID_GREEN_CONFIGURED >>"$MOCK_LOG" ;;
    esac
    case "$cmd" in
      *"IMBOY_TSID_DC_BITS='2'"*"IMBOY_TSID_NODE_ID='255'"*) printf '%s\n' TSID_WIDE_NODE_CONFIGURED >>"$MOCK_LOG" ;;
    esac
    exit 0
    ;;

  *"sed -n 's/^-name"*)
    # 活动槽 release 的 vm.args 节点名（同源码续跑是否复用活动目录的判据）：
    printf '%s\n' "$active_node@127.0.0.1"
    exit 0
    ;;
  *"/etc/source-head"*)
    [ "${MOCK_SOURCE_HEAD_MATCH:-1}" = 1 ]
    exit
    ;;
  *"BLUE_UPSTREAM="*"GREEN_UPSTREAM="*)
    [ "${MOCK_FAIL_AT:-}" != "rollback_unknown" ] || exit 2
    printf '%s\n' "${MOCK_NGINX_COLOR:-green}"
    exit 0
    ;;
  *"PORTS="*"sed -nE"*"server[[:space:]]"*)
    [ "${MOCK_FAIL_AT:-}" != "rollback_unknown" ] || exit 2
    [ "${MOCK_FAIL_AT:-}" != "discovery_tool" ] || exit 2
    if [[ "${MOCK_FAIL_AT:-}" = reader_* ]] && grep -qx SWITCH "$MOCK_LOG"; then
      cat "$MOCK_LOG.candidate"
      exit 0
    fi
    if [ -n "${MOCK_NGINX_PORT:-}" ]; then
      printf '%s\n' "$MOCK_NGINX_PORT"
    elif [ -n "${MOCK_NGINX_COLOR:-}" ]; then
      case "$MOCK_NGINX_COLOR" in blue) echo 9800 ;; green) echo 9801 ;; *) echo "$MOCK_NGINX_COLOR" ;; esac
    else
      case "${MOCK_CURRENT_COLOR:-blue}" in blue) echo 9800 ;; green) echo 9801 ;; none) echo 9800 ;; legacy) echo 9802 ;; esac
    fi
    exit 0
    ;;
  *"! ss -tlnH"*"grep -q ."*)
    exit 0
    ;;
  *"ss -tlnH"*"grep -q ."*)
    [ "${MOCK_CURRENT_COLOR:-blue}" != none ]
    exit
    ;;
  *"BLUE_STATE="*"GREEN_STATE="*)
    [ "${MOCK_FAIL_AT:-}" != "discovery_tool" ] || exit 2
    printf '%s\n' "${MOCK_CURRENT_COLOR:-blue}"
    exit 0
    ;;
  *": imboy-enumerate-candidate"*)
    [ "${MOCK_FAIL_AT:-}" != enumerate_target ] || exit 2
    exit 0
    ;;
  *"[ -d '/usr/local/imboy-"*)
    [ "${MOCK_RELEASE_EXISTS:-0}" = 1 ]
    exit
    ;;
  *"rm -rf -- '/usr/local/imboy-"*)
    printf '%s\n' CLEAN_FAILED_RELEASE >>"$MOCK_LOG"
    exit 0
    ;;
  *"OLD_PID="*)
    printf '%s\n' "$TEST_ACTIVE_DIR"
    exit 0
    ;;
  *"PID="*"lsof -ti:"*"/proc/"*)
    if [ "${MOCK_PORT_DIR_RECHECK_MISMATCH:-0}" = 1 ]; then
      calls=$(cat "$MOCK_LOG.portdir" 2>/dev/null || echo 0)
      calls=$((calls + 1))
      printf '%s\n' "$calls" >"$MOCK_LOG.portdir"
      if [ "$calls" -gt 1 ]; then
        printf '/usr/local/imboy-0.9.0-different-root\n'
        exit 0
      fi
    fi
    if [ "${MOCK_ROLLBACK:-0}" = 1 ] && [[ "$cmd" == *'lsof -ti:9801 '* ]]; then
      [ "${MOCK_RB_NO_OWNER:-0}" = 0 ] || exit 2
      printf '/usr/local/imboy-1.0.0-running\n'
    elif [ "${MOCK_ROLLBACK:-0}" = 0 ] && grep -qx DAEMON "$MOCK_LOG" &&
      [[ "$cmd" == *"lsof -ti:$(cat "$MOCK_LOG.candidate") "* ]]; then
      printf '%s\n' "$candidate_dir"
    else
      printf '%s\n' "${MOCK_ACTIVE_RELEASE_DIR:-$TEST_ACTIVE_DIR}"
    fi
    exit 0
    ;;
  *"date +%s%3N"*)
    printf '%s\n' 1790791200000
    exit 0
    ;;
  *"version IN (108,109,110,111,112) AND dirty = true"*)
    printf '%s\n' "${MOCK_BOUNDARY_DIRTY:-0}"
    exit 0
    ;;
  *"FROM public.msg_store_staging s"*)
    printf '%s\n' BOUNDARY_BACKLOG >>"$MOCK_LOG"
    printf '%s\n' "${MOCK_BOUNDARY_BACKLOG_READY:-1}"
    exit 0
    ;;
  *"to_regclass('public.msg_c2g_recipient_snapshot')"*)
    probe_count="$(grep -c -x BOUNDARY_STRUCTURE "$MOCK_LOG" 2>/dev/null || true)"
    printf '%s\n' BOUNDARY_STRUCTURE >>"$MOCK_LOG"
    if [ "$probe_count" -gt 0 ] && [ -n "${MOCK_BOUNDARY_FINAL_READY:-}" ]; then
      printf '%s\n' "$MOCK_BOUNDARY_FINAL_READY"
    elif [ "${MOCK_ATTESTATION_SCHEMA_READY:-1}" != 1 ]; then
      printf '%s\n' 0
    elif [ "${MOCK_BOUNDARY_READY:-1}" = 0 ] && grep -q -x AUTO_TRUE "$MOCK_LOG"; then
      printf '%s\n' 1
    else
      printf '%s\n' "${MOCK_BOUNDARY_READY:-1}"
    fi
    exit 0
    ;;
  *"e2ee_group_session_attestation_pkey"*)
    printf '%s\n' "${MOCK_ATTESTATION_SCHEMA_READY:-1}"
    exit 0
    ;;
  *"test -f '/srv/imboy/.deploy-c2g-boundary-v109-ready'"*)
    [ "${MOCK_MARKER_READY:-1}" = 1 ]
    exit
    ;;
  *"test -f '/srv/imboy/priv/migrations/"*)
    [ "${MOCK_FAIL_AT:-}" != "required_probe" ] || exit 255
    exit 0
    ;;
  *": > '/srv/imboy/.deploy-c2g-boundary-v109-ready'"*)
    printf '%s\n' CUTOVER_MARKER >>"$MOCK_LOG"
    exit 0
    ;;
  *"docker exec -i"*"00000064_msg_store_sender_did.up.sql"*)
    printf '%s\n' EXPAND >>"$MOCK_LOG"
    [ "${MOCK_FAIL_AT:-}" != "expand" ]
    exit
    ;;
  *"cd '$TEST_ACTIVE_DIR'"*"bin/imboy daemon"*)
    printf '%s\n' RECOVER_OLD >>"$MOCK_LOG"
    case "$cmd" in
      *"IMBOY_TSID_DC_ID='1' IMBOY_TSID_NODE_ID='2' IMBOY_TSID_DC_BITS='3'"*) printf '%s\n' RECOVER_TSID_1_2_3 >>"$MOCK_LOG" ;;
    esac
    exit 0
    ;;
  *"db c2g-reader-probe"*)
    OLD_FP=$(printf '%064d' 0 | tr 0 a)
    NEW_FP=$(printf '%064d' 0 | tr 0 b)
    DIGEST=$(printf '%064d' 0 | tr 0 c)
    case "${MOCK_FAIL_AT:-}" in
      reader_v68_local)
        if [[ "$cmd" == *"IMBOY_CTL_NODE='$TEST_ACTIVE_NODE@127.0.0.1'"* ]]; then
          echo READER_V68_DENIED >>"$MOCK_LOG"
          echo 'C2G_READER_FLOOR=HOLD (local schema5 requires explicit V68 deployment controller)' >&2
          exit 1
        fi
        echo C2G_READER_MODE=local
        ;;
      reader_local_legacy)
        if [[ "$cmd" == *"IMBOY_CTL_NODE='$TEST_ACTIVE_NODE@127.0.0.1'"* ]]; then
          ! grep -qx STOP "$MOCK_LOG" || exit 1
          echo READER_OLD_LOCAL_PROBE >>"$MOCK_LOG"
        fi
        echo C2G_READER_MODE=local
        ;;
      reader_legacy_success|reader_same_cert|reader_missing_admin|reader_bad_drain|reader_auth_fail)
        if [[ "$cmd" == *"IMBOY_CTL_NODE='$TEST_ACTIVE_NODE@127.0.0.1'"* ]]; then
          ! grep -qx STOP "$MOCK_LOG" || exit 1
          echo READER_OLD_PROBE >>"$MOCK_LOG"
          echo C2G_READER_MODE=legacy_remote
        else
          [ "${MOCK_FAIL_AT:-}" != reader_same_cert ] || NEW_FP="$OLD_FP"
          if grep -qx READER_FIRST "$MOCK_LOG"; then state=active:1; else state=legacy; fi
          printf 'C2G_READER_BINDING=%s|%s|%s\n' "$NEW_FP" "$DIGEST" "$state"
        fi
        ;;
      reader_rollover)
        if [[ "$cmd" == *"IMBOY_CTL_NODE='$TEST_ACTIVE_NODE@127.0.0.1'"* ]]; then
          printf 'C2G_READER_BINDING=%s|%s|active:1\n' "$OLD_FP" "$DIGEST"
        else
          if grep -qx READER_RETIRE "$MOCK_LOG"; then state=active:3
          elif grep -qx READER_ADD "$MOCK_LOG"; then state=active:2
          else state=inactive:1; fi
          printf 'C2G_READER_BINDING=%s|%s|%s\n' "$NEW_FP" "$DIGEST" "$state"
        fi
        ;;
      *) echo C2G_READER_MODE=local ;;
    esac
    exit 0
    ;;
  *"db c2g-reader-inventory"*)
    [ "${MOCK_FAIL_AT:-}" != reader_auth_fail ] || exit 1
    OLD_FP=$(printf '%064d' 0 | tr 0 a)
    NEW_FP=$(printf '%064d' 0 | tr 0 b)
    if grep -qx DAEMON "$MOCK_LOG"; then OBS="$OLD_FP,$NEW_FP"; else OBS="$OLD_FP"; fi
    if [ "${MOCK_FAIL_AT:-}" = reader_rollover ]; then
      printf 'C2G_READER_INVENTORY=active|1|%s|%s,%s|%s|-\n' "$OLD_FP" "$OLD_FP" "$NEW_FP" "$OBS"
    else
      printf 'C2G_READER_INVENTORY=legacy|0|-|%s,%s|%s|-\n' "$OLD_FP" "$NEW_FP" "$OBS"
    fi
    exit 0
    ;;
  *"db c2g-reader-transition"*)
    case "$cmd" in
      *"--action 'legacy_first'"*)
        grep -qx STOP "$MOCK_LOG" && grep -qx MIGRATE "$MOCK_LOG" || exit 1
        echo READER_FIRST >>"$MOCK_LOG"; epoch=1 ;;
      *"--action 'compatible_add'"*)
        ! grep -qx SWITCH "$MOCK_LOG" || exit 1
        echo READER_ADD >>"$MOCK_LOG"; epoch=2 ;;
      *"--action 'compatible_retire'"*)
        grep -qx STOP "$MOCK_LOG" && grep -qx MIGRATE "$MOCK_LOG" || exit 1
        echo READER_RETIRE >>"$MOCK_LOG"; epoch=3 ;;
      *) exit 1 ;;
    esac
    printf 'C2G_READER_FLOOR=COMMITTED|%s|%064d\n' "$epoch" 0
    exit 0
    ;;
  *"db pg30-pretraffic-check"*)
    echo PG30_PREFLIGHT >>"$MOCK_LOG"
    [ "${MOCK_FAIL_AT:-}" != "pg30_pretraffic" ]
    exit
    ;;
  *"curl --silent --show-error --max-time 4 -i"*"/healthz"*)
    printf 'HTTP/1.1 200 OK\r\nx-imboy-journal-group-control: 40\r\n'
    case "${MOCK_FAIL_AT:-}" in
      c2g_reader_missing|c2g_reader_old)
        # rollback tests use green (9801) as current; only the blue target
        # loses compatibility. A healthy active reader still advertises 4.
        if [[ "$cmd" == *":9801/healthz"* ]]; then
          printf 'x-imboy-c2g-attachment-reader: 4\r\n'
        elif [ "${MOCK_FAIL_AT:-}" = c2g_reader_old ]; then
          printf 'x-imboy-c2g-attachment-reader: 3\r\n'
        fi
        ;;
      *) printf 'x-imboy-c2g-attachment-reader: 4\r\n' ;;
    esac
    if [ "${MOCK_FAIL_AT:-}" != "old_s2c_archive" ]; then
      printf 'x-imboy-s2c-archive-contract: 1\r\n'
    fi
    printf '\r\n{"status":"ok"}\n'
    exit 0
    ;;
  *"curl -fsS"*"/healthz"*)
    if [[ "$cmd" == *"RECOVERY_HEALTH=1"* ]]; then
      printf '%s\n' RECOVERY_HEALTH >>"$MOCK_LOG"
      [ "${MOCK_RECOVERY_FAIL:-0}" != 1 ]
      exit
    fi
    [ "${MOCK_FAIL_AT:-}" != "health" ] \
      && [ "${MOCK_FAIL_AT:-}" != "rollback_health" ]
    exit
    ;;
  *": imboy-nginx-rollback"*)
    case "$cmd" in
      *"/etc/nginx/imboy.conf"*"/etc/nginx/prodadm.conf"*"/etc/nginx/cs.conf"*) ;;
      *) exit 9 ;;
    esac
    printf '%s\n' ROLLBACK >>"$MOCK_LOG"
    [ "${MOCK_FAIL_AT:-}" != "rollback_sed" ] || exit 1
    if [ "${MOCK_FAIL_AT:-}" = "rollback_reload" ]; then
      exit 1
    fi
    case "${MOCK_NGINX_COLOR:-green}" in
      green) case "$cmd" in *"9801;|server 127.0.0.1:9800;"*) exit 0 ;; *) exit 1 ;; esac ;;
      blue)  case "$cmd" in *"9800;|server 127.0.0.1:9801;"*) exit 0 ;; *) exit 1 ;; esac ;;
    esac
    ;;
  *": imboy-nginx-cutover"*)
    case "$cmd" in
      *"/etc/nginx/imboy.conf"*"/etc/nginx/prodadm.conf"*"/etc/nginx/cs.conf"*) ;;
      *) exit 9 ;;
    esac
    printf '%s\n' SWITCH >>"$MOCK_LOG"
    exit 0
    ;;
  *"/bin/imboy"*" stop"*)
    if [[ "$cmd" == *"$TEST_CANDIDATE_NODE/bin/imboy' stop"* ]]; then echo STOP_FAILED_BY_NAME >>"$MOCK_LOG"; fi
    printf '%s\n' STOP >>"$MOCK_LOG"
    case "${MOCK_FAIL_AT:-}" in
      stop) exit 1 ;;
      stop_timeout)
        case "$cmd" in *"timeout 20s"*) exit 124 ;; *) exit 0 ;; esac
        ;;
      *) exit 0 ;;
    esac
    ;;
  *": imboy-release-stop"*"for round in TERM KILL CHECK"*)
    printf '%s\n' CLEAN_RELEASE_PROCESSES >>"$MOCK_LOG"
    if [[ "$cmd" == *"$candidate_dir"* ]] && grep -qx DAEMON "$MOCK_LOG"; then
      printf '%s\n' CLEAN_FAILED_CANDIDATE >>"$MOCK_LOG"
    fi
    if [[ "$active_dir" != "$candidate_dir" && "$cmd" == *"= '$active_dir'"* ]]; then
      printf '%s\n' CLEAN_OLD_RELEASE >>"$MOCK_LOG"
    fi
    exit 0
    ;;
  *"LISTENERS="*"ss -tlnH"*)
    case "${MOCK_FAIL_AT:-}" in
      ss_error) exit 2 ;;
      port_open|reader_bad_drain) exit 1 ;;
      *) exit 0 ;;
    esac
    ;;
  *"make ctl ARGS='db migrate'"*)
    printf '%s\n' MIGRATE >>"$MOCK_LOG"
    [ "${MOCK_FAIL_AT:-}" != "migrate" ]
    exit
    ;;
  *)
    exit 0
    ;;
esac
MOCK
chmod +x "$MOCK_BIN/ssh"
# macOS 无 flock CLI：fcntl 使用继承的同一 fd，锁随父 shell 关闭 fd 释放。
cat >"$MOCK_BIN/flock" <<'MOCK'
#!/usr/bin/env python3
import fcntl
import sys
try:
    fcntl.flock(int(sys.argv[-1]), fcntl.LOCK_EX | fcntl.LOCK_NB)
except BlockingIOError:
    sys.exit(75)
MOCK
chmod +x "$MOCK_BIN/flock"
cat >"$MOCK_BIN/git" <<'MOCK'
#!/usr/bin/env bash
set -eu
[ "$#" -ge 3 ] && [ "$1" = -C ] && [ "$2" = "$MOCK_PROJECT_DIR" ] || exit 97
shift 2
case "$*" in
  'rev-parse --verify HEAD^{commit}')
    printf '%s\n' "${MOCK_LOCAL_HEAD:-$TEST_SOURCE_HEAD}"
    ;;
  "archive $TEST_SOURCE_HEAD")
    echo GIT_ARCHIVE >>"$MOCK_LOG"
    tar -C "$MOCK_PROJECT_DIR/immutable-source" -cf - .
    ;;
  "cat-file -e $TEST_ACTIVE_HEAD^{commit}")
    [ "${MOCK_GIT_ACTIVE_HEAD_MISSING:-0}" != 1 ]
    ;;
  rev-parse\ --verify\ --quiet\ *^{commit})
    [ "${MOCK_NODE_ORIGIN_UNKNOWN:-0}" != 1 ] || exit 1
    printf '%s\n' "${MOCK_NODE_ORIGIN_SHA:-a833bb49fb55c8c50107f93e5b7409db0f776935}"
    ;;
  merge-base\ --is-ancestor\ *" $TEST_ACTIVE_HEAD")
    [ "${MOCK_ORIGIN_NOT_ANCESTOR:-0}" != 1 ]
    ;;
  merge-base\ --is-ancestor\ *" $TEST_SOURCE_HEAD")
    [ "${MOCK_ACTIVE_NOT_ANCESTOR:-0}" != 1 ]
    ;;
  *) exit 97 ;;
esac
MOCK
chmod +x "$MOCK_BIN/git"
mkdir -p "$MOCK_PROJECT_DIR/immutable-source/priv/migrations"
cp relx.config "$MOCK_PROJECT_DIR/immutable-source/relx.config"
TEST_SOURCE_RELX_SHA="$(shasum -a 256 "$MOCK_PROJECT_DIR/immutable-source/relx.config" | awk '{print $1}')"
TEST_EFFECTIVE_RELX_SHA="$(printf '%% independent host relx fixture\n' | shasum -a 256 | awk '{print $1}')"
export TEST_SOURCE_RELX_SHA TEST_EFFECTIVE_RELX_SHA
printf '%s\n' "$TEST_SOURCE_HEAD" >"$MOCK_PROJECT_DIR/immutable-source/source.fixture"
cat >"$MOCK_BIN/rsync" <<'MOCK'
#!/usr/bin/env bash
set -eu
src='' dst=''
for arg in "$@"; do src="$dst"; dst="$arg"; done
# This mock only accepts a committed synthetic snapshot, never the checkout.
[ "$dst" = tester@example.invalid:/srv/imboy/ ] && [ "$src" != "$MOCK_PROJECT_DIR/" ] || exit 97
[ "$(cat "$src/source.fixture")" = "$TEST_SOURCE_HEAD" ] && [ ! -e "$src/worktree-only.fixture" ] || exit 97
[ "$(shasum -a 256 "$src/relx.config" | awk '{print $1}')" = "$TEST_SOURCE_RELX_SHA" ] || exit 97
echo IMMUTABLE_SOURCE_SYNC >>"$MOCK_LOG"
MOCK
chmod +x "$MOCK_BIN/rsync"
: >"$MOCK_PROJECT_DIR/worktree-only.fixture"
for command in scp sftp docker curl; do
  printf '#!/usr/bin/env bash\necho "UNEXPECTED_EXTERNAL_COMMAND %s" >>"$MOCK_LOG"\nexit 97\n' "$command" >"$MOCK_BIN/$command"
  chmod +x "$MOCK_BIN/$command"
done

PASS=0
FAIL=0

ok() {
  PASS=$((PASS + 1))
  echo "  PASS $1"
}

bad() {
  FAIL=$((FAIL + 1))
  echo "  FAIL $1: ${2:-<无详情>}"
}

run_deploy() {
  local fail_at="$1" current_color="$2"
  local -a expand_env=(
    "IMBOY_DEPLOY_EXPAND_MIGRATIONS=${TEST_EXPAND_MIGRATIONS-00000064_msg_store_sender_did.up.sql 00000108_group_attachment_anchor.up.sql 00000109_c2g_timeline_generation_boundary.up.sql 00000111_c2g_request_recipient_boundary.up.sql 00000112_e2ee_group_session_attestation.up.sql}"
  )
  shift 2
  local store_line journal_active_node="${MOCK_ACTIVE_NODE:-$TEST_ACTIVE_NODE}"
  if [ "${MOCK_ACTIVE_RELEASE_DIR:-$TEST_ACTIVE_DIR}" = "$TEST_CANDIDATE_DIR" ]; then
    journal_active_node="${MOCK_ACTIVE_NODE:-$TEST_CANDIDATE_NODE}"
  fi
  case " $* " in
    *" --offline "*)
      store_line="JOURNAL_STORE=REKEY_REQUIRED persisted=$journal_active_node@127.0.0.1 candidate=$TEST_CANDIDATE_NODE@127.0.0.1"
      if [ "$journal_active_node" = "$TEST_CANDIDATE_NODE" ]; then
        store_line="JOURNAL_STORE=BOUND node=$TEST_CANDIDATE_NODE@127.0.0.1"
      fi
      ;;
    *) store_line='JOURNAL_STORE=NEW data_dir=/var/lib/imboy/journal' ;;
  esac
  : >"$MOCK_LOG"
  rm -f -- "$MOCK_LOG.portdir"
  if [ "${TEST_UNSET_EXPAND_MIGRATIONS:-0}" -eq 1 ]; then
    expand_env=(-u IMBOY_DEPLOY_EXPAND_MIGRATIONS)
  fi
  env \
    "${expand_env[@]}" \
    PATH="$MOCK_BIN:$PATH" \
    MOCK_LOG="$MOCK_LOG" \
    MOCK_FAIL_AT="$fail_at" \
    MOCK_TSID_RUNTIME_IDENTITY="${MOCK_TSID_RUNTIME_IDENTITY:-}" \
    MOCK_TSID_STORED_IDENTITY="${MOCK_TSID_STORED_IDENTITY:-}" \
    MOCK_NGINX_COLOR="${MOCK_NGINX_COLOR:-}" \
    MOCK_CURRENT_COLOR="$current_color" \
    MOCK_NGINX_PORT="${MOCK_NGINX_PORT:-}" \
    MOCK_BOUNDARY_READY="${MOCK_BOUNDARY_READY:-1}" \
    MOCK_BOUNDARY_FINAL_READY="${MOCK_BOUNDARY_FINAL_READY:-}" \
    MOCK_BOUNDARY_DIRTY="${MOCK_BOUNDARY_DIRTY:-0}" \
    MOCK_ATTESTATION_SCHEMA_READY="${MOCK_ATTESTATION_SCHEMA_READY:-1}" \
    MOCK_MARKER_READY="${MOCK_MARKER_READY:-1}" \
    MOCK_RELEASE_EXISTS="${MOCK_RELEASE_EXISTS:-0}" \
    MOCK_ACTIVE_RELEASE_DIR="${MOCK_ACTIVE_RELEASE_DIR:-$TEST_ACTIVE_DIR}" \
    MOCK_FIND_RELEASE_FAIL="${MOCK_FIND_RELEASE_FAIL:-0}" \
    MOCK_SOURCE_HEAD_MATCH="${MOCK_SOURCE_HEAD_MATCH:-1}" \
    MOCK_REMOTE_SOURCE_HEAD="${MOCK_REMOTE_SOURCE_HEAD:-}" \
    MOCK_JOURNAL_GUARD_FAIL="${MOCK_JOURNAL_GUARD_FAIL:-}" \
    MOCK_JOURNAL_DIR="${MOCK_JOURNAL_DIR:-/var/lib/imboy/journal}" \
    MOCK_JOURNAL_STORE_LINE="${MOCK_JOURNAL_STORE_LINE-$store_line}" \
    MOCK_JOURNAL_MV_LINE="${MOCK_JOURNAL_MV_LINE-journal_machine_version=release=60 on_disk=58}" \
    MOCK_JOURNAL_BACKUP_FAIL="${MOCK_JOURNAL_BACKUP_FAIL:-0}" \
    MOCK_JOURNAL_BACKUP_OUT="${MOCK_JOURNAL_BACKUP_OUT:-}" \
    MOCK_REKEY_TXN="${MOCK_REKEY_TXN:-NONE}" \
    MOCK_POSTUPGRADE_BASELINE_FAIL="${MOCK_POSTUPGRADE_BASELINE_FAIL:-0}" \
    MOCK_POSTUPGRADE_BASELINE_OUT="${MOCK_POSTUPGRADE_BASELINE_OUT:-}" \
    TEST_SOURCE_HEAD="$TEST_SOURCE_HEAD" \
    TEST_VSN="$TEST_VSN" \
    IMBOY_DEPLOY_USER=tester \
    IMBOY_DEPLOY_PORT=2222 \
    IMBOY_DEPLOY_PROJECT_DIR=/srv/imboy \
    IMBOY_DEPLOY_NGINX_CONF=/etc/nginx/imboy.conf \
    IMBOY_DEPLOY_PRODADM_CONF=/etc/nginx/prodadm.conf \
    IMBOY_DEPLOY_CS_NGINX_CONF=/etc/nginx/cs.conf \
    IMBOY_DEPLOY_BLUE_PORT=9800 \
    IMBOY_DEPLOY_GREEN_PORT=9801 \
    IMBOY_DEPLOY_LEGACY_PORT="${TEST_LEGACY_PORT:-}" \
    IMBOY_DEPLOY_LEGACY_RELEASE_DIR="${TEST_LEGACY_RELEASE_DIR:-}" \
    IMBOY_DEPLOY_NODE_HOST=127.0.0.1 \
    IMBOY_DEPLOY_COOKIE=testcookie \
    IMBOY_DEPLOY_JOURNAL_ADMIN_NODE="${TEST_READER_ADMIN_NODE:-}" \
    IMBOY_DEPLOY_BRANCH=main \
    IMBOY_DEPLOY_SOURCE_HEAD="$TEST_SOURCE_HEAD" \
    IMBOY_LOCAL_SRC_DIR="$MOCK_PROJECT_DIR" \
    IMBOY_DEPLOY_OFFLINE_WORKTREE=0 \
    IMBOY_DEPLOY_LEGACY_NAME_MIGRATION="${TEST_LEGACY_NAME_MIGRATION:-0}" \
    IMBOY_DEPLOY_JOURNAL_MEMBER_NODE="${MOCK_JOURNAL_MEMBER_NODE-${journal_active_node}@127.0.0.1}" \
    IMBOY_DEPLOY_STOP_OLD=true \
    IMBOY_DEPLOY_DB_CONTAINER=postgres \
    IMBOY_DEPLOY_DB_NAME=imboy_test \
    IMBOY_DEPLOY_DB_USER=postgres \
    IMBOY_DEPLOY_SALES_RELEASE="${TEST_SALES_RELEASE:-true}" \
    IMBOY_DEPLOY_E2EE_MODE="${TEST_E2EE_MODE:-}" \
    IMBOY_DEPLOY_FEATURE_E2EE="${TEST_FEATURE_E2EE:-false}" \
    IMBOY_DEPLOY_TEXTGUARD_MODE="${TEST_TEXTGUARD_MODE:-legacy}" \
    IMBOY_DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE="$TEST_PLUGIN_KEY" \
    IMBOY_DEPLOY_TSID_DC_ID="${TEST_TSID_DC_ID:-1}" \
    IMBOY_DEPLOY_TSID_DC_BITS="${TEST_TSID_DC_BITS:-3}" \
    IMBOY_DEPLOY_LEGACY_STOP_ACK="${TEST_LEGACY_STOP_ACK:-}" \
    IMBOY_DEPLOY_TSID_BLUE_NODE_ID="${TEST_TSID_BLUE_NODE_ID-1}" \
    IMBOY_DEPLOY_TSID_GREEN_NODE_ID="${TEST_TSID_GREEN_NODE_ID-2}" \
    IMBOY_DEPLOY_INTERNAL=1 \
    bash "$DEPLOY" "$@" example.invalid "$TEST_VSN" "$TEST_CANDIDATE_NODE" \
    >"$TMP_ROOT/output.log" 2>&1
}

run_rollback() {
  local fail_at="$1" nginx_color="$2"
  : >"$MOCK_LOG"
  env \
    PATH="$MOCK_BIN:$PATH" \
    MOCK_LOG="$MOCK_LOG" \
    MOCK_FAIL_AT="$fail_at" \
    MOCK_NGINX_COLOR="$nginx_color" \
    MOCK_ROLLBACK=1 MOCK_RB_NO_OWNER="${MOCK_RB_NO_OWNER:-0}" \
    MOCK_RB_MV_REL="${MOCK_RB_MV_REL:-}" \
    MOCK_RB_MV_STORE="${MOCK_RB_MV_STORE:-}" \
    MOCK_RB_BACKUP="${MOCK_RB_BACKUP:-}" \
    MOCK_RB_JDIR="${MOCK_RB_JDIR:-}" \
    MOCK_RB_BASELINE_OUT="${MOCK_RB_BASELINE_OUT:-}" \
    MOCK_RB_MANIFEST_OUT="${MOCK_RB_MANIFEST_OUT:-}" \
    IMBOY_DEPLOY_JOURNAL_DATA_DIR="${MOCK_RB_JDIR:-}" \
    TEST_VSN="$TEST_VSN" \
    TEST_SOURCE_HEAD="$TEST_SOURCE_HEAD" \
    IMBOY_DEPLOY_USER=tester \
    IMBOY_DEPLOY_PORT=2222 \
    IMBOY_DEPLOY_PROJECT_DIR=/srv/imboy \
    IMBOY_DEPLOY_NGINX_CONF=/etc/nginx/imboy.conf \
    IMBOY_DEPLOY_PRODADM_CONF=/etc/nginx/prodadm.conf \
    IMBOY_DEPLOY_CS_NGINX_CONF=/etc/nginx/cs.conf \
    IMBOY_DEPLOY_BLUE_PORT=9800 \
    IMBOY_DEPLOY_GREEN_PORT=9801 \
    IMBOY_DEPLOY_COOKIE=testcookie \
    IMBOY_DEPLOY_INTERNAL=1 \
    bash "$DEPLOY" --rollback example.invalid "$TEST_VSN" "$TEST_CANDIDATE_NODE" \
    >"$TMP_ROOT/output.log" 2>&1
}

event_line() {
  local event="$1"
  grep -n -x "$event" "$MOCK_LOG" | head -1 | cut -d: -f1
}

assert_absent() {
  local description="$1" event="$2"
  if grep -q -x "$event" "$MOCK_LOG"; then
    bad "$description" "意外事件=$event; events=$(tr '\n' ',' <"$MOCK_LOG")"
  else
    ok "$description"
  fi
}

assert_success_order() {
  local expand daemon switch stop migrate
  expand="$(event_line EXPAND)"
  daemon="$(event_line DAEMON)"
  switch="$(event_line SWITCH)"
  stop="$(event_line STOP)"
  migrate="$(event_line MIGRATE)"
  if [ -n "$expand" ] && [ -n "$daemon" ] && [ -n "$switch" ] \
     && [ -n "$stop" ] && [ -n "$migrate" ] \
     && [ "$expand" -lt "$daemon" ] && [ "$daemon" -lt "$switch" ] \
     && [ "$switch" -lt "$stop" ] && [ "$stop" -lt "$migrate" ]; then
    ok "成功路径事件顺序为 expand → daemon → switch → stop → migrate"
  else
    bad "成功路径事件顺序错误" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
}

echo "== 蓝绿部署控制流（全离线 mock） =="

if run_deploy '' blue --offline && [ ! -e "$MOCK_LOG.upgrade" ] \
   && [ "$(grep -xE 'BUILD|DB_PROBE|STOP|DB_BACKUP|OFFLINE_MIGRATE|AUTO_FALSE|SWITCH|DB_VERIFY' "$MOCK_LOG" | paste -sd ' ' -)" \
        = 'BUILD DB_PROBE STOP DB_BACKUP OFFLINE_MIGRATE AUTO_FALSE SWITCH DB_VERIFY' ]; then
  ok "维护升级先构建、停写、备份、迁移，再启动并切流"
else
  bad "维护升级时序" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi
# V68 local automatic offline path must HOLD before any stop/rekey/resume/migrate.
if ! run_deploy reader_v68_local blue --offline; then
  assert_absent 'V68 offline reader 拒绝前不停止旧节点' STOP
  assert_absent 'V68 offline reader 拒绝前不重签或 resume' JOURNAL_REKEY_MUTATION
  assert_absent 'V68 offline reader 拒绝前不迁移' OFFLINE_MIGRATE
  assert_absent 'V68 offline reader 拒绝前不切流' SWITCH
  if grep -qx READER_V68_DENIED "$MOCK_LOG" && ! grep -qx BOOT_GUARD "$MOCK_LOG"; then
    ok 'V68 local floor 在启动前守卫与遗留 rekey resume 之前拒绝'
  else
    bad 'V68 local floor 检查发生太晚' "$(cat "$MOCK_LOG")"
  fi
else
  bad 'V68 local floor 离线自动路径未拒绝'
fi
# Legitimate V4/legacy live snapshot still succeeds; exact proof persists
# only after actual stop, before any destructive follow-up or migration.
if run_deploy reader_local_legacy blue --offline \
   && [ "$(event_line READER_OLD_LOCAL_PROBE)" -lt "$(event_line STOP)" ] \
   && [ "$(event_line STOP)" -lt "$(event_line OFFLINE_READER_PROOF_WRITE)" ] \
   && [ "$(event_line OFFLINE_READER_PROOF_WRITE)" -lt "$(event_line OFFLINE_MIGRATE)" ]; then
  ok 'V4/legacy local 离线保留实际停前探测、停后证明、迁移次序'
else
  bad 'V4/legacy local 离线证明/次序回归' "$(cat "$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.reader" "$MOCK_LOG.upgrade"
# A stopped old writer without the exact prior proof cannot enter boot
# guard/rekey resume even if the maintenance marker was lost.
if ! MOCK_NGINX_COLOR=blue MOCK_TSID_STORED_IDENTITY='{1,1,3}' run_deploy '' none --offline; then
  assert_absent '未知离线停止旧槽不重签' JOURNAL_REKEY_MUTATION
  assert_absent '未知离线停止旧槽不迁移' OFFLINE_MIGRATE
  assert_absent '未知离线停止旧槽不切流' SWITCH
  if grep -q '无精确 reader 证明' "$TMP_ROOT/output.log" && ! grep -qx BOOT_GUARD "$MOCK_LOG"; then
    ok '无确切停前 reader 证明的离线 resume 在 boot guard 前 HOLD'
  else
    bad '离线 resume 未证 reader 拒绝点' "$(cat "$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
  fi
else
  bad '未知 reader 证明的停止旧槽被恢复'
fi
rm -f -- "$MOCK_LOG.reader" "$MOCK_LOG.upgrade"
for failure in offline_probe offline_backup offline_migrate health; do
  if ! run_deploy "$failure" blue --offline; then
    assert_absent "$failure 时不切流" SWITCH
    case "$failure" in
      offline_probe) assert_absent '预检失败保留原节点' STOP ;;
      offline_backup) assert_absent '备份失败不执行迁移' OFFLINE_MIGRATE
        if grep -qx RECOVER_OLD "$MOCK_LOG"; then ok '备份失败恢复原节点'; else bad '备份失败应当恢复原节点'; fi ;;
      *) assert_absent "$failure 时不恢复旧版本" RECOVER_OLD
        if [ -s "$MOCK_LOG.upgrade" ]; then ok "$failure 时保留维护标记"; else bad '缺少维护标记'; fi
        if run_deploy '' blue; then bad '维护标记未阻止普通发布'; else assert_absent '维护期间普通发布不启动节点' DAEMON; fi
        if MOCK_NGINX_COLOR=blue MOCK_TSID_STORED_IDENTITY='{1,1,3}' run_deploy '' none --offline; then
          ok '同一候选从维护标记恢复'
        else
          bad '维护升级续跑失败' "$(cat "$TMP_ROOT/output.log")"
        fi ;;
    esac
  else
    bad "维护升级未检测到 $failure"
  fi
  rm -f -- "$MOCK_LOG.upgrade"
done

# 【恢复点守卫】恢复链拉起非候选目录前必须过 txn/身份两点核对：
#   未完成重签事务 → 不拉起（RECOVER_OLD 缺席）且有处置提示；
#   vm.args -name ≠ Journal 落盘成员 → 不得作为恢复点。
if ! MOCK_RECOVERY_TXN_FAIL=1 run_deploy offline_backup blue --offline; then
  assert_absent '恢复点守卫拒绝未完成事务时不拉起旧节点' RECOVER_OLD
  if grep -q '恢复点守卫' "$TMP_ROOT/output.log" \
     && grep -q 'journal_rekey_txn_incomplete' "$TMP_ROOT/output.log"; then
    ok '恢复点守卫输出未完成事务处置提示'
  else
    bad '恢复点守卫处置提示缺失（未完成事务）'
  fi
else
  bad '恢复点守卫未拦截未完成事务'
fi
rm -f -- "$MOCK_LOG.upgrade"
if ! MOCK_RECOVERY_NAME_MISMATCH=1 run_deploy offline_backup blue --offline; then
  assert_absent '恢复点守卫拒绝名字不一致时不拉起旧节点' RECOVER_OLD
  if grep -q '不得作为恢复点' "$TMP_ROOT/output.log"; then
    ok '恢复点守卫输出名字不一致处置提示'
  else
    bad '恢复点守卫处置提示缺失（名字不一致）'
  fi
else
  bad '恢复点守卫未拦截名字不一致'
fi
rm -f -- "$MOCK_LOG.upgrade"

if ! run_deploy health blue --offline \
   && MOCK_NGINX_COLOR=green MOCK_RELEASE_EXISTS=1 \
      MOCK_ACTIVE_RELEASE_DIR="$TEST_CANDIDATE_DIR" run_deploy '' green --offline \
   && [ "$(grep -xE 'DB_VERIFY|SWITCH' "$MOCK_LOG" | paste -sd ' ' -)" = 'DB_VERIFY SWITCH' ] \
   && ! grep -qx OFFLINE_MIGRATE "$MOCK_LOG" && [ ! -e "$MOCK_LOG.upgrade" ]; then
  ok '切流中断后同一候选重跑补齐 Nginx 配置'
else
  bad '切流中断后无法继续' "$(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# 2026-12-15 第二次停机：候选换了节点名就打不开 Journal 数据目录，旧节点停掉之后才崩。
# 续跑路径在候选启动之前核对落盘成员身份：不一致则不启动候选、不切流、保留维护标记。
if run_deploy health blue --offline && [ -s "$MOCK_LOG.upgrade" ]; then
  bad '落盘身份用例的前置失败未触发' "$(cat "$TMP_ROOT/output.log")"
else
  : >"$MOCK_LOG"
  if MOCK_NGINX_COLOR=green MOCK_RELEASE_EXISTS=1 MOCK_JOURNAL_STORE_FAIL=1 \
     MOCK_ACTIVE_RELEASE_DIR="$TEST_CANDIDATE_DIR" run_deploy '' green --offline; then
    bad '候选节点名与落盘成员不一致时续跑被放行' "$(tr '\n' ',' <"$MOCK_LOG")"
  else
    if grep -qx STORE_GATE "$MOCK_LOG" && ! grep -qx 'DAEMON' "$MOCK_LOG" \
       && ! grep -qx SWITCH "$MOCK_LOG" && [ -s "$MOCK_LOG.upgrade" ] \
       && grep -q 'journal_member_node_mismatch' "$TMP_ROOT/output.log" \
       && grep -q '保持该发布提交派生名不变' "$TMP_ROOT/output.log"; then
      ok '落盘成员身份不一致时候选不启动、维护标记保留'
    else
      bad '落盘成员身份不一致时的处置不完整' "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
    fi
  fi
fi
rm -f -- "$MOCK_LOG.upgrade"

# Execute only the identity helpers against a temporary sys.config. No SSH or
# Erlang VM is involved; the full deployment script is never sourced here.
if (
  # The deploy host uses GNU sed. Map only the in-place flag for BSD sed.
  if [ "$(uname -s)" = Darwin ]; then
    sed() {
      if [ "$1" = -i ]; then shift; command sed -i "" "$@"
      else command sed "$@"; fi
    }
    export -f sed
  fi
  FIXTURE_DIR="$TMP_ROOT/identity-release"
  mkdir -p "$FIXTURE_DIR/releases/1"
  cat >"$FIXTURE_DIR/releases/1/sys.config" <<'CONFIG'
[
    {imboy, [
        {tsid_dc_id, 1},
        {tsid_node_id, 1},
        {tsid_dc_bits, 3}
    ]}
].
CONFIG
  safe_release_dir() { [ "$1" = "$FIXTURE_DIR" ]; }
  ssh_exec() { bash -c "$1"; }
  ssh_capture() { bash -c "$1"; }
  eval "$(sed -n '/^validate_tsid_identity()/,/^find_running_release_for_port()/p' "$DEPLOY" | sed '$d')"
  persist_tsid_identity "$FIXTURE_DIR" 2 17 3 || exit 1
  read_stopped_tsid_identity "$FIXTURE_DIR" || exit 2
  [ "$OLD_TSID_DC_ID:$OLD_TSID_NODE_ID:$OLD_TSID_DC_BITS" = 2:17:3 ] || exit 3
  # Duplicate/mismatched entries cannot be trusted for an unattended restart.
  sed -i '/{tsid_node_id, 17}/a\
        {tsid_node_id, 18},
' "$FIXTURE_DIR/releases/1/sys.config"
  if read_stopped_tsid_identity "$FIXTURE_DIR"; then exit 6; fi
  sed -i '/{tsid_node_id, 18}/d' "$FIXTURE_DIR/releases/1/sys.config"
  sed -i 's/{tsid_node_id, 17}/{tsid_node_id, 18}/' "$FIXTURE_DIR/releases/1/sys.config"
  if read_stopped_tsid_identity "$FIXTURE_DIR"; then exit 4; fi
  sed -i '/^%% IMBOY_TSID_DEPLOY_IDENTITY /d' "$FIXTURE_DIR/releases/1/sys.config"
  if read_stopped_tsid_identity "$FIXTURE_DIR"; then exit 5; fi
); then
  ok "节点配置固化后可读完整身份，重复条目、缺失或不匹配标记拒绝恢复"
else
  bad "TSID release 配置真实文件读写验证失败" ""
fi

# V10 node assignment is independent of disk/bootstrap settings and validated
# before any SSH. Invalid configurations must never reach the candidate writer.
for spec in '3::2' '3:1:1' '3:1:128' '11:1:2' '10:0:1'; do
  IFS=: read -r bits blue green <<<"$spec"
  if TEST_TSID_DC_BITS="$bits" TEST_TSID_BLUE_NODE_ID="$blue" TEST_TSID_GREEN_NODE_ID="$green" run_deploy "" blue; then
    bad "非法 TSID 节点配置应失败 $spec" ""
  elif [ -s "$MOCK_LOG" ]; then
    bad "非法 TSID 节点配置不得启动远端操作 $spec" "$(tr '\n' ',' <"$MOCK_LOG")"
  else
    ok "非法 TSID 节点配置启动前拒绝 $spec"
  fi
done
if MOCK_TSID_RUNTIME_IDENTITY='{1,254,2}' TEST_TSID_DC_BITS=2 TEST_TSID_BLUE_NODE_ID=254 TEST_TSID_GREEN_NODE_ID=255 run_deploy "" blue \
   && grep -q -x TSID_WIDE_NODE_CONFIGURED "$MOCK_LOG"; then
  ok "dc_bits=2 使用 8-bit 节点布局并注入 255，无需持久化参数"
else
  bad "TSID 节点范围必须匹配 dc_bits" "$(<"$TMP_ROOT/output.log")"
fi
if MOCK_NGINX_PORT=9802 TEST_LEGACY_PORT=9802 run_deploy "" legacy; then
  bad "legacy 首次割接缺停写确认必须失败" ""
else
  assert_absent "legacy 未确认不得停旧 writer" STOP
  assert_absent "legacy 未确认不得启动新 writer" DAEMON
fi

if MOCK_NGINX_PORT=9802 MOCK_BOUNDARY_READY=0 MOCK_MARKER_READY=0 TEST_LEGACY_PORT=9802 run_deploy "" legacy; then
  bad "legacy boundary路径缺停写确认必须失败" ""
else
  assert_absent "legacy boundary缺确认不得停旧writer" STOP
  assert_absent "legacy boundary缺确认不得迁移" EXPAND
  assert_absent "legacy boundary缺确认不得启动候选" DAEMON
fi
if MOCK_BOUNDARY_READY=0 MOCK_TSID_RUNTIME_IDENTITY='{1,2,3}' TEST_TSID_BLUE_NODE_ID=7 TEST_TSID_GREEN_NODE_ID=8 run_deploy health green; then
  bad "候选健康失败应触发旧身份恢复" ""
elif grep -q -x RECOVER_TSID_1_2_3 "$MOCK_LOG"; then
  ok "本次.env节点改为7/8，恢复仍使用旧实例真实1/2/3身份"
else
  bad "恢复错误猜测本次.env节点身份" "$(tr '\n' ',' <"$MOCK_LOG")"
fi
if run_deploy tsid_runtime blue; then
  bad "无法读取运行节点身份应阻断候选" ""
else
  assert_absent "未知运行节点身份不得停旧 writer" STOP
  assert_absent "未知运行节点身份不得启动新 writer" DAEMON
fi
if MOCK_NGINX_COLOR=green run_deploy tsid_stored none; then
  bad "停机旧release无可信标记应拒绝恢复" ""
else
  assert_absent "未知停机身份不得恢复旧 writer" RECOVER_OLD
  assert_absent "未知停机身份不得启动新 writer" DAEMON
fi
if run_deploy tsid_persist blue; then
  bad "节点配置固化失败应阻断候选" ""
else
  assert_absent "未固化身份不得启动候选" DAEMON
fi
if MOCK_TSID_RUNTIME_IDENTITY='{1,2,3}' run_deploy "" blue; then
  bad "候选身份与实际活动实例相同应拒绝" ""
else
  assert_absent "相同实际身份不得启动并行 writer" DAEMON
fi

if run_deploy "" blue; then
  assert_success_order
  if grep -q -x "TSID_PERSISTED 1 2 3" "$MOCK_LOG"; then
    ok "新release启动前固化完整TSID身份，重启不依赖临时daemon环境"
  else
    bad "候选TSID身份未固化" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
  if grep -q -x E2EE_DISABLED "$MOCK_LOG" && grep -q -x FEATURE_E2EE_OFF "$MOCK_LOG" && grep -q -x TEXTGUARD_OFF "$MOCK_LOG"; then
    ok "销售版一期默认 E2EE 和远端 TextGuard OFF"
  else
    bad "销售版一期默认双 OFF 异常" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
  if grep -q -x PLUGIN_KEY_CONFIGURED "$MOCK_LOG"; then
    ok "销售版新节点显式加载 release 内可信插件公钥"
  else
    bad "销售版新节点未加载可信插件公钥" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "成功路径应退出 0" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_NGINX_PORT=9802 \
   MOCK_FIND_RELEASE_FAIL=1 \
   TEST_LEGACY_PORT=9802 \
   TEST_LEGACY_RELEASE_DIR="$TEST_ACTIVE_DIR" \
   TEST_TSID_BLUE_NODE_ID=1 \
   TEST_TSID_GREEN_NODE_ID=2 \
   TEST_LEGACY_STOP_ACK=I-CONFIRM-OLD-WRITER-STOPPED \
   run_deploy "" none; then
  if [ -n "$(event_line DAEMON)" ] \
     && [ -n "$(event_line SWITCH)" ] \
     && [ -z "$(event_line RECOVER_OLD)" ]; then
    ok "legacy upstream 停机后使用 .env 恢复点断点续发"
  else
    bad "legacy 停机断点续发时序错误" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "legacy upstream 停机后应从 .env 恢复点继续发布" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_NGINX_PORT=9802 \
   TEST_LEGACY_PORT=9802 \
   TEST_TSID_BLUE_NODE_ID=1 \
   TEST_TSID_GREEN_NODE_ID=2 \
   TEST_LEGACY_STOP_ACK=I-CONFIRM-OLD-WRITER-STOPPED \
   run_deploy "" legacy; then
  stop="$(event_line STOP)"
  daemon="$(event_line DAEMON)"
  switch="$(event_line SWITCH)"
  if [ -n "$stop" ] && [ -n "$daemon" ] && [ -n "$switch" ] \
     && [ "$stop" -lt "$daemon" ] && [ "$daemon" -lt "$switch" ] \
     && grep -q -x TSID_BLUE_CONFIGURED "$MOCK_LOG"; then
    ok "legacy 端口迁移先停旧 writer，再以 .env TSID 参数启动蓝槽并切流"
  else
    bad "legacy → 蓝绿初始化时序或 TSID 参数错误" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "legacy → 蓝绿初始化应由单一部署命令完成" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_NGINX_PORT=9802 \
   TEST_LEGACY_PORT=9802 \
   TEST_TSID_BLUE_NODE_ID=1 \
   TEST_TSID_GREEN_NODE_ID=2 \
   TEST_LEGACY_STOP_ACK=I-CONFIRM-OLD-WRITER-STOPPED \
   run_deploy health legacy; then
  bad "legacy 候选健康失败时部署应退出非零" ""
elif [ -n "$(event_line CLEAN_RELEASE_PROCESSES)" ] \
     && [ -n "$(event_line RECOVER_OLD)" ] \
     && [ -n "$(event_line RECOVERY_HEALTH)" ]; then
  ok "legacy 候选健康失败时回收候选并自动恢复旧节点"
else
  bad "legacy 候选健康失败后未完整恢复" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

if MOCK_RELEASE_EXISTS=1 \
   MOCK_ACTIVE_RELEASE_DIR="$TEST_CANDIDATE_DIR" \
   run_deploy "" blue --offline; then
  if grep -q '重复部署直接成功' "$TMP_ROOT/output.log" \
     && ! grep -qE '^(EXPAND|DAEMON|SWITCH|STOP|MIGRATE)$' "$MOCK_LOG"; then
    ok "相同版本和节点已健康时重复部署幂等成功"
  else
    bad "幂等成功路径仍执行了发布副作用" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "相同健康 release 重复部署应退出 0" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_RELEASE_EXISTS=1 MOCK_SOURCE_HEAD_MATCH=0 \
   MOCK_ACTIVE_RELEASE_DIR="$TEST_CANDIDATE_DIR" \
   run_deploy "" blue --offline; then
  bad "相同版本但 source HEAD 不同不得幂等成功" ""
elif grep -q 'source HEAD 与本次候选不一致' "$TMP_ROOT/output.log"; then
  ok "相同版本 release 仍以 source HEAD 区分候选"
else
  bad "source HEAD 幂等门禁错误文案异常" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_RELEASE_EXISTS=1 \
   MOCK_ACTIVE_RELEASE_DIR="$TEST_CANDIDATE_DIR" \
   run_deploy "" blue -l; then
  bad "本地发布不能仅凭相同 HEAD 复用活动产物" ""
elif grep -q '该发布提交的节点已在活动槽' "$TMP_ROOT/output.log" \
     && ! grep -qE '^(BUILD|DAEMON|SWITCH|STOP|MIGRATE)$' "$MOCK_LOG"; then
  ok "本地发布遇活动同名候选拒绝假成功，且不切流"
else
  bad "本地发布未正确拒绝活动同名候选" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_REMOTE_SOURCE_HEAD=ffffffffffffffffffffffffffffffffffffffff run_deploy "" blue; then
  bad "远端 Git HEAD 与本地候选不一致时不得部署" ""
elif grep -q '与本地候选.*不一致' "$TMP_ROOT/output.log" \
     && ! grep -qE '^(DAEMON|SWITCH|STOP|MIGRATE)$' "$MOCK_LOG"; then
  ok "远端 Git HEAD 不匹配时在构建和切流前失败"
else
  bad "远端 Git HEAD 门禁未在副作用前失败" "$(<"$TMP_ROOT/output.log")"
fi

# Full source identity is tested against actual synthetic release metadata; the
# runtime and SSH transport remain local mocks. Only the requested path changes.
if MOCK_COLLISION_KIND=same run_deploy '' blue \
 \
     && grep -qx NAME_COLLISION_CHECK "$MOCK_LOG" \
 \
     && grep -qx SWITCH "$MOCK_LOG"; then
  ok '相同完整 SHA 的现有候选元数据不被误判为前缀碰撞'
else
  bad '精确相同提交被碰撞守卫误拒' "$(cat "$TMP_ROOT/output.log")"
fi
for kind in prefix multiline; do
  if MOCK_COLLISION_KIND="$kind" run_deploy '' blue --offline; then
    bad "节点名 $kind 冲突被放行" "$(cat "$TMP_ROOT/output.log")"
  elif grep -qx NAME_COLLISION_CHECK "$MOCK_LOG" \
 \
     && grep -q '安装包归属无法证明.*前缀碰撞' "$TMP_ROOT/output.log" \
 \
     && ! grep -qxE 'BUILD|STOP|DAEMON|SWITCH|CLEAN_FAILED_RELEASE' "$MOCK_LOG"; then
    ok "节点名 $kind 冲突在构建与启停前拒绝"
  else
    bad "节点名 $kind 冲突拒绝时序/诊断不正确" "$(cat "$TMP_ROOT/output.log")"
  fi
done
if MOCK_IDENTITY_MALFORMED=1 run_deploy '' blue --offline; then
  bad '无完整来源的活动制品被放行' ""
elif grep -q '活动 release 缺少唯一的完整来源' "$TMP_ROOT/output.log" \
 \
     && ! grep -qxE 'BUILD|STOP|DAEMON|SWITCH' "$MOCK_LOG"; then
  ok '活动制品 provenance 不完整时不触碰现有服务'
else
  bad '活动制品 provenance 门禁未阻断' "$(cat "$TMP_ROOT/output.log")"
fi
if MOCK_ACTIVE_NODE=prod_deadcafe01 TEST_LEGACY_NAME_MIGRATION=1 run_deploy '' blue --offline \
   || grep -qxE 'BUILD|STOP|DAEMON|OFFLINE_MIGRATE|SWITCH' "$MOCK_LOG" \
   || ! grep -q historical_fixed_name_unverified "$TMP_ROOT/output.log"; then
  bad "十位旧名与完整提交冲突时未安全拒绝" "$(<"$TMP_ROOT/output.log")"
else
  ok "十位旧名与完整提交冲突时拒绝启停和切流"
fi
for active_mismatch_mode in auto explicit; do
  fixture_flags=()
  fixture_legacy=0
  if [ "$active_mismatch_mode" = explicit ]; then
    fixture_flags=(--offline)
    fixture_legacy=1
  fi
  if MOCK_ACTIVE_NODE=prod_deadcafe0 TEST_LEGACY_NAME_MIGRATION="$fixture_legacy" \
     run_deploy '' blue ${fixture_flags[@]+"${fixture_flags[@]}"}; then
    bad "活动固定节点外形被误当作可信 provenance ($active_mismatch_mode)" ""
  elif grep -Fq "identity_diagnostic=historical_fixed_name_unverified active_source_head=$TEST_ACTIVE_HEAD active_node_observed=prod_deadcafe0@127.0.0.1 active_node_expected=$TEST_ACTIVE_NODE@127.0.0.1 candidate_node=$TEST_CANDIDATE_NODE@127.0.0.1" "$TMP_ROOT/output.log" \
       && grep -Fq '需要独立核验旧原生发布制品、运行安装绑定，以及可恢复备份和回退证据' "$TMP_ROOT/output.log" \
       && grep -Fq -- '--offline 不会放行此身份冲突' "$TMP_ROOT/output.log" \
       && ! grep -qxE 'BUILD|DB_PROBE|STOP|DAEMON|SWITCH|OFFLINE_MIGRATE|CLEAN_FAILED_RELEASE' "$MOCK_LOG"; then
    ok "活动固定名形态只做诊断，构建、停写和切流前拒绝 ($active_mismatch_mode)"
  else
    bad "活动固定名形态未正确诊断/提前拒绝 ($active_mismatch_mode)" "$(cat "$TMP_ROOT/output.log")"
  fi
done
# 非标准历史名（非 prod_<sha9> 外形）在显式 LEGACY_NAME_MIGRATION=1 + --offline 下允许变长迁移，
# 落盘成员与候选节点不等长同样放行（由重签工具变长流式处理）。
for legacy_active in legacy_old very_long_legacy_journal_name_over_40_chars; do
  if MOCK_ACTIVE_NODE="$legacy_active" MOCK_JOURNAL_MV_LINE='journal_machine_version=release=60 on_disk=60' \
     TEST_LEGACY_NAME_MIGRATION=1 run_deploy '' blue --offline \
     && ! grep -qx JOURNAL_BACKUP "$MOCK_LOG" \
     && grep -q 'Journal 原地重签' "$TMP_ROOT/output.log" \
     && [ "$(grep -xE 'STOP|JOURNAL_REKEY_MUTATION|DAEMON|READY_NODE_CHECK|PG30_PREFLIGHT|SWITCH' "$MOCK_LOG" | paste -sd ' ' -)" \
          = 'STOP JOURNAL_REKEY_MUTATION DAEMON READY_NODE_CHECK PG30_PREFLIGHT SWITCH' ]; then
    ok "变长非标准历史节点 $legacy_active 显式离线核验后放行离线重签与切流"
  else
    bad "变长非标准历史节点 $legacy_active 未被放行或时序异常" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
  fi
  rm -f -- "$MOCK_LOG.upgrade"
done

# 缺少显式迁移开关或缺少 --offline 时，变长历史名仍必须在任何构建/启停前拒绝。
for missing_gate in flag offline; do
  legacy_flag=0
  legacy_args=(--offline)
  if [ "$missing_gate" = offline ]; then
    legacy_flag=1
    legacy_args=()
  fi
  if MOCK_ACTIVE_NODE=legacy_old TEST_LEGACY_NAME_MIGRATION="$legacy_flag" \
     run_deploy '' blue ${legacy_args[@]+"${legacy_args[@]}"}; then
    bad "历史节点变长迁移缺少 $missing_gate 门控时被放行" ""
  elif grep -q 'identity_diagnostic=legacy_name_requirements_not_met' "$TMP_ROOT/output.log" \
       && ! grep -qxE 'BUILD|STOP|DAEMON|SWITCH|JOURNAL_REKEY_MUTATION' "$MOCK_LOG"; then
    ok "历史节点变长迁移缺少 $missing_gate 时仍在启停前 fail-closed"
  else
    bad "历史节点变长迁移缺少 $missing_gate 门控失效" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
  fi
  rm -f -- "$MOCK_LOG.upgrade"
done

# 即使全部只读诊断吻合，显式 --offline 与 all -l 自动传入的 -l --offline 都不是接管许可。
for historical_mode in explicit_offline all_local_auto_offline; do
  historical_args=(--offline)
  if [ "$historical_mode" = all_local_auto_offline ]; then
    historical_args=(-l --offline)
  fi
  if MOCK_ACTIVE_NODE=prod_a833bb49f run_deploy '' green "${historical_args[@]}"; then
    bad "只读诊断被误当作历史固定名接管许可 ($historical_mode)" ""
  elif grep -q 'identity_diagnostic=historical_fixed_name_unverified .*verify_reason=artifact_and_recovery_evidence_required' "$TMP_ROOT/output.log" \
       && ! grep -qxE 'GIT_ARCHIVE|IMMUTABLE_SOURCE_SYNC|BUILD|INSTALL|DB_PROBE|STOP|RECOVER_OLD|DAEMON|SWITCH|OFFLINE_MIGRATE|JOURNAL_REKEY_MUTATION' "$MOCK_LOG"; then
    ok "历史固定名只读诊断吻合仍在任何启停和重签前拒绝 ($historical_mode)"
  else
    bad "历史固定名拒绝原因或零副作用断言不符 ($historical_mode)" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
  fi
  rm -f -- "$MOCK_LOG.upgrade"
done

# 已停机时，普通发布不能先恢复未确认的历史槽；离线续跑也不能用它猜测恢复点。
for historical_mode in stopped_online stopped_offline; do
  historical_args=()
  if [ "$historical_mode" = stopped_offline ]; then
    historical_args=(--offline)
  fi
  if MOCK_ACTIVE_NODE=prod_a833bb49f MOCK_NGINX_COLOR=green MOCK_TSID_STORED_IDENTITY='{1,2,3}' \
     run_deploy '' none ${historical_args[@]+"${historical_args[@]}"}; then
    bad "已停机历史固定名被自动恢复或续跑 ($historical_mode)" ""
  elif grep -q 'identity_diagnostic=historical_fixed_name_unverified .*verify_reason=active_slot_stopped' "$TMP_ROOT/output.log" \
       && ! grep -qxE 'BUILD|INSTALL|DB_PROBE|STOP|RECOVER_OLD|DAEMON|SWITCH|OFFLINE_MIGRATE|JOURNAL_REKEY_MUTATION' "$MOCK_LOG"; then
    ok "停机的未验证历史槽不会自动启动、重签或切流 ($historical_mode)"
  else
    bad "停机历史槽拒绝原因或零副作用断言不符 ($historical_mode)" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
  fi
  rm -f -- "$MOCK_LOG.upgrade"
done

# 同一入口非 --offline（蓝绿参数）必须仍拒绝，且拒绝点无任何停旧/构建/切流副作用。
if MOCK_ACTIVE_NODE=prod_a833bb49f run_deploy '' green; then
  bad '历史固定名自动核验在非离线模式下被放行' ""
elif grep -q 'identity_diagnostic=historical_fixed_name_unverified .*verify_reason=offline_required' "$TMP_ROOT/output.log" \
     && ! grep -qxE 'BUILD|DB_PROBE|STOP|DAEMON|SWITCH|OFFLINE_MIGRATE' "$MOCK_LOG"; then
  ok '历史固定名自动核验在非离线模式拒绝且零启停副作用'
else
  bad '非离线模式拒绝原因或时序不符' "$(cat "$TMP_ROOT/output.log")"
fi

# 其余一致性检查不成立时，也在停旧前拒绝并给出具体 verify_reason。
run_historical_reject_case() {
  local knob=$1 want_reason=$2
  if ( export "${knob%%=*}=${knob#*=}"; MOCK_ACTIVE_NODE=prod_a833bb49f; export MOCK_ACTIVE_NODE; run_deploy '' green --offline ); then
    bad "历史固定名自动核验误放行 ($knob)" ""
  elif grep -q "identity_diagnostic=historical_fixed_name_unverified .*verify_reason=$want_reason" "$TMP_ROOT/output.log" \
       && ! grep -qxE 'BUILD|DB_PROBE|STOP|DAEMON|SWITCH|OFFLINE_MIGRATE' "$MOCK_LOG"; then
    ok "历史固定名自动核验拒绝 $knob ($want_reason)"
  else
    bad "历史固定名自动核验 ($knob) 拒绝原因或时序不符: 期望 $want_reason" "$(cat "$TMP_ROOT/output.log")"
  fi
  rm -f -- "$MOCK_LOG.upgrade"
}
run_historical_reject_case MOCK_RPC_NODE_FULL=prod_wrongnode@127.0.0.1 rpc_node_name_mismatch
run_historical_reject_case MOCK_JOURNAL_MEMBER_NODE=prod_wrongnode@127.0.0.1 journal_member_not_active_node
run_historical_reject_case MOCK_JOURNAL_MEMBER_NODE= journal_member_not_active_node
run_historical_reject_case MOCK_NODE_ORIGIN_UNKNOWN=1 node_prefix_not_commit
run_historical_reject_case MOCK_ORIGIN_NOT_ANCESTOR=1 node_origin_not_ancestor_of_active_source
run_historical_reject_case MOCK_ACTIVE_NOT_ANCESTOR=1 active_source_not_ancestor_of_candidate
run_historical_reject_case MOCK_GIT_ACTIVE_HEAD_MISSING=1 active_source_commit_missing
run_historical_reject_case MOCK_PORT_DIR_RECHECK_MISMATCH=1 port_release_binding_mismatch

for vm_node in prod_deadcafe0 "prod_${TEST_SOURCE_HEAD:0:9}"; do
if MOCK_CANDIDATE_VM_NODE="$vm_node" run_deploy '' blue --offline; then
  bad '与 SHA 不符的候选 vm.args 被放行' ""
elif grep -q '候选 release 来源或实际 vm.args 节点名不匹配' "$TMP_ROOT/output.log" \
 \
     && ! grep -qxE 'STOP|DAEMON|SWITCH' "$MOCK_LOG"; then
  ok '候选 vm.args 身份不符时保留旧节点'
else
  bad '候选 vm.args 门禁未阻断' "$(cat "$TMP_ROOT/output.log")"
fi
done
if MOCK_EFFECTIVE_RUNTIME_FAIL=1 run_deploy '' blue --offline; then
  bad '候选有效运行配置不明仍被放行' ""
elif grep -qx EFFECTIVE_RUNTIME_CHECK "$MOCK_LOG" \
 \
     && ! grep -qxE 'STOP|DAEMON|SWITCH' "$MOCK_LOG"; then
  ok '实际运行配置守卫失败时不停旧节点'
else
  bad '实际运行配置守卫未在启停前运行' "$(cat "$TMP_ROOT/output.log")"
fi
if MOCK_READY_WRONG_NODE=prod_deadcafe0 run_deploy '' blue; then
  bad '就绪响应中的实际节点不符仍被放行' ""
elif grep -qx READY_NODE_CHECK "$MOCK_LOG" \
 \
     && grep -q '候选实际 node()' "$TMP_ROOT/output.log" \
 \
     && ! grep -qxE 'PG30_PREFLIGHT|STOP|SWITCH|MIGRATE' "$MOCK_LOG"; then
  ok '已启动候选实际 node() 不符时不能切流、迁移或停旧节点'
else
  bad '就绪实际节点校验时序错误' "$(cat "$TMP_ROOT/output.log")"
fi
if MOCK_REMOTE_DIRTY=1 run_deploy '' blue; then
  bad '带有未提交内容的远端候选已构建' ""
elif grep -q '远端 Git 发布源码含非提交内容' "$TMP_ROOT/output.log" \
 \
     && ! grep -qxE 'BUILD|STOP|DAEMON|SWITCH' "$MOCK_LOG"; then
  ok '远端完整 SHA 正确也不能使用未提交工作区'
else
  bad '远端工作区守卫未阻断' "$(cat "$TMP_ROOT/output.log")"
fi
if run_deploy '' blue -l --offline \
 \
     && [ -n "$(event_line GIT_ARCHIVE)" ] && [ -n "$(event_line IMMUTABLE_SOURCE_SYNC)" ] \
 \
     && [ "$(event_line GIT_ARCHIVE)" -lt "$(event_line IMMUTABLE_SOURCE_SYNC)" ] \
 \
     && [ "$(event_line IMMUTABLE_SOURCE_SYNC)" -lt "$(event_line BUILD)" ] \
 \
     && grep -qx SWITCH "$MOCK_LOG"; then
  ok '本地离线发布只同步原始提交归档，不消费工作区脏文件'
else
  bad '本地离线不可变来源路径失败' "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

if MOCK_RELEASE_EXISTS=1 run_deploy "" blue; then
  assert_absent "B38: 非活动候选不可按节点名停止其他实例" STOP_FAILED_BY_NAME
  if grep -q -x CLEAN_FAILED_RELEASE "$MOCK_LOG"; then
    ok "上次失败的非活动 release 自动清理后可重试"
  else
    bad "失败残留未自动清理" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "失败残留重试路径应继续部署" "$(<"$TMP_ROOT/output.log")"
fi

if TEST_SALES_RELEASE=false run_deploy "" blue; then
  if grep -q -x E2EE_DISABLED "$MOCK_LOG"; then
    ok "非销售版仍默认以 disabled E2EE 启动"
  else
    bad "非销售版 E2EE 默认值异常" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "非销售版默认 E2EE 控制流应退出 0" "$(<"$TMP_ROOT/output.log")"
fi

if TEST_E2EE_MODE=required TEST_FEATURE_E2EE=false TEST_TEXTGUARD_MODE=legacy run_deploy "" blue; then
  if grep -q -x E2EE_REQUIRED "$MOCK_LOG" && grep -q -x FEATURE_E2EE_OFF "$MOCK_LOG" && grep -q -x TEXTGUARD_OFF "$MOCK_LOG"; then
    ok "明确 required 策略保留且两个功能仍关闭"
  else
    bad "显式 required 策略/双OFF 传输异常" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "明确 required 政策与功能 OFF 应可部署" "$(<"$TMP_ROOT/output.log")"
fi
if TEST_FEATURE_E2EE=true TEST_TEXTGUARD_MODE=legacy run_deploy "" blue; then
  if grep -q -x FEATURE_E2EE_ON "$MOCK_LOG" && grep -q -x TEXTGUARD_OFF "$MOCK_LOG"; then
    ok "功能开关独立传递，非完整启用交付"
  else
    bad "独立功能开关传递错误" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "独立开关传递流程应退出0" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_BOUNDARY_READY=0 run_deploy "" blue; then
  stop="$(event_line STOP)"
  daemon="$(event_line DAEMON)"
  backlog="$(event_line BOUNDARY_BACKLOG)"
  marker="$(event_line CUTOVER_MARKER)"
  if [ -n "$stop" ] && [ -n "$daemon" ] && [ -n "$backlog" ] && [ -n "$marker" ] \
     && [ "$stop" -lt "$daemon" ] && [ "$daemon" -lt "$marker" ] \
     && [ "$daemon" -lt "$backlog" ] \
     && grep -q -x AUTO_TRUE "$MOCK_LOG" \
     && ! grep -q -x EXPAND "$MOCK_LOG" \
     && ! grep -q -x MIGRATE "$MOCK_LOG"; then
    ok "首次启用 C2G boundary 先停旧节点，由 boot migration 登记后才写 cutover marker"
  else
    bad "首次 C2G boundary 未消除旧节点混写窗口" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "首次 C2G boundary 维护式发布应退出 0" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_BOUNDARY_READY=1 MOCK_MARKER_READY=0 run_deploy "" blue; then
  stop="$(event_line STOP)"
  daemon="$(event_line DAEMON)"
  migrate="$(event_line MIGRATE)"
  marker="$(event_line CUTOVER_MARKER)"
  if [ -n "$stop" ] && [ -n "$daemon" ] && [ -n "$migrate" ] && [ -n "$marker" ] \
     && [ "$stop" -lt "$daemon" ] && [ "$daemon" -lt "$migrate" ] \
     && [ "$migrate" -lt "$marker" ]; then
    ok "迁移已登记但 cutover 未完成时仍走维护恢复，并在完整迁移后写 marker"
  else
    bad "C2G boundary 失败重试过早恢复滚动发布" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "C2G boundary 失败重试维护路径应退出 0" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_BOUNDARY_DIRTY=1 run_deploy "" blue; then
  bad "migration 108 dirty 时应在维护切换前退出非零" ""
else
  assert_absent "migration 108 dirty 时不停旧节点" STOP
  assert_absent "migration 108 dirty 时不启动新节点" DAEMON
  assert_absent "migration 108 dirty 时不执行迁移" MIGRATE
  assert_absent "migration 108 dirty 时不切流" SWITCH
  assert_absent "migration 108 dirty 时不写 cutover marker" CUTOVER_MARKER
  grep -q "dirty=true" "$TMP_ROOT/output.log" \
    && ok "migration 108 dirty 提示明确要求人工受控恢复" \
    || bad "migration 108 dirty 缺少明确恢复提示" "$(<"$TMP_ROOT/output.log")"
fi

if TEST_UNSET_EXPAND_MIGRATIONS=1 run_deploy "" blue; then
  bad "release 含必需迁移时未设置 expand 清单应退出非零" ""
else
  assert_absent "expand 清单未设置时不停旧节点" STOP
  assert_absent "expand 清单未设置时不启动新节点" DAEMON
  assert_absent "expand 清单未设置时不切流" SWITCH
  assert_absent "expand 清单未设置时不执行迁移" MIGRATE
  grep -q "release 包含 boundary 迁移.*请显式配置 DEPLOY_EXPAND_MIGRATIONS" "$TMP_ROOT/output.log" \
    && ok "expand 清单未设置时返回明确配置错误" \
    || bad "expand 清单未设置时错误文案异常" "$(<"$TMP_ROOT/output.log")"
fi

if TEST_EXPAND_MIGRATIONS='' run_deploy "" blue; then
  bad "release 含必需迁移时 expand 清单为空应退出非零" ""
else
  assert_absent "expand 清单为空时不停旧节点" STOP
  assert_absent "expand 清单为空时不启动新节点" DAEMON
  assert_absent "expand 清单为空时不切流" SWITCH
  assert_absent "expand 清单为空时不执行迁移" MIGRATE
  grep -q "release 包含 boundary 迁移.*请显式配置 DEPLOY_EXPAND_MIGRATIONS" "$TMP_ROOT/output.log" \
    && ok "expand 清单为空时返回明确配置错误" \
    || bad "expand 清单为空时错误文案异常" "$(<"$TMP_ROOT/output.log")"
fi

if run_deploy required_probe blue; then
  bad "必需 migration 文件探测失败时应退出非零" ""
else
  assert_absent "必需 migration 探测失败时不停旧节点" STOP
  assert_absent "必需 migration 探测失败时不启动新节点" DAEMON
  assert_absent "必需 migration 探测失败时不切流" SWITCH
  assert_absent "必需 migration 探测失败时不执行迁移" MIGRATE
  grep -q "无法探测必需的 expand 迁移文件" "$TMP_ROOT/output.log" \
    && ok "必需 migration 探测失败时返回明确错误" \
    || bad "必需 migration 探测失败时错误文案异常" "$(<"$TMP_ROOT/output.log")"
fi

if run_deploy expand blue; then
  bad "expand 失败应退出非零" ""
else
  assert_absent "expand 失败后不启动新节点" DAEMON
  assert_absent "expand 失败后不切流" SWITCH
fi

if MOCK_ATTESTATION_SCHEMA_READY=0 run_deploy "" blue; then
  bad "migration 112 表存在但 schema 残缺时应退出非零" ""
else
  assert_absent "migration 112 schema 残缺时不切流" SWITCH
  assert_absent "migration 112 schema 残缺时不写 cutover marker" CUTOVER_MARKER
  grep -q "最终 schema/backlog 校验失败，拒绝切流" "$TMP_ROOT/output.log" \
    && ok "migration 112 schema 残缺时在切流前返回明确错误" \
    || bad "migration 112 schema 残缺时错误文案异常" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_BOUNDARY_FINAL_READY=0 run_deploy "" blue; then
  bad "已有 marker 的常规发布最终 schema 漂移时应退出非零" ""
else
  assert_absent "已有 marker 的常规发布最终 schema 漂移时不切流" SWITCH
  if [ "$(grep -c -x BOUNDARY_STRUCTURE "$MOCK_LOG")" -eq 2 ] \
     && [ "$(grep -c -x BOUNDARY_BACKLOG "$MOCK_LOG")" -eq 1 ]; then
    ok "最终结构漂移时短路 backlog，并在切流前拒绝发布"
  else
    bad "boundary 结构/backlog 探测未按结构就绪状态短路" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
fi

if run_deploy health blue; then
  bad "health 失败应退出非零" ""
else
  assert_absent "health 失败后不切流" SWITCH
  assert_absent "health 失败后不迁移" MIGRATE
  [ -n "$(event_line CLEAN_RELEASE_PROCESSES)" ] \
    && ok "health 失败后自动回收候选节点" \
    || bad "health 失败后遗留候选节点" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

if MOCK_BOUNDARY_READY=0 run_deploy health blue; then
  bad "boundary bootstrap 新节点失败时部署应退出非零" ""
elif [ -n "$(event_line RECOVER_OLD)" ] && [ -n "$(event_line RECOVERY_HEALTH)" ]; then
  ok "boundary bootstrap 切流前失败会自动恢复旧节点并检查健康"
else
  bad "boundary bootstrap 切流前失败未恢复旧节点" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

if run_deploy stop blue; then
  [ -n "$(event_line CLEAN_RELEASE_PROCESSES)" ] && [ -n "$(event_line MIGRATE)" ] \
    && ok "旧节点优雅停止失败后精确回收进程并继续迁移" \
    || bad "旧节点优雅停止失败后未完成定向回收" "$(tr '\n' ',' <"$MOCK_LOG")"
else
  bad "旧节点优雅停止失败不应阻断可恢复发布" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_NGINX_PORT=9802 \
   TEST_LEGACY_PORT=9802 \
   TEST_TSID_BLUE_NODE_ID=1 \
   TEST_TSID_GREEN_NODE_ID=2 \
   TEST_LEGACY_STOP_ACK=I-CONFIRM-OLD-WRITER-STOPPED \
   run_deploy stop_timeout legacy; then
  [ -n "$(event_line CLEAN_RELEASE_PROCESSES)" ] \
    && [ -n "$(event_line DAEMON)" ] \
    && [ -n "$(event_line SWITCH)" ] \
    && ok "legacy 9802 优雅停止超时后精确回收并继续发布" \
    || bad "legacy 9802 超时回收后未完成发布" "$(tr '\n' ',' <"$MOCK_LOG")"
else
  bad "legacy 9802 优雅停止超时不应阻断可恢复发布" "$(<"$TMP_ROOT/output.log")"
fi

if run_deploy port_open blue; then
  bad "停止返回成功但旧端口仍开时应退出非零" ""
else
  assert_absent "旧端口仍开放时不迁移" MIGRATE
fi

if run_deploy old_s2c_archive blue; then
  bad "旧归档 worker 未声明 S2C 契约，蓝绿应拒绝并行启动" ""
else
  assert_absent "旧归档契约拒绝启动候选" DAEMON
  grep -q '活动槽无法安全消费 WAL S2C' "$TMP_ROOT/output.log" \
    && ok "候选启动确由归档契约拒绝" \
    || bad "候选启动没有触达归档契约" "$(cat "$TMP_ROOT/output.log")"
fi

if run_deploy pg30_pretraffic blue; then
  bad "PG30 切流前检查失败时应退出非零" ""
else
  assert_absent "PG30 切流前检查失败时不修改 Nginx" SWITCH
  assert_absent "PG30 切流前检查失败时不停止旧节点" STOP
  assert_absent "PG30 切流前检查失败时不强制回收旧 release" CLEAN_OLD_RELEASE
  assert_absent "PG30 切流前检查失败时不执行切流后迁移" MIGRATE
  if [ "$(grep -xE 'DAEMON|READY_NODE_CHECK|PG30_PREFLIGHT|CLEAN_FAILED_CANDIDATE' "$MOCK_LOG" | paste -sd ' ' -)" \
       = 'DAEMON READY_NODE_CHECK PG30_PREFLIGHT CLEAN_FAILED_CANDIDATE' ] \
     && grep -q 'PG30 Ra 版本、表结构、权限或 C2G 接管覆盖检查失败，拒绝切流' "$TMP_ROOT/output.log"; then
    ok "候选已启动并通过身份检查，PG30 门禁失败后只回收候选"
  else
    bad "未触达 PG30 切流前检查或候选收尾异常" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
  fi
fi

if run_deploy ss_error blue; then
  bad "旧端口状态查询失败时应退出非零" ""
else
  assert_absent "端口状态查询失败时不迁移" MIGRATE
fi

if run_deploy discovery_tool blue; then
  bad "运行色探测工具失败时应退出非零" ""
else
  assert_absent "运行色探测失败时不启动新节点" DAEMON
  assert_absent "运行色探测失败时不迁移" MIGRATE
fi

if run_deploy migrate blue; then
  bad "migrate 失败应退出非零" ""
else
  [ -n "$(event_line MIGRATE)" ] \
    && ok "migrate 失败被真实执行并向上传播" \
    || bad "migrate 失败用例未触达迁移" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

if run_deploy "" blue --no-migrate; then
  assert_absent "--no-migrate 不停止旧节点" STOP
  assert_absent "--no-migrate 不执行迁移" MIGRATE
else
  bad "--no-migrate 外层编排路径应成功返回" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_NGINX_COLOR=none run_deploy "" none; then
  bad "首次安装不得在未切流时谎报成功" ""
elif grep -q '缺少可验证的蓝绿 upstream' "$TMP_ROOT/output.log" \
     && ! grep -qE '^(EXPAND|DAEMON|SWITCH|STOP|MIGRATE)$' "$MOCK_LOG"; then
  ok "首次安装缺少预置 upstream 时在构建、启动和迁移前 fail-closed"
else
  bad "首次安装缺少 upstream 的错误文案异常" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_NGINX_COLOR=none run_deploy "" none --no-migrate; then
  bad "首次安装不得接受 --no-migrate" ""
else
  assert_absent "首次安装拒绝 --no-migrate 后不启动节点" DAEMON
  assert_absent "首次安装拒绝 --no-migrate 后不迁移" MIGRATE
fi

if MOCK_NGINX_COLOR=green run_deploy "" none; then
  recover="$(event_line RECOVER_OLD)"
  daemon="$(event_line DAEMON)"
  if [ -n "$recover" ] && [ -n "$daemon" ] && [ "$recover" -lt "$daemon" ]; then
    ok "双端口停机但 Nginx 指向 green 时先恢复原节点再继续蓝绿发布"
  else
    bad "已有部署停机时未优先恢复 Nginx 当前节点" "$(tr '\n' ',' <"$MOCK_LOG")"
  fi
else
  bad "已有部署停机恢复后的蓝绿发布应成功" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_NGINX_COLOR=green MOCK_RECOVERY_FAIL=1 run_deploy "" none; then
  bad "Nginx 当前节点恢复不健康时应退出非零" ""
else
  assert_absent "原节点恢复不健康时不启动目标节点" DAEMON
  assert_absent "原节点恢复不健康时不执行迁移" MIGRATE
  assert_absent "原节点恢复不健康时不切流" SWITCH
fi

if MOCK_NGINX_COLOR=green MOCK_BOUNDARY_READY=0 run_deploy health none; then
  bad "停机恢复后再次发生切流前失败应退出非零" ""
elif [ "$(grep -c -x RECOVER_OLD "$MOCK_LOG")" -eq 2 ] \
     && [ "$(grep -c -x RECOVERY_HEALTH "$MOCK_LOG")" -eq 2 ]; then
  ok "停机预恢复不会耗尽后续切流前失败的自动恢复机会"
else
  bad "停机预恢复后再次失败未二次恢复原节点" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

# First typed writer activation must follow the complete old drain and schema migration.
if TEST_READER_ADMIN_NODE=journal@127.0.0.1 run_deploy reader_legacy_success blue \
  && [ "$(event_line MIGRATE)" -lt "$(event_line READER_FIRST)" ]; then
  ok "首轮 remote reader floor 在旧槽退出和迁移后提交"
else
  bad "首轮 remote reader floor 时序失败" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi

if TEST_READER_ADMIN_NODE=journal@127.0.0.1 MOCK_NGINX_PORT=9802 TEST_LEGACY_PORT=9802 TEST_LEGACY_STOP_ACK=I-CONFIRM-OLD-WRITER-STOPPED run_deploy reader_legacy_success legacy \
  && [ "$(event_line READER_OLD_PROBE)" -lt "$(event_line STOP)" ] \
  && [ "$(event_line STOP)" -lt "$(event_line DAEMON)" ] \
  && [ "$(event_line MIGRATE)" -lt "$(event_line READER_FIRST)" ]; then
  ok "legacy remote 先证明旧身份再停旧槽"
else
  bad "legacy remote 旧身份/停旧时序错误" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi

if TEST_READER_ADMIN_NODE="" MOCK_NGINX_PORT=9802 TEST_LEGACY_PORT=9802 TEST_LEGACY_STOP_ACK=I-CONFIRM-OLD-WRITER-STOPPED run_deploy reader_missing_admin legacy; then
  bad "legacy remote 缺 Journal admin 仍发布" "$(cat "$TMP_ROOT/output.log")"
else
  assert_absent "legacy remote 缺授权不停止旧槽" STOP
  assert_absent "legacy remote 缺授权不启动候选" DAEMON
  assert_absent "legacy remote 缺授权不开放 floor" READER_FIRST
fi

if TEST_READER_ADMIN_NODE=journal@127.0.0.1 run_deploy reader_rollover blue \
  && [ "$(event_line READER_ADD)" -lt "$(event_line SWITCH)" ] \
  && [ "$(event_line MIGRATE)" -lt "$(event_line READER_RETIRE)" ]; then
  ok "remote reader rollover 先纳入兼容reader再退旧"
else
  bad "remote reader rollover 时序失败" "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi

for failure in reader_same_cert reader_missing_admin reader_auth_fail; do
  if [ "$failure" = reader_missing_admin ]; then admin=""; else admin=journal@127.0.0.1; fi
  if TEST_READER_ADMIN_NODE="$admin" run_deploy "$failure" blue; then
    bad "remote reader $failure 未拒绝" "$(cat "$TMP_ROOT/output.log")"
  else
    assert_absent "remote reader $failure 未切流" SWITCH
    assert_absent "remote reader $failure 未开放 floor" READER_FIRST
  fi
done

if TEST_READER_ADMIN_NODE=journal@127.0.0.1 run_deploy reader_bad_drain blue; then
  bad "remote reader 未排空仍开放" "$(cat "$TMP_ROOT/output.log")"
else
  assert_absent "remote reader 旧槽端口未关闭，不提交 floor" READER_FIRST
fi

if run_rollback "" green && grep -q -x ROLLBACK "$MOCK_LOG"; then
  ok "两色同时存活时按 Nginx 当前 green 精确回滚到 blue"
else
  bad "green → blue 回滚路径失败" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

if run_rollback old_s2c_archive green; then
  bad "旧归档 worker 未声明 S2C 契约，回滚应失败" ""
else
  assert_absent "旧归档契约拒绝 Nginx 回切" ROLLBACK
  grep -q '回滚槽无法安全消费 WAL S2C' "$TMP_ROOT/output.log" \
    && ok "回切确由归档契约拒绝" \
    || bad "回切没有触达归档契约" "$(cat "$TMP_ROOT/output.log")"
fi

# A missing/obsolete reader contract must refuse before Nginx or old process changes.
for failure in c2g_reader_missing c2g_reader_old; do
  if run_rollback "$failure" green; then
    bad "rollback C2G reader compatibility $failure was allowed" "$(cat "$TMP_ROOT/output.log")"
  elif grep -q -x ROLLBACK "$MOCK_LOG"; then
    bad "rollback C2G reader compatibility $failure still changed upstream" "$(cat "$TMP_ROOT/output.log")"
  else
    ok "rollback C2G reader compatibility $failure refused"
  fi
done

if run_rollback rollback_unknown green; then
  bad "未知或非唯一 upstream 应拒绝回滚" ""
else
  assert_absent "未知 upstream 未修改 Nginx" ROLLBACK
fi

if run_rollback rollback_health green; then
  bad "回滚目标健康失败应拒绝切流" ""
else
  assert_absent "不健康回滚目标未修改 Nginx" ROLLBACK
fi

if run_rollback rollback_sed green; then
  bad "upstream 替换未生效应返回失败" ""
else
  ok "upstream 替换未生效不会谎报回滚成功"
fi

if run_rollback rollback_reload green; then
  bad "Nginx reload 失败应恢复磁盘配置并返回失败" ""
else
  ok "Nginx reload 失败会恢复备份配置"
fi

# ---------------------------------------------------------------------------
# Run the real selector and marker commands under a private directory. No SSH.
if (
  PROJECT_DIR="$(cd "$TMP_ROOT" && pwd -P)/b38"
  LEGACY_PORT=9800
  LEGACY_RELEASE_DIR="$PROJECT_DIR/imboy-1-old"
  OTHER="$PROJECT_DIR/imboy-2-other"
  mkdir -p "$PROJECT_DIR" || exit 1
  eval "$(sed -n '/^slot_binding_script()/,/^# 保留端口探测/p' "$DEPLOY")"
  safe_release_dir() { [[ "$1" == "$PROJECT_DIR"/imboy-* ]]; }
  find_running_release_for_port() { printf '%s\n' "$LEGACY_RELEASE_DIR"; }
  ssh_exec() { bash -c "$1"; }
  ssh_capture() { bash -c "${1//\/usr\/local\/imboy-/$PROJECT_DIR/imboy-}"; }
  for slot in "$LEGACY_RELEASE_DIR" "$OTHER"; do
    mkdir -p "$slot/bin" "$slot/releases/1" "$slot/etc" || exit 2
    printf '#!/bin/sh\nexit 99\n' >"$slot/bin/imboy"
    chmod +x "$slot/bin/imboy"
    echo "{http_port, $LEGACY_PORT}" >"$slot/releases/1/sys.config"
    echo '-name same@127.0.0.1' >"$slot/releases/1/vm.args"
    echo 'original' >"$slot/etc/source-head"
  done
  # Ambiguity must not be converted into a legacy fallback.
  if find_stopped_release_for_port "$LEGACY_PORT" >/dev/null 2>&1; then exit 3; fi
  # A unique never-healthy directory is also untrusted. Explicit legacy ownership
  # still allows that exact configured root, but never an unrelated unique match.
  printf '%s\n' '{http_port, 9999}' >"$OTHER/releases/1/sys.config"
  EXPECTED_LEGACY="$LEGACY_RELEASE_DIR"
  [ "$(find_stopped_release_for_port "$LEGACY_PORT")" = "$EXPECTED_LEGACY" ] || exit 9
  LEGACY_RELEASE_DIR=""
  status=0
  find_stopped_release_for_port "$LEGACY_PORT" >"$PROJECT_DIR/unbound.out" 2>"$PROJECT_DIR/unbound.err" || status=$?
  [ "$status" -eq 2 ] && [ ! -s "$PROJECT_DIR/unbound.out" ] \
    && grep -q 'B38: stopped release.*not bound' "$PROJECT_DIR/unbound.err" || exit 10
  LEGACY_RELEASE_DIR="$OTHER"
  if find_stopped_release_for_port "$LEGACY_PORT" >/dev/null 2>&1; then exit 11; fi
  LEGACY_RELEASE_DIR="$EXPECTED_LEGACY"
  echo "{http_port, $LEGACY_PORT}" >"$OTHER/releases/1/sys.config"
  pin_release_for_port "$LEGACY_PORT" "$LEGACY_RELEASE_DIR" || exit 4
  touch "$OTHER"
  [ "$(find_stopped_release_for_port "$LEGACY_PORT")" = "$LEGACY_RELEASE_DIR" ] || exit 5
  echo changed >"$LEGACY_RELEASE_DIR/etc/source-head"
  if find_stopped_release_for_port "$LEGACY_PORT" >/dev/null 2>&1; then exit 6; fi
  echo original >"$LEGACY_RELEASE_DIR/etc/source-head"
  echo '-name wrong@127.0.0.1' >"$LEGACY_RELEASE_DIR/releases/1/vm.args"
  if find_stopped_release_for_port "$LEGACY_PORT" >/dev/null 2>&1; then exit 7; fi
  printf 'invalid\n' >"$PROJECT_DIR/.imboy-slot-$LEGACY_PORT"
  if find_stopped_release_for_port "$LEGACY_PORT" >/dev/null 2>&1; then exit 8; fi
  exit 0
); then
  ok 'B38: 未绑定的失败首装不会被复活；显式 legacy 或验证标记才可选中'
else
  bad 'B38: 实际 release 选择与指纹校验失败' "$?"
fi

# Root-scoped cleanup must not confuse a sibling release with a common prefix.
# Redirect procfs to fake files and replace the signal command before evaluation.
if (
  eval "$(sed -n '/^stop_release_processes()/,/^}/p' "$DEPLOY")"
  F="$TMP_ROOT/fakeproc"
  A=/usr/local/imboy-1-a
  B=/usr/local/imboy-1-ab
  safe_release_dir() { [ "$1" = "$A" ]; }
  mkdir -p "$F"/{self,700001,700002,700003,700004}
  echo sh >"$F/self/comm"
  for pid in 700001 700002; do echo heart >"$F/$pid/comm"; done
  for pid in 700003 700004; do echo beam.smp >"$F/$pid/comm"; done
  printf 'HEART_COMMAND="%s/bin/imboy" "daemon"\0' "$A" >"$F/700001/environ"
  printf 'HEART_COMMAND="%s/bin/imboy" "daemon"\0' "$B" >"$F/700002/environ"
  printf 'beam.smp\0-root\0%s\0' "$A" >"$F/700003/cmdline"
  printf 'beam.smp\0-root\0%s\0' "$B" >"$F/700004/cmdline"
  ssh_exec() (
    local cmd
    cmd="${1//\/proc\//$F/}"
    cmd="${cmd//kill -/signal_fixture -}"
    [[ "$cmd" != *"kill "* && "$cmd" != *"/proc/"* ]] || exit 3
    sleep() { :; }
    signal_fixture() {
      printf '%s %s\n' "$1" "$2" >>"$F/signals"
      if [ "${IGNORE_SIGNAL:-0}" = 0 ]; then echo gone >"$F/$2/comm"; fi
    }
    eval "$cmd"
  )
  stop_release_processes "$A" || exit 4
  [ "$(cat "$F/signals")" = $'-TERM 700001\n-TERM 700003' ] || exit 5
  echo beam.smp >"$F/700003/comm"
  if IGNORE_SIGNAL=1 stop_release_processes "$A"; then exit 6; fi
  [ "$(tail -n 1 "$F/signals")" = '-KILL 700003' ] || exit 7
  exit 0
); then
  ok 'B38: 精确命中本槽 heart 和 BEAM，共前缀目录不受影响，未停净拒绝继续'
else
  bad 'B38: 进程回收范围或残留检查错误' "$?"
fi

if run_deploy ambiguous_slot none; then
  bad 'B38: 原槽多解不得退化为首次部署' ""
else
  assert_absent 'B38: 原槽多解不启动候选' DAEMON
  assert_absent 'B38: 原槽多解不恢复错误目录' RECOVER_OLD
  grep -q 'B38:' "$TMP_ROOT/output.log" || bad 'B38: 应报告槽位冲突' "$(cat "$TMP_ROOT/output.log")"
fi
if run_deploy missing_launch_timeout blue; then
  bad '启动超时工具未通过不得继续' ""
else
  assert_absent '缺少兼容启动超时工具不停旧节点' STOP
  assert_absent '缺少兼容启动超时工具不启动候选' DAEMON
fi
if run_deploy launch_timeout blue; then
  bad '候选 daemon 超时须失败退出' ""
else
  assert_absent '候选 daemon 超时不切流' SWITCH
  if grep -qx CLEAN_FAILED_CANDIDATE "$MOCK_LOG"; then
    ok '候选 daemon 超时只执行归属明确的回收'
  else
    bad '候选 daemon 超时没有回收已确认归属的候选' "$(cat "$MOCK_LOG")"
  fi
fi
if run_deploy launch_unknown blue; then
  bad '候选归属丢失须失败退出' ""
else
  assert_absent '候选归属丢失不得清理候选' CLEAN_FAILED_CANDIDATE
  assert_absent '候选归属丢失不得自动恢复旧节点' RECOVER_OLD
fi
if run_deploy launch_no_attempt blue; then
  bad '启动尝试标记未建立须失败退出' ""
else
  assert_absent '无本次启动证明不得清理候选' CLEAN_FAILED_CANDIDATE
  assert_absent '无本次启动证明不得自动恢复旧节点' RECOVER_OLD
fi
if run_deploy pin_failed blue; then
  bad 'B38: 身份固化失败不得停旧节点' ""
else
  assert_absent 'B38: 身份固化失败不停旧节点' STOP
fi
if ( MOCK_RB_MV_REL=58 MOCK_RB_MV_STORE=60 MOCK_RB_JDIR=/var/lib/imboy/journal \
     MOCK_RB_NO_OWNER=1 MOCK_RB_BACKUP=/var/lib/imboy/journal.preupgrade-20261216T000000Z \
     run_rollback rollback_health green ); then
  bad 'B38: 无法归属的运行实例不允许执行降版' ""
else
  assert_absent 'B38: 未知实例不得按端口停机' STOP
  assert_absent 'B38: 未知实例不得换入备份' ROLLBACK_RESTORE
  grep -q 'B38:' "$TMP_ROOT/output.log" || bad 'B38: 未触发未知实例拒绝' "$(cat "$TMP_ROOT/output.log")"
fi

# S6：rollback 升级后写入守卫（b31_rollback_restore）
#   无写入（基线一致）→ 允许恢复；有写入/基线缺失 → 拒绝且不换入/不 ROLLBACK。
# ---------------------------------------------------------------------------
if ( MOCK_RB_MV_REL=58 MOCK_RB_MV_STORE=60 MOCK_RB_JDIR=/var/lib/imboy/journal \
      MOCK_RB_BACKUP=/var/lib/imboy/journal.preupgrade-20261216T000000Z \
      MOCK_RB_BASELINE_OUT='POSTUPGRADE_BASELINE=UNCHANGED business_entries=1 business_log_sha256=abc' \
      run_rollback rollback_health green ) \
   && grep -qx ROLLBACK_RESTORE "$MOCK_LOG" \
   && grep -qx ROLLBACK "$MOCK_LOG" \
   && grep -q 'B-31 升级后基线一致' "$TMP_ROOT/output.log" \
   && grep -q 'B-31 降版恢复完成' "$TMP_ROOT/output.log"; then
  ok 'rollback 升级后无业务写入（基线一致）允许恢复并切回旧槽'
else
  bad 'rollback 无写入恢复路径失败' "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi

if ( MOCK_RB_MV_REL=58 MOCK_RB_MV_STORE=60 MOCK_RB_JDIR=/var/lib/imboy/journal \
      MOCK_RB_BACKUP=/var/lib/imboy/journal.preupgrade-20261216T000000Z \
      MOCK_RB_BASELINE_OUT='POSTUPGRADE_BASELINE=CHANGED reason=business_log_changed baseline_entries=1 current_entries=2 baseline_sha256=abc current_sha256=def max_log_index=2' \
      run_rollback rollback_health green ); then
  bad 'rollback 有升级后新写入仍被放行' "$(cat "$TMP_ROOT/output.log")"
else
  assert_absent '有写入时拒绝恢复不执行换入' ROLLBACK_RESTORE
  assert_absent '有写入时拒绝回滚不切换 Nginx' ROLLBACK
  if grep -q 'journal_postupgrade_writes_present' "$TMP_ROOT/output.log" \
     && grep -q '升级后 Journal 存储已前进/存在新的业务写入' "$TMP_ROOT/output.log"; then
    ok 'rollback 升级后有新业务写入被拒绝（journal_postupgrade_writes_present）'
  else
    bad '写入拒绝文案缺失' "$(cat "$TMP_ROOT/output.log")"
  fi
fi

if ( MOCK_RB_MV_REL=58 MOCK_RB_MV_STORE=60 MOCK_RB_JDIR=/var/lib/imboy/journal \
      MOCK_RB_BACKUP=/var/lib/imboy/journal.preupgrade-20261216T000000Z \
      MOCK_RB_BASELINE_OUT='POSTUPGRADE_BASELINE=INVALID reason=baseline_missing' \
      run_rollback rollback_health green ); then
  bad 'rollback 基线缺失仍被放行' "$(cat "$TMP_ROOT/output.log")"
else
  assert_absent '基线缺失拒绝恢复不执行换入' ROLLBACK_RESTORE
  if grep -q 'journal_postupgrade_baseline_missing' "$TMP_ROOT/output.log"; then
    ok 'rollback 升级后基线缺失被拒绝（journal_postupgrade_baseline_missing）'
  else
    bad '基线缺失拒绝文案缺失' "$(cat "$TMP_ROOT/output.log")"
  fi
fi

if ( MOCK_RB_MV_REL=58 MOCK_RB_MV_STORE=60 MOCK_RB_JDIR=/var/lib/imboy/journal \
      MOCK_RB_BACKUP=/var/lib/imboy/journal.preupgrade-20261216T000000Z \
      MOCK_RB_BASELINE_OUT='POSTUPGRADE_BASELINE=INVALID reason=baseline_unparsable' \
      run_rollback rollback_health green ); then
  bad 'rollback 基线损坏仍被放行' "$(cat "$TMP_ROOT/output.log")"
else
  assert_absent '基线损坏拒绝恢复不执行换入' ROLLBACK_RESTORE
  if grep -q 'journal_postupgrade_baseline_invalid' "$TMP_ROOT/output.log"; then
    ok 'rollback 升级后基线损坏被拒绝（journal_postupgrade_baseline_invalid）'
  else
    bad '基线损坏拒绝文案缺失' "$(cat "$TMP_ROOT/output.log")"
  fi
fi

echo
if run_deploy enumerate_target blue; then
  bad "release 残留枚举失败必须终止发布" ""
else
  assert_absent "release 残留枚举失败不启动新节点" DAEMON
  assert_absent "release 残留枚举失败不切流" SWITCH
  assert_absent "release 残留枚举失败不执行迁移" MIGRATE
  # 枚举失败必须给出明确错误文案（脚本 fail 的现状契约：
  # blue_green_deploy.sh 清理步「无法枚举 release 残留，拒绝继续发布」）
  if grep -q '无法枚举 release 残留，拒绝继续发布' "$TMP_ROOT/output.log"; then
    ok "release 残留枚举失败返回明确错误"
  else
    bad "release 残留枚举失败返回明确错误" "$(cat "$TMP_ROOT/output.log")"
  fi
fi
if run_deploy relx_mismatch blue --offline; then
  bad '生产 relx 配置与发布版本不匹配仍被放行' ""
elif grep -qx RELX_GUARD "$MOCK_LOG" && ! grep -qxE 'BUILD|INSTALL|STOP|DAEMON|SWITCH' "$MOCK_LOG" \
     && grep -q '生产 relxpro.config 与提交/版本不一致' "$TMP_ROOT/output.log"; then
  ok '生产 relx 不一致在构建和任何启停前被明确拒绝'
else
  bad '生产 relx 不一致未在正确的时序拒绝' "$(cat "$TMP_ROOT/output.log")"
fi
if run_deploy "" blue; then
  if [ "$(event_line LOCK_ACQUIRED)" -lt "$(event_line RELX_GUARD)" ] \
    && [ "$(event_line RELX_GUARD)" -lt "$(event_line BUILD)" ] \
    && grep -qx RELX_PROVENANCE "$MOCK_LOG" \
    && [ "$(event_line BUILD)" -lt "$(event_line INSTALL)" ] \
    && [ "$(event_line INSTALL)" -lt "$(event_line DAEMON)" ] \
    && [ "$(event_line MIGRATE)" -lt "$(event_line LOCK_RELEASED)" ]; then
    ok "锁覆盖 relx 核验、构建/指纹安装、启动、切流和迁移，结束后释放"
  else
    bad "隔离构建与部署锁时序错误" "$(cat "$MOCK_LOG")"
  fi
  if grep -q '阶段耗时: 编译与 release 组装=' "$TMP_ROOT/output.log" \
    && grep -q '总耗时=.*exit=0' "$TMP_ROOT/output.log"; then
    ok "成功路径输出阶段计时和总耗时"
  else
    bad "成功路径缺少耗时" "$(cat "$TMP_ROOT/output.log")"
  fi
  installed="$MOCK_PROJECT_DIR/install-$TEST_VSN-$TEST_CANDIDATE_NODE"
  if [ -x "$installed/bin/imboy" ] && grep -qx runtime "$installed/erts-fixture/bin/beam.smp"; then
    ok "直接安装保留启动脚本权限和自包含 ERTS"
  else
    bad "直接安装遗漏运行时或启动脚本权限" "$installed"
  fi
  if [ ! -e "$installed/log/historical.log" ] \
    && grep -qx foreign "$MOCK_PROJECT_DIR/_rel/imboy/log/historical.log"; then
    ok "独立构建不携带或删除旧输出目录的历史日志"
  else
    bad "独立构建污染产物或删除历史日志" ""
  fi
else
  bad "隔离构建成功路径失败" "$(cat "$TMP_ROOT/output.log")"
fi

exec 8>"$MOCK_PROJECT_DIR/.imboy-deploy.lock"
"$MOCK_BIN/flock" -n 8 || exit 1
if run_deploy "" blue; then
  bad "锁冲突必须拒绝第二次部署" ""
else
  assert_absent "锁冲突不构建" BUILD
  assert_absent "锁冲突不切流" SWITCH
fi
if [ -f "$MOCK_PROJECT_DIR/.imboy-deploy.lock" ]; then
  ok "锁冲突不移除其他部署的锁"
else
  bad "锁冲突移除了其他部署的锁" ""
fi
exec 8>&-

for failure in build install build_dir lock_drop; do
  if run_deploy "$failure" blue; then
    bad "$failure 失败必须拒绝发布" ""
  else
    assert_absent "$failure 失败不启动新节点" DAEMON
    assert_absent "$failure 失败不切流" SWITCH
    exec 8>"$MOCK_PROJECT_DIR/.imboy-deploy.lock"
    if "$MOCK_BIN/flock" -n 8 && grep -qx LOCK_RELEASED "$MOCK_LOG" \
      && grep -q '总耗时=.*exit=1' "$TMP_ROOT/output.log"; then
      ok "$failure 失败释放锁且记录失败耗时"
    else
      bad "$failure 失败未释放锁或缺少失败耗时" "$(cat "$TMP_ROOT/output.log")"
    fi
    exec 8>&-
  fi
done

run_deploy hold_build blue &
test_deploy_job=$!
for ((i=0; i<100; i++)); do
  [ ! -f "$MOCK_LOG.deploy-pid" ] || break
  sleep 0.05
done
if [ -f "$MOCK_LOG.deploy-pid" ]; then
  kill -TERM "$(cat "$MOCK_LOG.deploy-pid")"
  touch "$MOCK_LOG.unblock"
  wait "$test_deploy_job"
  interrupted_status=$?
  exec 8>"$MOCK_PROJECT_DIR/.imboy-deploy.lock"
  if [ "$interrupted_status" -eq 143 ] && "$MOCK_BIN/flock" -n 8; then
    ok "中断部署保留退出码143并释放内核锁"
  else
    bad "中断部署未释放锁或退出码错误" "exit=$interrupted_status; $(cat "$TMP_ROOT/output.log")"
  fi
  exec 8>&-
  assert_absent "中断部署不启动候选" DAEMON
else
  wait "$test_deploy_job" || true
  bad "中断测试未进入构建阶段" "$(cat "$TMP_ROOT/output.log")"
fi

# ---------------------------------------------------------------------------
# P0-03 / S1：Journal 升级前备份条件化（A/B 跳过、C 备份、D/未知 fail-closed）
# 与启动守卫 release 侧输入（boot_guard_run 带 --release-lib-dir）。
# ---------------------------------------------------------------------------
# C 类升级（release=60 > on-disk=58）：需要整库备份，且备份先于重签。
rm -f -- "$MOCK_LOG.upgrade"
if run_deploy '' blue --offline \
   && grep -q 'journal_upgrade_backup=needed reason=machine_version_upgrade release=60 on_disk=58' "$TMP_ROOT/output.log" \
   && grep -qx JOURNAL_BACKUP "$MOCK_LOG" \
   && grep -q 'Journal 升级前备份完成' "$TMP_ROOT/output.log" \
   && grep -qx POSTUPGRADE_BASELINE "$MOCK_LOG" \
   && grep -q 'Journal 升级后基线已记录' "$TMP_ROOT/output.log"; then
  ok 'C 类升级（v58→v60）执行升级前整库备份并记录升级后基线'
else
  bad 'C 类升级未执行升级前整库备份' "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# S6：升级后基线写入失败 → 拒绝切流（fail-closed，不 SWITCH）。
if ! MOCK_POSTUPGRADE_BASELINE_FAIL=1 run_deploy '' blue --offline; then
  assert_absent '升级后基线写入失败不切流' SWITCH
  if grep -q '记录 Journal 升级后基线失败' "$TMP_ROOT/output.log"; then
    ok '升级后基线写入失败拒绝切流并保留现场'
  else
    bad '升级后基线写入失败处置文案缺失' "$(cat "$TMP_ROOT/output.log")"
  fi
else
  bad '升级后基线写入失败未被拒绝' "$(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# B 类：同提交且同名的健康槽只允许离线幂等复核，不重建、不改身份。
if MOCK_RELEASE_EXISTS=1 MOCK_ACTIVE_RELEASE_DIR="$TEST_CANDIDATE_DIR" \
   MOCK_JOURNAL_MV_LINE='journal_machine_version=release=60 on_disk=60' \
   run_deploy '' blue --offline \
   && grep -qx DB_VERIFY "$MOCK_LOG" \
   && grep -q '重复部署直接成功' "$TMP_ROOT/output.log" \
   && ! grep -qxE 'JOURNAL_BACKUP|BUILD|STOP|DAEMON|OFFLINE_MIGRATE' "$MOCK_LOG"; then
  ok 'B 类同提交同版本重跑复用已核验的活动槽，不停写或备份'
else
  bad 'B 类同提交同版本重跑未复用活动槽' "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# A 类：同版本共享目录换名也有离线窗口（停旧早于重签、启新与切流）。
# 此桩仅证明操作顺序，不能替代新旧真实连接的停机计时。
if MOCK_JOURNAL_MV_LINE='journal_machine_version=release=60 on_disk=60' \
   run_deploy '' blue --offline \
   && grep -q 'journal_upgrade_backup=skip reason=same_version release=60 on_disk=60' "$TMP_ROOT/output.log" \
   && ! grep -qx JOURNAL_BACKUP "$MOCK_LOG" \
   && grep -q 'Journal 原地重签' "$TMP_ROOT/output.log" \
   && [ "$(grep -xE 'STOP|JOURNAL_REKEY_MUTATION|DAEMON|READY_NODE_CHECK|PG30_PREFLIGHT|SWITCH' "$MOCK_LOG" | paste -sd ' ' -)" \
        = 'STOP JOURNAL_REKEY_MUTATION DAEMON READY_NODE_CHECK PG30_PREFLIGHT SWITCH' ]; then
  ok 'A 类同版本共享目录换名不做整库备份，仍先停旧，再重签、启新、核验与切流'
else
  bad 'A 类同版本换名的备份策略、重签或离线时序异常' "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# 全新 store（JOURNAL_STORE=NEW，无 journal_machine_version 行）→ 跳过备份，不重签。
if MOCK_JOURNAL_STORE_LINE='JOURNAL_STORE=NEW data_dir=/var/lib/imboy/journal' \
   MOCK_JOURNAL_MV_LINE='' \
   run_deploy '' blue --offline \
   && grep -q 'journal_upgrade_backup=skip reason=fresh_store' "$TMP_ROOT/output.log" \
   && ! grep -qx JOURNAL_BACKUP "$MOCK_LOG" \
   && grep -q 'Journal 未绑定落盘成员' "$TMP_ROOT/output.log"; then
  ok '全新 Journal store 跳过升级前备份与重签'
else
  bad '全新 Journal store 仍触发备份或重签' "$(tr '\n' ',' <"$MOCK_LOG") $(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# D 类：落盘版本高于候选（v60→v58）→ 启动守卫在停旧节点前拒绝，要求走备份恢复。
if ! MOCK_JOURNAL_GUARD_FAIL='BOOT_CONFIG=FAIL journal_machine_version_ahead_of_release persisted 60 release 58' \
     run_deploy '' blue --offline; then
  assert_absent 'D 类降版在停旧节点前被拒（不 STOP）' STOP
  assert_absent 'D 类降版不进入备份' JOURNAL_BACKUP
  if grep -q 'journal_machine_version_ahead_of_release' "$TMP_ROOT/output.log" \
     && grep -q '回滚必须走升级前备份恢复' "$TMP_ROOT/output.log"; then
    ok 'D 类降版拒绝文案给出备份恢复路径'
  else
    bad 'D 类降版拒绝文案缺少处置提示' "$(cat "$TMP_ROOT/output.log")"
  fi
else
  bad 'D 类降版未被启动守卫拒绝' "$(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# release 版本未知（beam 缺失/加载失败/非整数）→ fail-closed，停旧节点前拒绝；蓝绿模式同样拒绝。
if ! MOCK_JOURNAL_GUARD_FAIL='BOOT_CONFIG=FAIL journal_machine_version_release_unknown no_release_lib' \
     run_deploy '' blue; then
  assert_absent '蓝绿模式 release 未知不启动候选' DAEMON
  assert_absent '蓝绿模式 release 未知不切流' SWITCH
  if grep -q 'journal_machine_version_release_unknown' "$TMP_ROOT/output.log" \
     && grep -q '候选 release 的 Journal 机器版本无法确定' "$TMP_ROOT/output.log"; then
    ok '蓝绿模式 release 机器版本 unknown 在启停前拒绝'
  else
    bad 'release 机器版本 unknown 拒绝文案不完整' "$(cat "$TMP_ROOT/output.log")"
  fi
else
  bad 'release 机器版本 unknown 未被拒绝（fail-open）' "$(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# override 与实际 beam 版本不一致 / 无法核对 → fail-closed。
if ! MOCK_JOURNAL_GUARD_FAIL='BOOT_CONFIG=FAIL journal_machine_version_override_mismatch declared 60 actual 58' \
     run_deploy '' blue; then
  assert_absent 'override 不一致不启动候选' DAEMON
  if grep -q 'journal_machine_version_override_mismatch' "$TMP_ROOT/output.log" \
     && grep -q '禁止通过降级/伪报版本号绕过守卫' "$TMP_ROOT/output.log"; then
    ok 'override 版本不一致被拒绝并给出处置'
  else
    bad 'override 版本不一致处置文案缺失' "$(cat "$TMP_ROOT/output.log")"
  fi
else
  bad 'override 版本不一致未被拒绝' "$(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# 落盘 unknown/none（已有成员）→ fail-closed，停旧节点前拒绝。
if ! MOCK_JOURNAL_GUARD_FAIL='BOOT_CONFIG=FAIL journal_machine_version_on_disk_none member_present' \
     run_deploy '' blue --offline; then
  assert_absent '落盘 none 不 STOP' STOP
  if grep -q 'journal_machine_version_on_disk_none' "$TMP_ROOT/output.log" \
     && grep -q '无法证明与候选兼容' "$TMP_ROOT/output.log"; then
    ok '落盘机器版本 none/unknown 被拒绝并说明'
  else
    bad '落盘机器版本 none/unknown 处置文案缺失' "$(cat "$TMP_ROOT/output.log")"
  fi
else
  bad '落盘机器版本 none/unknown 未被拒绝' "$(cat "$TMP_ROOT/output.log")"
fi
rm -f -- "$MOCK_LOG.upgrade"

# 恢复测试旋钮默认值，避免临时 env 赋值残留影响后续用例。
unset MOCK_JOURNAL_GUARD_FAIL MOCK_JOURNAL_STORE_LINE MOCK_JOURNAL_MV_LINE
unset MOCK_JOURNAL_BACKUP_FAIL MOCK_JOURNAL_BACKUP_OUT MOCK_REKEY_TXN

# 用真实 Makefile 配方检查 RELX_OUTPUT_DIR，无 Erlang/依赖/共享目录副作用。
if (
  mkdir -p "$TMP_ROOT/prune/ebin" "$TMP_ROOT/prune/_rel/imboy/lib/imboy-fixture" \
    "$TMP_ROOT/prune/output/imboy/lib/imboy-fixture"
  awk '/^imboy-prune-excluded-beams:/{p=1} p{print} /^\.PHONY: imboy-prune-excluded-beams/{exit}' \
    Makefile >"$TMP_ROOT/prune/Makefile"
  printf '\n.PHONY: app\napp:\n' >>"$TMP_ROOT/prune/Makefile"
  cd "$TMP_ROOT/prune" || exit 1
  touch ebin/disabled.beam _rel/imboy/lib/imboy-fixture/preserve \
    output/imboy/lib/imboy-fixture/stale
  make -s imboy-prune-excluded-beams PROJECT=imboy PROJECT_VERSION=fixture \
    PROJECT_BEAM_CACHE_DIR=cache ERLC_EXCLUDE=disabled RELX_OUTPUT_DIR=output >/dev/null || exit 1
  [ ! -e ebin/disabled.beam ] && [ ! -d output/imboy/lib/imboy-fixture ] \
    && [ -f _rel/imboy/lib/imboy-fixture/preserve ]
); then
  ok "feature 裁剪遵循独立输出目录，保留默认输出中的其他产物"
else
  bad "feature 裁剪未遵循 RELX_OUTPUT_DIR" ""
fi
echo "总计: PASS=$PASS FAIL=$FAIL"
[ "$FAIL" -eq 0 ]
