#!/usr/bin/env bash
# 独立 migrate 入口离线测试：验证 Gate 发现的真实节点名会传给迁移 RPC。
set -uo pipefail

cd "$(dirname "$0")/../../.." || exit 1

TMP_ROOT="$(mktemp -d /tmp/imboy_migrate_gate.XXXXXX)"
MOCK_BIN="$TMP_ROOT/bin"
MOCK_LOG="$TMP_ROOT/ssh.log"
MOCK_CALLS="$TMP_ROOT/ssh.calls"
TEST_SCRIPT_DIR="$TMP_ROOT/scripts"
TEST_DEPLOY="$TEST_SCRIPT_DIR/imboy-deploy.sh"
TEST_ENV="$TEST_SCRIPT_DIR/.env.deploy"
TEST_PLUGIN_KEY="$TMP_ROOT/plugin-signing-public.raw"
TEST_SOURCE_HEAD=0123456789abcdef0123456789abcdef01234567
ALTERNATE_SOURCE_HEAD=fedcba9876543210fedcba9876543210fedcba98
TEST_NODE_NAME="prod_${TEST_SOURCE_HEAD:0:9}"
export TEST_SOURCE_HEAD
mkdir -p "$MOCK_BIN" "$TEST_SCRIPT_DIR/lib" "$TMP_ROOT/imboyadmin"

cleanup() {
  rm -rf -- "$TMP_ROOT"
}
trap cleanup EXIT

cp scripts/imboy-deploy.sh "$TEST_DEPLOY"
sed "s|/usr/local/imboy-\"|$TMP_ROOT/imboy-\"|" scripts/lib/offline_migrate.sh >"$TEST_SCRIPT_DIR/lib/offline_migrate.sh"
# 1b2ca499 起 imboy-deploy.sh 对 api/cs/all 惰性 source 生产配置键预检库，
# harness 需同步携带（baseline-drift 机械同步，不改任何 oracle 语义）。
cp scripts/lib/check_prod_config.sh "$TEST_SCRIPT_DIR/lib/check_prod_config.sh"
# 预检库依赖的启动级配置守卫（validate_boot_config.escript）须同树携带。
mkdir -p "$TEST_SCRIPT_DIR/release"
cp scripts/release/validate_boot_config.escript "$TEST_SCRIPT_DIR/release/validate_boot_config.escript"
printf '%s\n' 1.0.0 >"$TMP_ROOT/VERSION"
printf '%s\n' '## [1.0.0] - 2026-09-14' >"$TMP_ROOT/CHANGELOG.md"
printf '%s\n' \
  '{release, {imboy, "0.0.0"}, [' \
  '    imboy' \
  ']}.' >"$TMP_ROOT/relx.config"
cp "$TMP_ROOT/relx.config" "$TMP_ROOT/relxpro.config"
for file in VERSION relx.config relxpro.config; do
  cp "$TMP_ROOT/$file" "$TMP_ROOT/$file.before"
done
printf '0123456789abcdef0123456789abcdef' >"$TEST_PLUGIN_KEY"
printf '%s\n' '{"scripts":{"build":"vite build"}}' >"$TMP_ROOT/imboyadmin/package.json"
cat >"$TEST_SCRIPT_DIR/lib/blue_green_deploy.sh" <<'MOCK'
#!/usr/bin/env bash
printf '%s\n' "$*" >"$BLUE_GREEN_LOG"
printf 'internal=%s\nsource_head=%s\nnode_host=%s\nlegacy_name_migration=%s\nlocal_src_dir=%s\n' \
  "${IMBOY_DEPLOY_INTERNAL:-}" "${IMBOY_DEPLOY_SOURCE_HEAD:-}" "${IMBOY_DEPLOY_NODE_HOST:-}" \
  "${IMBOY_DEPLOY_LEGACY_NAME_MIGRATION:-}" "${IMBOY_LOCAL_SRC_DIR:-}" >>"$BLUE_GREEN_LOG"
exit "${MOCK_BLUE_GREEN_STATUS:-0}"
MOCK
# api 组件收尾自动同步 CS 面（baseline-drift 机械同步，同 check_prod_config.sh
# 模式）：deploy_api 换桩验证主分派序列，deploy_cs 事务内部由
# customer_service_deploy_test.sh 专门覆盖，此处同构换桩只记录调用链。
cat >"$TEST_SCRIPT_DIR/lib/cs_deploy.sh" <<'MOCK'
#!/usr/bin/env bash
cs_validate_config() { printf 'cs_validate_config\n' >>"$CS_FAKE_LOG"; }
cs_resolve_build_paths() { printf 'cs_resolve_build_paths\n' >>"$CS_FAKE_LOG"; }
deploy_cs() { printf 'deploy_cs %s\n' "$*" >>"$CS_FAKE_LOG"; }
MOCK

cat >"$TEST_SCRIPT_DIR/lib/web_deploy.sh" <<'MOCK'
cs_redact() { echo masked; }
web_validate() { return 0; }
web_source_head() { echo "$TEST_SOURCE_HEAD"; }
MOCK

write_env() {
  local nginx_conf="${1:-/etc/nginx/imboy.conf}"
  local admin_remote="${2:-/www/wwwroot/admin}"
  local server_user="${3:-tester}"
  local prodadm_conf="${4:-/etc/nginx/imboy-admin.conf}"
  printf '%s\n' \
  'SERVER_HOST=example.invalid' \
  'SERVER_PORT=2222' \
  'DEPLOY_VSN=1.0.0' \
  'DEPLOY_RELX_CONFIG=relxpro.config' \
  "DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE=$TEST_PLUGIN_KEY" \
  'DEPLOY_PROJECT_DIR=/srv/imboy' \
  'DEPLOY_BRANCH=main' \
  'DEPLOY_BLUE_PORT=9800' \
  'DEPLOY_GREEN_PORT=9801' \
  'DEPLOY_TSID_BLUE_NODE_ID=1' \
  'DEPLOY_TSID_GREEN_NODE_ID=2' \
  'DEPLOY_COOKIE=testcookie' \
  'API_DOMAIN=api.example.invalid' \
  'ADMIN_DOMAIN=admin.example.invalid' \
  'ADMIN_BUILD_DIR=../imboyadmin' \
  'DB_CONTAINER=postgres' \
  'DB_NAME=imboy' \
  'DB_USER=postgres' \
  'DEPLOY_EXPAND_MIGRATIONS="00000064_msg_store_sender_did.up.sql 00000108_group_attachment_anchor.up.sql 00000109_c2g_timeline_generation_boundary.up.sql 00000111_c2g_request_recipient_boundary.up.sql 00000112_e2ee_group_session_attestation.up.sql"' \
  >"$TEST_ENV"
  printf 'SERVER_USER=%q\nNGINX_CONF=%q\nPRODADM_CONF=%q\nADMIN_REMOTE_DIR=%q\n' \
    "$server_user" "$nginx_conf" "$prodadm_conf" "$admin_remote" >>"$TEST_ENV"
}

write_env

cat >"$MOCK_BIN/ssh" <<'MOCK'
#!/usr/bin/env bash
set -u

for last_arg in "$@"; do :; done
cmd="${last_arg:-}"
printf '%s\n' SSH_CALL >>"$MOCK_CALLS"

case "$cmd" in
  "bash -c "*)
    if [[ "${MOCK_OFFLINE_FAIL:-}" == upload ]]; then
      exec bash -c "$cmd" </dev/null
    fi
    if [[ "${MOCK_OFFLINE_FAIL:-}" == archive_metadata ]]; then
      set -o pipefail
      tee "$OFFLINE_RUNS.tar.gz" | bash -c "$cmd"
      exit $?
    fi
    exec bash -c "$cmd"
    ;;
  *"BLUE_STATE="*"ACTIVE_PID="*)
    [ "${MOCK_GATE_STATE:-ok}" = ok ] || exit 2
    printf '%s\n' "${MOCK_CTL_NODE:-08171234@127.0.0.1}"
    ;;
  *"command -v escript"*)
    # check_prod_config 远端守卫执行（1b2ca499）：离线桩回 OK，保证 api 流
    # 事务时序不被新预检阻断（守卫逻辑属生产路径，另有其卡负责）。
    printf 'CONFIG_KEYS_OK\nBOOT_CONFIG=PASS mode=single\n'
    if [[ -n "${MOCK_JOURNAL_MEMBER:-}" ]]; then
      printf 'JOURNAL_STORE=BOUND node=%s\n' "$MOCK_JOURNAL_MEMBER"
    fi
    ;;
  *".imboy-deploy-node-name"*)
    if [[ "${MOCK_TXN_MARKER_UNREADABLE:-0}" == 1 ]]; then
      exit 2
    fi
    if [[ -n "${MOCK_TXN_MARKER:-}" ]]; then
      printf '%s\n' "$MOCK_TXN_MARKER"
    fi
    ;;
  *"deploy-meta.json"*)
    # api 收尾 admin 落后检测：远端 sed 提取后的净 head 值（mock 不执行管道，
    # 须直接回提取结果）。回当前本地 HEAD → admin 已同步、跳过重建（admin
    # 重建触发路径需 bun/realpath/smoke 全套桩，不属本卡序列职责）。
    printf '%s\n' "$TEST_SOURCE_HEAD"
    ;;
  *"manifest.json"*)
    # api 收尾 CS 落后检测：MOCK_CS_HEAD 控制「已同步/落后」两态
    printf '%s\n' "${MOCK_CS_HEAD:-}"
    ;;
  *"] && echo 1"*)
    # api 收尾 CS vhost 存在性探测：MOCK_CS_VHOST 控制「已上线/未上线」两态
    printf '%s\n' "${MOCK_CS_VHOST:-1}"
    ;;
  *"make ctl ARGS="*"db migrate"*)
    printf '%s\n' "$cmd" >>"$MOCK_LOG"
    ;;
esac
exit 0
MOCK

# check_prod_config 守卫先把临时 escript scp 到远端 /tmp：无此桩会走真实
# scp（example.invalid 必然失败）。离线桩直接成功。
cat >"$MOCK_BIN/scp" <<'MOCK'
#!/usr/bin/env bash
printf '%s\n' SCP_CALL >> "$MOCK_CALLS"
exit 0
MOCK
chmod +x "$MOCK_BIN/ssh"
cat >"$MOCK_BIN/rsync" <<'MOCK'
#!/usr/bin/env bash
printf '%s\n' RSYNC_CALL >> "$MOCK_CALLS"
exit 0
MOCK
cat >"$MOCK_BIN/git" <<'MOCK'
#!/usr/bin/env bash
source_head="${TEST_RELEASE_HEAD:-$TEST_SOURCE_HEAD}"
if [[ "$2" == */imboyadmin ]]; then
  source_head="$TEST_SOURCE_HEAD"
fi
case " $* " in
  *" rev-parse --verify refs/tags/"*)
    [[ -d "$2" && "$4" == --verify && ( "$5" == "refs/tags/4.8.0^{commit}" || "$5" == "refs/tags/v0.3.4^{commit}" ) ]]
    ;;
  *" rev-parse HEAD "*) printf '%s\n' "$source_head" ;;
  *" show $source_head:VERSION "*)
    if [[ "${MOCK_OFFLINE_FAIL:-}" == version ]]; then
      echo 0.0.0
    else
      echo "${MOCK_COMMITTED_VSN:-1.0.0}"
    fi
    ;;
  *" show $TEST_SOURCE_HEAD:include/deps.mk "*) cat "$OFFLINE_FIXTURE/include/deps.mk" ;;
  *" archive $TEST_SOURCE_HEAD priv/migrations "*) tar -cf - -C "$OFFLINE_FIXTURE" priv/migrations ;;
  *" archive refs/tags/"*) tar -cf - -C "$2" "${@:5}" ;;
  *" status --porcelain "*)
    if [[ "${MOCK_GIT_DIRTY:-0}" == 1 && "$2" != */imboyadmin ]]; then
      printf ' M src/demo.erl\n'
    fi
    ;;
  *) exit 2 ;;
esac
MOCK
chmod +x "$MOCK_BIN/rsync" "$MOCK_BIN/scp" "$MOCK_BIN/git" "$TEST_SCRIPT_DIR/lib/blue_green_deploy.sh"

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

run_migrate() {
  local gate_state="${1:-ok}"
  local ctl_node="${2:-08171234@127.0.0.1}"
  shift 2
  : >"$MOCK_LOG"
  : >"$MOCK_CALLS"
  env PATH="$MOCK_BIN:$PATH" \
    TEST_SOURCE_HEAD="$TEST_SOURCE_HEAD" \
    MOCK_LOG="$MOCK_LOG" \
    MOCK_CALLS="$MOCK_CALLS" \
    MOCK_GATE_STATE="$gate_state" \
    MOCK_CTL_NODE="$ctl_node" \
    bash "$TEST_DEPLOY" migrate "$@" \
    >"$TMP_ROOT/output.log" 2>&1
}

echo "== 独立 migrate Gate（全离线 mock） =="

if bash -c '
  set -u
  source scripts/.env.deploy.example
  read -r -a migrations <<< "$DEPLOY_EXPAND_MIGRATIONS"
  [ "${#migrations[@]}" -eq 5 ]
  [ "$DEPLOY_SALES_RELEASE" = true ]
  [ "$DEPLOY_E2EE_MODE" = disabled ]
  [ "$DEPLOY_FEATURE_E2EE" = false ]
  [ "$DEPLOY_TEXTGUARD_MODE" = legacy ]
'; then
  ok ".env.deploy.example 可加载完整 expand 清单"
else
  bad ".env.deploy.example 无法加载完整 expand 清单" ""
fi

CUSTOM_ENV="$TMP_ROOT/customers/acme.env"
mkdir -p "$(dirname "$CUSTOM_ENV")"
cp "$TEST_ENV" "$CUSTOM_ENV"
CUSTOM_ENV_REAL="$(cd "$(dirname "$CUSTOM_ENV")" && pwd -P)/$(basename "$CUSTOM_ENV")"
printf 'DEPLOY_NODE_NAME=%s\n' "$TEST_NODE_NAME" >>"$CUSTOM_ENV"
if run_migrate ok '08171234@127.0.0.1' --env-file "$CUSTOM_ENV" \
   && grep -q "配置源: $CUSTOM_ENV_REAL" "$TMP_ROOT/output.log"; then
  ok "--env-file 使用指定客户配置"
else
  bad "--env-file 未使用指定客户配置" "$(<"$TMP_ROOT/output.log")"
fi

BLUE_GREEN_LOG="$TMP_ROOT/blue-green.log"
CS_FAKE_LOG="$TMP_ROOT/cs-fake.log"
: >"$CS_FAKE_LOG"
api_fixture_args=(
  PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG"
  TEST_SOURCE_HEAD="$TEST_SOURCE_HEAD" BLUE_GREEN_LOG="$BLUE_GREEN_LOG" CS_FAKE_LOG="$CS_FAKE_LOG"
)
run_api() {
  local env_file=$1
  shift
  : >"$MOCK_CALLS"
  : >"$BLUE_GREEN_LOG"
  env "${api_fixture_args[@]}" bash "$TEST_DEPLOY" api "$@" --env-file "$env_file" \
    >"$TMP_ROOT/output.log" 2>&1
}
immutable_release_files() {
  local file
  for file in VERSION relx.config relxpro.config; do
    cmp -s "$TMP_ROOT/$file" "$TMP_ROOT/$file.before" || return 1
  done
}
no_backend_transport() {
  [[ ! -s "$MOCK_CALLS" && ! -s "$BLUE_GREEN_LOG" ]]
}
AUTO_ENV="$TMP_ROOT/auto.env"
cp "$TEST_ENV" "$AUTO_ENV"

# Stop at the Backend boundary so the all fixture never builds or uploads UI assets.
run_all_prefix() {
  : >"$MOCK_CALLS"
  : >"$BLUE_GREEN_LOG"
  cp "$AUTO_ENV" "$TMP_ROOT/prefix.env"
  printf '%s\n' CS_WIDGET_DOMAIN=widget.example.invalid CS_REMOTE_ROOT=/srv/widget \
    CS_NGINX_CONF=/etc/nginx/widget.conf CS_BUILD_PATH=/tmp/widget \
    CS_SMOKE_SHOP_ORIGIN=https://shop.example.invalid >>"$TMP_ROOT/prefix.env"
  printf 'DEPLOY_NODE_NAME=%s\n' "$1" >>"$TMP_ROOT/prefix.env"
  env "${api_fixture_args[@]}" MOCK_BLUE_GREEN_STATUS=17 DEPLOY_NODE_NAME="${2:-}" \
    bash "$TEST_DEPLOY" all -l -v --env-file "$TMP_ROOT/prefix.env" >"$TMP_ROOT/output.log" 2>&1
}
for name in '' "$TEST_NODE_NAME" "prod_${TEST_SOURCE_HEAD:0:10}" "prod_$TEST_SOURCE_HEAD"; do
  if ! run_all_prefix "$name" && grep -Fxq "source_head=$TEST_SOURCE_HEAD" "$BLUE_GREEN_LOG" \
     && grep -Fxq -- "-l -v example.invalid 1.0.0 ${name:-$TEST_NODE_NAME}" "$BLUE_GREEN_LOG"; then
    ok "all 完整提交与节点 ${name:-default} 已传递到蓝绿入口"
  else
    bad "all 未绑定合法前缀 $name" "$(<"$TMP_ROOT/output.log")"
  fi
done
for name in prod_01234567 prod_012345678A prod_fedcba9876 "prod_${TEST_SOURCE_HEAD}0" "$TEST_NODE_NAME"; do
  inherited=''
  if [[ "$name" == "$TEST_NODE_NAME" ]]; then inherited="prod_${TEST_SOURCE_HEAD:0:10}"; fi
  if ! run_all_prefix "$name" "$inherited" && no_backend_transport \
     && grep -q DEPLOY_NODE_NAME "$TMP_ROOT/output.log"; then
    ok "all 在 SSH 前拒绝非法或冲突的 $name"
  else
    bad "all 未拒绝 $name" "$(<"$TMP_ROOT/output.log")"
  fi
done

: >"$CS_FAKE_LOG"
if run_api "$CUSTOM_ENV" -v -l \
   && grep -Fxq -- "-v -l example.invalid 1.0.0 $TEST_NODE_NAME" "$BLUE_GREEN_LOG" \
   && grep -Fxq 'internal=1' "$BLUE_GREEN_LOG" \
   && grep -Fxq "source_head=$TEST_SOURCE_HEAD" "$BLUE_GREEN_LOG" \
   && grep -Fxq 'node_host=127.0.0.1' "$BLUE_GREEN_LOG" \
   && grep -Fxq "local_src_dir=$(cd "$TMP_ROOT" && pwd -P)" "$BLUE_GREEN_LOG" \
   && immutable_release_files \
   && grep -q 'source=local-rsync' "$TMP_ROOT/output.log" \
   && grep -q 'API 阶段耗时: 后端蓝绿发布=' "$TMP_ROOT/output.log" \
   && grep -q 'API 阶段耗时: 统一 readiness 与收尾=' "$TMP_ROOT/output.log" \
   && grep -Eq 'API 整条命令耗时: [0-9]+s [|] exit=0' "$TMP_ROOT/output.log" \
   && [ ! -s "$CS_FAKE_LOG" ]; then
  ok "api -v -l 接受等值命名断言，透传完整提交和 host，不改 VERSION/relx"
else
  bad "api -v -l 未正确绑定发布身份或工作树发生变化" "$(tr '\n' ',' <"$TMP_ROOT/output.log")"
fi

if run_api "$AUTO_ENV" -l -v && first="$(awk 'NR == 1 {print $NF}' "$BLUE_GREEN_LOG")" \
   && run_api "$AUTO_ENV" -l -v && second="$(awk 'NR == 1 {print $NF}' "$BLUE_GREEN_LOG")" \
   && run_api "$AUTO_ENV" && remote="$(awk 'NR == 1 {print $NF}' "$BLUE_GREEN_LOG")" \
   && [[ "$first" == "$TEST_NODE_NAME" && "$second" == "$first" && "$remote" == "$first" ]] \
   && TEST_RELEASE_HEAD="$ALTERNATE_SOURCE_HEAD" run_api "$AUTO_ENV" -l \
   && grep -Fxq -- "-l example.invalid 1.0.0 prod_${ALTERNATE_SOURCE_HEAD:0:9}" "$BLUE_GREEN_LOG" \
   && grep -Fxq "source_head=$ALTERNATE_SOURCE_HEAD" "$BLUE_GREEN_LOG"; then
  ok "一提交一节点：同一完整 SHA 的重复本地/远端发布同名，不同 SHA 前缀派生不同名"
else
  bad "默认节点名未由完整发布 SHA 的前 9 位稳定派生" "$(<"$TMP_ROOT/output.log")"
fi

if DEPLOY_NODE_NAME="$TEST_NODE_NAME" IMBOY_DEPLOY_NODE_HOST=127.0.0.1 run_api "$AUTO_ENV" -l \
   && grep -Fxq -- "-l example.invalid 1.0.0 $TEST_NODE_NAME" "$BLUE_GREEN_LOG"; then
  ok "同值环境变量只断言 Git 节点名与 host"
else
  bad "等值环境断言未通过" "$(<"$TMP_ROOT/output.log")"
fi

if DEPLOY_NODE_NAME="prod_abcdef123" run_api "$CUSTOM_ENV" -l; then
  bad "配置文件不得掩盖冲突的外层节点断言" ""
elif no_backend_transport && grep -q 'DEPLOY_NODE_NAME 只能断言提交派生名' "$TMP_ROOT/output.log"; then
  ok "外层节点断言冲突在任何传输和后台调用前拒绝"
else
  bad "外层节点断言未提前失败" "$(<"$TMP_ROOT/output.log")"
fi

if IMBOY_DEPLOY_NODE_HOST=dev.example.invalid run_api "$AUTO_ENV" -l; then
  bad "非 loopback 的生产节点 host 应拒绝" ""
elif no_backend_transport && grep -q '节点 host 必须是 127.0.0.1' "$TMP_ROOT/output.log"; then
  ok "非 loopback 节点 host 在任何传输前拒绝"
else
  bad "非 loopback 节点 host 未提前失败" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_BLUE_GREEN_STATUS=17 run_api "$CUSTOM_ENV" -l -v; then
  bad "蓝绿失败不可报告成功" ""
elif grep -Eq 'API 整条命令耗时: [0-9]+s [|] exit=1' "$TMP_ROOT/output.log" \
     && ! grep -q '统一 readiness 通过' "$TMP_ROOT/output.log"; then
  ok "api -l -v 蓝绿失败有整条命令耗时且不执行成功收尾"
else
  bad "蓝绿失败未正确记录" "$(<"$TMP_ROOT/output.log")"
fi

for dirty_override in 0 1; do
  if MOCK_GIT_DIRTY=1 IMBOY_DEPLOY_ALLOW_DIRTY="$dirty_override" run_api "$CUSTOM_ENV" -l; then
    bad "生产 release 不应允许脏树（IMBOY_DEPLOY_ALLOW_DIRTY=$dirty_override）" ""
  elif no_backend_transport && immutable_release_files \
       && grep -q '生产 release 必须绑定完整 Git 提交' "$TMP_ROOT/output.log"; then
    ok "脏树在传输前拒绝且不改工作树（IMBOY_DEPLOY_ALLOW_DIRTY=$dirty_override）"
  else
    bad "脏树门禁或文件不变性失效" "$(<"$TMP_ROOT/output.log")"
  fi
done

if IMBOY_DEPLOY_OFFLINE_WORKTREE=1 run_api "$CUSTOM_ENV" -l --offline; then
  bad "旧 offline 脏树来源开关不可启用" ""
elif no_backend_transport && immutable_release_files \
     && grep -q '禁止 IMBOY_DEPLOY_OFFLINE_WORKTREE' "$TMP_ROOT/output.log"; then
  ok "离线发布旧 worktree 来源开关在传输前拒绝"
else
  bad "offline worktree 开关未提前失败" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_COMMITTED_VSN=0.9.0 run_api "$CUSTOM_ENV" -l; then
  bad "已提交 VERSION 与发布版本不符时不应发布" ""
elif no_backend_transport && immutable_release_files \
     && grep -q '与已提交 VERSION.*不一致' "$TMP_ROOT/output.log"; then
  ok "已提交 VERSION 不匹配在传输前拒绝，不改 VERSION/relx"
else
  bad "已提交版本不一致未安全拒绝" "$(<"$TMP_ROOT/output.log")"
fi

printf '%s\n' '## [0.9.0] - 2026-09-01' >"$TMP_ROOT/CHANGELOG.md"
if run_api "$CUSTOM_ENV"; then
  bad "非本地发布缺少 CHANGELOG 目标版本时应拒绝" ""
elif grep -q 'CHANGELOG.md 缺少发布版本标题' "$TMP_ROOT/output.log" \
     && immutable_release_files && no_backend_transport; then
  ok "非本地发布的 CHANGELOG 门禁早于 SSH"
else
  bad "非本地发布的 CHANGELOG 门禁未在 SSH 前失败" "$(tr '\n' ',' <"$TMP_ROOT/output.log")"
fi

if run_api "$CUSTOM_ENV" -l \
   && grep -q 'CHANGELOG.md 缺少发布版本标题.*-l 本地发布继续' "$TMP_ROOT/output.log" \
   && immutable_release_files \
   && grep -Fxq -- "-l example.invalid 1.0.0 $TEST_NODE_NAME" "$BLUE_GREEN_LOG"; then
  ok "-l 本地发布缺少 CHANGELOG 目标版本时警告并继续，不变更源码"
else
  bad "-l 本地发布未按警告模式继续" "$(tr '\n' ',' <"$TMP_ROOT/output.log")"
fi
printf '%s\n' '## [1.0.0] - 2026-09-14' >"$TMP_ROOT/CHANGELOG.md"

for member in "$TEST_NODE_NAME" prod_abcdef123; do
  if MOCK_JOURNAL_MEMBER="$member@127.0.0.1" run_api "$AUTO_ENV" -l \
     && grep -Fxq -- "-l --offline example.invalid 1.0.0 $TEST_NODE_NAME" "$BLUE_GREEN_LOG" \
     && grep -Fxq 'legacy_name_migration=0' "$BLUE_GREEN_LOG"; then
    ok "受管落盘节点 $member 只决定离线时序，不能重写发布身份"
  else
    bad "受管节点的发布身份或离线时序有误" "$(<"$TMP_ROOT/output.log")"
  fi
done

legacy_member=legacy_1234567@127.0.0.1
if MOCK_JOURNAL_MEMBER="$legacy_member" run_api "$AUTO_ENV" -l; then
  bad "等长历史节点不得未经显式离线选项交给后台" ""
elif [[ ! -s "$BLUE_GREEN_LOG" ]] && grep -q '必须显式使用 api --offline' "$TMP_ROOT/output.log"; then
  ok "等长历史节点未显式申请离线时，在后台调用前拒绝"
else
  bad "等长历史节点未安全拒绝" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_JOURNAL_MEMBER="$legacy_member" run_api "$AUTO_ENV" -l --offline \
   && grep -Fxq -- "-l --offline example.invalid 1.0.0 $TEST_NODE_NAME" "$BLUE_GREEN_LOG" \
   && grep -Fxq 'legacy_name_migration=1' "$BLUE_GREEN_LOG"; then
  ok "明确 --offline 的等长历史节点仅交给后台核验，候选仍绑定提交"
else
  bad "确认的等长历史节点未交给后台核验" "$(<"$TMP_ROOT/output.log")"
fi

# 节点名长度不再锁死：本机 127.0.0.1 的非标准成员无论长短，显式 --offline 后交给后台核验，
# 但非 --offline 调用仍须拒绝；非本机 host 即使 --offline 也一律拒绝。
for short_member in short@127.0.0.1 legacy_historical_journal_member_name_0123456789abcdef@127.0.0.1; do
  if MOCK_JOURNAL_MEMBER="$short_member" run_api "$AUTO_ENV" -l --offline \
     && grep -Fxq -- "-l --offline example.invalid 1.0.0 $TEST_NODE_NAME" "$BLUE_GREEN_LOG" \
     && grep -Fxq 'legacy_name_migration=1' "$BLUE_GREEN_LOG"; then
    ok "本机变长历史落盘成员 $short_member 显式 --offline 后交由后台核验"
  else
    bad "本机变长历史落盘成员未按离线迁移放行：$short_member ($(cat "$TMP_ROOT/output.log"))"
  fi
done

if MOCK_JOURNAL_MEMBER="short@127.0.0.1" run_api "$AUTO_ENV" -l; then
  bad "本机变长历史落盘成员不得未经 --offline 放行" ""
elif [[ ! -s "$BLUE_GREEN_LOG" ]] && grep -q '必须显式使用 api --offline' "$TMP_ROOT/output.log"; then
  ok "本机变长历史落盘成员未带 --offline 仍在后台调用前拒绝"
else
  bad "本机变长历史落盘成员缺 --offline 门控失效" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_JOURNAL_MEMBER="prod_abcdef123@192.0.2.10" run_api "$AUTO_ENV" -l --offline; then
  bad "非本机 host 历史成员不得交给后台" ""
elif [[ ! -s "$BLUE_GREEN_LOG" ]] && grep -q '落盘成员不属于本机' "$TMP_ROOT/output.log"; then
  ok "即使显式 --offline，拒绝非本机 host 落盘成员"
else
  bad "非本机 host 门禁失效" "$(<"$TMP_ROOT/output.log")"
fi

if MOCK_TXN_MARKER="$TEST_SOURCE_HEAD $TEST_NODE_NAME" run_api "$AUTO_ENV" -l \
   && grep -Fxq -- "-l --offline example.invalid 1.0.0 $TEST_NODE_NAME" "$BLUE_GREEN_LOG"; then
  ok "原提交与原节点名均相符的维护标记续跑不漂移"
else
  bad "匹配的维护事务未绑定同一候选" "$(<"$TMP_ROOT/output.log")"
fi

same_prefix_other_sha="${TEST_SOURCE_HEAD:0:9}${ALTERNATE_SOURCE_HEAD:9}"
for txn in "$same_prefix_other_sha $TEST_NODE_NAME" "$TEST_SOURCE_HEAD prod_abcdef123"; do
  if MOCK_TXN_MARKER="$txn" run_api "$AUTO_ENV" -l --offline; then
    bad "维护标记不匹配时不可发布" ""
  elif [[ ! -s "$BLUE_GREEN_LOG" ]] && grep -q '既有发布事务节点身份与提交派生名不一致' "$TMP_ROOT/output.log"; then
    ok "既有维护标记的完整 SHA 或节点身份不匹配，禁止换轨"
  else
    bad "维护事务未安全拒绝" "$(<"$TMP_ROOT/output.log")"
  fi
done

if MOCK_TXN_MARKER_UNREADABLE=1 run_api "$AUTO_ENV" -l --offline; then
  bad "维护标记不可读时不可发布" ""
elif [[ ! -s "$BLUE_GREEN_LOG" ]] && grep -q '无法确认既有发布事务节点名标记' "$TMP_ROOT/output.log"; then
  ok "既有维护标记读取失败时拒绝继续"
else
  bad "维护标记不可读时未安全拒绝" "$(<"$TMP_ROOT/output.log")"
fi

# ---- api 收尾 CS 面自动同步（对称 admin 自动同步；exit 55 回归）----
CS_ENV="$TMP_ROOT/customers/cs.env"
write_env
cat >>"$TEST_ENV" <<'EOF'
CS_WIDGET_DOMAIN=cs.example.invalid
CS_NGINX_CONF=/etc/nginx/cs.conf
CS_BUILD_DIR=../imboyadmin/cs-widget-dist
CS_REMOTE_ROOT=/www/wwwroot/cs.example.invalid
CS_CERT_FULLCHAIN=/etc/letsencrypt/live/cs.example.invalid/fullchain.pem
CS_CERT_KEY=/etc/letsencrypt/live/cs.example.invalid/privkey.pem
CS_SMOKE_SHOP_ORIGIN=https://shop.example.invalid
EOF
cp "$TEST_ENV" "$CS_ENV"

STALE_HEAD=0000000000000000000000000000000000000000
: >"$CS_FAKE_LOG"
if env PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
   TEST_SOURCE_HEAD="$TEST_SOURCE_HEAD" MOCK_CS_HEAD="$STALE_HEAD" \
   BLUE_GREEN_LOG="$BLUE_GREEN_LOG" CS_FAKE_LOG="$CS_FAKE_LOG" \
   bash "$TEST_DEPLOY" api -l --env-file "$CS_ENV" \
   >"$TMP_ROOT/output.log" 2>&1 \
   && grep -q 'CS 面落后于本地源码' "$TMP_ROOT/output.log" \
   && grep -qx 'cs_validate_config' "$CS_FAKE_LOG" \
   && grep -qx 'cs_resolve_build_paths' "$CS_FAKE_LOG" \
   && grep -Fxq 'deploy_cs skip-backend' "$CS_FAKE_LOG"; then
  ok "api 收尾时 CS 面落后自动补发（skip-backend）"
else
  bad "api 收尾未自动补发落后 CS 面" "$(tr '\n' ',' <"$TMP_ROOT/output.log")"
fi

: >"$CS_FAKE_LOG"
if env PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
   TEST_SOURCE_HEAD="$TEST_SOURCE_HEAD" MOCK_CS_HEAD="$TEST_SOURCE_HEAD" \
   BLUE_GREEN_LOG="$BLUE_GREEN_LOG" CS_FAKE_LOG="$CS_FAKE_LOG" \
   bash "$TEST_DEPLOY" api -l --env-file "$CS_ENV" \
   >"$TMP_ROOT/output.log" 2>&1 \
   && grep -qx 'cs_validate_config' "$CS_FAKE_LOG" \
   && ! grep -qx 'cs_resolve_build_paths' "$CS_FAKE_LOG" \
   && ! grep -q 'deploy_cs' "$CS_FAKE_LOG"; then
  ok "api 收尾时 CS 面已同步则跳过"
else
  bad "api 收尾对已同步 CS 面仍重复发布" "$(tr '\n' ',' <"$TMP_ROOT/output.log")"
fi

: >"$CS_FAKE_LOG"
if env PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
   TEST_SOURCE_HEAD="$TEST_SOURCE_HEAD" MOCK_CS_HEAD="$STALE_HEAD" MOCK_CS_VHOST=0 \
   BLUE_GREEN_LOG="$BLUE_GREEN_LOG" CS_FAKE_LOG="$CS_FAKE_LOG" \
   bash "$TEST_DEPLOY" api -l --env-file "$CS_ENV" \
   >"$TMP_ROOT/output.log" 2>&1 \
   && grep -qx 'cs_validate_config' "$CS_FAKE_LOG" \
   && ! grep -qx 'cs_resolve_build_paths' "$CS_FAKE_LOG" \
   && ! grep -q 'deploy_cs' "$CS_FAKE_LOG"; then
  ok "CS vhost 未上线时 api 不自动安装 CS（首装仍走显式 cs 组件）"
else
  bad "api 对未上线 CS 环境意外触发自动安装" "$(tr '\n' ',' <"$TMP_ROOT/output.log")"
fi

write_env
printf '%s\n' 'DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE=/definitely/missing/plugin.raw' >>"$TEST_ENV"
: >"$MOCK_CALLS"
if env PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
   bash "$TEST_DEPLOY" api -l >"$TMP_ROOT/output.log" 2>&1; then
  bad "销售版缺失插件公钥应在 SSH 前拒绝" ""
elif grep -q '公钥文件不存在或不可读' "$TMP_ROOT/output.log" && [ ! -s "$MOCK_CALLS" ]; then
  ok "销售版插件公钥门禁早于 SSH"
else
  bad "插件公钥门禁未命中预期" "$(<"$TMP_ROOT/output.log")"
fi
write_env

write_env
printf '%s\n' "DEPLOY_NODE_NAME='bad;invalid-node'" >>"$TEST_ENV"
if run_api "$TEST_ENV"; then
  bad "不安全节点断言应在任何传输前被拒绝" ""
elif grep -Eq 'DEPLOY_NODE_NAME (非法|只能断言提交派生名)' "$TMP_ROOT/output.log" && no_backend_transport; then
  ok "不安全节点断言未触发 SSH/SCP/rsync"
else
  bad "不安全节点断言未命中预期" "$(<"$TMP_ROOT/output.log")"
fi
write_env

if run_migrate ok '08171234@127.0.0.1' \
   && grep -q "CTL_NODE='08171234@127.0.0.1'" "$MOCK_LOG"; then
  ok "迁移 RPC 使用 Gate 从活动监听进程发现的节点名"
else
  bad "迁移 RPC 未使用活动节点名" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

OFFLINE_RELEASE="$TMP_ROOT/imboy-1.0.0-test"
OFFLINE_PROJECT="$TMP_ROOT/project"
OFFLINE_ENV="$TMP_ROOT/prod.env"
OFFLINE_RUNS="$TMP_ROOT/offline-runs.log"
OFFLINE_FIXTURE="$TMP_ROOT/sql-fixture"
OFFLINE_TMP="$TMP_ROOT/migrate-tmp"
OFFLINE_STOPPED="$TMP_ROOT/offline-stopped"
mkdir -p "$OFFLINE_PROJECT" "$OFFLINE_RELEASE/etc" "$OFFLINE_RELEASE/erts-test/bin" \
  "$OFFLINE_RELEASE/releases/1.0.0" "$OFFLINE_RELEASE/lib/imboy-1.0.0/ebin" \
  "$OFFLINE_RELEASE/lib/imboy-1.0.0/priv/migrations"
printf '%s\n' "$TEST_SOURCE_HEAD" >"$OFFLINE_RELEASE/etc/source-head"
touch "$OFFLINE_RELEASE/releases/1.0.0/"{sys.config,no_dot_erlang.boot} \
  "$OFFLINE_RELEASE/lib/imboy-1.0.0/priv/migrations/00000002_test.up.sql"
printf '%s\n' 'IMBOY_PG_PASSWORD=fixture' 'IMBOY_PG_PORT=15432' >"$OFFLINE_ENV"
mkdir -p "$OFFLINE_TMP" "$OFFLINE_FIXTURE/priv/migrations" "$OFFLINE_FIXTURE/include" \
  "$OFFLINE_PROJECT/_rel/imboy/bin" \
  "$TMP_ROOT/src/lib" "$TMP_ROOT/include" "$TMP_ROOT/deps/epgsql/"{include,src} "$TMP_ROOT/deps/erlang_migrate/src"
printf 'SELECT 2;\n' >"$OFFLINE_FIXTURE/priv/migrations/00000002_test.up.sql"
printf '%s\n' 'dep_epgsql = git https://example.invalid/epgsql 4.8.0' \
  'dep_erlang_migrate = git https://example.invalid/erlang_migrate v0.3.4' >"$OFFLINE_FIXTURE/include/deps.mk"
touch "$TMP_ROOT/src/lib/imboy_migrate.erl" "$TMP_ROOT/include/log.hrl" \
  "$TMP_ROOT/deps/epgsql/src/epgsql.app.src" "$TMP_ROOT/deps/erlang_migrate/src/erlang_migrate_driver.erl"
cat >"$MOCK_BIN/flock" <<'MOCK'
#!/usr/bin/env bash
[[ -f .imboy-deploy.lock && "${MOCK_OFFLINE_FAIL:-}" != lock ]]
MOCK
cat >"$MOCK_BIN/ss" <<'MOCK'
#!/usr/bin/env bash
case "${MOCK_OFFLINE_FAIL:-}:$*" in
  listener:*9802|missing:*9802|foreign_listener:*9802) echo listening ;;
  stop:*9800|stop_fail:*9800|stop_restart:*9800|probe:*9800|foreign_listener:*9800)
    if [[ ! -e "$OFFLINE_STOPPED" ]]; then echo listening; fi ;;
esac
MOCK
cat >"$MOCK_BIN/pgrep" <<'MOCK'
#!/usr/bin/env bash
if [[ "${MOCK_OFFLINE_FAIL:-}" =~ ^(legacy_process|stop_legacy|stop_restart)$ && "$*" == '-x beam.smp' && ! -e "$OFFLINE_STOPPED" ]]; then
  echo 4321
  exit 0
fi
exit 1
MOCK
cat >"$MOCK_BIN/lsof" <<'MOCK'
#!/usr/bin/env bash
case "$*" in
  *-iTCP:9800*) echo 4321 ;;
  *-iTCP:9802*) echo 4322 ;;
  *) exit 1 ;;
esac
MOCK
cat >"$MOCK_BIN/readlink" <<'MOCK'
#!/usr/bin/env bash
case "$*" in
  /proc/4321/exe) printf '%s/_rel/imboy/erts-test/bin/beam.smp\n' "$OFFLINE_PROJECT" ;;
  /proc/4322/exe) echo /usr/sbin/other-service ;;
  *) exec /usr/bin/readlink "$@" ;;
esac
MOCK
cat >"$OFFLINE_PROJECT/_rel/imboy/bin/imboy" <<'MOCK'
#!/usr/bin/env bash
[[ "$*" == stop && "$IMBOYENV" == pro ]] || exit 2
case "$MOCK_OFFLINE_FAIL" in
  stop_fail) exit 1 ;;
  stop_restart) exit 0 ;;
esac
touch "$OFFLINE_STOPPED"
MOCK
cat >"$MOCK_BIN/docker" <<'MOCK'
#!/usr/bin/env bash
case "${!#}" in
  *pg_postmaster_start_time*) echo imboy:123:456 ;;
  *schema_migrations*)
    if [[ -s "$OFFLINE_RUNS" && "${MOCK_OFFLINE_FAIL:-}" != postcheck ]]; then
      echo 2
    elif [[ "${MOCK_OFFLINE_FAIL:-}" != dirty ]]; then
      echo 1
    fi
    ;;
  *) exit 2 ;;
esac
MOCK
cat >"$OFFLINE_RELEASE/erts-test/bin/erl" <<'MOCK'
#!/usr/bin/env bash
[[ "$IMBOYENV" == pro && " $* " == *" -boot "*"/no_dot_erlang "* && " $* " == *" imboy:123:456 "* ]] || exit 2
echo migrated >>"$OFFLINE_RUNS"
[[ "${MOCK_OFFLINE_FAIL:-}" != runtime ]]
MOCK
cat >"$MOCK_BIN/erlc" <<'MOCK'
#!/usr/bin/env bash
[[ "${MOCK_OFFLINE_FAIL:-}" != compile ]]
MOCK
cat >"$MOCK_BIN/erl" <<'MOCK'
#!/usr/bin/env bash
[[ "$IMBOY_PG_PORT" == 15432 && " $* " == *" -pa "*"/ebin "* && " $* " == *" imboy:123:456 "* ]] || exit 2
[[ "${@: -3:1}" == 1 && "${!#}" == 1 && $(cat "${@: -4:1}/00000002_test.up.sql") == 'SELECT 2;' ]] || exit 2
if [[ "${@: -2:1}" == probe ]]; then
  if [[ "$MOCK_OFFLINE_FAIL" == probe ]]; then echo '迁移连接与部署数据库不一致' >&2; exit 1; fi
  exit 0
fi
case "$MOCK_OFFLINE_FAIL" in
  stop|stop_legacy) [[ -e "$OFFLINE_STOPPED" ]] || exit 2 ;;
esac
echo migrated >>"$OFFLINE_RUNS"
MOCK
chmod +x "$MOCK_BIN/"{flock,ss,pgrep,lsof,readlink,docker,erl,erlc} \
  "$OFFLINE_RELEASE/erts-test/bin/erl" "$OFFLINE_PROJECT/_rel/imboy/bin/imboy"
sed -i.bak "s|^DEPLOY_PROJECT_DIR=.*|DEPLOY_PROJECT_DIR=$OFFLINE_PROJECT|" "$TEST_ENV"
printf 'DEPLOY_LEGACY_PORT=9802\nIMBOY_DEPLOY_PROD_ENV_FILE=%q\n' "$OFFLINE_ENV" >>"$TEST_ENV"

run_offline_migrate() {
  local failure=$1
  shift
  : >"$OFFLINE_RUNS"
  rm -f "$OFFLINE_STOPPED"
  env PATH="$MOCK_BIN:$PATH" TMPDIR="$OFFLINE_TMP" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
    MOCK_OFFLINE_FAIL="$failure" OFFLINE_RUNS="$OFFLINE_RUNS" OFFLINE_FIXTURE="$OFFLINE_FIXTURE" \
    OFFLINE_PROJECT="$(cd "$OFFLINE_PROJECT" && pwd -P)" OFFLINE_STOPPED="$OFFLINE_STOPPED" \
    bash "$TEST_DEPLOY" migrate --offline -v "$@" >"$TMP_ROOT/output.log" 2>&1
}

if run_offline_migrate '' && grep -qx migrated "$OFFLINE_RUNS" \
   && grep -q '离线迁移完成，数据库版本 2' "$TMP_ROOT/output.log"; then
  ok "离线迁移使用候选运行时并复核台账"
else
  bad "离线迁移失败" "$(<"$TMP_ROOT/output.log")"
fi

for blocked in lock listener legacy_process dirty candidate missing; do
  case "$blocked" in
    lock) expected='无法获取部署锁' ;;
    listener) expected='端口 9802 仍监听' ;;
    legacy_process) expected='4321 尚在运行' ;;
    dirty) expected='迁移台账缺失' ;;
    candidate)
      cp -R "$OFFLINE_RELEASE" "$OFFLINE_RELEASE-duplicate"
      expected='找到 2 个' ;;
    missing)
      mv "$OFFLINE_RELEASE/etc/source-head" "$OFFLINE_RELEASE/etc/source-head.saved"
      mv "$OFFLINE_RELEASE-duplicate/etc/source-head" "$OFFLINE_RELEASE-duplicate/etc/source-head.saved"
      expected='找到 0 个' ;;
  esac
  if ! run_offline_migrate "$blocked" && [[ ! -s "$OFFLINE_RUNS" ]] \
     && grep -q "$expected" "$TMP_ROOT/output.log"; then
    ok "离线迁移在 $blocked 时拒绝写库"
  else
    bad "离线迁移 $blocked 门禁失效" "$(<"$TMP_ROOT/output.log")"
  fi
done
mv "$OFFLINE_RELEASE/etc/source-head.saved" "$OFFLINE_RELEASE/etc/source-head"
rm -rf "$OFFLINE_RELEASE-duplicate"

for failure in runtime postcheck; do
  if ! run_offline_migrate "$failure" && grep -qx migrated "$OFFLINE_RUNS" \
     && ! grep -q '离线迁移完成' "$TMP_ROOT/output.log"; then
    ok "离线迁移正确报告 $failure 失败"
  else
    bad "离线迁移错误处理失效 $failure" "$(<"$TMP_ROOT/output.log")"
  fi
done

mv "$OFFLINE_RELEASE/etc/source-head" "$OFFLINE_RELEASE/etc/source-head.saved"
if run_offline_migrate '' -l && grep -qx migrated "$OFFLINE_RUNS" \
   && grep -q '离线迁移完成，数据库版本 2' "$TMP_ROOT/output.log" \
   && [[ -z "$(ls -A "$OFFLINE_TMP")" ]]; then
  ok "本地离线迁移无候选包也可上传 SQL 并复核台账"
else
  bad "本地离线迁移失败或未清理临时包" "$(<"$TMP_ROOT/output.log")"
fi

if [[ "$OSTYPE" == darwin* ]]; then
  if xattr -w com.imboy.test fixture "$TMP_ROOT/src/lib/imboy_migrate.erl" \
     && run_offline_migrate archive_metadata -l \
     && gzip -t "$OFFLINE_RUNS.tar.gz" \
     && ! (gzip -dc "$OFFLINE_RUNS.tar.gz" | LC_ALL=C grep -aF 'xattr.com.imboy.test=' >/dev/null); then
    ok "本地离线迁移包不携带 macOS 扩展属性"
  else
    bad "本地离线迁移包仍携带扩展属性或迁移失败" "$(<"$TMP_ROOT/output.log")"
  fi
fi

for blocked in version upload compile foreign_listener dirty probe stop_fail stop_restart; do
  case "$blocked" in
    version) expected='VERSION 与 DEPLOY_VSN' ;;
    upload) expected='上传或解包失败' ;;
    foreign_listener) expected='不是本次部署可停止的 IMBoy 节点' ;;
    dirty) expected='迁移台账缺失' ;;
    probe) expected='迁移连接与部署数据库不一致' ;;
    stop_fail) expected='节点停止失败' ;;
    stop_restart) expected='端口 9800 仍监听' ;;
    compile) expected='SSH 连接就绪' ;;
  esac
  if ! run_offline_migrate "$blocked" -l && [[ ! -s "$OFFLINE_RUNS" && ! -e "$OFFLINE_STOPPED" && -z "$(ls -A "$OFFLINE_TMP")" ]] \
     && grep -q "$expected" "$TMP_ROOT/output.log" && ! grep -q '离线迁移完成' "$TMP_ROOT/output.log"; then
    ok "本地离线迁移在 $blocked 时拒绝写库并清理临时包"
  else
    bad "本地离线迁移 $blocked 门禁失效" "$(<"$TMP_ROOT/output.log")"
  fi
done

for writer in stop stop_legacy; do
  if run_offline_migrate "$writer" -l && [[ -e "$OFFLINE_STOPPED" ]] && grep -qx migrated "$OFFLINE_RUNS" \
     && grep -q '离线迁移完成，数据库版本 2' "$TMP_ROOT/output.log"; then
    ok "本地离线迁移先停止 $writer 节点再升级数据库"
  else
    bad "自动停止 $writer 后迁移失败" "$(<"$TMP_ROOT/output.log")"
  fi
done

NGINX_PWN="$TMP_ROOT/nginx_pwn"
write_env "/tmp/x';touch $NGINX_PWN;#" /www/wwwroot/admin tester
: >"$MOCK_CALLS"
if env PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
   bash "$TEST_DEPLOY" rollback >"$TMP_ROOT/output.log" 2>&1; then
  bad "恶意 NGINX_CONF 应在 SSH 前被拒绝" ""
elif grep -q 'NGINX_CONF 必须是' "$TMP_ROOT/output.log" \
     && [ ! -s "$MOCK_CALLS" ] && [ ! -e "$NGINX_PWN" ]; then
  ok "恶意 NGINX_CONF 未触发 SSH"
else
  bad "恶意 NGINX_CONF 未命中预期 allowlist" "$(<"$TMP_ROOT/output.log")"
fi

ADMIN_PWN="$TMP_ROOT/admin_pwn"
write_env /etc/nginx/imboy.conf "/www/wwwroot/admin';touch $ADMIN_PWN;#" tester
: >"$MOCK_CALLS"
if env PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
   bash "$TEST_DEPLOY" admin >"$TMP_ROOT/output.log" 2>&1; then
  bad "恶意 ADMIN_REMOTE_DIR 应在 SSH 前被拒绝" ""
elif grep -q 'ADMIN_REMOTE_DIR 必须位于' "$TMP_ROOT/output.log" \
     && [ ! -s "$MOCK_CALLS" ] && [ ! -e "$ADMIN_PWN" ]; then
  ok "恶意 ADMIN_REMOTE_DIR 未触发 SSH"
else
  bad "恶意 ADMIN_REMOTE_DIR 未命中预期 allowlist" "$(<"$TMP_ROOT/output.log")"
fi

USER_PWN="$TMP_ROOT/user_pwn"
write_env /etc/nginx/imboy.conf /www/wwwroot/admin "root;touch $USER_PWN"
: >"$MOCK_CALLS"
if env PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
   bash "$TEST_DEPLOY" rollback >"$TMP_ROOT/output.log" 2>&1; then
  bad "恶意 SERVER_USER 应在 SSH 前被拒绝" ""
elif grep -q 'SERVER_USER 非法' "$TMP_ROOT/output.log" \
     && [ ! -s "$MOCK_CALLS" ] && [ ! -e "$USER_PWN" ]; then
  ok "恶意 SERVER_USER 未触发 SSH"
else
  bad "恶意 SERVER_USER 未命中预期 allowlist" "$(<"$TMP_ROOT/output.log")"
fi

PRODADM_PWN="$TMP_ROOT/prodadm_pwn"
write_env /etc/nginx/imboy.conf /www/wwwroot/admin tester "/tmp/x';touch $PRODADM_PWN;#"
: >"$MOCK_CALLS"
if env PATH="$MOCK_BIN:$PATH" MOCK_CALLS="$MOCK_CALLS" MOCK_LOG="$MOCK_LOG" \
   bash "$TEST_DEPLOY" rollback >"$TMP_ROOT/output.log" 2>&1; then
  bad "恶意 PRODADM_CONF 应在 SSH 前被拒绝" ""
elif grep -q 'PRODADM_CONF 必须是' "$TMP_ROOT/output.log" \
     && [ ! -s "$MOCK_CALLS" ] && [ ! -e "$PRODADM_PWN" ]; then
  ok "恶意 PRODADM_CONF 未触发 SSH"
else
  bad "恶意 PRODADM_CONF 未命中预期 allowlist" "$(<"$TMP_ROOT/output.log")"
fi

write_env
if run_migrate fail '08171234@127.0.0.1'; then
  bad "监听/drain Gate 失败时应拒绝迁移" ""
elif [ ! -s "$MOCK_LOG" ]; then
  ok "监听/drain Gate 失败后未执行迁移"
else
  bad "监听/drain Gate 失败后仍执行迁移" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

if run_migrate ok "bad';touch"; then
  bad "不安全节点名应被拒绝" ""
elif [ ! -s "$MOCK_LOG" ]; then
  ok "不安全节点名未进入远端迁移命令"
else
  bad "不安全节点名进入迁移命令" "$(tr '\n' ',' <"$MOCK_LOG")"
fi

echo
echo "总计: PASS=$PASS FAIL=$FAIL"
[ "$FAIL" -eq 0 ]
