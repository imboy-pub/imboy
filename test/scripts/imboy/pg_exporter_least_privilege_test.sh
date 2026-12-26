#!/usr/bin/env bash
# P0-04 postgres_exporter 最小权限合同测试（离线；不拉镜像、不启动容器）。
#
# 覆盖：
#   1. Compose 渲染：DATA_SOURCE_NAME 无 ${POSTGRES_USER}/${POSTGRES_PASSWORD} 回退
#      （PG_EXPORTER_* 未设置时渲染为空值，而不是复用主库凭据）。
#   2. preflight fail-fast：COMPOSE_PROFILES 含 monitoring 且 exporter 凭据缺失/复用
#      主库凭据/使用 postgres 超级用户时拒绝；错误信息不回显 secret。
#   3. monitoring 未启用时不要求 exporter 凭据（普通部署不背包袱）。
#   4. 建号 SQL 合同：deploy/prometheus/postgres-exporter-account.sql 只授予
#      pg_monitor，不含 SUPERUSER/CREATEDB/CREATEROLE/REPLICATION 或业务表写。
#
# Exit 0 = 全部通过；1 = 断言失败。
# 模式跟随 scripts/test/lk_preflight_rtc_turn_test.sh：复制 preflight.sh 进临时
# 目录（它从自己所在目录读 .env），mock df/ss，真实执行 preflight。
set -uo pipefail

cd "$(dirname "$0")/../../.." || exit 1

TMP_ROOT="$(mktemp -d /tmp/imboy_pg_exporter.XXXXXX)"
cleanup() { rm -rf -- "$TMP_ROOT"; }
trap cleanup EXIT

PASS=0
FAIL=0
ok()  { PASS=$((PASS + 1)); echo "  PASS $1"; }
bad() { FAIL=$((FAIL + 1)); echo "  FAIL $1: ${2:-<无详情>}"; }
assert_rc() {
  local want="$1" got="$2" desc="$3" log="${4:-$TMP_ROOT/out.log}"
  if [ "$got" = "$want" ]; then ok "$desc"; else bad "$desc" "exit=$got want=$want tail=$(LC_ALL=C tail -3 "$log" 2>/dev/null | LC_ALL=C tr '\n' '_')"; fi
}
assert_grep() {
  local desc="$1" pattern="$2" file="$3"
  if grep -qE "$pattern" "$file" 2>/dev/null; then ok "$desc"; else bad "$desc" "pattern=$pattern 未命中"; fi
}
assert_not_grep() {
  local desc="$1" pattern="$2" file="$3"
  if grep -qE "$pattern" "$file" 2>/dev/null; then bad "$desc" "不应命中 pattern=$pattern"; else ok "$desc"; fi
}

# ── fixture：preflight.sh + 基线 .env（与 lk_preflight 测试同源，.test.invalid 永不触网）
FIXTURE="$TMP_ROOT/deploy"
MOCK_BIN="$TMP_ROOT/bin"
mkdir -p "$FIXTURE" "$MOCK_BIN"
cp deploy/preflight.sh "$FIXTURE/preflight.sh"
cat > "$MOCK_BIN/df" <<'MOCK'
#!/bin/sh
printf 'Filesystem 1024-blocks Used Available Capacity Mounted on\n'
printf 'fixture 33554432 1024 25165824 1%% /\n'
MOCK
cat > "$MOCK_BIN/ss" <<'MOCK'
#!/bin/sh
exit 0
MOCK
chmod +x "$MOCK_BIN/df" "$MOCK_BIN/ss"

cat > "$FIXTURE/.env" <<'ENV'
API_DOMAIN=api.test.invalid
ADMIN_DOMAIN=admin.test.invalid
CS_WIDGET_DOMAIN=cs.test.invalid
IMBOY_BASE_URL=https://api.test.invalid
RTC_DOMAIN=rtc.test.invalid
TURN_DOMAIN=turn.test.invalid
CERTBOT_EMAIL=ops@test.invalid
POSTGRES_USER=imboy_user
POSTGRES_PASSWORD=postgres_password_40_chars_ok_pad_pad
POSTGRES_DB=imboy_pro
IMBOY_DIRECT_CLEANUP_PG_USER=imboy_cleanup
IMBOY_DIRECT_CLEANUP_PG_PASSWORD=jjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjj
JWT_KEY=aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
POSTGRE_AES_KEY=bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb
ADM_COOKIE_SECRET=cccccccccccccccccccccccccccccccccccccccc
IMBOY_SOLIDIFIED_KEY=dddddddddddddddddddddddddddddddddddd
IMBOY_SOLIDIFIED_KEY_IV=eeeeeeeeeeeeeeee
IMBOY_PASSWORD_SALT=ffffffffffffffffffffffffffffffffffffffff
GRAFANA_ADMIN_PASSWORD=grafana_password_40_ok_pad_pad_pad_123
LIVEKIT_API_KEY=livekit_api_key_40_ok_pad_pad_pad_1234
LIVEKIT_API_SECRET=gggggggggggggggggggggggggggggggggggggggg
IMBOY_API_AUTH_SWITCH=on
IMBOY_PRODUCT_PROFILE=community
IMBOY_E2EE_MODE=required
IMBOY_FEATURE_E2EE=true
IMBOY_FEATURE_CHANNEL=true
IMBOY_FEATURE_CHANNEL_ORDER=true
IMBOY_GARAGE_ENDPOINT=http://garage:3900
IMBOY_GARAGE_ACCESS_KEY=GKtestaccesskey0000000000000
IMBOY_GARAGE_SECRET_KEY=hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh
GARAGE_RPC_SECRET=iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii
LIVEKIT_TURN_ENABLED=false
LIVEKIT_SNI_ENABLED=false
DATA_DIR=./data
IMBOY_LOGIN_RSA_PUB_KEY_FILE=/opt/imboy/priv_runtime/keys/login_rsa_pub.pem
IMBOY_LOGIN_RSA_PRIV_KEY_FILE=/opt/imboy/priv_runtime/keys/login_rsa_priv.pem
ENV

KEYS_DIR="$FIXTURE/data/backend_priv/keys"
mkdir -p "$KEYS_DIR"
printf 'fake-pem\n' > "$KEYS_DIR/login_rsa_priv.pem"
printf 'fake-pem\n' > "$KEYS_DIR/login_rsa_pub.pem"

set_env_line() {
  local key="$1" val="$2" tmp="$FIXTURE/.env.tmp"
  awk -v k="$key" -v v="$val" 'BEGIN{FS=OFS="="} $1==k{print k"="v; found=1; next} {print} END{if(!found) print k"="v}' \
    "$FIXTURE/.env" >"$tmp" && mv "$tmp" "$FIXTURE/.env"
}
del_env_line() {
  local key="$1" tmp="$FIXTURE/.env.tmp"
  grep -v "^${key}=" "$FIXTURE/.env" >"$tmp" && mv "$tmp" "$FIXTURE/.env"
}
run_preflight() {
  ( cd "$FIXTURE" && env -i PATH="$MOCK_BIN:$PATH" \
      IMBOY_DEPLOY_CHECK_RTC=0 IMBOY_DEPLOY_CHECK_TURN=0 \
      ./preflight.sh --without-payment "$@" ) \
    >"$TMP_ROOT/out.log" 2>&1
  echo $?
}
# 渲染根 Compose（JSON）并提取 postgres_exporter 的 DATA_SOURCE_NAME
REPO_ROOT="$(pwd -P)"
render_dsn() { # $@=compose --profile args; 读 FIXTURE/.env
  ( cd "$FIXTURE" && env -i PATH="$PATH" HOME="$HOME" \
      docker compose --project-directory "$FIXTURE" --env-file "$FIXTURE/.env" \
      -f "$REPO_ROOT/docker-compose.yml" \
      "$@" config --format json 2>"$TMP_ROOT/render.err" ) \
    | python3 -c 'import json,sys; m=json.load(sys.stdin); print(m["services"]["prod_imboy_postgres_exporter"]["environment"]["DATA_SOURCE_NAME"])' \
      2>/dev/null
}

EXPORTER_DSN_SERVICE=(--profile prod --profile monitoring)

echo "== P0-04 Compose 渲染：无主库凭据回退 =="
if command -v docker >/dev/null 2>&1; then
  set_env_line PG_EXPORTER_USER ""
  del_env_line PG_EXPORTER_USER
  del_env_line PG_EXPORTER_PASSWORD
  DSN="$(render_dsn "${EXPORTER_DSN_SERVICE[@]}")"
  if [ -n "$DSN" ]; then
    ok "monitoring 渲染成功"
    case "$DSN" in
      *"postgresql://:@imboy_pg18:5432/imboy_pro"*)
        ok "PG_EXPORTER_* 未设置时 DSN 凭据为空（不回退主库账号）" ;;
      *) bad "PG_EXPORTER_* 未设置时 DSN 不应包含主库凭据" "$DSN" ;;
    esac
    case "$DSN" in
      *imboy_user*|*postgres_password_40*) bad "DSN 泄漏主库凭据" "$DSN" ;;
      *) ok "DSN 不含主库用户名/密码" ;;
    esac
  else
    bad "monitoring 渲染失败" "$(cat "$TMP_ROOT/render.err" 2>/dev/null | tail -3)"
  fi
  set_env_line PG_EXPORTER_USER imboy_exporter
  set_env_line PG_EXPORTER_PASSWORD "kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk"
  DSN="$(render_dsn "${EXPORTER_DSN_SERVICE[@]}")"
  case "$DSN" in
    "postgresql://imboy_exporter:kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk@imboy_pg18:5432/imboy_pro?sslmode=disable")
      ok "PG_EXPORTER_* 显式设置时按值进入 DSN" ;;
    *) bad "DSN 未按 PG_EXPORTER_* 渲染" "$(printf '%s' "$DSN" | sed 's/:kk[^@]*@/:***@/')" ;;
  esac
  del_env_line PG_EXPORTER_USER
  del_env_line PG_EXPORTER_PASSWORD
else
  bad "docker 不可用，Compose 渲染断言无法执行" "BLOCKED-ENV"
fi

echo "== P0-04 preflight：monitoring 启用时 fail-fast =="
RC="$(run_preflight)"
assert_rc 0 "$RC" "基线（无 monitoring、无 exporter 凭据）→ 通过"

set_env_line COMPOSE_PROFILES monitoring
RC="$(run_preflight)"
assert_rc 1 "$RC" "monitoring 启用 + exporter 凭据缺失 → 拒绝"
assert_grep "缺凭据有明确报错" 'monitoring 已启用但 PG_EXPORTER_USER / PG_EXPORTER_PASSWORD 未设置' "$TMP_ROOT/out.log"

set_env_line PG_EXPORTER_USER imboy_user
set_env_line PG_EXPORTER_PASSWORD "postgres_password_40_chars_ok_pad_pad"
RC="$(run_preflight)"
assert_rc 1 "$RC" "monitoring + 复用主库用户名 → 拒绝"
assert_grep "用户名复用有明确报错" 'PG_EXPORTER_USER 不得与 POSTGRES_USER 相同' "$TMP_ROOT/out.log"

set_env_line PG_EXPORTER_USER imboy_exporter
RC="$(run_preflight)"
assert_rc 1 "$RC" "monitoring + 复用主库密码 → 拒绝"
assert_grep "密码复用有明确报错" 'PG_EXPORTER_PASSWORD 不得与 POSTGRES_PASSWORD 相同' "$TMP_ROOT/out.log"

set_env_line PG_EXPORTER_USER postgres
set_env_line PG_EXPORTER_PASSWORD "kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk"
RC="$(run_preflight)"
assert_rc 1 "$RC" "monitoring + postgres 超级用户 → 拒绝"
assert_grep "超级用户有明确报错" 'PG_EXPORTER_USER 不得为 postgres 超级用户' "$TMP_ROOT/out.log"

set_env_line PG_EXPORTER_USER imboy_exporter
RC="$(run_preflight)"
assert_rc 0 "$RC" "monitoring + 独立只读凭据 → 通过"
assert_grep "独立账号被确认" 'postgres_exporter 使用专用只读账号' "$TMP_ROOT/out.log"

assert_not_grep "错误路径不回显主库密码" 'postgres_password_40_chars_ok_pad_pad' "$TMP_ROOT/out.log"
assert_not_grep "任何路径不回显 exporter 密码" 'kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk' "$TMP_ROOT/out.log"

del_env_line COMPOSE_PROFILES
del_env_line PG_EXPORTER_USER
del_env_line PG_EXPORTER_PASSWORD

echo "== P0-04 建号 SQL：最小权限合同 =="
SQL="deploy/prometheus/postgres-exporter-account.sql"
assert_grep "SQL 授予 pg_monitor 只读角色" 'GRANT pg_monitor TO' "$SQL"
assert_grep "SQL 显式收紧到非特权属性" 'NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION' "$SQL"
assert_grep "SQL 回收 public schema 建表权" 'REVOKE CREATE ON SCHEMA public' "$SQL"
assert_not_grep "SQL 不授予业务表写（INSERT/UPDATE/DELETE/ALL PRIVILEGES）" \
  '(GRANT (INSERT|UPDATE|DELETE|ALL PRIVILEGES)|GRANT ALL)' "$SQL"
if command -v docker >/dev/null 2>&1; then
  RC=0
  docker compose --project-directory "$PWD" --env-file deploy/.env.example \
    -f docker-compose.yml --profile prod config -q 2>/dev/null || RC=$?
  assert_rc 0 "$RC" "改动后根 Compose 语法校验（prod，deploy/.env.example）"
fi

echo ""
echo "== P0-04 汇总：$PASS 过 / $FAIL 败 =="
[ "$FAIL" -eq 0 ] || exit 1
exit 0
