#!/usr/bin/env bash
# ============================================================
# scripts/check_release_consistency.sh 的 fixture 测试
# ------------------------------------------------------------
# 每项检查都跑「正例 + 反例」：只测正例的门禁等于没有门禁 ——
# 必须证明规则被破坏时它真的会失败。
# 运行 / Run:  bash test/scripts/imboy/check_release_consistency_test.sh
# ============================================================
set -uo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd)"
PASS=0
FAIL=0

ok() {
  PASS=$((PASS + 1))
  echo "  ✓ $1"
}
bad() {
  FAIL=$((FAIL + 1))
  echo "  ✗ $1"
}
expect_ok() {
  if [ "$2" -eq 0 ]; then ok "$1"; else bad "$1（期望通过，实际失败）"; fi
}
expect_fail() {
  if [ "$2" -ne 0 ]; then ok "$1"; else bad "$1（期望失败，实际通过 —— 门禁形同虚设）"; fi
}

# shellcheck source=scripts/check_release_consistency.sh
. "${ROOT}/scripts/checks/release/check_release_consistency.sh"

TMP="$(mktemp -d)"
trap 'rm -rf "${TMP}"' EXIT

# 构造一个「全绿」的最小 fixture 根目录
make_fixture() {
  local d="${TMP}/$1"
  rm -rf "$d"
  mkdir -p "$d/priv/migrations" "$d/scripts/lib" "$d/scripts/ops/verify" "$d/test/acceptance/wallet" "$d/test/scripts/imboy" "$d/src/lib" "$d/api" "$d/docs/ops" "$d/src"

  echo "9.9.9" >"$d/VERSION"
  echo '{release, {imboy, "9.9.9"}, [imboy]}.' >"$d/relx.config"

  echo "-- up" >"$d/priv/migrations/00000001_a.up.sql"
  echo "-- down" >"$d/priv/migrations/00000001_a.down.sql"
  cp "$ROOT"/priv/migrations/0000006{5_wallet_available_balance_constraint,6_validate_wallet_available_balance_constraint}.{up,down}.sql \
    "$d/priv/migrations/"

  echo "MulanPSL-2.0" >"$d/LICENSE"
  local f
  for f in backup_pg.sh restore_pg.sh imboy-deploy.sh lib/blue_green_deploy.sh backup_garage.sh ops/verify/restore_smoke.sh; do
    mkdir -p "$(dirname "$d/scripts/$f")"
    printf '#!/usr/bin/env bash\necho ok\n' >"$d/scripts/$f"
  done
  cp "$ROOT/test/acceptance/wallet/verify_wallet_constraint_clone.sh" "$d/test/acceptance/wallet/"
  cp "$ROOT/test/scripts/imboy/wallet_constraint_clone_guard_test.sh" "$d/test/scripts/imboy/"

  # 契约：正例包含全部商业路由；router 同步注册
  : >"$d/api/openapi.yaml"
  : >"$d/src/imboy_router.erl"
  local p
  for p in "${COMMERCIAL_PATHS[@]}"; do
    echo "  ${p}:" >>"$d/api/openapi.yaml"
    [ "$p" = "/brand" ] || echo "            {\"${p}\", some_handler, #{}}," >>"$d/src/imboy_router.erl"
  done

  cat >"$d/docs/ops/support-matrix.md" <<'MD'
| Erlang/OTP | 28+ |
| PostgreSQL | 18+ |
| Flutter | 3.8+ |
| Docker | 24+ |
MD
  echo "$d"
}

run() { # run <fn> <dir> -> 退出码，输出静默
  local fn="$1" dir="$2"
  CRC_PASS=0
  CRC_FAIL=0
  "$fn" "$dir" >/dev/null 2>&1
}

echo "== 版本一致性 =="
D="$(make_fixture version_ok)"
run check_version "$D"
expect_ok "VERSION 与 relx.config 一致时通过" $?

D="$(make_fixture version_bad)"
echo '{release, {imboy, "9.9.10"}, [imboy]}.' >"$D/relx.config"
run check_version "$D"
expect_fail "只 bump 了一处版本号时必须失败" $?

D="$(make_fixture version_missing)"
rm -f "$D/VERSION"
run check_version "$D"
expect_fail "VERSION 缺失时必须失败" $?

echo "== 迁移 up/down =="
D="$(make_fixture mig_ok)"
run check_migrations "$D"
expect_ok "up/down 成对时通过" $?

D="$(make_fixture mig_no_down)"
echo "-- up" >"$D/priv/migrations/00000002_b.up.sql"
run check_migrations "$D"
expect_fail "缺 down 脚本时必须失败" $?

D="$(make_fixture mig_dup)"
echo "-- up" >"$D/priv/migrations/00000001_dup.up.sql"
echo "-- down" >"$D/priv/migrations/00000001_dup.down.sql"
run check_migrations "$D"
expect_fail "迁移序号重复时必须失败" $?

echo "== 法律许可与运行时授权退役 =="
D="$(make_fixture lic_ok)"
run check_license "$D"
expect_ok "仓库许可存在且运行时授权已退役时通过" $?

D="$(make_fixture lic_module)"
touch "$D/src/lib/imboy_license.erl"
run check_license "$D"
expect_fail "残留运行时授权模块时必须失败" $?

D="$(make_fixture lic_route)"
printf '%s\n' '/api/adm/stats/license:' >>"$D/api/openapi.yaml"
run check_license "$D"
expect_fail "残留授权 API 时必须失败" $?

D="$(make_fixture lic_missing)"
rm -f "$D/LICENSE"
run check_license "$D"
expect_fail "LICENSE 缺失时必须失败" $?

echo "== 运维脚本 =="
D="$(make_fixture ops_ok)"
run check_ops_scripts "$D"
expect_ok "备份/恢复/部署脚本齐备且语法通过" $?

D="$(make_fixture ops_broken)"
printf '#!/usr/bin/env bash\nif [ 1 -eq 1 ]; then\n' >"$D/scripts/restore_pg.sh"
run check_ops_scripts "$D"
expect_fail "恢复脚本语法错误时必须失败" $?

D="$(make_fixture ops_missing)"
rm -f "$D/scripts/ops/verify/restore_smoke.sh"
run check_ops_scripts "$D"
expect_fail "恢复演练脚本缺失时必须失败" $?

echo "== 商业契约覆盖 =="
D="$(make_fixture contract_ok)"
run check_contract_coverage "$D"
expect_ok "商业路由全部有契约且已注册时通过" $?

D="$(make_fixture contract_missing)"
grep -v "^  /api/adm/sso/config:$" "$D/api/openapi.yaml" >"$D/api/openapi.tmp"
mv "$D/api/openapi.tmp" "$D/api/openapi.yaml"
run check_contract_coverage "$D"
expect_fail "商业路由漏写契约时必须失败" $?

D="$(make_fixture contract_ghost)"
grep -v '"/api/adm/sso/test"' "$D/src/imboy_router.erl" >"$D/src/router.tmp"
mv "$D/src/router.tmp" "$D/src/imboy_router.erl"
run check_contract_coverage "$D"
expect_fail "契约声明了 router 未注册的幽灵端点时必须失败" $?

echo "== 支持矩阵 =="
D="$(make_fixture matrix_ok)"
run check_support_matrix "$D"
expect_ok "支持矩阵声明齐全时通过" $?

D="$(make_fixture matrix_partial)"
grep -v "PostgreSQL" "$D/docs/ops/support-matrix.md" >"$D/docs/ops/m.tmp"
mv "$D/docs/ops/m.tmp" "$D/docs/ops/support-matrix.md"
run check_support_matrix "$D"
expect_fail "支持矩阵漏声明 PostgreSQL 时必须失败" $?

D="$(make_fixture matrix_missing)"
rm -f "$D/docs/ops/support-matrix.md"
run check_support_matrix "$D"
expect_fail "支持矩阵缺失时必须失败" $?

echo "== 钱包约束克隆 Gate =="
D="$(make_fixture wallet_gate_ok)"
run check_wallet_constraint_gate "$D"
expect_ok "隔离克隆 Gate 的离线守卫实际通过时放行" $?

D="$(make_fixture wallet_gate_missing)"
rm -f "$D/test/scripts/imboy/wallet_constraint_clone_guard_test.sh"
run check_wallet_constraint_gate "$D"
expect_fail "隔离克隆 Gate 守卫测试缺失时必须失败" $?

D="$(make_fixture wallet_gate_wiring)"
rm -f "$D/test/scripts/imboy/wallet_constraint_clone_guard_test.sh"
CRC_PASS=0
CRC_FAIL=0
IMBOY_ROOT="$D" crc_main >/dev/null 2>&1
expect_fail "总发布门禁必须真实调用隔离克隆 Gate" $?

echo ""
echo "通过 ${PASS} 项，失败 ${FAIL} 项"
[ "$FAIL" -eq 0 ]
