#!/usr/bin/env bash
# ============================================================
# 恢复脚本守卫测试 / Restore script guard tests
# ------------------------------------------------------------
# 覆盖 B-28：restore_pg.sh 的生产库守卫。
# 纯参数/守卫层测试，**不连任何数据库、不需要 docker**。
#
# 用法: bash scripts/test/restore_guard_test.sh
# ============================================================
set -uo pipefail

cd -P "$(dirname "$0")/../../.." || exit 1
SCRIPT="scripts/restore_pg.sh"
PASS=0; FAIL=0
RED='\033[0;31m'; GREEN='\033[0;32m'; NC='\033[0m'

ok()   { echo -e "${GREEN}  PASS${NC} $1"; PASS=$((PASS+1)); }
bad()  { echo -e "${RED}  FAIL${NC} $1"; echo "    输出: ${2:-<空>}"; FAIL=$((FAIL+1)); }

# A regression in a guard must never turn this test into a live deploy/restore.
# Clear inherited deployment settings and record all attempted transport calls,
# even when the script redirects their output or ignores their return codes.
GUARD_TMP="$(mktemp -d "${TMPDIR:-/tmp}/imboy-restore-guard.XXXXXX")" || exit 1
trap 'rm -rf -- "$GUARD_TMP"' EXIT
mkdir "$GUARD_TMP/bin" || exit 1
cat > "$GUARD_TMP/bin/deny-transport" <<'EOF'
#!/bin/sh
printf '%s\n' "${0##*/}" >> "$IMBOY_GUARD_TRANSPORT_LOG"
exit 112
EOF
chmod +x "$GUARD_TMP/bin/deny-transport" || exit 1
for transport in ssh scp rsync docker psql pg_restore; do
  ln -s deny-transport "$GUARD_TMP/bin/$transport" || exit 1
done

assert_local_rejects() {
  local desc="$1" needle="$2"; shift 2
  local out rc transport_log="$GUARD_TMP/transport.log"
  : > "$transport_log" || exit 1
  out="$(env -i PATH="$GUARD_TMP/bin:$PATH" HOME="$GUARD_TMP" TMPDIR="$GUARD_TMP" \
    IMBOY_GUARD_TRANSPORT_LOG="$transport_log" "$@" 2>&1 </dev/null)"; rc=$?
  if [ -s "$transport_log" ]; then
    bad "${desc}（参数守卫前触达传输或数据库工具）" "$(cat "$transport_log")"
  elif [ "$rc" -eq 0 ]; then
    bad "${desc}（期望拒绝，实际退出码 0）" "$out"
  elif ! printf '%s' "$out" | grep -Fq -- "$needle"; then
    bad "${desc}（退出码正确但未命中 '${needle}'）" "$out"
  else
    ok "$desc"
  fi
}

echo "== B-28 生产库守卫 =="

# 用一个不存在的备份文件即可：守卫必须**早于**文件存在性检查触发，
# 否则"目标是生产库"这件事会被"文件不存在"掩盖掉。
NOFILE="$GUARD_TMP/nonexistent.dump"

# 1) 不带 --target 时缺省就是生产库 —— 这正是最容易手滑的那条路
assert_local_rejects "缺省 target(=生产库) 被拒绝" "拒绝执行" \
  POSTGRES_DB=imboy_pro bash "$SCRIPT" "$NOFILE"

# 2) 显式把 target 写成生产库，同样拒绝
assert_local_rejects "显式 --target 生产库被拒绝" "拒绝执行" \
  POSTGRES_DB=imboy_pro bash "$SCRIPT" "$NOFILE" --target imboy_pro

# 3) 放行开关 + FORCE=1 同时使用被拒 —— 不允许一次绕过两道闸
assert_local_rejects "ALLOW_PRODUCTION_TARGET=1 与 FORCE=1 同时使用被拒绝" "不允许同时使用 FORCE=1" \
  POSTGRES_DB=imboy_pro ALLOW_PRODUCTION_TARGET=1 FORCE=1 bash "$SCRIPT" "$NOFILE" --target imboy_pro

# 4) 非生产目标：守卫放行，应当往下走到"备份文件不存在"才失败。
#    这条同时证明守卫**没有误杀**正常演练路径。
assert_local_rejects "非生产 target 通过守卫（止于文件不存在）" "备份文件不存在" \
  POSTGRES_DB=imboy_pro bash "$SCRIPT" "$NOFILE" --target imboy_restore_test

echo
echo "== B-21 演练与真实恢复同路径 =="

SMOKE="scripts/ops/verify/restore_smoke.sh"

# 演练脚本必须**委托** restore_pg.sh，而不是自己再写一遍 pg_restore。
# 这条断言就是"同路径"的尺子：有人把恢复逻辑抄回来时它先红。
if grep -q 'restore_pg.sh' "$SMOKE"; then
  ok "restore_smoke.sh 委托 restore_pg.sh 执行恢复"
else
  bad "restore_smoke.sh 未委托 restore_pg.sh（同路径判据不成立）" "$(grep -n 'pg_restore\|restore_pg' "$SMOKE" || true)"
fi

# 反向：演练脚本里不得再出现直接调用 pg_restore 的恢复语句。
# （restore_pg.sh 里那句才是唯一的恢复实现）
if grep -qE '^[^#]*pg_restore -U' "$SMOKE"; then
  bad "restore_smoke.sh 仍在直接调用 pg_restore（会绕开 timescaledb 包裹）" "$(grep -nE '^[^#]*pg_restore -U' "$SMOKE")"
else
  ok "restore_smoke.sh 不再直接调用 pg_restore"
fi

# 真实恢复脚本必须保留 timescaledb 包裹 —— 它现在是唯一实现，丢了就是两条路径一起坏。
# ⚠️ 必须匹配**真实的 SQL 调用**而不是函数名字符串：注释和 `|| fail "..." ` 的错误
#    文案里也有这个名字，光 grep 名字的断言在把 SQL 换成 SELECT 1 时照样是绿的
#    （RED 验证时实测过，第一版就是这么写的）。
for fn in timescaledb_pre_restore timescaledb_post_restore; do
  if grep -q "SELECT ${fn}()" "$SCRIPT"; then
    ok "restore_pg.sh 保留 SELECT ${fn}()"
  else
    bad "restore_pg.sh 缺少 SELECT ${fn}()（hypertable 数据会静默丢失）" \
        "$(grep -n "$fn" "$SCRIPT" || true)"
  fi
done

echo
echo "== B-22 行数断言与演练指标 =="

# 判据是"恢复后消息表行数 > 0"。只数表数量抓不到 timescaledb 那个坑 ——
# 缺包裹时表全在、只是空的。
if grep -q 'SELECT count(\*) FROM public' "$SMOKE"; then
  ok "restore_smoke.sh 核对消息表行数（不只是表数量）"
else
  bad "restore_smoke.sh 未核对行数" ""
fi

# 与源库对照而非硬断言 >0：msg_c2c 是投递队列，ACK 后行会被删，
# 安静的小部署里它合法地就是 0 行，硬断言会假失败。
# ⚠️ 必须匹配真实的 fail 调用，不能只 grep 中文短语 —— 注释里也有同样的话，
#    那样的断言在把 fail 换成 warn 之后照样是绿的（RED 时实测过）。
if grep -qE '^[[:space:]]*fail ".*源库有' "$SMOKE"; then
  ok "源库有数据而恢复为 0 行时 fail（空库不假失败，丢数据必被抓）"
else
  bad "行数不一致时未 fail" "$(grep -n '源库有' "$SMOKE" || true)"
fi

# 失败必须推指标，否则演练失败只留在 cron 日志里，没人会被通知到
if grep -q 'push_restore_result 0' "$SMOKE"; then
  ok "演练失败推 status=0 指标"
else
  bad "演练失败未推指标（Alertmanager 收不到）" ""
fi

# DRY_RUN 不得推成功指标：cron 里误设 DRY_RUN=1 会让"备份可恢复"永远显示为绿
DRY_SECTION="$(sed -n '/DRY_RUN.*=.*"1"/,/^fi$/p' "$SMOKE")"
if printf '%s' "$DRY_SECTION" | grep -q 'push_restore_result 1'; then
  bad "DRY_RUN 分支推了成功指标（会造成假绿）" "$DRY_SECTION"
else
  ok "DRY_RUN 分支不推成功指标"
fi

# 共享库必须提供 push_restore_result
if grep -q 'push_restore_result()' scripts/lib/metrics_push.sh; then
  ok "metrics_push.sh 提供 push_restore_result"
else
  bad "metrics_push.sh 缺 push_restore_result" ""
fi

# 告警规则必须引用脚本真实推出去的指标名（B-26 那类"名字对不上"的坑）
for m in imboy_restore_drill_last_status imboy_restore_drill_last_success_timestamp; do
  if grep -q "$m" deploy/prometheus/rules/imboy-alerts.yml && grep -q "$m" scripts/lib/metrics_push.sh; then
    ok "指标名两侧一致: ${m}"
  else
    bad "指标名两侧不一致: ${m}（告警永远不触发）" ""
  fi
done

echo
echo "== C-51/C-52 部署脚本 =="

DEPLOY="scripts/lib/blue_green_deploy.sh"
UNIFIED_DEPLOY="scripts/imboy-deploy.sh"
TEST_VSN="$(tr -d '[:space:]' < VERSION)"
TEST_SOURCE_HEAD=0123456789abcdef0123456789abcdef01234567
TEST_NODE_NAME="prod_${TEST_SOURCE_HEAD:0:9}"

assert_local_rejects "私有蓝绿实现拒绝直接调用" "内部实现" \
  bash "$DEPLOY" example.invalid "$TEST_VSN" "$TEST_NODE_NAME"
assert_local_rejects "统一部署入口拒绝未知选项" "用法:" \
  bash "$UNIFIED_DEPLOY" api --unknown

if [ ! -e scripts/deploy.sh ]; then
  ok "旧 scripts/deploy.sh 路径已删除"
else
  bad "旧 scripts/deploy.sh 路径仍存在" ""
fi

if grep -q -- "--exclude='.env.deploy\*'" "$DEPLOY"; then
  ok "本地源码同步排除所有客户部署配置"
else
  bad "本地源码同步可能泄漏客户部署配置" ""
fi

# Only the parameter under test is invalid. The current entry point requires
# a valid, distinct blue/green TSID identity before checking path and mode.
DEPLOY_GUARD_ENV=(IMBOY_DEPLOY_INTERNAL=1 IMBOY_DEPLOY_TSID_DC_ID=1
  IMBOY_DEPLOY_TSID_DC_BITS=3 IMBOY_DEPLOY_TSID_BLUE_NODE_ID=1
  IMBOY_DEPLOY_TSID_GREEN_NODE_ID=2 "IMBOY_DEPLOY_SOURCE_HEAD=$TEST_SOURCE_HEAD")
assert_local_rejects "E2EE mode 含非法单引号被拒绝" "IMBOY_DEPLOY_E2EE_MODE 非法" \
  "${DEPLOY_GUARD_ENV[@]}" "IMBOY_DEPLOY_E2EE_MODE=required'" \
  bash "$DEPLOY" example.invalid "$TEST_VSN" "$TEST_NODE_NAME"
assert_local_rejects "蓝端口含非法分号被拒绝" "无效 BLUE_PORT" \
  "${DEPLOY_GUARD_ENV[@]}" "IMBOY_DEPLOY_BLUE_PORT=9800;" \
  bash "$DEPLOY" example.invalid "$TEST_VSN" "$TEST_NODE_NAME"
assert_local_rejects "远端项目路径含非法引号被拒绝" "unsafe PROJECT_DIR" \
  "${DEPLOY_GUARD_ENV[@]}" "IMBOY_DEPLOY_PROJECT_DIR=/tmp/guard-fixture'" \
  bash "$DEPLOY" example.invalid "$TEST_VSN" "$TEST_NODE_NAME"


assert_local_rejects "节点名必须来自完整源提交" "节点身份必须由原始发布提交派生" \
  "${DEPLOY_GUARD_ENV[@]}" bash "$DEPLOY" example.invalid "$TEST_VSN" prod_123456789
assert_local_rejects "拒绝把未提交工作区作为发布来源" "禁止未提交的 release 工作区来源" \
  "${DEPLOY_GUARD_ENV[@]}" IMBOY_DEPLOY_OFFLINE_WORKTREE=1 \
  bash "$DEPLOY" --offline example.invalid "$TEST_VSN" "$TEST_NODE_NAME"

# C-51：就绪判断必须探 /healthz 并校验版本，不能只看端口
if grep -q 'wait_for_health "\$APP_PORT" "\$VSN"' "$DEPLOY"; then
  ok "部署就绪判断使用 wait_for_health + 版本"
else
  bad "部署仍用端口探测判就绪（残留进程会被误判成功）" "$(grep -n 'wait_for_port "\$APP_PORT"' "$DEPLOY" || true)"
fi

if grep -q 'IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES=' "$DEPLOY" \
   && grep -q '插件签名可信公钥必须是 32 字节' "$UNIFIED_DEPLOY"; then
  ok "销售版可信插件公钥在 SSH 前校验并显式传给新节点"
else
  bad "销售版可能在停旧节点后才发现插件签名公钥缺失" ""
fi

if grep -q '重复部署直接成功' "$DEPLOY" \
   && grep -q '清理同版本上次失败的非活动 release' "$DEPLOY" \
   && ! grep -q '删除并继续部署' "$DEPLOY"; then
  ok "相同 release 重复执行具备幂等成功和失败残留恢复路径"
else
  bad "重复发布仍依赖人工删除或缺少幂等路径" ""
fi

if grep -qE '^\s*BODY=.*healthz' "$DEPLOY"; then
  ok "wait_for_health 真的探 /healthz"
else
  bad "wait_for_health 未探 /healthz" ""
fi

# C-52：用真实执行行证明 reload → stop/drain → migrate，不能拿章节标题充数。
# 模式同步说明（2026-09-28）：blue_green 的迁移命令现按 staging 组装为
# make ctl ARGS='$MIGRATE_CMD'（db migrate / db migrate --dir ...），
# 字面量 'db migrate' 模式不再命中执行行；本修复只更新 grep 形状，
# 时序不变量（reload < stop < migrate）与断言强度不变。
SW_LINE="$(grep -nE '^[[:space:]]*nginx -t && nginx -s reload' "$DEPLOY" | tail -1 | cut -d: -f1)"
STOP_LINE="$(grep -nE '^[[:space:]]+stop_old_node$' "$DEPLOY" | tail -1 | cut -d: -f1)"
MG_LINE="$(grep -nE "^[[:space:]]*ssh_exec .*make ctl ARGS=" "$DEPLOY" | head -1 | cut -d: -f1)"
if [ -n "$SW_LINE" ] && [ -n "$STOP_LINE" ] && [ -n "$MG_LINE" ] \
   && [ "$SW_LINE" -lt "$STOP_LINE" ] && [ "$STOP_LINE" -lt "$MG_LINE" ]; then
  ok "真实时序为 reload → stop/drain → migrate（${SW_LINE} < ${STOP_LINE} < ${MG_LINE}）"
else
  bad "完整迁移前未完成真实切流与旧节点 drain" \
    "switch=${SW_LINE} stop=${STOP_LINE} migrate=${MG_LINE}"
fi

if grep -qE 'if ! ssh_exec .*timeout 20s .*bin/imboy.* stop' "$DEPLOY" \
   && grep -q 'stop_release_processes "$OLD_DIR"' "$DEPLOY"; then
  ok "旧节点 stop 有 20s 优雅期限，超时后按 release 根目录精确回收"
else
  bad "旧节点 stop 超时后缺少精确进程回收" ""
fi

RECOVERY_BODY="$(sed -n '/^recover_old_node_before_cutover()/,/^}/p' "$DEPLOY")"
if printf '%s' "$RECOVERY_BODY" | grep -q 'TRAFFIC_SWITCHED.*-eq 0' \
   && printf '%s' "$RECOVERY_BODY" | grep -q "IMBOY_AUTO_MIGRATE=false" \
   && printf '%s' "$RECOVERY_BODY" | grep -q 'plugin_trusted_ed25519.pub' \
   && printf '%s' "$RECOVERY_BODY" | grep -q 'IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES=' \
   && printf '%s' "$RECOVERY_BODY" | grep -q 'wait_for_health_status'; then
  ok "切流前失败会带原 release 公钥恢复旧节点并验证健康"
else
  bad "切流前失败可能遗留 Nginx 指向已停止节点" "$RECOVERY_BODY"
fi

# Include recovery after the active release and TSID identity checks.
STOPPED_UPSTREAM="$(sed -n '/^if ! ssh_exec "ss -tlnH .*OLD_PORT/,/^  ACTIVE_S2C_ARCHIVE=/p' "$DEPLOY")"
LEGACY_CHECK="$(printf '%s\n' "$STOPPED_UPSTREAM" | grep -nF '[ "$CURRENT_COLOR" != legacy ]' | cut -d: -f1)"
LEGACY_REJECT="$(printf '%s\n' "$STOPPED_UPSTREAM" | grep -nF '|| fail "Nginx 指向的 legacy 端口' | cut -d: -f1)"
FIRST_INSTALL="$(printf '%s\n' "$STOPPED_UPSTREAM" | grep -nE '^[[:space:]]*CURRENT_COLOR=none$' | cut -d: -f1)"
if grep -Fq 'NGINX_PORT="$(probe_nginx_port)"' "$DEPLOY" \
   && printf '%s' "$STOPPED_UPSTREAM" | grep -Fq 'if OLD_DIR="$(find_stopped_release_for_port "$OLD_PORT")"; then' \
   && printf '%s' "$STOPPED_UPSTREAM" | grep -Fq 'safe_release_dir "$OLD_DIR" || fail' \
   && printf '%s' "$STOPPED_UPSTREAM" | grep -Fq 'read_stopped_tsid_identity "$OLD_DIR"' \
   && printf '%s' "$STOPPED_UPSTREAM" | grep -qE '^[[:space:]]*OLD_NODE_STOPPED=1$' \
   && printf '%s' "$STOPPED_UPSTREAM" | grep -qE '^[[:space:]]*recover_old_node_before_cutover' \
   && printf '%s' "$STOPPED_UPSTREAM" | grep -qE '^[[:space:]]*FAIL_RECOVERY_ATTEMPTED=0$' \
   && [ -n "$LEGACY_CHECK" ] && [ -n "$LEGACY_REJECT" ] && [ -n "$FIRST_INSTALL" ] \
   && [ "$((LEGACY_CHECK + 1))" -eq "$LEGACY_REJECT" ] \
   && [ "$LEGACY_REJECT" -lt "$FIRST_INSTALL" ]; then
  ok "停机 upstream 使用可信 release 恢复点，不误判为首次安装"
else
  bad "重复部署仍可能把既有停机状态误判为首次安装" ""
fi

# 本轮 E2EE 归档改动：00000064 是新代码切流前必需的 additive schema。
# 它必须在切流前执行，但完整 migrate 仍保留在切流之后。
EXPAND_DEF_LINE="$(grep -n '^run_expand_migrations()' "$DEPLOY" | cut -d: -f1)"
EXPAND_CALL_LINE="$(grep -nE '^[[:space:]]*run_expand_migrations$' "$DEPLOY" | cut -d: -f1)"
START_LINE="$(grep -nE '^start_candidate "\$APP_PORT" "\$TSID_NODE_ENV"$' "$DEPLOY" | cut -d: -f1)"
START_BODY="$(sed -n '/^start_candidate() {$/,/^}$/p' "$DEPLOY")"
# ssh_exec now sends a multiline command; inspect its actual bounded daemon exec, not a comment or the function name.
START_DAEMON_LINE="$(printf '%s\n' "$START_BODY" |
  grep -E '^[[:space:]]+IMBOYENV=pro .* \$identity_env timeout \$timeout_args -k 5 \$HEALTH_TIMEOUT_SECS \./bin/imboy daemon([[:space:]]|$)' || true)"
if [ -n "$EXPAND_DEF_LINE" ] && [ -n "$EXPAND_CALL_LINE" ] \
   && [ -n "$START_LINE" ] && [ "$EXPAND_DEF_LINE" -lt "$EXPAND_CALL_LINE" ] \
   && [ "$EXPAND_CALL_LINE" -lt "$START_LINE" ] \
   && printf '%s' "$START_DAEMON_LINE" | grep -Fq '$identity_env timeout $timeout_args -k 5 $HEALTH_TIMEOUT_SECS ./bin/imboy daemon'; then
  ok "新节点启动前执行显式 expand 迁移（行 ${EXPAND_CALL_LINE} < ${START_LINE}）"
else
  bad "expand 迁移未排在新节点启动前" "expand=${EXPAND_CALL_LINE} start=${START_LINE}"
fi

if [ -n "$START_LINE" ] \
   && printf '%s' "$START_DAEMON_LINE" | grep -Fq "IMBOY_AUTO_MIGRATE='\$START_AUTO_MIGRATE'" \
   && grep -q 'START_AUTO_MIGRATE=false' "$DEPLOY" \
   && grep -q 'START_AUTO_MIGRATE=true' "$DEPLOY"; then
  ok "蓝绿禁用启动迁移，首次空库安装保留 bootstrap 迁移"
else
  bad "启动迁移模式未区分蓝绿与首次安装" "start=${START_LINE}"
fi

if grep -q "grep -q '{auto_migrate,\[ \]\*false}'" "$DEPLOY"; then
  ok "release sys.config 持久化禁用启动期迁移"
else
  bad "禁迁移状态只存在于单次 daemon 环境" ""
fi

UNIFIED_DEPLOY="scripts/imboy-deploy.sh"
DEPLOY_API_BODY="$(sed -n '/^deploy_api()/,/^}/p' "$UNIFIED_DEPLOY")"
DEPLOY_API_EXEC="$(printf '%s' "$DEPLOY_API_BODY" | sed 's/[[:space:]]*#.*$//')"
ALL_BODY="$(sed -n '/^  all)/,/^    ;;/p' "$UNIFIED_DEPLOY")"
if ! printf '%s' "$DEPLOY_API_EXEC" | grep -qE \
    '^[[:space:]]*bash .*lib/blue_green_deploy\.sh'; then
  bad "统一 api 入口缺少私有蓝绿实现执行命令" ""
elif printf '%s' "$DEPLOY_API_EXEC" | grep -q -- '--no-migrate'; then
  bad "统一 api 入口仍绕过私有蓝绿实现的迁移阶段" "--no-migrate"
else
  ok "统一 api 入口由私有实现原子编排切流、迁移与停旧节点"
fi

SKIP_GUARD="$(sed -n '/if \[ "$SKIP_MIGRATE" -eq 1 \].*STOP_OLD/,/^fi$/p' "$DEPLOY")"
if printf '%s' "$SKIP_GUARD" | grep -qE '^[[:space:]]*STOP_OLD=false$'; then
  ok "--no-migrate 强制保留旧节点"
else
  bad "--no-migrate 仍可能停止旧节点" "$SKIP_GUARD"
fi

if ! printf '%s' "$ALL_BODY" | grep -qE '^[[:space:]]+deploy_api$' \
   || ! printf '%s' "$ALL_BODY" | grep -qE '^[[:space:]]+deploy_admin$'; then
  bad "all 入口缺少 api/admin 主流程" "$ALL_BODY"
elif printf '%s' "$ALL_BODY" | grep -qE '^[[:space:]]+deploy_migrate$'; then
  bad "all 入口仍在 deploy_api 后重复拆分迁移" "deploy_migrate"
else
  ok "all 入口不再二次执行迁移"
fi

MIGRATE_BODY="$(sed -n '/^deploy_migrate()/,/^}/p' "$UNIFIED_DEPLOY")"
if printf '%s' "$MIGRATE_BODY" | grep -q 'BLUE_STATE=.*ss -tlnH' \
   && printf '%s' "$MIGRATE_BODY" | grep -q 'GREEN_STATE=.*ss -tlnH' \
   && printf '%s' "$MIGRATE_BODY" | grep -q 'version.*DEPLOY_VSN'; then
  ok "独立 migrate 在执行前证明另一蓝绿端口已关闭且目标版本健康"
else
  bad "独立 migrate 缺少旧节点 drain/目标版本门禁" ""
fi

if grep -q '00000064_msg_store_sender_did.up.sql' "$DEPLOY" \
   && grep -q 'public.msg_store.sender_did' "$DEPLOY"; then
  ok "00000064 sender_did schema 执行与验证均已接入"
else
  bad "00000064 sender_did 未纳入切流前 schema 门禁" ""
fi

BOUNDARY_PROBE="$(sed -n '/^probe_boundary_schema()/,/^}/p' "$DEPLOY")"
if printf '%s' "$BOUNDARY_PROBE" | grep -q "conrelid=to_regclass('public.msg_c2g_recipient_snapshot')" \
   && printf '%s' "$BOUNDARY_PROBE" | grep -q "conrelid=to_regclass('public.msg_c2g_request_ledger')" \
   && ! printf '%s' "$BOUNDARY_PROBE" | grep -q -- '::regclass'; then
  ok "boundary schema 探测允许目标表尚不存在"
else
  bad "boundary schema 探测仍会在目标表不存在时抛错" "$BOUNDARY_PROBE"
fi

STRUCTURE_LINE="$(printf '%s\n' "$BOUNDARY_PROBE" | grep -n "table_name='msg_store_staging'.*column_name='conv_seq'" | head -1 | cut -d: -f1)"
BACKLOG_LINE="$(printf '%s\n' "$BOUNDARY_PROBE" | grep -n 'FROM public.msg_store_staging s' | head -1 | cut -d: -f1)"
SHORT_CIRCUIT_LINE="$(printf '%s\n' "$BOUNDARY_PROBE" | grep -nF "0) printf '%s\\n' 0; return 0" | head -1 | cut -d: -f1)"
if [ -n "$STRUCTURE_LINE" ] && [ -n "$SHORT_CIRCUIT_LINE" ] && [ -n "$BACKLOG_LINE" ] \
   && [ "$STRUCTURE_LINE" -lt "$SHORT_CIRCUIT_LINE" ] \
   && [ "$SHORT_CIRCUIT_LINE" -lt "$BACKLOG_LINE" ]; then
  ok "boundary 先确认 staging.conv_seq 结构，未就绪时不执行 backlog SQL"
else
  bad "boundary backlog SQL 可能在 staging.conv_seq 创建前被解析" "$BOUNDARY_PROBE"
fi

# C-52：回滚入口存在，且切之前会探目标色健康
if grep -q -- '--rollback)' "$DEPLOY"; then
  ok "存在 --rollback 子命令"
else
  bad "无回滚入口（出事只能手工改 nginx）" ""
fi

if sed -n '/ROLLBACK.*-eq 1/,/^fi$/p' "$DEPLOY" | grep -q 'healthz'; then
  ok "回滚前先探目标色健康（不切到死节点上）"
else
  bad "回滚未校验目标色健康" ""
fi

ROLLBACK_BODY="$(sed -n '/^rollback()/,/^}/p' "$UNIFIED_DEPLOY")"
if printf '%s' "$ROLLBACK_BODY" | grep -q 'blue_green_deploy.sh.*--rollback'; then
  ok "统一入口复用私有 fail-closed 回滚实现"
else
  bad "统一入口仍维护独立且可能漂移的回滚逻辑" ""
fi

echo
echo "总计: PASS=${PASS} FAIL=${FAIL}"
[ "$FAIL" -eq 0 ]
