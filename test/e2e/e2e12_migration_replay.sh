#!/usr/bin/env bash
# e2e12_migration_replay.sh — E2E12-E12-2 独立迁移栈编排腿
# （独立栈端口 + 迁移重放 + 历史行回种 + 棘轮三口径复测）[E2E12]
#
# 编排内容（幂等可重跑）：
#   1. 在沙箱 PG 实例（127.0.0.1:15432）新建隔离库 e2e12_replay
#      （唯一允许 DROP/CREATE 的库；imboy_v1 只读对照，postgres/template* 零触碰）。
#   2. 装十二件套扩展（逐字复刻 RESIDUAL-P1 §b / admin-nightly-hybrid.yml 配方：
#      迁移文件不含 CREATE EXTENSION，扩展必须先铺——nightly W1-A01 教训）。
#   3. 用 scripts/ops/migration/drill_migrate.escript up（erlang_migrate strict 模式，
#      与 imboy_migrate:migrate/0 同口径）把迁移链从零 up 到现尾。
#   4. 基线段回种历史行（legacy 形状，列形态全部从迁移 SQL / 现行 repo 推导）：
#      organization + enterprise_application（解耦前形态）+ 其 credential +
#      bot `eapp_<application_key>` 前缀行（逐字镜像
#      src/repo/enterprise_webhook_repo.erl upsert_config_tx/5 的 INSERT 形态）。
#      oracle = INSERT 成功 + SELECT 回读逐字段比对。
#   5. 验证段：applied 计数=文件计数；schema_migrations 单行终态（golang-migrate
#      单行语义）；关键表存在性；与 imboy_v1 public 表计数差=0；anchor_scan.sh
#      三口径棘轮复测（57/42/58，静态）。
#   6. 机读摘要：E2E12_REPLAY_OK applied=<n> tables=<n> seeded=<k>（失败则
#      E2E12_REPLAY_FAIL <reason>，RC!=0）。
#
# 用法（在 backend 仓根或任意目录）：bash test/e2e/e2e12_migration_replay.sh
# 环境变量：PGHOST/PGPORT/PGUSER/PGPASSWORD（默认沙箱 127.0.0.1:15432 postgres/run01sandbox）
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
PGHOST="${PGHOST:-127.0.0.1}"
PGPORT="${PGPORT:-15432}"
PGUSER="${PGUSER:-postgres}"
export PGPASSWORD="${PGPASSWORD:-run01sandbox}"
DB_NAME="e2e12_replay"   # 唯一允许 DROP/CREATE 的自建隔离库
SRC_DB="imboy_v1"        # 运行栈在用库：只读对照，零写零 DDL

step() { echo "[e2e12-replay] $*"; }
die()  { echo "E2E12_REPLAY_FAIL $*" >&2; exit 1; }

psql_db()   { command psql -X -h "$PGHOST" -p "$PGPORT" -U "$PGUSER" -v ON_ERROR_STOP=1 -q "$@"; }
psql_inst() { psql_db -d postgres "$@"; }   # 实例级 DDL 只经由 postgres 库发出

# ---- 0. 自检：库名护栏 + PG 就绪 --------------------------------------------
[ "$DB_NAME" = "e2e12_replay" ] || die "db_guard DB_NAME 必须字面量 e2e12_replay（got=$DB_NAME）"
pg_isready -h "$PGHOST" -p "$PGPORT" >/dev/null || die "pg_not_ready $PGHOST:$PGPORT"
[ -x "$REPO_ROOT/scripts/ops/migration/drill_migrate.escript" ] || die "migrator_missing"
[ -d "$REPO_ROOT/deps/epgsql/ebin" ] && [ -d "$REPO_ROOT/deps/erlang_migrate/ebin" ] \
    || die "deps_ebin_missing（drill_migrate 依赖 deps/{epgsql,erlang_migrate}/ebin）"
step "0 preflight OK repo=$REPO_ROOT pg=$PGHOST:$PGPORT"

# ---- 1. 建独立隔离库（只 drop 自建的 e2e12_replay） ---------------------------
psql_inst -c "DROP DATABASE IF EXISTS $DB_NAME WITH (FORCE)" || die "drop_db_rc"
psql_inst -c "CREATE DATABASE $DB_NAME"                      || die "create_db_rc"
step "1 isolated db created: $DB_NAME"

# ---- 2. 十二件套扩展（逐字复刻 nightly 配方，先于迁移） ------------------------
for ext in timescaledb postgis pg_jieba pgcrypto pg_trgm vector citext \
           btree_gin btree_gist '"uuid-ossp"' hstore unaccent; do
    psql_db -d "$DB_NAME" -c "CREATE EXTENSION IF NOT EXISTS $ext;" \
        || die "extension_failed $ext"
done
step "2 extensions installed (12)"

# ---- 3. 全链迁移 up（erlang_migrate strict，drill_migrate 显式 PGDATABASE） ----
N_FILES="$(ls "$REPO_ROOT"/priv/migrations/*.up.sql | wc -l | tr -d ' ')"
HEAD_VERSION_NUM="$(ls "$REPO_ROOT"/priv/migrations | grep -E '\.up\.sql$' \
    | sed -E 's/^([0-9]+)_.*/\1/' | sort -n | tail -1)"
HEAD_VERSION_NUM="$((10#$HEAD_VERSION_NUM))"
MIG_OUT="$( cd "$REPO_ROOT" && IMBOY_DIR="$REPO_ROOT" \
    PGHOST="$PGHOST" PGPORT="$PGPORT" PGUSER="$PGUSER" PGDATABASE="$DB_NAME" \
    escript scripts/ops/migration/drill_migrate.escript up )" || die "migrate_up_rc out=$MIG_OUT"
[ "$MIG_OUT" = "ok" ] || die "migrate_up_not_ok out=$MIG_OUT"
N_APPLIED="$(psql_db -d "$DB_NAME" -Atc "SELECT count(*) FROM schema_migrations_history")"
[ "$N_APPLIED" = "$N_FILES" ] || die "applied_count applied=$N_APPLIED files=$N_FILES"
HEAD_STATE="$(psql_db -d "$DB_NAME" -Atc "SELECT version || '|' || dirty::text FROM schema_migrations")"
# PG18 boolean→text（显式 cast 与 || 隐式路径一致）渲染全字 false，非 psql 裸列显示的 f
[ "$HEAD_STATE" = "$HEAD_VERSION_NUM|false" ] \
    || die "head_state got=$HEAD_STATE expected=$HEAD_VERSION_NUM|false"
echo "MIGRATE_OK applied=$N_APPLIED head=$HEAD_VERSION_NUM dirty=false"
step "3 migrate up to head OK (strict history rows=$N_APPLIED)"

# ---- 4. 基线段回种历史行（legacy 形状；列形态源自迁移 SQL 与现行 repo） ---------
# 固定 TSID 形态主键（隔离库，无碰撞面）；64-hex secret_digest 满足 ck_eac_secret_digest。
U_OWNER=712040000000000001
U_PRINCIPAL=712040000000000002
ORG_ID=712040000000000101
APP_ID=712040000000000201
CRED_ID=712040000000000301
# 64-hex fixture 值（仅满足 ck_eac_secret_digest 长度校验，非真实凭证）
DIGEST_FIXTURE="0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
psql_db -d "$DB_NAME" <<SQL || die "seed_insert_rc"
BEGIN;
-- 机构 Owner（"user" 必填列：account/password/reg_ip/reg_cosv；其余取 DEFAULT）
INSERT INTO public."user" (id, account, password, nickname, reg_ip, reg_cosv, status)
    VALUES ($U_OWNER, 'e2e12_org_owner', 'e2e12-not-a-real-secret', 'E2E12 Org Owner',
            '127.0.0.1', 'e2e12', 1);
-- App principal / bot 载体 user（bot 作为一等 user 账号，account_type=3，迁移 00000027 列）
INSERT INTO public."user" (id, account, password, nickname, reg_ip, reg_cosv, account_type, status)
    VALUES ($U_PRINCIPAL, 'eapp_e2e12_bot', 'e2e12-not-a-real-secret', 'E2E12 App Principal',
            '127.0.0.1', 'e2e12', 3, 1);
INSERT INTO organization (id, name, owner_id, status)
    VALUES ($ORG_ID, 'E2E12 Replay Org', $U_OWNER, 'active');
-- 解耦前形态行：Application 归 Org、绑定可信 service-principal user
-- （enterprise_webhook_repo 模块注释：ownership 绑定链 Application -> principal_user_id <-> bot.user_id）
-- 注：allowed_scopes 列已由 00000210_internal_hmac_only DROP（HMAC-only 转向），链尾不回种
INSERT INTO enterprise_application (id, organization_id, principal_user_id, application_key,
                                    name, status, allowed_redirect_uris)
    VALUES ($APP_ID, $ORG_ID, $U_PRINCIPAL, 'e2e12_app', 'E2E12 Replay Application',
            'active', '{}'::text[]);
-- credential 形态 r10legacy_<credential_id>.<secret>（中性化替代：退役字面量不入交付树）：DB 只存 SHA-256 digest（64 hex）与非敏感 prefix
INSERT INTO enterprise_application_credential (id, organization_id, application_id,
                                               credential_prefix, secret_digest, status)
    VALUES ($CRED_ID, $ORG_ID, $APP_ID, 'r10legacy_e2e12cred01', '$DIGEST_FIXTURE', 'active');
-- bot eapp_ 前缀行：逐字镜像 enterprise_webhook_repo:upsert_config_tx/5 的 INSERT
-- （username='eapp_<application_key>'；api_token/verify_token 置 NULL 避 UNIQUE；
--   token_migrated=true/'[]' 命令权限/is_public=false）
INSERT INTO public.bot (user_id, name, username, owner_uid, webhook_url, api_token, verify_token,
                        api_token_digest, api_token_prefix, verify_token_enc, token_migrated,
                        commands, permissions, events, is_public, status)
    VALUES ($U_PRINCIPAL, 'application', 'eapp_e2e12_app', $U_PRINCIPAL,
            'https://e2e12.example.invalid/webhook', NULL, NULL, '', '', '', true,
            '[]', '[]', '["message.sent"]'::jsonb, false, 1);
COMMIT;
SQL
step "4 seeded rows inserted (users=2 org=1 app=1 credential=1 bot=1)"

# ---- 5. 验证段 ----------------------------------------------------------------
# 5d-1 回种行回读逐字段比对（oracle）
expect() { # expect <label> <expected> <actual>
    if [ "$2" = "$3" ]; then echo "PASS [seed] $1"; else
        die "seed_mismatch $1 expected=<$2> actual=<$3>"; fi
}
R="$(psql_db -d "$DB_NAME" -Atc "SELECT id||'|'||account||'|'||account_type::text||'|'||status::text FROM public.\"user\" WHERE id=$U_OWNER")"
expect user_owner "$U_OWNER|e2e12_org_owner|0|1" "$R"
R="$(psql_db -d "$DB_NAME" -Atc "SELECT id||'|'||account||'|'||account_type::text||'|'||status::text FROM public.\"user\" WHERE id=$U_PRINCIPAL")"
expect user_principal "$U_PRINCIPAL|eapp_e2e12_bot|3|1" "$R"
R="$(psql_db -d "$DB_NAME" -Atc "SELECT id||'|'||name||'|'||owner_id||'|'||status||'|'||branding::text||'|'||settings::text FROM organization WHERE id=$ORG_ID")"
expect organization "$ORG_ID|E2E12 Replay Org|$U_OWNER|active|{}|{}" "$R"
R="$(psql_db -d "$DB_NAME" -Atc "SELECT id||'|'||organization_id||'|'||principal_user_id||'|'||application_key||'|'||name||'|'||status||'|'||allowed_redirect_uris::text FROM enterprise_application WHERE id=$APP_ID")"
expect enterprise_application "$APP_ID|$ORG_ID|$U_PRINCIPAL|e2e12_app|E2E12 Replay Application|active|{}" "$R"
R="$(psql_db -d "$DB_NAME" -Atc "SELECT id||'|'||organization_id||'|'||application_id||'|'||credential_prefix||'|'||secret_digest||'|'||status FROM enterprise_application_credential WHERE id=$CRED_ID")"
expect enterprise_application_credential "$CRED_ID|$ORG_ID|$APP_ID|r10legacy_e2e12cred01|$DIGEST_FIXTURE|active" "$R"
R="$(psql_db -d "$DB_NAME" -Atc "SELECT user_id||'|'||username||'|'||owner_uid||'|'||name||'|'||webhook_url||'|'||coalesce(api_token,'<NULL>')||'|'||coalesce(verify_token,'<NULL>')||'|'||api_token_digest||'|'||api_token_prefix||'|'||verify_token_enc||'|'||token_migrated::text||'|'||commands::text||'|'||permissions::text||'|'||events::text||'|'||is_public::text||'|'||status::text FROM public.bot WHERE user_id=$U_PRINCIPAL")"
expect bot_eapp_prefix "$U_PRINCIPAL|eapp_e2e12_app|$U_PRINCIPAL|application|https://e2e12.example.invalid/webhook|<NULL>|<NULL>||||true|[]|[]|[\"message.sent\"]|false|1" "$R"
SEEDED=6
step "5a seed readback field-by-field OK (seeded=$SEEDED)"

# 5b 关键表存在性清单（解耦相关域）
for t in "user" "organization" "workspace" "enterprise_application" \
         "enterprise_application_credential" "enterprise_webhook_config" \
         "bot" "bot_delivery" "enterprise_integration_system" "customer_service_session"; do
    N="$(psql_db -d "$DB_NAME" -Atc "SELECT count(*) FROM information_schema.tables WHERE table_schema='public' AND table_name='$t'")"
    [ "$N" = "1" ] || die "table_missing $t"
done
step "5b key tables presence OK (10/10)"

# 5c 与运行栈库的 public 表计数差（应=0：同迁移链终态）
# 口径注记：pg_stat_statements（ops 观测扩展，imboy_v1 上事后安装，非迁移链/
# 十二件套配方成员）在 information_schema.tables 贡献 2 个 VIEW——两库同口径
# 排除 pg_stat_statements% 后断言迁移链 parity=0；原始计数照常输出披露。
TBL_FILTER_SQL="SELECT count(*) FROM information_schema.tables WHERE table_schema='public' AND table_name NOT LIKE 'pg_stat_statements%'"
C_NEW_RAW="$(psql_db -d "$DB_NAME" -Atc "SELECT count(*) FROM information_schema.tables WHERE table_schema='public'")"
C_SRC_RAW="$(psql_db -d "$SRC_DB" -Atc "SELECT count(*) FROM information_schema.tables WHERE table_schema='public'")"
C_NEW="$(psql_db -d "$DB_NAME" -Atc "$TBL_FILTER_SQL")"
C_SRC="$(psql_db -d "$SRC_DB" -Atc "$TBL_FILTER_SQL")"
[ "$C_NEW" = "$C_SRC" ] || die "table_count_diff e2e12_replay=$C_NEW imboy_v1=$C_SRC"
step "5c table count parity OK (migration-chain scope: e2e12_replay=$C_NEW imboy_v1=$C_SRC; raw: $C_NEW_RAW vs $C_SRC_RAW, imboy_v1 ops-only extra=pg_stat_statements views)"

# 5e 棘轮三口径复测（57/42/58，静态锚）
A_OUT="$(bash "$REPO_ROOT/test/e2e/anchor_scan.sh")" || die "anchor_scan_rc"
A3="$(echo "$A_OUT" | grep -cE '^PASS \[(F-8/E12-1|E12-1)\]')"
[ "$A3" = "3" ] || die "ratchet_oracles expected=3 got=$A3"
echo "$A_OUT" | grep -E 'PASS \[(F-8/E12-1|E12-1)\]'
step "5e anchor_scan ratchet 57/42/58 OK (3 oracles PASS)"

# ---- 6. 机读摘要 ---------------------------------------------------------------
echo "E2E12_REPLAY_OK applied=$N_APPLIED tables=$C_NEW seeded=$SEEDED"
