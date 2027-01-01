#!/usr/bin/env bash
set -Eeuo pipefail

if [ "${IMBOY_DEPLOY_INTERNAL:-}" != "1" ]; then
  echo "该脚本是内部实现；请使用: bash ./scripts/imboy-deploy.sh api" >&2
  exit 2
fi

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

# =============================================================================
# 脚本做的事 / What this script does
#
# 蓝绿部署 Imboy 后端；首次边界迁移会先停旧节点并进入维护窗口。
# Blue-green deployment; the first boundary migration stops the old node for maintenance.
#
# 执行流程 / Steps:
#   1. 检测当前运行色（蓝/绿）  Detect active color (blue/green)
#   2. 选择对立色为部署目标     Pick opposite color as deploy target
#   3. 服务器拉代码 + 编译 release（内嵌 ERTS）
#      Pull code + build self-contained release (ERTS embedded, no symlinks)
#   4. 解包到独立目录，生成 vm.args
#      Extract to isolated dir and write vm.args
#   5. 执行已批准的 expand 迁移 Apply approved expand migrations
#   6. 禁用启动迁移并启动新节点 Start node with startup migrations disabled
#   7. 切流并停止旧节点长连接   Switch traffic and drain old node
#   8. 显式执行完整数据库迁移   Explicitly run remaining DB migrations
#   9. 输出部署结果              Print deployment result
#
# 内部实现，仅由 scripts/imboy-deploy.sh 调用。
# Operator entry point: bash ./scripts/imboy-deploy.sh <api|all|migrate|rollback>
#
# 用法 / Usage:
#   IMBOY_DEPLOY_INTERNAL=1 bash scripts/lib/blue_green_deploy.sh [选项] <SERVER_HOST> <VSN> <NODE_NAME>
# 选项：-v/--verbose 透传远端输出；-l/--local 本地 git archive 源码；
#       --offline 离线维护时序；--rollback 回滚；--no-migrate 保留旧节点；--c2g-backfill C2G 回填。
# 不接受人工直接执行：缺少 IMBOY_DEPLOY_INTERNAL=1 时脚本直接拒绝。
#
# 内部环境变量 / Internal environment variables:
#   IMBOY_DEPLOY_INTERNAL     内部调用门禁，必须为 1（由统一入口设置）
#   IMBOY_DEPLOY_USER        SSH 用户       SSH user            (default: root)
#   IMBOY_DEPLOY_PORT        SSH 端口       SSH port            (default: 32)
#   IMBOY_DEPLOY_PROJECT_DIR 远端项目目录   Remote project dir  (default: /www/wwwroot/imboy-api)
#   IMBOY_DEPLOY_NGINX_CONF  Nginx 配置路径 Nginx conf path
#   IMBOY_DEPLOY_PRODADM_CONF Admin vhost path (optional when not installed)
#   IMBOY_DEPLOY_CS_NGINX_CONF CS vhost path (optional when not installed)
#   IMBOY_DEPLOY_BLUE_PORT   蓝端口         Blue port           (default: 9800)
#   IMBOY_DEPLOY_GREEN_PORT  绿端口         Green port          (default: 9801)
#   IMBOY_DEPLOY_LEGACY_PORT 旧单节点 upstream 端口（首次割接用，可空）
#   IMBOY_DEPLOY_LEGACY_RELEASE_DIR 旧单节点 release 目录（首次割接恢复点，可空）
#   IMBOY_DEPLOY_LEGACY_NAME_MIGRATION 1=已批准的历史节点名迁移（支持变长；仅 --offline；default: 0）
#   IMBOY_DEPLOY_NODE_HOST   节点 host      Node host           (default: 127.0.0.1)
#   IMBOY_DEPLOY_COOKIE      节点 cookie    Node cookie         (default: imboy_local_dev_only)
#   IMBOY_DEPLOY_BRANCH      部署分支       Deploy branch       (default: main)
#   IMBOY_DEPLOY_SOURCE_HEAD 本地已确认的 40 位 Git HEAD
#   IMBOY_LOCAL_SRC_DIR      -l 模式本地源码仓库根目录（default: 脚本所在仓库）
#   IMBOY_DEPLOY_OFFLINE_WORKTREE 生产发布禁止置 1（未提交工作树不得作为 release 来源）
#   IMBOY_DEPLOY_STOP_OLD    完整迁移必须为 true；--no-migrate 时强制为 false
#   IMBOY_DEPLOY_DB_CONTAINER PostgreSQL 容器名  PostgreSQL container
#   IMBOY_DEPLOY_DB_NAME      PostgreSQL 数据库名 Database name
#   IMBOY_DEPLOY_DB_USER      PostgreSQL 用户名  Database user
#   IMBOY_DEPLOY_EXPAND_MIGRATIONS 切流前执行的可加性迁移文件（空格分隔）
#   IMBOY_DEPLOY_START_AUTO_MIGRATE true=现有槽在线候选启动时执行批准的可加迁移；
#                                  现有槽默认 false，离线迁移与首次 bootstrap 不受此开关控制
#   IMBOY_DEPLOY_SALES_RELEASE 销售版门禁 true/false（default: true）
#   IMBOY_DEPLOY_E2EE_MODE     节点 E2EE 策略模式（默认 disabled）
#   IMBOY_DEPLOY_FEATURE_E2EE   E2EE 功能开关（默认 false）
#   IMBOY_DEPLOY_TEXTGUARD_MODE 外部 TextGuard 模式（默认 legacy，仅本地敏感词）
#   IMBOY_DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE 本地 32 字节 Ed25519 公钥
#   IMBOY_DEPLOY_PROD_ENV_FILE  环境层配置文件（default: /usr/local/imboy-prod.env；
#                               启动节点前 source，含 IMBOY_ATTACHMENT_REGISTRY 等）
#   IMBOY_DEPLOY_JOURNAL_DATA_DIR Journal（WAL）数据目录绝对路径（空=以服务器 sys.pro.config 为准）
#   IMBOY_DEPLOY_JOURNAL_MEMBER_NODE 预检只读探得的 Journal 落盘成员完整名（历史固定名只作诊断，非改名开关）
#   IMBOY_DEPLOY_HEALTH_TIMEOUT_SECS 新节点启动/健康探测预算秒数，范围 10..1800（default: 40）
#   IMBOY_DEPLOY_TSID_DC_ID 数据中心 ID（default: 1）
#   IMBOY_DEPLOY_TSID_DC_BITS DC 位宽，全集群一致（default: 3）
#   IMBOY_DEPLOY_TSID_BLUE_NODE_ID 蓝槽 TSID node_id（与绿槽必须不同）
#   IMBOY_DEPLOY_TSID_GREEN_NODE_ID 绿槽 TSID node_id
#   IMBOY_DEPLOY_LEGACY_STOP_ACK 首次 legacy 割接的停写确认（I-CONFIRM-OLD-WRITER-STOPPED）
#   IMBOY_DEPLOY_POST_STOP_HOOK  停旧后可选测量钩子：远端执行 "<hook> <journal_dir> <node> post_stop"
#   IMBOY_DEPLOY_PRE_REKEY_HOOK  重签前可选测量钩子（stage=pre_rekey）
#   IMBOY_DEPLOY_POST_REKEY_HOOK 重签后可选测量钩子（stage=post_rekey）
#   IMBOY_DEPLOY_POST_HEALTH_HOOK 候选健康后可选测量钩子（stage=post_health）
# =============================================================================

# ---------- 静默控制 / Verbosity control ----------
# 默认静默；-v/--verbose 透传远端命令输出
# Quiet by default; -v/--verbose passes SSH output through
SILENT=1
LOCAL_MODE=0
SKIP_MIGRATE=0
ROLLBACK=0
OFFLINE_UPGRADE=0
C2G_BACKFILL=0
while [[ $# -gt 0 ]]; do
  case "$1" in
    -v|--verbose)    SILENT=0; shift ;;
    -s|--silent)     SILENT=1; shift ;;
    -l|--local)      LOCAL_MODE=1; shift ;;
    -M|--no-migrate) SKIP_MIGRATE=1; shift ;;
    --rollback)      ROLLBACK=1; shift ;;
    --offline)       OFFLINE_UPGRADE=1; shift ;;
    --c2g-backfill)  C2G_BACKFILL=1; shift ;;
    --) shift; break ;;
    -*) echo "未知参数 / Unknown flag: $1" >&2; exit 1 ;;
    *)  break ;;
  esac
done

if [ $# -ne 3 ]; then
  grep '^# 用法' "$0" -A 3 | sed 's/^# //'
  exit 1
fi

# ---------- 参数 / Parameters ----------
SERVER_HOST="$1"
VSN="$2"
NODE_NAME="$3"

# 版本一致性门禁：VERSION 文件（app 级 vsn，PROJECT_VERSION=$(cat VERSION)）
# 必须与目标版本一致，否则远端构建重建 ebin/imboy.app 时会写回旧版，
# /healthz 自报版本失配导致 wait_for_health 永远失败。
if [ -f "$SCRIPT_DIR/../VERSION" ]; then
  FILE_VSN="$(head -n1 "$SCRIPT_DIR/../VERSION" | tr -d '[:space:]')"
  if [ -n "$FILE_VSN" ] && [ "$FILE_VSN" != "$VSN" ]; then
    echo "✗ VERSION 文件 ($FILE_VSN) 与目标版本 ($VSN) 不一致 / VERSION file and target VSN mismatch" >&2
    echo "  将 DEPLOY_VSN 改为 $FILE_VSN，或在同一 Git 提交中对齐 VERSION 与 relx.config；脚本不会改写配置。" >&2
    exit 1
  fi
fi

SERVER_USER="${IMBOY_DEPLOY_USER:-root}"
SERVER_PORT="${IMBOY_DEPLOY_PORT:-32}"
PROJECT_DIR="${IMBOY_DEPLOY_PROJECT_DIR:-/www/wwwroot/imboy-api}"
NGINX_CONF="${IMBOY_DEPLOY_NGINX_CONF:-/www/server/panel/vhost/nginx/pro.imboy.pub.conf}"
# 管理后台 vhost 直接 proxy_pass 到应用端口（不走 upstream），切流时必须跟切，
# 否则 admin API 打到已停止的旧槽位（alpha.72/alpha.73 两次实战踩坑）。
PRODADM_CONF="${IMBOY_DEPLOY_PRODADM_CONF:-/www/server/panel/vhost/nginx/prodadm.imboy.pub.conf}"
CS_NGINX_CONF="${IMBOY_DEPLOY_CS_NGINX_CONF:-}"
BLUE_PORT="${IMBOY_DEPLOY_BLUE_PORT:-9800}"
GREEN_PORT="${IMBOY_DEPLOY_GREEN_PORT:-9801}"
LEGACY_PORT="${IMBOY_DEPLOY_LEGACY_PORT:-}"
LEGACY_RELEASE_DIR="${IMBOY_DEPLOY_LEGACY_RELEASE_DIR:-}"
NODE_HOST="${IMBOY_DEPLOY_NODE_HOST:-127.0.0.1}"
COOKIE="${IMBOY_DEPLOY_COOKIE:-imboy_local_dev_only}"
# Explicit trusted loopback admin identity of the single dedicated Journal.
# This is an existing ctl authentication input, NOT a feature enable switch.
READER_ADMIN_NODE="${IMBOY_DEPLOY_JOURNAL_ADMIN_NODE:-}"
READER_ADMIN_COOKIE="${IMBOY_DEPLOY_JOURNAL_ADMIN_COOKIE:-$COOKIE}"
READER_OLD_MODE=""
READER_OLD_FP=""
READER_OLD_DIGEST=""
READER_NEW_FP=""
READER_NEW_DIGEST=""
READER_INITIAL=""

BRANCH="${IMBOY_DEPLOY_BRANCH:-main}"
SOURCE_HEAD="${IMBOY_DEPLOY_SOURCE_HEAD:-}"
LEGACY_NAME_MIGRATION="${IMBOY_DEPLOY_LEGACY_NAME_MIGRATION:-0}"
# 发布入口预检只读探得的 Journal 落盘成员完整名；不能为历史固定名授权接管。
JOURNAL_MEMBER_NODE_EXPECTED="${IMBOY_DEPLOY_JOURNAL_MEMBER_NODE:-}"
# --local 模式下远端迁移 staging 目录（空 = 非 -l 模式，迁移读 release 内 priv/migrations）
MIGRATE_STAGING=""
STOP_OLD="${IMBOY_DEPLOY_STOP_OLD:-true}"
DB_CONTAINER="${IMBOY_DEPLOY_DB_CONTAINER:-}"
DB_NAME="${IMBOY_DEPLOY_DB_NAME:-}"
DB_USER="${IMBOY_DEPLOY_DB_USER:-}"
EXPAND_MIGRATIONS="${IMBOY_DEPLOY_EXPAND_MIGRATIONS:-}"
PLUGIN_TRUSTED_PUBLIC_KEY_FILE="${IMBOY_DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE:-}"
# 环境层配置文件（2026-10-21 配置搬家）：插件公钥 / 附件 registry / garage
# 公开桶等 OS env 不随 release 的 sys.config 分发，由服务器统一入口
# start_imboy_prod 在拉起 release 前 source。蓝绿部署自行拼启动命令，
# 同样必须加载——strict 启动校验缺 registry 会以 attachment_registry_empty
# 拒启并进入 heart 崩溃循环，/healthz 永不就绪（2026-10-22 alpha.83 实发）。
PROD_ENV_FILE="${IMBOY_DEPLOY_PROD_ENV_FILE:-/usr/local/imboy-prod.env}"
# .env.deploy 的 DEPLOY_JOURNAL_DATA_DIR：候选 release 的 {imboy_journal, data_dir}
# （空 = 以服务器 sys.pro.config 真源为准）。
JOURNAL_DATA_DIR="${IMBOY_DEPLOY_JOURNAL_DATA_DIR:-}"
# A3 S5/B-07: 可配置且有上限的新节点健康等待（默认 40s，范围 10..1800s）。
HEALTH_TIMEOUT_SECS="${IMBOY_DEPLOY_HEALTH_TIMEOUT_SECS:-40}"
# A3 S5 测量钩子（可选；仅在显式设置环境变量时由远端执行）。
# 钩子参数固定为：<journal_dir> <new_node> <stage>。
TSID_DC_ID="${IMBOY_DEPLOY_TSID_DC_ID:-1}"
TSID_DC_BITS="${IMBOY_DEPLOY_TSID_DC_BITS:-3}"
TSID_BLUE_NODE_ID="${IMBOY_DEPLOY_TSID_BLUE_NODE_ID:-}"
TSID_GREEN_NODE_ID="${IMBOY_DEPLOY_TSID_GREEN_NODE_ID:-}"
LEGACY_STOP_ACK="${IMBOY_DEPLOY_LEGACY_STOP_ACK:-}"
BOUNDARY_CUTOVER_MARKER="$PROJECT_DIR/.deploy-c2g-boundary-v109-ready"
E2EE_ATTESTATION_SCHEMA_PREDICATE="to_regclass('public.e2ee_group_session_attestation') IS NOT NULL AND to_regclass('public.e2ee_group_session_member') IS NOT NULL AND (SELECT count(*) FROM information_schema.columns WHERE table_schema='public' AND table_name='e2ee_group_session_attestation' AND is_nullable='NO' AND (ordinal_position || ':' || column_name || ':' || udt_name) IN ('1:group_id:int8','2:session_id:varchar','3:sender_uid:int8','4:sender_did:varchar','5:room_key_msg_id:varchar','6:recipient_uids:_int8','7:start_seq:int8','8:end_seq:int8','9:created_at:timestamptz','10:updated_at:timestamptz')) = 10 AND (SELECT count(*) FROM information_schema.columns WHERE table_schema='public' AND table_name='e2ee_group_session_attestation' AND (column_name, character_maximum_length) IN (('session_id',256),('sender_did',128),('room_key_msg_id',40))) = 3 AND (SELECT count(*) FROM information_schema.columns WHERE table_schema='public' AND table_name='e2ee_group_session_member' AND is_nullable='NO' AND (ordinal_position || ':' || column_name || ':' || udt_name) IN ('1:group_id:int8','2:session_id:varchar','3:user_id:int8','4:generation_no:int4','5:generation_start_seq:int8')) = 5 AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='e2ee_group_session_member' AND column_name='session_id' AND character_maximum_length=256) AND (SELECT count(*) FROM pg_constraint WHERE conrelid=to_regclass('public.e2ee_group_session_attestation') AND convalidated AND ((conname='e2ee_group_session_attestation_pkey' AND contype='p' AND conkey=ARRAY[1,2]::smallint[]) OR (conname='e2ee_group_session_attestation_session_id_key' AND contype='u' AND conkey=ARRAY[2]::smallint[]) OR (conname='e2ee_group_session_attestation_room_key_msg_id_key' AND contype='u' AND conkey=ARRAY[5]::smallint[]) OR (conname='chk_e2ee_group_session_ids' AND contype='c' AND conkey=ARRAY[1,3,2,4,5]::smallint[] AND pg_get_constraintdef(oid,true)='CHECK (group_id > 0 AND sender_uid > 0 AND octet_length(session_id::text) >= 1 AND octet_length(session_id::text) <= 256 AND octet_length(sender_did::text) >= 1 AND octet_length(sender_did::text) <= 128 AND octet_length(room_key_msg_id::text) >= 1 AND octet_length(room_key_msg_id::text) <= 40)') OR (conname='chk_e2ee_group_session_range' AND contype='c' AND conkey=ARRAY[7,8]::smallint[] AND pg_get_constraintdef(oid,true)='CHECK (start_seq >= 1 AND end_seq >= start_seq)') OR (conname='chk_e2ee_group_session_recipients' AND contype='c' AND conkey=ARRAY[6]::smallint[] AND pg_get_constraintdef(oid,true)='CHECK (array_ndims(recipient_uids) = 1 AND cardinality(recipient_uids) >= 1 AND cardinality(recipient_uids) <= 5000 AND array_position(recipient_uids, NULL::bigint) IS NULL AND (0 < ALL (recipient_uids)))'))) = 6 AND (SELECT count(*) FROM pg_constraint WHERE conrelid=to_regclass('public.e2ee_group_session_member') AND convalidated AND ((conname='e2ee_group_session_member_pkey' AND contype='p' AND conkey=ARRAY[1,2,3]::smallint[]) OR (conname='fk_e2ee_group_session_member_session' AND contype='f' AND conkey=ARRAY[1,2]::smallint[] AND confrelid=to_regclass('public.e2ee_group_session_attestation') AND confkey=ARRAY[1,2]::smallint[] AND confupdtype='a' AND confdeltype='a' AND confmatchtype='s') OR (conname='chk_e2ee_group_session_member_values' AND contype='c' AND conkey=ARRAY[1,3,4,5]::smallint[] AND pg_get_constraintdef(oid,true)='CHECK (group_id > 0 AND user_id > 0 AND generation_no > 0 AND generation_start_seq >= 1)'))) = 3 AND EXISTS (SELECT 1 FROM pg_indexes WHERE schemaname='public' AND tablename='e2ee_group_session_member' AND indexname='idx_e2ee_group_session_member_grant' AND indexdef LIKE '%(group_id, user_id, generation_no, session_id)%')"
SALES_RELEASE="${IMBOY_DEPLOY_SALES_RELEASE:-true}"
E2EE_MODE="${IMBOY_DEPLOY_E2EE_MODE:-disabled}"
FEATURE_E2EE="${IMBOY_DEPLOY_FEATURE_E2EE:-false}"
TEXTGUARD_MODE="${IMBOY_DEPLOY_TEXTGUARD_MODE:-legacy}"
# --local 模式：从本地 rsync 源码到远端，跳过 git pull
# --local mode: rsync local source to remote, skip git pull
LOCAL_SRC_DIR="${IMBOY_LOCAL_SRC_DIR:-$(cd "$SCRIPT_DIR/.." && pwd)}"
OLD_NODE_STOPPED=0
OLD_TSID_DC_ID=""
OLD_TSID_NODE_ID=""
OLD_TSID_DC_BITS=""
OLD_DIR=""
TRAFFIC_SWITCHED=0
FAIL_RECOVERY_ATTEMPTED=0
UPGRADE_PENDING=0
UPGRADE_FROM_PORT=""
UPGRADE_STOPPED_ACTIVE=0
LOCAL_SNAPSHOT=""
CANDIDATE_STARTED=0
CANDIDATE_TIMEOUT_MODE=""
CANDIDATE_BOUND_DIR=""
CANDIDATE_BOUND_PORT=""
CANDIDATE_BOUND_SHA=""
CANDIDATE_LAUNCH_ID=""
BOUNDARY_BOOTSTRAP=0
BOUNDARY_CUTOVER_PENDING=0
BOUNDARY_SCHEMA_REQUIRED=0

RELEASE_DIR="/usr/local/imboy-${VSN}-${NODE_NAME}"
BUILD_OUTPUT_DIR=""
PLUGIN_TRUSTED_PUBLIC_KEY_REMOTE="$RELEASE_DIR/etc/plugin_trusted_ed25519.pub"

# 校验参数格式，防止注入 vm.args 或 rm -rf 路径
# Validate inputs to prevent vm.args injection and path anomalies
[[ "$SERVER_HOST" =~ ^[a-zA-Z0-9._-]+$  ]] || { echo "无效 SERVER_HOST / invalid SERVER_HOST: $SERVER_HOST" >&2; exit 1; }
[[ "$SERVER_USER" =~ ^[a-zA-Z_][a-zA-Z0-9_-]*$ ]] || { echo "无效 SERVER_USER / invalid SERVER_USER" >&2; exit 1; }
[[ "$SERVER_PORT" =~ ^[0-9]+$ ]] && [ "$SERVER_PORT" -ge 1 ] && [ "$SERVER_PORT" -le 65535 ] \
  || { echo "无效 SERVER_PORT / invalid SERVER_PORT" >&2; exit 1; }
[[ "$BRANCH"      =~ ^[a-zA-Z0-9._/-]+$ ]] || { echo "无效 BRANCH / invalid BRANCH: $BRANCH" >&2; exit 1; }
[[ "$BRANCH" != -* && "$BRANCH" != *..* ]] || { echo "危险 BRANCH / unsafe BRANCH: $BRANCH" >&2; exit 1; }
[[ "$VSN"       =~ ^[a-zA-Z0-9._-]+$ ]] || { echo "无效 VSN / invalid VSN: $VSN" >&2; exit 1; }
[[ "$NODE_NAME" =~ ^[a-zA-Z0-9_-]+$  ]] || { echo "NODE_NAME 含非法字符 / invalid NODE_NAME: $NODE_NAME" >&2; exit 1; }
[[ "$NODE_HOST" =~ ^[a-zA-Z0-9._-]+$ ]] || { echo "NODE_HOST 含非法字符 / invalid NODE_HOST" >&2; exit 1; }
[[ "$COOKIE"    =~ ^[a-zA-Z0-9_-]+$  ]] || { echo "COOKIE 含非法字符 / invalid COOKIE: $COOKIE" >&2; exit 1; }
if [ -n "$READER_ADMIN_NODE" ]; then
  [[ "$READER_ADMIN_NODE" =~ ^[a-zA-Z0-9_-]+@127\.0\.0\.1$ ]] \
    && [[ "$READER_ADMIN_COOKIE" =~ ^[a-zA-Z0-9_-]+$ ]] \
    || { echo "Invalid dedicated Journal ctl identity" >&2; exit 1; }
fi
[[ "$BLUE_PORT" =~ ^[0-9]+$ ]] && [ "$BLUE_PORT" -ge 1024 ] && [ "$BLUE_PORT" -le 65535 ] \
  || { echo "无效 BLUE_PORT / invalid BLUE_PORT" >&2; exit 1; }
[[ "$GREEN_PORT" =~ ^[0-9]+$ ]] && [ "$GREEN_PORT" -ge 1024 ] && [ "$GREEN_PORT" -le 65535 ] \
  || { echo "无效 GREEN_PORT / invalid GREEN_PORT" >&2; exit 1; }
[[ "$BLUE_PORT" != "$GREEN_PORT" ]] || { echo "蓝绿端口不得相同 / blue and green ports must differ" >&2; exit 1; }
if [ -n "$LEGACY_PORT" ]; then
  [[ "$LEGACY_PORT" =~ ^[0-9]+$ ]] && [ "$LEGACY_PORT" -ge 1024 ] && [ "$LEGACY_PORT" -le 65535 ] \
    || { echo "无效 LEGACY_PORT / invalid legacy port" >&2; exit 1; }
  [[ "$LEGACY_PORT" != "$BLUE_PORT" && "$LEGACY_PORT" != "$GREEN_PORT" ]] \
    || { echo "LEGACY_PORT 不得与蓝绿端口相同" >&2; exit 1; }
fi
if [ -n "$LEGACY_RELEASE_DIR" ]; then
  [[ "$LEGACY_RELEASE_DIR" =~ ^/usr/local/imboy-[a-zA-Z0-9._-]+-[a-zA-Z0-9_-]+$ ]] \
    || { echo "LEGACY_RELEASE_DIR 不符合安全 release 路径模板" >&2; exit 1; }
  [ -n "$LEGACY_PORT" ] \
    || { echo "LEGACY_RELEASE_DIR 要求同时配置 LEGACY_PORT" >&2; exit 1; }
fi
# V10 has no state directory/bootstrap fence. Both live colors need explicit,
# distinct node IDs under the same, explicitly injected DC layout.
if [ "$ROLLBACK" -eq 0 ]; then
  [[ "$TSID_DC_BITS" =~ ^(0|[1-9][0-9]?)$ ]] && [ "$TSID_DC_BITS" -le 10 ] \
    || { echo "TSID dc_bits 必须位于 0..10" >&2; exit 1; }
  [[ "$TSID_DC_ID" =~ ^(0|[1-9][0-9]{0,3})$ ]] && [ "$TSID_DC_ID" -lt "$((1 << TSID_DC_BITS))" ] \
    || { echo "TSID dc_id 超出 dc_bits 布局" >&2; exit 1; }
  TSID_MAX_NODE_ID=$(( (1 << (10 - TSID_DC_BITS)) - 1 ))
  [[ "$TSID_BLUE_NODE_ID" =~ ^(0|[1-9][0-9]{0,3})$ && "$TSID_GREEN_NODE_ID" =~ ^(0|[1-9][0-9]{0,3})$ ]] \
    && [ "$TSID_BLUE_NODE_ID" -le "$TSID_MAX_NODE_ID" ] \
    && [ "$TSID_GREEN_NODE_ID" -le "$TSID_MAX_NODE_ID" ] \
    && [ "$TSID_BLUE_NODE_ID" -ne "$TSID_GREEN_NODE_ID" ] \
    || { echo "蓝绿 TSID node_id 必须明确、不同且位于 0..$TSID_MAX_NODE_ID" >&2; exit 1; }
fi
if [ -n "$LEGACY_STOP_ACK" ] && [ "$LEGACY_STOP_ACK" != "I-CONFIRM-OLD-WRITER-STOPPED" ]; then
  echo "无效 legacy 停写确认 / invalid legacy stop acknowledgement" >&2
  exit 1
fi
[[ "$PROJECT_DIR" =~ ^/[a-zA-Z0-9._/-]+$ && "$PROJECT_DIR" != *..* ]] \
  || { echo "PROJECT_DIR 必须是无 .. 的安全绝对路径 / unsafe PROJECT_DIR" >&2; exit 1; }
[[ "$NGINX_CONF" =~ ^/[a-zA-Z0-9._/-]+$ && "$NGINX_CONF" != *..* ]] \
  || { echo "NGINX_CONF 必须是无 .. 的安全绝对路径 / unsafe NGINX_CONF" >&2; exit 1; }
[[ "$PRODADM_CONF" =~ ^/[a-zA-Z0-9._/-]+$ && "$PRODADM_CONF" != "/" && "$PRODADM_CONF" != *..* ]] \
  || { echo "PRODADM_CONF 必须是无 .. 的安全绝对路径 / unsafe PRODADM_CONF" >&2; exit 1; }
if [ -n "$CS_NGINX_CONF" ]; then
  [[ "$CS_NGINX_CONF" =~ ^/[a-zA-Z0-9._/-]+$ && "$CS_NGINX_CONF" != "/" && "$CS_NGINX_CONF" != *..* ]] \
    || { echo "CS_NGINX_CONF 必须是无 .. 的安全绝对路径 / unsafe CS_NGINX_CONF" >&2; exit 1; }
fi
[[ "$LOCAL_SRC_DIR" == /* && -d "$LOCAL_SRC_DIR" ]] \
  || { echo "LOCAL_SRC_DIR 必须是存在的绝对目录 / invalid LOCAL_SRC_DIR" >&2; exit 1; }
case "$SALES_RELEASE" in true|false) ;; *) echo "IMBOY_DEPLOY_SALES_RELEASE 只能为 true/false" >&2; exit 1 ;; esac
case "$E2EE_MODE" in disabled|optional|required|compliance) ;; *) echo "IMBOY_DEPLOY_E2EE_MODE 非法" >&2; exit 1 ;; esac
case "$FEATURE_E2EE" in true|false) ;; *) echo "IMBOY_DEPLOY_FEATURE_E2EE 非法" >&2; exit 1 ;; esac
case "$TEXTGUARD_MODE" in legacy|shadow|rust) ;; *) echo "IMBOY_DEPLOY_TEXTGUARD_MODE 非法" >&2; exit 1 ;; esac
matches_release_node() {
  [[ "$2" =~ ^prod_([0-9a-f]{9,40})@127\.0\.0\.1$ && "$1" == "${BASH_REMATCH[1]}"* ]]
}

if [ "$ROLLBACK" -eq 0 ]; then
  [[ "$SOURCE_HEAD" =~ ^[0-9a-f]{40}$ ]] \
    || { echo "IMBOY_DEPLOY_SOURCE_HEAD 必须是 40 位 Git SHA" >&2; exit 1; }
  matches_release_node "$SOURCE_HEAD" "$NODE_NAME@$NODE_HOST" \
    || { echo "节点身份必须由原始发布提交派生：prod_<SHA 前 9–40 位>@127.0.0.1" >&2; exit 1; }
  [[ "${IMBOY_DEPLOY_OFFLINE_WORKTREE:-0}" == 0 ]] \
    || { echo "禁止未提交的 release 工作区来源" >&2; exit 1; }
  case "$LEGACY_NAME_MIGRATION" in 0|1) ;; *) echo "无效历史节点迁移状态" >&2; exit 1 ;; esac
  if [ -n "$JOURNAL_MEMBER_NODE_EXPECTED" ] \
     && [[ ! "$JOURNAL_MEMBER_NODE_EXPECTED" =~ ^[a-zA-Z0-9_-]+@127\.0\.0\.1$ ]]; then
    echo "IMBOY_DEPLOY_JOURNAL_MEMBER_NODE 节点名非法" >&2; exit 1
  fi
  if [ "$LOCAL_MODE" -eq 1 ]; then
    [ "$(git -C "$LOCAL_SRC_DIR" rev-parse --verify 'HEAD^{commit}')" = "$SOURCE_HEAD" ] \
      || { echo "发布源码检出的完整提交不匹配，拒绝建立 SSH" >&2; exit 1; }
  fi
fi
# product_profile=enterprise 时插件签名在 boot 强制（imboy_plugin_signature:signature_required/0），
# 缺可信公钥 = 启动即崩（invalid_plugin_signature_config）+ heart 复活循环。
# 公钥非机密，只要配置了本地公钥就随 release 安装，与销售版开关解耦。
if [ "$ROLLBACK" -eq 0 ] && [ -n "$PLUGIN_TRUSTED_PUBLIC_KEY_FILE" ]; then
  [[ "$PLUGIN_TRUSTED_PUBLIC_KEY_FILE" == /* && -f "$PLUGIN_TRUSTED_PUBLIC_KEY_FILE" \
     && -r "$PLUGIN_TRUSTED_PUBLIC_KEY_FILE" ]] \
    || { echo "缺少可读的本地 Ed25519 插件签名公钥（需绝对路径）: $PLUGIN_TRUSTED_PUBLIC_KEY_FILE" >&2; exit 1; }
  [[ "$(wc -c <"$PLUGIN_TRUSTED_PUBLIC_KEY_FILE" | tr -d '[:space:]')" == 32 ]] \
    || { echo "插件签名可信公钥必须是 32 字节 raw public key" >&2; exit 1; }
fi
[[ "$RELEASE_DIR" == /usr/local/imboy-?* ]] || { echo "RELEASE_DIR 路径异常 / anomalous RELEASE_DIR: $RELEASE_DIR" >&2; exit 1; }
if [[ -n "$DB_CONTAINER" && ! "$DB_CONTAINER" =~ ^[a-zA-Z0-9_.-]+$ ]]; then
  echo "IMBOY_DEPLOY_DB_CONTAINER 含非法字符 / invalid DB container" >&2
  exit 1
fi
if [[ -n "$DB_NAME" && ! "$DB_NAME" =~ ^[a-zA-Z0-9_.-]+$ ]]; then
  echo "IMBOY_DEPLOY_DB_NAME 含非法字符 / invalid DB name" >&2
  exit 1
fi
if [[ -n "$DB_USER" && ! "$DB_USER" =~ ^[a-zA-Z0-9_.-]+$ ]]; then
  echo "IMBOY_DEPLOY_DB_USER 含非法字符 / invalid DB user" >&2
  exit 1
fi
[[ "$PROD_ENV_FILE" =~ ^/[a-zA-Z0-9._/-]+$ && "$PROD_ENV_FILE" != *..* ]] \
  || { echo "PROD_ENV_FILE 必须是无 .. 的安全绝对路径 / unsafe PROD_ENV_FILE: $PROD_ENV_FILE" >&2; exit 1; }
# 该路径会原样拼进远端 shell 与 sys.config：只放行不改变 shell 语义的字符。
if [[ -n "$JOURNAL_DATA_DIR" && ( ! "$JOURNAL_DATA_DIR" =~ ^/[A-Za-z0-9._/@+-]+$ || "$JOURNAL_DATA_DIR" == *..* ) ]]; then
  echo "IMBOY_DEPLOY_JOURNAL_DATA_DIR 必须是无 .. 的安全绝对路径 / unsafe journal data dir" >&2
  exit 1
fi
if [[ ! "$HEALTH_TIMEOUT_SECS" =~ ^[0-9]+$ ]] || [ "$HEALTH_TIMEOUT_SECS" -lt 10 ] || [ "$HEALTH_TIMEOUT_SECS" -gt 1800 ]; then
  echo "IMBOY_DEPLOY_HEALTH_TIMEOUT_SECS 必须是 10..1800 的整数（秒）/ must be 10..1800 seconds" >&2
  exit 1
fi
# 远端 POSIX sh 片段，拼在每个 ./bin/imboy daemon 之前：存在则 source 并
# export（与 start_imboy_prod 同语义）。部署期显式变量（端口/E2EE/TSID/公钥）
# 必须写在本片段之后，以命令前缀赋值压过文件内同名项。
PROD_ENV_LOAD="if [ -f '$PROD_ENV_FILE' ]; then set -a; . '$PROD_ENV_FILE'; set +a; fi"

# 规范化 STOP_OLD：接受 true/1/yes（大小写不敏感）
# Normalize STOP_OLD: accept true/1/yes case-insensitively
case "$(echo "$STOP_OLD" | tr '[:upper:]' '[:lower:]')" in true|1|yes) STOP_OLD=true ;; *) STOP_OLD=false ;; esac

# ---------- 日志函数 / Log helpers ----------
log()  { echo -e "\033[36m[$(date '+%H:%M:%S')] $*\033[0m"; }
ok()   { echo -e "\033[32m✓ $*\033[0m"; }
fail() {
  local message="$*"
  trap - ERR
  if declare -F cleanup_new_node_before_cutover >/dev/null 2>&1; then
    cleanup_new_node_before_cutover || { echo "候选归属或停止未确认，拒绝自动拉起旧节点" >&2; exit 1; }
  fi
  if declare -F recover_old_node_before_cutover >/dev/null 2>&1; then
    recover_old_node_before_cutover || true
  fi
  echo -e "\033[31m✗ $message\033[0m" >&2
  exit 1
}

if [ "$SKIP_MIGRATE" -eq 1 ] && [ "$STOP_OLD" = "true" ]; then
  STOP_OLD=false
  log "--no-migrate 强制保留旧节点；本次仅允许发布 schema 兼容代码 / keeping old node"
elif [ "$SKIP_MIGRATE" -eq 0 ] && [ "$STOP_OLD" != "true" ]; then
  fail "完整迁移前必须停止旧节点及其长连接；如需保留旧节点，请使用 --no-migrate"
fi
if [ "$OFFLINE_UPGRADE" -eq 1 ]; then
  [ "$SKIP_MIGRATE" -eq 0 ] && [ "$ROLLBACK" -eq 0 ] \
    || fail "维护升级不能跳过迁移或同时回滚"
  [ -n "$DB_CONTAINER" ] && [ -n "$DB_NAME" ] && [ -n "$DB_USER" ] \
    || fail "维护升级必须配置 PostgreSQL 容器、库名和用户"
fi

trap 'fail "脚本意外终止，使用 -v 查看详情 / Aborted — rerun with -v for details"' ERR

# =============================================================================
# SSH ControlMaster：建立一条持久主连接，后续命令复用，避免重复握手
# SSH ControlMaster: one persistent TCP connection reused by all ssh_exec calls
# =============================================================================
SSH_CTRL="/tmp/imboy-deploy-$$"
SSH_OPTS=(-p "$SERVER_PORT" -o ControlPath="$SSH_CTRL" -o StrictHostKeyChecking=accept-new
  -o ConnectTimeout=10 -o ServerAliveInterval=5 -o ServerAliveCountMax=2)
DEPLOY_LOCK_PID=""
DEPLOY_LOCK_DIR=""
PHASE_NAME="连接与预检"
PHASE_STARTED=$SECONDS
DEPLOY_STARTED=$SECONDS

phase() {
  log "阶段耗时: $PHASE_NAME=$((SECONDS - PHASE_STARTED))s"
  PHASE_NAME="$1"
  PHASE_STARTED=$SECONDS
}

_cleanup() {
  local status=$?
  trap - ERR
  log "阶段耗时: $PHASE_NAME=$((SECONDS - PHASE_STARTED))s | 总耗时=$((SECONDS - DEPLOY_STARTED))s | exit=$status"
  [[ -z "$LOCAL_SNAPSHOT" ]] || rm -rf -- "$LOCAL_SNAPSHOT"
  if [[ -n "$DEPLOY_LOCK_PID" ]]; then
    exec 9>&-
    kill "$DEPLOY_LOCK_PID" 2>/dev/null || true
    wait "$DEPLOY_LOCK_PID" 2>/dev/null || true
  fi
  [[ -z "$DEPLOY_LOCK_DIR" ]] || rm -rf -- "$DEPLOY_LOCK_DIR"
  ssh "${SSH_OPTS[@]}" -O exit "$SERVER_USER@$SERVER_HOST" 2>/dev/null || true
  rm -f "$SSH_CTRL"
  return 0
}
trap '_cleanup' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

log "连接服务器 $SERVER_USER@$SERVER_HOST:$SERVER_PORT / Connecting to server..."
ssh -fNM -o ControlMaster=yes "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST"
ok "SSH 连接就绪 / SSH connection ready"

# 执行远端命令；静默模式丢弃输出，详细模式透传
# Run remote command; discard output in silent, pass through in verbose
check_deploy_lock() {
  [[ -z "$DEPLOY_LOCK_PID" ]] || kill -0 "$DEPLOY_LOCK_PID" 2>/dev/null || {
    echo "部署锁 SSH 通道已断开，拒绝继续远端操作" >&2
    return 1
  }
}

ssh_exec() {
  check_deploy_lock || return 1
  if [ "$SILENT" -eq 1 ]; then
    ssh -n "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" "$1" >/dev/null 2>&1
  else
    ssh -n "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" "$1"
  fi
}

# 捕获远端 stdout（不走 ssh_exec，避免静默模式将输出丢入 /dev/null）
# Capture remote stdout — bypass ssh_exec to avoid silent-mode discard
ssh_capture() {
  check_deploy_lock || return 1
  ssh -n "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" "$1" | tr -d '\r'
}

ssh_upload() {
  local source_file=$1 target_file=$2
  check_deploy_lock || return 1
  ssh "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" \
    "umask 022; cat > '$target_file'" <"$source_file"
}

acquire_deploy_lock() {
  DEPLOY_LOCK_DIR="$(mktemp -d "${TMPDIR:-/tmp}/imboy-deploy-lock.XXXXXX")"
  mkfifo "$DEPLOY_LOCK_DIR/input" "$DEPLOY_LOCK_DIR/ready"
  # 独立 SSH channel 持有 flock；关闭 stdin 或断连即由内核释放，不删锁文件。
  # shellcheck disable=SC2029 # PROJECT_DIR 已经过 allowlist 校验，须在本地展开。
  ssh "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" "
    : imboy-deploy-lock
    set -e
    cd '$PROJECT_DIR'
    command -v flock >/dev/null
    exec 9>.imboy-deploy.lock
    flock -n 9 || { echo '已有部署占用项目锁，请稍后重试' >&2; exit 75; }
    printf 'LOCKED\\n'
    cat >/dev/null
  " <"$DEPLOY_LOCK_DIR/input" >"$DEPLOY_LOCK_DIR/ready" 2>"$DEPLOY_LOCK_DIR/error" &
  DEPLOY_LOCK_PID=$!
  exec 9>"$DEPLOY_LOCK_DIR/input"
  local ready=""
  if ! IFS= read -r -t 15 ready <"$DEPLOY_LOCK_DIR/ready" || [[ "$ready" != LOCKED ]]; then
    cat "$DEPLOY_LOCK_DIR/error" >&2
    fail "获取部署互斥锁失败，未修改远端部署状态"
  fi
  ok "部署互斥锁已取得（持有至部署结束）"
}

safe_release_dir() {
  local dir=$1
  [[ "$dir" =~ ^/usr/local/imboy-[a-zA-Z0-9._-]+-[a-zA-Z0-9_-]+$ \
     || "$dir" = "$PROJECT_DIR/_rel/imboy" ]]
}

# Only non-sensitive node configuration is retained; never persist cursors/fences.
# The marker is trusted only when all three concrete config entries agree.
validate_tsid_identity() {
  local dc=$1 node_id=$2 bits=$3
  [[ "$dc" =~ ^(0|[1-9][0-9]{0,3})$ && "$node_id" =~ ^(0|[1-9][0-9]{0,3})$ \
     && "$bits" =~ ^(0|[1-9][0-9]?)$ ]] \
    && [ "$bits" -le 10 ] && [ "$dc" -lt "$((1 << bits))" ] \
    && [ "$node_id" -lt "$((1 << (10 - bits)))" ]
}

remember_tsid_identity() {
  local raw=$1
  raw=${raw//[[:space:]]/}
  [[ "$raw" =~ ^\{([0-9]+),([0-9]+),([0-9]+)\}$ ]] || return 1
  validate_tsid_identity "${BASH_REMATCH[1]}" "${BASH_REMATCH[2]}" "${BASH_REMATCH[3]}" || return 1
  # validate_tsid_identity uses its own regex and changes BASH_REMATCH.
  raw=${raw#\{}; raw=${raw%\}}
  IFS=, read -r OLD_TSID_DC_ID OLD_TSID_NODE_ID OLD_TSID_DC_BITS <<<"$raw"
}

capture_running_tsid_identity() {
  local dir=$1 raw
  safe_release_dir "$dir" || return 1
  raw=$(ssh_capture ": imboy-tsid-runtime-identity
    '$dir/bin/imboy' eval 'H=persistent_term:get(elib_tsid_runtime), N=maps:get(combined_node,H), B=maps:get(dc_bits,H), {N bsr (10-B), N band ((1 bsl (10-B))-1), B}.'") || return 1
  remember_tsid_identity "$raw"
}

read_stopped_tsid_identity() {
  local dir=$1 raw
  safe_release_dir "$dir" || return 1
  raw=$(ssh_capture "
    : imboy-tsid-stored-identity
    set -eu
    SYS=\$(find '$dir/releases' -maxdepth 2 -name sys.config | sort -V | tail -1)
    [ -f \"\$SYS\" ]
    ID=\$(sed -n 's/^%% IMBOY_TSID_DEPLOY_IDENTITY \([0-9][0-9]* [0-9][0-9]* [0-9][0-9]*\)$/\1/p' \"\$SYS\")
    set -- \$ID
    [ \"\$#\" -eq 3 ]
    for pair in tsid_dc_id:\$1 tsid_node_id:\$2 tsid_dc_bits:\$3; do
      key=\${pair%:*}; value=\${pair#*:}
      [ \"\$(grep -cE \"^[[:space:]]*\\{\$key,\" \"\$SYS\")\" -eq 1 ]
      [ \"\$(grep -cE \"^[[:space:]]*\\{\$key,[[:space:]]*\$value\\},?[[:space:]]*$\" \"\$SYS\")\" -eq 1 ]
    done
    printf '{%s,%s,%s}\\n' \"\$1\" \"\$2\" \"\$3\"
  ") || return 1
  remember_tsid_identity "$raw"
}

persist_tsid_identity() {
  local dir=$1 dc=$2 node_id=$3 bits=$4
  safe_release_dir "$dir" && validate_tsid_identity "$dc" "$node_id" "$bits" || return 1
  ssh_exec "
    : imboy-tsid-persist-identity
    # identity:$dc $node_id $bits
    set -eu
    SYS=\$(find '$dir/releases' -maxdepth 2 -name sys.config | sort -V | tail -1)
    [ -f \"\$SYS\" ]
    TARGET=\$SYS
    TMP=\$(mktemp \"\$SYS.tsid.XXXXXX\")
    trap 'rm -f \"\$TMP\"' EXIT
    cp -p \"\$SYS\" \"\$TMP\"
    SYS=\$TMP
    for pair in tsid_dc_id:$dc tsid_node_id:$node_id tsid_dc_bits:$bits; do
      key=\${pair%:*}; value=\${pair#*:}
      if grep -qE \"^[[:space:]]*\\{\$key,\" \"\$SYS\"; then
        sed -i -E \"s/^([[:space:]]*\\{\$key,[[:space:]]*)[0-9]+(\\}.*)$/\\1\$value\\2/\" \"\$SYS\"
      else
        sed -i \"/{imboy,[[:space:]]*\\[/a\\        {\$key, \$value},\" \"\$SYS\"
      fi
      [ \"\$(grep -cE \"^[[:space:]]*\\{\$key,\" \"\$SYS\")\" -eq 1 ]
      [ \"\$(grep -cE \"^[[:space:]]*\\{\$key,[[:space:]]*\$value\\},?[[:space:]]*$\" \"\$SYS\")\" -eq 1 ]
    done
    sed -i '/^%% IMBOY_TSID_DEPLOY_IDENTITY /d' \"\$SYS\"
    printf '\\n%%%% IMBOY_TSID_DEPLOY_IDENTITY $dc $node_id $bits\\n' >>\"\$SYS\"
    mv -f \"\$TMP\" \"\$TARGET\"
    trap - EXIT
  "
}

find_running_release_for_port() {
  local port=$1 dir
  # B-38: a port and a node name alone do not establish ownership. Match the
  # unique listener's BEAM root and the PID returned by that release's RPC.
  dir="$(ssh_capture "
    PID=\$(lsof -ti:$port -sTCP:LISTEN) || exit 3
    case \"\$PID\" in ''|*[!0-9]*) exit 4 ;; esac
    [ \"\$(cat /proc/\$PID/comm)\" = beam.smp ] || exit 5
    ROOT=\$(tr '\\0' '\\n' < \"/proc/\$PID/cmdline\" | awk 'p { print; exit } /^-root\$/ { p=1 }')
    [ \"\$ROOT\" = '$PROJECT_DIR/_rel/imboy' ] \
      || printf '%s\\n' \"\$ROOT\" | grep -Eq '^/usr/local/imboy-[a-zA-Z0-9._-]+-[a-zA-Z0-9_-]+$' || exit 6
    [ \"\$(readlink -f -- \"\$ROOT\")\" = \"\$ROOT\" ] || exit 7
    RPC_PID=\$(timeout 10s \"\$ROOT/bin/imboy\" pid) || exit 8
    [ \"\$RPC_PID\" = \"\$PID\" ] || exit 8
    printf '%s\\n' \"\$ROOT\"
  ")" || return 1
  safe_release_dir "$dir" || return 1
  printf '%s\n' "$dir"
}

stop_release_processes() {
  local dir=$1
  safe_release_dir "$dir" || return 2
  # Match kernel comm rather than pgrep -x: BusyBox may compare argv[0]
  # (an absolute executable path) and incorrectly report a live VM as absent.
  ssh_exec "
    : imboy-release-stop
    [ -r /proc/self/comm ] || exit 2
    for round in TERM KILL CHECK; do
      for kind in heart beam.smp; do
        for comm in /proc/[0-9]*/comm; do
          IFS= read -r name < \"\$comm\" 2>/dev/null || continue
          [ \"\$name\" = \"\$kind\" ] || continue
          proc=\${comm%/*}
          pid=\${proc##*/}
          if [ \"\$name\" = heart ]; then
            [ -r \"\$proc/environ\" ] || exit 2
            tr '\\0' '\\n' < \"\$proc/environ\" \
              | awk -v cmd='HEART_COMMAND=\"$dir/bin/imboy\"' 'index(\$0,cmd)==1 {ok=1} END {exit !ok}' || continue
          else
            [ -r \"\$proc/cmdline\" ] || exit 2
            root=\$(tr '\\0' '\\n' < \"\$proc/cmdline\" | awk 'p { print; exit } /^-root\$/ { p=1 }')
            [ \"\$root\" = '$dir' ] || continue
          fi
          [ \"\$round\" != CHECK ] || exit 1
          kill -\"\$round\" \"\$pid\" 2>/dev/null || true
        done
      done
      case \$round in TERM) sleep 2 ;; KILL) sleep 1 ;; esac
    done
    exit 0
  "
}

cleanup_new_node_before_cutover() {
  [ "$CANDIDATE_STARTED" -eq 1 ] || return 0
  [ "$TRAFFIC_SWITCHED" -eq 0 ] || return 0
  [ "$CANDIDATE_BOUND_DIR" = "$RELEASE_DIR" ] \
    && [[ "$CANDIDATE_BOUND_SHA" =~ ^[0-9a-f]{64}$ ]] \
    && [ "$(candidate_release_binding "$CANDIDATE_BOUND_DIR" "$CANDIDATE_LAUNCH_ID")" = "$CANDIDATE_BOUND_SHA" ] || return 1
  CANDIDATE_STARTED=0
  log "回收切流前失败的新节点: $CANDIDATE_BOUND_DIR"
  stop_release_processes "$CANDIDATE_BOUND_DIR" || return 1
  ssh_exec "listeners=\$(ss -tlnH 'sport = :$CANDIDATE_BOUND_PORT') && test -z \"\$listeners\""
}

cleanup_inactive_target() {
  # B-38: never sweep other deployments by global path or port. Only this
  # candidate's exact root may be reclaimed, never the active or fallback slot.
  local dir
  dir="$(ssh_capture "
    : imboy-enumerate-candidate
    if [ -d '$RELEASE_DIR' ]; then
      [ ! -L '$RELEASE_DIR' ] || exit 2
      printf '%s\\n' '$RELEASE_DIR'
    fi
  ")" || fail "无法枚举 release 残留，拒绝继续发布"
  if [ -n "$dir" ] && [ "$dir" != "${ACTIVE_DIR:-}" ]; then
    [ "$dir" = "$RELEASE_DIR" ] && stop_release_processes "$dir" \
      || fail "无法确认候选残留归属，拒绝清理: $dir"
  fi
  ssh_exec "listeners=\$(ss -tlnH \"sport = :$APP_PORT\") && test -z \"\$listeners\"" \
    || fail "目标端口 $APP_PORT 仍被未知进程占用，拒绝误杀"
}

# 轮询端口，最多等 40s（每 2s 一次，共 20 次）
# Poll until port is bound, timeout 40 s (2 s × 20 attempts)
# 单次 SSH 调用在远端执行整个等待循环，避免 20 次往返
# Single SSH call runs the entire wait loop remotely, avoiding 20 round trips
# C-51：只探端口是**不够**的。
#   目标色端口上残留着上一次部署的进程时，`ss` 立刻就能看到端口被监听，
#   于是部署判定"就绪"→ 切流 → 流量被打到**旧二进制**上，而部署日志全绿。
#   本次改为探 /healthz 并核对它自报的版本号：
#     - HTTP 200  ⇒ 进程真的能服务（且 PG 可达，见 C-49 的 503 语义）
#     - version 匹配 ⇒ 端口后面站着的确实是这次要发的那个版本
# 缺任何一条都判失败，宁可部署中止也不要把流量切到错误的进程上。
# A3 S5 测量钩子入口：仅当对应环境变量非空时在远端执行；固定参数
# <journal_dir> <new_node> <stage>。默认不设置即完全无行为变化。
run_deploy_hook() {
  local env_name=$1 stage=$2 hook jdir
  hook="${!env_name:-}"
  [ -n "$hook" ] || return 0
  jdir="$(printf '%s\n' "${BOOT_GUARD_OUT:-}" | sed -n 's/^journal_data_dir=//p' | head -n 1)"
  [ -n "$jdir" ] || fail "测量 hook $env_name 缺少 journal_data_dir，拒绝继续"
  log "执行测量 hook ($stage): $env_name"
  ssh_exec "$hook '$jdir' '${NODE_NAME}@${NODE_HOST}' '$stage'" \
    || fail "测量 hook 失败 ($stage): $env_name"
}

wait_for_health() {
  local port=$1 expect_vsn=$2 max_iters=$(( (HEALTH_TIMEOUT_SECS + 1) / 2 ))
  ssh_exec "
    for i in \$(seq 1 $max_iters); do
      BODY=\$(curl -fsS --max-time 3 \"http://127.0.0.1:$port/healthz\" 2>/dev/null || true)
      case \"\$BODY\" in
        *'\"status\":\"ok\"'*)
          case \"\$BODY\" in
            *'\"version\":\"$expect_vsn\"'*) exit 0 ;;
            *) echo \"就绪但版本不符 / ready but version mismatch: \$BODY\" >&2 ;;
          esac
          ;;
      esac
      sleep 2
    done
    exit 1
  "
}

# 新节点 40s 未就绪时，把 boot 崩溃原因直接带出（2026-10-22 alpha.83
# attachment_registry_empty 拒启事故前，定位全靠登录服务器翻 log 目录）。
# error.log 是 logger 的 crash 摘要，erlang.log.* 是 run_erl 控制台输出；
# crash report 不含凭据，尾部各 15 行足够暴露拒启原因。
dump_new_node_boot_logs() {
  [ -n "${RELEASE_DIR:-}" ] || return 0
  log "新节点启动日志摘录 / boot log excerpt ($RELEASE_DIR/log):"
  ssh_exec "
    if [ -f '$RELEASE_DIR/log/error.log' ]; then
      echo '--- error.log 尾部 ---'
      tail -n 15 '$RELEASE_DIR/log/error.log'
    fi
    ERL=\$(ls -t '$RELEASE_DIR/log'/erlang.log.* 2>/dev/null | head -1)
    if [ -n \"\$ERL\" ]; then
      echo \"--- \$(basename \"\$ERL\") 尾部 ---\"
      tail -n 15 \"\$ERL\"
    fi
  " 2>/dev/null || true
}

wait_for_health_status() {
  local port=$1
  ssh_exec "
    RECOVERY_HEALTH=1
    for i in \$(seq 1 20); do
      BODY=\$(curl -fsS --max-time 3 \"http://127.0.0.1:$port/healthz\" 2>/dev/null || true)
      case \"\$BODY\" in
        *'\"status\":\"ok\"'*) exit 0 ;;
      esac
      sleep 2
    done
    exit 1
  "
}

probe_nginx_port() {
  ssh_capture "
    [ -r '$NGINX_CONF' ] || exit 2
    PORTS=\$(sed -nE 's/^[[:space:]]*server[[:space:]]+127\\.0\\.0\\.1:([0-9]+);[[:space:]]*$/\\1/p' '$NGINX_CONF' | sort -u)
    set -- \$PORTS
    [ \$# -eq 1 ] || { [ \$# -eq 0 ] && echo none || echo conflict; exit 0; }
    echo \"\$1\"
  "
}

probe_nginx_color() {
  local port
  port="$(probe_nginx_port)" || return
  case "$port" in
    "$BLUE_PORT") echo blue ;;
    "$GREEN_PORT") echo green ;;
    none|conflict) echo "$port" ;;
    *) echo legacy ;;
  esac
}

# Bind the last verified serving root to its actual configuration. Never use
# release directory mtime: an unrelated failed build can be newer than it.
slot_binding_script() {
  cat <<'REMOTE'
    fingerprint() {
      [ ! -L "$1" ] && [ -x "$1/bin/imboy" ] || return 2
      root=$1
      set -- "$root/bin/imboy" "$root"/releases/*/sys.config "$root"/releases/*/vm.args
      [ "$#" -eq 3 ] && [ -f "$2" ] && [ -f "$3" ] || return 2
      [ ! -f "$root/etc/source-head" ] || set -- "$@" "$root/etc/source-head"
      [ ! -f "$root/etc/release-relx-inputs.sha256" ] || set -- "$@" "$root/etc/release-relx-inputs.sha256"
      sha256sum -- "$@"
    }
    read_release_identity() {
      root="$1"
      [ "$(readlink -f -- "$root")" = "$root" ] || return 2
      head_file="$root/etc/source-head"
      [ -f "$head_file" ] && [ "$(readlink -f -- "$head_file")" = "$head_file" ] \
        && [ "$(wc -c < "$head_file")" -eq 41 ] || return 2
      head=$(cat -- "$head_file") || return 2
      printf '%s\n' "$head" | grep -Eq '^[0-9a-f]{40}$' || return 2
      set -- "$root"/releases/*/vm.args
      [ "$#" -eq 1 ] && [ -f "$1" ] && [ "$(readlink -f -- "$1")" = "$1" ] || return 2
      [ "$(grep -Ec '^[[:space:]]*-(sname|name)([[:space:]]|$)' "$1")" -eq 1 ] || return 2
      node=$(sed -n 's/^-name \([a-zA-Z0-9_-][a-zA-Z0-9_-]*@127[.]0[.]0[.]1\)$/\1/p' "$1")
      [ -n "$node" ] || return 2
      printf '%s %s\n' "$head" "$node"
    }
    release_token() {
      printf '%s\n' "$2" | grep -Eq '^[0-9a-f]{40}$' || return 2
      [ "$(readlink -f -- "$1")" = "$1" ] || return 2
      binding=$(read_release_identity "$1") || return 2
      [ "$binding" = "$2 $3@127.0.0.1" ] || return 2
      hashes=$(fingerprint "$1") || return 2
      printf '%s' "$hashes" | sha256sum | awk '{print $1}'
    }
REMOTE
}

read_installed_release_identity() {
  local dir=$1 identity
  safe_release_dir "$dir" || return 2
  identity="$(ssh_capture "
    : imboy-read-release-identity
    set -eu
    $(slot_binding_script)
    read_release_identity '$dir'
  ")" || return 2
  [[ "$identity" =~ ^[0-9a-f]{40}\ [a-zA-Z0-9_-]+@127\.0\.0\.1$ ]] || return 2
  printf '%s\n' "$identity"
}

managed_release_identity() {
  local dir=$1 expected=${2:-} identity head
  identity="$(read_installed_release_identity "$dir")" || return 2
  head=${identity%% *}
  matches_release_node "$head" "${identity#* }" || return 2
  if [ -n "$expected" ]; then
    [ "$identity" = "$expected $NODE_NAME@127.0.0.1" ] || return 2
  fi
  printf '%s\n' "$identity"
}

check_release_name_collision() {
  ssh_exec "
    : imboy-release-name-collision
    set -eu
    $(slot_binding_script)
    for dir in /usr/local/imboy-*-'$NODE_NAME' /usr/local/imboy-*-'$NODE_NAME'-*; do
      if [ ! -e \"\$dir\" ] && [ ! -L \"\$dir\" ]; then continue; fi
      identity=\$(read_release_identity \"\$dir\") || exit 2
      [ \"\$identity\" = '$SOURCE_HEAD ${NODE_NAME}@127.0.0.1' ] || exit 2
    done
  " || fail "节点名 $NODE_NAME 对应的安装包归属无法证明，或存在不同完整 Git 提交的前缀碰撞；拒绝启停及覆盖"
}

require_running_release_identity() {
  local port=$1 dir=$2 expected=${3:-} identity ready actual
  [ "$(find_running_release_for_port "$port")" = "$dir" ] || return 1
  identity="$(managed_release_identity "$dir" "$expected")" || return 1
  ready="$(ssh_capture "curl -fsS --max-time 3 http://127.0.0.1:$port/readyz")" || return 1
  [[ "$ready" == *'"status":"ok"'* ]] || return 1
  actual="$(printf '%s\n' "$ready" | sed -n 's/.*"node":"\([^"]*\)".*/\1/p')"
  [ "$actual" = "${identity#* }" ]
}

# 历史固定名与自身完整源码提交不符时，仅诊断可观察的一致性：
# Git 祖先关系核对的是声明，进程/RPC/healthz/落盘成员核对的是现状。
# 即使一致，也不能证明旧安装制品来源或可恢复、可回退，绝不授权启停。
diagnose_historical_fixed_active_node() {
  local origin_prefix origin_sha rpc_node bound_dir
  HISTORICAL_VERIFY_FAIL_REASON=""
  if [ "$STOPPED_ACTIVE_SLOT" -eq 1 ]; then
    HISTORICAL_VERIFY_FAIL_REASON="active_slot_stopped"; return 1
  fi
  if [ "$OFFLINE_UPGRADE" -ne 1 ]; then
    HISTORICAL_VERIFY_FAIL_REASON="offline_required"; return 1
  fi
  if [[ ! "$ACTIVE_NODE_FULL" =~ ^prod_[0-9a-f]{9,40}@127\.0\.0\.1$ ]]; then
    HISTORICAL_VERIFY_FAIL_REASON="active_node_shape_invalid"; return 1
  fi
  if [ "$NODE_NAME" = "$ACTIVE_NODE_SHORT" ]; then
    HISTORICAL_VERIFY_FAIL_REASON="candidate_node_name_unchanged"; return 1
  fi
  if ! git -C "$LOCAL_SRC_DIR" cat-file -e "$ACTIVE_SOURCE_HEAD^{commit}" 2>/dev/null; then
    HISTORICAL_VERIFY_FAIL_REASON="active_source_commit_missing"; return 1
  fi
  origin_prefix=${ACTIVE_NODE_SHORT#prod_}
  origin_sha="$(git -C "$LOCAL_SRC_DIR" rev-parse --verify --quiet "$origin_prefix^{commit}" 2>/dev/null || true)"
  if [[ ! "$origin_sha" =~ ^[0-9a-f]{40}$ ]] || [ "${origin_sha:0:${#origin_prefix}}" != "$origin_prefix" ]; then
    HISTORICAL_VERIFY_FAIL_REASON="node_prefix_not_commit"; return 1
  fi
  if ! git -C "$LOCAL_SRC_DIR" merge-base --is-ancestor "$origin_sha" "$ACTIVE_SOURCE_HEAD" 2>/dev/null; then
    HISTORICAL_VERIFY_FAIL_REASON="node_origin_not_ancestor_of_active_source"; return 1
  fi
  if ! git -C "$LOCAL_SRC_DIR" merge-base --is-ancestor "$ACTIVE_SOURCE_HEAD" "$SOURCE_HEAD" 2>/dev/null; then
    HISTORICAL_VERIFY_FAIL_REASON="active_source_not_ancestor_of_candidate"; return 1
  fi
  bound_dir="$(find_running_release_for_port "$OLD_PORT" 2>/dev/null || true)"
  if [ -z "$bound_dir" ] || [ "$bound_dir" != "$ACTIVE_DIR" ]; then
    HISTORICAL_VERIFY_FAIL_REASON="port_release_binding_mismatch"; return 1
  fi
  rpc_node="$(ssh_capture "
    : imboy-active-rpc-node
    timeout 10s '$ACTIVE_DIR/bin/imboy' eval 'node().' 2>/dev/null
  " 2>/dev/null || true)"
  rpc_node="${rpc_node//\'/}"
  rpc_node="${rpc_node//[[:space:]]/}"
  if [ "$rpc_node" != "$ACTIVE_NODE_FULL" ]; then
    HISTORICAL_VERIFY_FAIL_REASON="rpc_node_name_mismatch"; return 1
  fi
  if ! ssh_exec "curl -fsS --max-time 4 'http://127.0.0.1:$OLD_PORT/healthz' 2>/dev/null | grep -q '\"status\":\"ok\"'"; then
    HISTORICAL_VERIFY_FAIL_REASON="active_healthz_not_ok"; return 1
  fi
  if [ -z "$JOURNAL_MEMBER_NODE_EXPECTED" ] || [ "$JOURNAL_MEMBER_NODE_EXPECTED" != "$ACTIVE_NODE_FULL" ]; then
    HISTORICAL_VERIFY_FAIL_REASON="journal_member_not_active_node"; return 1
  fi
  return 0
}

pin_release_for_port() {
  local port=$1 dir=$2
  [ "$(find_running_release_for_port "$port")" = "$dir" ] || return 1
  ssh_exec "
    : imboy-pin-release
    set -eu
    $(slot_binding_script)
    umask 077
    MARK='$PROJECT_DIR/.imboy-slot-$port'
    TMP=\$(mktemp \"\$MARK.XXXXXX\")
    trap 'rm -f -- \"\$TMP\"' EXIT
    printf '%s\\n' '$dir' >\"\$TMP\"
    fingerprint '$dir' >>\"\$TMP\"
    grep -qsE '\\{http_port,[[:space:]]*$port\\}' '$dir'/releases/*/sys.config || exit 2
    [ ! -d \"\$MARK\" ] && [ ! -L \"\$MARK\" ] || exit 2
    mv -f -- \"\$TMP\" \"\$MARK\"
  "
}

find_release_for_port() {
  local port=$1 explicit_legacy=${2:-}
  ssh_capture "
    : imboy-find-release
    set -eu
    $(slot_binding_script)
    MARK='$PROJECT_DIR/.imboy-slot-$port'
    PIN=''; MATCH=''
    if [ -e \"\$MARK\" ] || [ -L \"\$MARK\" ]; then
      [ -f \"\$MARK\" ] && [ ! -L \"\$MARK\" ] || exit 2
      IFS= read -r PIN <\"\$MARK\" && [ -n \"\$PIN\" ] || exit 2
    fi
    for DIR in /usr/local/imboy-* '$PROJECT_DIR/_rel/imboy'; do
      [ \"\$DIR\" != '$PROJECT_DIR/_rel/imboy' ] || [ \"\$PIN\" = \"\$DIR\" ] || continue
      [ -z \"\$PIN\" ] || [ \"\$PIN\" = \"\$DIR\" ] || continue
      [ -x \"\$DIR/bin/imboy\" ] || continue
      [ ! -L \"\$DIR\" ] || exit 2
      if grep -qsE '\\{http_port,[[:space:]]*$port\\}' \"\$DIR\"/releases/*/sys.config; then
        [ -z \"\$MATCH\" ] || { echo 'B38: ambiguous release for port $port' >&2; exit 2; }
        MATCH=\$DIR
      fi
    done
    if [ -n \"\$PIN\" ]; then
      [ \"\$MATCH\" = \"\$PIN\" ] || exit 2
      SUMS=\$(fingerprint \"\$MATCH\") || exit 2
      [ \"\$SUMS\" = \"\$(tail -n +2 \"\$MARK\")\" ] || exit 2
    elif [ -n \"\$MATCH\" ] && [ \"\$MATCH\" != '$explicit_legacy' ]; then
      echo 'B38: stopped release for port $port is not bound to a verified serving release' >&2
      exit 2
    fi
    printf '%s\\n' \"\$MATCH\"
  "
}

find_stopped_release_for_port() {
  local port=$1 dir explicit_legacy=""
  if [ "$port" = "$LEGACY_PORT" ] && [ -n "$LEGACY_RELEASE_DIR" ]; then
    safe_release_dir "$LEGACY_RELEASE_DIR" || return 2
    explicit_legacy="$LEGACY_RELEASE_DIR"
  fi
  dir="$(find_release_for_port "$port" "$explicit_legacy")" || return 2
  [ -n "$dir" ] || dir="$explicit_legacy"
  [ -n "$dir" ] || return 1
  safe_release_dir "$dir" || return 2
  if [ "$dir" = "$explicit_legacy" ]; then
    ssh_exec "test -x '$dir/bin/imboy' && test \"\$(readlink -f -- '$dir')\" = '$dir'" || return 2
  fi
  printf '%s\n' "$dir"
}

# 保留端口探测供"旧节点是否还活着"这类不关心版本的判断使用。
# ⚠️ 不要再拿它当**部署就绪**判据 —— 那正是 C-51 修掉的坑。
wait_for_port() {
  local port=$1
  ssh_exec "
    for i in \$(seq 1 20); do
      ss -tlnH \"sport = :$port\" 2>/dev/null | grep -q . && exit 0
      sleep 2
    done
    exit 1
  "
}

wait_for_port_closed() {
  local port=$1
  ssh_exec "
    for i in \$(seq 1 20); do
      LISTENERS=\$(ss -tlnH \"sport = :$port\") || exit 2
      [ -z \"\$LISTENERS\" ] && exit 0
      sleep 1
    done
    exit 1
  "
}

# T3 动态节点名合同：Journal 落盘成员身份的原地重签步骤（仅离线窗口、旧节点已停）。
# 依赖 BOOT_GUARD_OUT 的判定行（journal_data_dir= / JOURNAL_STORE=BOUND node= 或
# REKEY_REQUIRED persisted=）。候选名与落盘成员一致时 verify 后 no-op；不一致时按
# 执行 preflight→plan→apply→verify（全程完整 name@host，支持变长原子重写）；检测到未完成
# 事务先 resume（同一候选续跑），任一步失败即返回非零（fail-closed），数据目录保留可 resume。
rekey_journal_identity() {
  local BOUND JDIR TOOL BOUND_NAME CAND TXN_STATUS
  BOUND="$(printf '%s\n' "${BOOT_GUARD_OUT:-}" \
    | sed -nE 's/^JOURNAL_STORE=(BOUND node=|REKEY_REQUIRED persisted=)([^ ]+).*/\2/p' | head -n 1)"
  if [ -z "$BOUND" ]; then
    log "Journal 未绑定落盘成员（新目录首次安装），跳过重签"
    return 0
  fi
  JDIR="$(printf '%s\n' "$BOOT_GUARD_OUT" | sed -n 's/^journal_data_dir=//p' | head -n 1)"
  [ -n "$JDIR" ] || { echo "REKEY_ERROR: 无法确定 Journal 数据目录" >&2; return 1; }
  CAND="${NODE_NAME}@${NODE_HOST}"
  TOOL="$PROJECT_DIR/scripts/release/journal_node_rekey.escript"
  # 工具随源码上服（rsync 同一快照）；实际执行的是远端 $PROJECT_DIR 副本，必须在远端验在位。
  ssh_exec "test -f '$TOOL'" \
    || { echo "REKEY_ERROR: 重签工具缺失（远端 $TOOL）；请确认发布快照携带 scripts/release/journal_node_rekey.escript" >&2; return 1; }
  BOUND_NAME="${BOUND%@*}"
  # 长度与磁盘空间兼容性由工具 preflight 判定（变长名含 RASN .dat 由工具流式原子
  # 重写支持，校验器与 shell 层均不再以等长为由拒绝；节点名上限 255 字符）。
  # 工具侧事务状态：NONE/COMPLETE 走正常路径；INCOMPLETE/CORRUPT 是同一候选的中断续跑
  # （发布锁与维护标记保证唯一写者），先 resume 收敛再继续；resume 后以 verify 严格核对
  # 目标身份，核对不过（如遗留事务目标名不同）即拒绝并给处置提示。
  TXN_STATUS="$(ssh_capture "escript '$TOOL' status '$JDIR' 2>/dev/null | sed -n 's/^REKEY_TXN=//p' | head -n 1" || true)"
  case "$TXN_STATUS" in
    INCOMPLETE|CORRUPT)
      log "检测到未完成的重签事务（$TXN_STATUS），同一候选续跑：先 resume 再校验"
      ssh_exec "escript '$TOOL' resume '$JDIR'" \
        || { echo "REKEY_ERROR: resume 未通过（$TXN_STATUS）。数据目录保留事务状态，请人工核查 $JDIR/rekey-txn/ 后重试；遗留事务目标名不同时按部署手册「重签中断」处置" >&2; return 1; }
      ;;
    NONE|COMPLETE) ;;
    "")
      echo "REKEY_ERROR: 无法读取重签工具事务状态（status 无输出），拒绝继续" >&2
      return 1
      ;;
    *)
      echo "REKEY_ERROR: 重签工具事务状态异常（REKEY_TXN=$TXN_STATUS），拒绝继续" >&2
      return 1
      ;;
  esac
  if [ "$BOUND_NAME" = "$NODE_NAME" ]; then
    log "Journal 落盘成员与候选节点同名（$NODE_NAME），无需重签"
    ssh_exec "escript '$TOOL' verify '$JDIR' '$CAND'" \
      || { echo "REKEY_ERROR: 同名目录 verify 未通过，拒绝以该身份启动候选" >&2; return 1; }
    return 0
  fi
  log "Journal 原地重签: $BOUND → $CAND（目录 $JDIR）"
  if ! ssh_exec "escript '$TOOL' preflight '$JDIR' '$CAND'"; then
    echo "REKEY_ERROR: preflight 未通过（停旧节点后的早拒：变长+RASN/混合身份/活体占用等，见上方 REFUSED 行）" >&2
    return 1
  fi
  if ! ssh_exec "escript '$TOOL' plan '$JDIR' '$CAND'"; then
    echo "REKEY_ERROR: plan 未通过（见上方 REFUSED/ERROR 行）" >&2
    return 1
  fi
  if ! ssh_exec "escript '$TOOL' apply '$JDIR' '$CAND'"; then
    echo "REKEY_ERROR: apply 失败。数据目录保留事务状态；用同一候选重试 api --offline 即自动 resume（或手工: escript '$TOOL' resume '$JDIR'）" >&2
    return 1
  fi
  if ! ssh_exec "escript '$TOOL' verify '$JDIR' '$CAND'"; then
    echo "REKEY_ERROR: verify 未通过。恢复命令: escript '$TOOL' resume '$JDIR'" >&2
    return 1
  fi
  ok "Journal 身份已原地重签为 $CAND（业务数据零改动）"
}

stop_old_node() {
  [ "$OLD_NODE_STOPPED" -eq 0 ] || return 0
  [ -n "$OLD_PORT" ] || return 0
  log "停止旧节点并关闭既有长连接 (port=$OLD_PORT)... / Draining old node..."
  OLD_DIR="$(find_running_release_for_port "$OLD_PORT")" || OLD_DIR=""
  [ -n "$OLD_DIR" ] || fail "无法定位旧节点 release 目录，拒绝在旧连接仍存活时迁移"
  safe_release_dir "$OLD_DIR" \
    || fail "旧节点 release 目录不符合安全模板，拒绝拼入远端命令: $OLD_DIR"
  [ "$OLD_DIR" = "$ACTIVE_DIR" ] || fail "活动 release 已变化，拒绝停止其他实例"
  capture_running_tsid_identity "$OLD_DIR" \
    || fail "无法确认旧运行实例 TSID 身份，拒绝停写或猜测恢复配置"
  persist_tsid_identity "$OLD_DIR" "$OLD_TSID_DC_ID" "$OLD_TSID_NODE_ID" "$OLD_TSID_DC_BITS" \
    || fail "无法固化旧实例已验证的 TSID 节点配置，拒绝停写"
  pin_release_for_port "$OLD_PORT" "$OLD_DIR" || fail "无法绑定原 release 身份，拒绝停机"
  # 从这里开始的任意失败都必须尝试恢复原节点，包括 stop 部分成功的情况。
  OLD_NODE_STOPPED=1
  if ! ssh_exec "command -v timeout >/dev/null 2>&1 && timeout 20s '$OLD_DIR/bin/imboy' stop"; then
    log "旧节点 20s 内未优雅停止，继续按 release 根目录精确回收 heart/beam"
  fi
  stop_release_processes "$OLD_DIR" \
    || fail "旧节点 stop 返回后仍有归属进程，拒绝执行完整迁移"
  wait_for_port_closed "$OLD_PORT" \
    || fail "旧节点端口在 20s 后仍开放，拒绝执行完整迁移"
  ok "旧节点已停止，既有 WebSocket 已断开并将重连到新节点"
}

# =============================================================================
# B-31 ①离线升级一致性备份：「旧节点已停、候选未启动」的窗口内，对 Journal 数据
# 目录做整目录 + 清单备份（落盘机器版本、文件数、各文件大小与 sha256）。备份先于
# 身份重签：恢复点同时保住升级前的落盘身份（换名发布回滚时旧 release 依赖原身份，
# 机器版本状态也随目录一起回退）。磁盘不足或备份失败 ⇒ 不启动候选：本窗口维护标记
# 尚未写入，fail() 的自动恢复链会拉回旧节点（目录未被任何步骤改动，恢复安全）。
# 机器版本口径：scripts/release/journal_machine_version.escript（与启动守卫
# validate_boot_config.escript 的落盘扫描同一口径的独立只读探针）。
# =============================================================================
backup_journal_before_upgrade() {
  local JDIR
  JDIR="$(printf '%s\n' "${BOOT_GUARD_OUT:-}" | sed -n 's/^journal_data_dir=//p' | head -n 1)"
  [ -n "$JDIR" ] || { echo "BACKUP_ERROR: 无法确定 Journal 数据目录，拒绝继续" >&2; return 1; }
  ssh_exec "test -f '$PROJECT_DIR/scripts/release/journal_machine_version.escript'" \
    || { echo "BACKUP_ERROR: 机器版本探针缺失（远端 $PROJECT_DIR/scripts/release/），拒绝继续" >&2; return 1; }
  ssh_exec "test -f '$PROJECT_DIR/scripts/release/journal_backup_manifest.escript'" \
    || { echo "BACKUP_ERROR: 备份清单工具缺失（远端 $PROJECT_DIR/scripts/release/journal_backup_manifest.escript），拒绝继续" >&2; return 1; }
  log "Journal 升级前一致性备份: $JDIR ..."
  local B31_OUT
  B31_OUT="$(ssh_capture "
    set -eu
    : imboy-journal-preupgrade-backup
    JDIR='$JDIR'
    PROBE='$PROJECT_DIR/scripts/release/journal_machine_version.escript'
    MANIFEST_TOOL='$PROJECT_DIR/scripts/release/journal_backup_manifest.escript'
    REL_ROOT='$RELEASE_DIR'
    STAMP=\$(date -u +%Y%m%dT%H%M%SZ)
    # 只备份已落盘成员的目录：全新安装（无成员）没有机器版本状态可回滚。
    MEMBER=\$(find \"\$JDIR/ra\" -mindepth 1 -maxdepth 1 -type d ! -name wal -print -quit 2>/dev/null || true)
    if [ -z \"\$MEMBER\" ]; then
      echo 'journal_backup=skip reason=fresh_store'
      exit 0
    fi
    command -v escript >/dev/null 2>&1 || { echo 'journal_backup=manifest_tool_missing reason=no_escript'; exit 7; }
    [ -f \"\$MANIFEST_TOOL\" ] || { echo 'journal_backup=manifest_tool_missing'; exit 7; }
    TOTAL_KB=\$(du -sk \"\$JDIR\" | cut -f1)
    # GNU coreutils 用 --output=avail；BusyBox/macOS 回退 POSIX df -kP（Avail 第 4 列）。
    AVAIL_KB=\$(df -k --output=avail \"\$(dirname \"\$JDIR\")\" 2>/dev/null | tail -1 | tr -d '[:space:]' || true)
    case \"\${AVAIL_KB:-}\" in
      ''|*[!0-9]*) AVAIL_KB=\$(df -kP \"\$(dirname \"\$JDIR\")\" 2>/dev/null | awk 'NR == 2 {print \$4}' | tr -d '[:space:]' || true) ;;
    esac
    case \"\${TOTAL_KB:-}\" in
      ''|*[!0-9]*) echo 'journal_backup=disk_probe_failed'; exit 3 ;;
    esac
    case \"\${AVAIL_KB:-}\" in
      ''|*[!0-9]*) echo 'journal_backup=insufficient_disk need_kb=unknown avail_kb=unknown'; exit 3 ;;
    esac
    NEED_KB=\$((TOTAL_KB + TOTAL_KB / 10 + 1024))
    if [ \"\$AVAIL_KB\" -lt \"\$NEED_KB\" ]; then
      echo \"journal_backup=insufficient_disk need_kb=\$NEED_KB avail_kb=\$AVAIL_KB\"
      exit 3
    fi
    BK=\"\${JDIR}.preupgrade-\$STAMP\"
    if [ -e \"\$BK\" ]; then echo \"journal_backup=target_exists \$BK\"; exit 4; fi
    TMP=\"\${JDIR}.preupgrade-tmp.\$\$\"
    cleanup_tmp() { [ -z \"\${TMP:-}\" ] || rm -rf -- \"\$TMP\"; }
    trap cleanup_tmp EXIT
    rm -rf -- \"\$TMP\"
    mkdir -p -- \"\$TMP\"
    if ! cp -a -- \"\$JDIR/.\" \"\$TMP/\"; then
      rm -rf -- \"\$TMP\"
      echo 'journal_backup=copy_failed'
      exit 5
    fi
    # 一致性核验：副本与源目录的文件数一致；清单逐文件 size/sha256 与 total_bytes
    # 由 journal_backup_manifest.escript 生成（Erlang 整数累加，不依赖 find -printf，
    # >4GiB 不溢出）。
    SRC_COUNT=\$(find \"\$JDIR\" -type f | wc -l | tr -d '[:space:]')
    DST_COUNT=\$(find \"\$TMP\" -type f | wc -l | tr -d '[:space:]')
    if [ \"\$SRC_COUNT\" -ne \"\$DST_COUNT\" ]; then
      rm -rf -- \"\$TMP\"
      echo \"journal_backup=count_mismatch src=\$SRC_COUNT dst=\$DST_COUNT\"
      exit 6
    fi
    MV_STORE=\$(escript \"\$PROBE\" store \"\$JDIR\" 2>/dev/null | sed -n 's/^JOURNAL_ON_DISK_VERSION=//p' | head -n 1)
    MV_RELEASE=\$(escript \"\$PROBE\" release \"\$REL_ROOT\" 2>/dev/null | sed -n 's/^RELEASE_MACHINE_VERSION=//p' | head -n 1)
    case \"\${MV_STORE:-}\" in ''|*[!0-9]*) echo \"journal_backup=machine_version_unknown store=\${MV_STORE:-unknown}\"; exit 7 ;; esac
    case \"\${MV_RELEASE:-}\" in ''|*[!0-9]*) echo \"journal_backup=machine_version_unknown release=\${MV_RELEASE:-unknown}\"; exit 7 ;; esac
    WRITE_OUT=\$(escript \"\$MANIFEST_TOOL\" write \"\$TMP\" \"\$JDIR\" \"\$REL_ROOT\" \"\$STAMP\" \"\$MV_STORE\" \"\$MV_RELEASE\" \"\$DST_COUNT\" 2>/dev/null || true)
    case \"\$WRITE_OUT\" in
      BACKUP_MANIFEST_WRITE=ok\\ *) : ;;
      *)
        rm -rf -- \"\$TMP\"
        echo \"journal_backup=manifest_failed \${WRITE_OUT:-no_output}\"
        exit 7
        ;;
    esac
    FILE_COUNT=\$(printf '%s\\n' \"\$WRITE_OUT\" | sed -n 's/.* file_count=\\([0-9]*\\).*/\\1/p' | head -n 1)
    TOTAL_BYTES=\$(printf '%s\\n' \"\$WRITE_OUT\" | sed -n 's/.* total_bytes=\\([0-9]*\\).*/\\1/p' | head -n 1)
    case \"\${FILE_COUNT:-}\" in ''|*[!0-9]*) echo 'journal_backup=manifest_failed file_count_unparsed'; exit 7 ;; esac
    case \"\${TOTAL_BYTES:-}\" in ''|*[!0-9]*) echo 'journal_backup=manifest_failed total_bytes_unparsed'; exit 7 ;; esac
    if [ \"\$FILE_COUNT\" -ne \"\$DST_COUNT\" ]; then
      rm -rf -- \"\$TMP\"
      echo \"journal_backup=count_mismatch src=\$SRC_COUNT dst=\$FILE_COUNT\"
      exit 6
    fi
    # 原子落名：恢复点以完整目录出现在 <JDIR>.preupgrade-<ts>。
    mv -T -- \"\$TMP\" \"\$BK\"
    echo \"journal_backup=\$BK machine_version=\$MV_STORE file_count=\$FILE_COUNT total_bytes=\$TOTAL_BYTES manifest=preupgrade-manifest.json\"
  " 2>/dev/null || true)" || B31_OUT=""
  printf '%s\n' "${B31_OUT:-}" | grep -q '^journal_backup=' \
    || { echo "BACKUP_ERROR: 备份未产出判定行（远端脚本失败），拒绝继续升级：
${B31_OUT:-（无输出）}" >&2; return 1; }
  local kind
  kind="$(printf '%s\n' "$B31_OUT" | sed -n 's/^journal_backup=//p' | head -n 1 | cut -d' ' -f1)"
  case "$kind" in
    skip)
      log "Journal 数据目录为全新安装（无落盘成员），跳过升级前备份"
      ;;
    insufficient_disk|disk_probe_failed)
      fail "Journal 升级前备份磁盘不足或容量探测失败（$(printf '%s\n' "$B31_OUT" | grep '^journal_backup=' | head -1)），候选未启动。
  处置：清理磁盘（备份需要约目录大小 +10%% + 1MiB 的余量）后以同一候选重试 api --offline。"
      ;;
    target_exists|copy_failed|count_mismatch|manifest_failed|manifest_tool_missing|machine_version_unknown)
      fail "Journal 升级前备份失败（$(printf '%s\n' "$B31_OUT" | grep '^journal_backup=' | head -1)），候选未启动。
  处置：清理同名残留（<journal_dir>.preupgrade-* / .preupgrade-tmp.*）或核查磁盘/权限/清单工具后以同一候选重试 api --offline。"
      ;;
    /*)
      JOURNAL_UPGRADE_BACKUP_DIR="$kind"
      ok "Journal 升级前备份完成: $(printf '%s\n' "$B31_OUT" | grep '^journal_backup=')"
      ;;
    *)
      fail "Journal 升级前备份输出异常（$(printf '%s\n' "$B31_OUT" | grep '^journal_backup=' | head -1)），候选未启动。
  处置：保留现场，人工核查 Journal 数据目录与备份目录后重试。"
      ;;
  esac
  return 0
}

# =============================================================================
# 是否需要「升级前整库备份」的判定（P0-03）：
#   旧行为无条件对既有落盘成员目录做整库 cp -a 备份，导致同版本普通升级/换名
#   发布也复制整个 Journal 目录，违反产品合同（A/B 类禁止创建整套备份或复制
#   整个数据目录）。机器版本只升不降 ⇒ 只有 candidate machine version >
#   on-disk machine version（C 类升级）才需要升级前整库备份；同版本（A/B）跳过，
#   直接进入身份重签（只改身份元数据）。
#   输入取自启动守卫（boot_guard_run）的判定行：
#     JOURNAL_STORE=NEW|BOUND ... 与 journal_machine_version=release=<r> on_disk=<d>
#   不可判定（判定行缺失 / unknown / none 且已有成员 / release<on_disk）⇒ 返回非零：
#   调用方必须在停旧节点之前 fail-closed（正常路径已由启动守卫先拒绝）。
# =============================================================================
JOURNAL_BACKUP_NEEDED=0
JOURNAL_BACKUP_REASON=""
journal_upgrade_backup_decision() {
  local store mv release on_disk
  JOURNAL_BACKUP_NEEDED=0
  JOURNAL_BACKUP_REASON=""
  store="$(printf '%s\n' "${BOOT_GUARD_OUT:-}" | sed -n 's/^JOURNAL_STORE=//p' | head -n 1)"
  if [ -z "$store" ]; then
    echo "journal_upgrade_backup=undecidable reason=missing_journal_store_verdict"
    return 1
  fi
  case "$store" in
    NEW*)
      JOURNAL_BACKUP_NEEDED=0
      JOURNAL_BACKUP_REASON=fresh_store
      echo "journal_upgrade_backup=skip reason=fresh_store"
      echo "journal_backup=skip reason=fresh_store"
      return 0
      ;;
  esac
  mv="$(printf '%s\n' "${BOOT_GUARD_OUT:-}" \
    | sed -n 's/^journal_machine_version=release=\([^ ]*\) on_disk=\([^ ]*\)$/\1 \2/p' | head -n 1)"
  if [ -z "$mv" ]; then
    echo "journal_upgrade_backup=undecidable reason=missing_machine_version_verdict"
    return 1
  fi
  release="${mv%% *}"
  on_disk="${mv#* }"
  case "$release" in
    ''|*[!0-9]*)
      echo "journal_upgrade_backup=undecidable reason=release_machine_version_unknown release=$release on_disk=$on_disk"
      return 1
      ;;
  esac
  case "$on_disk" in
    ''|*[!0-9]*)
      echo "journal_upgrade_backup=undecidable reason=on_disk_machine_version_unknown release=$release on_disk=$on_disk"
      return 1
      ;;
  esac
  if [ "$release" -gt "$on_disk" ]; then
    JOURNAL_BACKUP_NEEDED=1
    JOURNAL_BACKUP_REASON=machine_version_upgrade
    echo "journal_upgrade_backup=needed reason=machine_version_upgrade release=$release on_disk=$on_disk"
  elif [ "$release" -eq "$on_disk" ]; then
    JOURNAL_BACKUP_NEEDED=0
    JOURNAL_BACKUP_REASON=same_version
    echo "journal_upgrade_backup=skip reason=same_version release=$release on_disk=$on_disk"
    echo "journal_backup=skip reason=same_version"
  else
    echo "journal_upgrade_backup=undecidable reason=on_disk_machine_version_ahead release=$release on_disk=$on_disk"
    return 1
  fi
  return 0
}

# =============================================================================
# S6：升级后基线（post-upgrade baseline）与写入守卫
#   升级前备份是升级前的快照；v60 候选升级成功后如已接受新业务写入（WAL/segment
#   前进、文件变化/新增等），恢复升级前备份会静默丢失这些写入。离线 C 类升级在
#   候选健康就绪、切流之前记录升级后基线（sidecar 文件，位于 Journal 目录与备份目录
#   之外，不修改 Journal 数据目录本身）：
#     <journal_dir>.postupgrade-baseline-<stamp>.json
#   与备份 <journal_dir>.preupgrade-<stamp> 通过同一时间戳关联；baseline 内容为
#   Journal 数据目录的文件级指纹（文件集合 + size + sha256，由
#   journal_backup_manifest.escript fingerprint 生成），可检出任何业务写入/文件变化。
#   rollback 恢复备份前用 verify-baseline 校验当前 store 与基线一致（无升级后写入）
#   才允许自动恢复；基线缺失/损坏/不可判定或指纹变化一律默认拒绝（fail-closed），
#   不停止当前槽、不换入、不产生 .postupgrade-*。
# =============================================================================
JOURNAL_UPGRADE_BACKUP_DIR=""

journal_baseline_path_for_backup() {
  local jdir=$1 bk=$2 stamp
  case "$bk" in
    "$jdir".preupgrade-*)
      stamp="${bk#"$jdir".preupgrade-}"
      case "$stamp" in
        ''|*/*|*..*) return 1 ;;
      esac
      printf '%s\n' "${jdir}.postupgrade-baseline-${stamp}.json"
      ;;
    *)
      return 1
      ;;
  esac
}

record_journal_postupgrade_baseline() {
  local JDIR BK BASELINE STAMP OUT RA_EBIN
  [ "$JOURNAL_BACKUP_NEEDED" -eq 1 ] || { log "Journal 升级后基线跳过（无升级前备份：A/B 同版本或全新 store）"; return 0; }
  JDIR="$(printf '%s\n' "${BOOT_GUARD_OUT:-}" | sed -n 's/^journal_data_dir=//p' | head -n 1)"
  [ -n "$JDIR" ] || { echo "BASELINE_ERROR: 无法确定 Journal 数据目录" >&2; return 1; }
  BK="${JOURNAL_UPGRADE_BACKUP_DIR:-}"
  [ -n "$BK" ] || { echo "BASELINE_ERROR: 未记录升级前备份路径，无法写升级后基线" >&2; return 1; }
  BASELINE="$(journal_baseline_path_for_backup "$JDIR" "$BK")" \
    || { echo "BASELINE_ERROR: 备份目录名不符合 <journal_dir>.preupgrade-<stamp>：$BK" >&2; return 1; }
  STAMP="${BK#"$JDIR".preupgrade-}"
  ssh_exec "test -f '$PROJECT_DIR/scripts/release/journal_backup_manifest.escript'" \
    || { echo "BASELINE_ERROR: 指纹工具缺失（远端 $PROJECT_DIR/scripts/release/journal_backup_manifest.escript）" >&2; return 1; }
  RA_EBIN="$(ssh_capture "ls -d '$RELEASE_DIR'/lib/ra-*/ebin 2>/dev/null | sort -V | tail -1" || true)"
  log "记录 Journal 升级后基线: $BASELINE ..."
  OUT="$(ssh_capture "
    set -eu
    : imboy-journal-postupgrade-baseline
    JDIR='$JDIR'
    BASELINE='$BASELINE'
    BK='$BK'
    STAMP='$STAMP'
    RA_EBIN='$RA_EBIN'
    TOOL='$PROJECT_DIR/scripts/release/journal_backup_manifest.escript'
    [ -d \"\$BK\" ] || { echo 'POSTUPGRADE_BASELINE_WRITE=FAIL reason=backup_missing'; exit 1; }
    [ -f \"\$TOOL\" ] || { echo 'POSTUPGRADE_BASELINE_WRITE=FAIL reason=tool_missing'; exit 1; }
    OUT=\$(escript \"\$TOOL\" fingerprint \"\$JDIR\" \"\$BASELINE\" \"\$BK\" \"\$STAMP\" \"\$RA_EBIN\" 2>/dev/null || true)
    printf '%s\\n' \"\$OUT\"
    case \"\$OUT\" in
      POSTUPGRADE_BASELINE_WRITE=ok\\ *) exit 0 ;;
      *) exit 1 ;;
    esac
  " 2>/dev/null || true)" || OUT=""
  printf '%s\n' "${OUT:-}" | grep -q '^POSTUPGRADE_BASELINE_WRITE=ok ' \
    || { echo "BASELINE_ERROR: 升级后基线写入失败（${OUT:-无输出}），拒绝切流" >&2; return 1; }
  ok "Journal 升级后基线已记录: $(printf '%s\n' "$OUT" | grep '^POSTUPGRADE_BASELINE_WRITE=ok ' | head -n 1)"
  return 0
}

# 【恢复点守卫】拉起非候选 release 目录前的只读两点核对（2026-12-16 观察：
# 恢复链曾把 vm.args=新名 的陈旧构建对着旧名 Journal 拉起且 healthz ok）：
#   (i) 未完成重签事务：优先用校验器 --node-name <该目录 vm.args 完整名> 对该目录
#       自己的 sys.config 一并判定（txn 与身份一次完成）；escript 不可用时退化为
#       纯 shell 结构判定（rekey-txn/ 存在且含任何非 complete 清单、*.backup 或
#       lock ⇒ 拒；rekey-txn 目录不可读 ⇒ 拒；Journal 目录不存在 = 从未落盘 ⇒ 放行）。
#   (ii) 身份一致：该目录 vm.args 的 -name 必须与 Journal 落盘成员一致
#       （校验器判定行 JOURNAL_STORE=BOUND；mismatch ⇒ 不得作为恢复点）。
# 任一不成立 ⇒ 不执行 daemon，输出处置提示，返回非零。
stopped_release_resumable() {
  local dir=$1 rel_vsn name verdict shell_out
  rel_vsn="$(ssh_capture "
    find '$dir/releases' -maxdepth 1 -mindepth 1 -type d 2>/dev/null | sort -V | tail -n 1
  " 2>/dev/null || true)"
  [ -n "$rel_vsn" ] \
    || { echo "恢复点守卫：无法定位 $dir/releases 的版本目录，拒绝拉起" >&2; return 1; }
  name="$(ssh_capture "sed -n 's/^-name \(.*\)\$/\1/p' '$rel_vsn/vm.args' 2>/dev/null | head -n 1" 2>/dev/null || true)"
  case "$name" in
    *@*) : ;;
    *) echo "恢复点守卫：无法读取 $dir 的 vm.args -name（得 '$name'），拒绝拉起" >&2; return 1 ;;
  esac
  verdict="$(ssh_capture "
    : imboy-recovery-point-guard
    command -v escript >/dev/null 2>&1 || exit 9
    escript '$PROJECT_DIR/scripts/release/validate_boot_config.escript' --node-name '$name' \
      --release-lib-dir '$dir/lib' '$rel_vsn/sys.config' 2>&1 \
      | grep -E '^(CONFIG_KEYS_|BOOT_CONFIG=|journal_data_dir=|JOURNAL_STORE=|journal_machine_version=)' || true
  " 2>/dev/null || true)"
  if printf '%s\n' "$verdict" | grep -q '^BOOT_CONFIG='; then
    if printf '%s\n' "$verdict" | grep -q '^BOOT_CONFIG=FAIL journal_rekey_txn_incomplete'; then
      echo "恢复点守卫：$dir 存在未完成的重签事务，拒绝拉起。处置：先用目标候选 resume 后重试（同命令重试会自动 resume）：" >&2
      printf '%s\n' "$verdict" >&2
      return 1
    fi
    if printf '%s\n' "$verdict" | grep -q 'journal_member_node_mismatch'; then
      echo "恢复点守卫：$dir 的 vm.args 节点名（$name）与 Journal 落盘成员不一致，不得作为恢复点。处置：先三点核对（vm.args/node()/落盘成员），按部署手册「重签中断」处理：" >&2
      printf '%s\n' "$verdict" >&2
      return 1
    fi
    printf '%s\n' "$verdict" | grep -q '^BOOT_CONFIG=PASS' \
      || { echo "恢复点守卫：$dir 未通过启动级校验，拒绝盲拉：" >&2; printf '%s\n' "$verdict" >&2; return 1; }
  else
    # 纯 shell 退化分支（远端变量转义下发为本文件既有惯用形态，行为正确）。
    # shellcheck disable=SC2140
    shell_out="$(ssh_capture "
      set -eu
      JDIR=\$(sed -n 's/.*{data_dir,[[:space:]]*\"\([^\"]*\)\".*/\1/p' '$rel_vsn/sys.config' 2>/dev/null | head -n 1)
      [ -n "\$JDIR" ] || { echo data_dir_unreadable; exit 0; }
      if [ -d "\$JDIR" ]; then
        if [ -d "\$JDIR/rekey-txn" ]; then
          [ -r "\$JDIR/rekey-txn" ] || { echo txn_dir_unreadable; exit 0; }
          ls "\$JDIR"/rekey-txn/*.backup >/dev/null 2>&1 && { echo backup_present; exit 0; }
          [ -e "\$JDIR/rekey-txn/lock" ] && { echo lock_present; exit 0; }
          for M in "\$JDIR"/rekey-txn/*.json; do
            [ -e "\$M" ] || break
            ST=\$(sed -n 's/.*\"state\"[[:space:]]*:[[:space:]]*\"\([^\"]*\)\".*/\1/p' "\$M" 2>/dev/null | head -n 1)
            [ "\$ST" = complete ] || { echo manifest_not_complete; exit 0; }
          done
        fi
        if [ -f '$PROJECT_DIR/scripts/release/journal_node_rekey.escript' ]; then
          PLAN_OLD=\$(escript '$PROJECT_DIR/scripts/release/journal_node_rekey.escript' plan "\$JDIR" 'probe@${IMBOY_DEPLOY_NODE_HOST:-127.0.0.1}' 2>/dev/null | sed -n 's/^  old_node: //p' | head -n 1 || true)
          if [ -n "\$PLAN_OLD" ]; then
            if [ "\$PLAN_OLD" = '$name' ]; then
              echo identity_ok
            else
              echo "identity_mismatch \$PLAN_OLD"
            fi
            exit 0
          fi
        fi
        echo identity_unverified
      fi
      exit 0
    " 2>/dev/null || true)"
    case "$shell_out" in
      identity_ok)
        log "恢复点守卫：$dir 的 sys.config 未通过当前配置键校验（旧 release 自己的配置，仅告警不阻止恢复）；纯 shell 结构判定无未完成事务；工具 plan 核对 vm.args 名（$name）与落盘成员一致" ;;
      identity_unverified)
        log "恢复点守卫：$dir 已退化为纯 shell 结构判定：无未完成事务；重签工具/plan 不可用，vm.args 名（$name）未与落盘成员核对（警告）" ;;
      "")
        if printf '%s\n' "${verdict:-}" | grep -q '^CONFIG_KEYS_'; then
          log "恢复点守卫：$dir 的 sys.config 未通过当前配置键校验（仅告警）；Journal 数据目录尚不存在，无待核对身份"
        else
          log "恢复点守卫：escript/校验器不可用，纯 shell 结构判定 $dir 无未完成事务；Journal 数据目录尚不存在，无待核对身份"
        fi ;;
      data_dir_unreadable) echo "恢复点守卫：$dir 的 sys.config 读不出 Journal data_dir，无法证明无未完成事务，拒绝拉起" >&2; return 1 ;;
      identity_mismatch*)
        echo "恢复点守卫：$dir 的 vm.args 节点名（$name）与 Journal 落盘成员（${shell_out#identity_mismatch }）不一致，不得作为恢复点。处置：先三点核对（vm.args/node()/落盘成员），按部署手册「重签中断」处理：" >&2
        return 1 ;;
      *) echo "恢复点守卫：$dir 存在未完成重签事务（$shell_out），拒绝拉起。处置：先用目标候选 resume 后重试" >&2; return 1 ;;
    esac
  fi
  return 0
}

recover_old_node_before_cutover() {
  [ "$OLD_NODE_STOPPED" -eq 1 ] || return 0
  [ "$TRAFFIC_SWITCHED" -eq 0 ] || return 0
  [ "$FAIL_RECOVERY_ATTEMPTED" -eq 0 ] || return 0
  [ -n "$OLD_PORT" ] && [ -n "$OLD_DIR" ] || return 0
  if [ "$OFFLINE_UPGRADE" -eq 1 ]; then
    [ "$UPGRADE_STOPPED_ACTIVE" -eq 1 ] || return 0
    if ! ssh_exec "flock -n '$UPGRADE_MARKER.lock' test ! -e '$UPGRADE_MARKER'"; then
      echo "无法证明旧版本可安全恢复，维护状态保存在 $UPGRADE_MARKER；请用同一候选继续" >&2
      return 1
    fi
  fi
  FAIL_RECOVERY_ATTEMPTED=1
  validate_tsid_identity "$OLD_TSID_DC_ID" "$OLD_TSID_NODE_ID" "$OLD_TSID_DC_BITS" \
    || { echo "缺少可信旧 TSID 身份，拒绝自动恢复" >&2; return 1; }
  stopped_release_resumable "$OLD_DIR" \
    || { echo "恢复点守卫拒绝拉起 $OLD_DIR；先按上方提示处置（resume/三点核对）再重试" >&2; return 1; }

  log "自动恢复 Nginx 当前指向的原节点 (port=$OLD_PORT)..."
  ssh_exec "
    cd '$OLD_DIR'
    $PROD_ENV_LOAD
    if [ -f '$OLD_DIR/etc/plugin_trusted_ed25519.pub' ] \
       && find '$OLD_DIR/etc/plugin_trusted_ed25519.pub' -prune -size 32c | grep -q .; then
      export IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES='$OLD_DIR/etc/plugin_trusted_ed25519.pub'
    fi
    IMBOY_TSID_DC_ID='$OLD_TSID_DC_ID' IMBOY_TSID_NODE_ID='$OLD_TSID_NODE_ID' IMBOY_TSID_DC_BITS='$OLD_TSID_DC_BITS' IMBOYENV=pro IMBOY_AUTO_MIGRATE=false HTTP_PORT='$OLD_PORT' IMBOY_HTTP_PORT='$OLD_PORT' ./bin/imboy daemon || true
  " || true
  if wait_for_health_status "$OLD_PORT" && [ "$(find_running_release_for_port "$OLD_PORT")" = "$OLD_DIR" ]; then
    OLD_NODE_STOPPED=0
    ok "原节点已恢复且 /healthz 正常，Nginx 未切流"
    return 0
  fi

  echo "✗ 自动恢复原节点失败，服务仍可能不可用: $OLD_DIR (port=$OLD_PORT)" >&2
  return 1
}

# =============================================================================
# Expand 迁移：切流前先补齐新代码必需的可空列
#
# 本轮 00000064 为纯 expand：只给 msg_store 增加可空 sender_did 列，旧节点
# 不会受影响，新节点却会在归档读写 SQL 中直接引用它。不能把它留到切流之后
# 的全量迁移阶段，否则新节点会先接流量再因 schema 不完整报错。
#
# 这里只执行显式列出的、经过发布评审确认的 expand SQL；完整迁移仍在切流后
# 由 db migrate 执行并登记版本。这样不会把未知的 contract 迁移整体提前。
# =============================================================================
probe_boundary_schema() {
  local structure_ready

  structure_ready="$(ssh_capture "docker exec '$DB_CONTAINER' psql -Atq -U '$DB_USER' -d '$DB_NAME' -c \"SELECT CASE WHEN to_regclass('public.schema_migrations') IS NOT NULL AND EXISTS (SELECT 1 FROM public.schema_migrations WHERE version >= 112 AND dirty = false) AND to_regclass('public.msg_c2g_recipient_snapshot') IS NOT NULL AND to_regclass('public.msg_c2g_request_ledger') IS NOT NULL AND $E2EE_ATTESTATION_SCHEMA_PREDICATE AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_store_staging' AND column_name='type') AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_store_staging' AND column_name='to_id') AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_store_staging' AND column_name='conv_seq') AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_store_staging' AND column_name='payload') AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_c2g_timeline' AND column_name='conv_seq') AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_c2g' AND column_name='sender_did') AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_c2g_request_ledger' AND column_name='request_hash' AND is_nullable='NO') AND (SELECT count(*) FROM pg_constraint WHERE conrelid=to_regclass('public.msg_c2g_recipient_snapshot') AND conname IN ('chk_msg_c2g_recipient_snapshot_msg_id','chk_msg_c2g_recipient_snapshot_size','chk_msg_c2g_recipient_snapshot_shape','chk_msg_c2g_recipient_snapshot_positive')) = 4 AND (SELECT count(*) FROM pg_constraint WHERE conrelid=to_regclass('public.msg_c2g_request_ledger') AND conname IN ('chk_msg_c2g_request_ledger_msg_id','chk_msg_c2g_request_ledger_hash')) = 2 THEN 1 ELSE 0 END\"")" || return

  case "$structure_ready" in
    0) printf '%s\n' 0; return 0 ;;
    1) ;;
    *) printf '%s\n' "$structure_ready"; return 0 ;;
  esac

  ssh_capture "docker exec '$DB_CONTAINER' psql -Atq -U '$DB_USER' -d '$DB_NAME' -c \"SELECT CASE WHEN NOT EXISTS (SELECT 1 FROM public.msg_store_staging s WHERE s.type='c2g' AND (s.to_id IS NULL OR s.conv_seq IS NULL OR s.conv_seq < 1 OR jsonb_typeof(s.payload) IS DISTINCT FROM 'object' OR pg_input_is_valid(s.payload ->> 'to', 'bigint') IS NOT TRUE OR (s.payload ->> 'to')::bigint IS DISTINCT FROM s.to_id)) THEN 1 ELSE 0 END\""
}

probe_boundary_dirty() {
  ssh_capture "docker exec '$DB_CONTAINER' psql -Atq -U '$DB_USER' -d '$DB_NAME' -c \"SELECT CASE WHEN to_regclass('public.schema_migrations') IS NOT NULL AND EXISTS (SELECT 1 FROM public.schema_migrations WHERE version IN (108,109,110,111,112) AND dirty = true) THEN 1 ELSE 0 END\""
}

# grep -q can close a pipeline early and turn a match into SIGPIPE under pipefail.
expand_list_contains() {
  local wanted=$1 item
  shift
  for item in "$@"; do
    [ "$item" != "$wanted" ] || return 0
  done
  return 1
}

run_expand_migrations() {
  local migration
  local required
  local remote_file
  local boundary_ready
  local boundary_dirty
  local required_status
  local applied
  local -a migrations=()
  local -a filtered_migrations=()

  if [ -z "$EXPAND_MIGRATIONS" ]; then
    # 自动模式：不做 psql 直跑。schema 升级统一由切流后的
    # `make ctl ARGS='db migrate'`（erlang_migrate）按台账自动判断并登记。
    # 此处仅保留 boundary 护航门：release 携带 boundary 文件而台账未登记时，
    # 禁止静默绕过受控 expand 时序，要求显式配置清单。
    [ -n "$DB_CONTAINER" ] || fail "expand 自动模式需要 IMBOY_DEPLOY_DB_CONTAINER"
    [ -n "$DB_NAME" ] || fail "expand 自动模式需要 IMBOY_DEPLOY_DB_NAME"
    [ -n "$DB_USER" ] || fail "expand 自动模式需要 IMBOY_DEPLOY_DB_USER"
    applied="$(ssh_capture "docker exec '$DB_CONTAINER' psql -Atq -U '$DB_USER' -d '$DB_NAME' -c 'SELECT max(version) FROM schema_migrations WHERE dirty = false'")" \
      || fail "无法读取 schema_migrations 台账（表不存在或库不可达）；请显式配置 DEPLOY_EXPAND_MIGRATIONS"
    # erlang_migrate 是单行台账（DELETE 全部 + INSERT 当前版本）：version=N
    # 表示 1..N 全部已应用。判断 boundary 迁移是否已应用须比较版本大小，
    # 不能按多行台账逐行 grep——否则收敛后的台账（如单行 134）永远匹配
    # 不上历史迁移号（如 64），守门必误报。
    for required in \
      00000064_msg_store_sender_did.up.sql \
      00000108_group_attachment_anchor.up.sql \
      00000109_c2g_timeline_generation_boundary.up.sql \
      00000111_c2g_request_recipient_boundary.up.sql \
      00000112_e2ee_group_session_attestation.up.sql; do
      if ssh_exec "test -f '$PROJECT_DIR/priv/migrations/$required'" \
         && [ "${applied:-0}" -lt "$((10#${required%%_*}))" ]; then
        fail "release 包含 boundary 迁移 $required 且台账版本（${applied:-无}）未达：请显式配置 DEPLOY_EXPAND_MIGRATIONS 走受控 expand 护航"
      fi
    done
    log "expand 自动模式：schema 升级由切流后 db migrate 统一执行（erlang_migrate 台账自动判断）"
    return 0
  fi

  if [ -n "$EXPAND_MIGRATIONS" ]; then
    read -r -a migrations <<< "$EXPAND_MIGRATIONS"
  fi
  for required in \
    00000064_msg_store_sender_did.up.sql \
    00000108_group_attachment_anchor.up.sql \
    00000109_c2g_timeline_generation_boundary.up.sql \
    00000111_c2g_request_recipient_boundary.up.sql \
    00000112_e2ee_group_session_attestation.up.sql; do
    if ssh_exec "test -f '$PROJECT_DIR/priv/migrations/$required'"; then
      required_status=0
    else
      required_status=$?
    fi
    case "$required_status" in
      0)
        if [ "$required" = 00000112_e2ee_group_session_attestation.up.sql ]; then
          BOUNDARY_SCHEMA_REQUIRED=1
        fi
        if [ "${#migrations[@]}" -eq 0 ] \
           || ! expand_list_contains "$required" "${migrations[@]}"; then
          # 清单未含时，台账已登记(dirty=false)视为历史已应用，放行
          if ! printf '%s\n' "${applied:-}" | grep -qx "$((10#${required%%_*}))"; then
            fail "release 包含必需的 expand 迁移但清单未配置且台账未登记: $required"
          fi
        fi
        ;;
      1) ;;
      *) fail "无法探测必需的 expand 迁移文件: $required (status=$required_status)" ;;
    esac
  done
  [ "${#migrations[@]}" -gt 0 ] || fail "IMBOY_DEPLOY_EXPAND_MIGRATIONS 为空"
  [ -n "$DB_CONTAINER" ] || fail "执行 expand 迁移需要 IMBOY_DEPLOY_DB_CONTAINER"
  [ -n "$DB_NAME" ] || fail "执行 expand 迁移需要 IMBOY_DEPLOY_DB_NAME"
  [ -n "$DB_USER" ] || fail "执行 expand 迁移需要 IMBOY_DEPLOY_DB_USER"

  for migration in "${migrations[@]}"; do
    [[ "$migration" =~ ^[a-zA-Z0-9._-]+\.up\.sql$ ]] \
      || fail "expand 迁移文件名非法: $migration"
    remote_file="$PROJECT_DIR/priv/migrations/$migration"
    ssh_exec "test -s '$remote_file'" \
      || fail "远端缺少 expand 迁移文件: $remote_file"
  done

  # 109 首次启用时，新代码与旧 C2G staging 形状不兼容。只有迁移已正式登记、
  # schema/backlog 完整且成功切流 marker 存在，才允许继续滚动发布。
  if expand_list_contains '00000109_c2g_timeline_generation_boundary.up.sql' "${migrations[@]}"; then
    boundary_dirty="$(probe_boundary_dirty)" \
      || fail "无法探测 C2G boundary migration dirty 状态，拒绝继续"
    case "$boundary_dirty" in 0|1) ;; *) fail "C2G boundary migration dirty 探测返回异常，拒绝继续" ;; esac
    [ "$boundary_dirty" = 0 ] \
      || fail "C2G boundary schema_migrations version 108-112 存在 dirty=true；旧节点保持运行。请人工核查失败 SQL 与事务状态，完成受控恢复后重试；禁止直接 force/清 dirty"
    boundary_ready="$(probe_boundary_schema)" \
      || fail "无法探测 C2G boundary schema，拒绝继续"
    case "$boundary_ready" in 0|1) ;; *) fail "C2G boundary schema 探测返回异常，拒绝继续" ;; esac
    if [ "$boundary_ready" = 1 ] && ssh_exec "test -f '$BOUNDARY_CUTOVER_MARKER'"; then
      for migration in "${migrations[@]}"; do
        case "$migration" in
          00000108_group_attachment_anchor.up.sql|00000109_c2g_timeline_generation_boundary.up.sql|00000111_c2g_request_recipient_boundary.up.sql|00000112_e2ee_group_session_attestation.up.sql) ;;
          *) filtered_migrations+=("$migration") ;;
        esac
      done
      migrations=("${filtered_migrations[@]}")
    else
      BOUNDARY_CUTOVER_PENDING=1
      case "$SKIP_MIGRATE" in
        0) ;;
        *) fail "首次启用或恢复 C2G boundary 不允许 --no-migrate" ;;
      esac
      log "C2G boundary 尚未完成切流：先停止旧节点，消除 legacy staging 混写窗口"
      stop_old_node
      if [ "$boundary_ready" = 1 ]; then
        log "重新校验并修复 cutover 前产生的 legacy C2G backlog"
        ssh_exec "docker exec -i '$DB_CONTAINER' psql -1 -v ON_ERROR_STOP=1 -U '$DB_USER' -d '$DB_NAME' -f - < '$PROJECT_DIR/priv/migrations/00000111_c2g_request_recipient_boundary.up.sql'" \
          || fail "C2G boundary 恢复校验失败"
      else
        BOUNDARY_BOOTSTRAP=1
        START_AUTO_MIGRATE=true
        log "由新节点 boot migration 在接流量前原子应用并登记 108/109/110/111/112"
      fi
      return 0
    fi
  fi

  for migration in "${migrations[@]}"; do
    remote_file="$PROJECT_DIR/priv/migrations/$migration"
    log "执行切流前 expand 迁移: $migration"
    ssh_exec "docker exec -i '$DB_CONTAINER' psql -1 -v ON_ERROR_STOP=1 -U '$DB_USER' -d '$DB_NAME' -f - < '$remote_file'" \
      || fail "expand 迁移失败: $migration"
  done

  # 对本轮关键列做机器验证；不把 psql 输出带回日志，避免泄漏环境细节。
  if expand_list_contains '00000064_msg_store_sender_did.up.sql' "${migrations[@]}"; then
    ssh_exec "docker exec '$DB_CONTAINER' psql -Atq -U '$DB_USER' -d '$DB_NAME' -c \"SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_store' AND column_name='sender_did'\" | grep -qx 1" \
      || fail "schema 验证失败：public.msg_store.sender_did 不存在"
    ok "schema 已确认：public.msg_store.sender_did"
  fi
  if expand_list_contains '00000108_group_attachment_anchor.up.sql' "${migrations[@]}"; then
    ssh_exec "docker exec '$DB_CONTAINER' psql -Atq -U '$DB_USER' -d '$DB_NAME' -c \"SELECT count(*) FROM information_schema.columns WHERE table_schema='public' AND table_name='attachment' AND column_name IN ('anchor_msg_id','anchor_conv_seq','group_file_id')\" | grep -qx 3" \
      || fail "schema 验证失败：attachment group anchor 列不完整"
    ok "schema 已确认：attachment group anchor"
  fi
  if expand_list_contains '00000109_c2g_timeline_generation_boundary.up.sql' "${migrations[@]}"; then
    ssh_exec "docker exec '$DB_CONTAINER' psql -Atq -U '$DB_USER' -d '$DB_NAME' -c \"SELECT CASE WHEN to_regclass('public.msg_c2g_recipient_snapshot') IS NOT NULL AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_c2g_timeline' AND column_name='conv_seq') AND EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name='msg_c2g' AND column_name='sender_did') THEN 1 ELSE 0 END\" | grep -qx 1" \
      || fail "schema 验证失败：C2G boundary schema 不完整"
    ok "schema 已确认：C2G request ledger + recipient snapshot + timeline conv_seq + sender_did"
  fi
  if expand_list_contains '00000112_e2ee_group_session_attestation.up.sql' "${migrations[@]}"; then
    ssh_exec "docker exec '$DB_CONTAINER' psql -Atq -U '$DB_USER' -d '$DB_NAME' -c \"SELECT CASE WHEN $E2EE_ATTESTATION_SCHEMA_PREDICATE THEN 1 ELSE 0 END\" | grep -qx 1" \
      || fail "schema 验证失败：E2EE group session attestation schema 不完整"
    ok "schema 已确认：E2EE group session attestation + member generation"
  fi
}

# =============================================================================
# 0️⃣ 回滚模式 / Rollback mode（C-52）
#
# 蓝绿部署的价值一半在"能快速切回去"，而此前脚本**没有任何回滚入口** ——
# 出事时只能手工 sed nginx 配置，正是最不该手工操作的时刻。
#
# 回滚只做一件事：把 nginx 切回另一色，并在切之前**确认那一色真的健康**。
# ⚠️ 它**不回滚数据库迁移**。迁移已应用的 schema 变更无法靠切流撤销，
#   这也是 expand/contract 纪律不可省的原因（见 7️⃣ 的说明）。
#   只有 --no-migrate 的外层编排会保留旧节点；正常完整迁移为避免既有 WebSocket
#   继续运行旧代码，会在迁移前停止旧节点，此时回滚需先人工确认 schema 兼容性。
# =============================================================================
phase "部署互斥"
acquire_deploy_lock
phase "状态检查与旧槽清理"
if [ "$ROLLBACK" -eq 0 ]; then
  CANDIDATE_TIMEOUT_MODE="$(ssh_capture '
    : imboy-candidate-timeout-preflight
    if timeout --version 2>/dev/null | grep -Fq "GNU coreutils"; then
      timeout --foreground -k 1 2 /bin/true && printf "%s\n" gnu
    elif timeout --help 2>&1 | grep -Fq BusyBox; then
      timeout -k 1 2 /bin/true && printf "%s\n" busybox
    else
      exit 2
    fi
  ')" || fail "远端未通过有界候选启动预检（需要 GNU 或 BusyBox timeout -k），不启动或停止节点"
  case "$CANDIDATE_TIMEOUT_MODE" in
    gnu|busybox) ;;
    *) fail "远端未给出可信启动超时实现，未启动或停止节点" ;;
  esac
fi

UPGRADE_MARKER="$PROJECT_DIR/.imboy-offline-upgrade"
UPGRADE_KEY="$RELEASE_DIR $SOURCE_HEAD $DB_CONTAINER $DB_NAME $DB_USER $PROD_ENV_FILE $BLUE_PORT $GREEN_PORT $NGINX_CONF"
if ! upgrade_state="$(ssh_capture ": imboy-offline-state; exec 8>'$UPGRADE_MARKER.lock'; flock -n 8 || exit 1
  if [ -e '$UPGRADE_MARKER' ]; then test -s '$UPGRADE_MARKER' && cat '$UPGRADE_MARKER'; fi")"; then
  fail "无法读取维护升级状态"
fi
if [ -n "$upgrade_state" ]; then
  [ "$OFFLINE_UPGRADE" -eq 1 ] && [[ "$upgrade_state" == "$UPGRADE_KEY "* ]] \
    || fail "维护升级尚未完成；请恢复同一候选的 api --offline 发布"
  UPGRADE_FROM_PORT="${upgrade_state#"$UPGRADE_KEY "}"
  [[ "$UPGRADE_FROM_PORT" =~ ^[0-9]+$ ]] || fail "维护状态中的原活动端口无效"
  UPGRADE_PENDING=1
fi

offline_upgrade_db() {
  local remote
  remote=$(cat "$SCRIPT_DIR/lib/offline_migrate.sh") || return 1
  check_deploy_lock || return 1
  ssh -n "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" \
    "IMBOY_OFFLINE_CANDIDATE='$RELEASE_DIR' IMBOY_OFFLINE_PHASE='$1' IMBOY_OFFLINE_KEY='$UPGRADE_KEY $UPGRADE_FROM_PORT' \
    bash -c '${remote//\'/\'\\\'\'}' -- '$PROJECT_DIR' '$VSN' '$SOURCE_HEAD' '$PROD_ENV_FILE' \
    '$DB_CONTAINER' '$DB_NAME' '$DB_USER' 0 '$BLUE_PORT' '$GREEN_PORT' '$LEGACY_PORT'"
}

candidate_release_binding() {
  local dir=$1 attempt=${2:-}
  safe_release_dir "$dir" || return 2
  if [ -n "$attempt" ]; then
    [[ "$attempt" =~ ^[0-9]+-[0-9]+-[0-9]+$ ]] || return 2
  fi
  ssh_capture "
    : imboy-candidate-binding
    set -eu
    $(slot_binding_script)
    binding=\$(release_token '$dir' '$SOURCE_HEAD' '$NODE_NAME')
    if [ -n '$attempt' ]; then
      marker='$dir/log/deploy-attempt-$attempt'
      [ -f \"\$marker\" ] && [ ! -L \"\$marker\" ] \\
        && [ \"\$(cat -- \"\$marker\")\" = \"\$binding\" ] || exit 2
    fi
    printf '%s\n' \"\$binding\"
  "
}

# 使用与 daemon 相同的远端环境验证实际 relx 输入；拒绝旧环境指向其他槽的
# vm.args / sys.config 或通过 ERL_* 改写名称、配置。条件检查不回传运行环境内容。
release_effective_inputs_check() {
  local dir=$1
  cat <<REMOTE
    set -- '$dir'/releases/*/vm.args
    [ "\$#" -eq 1 ] || exit 2
    args="\$1"
    cfg="\${args%/*}/sys.config"
    [ -f "\$args" ] && [ "\$(readlink -f -- "\$args")" = "\$args" ] || exit 2
    [ -f "\$cfg" ] && [ "\$(readlink -f -- "\$cfg")" = "\$cfg" ] || exit 2
    [ -z "\${VMARGS_PATH:-}" ] || [ "\$VMARGS_PATH" = "\$args" ] || exit 2
    [ -z "\${RELX_CONFIG_PATH:-}" ] || [ "\$RELX_CONFIG_PATH" = "\$cfg" ] || exit 2
    if printf '%s\n' "\${ERL_AFLAGS:-} \${ERL_FLAGS:-} \${ERL_ZFLAGS:-}" \
        | grep -Eq '(^|[[:space:]])-(s?name|args_file|config)([[:space:]]|$)'; then exit 2; fi
REMOTE
}

require_release_runtime_inputs() {
  local dir=$1
  safe_release_dir "$dir" || return 2
  ssh_exec "
    : imboy-release-effective-runtime
    set -eu
    { $PROD_ENV_LOAD; } >/dev/null 2>&1
    $(release_effective_inputs_check "$dir")
  "
}

start_candidate() {
  local port=$1 identity_env=$2 timeout_args="" rc
  case "$CANDIDATE_TIMEOUT_MODE" in
    gnu) timeout_args=--foreground ;;
    busybox) ;; # BusyBox timeout signals only the exec'd launcher PID.
    *) fail "候选启动超时预检未通过" ;;
  esac
  CANDIDATE_BOUND_SHA="$(candidate_release_binding "$RELEASE_DIR")" || fail "无法证明安装候选归属，拒绝启动"
  [[ "$CANDIDATE_BOUND_SHA" =~ ^[0-9a-f]{64}$ ]] || fail "候选安装指纹不可判定，拒绝启动"
  CANDIDATE_BOUND_DIR="$RELEASE_DIR"
  CANDIDATE_BOUND_PORT="$port"
  CANDIDATE_LAUNCH_ID="$$-$RANDOM-$RANDOM"
  CANDIDATE_STARTED=1
  if ssh_exec "
    : imboy-bounded-launch
    set -eu
    $(slot_binding_script)
    test \"\$(release_token '$RELEASE_DIR' '$SOURCE_HEAD' '$NODE_NAME')\" = '$CANDIDATE_BOUND_SHA'
    listeners=\$(ss -tlnH 'sport = :$port')
    test -z \"\$listeners\"
    cd '$RELEASE_DIR'
    test ! -L log
    mkdir -p log
    umask 077
    launch_log=\$(mktemp 'log/deploy-launch.XXXXXX')
    printf '候选启动日志: %s/%s\n' '$RELEASE_DIR' \"\$launch_log\"
    { $PROD_ENV_LOAD; } >/dev/null 2>&1
    $(release_effective_inputs_check "$RELEASE_DIR")
    export VMARGS_PATH=\"\$args\" RELX_CONFIG_PATH=\"\$cfg\"
    ( set -C; printf '%s\n' '$CANDIDATE_BOUND_SHA' > 'log/deploy-attempt-$CANDIDATE_LAUNCH_ID' )
    IMBOYENV=pro IMBOY_AUTO_MIGRATE='$START_AUTO_MIGRATE' HTTP_PORT='$port' IMBOY_HTTP_PORT='$port' IMBOY_E2EE_MODE='$E2EE_MODE' IMBOY_FEATURE_E2EE='$FEATURE_E2EE' IMBOY_TEXTGUARD_MODE='$TEXTGUARD_MODE' IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES='$PLUGIN_TRUSTED_PUBLIC_KEY_REMOTE' $identity_env timeout $timeout_args -k 5 $HEALTH_TIMEOUT_SECS ./bin/imboy daemon </dev/null >\"\$launch_log\" 2>&1
  "; then
    return 0
  else
    rc=$?
    fail "候选 daemon 启动失败或超时 (rc=$rc，启动预算 ${HEALTH_TIMEOUT_SECS}s + 5s 回收宽限)；启动日志：$RELEASE_DIR/log/deploy-launch.*"
  fi
}

# C2G schema 4 reader admission. Candidate and old slot bindings come from
# the actual authenticated Journal peer, never the static healthz header.
# The dedicated setup must supply a trusted local admin node, pre-provision
# per-release independent identities, and have exactly the declared old/new
# Backend slots. No manual feature-flag override is accepted.
reader_digest() {
  if command -v sha256sum >/dev/null 2>&1; then sha256sum | awk '{print $1}'
  else shasum -a 256 | awk '{print $1}'
  fi
}

reader_probe() {
  local node=$1 dir=${2:-$RELEASE_DIR}
  [[ "$node" =~ ^[a-zA-Z0-9_-]+@127\.0\.0\.1$ ]] || return 1
  safe_release_dir "$dir" || return 1
  ssh_capture "cd '$dir' && IMBOY_CTL_NODE='$node' IMBOY_CTL_COOKIE='$COOKIE' escript bin/imboy_ctl db c2g-reader-probe"
}

reader_inventory() {
  [ -n "$READER_ADMIN_NODE" ] || return 1
  ssh_capture "cd '$RELEASE_DIR' && IMBOY_CTL_NODE='$READER_ADMIN_NODE' IMBOY_CTL_COOKIE='$READER_ADMIN_COOKIE' escript bin/imboy_ctl db c2g-reader-inventory"
}

snapshot_old_reader() {
  [ -n "${ACTIVE_NODE_FULL:-}" ] && [ "$OLD_NODE_STOPPED" -eq 0 ] || return 0
  local probe inv phase epoch cohort allowed observed retired admission
  probe="$(reader_probe "$ACTIVE_NODE_FULL")" || fail "不能证明当前运行 Backend 的真实读端身份"
  case "$probe" in
    C2G_READER_MODE=local) READER_OLD_MODE=local; return 0 ;;
    C2G_READER_MODE=legacy_remote)
      READER_OLD_MODE=remote
      inv="$(reader_inventory)" || fail "缺独立 Journal 可信 ctl 或读端清单，旧流量保持"
      IFS='|' read -r phase epoch cohort allowed observed retired <<< "${inv#C2G_READER_INVENTORY=}"
      [[ "$inv" == C2G_READER_INVENTORY=* && "$phase" = legacy && "$observed" =~ ^[0-9a-f]{64}$ ]] \
        || fail "旧 TLS 读端不是唯一已观测身份，拒绝首轮 floor"
      READER_OLD_FP="$observed"
      READER_OLD_DIGEST="$(printf '%s' "$ACTIVE_SOURCE_HEAD|$ACTIVE_NODE_FULL|$ACTIVE_DIR" | reader_digest)"
      READER_OLD_LEDGER="$(printf '%s' "$inv" | reader_digest)"
      ;;
    C2G_READER_BINDING=*)
      READER_OLD_MODE=remote
      IFS='|' read -r READER_OLD_FP READER_OLD_DIGEST admission <<< "${probe#C2G_READER_BINDING=}"
      [[ "$READER_OLD_FP" =~ ^[0-9a-f]{64}$ && "$READER_OLD_DIGEST" =~ ^[0-9a-f]{64}$ && "$admission" =~ ^active:[1-9][0-9]*$ ]] \
        || fail "不能证明现有远端读端兼容已持久 floor"
      # The V68 release's legacy inventory command refuses schema5; check
      # durable floor before any offline stop, expand, rekey or rollback work.
      inv="$(reader_inventory)" || fail "旧远端读端持久 floor 未证或为 V68；拒绝自动发布"
      IFS='|' read -r phase epoch cohort allowed observed retired <<< "${inv#C2G_READER_INVENTORY=}"
      [[ "$inv" == C2G_READER_INVENTORY=* && "$phase" = active && "$admission" = "active:$epoch" &&
         ",$cohort," == *",$READER_OLD_FP,"* ]] || fail "旧远端读端不属于当前 V4 cohort"
      READER_OLD_LEDGER="$(printf '%s' "$inv" | reader_digest)"
      ;;
    *) fail "当前 Backend 读端身份未知" ;;
  esac
}

# Offline rekey/resume may occur before the ordinary later reader snapshot.
# Bind an actual pre-stop legacy/V4 snapshot to this exact old release and
# candidate; persist only AFTER the verified stop. A missing or stale proof
# cannot be manufactured from a stopped node or incomplete transaction.
offline_reader_binding() {
  printf '%s' "offline-reader-v1|$SOURCE_HEAD|$NODE_NAME@$NODE_HOST|$RELEASE_DIR|${ACTIVE_SOURCE_HEAD:-}|${ACTIVE_NODE_FULL:-}|${ACTIVE_DIR:-}|$OLD_PORT|${UPGRADE_FROM_PORT:-}|$JOURNAL_DATA_DIR|$UPGRADE_KEY" | reader_digest
}

offline_reader_proof() {
  local action=$1 proof binding mode fp digest ledger inv extra captured
  [ "$OFFLINE_UPGRADE" -eq 1 ] || return 0
  [ -n "${ACTIVE_NODE_FULL:-}" ] || {
    [ "$CURRENT_COLOR" = none ] && [ "$UPGRADE_PENDING" -eq 0 ] && return 0
    fail "旧活动 reader 身份未知，拒绝离线恢复"
  }
  binding="$(offline_reader_binding)" || fail "离线 reader 归属摘要无法计算"
  [[ "$binding" =~ ^[0-9a-f]{64}$ ]] || fail "离线 reader 归属摘要异常"
  case "$action" in
    before)
      if [ "$OLD_NODE_STOPPED" -eq 0 ]; then
        snapshot_old_reader
        # A previous pre-stop attempt is not proof that a later stop occurred.
        ssh_exec ": imboy-offline-reader-proof-clear; rm -f -- '$UPGRADE_MARKER.reader-floor-v4'" \
          || fail "无法清除旧离线 reader 证明"
      else
        captured="$(ssh_capture ": imboy-offline-reader-proof-read; set -eu
          f='$UPGRADE_MARKER.reader-floor-v4'; test -f \"\$f\" && test ! -L \"\$f\"
          test \"\$(stat -c %a \"\$f\")\" = 600; cat \"\$f\"")" \
          || fail "活动旧节点已停且无精确 reader 证明；拒绝离线恢复，走显式 V68 控制器"
        IFS='|' read -r proof mode fp digest ledger extra <<< "$captured"
        [[ "$captured" != *$'\n'* && "$proof" = "$binding" && -z "${extra:-}" ]] \
          || fail "离线 reader 证明不匹配当前候选与旧 release；拒绝恢复"
        case "$mode" in
          local) [[ "$fp" = - && "$digest" = - && "$ledger" = - ]] || fail "离线本地 reader 证明异常"
            READER_OLD_MODE=local ;;
          remote) [[ "$fp" =~ ^[0-9a-f]{64}$ && "$digest" =~ ^[0-9a-f]{64}$ && "$ledger" =~ ^[0-9a-f]{64}$ ]] || fail "离线远端 reader 证明异常"
            # Revalidate durable remote V4/legacy inventory: unrelated floor
            # advancement while Backend was down must not be ignored.
            inv="$(reader_inventory)" || fail "离线期间独立 Journal floor 已变化或不可证"
            [ "$(printf '%s' "$inv" | reader_digest)" = "$ledger" ] || fail "离线期间独立 Journal reader 清单已变化"
            READER_OLD_MODE=remote; READER_OLD_FP="$fp"; READER_OLD_DIGEST="$digest"; READER_OLD_LEDGER="$ledger" ;;
          *) fail "离线 reader 证明类型未知" ;;
        esac
      fi
      ;;
    stopped)
      [ "$OLD_NODE_STOPPED" -eq 1 ] || fail "未证旧 writer 停止，禁止落 reader 证明"
      case "$READER_OLD_MODE" in
        local) fp=-;digest=-;ledger=- ;;
        remote) fp="$READER_OLD_FP";digest="$READER_OLD_DIGEST";ledger="${READER_OLD_LEDGER:-}";
          [[ "$fp" =~ ^[0-9a-f]{64}$ && "$digest" =~ ^[0-9a-f]{64}$ && "$ledger" =~ ^[0-9a-f]{64}$ ]] || fail "远端 reader 证明异常" ;;
        *) fail "旧 reader 未获实际核验" ;;
      esac
      # Candidate/old release binding, exact validated observation and
      # stopped-only write, under existing deploy lock. No credential stored.
      ssh_exec ": imboy-offline-reader-proof-write; set -eu; umask 077
        f='$UPGRADE_MARKER.reader-floor-v4'; tmp=\$(mktemp \"\$f.XXXXXX\")
        trap 'rm -f -- \"\$tmp\"' EXIT
        printf '%s\n' '$binding|$READER_OLD_MODE|$fp|$digest|$ledger' > \"\$tmp\"
        chmod 600 \"\$tmp\"; mv -f -- \"\$tmp\" \"\$f\"" \
        || fail "无法保存已停止旧 writer 的 reader 证明；拒绝重签/迁移"
      ;;
    *) fail "未知离线 reader 证明动作" ;;
  esac
}

reader_transition() {
  local action=$1 proof result old_args="" i
  [[ "$READER_NEW_FP" =~ ^[0-9a-f]{64}$ && "$READER_NEW_DIGEST" =~ ^[0-9a-f]{64}$ ]] || return 1
  [ -n "$READER_ADMIN_NODE" ] || return 1
  if [ -n "$READER_OLD_FP" ]; then
    [[ "$READER_OLD_FP" =~ ^[0-9a-f]{64}$ && "$READER_OLD_DIGEST" =~ ^[0-9a-f]{64}$ \
      && "$ACTIVE_NODE_FULL" =~ ^[a-zA-Z0-9_-]+@127\.0\.0\.1$ ]] || return 1
    old_args="--old-node '$ACTIVE_NODE_FULL' --old-fingerprint '$READER_OLD_FP' --old-digest '$READER_OLD_DIGEST'"
  fi
  proof="$(printf '%s' "$action|$SOURCE_HEAD|$NODE_NAME@$NODE_HOST|$CANDIDATE_BOUND_SHA|${ACTIVE_NODE_FULL:-}|$READER_OLD_FP|$READER_NEW_FP|$OLD_NODE_STOPPED|$TRAFFIC_SWITCHED" | reader_digest)"
  [[ "$proof" =~ ^[0-9a-f]{64}$ ]] || return 1
  # Only an explicit in-flight refusal may be retried. An ambiguous RPC
  # outcome must not be converted into a fresh transition.
  for i in 1 2 3 4 5 6 7 8 9 10; do
    if result="$(ssh_capture "cd '$RELEASE_DIR' && IMBOY_CTL_NODE='$READER_ADMIN_NODE' IMBOY_CTL_COOKIE='$READER_ADMIN_COOKIE' IMBOY_C2G_READER_BACKEND_COOKIE='$COOKIE' escript bin/imboy_ctl db c2g-reader-transition --action '$action' --candidate-node '$NODE_NAME@$NODE_HOST' $old_args --drain-digest '$proof'" 2>&1)"; then
      [[ "$result" =~ ^C2G_READER_FLOOR=COMMITTED\|[1-9][0-9]*\|[0-9a-f]{64}$ ]] && return 0
      return 1
    fi
    [[ "$result" == *"in-flight Journal operations still exist"* ]] || return 1
    sleep 1
  done
  return 1
}

prepare_candidate_reader() {
  local probe admission i inv phase epoch cohort allowed observed retired
  for i in 1 2 3 4 5 6 7 8 9 10; do
    if probe="$(reader_probe "$NODE_NAME@$NODE_HOST")"; then break; fi
    sleep 1
  done
  [ -n "${probe:-}" ] || fail "候选读端身份不可判定"
  if [ "$probe" = C2G_READER_MODE=local ]; then
    [ "$READER_OLD_MODE" != remote ] || fail "不允许从远端读端静默降级到本地模式"
    return 0
  fi
  [[ "$probe" == C2G_READER_BINDING=* ]] || fail "候选缺真实 reader binding"
  IFS='|' read -r READER_NEW_FP READER_NEW_DIGEST admission <<< "${probe#C2G_READER_BINDING=}"
  [[ "$READER_NEW_FP" =~ ^[0-9a-f]{64}$ && "$READER_NEW_DIGEST" =~ ^[0-9a-f]{64}$ ]] \
    || fail "候选 reader binding 形态错误"
  [ -n "$READER_ADMIN_NODE" ] || fail "缺少独立 Journal 本机 ctl 身份"
  [ "$SKIP_MIGRATE" -eq 0 ] || fail "remote schema4 发布要求排空旧 slot，不支持 --no-migrate"
  if [ -n "${OLD_PORT:-}" ]; then
    [[ "$READER_OLD_MODE" = remote && "$READER_OLD_FP" =~ ^[0-9a-f]{64}$ && "$READER_OLD_FP" != "$READER_NEW_FP" ]] \
      || fail "旧槽未知或与候选共享 TLS 身份，不能开放 schema4"
  fi
  # Before a compatible_add, /readyz need not be up yet because the new
  # identity has not been admitted. Bind the actual process and immutable
  # installed release without using a degraded health status as readiness.
  [ "$(find_running_release_for_port "$APP_PORT")" = "$RELEASE_DIR" ] \
    && managed_release_identity "$RELEASE_DIR" "$SOURCE_HEAD" >/dev/null \
    || fail "候选 reader 运行制品归属未证"
  inv="$(reader_inventory)" || fail "独立 Journal 读端清单不可达"
  IFS='|' read -r phase epoch cohort allowed observed retired <<< "${inv#C2G_READER_INVENTORY=}"
  case "$admission:$phase" in
    legacy:legacy) READER_INITIAL=legacy ;;
    inactive:*:active)
      [ -n "$READER_OLD_FP" ] || fail "缺已兼容旧槽，拒绝 cohort add"
      reader_transition compatible_add || fail "兼容读端 cohort add 失败，旧流量保留"
      READER_INITIAL=active
      ;;
    active:*:active)
      # Same candidate after an already committed add. Verify exact two
      # members; never quietly reuse a different admitted artifact.
      [[ "$cohort" = "$READER_OLD_FP,$READER_NEW_FP" || "$cohort" = "$READER_NEW_FP,$READER_OLD_FP" ]] \
        || fail "已准入 cohort 与本次蓝绿身份不一致"
      READER_INITIAL=active
      ;;
    *) fail "候选 reader admission 与持久 floor 不一致" ;;
  esac
}

finalize_candidate_reader() {
  [ -n "$READER_INITIAL" ] || return 0
  if [ -n "${OLD_PORT:-}" ]; then
    [ "$OLD_NODE_STOPPED" -eq 1 ] && wait_for_port_closed "$OLD_PORT" \
      || fail "旧槽进程与连接尚未排空，拒绝推进 reader floor"
  fi
  [ "$(probe_nginx_port)" = "$APP_PORT" ] \
    && require_running_release_identity "$APP_PORT" "$RELEASE_DIR" "$SOURCE_HEAD" \
    || fail "候选流量及真实节点归属未证，拒绝推进 reader floor"
  case "$READER_INITIAL" in
    legacy) reader_transition legacy_first || fail "初次 reader-floor 未通过，禁用 typed 写入" ;;
    active) reader_transition compatible_retire || fail "退役旧 reader 未通过" ;;
    *) fail "未知 reader floor 迁移状态" ;;
  esac
  local probe
  probe="$(reader_probe "$NODE_NAME@$NODE_HOST")" || fail "reader floor 后验身份不可达"
  [[ "$probe" =~ ^C2G_READER_BINDING=$READER_NEW_FP\|$READER_NEW_DIGEST\|active:[1-9][0-9]*$ ]] \
    || fail "reader floor 后验身份不符，禁止认定 schema4 已启用"
}

# 首次把含 Journal C2G 接管的版本上线到存量实例：C2G 没有懒激活，存量群在回填之前
# 发消息一律 unavailable（PG 健康时亦然）。--c2g-backfill 在候选就绪后、切流之前经
# 控制面入口给每个存量群写入接管围栏并激活（imboy_ctl db c2g-backfill）。
backfill_candidate_c2g() {
  log "存量群 C2G 接管回填 / Backfilling group cutover ownership..."
  ssh_exec "cd '$RELEASE_DIR' && IMBOY_CTL_NODE='${NODE_NAME}@${NODE_HOST}' IMBOY_CTL_COOKIE='${COOKIE}' escript bin/imboy_ctl db c2g-backfill" \
    || fail "存量群 C2G 接管回填失败，拒绝切流。"
}

check_candidate_pg30_pretraffic() {
  [ "$C2G_BACKFILL" -eq 0 ] || backfill_candidate_c2g
  # tenant_unavailable = 候选缺 {imboy, journal_lease_tenant}；pg_fence_missing = 存量群
  # 尚未回填（api 发布加 --c2g-backfill）。
  ssh_exec "cd '$RELEASE_DIR' && IMBOY_CTL_NODE='${NODE_NAME}@${NODE_HOST}' IMBOY_CTL_COOKIE='${COOKIE}' escript bin/imboy_ctl db pg30-pretraffic-check" \
    || fail "PG30 Ra 版本、表结构、权限或 C2G 接管覆盖检查失败，拒绝切流。"
}

# Journal 落盘成员身份绑定节点名（validate_boot_config.escript --node-name）：按守卫的判定行
# 给出处置。输入只有判定与节点名，这里不接触配置值；不是落盘身份类的失败就不产出文本。
journal_store_hint() {
  local out=$1 reason persisted candidate
  reason=$(printf '%s\n' "$out" | sed -nE 's/^BOOT_CONFIG=FAIL (journal_[a-z_]+)( .*)?$/\1/p' | head -1)
  [ -n "$reason" ] || return 0
  case "$reason" in
    journal_member_node_mismatch)
      persisted=$(printf '%s\n' "$out" | sed -nE 's/^BOOT_CONFIG=FAIL journal_member_node_mismatch persisted ([^ ]+) candidate .*/\1/p' | head -1)
      candidate=$(printf '%s\n' "$out" | sed -nE 's/^BOOT_CONFIG=FAIL journal_member_node_mismatch persisted [^ ]+ candidate ([^ ]+).*/\1/p' | head -1)
      cat <<EOF
  原因：Journal 数据目录的落盘成员属于节点 ${persisted:-?}，候选节点名是 ${candidate:-?}；换了名字
  就打不开既有存储，启动必崩。
  处置：保持该发布提交派生名不变。核查旧 release 的完整提交、实际节点及落盘成员；
  只有同宽且归属一致时才使用 api --offline 维护重签。同一提交重试不得伪造另一个节点名。
  不要删除或改名数据目录：里面有未归档的 WAL 与群接管归属。
EOF
      ;;
    journal_member_retention_mismatch)
      cat <<EOF
  原因：候选的 Journal 保留策略与落盘成员不一致，库同样以 ra_member_config_mismatch 拒启。
  处置：把判定行列出的键（required_consumers / max_pending_payload_bytes / snapshot_interval）
  恢复成数据目录落盘时的取值后重试；要改保留策略须先按 Journal 运维流程迁移数据目录。
EOF
      ;;
    journal_rekey_txn_incomplete)
      cat <<EOF
  原因：Journal 数据目录里有未完成的重签事务（rekey-txn 残留：锁/备份/未完成清单）。
  处置：用同一候选重试 api --offline，发布链会自动 resume 后重跑守卫；若遗留事务的目标
  节点名不是本候选，先人工核查 <journal_dir>/rekey-txn/（判定标准见重签工具文档），
  用 escript scripts/release/journal_node_rekey.escript resume <journal_dir> 收敛或按
  部署手册「重签中断」处置。未完成事务下启动路径一律拒绝。
EOF
      ;;
    journal_machine_version_release_unknown|journal_machine_version_release_invalid)
      cat <<EOF
  原因：候选 release 的 Journal 机器版本无法确定（$reason：机器版本 beam 缺失/加载失败/版本非整数）。
  处置：按发布流程重建/重装候选 release，确认 lib/imboy_journal-*/ebin/imboy_journal_wal_machine.beam
  存在且 version() 返回整数；禁止用 --release-machine-version 伪报版本绕过守卫。
EOF
      ;;
    journal_machine_version_override_mismatch|journal_machine_version_override_unverified)
      cat <<EOF
  原因：--release-machine-version 声明值与实际加载到的候选 release beam 版本不一致或无法核对（$reason）。
  处置：移除错误的版本覆盖输入，使用候选 release 自带 beam 的真实版本；禁止通过降级/伪报版本号绕过守卫。
EOF
      ;;
    journal_machine_version_on_disk_unknown|journal_machine_version_on_disk_none|journal_storage_format_*)
      cat <<EOF
  原因：Journal 落盘机器版本/持久化格式无法确定（$reason）——已有落盘成员但读不出机器版本、
  无任何版本信号，或 .imboy_journal_storage_format 标记缺失/非法/不可读；无法证明与候选兼容。
  处置：保留现场，不要删除或改名数据目录；按部署手册「Journal 数据目录与节点名 / 机器版本只升不降」
  核查数据目录可读性与格式标记后，按 Journal 运维流程处置。
EOF
      ;;
    journal_machine_version_ahead_of_release)
      cat <<EOF
  原因：落盘 Journal 有效机器版本高于候选 release 机器版本（$reason），低版本 release 打开高版本存储
  会状态冻结。升级必须使用机器版本 >= 落盘的候选 release；回滚必须走升级前备份恢复
  （rollback 会校验 <journal_dir>.preupgrade-* 清单并还原），禁止删除/改名数据目录绕过。
EOF
      ;;
    journal_member_*|journal_store_*|journal_identity_*|journal_node_name_invalid)
      cat <<EOF
  原因：Journal 数据目录的落盘成员身份无法核对（$reason），库同样会拒启。
  处置：保留现场，不要删除数据目录；按部署手册「Journal 数据目录与节点名」排查。
EOF
      ;;
  esac
}

# 续跑路径不经过上面的启动前门禁（候选 release 已装好、配置已校验过），但候选启动之前
# 同样要核对落盘成员身份：只读形态，不写任何东西。
journal_store_gate() {
  JOURNAL_STORE_OUT="$(ssh_capture "
    : imboy-journal-store-gate
    set -eu
    REL_VSN_DIR=\$(find '$RELEASE_DIR/releases' -maxdepth 1 -mindepth 1 -type d | sort -V | tail -1)
    command -v escript >/dev/null 2>&1 || { echo GUARD_NO_ESCRIPT; exit 1; }
    escript '$PROJECT_DIR/scripts/release/validate_boot_config.escript' --node-name '${NODE_NAME}@${NODE_HOST}' \
      --release-lib-dir '$RELEASE_DIR/lib' \
      \"\$REL_VSN_DIR/sys.config\" 2>&1 | grep -E '^(CONFIG_KEYS_|BOOT_CONFIG=|JOURNAL_STORE=|journal_machine_version=)' || true
  ")" || return 1
  [ -n "$JOURNAL_STORE_OUT" ] || return 1
  printf '%s\n' "$JOURNAL_STORE_OUT" | grep -q '^BOOT_CONFIG=PASS'
}

switch_nginx() {
  local from_port=$1 to_port=$2
  ssh_exec "
    : imboy-nginx-cutover
    set -eu
    if [ '$OFFLINE_UPGRADE' -eq 1 ]; then
      exec 8>'$UPGRADE_MARKER.lock'
      flock -n 8
      test \"\$(cat '$UPGRADE_MARKER')\" = '$UPGRADE_KEY $UPGRADE_FROM_PORT'
    fi
    HAD_ADMIN=0
    HAD_CS=0
    restore_configs() {
      cp '$NGINX_CONF'.bak '$NGINX_CONF'
      [ "\$HAD_ADMIN" -eq 0 ] || cp '$PRODADM_CONF'.bak '$PRODADM_CONF'
      [ "\$HAD_CS" -eq 0 ] || cp '$CS_NGINX_CONF'.bak '$CS_NGINX_CONF'
    }
    cp '$NGINX_CONF' '$NGINX_CONF'.bak
    if [ -f '$PRODADM_CONF' ]; then cp '$PRODADM_CONF' '$PRODADM_CONF'.bak; HAD_ADMIN=1; fi
    if [ -n '$CS_NGINX_CONF' ] && [ -f '$CS_NGINX_CONF' ]; then cp '$CS_NGINX_CONF' '$CS_NGINX_CONF'.bak; HAD_CS=1; fi
    sed -i 's|server 127.0.0.1:$from_port;|server 127.0.0.1:$to_port;|g' '$NGINX_CONF'
    grep -q 'server 127.0.0.1:$to_port;' '$NGINX_CONF' \
      && ! grep -q 'server 127.0.0.1:$from_port;' '$NGINX_CONF' \
      || { restore_configs; echo 'Nginx upstream 替换失败，已回滚 / replacement failed, rolled back' >&2; exit 1; }
    for CONF in '$PRODADM_CONF' '$CS_NGINX_CONF'; do
      [ -n \"\$CONF\" ] && [ -f \"\$CONF\" ] || continue
      grep -q 'http://127.0.0.1:$from_port;' \"\$CONF\" || continue
      sed -i 's|http://127.0.0.1:$from_port;|http://127.0.0.1:$to_port;|g' \"\$CONF\"
      grep -q 'http://127.0.0.1:$to_port;' \"\$CONF\" \
        && ! grep -q 'http://127.0.0.1:$from_port;' \"\$CONF\" \
        || { restore_configs; echo \"vhost upstream 替换失败: \$CONF\" >&2; exit 1; }
    done
    nginx -t || { restore_configs; exit 1; }
    nginx -s reload || {
      restore_configs
      nginx -t && nginx -s reload || true
      exit 1
    }
  "
}

release_health_contract() {
  local port=$1 header=$2 response status version
  # HTTP 503 may still carry the running code's projection contract.
  response=$(ssh_capture "curl --silent --show-error --max-time 4 -i http://127.0.0.1:$port/healthz") || return 1
  status=$(printf '%s\n' "$response" | awk 'NR == 1 && $1 ~ /^HTTP\// {print $2}')
  [[ "$status" == 200 || "$status" == 503 ]] || return 1
  version=$(printf '%s\n' "$response" | awk -v header="$header:" '
    /^\r?$/ {exit}
    tolower($1) == header {
      if (NF != 2) print "invalid"; else {gsub(/\r/, "", $2); print $2}
    }
  ')
  if [[ -z "$version" ]]; then
    [[ "$status" == 200 && "$response" == *'"status":"ok"'* ]] || return 1
    version=0
  fi
  [[ "$version" =~ ^[0-9]{1,4}$ ]] || return 1
  printf '%s\n' "$version"
}

# =============================================================================
# B-31 ②rollback 降版恢复：目标 release 的 Journal 机器版本低于当前落盘有效版本
# 时（升级后的回滚 = 机器版本降版，v58/v59 读不懂 v60 生效后的快照与升级条目，
# 直接拉起必然状态冻结），先恢复该 Journal 目录的升级前一致性备份再启动旧
# release；无可用备份时明确拒绝（journal_machine_downgrade_without_backup）。
# 返回 0 = 目标槽已恢复可用，主回滚流程继续（身份门/契约门/切流照走）；
# 返回 1 = 不适用（版本可并存/不可判定/缺件），由调用方按原语义 fail。
# 落盘有效版本判定口径与启动守卫同一（scripts/release/journal_machine_version.escript，
# 与 validate_boot_config.escript 落盘扫描同口径），且独立于落盘身份——身份此时
# 可能已重签为候选名，按身份走的启动守卫会先报节点差异，机器版本判定必须先行。
# =============================================================================
b31_rollback_restore() {
  local RB_DIR MV_REL MV_STORE JDIR BK VERIFY_OUT BASELINE BASELINE_CHECK BASELINE_POST BASELINE_REASON RA_EBIN
  RB_DIR="$(find_stopped_release_for_port "$RB_PORT")" || { echo "B38: 回滚目标不唯一、绑定不符或不可确认" >&2; return 1; }
  [ -n "$RB_DIR" ] || { echo "B31_ROLLBACK: 目标槽端口无已停 release 目录，无法做 Journal 降版恢复" >&2; return 1; }
  safe_release_dir "$RB_DIR" || { echo "B31_ROLLBACK: 目标 release 目录不符合安全模板: $RB_DIR" >&2; return 1; }
  managed_release_identity "$RB_DIR" >/dev/null || { echo "回滚目标 artifact 的原始提交与节点名不匹配" >&2; return 1; }
  ssh_exec "test -f '$PROJECT_DIR/scripts/release/journal_machine_version.escript'" \
    || { echo "B31_ROLLBACK: 机器版本探针缺失（远端 $PROJECT_DIR/scripts/release/）" >&2; return 1; }
  MV_REL="$(ssh_capture "escript '$PROJECT_DIR/scripts/release/journal_machine_version.escript' release '$RB_DIR' 2>/dev/null | sed -n 's/^RELEASE_MACHINE_VERSION=//p' | head -n 1" || true)"
  JDIR="$(ssh_capture "sed -n 's/.*{data_dir,[[:space:]]*\"\([^\"]*\)\".*/\1/p' '$RB_DIR'/releases/*/sys.config 2>/dev/null | head -n 1" || true)"
  [ -z "${JOURNAL_DATA_DIR:-}" ] || [ -z "$JDIR" ] || [ "$JDIR" = "$JOURNAL_DATA_DIR" ] \
    || { echo "B38: 回滚目标 Journal 目录与显式配置不一致" >&2; return 1; }
  [ -n "$JDIR" ] || JDIR="${JOURNAL_DATA_DIR:-}"
  [ -n "$JDIR" ] || { echo "B31_ROLLBACK: 无法确定 Journal 数据目录（目标 release sys.config 与 env 均未给出）" >&2; return 1; }
  MV_STORE="$(ssh_capture "escript '$PROJECT_DIR/scripts/release/journal_machine_version.escript' store '$JDIR' 2>/dev/null | sed -n 's/^JOURNAL_ON_DISK_VERSION=//p' | head -n 1" || true)"
  log "B31 降版判定: 目标 release 机器版本=${MV_REL:-unknown} 落盘有效版本=${MV_STORE:-unknown}（$JDIR）"
  case "${MV_STORE:-unknown}" in
    ''|*[!0-9]*)
      echo "B31_ROLLBACK: 落盘有效版本不可判定（${MV_STORE:-unknown}，无升级条目/快照信号或读取失败），拒绝降版恢复；禁止猜测" >&2
      return 1 ;;
  esac
  case "${MV_REL:-unknown}" in
    ''|*[!0-9]*)
      echo "B31_ROLLBACK: 目标 release 机器版本不可判定（${MV_REL:-unknown}，beam 缺失/加载失败/版本非整数），拒绝降版恢复；禁止猜测" >&2
      return 1 ;;
  esac
  if [ "$MV_STORE" -eq "$MV_REL" ]; then
    echo "B31_ROLLBACK: 目标 release 机器版本 $MV_REL 等于落盘版本 $MV_STORE：同版本回滚不执行降版备份恢复（走反向重签/既有蓝绿）" >&2
    return 1
  fi
  if [ "$MV_STORE" -lt "$MV_REL" ]; then
    echo "B31_ROLLBACK: 目标 release 机器版本 $MV_REL 高于落盘版本 $MV_STORE：无需降版恢复" >&2
    return 1
  fi
  # 最新升级前备份：<JDIR>.preupgrade-<ts>（清单 preupgrade-manifest.json 在目录内）。
  BK="$(ssh_capture "ls -dt '${JDIR}'.preupgrade-* 2>/dev/null | grep -v 'preupgrade-tmp\.' | head -n 1" || true)"
  BK="${BK%$'\r'}"
  [ -n "$BK" ] \
    || fail "B-31 回滚被拒：落盘 Journal 有效机器版本（$MV_STORE）高于目标 release（$MV_REL），journal_machine_downgrade_without_backup。
  v58/v59 无法读取 v60 生效后的快照与升级条目，直接拉起旧 release 必然状态冻结（写入只进日志、调用超时）。
  恢复必须使用升级前一致性备份（<journal_dir>.preupgrade-*，本次升级链未生成；禁止以删目录/换目录绕过——
  其中有未归档 WAL 与群接管归属）。数据丢失风险须人工评估后按 Journal 运维流程处置。"
  # S2：恢复前校验备份清单（fail-closed）——在任何停槽/换入之前执行，校验失败不中断现网。
  ssh_exec "test -d '$BK' && test ! -L '$BK'" \
    || fail "B-31 回滚被拒：升级前备份目录不存在、不可读或为符号链接（$BK），拒绝恢复。
  处置：保留现场，人工核查 <journal_dir>.preupgrade-* 目录与权限；禁止恢复未校验目录。"
  # S6：升级后写入守卫（停止当前槽/换入之前）。仅当升级后基线存在且当前 store 与
  # 基线逐文件一致（无新业务写入/存储未前进）才允许自动恢复升级前备份；基线缺失/
  # 损坏/不可判定或指纹变化一律默认拒绝（fail-closed），不停止当前槽、不换入、
  # 不产生 .postupgrade-*。
  ssh_exec "test -f '$PROJECT_DIR/scripts/release/journal_backup_manifest.escript'" \
    || fail "B-31 回滚被拒：journal_postupgrade_baseline_unverified——升级后基线/清单校验工具缺失（远端 $PROJECT_DIR/scripts/release/journal_backup_manifest.escript），拒绝自动恢复。
  恢复升级前备份可能静默丢失升级后已接受的写入；处置：保留现场，先备份/导出当前高版本 store，
  按 Journal 运维流程人工处置。"
  BASELINE="$(journal_baseline_path_for_backup "$JDIR" "$BK")" \
    || fail "B-31 回滚被拒：journal_postupgrade_baseline_missing——备份目录名无法关联升级后基线（$BK）；无法证明升级后无业务写入，拒绝自动恢复。
  恢复升级前备份可能静默丢失升级后已接受的写入；处置：保留现场，先备份/导出当前高版本 store，
  按 Journal 运维流程人工处置。"
  RA_EBIN="$(ssh_capture "ls -d '$RB_DIR'/lib/ra-*/ebin 2>/dev/null | sort -V | tail -1" || true)"
  BASELINE_CHECK="$(ssh_capture "escript '$PROJECT_DIR/scripts/release/journal_backup_manifest.escript' verify-baseline '$JDIR' '$BASELINE' '$RA_EBIN' 2>&1" || true)"
  case "$BASELINE_CHECK" in
    POSTUPGRADE_BASELINE=UNCHANGED*)
      ok "B-31 升级后基线一致（无新增业务写入）: $(printf '%s\n' "$BASELINE_CHECK" | grep '^POSTUPGRADE_BASELINE=UNCHANGED ' | head -n 1)"
      ;;
    POSTUPGRADE_BASELINE=CHANGED*)
      fail "B-31 回滚被拒：journal_postupgrade_writes_present——升级后 Journal 存储已前进/存在新的业务写入（$(printf '%s\n' "$BASELINE_CHECK" | grep '^POSTUPGRADE_BASELINE=CHANGED ' | head -n 1)）。
  恢复升级前备份会静默丢失升级后已接受的写入（msg/event/payload），默认拒绝自动恢复。
  恢复路径：保留现场与当前高版本 store；先为当前 v60 存储做一致性备份/导出，若确需回退必须由运维
  显式确认数据丢失或使用兼容当前 v60 存储格式的恢复/导出包，按 Journal 运维流程人工处置；
  不自动删除任何数据/备份。"
      ;;
    POSTUPGRADE_BASELINE=INVALID*)
      if printf '%s\n' "$BASELINE_CHECK" | grep -q 'reason=baseline_missing'; then
        BASELINE_REASON=journal_postupgrade_baseline_missing
      else
        BASELINE_REASON=journal_postupgrade_baseline_invalid
      fi
      fail "B-31 回滚被拒：$BASELINE_REASON——升级后基线缺失/损坏/不可判定（$(printf '%s\n' "$BASELINE_CHECK" | grep '^POSTUPGRADE_BASELINE=INVALID ' | head -n 1)）。
  无法证明升级后未接受新业务写入；恢复升级前备份可能静默丢失升级后写入（msg/event/payload），默认拒绝自动恢复。
  恢复路径：保留现场与当前高版本 store；先为当前 v60 存储做一致性备份/导出，若确需回退必须由运维
  显式确认数据丢失或使用兼容当前 v60 存储格式的恢复/导出包，按 Journal 运维流程人工处置；
  不自动删除任何数据/备份。"
      ;;
    *)
      fail "B-31 回滚被拒：journal_postupgrade_baseline_unverified——升级后基线校验未产出判定行（${BASELINE_CHECK:-无输出}）。
  无法证明升级后未接受新业务写入，默认拒绝自动恢复；处置：保留现场，先备份/导出当前高版本 store，
  按 Journal 运维流程人工处置。"
      ;;
  esac
  VERIFY_OUT="$(ssh_capture "escript '$PROJECT_DIR/scripts/release/journal_backup_manifest.escript' verify '$BK' '$JDIR' 2>&1" || true)"
  printf '%s\n' "${VERIFY_OUT:-}" | grep -q '^BACKUP_MANIFEST=OK ' \
    || fail "B-31 回滚被拒：升级前备份清单校验未通过（${VERIFY_OUT:-无输出}），拒绝恢复。
  判定：备份目录 $BK 须含可解析且完整的 preupgrade-manifest.json（file_count/total_bytes 与 entries
  一致，且逐文件 size/sha256 与备份目录实际内容一致）；缺失/损坏/内容变更一律拒绝（fail-closed）。
  处置：保留现场，人工核查备份目录与磁盘；不要手工修改清单或恢复未通过校验的目录。"
  ok "B-31 备份清单校验通过: $(printf '%s\n' "${VERIFY_OUT:-}" | grep '^BACKUP_MANIFEST=OK ' | head -n 1)"
  log "B31 降版恢复: 停当前槽节点 → 还原备份 $BK → 拉起 $RB_DIR"
  # 当前槽（候选）必须先停：Journal 目录被其占用且它是 writer；恢复点守卫与 TSID
  # 身份沿用恢复链同一判定，任何一步不过即拒绝，绝不半恢复。
  [ -n "$CUR_PORT" ] || { echo "B38: 缺少当前槽端口，拒绝恢复" >&2; return 1; }
  local CUR_DIR=""
  CUR_DIR="$(find_running_release_for_port "$CUR_PORT" 2>/dev/null || true)"
  [ -n "$CUR_DIR" ] && safe_release_dir "$CUR_DIR" && [ "$CUR_DIR" != "$RB_DIR" ] \
    || { echo "B38: 当前槽监听进程归属不明确或与目标相同，拒绝停止" >&2; return 1; }
  ssh_exec "listeners=\$(ss -tlnH \"sport = :$RB_PORT\") && test -z \"\$listeners\"" \
    || { echo "B38: 目标端口仍被占用，拒绝降版恢复" >&2; return 1; }
  [ "$(find_stopped_release_for_port "$RB_PORT")" = "$RB_DIR" ] || { echo "B38: 停机前目标槽归属已变化" >&2; return 1; }
  [ "$(find_running_release_for_port "$CUR_PORT")" = "$CUR_DIR" ] || return 1
  require_release_runtime_inputs "$RB_DIR" \
    || { echo "B31 回滚运行配置未绑定旧制品自身的 vm.args / sys.config" >&2; return 1; }
  log "B31 降版恢复: 停止当前槽 release $CUR_DIR (port=$CUR_PORT)"
  ssh_exec "command -v timeout >/dev/null 2>&1 && timeout 20s '$CUR_DIR/bin/imboy' stop" || true
  stop_release_processes "$CUR_DIR" \
    || { echo "B31_ROLLBACK: 当前槽 release 仍有残留进程，拒绝半恢复状态" >&2; return 1; }
  wait_for_port_closed "$CUR_PORT" \
    || { echo "B31_ROLLBACK: 当前槽端口 $CUR_PORT 未关闭，拒绝半恢复状态" >&2; return 1; }
  # S6 二次校验（关闭「预校验→停槽」之间的 TOCTOU 窗口）：当前槽已停止、store 静止后
  # 再核对一次基线；若期间仍有新业务写入落地则拒绝换入（当前高版本 store 保留，不恢复）。
  BASELINE_POST="$(ssh_capture "escript '$PROJECT_DIR/scripts/release/journal_backup_manifest.escript' verify-baseline '$JDIR' '$BASELINE' '$RA_EBIN' 2>&1" || true)"
  case "$BASELINE_POST" in
    POSTUPGRADE_BASELINE=UNCHANGED*)
      log "B31 停当前槽后基线复核一致：升级后无新业务写入"
      ;;
    POSTUPGRADE_BASELINE=CHANGED*)
      fail "B-31 回滚被拒：journal_postupgrade_writes_present——停止当前槽后发现升级后 Journal 存储再次前进/存在新业务写入（$(printf '%s\n' "$BASELINE_POST" | grep '^POSTUPGRADE_BASELINE=CHANGED ' | head -n 1)）。
  已拒绝换入升级前备份（未执行恢复、未产生 .postupgrade-*）；当前 store 保留，请人工核查后按 Journal 运维流程处置。"
      ;;
    *)
      fail "B-31 回滚被拒：journal_postupgrade_baseline_unverified——停止当前槽后升级后基线复核失败（${BASELINE_POST:-无输出}）；拒绝换入，当前 store 保留待人工处置。"
      ;;
  esac
  # 顺序说明：恢复点守卫必须在备份换入之后跑——换名升级后的落盘身份是候选名，
  # 目标 release（旧名）在换入前过不了身份门；备份还原正是把身份一并回退的操作。
  # 原子换入：v60 现场改名保留（.postupgrade-<ts>，供人工核查），备份顶替数据目录。
  RESTORE_OUT="$(ssh_capture "
    set -eu
    STAMP=\$(date -u +%Y%m%dT%H%M%SZ)
    POST='${JDIR}'.postupgrade-\$STAMP
    [ -e \"\$POST\" ] && { echo journal_restore=target_exists; exit 4; }
    mv -T -- '${JDIR}' \"\$POST\"
    mv -T -- '$BK' '${JDIR}'
    # 备份清单只属于 .preupgrade-* 目录；还原后不得留在现网数据目录内（否则下次备份
    # 扫描会把 preupgrade-manifest.json 当 store 成员/排除导致 count_mismatch）。
    rm -f -- '${JDIR}/preupgrade-manifest.json'
    echo \"journal_restore=ok backup='$BK' kept=\$POST\"
  " 2>/dev/null || true)"
  printf '%s\n' "${RESTORE_OUT:-}" | grep -q '^journal_restore=ok' \
    || fail "B-31 降版恢复失败：备份换入未完成（${RESTORE_OUT:-无输出}），保留现场待人工处置"
  ok "B-31 备份已还原: $(printf '%s\n' "$RESTORE_OUT" | grep '^journal_restore=')"
  # 换入后再过恢复点守卫（此时落盘身份已回到目标 release 的节点名）与 TSID 身份。
  stopped_release_resumable "$RB_DIR" \
    || { echo "B31_ROLLBACK: 恢复点守卫拒绝拉起 $RB_DIR（见上方判定）" >&2; return 1; }
  read_stopped_tsid_identity "$RB_DIR" \
    || { echo "B31_ROLLBACK: 目标 release 无可信 TSID 身份标记，拒绝启动" >&2; return 1; }
  validate_tsid_identity "$OLD_TSID_DC_ID" "$OLD_TSID_NODE_ID" "$OLD_TSID_DC_BITS" \
    || { echo "B31_ROLLBACK: TSID 身份校验失败，拒绝启动" >&2; return 1; }
  log "B31 启动旧 release (port=$RB_PORT)..."
  ssh_exec "
    cd '$RB_DIR'
    { $PROD_ENV_LOAD; } >/dev/null 2>&1
    $(release_effective_inputs_check "$RB_DIR")
    export VMARGS_PATH=\"\$args\" RELX_CONFIG_PATH=\"\$cfg\"
    if [ -f '$RB_DIR/etc/plugin_trusted_ed25519.pub' ] \
       && find '$RB_DIR/etc/plugin_trusted_ed25519.pub' -prune -size 32c | grep -q .; then
      export IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES='$RB_DIR/etc/plugin_trusted_ed25519.pub'
    fi
    IMBOY_TSID_DC_ID='$OLD_TSID_DC_ID' IMBOY_TSID_NODE_ID='$OLD_TSID_NODE_ID' IMBOY_TSID_DC_BITS='$OLD_TSID_DC_BITS' IMBOYENV=pro IMBOY_AUTO_MIGRATE=false HTTP_PORT='$RB_PORT' IMBOY_HTTP_PORT='$RB_PORT' ./bin/imboy daemon
  " || true
  if ! wait_for_health_status "$RB_PORT"; then
    echo "B31_ROLLBACK: 旧 release 恢复启动后 40s 内健康检查未通过，保留 .postupgrade-* 现场与备份日志待人工处置" >&2
    return 1
  fi
  require_running_release_identity "$RB_PORT" "$RB_DIR" || { echo "B38: 恢复进程归属或原始节点身份不符" >&2; return 1; }
  ok "B-31 降版恢复完成：旧 release 已就绪 (port=$RB_PORT)，主回滚流程继续"
  return 0
}

if [ "$ROLLBACK" -eq 1 ]; then
  log "回滚模式 / Rollback mode"
  if ! CUR="$(probe_nginx_color)"; then
    fail "Nginx 当前 upstream 不是唯一蓝/绿色，拒绝猜测回滚方向"
  fi
  case "$CUR" in
    blue)  RB_PORT="$GREEN_PORT"; RB_COLOR=green; CUR_PORT="$BLUE_PORT" ;;
    green) RB_PORT="$BLUE_PORT";  RB_COLOR=blue;  CUR_PORT="$GREEN_PORT" ;;
    *)     fail "Nginx upstream 状态未知，无法回滚 / Unknown upstream" ;;
  esac

  # 当前槽契约在停任何节点前读取（B-31 降版恢复会先停当前槽才能还原备份；原流程
  # 在其后才读当前槽 healthz 会读不到——契约比较本身要求停槽前拿到当前值）。
  CURRENT_GROUP_CONTROL=$(release_health_contract "$CUR_PORT" x-imboy-journal-group-control) \
    || fail "无法确认当前槽的 Journal 群控制契约，拒绝回滚"
  # Reader capability is not writer admission. Conservatively refuse rollback
  # to a slot with unknown/older C2G attachment decoder before starting or
  # stopping any node: retained WAL may already contain schema 4.
  CURRENT_C2G_ATTACHMENT_READER=$(release_health_contract "$CUR_PORT" x-imboy-c2g-attachment-reader) \
    || fail "无法确认当前槽的 C2G 附件读端契约，拒绝回滚"
  TARGET_C2G_ATTACHMENT_READER=$(release_health_contract "$RB_PORT" x-imboy-c2g-attachment-reader) \
    || fail "无法确认回滚槽的 C2G 附件读端契约，拒绝回滚"
  if (( 10#$CURRENT_C2G_ATTACHMENT_READER < 4 || 10#$TARGET_C2G_ATTACHMENT_READER < 10#$CURRENT_C2G_ATTACHMENT_READER )); then
    fail "目标槽不能消费当前 C2G 附件事件，拒绝回滚"
  fi

  # 切之前必须确认目标色真的能服务 —— 切到一个死节点上比不回滚更糟。
  # 允许回切旧应用版本，群控制事件兼容性由下方独立核对。
  # B-31 ②：目标槽不健康时先走降版恢复（目标 release 机器版本低于落盘有效版本
  # 且存在升级前备份 ⇒ 先恢复备份再拉起旧 release）；不适配或不适用时保持原
  # fail 语义，绝不盲拉旧 release 对着高版本存储启动。
  if ! ssh_exec "curl -fsS --max-time 3 \"http://127.0.0.1:$RB_PORT/healthz\" | grep -q '\"status\":\"ok\"'"; then
    b31_rollback_restore \
      || fail "目标色 $RB_COLOR (port=$RB_PORT) 不健康或未运行，拒绝回滚 / rollback target not healthy。
  目标槽未运行时，先核验其安装包支持当前 Journal 与 S2C 归档契约，再按维护流程处理。
  T3 注意：同机器版本但落盘已绑定新 release 时，不能直接启动旧节点或切回。
  确认原始完整提交及旧制品归属；原提交携带本命名策略时，使用该干净提交的 api --offline -l
  走经验证的反向重签。旧提交若不支持本策略，保留现网并按运维流程核查，不代为猜测节点名。"
  fi

  # T3-D4 回滚身份门：目标槽健康运行本身就是「其节点名与 Journal 落盘成员一致」的
  # 实证（重签工具会拒绝在目录被占用时执行），这里再做一次显式核对，防止上方健康
  # 检查被本机回环代理等假象绕过。只读判定，失败即拒绝回滚。
  # 注意：回滚分支在 BOOT_GUARD_OUT 赋值（离线升级路径）之前执行，且默认 SILENT=1
  # 时 ssh_exec 丢弃输出——必须用 ssh_capture；数据目录从目标 release sys.config
  # 的 {imboy_journal, data_dir} 解析（旧 release 的 healthz 可能无 node 字段，
  # 退回读目标 release 的 vm.args -name）。
  RB_DIR_RB="$(find_running_release_for_port "$RB_PORT" 2>/dev/null || true)"
  safe_release_dir "$RB_DIR_RB" || fail "回滚目标监听进程归属不明"
  RB_PIN="$(ssh_capture "if [ -e '$PROJECT_DIR/.imboy-slot-$RB_PORT' ] || [ -L '$PROJECT_DIR/.imboy-slot-$RB_PORT' ]; then echo pinned; fi")" \
    || fail "无法读取回滚槽身份绑定"
  if [ -n "$RB_PIN" ]; then
    [ "$(find_release_for_port "$RB_PORT")" = "$RB_DIR_RB" ] || fail "回滚目标与已绑定 release 不符"
  fi
  RB_HEALTH_NODE="$(ssh_capture "curl -fsS --max-time 3 \"http://127.0.0.1:$RB_PORT/healthz\" 2>/dev/null | sed -n 's/.*\"node\":\"\([^\"]*\)\".*/\1/p' | head -n 1" 2>/dev/null || true)"
  if [ -z "$RB_HEALTH_NODE" ] && [ -n "$RB_DIR_RB" ]; then
    RB_HEALTH_NODE="$(ssh_capture "sed -n 's/^-name \(.*\)\$/\1/p' '$RB_DIR_RB'/releases/*/vm.args 2>/dev/null | head -n 1" 2>/dev/null || true)"
  fi
  JDIR_RB="$(printf '%s\n' "${BOOT_GUARD_OUT:-}" | sed -n 's/^journal_data_dir=//p' | head -n 1)"
  if [ -z "$JDIR_RB" ] && [ -n "$RB_DIR_RB" ]; then
    JDIR_RB="$(ssh_capture "sed -n 's/.*{data_dir,[[:space:]]*\"\([^\"]*\)\".*/\1/p' '$RB_DIR_RB'/releases/*/sys.config 2>/dev/null | head -n 1" 2>/dev/null || true)"
  fi
  [ -n "$JDIR_RB" ] || JDIR_RB="${JOURNAL_DATA_DIR:-}"
  if [ -n "$RB_HEALTH_NODE" ] && [ -n "$JDIR_RB" ] \
     && ssh_exec "test -f '$PROJECT_DIR/scripts/release/journal_node_rekey.escript'"; then
    # plan 只读报告：probe 哨兵必须是合法完整名（工具 valid_node_name 要求 name@host），
    # precheck 被拒（exit 3）时报告里的 old_node 行仍然可用；old_node 是完整 name@host。
    BOUND_RB="$(ssh_capture "escript '$PROJECT_DIR/scripts/release/journal_node_rekey.escript' plan '$JDIR_RB' 'probe@${IMBOY_DEPLOY_NODE_HOST:-127.0.0.1}' 2>/dev/null | sed -n 's/^  old_node: //p' | head -n 1" 2>/dev/null || true)"
    RB_NODE_FULL="$RB_HEALTH_NODE"
    case "$RB_NODE_FULL" in
      *@*) : ;;
      *) RB_NODE_FULL="${RB_NODE_FULL}@${IMBOY_DEPLOY_NODE_HOST:-127.0.0.1}" ;;
    esac
    if [ -n "$BOUND_RB" ] && [ "$RB_NODE_FULL" != "$BOUND_RB" ]; then
      fail "回滚目标槽运行节点 $RB_NODE_FULL 与 Journal 落盘成员 $BOUND_RB 不一致，拒绝回滚（先按 T3 反向重签恢复目标身份）"
    fi
  fi

  TARGET_GROUP_CONTROL=$(release_health_contract "$RB_PORT" x-imboy-journal-group-control) \
    || fail "无法确认目标槽的 Journal 群控制契约，拒绝回滚"
  # Ra can negotiate v39 before Nginx switches. The active Backend marker
  # alone cannot identify the effective Ra version during that interval.
  if (( 10#$TARGET_GROUP_CONTROL < 40 || 10#$TARGET_GROUP_CONTROL < 10#$CURRENT_GROUP_CONTROL )); then
    fail "目标槽无法处理当前 Journal 群控制事件，拒绝回滚"
  fi
  TARGET_S2C_ARCHIVE=$(release_health_contract "$RB_PORT" x-imboy-s2c-archive-contract) \
    || fail "无法确认回滚槽的 S2C 归档契约，拒绝回滚"
  if (( 10#$TARGET_S2C_ARCHIVE != 1 )); then
    fail "回滚槽无法安全消费 WAL S2C 待归档记录，拒绝回滚"
  fi

  require_running_release_identity "$RB_PORT" "$RB_DIR_RB" \
    || fail "切流前回滚目标的实际节点与其原始 Git 提交不相符"
  # Static reader code capability alone does not prove the target credential
  # is still in the durable cohort. A retired remote slot must be redeployed
  # with a new independently authenticated reader identity, not switched back.
  CUR_DIR_RB="$(find_running_release_for_port "$CUR_PORT")" || fail "当前 reader release 不可定位"
  CUR_ID_RB="$(managed_release_identity "$CUR_DIR_RB")" || fail "当前 reader release 身份未证"
  TARGET_ID_RB="$(managed_release_identity "$RB_DIR_RB")" || fail "回滚 reader release 身份未证"
  CUR_READER_RB="$(reader_probe "${CUR_ID_RB#* }" "$CUR_DIR_RB")" || fail "当前 reader binding 未证"
  TARGET_READER_RB="$(reader_probe "${TARGET_ID_RB#* }" "$CUR_DIR_RB")" || fail "目标 reader binding 未证"
  if [ "$CUR_READER_RB" = C2G_READER_MODE=local ]; then
    [ "$TARGET_READER_RB" = C2G_READER_MODE=local ] || fail "回滚 reader 拓扑不匹配"
  else
    [[ "$CUR_READER_RB" =~ ^C2G_READER_BINDING=[0-9a-f]{64}\|[0-9a-f]{64}\|active:([1-9][0-9]*)$ ]] \
      || fail "当前远端 reader floor 未证"
    CUR_READER_EPOCH="${BASH_REMATCH[1]}"
    [[ "$TARGET_READER_RB" =~ ^C2G_READER_BINDING=[0-9a-f]{64}\|[0-9a-f]{64}\|active:$CUR_READER_EPOCH$ ]] \
      || fail "目标远端 reader 未获当前持久 cohort 准入，拒绝回滚"
  fi
  ssh_exec "
    : imboy-nginx-rollback
    set -eu
    HAD_ADMIN=0
    HAD_CS=0
    restore_configs() {
      cp '$NGINX_CONF'.bak '$NGINX_CONF'
      [ "\$HAD_ADMIN" -eq 0 ] || cp '$PRODADM_CONF'.bak '$PRODADM_CONF'
      [ "\$HAD_CS" -eq 0 ] || cp '$CS_NGINX_CONF'.bak '$CS_NGINX_CONF'
    }
    cp '$NGINX_CONF' '$NGINX_CONF'.bak
    if [ -f '$PRODADM_CONF' ]; then cp '$PRODADM_CONF' '$PRODADM_CONF'.bak; HAD_ADMIN=1; fi
    if [ -n '$CS_NGINX_CONF' ] && [ -f '$CS_NGINX_CONF' ]; then cp '$CS_NGINX_CONF' '$CS_NGINX_CONF'.bak; HAD_CS=1; fi
    sed -i 's|server 127.0.0.1:$CUR_PORT;|server 127.0.0.1:$RB_PORT;|g' '$NGINX_CONF'
    ROLLBACK_BLUE_AFTER=\$(awk '/^[[:space:]]*server[[:space:]]+127\\.0\\.0\\.1:$BLUE_PORT;/{n++} END{print n+0}' '$NGINX_CONF')
    ROLLBACK_GREEN_AFTER=\$(awk '/^[[:space:]]*server[[:space:]]+127\\.0\\.0\\.1:$GREEN_PORT;/{n++} END{print n+0}' '$NGINX_CONF')
    case '$RB_COLOR' in
      blue)  [ \"\$ROLLBACK_BLUE_AFTER\" -eq 1 ] && [ \"\$ROLLBACK_GREEN_AFTER\" -eq 0 ] ;;
      green) [ \"\$ROLLBACK_GREEN_AFTER\" -eq 1 ] && [ \"\$ROLLBACK_BLUE_AFTER\" -eq 0 ] ;;
    esac || { restore_configs; echo 'Nginx upstream 替换未生效，已恢复配置' >&2; exit 1; }
    for CONF in '$PRODADM_CONF' '$CS_NGINX_CONF'; do
      [ -n \"\$CONF\" ] && [ -f \"\$CONF\" ] || continue
      grep -q 'http://127.0.0.1:$CUR_PORT;' \"\$CONF\" || continue
      sed -i 's|http://127.0.0.1:$CUR_PORT;|http://127.0.0.1:$RB_PORT;|g' \"\$CONF\"
      grep -q 'http://127.0.0.1:$RB_PORT;' \"\$CONF\" \
        && ! grep -q 'http://127.0.0.1:$CUR_PORT;' \"\$CONF\" \
        || { restore_configs; echo \"vhost 回滚端口替换失败: \$CONF\" >&2; exit 1; }
    done
    nginx -t || { restore_configs; exit 1; }
    nginx -s reload || {
      restore_configs
      nginx -t && nginx -s reload || true
      exit 1
    }
  " || fail "Nginx 回滚失败 / Nginx rollback failed"

  ok "已回滚至 $RB_COLOR (port=$RB_PORT) / Rolled back。⚠️ 数据库迁移未回滚，请人工确认 schema 与该版本兼容"
  exit 0
fi

# =============================================================================
# 1️⃣ 检测当前运行色 / Detect active color
# =============================================================================
log "检测 Nginx 活动 upstream... / Detecting active upstream..."
NGINX_PORT="$(probe_nginx_port)" \
  || fail "无法读取 Nginx upstream，拒绝猜测活动节点"
case "$NGINX_PORT" in
  "$BLUE_PORT") CURRENT_COLOR=blue; OLD_PORT=$BLUE_PORT ;;
  "$GREEN_PORT") CURRENT_COLOR=green; OLD_PORT=$GREEN_PORT ;;
  none) fail "首次部署缺少可验证的蓝绿 upstream；请先在 Nginx 预置蓝或绿端口" ;;
  conflict) fail "Nginx 配置包含多个 upstream 端口，拒绝猜测活动节点" ;;
  *)
    [[ "$NGINX_PORT" =~ ^[0-9]+$ ]] \
      || fail "Nginx upstream 端口非法: $NGINX_PORT"
    [ -n "$LEGACY_PORT" ] && [ "$NGINX_PORT" = "$LEGACY_PORT" ] \
      || fail "Nginx 指向配置外端口 $NGINX_PORT；请在 .env.deploy 设置匹配的 DEPLOY_LEGACY_PORT"
    CURRENT_COLOR=legacy
    OLD_PORT=$LEGACY_PORT
    ;;
esac

if [ "$OFFLINE_UPGRADE" -eq 1 ] && [ "$UPGRADE_PENDING" -eq 0 ]; then
  UPGRADE_FROM_PORT=$OLD_PORT
fi
check_release_name_collision

# Legacy stop approval applies before any expand/boundary branch can stop a writer.
if [ "$CURRENT_COLOR" = legacy ]; then
  [ "$LEGACY_STOP_ACK" = "I-CONFIRM-OLD-WRITER-STOPPED" ] \
    || fail "legacy 首次割接要求在 .env.deploy 配置 DEPLOY_LEGACY_STOP_ACK"
fi

STOPPED_ACTIVE_SLOT=0
if ! ssh_exec "ss -tlnH \"sport = :$OLD_PORT\" 2>/dev/null | grep -q ."; then
  if OLD_DIR="$(find_stopped_release_for_port "$OLD_PORT")"; then
    safe_release_dir "$OLD_DIR" || fail "历史 release 目录不安全: $OLD_DIR"
    # 只记录物理停机，身份核验通过前不能置 OLD_NODE_STOPPED：fail() 也可能触发自动恢复。
    STOPPED_ACTIVE_SLOT=1
  else
    [ "$?" -eq 1 ] || fail "B38: 原活动 release 未绑定、不唯一或绑定不符，拒绝误判为首次安装"
    [ "$OFFLINE_UPGRADE" -eq 0 ] || fail "无法定位原活动 release，拒绝对既有数据库猜测切流目标"
    [ "$CURRENT_COLOR" != legacy ] \
      || fail "Nginx 指向的 legacy 端口 $OLD_PORT 未监听，且无法定位可信旧 release 恢复点"
    CURRENT_COLOR=none
    OLD_PORT=""
  fi
fi

ACTIVE_DIR=""
if [ "$CURRENT_COLOR" != none ]; then
  if [ "$STOPPED_ACTIVE_SLOT" -eq 1 ]; then
    ACTIVE_DIR="$OLD_DIR"
  else
    ACTIVE_DIR="$(find_running_release_for_port "$OLD_PORT")" \
      || fail "无法定位 Nginx 活动端口 $OLD_PORT 的 release 根目录"
  fi
  safe_release_dir "$ACTIVE_DIR" \
    || fail "活动 release 目录不符合安全模板: $ACTIVE_DIR"
  ACTIVE_IDENTITY="$(read_installed_release_identity "$ACTIVE_DIR")" \
    || fail "活动 release 缺少唯一的完整来源提交或 vm.args 节点身份"
  ACTIVE_SOURCE_HEAD=${ACTIVE_IDENTITY%% *}
  ACTIVE_NODE_FULL=${ACTIVE_IDENTITY#* }
  ACTIVE_EXPECTED_NODE="prod_${ACTIVE_SOURCE_HEAD:0:9}@127.0.0.1"
  if ! matches_release_node "$ACTIVE_SOURCE_HEAD" "$ACTIVE_NODE_FULL"; then
    ACTIVE_NODE_SHORT=${ACTIVE_NODE_FULL%@*}
    HISTORICAL_VERIFY_FAIL_REASON=""
    ACTIVE_IDENTITY_DIAGNOSTIC=""
    ACTIVE_IDENTITY_HINT=""
    if [[ "$ACTIVE_NODE_SHORT" =~ ^prod_[0-9a-f]{9,40}$ ]]; then
      ACTIVE_IDENTITY_DIAGNOSTIC="historical_fixed_name_unverified"
      if diagnose_historical_fixed_active_node; then
        HISTORICAL_VERIFY_FAIL_REASON="artifact_and_recovery_evidence_required"
      fi
      ACTIVE_IDENTITY_HINT="
当前不能自动接管历史固定节点：需要独立核验旧原生发布制品、运行安装绑定，以及可恢复备份和回退证据。
请先在隔离副本核对；--offline 不会放行此身份冲突，请勿改写运行中 release 的信息、节点配置或槽位标记。"
    elif [ "$LEGACY_NAME_MIGRATION" -ne 1 ] || [ "$OFFLINE_UPGRADE" -ne 1 ]; then
      ACTIVE_IDENTITY_DIAGNOSTIC="legacy_name_requirements_not_met"
    fi
    if [ -n "$ACTIVE_IDENTITY_DIAGNOSTIC" ]; then
      fail "活动 release 节点名与其完整提交不相符，且不满足显式历史迁移条件（--offline + IMBOY_DEPLOY_LEGACY_NAME_MIGRATION=1）；拒绝启停（identity_diagnostic=$ACTIVE_IDENTITY_DIAGNOSTIC active_source_head=$ACTIVE_SOURCE_HEAD active_node_observed=$ACTIVE_NODE_FULL active_node_expected=$ACTIVE_EXPECTED_NODE candidate_node=${NODE_NAME}@${NODE_HOST}${HISTORICAL_VERIFY_FAIL_REASON:+ verify_reason=$HISTORICAL_VERIFY_FAIL_REASON}）$ACTIVE_IDENTITY_HINT"
    fi
  fi
  if [ "$ACTIVE_NODE_FULL" = "${NODE_NAME}@${NODE_HOST}" ] && [ "$ACTIVE_SOURCE_HEAD" != "$SOURCE_HEAD" ]; then
    fail "不同完整 Git 提交派生到同一节点名 $NODE_NAME；拒绝按同名续跑或停止活动节点"
  fi
  if [ "$STOPPED_ACTIVE_SLOT" -eq 1 ]; then
    read_stopped_tsid_identity "$OLD_DIR" \
      || fail "停机旧 release 无可信 TSID 身份标记，拒绝猜测恢复；须人工核对原运行身份"
    OLD_NODE_STOPPED=1
    if [ "$OFFLINE_UPGRADE" -eq 1 ] || [ "$CURRENT_COLOR" = legacy ]; then
      log "检测到活动槽已停机，保留 $OLD_DIR 作为恢复点"
    else
      log "检测到活动槽停机，先恢复 Nginx 当前指向的 $CURRENT_COLOR 节点"
      recover_old_node_before_cutover \
        || fail "现有 $CURRENT_COLOR 节点恢复失败，拒绝继续发布"
      FAIL_RECOVERY_ATTEMPTED=0
      # 恢复后再确认该端口仍由同一 release 的同一身份提供服务。
      [ "$(find_running_release_for_port "$OLD_PORT")" = "$ACTIVE_DIR" ] \
        && [ "$(read_installed_release_identity "$ACTIVE_DIR")" = "$ACTIVE_IDENTITY" ] \
        || fail "原槽恢复后 release 身份已变化，拒绝继续"
    fi
  fi
  if [ "$OLD_NODE_STOPPED" -eq 0 ]; then
    capture_running_tsid_identity "$ACTIVE_DIR" \
      || fail "无法读取活动实例 TSID 身份，拒绝启动并行 writer"
  fi
fi
if [ "$CURRENT_COLOR" != none ] && [ "$OFFLINE_UPGRADE" -eq 0 ]; then
  ACTIVE_S2C_ARCHIVE=$(release_health_contract "$OLD_PORT" x-imboy-s2c-archive-contract) \
    || fail "无法确认活动槽的 S2C 归档契约，拒绝启动并行 worker"
  if (( 10#$ACTIVE_S2C_ARCHIVE != 1 )); then
    fail "活动槽无法安全消费 WAL S2C 待归档记录，请使用 api --offline 维护升级"
  fi
fi
# 同版本同固定节点名的离线升级：Journal 绑定节点名，候选必须同名；活动 release
# 目录名（imboy-<vsn>-<node>）与候选相同但源码头已变时，给候选目录加源码头短 sha
# 后缀，避免覆盖活动目录（仍可作恢复点）也不绕过同版本幂等拒绝规则。若源码头与
# 活动 release 相同，候选直接复用活动目录以命中等价幂等成功路径。
# 活动槽 release 的 vm.args 节点名是否等于候选完整名（只读）。
# 同源码且同节点名 ⇒ 可复用活动目录（幂等续跑）；换名发布绝不能复用活动目录，
# 否则候选 vm.args/重签流程会被「重复部署直接成功」的幂等路径吞掉。
active_release_node_is() {
  local dir=$1 want=$2 vmnode
  vmnode="$(ssh_capture "
    REL_VSN_DIR=\$(find '$dir/releases' -maxdepth 1 -mindepth 1 -type d | sort -V | tail -1)
    sed -n 's/^-name \\(.*\\)$/\\1/p' \"\$REL_VSN_DIR/vm.args\" 2>/dev/null | head -n 1
  " 2>/dev/null || true)"
  [ "$vmnode" = "$want" ]
}

if [ "$OFFLINE_UPGRADE" -eq 1 ] && [ -n "$ACTIVE_DIR" ]; then
  if [ -n "$ACTIVE_SOURCE_HEAD" ]; then
    if [ "$ACTIVE_SOURCE_HEAD" = "$SOURCE_HEAD" ] \
       && active_release_node_is "$ACTIVE_DIR" "${NODE_NAME}@${NODE_HOST}"; then
      RELEASE_DIR="$ACTIVE_DIR"
    elif [ "$RELEASE_DIR" = "$ACTIVE_DIR" ] || ssh_exec "[ -d '$RELEASE_DIR' ]"; then
      RELEASE_DIR="${RELEASE_DIR}-${SOURCE_HEAD:0:9}"
    fi
    PLUGIN_TRUSTED_PUBLIC_KEY_REMOTE="$RELEASE_DIR/etc/plugin_trusted_ed25519.pub"
    safe_release_dir "$RELEASE_DIR" || fail "候选 release 目录不符合安全模板: $RELEASE_DIR"
    [ "$RELEASE_DIR" = "/usr/local/imboy-${VSN}-${NODE_NAME}" ] \
      || log "候选使用独立 release 目录: $RELEASE_DIR（活动: $ACTIVE_DIR）"
  fi
fi
if [ "$UPGRADE_PENDING" -eq 1 ] && [ "$OLD_NODE_STOPPED" -eq 0 ] && [ "$ACTIVE_DIR" != "$RELEASE_DIR" ]; then
  fail "维护期间原节点重新启动，请暂停自动拉起并停止该节点"
fi
if [ "$UPGRADE_PENDING" -eq 1 ] && [ "$OLD_PORT" != "$UPGRADE_FROM_PORT" ] && [ "$ACTIVE_DIR" != "$RELEASE_DIR" ]; then
  fail "Nginx 活动槽已变更，无法恢复本次维护升级"
fi

if [ "$CURRENT_COLOR" = "none" ] && [ "$SKIP_MIGRATE" -eq 1 ]; then
  fail "首次安装不能使用 --no-migrate；空库必须完成 bootstrap 迁移"
fi

# 选择对立色；首次部署（none）默认蓝
# Pick opposite color; first deploy defaults to blue
case "$CURRENT_COLOR" in
  blue)  TARGET_COLOR=green; APP_PORT=$GREEN_PORT; OLD_PORT=$BLUE_PORT; START_AUTO_MIGRATE=false ;;
  green) TARGET_COLOR=blue;  APP_PORT=$BLUE_PORT;  OLD_PORT=$GREEN_PORT; START_AUTO_MIGRATE=false ;;
  legacy) TARGET_COLOR=blue; APP_PORT=$BLUE_PORT; START_AUTO_MIGRATE=false ;;
  *)
    if [ "$NGINX_PORT" = "$GREEN_PORT" ]; then TARGET_COLOR=green; APP_PORT=$GREEN_PORT
    else TARGET_COLOR=blue; APP_PORT=$BLUE_PORT
    fi
    OLD_PORT=""
    START_AUTO_MIGRATE=true
    ;;
esac
case "$TARGET_COLOR" in
  blue) TSID_NODE_ID=$TSID_BLUE_NODE_ID ;;
  green) TSID_NODE_ID=$TSID_GREEN_NODE_ID ;;
  *) fail "未知目标颜色，拒绝选择 TSID node_id" ;;
esac
TSID_NODE_ENV="IMBOY_TSID_DC_ID='$TSID_DC_ID' IMBOY_TSID_DC_BITS='$TSID_DC_BITS' IMBOY_TSID_NODE_ID='$TSID_NODE_ID'"
if [ -n "$OLD_TSID_DC_ID" ] && [ "$CURRENT_COLOR" != legacy ]; then
  [ "$OLD_TSID_DC_BITS" -eq "$TSID_DC_BITS" ] \
    || fail "活动实例与候选 dc_bits 不同，必须安排全量停写后人工更换布局"
  [ "$OLD_TSID_DC_ID" -ne "$TSID_DC_ID" ] || [ "$OLD_TSID_NODE_ID" -ne "$TSID_NODE_ID" ] \
    || fail "候选 TSID 身份与活动实例相同，拒绝并行 writer"
fi
# 显式 opt-in：让新节点 boot migration（imboy_migrate:maybe_migrate/0 在 sup 树之前）
# 原子应用未登记迁移并写台账。仅用于明确批准的 additive 迁移，
# 不涉及 TSID 游标/fence/bootstrap；切流后的 db migrate 按台账继续。
if [ "${IMBOY_DEPLOY_START_AUTO_MIGRATE:-false}" = true ]; then
  START_AUTO_MIGRATE=true
fi

ok "当前: $CURRENT_COLOR → 目标: $TARGET_COLOR (port=$APP_PORT) / Current: $CURRENT_COLOR → Target: $TARGET_COLOR"
if [ "$OFFLINE_UPGRADE" -eq 0 ]; then cleanup_inactive_target; fi

# =============================================================================
# 2️⃣ 安全确认目标目录 / Confirm target dir is safe to overwrite
# =============================================================================
if ssh_exec "[ -d '$RELEASE_DIR' ]"; then
  if [ "$ACTIVE_DIR" = "$RELEASE_DIR" ]; then
    if [ "$LOCAL_MODE" -eq 1 ] && [ "$OFFLINE_UPGRADE" -eq 0 ]; then
      # -l 发布工作树；HEAD 相同不代表源码相同，更不能据此复用活动产物。
      fail "该发布提交的节点已在活动槽；既有 Journal 请用 api --offline 走同提交幂等校验，不设替代节点名"
    fi
    ssh_exec "test \"\$(cat '$RELEASE_DIR/etc/source-head' 2>/dev/null)\" = '$SOURCE_HEAD'" \
      || fail "同版本活动 release 的 source HEAD 与本次候选不一致，拒绝幂等误判"
    if [ "$OFFLINE_UPGRADE" -eq 1 ]; then
      offline_reader_proof before
      offline_upgrade_db verify || fail "活动候选的数据库核验失败"
      if [ "$UPGRADE_PENDING" -eq 1 ]; then
        [ "$UPGRADE_FROM_PORT" != "$OLD_PORT" ] && wait_for_port_closed "$UPGRADE_FROM_PORT" \
          || fail "无法证明原活动槽已停止，保留维护状态"
        # 候选启动之前先核对 Journal 落盘成员身份（与上面的启动前门禁同一判定）。
        journal_store_gate || fail "续跑前核对 Journal 落盘成员身份失败，候选未启动，保留维护状态（$UPGRADE_MARKER）：
${JOURNAL_STORE_OUT:-（远端校验未产出判定行）}$(journal_store_hint "${JOURNAL_STORE_OUT:-}")$([ "$OLD_NODE_STOPPED" -eq 1 ] && printf '\n  旧节点已停：先用原 release 自己的节点名把它启动起来恢复服务，见部署手册「回滚时旧节点未运行」。' || true)"
        if [ "$OLD_NODE_STOPPED" -eq 1 ]; then
          START_AUTO_MIGRATE=false
          require_release_runtime_inputs "$RELEASE_DIR" || fail "运行环境未绑定本次待恢复候选的配置"
          start_candidate "$OLD_PORT" "IMBOY_TSID_DC_ID='$OLD_TSID_DC_ID' IMBOY_TSID_NODE_ID='$OLD_TSID_NODE_ID' IMBOY_TSID_DC_BITS='$OLD_TSID_DC_BITS'"
        fi
        wait_for_health "$OLD_PORT" "$VSN" \
          && require_running_release_identity "$OLD_PORT" "$RELEASE_DIR" "$SOURCE_HEAD" \
          || fail "已切流候选健康、实际节点或进程归属核验失败"
        check_candidate_pg30_pretraffic
        pin_release_for_port "$OLD_PORT" "$RELEASE_DIR" || fail "续跑时无法绑定候选归属，拒绝切流"
        switch_nginx "$UPGRADE_FROM_PORT" "$OLD_PORT" || fail "续跑时 Nginx 切流失败"
        TRAFFIC_SWITCHED=1
        ssh_exec "rm -- '$UPGRADE_MARKER' && rm -f -- '$UPGRADE_MARKER.reader-floor-v4'" || fail "维护升级状态未能清除"
      fi
    fi
    wait_for_health "$OLD_PORT" "$VSN" \
      && require_running_release_identity "$OLD_PORT" "$RELEASE_DIR" "$SOURCE_HEAD" \
      || fail "活动 release 的版本、实际节点或进程不符，拒绝覆盖"
    ok "目标 release 已在活动端口健康运行，重复部署直接成功 (port=$OLD_PORT, vsn=$VSN)"
    exit 0
  fi

  log "清理同版本上次失败的非活动 release: $RELEASE_DIR"
  # Never run a failed candidate's name-based stop: vm.args may name the live node.
  ssh_exec "test ! -L '$RELEASE_DIR'" || fail "候选目录为符号链接，拒绝清理"
  stop_release_processes "$RELEASE_DIR" \
    || fail "上次失败 release 仍有残留进程，拒绝删除其运行目录"
  ssh_exec "rm -rf -- '$RELEASE_DIR'"
  ok "失败残留已安全清理，可重复发布"
fi
if [ "$OFFLINE_UPGRADE" -eq 1 ]; then
  ssh_exec "set -e; listeners=\$(ss -tlnH 'sport = :$APP_PORT'); test -z \"\$listeners\"; nginx -t" \
    || fail "目标槽端口不可用或 Nginx 配置无效"
fi
if [ "$LOCAL_MODE" -eq 1 ]; then
  LOCAL_SNAPSHOT=$(mktemp -d)
  # 正常本地包和离线包都消费同一不可变提交；不能把当前 rsync 工作区冒充该提交。
  git -C "$LOCAL_SRC_DIR" archive "$SOURCE_HEAD" | tar -xf - -C "$LOCAL_SNAPSHOT" \
    || fail "无法导出完整 Git 发布候选 $SOURCE_HEAD"
  LOCAL_SRC_DIR=$LOCAL_SNAPSHOT
fi

# =============================================================================
# 3️⃣ 拉代码 + 编译 release
# RELX_DEV_MODE=false 确保产物不含符号链接，RELX_INCLUDE_ERTS=true 内嵌运行时
# RELX_DEV_MODE=false: no symlinks in tarball; RELX_INCLUDE_ERTS=true: embed ERTS
# =============================================================================
phase "源码与迁移同步"
if [ "$LOCAL_MODE" -eq 1 ]; then
  [ -f "$LOCAL_SRC_DIR/relx.config" ] && [ ! -L "$LOCAL_SRC_DIR/relx.config" ] \
    || fail "Git 发布快照缺固定的 relx.config"
  SOURCE_RELX_SHA="$(if command -v sha256sum >/dev/null 2>&1; then
    sha256sum -- "$LOCAL_SRC_DIR/relx.config"
  else
    shasum -a 256 -- "$LOCAL_SRC_DIR/relx.config"
  fi | awk '{print $1}')" || fail "无法指纹化 Git 发布快照的 relx.config"
  log "[--local] 同步本地源码到远端 $PROJECT_DIR ... / Syncing local source to remote..."
  # relxpro.config 是远端部署配置，不能被 Git 发布快照或 rsync --delete 覆盖。
  local_sync_options=(--exclude='/relxpro.config')
  # 内容比较避免本地生成器 touch 造成重复上传；改变的源码使用远端当前时间，
  # 避免旧时间戳（恢复文件/切换分支）让 make 漏编。
  rsync -az --checksum --no-times --delete \
    ${local_sync_options[@]+"${local_sync_options[@]}"} \
    --exclude='.git' \
    --exclude='/.imboy-deploy.lock' \
    --exclude='/.imboy-slot-*' \
    --exclude='/.imboy-offline-upgrade*' \
    --exclude='/ebin/' \
    --exclude='/test/' \
    --exclude='/.Codex/' \
    --exclude='/.codex/' \
    --exclude='/.agents/' \
    --exclude='_build/' \
    --exclude='.erlang.mk/' \
    --exclude='_rel/' \
    --exclude='deps/' \
    --exclude='log/' \
    --exclude='*.beam' \
    --exclude='*.d' \
    --exclude='config/sys.pro.config' \
    --exclude='config/sys.runtime.config' \
    --exclude='config/sys.dev.config' \
    --exclude='config/sys.local.config' \
    --exclude='.env.deploy*' \
    --exclude='docker/' \
    -e "ssh -p $SERVER_PORT -o ControlPath=$SSH_CTRL -o StrictHostKeyChecking=accept-new" \
    "$LOCAL_SRC_DIR/" \
    "$SERVER_USER@$SERVER_HOST:$PROJECT_DIR/"
  ok "本地源码已同步 / Local source synced"
  # 迁移走独立 staging 目录：DB 升级从 staging 读本地工作区的迁移文件（与源码
  # 同一快照），迁移成功后清理，失败保留供比对排查。目录放 $PROJECT_DIR 之外
  # （/tmp），避免下次部署 rsync --delete 同步源码时被误删、或被 make clean 碰到。
  if [ "$SKIP_MIGRATE" -eq 0 ] && [ "$OFFLINE_UPGRADE" -eq 0 ]; then
    MIGRATE_STAGING="/tmp/imboy-migrate-staging-${NODE_NAME}"
    rsync -az --delete \
      -e "ssh -p $SERVER_PORT -o ControlPath=$SSH_CTRL -o StrictHostKeyChecking=accept-new" \
      "$LOCAL_SRC_DIR/priv/migrations/" \
      "$SERVER_USER@$SERVER_HOST:$MIGRATE_STAGING/" \
      || fail "迁移文件同步到 staging 失败 / Failed to sync migrations to staging"
    ok "迁移文件已同步到 staging / Migrations synced: $MIGRATE_STAGING"
  fi
else
  log "拉取代码... / Pulling code from git..."
  ssh_exec "
    set -e
    cd '$PROJECT_DIR'
    git fetch origin
    git checkout '$BRANCH'
    git reset --hard origin/'$BRANCH'
  "
  ok "代码已拉取 / Code pulled"
  REMOTE_HEAD="$(ssh_capture "cd '$PROJECT_DIR' && git rev-parse --verify HEAD^{commit}")" \
    || fail "无法读取远端 Git 发布提交"
  [ "$REMOTE_HEAD" = "$SOURCE_HEAD" ] \
    || fail "远端 $BRANCH HEAD ($REMOTE_HEAD) 与本地候选 ($SOURCE_HEAD) 不一致：请先完成受控 push 或使用 -l"
  ssh_exec "cd '$PROJECT_DIR' && test -z \"\$(git status --porcelain --untracked-files=normal)\"" \
    || fail "远端 Git 发布源码含非提交内容，拒绝按已记录的提交构建"
  SOURCE_RELX_SHA="$(ssh_capture "cd '$PROJECT_DIR' && set -o pipefail && git show '$SOURCE_HEAD:relx.config' | sha256sum | awk '{print \$1}'")" \
    || fail "无法指纹化远端 Git 发布提交的 relx.config"
fi
[[ "$SOURCE_RELX_SHA" =~ ^[0-9a-f]{64}$ ]] || fail "完整 Git 发布提交的 relx.config 指纹不合法"

# 远端 VERSION 是 erlang.mk 生成 ebin/imboy.app vsn 的唯一来源，
# /healthz 自报该 vsn。远端落后（如本地 bump 未 push）时产物名对得上但
# 健康检查版本核对必败，这里提前拦截。
REMOTE_VSN="$(ssh_capture "head -n1 '$PROJECT_DIR/VERSION' 2>/dev/null | tr -d '[:space:]'")" \
  || fail "无法读取远端 VERSION"
[ "$REMOTE_VSN" = "$VSN" ] \
  || fail "远端仓库 VERSION ($REMOTE_VSN) 与目标版本 ($VSN) 不一致：本地提交是否已 push？(-l 模式请检查 rsync 排除项)"

phase "编译与 release 组装"
BUILD_OUTPUT_DIR="$(ssh_capture "mkdir -p '$PROJECT_DIR/_rel' && mktemp -d '$PROJECT_DIR/_rel/deploy.XXXXXX'")" \
  || fail "创建隔离构建目录失败"
[[ "$BUILD_OUTPUT_DIR" == "$PROJECT_DIR/_rel/deploy."* \
   && "${BUILD_OUTPUT_DIR#"$PROJECT_DIR/_rel/deploy."}" =~ ^[a-zA-Z0-9]+$ ]] \
  || fail "隔离构建目录不符合安全模板"
# The optional host relxpro.config is a distinct input, never a rewrite of the Git input.
RELX_PROVENANCE="$(ssh_capture "
  : imboy-prod-relx-config-guard
  cd '$PROJECT_DIR' && bash scripts/lib/prepare_release_build.sh --verify-relx '$VSN' '$SOURCE_RELX_SHA' '$BUILD_OUTPUT_DIR/relx.checked.config'
")" || fail "发布 VERSION、Git relx.config 或生产 relxpro.config 与提交/版本不一致，或含不支持的动态 relx.config.script；拒绝编译及启停，不自动修改配置"
[[ "$RELX_PROVENANCE" =~ ^(relx|relxpro)\.config\ [0-9a-f]{64}$ ]] \
  || fail "无法确认实际 relx 构建输入指纹"
RELX_EFFECTIVE_PATH=${RELX_PROVENANCE%% *}
RELX_EFFECTIVE_SHA=${RELX_PROVENANCE#* }
ok "发布配置已核验：Git relx.config=$SOURCE_RELX_SHA；实际 $RELX_EFFECTIVE_PATH=$RELX_EFFECTIVE_SHA"
log "编译 release（独立输出: $BUILD_OUTPUT_DIR）... / Building release..."
ssh_exec "
  set -e
  cd '$PROJECT_DIR'
  # 销售版必须显式开启频道和付费频道入口；一期 E2EE/TextGuard 独立配置；sys.pro.config
  # 是部署环境提供的忽略文件，校验器只输出策略布尔值，不输出任何密钥。
  test -f config/sys.pro.config || {
    echo '缺少 config/sys.pro.config：拒绝生成销售版 release' >&2
    exit 1
  }
  # ssh_exec 的串是本地双引号串：内嵌双引号会提前闭合/重开引号把 payload 拆成
  # 参数（ssh_exec 只传 $1，远端就会收到截断的半截脚本）。因此本块一律用单引号
  # 包住路径、本地先展开变量，远端拿到的文本不含任何活 $ 与双引号；不存在
  # SALES_VALIDATOR 变量。远端没有 fail 函数，沿用上面的 { echo >&2; exit 1; }。
  test -f '$PROJECT_DIR/scripts/release/validate_sales_release_config.escript' || {
    echo '销售版配置校验脚本不存在（scripts/release/）' >&2
    exit 1
  }
  IMBOY_SALES_RELEASE=$SALES_RELEASE IMBOY_E2EE_MODE=$E2EE_MODE IMBOY_FEATURE_E2EE=$FEATURE_E2EE IMBOY_TEXTGUARD_MODE=$TEXTGUARD_MODE \
    escript '$PROJECT_DIR/scripts/release/validate_sales_release_config.escript' config/sys.pro.config
  # 依赖检出先与 include/deps.mk 的 pin 对齐：erlang.mk 只在 deps/<name> 缺失时才拉取，
  # 持久构建树里的旧检出会让 pin 升级被静默忽略（2026-12-15：旧 Journal 库配新后端，
  # 候选健康但切流前检查 undef）。无漂移时零开销。
  IMBOYENV=pro bash '$PROJECT_DIR/scripts/lib/sync_pinned_deps.sh'
  # 只在缓存不完整、版本/编译模式变化时清理应用，保留依赖与正常增量编译。
  bash scripts/lib/prepare_release_build.sh '$VSN'
  IMBOYENV=pro \
    RELX_DEV_MODE=false \
    RELX_INCLUDE_ERTS=true \
    make rel RELX_TAR=0 RELX_OUTPUT_DIR='$BUILD_OUTPUT_DIR' \
      RELX_CONFIG='$BUILD_OUTPUT_DIR/relx.checked.config' \
      RELX_CONFIG_SCRIPT='$BUILD_OUTPUT_DIR/relx.disabled.script'
  # 检查实际构建输入和源配置未在构建过程中漂移，才允许安装并停原节点。
  [ \"\$(sha256sum -- '$BUILD_OUTPUT_DIR/relx.checked.config' | awk '{print \$1}')\" = '$RELX_EFFECTIVE_SHA' ]
  [ \"\$(sha256sum -- relx.config | awk '{print \$1}')\" = '$SOURCE_RELX_SHA' ]
  [ \"\$(sha256sum -- '$RELX_EFFECTIVE_PATH' | awk '{print \$1}')\" = '$RELX_EFFECTIVE_SHA' ]
  [ ! -e '$BUILD_OUTPUT_DIR/relx.disabled.script' ] && [ ! -L '$BUILD_OUTPUT_DIR/relx.disabled.script' ]
  # 构建后复核：release 里的依赖必须全部处于 pin（中途拉到别的版本即中止）。
  bash '$PROJECT_DIR/scripts/lib/sync_pinned_deps.sh' --check
  # 用服务器实际 sys.pro.config（含生产凭证）覆盖编译产物里的占位符 sys.config
  # Overlay generated sys.config with server's authoritative pro config (real credentials)
  # 同上：路径一律单引号内本地展开，远端文本零双引号零活 $（REL_SYS_CONFIG
  # 变量形式会在远端变成带引号字面量文件名，test 恒 false 静默跳过 overlay）。
  if [ -f '$PROJECT_DIR/config/sys.pro.config' ] \
     && [ -f '$BUILD_OUTPUT_DIR/imboy/releases/$VSN/sys.config' ]; then
    cp '$PROJECT_DIR/config/sys.pro.config' '$BUILD_OUTPUT_DIR/imboy/releases/$VSN/sys.config'
    sed -i 's/{http_port,[ ]*[0-9]\\+}/{http_port, $APP_PORT}/' \
      '$BUILD_OUTPUT_DIR/imboy/releases/$VSN/sys.config'
  fi
"
ok "release 编译完成 / Release built"

# =============================================================================
# 4️⃣ 安装 release + 生成 vm.args（节点身份 + BEAM 调优参数）
# Install release + write vm.args (node identity + BEAM tuning flags)
# =============================================================================
phase "安装 release 与节点配置"
log "复制 release + 写入 vm.args... / Installing release and writing vm.args..."
# <<'VMARGS' 防止远端 shell 对内容二次展开；本地变量在外层双引号中已展开
# <<'VMARGS' prevents remote re-expansion; local vars are expanded by outer double-quotes
ssh_exec "
  set -e
  test -x '$BUILD_OUTPUT_DIR/imboy/bin/imboy'
  test -f '$BUILD_OUTPUT_DIR/imboy/releases/$VSN/sys.config'
  mkdir -p '$RELEASE_DIR'
  cp -a '$BUILD_OUTPUT_DIR/imboy/.' '$RELEASE_DIR/'
  install -m 0755 '$PROJECT_DIR/scripts/imboy_ctl' '$RELEASE_DIR/bin/imboy_ctl'
  REL_VSN_DIR=\$(find '$RELEASE_DIR/releases' -maxdepth 1 -mindepth 1 -type d | sort -V | tail -1)
  # 解包后覆盖 http_port（tarball 内含旧值，必须在这里改）
  sed -i \"s/{http_port,[ ]*[0-9]\\+}/{http_port, $APP_PORT}/\" \"\$REL_VSN_DIR/sys.config\"
  # 蓝绿 release 永久关闭 boot-time migrate；不依赖单次 daemon 命令的环境继承。
  if grep -q '{auto_migrate,' \"\$REL_VSN_DIR/sys.config\"; then
    sed -i 's/{auto_migrate,[ ]*true}/{auto_migrate, false}/' \"\$REL_VSN_DIR/sys.config\"
  else
    sed -i '/{imboy, \\[/a\\        {auto_migrate, false},' \"\$REL_VSN_DIR/sys.config\"
  fi
  grep -q '{auto_migrate,[ ]*false}' \"\$REL_VSN_DIR/sys.config\"
  install -d -m 0755 '$RELEASE_DIR/etc'
  printf '%s\n' '$SOURCE_HEAD' > '$RELEASE_DIR/etc/source-head'
  printf '%s\n' '$SOURCE_RELX_SHA source:relx.config' '$RELX_EFFECTIVE_SHA effective:$RELX_EFFECTIVE_PATH' > '$RELEASE_DIR/etc/release-relx-inputs.sha256'
  cat > \"\$REL_VSN_DIR/vm.args\" <<'VMARGS'
-name ${NODE_NAME}@${NODE_HOST}
-setcookie ${COOKIE}
-heart
-kernel inet_dist_use_interface '{127,0,0,1}'
-env ERL_EPMD_ADDRESS 127.0.0.1
-env IMBOY_E2EE_MODE $E2EE_MODE
-env IMBOY_FEATURE_E2EE $FEATURE_E2EE
-env IMBOY_TEXTGUARD_MODE $TEXTGUARD_MODE
+K true
+A 256
+S 4
+MSe true
+P 1048576
+Q 1048576
+sbwt none
+sbwtdcpu none
+sbwtdio none
+swt very_low
+stbt db
+zdbbl 81920
VMARGS
"
persist_tsid_identity "$RELEASE_DIR" "$TSID_DC_ID" "$TSID_NODE_ID" "$TSID_DC_BITS" \
  || fail "无法固化候选 TSID 节点配置，拒绝启动"
if [ -n "$PLUGIN_TRUSTED_PUBLIC_KEY_FILE" ]; then
  ssh_exec "install -d -m 0755 '$RELEASE_DIR/etc'"
  ssh_upload "$PLUGIN_TRUSTED_PUBLIC_KEY_FILE" "$PLUGIN_TRUSTED_PUBLIC_KEY_REMOTE"
  ssh_exec "[ \"\$(wc -c < '$PLUGIN_TRUSTED_PUBLIC_KEY_REMOTE')\" -eq 32 ] && chmod 0644 '$PLUGIN_TRUSTED_PUBLIC_KEY_REMOTE'"
  ok "插件签名可信公钥已安装到新 release"
fi
# 启动前 fail-fast：enterprise 档位 + 未安装公钥 = 必然 boot 崩溃循环
# （invalid_plugin_signature_config + heart 复活，且 40s 健康门超时后残留
# 阻塞后续发布）。宁可在此中止，也不留下一个注定起不来的槽位。
ssh_exec "
  SYS=\$(find '$RELEASE_DIR/releases' -maxdepth 2 -name sys.config | head -1)
  if [ -n \"\$SYS\" ] \\
     && grep -qE '\\{product_profile,' \"\$SYS\" \\
     && ! grep -qE '\\{product_profile,[ ]*community\\}' \"\$SYS\" \\
     && [ ! -f '$PLUGIN_TRUSTED_PUBLIC_KEY_REMOTE' ]; then
    echo 'sys.config 为非 community 档位但未安装插件可信公钥，启动必崩' >&2
    exit 1
  fi
" || fail "非 community 档位缺少插件可信公钥，拒绝启动新节点；请配置 DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE"
managed_release_identity "$RELEASE_DIR" "$SOURCE_HEAD" >/dev/null \
  || fail "候选 release 来源或实际 vm.args 节点名不匹配；拒绝启停"
require_release_runtime_inputs "$RELEASE_DIR" \
  || fail "运行环境 VMARGS_PATH / RELX_CONFIG_PATH / Erlang 参数未绑定候选自身配置；拒绝启停"
# 启动前校验候选最终 sys.config（overlay + 端口/迁移 sed 之后、任何节点启停之前）。
# 2026-12-14 alpha.86 停机事故：服务器 sys.pro.config 缺 {imboy_journal, ...}，候选以
# journal_data_dir_must_be_absolute 拒启；离线升级此时旧节点已停、迁移已跑，不回退。
# 判定与 check_prod_config.sh 共用 release/validate_boot_config.escript，只回传判定行
# （守卫崩溃报告可能带配置项，不得进入日志）。本步早于 stop_old_node：失败时旧节点仍在线。
# --node-name 另核对 Journal 落盘成员身份：ra/<uid>/config 与 identity/<cluster>.term 把数据
# 目录绑定到节点名，候选换了名字，库在 imboy_journal_cluster 启动处以
# ra_member_config_mismatch 拒启（2026-12-15 第二次停机：旧节点停掉之后才崩）。
UPGRADE_HINT=""
if [ "$UPGRADE_PENDING" -eq 1 ]; then
  UPGRADE_HINT="
  维护升级标记仍保留（$UPGRADE_MARKER）：修复后以同一候选续跑 api --offline。"
fi
# 离线升级时序允许「候选≠落盘成员」的过渡判定（--rekey-pending：PASS + REKEY_REQUIRED，
# 换名在停旧节点之后由 rekey_journal_identity 原地重签）；蓝绿并存模式不得带——不能重签，
# 严格模式下候选≠落盘成员照旧在停机之前被拒。任何未完成重签事务（rekey-txn 残留）在
# 两种模式下都先被守卫拒绝（journal_rekey_txn_incomplete），启动路径绝不带病运行。
REKEY_FLAG=""
if [ "$OFFLINE_UPGRADE" -eq 1 ]; then
  REKEY_FLAG="--rekey-pending"
fi
# 远端启动前守卫（对候选最终 sys.config 与 Journal 落盘身份）；可重入：首次失败若是
# 本事务遗留的未完成重签事务，发布链 resume 后重跑一次（部署互斥锁保证本事务唯一写者）。
boot_guard_run() {
  ssh_capture "
  set -eu
  REL_VSN_DIR=\$(find '$RELEASE_DIR/releases' -maxdepth 1 -mindepth 1 -type d | sort -V | tail -1)
  command -v escript >/dev/null 2>&1 || { echo GUARD_NO_ESCRIPT; exit 1; }
  REL_SYS=\"\$REL_VSN_DIR/sys.config\"
  if [ -n '$JOURNAL_DATA_DIR' ]; then
    # .env.deploy 指定了目录：守卫把它与 Journal 所需的 projector_callback 写进候选最终
    # sys.config（判定 PASS 才写，TMP 由 mktemp 建、0600），原子替换；内容未变则不换。
    # 服务器 sys.pro.config 真源不动。
    JTMP=\$(mktemp \"\$REL_VSN_DIR/.sys.config.journal.XXXXXX\")
    trap 'rm -f \"\$JTMP\"' EXIT
    JOUT=\$(escript '$PROJECT_DIR/scripts/release/validate_boot_config.escript' \
      --journal-data-dir '$JOURNAL_DATA_DIR' --node-name '${NODE_NAME}@${NODE_HOST}' \
      --release-lib-dir '$RELEASE_DIR/lib' \
      $REKEY_FLAG --write \"\$JTMP\" \"\$REL_SYS\" 2>&1 \
      | grep -E '^(CONFIG_KEYS_|BOOT_CONFIG=|journal_data_dir=|JOURNAL_STORE=|journal_machine_version=)' || true)
    if [ -z \"\$JOUT\" ]; then echo GUARD_APPLY_NO_VERDICT; exit 1; fi
    if ! printf '%s\n' \"\$JOUT\" | grep -qx 'CONFIG_KEYS_OK' \
       || ! printf '%s\n' \"\$JOUT\" | grep -q '^BOOT_CONFIG=PASS'; then
      printf '%s\n' \"\$JOUT\"
      exit 1
    fi
    if cmp -s \"\$JTMP\" \"\$REL_SYS\"; then
      echo 'journal_dir_source=sys.pro.config'
    else
      chmod --reference=\"\$REL_SYS\" \"\$JTMP\"
      mv -f \"\$JTMP\" \"\$REL_SYS\"
      echo 'journal_dir_source=DEPLOY_JOURNAL_DATA_DIR'
    fi
  fi
  GUARD_OUT=\$(escript '$PROJECT_DIR/scripts/release/validate_boot_config.escript' \
    --node-name '${NODE_NAME}@${NODE_HOST}' --release-lib-dir '$RELEASE_DIR/lib' \
    $REKEY_FLAG \"\$REL_SYS\" 2>&1 \
    | grep -E '^(CONFIG_KEYS_|BOOT_CONFIG=|journal_data_dir=|JOURNAL_STORE=|journal_machine_version=)' || true)
  JOURNAL_DIR=\$(printf '%s\n' \"\$GUARD_OUT\" | sed -n 's/^journal_data_dir=//p')
  if ! printf '%s\n' \"\$GUARD_OUT\" | grep -q '^BOOT_CONFIG=PASS' || [ -z \"\$JOURNAL_DIR\" ]; then
    printf '%s\n' \"\$GUARD_OUT\"
    exit 1
  fi
  if [ -n '$JOURNAL_DATA_DIR' ] && [ \"\$JOURNAL_DIR\" != '$JOURNAL_DATA_DIR' ]; then
    echo 'journal_dir_override_mismatch'
    exit 1
  fi
  # Journal 启动时才建 <data_dir>/ra；这里先建根目录并验可写，把「卷未挂载/只读」
  # 提前到停机之前暴露。
  install -d -m 0700 -- \"\$JOURNAL_DIR\" 2>&1 || { echo \"journal_data_dir_create_failed \$JOURNAL_DIR\"; exit 1; }
  test -w \"\$JOURNAL_DIR\" || { echo \"journal_data_dir_unwritable \$JOURNAL_DIR\"; exit 1; }
  printf 'journal_data_dir=%s\n' \"\$JOURNAL_DIR\"
  printf '%s\n' \"\$GUARD_OUT\" | grep -E '^(JOURNAL_STORE=|journal_machine_version=)' || true
  "
}
# Current release's versioned probe must run while the exact old reader is
# alive, before even the boot guard can reach incomplete rekey resume.
if [ "$OFFLINE_UPGRADE" -eq 1 ]; then
  offline_reader_proof before
else
  snapshot_old_reader
fi
BOOT_GUARD_OK=0
if BOOT_GUARD_OUT="$(boot_guard_run)"; then
  BOOT_GUARD_OK=1
elif [ "$OFFLINE_UPGRADE" -eq 1 ] \
     && printf '%s\n' "${BOOT_GUARD_OUT:-}" | grep -q '^BOOT_CONFIG=FAIL journal_rekey_txn_incomplete'; then
  # 同一候选的中断续跑：resume 收敛遗留事务后重跑一次守卫；仍失败则按下方通用失败处置。
  # resume 之前先核对事务清单的目标名：外来候选的遗留事务绝不代为恢复（resume 会改写
  # 目录身份，恢复错目标后只能 reverse-rekey 返工）；清单不可读或目标名不是本候选 →
  # 拒绝并给处置提示。清单格式见重签工具文档（顶层字符串键 "new" = 完整 name@host）。
  [ "$OLD_NODE_STOPPED" -eq 1 ] || fail "旧 writer 仍在线，拒绝自动恢复重签事务"
  JDIR_TXN="$(printf '%s\n' "${BOOT_GUARD_OUT:-}" | sed -n 's/^journal_data_dir=//p' | head -n 1)"
  # 清单由工具按固定契约写：顶层字符串键 "new"（完整 name@host，值域无引号字符），
  # sed 提取安全；取最新一份清单。
  TXN_TARGET="$(ssh_capture "
    NEWEST=\$(ls -t '$JDIR_TXN'/rekey-txn/*.json 2>/dev/null | head -n 1 || true)
    [ -n \"\$NEWEST\" ] && sed -n 's/.*\"new\"[[:space:]]*:[[:space:]]*\"\([^\"]*\)\".*/\1/p' \"\$NEWEST\" | head -n 1
    exit 0
  " 2>/dev/null || true)"
  if [ -n "$JDIR_TXN" ] && [ -z "$TXN_TARGET" ]; then
    # 无清单（如仅剩 lock 的跨版本残留）：resume 无清单可循，交由工具 resume 判定。
    :
  elif [ "$TXN_TARGET" != "${NODE_NAME}@${NODE_HOST}" ]; then
    fail "遗留重签事务的目标节点名是 ${TXN_TARGET:-<不可读>}，不是本候选 ${NODE_NAME}@${NODE_HOST}：拒绝代为恢复。
  处置：用目标候选完成该次发布，或按部署手册「重签中断」人工核查 $JDIR_TXN/rekey-txn/ 后处置
  （reverse-rekey 返工或按工具文档清理）；禁止在身份未确定时启动任何候选。"
  fi
  log "恢复处理器：JDIR=$JDIR_TXN 目标=${TXN_TARGET:-<无清单>}，开始 status/resume 判定"
  TXN_STATE="$(ssh_capture "escript '$PROJECT_DIR/scripts/release/journal_node_rekey.escript' status '$JDIR_TXN' 2>/dev/null | sed -n 's/^REKEY_TXN=//p' | head -n 1" 2>/dev/null || true)"
  log "恢复处理器：status=$TXN_STATE"
  if [ -n "$JDIR_TXN" ] && printf '%s\n' "$TXN_STATE" | grep -qE '^(INCOMPLETE|CORRUPT)$' \
     && ssh_exec "escript '$PROJECT_DIR/scripts/release/journal_node_rekey.escript' resume '$JDIR_TXN'"; then
    log "遗留重签事务已 resume，重跑启动前守卫"
    if BOOT_GUARD_OUT="$(boot_guard_run)"; then
      BOOT_GUARD_OK=1
    fi
  fi
fi
if [ "$BOOT_GUARD_OK" -ne 1 ]; then
  JOURNAL_STORE_HINT="$(journal_store_hint "${BOOT_GUARD_OUT:-}")"
  if [ -n "$JOURNAL_STORE_HINT" ]; then
    fail "候选 sys.config 未通过启动前校验，未启停任何节点：
${BOOT_GUARD_OUT:-（远端校验未产出判定行，用 -v 查看详情）}$JOURNAL_STORE_HINT$UPGRADE_HINT"
  fi
  fail "候选 sys.config 未通过启动前校验，未启停任何节点：
${BOOT_GUARD_OUT:-（远端校验未产出判定行，用 -v 查看详情）}
  修复：按上方 BOOT_CONFIG=FAIL 的原因补齐配置真源 $PROJECT_DIR/config/sys.pro.config
  （块形状见 config/sys.config.example 的 {imboy_journal, [...]} 段），或在 .env.deploy 设
  DEPLOY_JOURNAL_DATA_DIR=/var/lib/imboy/journal 由发布写入候选 release，然后重试。蓝绿模式下旧节点仍在线。
  journal_rekey_txn_incomplete 的处置：同一候选重试 api --offline（自动 resume）；确认遗留事务
  目标名不是本候选时，先按部署手册「重签中断」人工核查 <journal_dir>/rekey-txn/ 再处置。$UPGRADE_HINT"
fi
JOURNAL_DIR_SOURCE="$(printf '%s\n' "$BOOT_GUARD_OUT" | sed -n 's/^journal_dir_source=//p')"
ok "启动前配置校验通过，Journal 数据目录就绪: $(printf '%s\n' "$BOOT_GUARD_OUT" | sed -n 's/^journal_data_dir=//p')${JOURNAL_DIR_SOURCE:+（来源 $JOURNAL_DIR_SOURCE）}"
ok "Journal 落盘存储身份校验通过（候选节点 ${NODE_NAME}@${NODE_HOST}）: $(printf '%s\n' "$BOOT_GUARD_OUT" | sed -n 's/^JOURNAL_STORE=//p')"
PERSISTED_NODE="$(printf '%s\n' "$BOOT_GUARD_OUT" \
  | sed -nE 's/^JOURNAL_STORE=(BOUND node=|REKEY_REQUIRED persisted=)([^ ]+).*/\2/p')"
if [ -n "$PERSISTED_NODE" ]; then
  [[ "$PERSISTED_NODE" =~ ^[a-zA-Z0-9_-]+@127\.0\.0\.1$ ]] \
    || fail "Journal 落盘节点不是唯一的本机节点；拒绝启停"
  if [ -n "${ACTIVE_NODE_FULL:-}" ] && [ "$UPGRADE_PENDING" -eq 0 ]; then
    [ "$PERSISTED_NODE" = "$ACTIVE_NODE_FULL" ] \
      || fail "已验证旧 release 的节点身份与 Journal 落盘成员不一致；拒绝启停"
  fi
fi
ok "release 已安装，vm.args 已写入 / Release installed, vm.args written"
ssh_exec "rm -rf -- '$BUILD_OUTPUT_DIR'" || log "警告：本次构建目录清理失败: $BUILD_OUTPUT_DIR"

# =============================================================================
# 4.5️⃣ 启动前 Expand schema / Apply additive schema before node startup
#
# 新代码可能在启动或健康检查阶段就引用新增字段，因此 expand 必须早于新节点启动。
# 完整迁移仍由切流后的显式 db migrate 执行。
# =============================================================================
phase "迁移预检与新节点启动"
if [ "$OFFLINE_UPGRADE" -eq 1 ]; then
  START_AUTO_MIGRATE=false
  # P0-03：停旧节点之前判定是否需要升级前整库备份。仅 C 类升级
  # （candidate MV > on-disk MV）需要；A/B 同版本换名/普通升级跳过整库备份。
  # 不可判定（unknown/none 且已有成员）必须在停旧节点前拒绝（正常已由启动守卫拒绝）。
  if ! journal_upgrade_backup_decision; then
    fail "无法在停旧节点之前判定是否需要 Journal 升级前备份（journal_upgrade_backup=undecidable）：
$(printf '%s\n' "${BOOT_GUARD_OUT:-}" | grep -E '^(BOOT_CONFIG=|JOURNAL_STORE=|journal_machine_version=)' || true)
  处置：按启动守卫判定行核对 release/on_disk 机器版本；unknown/none 且已有落盘成员一律拒绝，
  禁止停旧节点或绕过守卫。修复 release/数据目录可读性后以同一候选重试 api --offline。"
  fi
  offline_upgrade_db probe || fail "候选数据库预检未通过"
  if [ "$OLD_NODE_STOPPED" -eq 0 ]; then
    offline_reader_proof before
    UPGRADE_STOPPED_ACTIVE=1
  fi
  stop_old_node
  if [ "$UPGRADE_STOPPED_ACTIVE" -eq 1 ]; then offline_reader_proof stopped; fi
  run_deploy_hook IMBOY_DEPLOY_POST_STOP_HOOK post_stop
  # B-31 ①：仅 C 类升级（candidate machine version > on-disk）做升级前一致性备份；
  # 同版本（A/B）跳过整库备份（不 cp -a 整个 Journal 目录、不产生 .preupgrade-*），
  # 直接进入身份重签（只改身份元数据）。备份先于重签：恢复点同时保住升级前身份与
  # 机器版本状态。磁盘不足或备份失败即中止，候选不启动；维护标记尚未写入时 fail()
  # 自动恢复链可拉回旧节点。
  if [ "$JOURNAL_BACKUP_NEEDED" -eq 1 ]; then
    backup_journal_before_upgrade || fail "Journal 升级前一致性备份失败，候选未启动；数据目录未做任何变更。按上方提示处置后以同一候选重试 api --offline"
  else
    log "Journal 升级前整库备份跳过（$JOURNAL_BACKUP_REASON）；同版本发布不复制整库数据目录，仅做身份重签"
  fi
  run_deploy_hook IMBOY_DEPLOY_PRE_REKEY_HOOK pre_rekey
  # T3 动态节点名合同：Journal 落盘成员与候选节点名不一致时，在离线窗口内对
  # 数据目录做原地身份重签（支持变长名、事务化、可 resume）。失败即中止发布，
  # 不允许以旧身份或半完成状态启动候选。
  rekey_journal_identity || fail "Journal 原地重签失败，未启动新节点；数据目录保留原状，可按上方提示 resume 后重试"
  run_deploy_hook IMBOY_DEPLOY_POST_REKEY_HOOK post_rekey
  # 重签后、启动前的严格复核：目标完整名 + 不带 --rekey-pending——落盘成员必须是候选名
  # 本身，且任何未完成重签事务都会在此拒绝（凡未完成事务，启动路径必须拒绝）。
  STRICT_OUT="$(ssh_capture "
    : imboy-post-rekey-strict-gate
    set -eu
    REL_VSN_DIR=\$(find '$RELEASE_DIR/releases' -maxdepth 1 -mindepth 1 -type d | sort -V | tail -1)
    command -v escript >/dev/null 2>&1 || exit 1
    escript '$PROJECT_DIR/scripts/release/validate_boot_config.escript' \
      --node-name '${NODE_NAME}@${NODE_HOST}' --release-lib-dir '$RELEASE_DIR/lib' \
      \"\$REL_VSN_DIR/sys.config\" 2>&1 \
      | grep -E '^(CONFIG_KEYS_|BOOT_CONFIG=|journal_data_dir=|JOURNAL_STORE=|journal_machine_version=)' || true
  ")" || STRICT_OUT=""
  printf '%s\n' "${STRICT_OUT:-}" | grep -q '^BOOT_CONFIG=PASS' \
    || fail "重签后严格校验未通过（目标 ${NODE_NAME}@${NODE_HOST}），候选未启动：
${STRICT_OUT:-（守卫未产出判定行）}$(journal_store_hint "${STRICT_OUT:-}")$UPGRADE_HINT
  落盘成员不是候选名本身或存在未完成重签事务时都会在此拒绝；处置见部署手册「重签中断」。"
  ok "重签后严格校验通过（候选 ${NODE_NAME}@${NODE_HOST}）: $(printf '%s\n' "${STRICT_OUT:-}" | sed -n 's/^JOURNAL_STORE=//p')"
  offline_upgrade_db migrate || fail "离线迁移失败，未启动新节点"
elif [ "$CURRENT_COLOR" = "none" ]; then
  log "首次安装由 application boot 执行完整迁移，跳过针对既有 schema 的 expand"
else
  run_expand_migrations
fi

# =============================================================================
# 5️⃣ 启动新节点 + 轮询确认就绪 / Start new node + poll for readiness
# =============================================================================
# legacy → 蓝绿首次割接必须先停旧 writer；失败时 fail() 会恢复旧节点。
if [ "$CURRENT_COLOR" = legacy ]; then
  [ "$LEGACY_STOP_ACK" = "I-CONFIRM-OLD-WRITER-STOPPED" ] \
    || fail "legacy 首次割接要求在 .env.deploy 配置 DEPLOY_LEGACY_STOP_ACK"
  snapshot_old_reader
  stop_old_node
else
  snapshot_old_reader
fi

log "启动新节点 (port=$APP_PORT)... / Starting new node..."
start_candidate "$APP_PORT" "$TSID_NODE_ENV"
prepare_candidate_reader

# 轮询取代原来的固定 sleep 5，在慢服务器上不会误报失败
# Polling replaces fixed sleep 5; won't false-fail on slow servers
# C-51：探 /healthz + 校验版本，而不是只看端口有没有被监听。
# 失败信息刻意点名"可能是残留进程"——这是实际最常见的原因，
# 直接写出来能省掉一轮排查。
wait_for_health "$APP_PORT" "$VSN" || {
  dump_new_node_boot_logs
  fail "新节点 ${HEALTH_TIMEOUT_SECS}s 内未就绪或版本不符 / Node not ready or version mismatch within ${HEALTH_TIMEOUT_SECS}s (port=$APP_PORT, expect=$VSN)。
  常见原因：新版本启动即崩（见上方日志摘录，如 strict 校验缺配置拒启）；
  或目标色端口上有上一次部署的残留进程（排查：ssh -p $SERVER_PORT $SERVER_HOST \"ss -tlnp 'sport = :$APP_PORT'\" 并确认进程的 -root 目录）。
  完整日志：$RELEASE_DIR/log/"
}
ok "新节点已就绪且版本匹配 (port=$APP_PORT, vsn=$VSN) / New node ready, version verified"
run_deploy_hook IMBOY_DEPLOY_POST_HEALTH_HOOK post_health
require_running_release_identity "$APP_PORT" "$RELEASE_DIR" "$SOURCE_HEAD" \
  || fail "候选实际 node()/监听进程与原始发布提交不匹配，拒绝切流"
# S6：离线 C 类升级在候选已就绪、切流之前记录升级后基线（文件指纹 sidecar）。
# 之后任何业务写入都会使 rollback 的 verify-baseline 失败并拒绝自动恢复，避免
# 恢复升级前备份静默丢失升级后已接受的写入。
if [ "$OFFLINE_UPGRADE" -eq 1 ] && [ "$JOURNAL_BACKUP_NEEDED" -eq 1 ]; then
  record_journal_postupgrade_baseline \
    || fail "记录 Journal 升级后基线失败，拒绝切流；候选已就绪但未切流，维护状态保留。
  处置：核查远端 $PROJECT_DIR/scripts/release/journal_backup_manifest.escript 与 Journal 数据目录
  可读性后，以同一候选重试 api --offline 续跑；禁止删除备份或数据目录绕过。"
fi

if [ "$BOUNDARY_SCHEMA_REQUIRED" -eq 1 ] && [ -n "$OLD_PORT" ]; then
  [ "$(probe_boundary_schema)" = 1 ] \
    || fail "C2G boundary 最终 schema/backlog 校验失败，拒绝切流"
fi

# =============================================================================
# 6️⃣ 切换 Nginx upstream / Switch Nginx upstream
# 首次部署必须预置蓝/绿 upstream。无法证明切流完成时 fail-closed，禁止成功后再要求手工补配置。
# =============================================================================
check_candidate_pg30_pretraffic

pin_release_for_port "$APP_PORT" "$RELEASE_DIR" || fail "无法绑定候选 release 身份，拒绝切流"
phase "切流与旧节点停止"
if [ -n "$OLD_PORT" ]; then
  log "切换 Nginx: $OLD_PORT → $APP_PORT..."
  switch_nginx "$OLD_PORT" "$APP_PORT" || fail "Nginx 切流失败"
  TRAFFIC_SWITCHED=1
  ok "Nginx 已切换至 $TARGET_COLOR / Nginx switched to $TARGET_COLOR"
elif [ "$CURRENT_COLOR" = none ]; then
  [ "$(probe_nginx_port)" = "$APP_PORT" ] \
    || fail "首次安装的 Nginx upstream 未指向目标端口 $APP_PORT"
  TRAFFIC_SWITCHED=1
  ok "首次安装沿用已预置的 $TARGET_COLOR upstream"
else
  fail "内部状态错误：缺少旧端口却进入切流阶段"
fi

# Nginx reload 只切换新连接；既有 WebSocket 仍停留在旧节点。完整迁移前必须
# 显式停止旧节点并确认端口关闭，不能把 reload 误当成 connection drain。
if [ "$SKIP_MIGRATE" -eq 0 ]; then
  stop_old_node
fi

# =============================================================================
# 7️⃣ 数据库迁移 / Run remaining DB migrations（切流并 drain 之后）
#
# 为什么完整迁移在 drain 之后：Nginx reload 只影响新连接，旧 WebSocket 会继续
# 承载业务；必须停止旧节点并确认端口关闭，才能执行可能含 contract 的完整迁移。
#
# 切流前的 run_expand_migrations 只执行显式批准的、旧代码兼容的增量 DDL，
# 解决新代码在切流瞬间依赖新列的问题；其余迁移仍须遵循 expand/contract 纪律：
#     - 新增列/表（expand）必须先于依赖它的新代码发布，或新代码能容忍其缺失
#     - 删除列/表（contract）只能在旧代码彻底下线后的**下一次**发布里做
#   本次调整解决的是"expand 迟于切流"与"contract 撞上旧节点"两个相反时序，
#   不是免除迁移评审。
#
# 迁移失败时**不自动重启旧节点**：此刻 schema 可能已部分应用，旧版本兼容性未知。
# 除首次安装和 C2G boundary bootstrap 外，新节点固定传
# IMBOY_AUTO_MIGRATE=false；否则 imboy_app:start/2 会在健康检查前先跑完整迁移，
# 使本节的切流后时序沦为重复执行而非真实门禁。
# =============================================================================
phase "完整迁移与最终检查"
if [ "$OFFLINE_UPGRADE" -eq 1 ]; then
  offline_upgrade_db verify || fail "切流后数据库台账核验失败"
  ssh_exec "rm -- '$UPGRADE_MARKER' && rm -f -- '$UPGRADE_MARKER.reader-floor-v4'" || fail "维护升级状态未能清除"
elif [ "$SKIP_MIGRATE" -eq 1 ]; then
  log "跳过数据库迁移（--no-migrate）/ Skipping DB migrations"
elif [ "$CURRENT_COLOR" = "none" ]; then
  ok "首次安装已在健康检查前完成 bootstrap 迁移 / Bootstrap migrations completed during startup"
elif [ "$BOUNDARY_BOOTSTRAP" -eq 1 ]; then
  ok "C2G boundary 已在新节点接流量前完成并登记 / Boundary migrations completed before traffic"
else
  log "执行数据库迁移... / Running DB migrations..."
  # CTL_NODE 必须显式指定为本次刚启动的节点名，Makefile 默认值 imboy@127.0.0.1
  # 与 vm.args 里实际写入的 ${NODE_NAME}@${NODE_HOST} 不一致，不传会报
  # "cannot reach 'imboy@127.0.0.1'" 并中止部署（实测复现）。同理 cookie
  # 也必须显式传 IMBOY_CTL_COOKIE，否则 imboy_ctl 默认 cookie 与节点不一致，
  # 当 IMBOY_DEPLOY_COOKIE（如 .env.deploy 的旧值）不是当前值时连不上。
  # --local 模式迁移从 staging 读（与本次源码快照一致）；否则读 release 内 priv/migrations
  MIGRATE_CMD="db migrate"
  [ -n "$MIGRATE_STAGING" ] && MIGRATE_CMD="db migrate --dir $MIGRATE_STAGING"
  ssh_exec "cd '$PROJECT_DIR' && CTL_NODE='${NODE_NAME}@${NODE_HOST}' IMBOY_CTL_COOKIE='${COOKIE}' make ctl ARGS='$MIGRATE_CMD'" \
    || fail "数据库迁移失败 / DB migration failed。流量已切到新节点且 schema 可能部分应用。
  旧节点已停止；请先核对 schema_migrations_history 与兼容性，再决定是否人工恢复旧节点。
  $([ -n "$MIGRATE_STAGING" ] && echo "[--local] 迁移 staging 已保留供比对: $MIGRATE_STAGING")"
  # 迁移成功才清理 staging（-l 模式；失败时上面的 fail 已保留现场）
  if [ -n "$MIGRATE_STAGING" ]; then
    ssh_exec "rm -rf -- '$MIGRATE_STAGING'" \
      || log "警告：迁移 staging 清理失败（不影响部署，可手动 rm）: $MIGRATE_STAGING"
    ok "迁移 staging 已清理 / Migration staging cleaned"
  fi
  ok "数据库迁移完成 / DB migrations applied"
fi

finalize_candidate_reader

if [ "$BOUNDARY_CUTOVER_PENDING" -eq 1 ]; then
  [ "$(probe_boundary_schema)" = 1 ] \
    || fail "C2G boundary 最终 schema/backlog 校验失败，不写 cutover marker"
  ssh_exec "umask 077 && : > '$BOUNDARY_CUTOVER_MARKER'" \
    || fail "C2G boundary cutover marker 写入失败"
  ok "C2G boundary cutover 已完成并持久标记"
fi

# =============================================================================
# 完成 / Done
# =============================================================================
# 本次发布事务的节点名标记（.imboy-deploy-node-name，自动名续跑复用）随成功清除；
# 失败/中断时保留，保证同一命令重试拿到同一个名字。清除失败不影响发布结果。
if ssh_exec "rm -f '$PROJECT_DIR/.imboy-deploy-node-name'"; then
  log "发布事务节点名标记已清除（$PROJECT_DIR/.imboy-deploy-node-name）"
else
  log "警告：节点名事务标记清理失败（不影响本次部署，可手工删除）"
fi
echo
ok "蓝绿部署完成 / Blue-green deploy complete"
printf -- "----------------------------------------------\n"
printf "%-22s %s\n" "版本 / Version:"  "$VSN"
printf "%-22s %s\n" "节点 / Node:"     "${NODE_NAME}@${NODE_HOST}"
printf "%-22s %s\n" "环境 / Slot:"     "$TARGET_COLOR"
printf "%-22s %s\n" "端口 / Port:"     "$APP_PORT"
printf "%-22s %s\n" "目录 / Dir:"      "$RELEASE_DIR"
printf -- "----------------------------------------------\n"
