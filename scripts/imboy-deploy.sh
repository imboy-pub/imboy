#!/usr/bin/env bash
# =============================================================================
# imboy 统一部署入口 / Unified deploy entry point
#
# 用法 / Usage:
#   bash scripts/imboy-deploy.sh <component> [-v] [-l] [--env-file PATH]
#
# Component:
#   all       全量部署（需 -l）：api（内含 migrate）→ admin → cs → web
#   api       部署 Erlang 后端（蓝绿或按需转离线流程；未验证的历史固定名仍拒绝，
#             已通过身份检查的重签与边界迁移可能进入维护窗口）
#   admin     仅部署 React 管理后台（本地构建 + 上传）
#   cs        部署托管客服 Widget 网关（构建/暂存 → 复用 api 蓝绿 → 原子激活 → smoke）
#   web       仅部署 Flutter Web 独立站点（本地构建，需 -l）
#   migrate   仅在另一蓝绿节点已停止后执行数据库迁移
#   rollback  回滚：将 Nginx 切回旧节点端口
#
# 前置条件 / Prerequisites:
#   1. cp scripts/.env.deploy.example scripts/.env.deploy
#   2. 编辑默认配置，或通过 --env-file 指定某套客户配置
#   3. 确保本机已配置 SSH 免密登录（ssh-copy-id）
#
# 示例 / Examples:
#
#   bash scripts/imboy-deploy.sh all -l
#   bash scripts/imboy-deploy.sh api -v -l
#   bash scripts/imboy-deploy.sh api -v -l --env-file ~/.config/imboy/acme.env
#   bash scripts/imboy-deploy.sh admin
#   bash scripts/imboy-deploy.sh cs -v -l --env-file ~/.config/imboy/acme.env
#   bash scripts/imboy-deploy.sh migrate
#   bash scripts/imboy-deploy.sh rollback
#   bash scripts/imboy-deploy.sh web
#   bash scripts/imboy-deploy.sh web -l
# =============================================================================
set -Eeuo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ENV_FILE="$SCRIPT_DIR/.env.deploy"
COMPONENT="${1:-all}"
COMMAND_STARTED=$SECONDS
API_PHASE_STARTED=$SECONDS
API_PHASE_NAME="本地配置预检"

usage() {
  echo "用法: bash scripts/imboy-deploy.sh <all|api|admin|cs|web|migrate|rollback> [-v|--verbose] [-l|--local] [--env-file PATH]"
  echo "      bash scripts/imboy-deploy.sh all -l                    # 全量：api + admin + cs + web（后端恰一次）"
  echo "      bash scripts/imboy-deploy.sh all --offline -l          # 全量，后端按发布提交绑定节点身份，走离线维护"
  echo "      注：生产后端只接受已提交发布内容，node()=prod_<Git SHA 前9–40位，默认9位>@127.0.0.1；既有 Journal 按离线时序校验。"
  echo "      bash scripts/imboy-deploy.sh migrate --offline [-v] [-l] [--env-file PATH]"
  echo "      bash scripts/imboy-deploy.sh api --offline [-v] [-l] [--env-file PATH] [--c2g-backfill]"
  echo "      bash scripts/imboy-deploy.sh cs --skip-backend          # 仅发布 CS 面（后端不动）"
  echo "      --c2g-backfill：api 发布在候选就绪后、切流前对存量群做一次 Journal C2G 接管回填"
}

case "$COMPONENT" in
  all|api|admin|cs|web|migrate|rollback) ;;
  *) usage; exit 1 ;;
esac

shift || true
DEPLOY_ARGS=()
LOCAL_MODE=0
VERBOSE=0
CS_SKIP_BACKEND=0
OFFLINE_MIGRATE=0
OFFLINE_UPGRADE=0
C2G_BACKFILL=0
while [[ $# -gt 0 ]]; do
  case "$1" in
    -v|--verbose) DEPLOY_ARGS+=(-v); VERBOSE=1; shift ;;
    -l|--local) DEPLOY_ARGS+=(-l); LOCAL_MODE=1; shift ;;
    --offline)
      case "$COMPONENT" in
        migrate) OFFLINE_MIGRATE=1 ;;
        api) OFFLINE_UPGRADE=1; DEPLOY_ARGS+=(--offline) ;;
        all) OFFLINE_UPGRADE=1; DEPLOY_ARGS+=(--offline) ;;
        *) echo "--offline 仅适用于 api、all 或 migrate" >&2; exit 1 ;;
      esac
      shift ;;
    --c2g-backfill)
      [[ "$COMPONENT" == api ]] || { echo "--c2g-backfill 仅适用于 api 组件" >&2; usage; exit 1; }
      C2G_BACKFILL=1; DEPLOY_ARGS+=(--c2g-backfill); shift ;;
    --skip-backend)
      [[ "$COMPONENT" == cs ]] || { echo "--skip-backend 仅适用于 cs 组件" >&2; usage; exit 1; }
      CS_SKIP_BACKEND=1; shift ;;
    --env-file)
      [[ $# -ge 2 && -n "$2" ]] || { echo "--env-file 缺少路径" >&2; usage; exit 1; }
      ENV_FILE="$2"; shift 2 ;;
    --env-file=*)
      ENV_FILE="${1#*=}"
      [[ -n "$ENV_FILE" ]] || { echo "--env-file 缺少路径" >&2; usage; exit 1; }
      shift ;;
    *) usage; exit 1 ;;
  esac
done

# CS 组件部署 helper（CSD-CLI-01）：纯函数在 SSH 前 allowlist 校验即用，
# deploy_cs 在主分派处调用。cs/all 组件与 api 组件（收尾自动同步 CS 面）加载，
# 其余组件零依赖、零行为变化。
# 此处在日志函数定义之前 source，其独立 source 的兜底日志函数会被下方正式定义覆盖。
if [[ "$COMPONENT" == cs || "$COMPONENT" == all || "$COMPONENT" == api ]]; then
  # shellcheck source=lib/cs_deploy.sh
  source "$SCRIPT_DIR/lib/cs_deploy.sh"
fi

# Web 组件部署 helper：web 独立发布；all 现在包含 web（api + admin + cs + web），
# 都需要它。web 为本地 Flutter 构建，只支持 -l（见下方 all 的校验）。
if [[ "$COMPONENT" == web || "$COMPONENT" == all ]]; then
  # shellcheck source=lib/web_deploy.sh
  source "$SCRIPT_DIR/lib/web_deploy.sh"
fi

# 生产配置键预检（api/cs/all 都级联 backend；admin 不碰后端不检查）。
# 惰性 source：check_prod_config 依赖下方 ok/fail/SSH_OPTS 定义。
if [[ "$COMPONENT" == api || "$COMPONENT" == cs || "$COMPONENT" == all ]]; then
  # shellcheck source=lib/check_prod_config.sh
  source "$SCRIPT_DIR/lib/check_prod_config.sh"
fi

if [[ "$ENV_FILE" != /* ]]; then
  ENV_FILE="$PWD/$ENV_FILE"
fi

# ---------- 加载配置 / Load config ----------
if [[ ! -f "$ENV_FILE" || ! -r "$ENV_FILE" ]]; then
  echo "❌ 未找到 $ENV_FILE"
  echo "   请创建可读配置文件，或使用 --env-file PATH 指定"
  exit 1
fi
ENV_FILE="$(cd "$(dirname "$ENV_FILE")" && pwd -P)/$(basename "$ENV_FILE")"
# 环境中的旧显式配置也只是断言；不让配置文件静默掩盖冲突。
INHERITED_DEPLOY_NODE_NAME=${DEPLOY_NODE_NAME:-}
INHERITED_DEPLOY_NODE_HOST=${IMBOY_DEPLOY_NODE_HOST:-}
# shellcheck source=/dev/null
source "$ENV_FILE"

# Web is an independent local Flutter build, before backend/version/SSH setup.
if [[ "$COMPONENT" == web ]]; then
  # shellcheck source=lib/web_deploy.sh
  source "$SCRIPT_DIR/lib/web_deploy.sh"
  web_deploy "$LOCAL_MODE"
  exit $?
fi

# 发布 Backend 时版本由同一个完整 Git 提交提供；独立操作仍需指定目标版本。
BACKEND_RELEASE=0
if [[ "$COMPONENT" == api || "$COMPONENT" == all || ( "$COMPONENT" == cs && "$CS_SKIP_BACKEND" -eq 0 ) ]]; then
  BACKEND_RELEASE=1
fi

# 必填项校验
for var in SERVER_HOST SERVER_PORT SERVER_USER \
           DEPLOY_PROJECT_DIR DEPLOY_BRANCH \
           DEPLOY_BLUE_PORT DEPLOY_GREEN_PORT DEPLOY_COOKIE NGINX_CONF PRODADM_CONF \
           ADMIN_BUILD_DIR ADMIN_REMOTE_DIR \
           DB_CONTAINER DB_NAME DB_USER; do
  [[ -n "${!var:-}" ]] || { echo "❌ .env.deploy 缺少必填项: $var"; exit 1; }
done
if [[ "$BACKEND_RELEASE" -eq 0 && -z "${DEPLOY_VSN:-}" ]]; then
  echo "❌ .env.deploy 缺少必填项: DEPLOY_VSN"
  exit 1
fi

# ---------- 颜色日志 ----------
log()  { echo -e "\033[36m[$(date '+%H:%M:%S')] $*\033[0m"; }
ok()   { echo -e "\033[32m✓ $*\033[0m"; }
warn() { echo -e "\033[33m⚠ $*\033[0m"; }
fail() { echo -e "\033[31m✗ $*\033[0m" >&2; exit 1; }

api_phase() {
  [[ "$COMPONENT" == api ]] || return 0
  log "API 阶段耗时: $API_PHASE_NAME=$((SECONDS - API_PHASE_STARTED))s"
  API_PHASE_NAME="$1"
  API_PHASE_STARTED=$SECONDS
}

api_finish() {
  [[ "$COMPONENT" == api ]] || return 0
  api_phase "完成"
  log "API 整条命令耗时: $((SECONDS - COMMAND_STARTED))s | exit=$1"
}
trap 'api_finish "$?"' EXIT

git_source_head() {
  local repo="$1" label="$2" head
  head="$(git -C "$repo" rev-parse HEAD 2>/dev/null)" \
    || fail "$label 不是可读取的 Git 工作树"
  [[ "$head" =~ ^[0-9a-f]{40}$ ]] || fail "$label Git HEAD 非法"
  printf '%s\n' "$head"
}

# 发布源码脏树门（fail-closed）：发布内容必须与 source_head 对应的提交一致。
# 确要带脏工作树发布时，export IMBOY_DEPLOY_ALLOW_DIRTY=1 显式放行（降级为 warn）。
require_clean_source() {
  local repo="$1" label="$2" mode="$3" dirty
  dirty="$(git -C "$repo" status --porcelain --untracked-files=normal)"
  [[ -z "$dirty" ]] && return 0
  # 自诊断：先报源码路径与脏明细（前 10 行），再给处置建议。
  printf '%s: source=%s\n' "$label" "$repo" >&2
  printf '%s: 脏明细（untracked 也算脏，前 10 行）:\n' "$label" >&2
  printf '%s\n' "$dirty" | head -n 10 >&2 || true
  if [[ "$mode" != release && "${IMBOY_DEPLOY_ALLOW_DIRTY:-0}" == "1" ]]; then
    if [[ "$mode" == worktree ]]; then
      warn "$label 存在未提交或未跟踪改动（明细见上）；IMBOY_DEPLOY_ALLOW_DIRTY=1 显式放行，按当前工作树发布（source_head 仅记录 Git HEAD 基线）" >&2
    else
      warn "$label 存在未提交或未跟踪改动（明细见上）；IMBOY_DEPLOY_ALLOW_DIRTY=1 显式放行，本次远端 Git 发布不会包含这些本地改动" >&2
    fi
    return 0
  fi
  if [[ "$mode" == release ]]; then
    fail "$label 存在未提交或未跟踪改动；生产 release 必须绑定完整 Git 提交，不支持 IMBOY_DEPLOY_ALLOW_DIRTY=1。请使用干净发布检出，不修改当前工作区。"
  fi
  if [[ "$mode" == worktree ]]; then
    fail "$label 存在未提交或未跟踪改动（明细见上）；发布内容与 source_head 将不一致——先 commit（或 stash）再发布，或 export IMBOY_DEPLOY_ALLOW_DIRTY=1 显式放行"
  fi
  fail "$label 存在未提交或未跟踪改动（明细见上）；本次远端 Git 发布不会包含这些本地改动——先 commit 再发布，或 export IMBOY_DEPLOY_ALLOW_DIRTY=1 显式放行"
}

valid_fqdn() {
  [[ "$1" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]*[a-zA-Z0-9])?(\.[a-zA-Z0-9]([a-zA-Z0-9-]*[a-zA-Z0-9])?)+$ ]]
}

# 所有 component 都在建立 SSH 前共享同一组 allowlist，避免 admin/rollback
# 绕过私有蓝绿实现内的校验后把配置内容拼进远端 shell。
[[ "$SERVER_HOST" =~ ^[a-zA-Z0-9._-]+$ ]] \
  || fail "SERVER_HOST 非法，拒绝建立 SSH"
[[ "$SERVER_USER" =~ ^[a-zA-Z_][a-zA-Z0-9_-]*$ ]] \
  || fail "SERVER_USER 非法，拒绝建立 SSH"
[[ "$SERVER_PORT" =~ ^[0-9]+$ ]] && [ "$SERVER_PORT" -ge 1 ] && [ "$SERVER_PORT" -le 65535 ] \
  || fail "SERVER_PORT 非法，拒绝建立 SSH"
[[ "$DEPLOY_BLUE_PORT" =~ ^[0-9]+$ ]] && [ "$DEPLOY_BLUE_PORT" -ge 1024 ] \
  && [ "$DEPLOY_BLUE_PORT" -le 65535 ] \
  || fail "DEPLOY_BLUE_PORT 非法，拒绝建立 SSH"
[[ "$DEPLOY_GREEN_PORT" =~ ^[0-9]+$ ]] && [ "$DEPLOY_GREEN_PORT" -ge 1024 ] \
  && [ "$DEPLOY_GREEN_PORT" -le 65535 ] \
  || fail "DEPLOY_GREEN_PORT 非法，拒绝建立 SSH"
[[ "$DEPLOY_BLUE_PORT" != "$DEPLOY_GREEN_PORT" ]] \
  || fail "蓝绿端口不得相同"
if [[ -n "${DEPLOY_LEGACY_PORT:-}" ]]; then
  [[ "$DEPLOY_LEGACY_PORT" =~ ^[0-9]+$ && "$DEPLOY_LEGACY_PORT" -ge 1024 \
     && "$DEPLOY_LEGACY_PORT" -le 65535 ]] \
    || fail "DEPLOY_LEGACY_PORT 非法"
  [[ "$DEPLOY_LEGACY_PORT" != "$DEPLOY_BLUE_PORT" \
     && "$DEPLOY_LEGACY_PORT" != "$DEPLOY_GREEN_PORT" ]] \
    || fail "DEPLOY_LEGACY_PORT 不得与蓝绿端口相同"
fi
if [[ -n "${DEPLOY_LEGACY_RELEASE_DIR:-}" ]]; then
  [[ "$DEPLOY_LEGACY_RELEASE_DIR" =~ ^/usr/local/imboy-[a-zA-Z0-9._-]+-[a-zA-Z0-9_-]+$ ]] \
    || fail "DEPLOY_LEGACY_RELEASE_DIR 不符合安全 release 路径模板"
  [[ -n "${DEPLOY_LEGACY_PORT:-}" ]] \
    || fail "配置 DEPLOY_LEGACY_RELEASE_DIR 时必须同时配置 DEPLOY_LEGACY_PORT"
fi
# Only backend startup needs a new node identity; admin/migrate/rollback keep
# their existing configuration and must not be blocked by unused TSID fields.
DEPLOY_TSID_DC_ID="${DEPLOY_TSID_DC_ID:-1}"
DEPLOY_TSID_DC_BITS="${DEPLOY_TSID_DC_BITS:-3}"
if [[ "$COMPONENT" == api || "$COMPONENT" == all || ("$COMPONENT" == cs && "$CS_SKIP_BACKEND" -eq 0) ]]; then
  [[ "$DEPLOY_TSID_DC_BITS" =~ ^(0|[1-9][0-9]?)$ ]] && [ "$DEPLOY_TSID_DC_BITS" -le 10 ] \
    || fail "DEPLOY_TSID_DC_BITS 必须位于 0..10"
  [[ "$DEPLOY_TSID_DC_ID" =~ ^(0|[1-9][0-9]{0,3})$ ]] && [ "$DEPLOY_TSID_DC_ID" -lt "$((1 << DEPLOY_TSID_DC_BITS))" ] \
    || fail "DEPLOY_TSID_DC_ID 超出 dc_bits 布局"
  TSID_MAX_NODE_ID=$(( (1 << (10 - DEPLOY_TSID_DC_BITS)) - 1 ))
  [[ "${DEPLOY_TSID_BLUE_NODE_ID:-}" =~ ^(0|[1-9][0-9]{0,3})$ \
     && "${DEPLOY_TSID_GREEN_NODE_ID:-}" =~ ^(0|[1-9][0-9]{0,3})$ ]] \
    && [ "$DEPLOY_TSID_BLUE_NODE_ID" -le "$TSID_MAX_NODE_ID" ] \
    && [ "$DEPLOY_TSID_GREEN_NODE_ID" -le "$TSID_MAX_NODE_ID" ] \
    && [ "$DEPLOY_TSID_BLUE_NODE_ID" -ne "$DEPLOY_TSID_GREEN_NODE_ID" ] \
    || fail "必须明确配置不同的蓝/绿 TSID node_id（0..$TSID_MAX_NODE_ID）"
fi
if [[ -n "${DEPLOY_LEGACY_STOP_ACK:-}" && "${DEPLOY_LEGACY_STOP_ACK}" != "I-CONFIRM-OLD-WRITER-STOPPED" ]]; then
  fail "DEPLOY_LEGACY_STOP_ACK 非法"
fi
[[ "$DEPLOY_PROJECT_DIR" =~ ^/[a-zA-Z0-9._/-]+$ && "$DEPLOY_PROJECT_DIR" != "/" \
   && "$DEPLOY_PROJECT_DIR" != *..* ]] \
  || fail "DEPLOY_PROJECT_DIR 必须是无 .. 的安全绝对路径"
[[ "$NGINX_CONF" =~ ^/[a-zA-Z0-9._/-]+$ && "$NGINX_CONF" != "/" \
   && "$NGINX_CONF" != *..* ]] \
  || fail "NGINX_CONF 必须是无 .. 的安全绝对路径"
[[ "$PRODADM_CONF" =~ ^/[a-zA-Z0-9._/-]+$ && "$PRODADM_CONF" != "/" \
   && "$PRODADM_CONF" != *..* ]] \
  || fail "PRODADM_CONF 必须是无 .. 的安全绝对路径"
if [[ -n "${CS_NGINX_CONF:-}" ]]; then
  [[ "$CS_NGINX_CONF" =~ ^/[a-zA-Z0-9._/-]+$ && "$CS_NGINX_CONF" != "/" \
     && "$CS_NGINX_CONF" != *..* ]] \
    || fail "CS_NGINX_CONF 必须是无 .. 的安全绝对路径"
fi
[[ "$ADMIN_REMOTE_DIR" =~ ^/www/wwwroot/[a-zA-Z0-9._/-]+$ \
   && "$ADMIN_REMOTE_DIR" != *..* ]] \
  || fail "ADMIN_REMOTE_DIR 必须位于 /www/wwwroot/<站点>"
[[ "$DEPLOY_COOKIE" =~ ^[a-zA-Z0-9_-]+$ ]] \
  || fail "DEPLOY_COOKIE 非法，拒绝建立 SSH"
if [ -n "${DEPLOY_JOURNAL_ADMIN_NODE:-}" ]; then
  [[ "$DEPLOY_JOURNAL_ADMIN_NODE" =~ ^[a-zA-Z0-9_-]+@127\.0\.0\.1$ ]] \
    && [[ "${DEPLOY_JOURNAL_ADMIN_COOKIE:-$DEPLOY_COOKIE}" =~ ^[a-zA-Z0-9_-]+$ ]] \
    || fail "独立 Journal ctl 身份非法，拒绝建立 SSH"
fi
if [[ "$BACKEND_RELEASE" -eq 1 ]]; then
  BACKEND_REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd -P)"
  BACKEND_SOURCE_HEAD="$(git_source_head "$BACKEND_REPO_ROOT" "Backend 源码")"
  require_clean_source "$BACKEND_REPO_ROOT" "Backend 源码" release
  committed_vsn="$(git -C "$BACKEND_REPO_ROOT" show "$BACKEND_SOURCE_HEAD:VERSION")" \
    || fail "完整发布提交不存在 VERSION，拒绝建立 SSH"
  [[ "$committed_vsn" =~ ^[a-zA-Z0-9._-]+$ ]] \
    || fail "已提交 VERSION 非法，拒绝建立 SSH"
  DEPLOY_VSN="${DEPLOY_VSN-$committed_vsn}"
fi
[[ "$DEPLOY_VSN" =~ ^[a-zA-Z0-9._-]+$ ]] \
  || fail "DEPLOY_VSN 非法，拒绝建立 SSH"
if [[ "$BACKEND_RELEASE" -eq 1 && "$committed_vsn" != "$DEPLOY_VSN" ]]; then
  fail "DEPLOY_VSN ($DEPLOY_VSN) 与已提交 VERSION ($committed_vsn) 不一致；不自动修改源码或 relx 配置"
fi
if [[ -n "${DEPLOY_NODE_NAME:-}" && ! "$DEPLOY_NODE_NAME" =~ ^[a-zA-Z0-9_-]+$ ]]; then
  fail "DEPLOY_NODE_NAME 非法，拒绝建立 SSH"
fi
# Journal 数据目录（可选）：指定后 api 发布把它写进候选 release 的 {imboy_journal, data_dir}
# （服务器 sys.pro.config 真源不改；留空 = 以真源为准）。路径会拼进远端 shell，只放行安全字符。
if [[ ( "$COMPONENT" == api || "$COMPONENT" == all ) && -n "${DEPLOY_JOURNAL_DATA_DIR:-}" ]]; then
  [[ "$DEPLOY_JOURNAL_DATA_DIR" =~ ^/[A-Za-z0-9._/@+-]+$ && "$DEPLOY_JOURNAL_DATA_DIR" != "/" \
     && "$DEPLOY_JOURNAL_DATA_DIR" != *..* && "$DEPLOY_JOURNAL_DATA_DIR" != */ ]] \
    || fail "DEPLOY_JOURNAL_DATA_DIR 必须是无 .. 、不以 / 结尾的绝对路径，如 /var/lib/imboy/journal"
fi

if [[ "$OFFLINE_MIGRATE" -eq 1 ]]; then
  OFFLINE_PROD_ENV="${IMBOY_DEPLOY_PROD_ENV_FILE:-/usr/local/imboy-prod.env}"
  [[ "$OFFLINE_PROD_ENV" =~ ^/[a-zA-Z0-9._/-]+$ && "$OFFLINE_PROD_ENV" != *..* ]] \
    || fail "IMBOY_DEPLOY_PROD_ENV_FILE 必须是安全绝对路径"
  [[ "$DB_CONTAINER" =~ ^[a-zA-Z0-9][a-zA-Z0-9_.-]*$ && "$DB_NAME" =~ ^[a-zA-Z0-9_]+$ \
    && "$DB_USER" =~ ^[a-zA-Z0-9_]+$ ]] || fail "离线迁移数据库配置非法"
  OFFLINE_SOURCE_HEAD="$(git_source_head "$SCRIPT_DIR/.." "Backend 源码")"
fi

# ---------- CS 组件专属配置校验（I6：全部在建立 SSH 之前） ----------
if [[ "$COMPONENT" == cs || "$COMPONENT" == all ]]; then
  cs_validate_config
  cs_resolve_build_paths
fi

# ---------- Web 组件（all 包含 web）配置校验：在任何本地改动与 SSH 之前 ----------
if [[ "$COMPONENT" == all ]]; then
  [[ "$LOCAL_MODE" -eq 1 ]] \
    || fail "all 包含 web 组件（本地 Flutter 构建），必须使用 -l/--local"
  web_validate "$LOCAL_MODE" \
    || fail "all 包含 web 组件：Web 配置/源码校验失败（检查 WEB_BUILD_DIR、WEB_DOMAIN 与 Flutter 工具链）"
  WEB_PREFLIGHT_HEAD="$(web_source_head)" || fail "all 包含 web 组件：Web 源码身份或工作树状态校验失败"
fi

if [[ "$COMPONENT" == api || "$COMPONENT" == all ]]; then
  CHANGELOG_FILE="$SCRIPT_DIR/../CHANGELOG.md"
  [[ -f "$CHANGELOG_FILE" ]] || fail "本地发布缺少 CHANGELOG.md"
  if awk -v version="$DEPLOY_VSN" '
    $0 == "## [" version "]" || index($0, "## [" version "] - ") == 1 { found=1 }
    END { exit found ? 0 : 1 }
  ' "$CHANGELOG_FILE"; then
    ok "CHANGELOG.md 已包含发布版本 $DEPLOY_VSN"
  elif [[ "$LOCAL_MODE" -eq 1 ]]; then
    warn "CHANGELOG.md 缺少发布版本标题：## [$DEPLOY_VSN]（-l 本地发布继续）"
  else
    fail "CHANGELOG.md 缺少发布版本标题：## [$DEPLOY_VSN]"
  fi
fi
if [[ ("$COMPONENT" == api || "$COMPONENT" == all) && "${DEPLOY_SALES_RELEASE:-true}" == true ]]; then
  [[ -n "${DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE:-}" ]] \
    || fail "销售版缺少 DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE"
  if [[ "$DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE" != /* ]]; then
    DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE="$(dirname "$ENV_FILE")/$DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE"
  fi
  [[ -f "$DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE" && -r "$DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE" ]] \
    || fail "插件签名可信公钥文件不存在或不可读"
  DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE="$(cd "$(dirname "$DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE")" && pwd -P)/$(basename "$DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE")"
  [[ "$(wc -c <"$DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE" | tr -d '[:space:]')" == 32 ]] \
    || fail "插件签名可信公钥必须是 32 字节 Ed25519 raw public key"
fi

# admin 恒为「本地构建 + rsync 上传」，-l 只是显式声明同一行为（幂等 no-op）
if [[ "$LOCAL_MODE" -eq 1 && "$OFFLINE_MIGRATE" -eq 0 && "$COMPONENT" != api && "$COMPONENT" != all && "$COMPONENT" != cs && "$COMPONENT" != admin ]]; then
  fail "-l/--local 仅支持 api、all、cs、admin 或 migrate --offline"
fi
if [[ "$LOCAL_MODE" -eq 1 && "$OFFLINE_MIGRATE" -eq 0 ]] && ! command -v rsync >/dev/null 2>&1; then
  fail "本地源码上传需要 rsync"
fi

if [[ "$COMPONENT" == all || "$COMPONENT" == admin || ("$COMPONENT" == api && "$OFFLINE_UPGRADE" -eq 0) ]]; then
  ADMIN_BUILD_PATH="$(cd "$SCRIPT_DIR/$ADMIN_BUILD_DIR" 2>/dev/null && pwd -P)" \
    || fail "ADMIN_BUILD_DIR 不存在或不可访问"
  [[ "$ADMIN_BUILD_PATH" != "/" && -f "$ADMIN_BUILD_PATH/package.json" ]] \
    || fail "ADMIN_BUILD_DIR 必须指向含 package.json 的具体项目目录"
  ADMIN_SOURCE_HEAD="$(git_source_head "$ADMIN_BUILD_PATH" "Admin 源码")"
  if [[ "$COMPONENT" == admin || "$COMPONENT" == all ]]; then
    require_clean_source "$ADMIN_BUILD_PATH" "Admin 源码" worktree
  else
    require_clean_source "$ADMIN_BUILD_PATH" "Admin 源码" git
  fi
fi

RELEASE_LEGACY_NAME_MIGRATION=0
if [[ "$BACKEND_RELEASE" -eq 1 ]]; then
  [[ "${IMBOY_DEPLOY_OFFLINE_WORKTREE:-0}" == 0 ]] \
    || fail "生产 release 禁止 IMBOY_DEPLOY_OFFLINE_WORKTREE：只接受已提交的 Git 快照"
  RELEASE_NODE_NAME="prod_${BACKEND_SOURCE_HEAD:0:9}"
  RELEASE_NODE_NAME=${DEPLOY_NODE_NAME:-${INHERITED_DEPLOY_NODE_NAME:-$RELEASE_NODE_NAME}}
  [[ "$RELEASE_NODE_NAME" =~ ^prod_[0-9a-f]{9,40}$ && "$BACKEND_SOURCE_HEAD" == "${RELEASE_NODE_NAME#prod_}"* ]] \
    || fail "DEPLOY_NODE_NAME 只能断言提交派生名 prod_<SHA 前 9–40 位>；拒绝建立 SSH"
  for asserted in "$INHERITED_DEPLOY_NODE_NAME" "${DEPLOY_NODE_NAME:-}"; do
    [[ -z "$asserted" || "$asserted" == "$RELEASE_NODE_NAME" ]] \
      || fail "DEPLOY_NODE_NAME 只能断言提交派生名 $RELEASE_NODE_NAME，实际为 $asserted；拒绝建立 SSH"
  done
  for asserted in "$INHERITED_DEPLOY_NODE_HOST" "${IMBOY_DEPLOY_NODE_HOST:-}"; do
    [[ -z "$asserted" || "$asserted" == 127.0.0.1 ]] \
      || fail "生产 Git release 节点 host 必须是 127.0.0.1，拒绝建立 SSH"
  done
  DEPLOY_NODE_NAME="$RELEASE_NODE_NAME"
fi

if [[ "$COMPONENT" == api || "$COMPONENT" == all || "$COMPONENT" == admin ]]; then
  ADMIN_DOMAIN="${ADMIN_DOMAIN:-$(basename "$ADMIN_REMOTE_DIR")}"
  valid_fqdn "$ADMIN_DOMAIN" || fail "ADMIN_DOMAIN 非法（可显式配置，默认从 ADMIN_REMOTE_DIR 推导）"
fi
if [[ "$COMPONENT" == api || "$COMPONENT" == all ]]; then
  API_DOMAIN="${API_DOMAIN:-$(basename "$NGINX_CONF" .conf)}"
  valid_fqdn "$API_DOMAIN" || fail "API_DOMAIN 非法（可显式配置，默认从 NGINX_CONF 文件名推导）"
fi

# ---------- SSH 复用连接 ----------
SSH_CTRL="/tmp/imboy-deploy-$$"
SSH_OPTS=(-p "$SERVER_PORT" -o ControlPath="$SSH_CTRL" -o StrictHostKeyChecking=accept-new -o ConnectTimeout=10)

cleanup() {
  local status=$?
  ssh "${SSH_OPTS[@]}" -O exit "$SERVER_USER@$SERVER_HOST" 2>/dev/null || true
  rm -f "$SSH_CTRL" || true
  api_finish "$status"
}
trap cleanup EXIT

_ssh_connect() {
  log "连接 $SERVER_USER@$SERVER_HOST:$SERVER_PORT ..."
  ssh -fNM -o ControlMaster=yes "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" \
    || fail "SSH 连接失败，请检查 SERVER_HOST / SERVER_PORT / SERVER_USER"
  ok "SSH 连接就绪"
}

ssh_exec() { ssh "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" "$1"; }
ssh_cap()  { ssh "${SSH_OPTS[@]}" "$SERVER_USER@$SERVER_HOST" "$1" | tr -d '\r'; }

# =============================================================================
# deploy_api — 部署 Erlang 后端（蓝绿或按需转离线流程）
# 转离线不代表已通过旧槽身份检查；未验证的历史固定名仍拒绝。
# =============================================================================
deploy_api() {
  if [[ "$OFFLINE_UPGRADE" -eq 1 ]]; then
    log "▶ 部署 Erlang 后端 (离线维护升级/按需重签) ..."
  else
    log "▶ 部署 Erlang 后端 (蓝绿) ..."
  fi

  # 私有实现负责完整的「expand → 启动 → 切流 → 停旧节点 → migrate」时序。
  # 不在本层拆开 migrate，否则两个入口可能在旧 WebSocket 尚存活时误跑完整迁移。
  local NODE_ID="$RELEASE_NODE_NAME"

  # 将客户配置映射为私有蓝绿实现的 IMBOY_DEPLOY_* 环境变量。
  # 蓝绿子进程失败必须显式 return 1：条件上下文调用（cs 组件）会抑制本函数
  # 内部 errexit，靠最后一个 ok 命令会把失败吞成返回 0。
  # 客户配置映射为子进程环境（与原 env-prefix 逐项等价，返回码经显式 if 捕获）。
  local -a bg_env=(
    "IMBOY_DEPLOY_PORT=$SERVER_PORT"
    "IMBOY_DEPLOY_USER=$SERVER_USER"
    "IMBOY_DEPLOY_PROJECT_DIR=$DEPLOY_PROJECT_DIR"
    "IMBOY_DEPLOY_NGINX_CONF=$NGINX_CONF"
    "IMBOY_DEPLOY_PRODADM_CONF=$PRODADM_CONF"
    "IMBOY_DEPLOY_CS_NGINX_CONF=${CS_NGINX_CONF:-}"
    "IMBOY_DEPLOY_BLUE_PORT=$DEPLOY_BLUE_PORT"
    "IMBOY_DEPLOY_GREEN_PORT=$DEPLOY_GREEN_PORT"
    "IMBOY_DEPLOY_LEGACY_PORT=${DEPLOY_LEGACY_PORT:-}"
    "IMBOY_DEPLOY_LEGACY_RELEASE_DIR=${DEPLOY_LEGACY_RELEASE_DIR:-}"
    "IMBOY_DEPLOY_COOKIE=$DEPLOY_COOKIE"
    "IMBOY_DEPLOY_JOURNAL_ADMIN_NODE=${DEPLOY_JOURNAL_ADMIN_NODE:-}"
    "IMBOY_DEPLOY_JOURNAL_ADMIN_COOKIE=${DEPLOY_JOURNAL_ADMIN_COOKIE:-$DEPLOY_COOKIE}"
    "IMBOY_DEPLOY_BRANCH=$DEPLOY_BRANCH"
    "IMBOY_DEPLOY_SOURCE_HEAD=$BACKEND_SOURCE_HEAD"
    "IMBOY_LOCAL_SRC_DIR=$BACKEND_REPO_ROOT"
    "IMBOY_DEPLOY_NODE_HOST=127.0.0.1"
    "IMBOY_DEPLOY_LEGACY_NAME_MIGRATION=$RELEASE_LEGACY_NAME_MIGRATION"
    "IMBOY_DEPLOY_JOURNAL_MEMBER_NODE=${JOURNAL_MEMBER_NODE:-}"
    "IMBOY_DEPLOY_STOP_OLD=${DEPLOY_STOP_OLD:-true}"
    "IMBOY_DEPLOY_DB_CONTAINER=$DB_CONTAINER"
    "IMBOY_DEPLOY_DB_NAME=$DB_NAME"
    "IMBOY_DEPLOY_DB_USER=$DB_USER"
    "IMBOY_DEPLOY_PROD_ENV_FILE=${IMBOY_DEPLOY_PROD_ENV_FILE:-/usr/local/imboy-prod.env}"
    "IMBOY_DEPLOY_JOURNAL_DATA_DIR=${DEPLOY_JOURNAL_DATA_DIR:-}"
    "IMBOY_DEPLOY_EXPAND_MIGRATIONS=${DEPLOY_EXPAND_MIGRATIONS:-}"
    "IMBOY_DEPLOY_START_AUTO_MIGRATE=${DEPLOY_START_AUTO_MIGRATE:-false}"
    "IMBOY_DEPLOY_SALES_RELEASE=${DEPLOY_SALES_RELEASE:-true}"
    "IMBOY_DEPLOY_E2EE_MODE=${DEPLOY_E2EE_MODE:-}"
    "IMBOY_DEPLOY_FEATURE_E2EE=${DEPLOY_FEATURE_E2EE:-false}"
    "IMBOY_DEPLOY_TEXTGUARD_MODE=${DEPLOY_TEXTGUARD_MODE:-legacy}"
    "IMBOY_DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE=${DEPLOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILE:-}"
    "IMBOY_DEPLOY_TSID_DC_ID=$DEPLOY_TSID_DC_ID"
    "IMBOY_DEPLOY_TSID_DC_BITS=$DEPLOY_TSID_DC_BITS"
    "IMBOY_DEPLOY_LEGACY_STOP_ACK=${DEPLOY_LEGACY_STOP_ACK:-}"
    "IMBOY_DEPLOY_TSID_BLUE_NODE_ID=${DEPLOY_TSID_BLUE_NODE_ID:-}"
    "IMBOY_DEPLOY_TSID_GREEN_NODE_ID=${DEPLOY_TSID_GREEN_NODE_ID:-}"
    "IMBOY_DEPLOY_INTERNAL=1"
  )
  if ! env "${bg_env[@]}" \
    bash "$SCRIPT_DIR/lib/blue_green_deploy.sh" ${DEPLOY_ARGS[@]+"${DEPLOY_ARGS[@]}"} \
      "$SERVER_HOST" "$DEPLOY_VSN" "$NODE_ID"; then
    return 1
  fi

  ok "▶ Erlang 后端部署完成"
}

# =============================================================================
# deploy_admin — 本地构建 React SPA 后上传至服务器
# =============================================================================
deploy_admin() {
  log "▶ 部署管理后台 Admin Frontend ..."

  local BUILD_DIR="$ADMIN_BUILD_PATH"
  local ADMIN_REMOTE_REAL

  # --delete/rm 只能作用于明确标记的站点目录。使用 realpath 后的固定目标，防止
  # ADMIN_REMOTE_DIR 被替换为指向系统目录的符号链接。
  if ! ADMIN_REMOTE_REAL="$(ssh_cap "
    REAL=\$(realpath -e '$ADMIN_REMOTE_DIR') || exit 2
    case \"\$REAL\" in /www/wwwroot/?*) ;; *) exit 3 ;; esac
    [ -d \"\$REAL\" ] && [ -f \"\$REAL/.imboy-admin-root\" ] || exit 4
    printf '%s\\n' \"\$REAL\"
  ")"; then
    fail "后台远端目录必须存在、位于 /www/wwwroot/ 且含 .imboy-admin-root 标记"
  fi
  [[ "$ADMIN_REMOTE_REAL" =~ ^/www/wwwroot/[a-zA-Z0-9._/-]+$ \
     && "$ADMIN_REMOTE_REAL" != *..* ]] \
    || fail "后台远端 realpath 不在批准目录内"

  # 本地构建（需要 bun）
  if ! command -v bun &>/dev/null; then
    fail "本机未安装 bun，请先安装: https://bun.sh"
  fi

  log "本地构建 Admin Frontend ..."
  (cd "$BUILD_DIR" && bun install --frozen-lockfile)

  # __IMBOY_API_HOST__ 是 docker 镜像 entrypoint 的运行时 sed 占位符
  # （见 仓根 docker-compose.yml）。本脚本是同源反代部署，
  # 必须在构建期就注入同源值（.env.production.local 优先级高于 .env.production），
  # 让产物 hash 基于真实内容——构建后 sed 会造成"同名不同内容"的缓存毒化
  # （assets/ 为 1y immutable）。收尾仅对 no-cache 的 index.html 替换 CSP 残留。
  local ADMIN_ENV_LOCAL="$BUILD_DIR/.env.production.local"
  cat >"$ADMIN_ENV_LOCAL" <<'EOF'
VITE_API_BASE_URL=/api/adm
VITE_SIDEBAR_CONFIG_URL=/api/adm/admin/config/sidebar
VITE_UX_EVENT_REPORT_URL=/api/adm/admin/ux/events
VITE_FEEDBACK_WORKFLOW_CONFIG_URL=/api/adm/admin/config/feedback-workflow
VITE_FEEDBACK_WORKFLOW_CONFIG_SAVE_URL=/api/adm/admin/config/feedback-workflow
EOF
  # shellcheck disable=SC2064  # 构建结束即删除，路径在本函数生命周期内固定
  trap "rm -f '$ADMIN_ENV_LOCAL'" RETURN
  # set -e 直接退出会同时跳过 RETURN trap 与下方显式清理；若不先删，
  # gitignored 的 .env.production.local 残留会毒化 imboyadmin 后续生产构建
  if ! (cd "$BUILD_DIR" && bun run build); then
    rm -f "$ADMIN_ENV_LOCAL"
    fail "Admin Frontend 构建失败"
  fi
  rm -f "$ADMIN_ENV_LOCAL"
  ok "Admin Frontend 构建完成: $BUILD_DIR/dist"

  sed -i '' -e 's/__IMBOY_API_HOST__//g' "$BUILD_DIR/dist/index.html"
  if grep -rl '__IMBOY_API_HOST__' "$BUILD_DIR/dist" >/dev/null 2>&1; then
    fail "dist 仍含 __IMBOY_API_HOST__ 占位符（.env.production 可能新增了未覆盖的变量）"
  fi
  printf '{"source_head":"%s","version":"%s"}\n' \
    "$ADMIN_SOURCE_HEAD" "$DEPLOY_VSN" >"$BUILD_DIR/dist/deploy-meta.json"

  # 上传（rsync 增量，比 scp 快）
  log "上传至 $SERVER_USER@$SERVER_HOST:$ADMIN_REMOTE_REAL ..."
  if command -v rsync &>/dev/null; then
    rsync -az --delete --exclude='.user.ini' --exclude='.imboy-admin-root' \
      -e "ssh -p $SERVER_PORT -o ControlPath=$SSH_CTRL" \
      "$BUILD_DIR/dist/" \
      "$SERVER_USER@$SERVER_HOST:$ADMIN_REMOTE_REAL/"
  else
    # rsync 不可用时回退 scp
    ssh_exec "rm -rf '${ADMIN_REMOTE_REAL:?}/'*"
    scp -P "$SERVER_PORT" -o "ControlPath=$SSH_CTRL" -r \
      "$BUILD_DIR/dist/." \
      "$SERVER_USER@$SERVER_HOST:$ADMIN_REMOTE_REAL/"
  fi
  local admin_code sidebar_code remote_head
  admin_code="$(ssh_cap "curl -sS -o /dev/null -w '%{http_code}' --max-time 10 'https://$ADMIN_DOMAIN/'")" \
    || fail "Admin 首页 smoke 请求失败"
  [[ "$admin_code" == 200 ]] || fail "Admin 首页 smoke 失败: HTTP $admin_code"
  sidebar_code="$(ssh_cap "curl -sS -o /dev/null -w '%{http_code}' --max-time 10 'https://$ADMIN_DOMAIN/api/adm/admin/config/sidebar'")" \
    || fail "Admin Sidebar API smoke 请求失败"
  case "$sidebar_code" in 200|401|403) ;; *) fail "Admin Sidebar API smoke 失败: HTTP $sidebar_code" ;; esac
  remote_head="$(ssh_cap "curl -fsS --max-time 10 'https://$ADMIN_DOMAIN/deploy-meta.json' | sed -n 's/.*\"source_head\":\"\([0-9a-f]*\)\".*/\1/p'")" \
    || fail "Admin deploy-meta smoke 请求失败"
  [[ "$remote_head" == "$ADMIN_SOURCE_HEAD" ]] \
    || fail "Admin 线上 source HEAD 不匹配: got=${remote_head:-missing} expect=$ADMIN_SOURCE_HEAD"
  ok "▶ Admin Frontend 部署完成 → $ADMIN_REMOTE_REAL"
}

# =============================================================================
# deploy_migrate — 执行数据库迁移
# =============================================================================
deploy_migrate() {
  log "▶ 执行数据库迁移 ..."
  [[ "$DEPLOY_BLUE_PORT" =~ ^[0-9]+$ && "$DEPLOY_GREEN_PORT" =~ ^[0-9]+$ \
     && "$DEPLOY_BLUE_PORT" != "$DEPLOY_GREEN_PORT" ]] \
    || fail "蓝绿端口配置非法，拒绝独立迁移"
  [[ "$DEPLOY_VSN" =~ ^[a-zA-Z0-9._-]+$ ]] \
    || fail "DEPLOY_VSN 非法，拒绝独立迁移"
  [[ "$DEPLOY_PROJECT_DIR" =~ ^/[a-zA-Z0-9._/-]+$ && "$DEPLOY_PROJECT_DIR" != *..* ]] \
    || fail "DEPLOY_PROJECT_DIR 非安全绝对路径，拒绝独立迁移"
  [[ "$NGINX_CONF" =~ ^/[a-zA-Z0-9._/-]+$ && "$NGINX_CONF" != *..* ]] \
    || fail "NGINX_CONF 非安全绝对路径，拒绝独立迁移"
  [[ "$DEPLOY_COOKIE" =~ ^[a-zA-Z0-9_-]+$ ]] \
    || fail "DEPLOY_COOKIE 非法，拒绝独立迁移"
  [[ "${IMBOY_DEPLOY_NODE_HOST:-127.0.0.1}" =~ ^[a-zA-Z0-9._-]+$ ]] \
    || fail "IMBOY_DEPLOY_NODE_HOST 非法，拒绝独立迁移"

  # 独立补跑迁移前，必须证明 Nginx 只指向一个健康的目标版本，且另一色端口
  # 已可靠关闭。ss/grep/curl 任一失败都拒绝迁移，不能把空输出当作已 drain。
  local ActiveCtlNode
  if ! ActiveCtlNode="$(ssh_cap "
    set -eu
    command -v ss >/dev/null 2>&1
    command -v lsof >/dev/null 2>&1
    BLUE_STATE=\$(ss -tlnH 'sport = :${DEPLOY_BLUE_PORT}')
    GREEN_STATE=\$(ss -tlnH 'sport = :${DEPLOY_GREEN_PORT}')
    BLUE_UPSTREAM=\$(awk '/^[[:space:]]*server[[:space:]]+127\\.0\\.0\\.1:${DEPLOY_BLUE_PORT};/{n++} END{print n+0}' '${NGINX_CONF}')
    GREEN_UPSTREAM=\$(awk '/^[[:space:]]*server[[:space:]]+127\\.0\\.0\\.1:${DEPLOY_GREEN_PORT};/{n++} END{print n+0}' '${NGINX_CONF}')
    if [ \"\$BLUE_UPSTREAM\" -eq 1 ] && [ \"\$GREEN_UPSTREAM\" -eq 0 ]; then
      [ -n \"\$BLUE_STATE\" ] && [ -z \"\$GREEN_STATE\" ]
      ACTIVE_PORT='${DEPLOY_BLUE_PORT}'
    elif [ \"\$GREEN_UPSTREAM\" -eq 1 ] && [ \"\$BLUE_UPSTREAM\" -eq 0 ]; then
      [ -n \"\$GREEN_STATE\" ] && [ -z \"\$BLUE_STATE\" ]
      ACTIVE_PORT='${DEPLOY_GREEN_PORT}'
    else
      exit 2
    fi
    BODY=\$(curl -fsS --max-time 3 \"http://127.0.0.1:\$ACTIVE_PORT/healthz\")
    case \"\$BODY\" in *'\"status\":\"ok\"'*) ;; *) exit 3 ;; esac
    case \"\$BODY\" in *'\"version\":\"${DEPLOY_VSN}\"'*) ;; *) exit 4 ;; esac
    PID_LIST=\$(lsof -ti:\"\$ACTIVE_PORT\" -sTCP:LISTEN) || exit 5
    ACTIVE_PID=\$(printf '%s\\n' \"\$PID_LIST\" | head -1)
    [ -n \"\$ACTIVE_PID\" ] || exit 6
    ps -o cmd= -p \"\$ACTIVE_PID\" \
      | grep -oE -- '-name [^ ]+' \
      | awk '{print \$2}' \
      | head -1
  ")"; then
    fail "独立迁移前置检查失败：须由 Nginx 指向目标版本，且另一蓝绿节点已停止"
  fi
  [[ "$ActiveCtlNode" =~ ^[a-zA-Z0-9_-]+@[a-zA-Z0-9._-]+$ ]] \
    || fail "无法从活动监听进程取得安全的 Erlang 节点名，拒绝独立迁移"

  # 必须使用 Gate 从实际监听进程发现的节点名；统一入口每次发布都会生成动态
  # NODE_ID，Makefile 默认的 imboy@127.0.0.1 无法代表当前蓝绿节点。
  ssh_exec "set -e
    cd '${DEPLOY_PROJECT_DIR}'
    exec 9>.imboy-deploy.lock
    flock -n 9
    test ! -e .imboy-offline-upgrade || { echo '维护升级尚未完成，请继续原 api --offline 发布' >&2; exit 1; }
    CTL_NODE='${ActiveCtlNode}' IMBOY_CTL_COOKIE='${DEPLOY_COOKIE}' make ctl ARGS='db migrate'
  "
  ok "▶ 数据库迁移完成"
}

deploy_migrate_offline() (
  local remote bundle=/dev/null repo="$SCRIPT_DIR/.." dependency pins dep_url dep_ref checkout
  local -a dep_paths
  if [[ "$LOCAL_MODE" -eq 1 ]]; then
    [[ "$(git -C "$repo" show "$OFFLINE_SOURCE_HEAD:VERSION")" == "$DEPLOY_VSN" ]] \
      || fail "本地 Git HEAD 的 VERSION 与 DEPLOY_VSN=$DEPLOY_VSN 不一致"
    bundle_dir=$(mktemp -d)
    trap 'rm -rf -- "$bundle_dir"' EXIT
    mkdir "$bundle_dir/input"
    git -C "$repo" archive "$OFFLINE_SOURCE_HEAD" priv/migrations | tar -xf - -C "$bundle_dir/input"
    cp "$repo/src/lib/imboy_migrate.erl" "$repo/include/log.hrl" "$bundle_dir/input/"
    pins=$(git -C "$repo" show "$OFFLINE_SOURCE_HEAD:include/deps.mk")
    for dependency in epgsql erlang_migrate; do
      read -r dep_url dep_ref < <(awk -v name="dep_$dependency" '$1 == name && $3 == "git" {print $4, $5}' <<<"$pins") \
        || fail "无法读取 $dependency 的固定版本"
      [[ "$dep_url" == https://* && "$dep_ref" =~ ^v?[0-9]+\.[0-9]+\.[0-9]+$ ]] \
        || fail "$dependency 必须固定到 HTTPS 仓库的版本标签"
      checkout="$repo/deps/$dependency"
      if ! git -C "$checkout" rev-parse --verify "refs/tags/$dep_ref^{commit}" >/dev/null 2>&1; then
        checkout="$bundle_dir/$dependency"
        git clone --quiet --depth 1 --branch "$dep_ref" -- "$dep_url" "$checkout"
      fi
      mkdir "$bundle_dir/input/$dependency"
      dep_paths=(src)
      [[ "$dependency" != epgsql ]] || dep_paths+=(include)
      git -C "$checkout" archive "refs/tags/$dep_ref" "${dep_paths[@]}" | tar -xf - -C "$bundle_dir/input/$dependency"
    done
    bundle="$bundle_dir/migrations.tar.gz"
    COPYFILE_DISABLE=1 tar -czf "$bundle" --no-xattrs -C "$bundle_dir/input" .
  fi
  remote=$(cat "$SCRIPT_DIR/lib/offline_migrate.sh")
  ssh_exec "bash -c '${remote//\'/\'\\\'\'}' -- '$DEPLOY_PROJECT_DIR' '$DEPLOY_VSN' '$OFFLINE_SOURCE_HEAD' '$OFFLINE_PROD_ENV' \
    '$DB_CONTAINER' '$DB_NAME' '$DB_USER' '$LOCAL_MODE' '$DEPLOY_BLUE_PORT' '$DEPLOY_GREEN_PORT' '${DEPLOY_LEGACY_PORT:-}'" <"$bundle"
)

# =============================================================================
# deploy_readiness — 最终 api/all 收尾门：三 vhost 同槽 + 外部入口可验收
# =============================================================================
deploy_readiness() {
  log "▶ 执行 API / Admin / CS 统一 readiness ..."
  ssh_exec "
    set -eu
    BLUE_API=\$(awk '/^[[:space:]]*server[[:space:]]+127\\.0\\.0\\.1:${DEPLOY_BLUE_PORT};/{n++} END{print n+0}' '$NGINX_CONF')
    GREEN_API=\$(awk '/^[[:space:]]*server[[:space:]]+127\\.0\\.0\\.1:${DEPLOY_GREEN_PORT};/{n++} END{print n+0}' '$NGINX_CONF')
    if [ \"\$BLUE_API\" -eq 1 ] && [ \"\$GREEN_API\" -eq 0 ]; then
      ACTIVE_PORT='${DEPLOY_BLUE_PORT}'; INACTIVE_PORT='${DEPLOY_GREEN_PORT}'
    elif [ \"\$GREEN_API\" -eq 1 ] && [ \"\$BLUE_API\" -eq 0 ]; then
      ACTIVE_PORT='${DEPLOY_GREEN_PORT}'; INACTIVE_PORT='${DEPLOY_BLUE_PORT}'
    else
      echo 'API vhost 没有唯一蓝绿 upstream' >&2; exit 40
    fi

    [ -f '$PRODADM_CONF' ] || { echo 'Admin vhost 不存在' >&2; exit 41; }
    grep -q \"http://127.0.0.1:\$ACTIVE_PORT;\" '$PRODADM_CONF' \
      && ! grep -q \"http://127.0.0.1:\$INACTIVE_PORT;\" '$PRODADM_CONF' \
      || { echo 'Admin vhost 与 API 活动槽不一致' >&2; exit 42; }

    BODY=\$(curl -fsS --max-time 5 \"http://127.0.0.1:\$ACTIVE_PORT/healthz\")
    case \"\$BODY\" in *'\"status\":\"ok\"'*) ;; *) exit 43 ;; esac
    case \"\$BODY\" in *'\"version\":\"${DEPLOY_VSN}\"'*) ;; *) exit 44 ;; esac
    curl -fsS -o /dev/null --max-time 10 'https://$API_DOMAIN/healthz' || exit 45
    curl -fsS -o /dev/null --max-time 10 'https://$ADMIN_DOMAIN/' || exit 46
    ADMIN_META=\$(curl -fsS --max-time 10 'https://$ADMIN_DOMAIN/deploy-meta.json') || exit 47
    case \"\$ADMIN_META\" in *'\"source_head\":\"${ADMIN_SOURCE_HEAD}\"'*) ;; *) exit 48 ;; esac
    SIDEBAR=\$(curl -sS -o /dev/null -w '%{http_code}' --max-time 10 'https://$ADMIN_DOMAIN/api/adm/admin/config/sidebar') || exit 49
    case \"\$SIDEBAR\" in 200|401|403) ;; *) exit 50 ;; esac

    if [ -n '${CS_NGINX_CONF:-}' ] && [ -f '${CS_NGINX_CONF:-}' ]; then
      [ -n '${CS_WIDGET_DOMAIN:-}' ] || exit 51
      grep -q \"http://127.0.0.1:\$ACTIVE_PORT;\" '${CS_NGINX_CONF:-}' \
        && ! grep -q \"http://127.0.0.1:\$INACTIVE_PORT;\" '${CS_NGINX_CONF:-}' \
        || { echo 'CS vhost 与 API 活动槽不一致' >&2; exit 52; }
      CS_ORIGIN='https://${CS_WIDGET_DOMAIN:-}'
      curl -fsS -o /dev/null --max-time 10 \"\$CS_ORIGIN/v1/loader.js\" || exit 53
      MANIFEST=\$(curl -fsS --max-time 10 \"\$CS_ORIGIN/manifest.json\") || exit 54
      CS_HEAD=\$(printf '%s\n' \"\$MANIFEST\" | sed -n 's/.*\"source_head\"[[:space:]]*:[[:space:]]*\"\([0-9a-f]*\)\".*/\1/p' | head -1)
      [ \"\$CS_HEAD\" = '${ADMIN_SOURCE_HEAD}' ] || exit 55
      curl -fsS -o /dev/null --max-time 10 \"\$CS_ORIGIN/health.txt\" || exit 56
      FRAME=\$(curl -sS -o /dev/null -w '%{http_code}' --max-time 10 \"\$CS_ORIGIN/w/0\") || exit 57
      [ \"\$FRAME\" = 404 ] || exit 58
      BOOTSTRAP=\$(curl -sS -o /dev/null -w '%{http_code}' --max-time 10 \
        -H 'content-type: application/json' -H 'origin: ${CS_SMOKE_SHOP_ORIGIN:-https://invalid.example}' \
        --data '{}' \"\$CS_ORIGIN/api/v1/cs/widget/bootstrap\") || exit 59
      case \"\$BOOTSTRAP\" in 400|401|403|422) ;; *) exit 60 ;; esac
    fi
  " || fail "统一 readiness 失败：API、Admin、CS 尚未达到可人工验收状态"
  ok "▶ 统一 readiness 通过：API、Admin、CS 可开始人工验收"
}

# =============================================================================
# rollback — 将 Nginx 切回旧节点端口
# =============================================================================
rollback() {
  log "▶ 回滚使用统一的 upstream + health 门禁 ..."
  IMBOY_DEPLOY_PORT="$SERVER_PORT" \
  IMBOY_DEPLOY_USER="$SERVER_USER" \
  IMBOY_DEPLOY_PROJECT_DIR="$DEPLOY_PROJECT_DIR" \
  IMBOY_DEPLOY_NGINX_CONF="$NGINX_CONF" \
  IMBOY_DEPLOY_PRODADM_CONF="$PRODADM_CONF" \
  IMBOY_DEPLOY_CS_NGINX_CONF="${CS_NGINX_CONF:-}" \
  IMBOY_DEPLOY_BLUE_PORT="$DEPLOY_BLUE_PORT" \
  IMBOY_DEPLOY_GREEN_PORT="$DEPLOY_GREEN_PORT" \
  IMBOY_DEPLOY_COOKIE="$DEPLOY_COOKIE" \
  IMBOY_DEPLOY_JOURNAL_ADMIN_NODE="${DEPLOY_JOURNAL_ADMIN_NODE:-}" \
  IMBOY_DEPLOY_JOURNAL_ADMIN_COOKIE="${DEPLOY_JOURNAL_ADMIN_COOKIE:-$DEPLOY_COOKIE}" \
  IMBOY_DEPLOY_BRANCH="$DEPLOY_BRANCH" \
  IMBOY_DEPLOY_JOURNAL_DATA_DIR="${DEPLOY_JOURNAL_DATA_DIR:-}" \
  IMBOY_DEPLOY_INTERNAL=1 \
    bash "$SCRIPT_DIR/lib/blue_green_deploy.sh" ${DEPLOY_ARGS[@]+"${DEPLOY_ARGS[@]}"} --rollback "$SERVER_HOST" "$DEPLOY_VSN" rollback
}

# =============================================================================
# 主入口 / Main
# =============================================================================
read -r -a CONFIGURED_EXPAND_MIGRATIONS <<< "${DEPLOY_EXPAND_MIGRATIONS:-}"
log "配置源: $ENV_FILE"
log "目标: $SERVER_USER@$SERVER_HOST:$SERVER_PORT | branch=$DEPLOY_BRANCH | version=$DEPLOY_VSN | node=${DEPLOY_NODE_NAME:-auto}"
log "运行: project=$DEPLOY_PROJECT_DIR | blue=$DEPLOY_BLUE_PORT | green=$DEPLOY_GREEN_PORT"
log "数据库: container=$DB_CONTAINER | database=$DB_NAME | user=$DB_USER"
SOURCE_MODE=remote-git
if [[ "$LOCAL_MODE" -eq 1 ]]; then
  SOURCE_MODE=local-rsync
  [[ "$OFFLINE_MIGRATE" -eq 0 ]] || SOURCE_MODE=local-sql
fi
log "策略: sales=${DEPLOY_SALES_RELEASE:-true} | e2ee=${DEPLOY_E2EE_MODE:-disabled} | e2ee_feature=${DEPLOY_FEATURE_E2EE:-false} | textguard=${DEPLOY_TEXTGUARD_MODE:-legacy} | expand=${#CONFIGURED_EXPAND_MIGRATIONS[@]} | stop_old=${DEPLOY_STOP_OLD:-true} | source=$SOURCE_MODE | verbose=$([[ "$VERBOSE" -eq 1 ]] && echo true || echo false) | journal_dir=${DEPLOY_JOURNAL_DATA_DIR:-<sys.pro.config>} | c2g_backfill=$C2G_BACKFILL"
if [[ "$COMPONENT" == cs || "$COMPONENT" == all ]]; then
  # I7: cookie 仅以脱敏占位出现；证书内容/私钥/secret 永不打印
  log "CS: domain=$CS_WIDGET_DOMAIN | root=$CS_REMOTE_ROOT | vhost=$CS_NGINX_CONF | build=$CS_BUILD_PATH | smoke_origin=$CS_SMOKE_SHOP_ORIGIN | mode=source-build | cookie=$(cs_redact "${DEPLOY_COOKIE:-}")"
fi
api_phase "SSH 与远端配置预检"
_ssh_connect

# 生产配置键预检：backend 相关组件部署前，远端配置真源必须含全部必需键
# 且值非空（缺键即 fail-fast，杜绝「新代码读新键、线上 4xx 才暴露」）。
case "$COMPONENT" in
  api|all)
    PROBE_JOURNAL_MEMBER=1 check_prod_config "$SERVER_USER@$SERVER_HOST" "$SERVER_PORT"
    ;;
  cs)
    PROBE_JOURNAL_MEMBER="$BACKEND_RELEASE" check_prod_config "$SERVER_USER@$SERVER_HOST" "$SERVER_PORT"
    ;;
esac

# T3：以完整发布提交绑定节点身份。落盘成员和维护事务只决定是否离线，
# 永远不能改写候选名，也不允许从不匹配的遗留事务猜测恢复身份。
if [[ "$BACKEND_RELEASE" -eq 1 ]]; then
  deploy_txn_marker="$DEPLOY_PROJECT_DIR/.imboy-deploy-node-name"
  txn_state="$(ssh_cap "
    if [ -e '$deploy_txn_marker' ] || [ -L '$deploy_txn_marker' ]; then
      [ -f '$deploy_txn_marker' ] && [ ! -L '$deploy_txn_marker' ] && test -s '$deploy_txn_marker' || exit 2
      cat '$deploy_txn_marker'
    fi
  ")" || fail "无法确认既有发布事务节点名标记 $deploy_txn_marker；拒绝继续"
  [[ -z "$txn_state" || "$txn_state" == "$BACKEND_SOURCE_HEAD $RELEASE_NODE_NAME" ]] \
    || fail "既有发布事务节点身份与提交派生名不一致；先按维护流程核查 $deploy_txn_marker，不覆盖、不换轨"

  if [[ -n "${JOURNAL_MEMBER_NODE:-}" ]]; then
    [[ "$JOURNAL_MEMBER_NODE" =~ ^[a-zA-Z0-9_-]+@127\.0\.0\.1$ ]] \
      || fail "Journal 落盘成员不属于本机 127.0.0.1，拒绝启停节点"
    journal_member_name="${JOURNAL_MEMBER_NODE%@*}"
    if [[ ! "$journal_member_name" =~ ^prod_[0-9a-f]{9,40}$ ]]; then
      [[ "$OFFLINE_UPGRADE" -eq 1 ]] \
        || fail "历史 Journal 节点 $journal_member_name 迁移必须显式使用 api --offline，并验证活动 release 与落盘成员；拒绝自动停机"
      RELEASE_LEGACY_NAME_MIGRATION=1
    fi
    if [[ "$journal_member_name" == "$RELEASE_NODE_NAME" ]]; then
      log "提交派生节点与 Journal 落盘成员同名：仅允许现有全 SHA 相符的幂等调用或既有事务续跑"
    else
      log "Journal 落盘成员 $journal_member_name → 提交派生节点 $RELEASE_NODE_NAME（待核验旧槽身份后方可离线重签）"
    fi
  fi

  if [[ "${TXN_INCOMPLETE_RETRY:-0}" == 1 && -z "$txn_state" && "$OFFLINE_UPGRADE" -eq 0 ]]; then
    fail "Journal 存在未完成的重签事务；请核查目标属于同一原始提交，并显式重试 api --offline"
  fi
  if [[ -n "${JOURNAL_MEMBER_NODE:-}" || -n "$txn_state" || "${TXN_INCOMPLETE_RETRY:-0}" == 1 ]]; then
    if [[ "$OFFLINE_UPGRADE" -eq 0 ]]; then
      OFFLINE_UPGRADE=1
      DEPLOY_ARGS+=(--offline)
    fi
  fi
fi

case "$COMPONENT" in
  all)
    deploy_api
    deploy_admin
    # all -l（合同 A06）：Backend 恰一次，总顺序 api → admin → cs artifact/gateway → web。
    # 等价于分别 api + admin + cs --skip-backend + web 四样；migrate 仍含在 api 内。
    deploy_cs skip-backend
    web_deploy "$LOCAL_MODE" "$WEB_PREFLIGHT_HEAD"
    deploy_readiness
    echo
    ok "════ 全量部署完成 / Full deploy complete ════"
    ;;
  api)
    api_phase "后端蓝绿发布"
    deploy_api
    [[ "$OFFLINE_UPGRADE" -eq 0 ]] || exit 0
    # 后端成功但 admin 前端落后于本地源码时，readiness 的 meta 比对必败；
    # 自动同步前端后再收尾，保证「重复执行 api 都能成功」。已同步则跳过构建。
    api_phase "Admin 静态产物同步"
    remote_admin_head="$(ssh_cap "curl -fsS --max-time 10 'https://$ADMIN_DOMAIN/deploy-meta.json' | sed -n 's/.*\"source_head\":\"\([0-9a-f]*\)\".*/\1/p'" 2>/dev/null || true)"
    if [[ "$remote_admin_head" != "$ADMIN_SOURCE_HEAD" ]]; then
      log "Admin 前端落后于本地源码（${remote_admin_head:-missing} → $ADMIN_SOURCE_HEAD），自动同步 ..."
      deploy_admin
    fi
    api_phase "CS 静态产物同步"
    # CS 面构建源同为 Admin 仓，readiness 要求线上 CS manifest 的 source_head
    # == ADMIN_SOURCE_HEAD（否则 exit 55 恒败）。对称 admin 逻辑：该环境已
    # 上线过 CS（CS_NGINX_CONF 已配置且远端存在，与 deploy_readiness 的 CS
    # 检查条件一致）且落后时自动补发；未上线 CS 的环境不受影响。
    # cs_validate_config 前置：CS_* 输入须 allowlist 校验通过（I6）后才能
    # 进入任何 SSH 命令拼接。
    if [[ -n "${CS_NGINX_CONF:-}" ]]; then
      cs_validate_config
      if [[ "$(ssh_cap "[ -f '$CS_NGINX_CONF' ] && echo 1 || echo 0" 2>/dev/null || true)" == 1 ]]; then
        remote_cs_head="$(ssh_cap "curl -fsS --max-time 10 'https://$CS_WIDGET_DOMAIN/manifest.json' | sed -n 's/.*\"source_head\"[[:space:]]*:[[:space:]]*\"\([0-9a-f]*\)\".*/\1/p' | head -1" 2>/dev/null || true)"
        if [[ "$remote_cs_head" != "$ADMIN_SOURCE_HEAD" ]]; then
          log "CS 面落后于本地源码（${remote_cs_head:-missing} → $ADMIN_SOURCE_HEAD），自动同步 ..."
          cs_resolve_build_paths
          deploy_cs skip-backend
        fi
      fi
    fi
    api_phase "统一 readiness 与收尾"
    deploy_readiness
    ;;
  admin)
    deploy_admin
    ;;
  cs)
    if [[ "$CS_SKIP_BACKEND" -eq 1 ]]; then
      # 显式跳过后端蓝绿（部署工具合同 S7 的 skip-backend 路径）：适用于
      # 「后端已在跑且无需升级，仅发布 CS 面」的场景。激活前 upstream
      # 复核仍会拒绝无唯一活动后端的激活。
      deploy_cs skip-backend
    else
      deploy_cs with-backend
    fi
    ;;
  migrate)
    if [[ "$OFFLINE_MIGRATE" -eq 1 ]]; then
      deploy_migrate_offline
    else
      deploy_migrate
    fi
    ;;
  rollback)
    rollback
    ;;
  *) exit 1 ;;
esac
