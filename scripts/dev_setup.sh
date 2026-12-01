#!/usr/bin/env bash
# 根 Compose 本地开发入口 / Local Compose setup; preserves existing credentials/data.
#
# 本地起停的唯一入口 / Single entry: 预检、.env 与密钥补齐、Compose 编排全部在此。
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"

usage() {
  cat <<'HELP'
Usage: bash scripts/dev_setup.sh [options]

  (无参数)           依赖预检 + 补齐 .env + 构建并启动默认栈（dev + api + admin）
  --check            只做依赖预检与 .env 初始化，不启动任何容器
  --stop             停止本地栈，保留数据卷
  --infra-only       PostgreSQL + Garage + gateway; route API to the host
  --with-livekit     Add local LiveKit signaling/media
  --with-widget      Build and start the hosted Widget/Seat static service
  --with-garage      Compatibility alias (Garage is always included)
  --profile NAME     Add dev|pro|api|admin|livekit|widget
  --no-build         Use prepared/cached images; do not build application images
  -h, --help         Show this help

Default: dev + api + admin. Missing .env is created from .env.example and the two
database passwords plus Garage/LiveKit keys are generated on first run. Later runs
preserve .env, keys and volumes. No production deployment.
HELP
}
die() { printf '\nERROR: %s\n' "$*" >&2; exit 1; }
step() { printf '\n==> %s\n' "$*"; }
INFRA_ONLY=0
BUILD=1
CHECK_ONLY=0
STOP=0
EXTRA_PROFILES=()
while (($#)); do
  case "$1" in
    --infra-only) INFRA_ONLY=1; shift ;;
    --no-build) BUILD=0; shift ;;
    --check) CHECK_ONLY=1; shift ;;
    --stop) STOP=1; shift ;;
    --with-garage) shift ;;
    --with-livekit) EXTRA_PROFILES+=(livekit); shift ;;
    --with-widget) EXTRA_PROFILES+=(widget); shift ;;
    --profile)
      [[ $# -ge 2 ]] || die '--profile needs a value'
      case "$2" in dev|pro|api|admin|livekit|widget) EXTRA_PROFILES+=("$2");; *) die "Unknown profile: $2";; esac
      shift 2 ;;

    -h|--help) usage; exit 0 ;;
    *) die "Unknown option: $1 (see --help)" ;;
  esac
done

step 'Checking prerequisites'
command -v docker >/dev/null || die '未找到 docker。安装 Docker Desktop（macOS/Windows）或 Docker Engine（Linux）后重试：https://docs.docker.com/get-docker/'
command -v openssl >/dev/null || die '未找到 openssl，无法生成本地密钥。macOS/Linux 通常自带；Windows 请在 Git Bash 内执行。'
docker compose version >/dev/null 2>&1 || die '未找到 docker compose 插件（Compose v2）。Docker Desktop 自带；Linux 需装 docker-compose-plugin。'
version="$(docker compose version --short)"
version="${version#v}"
IFS=. read -r major minor patch <<< "${version%%-*}"
[[ "$major" =~ ^[0-9]+$ && "$minor" =~ ^[0-9]+$ && "$patch" =~ ^[0-9]+$ ]] || die "Unknown Compose version: $version"
((major > 2 || (major == 2 && (minor > 23 || (minor == 23 && patch >= 1))))) ||
  die "Compose 版本过低（当前 ${version}），需要 v2.23.1+。升级 Docker Desktop 或 docker-compose-plugin 后重试。"
docker info >/dev/null 2>&1 ||
  die 'Docker 守护进程未运行。启动 Docker Desktop（或 systemctl start docker），等状态显示 Running 后重试。'

if ((STOP)); then
  [[ -f .env ]] || die '未找到 .env：这台机器还没有用本项目启动过本地栈，无需停止。'
  step 'Stopping the local stack'
  COMPOSE=(docker compose --project-directory "$ROOT" --env-file "$ROOT/.env" -f "$ROOT/docker-compose.yml")
  for profile in dev gateway api admin livekit widget; do COMPOSE+=(--profile "$profile"); done
  "${COMPOSE[@]}" stop
  printf '\n已停止，数据卷保留。再次启动：bash scripts/dev_setup.sh --no-build\n'
  exit 0
fi

step 'Preparing .env'
if [[ ! -f .env ]]; then
  (umask 077; cp .env.example .env)
  printf '    Created .env from .env.example\n'
else
  printf '    Keeping existing .env (non-empty values are never rewritten)\n'
fi
chmod 600 .env

# Only detect absent/empty assignments; never execute .env as shell code. Compose
# owns interpolation (including shell overrides, quotes and dollar signs).
# Existing nonempty values are not rewritten, even if they look like placeholders.
env_file_value() {
  awk -v key="$1" '
    $0 ~ "^[[:space:]]*(export[[:space:]]+)?" key "[[:space:]]*=" {
      v=$0; sub(/^[^=]*=/,"",v); sub(/\r$/,"",v)
      gsub(/^[[:space:]]+|[[:space:]]+$/,"",v)
      sub(/[[:space:]]+#.*$/,"",v)
      last=v
    } END {print last}' .env
}
secret_missing() {
  local value="${!1:-}"
  [[ -n "$value" ]] || value="$(env_file_value "$1")"
  case "$value" in ''|'""'|"''"|\#*) return 0 ;; esac
  return 1
}
ensure_secret() {
  local key="$1" prefix="${2:-}" bytes="${3:-32}" generated secret_file
  [[ -n "${!key:-}" ]] && return 0
  secret_missing "$key" || return 0
  generated="${prefix}$(openssl rand -hex "$bytes")"
  secret_file="$(mktemp "$ROOT/.env.XXXXXX")"
  # Fill every empty assignment so duplicate lines and later ${KEY} aliases both
  # resolve; append the key when it is absent entirely.
  awk -v key="$key" -v generated="$generated" '
    { lines[NR]=$0
      if ($0 ~ "^[[:space:]]*(export[[:space:]]+)?" key "[[:space:]]*=") {
        found=1
        v=$0; sub(/^[^=]*=/,"",v); sub(/\r$/,"",v)
        gsub(/^[[:space:]]+|[[:space:]]+$/,"",v)
        sub(/[[:space:]]+#.*$/,"",v)
        if (v=="" || v=="\"\"" || v=="\047\047") targets[NR]=1
      } }
    END {
      if (!found) print key "=" generated
      for (i=1; i<=NR; i++) print (targets[i] ? key "=" generated : lines[i])
    }' .env > "$secret_file"
  chmod 600 "$secret_file"
  mv "$secret_file" .env
  printf '    Generated %s\n' "$key"
}

# 已有数据卷说明 PostgreSQL 已完成 initdb，新密码无法登录旧库；此时必须由人填回原密码。
if secret_missing IMBOY_PG_PASSWORD || secret_missing IMBOY_PG_PRO_PASSWORD; then
  if docker volume inspect imboy_pg18_data >/dev/null 2>&1; then
    die "检测到已有数据库数据卷 imboy_pg18_data，但 .env 缺少 IMBOY_PG_PASSWORD / IMBOY_PG_PRO_PASSWORD。
  新生成的密码无法登录该卷里已创建的账号。请二选一：
    1) 在 .env 中填回原密码后重跑；
    2) 丢弃本地数据后重跑：docker volume rm imboy_pg18_data   # 会删除本地库数据"
  fi
fi
ensure_secret IMBOY_PG_PASSWORD '' 16
ensure_secret IMBOY_PG_PRO_PASSWORD '' 16
ensure_secret GARAGE_RPC_SECRET
ensure_secret IMBOY_GARAGE_ACCESS_KEY GK
ensure_secret IMBOY_GARAGE_SECRET_KEY
ensure_secret LIVEKIT_API_SECRET

if ((CHECK_ONLY)); then
  step 'Ready (no container started)'
  printf '    依赖与 .env 已就绪，启动命令：bash scripts/dev_setup.sh\n'
  exit 0
fi

# Never let an ambient COMPOSE_PROFILES silently start the separate pro database.
export COMPOSE_PROFILES=
PROFILES=(dev gateway)
if ((INFRA_ONLY)); then
  export API_UPSTREAM="${API_UPSTREAM:-host.docker.internal:9800}"
else
  PROFILES+=(api admin)
fi
PROFILES+=("${EXTRA_PROFILES[@]}")
COMPOSE=(docker compose --project-directory "$ROOT" --env-file "$ROOT/.env" -f "$ROOT/docker-compose.yml")
for profile in "${PROFILES[@]}"; do COMPOSE+=(--profile "$profile"); done
"${COMPOSE[@]}" config --quiet
# Check resolved values without sourcing .env. Compose 2.23.1 has no
# config --environment, so inspect only empty fields in its rendered YAML.
# Include api for this read-only validation even when starting infrastructure only.
missing_keys="$("${COMPOSE[@]}" --profile api config | awk '
  $1 ~ /^(POSTGRES_PASSWORD|GARAGE_DEFAULT_ACCESS_KEY|GARAGE_DEFAULT_SECRET_KEY|IMBOY_LIVEKIT_API_SECRET):$/ &&
      (NF == 1 || $2 == "\"\"" || $2 == "\047\047") { sub(/:$/, "", $1); print $1 }
  $1 == "rpc_secret" && $2 == "=" && $3 == "\"\"" { print "GARAGE_RPC_SECRET" }
')"
[[ -z "$missing_keys" ]] || die "Local internal keys resolve empty: $missing_keys; check .env references and rerun"
if [[ " ${PROFILES[*]} " == *' pro '* ]]; then
  docker network inspect imboy-network >/dev/null 2>&1 || docker network create imboy-network >/dev/null
fi

step 'Starting PostgreSQL, Garage and the local gateway'
"${COMPOSE[@]}" up -d --wait --wait-timeout 180 imboy_pg18 garage imboy_nginx

# Read actual container settings after Compose interpolation; do not reparse secrets.
container_env() {
  local id
  id="$("${COMPOSE[@]}" ps -q "$1")"
  [[ -n "$id" ]] || die "No running container for $1"
  docker inspect --format '{{range .Config.Env}}{{println .}}{{end}}' "$id" |
    awk -v key="$2" 'index($0,key "=")==1 {print substr($0,length(key)+2); exit}'
}
step 'Initializing private/public Garage buckets (existing data is retained)'
access_key="$(container_env garage GARAGE_DEFAULT_ACCESS_KEY)"
private_bucket="$(container_env garage GARAGE_DEFAULT_BUCKET)"
public_bucket="$(container_env garage GARAGE_PUBLIC_BUCKET)"
[[ -n "$access_key" && -n "$private_bucket" && -n "$public_bucket" ]] || die 'Garage initialization settings are missing'
[[ "$private_bucket" != "$public_bucket" ]] || die 'Garage private and public buckets must differ'
"${COMPOSE[@]}" exec -T garage /garage bucket info "$public_bucket" >/dev/null 2>&1 ||
  "${COMPOSE[@]}" exec -T garage /garage bucket create "$public_bucket"
"${COMPOSE[@]}" exec -T garage /garage bucket allow "$public_bucket" --read --write --owner --key "$access_key"
"${COMPOSE[@]}" exec -T garage /garage bucket website --deny "$private_bucket"
"${COMPOSE[@]}" exec -T garage /garage bucket website --allow "$public_bucket"

if ((INFRA_ONLY)); then
  if [[ ! -f config/sys.local.config ]]; then
    cp config/sys.config.example config/sys.local.config
  fi
fi

step 'Starting selected services and waiting for health checks'
if ((BUILD)); then
  for profile in "${PROFILES[@]}"; do
    case "$profile" in api|admin|widget) "${COMPOSE[@]}" build; break ;; esac
  done
fi
"${COMPOSE[@]}" up -d --no-build --wait --wait-timeout 300

# LiveKit has no image healthcheck; retry HTTP readiness after it enters running.
wait_gateway() {
  local origin_var="$1" path="$2" attempt
  for attempt in {1..20}; do
    if "${COMPOSE[@]}" exec -T imboy_nginx sh -ec \
      'origin=$(printenv "$1"); wget -q -T 5 -O /dev/null --header="Host: $origin" "http://127.0.0.1$2"' \
      sh "$origin_var" "$path"; then return 0; fi
    sleep 2
  done
  die "Gateway readiness failed: $origin_var $path; inspect compose logs"
}
[[ " ${PROFILES[*]} " != *' api '* ]] || wait_gateway API_DOMAIN /readyz
[[ " ${PROFILES[*]} " != *' admin '* ]] || wait_gateway ADMIN_DOMAIN /health
[[ " ${PROFILES[*]} " != *' widget '* ]] || wait_gateway CS_WIDGET_DOMAIN /health.txt
[[ " ${PROFILES[*]} " != *' livekit '* ]] || wait_gateway RTC_DOMAIN /

step 'Selected services are ready'
"${COMPOSE[@]}" ps
if ((INFRA_ONLY)); then
  printf '\nHost backend: check config/sys.local.config, then IMBOYENV=local make rel && IMBOYENV=local bash scripts/start_node.sh imboy_local\n'
fi
printf '\nURLs, optional services and safe stop commands: docs/guides/operations/deployment/local-development.md\n'
