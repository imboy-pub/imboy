#!/usr/bin/env bash
# IMBoy 生产部署前置检查 / Pre-flight check for production deployment
#
# Usage:
#   bash deploy/preflight.sh                                  # 检查 .env 和系统资源
#   bash deploy/preflight.sh --docker                         # 同上，附加检查 Docker 环境
#   bash deploy/preflight.sh --pg                             # 同上，附加检查 PG journal 租据 policy 前置（config 表三行）
#   bash deploy/preflight.sh --without-payment              # 所选服务未启用外部支付
#   bash deploy/preflight.sh --self-test                      # LT-06 secret 规则自测（不读 .env）
#
# Exit codes:
#   0 = all checks passed
#   1 = one or more ERROR checks failed

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ENV_FILE="${SCRIPT_DIR}/.env"
ERRORS=0
WARNINGS=0

# ── 参数解析 ──────────────────────────────────────────────────────────────────
DOCKER_CHECK=0
SELF_TEST=0
DNS_CHECK_FLAG=0
WITHOUT_PAYMENT=0
PG_CHECK=0
while [[ $# -gt 0 ]]; do
    case "$1" in
        --docker) DOCKER_CHECK=1 ;;
        --dns) DNS_CHECK_FLAG=1 ;;
        --self-test) SELF_TEST=1 ;;
        --without-payment) WITHOUT_PAYMENT=1 ;;
        --pg) PG_CHECK=1 ;;
        *)
            echo "未知参数：$1（支持 --docker、--dns、--pg 与 --without-payment）" >&2
            exit 1
            ;;
    esac
    shift
done
RED='\033[0;31m'
YELLOW='\033[1;33m'
GREEN='\033[0;32m'
BLUE='\033[0;34m'
NC='\033[0m'

ok()   { echo -e "  ${GREEN}[OK]${NC}    $*"; }
warn() { echo -e "  ${YELLOW}[WARN]${NC}  $*"; WARNINGS=$((WARNINGS+1)); }
err()  { echo -e "  ${RED}[ERROR]${NC} $*"; ERRORS=$((ERRORS+1)); }
info() { echo -e "  ${BLUE}[INFO]${NC}  $*"; }

# ── LT-06：三类核心 secret 的强度与互异规则 ─────────────────────────────────
# 规则常量与后端唯一校验源 src/lib/imboy_secret_policy.erl（min_length()=32、
# 两两互异）对齐；两端不得各自漂移。缺失/占位符仍由 check_var 报告，不重复计。

SECRET_MIN_LEN=32

# 校验单个 secret 强度：check_secret_strength <VAR_NAME> <值>
check_secret_strength() {
    local var_name="$1" val="$2"
    if [[ -z "$val" || "$val" == *CHANGE_ME* || "$val" == *example* ]]; then
        return 0
    fi
    if (( ${#val} < SECRET_MIN_LEN )); then
        err "$var_name 长度 ${#val} < ${SECRET_MIN_LEN}，过弱（LT-06 密钥拆分门）"
    else
        ok "$var_name 强度检查通过（长度 ${#val}）"
    fi
}

# 校验两个 secret 互异：check_secrets_distinct <N1> <V1> <N2> <V2>
check_secrets_distinct() {
    local n1="$1" v1="$2" n2="$3" v2="$4"
    if [[ -n "$v1" && -n "$v2" && "$v1" == "$v2" ]]; then
        err "$n1 与 $n2 相同：一类泄露将波及另一类（LT-06 密钥拆分门）"
    fi
}

# 校验两个域名互异（CSD-DEP-01 三域唯一性）：check_domains_distinct <N1> <V1> <N2> <V2>
check_domains_distinct() {
    local n1="$1" v1="$2" n2="$3" v2="$4"
    if [[ -n "$v1" && -n "$v2" && "$v1" == "$v2" ]]; then
        err "$n1 与 $n2 不能相同（每个域名必须唯一，两两不同）"
    fi
}

# 位布局合同（与 src/lib/elib_tsid.erl 对齐）：[sign=0][ts:42][node:10][seq:11]，
# node 10 bits = dc_bits + node_bits；非法配置后端启动即失败，这里提前拦截。
check_tsid_range() {
    # check_tsid_range <VAR> <值> <MIN> <MAX>
    local var="$1" val="$2" min="$3" max="$4"
    if [[ -z "$val" ]]; then
        return 0  # 缺省值合法（compose/env 有默认），不算错误
    fi
    if ! [[ "$val" =~ ^[0-9]+$ ]]; then
        err "$var 必须是非负整数（当前: ${val}）"
        return 0
    fi
    if (( val < min || val > max )); then
        err "$var 越界：允许 [${min}, ${max}]（当前: ${val}）"
    fi
}

check_tsid_positive_int() {
    # check_tsid_positive_int <VAR> <值>
    local var="$1" val="$2"
    if [[ -z "$val" ]]; then
        return 0
    fi
    if ! [[ "$val" =~ ^[0-9]+$ ]] || (( val < 1 )); then
        err "$var 必须是正整数（当前: ${val}）"
    fi
}

# 校验 API 绝对基址恰为 HTTPS 网关 origin；缺失由 check_var 报告。
check_base_url_matches_domain() {
    local url_var="$1" url="$2" dom_var="$3" dom="$4"
    if [[ -z "$url" || -z "$dom" ]]; then
        return 0
    fi
    if [[ "$url" != "https://${dom}" ]]; then
        err "${url_var}（${url}）必须恰为 https://<${dom_var}>（即 https://${dom}，https、无路径、无尾斜杠）——API 地址必须与实际 API 网关一致"
    else
        ok "${url_var} 与 ${dom_var} 一致（${url}）"
    fi
}

# --self-test：以负向 fixtures 自检上述规则函数（每个用例必须被抓到才算过）
run_secret_rules_self_test() {
    echo "▶ LT-06 secret 规则 + 三域唯一性 + base_url↔API 域比对规则自测（负向 fixtures 必须全部被抓到）"
    local passed=0 failed=0

    ERRORS=0; check_secret_strength "T_KEY" "short" >/dev/null
    if (( ERRORS == 1 )); then ok "自测1 过短(<32)被拒"; passed=$((passed+1)); else err "自测1 失败：过短未被拒"; failed=$((failed+1)); fi

    ERRORS=0; check_secret_strength "T_KEY" "$(printf 'a%.0s' {1..32})" >/dev/null
    if (( ERRORS == 0 )); then ok "自测2 达长(=32)放行"; passed=$((passed+1)); else err "自测2 失败：达长被误拒"; failed=$((failed+1)); fi

    ERRORS=0; check_secret_strength "T_KEY" "" >/dev/null
    if (( ERRORS == 0 )); then ok "自测3 缺失交由 check_var（不重复计）"; passed=$((passed+1)); else err "自测3 失败：缺失被重复计错"; failed=$((failed+1)); fi

    ERRORS=0
    check_secrets_distinct "A" "same-value-same-value-same-32" "B" "same-value-same-value-same-32" >/dev/null
    if (( ERRORS == 1 )); then ok "自测4 相同被拒"; passed=$((passed+1)); else err "自测4 失败：相同未被拒"; failed=$((failed+1)); fi

    ERRORS=0
    check_secrets_distinct "A" "value-aaaaaaaaaaaaaaaaaaaaaaaa-32" "B" "value-bbbbbbbbbbbbbbbbbbbbbbbbbbbb" >/dev/null
    if (( ERRORS == 0 )); then ok "自测5 互异放行"; passed=$((passed+1)); else err "自测5 失败：互异被误拒"; failed=$((failed+1)); fi

    # CSD-DEP-01：三域唯一性规则负向 fixtures（域名任两相同必须被抓到）
    ERRORS=0
    check_domains_distinct "A" "cs.fixt" "B" "cs.fixt" >/dev/null
    if (( ERRORS == 1 )); then ok "自测6 相同域名被拒"; passed=$((passed+1)); else err "自测6 失败：相同域名未被拒"; failed=$((failed+1)); fi

    ERRORS=0
    check_domains_distinct "A" "api.fixt" "B" "cs.fixt" >/dev/null
    if (( ERRORS == 0 )); then ok "自测7 不同域名放行"; passed=$((passed+1)); else err "自测7 失败：不同域名被误拒"; failed=$((failed+1)); fi

    # TSID-07：TSID 配置规则负向 fixtures（越界/非法值必须被抓到）
    ERRORS=0; check_tsid_range T_NODE "200" 0 127 >/dev/null
    if (( ERRORS == 1 )); then ok "自测8 TSID node_id 越界被拒"; passed=$((passed+1)); else err "自测8 失败：node_id 越界未被拒"; failed=$((failed+1)); fi

    ERRORS=0; check_tsid_range T_NODE "7" 0 7 >/dev/null
    if (( ERRORS == 0 )); then ok "自测9 TSID node_id 边界(=max)放行"; passed=$((passed+1)); else err "自测9 失败：边界值被误拒"; failed=$((failed+1)); fi

    ERRORS=0; check_tsid_range T_DC "8" 0 7 >/dev/null
    if (( ERRORS == 1 )); then ok "自测10 TSID dc_id 越界被拒"; passed=$((passed+1)); else err "自测10 失败：dc_id 越界未被拒"; failed=$((failed+1)); fi

    ERRORS=0; check_tsid_range T_BITS "abc" 1 10 >/dev/null
    if (( ERRORS == 1 )); then ok "自测11 TSID dc_bits 非整数被拒"; passed=$((passed+1)); else err "自测11 失败：非整数未被拒"; failed=$((failed+1)); fi

    ERRORS=0; check_tsid_positive_int T_LEAD "0" >/dev/null
    if (( ERRORS == 1 )); then ok "自测12 TSID 时序参数 0 被拒"; passed=$((passed+1)); else err "自测12 失败：0 未被拒"; failed=$((failed+1)); fi

    ERRORS=0; check_tsid_positive_int T_LEAD "" >/dev/null
    if (( ERRORS == 0 )); then ok "自测13 TSID 时序参数缺省放行"; passed=$((passed+1)); else err "自测13 失败：缺省被误拒"; failed=$((failed+1)); fi

    ERRORS=0; check_tsid_range T_EMPTY "" 0 127 >/dev/null
    if (( ERRORS == 0 )); then ok "自测14 TSID 数值缺省放行"; passed=$((passed+1)); else err "自测14 失败：缺省被误拒"; failed=$((failed+1)); fi

    # SC-EMBED §5：base_url ↔ Widget 域比对规则 fixtures（正例放行 + 三类漂移必抓）
    ERRORS=0
    check_base_url_matches_domain "T_URL" "https://cs.fixt" "T_DOM" "cs.fixt" >/dev/null
    if (( ERRORS == 0 )); then ok "自测15 base_url 恰为 Widget 域 origin 放行"; passed=$((passed+1)); else err "自测15 失败：合法 base_url 被误拒"; failed=$((failed+1)); fi

    ERRORS=0
    check_base_url_matches_domain "T_URL" "http://cs.fixt" "T_DOM" "cs.fixt" >/dev/null
    if (( ERRORS == 1 )); then ok "自测16 base_url http:// 被拒"; passed=$((passed+1)); else err "自测16 失败：http:// 未被拒"; failed=$((failed+1)); fi

    ERRORS=0
    check_base_url_matches_domain "T_URL" "https://cs.fixt/" "T_DOM" "cs.fixt" >/dev/null
    if (( ERRORS == 1 )); then ok "自测17 base_url 尾斜杠被拒"; passed=$((passed+1)); else err "自测17 失败：尾斜杠未被拒"; failed=$((failed+1)); fi

    ERRORS=0
    check_base_url_matches_domain "T_URL" "https://api.fixt" "T_DOM" "cs.fixt" >/dev/null
    if (( ERRORS == 1 )); then ok "自测18 base_url 域不符被拒"; passed=$((passed+1)); else err "自测18 失败：域不符未被拒"; failed=$((failed+1)); fi

    echo ""
    if (( failed > 0 )); then
        err "secret 规则自测未通过：${passed} 过 / ${failed} 败"
        return 1
    fi
    ok "secret 规则自测全部通过（${passed}/${passed}）"
    return 0
}

if [[ "$SELF_TEST" -eq 1 ]]; then
    run_secret_rules_self_test
    exit $?
fi

echo ""
echo "=========================================="
echo " IMBoy Production Pre-flight Check"
echo "=========================================="
echo ""

# ── 1. .env 文件存在 ─────────────────────────────────────────────────────────
echo "▶ 1. 检查 .env 配置文件 / Checking .env file"

if [[ ! -f "$ENV_FILE" ]]; then
    err ".env 文件不存在：请先 cp .env.example .env 并填入配置"
    echo ""
    echo "❌ 无法继续：缺少 .env 文件"
    exit 1
fi
ok ".env 文件存在"

# 加载 .env（跳过注释和空行）
set +u
while IFS='=' read -r key value; do
    [[ "$key" =~ ^#.*$ ]] && continue
    [[ -z "$key" ]] && continue
    if [[ "${IMBOY_PREFLIGHT_RESOLVED_DOMAINS:-0}" = 1 ]]; then
        case "$key" in API_DOMAIN|ADMIN_DOMAIN|CS_WIDGET_DOMAIN|RTC_DOMAIN|TURN_DOMAIN|IMBOY_BASE_URL)
            [[ "${!key+x}" = x ]] && continue ;;
        esac
    fi
    export "$key"="${value}"
done < "$ENV_FILE"
set -u

# Enterprise direct may start only with its isolated proof process configured.
case "${IMBOY_EB_DIRECT_ENABLED:-false}" in
    true)
        case ",${COMPOSE_PROFILES:-}," in
            *,enterprise-direct,*) ;;
            *) err "企业 direct 已启用，COMPOSE_PROFILES 必须包含 enterprise-direct" ;;
        esac
        for proof_key in EB_PROOF_PG_DB EB_PROOF_PG_USER EB_PROOF_PG_PASSWORD EB_PROOF_PG_SSL EB_PROOF_STORAGE_NAMESPACE EB_PROOF_STORAGE_ENDPOINT EB_PROOF_STORAGE_CONTAINER EB_PROOF_HEALTH_KEY EB_PROOF_STORAGE_ACCESS_KEY EB_PROOF_STORAGE_SECRET_KEY; do
            [[ -n "${!proof_key:-}" ]] || err "$proof_key 未设置"
        done
        if [[ "${EB_PROOF_PG_USER:-}" != "imboy_eb_proof_worker" ]]; then
            err "proof 数据库登录必须为 imboy_eb_proof_worker"
        fi
        if [[ -n "${EB_PROOF_PG_PASSWORD:-}" && ( "${EB_PROOF_PG_PASSWORD}" == "${POSTGRES_PASSWORD:-}" || "${EB_PROOF_PG_PASSWORD}" == "${IMBOY_PG_PASSWORD:-}" ) ]]; then
            err "proof 数据库凭据必须独立于应用和初始化凭据"
        fi
        if [[ -n "${EB_PROOF_STORAGE_SECRET_KEY:-}" && "${EB_PROOF_STORAGE_SECRET_KEY}" == "${IMBOY_GARAGE_SECRET_KEY:-}" ]]; then
            err "proof 存储凭据必须独立于应用凭据"
        fi
        ;;
    false) ;;
    *) err "IMBOY_EB_DIRECT_ENABLED 只能为 true 或 false" ;;
esac

# ── 2. 必填变量未留占位符 ──────────────────────────────────────────────────────
echo ""
echo "▶ 2. 检查必填变量 / Checking required variables"

check_var() {
    local var_name="$1"
    local val="${!var_name:-}"
    if [[ -z "$val" ]]; then
        err "$var_name 未设置"
    elif [[ "$val" == *"CHANGE_ME"* ]] || [[ "$val" == *"example.com"* && "$var_name" != "SENTRY_DSN" ]]; then
        err "$var_name 仍为占位符值：$val"
    else
        ok "$var_name 已设置"
    fi
}

check_var "API_DOMAIN"
check_var "ADMIN_DOMAIN"
# 客服 Widget 第三域：标准部署三域必填（fail-closed）。证书签发、Nginx vhost 与
# compose 接线均依赖该值；占位符（cs.example.com）与留空都按未填处理。
check_var "CS_WIDGET_DOMAIN"
RTC_DOMAINS=()
if [[ "${IMBOY_DEPLOY_CHECK_RTC:-1}" = 1 ]]; then RTC_DOMAINS+=(RTC_DOMAIN); fi
if [[ "${IMBOY_DEPLOY_CHECK_TURN:-1}" = 1 ]]; then RTC_DOMAINS+=(TURN_DOMAIN); fi
for domain in "${RTC_DOMAINS[@]}"; do check_var "$domain"; done
check_var "POSTGRES_USER"
check_var "POSTGRES_PASSWORD"
check_var "POSTGRES_DB"
check_var "IMBOY_DIRECT_CLEANUP_PG_USER"
check_var "IMBOY_DIRECT_CLEANUP_PG_PASSWORD"
if [[ -n "${IMBOY_DIRECT_CLEANUP_PG_USER:-}" && "${IMBOY_DIRECT_CLEANUP_PG_USER}" == "${POSTGRES_USER:-}" ]]; then
    err "IMBOY_DIRECT_CLEANUP_PG_USER 必须与应用数据库账号不同"
fi
check_var "JWT_KEY"
check_var "POSTGRE_AES_KEY"
check_var "ADM_COOKIE_SECRET"
check_var "IMBOY_SOLIDIFIED_KEY"
check_var "IMBOY_SOLIDIFIED_KEY_IV"
# password_salt 是 imboy_boot_config:validate_runtime_config/0 的 imboy_secret_policy:ensure_required_secret 强制项，
# 但此前 .env.example / preflight / compose 三处都没有它 —— 后端会以
# {missing_required_config, password_salt} 启动失败，且报错只在容器日志里。
check_var "IMBOY_PASSWORD_SALT"
check_var "GRAFANA_ADMIN_PASSWORD"
if [[ "${IMBOY_DEPLOY_CHECK_RTC:-1}" = 1 ]]; then
    check_var "LIVEKIT_API_KEY"
    check_var "LIVEKIT_API_SECRET"
fi

# LT-06：三类核心 secret 强度（>=32）与两两互异（规则与 imboy_secret_policy 对齐）
check_secret_strength "JWT_KEY" "${JWT_KEY:-}"
check_secret_strength "POSTGRE_AES_KEY" "${POSTGRE_AES_KEY:-}"
check_secret_strength "ADM_COOKIE_SECRET" "${ADM_COOKIE_SECRET:-}"
check_secret_strength "IMBOY_DIRECT_CLEANUP_PG_PASSWORD" "${IMBOY_DIRECT_CLEANUP_PG_PASSWORD:-}"
check_secrets_distinct "IMBOY_DIRECT_CLEANUP_PG_PASSWORD" "${IMBOY_DIRECT_CLEANUP_PG_PASSWORD:-}" "POSTGRES_PASSWORD" "${POSTGRES_PASSWORD:-}"
check_secrets_distinct "JWT_KEY" "${JWT_KEY:-}" "POSTGRE_AES_KEY" "${POSTGRE_AES_KEY:-}"
check_secrets_distinct "JWT_KEY" "${JWT_KEY:-}" "ADM_COOKIE_SECRET" "${ADM_COOKIE_SECRET:-}"
check_secrets_distinct "POSTGRE_AES_KEY" "${POSTGRE_AES_KEY:-}" "ADM_COOKIE_SECRET" "${ADM_COOKIE_SECRET:-}"

is_domain() {
    [[ "$1" =~ ^[A-Za-z0-9]([A-Za-z0-9.-]*[A-Za-z0-9])$ ]] \
        && [[ "$1" == *.* ]] && [[ "$1" != *..* ]]
}
is_email() { [[ "$1" =~ ^[^[:space:]@]+@[^[:space:]@]+\.[^[:space:]@]+$ ]]; }

if ! is_domain "${API_DOMAIN:-}"; then err "API_DOMAIN 不是有效的纯域名（不要带 https:// 或路径）"; fi
if ! is_domain "${ADMIN_DOMAIN:-}"; then err "ADMIN_DOMAIN 不是有效的纯域名（不要带 https:// 或路径）"; fi
if ! is_domain "${CS_WIDGET_DOMAIN:-}"; then err "CS_WIDGET_DOMAIN 不是有效的纯域名（不要带 https:// 或路径）"; fi
# 三域两两不同（CSD-DEP-01；重复会使 Nginx server_name 冲突、证书签发对象错乱）
check_domains_distinct "API_DOMAIN" "${API_DOMAIN:-}" "ADMIN_DOMAIN" "${ADMIN_DOMAIN:-}"
check_domains_distinct "API_DOMAIN" "${API_DOMAIN:-}" "CS_WIDGET_DOMAIN" "${CS_WIDGET_DOMAIN:-}"
check_domains_distinct "ADMIN_DOMAIN" "${ADMIN_DOMAIN:-}" "CS_WIDGET_DOMAIN" "${CS_WIDGET_DOMAIN:-}"
for domain in "${RTC_DOMAINS[@]}"; do
    if ! is_domain "${!domain:-}"; then err "$domain 不是有效的纯域名（不要带 https:// 或路径）"; fi
    for app_domain in API_DOMAIN ADMIN_DOMAIN CS_WIDGET_DOMAIN; do
        check_domains_distinct "$domain" "${!domain:-}" "$app_domain" "${!app_domain:-}"
    done
done
if [[ "${#RTC_DOMAINS[@]}" = 2 ]]; then
    check_domains_distinct "RTC_DOMAIN" "${RTC_DOMAIN:-}" "TURN_DOMAIN" "${TURN_DOMAIN:-}"
fi
# API base 与 API 网关保持一致；旧 Widget/Seat 地址由独立配置派生。
check_var "IMBOY_BASE_URL"
check_base_url_matches_domain "IMBOY_BASE_URL" "${IMBOY_BASE_URL:-}" "API_DOMAIN" "${API_DOMAIN:-}"
if ! is_email "${CERTBOT_EMAIL:-}"; then err "CERTBOT_EMAIL 格式无效"; fi

# ── 2a. LiveKit 域名 DNS 解析（可选开关，开启即 fail-closed）─────────────────
# 用法：bash preflight.sh --dns 或 .env 设 PREFLIGHT_CHECK_DNS=true。
# 默认关闭：离线/内网 CI 无解析器时不应堵死部署；生产首次部署建议开启，
# DNS 未生效就跑 init-letsencrypt 只会撞 Let's Encrypt 速率限制。
DNS_CHECK=0
if [[ "$DNS_CHECK_FLAG" -eq 1 ]]; then DNS_CHECK=1; fi
case "$(echo "${PREFLIGHT_CHECK_DNS:-false}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')" in
    true|1) DNS_CHECK=1 ;;
esac
if [[ "$DNS_CHECK" -eq 1 ]]; then
    resolve_domain() {
        local d="$1"
        # 返回 0=解析成功 1=解析失败（无 A 记录）2=本机无任何解析工具
        if command -v getent &>/dev/null; then
            getent ahostsv4 "$d" &>/dev/null && return 0 || return 1
        elif command -v host &>/dev/null; then
            host -t A "$d" &>/dev/null && return 0 || return 1
        elif command -v dig &>/dev/null; then
            dig +short A "$d" 2>/dev/null | grep -q . && return 0 || return 1
        elif command -v nslookup &>/dev/null; then
            nslookup "$d" &>/dev/null && return 0 || return 1
        else
            return 2
        fi
    }
    for DNS_VAR_NAME in "${RTC_DOMAINS[@]}"; do
        DNS_VAL="${!DNS_VAR_NAME:-}"
        [[ -z "$DNS_VAL" ]] && continue
        DNS_RC=0
        resolve_domain "$DNS_VAL" || DNS_RC=$?
        case "$DNS_RC" in
            0) ok "$DNS_VAR_NAME DNS 解析通过（${DNS_VAL}）" ;;
            2) warn "无法检查 $DNS_VAR_NAME DNS（无 getent/host/dig/nslookup）" ;;
            *) err "${DNS_VAR_NAME}（${DNS_VAL}）无 A 记录解析 —— 证书签发（ACME HTTP-01）与客户端连接都会失败，先配好 DNS 再部署" ;;
        esac
    done
else
    info "LiveKit 域名 DNS 检查未开启（--dns 或 PREFLIGHT_CHECK_DNS=true 开启）"
fi

# ── 2a-bis. LiveKit embedded TURN（LIVEKIT_TURN_ENABLED=true 时 fail-closed）──
# W5 终态前置门（LK-01 §2.2 约束 3）：旧 TURN 未退场（3478/5349 仍被占）或
# TURN 证书未就绪时拒绝启动 —— 双 TURN 会 bind 冲突导致容器崩溃，缺证书则
# LiveKit turn.enabled:true 起不来。
TURN_ENABLED="$(echo "${LIVEKIT_TURN_ENABLED:-false}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
case "$TURN_ENABLED" in
    true|1)
        ok "LIVEKIT_TURN_ENABLED=true（embedded TURN：UDP 3478 + TLS 5349 + relay 50201-50500）"
        expected_turn_service=imboy_livekit
        case "${IMBOY_DEPLOY_PROFILE:-}" in
            prod-turn) expected_turn_service=prod_imboy_livekit_turn ;;
            prod-sni) expected_turn_service=prod_imboy_livekit_sni ;;
        esac
        owns_turn_port() {
            local port="$1" proto="$2" binding template owner published
            command -v docker >/dev/null 2>&1 || return 1
            template='{{if .State.Running}}{{index .Config.Labels "com.docker.compose.project"}}/{{index .Config.Labels "com.docker.compose.service"}}{{range index .NetworkSettings.Ports "'"$port/$proto"'"}} {{.HostPort}}{{end}}{{end}}'
            binding="$(docker inspect --type container --format "$template" imboy_livekit 2>/dev/null)" || return 1
            read -r owner published <<< "$binding"
            [ "$owner" = "${IMBOY_DEPLOY_PROJECT:-imboy}/$expected_turn_service" ] || return 1
            case " $published " in
                *" $port "*) return 0 ;;
                *) return 1 ;;
            esac
        }
        # 端口冲突 fail-closed（同 W5 端口合同；check_port 的 warn 语义不够）
        check_port_conflict() {
            local port="$1" proto="$2"
            if owns_turn_port "$port" "$proto"; then
                ok "端口 ${port}/${proto} 由当前 LiveKit 持有"
                return 0
            fi
            if command -v ss &>/dev/null; then
                ss -lnup 2>/dev/null | grep -q ":${port} " \
                    || ss -lntp 2>/dev/null | grep -q ":${port} " || return 0
                err "端口 ${port}/${proto} 已被占用 —— TURN 开启时 3478/5349 归 LiveKit，旧 TURN（eturnal/coturn）必须先删除（不得双活）"
            elif command -v lsof &>/dev/null; then
                lsof -i:"${port}" &>/dev/null \
                    && err "端口 ${port} 已被占用 —— TURN 开启时 3478/5349 归 LiveKit，旧 TURN（eturnal/coturn）必须先删除（不得双活）" \
                    || true
            else
                info "无法检查端口 ${port}（ss/lsof 不可用）"
            fi
        }
        check_port_conflict 3478 udp
        if [[ "${IMBOY_DEPLOY_PROFILE:-prod}" != prod-sni ]]; then
            check_port_conflict 5349 tcp
        fi
        # 证书目录必须已含 fullchain/privkey（install.sh 的证书签发发生在启动之后，
        # 首装两段式：先 false 完成签发，再 true 重跑收敛）
        TURN_DEFAULT_CERT_DIR="${DATA_DIR:-./data}/certbot/conf/live/${TURN_DOMAIN:-}"
        TURN_CERT_DIR="${LIVEKIT_TURN_CERT_DIR:-$TURN_DEFAULT_CERT_DIR}"
        if [[ -s "$TURN_CERT_DIR/fullchain.pem" && -s "$TURN_CERT_DIR/privkey.pem" ]]; then
            ok "TURN TLS 证书就绪（${TURN_CERT_DIR}，容器内只读挂载）"
        elif [[ "${IMBOY_BOOTSTRAP_TURN_CERT:-0}" = 1 \
            && "${IMBOY_DEPLOY_PROFILE:-}" =~ ^prod-(turn|sni)$ \
            && "$TURN_CERT_DIR" = "$TURN_DEFAULT_CERT_DIR" ]]; then
            info "将在启动 LiveKit 前通过独立 HTTP-01 签发 TURN 证书"
        else
            err "TURN TLS 证书未就绪：${TURN_CERT_DIR} 缺 fullchain.pem/privkey.pem。首次安装请先保持 LIVEKIT_TURN_ENABLED=false 完成证书签发（init-letsencrypt.sh 会签发 TURN_DOMAIN），再置 true 重跑 install.sh"
        fi
        ;;
    false|0|"") info "LIVEKIT_TURN_ENABLED=false（embedded TURN 未启用；受限 NAT 先走 ICE/TCP 7881 兜底）" ;;
    *) err "LIVEKIT_TURN_ENABLED 仅支持 true/1/false/0" ;;
esac

UPTRACE_ENABLED_VALUE="$(echo "${UPTRACE_ENABLED:-false}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
case "$UPTRACE_ENABLED_VALUE" in
    true|1)
        for var_name in UPTRACE_DOMAIN UPTRACE_ADMIN_EMAIL UPTRACE_SERVICE_SECRET \
                        UPTRACE_PG_PASSWORD UPTRACE_CLICKHOUSE_PASSWORD UPTRACE_REDIS_PASSWORD \
                        UPTRACE_ADMIN_PASSWORD UPTRACE_PROJECT_TOKEN; do
            check_var "$var_name"
        done
        if ! is_domain "${UPTRACE_DOMAIN:-}"; then err "UPTRACE_DOMAIN 不是有效的纯域名"; fi
        if [[ "${UPTRACE_DOMAIN:-}" == "${API_DOMAIN:-}" || "${UPTRACE_DOMAIN:-}" == "${ADMIN_DOMAIN:-}" || "${UPTRACE_DOMAIN:-}" == "${CS_WIDGET_DOMAIN:-}" ]]; then
            err "UPTRACE_DOMAIN 必须与 API_DOMAIN / ADMIN_DOMAIN / CS_WIDGET_DOMAIN 不同"
        fi
        if ! is_email "${UPTRACE_ADMIN_EMAIL:-}"; then err "UPTRACE_ADMIN_EMAIL 格式无效"; fi
        ok "Uptrace 可选栈已启用并配置"
        ;;
    false|0|"") info "Uptrace 未启用" ;;
    *) err "UPTRACE_ENABLED 仅支持 true/1/false/0" ;;
esac

# SMTP 不设单独假开关：客户填写任一核心项即视为启用，并要求整组完整。
if [[ -n "${IMBOY_SMTP_RELAY:-}${IMBOY_SMTP_USERNAME:-}${IMBOY_SMTP_PASSWORD:-}${IMBOY_SMTP_FROM:-}" ]]; then
    check_var "IMBOY_SMTP_RELAY"
    check_var "IMBOY_SMTP_USERNAME"
    check_var "IMBOY_SMTP_PASSWORD"
    SMTP_FROM_VALUE="${IMBOY_SMTP_FROM:-${IMBOY_SMTP_USERNAME:-}}"
    if ! is_email "$SMTP_FROM_VALUE"; then err "IMBOY_SMTP_FROM（或回退的 USERNAME）必须是有效邮箱"; fi
    if ! [[ "${IMBOY_SMTP_PORT:-}" =~ ^[0-9]+$ ]] || (( IMBOY_SMTP_PORT < 1 || IMBOY_SMTP_PORT > 65535 )); then
        err "IMBOY_SMTP_PORT 必须是 1-65535"
    fi
    case "$(echo "${IMBOY_SMTP_SSL:-}" | tr '[:upper:]' '[:lower:]')" in
        true|1|false|0) ok "SMTP TLS 开关有效" ;;
        *) err "IMBOY_SMTP_SSL 仅支持 true/1/false/0" ;;
    esac
else
    info "SMTP 未配置，邮件验证码/通知不可用"
fi

SMS_SWITCH="$(echo "${IMBOY_SMS_SWITCH:-off}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
case "$SMS_SWITCH" in
    off) info "短信发送未启用" ;;
    on)
        case "${IMBOY_SMS_PLATFORM:-}" in
            yjsms)
                check_var "IMBOY_YJSMS_ACCOUNT"
                check_var "IMBOY_YJSMS_SECRET"
                check_var "IMBOY_YJSMS_URL"
                [[ "${IMBOY_YJSMS_URL:-}" == https://* ]] || err "IMBOY_YJSMS_URL 必须使用 https://"
                ;;
            jsms)
                check_var "IMBOY_JPUSH_APP_KEY"
                check_var "IMBOY_JPUSH_MASTER_SECRET"
                check_var "IMBOY_JSMS_TEMP_ID"
                check_var "IMBOY_JSMS_SIGN_ID"
                ;;
            aliyun) err "IMBOY_SMS_PLATFORM=aliyun 尚无发送实现；当前仅支持 yjsms 或 jsms" ;;
            *) err "IMBOY_SMS_PLATFORM 必须为 yjsms 或 jsms" ;;
        esac
        ;;
    *) err "IMBOY_SMS_SWITCH 仅支持 on 或 off" ;;
esac

# RSA 密钥文件（检查路径已设置且文件存在）
#
# ⚠️ .env 里配的是**容器内**路径（/opt/imboy/priv_runtime/...），而本脚本跑在
# 宿主机上。直接 `[[ -f "$path" ]]` 检查容器路径在宿主机必然为假 —— 这会让
# preflight 无条件报两个 ERROR，install.sh 因此永远过不去。
# compose 的映射是 ${DATA_DIR}/backend_priv → /opt/imboy/priv_runtime，
# 按此把容器路径翻译回宿主机路径再检查。
container_to_host_path() {
    local p="$1"
    case "$p" in
        /opt/imboy/priv_runtime/*)
            echo "${SCRIPT_DIR}/${DATA_DIR:-./data}/backend_priv/${p#/opt/imboy/priv_runtime/}"
            ;;
        /opt/imboy/log/*)
            echo "${SCRIPT_DIR}/${DATA_DIR:-./data}/backend_log/${p#/opt/imboy/log/}"
            ;;
        *)
            echo "$p"
            ;;
    esac
}

check_rsa_key() {
    local var_name="$1"
    local path="${!var_name:-}"
    local host_path
    if [[ -z "$path" ]]; then
        err "$var_name 未设置（生产 fail-fast）"
        return
    fi
    host_path="$(container_to_host_path "$path")"
    if [[ ! -f "$host_path" ]]; then
        err "$var_name=$path 文件不存在（宿主机路径 ${host_path}；由 install.sh 自动生成，或见 .env.example 的生成方式）"
    else
        ok "$var_name 文件存在（宿主机 ${host_path}）"
    fi
}
check_rsa_key "IMBOY_LOGIN_RSA_PUB_KEY_FILE"
check_rsa_key "IMBOY_LOGIN_RSA_PRIV_KEY_FILE"

# API_AUTH_SWITCH 必须是 on
if [[ "${IMBOY_API_AUTH_SWITCH:-}" != "on" ]]; then
    err "IMBOY_API_AUTH_SWITCH 未设置为 on（生产环境 fail-fast）"
else
    ok "IMBOY_API_AUTH_SWITCH=on"
fi

# 部署能力预设。旧值仅用于读取已有配置。
PRODUCT_PROFILE="$(printf '%s' "${IMBOY_PRODUCT_PROFILE:-standard}" | tr '[:upper:]' '[:lower:]' | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')"
case "$PRODUCT_PROFILE" in
    community) PRODUCT_PROFILE=standard ;;
    enterprise) PRODUCT_PROFILE=audited ;;
    standard|audited) ;;
    *) err "IMBOY_PRODUCT_PROFILE 不是受支持的功能策略 / Unsupported capability preset" ;;
esac
E2EE_MODE="$(echo "${IMBOY_E2EE_MODE:-disabled}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
case "$E2EE_MODE" in
    disabled|optional|required|compliance) ok "IMBOY_E2EE_MODE=${E2EE_MODE}" ;;
    *) err "IMBOY_E2EE_MODE 非法" ;;
esac
case "${IMBOY_FEATURE_E2EE:-false}" in
    true|false|0|1) ok "IMBOY_FEATURE_E2EE=${IMBOY_FEATURE_E2EE:-false}" ;;
    *) err "IMBOY_FEATURE_E2EE 非法" ;;
esac
case "${IMBOY_TEXTGUARD_MODE:-legacy}" in
    legacy|shadow|rust) ok "IMBOY_TEXTGUARD_MODE=${IMBOY_TEXTGUARD_MODE:-legacy}" ;;
    *) err "IMBOY_TEXTGUARD_MODE 非法" ;;
esac
for FEATURE_ENV in IMBOY_FEATURE_CHANNEL IMBOY_FEATURE_CHANNEL_ORDER; do
    FEATURE_VALUE="$(echo "${!FEATURE_ENV:-true}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
    if [[ "$FEATURE_VALUE" != "true" && "$FEATURE_VALUE" != "1" ]]; then
        err "$FEATURE_ENV 必须为 true/1（销售版核心能力不可关闭）"
    else
        ok "$FEATURE_ENV=true"
    fi
done

# Garage 是 community/business 单机包的核心服务，凭据全部由 install.sh 生成。
if [[ -z "${IMBOY_GARAGE_ENDPOINT:-}" || -z "${IMBOY_GARAGE_ACCESS_KEY:-}" || -z "${IMBOY_GARAGE_SECRET_KEY:-}" ]]; then
    err "Garage S3 未配置（IMBOY_GARAGE_ENDPOINT / ACCESS_KEY / SECRET_KEY）"
elif [[ -z "${GARAGE_RPC_SECRET:-}" ]]; then
    err "GARAGE_RPC_SECRET 未设置"
else
    ok "Garage S3 已配置（单机内置服务）"
fi

# ── P0-03 S3 endpoint 三元组泄漏门：客户端可达的 URL 不得指向 compose 内网地址 ──
# IMBOY_GARAGE_ENDPOINT 允许（且默认）为 http://garage:3900（服务端容器内访问）；
# IMBOY_GARAGE_PUBLIC_ENDPOINT（presign 直传/下载）与 IMBOY_GARAGE_PUBLIC_BASE_URL
# （匿名公开资源 Website 基址）会下发到客户端，填内网地址等于附件功能全挂。
garage_url_is_internal() {
    local url="$1"
    [[ "$url" == *"garage:3900"* || "$url" == *"garage:3902"* || "$url" == "http://garage"* || "$url" == "https://garage"* ]]
}
if [[ -n "${IMBOY_GARAGE_PUBLIC_ENDPOINT:-}" ]] && garage_url_is_internal "${IMBOY_GARAGE_PUBLIC_ENDPOINT}"; then
    err "IMBOY_GARAGE_PUBLIC_ENDPOINT 是客户端可达地址，禁止指向 compose 内网（garage:3900/3902）；请用 https://<API_DOMAIN>/s3（默认）或独立 S3 域名"
fi
if [[ -n "${IMBOY_GARAGE_PUBLIC_BASE_URL:-}" ]] && garage_url_is_internal "${IMBOY_GARAGE_PUBLIC_BASE_URL}"; then
    err "IMBOY_GARAGE_PUBLIC_BASE_URL 是匿名公开资源地址，禁止指向 compose 内网（garage:3900/3902）；请填客户端可达的公开 Website 域名"
fi
# 未显式配置不算错误（特殊部署形态不卡死），但必须告知将生效的兜底值（A5-P03-4）。
if [[ -n "${IMBOY_GARAGE_PUBLIC_ENDPOINT:-}" ]]; then
    ok "S3 API 公网 endpoint 已显式配置（已通过内网地址泄漏检查）"
else
    warn "IMBOY_GARAGE_PUBLIC_ENDPOINT 未设置：将生效兜底值 https://<API_DOMAIN>/s3（nginx /s3 反代 garage:3900，S3 API 经 API 域名）；独立 S3 域名部署需在 .env 显式设置"
fi
if [[ -n "${IMBOY_GARAGE_PUBLIC_BASE_URL:-}" ]]; then
    ok "S3 公开 Website 基址已显式配置（已通过内网地址泄漏检查）"
else
    warn "IMBOY_GARAGE_PUBLIC_BASE_URL 未设置：将生效兜底值 = 镜像内 sys.config 默认（官方示例域名，仅供 imboy.pub 官方部署）；客户自部署应显式设置匿名公开资源 Website 地址"
fi

# 附件存储注册表 fail-closed：镜像内 sys.config 空根，不派生就意味着所有上传 503。
REGISTRY_FROM_GARAGE=$(echo "${IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE:-true}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')
case "$REGISTRY_FROM_GARAGE" in
    true|1) ok "附件存储注册表按 IMBOY_GARAGE_* 派生（IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE=true）" ;;
    *) warn "IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE 已关闭：除非镜像内 sys.config 显式登记了 attachment_storage_registry 根，否则附件上传将返回 503 upload_root_unavailable" ;;
esac

# 面聊记录后台作业 worker：关闭时装配 / 清理重试作业不消费，录完的记录停在 assembling。
# 缺省 true 与 docker-compose.yml 生产档（${IMBOY_TALK_RECORD_JOB_WORKER_ENABLED:-true}）一致。
TALK_RECORD_JOB_WORKER=$(echo "${IMBOY_TALK_RECORD_JOB_WORKER_ENABLED:-true}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')
case "$TALK_RECORD_JOB_WORKER" in
    true|1) ok "面聊记录后台作业 worker 已开启（IMBOY_TALK_RECORD_JOB_WORKER_ENABLED=true）" ;;
    false|0) warn "IMBOY_TALK_RECORD_JOB_WORKER_ENABLED 已关闭：除非镜像内 sys.config 显式设置了 talk_record_job_worker_enabled，否则面聊记录的装配/清理作业不会被消费，录完的记录会停在 assembling" ;;
    *) err "IMBOY_TALK_RECORD_JOB_WORKER_ENABLED 取值非法（「${IMBOY_TALK_RECORD_JOB_WORKER_ENABLED}」）：仅接受 true / 1 / false / 0（忽略大小写与首尾空白），后端节点会拒绝启动" ;;
esac

# 附件删除 worker：物理删除 delete_intent 附件字节（不可逆）。缺省 true，与生产部署模板
# （docker-compose.yml 生产档 ${IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED:-true}）一致。
ATTACHMENT_DELETE_WORKER=$(echo "${IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED:-true}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')
case "$ATTACHMENT_DELETE_WORKER" in
    true|1) ok "附件删除 worker 已开启（IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED=true，不可逆）：delete_intent 附件字节会被物理删除" ;;
    false|0) warn "IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED 已关闭：删除记录/附件后的存储字节不会物理清理，清理状态一直停在 pending" ;;
    *) err "IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED 取值非法（「${IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED}」）：仅接受 true / 1 / false / 0（忽略大小写与首尾空白），后端节点会拒绝启动" ;;
esac

# ── P0-04：monitoring 启用时 postgres_exporter 必须使用专用只读账号 ───────────
# Compose 已删除 PG_EXPORTER_* → POSTGRES_* 回退；这里 fail-fast 保证 monitoring
# 档不会带着空账号或复用主库账号上线（exporter 只需要 pg_monitor 只读角色，
# 幂等建号 SQL 见 deploy/prometheus/postgres-exporter-account.sql）。
# 报错不回显任何 secret 值。monitoring 未启用时不要求配置 exporter 凭据。
case ",${COMPOSE_PROFILES:-}," in
    *,monitoring,*)
        echo ""
        echo "▶ 2d. 检查 monitoring 导出器账号 / Checking monitoring exporter account"
        if [[ -z "${PG_EXPORTER_USER:-}" || -z "${PG_EXPORTER_PASSWORD:-}" ]]; then
            err "monitoring 已启用但 PG_EXPORTER_USER / PG_EXPORTER_PASSWORD 未设置 —— postgres_exporter 禁止回退主库凭据，请先按 deploy/prometheus/postgres-exporter-account.sql 建号并在 .env 填写"
        else
            if [[ "${PG_EXPORTER_USER}" == "${POSTGRES_USER:-}" ]]; then
                err "PG_EXPORTER_USER 不得与 POSTGRES_USER 相同（exporter 必须使用独立只读账号，不复用应用库账号）"
            fi
            if [[ "${PG_EXPORTER_PASSWORD}" == "${POSTGRES_PASSWORD:-}" ]]; then
                err "PG_EXPORTER_PASSWORD 不得与 POSTGRES_PASSWORD 相同（监控凭据泄露不得波及主库）"
            fi
            if [[ "${PG_EXPORTER_USER}" == "postgres" ]]; then
                err "PG_EXPORTER_USER 不得为 postgres 超级用户"
            fi
            ok "postgres_exporter 使用专用只读账号（独立于主库凭据）"
        fi
        ;;
esac

# SENTRY_DSN 是可选的，但警告
if [[ -z "${SENTRY_DSN:-}" ]]; then
    warn "SENTRY_DSN 未设置（可选，但建议生产环境配置以获取错误追踪）"
else
    ok "SENTRY_DSN 已设置"
fi

# ── 2c. 插件生命周期开关 / Plugin lifecycle switch (A-28) ──────────────────────
PLUGIN_LIFECYCLE="$(echo "${IMBOY_PLUGIN_LIFECYCLE_ENABLED:-false}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
if [[ "$PLUGIN_LIFECYCLE" != "true" && "$PLUGIN_LIFECYCLE" != "1" ]]; then
    info "IMBOY_PLUGIN_LIFECYCLE_ENABLED=${PLUGIN_LIFECYCLE}（动态插件写操作未启用，默认期望态）"
    info "  /api/adm/plugin/* 的 install/enable/disable/upgrade/uninstall/reset/force_uninstall 返回「功能未启用」"
    info "  内置功能开关（channel/moment/location/group_collab）是纯 manifest，不受影响"
else
    info "IMBOY_PLUGIN_LIFECYCLE_ENABLED=true（动态插件写操作已放行）"
    info "  SEC-02 收口生效：install path 必须位于受控插件根（IMBOY_PLUGIN_ROOT，默认 priv/plugins）内"
    # SEC-02：审计预设强制校验插件签名，与后端启动检查一致。
    if [[ "$PRODUCT_PROFILE" == "audited" ]]; then
        if [[ -z "${IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES:-}" ]]; then
            err "审计预设启用动态插件生命周期时，须设置 IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES（逗号分隔的 32 字节 Ed25519 公钥文件路径） / The audited preset requires trusted plugin signing keys"
        else
            MISSING=0
            IFS=',' read -ra KEY_FILES <<< "$IMBOY_PLUGIN_TRUSTED_PUBLIC_KEY_FILES"
            for KEY_FILE in "${KEY_FILES[@]}"; do
                KEY_FILE="$(echo "$KEY_FILE" | xargs)"
                [[ -z "$KEY_FILE" ]] && continue
                if [[ ! -f "$KEY_FILE" ]]; then
                    err "可信公钥文件不存在：${KEY_FILE}（后端加载时跳过该 key，等价缺配置）"
                    MISSING=1
                fi
            done
            if [[ $MISSING -eq 0 ]]; then
                ok "审计预设的插件签名公钥文件已配置"
            fi
        fi
    fi
fi

# ── 2b. 支付模式与凭据检查 / Payment mode & credentials ───────────────────────
echo ""
echo "▶ 2b. 检查支付配置 / Checking payment configuration"

if [[ "$WITHOUT_PAYMENT" = 1 ]]; then
    info "所选 Compose 服务未启用外部支付网关 / Payment gateway disabled for the selected services"
else
PAYMENT_MODE="${IMBOY_PAYMENT_MODE:-sandbox}"
GATEWAY_ENABLED="$(echo "${IMBOY_PAYMENT_GATEWAY_ENABLED:-false}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
SALES_RELEASE_RAW="$(echo "${IMBOY_SALES_RELEASE:-true}" | tr '[:upper:]' '[:lower:]' | tr -d '[:space:]')"
case "$SALES_RELEASE_RAW" in
    true|1) SALES_RELEASE=true ;;
    false|0) SALES_RELEASE=false ;;
    *)
        err "IMBOY_SALES_RELEASE 必须为 true/1 或 false/0"
        SALES_RELEASE=false
        ;;
esac

# 外部支付网关总开关关闭时，网关端点（充值/回调/提现）由 handler 直接返回
# ERR_FEATURE_DISABLED，后端也跳过网关凭据的启动校验，因此这里不该拦人。
# 关闭是默认值：没有真实商户凭据的部署方本来就装不起来（sandbox 在 strict
# 环境 fail-fast，live 又缺凭据 fail-fast），那是死锁不是安全。
if [[ "$GATEWAY_ENABLED" != "true" && "$GATEWAY_ENABLED" != "1" ]]; then
    if [[ "$SALES_RELEASE" == "true" ]]; then
        err "销售发布要求 IMBOY_PAYMENT_GATEWAY_ENABLED=true；当前外部支付网关未启用"
        info "  若仅运行社区/钱包演示，请显式设置 IMBOY_SALES_RELEASE=false"
    else
        info "IMBOY_PAYMENT_GATEWAY_ENABLED=${GATEWAY_ENABLED}（外部支付网关未启用）"
        info "  充值 / 网关回调 / 提现端点将返回「功能未启用」；站内钱包账务（余额/流水/红包/转账）不受影响"
        info "  需要对外收款时：置为 true，并按下方要求配齐 IMBOY_PAYMENT_MODE=live + 至少一个网关的完整凭据"
    fi
elif [[ "$PAYMENT_MODE" == "live" ]]; then
    ok "IMBOY_PAYMENT_MODE=live（真实扣款模式）"
    all_set() {
        local var_name
        for var_name in "$@"; do [[ -n "${!var_name:-}" ]] || return 1; done
    }
    any_set() {
        local var_name
        for var_name in "$@"; do [[ -z "${!var_name:-}" ]] || return 0; done
        return 1
    }
    WECHAT_CREDENTIAL_VARS=(IMBOY_WECHAT_MCH_ID IMBOY_WECHAT_APP_ID IMBOY_WECHAT_API_V3_KEY
                           IMBOY_WECHAT_CERT_SERIAL IMBOY_WECHAT_PRIVATE_KEY
                           IMBOY_WECHAT_PLATFORM_PUBLIC_KEY)
    WECHAT_VARS=("${WECHAT_CREDENTIAL_VARS[@]}" IMBOY_WECHAT_NOTIFY_URL)
    ALIPAY_CREDENTIAL_VARS=(IMBOY_ALIPAY_APP_ID IMBOY_ALIPAY_PRIVATE_KEY
                           IMBOY_ALIPAY_PUBLIC_KEY)
    ALIPAY_VARS=("${ALIPAY_CREDENTIAL_VARS[@]}" IMBOY_ALIPAY_NOTIFY_URL)
    STRIPE_VARS=(IMBOY_STRIPE_SECRET_KEY IMBOY_STRIPE_WEBHOOK_SECRET)
    WECHAT_OK=false
    ALIPAY_OK=false
    STRIPE_OK=false
    if all_set "${WECHAT_VARS[@]}" && [[ "${IMBOY_WECHAT_NOTIFY_URL}" == https://* ]]; then
        WECHAT_OK=true
    elif any_set "${WECHAT_CREDENTIAL_VARS[@]}"; then
        err "微信支付配置不完整，需填写 ${WECHAT_VARS[*]}，且回调必须为 HTTPS"
    fi
    if all_set "${ALIPAY_VARS[@]}" && [[ "${IMBOY_ALIPAY_NOTIFY_URL}" == https://* ]]; then
        ALIPAY_OK=true
    elif any_set "${ALIPAY_CREDENTIAL_VARS[@]}"; then
        err "支付宝配置不完整，需填写 ${ALIPAY_VARS[*]}，且回调必须为 HTTPS"
    fi
    if all_set "${STRIPE_VARS[@]}"; then
        STRIPE_OK=true
    elif any_set "${STRIPE_VARS[@]}"; then
        err "Stripe 配置不完整，需填写 ${STRIPE_VARS[*]}"
    fi
    if $WECHAT_OK; then ok "微信支付凭据完整"; fi
    if $ALIPAY_OK; then ok "支付宝凭据完整"; fi
    if $STRIPE_OK; then ok "Stripe 凭据完整"; fi
    if ! $WECHAT_OK && ! $ALIPAY_OK && ! $STRIPE_OK; then
        err "IMBOY_PAYMENT_MODE=live 但没有任何网关填写完整凭据 — 启动将 fail-fast"
        info "至少配置以下其一："
        info "  微信：${WECHAT_VARS[*]}"
        info "  支付宝：${ALIPAY_VARS[*]}"
        info "  Stripe：IMBOY_STRIPE_SECRET_KEY + IMBOY_STRIPE_WEBHOOK_SECRET"
    fi
else
    if [[ "$SALES_RELEASE" == "true" ]]; then
        err "销售发布要求 IMBOY_PAYMENT_MODE=live；当前为 ${PAYMENT_MODE}"
    else
        warn "IMBOY_PAYMENT_MODE=${PAYMENT_MODE}（沙箱模式，回调不验签）— 上线前须改为 live"
    fi
fi
fi

# ── 2d. TSID V10 generator 配置 ───────────────────────────────────────────────
echo "▶ 2d. 检查 TSID 配置 / TSID config"

TSID_DC_BITS="${IMBOY_TSID_DC_BITS:-3}"
TSID_DC_ID="${IMBOY_TSID_DC_ID:-1}"
TSID_NODE_ID="${IMBOY_TSID_NODE_ID:-1}"

check_tsid_range IMBOY_TSID_DC_BITS "$TSID_DC_BITS" 1 10
check_tsid_range IMBOY_TSID_DC_ID "$TSID_DC_ID" 0 $(( (1 << TSID_DC_BITS) - 1 ))
check_tsid_range IMBOY_TSID_NODE_ID "$TSID_NODE_ID" 0 $(( (1 << (10 - TSID_DC_BITS)) - 1 ))
check_tsid_positive_int IMBOY_TSID_CAPACITY_WAIT_TIMEOUT_MS "${IMBOY_TSID_CAPACITY_WAIT_TIMEOUT_MS:-}" || true
if [[ -n "${IMBOY_TSID_MAX_CLOCK_DRIFT_MS:-}" ]]; then
    check_tsid_positive_int IMBOY_TSID_MAX_CLOCK_DRIFT_MS "$IMBOY_TSID_MAX_CLOCK_DRIFT_MS"
fi

# V10 无持久化状态目录、无跨实例互斥锁：(DC_ID, NODE_ID) 全集群唯一是
# 唯一性硬前提，部署层负责（重复 = 同 CombinedNode 双写 = ID 碰撞）。
info "跨机部署请人工确认各节点 IMBOY_TSID_NODE_ID 互不相同（同 DC 内重复 = ID 碰撞）"

# ── 3. 系统资源 ───────────────────────────────────────────────────────────────
echo ""
echo "▶ 3. 检查系统资源 / Checking system resources"

# 核心栈至少 4GB；启用 Uptrace（ClickHouse + Redis）至少 8GB，建议 16GB。
TOTAL_MEM_KB=0
if [[ -f /proc/meminfo ]]; then
    TOTAL_MEM_KB=$(grep MemTotal /proc/meminfo | awk '{print $2}')
elif command -v sysctl &>/dev/null; then
    TOTAL_MEM_KB=$(sysctl -n hw.memsize 2>/dev/null | awk '{print int($1/1024)}' || echo 0)
fi
TOTAL_MEM_GB=$(( TOTAL_MEM_KB / 1024 / 1024 ))
MIN_MEM_GB=4; RECOMMENDED_MEM_GB=8
if [[ "$UPTRACE_ENABLED_VALUE" == "true" || "$UPTRACE_ENABLED_VALUE" == "1" ]]; then
    MIN_MEM_GB=8; RECOMMENDED_MEM_GB=16
fi
if (( TOTAL_MEM_GB >= RECOMMENDED_MEM_GB )); then
    ok "内存 ${TOTAL_MEM_GB}GB >= ${RECOMMENDED_MEM_GB}GB"
elif (( TOTAL_MEM_GB >= MIN_MEM_GB )); then
    warn "内存 ${TOTAL_MEM_GB}GB（建议 >= ${RECOMMENDED_MEM_GB}GB）"
else
    err "内存 ${TOTAL_MEM_GB}GB < ${MIN_MEM_GB}GB，无法可靠运行"
fi

# 核心栈至少 10GB；Uptrace 的 ClickHouse 开启后至少 20GB。
if command -v df &>/dev/null; then
    AVAIL_KB=$(df -k . 2>/dev/null | tail -1 | awk '{print $4}')
    AVAIL_GB=$(( AVAIL_KB / 1024 / 1024 ))
    MIN_DISK_GB=10; RECOMMENDED_DISK_GB=20
    if [[ "$UPTRACE_ENABLED_VALUE" == "true" || "$UPTRACE_ENABLED_VALUE" == "1" ]]; then
        MIN_DISK_GB=20; RECOMMENDED_DISK_GB=40
    fi
    if (( AVAIL_GB >= RECOMMENDED_DISK_GB )); then
        ok "可用磁盘空间 ${AVAIL_GB}GB >= ${RECOMMENDED_DISK_GB}GB"
    elif (( AVAIL_GB >= MIN_DISK_GB )); then
        warn "可用磁盘 ${AVAIL_GB}GB（建议 >= ${RECOMMENDED_DISK_GB}GB）"
    else
        err "可用磁盘 ${AVAIL_GB}GB < ${MIN_DISK_GB}GB，存储不足"
    fi
fi

# ── 4. 端口占用 ───────────────────────────────────────────────────────────────
echo ""
echo "▶ 4. 检查端口占用 / Checking port availability"

check_port() {
    local port="$1"
    if command -v ss &>/dev/null; then
        if ss -tlnp 2>/dev/null | grep -q ":${port} "; then
            warn "端口 $port 已被占用"
        else
            ok "端口 $port 可用"
        fi
    elif command -v lsof &>/dev/null; then
        if lsof -iTCP:"$port" -sTCP:LISTEN &>/dev/null 2>&1; then
            warn "端口 $port 已被占用"
        else
            ok "端口 $port 可用"
        fi
    else
        info "无法检查端口 ${port}（ss/lsof 不可用）"
    fi
}

check_port 80
check_port 443
check_port "${BACKEND_PORT:-9800}"
check_port "${PG_PORT:-5432}"
check_port "${GRAFANA_PORT:-3000}"
# LiveKit ICE/TCP 兜底端口（compose 无条件发布；占用会导致容器启动失败）
check_port 7881

# ── 4b. OIDC 多节点一次性状态 ─────────────────────────────────────────────────
# auth_oidc_logic 的 state/otc 存在**节点本地 ETS**（?ONETIME_TAB）。
# 多节点部署时，authorize 在 A 节点写入的 state，callback 若被负载均衡打到
# B 节点就取不到，登录会以「state 无效」失败 —— 表现得像遭到攻击，运维极难定位。
# 因此多节点 + 启用 OIDC 必须显式拦下，而不是让它上线后随机失败。
echo ""
echo "▶ 4b. 检查 OIDC 多节点状态共享 / Checking OIDC multi-node state"

OIDC_ENABLED="${IMBOY_OIDC_ENABLED:-${SSO_OAUTH2_ENABLED:-}}"
if [[ -z "${CLUSTER_NODES:-}" ]]; then
    ok "单节点部署，OIDC 节点本地状态可用"
elif [[ "$OIDC_ENABLED" != "true" && "$OIDC_ENABLED" != "1" ]]; then
    info "多节点部署但未启用 OIDC，跳过"
elif [[ "${IMBOY_LB_STICKY_SESSION:-}" == "true" || "${IMBOY_LB_STICKY_SESSION:-}" == "1" ]]; then
    # 粘性会话下同一浏览器会话固定打到同一后端，节点本地状态是安全的
    ok "多节点 + OIDC，已声明负载均衡启用粘性会话"
else
    err "多节点（CLUSTER_NODES 已设置）+ 启用 OIDC，但 OIDC state/otc 只存节点本地 ETS。请二选一：a) 负载均衡开启粘性会话并设置 IMBOY_LB_STICKY_SESSION=true；b) 改为单节点承载 OIDC 回调（CLUSTER_NODES 留空）"
fi

# ── 5. Docker 检查（可选）────────────────────────────────────────────────────
if [[ "$DOCKER_CHECK" -eq 1 ]]; then
    echo ""
    echo "▶ 5. 检查 Docker 环境 / Checking Docker environment"

    if ! command -v docker &>/dev/null; then
        err "docker 命令不存在，请安装 Docker 24+"
    else
        DOCKER_VER=$(docker version --format '{{.Server.Version}}' 2>/dev/null || echo "unknown")
        ok "Docker 已安装（版本：${DOCKER_VER}）"
    fi

    if ! docker compose version &>/dev/null 2>&1; then
        err "docker compose 插件不可用，请安装 Docker Compose v2"
    else
        ok "docker compose 插件可用"
    fi

    if ! docker info &>/dev/null 2>&1; then
        err "Docker daemon 未运行，请启动 Docker"
    else
        ok "Docker daemon 运行中"
    fi
fi

# ── 5b. journal 租据 policy 前置（PG config 表三行；--pg 开启）──────────────
# 根因（PG30 2026-12-08 实证）：租据仓 msg_journal_lease_repo 的 policy 面要求
# public.config 存在可解密的 product_profile/capabilities/features 行——features
# 为空数组时 msg_journal_auth_lease:policy({webrtc,_,_}) 首 clause（要求 [_]）
# 落到 #{rtc=>false} 回退，租据签发 fail-closed rtc_unavailable；而 /api/v1/app
# 策略视图走 config_ds 预设回退仍显示 rtc=true —— 双读分歧，运维极难定位。
# 注意：本检查只能验「行存在」，解密有效性由 postgre_aes_key（已在第 1 步校验）
# 决定；解密失败在 SQL 侧与缺行同形，故缺行即告警。
if [[ "$PG_CHECK" -eq 1 ]]; then
    echo ""
    echo "▶ 5b. 检查 journal 租据 policy 前置（config 表）/ Checking journal lease policy prerequisites"

    if ! command -v docker &>/dev/null; then
        warn "docker 命令不存在，跳过 PG config 前置检查（--pg 依赖 compose exec）"
    else
        PGSVC=""
        for svc in imboy_pg18 postgres; do
            if docker compose ps --status running --services 2>/dev/null | grep -qx "$svc"; then
                PGSVC="$svc"
                break
            fi
        done
        if [[ -z "$PGSVC" ]]; then
            warn "未发现运行中的 PG 服务（imboy_pg18/postgres），跳过 config 前置检查"
        else
            CONF_KEYS=$(docker compose exec -T "$PGSVC" psql -U "${POSTGRES_USER:-}" -d "${POSTGRES_DB:-}" \
                -Atqc "SELECT string_agg(key, ',') FROM public.config WHERE key IN ('product_profile','capabilities','features')" 2>/dev/null || echo "")
            if [[ -z "$CONF_KEYS" ]]; then
                warn "无法查询 public.config（连库失败或表为空），跳过；可部署后人工核对三行是否存在"
            else
                if [[ "$CONF_KEYS" == *features* ]]; then
                    ok "config 三行前置满足（含 features：$CONF_KEYS）"
                else
                    warn "config 缺 features 行（现仅：$CONF_KEYS）——RTC webrtc 租据签发将 fail-closed rtc_unavailable，且策略视图仍显示 rtc=true（预设回退假绿）。修复：backend 节点执行 config_ds:set(<<\"features\">>, #{<<\"rtc\">> => true}, <<\"sys\">>, <<\"lease policy face\">>)，或等效 admin/seed 路径；product_profile/capabilities 缺行同理可按需补"
                fi
            fi
        fi
    fi
fi

# ── 汇总 ────────────────────────────────────────────────────────────────────
echo ""
echo "=========================================="
if (( ERRORS > 0 )); then
    echo -e " ${RED}结果: $ERRORS 个 ERROR，$WARNINGS 个 WARN${NC}"
    echo " 请修复所有 ERROR 后再部署"
    echo "=========================================="
    exit 1
elif (( WARNINGS > 0 )); then
    echo -e " ${YELLOW}结果: 0 个 ERROR，$WARNINGS 个 WARN${NC}"
    echo " 可以继续部署，但建议解决以上警告"
    echo "=========================================="
    exit 0
else
    echo -e " ${GREEN}结果: 全部通过 ✓${NC}"
    echo "=========================================="
    exit 0
fi
