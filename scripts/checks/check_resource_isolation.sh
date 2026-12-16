#!/usr/bin/env bash
# check_resource_isolation.sh — 强制资源隔离检查（engineering-guardrails §7）。
#
# 背景（2026-12-16 共享 PG 数据卷事故）：并行会话共机开发时，compose 把
# 容器挂到他会话正在使用的裸名数据卷上、或测试/工具直连共享 dev PG，都会
# 写到别人车道的数据面。本脚本把两类误用机械化拦截：
#   1) compose 项目引用「已存在且不属于本项目」的命名卷（裸名卷复用事故）；
#   2) 连接共享 dev PG（imboy_pg18@127.0.0.1:4323 / oa-sandbox-pg18@15432）。
#
# 用法：
#   check_resource_isolation.sh compose-check -p <proj> -f <compose.yml> [-f ...]
#       启动前判定：外来命名卷 / bind 源重叠 / 保留端口或他项目已发布端口 /
#       容器名冲突。任一命中即 exit 2。
#   check_resource_isolation.sh verify -p <proj>
#       对已启动项目逐容器做同口径判定并输出 PASS/FAIL（事后存证）。
#   check_resource_isolation.sh pg-check --port <P>
#       P ∈ {4323,15432} 且未显式放行 ⇒ exit 2。
#   check_resource_isolation.sh up -p <proj> [-f <file>...] [-- <compose up args...>]
#       包装器：compose-check 通过才执行 docker compose up（透传其余参数）。
#   check_resource_isolation.sh --self-test
#       自建/自清 pg30v5-a6-selftest- 前缀的临时卷与项目，覆盖正负用例。
#
# 退出码：0 = PASS；2 = 违规拒绝；1 = 用法/运行错误。
# 依赖：docker、docker compose、python3（仅解析 compose 渲染 JSON）。
# 平台：macOS Bash 3.2 兼容（无关联数组/mapfile）；路径按脚本位置解析。
#
# 放行口径（pg-check 与测试侧一致，唯一显式途径）：
#   IMBOY_ALLOW_SHARED_PG=1（人审场景；AI 车道禁止设置）。
#   GITHUB_ACTIONS=true 的 runner 豁免（CI 的 4323 是 job 自建一次性容器）。

set -u

SCRIPT_DIR=$(cd -- "$(dirname -- "$0")" >/dev/null 2>&1 && pwd -P)
readonly SCRIPT_DIR

readonly RESERVED_PORTS="4323 15432 9800 9801 9706 3900 3901 63603 15447"
readonly SHARED_PG_PORTS="4323 15432"
readonly SELFTEST_PREFIX="pg30v5-a6-selftest"
readonly SELFTEST_IMAGE="imboy/pg18:3.7.0-1"

die_usage() {
    echo "USAGE: $0 {compose-check|verify|pg-check|up|--self-test} [args]" >&2
    exit 1
}

need_docker() {
    command -v docker >/dev/null 2>&1 || { echo "ERROR: docker CLI not found" >&2; exit 1; }
    docker compose version >/dev/null 2>&1 || { echo "ERROR: docker compose unavailable" >&2; exit 1; }
}

allow_shared_pg() {
    [ "${IMBOY_ALLOW_SHARED_PG:-}" = "1" ] || [ "${GITHUB_ACTIONS:-}" = "true" ]
}

in_list() {
    # in_list <item> <space-separated list>
    _item=$1
    shift
    for _x in "$@"; do
        [ "$_x" = "$_item" ] && return 0
    done
    return 1
}

# ---------------------------------------------------------------------------
# compose 渲染：把 services/volumes 事实输出为行协议，交给 bash 判定。
#   VOLUME<TAB><name>
#   BIND<TAB><source>
#   PORT<TAB><hostPort>
#   CNAME<TAB><containerName>
# ---------------------------------------------------------------------------
render_facts() {
    # render_facts <proj> <file...>
    _proj=$1
    shift
    _tmp=$(mktemp "${TMPDIR:-/tmp}/cri-render.XXXXXX") || return 1
    docker compose -p "$_proj" "$@" config --format json >"$_tmp" 2>/dev/null
    _rc=$?
    if [ "$_rc" -ne 0 ]; then
        rm -f "$_tmp"
        echo "ERROR: docker compose config failed (project=$_proj)" >&2
        return 1
    fi
    CRI_PROJ="$_proj" CRI_JSON="$_tmp" python3 - <<'PY'
import json
import os

proj = os.environ["CRI_PROJ"]
with open(os.environ["CRI_JSON"]) as fh:
    cfg = json.load(fh)

for name, spec in (cfg.get("volumes") or {}).items():
    vol_name = spec.get("name") or name
    print("VOLUME\t%s\t%s" % (vol_name, "1" if spec.get("external") else "0"))

for svc in (cfg.get("services") or {}).values():
    for vol in svc.get("volumes") or []:
        if isinstance(vol, dict) and vol.get("type") == "bind":
            print("BIND\t%s" % vol.get("source", ""))
    for port in svc.get("ports") or []:
        if isinstance(port, dict):
            published = port.get("published")
            if isinstance(published, list):  # compose v2.9+ range form
                published = published[0] if published else None
            if published:
                print("PORT\t%s" % str(published).split("-")[0])
        elif isinstance(port, str):
            host = port.split(":")[0]
            if host and host.replace(".", "").isdigit():
                print("PORT\t%s" % host)
    cname = svc.get("container_name")
    if cname:
        print("CNAME\t%s" % cname)
PY
    _rc=$?
    rm -f "$_tmp"
    return "$_rc"
}

# 运行中容器（含已停止，-a）的事实行：NAME|PROJECT|PUBLISHED_PORTS
# 用 '|' 分隔（不是 IFS 空白类字符，空 project 标签不会塌缩字段）；
# 端口字段形如 " 4323 9800 "（首尾都有空格，便于 awk 精确匹配）。
running_containers_facts() {
    docker ps -a --format '{{.Names}}|{{.Label "com.docker.compose.project"}}|{{.Ports}}' |
        while IFS='|' read -r _name _proj _ports; do
            _pub=" "
            for _p in $(echo "$_ports" | grep -oE ':[0-9]+->' 2>/dev/null); do
                _p=${_p#:}
                _p=${_p%->}
                _pub="$_pub$_p "
            done
            printf '%s|%s|%s\n' "$_name" "${_proj:-}" "$_pub"
        done
}

# ---------------------------------------------------------------------------
# 共享判定核心：输入为 render_facts 行 + 目标项目名，逐条输出违规或 PASS。
# ---------------------------------------------------------------------------
run_isolation_rules() {
    # run_isolation_rules <proj> <fact-file> <mode: check|verify>
    _proj=$1
    _facts=$2
    _mode=$3
    _violations=0

    # 运行容器事实（name/project/published ports）+ bind 源清单
    _cfact=$(mktemp "${TMPDIR:-/tmp}/cri-containers.XXXXXX")
    running_containers_facts >"$_cfact"

    _bindfact=$(mktemp "${TMPDIR:-/tmp}/cri-binds.XXXXXX")
    for _id in $(docker ps -q); do
        docker inspect "$_id" --format '{{range .Mounts}}{{if eq .Type "bind"}}{{.Source}}{{"\n"}}{{end}}{{end}}'
    done 2>/dev/null | sort -u >"$_bindfact"

    # 规则 1：外来命名卷（存在但无 compose 项目标签或标签 != 本项目）
    while IFS="$(printf '\t')" read -r _vol _ext; do
        [ -z "$_vol" ] && continue
        if ! _label=$(docker volume inspect "$_vol" --format '{{index .Labels "com.docker.compose.project"}}' 2>/dev/null); then
            continue # 卷尚不存在：将由本项目创建并打上项目标签
        fi
        if [ "$_label" != "$_proj" ]; then
            echo "FAIL: foreign volume '$_vol' exists without this project's compose label (project label: '${_label:-none}')" >&2
            _violations=$((_violations + 1))
        fi
    done < <(grep '^VOLUME' "$_facts" | cut -f2,3)

    # 规则 2：bind 挂载源与任何运行中容器重叠
    while IFS="$(printf '\t')" read -r _src; do
        [ -z "$_src" ] && continue
        if grep -Fxq "$_src" "$_bindfact"; then
            echo "FAIL: bind mount source '$_src' overlaps an existing container's mount" >&2
            _violations=$((_violations + 1))
        fi
    done < <(grep '^BIND' "$_facts" | cut -f2)

    # 规则 3：发布端口 ∈ 保留集，或已被非本项目容器发布
    while IFS="$(printf '\t')" read -r _port; do
        [ -z "$_port" ] && continue
        # shellcheck disable=SC2086
        if in_list "$_port" $RESERVED_PORTS; then
            echo "FAIL: published host port $_port is in the reserved set ($RESERVED_PORTS)" >&2
            _violations=$((_violations + 1))
            continue
        fi
        _owner=$(awk -F'|' -v p="$_port" '$3 ~ (" " p " ") {print $1; exit}' "$_cfact" 2>/dev/null)
        _ownerproj=$(awk -F'|' -v p="$_port" '$3 ~ (" " p " ") {print $2; exit}' "$_cfact" 2>/dev/null)
        if [ -n "$_owner" ] && { [ "$_mode" = "check" ] || [ "$_ownerproj" != "$_proj" ]; }; then
            echo "FAIL: host port $_port already published by container '$_owner' (project: ${_ownerproj:-none})" >&2
            _violations=$((_violations + 1))
        fi
    done < <(grep '^PORT' "$_facts" | cut -f2)

    # 规则 4：container_name 与非本项目容器冲突
    while IFS="$(printf '\t')" read -r _cname; do
        [ -z "$_cname" ] && continue
        _exist=$(awk -F'|' -v n="$_cname" '$1 == n {print $2; exit}' "$_cfact" 2>/dev/null)
        if [ -n "$_exist" ] && [ "$_exist" != "$_proj" ]; then
            echo "FAIL: container name '$_cname' already used by project '${_exist:-none}'" >&2
            _violations=$((_violations + 1))
        fi
    done < <(grep '^CNAME' "$_facts" | cut -f2)

    rm -f "$_cfact" "$_bindfact"
    return "$_violations"
}

cmd_compose_check() {
    need_docker
    _proj=""
    _files=()
    while [ $# -gt 0 ]; do
        case "$1" in
            -p)
                [ $# -ge 2 ] || die_usage
                _proj=$2
                shift 2
                ;;
            -f)
                [ $# -ge 2 ] || die_usage
                _files+=("$2")
                shift 2
                ;;
            *)
                echo "ERROR: compose-check only accepts -p/-f, got: $1" >&2
                exit 1
                ;;
        esac
    done
    [ -n "$_proj" ] || { echo "ERROR: compose-check requires an explicit -p <project>" >&2; exit 1; }
    [ "${#_files[@]}" -gt 0 ] || { echo "ERROR: compose-check requires at least one -f <compose file>" >&2; exit 1; }

    _factfile=$(mktemp "${TMPDIR:-/tmp}/cri-facts.XXXXXX")
    render_facts "$_proj" -f "${_files[@]}" >"$_factfile" || {
        rm -f "$_factfile"
        exit 1
    }
    run_isolation_rules "$_proj" "$_factfile" check
    _rc=$?
    rm -f "$_factfile"
    if [ "$_rc" -eq 0 ]; then
        echo "PASS: compose project '$_proj' passes resource isolation check"
        exit 0
    fi
    echo "FAIL: compose project '$_proj' has $_rc isolation violation(s)" >&2
    exit 2
}

cmd_verify() {
    need_docker
    [ "${1:-}" = "-p" ] && [ -n "${2:-}" ] || die_usage
    _proj=$2
    _ids=$(docker ps -a --filter "label=com.docker.compose.project=$_proj" -q)
    if [ -z "$_ids" ]; then
        echo "FAIL: no containers found for compose project '$_proj'" >&2
        exit 1
    fi
    _violations=0
    for _id in $_ids; do
        _name=$(docker inspect "$_id" --format '{{.Name}}' | sed 's#^/##')
        # 命名卷：跳过匿名哈希卷；命名卷的项目标签必须是本项目
        for _vol in $(docker inspect "$_id" --format '{{range .Mounts}}{{if eq .Type "volume"}}{{.Name}}{{"\n"}}{{end}}{{end}}'); do
            case "$_vol" in
                *[!0-9a-f]*)
                    _label=$(docker volume inspect "$_vol" --format '{{index .Labels "com.docker.compose.project"}}' 2>/dev/null)
                    if [ "$_label" != "$_proj" ]; then
                        echo "FAIL: $_name mounts foreign volume '$_vol' (project label: '${_label:-none}')" >&2
                        _violations=$((_violations + 1))
                    fi
                    ;;
                *)
                    ;; # 64-hex 匿名卷由本项目创建，跳过
            esac
        done
        # 发布端口：保留集判定（verify 阶段他项目端口占用属双方共同可见，
        # 由各自项目的 verify/compose-check 分别兜底）
        for _port in $(docker inspect "$_id" --format '{{range $k, $v := .NetworkSettings.Ports}}{{range $v}}{{.HostPort}}
{{end}}{{end}}' 2>/dev/null | sort -u); do
            # shellcheck disable=SC2086
            if in_list "$_port" $RESERVED_PORTS; then
                echo "FAIL: $_name publishes reserved host port $_port" >&2
                _violations=$((_violations + 1))
            fi
        done
        echo "verify: container '$_name' checked"
    done
    if [ "$_violations" -eq 0 ]; then
        echo "PASS: project '$_proj' verify ok"
        exit 0
    fi
    echo "FAIL: project '$_proj' verify found $_violations violation(s)" >&2
    exit 2
}

cmd_pg_check() {
    [ "${1:-}" = "--port" ] && [ -n "${2:-}" ] || die_usage
    _port=$2
    case "$_port" in
        '' | *[!0-9]*)
            echo "ERROR: --port expects a numeric port, got: $_port" >&2
            exit 1
            ;;
    esac
    # shellcheck disable=SC2086
    if in_list "$_port" $SHARED_PG_PORTS; then
        if allow_shared_pg; then
            echo "PASS: port $_port is a shared-PG port but explicitly allowed (IMBOY_ALLOW_SHARED_PG=1 / CI runner)"
            exit 0
        fi
        echo "FAIL: port $_port is the shared dev PG (imboy_pg18@4323 / oa-sandbox@15432); refused (guardrails §7)." >&2
        echo "Point tests at an isolated PG, or set IMBOY_ALLOW_SHARED_PG=1 after human review (AI lanes must not set it)." >&2
        exit 2
    fi
    echo "PASS: port $_port is not a shared-PG port"
    exit 0
}

cmd_up() {
    need_docker
    _proj=""
    _files=()
    while [ $# -gt 0 ]; do
        case "$1" in
            -p)
                [ $# -ge 2 ] || die_usage
                _proj=$2
                shift 2
                ;;
            -f)
                [ $# -ge 2 ] || die_usage
                _files+=("$2")
                shift 2
                ;;
            --)
                shift
                break
                ;;
            *)
                break
                ;;
        esac
    done
    [ -n "$_proj" ] || { echo "ERROR: up requires an explicit -p <project>" >&2; exit 1; }

    _check_args="compose-check -p $_proj"
    _up_args=(-p "$_proj")
    for _f in ${_files[@]+"${_files[@]}"}; do
        _check_args="$_check_args -f $_f"
        _up_args+=(-f "$_f")
    done
    # shellcheck disable=SC2086
    $0 $_check_args || exit 2
    exec docker compose ${_up_args[@]+"${_up_args[@]}"} up "$@"
}

# ---------------------------------------------------------------------------
# --self-test：只创建/清理 pg30v5-a6-selftest- 前缀资源；负例不触碰
# imboy_pg18_data 或任何他人资源（端口用本脚本自建容器发布的 25799）。
# ---------------------------------------------------------------------------
selftest_cleanup() {
    for _p in own foreign pub pub2 resv; do
        docker compose -p "$SELFTEST_PREFIX-$_p" down -v --remove-orphans >/dev/null 2>&1 || true
    done
    for _v in "$SELFTEST_PREFIX-owned" "$SELFTEST_PREFIX-bare"; do
        docker volume rm "$_v" >/dev/null 2>&1 || true
    done
    for _c in $(docker ps -a --format '{{.Names}}' | grep "^$SELFTEST_PREFIX" 2>/dev/null); do
        docker rm -f "$_c" >/dev/null 2>&1 || true
    done
}

cmd_self_test() {
    need_docker
    docker image inspect "$SELFTEST_IMAGE" >/dev/null 2>&1 || {
        echo "ERROR: self-test image $SELFTEST_IMAGE not present locally (refusing to pull)" >&2
        exit 1
    }
    _dir=$(mktemp -d "${TMPDIR:-/tmp}/pg30v5-a6-selftest.XXXXXX") || exit 1
    selftest_cleanup
    trap selftest_cleanup EXIT INT TERM

    _pass=0
    _fail=0
    ok() { echo "selftest PASS: $1"; _pass=$((_pass + 1)); }
    bad() { echo "selftest FAIL: $1"; _fail=$((_fail + 1)); }

    # 用例 1：本项目命名空间化卷 ⇒ PASS
    cat >"$_dir/own.yml" <<YAML
services:
  voltest:
    image: $SELFTEST_IMAGE
    entrypoint: ["sleep", "180"]
    volumes:
      - vol:/data
volumes:
  vol:
    name: $SELFTEST_PREFIX-owned
YAML
    if docker compose -p "$SELFTEST_PREFIX-own" -f "$_dir/own.yml" up -d >/dev/null 2>&1 &&
        "$0" compose-check -p "$SELFTEST_PREFIX-own" -f "$_dir/own.yml" >/dev/null 2>&1; then
        ok "namespaced project-owned volume => compose-check PASS"
    else
        bad "namespaced project-owned volume should PASS"
    fi

    # 用例 2：外来裸名卷（无 compose 标签的已存在卷）⇒ FAIL
    docker volume create "$SELFTEST_PREFIX-bare" >/dev/null 2>&1
    cat >"$_dir/foreign.yml" <<YAML
services:
  voltest:
    image: $SELFTEST_IMAGE
    entrypoint: ["sleep", "180"]
    volumes:
      - vol:/data
volumes:
  vol:
    name: $SELFTEST_PREFIX-bare
YAML
    if "$0" compose-check -p "$SELFTEST_PREFIX-foreign" -f "$_dir/foreign.yml" >/dev/null 2>&1; then
        bad "foreign bare volume should FAIL"
    else
        _rc=$?
        if [ "$_rc" -eq 2 ]; then
            ok "foreign bare volume => compose-check FAIL(exit 2)"
        else
            bad "foreign bare volume failed with unexpected rc=$_rc"
        fi
    fi

    # 用例 3：pg-check 4323 未放行 ⇒ FAIL
    _save_allow=${IMBOY_ALLOW_SHARED_PG:-}
    _save_gha=${GITHUB_ACTIONS:-}
    unset IMBOY_ALLOW_SHARED_PG GITHUB_ACTIONS
    if "$0" pg-check --port 4323 >/dev/null 2>&1; then
        bad "pg-check 4323 without opt-in should FAIL"
    else
        ok "pg-check 4323 without opt-in => FAIL"
    fi

    # 用例 4：pg-check 4323 + IMBOY_ALLOW_SHARED_PG=1 ⇒ PASS
    if IMBOY_ALLOW_SHARED_PG=1 "$0" pg-check --port 4323 >/dev/null 2>&1; then
        ok "pg-check 4323 with IMBOY_ALLOW_SHARED_PG=1 => PASS"
    else
        bad "pg-check 4323 with opt-in should PASS"
    fi

    # 用例 5：端口已被他人（本项目自建的另一容器）发布 ⇒ FAIL
    cat >"$_dir/pub.yml" <<YAML
services:
  pg:
    image: $SELFTEST_IMAGE
    entrypoint: ["sleep", "180"]
    ports:
      - "127.0.0.1:25799:5432"
YAML
    docker compose -p "$SELFTEST_PREFIX-pub" -f "$_dir/pub.yml" up -d >/dev/null 2>&1
    if "$0" compose-check -p "$SELFTEST_PREFIX-pub2" -f "$_dir/pub.yml" >/dev/null 2>&1; then
        bad "port already published by another project's container should FAIL"
    else
        ok "host port already published by another container => FAIL"
    fi

    # 用例 6：保留端口（9800 后端）⇒ FAIL
    cat >"$_dir/resv.yml" <<YAML
services:
  web:
    image: $SELFTEST_IMAGE
    entrypoint: ["sleep", "180"]
    ports:
      - "9800:9800"
YAML
    if "$0" compose-check -p "$SELFTEST_PREFIX-resv" -f "$_dir/resv.yml" >/dev/null 2>&1; then
        bad "reserved port 9800 should FAIL"
    else
        ok "reserved host port 9800 => FAIL"
    fi

    # 恢复调用方环境
    if [ -n "${_save_allow:-}" ]; then export IMBOY_ALLOW_SHARED_PG="$_save_allow"; fi
    if [ -n "${_save_gha:-}" ]; then export GITHUB_ACTIONS="$_save_gha"; fi

    selftest_cleanup
    trap - EXIT INT TERM
    rm -rf "$_dir"
    echo "self-test summary: PASS=$_pass FAIL=$_fail"
    [ "$_fail" -eq 0 ] || exit 1
    exit 0
}

main() {
    [ $# -ge 1 ] || die_usage
    case "$1" in
        compose-check) shift; cmd_compose_check "$@" ;;
        verify) shift; cmd_verify "$@" ;;
        pg-check) shift; cmd_pg_check "$@" ;;
        up) shift; cmd_up "$@" ;;
        --self-test) cmd_self_test ;;
        -h | --help) sed -n '2,30p' "$SCRIPT_DIR/$(basename "$0")" ;;
        *) die_usage ;;
    esac
}

main "$@"
