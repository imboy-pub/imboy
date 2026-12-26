#!/usr/bin/env bash
# eunit_owned_pg.sh — 一次性、可重复使用、任务自有的 EUnit 隔离验收环境。
#
# 背景：共享 dev PG（imboy_pg18@4323 / oa-sandbox@15432）与共享 dev Garage
# （moya-garage-dev@3900）是其他会话的数据面，测试不得直连（engineering-
# guardrails §7）。本脚本按 CI nightly full-eunit 的同一配方，在本机起一套
# 只属于本次调用的栈：
#
#   * PostgreSQL 18 扩展镜像（imboy/pg18，按 digest 固定）——随机回环高端口、
#     随机口令、专属命名卷、独立 compose 项目；
#   * Garage（按 digest 固定）——随机回环高端口、专属数据目录、合成密钥；
#   * 在 imboy_v1 铺扩展并 strict 迁移到 head；
#   * 由 config/sys.config.example 派生本轮专属 sys.config（只改端口/口令/
#     Garage 合成密钥，并显式写入 test_db_*），供 `make eunit-local` 直连；
#   * 企业直传夹具（eb_direct_test_support）的独立 proof worker：受限登录角色
#     imboy_eb_proof_worker（随机口令，只落 secret.env）、运行根内的队列目录与后台
#     worker，导出 EB_TEST_PROOF_QUEUE/NAMESPACE——proof 登录口令不进被测命令的环境；
#   * 桶 synthetic-enterprise-assets（enterprise_*_garage_*checks 按名直用，与 nightly 同名）。
#
# 每一轮都是新实例：不复用旧容器、旧 system_identifier 或旧验收账本。
#
# 用法：
#   eunit_owned_pg.sh up                       起栈、迁移、派生配置，写 identity.json（运行根总是新建）
#   eunit_owned_pg.sh run  [--root DIR] [--] CMD 载入本轮环境后执行 CMD（缺省全量 eunit-local）
#   eunit_owned_pg.sh status [--root DIR]        打印脱敏身份
#   eunit_owned_pg.sh down [--root DIR]          按项目标签拆除（须与 identity.json 的容器 ID 同属一个项目），
#                                               删除运行根内含口令的文件，留 cleanup.json
#
# run 缺省导出 IMBOY_EUNIT_AUDIO_WINDOW=short（Client Audio 夹具走 20s 有界会话，
# 不再自然等待 3600s）；调用方显式设置 short|original 则保留，其他取值拒绝。
# run 缺省全量（无 CMD）还会在本栈构建或复用候选模板并导出
# IMBOY_EUNIT_MARKER_TEMPLATE；调用方已显式给出绑定时沿用，构建失败只记录并回退
# fresh 供给。
# TALK_OWNED_* 缺省不导出；调用方给出 5 个非机密值（MAINT_DB/PG_MARKER/PG_SYSTEM_ID/
# RUN_ROOT/SCRATCH_ROOT）即选用该合同，PG 四项由本栈补齐，半套或不匹配即拒绝。
#
# 缺省运行目录：$TMPDIR/imboy-eunit-owned-<owner>（0700）。口令只落运行根内的四个
# 0600 文件：secret.env、compose.json、sys.config、garage/garage.toml（Garage 自身另在
# garage/lib 下写节点私钥与密钥表）；不进命令行、日志或 identity.json。down 与起栈
# 失败时四个文件与 garage/lib 一并删除。
#
# 退出码：0 成功；1 运行错误；2 用法/所有权/隔离校验失败。
set -euo pipefail
umask 077

SCRIPT_DIR=$(cd -- "$(dirname -- "$0")" >/dev/null 2>&1 && pwd -P)
REPO=$(cd -- "$SCRIPT_DIR/../.." && pwd -P)
readonly SCRIPT_DIR REPO

readonly PG_IMAGE_TAG="${IMBOY_EUNIT_PG_IMAGE:-imboy/pg18:3.7.0-2}"
readonly GARAGE_IMAGE_TAG="${IMBOY_EUNIT_GARAGE_IMAGE:-dxflrs/garage:v2.4.1}"
readonly PG_USER="imboy_user"
readonly PG_DB="imboy_v1"
readonly BUCKET_PRIVATE="imboy"
readonly BUCKET_PUBLIC="imboy-public"
readonly GARAGE_KEY_NAME="eunit-owned-rw"
# enterprise_*_garage_*checks 按名直用的桶，与 nightly、native-eunit-run.sh 同名；
# 本栈自有的 imboy / imboy-public 不能替代它。
readonly BUCKET_ENTERPRISE="synthetic-enterprise-assets"
readonly MAX_CONNECTIONS="${IMBOY_EUNIT_PG_MAX_CONNECTIONS:-400}"

die() {
    echo "ERROR: $*" >&2
    exit 2
}
fail() {
    echo "ERROR: $*" >&2
    exit 1
}
log() {
    echo "== eunit-owned: $*"
}

usage() {
    sed -n '/^# 用法：/,/^#$/p' "$0" | sed 's/^# \{0,1\}//'
    exit 2
}

# 运行根内落有本轮口令的文件，以及 Garage 自己写下节点私钥与密钥表的状态目录
# （garage/lib/meta：node_key、db.lmdb）。down 与起栈失败时一并删除，磁盘上不留口令副本。
SECRET_FILES=(secret.env compose.json sys.config garage/garage.toml)
GARAGE_STATE=garage/lib

remove_secret_files() {
    local f q
    for f in "${SECRET_FILES[@]}"; do
        rm -f "$ROOT/$f"
    done
    # 被测命令被 SIGKILL 时 EXIT trap 不运行，proof worker 的队列目录（亦即它的
    # IMBOY_WORKER_TMPDIR，可能留有含 Garage 密钥的 worker.task）会留在运行根里，一并清除。
    # worker 进程本体也要停：先给它 stop 与 TERM（目录里记有 worker.pid），否则它会
    # 带着一次性凭据在已删路径上空转；目录一旦消失，worker 循环按目录退场。
    for q in "$ROOT"/eb-proof.????????; do
        if [ -d "$q" ]; then
            touch "$q/stop" 2>/dev/null || true
            kill -TERM "$(cat "$q/worker.pid" 2>/dev/null)" 2>/dev/null || true
            rm -rf "${q:?}"
        fi
    done
    # 栈已拆除后这份状态无人再读；rm -rf 对符号链接只删链接本身，不跟随。
    rm -rf "${ROOT:?}/${GARAGE_STATE:?}"
}

# ---------------------------------------------------------------- 解析参数
ROOT=""
ROOT_GIVEN=""
CMD=""
ARGS=()
while [ $# -gt 0 ]; do
    case "$1" in
        up | run | status | down)
            [ -z "$CMD" ] || usage
            CMD=$1
            shift
            ;;
        --root)
            [ $# -ge 2 ] || usage
            ROOT=$2
            ROOT_GIVEN=1
            shift 2
            ;;
        --root=*)
            ROOT=${1#--root=}
            ROOT_GIVEN=1
            shift
            ;;
        --)
            shift
            ARGS=("$@")
            break
            ;;
        -h | --help) usage ;;
        -*) usage ;;
        *)
            [ "$CMD" = run ] || usage
            ARGS=("$@")
            break
            ;;
    esac
done
[ -n "$CMD" ] || usage
# 显式给出的空 --root 不得静默退回 IMBOY_EUNIT_OWNED_ROOT：空的 "$UNSET_VAR" 会拆错栈。
if [ -n "$ROOT_GIVEN" ] && [ -z "$ROOT" ]; then
    die "--root needs a non-empty run root directory"
fi

require_docker() {
    command -v docker >/dev/null 2>&1 || fail "docker CLI not found"
    docker compose version >/dev/null 2>&1 || fail "docker compose unavailable"
    docker info >/dev/null 2>&1 || fail "docker daemon unreachable"
}

image_ref() {
    # image_ref <tag> —— 只接受本机已有镜像，返回 repo@sha256 摘要引用。
    docker image inspect "$1" --format '{{if .RepoDigests}}{{index .RepoDigests 0}}{{else}}{{.Id}}{{end}}' 2>/dev/null ||
        fail "image '$1' is not present locally; pull it explicitly first (this script never pulls)"
}

free_port() {
    # 让内核分配一个当前空闲的回环端口；避开保留集与 4323/15432。
    python3 - <<'PY'
import socket
reserved = {4323, 15432, 9800, 9801, 9706, 3900, 3901, 63603, 15447, 5432}
while True:
    s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    s.bind(("127.0.0.1", 0))
    port = s.getsockname()[1]
    s.close()
    if port not in reserved:
        print(port)
        break
PY
}

rand_hex() {
    openssl rand -hex "$1"
}

new_root() {
    local owner base
    owner=$(rand_hex 16)
    base="${IMBOY_EUNIT_OWNED_BASE:-${TMPDIR:-/tmp}}"
    mkdir -p "$base" 2>/dev/null || true
    ROOT="$base/imboy-eunit-owned-${owner:0:12}"
    mkdir -m 700 "$ROOT" || fail "cannot create run root $ROOT"
    printf '%s\n' "$owner" >"$ROOT/owner"
}

load_root() {
    [ -n "$ROOT" ] || ROOT="${IMBOY_EUNIT_OWNED_ROOT:-}"
    [ -n "$ROOT" ] || die "run root required: pass --root DIR (see 'up' output) or set IMBOY_EUNIT_OWNED_ROOT"
    ROOT=$(cd -- "$ROOT" 2>/dev/null && pwd -P) || die "run root not found: $ROOT"
    [ -f "$ROOT/owner" ] || die "not an owned run root (no owner file): $ROOT"
    OWNER=$(cat "$ROOT/owner")
    PROJ="imboy-eunit-owned-${OWNER:0:12}"
    [ "$PROJ" = "$(cat "$ROOT/project" 2>/dev/null || echo "$PROJ")" ] || die "project mismatch in $ROOT"
    readonly OWNER PROJ
}

compose() {
    docker compose -p "$PROJ" -f "$ROOT/compose.json" "$@"
}

container_id() {
    # container_id <service> —— 仅返回本项目、本服务、运行中的容器 ID。
    local ids
    ids=$(docker ps -q --filter "label=com.docker.compose.project=$PROJ" --filter "label=com.docker.compose.service=$1")
    [ "$(printf '%s\n' "$ids" | grep -c .)" -eq 1 ] || fail "expected exactly one running container for service $1"
    printf '%s' "$ids"
}

psql_in() {
    docker exec -i "$(container_id pg)" psql -X -v ON_ERROR_STOP=1 -U "$PG_USER" "$@"
}

pg_system_identifier() {
    psql_in -d postgres -Atc 'select system_identifier from pg_control_system()'
}

host_psql() {
    # 宿主回环 SQL 证明用；libpq 可能不在 PATH（Homebrew 的 libpq 不默认链接）。
    if command -v psql >/dev/null 2>&1; then
        command -v psql
    elif [ -x /opt/homebrew/opt/libpq/bin/psql ]; then
        echo /opt/homebrew/opt/libpq/bin/psql
    else
        return 1
    fi
}

wait_pg() {
    local cid=$1 i
    for i in $(seq 1 90); do
        if docker exec "$cid" pg_isready -h 127.0.0.1 -U "$PG_USER" -d "$PG_DB" >/dev/null 2>&1; then
            log "postgres ready after ${i}s"
            return 0
        fi
        sleep 1
    done
    docker logs "$cid" >&2 || true
    fail "postgres not ready within 90s"
}

wait_garage() {
    local cid=$1 i
    for i in $(seq 1 100); do
        if docker exec "$cid" /garage status >/dev/null 2>&1; then
            log "garage ready after ${i} attempts"
            return 0
        fi
        sleep 0.2
    done
    docker logs "$cid" >&2 || true
    fail "garage not ready"
}

# 单节点也必须显式分配角色并应用布局，否则一切写操作都返回 Layout not ready。
bootstrap_garage_layout() {
    local cid=$1 node_id
    # 表头行以 "ID " 开头，需跳过；其后的第一行首列即节点 ID。
    node_id=$(docker exec "$cid" /garage status 2>/dev/null |
        awk '/^==== HEALTHY NODES/{f=1; next} f && /^ID /{next} f && NF {print $1; exit}')
    [ -n "$node_id" ] || fail "cannot read garage node id"
    docker exec "$cid" /garage layout assign -z g1 -c 2G "$node_id" >/dev/null 2>&1 ||
        fail "garage layout assign failed"
    docker exec "$cid" /garage layout apply --version 1 >/dev/null 2>&1 ||
        fail "garage layout apply failed"
}

# enterprise_*_garage_*checks 按名直用 synthetic-enterprise-assets，缺桶即 404。
# 与上面两个桶一样，分区表未就绪时建桶会失败，故对写操作重试，耗尽即失败。
ensure_enterprise_bucket() {
    local cid=$1
    local i
    for i in $(seq 1 60); do
        if docker exec "$cid" /garage bucket create "$BUCKET_ENTERPRISE" >/dev/null 2>&1; then
            docker exec "$cid" /garage bucket allow "$BUCKET_ENTERPRISE" --read --write --key "$GARAGE_KEY_NAME" >/dev/null 2>&1 ||
                fail "garage bucket allow failed: $BUCKET_ENTERPRISE"
            return 0
        fi
        sleep 1
    done
    fail "garage bucket create failed: $BUCKET_ENTERPRISE"
}

# 企业直传夹具的 proof worker 只以 imboy_eb_proof_worker 登录（priv/workers/
# enterprise_direct_proof.escript 的 verify_identity/1 逐项校验角色名、LOGIN、NOINHERIT
# 与唯一成员资格），其成员角色 eb_direct_proof_worker 由迁移 265 建出。与 nightly 同配方：
# 口令随机生成，只经 stdin 进 psql 并追加到运行根的 secret.env，不进命令行、日志或
# identity.json。检出尚无该成员角色时不建登录角色，夹具照旧 fail-closed。
provision_eb_proof_login() {
    local role
    role=$(psql_in -d "$PG_DB" -Atc "SELECT rolname FROM pg_roles WHERE rolname='eb_direct_proof_worker'") ||
        fail "cannot look up role eb_direct_proof_worker"
    if [ -z "$role" ]; then
        log "eb_direct_proof_worker role absent; EB proof worker login not provisioned"
        return 0
    fi
    EB_PROOF_PASSWORD=$(rand_hex 32)
    psql_in -d "$PG_DB" -q <<SQL || fail "EB proof worker login provisioning failed"
CREATE ROLE imboy_eb_proof_worker LOGIN NOINHERIT PASSWORD '$EB_PROOF_PASSWORD';
GRANT eb_direct_proof_worker TO imboy_eb_proof_worker;
SQL
    printf 'EUNIT_OWNED_EB_PROOF_PASSWORD=%s\n' "$EB_PROOF_PASSWORD" >>"$ROOT/secret.env"
    log "EB proof worker login provisioned (imboy_eb_proof_worker)"
}

# ---------------------------------------------------------------- 写 compose.json
write_compose() {
    PG_PORT=$(free_port)
    GARAGE_PORT=$(free_port)
    [ "$PG_PORT" != "$GARAGE_PORT" ] || fail "port collision"
    PG_PASSWORD=$(rand_hex 32)
    GARAGE_RPC_SECRET=$(rand_hex 32)
    PG_REF=$(image_ref "$PG_IMAGE_TAG")
    GARAGE_REF=$(image_ref "$GARAGE_IMAGE_TAG")

    mkdir -p "$ROOT/garage/lib"
    cat >"$ROOT/garage/garage.toml" <<EOF
metadata_dir = "/var/lib/garage/meta"
data_dir = "/var/lib/garage/data"
db_engine = "lmdb"
replication_factor = 1
rpc_bind_addr = "0.0.0.0:3901"
rpc_public_addr = "127.0.0.1:3901"
rpc_secret = "$GARAGE_RPC_SECRET"
[s3_api]
s3_region = "garage"
api_bind_addr = "0.0.0.0:3900"
root_domain = ".s3.garage.localhost"
EOF

    ROOT="$ROOT" PROJ="$PROJ" PG_PORT="$PG_PORT" GARAGE_PORT="$GARAGE_PORT" \
        PG_PASSWORD="$PG_PASSWORD" PG_REF="$PG_REF" GARAGE_REF="$GARAGE_REF" \
        MAX_CONN="$MAX_CONNECTIONS" python3 - <<'PY' >"$ROOT/compose.json"
import json, os

e = os.environ
label = {"org.imboy.eunit_owned.owner": e["PROJ"]}
print(json.dumps({
    "name": e["PROJ"],
    "services": {
        "pg": {
            "image": e["PG_REF"],
            "platform": "linux/arm64",
            "pull_policy": "never",
            "restart": "no",
            "privileged": False,
            "mem_limit": "2g",
            "environment": {
                "POSTGRES_USER": "imboy_user",
                "POSTGRES_PASSWORD": e["PG_PASSWORD"],
                "POSTGRES_DB": "imboy_v1",
                "POSTGRES_HOST_AUTH_METHOD": "scram-sha-256",
            },
            # 与 backend-ci.yml e2ee-verify 同预载清单：镜像默认不预载 timescaledb/pg_jieba。
            "command": [
                "-c", "shared_preload_libraries=pgcrypto,pg_jieba,timescaledb,vector,pg_stat_statements",
                "-c", "max_connections=" + e["MAX_CONN"],
                "-c", "log_statement=none",
            ],
            "labels": label,
            "ports": [{"target": 5432, "published": e["PG_PORT"], "host_ip": "127.0.0.1", "protocol": "tcp"}],
            "volumes": [{"type": "volume", "source": "pgdata", "target": "/var/lib/postgresql"}],
        },
        "garage": {
            "image": e["GARAGE_REF"],
            "platform": "linux/arm64",
            "pull_policy": "never",
            "restart": "no",
            "privileged": False,
            "command": ["/garage", "-c", "/etc/garage.toml", "server"],
            "labels": label,
            "ports": [{"target": 3900, "published": e["GARAGE_PORT"], "host_ip": "127.0.0.1", "protocol": "tcp"}],
            "volumes": [
                {"type": "bind", "source": e["ROOT"] + "/garage/garage.toml", "target": "/etc/garage.toml"},
                {"type": "bind", "source": e["ROOT"] + "/garage/lib", "target": "/var/lib/garage"},
            ],
        },
    },
    "volumes": {"pgdata": {"labels": label}},
}, indent=2))
PY
    printf '%s\n' "$PROJ" >"$ROOT/project"

    # compose.json 与 garage.toml 必须含口令才能被 docker compose / Garage 读取：
    # 三个文件同为 0600，并与 secret.env 一起记入 SECRET_FILES。
    chmod 600 "$ROOT/compose.json" "$ROOT/garage/garage.toml"
    cat >"$ROOT/secret.env" <<EOF
EUNIT_OWNED_OWNER=$OWNER
EUNIT_OWNED_PROJECT=$PROJ
EUNIT_OWNED_ROOT='$ROOT'
EUNIT_OWNED_PG_PORT=$PG_PORT
EUNIT_OWNED_PG_PASSWORD=$PG_PASSWORD
EUNIT_OWNED_GARAGE_PORT=$GARAGE_PORT
EOF
    chmod 600 "$ROOT/secret.env"
}

# ---------------------------------------------------------------- up
# 起栈中途失败或被中断时不留半成品栈：按本项目标签拆除并删除含口令的文件，原退出码
# 不变。docker 不可达或拆不掉时，compose.json/garage.toml 仍是 down 所需，予以保留并
# 打印确切的 down 命令交由调用方善后。
on_up_exit() {
    local status=$1 torn_down=0
    trap - EXIT
    [ "$status" -ne 0 ] || return 0
    echo "ERROR: 'up' failed (exit $status)" >&2
    if [ -f "$ROOT/compose.json" ] && docker info >/dev/null 2>&1; then
        if compose down --volumes --remove-orphans >>"$ROOT/compose-down.log" 2>&1; then
            torn_down=1
            echo "ERROR: removed the partial stack of project $PROJ" >&2
        fi
    fi
    if [ "$torn_down" -eq 1 ] || [ ! -f "$ROOT/compose.json" ]; then
        remove_secret_files
    else
        rm -f "$ROOT/secret.env"
        echo "ERROR: the partial stack of project $PROJ may still be running; run: $0 down --root '$ROOT'" >&2
    fi
    return 0
}

cmd_up() {
    require_docker
    if [ -z "$ROOT" ]; then new_root; else die "refusing to reuse an existing run root: $ROOT (each run needs a fresh root)"; fi
    OWNER=$(cat "$ROOT/owner")
    PROJ="imboy-eunit-owned-${OWNER:0:12}"
    trap 'on_up_exit $?' EXIT
    log "run root: $ROOT"
    log "project:   $PROJ"

    write_compose

    log "isolation guard (compose-check) before up"
    bash "$REPO/scripts/checks/check_resource_isolation.sh" up -p "$PROJ" -f "$ROOT/compose.json" -- -d \
        >"$ROOT/compose-up.log" 2>&1 || {
        cat "$ROOT/compose-up.log" >&2
        fail "isolation guard rejected or compose up failed"
    }
    tail -n 5 "$ROOT/compose-up.log"

    local pg_cid garage_cid
    pg_cid=$(container_id pg)
    garage_cid=$(container_id garage)
    wait_pg "$pg_cid"
    wait_garage "$garage_cid"
    bootstrap_garage_layout "$garage_cid"

    # 同实例证明：容器内 SQL 身份 == 宿主回环 SQL 身份。
    local sysid_in sysid_host host_psql_bin host_proof=UNVERIFIED
    sysid_in=$(pg_system_identifier)
    if host_psql_bin=$(host_psql); then
        sysid_host=$(PGPASSWORD="$PG_PASSWORD" "$host_psql_bin" -h 127.0.0.1 -p "$PG_PORT" -U "$PG_USER" -d postgres -Atc \
            'select system_identifier from pg_control_system()') ||
            fail "host loopback SQL reachability failed on 127.0.0.1:$PG_PORT"
        [ "$sysid_host" = "$sysid_in" ] || fail "system_identifier mismatch: container=$sysid_in host=$sysid_host"
        host_proof=VERIFIED
    fi
    log "system_identifier=$sysid_in (host loopback SQL: $host_proof)"

    # 扩展 + strict 迁移到 head（与 CI nightly full-eunit 同配方）。
    local ext
    for ext in timescaledb postgis pg_jieba pgcrypto pg_trgm vector citext \
        btree_gin btree_gist '"uuid-ossp"' hstore unaccent; do
        psql_in -d "$PG_DB" -q -c "CREATE EXTENSION IF NOT EXISTS $ext;" >/dev/null
    done
    log "migrating $PG_DB to head (strict)"
    (
        cd "$REPO"
        PGHOST=127.0.0.1 PGPORT="$PG_PORT" PGUSER="$PG_USER" PGPASSWORD="$PG_PASSWORD" PGDATABASE="$PG_DB" \
            escript ./scripts/ops/migration/drill_migrate.escript up
    ) >"$ROOT/migrate.log" 2>&1 || {
        tail -n 30 "$ROOT/migrate.log" >&2
        fail "migration to head failed"
    }
    tail -n 3 "$ROOT/migrate.log"
    provision_eb_proof_login

    # Garage：两个桶 + 一把仅本轮存在的合成读写密钥，外加企业检查按名直用的桶。
    # 进程就绪 ≠ 分区表就绪（CreateKey 返回 Layout not ready），故对写操作重试；
    # 重试耗尽即失败，不带着半成品栈继续。
    local g_key_out g_key_id g_secret g_ok=UNSET
    for _ in $(seq 1 60); do
        if docker exec "$garage_cid" /garage bucket create "$BUCKET_PRIVATE" >/dev/null 2>&1; then
            g_ok=1
            break
        fi
        sleep 1
    done
    [ "$g_ok" = 1 ] || fail "garage bucket create failed: $BUCKET_PRIVATE"
    g_ok=UNSET
    for _ in $(seq 1 60); do
        if docker exec "$garage_cid" /garage bucket create "$BUCKET_PUBLIC" >/dev/null 2>&1; then
            g_ok=1
            break
        fi
        sleep 1
    done
    [ "$g_ok" = 1 ] || fail "garage bucket create failed: $BUCKET_PUBLIC"
    # 只创建一把密钥；Key ID 与 Secret 必须取自同一次输出。
    g_key_out=""
    for _ in $(seq 1 60); do
        if g_key_out=$(docker exec "$garage_cid" /garage key create "$GARAGE_KEY_NAME" 2>/dev/null); then
            break
        fi
        sleep 1
    done
    g_key_id=$(printf '%s\n' "$g_key_out" | sed -n 's/^Key ID: *//p')
    g_secret=$(printf '%s\n' "$g_key_out" | sed -n 's/^Secret key: *//p')
    [ -n "$g_key_id" ] && [ -n "$g_secret" ] || fail "cannot parse garage key output"
    docker exec "$garage_cid" /garage bucket allow "$BUCKET_PRIVATE" --read --write --key "$GARAGE_KEY_NAME" >/dev/null 2>&1 ||
        fail "garage bucket allow failed: $BUCKET_PRIVATE"
    docker exec "$garage_cid" /garage bucket allow "$BUCKET_PUBLIC" --read --write --key "$GARAGE_KEY_NAME" >/dev/null 2>&1 ||
        fail "garage bucket allow failed: $BUCKET_PUBLIC"
    ensure_enterprise_bucket "$garage_cid"
    cat >>"$ROOT/secret.env" <<EOF
EUNIT_OWNED_GARAGE_ACCESS_KEY=$g_key_id
EUNIT_OWNED_GARAGE_SECRET_KEY=$g_secret
EOF

    derive_sys_config

    python3 - "$ROOT" "$PROJ" "$pg_cid" "$garage_cid" "$PG_REF" "$GARAGE_REF" "$PG_PORT" "$GARAGE_PORT" \
        "$sysid_in" "$host_proof" <<'PY' >"$ROOT/identity.json"
import json, sys, datetime
root, proj, pg_cid, g_cid, pg_ref, g_ref, pg_port, g_port, sysid, host_proof = sys.argv[1:11]
print(json.dumps({
    "kind": "IMBOY_EUNIT_OWNED_STACK",
    "created_at": datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds"),
    "run_root": root,
    "project": proj,
    "pg": {"container_id": pg_cid, "image": pg_ref, "host": "127.0.0.1", "port": int(pg_port),
           "database": "imboy_v1", "user": "imboy_user", "system_identifier": sysid,
           "host_loopback_sql": host_proof},
    "garage": {"container_id": g_cid, "image": g_ref, "host": "127.0.0.1", "port": int(g_port)},
}, indent=2))
PY
    chmod 600 "$ROOT/identity.json"

    bash "$REPO/scripts/checks/check_resource_isolation.sh" verify -p "$PROJ" >"$ROOT/guard-verify.log" 2>&1 || {
        cat "$ROOT/guard-verify.log" >&2
        fail "post-start isolation verification failed"
    }
    tail -n 2 "$ROOT/guard-verify.log"
    log "up complete; export IMBOY_EUNIT_OWNED_ROOT=$ROOT"
    trap - EXIT
}

# 由 example 派生本轮 sys.config：只改 pg_conf 端口/口令、Garage 端点/合成密钥，
# 并显式写入 test_db_*（test_config 默认指向 4323，会被共享库守卫拒绝）。
derive_sys_config() {
    ROOT="$ROOT" REPO_EXAMPLE="$REPO/config/sys.config.example" PG_PORT="$PG_PORT" PG_PASSWORD="$PG_PASSWORD" \
        GARAGE_PORT="$GARAGE_PORT" GARAGE_ACCESS="$g_key_id" GARAGE_SECRET="$g_secret" python3 - <<'PY'
import os, re, sys

e = os.environ
src = open(e["REPO_EXAMPLE"], encoding="utf-8").read()
out = src

def sub_after(text, anchor, pattern, repl):
    i = text.index(anchor)
    m = re.compile(pattern).search(text, i)
    if not m:
        sys.exit("derive_sys_config: %r not found after %r" % (pattern, anchor))
    return text[:m.start()] + repl + text[m.end():]

pg_anchor = "{pg_conf, #{"
out = sub_after(out, pg_anchor, r'password => "[^"]*"', 'password => "%s"' % e["PG_PASSWORD"])
out = sub_after(out, pg_anchor, r"port => 4323", "port => %s" % e["PG_PORT"])
test_db = (
    '{test_db_host, "127.0.0.1"}, {test_db_port, %s}, {test_db_name, "imboy_v1"}, '
    '{test_db_user, "imboy_user"}, {test_db_password, "%s"},\n        ' % (e["PG_PORT"], e["PG_PASSWORD"])
)
out = out.replace(pg_anchor, test_db + pg_anchor, 1)

# super_account（迁移/建库用的超级账号）必须与 pg_conf 指向同一实例。
super_anchor = "{super_account, #{"
out = sub_after(out, super_anchor, r'password => "[^"]*"', 'password => "%s"' % e["PG_PASSWORD"])
out = sub_after(out, super_anchor, r"port => 4323", "port => %s" % e["PG_PORT"])

g_anchor = "{garage, #{"
out = sub_after(out, g_anchor, r'endpoint => <<"[^"]*">>', 'endpoint => <<"http://127.0.0.1:%s">>' % e["GARAGE_PORT"])
out = sub_after(out, g_anchor, r'public_base_url => <<"[^"]*">>', 'public_base_url => <<"http://127.0.0.1:%s">>' % e["GARAGE_PORT"])
out = sub_after(out, g_anchor, r'access_key => <<"[^"]*">>', 'access_key => <<"%s">>' % e["GARAGE_ACCESS"])
out = sub_after(out, g_anchor, r'secret_key => <<"[^"]*">>', 'secret_key => <<"%s">>' % e["GARAGE_SECRET"])
open(os.path.join(e["ROOT"], "sys.config"), "w", encoding="utf-8").write(out)
PY
    chmod 600 "$ROOT/sys.config"
    # 派生结果必须是合法 Erlang term，且不再含任何共享端口字面量。
    EUNIT_OWNED_ROOT="$ROOT" erl -noshell \
        -eval '{ok, [_]} = file:consult(os:getenv("EUNIT_OWNED_ROOT") ++ "/sys.config"), halt(0).' ||
        fail "derived sys.config is not a valid Erlang term"
    if grep -vE '^[[:space:]]*%%' "$ROOT/sys.config" |
        grep -nE 'port => 4323|port => 15432|127\.0\.0\.1:3900|127\.0\.0\.1:3901|s3\.imboy\.pub'; then
        fail "derived sys.config still references a shared endpoint"
    fi
}

# ---------------------------------------------------------------- run
# TALK_OWNED 合同（test/common/talk_record_owned_eunit_fixture）：9 个变量要么全有、
# 要么全无——半套 env 会让 28 个 talk_record 预算根从「让位」变成 fail-closed 失败。
# 缺省什么都不导出（legacy 轨道照旧让位）。调用方给出 5 个非机密值（维护库名、
# marker、system id、运行目录、scratch 根）即视为选用：PG 四项由本栈同源补齐，
# 且 system id 必须与本栈 identity.json 一致。
talk_owned_env() {
    local names=(TALK_OWNED_MAINT_DB TALK_OWNED_PG_MARKER TALK_OWNED_PG_SYSTEM_ID TALK_OWNED_RUN_ROOT TALK_OWNED_SCRATCH_ROOT)
    local pg_names=(TALK_OWNED_PG_HOST TALK_OWNED_PG_PORT TALK_OWNED_PG_USER TALK_OWNED_PG_PASSWORD)
    local given=0 n sysid
    for n in "${names[@]}" "${pg_names[@]}"; do
        [ -n "${!n:-}" ] && given=1
    done
    [ "$given" = 1 ] || return 0
    for n in "${names[@]}"; do
        [ -n "${!n:-}" ] || die "partial TALK_OWNED contract: $n is required when any TALK_OWNED_* is set"
    done
    sysid=$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["pg"]["system_identifier"])' "$ROOT/identity.json") ||
        die "identity.json missing or unreadable in $ROOT"
    [ "$TALK_OWNED_PG_SYSTEM_ID" = "$sysid" ] || die "TALK_OWNED_PG_SYSTEM_ID does not match this stack (identity.json disagrees)"
    export TALK_OWNED_PG_HOST=127.0.0.1 TALK_OWNED_PG_PORT="$EUNIT_OWNED_PG_PORT" TALK_OWNED_PG_USER="$PG_USER"
    export TALK_OWNED_PG_PASSWORD="$EUNIT_OWNED_PG_PASSWORD"
}

# 企业直传夹具（eb_direct_test_support）fail-closed：要有 EB_TEST_PROOF_NAMESPACE、已存在的
# EB_TEST_PROOF_QUEUE 目录，以及一个以独立登录角色落扫描证明的 worker
# （scripts/ci/native-eunit-widget-proof.sh，同 native-eunit-run.sh:216-225）。被测进程只
# 投递资产 ID：proof 登录口令只交给 worker，不进被测命令的环境（同 nightly gate 的
# --with-eb-proof 边界）。运行根早于本供给、没有该口令时照旧什么都不导出。
# 队列目录建在运行根内：被测命令被 SIGKILL 时 trap 不运行，残留的队列由 down 一并清除。
eb_proof_env() {
    [ -n "$EB_PROOF_PASSWORD" ] || return 0
    export EB_TEST_PROOF_NAMESPACE=w403-garage
    EB_PROOF_QUEUE=$(mktemp -d "$ROOT/eb-proof.XXXXXXXX")
    export EB_TEST_PROOF_QUEUE="$EB_PROOF_QUEUE"
    (
        cd "$REPO" &&
            W601_PROOF_QUEUE="$EB_PROOF_QUEUE" IMBOY_WORKER_TMPDIR="$EB_PROOF_QUEUE" \
            EB_PROOF_PG_HOST=127.0.0.1 EB_PROOF_PG_PORT="$EUNIT_OWNED_PG_PORT" EB_PROOF_PG_DB="$PGDATABASE" \
            EB_PROOF_PG_USER=imboy_eb_proof_worker EB_PROOF_PG_PASSWORD="$EB_PROOF_PASSWORD" EB_PROOF_PG_SSL=false \
            EB_PROOF_STORAGE_NAMESPACE="$EB_TEST_PROOF_NAMESPACE" EB_PROOF_STORAGE_ENDPOINT="$W202_GARAGE_ENDPOINT" \
            EB_PROOF_STORAGE_CONTAINER="$W202_GARAGE_BUCKET" EB_PROOF_STORAGE_ACCESS_KEY="$W202_GARAGE_ACCESS_KEY" \
            EB_PROOF_STORAGE_SECRET_KEY="$W202_GARAGE_SECRET_KEY" \
            exec bash "$REPO/scripts/ci/native-eunit-widget-proof.sh"
    ) &
    EB_PROOF_PID=$!
    printf '%s\n' "$EB_PROOF_PID" >"$EB_PROOF_QUEUE/worker.pid"
    trap stop_eb_proof_worker EXIT
    # 被测命令的 stdout 必须保持纯净（调用方会解析它），提示走 stderr。
    echo "== eunit-owned: EB proof worker started (pid $EB_PROOF_PID)" >&2
}

# 被测命令退出（含非零）后停掉 worker 并清队列；不改写原退出码。队列同时是 worker 的
# IMBOY_WORKER_TMPDIR：proof 被 timeout 中途杀掉时会留下 imboy-worker-*/worker.task
# （含一次性 Garage 密钥），所以整目录删除——rmdir 会静默失败。worker 单个作业有
# timeout 10s 兜底，这里最多再等 15s，仍在则 TERM。
stop_eb_proof_worker() {
    trap - EXIT
    touch "$EB_PROOF_QUEUE/stop" 2>/dev/null || true
    local i
    for i in $(seq 1 60); do
        kill -0 "$EB_PROOF_PID" 2>/dev/null || break
        sleep 0.25
    done
    kill -TERM "$EB_PROOF_PID" 2>/dev/null || true
    wait "$EB_PROOF_PID" 2>/dev/null || true
    case "$EB_PROOF_QUEUE" in
        "$ROOT"/eb-proof.????????) rm -rf "$EB_PROOF_QUEUE" ;;
    esac
}

# 运行被测命令直至退出，原样返回其退出码。命令放后台再 wait：只按 pid 发到本脚本的
# TERM/INT 才能立即转给命令本身（前台命令会让 trap 推迟到它返回），转发后仍等它真正退出。
# 无作业控制的 shell 会让后台子进程忽略 INT/QUIT，故在子壳里先恢复默认处置：终端的
# Ctrl-C 与转发的 INT 才能照常停掉被测命令。
run_command() {
    local rc=0
    # trap 先于子进程装设（置空 pid 让提前到达的信号空发），消除 spawn 与装设之间
    # 默认处置杀掉 wrapper、跳过 EXIT trap 的亚毫秒窗口。
    EB_TEST_PID=
    trap 'kill -TERM "$EB_TEST_PID" 2>/dev/null || true' TERM
    trap 'kill -INT "$EB_TEST_PID" 2>/dev/null || true' INT
    (
        trap - INT QUIT
        exec "$@"
    ) &
    EB_TEST_PID=$!
    wait "$EB_TEST_PID" || rc=$?
    while kill -0 "$EB_TEST_PID" 2>/dev/null; do
        wait "$EB_TEST_PID" || rc=$?
    done
    trap - TERM INT
    return "$rc"
}

# 模板克隆供给：在自有栈上构建或复用候选模板，并把
# "<system_identifier>:<digest12>" 绑定交给本轮 EUnit VM；已显式给出绑定则沿用。
# 构建失败只记录日志并回退 fresh 供给，不把优化失败当成通过或静默隐藏。
ensure_marker_template() {
    local make_bin=$1 binding
    [ -z "${IMBOY_EUNIT_MARKER_TEMPLATE:-}" ] || return 0
    if ! env IMBOYENV=local "$make_bin" -s deps quality-test-support >"$ROOT/template.log" 2>&1; then
        log "candidate template prerequisites failed (see $ROOT/template.log); fixtures provision fresh"
        return 0
    fi
    binding=$(
        cd "$REPO" &&
            EUNIT_CONFIG="$EUNIT_CONFIG" ERL_CRASH_DUMP_BYTES=0 erl -noshell -boot no_dot_erlang \
                -pa ebin -pa .erlang.mk/quality-test-ebin -pa deps/*/ebin -eval '
try
    {ok, Repo} = file:get_cwd(),
    Args = imboy_quality_fixture:pg_args_from_config(os:getenv("EUNIT_CONFIG") ++ ".config"),
    {ok, _} = application:ensure_all_started(epgsql),
    {ok, C} = imboy_quality_fixture:connect(Args#{database => "postgres"}),
    Sys = imboy_quality_fixture:system_identifier(C),
    Tpl = imboy_quality_resources:ensure_candidate_template(C, Args, Repo),
    io:format("~s:~s~n", [Sys, maps:get(digest, Tpl)]),
    halt(0)
catch Class:Reason ->
    io:format(standard_error, "marker_template_failed ~p:~p~n", [Class, Reason]),
    halt(1)
end.' 2>>"$ROOT/template.log"
    ) || binding=""
    if [[ "$binding" =~ ^[0-9]+:[0-9a-f]{12}$ ]]; then
        export IMBOY_EUNIT_MARKER_TEMPLATE="$binding"
        log "candidate template binding: $binding"
    else
        log "candidate template unavailable; opted-in fixtures provision fresh (see $ROOT/template.log)"
    fi
}

# A timing run provisions one attv5 clone per module. Bind the app and the
# independent proof worker to that same clone, never to an ambient PG endpoint.
bind_owned_attv5() {
    local db tag
    db=$(python3 - "$ROOT" "$IMBOY_EUNIT_ATTV5_MODULE" <<'PYBIND'
import json, os, re, sys
from pathlib import Path

root = Path(sys.argv[1]).resolve() / "talk_owned"
module = sys.argv[2]
db = os.environ.get("V5_INTTEST_DB", "")
match = re.fullmatch(r"attv5_chain_imboy_quality_[a-z0-9_]+_(p[0-9a-f]{6})", db)
if not match or not re.fullmatch(r"[a-z][a-z0-9_]+", module):
    sys.exit("invalid attachment fixture identity")
tag = match.group(1)
manifest = root / "runtime/attv5" / tag / (module + ".json")
config = root / ("timing_" + tag) / ("attv5_" + module + ".config")
for key, path in (("W403_RESOURCE_MANIFEST", manifest), ("W403_CONFIG_PATH", config)):
    if not path.is_file() or path.resolve() != path or os.environ.get(key) != str(path):
        sys.exit("attachment fixture path mismatch: " + key)
if json.loads(manifest.read_text()).get("database") != db:
    sys.exit("attachment fixture database mismatch")
print(db)
PYBIND
    ) || die "unverified attachment fixture"
    tag=${db##*_}
    export PGDATABASE="$db" IMBOY_PG_DATABASE="$db" IMBOY_PG_DB="$db"
    export W202_GARAGE_BUCKET="imboy-w403-$tag"
    export EUNIT_CONFIG="${W403_CONFIG_PATH%.config}"
}

cmd_run() {
    load_root
    [ -f "$ROOT/secret.env" ] || die "secret.env missing in $ROOT"
    set -a
    # shellcheck disable=SC1091
    . "$ROOT/secret.env"
    set +a
    # proof 登录口令只属于 worker：取回后立即从导出环境撤下，之后的任何子进程都拿不到。
    EB_PROOF_PASSWORD=${EUNIT_OWNED_EB_PROOF_PASSWORD:-}
    unset EUNIT_OWNED_EB_PROOF_PASSWORD
    local x make_bin audio_window
    export PGHOST=127.0.0.1 PGPORT="$EUNIT_OWNED_PG_PORT" PGUSER="$PG_USER" PGPASSWORD="$EUNIT_OWNED_PG_PASSWORD" PGDATABASE="$PG_DB"
    export EUNIT_CONFIG="$ROOT/sys" EUNIT_USE_RELAY=0 EUNIT_RELAY_TARGET="$EUNIT_OWNED_PG_PORT"
    export IMBOY_AUTO_MIGRATE=false
    # 应用启动时 imboy_env:override_from_env/0 以 IMBOY_PG_* 盖过配置文件里的 pg_conf 与
    # super_account：外层 shell 残留的这些变量会把应用连接池指向别的实例（含共享 dev PG），
    # 故一律钉到本栈。IMBOY_ALLOW_SHARED_PG 会解除测试侧的共享库守卫，同样不得继承。
    export IMBOY_PG_HOST=127.0.0.1 IMBOY_PG_PORT="$EUNIT_OWNED_PG_PORT" IMBOY_PG_USERNAME="$PG_USER" IMBOY_PG_USER="$PG_USER"
    export IMBOY_PG_DATABASE="$PG_DB" IMBOY_PG_DB="$PG_DB" IMBOY_PG_PASSWORD="$EUNIT_OWNED_PG_PASSWORD"
    unset IMBOY_ALLOW_SHARED_PG
    # Client Audio 夹具窗口：缺省 short（20s 有界会话）；只有显式 original 才保留
    # ~1h 的自然过期等待。其余取值在起跑前拒绝，而不是等 VM 内 error。
    audio_window="${IMBOY_EUNIT_AUDIO_WINDOW:-short}"
    case "$audio_window" in
        short | original) export IMBOY_EUNIT_AUDIO_WINDOW="$audio_window" ;;
        *) die "invalid IMBOY_EUNIT_AUDIO_WINDOW '$audio_window' (expected 'short' or 'original')" ;;
    esac
    talk_owned_env
    # 各独占套件的 PG 环境前缀（与 scripts/ci/with-owned-pg-env.sh 同集合）。
    for x in INTBE04_INTTEST TG16 DIRECTORY_SYNC_INTTEST HIRDPOC; do
        export "${x}_PG_HOST=127.0.0.1" "${x}_PG_PORT=$EUNIT_OWNED_PG_PORT" "${x}_PG_USER=$PG_USER" "${x}_PG_PASSWORD=$EUNIT_OWNED_PG_PASSWORD"
    done
    export HIRDPOC_PG_DB="$PG_DB" DIRECTORY_SYNC_INTTEST_PG_DB="$PG_DB"
    export W202_GARAGE_BUCKET="$BUCKET_PRIVATE" W202_GARAGE_ENDPOINT="http://127.0.0.1:$EUNIT_OWNED_GARAGE_PORT" W202_GARAGE_REGION=garage
    # W202_* 与 A0_* 两套约定都指向本栈的同一把读写密钥：真 Garage gate 链的夹具
    # 要求所选用的一套成套出现，缺任何一项即 fail-closed。
    export W202_GARAGE_ACCESS_KEY="$EUNIT_OWNED_GARAGE_ACCESS_KEY" W202_GARAGE_SECRET_KEY="$EUNIT_OWNED_GARAGE_SECRET_KEY"
    export IMBOY_TEST_ENDPOINT="$W202_GARAGE_ENDPOINT" IMBOY_TEST_ACCESS="$EUNIT_OWNED_GARAGE_ACCESS_KEY" IMBOY_TEST_SECRET="$EUNIT_OWNED_GARAGE_SECRET_KEY"
    export IMBOY_GARAGE_ENDPOINT="$W202_GARAGE_ENDPOINT" IMBOY_GARAGE_BUCKET="$BUCKET_PRIVATE" IMBOY_GARAGE_PUBLIC_BUCKET="$BUCKET_PUBLIC"
    export IMBOY_GARAGE_ACCESS_KEY="$EUNIT_OWNED_GARAGE_ACCESS_KEY" IMBOY_GARAGE_SECRET_KEY="$EUNIT_OWNED_GARAGE_SECRET_KEY"
    export IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE=true
    local gar_port=$EUNIT_OWNED_GARAGE_PORT
    export IMBOY_GARAGE_PUBLIC_BASE_URL="http://127.0.0.1:$gar_port"
    export IMBOY_GARAGE_PUBLIC_ENDPOINT="$IMBOY_GARAGE_ENDPOINT"
    # 完整的 registry JSON 会盖过由本栈 Garage 推导的附件注册表：本栈只认自己的 Garage。
    unset IMBOY_ATTACHMENT_REGISTRY
    # 真 Garage gate 链夹具的 A0_* 约定（与 tools/imboy_quality 的 worker env 同名同源）。
    export A0_ENDPOINT="$W202_GARAGE_ENDPOINT" A0_AK="$EUNIT_OWNED_GARAGE_ACCESS_KEY" A0_SK="$EUNIT_OWNED_GARAGE_SECRET_KEY"
    if [ -n "${IMBOY_EUNIT_ATTV5_MODULE:-}" ]; then
        bind_owned_attv5
    fi
    eb_proof_env
    if [ -n "${IMBOY_EUNIT_ATTV5_MODULE:-}" ] && [ -n "${EB_PROOF_QUEUE:-}" ]; then
        export W601_PROOF_QUEUE="$EB_PROOF_QUEUE"
    fi

    # 0700/0600 只属于运行根；交给被测命令的构建产物（beam、.erlang.mk）用常规权限。
    umask 022
    # 被测命令不 exec 而是由 run_command 代跑：它退出（含非零）后由 EXIT trap 停掉 proof
    # worker 并删除队列；set -e 让脚本以它的退出码退出。
    if [ ${#ARGS[@]} -eq 0 ]; then
        cd "$REPO"
        # 本仓要求 GNU Make 4+；macOS 自带 make 3.81 时退到 gmake。
        make_bin="make"
        make --version 2>/dev/null | grep -q 'GNU Make 4' || make_bin=gmake
        ensure_marker_template "$make_bin"
        log "full run: IMBOYENV=local $make_bin eunit-local (config=$EUNIT_CONFIG)"
        run_command env IMBOYENV=local "$make_bin" eunit-local EUNIT_CONFIG="$EUNIT_CONFIG" EUNIT_USE_RELAY=0 \
            EUNIT_RELAY_TARGET="$EUNIT_RELAY_TARGET"
    else
        run_command "${ARGS[@]}"
    fi
}

# ---------------------------------------------------------------- status / down
cmd_status() {
    load_root
    [ -f "$ROOT/identity.json" ] || die "identity.json missing (stack not brought up): $ROOT"
    python3 - "$ROOT/identity.json" <<'PY'
import json, sys
d = json.load(open(sys.argv[1]))
pg, g = d["pg"], d["garage"]
print("run_root   :", d["run_root"])
print("project    :", d["project"])
print("pg         : %s@127.0.0.1:%s db=%s system_identifier=%s host_loopback_sql=%s" % (
    pg["container_id"][:12], pg["port"], pg["database"], pg["system_identifier"], pg["host_loopback_sql"]))
print("garage     : %s@127.0.0.1:%s" % (g["container_id"][:12], g["port"]))
print("created_at :", d["created_at"])
PY
    compose ps --format 'table {{.Service}}\t{{.State}}\t{{.Ports}}' 2>/dev/null || true
}

cmd_down() {
    require_docker
    load_root
    local cid label ids listing remain vols left=0 f
    # identity.json 记录的容器必须都属于本项目（不符即拒绝），然后按本项目标签拆除。
    if [ -f "$ROOT/identity.json" ]; then
        ids=$(python3 -c 'import json,sys; d=json.load(open(sys.argv[1])); print(d["pg"]["container_id"], d["garage"]["container_id"])' "$ROOT/identity.json") ||
            die "identity.json unreadable in $ROOT"
        for cid in $ids; do
            # 容器已不在时 docker inspect 先输出一个空行再以非零退出（2026-12-23 实证）：
            # 只有 inspect 自己成功，它的输出才是标签；失败的 inspect 不产生标签，该容器
            # 视为已拆除。docker 不可达时随后的 compose down 与计数仍以非零退出，不会
            # 出具假的干净回执。
            if
                label=$(docker inspect "$cid" --format '{{index .Config.Labels "com.docker.compose.project"}}' 2>/dev/null)
            then
                [ "$label" = "$PROJ" ] ||
                    die "refusing to remove container $cid (project label '$label' != '$PROJ')"
            fi
        done
    fi
    # compose.json 可能已被一次完成的 down 删除：此时若项目已无残留，重复 down 照样成功。
    if [ -f "$ROOT/compose.json" ]; then
        compose down --volumes --remove-orphans >"$ROOT/compose-down.log" 2>&1 || {
            cat "$ROOT/compose-down.log" >&2
            fail "compose down failed"
        }
    fi
    # 计数不得把 docker 调用失败记成 0——那会出具一份假的干净回执。
    listing=$(docker ps -aq --filter "label=com.docker.compose.project=$PROJ") ||
        fail "cannot list the containers of project $PROJ"
    remain=$(printf '%s\n' "$listing" | grep -c . || true)
    listing=$(docker volume ls -q --filter "label=com.docker.compose.project=$PROJ") ||
        fail "cannot list the volumes of project $PROJ"
    vols=$(printf '%s\n' "$listing" | grep -c . || true)
    # 还有残留时 compose.json 是重试 down 所需的，予以保留；回执如实记录口令文件仍在。
    if [ "$remain" -eq 0 ] && [ "$vols" -eq 0 ]; then
        remove_secret_files
    fi
    for f in "${SECRET_FILES[@]}"; do
        [ ! -e "$ROOT/$f" ] || left=1
    done
    [ ! -e "$ROOT/$GARAGE_STATE" ] || left=1
    python3 - "$ROOT" "$PROJ" "$remain" "$vols" "$left" <<'PY' >"$ROOT/cleanup.json"
import json, sys, datetime
root, proj, remain, vols, left = sys.argv[1:6]
print(json.dumps({"kind": "IMBOY_EUNIT_OWNED_CLEANUP", "project": proj, "run_root": root,
                  "containers_remaining": int(remain), "volumes_remaining": int(vols),
                  "secret_files_removed": left == "0",
                  "at": datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds")}, indent=2))
PY
    log "down complete: containers_remaining=$remain volumes_remaining=$vols secret_files_removed=$([ "$left" -eq 0 ] && echo true || echo false) (receipt: $ROOT/cleanup.json)"
    [ "$remain" -eq 0 ] && [ "$vols" -eq 0 ] && [ "$left" -eq 0 ] || fail "owned resources still present after down"
}

case "$CMD" in
    up) cmd_up ;;
    run) cmd_run ;;
    status) cmd_status ;;
    down) cmd_down ;;
esac
