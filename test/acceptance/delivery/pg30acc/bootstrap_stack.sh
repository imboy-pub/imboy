#!/usr/bin/env bash
# pg30acc bootstrap — PG30 生产验收隔离栈
#
# 一次性 PG18 容器 + release 副本（隔离 http 端口/节点名/WAL 数据目录）+ 合成身份种子。
# 与共享 dev 栈（imboy_pg18:4323）完全隔离；不触碰任何并行车道容器。
#
# 用法:
#   bash bootstrap_stack.sh up        # 建容器 + 准备 release + 启动 + 等待 readyz + 种子
#   bash bootstrap_stack.sh status    # 栈健康检查（只读）
#   bash bootstrap_stack.sh seed      # 仅补种子（幂等）
#   bash bootstrap_stack.sh redeploy  # 用当前 make rel 产物的应用 beam 更新副本并重启 backend
#                                     # （不动 PG 容器 / WAL 目录 / vm.args+sys.config 补丁 / token）
#   bash bootstrap_stack.sh down      # 停 backend + 删容器（保留 $ACC_DIR 证据）
#
# 前置: make rel 已产出 _rel/imboy；docker 可用。
# 证据: $ACC_DIR/{acc.env,logs,wal,evidence}；密钥只进 acc.env（0600），不入收据。
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../../.." && pwd)"
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ACC_DIR="${ACC_DIR:-/private/tmp/imboy-rel30-acc}"
PG_CONTAINER="${PG_CONTAINER:-imboy-rel30-acc-pg18}"
PG_IMAGE="${PG_IMAGE:-imboy/pg18:3.7.0-1}"
PG_PORT="${PG_PORT:-18499}"
HTTP_PORT="${HTTP_PORT:-19381}"
NODE_NAME="${NODE_NAME:-imboy-acc@127.0.0.1}"
CTL_COOKIE="${CTL_COOKIE:-imboy_rel30acc_cookie}"
PG_USER="${PG_USER:-imboy_user}"
PG_DB="${PG_DB:-imboy_v1}"
REL_SRC="${REL_SRC:-$REPO_ROOT/_rel/imboy}"
ALICE_UID="${ALICE_UID:-81001}"
BOB_UID="${BOB_UID:-81002}"
CAROL_UID="${CAROL_UID:-81003}"

step() { printf '\n==> %s\n' "$*"; }
die() { printf 'ERROR: %s\n' "$*" >&2; exit 1; }

ENV_FILE="$ACC_DIR/acc.env"

load_env() {
  mkdir -p "$ACC_DIR"
  touch "$ENV_FILE"; chmod 600 "$ENV_FILE"
  set -a; . "$ENV_FILE"; set +a
  [[ -n "${PG_PASSWORD:-}" ]] || {
    PG_PASSWORD="$(openssl rand -hex 16)"
    # 运行时密钥（仅测试栈；strict 校验要求 + token 签发需要 jwt_key）
    JWT_KEY="$(openssl rand -hex 32)"
    ADM_COOKIE_SECRET="$(openssl rand -hex 32)"
    POSTGRE_AES_KEY="$(openssl rand -hex 32)"
    PASSWORD_SALT="$(openssl rand -hex 16)"
    SOLIDIFIED_KEY="$(openssl rand -hex 32)"
    SOLIDIFIED_KEY_IV="$(openssl rand -hex 16)"
    printf 'PG_PASSWORD=%s\nHTTP_PORT=%s\nPG_PORT=%s\nALICE_UID=%s\nBOB_UID=%s\nCAROL_UID=%s\nJWT_KEY=%s\nADM_COOKIE_SECRET=%s\nPOSTGRE_AES_KEY=%s\nPASSWORD_SALT=%s\nSOLIDIFIED_KEY=%s\nSOLIDIFIED_KEY_IV=%s\n' \
      "$PG_PASSWORD" "$HTTP_PORT" "$PG_PORT" "$ALICE_UID" "$BOB_UID" "$CAROL_UID" \
      "$JWT_KEY" "$ADM_COOKIE_SECRET" "$POSTGRE_AES_KEY" "$PASSWORD_SALT" \
      "$SOLIDIFIED_KEY" "$SOLIDIFIED_KEY_IV" >> "$ENV_FILE"
    chmod 600 "$ENV_FILE"
  }
}

ctl_env() {
  export IMBOY_CTL_NODE="$NODE_NAME" IMBOY_CTL_COOKIE="$CTL_COOKIE"
}

rel_bin() { echo "$ACC_DIR/rel/imboy/bin/imboy"; }

wait_readyz() {
  local deadline=$((SECONDS + 180))
  while (( SECONDS < deadline )); do
    if curl -fsS "http://127.0.0.1:$HTTP_PORT/readyz" >/dev/null 2>&1; then return 0; fi
    sleep 2
  done
  return 1
}

cmd_up() {
  [[ -d "$REL_SRC" ]] || die "release 不存在: $REL_SRC （先 make rel）"
  load_env
  mkdir -p "$ACC_DIR/logs" "$ACC_DIR/wal" "$ACC_DIR/evidence"

  step "1/6 PG18 一次性容器 ($PG_CONTAINER:$PG_PORT)"
  if ! docker inspect "$PG_CONTAINER" >/dev/null 2>&1; then
    docker run -d --name "$PG_CONTAINER" --restart no \
      -p "127.0.0.1:$PG_PORT:5432" \
      -e POSTGRES_USER="$PG_USER" -e POSTGRES_PASSWORD="$PG_PASSWORD" \
      -e POSTGRES_DB="$PG_DB" \
      "$PG_IMAGE" > /dev/null
  fi
  docker start "$PG_CONTAINER" >/dev/null 2>&1 || true
  local deadline=$((SECONDS + 90))
  until docker exec "$PG_CONTAINER" pg_isready -U "$PG_USER" -d "$PG_DB" >/dev/null 2>&1; do
    (( SECONDS < deadline )) || die "PG 未就绪"
    sleep 2
  done
  docker inspect --format '{{.Id}}' "$PG_CONTAINER" > "$ACC_DIR/evidence/pg_container_id"
  echo "container id: $(cat "$ACC_DIR/evidence/pg_container_id")（停库演练唯一授权目标）"

  step "2/6 release 副本 + 隔离补丁"
  if [[ ! -d "$ACC_DIR/rel/imboy" ]]; then
    mkdir -p "$ACC_DIR/rel"
    cp -R "$REL_SRC" "$ACC_DIR/rel/imboy"
    local VDIR; VDIR="$ACC_DIR/rel/imboy/releases"
    local VER; VER="$(ls "$VDIR" | grep -E '^[0-9]' | head -1)"
    # 节点名/cookie：替换式（release 自带 -name/-setcookie 行，追加会重复冲突）
    sed -i '' -e "s/^-name .*/-name $NODE_NAME/" -e "s/^-setcookie .*/-setcookie $CTL_COOKIE/" "$VDIR/$VER/vm.args"
    grep -q -- "^-name " "$VDIR/$VER/vm.args" || echo "-name $NODE_NAME" >> "$VDIR/$VER/vm.args"
    grep -q -- "^-setcookie " "$VDIR/$VER/vm.args" || echo "-setcookie $CTL_COOKIE" >> "$VDIR/$VER/vm.args"
    # http 端口 + journal 数据目录 + 专属租户键（幂等补丁）
    # I-P1-3：journal_lease_tenant 为 cutover/租据/企业路径必需键，安装器不渲染，
    # 演练栈在此显式注入 {imboy, [...]} 节首。
    python3 - "$VDIR/$VER/sys.config" "$HTTP_PORT" "$ACC_DIR/wal" <<'PYEOF'
import re, sys
path, port, wald = sys.argv[1], sys.argv[2], sys.argv[3]
s = open(path).read()
s = re.sub(r'\{http_port, *\d+\}', '{http_port, %s}' % port, s, count=1)
if '{journal_lease_tenant,' not in s:
    s = s.replace('{imboy, [', '{imboy, [\n        {journal_lease_tenant, {dedicated, <<"rel30acc">>}},', 1)
if '{imboy_journal,' not in s:
    s = s.replace('[\n', '[\n    {imboy_journal, [\n'
        '        {data_dir, "%s"},\n'
        '        {mode, single}\n'
        '    ]},\n' % wald, 1)
else:
    s = re.sub(r'\{data_dir, *"[^"]*"\}', '{data_dir, "%s"}' % wald, s, count=1)
open(path, 'w').write(s)
print('sys.config patched:', path)
PYEOF
  fi

  step "3/6 启动 backend（IMBOY_PG_* 指向隔离容器；IMBOYENV=local 非严格 + 测试密钥）"
  start_backend
  step "4/6 等待 readyz（含自动迁移）"
  wait_readyz || { echo "--- start log ---"; tail -50 "$ACC_DIR/logs/imboy-start.out"; die "readyz 未通过"; }
  echo "readyz OK"

  step "5/6 journal 状态"
  ctl_env
  "$(rel_bin)" rpc imboy_journal_cluster status > "$ACC_DIR/evidence/journal-status-boot.txt" 2>&1 || true
  cat "$ACC_DIR/evidence/journal-status-boot.txt" || true

  step "6/6 种子身份"
  cmd_seed
  echo "bootstrap 完成：http=127.0.0.1:$HTTP_PORT ws=ws://127.0.0.1:$HTTP_PORT/api/v1/ws"
}

cmd_seed() {
  ctl_env
  local REL; REL="$(rel_bin)"
  seed_user "$ALICE_UID" alice_acc; seed_user "$BOB_UID" bob_acc; seed_user "$CAROL_UID" carol_acc
  # 双向好友（幂等）
  docker exec -i "$PG_CONTAINER" psql -U "$PG_USER" -d "$PG_DB" -v ON_ERROR_STOP=1 <<SQL
INSERT INTO public.user_friend (id, from_user_id, to_user_id, status)
SELECT 910000000001 + row_number() OVER (ORDER BY a.from_user_id, a.to_user_id), a.from_user_id, a.to_user_id, 1 FROM (VALUES
  ($ALICE_UID::bigint, $BOB_UID::bigint), ($BOB_UID::bigint, $ALICE_UID::bigint),
  ($ALICE_UID::bigint, $CAROL_UID::bigint), ($CAROL_UID::bigint, $ALICE_UID::bigint),
  ($BOB_UID::bigint, $CAROL_UID::bigint), ($CAROL_UID::bigint, $BOB_UID::bigint)
) AS a(from_user_id, to_user_id)
WHERE NOT EXISTS (
  SELECT 1 FROM public.user_friend f
  WHERE f.from_user_id = a.from_user_id AND f.to_user_id = a.to_user_id);
SQL
  # 设备行（journal 会话面要求 auth_did 非空 + 设备权威行；did 即整数设备号）
  docker exec -i "$PG_CONTAINER" psql -U "$PG_USER" -d "$PG_DB" -v ON_ERROR_STOP=1 <<SQL
INSERT INTO public.user_device (id, user_id, device_id, status)
SELECT d.did, d.uid, d.did::text, 1 FROM (VALUES
  (88011, $ALICE_UID::bigint), (88012, $BOB_UID::bigint), (88013, $CAROL_UID::bigint)
) AS d(did, uid)
WHERE NOT EXISTS (
  SELECT 1 FROM public.user_device ud WHERE ud.user_id = d.uid AND ud.device_id = d.did::text);
SQL
  # 主角色一律用 did 绑定令牌（journal 会话面要求非空 auth_did）
  token_for "$ALICE_UID" 88011 "$ACC_DIR/alice1.token"
  token_for "$BOB_UID" 88012 "$ACC_DIR/bob1.token"
  token_for "$CAROL_UID" 88013 "$ACC_DIR/carol1.token"
  token_for "$ALICE_UID" 88021 "$ACC_DIR/alice2.token"
  token_for "$BOB_UID" 88022 "$ACC_DIR/bob2.token"
  token_for "$CAROL_UID" 88023 "$ACC_DIR/carol2.token"
  # 第二设备行
  docker exec -i "$PG_CONTAINER" psql -U "$PG_USER" -d "$PG_DB" -v ON_ERROR_STOP=1 <<SQL
INSERT INTO public.user_device (id, user_id, device_id, status)
SELECT d.did, d.uid, d.did::text, 1 FROM (VALUES
  (88021, $ALICE_UID::bigint), (88022, $BOB_UID::bigint), (88023, $CAROL_UID::bigint)
) AS d(did, uid)
WHERE NOT EXISTS (
  SELECT 1 FROM public.user_device ud WHERE ud.user_id = d.uid AND ud.device_id = d.did::text);
SQL
  echo "tokens written: $ACC_DIR/{alice1,bob1,carol1,alice2,bob2,carol2}.token"
}

seed_user() {
  local uid="$1" nick="$2"
  # create 对已存在用户 rc!=0 且输出中文提示；seed 幂等语义下忽略该结果
  IMBOY_CTL_NODE="$NODE_NAME" IMBOY_CTL_COOKIE="$CTL_COOKIE" \
    escript "$REPO_ROOT/scripts/imboy_ctl" user create "$uid" -a "$nick" -n "$nick" \
    -p "Acc-$(openssl rand -hex 8)" >/dev/null 2>&1 || true
  echo "user $uid ensured ($nick)"
}

token_for() {
  local uid="$1" did="$2" out="$3"
  if [[ -z "$did" ]]; then
    IMBOY_CTL_NODE="$NODE_NAME" IMBOY_CTL_COOKIE="$CTL_COOKIE" \
      escript "$REPO_ROOT/scripts/imboy_ctl" user token "$uid" | tail -1 > "$out"
  else
    # release rpc(erl_call) 解析不了 binary 字面量 → 用 escript RPC 铸 did 令牌
    escript "$HERE/mint_token.escript" "$NODE_NAME" "$CTL_COOKIE" "$uid" "$did" | tail -1 > "$out"
  fi
  chmod 600 "$out"
}

cmd_status() {
  ctl_env
  echo "--- pg container ---"; docker ps --filter "name=$PG_CONTAINER" --format '{{.Names}} {{.Status}}'
  echo "--- backend pid ---"; "$(rel_bin)" pid 2>&1 || true
  echo "--- readyz ---"; curl -fsS "http://127.0.0.1:$HTTP_PORT/readyz" && echo
  echo "--- journal ---"; "$(rel_bin)" rpc imboy_journal_cluster status 2>&1 | head -20 || true
}

# release 脚本没有 get_pid 命令（只有 pid/ping）：它打印用法并返回 1，曾让「已在运行」
# 的判断恒为假——启动被重复执行，停节点被整段跳过。
backend_running() { "$(rel_bin)" ping >/dev/null 2>&1; }

start_backend() {
  if ! backend_running; then
    ( cd "$ACC_DIR/rel/imboy" && \
      IMBOYENV=local \
      IMBOY_PG_HOST=127.0.0.1 IMBOY_PG_PORT="$PG_PORT" IMBOY_PG_PASSWORD="$PG_PASSWORD" \
      IMBOY_PG_USER="$PG_USER" IMBOY_PG_DATABASE="$PG_DB" \
      IMBOY_JWT_KEY="$JWT_KEY" IMBOY_ADM_COOKIE_SECRET="$ADM_COOKIE_SECRET" \
      IMBOY_POSTGRE_AES_KEY="$POSTGRE_AES_KEY" IMBOY_PASSWORD_SALT="$PASSWORD_SALT" \
      IMBOY_SOLIDIFIED_KEY="$SOLIDIFIED_KEY" IMBOY_SOLIDIFIED_KEY_IV="$SOLIDIFIED_KEY_IV" \
      IMBOY_CLUSTER_NODES="[]" \
      IMBOY_AUTO_MIGRATE=true \
      nohup ./bin/imboy daemon > "$ACC_DIR/logs/imboy-start.out" 2>&1 )
  fi
}

# vm.args 带 -heart：`imboy stop` 是 halt 语义，heart 会立刻把节点拉起，而 stop 脚本还在等
# 旧 pid 退出（于是挂死）。受 heart 监管的节点只能以 init:stop() 正常退出：退出码 0，heart 不重启。
stop_backend() {
  local deadline=$((SECONDS + 90))
  if backend_running; then
    ( cd "$ACC_DIR/rel/imboy" && ./bin/imboy rpc init stop >/dev/null 2>&1 ) || true
  fi
  while backend_running; do
    (( SECONDS < deadline )) || die "backend 未在 90s 内停止"
    sleep 2
  done
}

# 运行节点的 wall-clock 运行秒数（release 脚本的 eval 需要以句点结尾的表达式）。
backend_uptime_s() {
  ( cd "$ACC_DIR/rel/imboy" && ./bin/imboy eval "element(1, erlang:statistics(wall_clock)) div 1000." 2>/dev/null | tail -1 )
}

# release 副本里 imboy 应用自己的 lib 目录（imboy-<vsn>）。
app_lib_dir() {
  local root="$1" name
  name="$(ls "$root/lib" | grep -E '^imboy-[0-9]' | head -1)"
  [[ -n "$name" ]] || die "release lib 中找不到 imboy-<vsn>: $root"
  echo "$root/lib/$name"
}

cmd_redeploy() {
  load_env
  [[ -d "$REL_SRC" ]] || die "release 不存在: $REL_SRC （先 make rel）"
  [[ -d "$ACC_DIR/rel/imboy" ]] || die "release 副本不存在: 先 bootstrap_stack.sh up"
  # 候选必须是一个提交：收据里的 SHA 才能唯一指回被测代码。
  [[ -z "$(git -C "$REPO_ROOT" status --porcelain)" ]] || die "工作树不干净：先提交候选再 redeploy"
  local src_ebin dst_ebin
  src_ebin="$(app_lib_dir "$REL_SRC")/ebin"
  dst_ebin="$(app_lib_dir "$ACC_DIR/rel/imboy")/ebin"
  # 测试轨 beam（-DTEST）多出仅供 EUnit 的导出；发布副本绝不能带上它们。
  SRC_EBIN="$src_ebin" erl -noshell -eval '
    {ok, {_, [{exports, Exports}]}} = beam_lib:chunks(os:getenv("SRC_EBIN") ++ "/msg_journal_auth_lease.beam", [exports]),
    case lists:keymember(check_time, 1, Exports) of
      true -> io:format("ERROR: make rel 产物带 -DTEST 导出，拒绝部署~n"), halt(1);
      false -> ok
    end, halt(0).' || die "release 产物校验失败"
  local redeploy_epoch=$SECONDS beamlist uptime
  local src_journal dst_journal jbeamlist
  src_journal="$(ls -d "$REL_SRC"/lib/imboy_journal-*/ebin 2>/dev/null | head -1)"
  dst_journal="$(ls -d "$ACC_DIR/rel/imboy"/lib/imboy_journal-*/ebin 2>/dev/null | head -1)"
  [[ -n "$src_journal" && -d "$src_journal" && -n "$dst_journal" && -d "$dst_journal" ]] \
    || die "release 中找不到 imboy_journal lib"
  step "1/3 停 backend（PG 容器与 WAL 目录保持）"
  stop_backend
  step "2/3 更新应用与 journal beam（按校验和，只列真正变化的文件）"
  beamlist="$ACC_DIR/evidence/redeploy-$(date -u +%Y%m%dT%H%M%SZ).beamlist.txt"
  rsync -aic --include="*.beam" --include="*.app" --exclude="*" "$src_ebin/" "$dst_ebin/" | tee "$beamlist"
  echo "beams changed: $(grep -c '^>f' "$beamlist" || true)"
  jbeamlist="$ACC_DIR/evidence/redeploy-$(date -u +%Y%m%dT%H%M%SZ)-journal.beamlist.txt"
  rsync -aic --include="*.beam" --include="*.app" --exclude="*" "$src_journal/" "$dst_journal/" | tee "$jbeamlist"
  echo "journal beams changed: $(grep -c '^>f' "$jbeamlist" || true)"
  git -C "$REPO_ROOT" rev-parse HEAD > "$ACC_DIR/evidence/redeploy-candidate-sha.txt"
  git -C "$REPO_ROOT/deps/imboy_journal" rev-parse HEAD > "$ACC_DIR/evidence/redeploy-journal-sha.txt"
  echo "candidate: $(cat "$ACC_DIR/evidence/redeploy-candidate-sha.txt") journal: $(cat "$ACC_DIR/evidence/redeploy-journal-sha.txt")"
  step "3/3 启动 backend + 等待 readyz"
  start_backend
  wait_readyz || { echo "--- start log ---"; tail -50 "$ACC_DIR/logs/imboy-start.out"; die "readyz 未通过"; }
  # 被测代码必须就是这次启动加载的：节点不能早于本次 redeploy 开始就在运行。
  uptime="$(backend_uptime_s)"
  [[ "$uptime" =~ ^[0-9]+$ ]] && (( uptime <= SECONDS - redeploy_epoch )) \
    || die "运行中的节点不是本次 redeploy 启动的（uptime=${uptime}s）"
  echo "readyz OK（节点 uptime ${uptime}s）"
}

cmd_down() {
  stop_backend
  docker rm -f "$PG_CONTAINER" >/dev/null 2>&1 || true
  echo "stack down（$ACC_DIR 证据保留）"
}

case "${1:-up}" in
  up) cmd_up ;;
  status) cmd_status ;;
  seed) load_env; cmd_seed ;;
  redeploy) cmd_redeploy ;;
  down) cmd_down ;;
  *) die "usage: bootstrap_stack.sh {up|status|seed|redeploy|down}" ;;
esac
