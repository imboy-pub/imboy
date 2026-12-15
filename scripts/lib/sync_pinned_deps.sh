#!/usr/bin/env bash
# 让持久构建树里的依赖检出与 include/deps.mk 的 pin 一致（在仓库根目录执行）。
#
# 为什么需要：erlang.mk 只在 deps/<name> 不存在时才拉取依赖，pin 升级本身不会触发
# 重新拉取；服务器项目目录的 deps/ 跨发布长期保留（本地模式 rsync 也排除 deps/）。
# 2026-12-15 实证：服务器上 ranch/cowboy/imboy_journal/epgsql 等依赖停在各自首次
# 拉取时的版本，include/deps.mk 的历次升级在生产构建里被静默忽略——release 里是
# 旧 Journal 库配新后端代码，候选健康但 PG30 切流前检查以 undef
# （imboy_journal:group_control_ready/1）拒绝切流。
#
# 做法：逐个核对 include/deps.mk 里已存在于 deps/ 的 git 依赖。
#   - 不访问网络即可判定：40 位 SHA pin 直接比对；tag pin 在检出内解析成提交再比对；
#     分支 pin（master/main）取检出内的远端分支。旧检出里解析不出 pin 同样算不一致。
#   - 不一致的目录连同 .erlang.mk/dep_built/<name> 戳一起删除，再 make fetch-deps
#     按 pin 重新拉取（随后的 make rel 会重编）。拉取最多 5 次：服务器直连依赖源
#     间歇超时，没拉到位的下次再拉，已到位的不动。
#   - --check 只报告不删除、不拉取，仍有不一致即退出 1（构建后复核用）。
# 不处理 hex 依赖（deps/<name> 里没有可比对的版本信息）与 ln 依赖。
# 用法: sync_pinned_deps.sh [--check]
#   构建变量（如 IMBOYENV=pro）原样传给内部的 make fetch-deps。
set -Eeuo pipefail

check=0
[[ "${1:-}" != "--check" ]] || { check=1; shift; }
[ "$#" -eq 0 ] || { echo "用法: sync_pinned_deps.sh [--check]" >&2; exit 2; }

[ -f include/deps.mk ] || { echo "PIN_SYNC=ERROR 必须在含 include/deps.mk 的仓库根目录执行" >&2; exit 2; }
[ -d deps ] || { echo "PIN_SYNC=OK checked=0 (no deps dir)"; exit 0; }

# 只认恰好「git <url> <ver>」三段；其它形状不猜，绝不因解析不了而删除。
dep_re='^dep_([A-Za-z0-9_]+) = git ([^ ]+) ([^ ]+)$'
ok=0
stale=()

# 把 pin 解析成提交：SHA 原样返回，其余在检出内解析。
resolve_pin() {
  local dir=$1 ver=$2
  if [[ "$ver" =~ ^[0-9a-f]{40}$ ]]; then
    printf '%s\n' "$ver"
    return 0
  fi
  git -C "$dir" rev-parse --verify --quiet "$ver^{commit}" 2>/dev/null \
    || git -C "$dir" rev-parse --verify --quiet "origin/$ver^{commit}" 2>/dev/null \
    || return 1
}

# 一致的个数写入 ok，不一致的依赖名写入 stale。
find_stale() {
  local line name ver dir head pin
  ok=0
  stale=()
  while IFS= read -r line; do
    [[ "$line" =~ $dep_re ]] || continue
    name="${BASH_REMATCH[1]}"
    ver="${BASH_REMATCH[3]}"
    dir="deps/$name"
    [ -e "$dir" ] || continue
    if [ ! -e "$dir/.git" ]; then
      stale+=("$name")
      continue
    fi
    head="$(git -C "$dir" rev-parse HEAD 2>/dev/null || printf unknown)"
    if pin="$(resolve_pin "$dir" "$ver")" && [ "$head" = "$pin" ]; then
      ok=$((ok + 1))
    else
      stale+=("$name")
    fi
  done < include/deps.mk
}

remove_stale() {
  local name
  for name in "${stale[@]}"; do
    rm -rf -- "deps/$name"
    rm -f -- ".erlang.mk/dep_built/$name"
  done
}

find_stale
if [ "${#stale[@]}" -eq 0 ]; then
  echo "PIN_SYNC=OK checked=$ok"
  exit 0
fi
names="${stale[*]}"
if [ "$check" -eq 1 ]; then
  echo "PIN_SYNC=DRIFT checked=$((ok + ${#stale[@]})) stale=[$names]" >&2
  echo "  依赖检出与 include/deps.mk 的 pin 不一致：在仓库根目录执行 bash scripts/lib/sync_pinned_deps.sh 后重新构建" >&2
  exit 1
fi
remove_stale
echo "PIN_SYNC=REFETCH checked=$((ok + ${#stale[@]})) ok=$ok refetch=[$names]"
echo "  已移除与 pin 不一致的依赖检出，按 include/deps.mk 重新拉取"

attempt=1
while :; do
  if fetch_out="$("${MAKE:-make}" fetch-deps 2>&1)"; then fetch_rc=0; else fetch_rc=$?; fi
  find_stale
  if [ "$fetch_rc" -eq 0 ] && [ "${#stale[@]}" -eq 0 ]; then
    echo "PIN_SYNC=FETCHED attempts=$attempt"
    exit 0
  fi
  [ "$attempt" -lt 5 ] || break
  remove_stale
  echo "  依赖拉取第 $attempt 次未完成，15 秒后重试..."
  attempt=$((attempt + 1))
  sleep 15
done
echo "PIN_SYNC=FETCH_FAILED attempts=$attempt stale=[${stale[*]:-none}]" >&2
echo "  依赖拉取未完成（服务器访问依赖源超时？）：稍后在仓库根目录重跑本脚本" >&2
printf '%s\n' "$fetch_out" | tail -n 15 >&2
exit 1
