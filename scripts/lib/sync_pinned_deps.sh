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
#   - 不一致的目录连同 .erlang.mk/dep_built/<name> 戳一起删除，再把名单记到
#     .erlang.mk/pin-sync.pending，然后 make fetch-deps 按 pin 重新拉取（随后的
#     make rel 会重编）。全部到位才抹掉名单：拉取中途失败后重跑本脚本会接着补拉
#     名单里的依赖，不会因为「目录不存在」而误报一致。
#   - 拉取最多 5 次：服务器直连依赖源间歇超时，没拉到位的下次再拉。
#   - --check 只报告不删除、不拉取，仍有不一致或待补拉即退出 1（构建后复核用）。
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
pending_file=".erlang.mk/pin-sync.pending"
names=()
pins=()

parse_pins() {
  local line
  names=()
  pins=()
  while IFS= read -r line; do
    [[ "$line" =~ $dep_re ]] || continue
    names+=("${BASH_REMATCH[1]}")
    pins+=("${BASH_REMATCH[3]}")
  done < include/deps.mk
}

pin_of() {
  local i
  for i in "${!names[@]}"; do
    if [ "${names[$i]}" = "$1" ]; then
      printf '%s\n' "${pins[$i]}"
      return 0
    fi
  done
  return 1
}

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

# 依赖 $1（pin 为 $2）的目录存在且 HEAD 就是 pin。
at_pin() {
  local dir="deps/$1" head
  [ -e "$dir/.git" ] || return 1
  head="$(git -C "$dir" rev-parse HEAD 2>/dev/null)" || return 1
  [ "$head" = "$(resolve_pin "$dir" "$2")" ]
}

# 一致的个数写入 ok；目录存在但不一致的写入 stale；上次没拉完的写入 pending。
find_stale() {
  local i name
  ok=0
  stale=()
  pending=()
  for i in "${!names[@]}"; do
    name="${names[$i]}"
    [ -e "deps/$name" ] || continue
    if at_pin "$name" "${pins[$i]}"; then
      ok=$((ok + 1))
    else
      stale+=("$name")
    fi
  done
  [ -f "$pending_file" ] || return 0
  while IFS= read -r name; do
    [[ "$name" =~ ^[A-Za-z0-9_]+$ ]] && pin_of "$name" >/dev/null || continue
    at_pin "$name" "$(pin_of "$name")" && continue
    case " ${stale[*]-} " in *" $name "*) continue ;; esac
    pending+=("$name")
  done < "$pending_file"
}

remove_stale() {
  local name
  for name in "${stale[@]}"; do
    rm -rf -- "deps/$name"
    rm -f -- ".erlang.mk/dep_built/$name"
  done
}

parse_pins
find_stale
if [ "${#stale[@]}" -eq 0 ] && [ "${#pending[@]}" -eq 0 ]; then
  # 名单里的依赖都已回到 pin（可能经别的途径拉回）：抹掉名单。--check 不动任何文件。
  [ "$check" -eq 1 ] || rm -f -- "$pending_file"
  echo "PIN_SYNC=OK checked=$ok"
  exit 0
fi
detail="stale=[${stale[*]:-none}]"
[ "${#pending[@]}" -eq 0 ] || detail="$detail pending=[${pending[*]}]"
if [ "$check" -eq 1 ]; then
  echo "PIN_SYNC=DRIFT checked=$((ok + ${#stale[@]} + ${#pending[@]})) $detail" >&2
  echo "  依赖检出与 include/deps.mk 的 pin 不一致或尚未拉回：在仓库根目录执行 bash scripts/lib/sync_pinned_deps.sh" >&2
  exit 1
fi
remove_stale
want=()
[ "${#pending[@]}" -eq 0 ] || want+=("${pending[@]}")
[ "${#stale[@]}" -eq 0 ] || want+=("${stale[@]}")
mkdir -p .erlang.mk
printf '%s\n' "${want[@]}" > "$pending_file"
echo "PIN_SYNC=REFETCH checked=$((ok + ${#want[@]})) ok=$ok refetch=[${want[*]}]"
echo "  与 pin 不一致的依赖检出已移除，按 include/deps.mk 重新拉取"

attempt=1
absent=()
while :; do
  if fetch_out="$("${MAKE:-make}" fetch-deps 2>&1)"; then fetch_failed=0; else fetch_failed=1; fi
  # fetch-deps 只拉顶层声明与递归到的依赖；erlang.mk 的隐式依赖（hex_core）等仍缺失的，
  # 直接走 erlang.mk 的依赖目标：同一份克隆、检出与 autopatch 规则。目标不存在说明
  # 这份构建图里没有它，无可拉取，不必等待。
  for name in "${want[@]}"; do
    [ -e "deps/$name" ] && continue
    case " ${absent[*]-} " in *" $name "*) continue ;; esac
    if target_out="$("${MAKE:-make}" "$PWD/deps/$name" 2>&1)"; then continue; fi
    fetch_out+="$target_out"$'\n'
    if printf '%s\n' "$target_out" | grep -q "No rule to make target"; then
      absent+=("$name")
    else
      fetch_failed=1
    fi
  done
  find_stale
  remaining=()
  for name in "${want[@]}"; do
    case " ${absent[*]-} " in *" $name "*) continue ;; esac
    at_pin "$name" "$(pin_of "$name")" || remaining+=("$name")
  done
  # 名单全部回到 pin 即完成；fetch-deps 若因名单之外的原因失败，留给随后的 make rel。
  if [ "${#stale[@]}" -eq 0 ] && [ "${#remaining[@]}" -eq 0 ]; then
    rm -f -- "$pending_file"
    echo "PIN_SYNC=FETCHED attempts=$attempt"
    [ -z "${absent[*]-}" ] || echo "  不在本次构建图、无需拉取: [${absent[*]}]"
    if [ "$fetch_failed" -eq 1 ]; then
      echo "  make fetch-deps 有与 pin 名单无关的失败，随后的 make rel 会继续拉取：" >&2
      printf '%s\n' "$fetch_out" | tail -n 5 >&2
    fi
    exit 0
  fi
  [ "$attempt" -lt 5 ] || break
  remove_stale
  echo "  依赖拉取第 $attempt 次未完成，15 秒后重试..."
  attempt=$((attempt + 1))
  sleep 15
done
echo "PIN_SYNC=FETCH_FAILED attempts=$attempt stale=[${stale[*]:-none}] pending=[${remaining[*]:-none}]" >&2
echo "  依赖拉取未完成（服务器访问依赖源超时？）：稍后在仓库根目录重跑本脚本接着补拉" >&2
printf '%s\n' "$fetch_out" | tail -n 15 >&2
exit 1
