#!/usr/bin/env bash
# 在远端仓库根目录执行；构建缓存异常时仅重建应用，不清理依赖。
set -Eeuo pipefail
# Capture the exact effective relx file without changing tracked or operator inputs.
if [[ "${1:-}" == --verify-relx ]]; then
  [[ $# -eq 4 ]] || exit 2
  vsn="$2" source_sha="$3" checked="$4"
  [[ "$vsn" =~ ^[a-zA-Z0-9._-]+$ && "$source_sha" =~ ^[0-9a-f]{64}$ ]] || exit 2
  [[ "$checked" == /* && -d "${checked%/*}" && ! -e "$checked" && ! -L "$checked" ]] || exit 2
  [[ -f VERSION && ! -L VERSION && "$(cat VERSION)" == "$vsn" \
     && "$(wc -c < VERSION)" -eq $(("${#vsn}"+1)) ]] || exit 2
  [[ -f relx.config && ! -L relx.config && ! -e relx.config.script && ! -L relx.config.script ]] || exit 2
  hash() { sha256sum -- "$1" | awk '{print $1}'; }
  [[ "$(hash relx.config)" == "$source_sha" ]] || exit 2
  effective=relx.config
  if [[ -e relxpro.config || -L relxpro.config ]]; then
    [[ -f relxpro.config && ! -L relxpro.config ]] || exit 2
    effective=relxpro.config
  fi
  effective_sha="$(hash "$effective")"
  # Only parse Erlang terms; never evaluate relx configuration or expose it in logs.
  env -u ERL_AFLAGS -u ERL_FLAGS -u ERL_ZFLAGS erl +S 1:1 +SDcpu 1 +SDio 1 \
    -boot no_dot_erlang -noshell -noinput -eval '
      [Vsn|Paths] = init:get_plain_arguments(),
      Valid = fun(P) ->
        case file:consult(P) of
          {ok, Terms} ->
            case [T || T <- Terms, is_tuple(T), tuple_size(T) > 0, element(1,T) =:= release] of
              [{release, {imboy, Vsn}, Apps}] when is_list(Apps) -> true;
              _ -> false
            end;
          _ -> false
        end
      end,
      case lists:all(Valid, Paths) of true -> halt(0); false -> halt(2) end.
    ' -extra "$vsn" relx.config "$effective" >/dev/null 2>&1 || exit 2
  ( umask 077; set -C; cat -- "$effective" > "$checked" )
  [[ "$(hash relx.config)" == "$source_sha" && "$(hash "$effective")" == "$effective_sha" \
     && "$(hash "$checked")" == "$effective_sha" ]] || exit 2
  printf '%s %s\n' "$effective" "$effective_sha"
  exit 0
fi

vsn="${1:?缺少 release 版本}"
rebuild=0
if [[ -f .erlang.mk/imboy.test || ! -f ebin/imboy.app ]] \
  || ! grep -Fq "{vsn, \"$vsn\"}" ebin/imboy.app; then
  rebuild=1
fi

# 删除/重命名模块后必须刷新 .app，并清掉不再属于源码的旧 beam。
sources=$'\n'
while IFS= read -r source; do
  module="${source##*/}"
  sources+="${module%.erl}"$'\n'
done < <(find src -name '*.erl')
for beam in ebin/*.beam; do
  [[ -f "$beam" ]] || continue
  module="${beam##*/}"
  case "$sources" in
    *$'\n'"${module%.beam}"$'\n'*) ;;
    *) rebuild=1; break ;;
  esac
done
if [[ "$rebuild" -eq 1 ]]; then
  make clean-app
fi
# 随后的 make rel → relx-rel → app 已执行 beam-presence-guard，
# 不另起一次 make 或重复遍历整个应用的 BEAM。
