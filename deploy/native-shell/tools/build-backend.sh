#!/usr/bin/env bash
# Build a native relx artifact from an immutable commit or a separately pinned PG30 WIP snapshot.
# The source checkout is read-only. All writes occur in a new output directory.
set -Eeuo pipefail
umask 077
TOOLS_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
# shellcheck source=lib-payload.sh
. "$TOOLS_DIR/lib-payload.sh"

usage() {
  cat <<'EOF'
用法:
  bash tools/build-backend.sh --repo /abs/path/imboy \
    --sha cb95fa72f9bc617d0f30ddd6b98da51f39cfd2af --out /abs/path/new-build [--jobs 4]

  bash tools/build-backend.sh --wip-tar /abs/candidate.tar --wip-sha256 TRUSTED_DIGEST --out /abs/new
正式双槽 WIP 另需 --pro-manifest-sha256 指定已审核的产品特性清单摘要。
WIP 仅限技术验收，摘要必须来自独立可信的冻结记录，禁止按提交封包。

发布方在目标同发行版/架构的 Linux 主机运行；需事先装好 Erlang/OTP 29、
Git、GNU make、编译工具、curl、jq、file、binutils 等依赖。
不运行 Python 或容器、不修改源仓，不启动应用或连接数据库。
会在新 out/work/imboy 内构建，输出 out/backend（含 ERTS、CLI、构建收据）。
首次构建按固定源码 include/deps.mk 拉取依赖；网络/代理由发布方准备。
工作目录名固定为 imboy，避免 relx 的 app_not_found。
失败保留构建目录和日志；重新运行须选择新的 --out，不清理已有目录。
EOF
}

repo='' sha='' out='' jobs=2 wip='' expected='' profile=phase1_delivery pro_sha=''
make_args=()
while (($#)); do
  case "$1" in
    --repo|--sha|--out|--jobs|--wip-tar|--wip-sha256)
      (($# >= 2)) || payload_die "选项缺参数: $1"
      case "$1" in --wip-tar) wip=$2;; --wip-sha256) expected=$2;; --repo) repo=$2;; --sha) sha=$2;; --out) out=$2;; --jobs) jobs=$2;; esac
      shift 2 ;;
    --pro-manifest-sha256)
      [[ $# -ge 2 && -z $pro_sha && $2 =~ ^[0-9a-f]{64}$ ]] || payload_die 'Pro 清单摘要缺失、重复或格式错误'
      pro_sha=$2
      profile=pro
      shift 2 ;;
    --help|-h) usage; exit 0 ;;
    *) payload_die "未知参数: $1" ;;
  esac
done
[[ -z $pro_sha || -n $wip ]] || payload_die 'Pro 清单仅限正式双槽 WIP'
[[ -n $out ]] || { usage >&2; exit 2; }
if [[ -n $wip || -n $expected ]]; then
  [[ -z $repo && -z $sha && -f $wip && ! -L $wip && $expected =~ ^[0-9a-f]{64}$ ]] ||
    payload_die 'WIP 需要独立 SHA256、常规归档文件，不能与提交模式混用'
else
  [[ -n $repo && $sha =~ ^[0-9a-f]{40}$ ]] || payload_die '需要源仓及完整 commit SHA'
fi
[[ $jobs =~ ^[1-9][0-9]?$ ]] || payload_die '--jobs 必须为 1..99'
for cmd in bash git make erl erlc tar cp sed awk grep find sort sha256sum realpath readlink file ldd jq curl cmp install cut; do payload_need "$cmd"; done
payload_os
out=$(realpath -m -- "$out")
payload_safe_path "$out"
[[ ! -e $out && ! -L $out ]] || payload_die "输出目录已存在，拒绝覆盖: $out"
if [[ -z $wip ]]; then
  repo=$(payload_absolute_existing "$repo")
  payload_safe_path "$repo"
  [[ $out != "$repo" && $out != "$repo"/* ]] || payload_die '输出不能放在源仓内'
  [[ $(git -C "$repo" rev-parse --verify "$sha^{commit}") == "$sha" ]] || payload_die '本地仓找不到指定 commit'
fi
otp=$(erl -noshell -eval 'io:format("~s", [erlang:system_info(otp_release)]), halt().' 2>/dev/null)
[[ $otp == 29 ]] || payload_die "需要 OTP 29；实际 $otp"
otp_root=$(erl -noshell -eval 'io:format("~s", [code:root_dir()]), halt().' 2>/dev/null)
[[ -f $otp_root/releases/29/OTP_VERSION ]] || payload_die 'OTP安装缺少精确版本文件'
otp_version=$(tr -d '\r\n' < "$otp_root/releases/29/OTP_VERSION")
erts_version=$(erl -noshell -eval 'io:format("~s", [erlang:system_info(version)]), halt().' 2>/dev/null)
[[ $otp_version == 29.2.1 && $erts_version == 17.1.4 ]] || payload_die "需要 OTP 29.2.1 / ERTS 17.1.4；实际 OTP $otp_version / ERTS $erts_version"

mkdir -p -- "$(dirname "$out")"
mkdir -- "$out"
mkdir -p -- "$out/work/imboy" "$out/no-interpreters"
report_failure() {
  local rc=$?
  if ((rc)); then
    printf '构建失败（退出码 %s），已保留 %s；未修改源仓。\n' "$rc" "$out" >&2
  fi
}
trap report_failure EXIT
if [[ -n $wip ]]; then
  [[ $PAYLOAD_OS_ID == ubuntu && $PAYLOAD_OS_VERSION_ID == 24.04 ]] || payload_die 'PG30 WIP 需要 Ubuntu 24.04'
  cp -- "$wip" "$out/input.tar"
  (cd "$out" && printf '%s  input.tar\n' "$expected" | sha256sum -c -)
  tar --no-same-owner -xf "$out/input.tar" -C "$out/work"
  (cd "$out/work" && sha256sum --quiet -c INPUTS.sha256)
  [[ ! -e $out/work/imboy/deps ]] || payload_die 'WIP 禁止预置依赖'
  make_args+=("dep_imboy_journal=cp $out/work/journal")
else
  git -C "$repo" archive --format=tar "$sha" | tar -xf - -C "$out/work/imboy"
fi
build_dir=$out/work/imboy
version=$(tr -d '\r\n' < "$build_dir/VERSION")
[[ $version =~ ^[A-Za-z0-9][A-Za-z0-9._-]{0,79}$ ]] || payload_die 'VERSION 非法'
grep -Fq "{release, {imboy, \"$version\"}" "$build_dir/relx.config" || payload_die 'VERSION 与 relx.config 不一致；不要假设 RELX_REL_VSN 能覆盖'
grep -Eq '^\{dev_mode,[[:space:]]*false\}\.' "$build_dir/relx.config" || payload_die 'relx 必须 dev_mode=false'
grep -Eq '^\{include_erts,[[:space:]]*true\}\.' "$build_dir/relx.config" || payload_die 'relx 必须 include_erts=true'
migration_head=398
if [[ $profile == pro ]]; then migration_head=411; fi
  if [[ $profile == pro ]]; then
    for side in up down; do
      [[ -f "$build_dir/priv/migrations/00000411_msg_journal_projector_owner.$side.sql" &&
         ! -e "$build_dir/priv/migrations/00000398_msg_journal_projector_owner.$side.sql" ]] ||
        payload_die '正式 Pro 需要迁移 411'
    done
  fi
manifest=$build_dir/config/product-feature-manifest.json
[[ $(jq -er .profile "$manifest") == "$profile" ]] || payload_die '产品编译档不匹配'
grep -Fq "<<\"$profile\">>" "$build_dir/include/generated/imboy_product_features.hrl" || payload_die '编译档与已生成 Erlang 特性头不一致'
if [[ -n $pro_sha ]]; then
  printf '%s  %s\n' "$pro_sha" "$manifest" | sha256sum --quiet -c -
  jq -e '.selected_features | index("rtc") != null' "$manifest" >/dev/null || payload_die '正式 Pro 必须启用 RTC'
fi
cp "$build_dir/config/sys.config.example" "$build_dir/config/sys.config"

# These guards make forbidden transitive calls fail instead of silently adding
# an interpreter/container prerequisite. No upstream gate is disabled.
for forbidden in python python2 python3 docker docker-compose; do
  cat > "$out/no-interpreters/$forbidden" <<'EOF'
#!/usr/bin/env bash
printf '发布构建拒绝调用禁止的解释器/容器工具: %s\n' "${0##*/}" >&2
exit 91
EOF
  chmod 755 "$out/no-interpreters/$forbidden"
done

# Use include/deps.mk and erlang.mk's rebar compatibility path, as Docker/CI do.
# erlang_pay is now pinned to its canonical GitHub release; no Gitee bootstrap.

printf '构建固定输入 %s，版本 %s；日志保存在新输出目录。\n' "${expected:-$sha}" "$version"
(
  cd "$build_dir"
  export PATH="$out/no-interpreters:$PATH"
  # This archived tree contains only the public example, never local config.
  unset IMBOYENV
  make -j "$jobs" rel RELX_TAR=0 "${make_args[@]}"
) > "$out/build.log" 2>&1 || payload_die "make rel 失败；查阅 $out/build.log（分享前脱敏）"

[[ -x $build_dir/_rel/imboy/bin/imboy ]] || payload_die '构建没有生成 bin/imboy'
payload_check_tree "$build_dir/_rel/imboy"
mkdir -p "$out/backend"
# Relx dev_mode=false should be self-contained. Expand only checked internal
# links so every delivered byte is directly covered by the hash manifest.
cp -aL "$build_dir/_rel/imboy/." "$out/backend/"
backend=$out/backend
cmp -s "$build_dir/config/sys.config.example" "$backend/releases/$version/sys.config" || payload_die 'release sys.config 不等于无秘密模板，拒绝出包'
cmp -s "$build_dir/config/vm.args" "$backend/releases/$version/vm.args" || payload_die 'release vm.args 与源码模板不一致'
[[ -d $backend/lib/imboy-$version/priv/migrations ]] || payload_die 'release 缺少 priv/migrations'
install -m 755 "$build_dir/scripts/imboy_ctl" "$backend/bin/imboy_ctl"
mkdir -p "$backend/delivery-build"
cp "$build_dir/config/product-feature-manifest.json" "$backend/delivery-build/product-feature-manifest.json"
cp "$build_dir/include/generated/imboy_product_features.hrl" "$backend/delivery-build/imboy_product_features.hrl"
cp "$build_dir/LICENSE" "$backend/delivery-build/LICENSE"
if [[ -n $wip ]]; then
  (cd "$out/work" && sha256sum --quiet -c INPUTS.sha256)
  # erlang.mk normalizes the application descriptor during rebar autopatching.
  diff -r -x imboy_journal.app.src "$out/work/journal/src" "$build_dir/deps/imboy_journal/src"
  diff -r "$build_dir/priv/migrations" "$backend/lib/imboy-$version/priv/migrations"
  cp "$out/work/BASES" "$backend/delivery-build/source.txt"
  identity=$(printf 'BUILD_FORMAT=PG30_WIP_%s\nWIP_SHA256=%s' "$migration_head" "$expected")
else
  git -C "$repo" show -s --format='%H%n%cs%n%s' "$sha" > "$backend/delivery-build/source.txt"
  identity=$(printf 'BUILD_FORMAT=1\nSOURCE_SHA=%s' "$sha")
fi
for dep in "$build_dir"/deps/*; do
  [[ -d $dep ]] || continue
  if [[ -n $wip && ${dep##*/} == imboy_journal ]]; then
    printf 'imboy_journal\twip-archive-sha256:%s\n' "$expected"
  elif [[ -d $dep/.git || -f $dep/.git ]]; then
    printf '%s\t%s\n' "${dep##*/}" "$(git -C "$dep" rev-parse HEAD)"
  else
    printf '%s\thex-or-transitive-content-pinned-by-BUILD_FILES\n' "${dep##*/}"
  fi
done > "$backend/delivery-build/dependency-commits.tsv"
cat > "$backend/delivery-build/build.env" <<EOF
$identity
BACKEND_VERSION=$version
OS_ID=$PAYLOAD_OS_ID
OS_VERSION_ID=$PAYLOAD_OS_VERSION_ID
ARCH=$PAYLOAD_ARCH
OTP_RELEASE=$otp
OTP_VERSION=$otp_version
ERTS_VERSION=$erts_version
PRODUCT_PROFILE=$profile
BUILD_TEST_STATUS=NOT_RUN
EOF
payload_check_tree "$backend"
payload_check_dynamic_libraries "$backend"
erts_bins=("$backend"/erts-*/bin/erlexec)
[[ ${#erts_bins[@]} == 1 && -x ${erts_bins[0]} ]] || payload_die 'ERTS 缺失或存在多个版本'
erts_bindir=$(dirname "${erts_bins[0]}")
env ROOTDIR="$backend" BINDIR="$erts_bindir" EMU=beam PROGNAME=erl \
  "${erts_bins[0]}" -version > "$backend/delivery-build/erts-version.txt" 2>&1
payload_normalize_permissions "$backend"
payload_hash_tree "$backend" BUILD_FILES.sha256
payload_verify_hashes "$backend" BUILD_FILES.sha256
payload_check_permissions "$backend"
if [[ -n $wip ]]; then
  sha256sum "$backend/BUILD_FILES.sha256"
  printf 'WIP 构建完成，须由 wip398.py verify 验证，禁止作为提交版封包。\n'
  exit 0
fi
printf '原生后端构建完成: %s\n未运行真实数据库/业务/干净机验收。下一步用 prepare-payload.sh 封包。\n' "$backend"
