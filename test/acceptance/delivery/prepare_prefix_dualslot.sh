#!/usr/bin/env bash
# Offline export only. No ref updates or workflow execution.
# 离线导出双槽探针，绑定两个已提交候选，不触发工作流。
set -euo pipefail
umask 077
cd "$(dirname "$0")/../../.."
helper=3486f6f8bb9260812c104ba3060ad91af0125c7d
blue=388807ff4b760d47eb42ace624fc7e3ba5089e61
green=3f4768caf660da50d886eed78813fe02e56b996d
out=${1:?usage: prepare_prefix_dualslot.sh NEW_ABSOLUTE_OUTPUT_DIRECTORY}
[[ $# == 1 && "$out" == /* ]] || exit 2
git diff --quiet "$blue" "$green" -- src
for rev in "$blue" "$green"; do
    git show "$rev:include/deps.mk" | grep '^dep_imboy_journal = .* d42b0928c64e9d2f778400c574891b42493c0c12$' >/dev/null
done
mkdir "$out"
mkdir "$out/probe"
lane=scripts/ci/pg30-v53
git archive "$helper" "$lane" .github/workflows/pg30-{x64-dualslot-rehearsal,v53-native-preflight}.yml |
    tar -xf - -C "$out/probe"
git archive "$blue" test/acceptance/delivery/pg30v52 | tar -xf - -C "$out/probe"
bt=$(git rev-parse "$blue^{tree}")
gt=$(git rev-parse "$green^{tree}")
printf '%s %s prod_%.9s@127.0.0.1\n%s %s prod_%.10s@127.0.0.1\n' \
    "$blue" "$bt" "$blue" "$green" "$gt" "$green" >"$out/slots.txt"
cd "$out/probe"
for file in "$lane/prepare_v53.py" "$lane/dualslot_x64.py" .github/workflows/pg30-x64-dualslot-rehearsal.yml; do
    sed -e "s/1334e93955c86e865aaf2f69363545864bda7555/$blue/g" \
        -e "s/e3252d499285fa972a1a3558e7ec9810fff7631e/$bt/g" \
        -e "s/6ea04775699d5cf07d79f57e8a3fdb0f2f10b2d2/$green/g" \
        -e "s/fa8db3253e4408ecb756f8e3ce7d78c33af19b07/$gt/g" \
        -e "s/1334e9395/${blue:0:9}/g" -e "s/6ea047756/${green:0:10}/g" \
        "$file" >"$file.new"
    mv "$file.new" "$file"
done
grep -Fx "BACKEND = \"$blue\"" "$lane/prepare_v53.py" >/dev/null
for name in "${blue:0:9}" "${green:0:10}"; do
    grep -F "prod_$name@127.0.0.1" "$lane/dualslot_x64.py" >/dev/null
    grep -F "(\"prod_$name\", str(ports[" "$lane/dualslot_x64.py" >/dev/null
done
# The fixture formerly repeated the first SHA digit. Both commits start with 3.
# Derive distinct synthetic manifests without changing any live verifier.
test_file="$lane/test_dualslot_x64.py"
sed -e '/^import asyncio$/a\
import hashlib
' -e 's/slot\["sha"\]\[0\] \* 64/hashlib.sha256(slot["sha"].encode()).hexdigest()/' \
    "$test_file" >"$test_file.new"
mv "$test_file.new" "$test_file"
cd "$out"
cat >run-native.sh <<'RUN'
#!/usr/bin/env bash
set -euo pipefail
umask 077
base=$(cd "$(dirname "$0")" && pwd -P)
[[ "$(uname -sm)" == 'Linux x86_64' && ! -e /.dockerenv && ! -e /run/.containerenv ]] ||
    { echo 'Requires an isolated native Linux x86_64 runner' >&2; exit 2; }
[[ $# == 7 && -z ${GITHUB_REF:-} && -z ${PG30_WIP398_SHA256:-} ]] ||
    { echo 'Usage: run-native.sh BLUE_CHECKOUT BLUE_RELEASE GREEN_RELEASE OWNED OTP PSQL NEW_OUT' >&2; exit 2; }
for arg in "$@"; do [[ "$arg" == /* ]] || exit 2; done
(cd "$base" && sha256sum --quiet -c SHA256SUMS)
mkdir "$7"
export RUNNER_TEMP="$7"
exec python3 -IB "$base/probe/scripts/ci/pg30-v53/dualslot_x64.py" \
    --repo "$1" --blue-release "$2" --green-release "$3" --owned "$4" \
    --otp "$5" --psql "$6" --out "$7"
RUN
chmod 700 run-native.sh
find probe slots.txt run-native.sh -type f -exec shasum -a 256 {} + >SHA256SUMS
