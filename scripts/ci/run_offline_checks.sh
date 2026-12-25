#!/usr/bin/env bash
# Reuse upstream regression tests; no real Docker or network deployment.
set -euo pipefail
_find_package_root() {
    local dir
    dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)" || return 1
    while [[ "$dir" != "/" ]]; do
        if [[ -f "$dir/deploy/preflight.sh" && -f "$dir/scripts/checks/release/check_delivery.sh" ]]; then
            printf '%s\n' "$dir"
            return 0
        fi
        dir="$(dirname "$dir")"
    done
    return 1
}
ROOT="$(_find_package_root)" || { echo '[FAIL] 无法定位交付包根目录' >&2; exit 1; }
cd "$ROOT"
bash scripts/checks/release/check_delivery.sh
bash test/scripts/imboy/install_one_click_test.sh
bash deploy/preflight.sh --self-test
printf '\n[PASS] 离线测试结束；真实服务器验收仍须另行执行。\n'
