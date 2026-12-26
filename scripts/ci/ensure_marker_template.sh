#!/usr/bin/env bash
# Build or reuse the candidate template on an EUnit scratch PostgreSQL instance and
# print its binding "<system_identifier>:<digest12>" on stdout.
#
# Fail-safe contract:
#   * exit 0 with a well-formed binding on stdout when the template is ready (or when
#     the caller already supplied a non-empty IMBOY_EUNIT_MARKER_TEMPLATE);
#   * exit 0 with EMPTY stdout when prerequisites or template provisioning fail, so
#     callers fall back to fresh fixture provisioning instead of failing the gate;
#   * never prints an empty binding value for callers to export: opt-in fixtures treat
#     IMBOY_EUNIT_MARKER_TEMPLATE="" as invalid_candidate_template_binding.
#
# Usage: ensure_marker_template.sh <config-base-without-.config> [log-file] [make-bin]
set -uo pipefail

config_base=${1:-}
log_file=${2:-/tmp/imboy-marker-template.log}
make_bin=${3:-make}

if [ -z "$config_base" ] || [ ! -f "${config_base%.config}.config" ]; then
    echo "ensure_marker_template: config not found for '$config_base'" >&2
    exit 2
fi

SCRIPT_DIR=$(cd -- "$(dirname -- "$0")" >/dev/null 2>&1 && pwd -P)
REPO=$(cd -- "$SCRIPT_DIR/../.." && pwd -P)

if [ -n "${IMBOY_EUNIT_MARKER_TEMPLATE:-}" ]; then
    printf '%s\n' "$IMBOY_EUNIT_MARKER_TEMPLATE"
    exit 0
fi

config_abs_dir=$(cd -- "$(dirname -- "$config_base")" >/dev/null 2>&1 && pwd -P) || exit 0
config_name=$(basename -- "$config_base")
config_abs="${config_abs_dir}/${config_name%.config}"

if ! (cd "$REPO" && env IMBOYENV=local "$make_bin" -s deps quality-test-support) >>"$log_file" 2>&1; then
    echo "candidate template prerequisites failed; fixtures provision fresh (see $log_file)" >&2
    exit 0
fi

binding=$(
    cd "$REPO" &&
        EUNIT_CONFIG="$config_abs" ERL_CRASH_DUMP_BYTES=0 erl -noshell -boot no_dot_erlang \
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
end.' 2>>"$log_file"
) || binding=""

# Strip any trailing CR (defensive for non-Linux shells) and validate strictly.
binding=${binding%$'\r'}
if [[ "$binding" =~ ^[0-9]+:[0-9a-f]{12}$ ]]; then
    printf '%s\n' "$binding"
    exit 0
fi

echo "candidate template unavailable; fixtures provision fresh (see $log_file)" >&2
exit 0
