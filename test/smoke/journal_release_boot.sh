#!/usr/bin/env bash
# Inspect the production boot instructions, then exercise the packaged callback
# and real Journal/Ra in a clean release VM with a private WAL.
set -euo pipefail
release="$(cd -- "${1:?usage: journal_release_boot.sh RELEASE_DIR}" && pwd)"
scratch="$(mktemp -d)"
trap 'rm -rf -- "$scratch"' EXIT
scratch="$(cd -- "$scratch" && pwd)"
export JOURNAL_SMOKE_DIR="$scratch/wal"
export VMARGS_PATH="$scratch/vm.args" RELX_CONFIG_PATH="$scratch/sys.config"
export ERL_CRASH_DUMP="$scratch/erl_crash.dump"

# Use a unique loopback node and exclude deployment sys.config / cookies.
printf '%s\n' "-name journal_release_$$@127.0.0.1" '-kernel inet_dist_use_interface {127,0,0,1}' '+S 2' '+A 2' > "$VMARGS_PATH"
printf '[].\n' > "$RELX_CONFIG_PATH"
read -r _ version < "$release/releases/start_erl.data" || test -n "${version:-}"
# relx uses start.boot on current OTP and a release-named boot on older OTP.
bootdir="$release/releases/$version"
export JOURNAL_SMOKE_BOOT="$bootdir/start.boot"
if [[ -f "$bootdir/imboy.boot" ]]; then JOURNAL_SMOKE_BOOT="$bootdir/imboy.boot"; fi

"$release/bin/imboy" console_clean -noshell -eval '
    {ok, Bin} = file:read_file(os:getenv("JOURNAL_SMOKE_BOOT")),
    {script, _, Instructions} = binary_to_term(Bin),
    Loads = [A || {apply, {application, load, [{application, A, _}]}} <- Instructions],
    Starts = [A || {apply, {application, start_boot, [A, _]}} <- Instructions],
    true = lists:member(imboy, Starts),
    Optional = [aten, gen_batch_server, seshat, ra, imboy_journal],
    lists:foreach(fun(A) ->
        true = lists:member(A, Loads),
        false = lists:member(A, Starts)
    end, Optional),
    ok = application:load(imboy),
    {ok, Required} = application:get_key(imboy, applications),
    [] = [A || A <- Optional, lists:member(A, Required)],

    Dir = os:getenv("JOURNAL_SMOKE_DIR"),
    ok = application:set_env(imboy_journal, data_dir, Dir, [{persistent, true}]),
    Idle = fun() ->
        Running = application:which_applications(),
        [] = [A || A <- Optional, lists:keymember(A, 1, Running)],
        undefined = whereis(ra_sup),
        undefined = whereis(imboy_journal_cluster),
        {error, enoent} = file:read_file_info(Dir)
    end,
    %% #145 gate contract: {imboy_journal, enabled} default false — startup
    %% short-circuits (no validation, no WAL dir), then explicit opt-in enables
    %% validation and start.
    ok = imboy_app:maybe_start_journal(),
    Idle(),

    ok = application:set_env(imboy_journal, enabled, true, [{persistent, true}]),
    ok = application:set_env(imboy_journal, mode, cluster, [{persistent, true}]),
    try imboy_app:maybe_start_journal() of
        _ -> error(invalid_cluster_accepted)
    catch error:{invalid_config, journal_cluster_members, [], undefined} -> ok
    end,
    Idle(),

    ok = application:set_env(imboy_journal, mode, single),
    ok = imboy_app:maybe_start_journal(),
    ok = imboy_app:maybe_start_journal(),
    %% journal main (7c9b4c4d) removed storage_engine from status (WAL-only):
    {ok, #{mode := single, data_dir := Dir}} =
        imboy_journal_cluster:status(),
    true = filelib:is_dir(filename:join(Dir, "ra")),
    %% journal main (7c9b4c4d) writes the wal-v1 storage format marker:
    {ok, <<"wal-v1">>} = file:read_file(filename:join(Dir, ".imboy_journal_storage_format")),
    ok = application:stop(imboy_journal),
    ok = application:stop(ra),
    io:format("PASS packaged Journal OTP startup and WAL~n"),
    halt(0).'
