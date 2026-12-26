-module(inttest_marker_db_config_path_tests).

-include_lib("eunit/include/eunit.hrl").

%% Regression coverage for template-clone worker config resolution when the
%% -config argument omits `.config` (Makefile `patsubst`) or is relative
%% (quality.mk `eunit-local` relay config), paired with IMBOY_TEST_CONFIG.

canonical_config_from_make_eunit_config_test() ->
    Dir = temp_dir(),
    File = filename:join(Dir, "owned.config"),
    ok = file:write_file(File, "[].\n"),
    try
        NoExt = filename:rootname(File, ".config"),
        ?assertEqual({ok, File}, inttest_marker_db:worker_config_file(NoExt, File)),
        ?assertEqual({ok, File}, inttest_marker_db:worker_config_file(File, File)),
        ?assertEqual({ok, File}, inttest_marker_db:worker_config_file(File, NoExt))
    after
        file:delete(File),
        file:del_dir(Dir)
    end.

canonical_config_from_relative_eunit_local_test() ->
    Dir = temp_dir(),
    Cwd0 = element(2, file:get_cwd()),
    File = filename:join(Dir, "sys.eunit-relay.4242.config"),
    ok = file:write_file(File, "[].\n"),
    RelDir = filename:join(Dir, "relcwd"),
    ok = file:make_dir(RelDir),
    ok = file:set_cwd(Dir),
    try
        ?assertEqual(
            {ok, File},
            inttest_marker_db:worker_config_file("sys.eunit-relay.4242", File)
        ),
        ?assertEqual(
            {ok, File},
            inttest_marker_db:worker_config_file("sys.eunit-relay.4242.config", File)
        )
    after
        ok = file:set_cwd(Cwd0),
        file:delete(File),
        file:del_dir(RelDir),
        file:del_dir(Dir)
    end.

canonical_config_refuses_mismatch_or_missing_test() ->
    Dir = temp_dir(),
    A = filename:join(Dir, "a.config"),
    B = filename:join(Dir, "b.config"),
    ok = file:write_file(A, "[].\n"),
    ok = file:write_file(B, "[].\n"),
    try
        ?assertEqual(error, inttest_marker_db:worker_config_file(A, B)),
        ?assertEqual(
            error,
            inttest_marker_db:worker_config_file(
                filename:join(Dir, "missing"), filename:join(Dir, "missing.config")
            )
        ),
        ?assertEqual(error, inttest_marker_db:worker_config_file(A, false)),
        ?assertEqual(error, inttest_marker_db:worker_config_file(false, A)),
        ?assertEqual(error, inttest_marker_db:worker_config_file("", A))
    after
        file:delete(A),
        file:delete(B),
        file:del_dir(Dir)
    end.

clone_server_accepts_extensionless_make_config_test() ->
    Dir = temp_dir(),
    File = filename:join(Dir, "worker-owned.config"),
    Args = #{
        host => "127.0.0.1",
        port => 51422,
        username => "marker_fixture_user",
        password => "synthetic_fixture_password",
        database => "tpl_bench_lane0"
    },
    Config = [{imboy, [{pg_conf, #{start_mfa => {epgsql, connect, [Args]}}}]}],
    ok = file:write_file(File, io_lib:format("~tp.~n", [Config]), [exclusive]),
    Extra = #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
    try
        ?assertEqual(
            (maps:remove(database, Args))#{maint_db => <<"postgres">>, connect_extra => Extra},
            inttest_marker_db:clone_server(
                {ok, [[filename:rootname(File, ".config")]]}, File, Extra
            )
        )
    after
        file:delete(File),
        file:del_dir(Dir)
    end.

temp_dir() ->
    %% /tmp exists on both macOS (symlink to /private/tmp) and Linux runners;
    %% hardcoding /private/tmp broke all 9 cases on the nightly Linux runner.
    %% Resolve the symlink so filename:absname/1 agrees with file:get_cwd/0.
    Base = filename:join([canonical_tmp(), "inttest-marker-cfg"]),
    ok = filelib:ensure_dir(filename:join(Base, "x")),
    Sub = filename:join(Base, "d" ++ integer_to_list(erlang:unique_integer([positive, monotonic]))),
    ok = file:make_dir(Sub),
    Sub.

canonical_tmp() ->
    case file:read_link("/tmp") of
        {ok, Target} -> filename:absname(Target, "/");
        {error, _} -> "/tmp"
    end.

canonical_config_both_extensionless_test() ->
    Dir = temp_dir(),
    File = filename:join(Dir, "w0.config"),
    Plain = filename:rootname(File, ".config"),
    ok = file:write_file(File, "[].\n"),
    ok = file:write_file(Plain, "[].\n"),
    try
        ?assertEqual({ok, File}, inttest_marker_db:worker_config_file(Plain, Plain))
    after
        file:delete(File),
        file:delete(Plain),
        file:del_dir(Dir)
    end.

clone_server_still_refuses_non_loopback_test() ->
    Dir = temp_dir(),
    File = filename:join(Dir, "remote.config"),
    Args = #{
        host => "10.0.0.7",
        port => 5432,
        username => "marker_fixture_user",
        password => "synthetic_fixture_password",
        database => "remote_db"
    },
    Config = [{imboy, [{pg_conf, #{start_mfa => {epgsql, connect, [Args]}}}]}],
    ok = file:write_file(File, io_lib:format("~tp.~n", [Config]), [exclusive]),
    try
        ?assertError(
            invalid_candidate_template_worker_config,
            inttest_marker_db:clone_server({ok, [[File]]}, File, #{})
        )
    after
        file:delete(File),
        file:del_dir(Dir)
    end.

resolve_plan_server_uses_clone_when_config_matches_test() ->
    Dir = temp_dir(),
    File = filename:join(Dir, "match.config"),
    ok = write_loopback_config(File, "127.0.0.1"),
    Plan = {clone, <<"7722406834813968428">>, <<"abcdef012345">>},
    try
        with_fallback_pg_env(fun() ->
            {GotPlan, Server} =
                inttest_marker_db:resolve_plan_server(
                    Plan, <<"CLONEFB">>, #{}, {ok, [[File]]}, File
                ),
            ?assertEqual(Plan, GotPlan),
            ?assertEqual("127.0.0.1", maps:get(host, Server)),
            ?assertEqual(64399, maps:get(port, Server))
        end)
    after
        file:delete(File),
        file:del_dir(Dir)
    end.

resolve_plan_server_falls_back_to_fresh_without_matching_worker_config_test() ->
    Dir = temp_dir(),
    File = filename:join(Dir, "match.config"),
    Other = filename:join(Dir, "other.config"),
    ok = write_loopback_config(File, "127.0.0.1"),
    ok = write_loopback_config(Other, "127.0.0.1"),
    Plan = {clone, <<"7722406834813968428">>, <<"abcdef012345">>},
    try
        with_fallback_pg_env(fun() ->
            {Fresh1, S1} =
                inttest_marker_db:resolve_plan_server(Plan, <<"CLONEFB">>, #{}, error, File),
            {Fresh2, S2} =
                inttest_marker_db:resolve_plan_server(
                    Plan, <<"CLONEFB">>, #{}, {ok, [[File]]}, undefined
                ),
            {Fresh3, _S3} = inttest_marker_db:resolve_plan_server(
                Plan, <<"CLONEFB">>, #{}, {ok, [[File]]}, Other
            ),
            ?assertEqual(fresh, Fresh1),
            ?assertEqual(fresh, Fresh2),
            ?assertEqual(fresh, Fresh3),
            ?assertEqual(64399, maps:get(port, S1)),
            ?assertEqual(64399, maps:get(port, S2))
        end)
    after
        file:delete(File),
        file:delete(Other),
        file:del_dir(Dir)
    end.

resolve_plan_server_keeps_non_loopback_clone_refusal_fail_closed_test() ->
    Dir = temp_dir(),
    File = filename:join(Dir, "remote.config"),
    ok = write_loopback_config(File, "10.0.0.9"),
    Plan = {clone, <<"7722406834813968428">>, <<"abcdef012345">>},
    try
        with_fallback_pg_env(fun() ->
            ?assertError(
                invalid_candidate_template_worker_config,
                inttest_marker_db:resolve_plan_server(
                    Plan, <<"CLONEFB">>, #{}, {ok, [[File]]}, File
                )
            )
        end)
    after
        file:delete(File),
        file:del_dir(Dir)
    end.

write_loopback_config(File, Host) ->
    Args = #{
        host => Host,
        port => 64399,
        username => "marker_fixture_user",
        password => "synthetic_fixture_password",
        database => "postgres"
    },
    Config = [{imboy, [{pg_conf, #{start_mfa => {epgsql, connect, [Args]}}}]}],
    ok = file:write_file(File, io_lib:format("~tp.~n", [Config]), [exclusive]).

with_fallback_pg_env(Fun) ->
    Keys = [
        {"CLONEFB_PG_HOST", "127.0.0.1"},
        {"CLONEFB_PG_PORT", "64399"},
        {"CLONEFB_PG_USER", "clonefb_user"},
        {"CLONEFB_PG_PASSWORD", "clonefb_pass"}
    ],
    Saved = [{K, os:getenv(K)} || {K, _} <- Keys],
    SavedPgConf = application:get_env(imboy, pg_conf),
    PgOpts = #{
        host => "127.0.0.1",
        port => 64399,
        username => "clonefb_user",
        password => "clonefb_pass",
        database => "postgres"
    },
    ok = application:set_env(imboy, pg_conf, #{start_mfa => {epgsql, connect, [PgOpts]}}),
    lists:foreach(fun({K, V}) -> true = os:putenv(K, V) end, Keys),
    try
        Fun()
    after
        case SavedPgConf of
            {ok, Prev} -> ok = application:set_env(imboy, pg_conf, Prev);
            undefined -> application:unset_env(imboy, pg_conf)
        end,
        lists:foreach(
            fun
                ({K, false}) -> true = os:unsetenv(K);
                ({K, V}) -> true = os:putenv(K, V)
            end,
            Saved
        )
    end.
