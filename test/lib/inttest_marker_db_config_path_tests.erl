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
    Base = filename:join(["/private/tmp", "inttest-marker-cfg"]),
    ok = filelib:ensure_dir(filename:join(Base, "x")),
    Sub = filename:join(Base, "d" ++ integer_to_list(erlang:unique_integer([positive, monotonic]))),
    ok = file:make_dir(Sub),
    Sub.
