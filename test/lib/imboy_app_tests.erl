-module(imboy_app_tests).

-include_lib("eunit/include/eunit.hrl").

setup() ->
    Previous = {application:get_env(imboy, auto_migrate),
                application:get_env(imboy, journal_enabled),
                application:get_env(imboy_journal, storage_engine),
                application:get_env(imboy_journal, mode),
                application:get_env(imboy_journal, data_dir)},
    meck:new(imboy_migrate, [passthrough, no_link]),
    Previous.

cleanup({AutoMigrate, JournalEnabled, JournalStorageEngine, JournalMode, JournalDataDir}) ->
    meck:unload(imboy_migrate),
    restore_env(auto_migrate, AutoMigrate),
    restore_env(journal_enabled, JournalEnabled),
    restore_env(imboy_journal, storage_engine, JournalStorageEngine),
    restore_env(imboy_journal, mode, JournalMode),
    restore_env(imboy_journal, data_dir, JournalDataDir),
    ok.

restore_env(Key, undefined) -> application:unset_env(imboy, Key);
restore_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value).

restore_env(App, Key, undefined) -> application:unset_env(App, Key);
restore_env(App, Key, {ok, Value}) -> application:set_env(App, Key, Value).

auto_migrate_gate_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun enabled_runs_migration/0,
        fun disabled_skips_migration/0,
        fun invalid_config_fails_fast/0
    ]}.

enabled_runs_migration() ->
    application:set_env(imboy, auto_migrate, true),
    meck:expect(imboy_migrate, migrate, fun() -> ok end),
    ?assertEqual(ok, imboy_app:maybe_migrate()),
    ?assertEqual(1, meck:num_calls(imboy_migrate, migrate, [])).

disabled_skips_migration() ->
    application:set_env(imboy, auto_migrate, false),
    meck:expect(imboy_migrate, migrate, fun() -> ok end),
    ?assertEqual(ok, imboy_app:maybe_migrate()),
    ?assertEqual(0, meck:num_calls(imboy_migrate, migrate, [])).

invalid_config_fails_fast() ->
    application:set_env(imboy, auto_migrate, enabled),
    ?assertError(
        {invalid_config, auto_migrate, enabled},
        imboy_app:maybe_migrate()
    ).


journal_startup_gate_test_() ->
    {foreach, fun journal_setup/0, fun cleanup/1, [
        fun journal_disabled_by_default/0,
        fun journal_enabled_rejects_legacy_engine/0,
        fun journal_enabled_rejects_relative_data_dir/0,
        fun journal_invalid_flag_fails_fast/0
    ]}.

journal_setup() ->
    %% Fixture overrides must follow .app/sys.config loading, as in a release.
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok
    end,
    setup().

journal_disabled_by_default() ->
    application:unset_env(imboy, journal_enabled),
    ?assertEqual(ok, imboy_app:maybe_start_journal()).

journal_enabled_rejects_legacy_engine() ->
    application:set_env(imboy, journal_enabled, true),
    application:unset_env(imboy_journal, storage_engine),
    ?assertError(
        {invalid_config, journal_storage_engine, legacy},
        imboy_app:maybe_start_journal()
    ).

journal_enabled_rejects_relative_data_dir() ->
    application:set_env(imboy, journal_enabled, true),
    application:set_env(imboy_journal, storage_engine, wal),
    application:set_env(imboy_journal, mode, single),
    application:set_env(imboy_journal, data_dir, "data/imboy_journal"),
    ?assertError(
        {invalid_config, journal_data_dir_must_be_absolute, "data/imboy_journal"},
        imboy_app:maybe_start_journal()
    ).

journal_invalid_flag_fails_fast() ->
    application:set_env(imboy, journal_enabled, "yes"),
    ?assertError(
        {invalid_config, journal_enabled, "yes"},
        imboy_app:maybe_start_journal()
    ).

listener_bind_test_() ->
    {setup,
        fun() ->
            Saved = [
                {K, application:get_env(imboy, K)}
             || K <-
                    [listen_ip, cacertfile, certfile, keyfile]
            ],
            [
                application:set_env(imboy, K, "/synthetic.pem")
             || K <-
                    [cacertfile, certfile, keyfile]
            ],
            meck:new(cowboy, [passthrough, no_link]),
            meck:expect(cowboy, start_clear, fun(_, Opts, _) -> {ok, Opts} end),
            meck:expect(cowboy, start_tls, fun(_, Opts, _) -> {ok, Opts} end),
            Saved
        end,
        fun(Saved) ->
            meck:unload(cowboy),
            [
                case Previous of
                    undefined -> application:unset_env(imboy, K);
                    {ok, Value} -> application:set_env(imboy, K, Value)
                end
             || {K, Previous} <- Saved
            ]
        end,
        fun(_) ->
            [
                %% R0/D4：默认形态从裸 socket_opts list 升级为 map（ranch 级键
                %% 必须在 map 顶层——normalize_opts 只把 list 当 socket_opts），
                %% 并显式钉住 HTTP 阶段预算 1024×10
                {"default listener options pin the approved HTTP-phase budget", fun() ->
                    application:unset_env(imboy, listen_ip),
                    ?assertEqual(
                        {ok, #{
                            socket_opts => [{port, 19841}],
                            max_connections => 1024,
                            num_conns_sups => 10
                        }},
                        imboy_app:start_clear(#{}, 19841)
                    )
                end},
                {"HTTP and TLS both bind the configured loopback address", fun() ->
                    application:set_env(imboy, listen_ip, {127, 0, 0, 1}),
                    {ok, #{socket_opts := ClearSock}} = imboy_app:start_clear(#{}, 19841),
                    {ok, #{socket_opts := TlsSock}} = imboy_app:start_tls(#{}, 19842),
                    ?assertEqual({127, 0, 0, 1}, proplists:get_value(ip, ClearSock)),
                    ?assertEqual({127, 0, 0, 1}, proplists:get_value(ip, TlsSock)),
                    ?assertEqual(19842, proplists:get_value(port, TlsSock)),
                    ?assert(proplists:is_defined(certfile, TlsSock))
                end},
                {"invalid address fails before either listener is created", fun() ->
                    application:set_env(imboy, listen_ip, {127, 0, 0, 999}),
                    meck:reset(cowboy),
                    ?assertError(
                        {invalid_config, listen_ip, {127, 0, 0, 999}},
                        imboy_app:start_clear(#{}, 19841)
                    ),
                    ?assertError(
                        {invalid_config, listen_ip, {127, 0, 0, 999}},
                        imboy_app:start_tls(#{}, 19842)
                    ),
                    ?assertEqual(0, meck:num_calls(cowboy, start_clear, '_')),
                    ?assertEqual(0, meck:num_calls(cowboy, start_tls, '_'))
                end}
            ]
        end}.

%% ------------------------------------------------------------------
%% N-5 回归：jverification_rsa_priv_key_file 是**可选能力**（仅极光一键登录
%% 手机号解密使用，运行期本就 try/catch 降级），绝不能在 boot 期因文件缺失
%% badmatch 拖垮整节点 —— 旧实现 `{ok,P}=file:read_file` 正是如此。
%% 三态：空→复用 login 私钥；已配置可读→用自身；已配置不可读→告警+回退 login。
%% ------------------------------------------------------------------
ensure_rsa_keys_jv_test_() ->
    {setup, fun rsa_setup/0, fun rsa_cleanup/1, fun rsa_cases/1}.

rsa_cases(#{jv := Jv}) ->
    [
        {"jv 留空 → 复用 login 私钥", fun() ->
            ok = application:set_env(imboy, jverification_rsa_priv_key_file, ""),
            ?assertEqual(ok, imboy_app:ensure_rsa_keys()),
            ?assertEqual(
                {ok, <<"PRIVPEM">>},
                application:get_env(imboy, jverification_rsa_priv_key)
            )
        end},
        {"jv 已配置且可读 → 使用独立私钥", fun() ->
            ok = application:set_env(imboy, jverification_rsa_priv_key_file, Jv),
            ?assertEqual(ok, imboy_app:ensure_rsa_keys()),
            ?assertEqual(
                {ok, <<"JVPEM">>},
                application:get_env(imboy, jverification_rsa_priv_key)
            )
        end},
        {"jv 已配置但不可读 → 回退 login 私钥，绝不崩溃启动（N-5）", fun() ->
            ok = application:set_env(
                imboy,
                jverification_rsa_priv_key_file,
                "/tmp/imboy_definitely_missing_jv_priv.pem"
            ),
            ?assertEqual(ok, imboy_app:ensure_rsa_keys()),
            ?assertEqual(
                {ok, <<"PRIVPEM">>},
                application:get_env(imboy, jverification_rsa_priv_key)
            )
        end}
    ].

rsa_setup() ->
    Keys = [
        login_rsa_pub_key_file,
        login_rsa_priv_key_file,
        jverification_rsa_priv_key_file,
        login_rsa_pub_key,
        login_rsa_priv_key,
        jverification_rsa_priv_key
    ],
    Saved = [{K, application:get_env(imboy, K)} || K <- Keys],
    Dir = filename:join(
        "/tmp",
        "imboy_app_rsa_" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    ok = file:make_dir(Dir),
    Pub = filename:join(Dir, "login_pub.pem"),
    Priv = filename:join(Dir, "login_priv.pem"),
    Jv = filename:join(Dir, "jv_priv.pem"),
    %% ensure_rsa_keys/0 只做 read_file + set_env，不校验 PEM 结构 —— 用可辨识
    %% 的短字节串即可精确断言"取了哪一个"，避免测试里生成真实 RSA 密钥。
    ok = file:write_file(Pub, <<"PUBPEM">>),
    ok = file:write_file(Priv, <<"PRIVPEM">>),
    ok = file:write_file(Jv, <<"JVPEM">>),
    ok = application:set_env(imboy, login_rsa_pub_key_file, Pub),
    ok = application:set_env(imboy, login_rsa_priv_key_file, Priv),
    #{saved => Saved, dir => Dir, jv => Jv}.

rsa_cleanup(#{saved := Saved, dir := Dir}) ->
    [
        case V of
            undefined -> application:unset_env(imboy, K);
            {ok, Val} -> application:set_env(imboy, K, Val)
        end
     || {K, V} <- Saved
    ],
    _ = file:delete(filename:join(Dir, "login_pub.pem")),
    _ = file:delete(filename:join(Dir, "login_priv.pem")),
    _ = file:delete(filename:join(Dir, "jv_priv.pem")),
    _ = file:del_dir(Dir),
    ok.
