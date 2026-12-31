-module(imboy_app_tests).

-include_lib("eunit/include/eunit.hrl").
-export([quorum_cases/0]).

setup() ->
    Previous = {
        application:get_env(imboy, auto_migrate),
        application:get_env(imboy_journal, storage_engine),
        application:get_env(imboy_journal, mode),
        application:get_env(imboy_journal, data_dir),
        application:get_env(imboy_journal, enabled)
    },
    meck:new(imboy_migrate, [passthrough, no_link]),
    Previous.

cleanup({AutoMigrate, JournalStorageEngine, JournalMode, JournalDataDir, JournalEnabled}) ->
    meck:unload(imboy_migrate),
    restore_env(auto_migrate, AutoMigrate),
    restore_env(imboy_journal, storage_engine, JournalStorageEngine),
    restore_env(imboy_journal, mode, JournalMode),
    restore_env(imboy_journal, data_dir, JournalDataDir),
    restore_env(imboy_journal, enabled, JournalEnabled),
    ok.

restore_env(Key, undefined) -> application:unset_env(imboy, Key);
restore_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value).

restore_env(App, Key, undefined) -> application:unset_env(App, Key);
restore_env(App, Key, {ok, Value}) -> application:set_env(App, Key, Value).

journal_startup_config_test_() ->
    {foreach, fun journal_setup/0, fun cleanup/1, [
        fun journal_storage_engine_key_is_inert/0,
        fun journal_rejects_relative_data_dir/0
    ]}.

journal_setup() ->
    %% Fixture overrides follow .app/sys.config loading, as in a release.
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok
    end,
    setup().

journal_storage_engine_key_is_inert() ->
    application:set_env(imboy_journal, storage_engine, legacy),
    application:set_env(imboy_journal, mode, single),
    application:set_env(imboy_journal, data_dir, "/private/tmp/imboy-journal-validation"),
    ?assertEqual(ok, imboy_journal_boot:validate_journal_runtime_config()).

journal_rejects_relative_data_dir() ->
    application:set_env(imboy_journal, enabled, false),
    application:set_env(imboy_journal, mode, single),
    application:set_env(imboy_journal, data_dir, "data/imboy_journal"),
    ?assertError(
        {invalid_config, journal_data_dir_must_be_absolute, "data/imboy_journal"},
        imboy_journal_boot:start_journal()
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
            ?assertEqual(ok, imboy_secret_policy:ensure_rsa_keys()),
            ?assertEqual(
                {ok, <<"PRIVPEM">>},
                application:get_env(imboy, jverification_rsa_priv_key)
            )
        end},
        {"jv 已配置且可读 → 使用独立私钥", fun() ->
            ok = application:set_env(imboy, jverification_rsa_priv_key_file, Jv),
            ?assertEqual(ok, imboy_secret_policy:ensure_rsa_keys()),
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
            ?assertEqual(ok, imboy_secret_policy:ensure_rsa_keys()),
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
        imboy_eunit_tmp:root(),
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

%% Keep the route and Ra mocks off the suite node, including on test failure.
journal_quorum_readiness_test_() ->
    {timeout, 30, fun() ->
        Paths = [filename:dirname(code:which(M)) || M <- [?MODULE, imboy_journal_boot, meck, ra]],
        {ok, Peer, _} = peer:start_link(#{
            connection => standard_io,
            args => ["+S", "2", "-pa" | Paths]
        }),
        try
            ok = peer:call(Peer, ?MODULE, quorum_cases, [], 15000)
        after
            peer:stop(Peer)
        end
    end}.

quorum_cases() ->
    Leader = {imboy_journal, node()},
    Other = {imboy_journal, peer2},
    Members = [Leader, Other, {imboy_journal, peer3}],
    application:set_env(imboy_journal, mode, cluster),
    meck:new([msg_journal_route_dispatch, ra], [passthrough]),
    meck:expect(msg_journal_route_dispatch, mode, fun() -> local end),
    mock_members(Members, Leader),
    mock_quorum(Leader, {timeout, Leader}),
    ?assertNot(imboy_journal_boot:journal_ready()),
    mock_quorum(Leader, {ok, true, Other}),
    ?assertNot(imboy_journal_boot:journal_ready()),
    mock_quorum(Leader, {ok, true, Leader}),
    ?assert(imboy_journal_boot:journal_ready()),
    mock_members([Other], Leader),
    ?assertNot(imboy_journal_boot:journal_ready()),
    mock_members(Members, Leader),
    meck:expect(ra, consistent_query, fun(_, _, _) -> exit(noproc) end),
    ?assertNot(imboy_journal_boot:journal_ready()),
    application:set_env(imboy_journal, mode, single),
    ?assert(imboy_journal_boot:journal_ready()),
    application:set_env(imboy_journal, mode, cluster),
    meck:expect(msg_journal_route_dispatch, mode, fun() -> remote end),
    ?assert(imboy_journal_boot:journal_ready()),
    ok.

mock_members(Members, Leader) ->
    meck:expect(msg_journal_route_dispatch, dispatch, fun(health, []) ->
        {ok, Members, Leader}
    end).

mock_quorum(Leader, Reply) ->
    meck:expect(ra, consistent_query, fun(Server, {maps, is_key, [name]}, 1000) when
        Server =:= Leader
    ->
        Reply
    end).
