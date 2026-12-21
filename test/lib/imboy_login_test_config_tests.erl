-module(imboy_login_test_config_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").

profile_test_() ->
    {timeout, 30, fun isolated/0}.

isolated() ->
    Root = filename:join(
        "/tmp", "imboy-login-" ++ binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(10)))
    ),
    ok = file:make_dir(Root),
    ok = file:change_mode(Root, 8#700),
    File = filename:join(Root, "login.config"),
    Keys = [
        login_test_profile,
        login_rsa_pub_key_file,
        login_rsa_priv_key_file,
        login_rsa_priv_key,
        login_rsa_pub_key,
        jverification_rsa_priv_key_file,
        jverification_rsa_priv_key,
        alipay_private_key,
        alipay_app_id
    ],
    Saved = [{K, application:get_env(imboy, K)} || K <- Keys],
    Env = [{K, os:getenv(K)} || K <- ["IMBOYENV", "IMBOY_LOGIN_TEST_CONFIG"]],
    try
        os:putenv("IMBOY_LOGIN_TEST_CONFIG", File),
        os:putenv("IMBOYENV", "prod"),
        ?assertError(login_test_config_requires_test, imboy_login_test_config:load()),
        os:putenv("IMBOYENV", "test"),
        ?assertError(invalid_login_test_config, imboy_login_test_config:load()),
        {ok, [Base]} = file:consult("config/login-test.config.example"),
        validate_profile(File, Base),
        Key = public_key:generate_key({rsa, 2048, 65537}),
        Pem = public_key:pem_encode([public_key:pem_entry_encode('RSAPrivateKey', Key)]),
        Path = filename:join(Root, "test.pem"),
        ok = file:write_file(Path, Pem),
        ok = file:change_mode(Path, 8#600),
        check_dev_key(Root, Path, Pem),
        local_login(File, Base, list_to_binary(Path), Key)
    after
        lists:foreach(
            fun
                ({K, undefined}) -> application:unset_env(imboy, K);
                ({K, {ok, V}}) -> application:set_env(imboy, K, V)
            end,
            Saved
        ),
        lists:foreach(
            fun
                ({K, false}) -> os:unsetenv(K);
                ({K, V}) -> os:putenv(K, V)
            end,
            Env
        ),
        file:del_dir_r(Root)
    end.

load(File, Config) ->
    ok = file:write_file(File, io_lib:format("~p.~n", [Config])),
    ok = file:change_mode(File, 8#600),
    imboy_login_test_config:load().

validate_profile(File, Base) ->
    lists:foreach(fun(Bad) -> ?assertError(invalid_login_test_config, load(File, Bad)) end, [
        maps:remove(jverification_url, Base),
        Base#{jverification_url => <<"http://127.0.0.1:1234@invalid.test/">>},
        Base#{wechat_mini_jscode_url => <<"http://127.0.0.1:65536/">>},
        Base#{alipay_login_gateway_url => <<"https://openapi.alipay.com/gateway.do">>},
        Base#{jverification_rsa_priv_key_file => <<"relative.pem">>}
    ]),
    ok = load(File, Base#{
        alipay_login_gateway_url => <<"https://openapi-sandbox.dl.alipaydev.com/gateway.do">>
    }),
    ok = file:change_mode(File, 8#644),
    ?assertError(invalid_login_test_config, imboy_login_test_config:load()),
    ok = load(File, Base),
    application:set_env(imboy, alipay_app_id, <<"unused">>),
    application:set_env(imboy, alipay_private_key, <<"unused">>),
    ?assertEqual({error, <<"支付宝登录未配置凭据"/utf8>>}, passport_logic:alipay_login(<<"code">>, #{})),
    ?assertMatch({error, _}, imboy_sms:jverification(<<"token">>)),
    ?assertMatch(
        {error, provider_unconfigured},
        wechat_mini_auth_logic:wechat_mini_login(#{code => <<"valid-code">>})
    ).

check_dev_key(Root, Path, Pem) ->
    App = filename:join(Root, "imboy-0"),
    Dir = filename:join(App, "ebin"),
    ok = filelib:ensure_dir(filename:join(Dir, ".keep")),
    true = code:add_patha(Dir),
    try
        ?assertEqual(filename:join(App, "priv"), code:priv_dir(imboy)),
        application:set_env(imboy, login_rsa_pub_key_file, ""),
        application:set_env(imboy, login_rsa_priv_key_file, ""),
        application:set_env(imboy, jverification_rsa_priv_key_file, Path),
        ok = imboy_secret_policy:ensure_rsa_keys(),
        ?assert(application:get_env(imboy, jverification_rsa_priv_key) =:= {ok, Pem}),
        ?assert(application:get_env(imboy, login_rsa_priv_key) =/= {ok, Pem})
    after
        code:del_path(Dir)
    end.

local_login(File, Base, Path, Key) ->
    {ok, _} = application:ensure_all_started(inets),
    {ok, S} = gen_tcp:listen(0, [binary, {active, false}, {ip, {127, 0, 0, 1}}]),
    {ok, {_, Port}} = inet:sockname(S),
    Url = iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port), "/"]),
    ok = load(File, Base#{
        alipay_login_gateway_url => <<Url/binary, "ali">>,
        alipay_app_id => <<"fixture">>,
        alipay_private_key_file => Path,
        jverification_url => <<Url/binary, "verify">>,
        jpush_app_key => <<"fixture">>,
        jpush_master_secret => <<"fixture">>,
        jverification_rsa_priv_key_file => Path,
        wechat_mini_jscode_url => <<Url/binary, "wx">>
    }),
    Pub = #'RSAPublicKey'{modulus = Key#'RSAPrivateKey'.modulus, publicExponent = 65537},
    Phone = elib_cipher:rsa_encrypt(
        <<"fixture">>, public_key:pem_encode([public_key:pem_entry_encode('RSAPublicKey', Pub)])
    ),
    Parent = self(),
    Pid = spawn(fun() ->
        reply(S, <<"GET /wx?">>, #{openid => <<"fixture">>}),
        reply(S, <<"POST /verify ">>, #{code => 8000, phone => Phone}),
        reply(S, <<"POST /ali ">>, #{alipay_system_oauth_token_response => #{code => <<"40002">>}}),
        redirect(S, Url),
        Parent ! {self(), done}
    end),
    try
        ?assertEqual(
            {ok, <<"fixture">>},
            wechat_mini_client:jscode2session(<<"fixture">>, <<"fixture">>, <<"code">>)
        ),
        ?assertEqual({ok, <<"fixture">>}, imboy_sms:jverification(<<"fixture">>)),
        ?assertMatch({error, _}, passport_logic:alipay_login(<<"code">>, #{})),
        ?assertEqual(
            {error, invalid_code},
            wechat_mini_client:jscode2session(<<"fixture">>, <<"fixture">>, <<"redirect">>)
        ),
        receive
            {Pid, done} -> ok
        after 1500 -> error(request_not_received)
        end
    after
        gen_tcp:close(S),
        exit(Pid, kill)
    end.

reply(S, Prefix, Map) ->
    {ok, C} = gen_tcp:accept(S, 10000),
    {ok, Req} = gen_tcp:recv(C, 0, 5000),
    true = binary:match(Req, Prefix) =:= {0, byte_size(Prefix)},
    Body = jsone:encode(Map),
    ok = gen_tcp:send(C, [
        "HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: ",
        integer_to_list(byte_size(Body)),
        "\r\n\r\n",
        Body
    ]),
    gen_tcp:close(C).

redirect(S, Url) ->
    {ok, C} = gen_tcp:accept(S, 10000),
    {ok, Req} = gen_tcp:recv(C, 0, 5000),
    {0, _} = binary:match(Req, <<"GET /wx?">>),
    ok = gen_tcp:send(C, [
        "HTTP/1.1 302 Found\r\nConnection: close\r\nLocation: ",
        Url,
        "unexpected\r\nContent-Length: 0\r\n\r\n"
    ]),
    gen_tcp:close(C),
    {error, timeout} = gen_tcp:accept(S, 250).
