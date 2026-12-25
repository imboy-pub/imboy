%% Login-only overrides. Never populate the payment gateway or push configuration.
-module(imboy_login_test_config).
-export([load/0, read/2, read_alipay_cfg/0]).
-include_lib("kernel/include/file.hrl").
-include_lib("public_key/include/public_key.hrl").

-spec load() -> ok.
load() ->
    case os:getenv("IMBOY_LOGIN_TEST_CONFIG") of
        false ->
            application:unset_env(imboy, login_test_profile);
        Path ->
            case imboy_env:current() of
                <<"test">> -> load_file(Path);
                _ -> error(login_test_config_requires_test)
            end
    end.

load_file(Path) ->
    try
        ok = private_file(Path),
        {ok, [Map]} = file:consult(Path),
        true = is_map(Map),
        true = lists:all(fun is_binary/1, maps:values(Map)),
        lists:foreach(fun(Key) -> validate(Key, maps:get(Key, Map)) end, [
            alipay_login_gateway_url, jverification_url, wechat_mini_jscode_url
        ]),
        Profile = Map#{
            alipay_private_key => pem(Map, alipay_private_key_file),
            jverification_rsa_priv_key => pem(Map, jverification_rsa_priv_key_file)
        },
        application:set_env(imboy, login_test_profile, Profile)
    catch
        _:_ -> error(invalid_login_test_config)
    end.

private_file(Path) ->
    absolute = filename:pathtype(Path),
    {ok, #file_info{type = regular, mode = Mode}} = file:read_link_info(Path),
    true = is_integer(Mode) andalso (Mode band 8#077) =:= 0,
    ok.

pem(Map, Key) ->
    case maps:get(Key, Map, <<>>) of
        <<>> ->
            <<>>;
        <<"/", _/binary>> = Path ->
            ok = private_file(Path),
            {ok, Data} = file:read_file(Path),
            [Entry] = public_key:pem_decode(Data),
            #'RSAPrivateKey'{} = public_key:pem_entry_decode(Entry),
            Data
    end.

validate(alipay_login_gateway_url, <<"https://openapi-sandbox.dl.alipaydev.com/gateway.do">>) ->
    ok;
validate(_, Url) ->
    {match, [Port]} = re:run(
        Url,
        <<"\\Ahttp://127[.]0[.]0[.]1:([1-9][0-9]{0,4})/[A-Za-z0-9_./-]*\\z">>,
        [{capture, [1], binary}]
    ),
    true = binary_to_integer(Port) =< 65535.

%% A missing value in an active profile must not inherit a live credential.
-spec read(atom(), fun(() -> term())) -> term().
read(Key, Default) ->
    case application:get_env(imboy, login_test_profile) of
        undefined -> Default();
        {ok, Profile} -> maps:get(Key, Profile, <<>>)
    end.

%% 支付宝登录配置聚合（登录测试 profile 仅在 test 环境生效）。
-spec read_alipay_cfg() -> map().
read_alipay_cfg() ->
    Cfg = #{
        app_id => read(alipay_app_id, fun() -> application:get_env(imboy, alipay_app_id, <<>>) end),
        private_key => read(
            alipay_private_key,
            fun() -> application:get_env(imboy, alipay_private_key, <<>>) end
        ),
        pid => read(alipay_pid, fun() -> application:get_env(imboy, alipay_pid, <<>>) end),
        aes_key => read(alipay_aes_key, fun() ->
            application:get_env(imboy, alipay_aes_key, <<>>)
        end),
        app_cert_sn => read(
            alipay_app_cert_sn,
            fun() -> application:get_env(imboy, alipay_app_cert_sn, <<>>) end
        ),
        alipay_root_cert_sn => read(
            alipay_root_cert_sn,
            fun() -> application:get_env(imboy, alipay_root_cert_sn, <<>>) end
        )
    },
    case read(alipay_login_gateway_url, fun() -> <<>> end) of
        <<>> -> Cfg;
        Url when is_binary(Url) -> Cfg#{gateway_url => binary_to_list(Url)};
        _ -> error(badarg)
    end.
