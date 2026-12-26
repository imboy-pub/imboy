-module(enterprise_oa_sso_compat_http_tests).
-include_lib("eunit/include/eunit.hrl").

%% R10（IMBOY_Internal_API_ROOT）迁移：internal 面只接受 ibs_ 系统凭据。
%% 历史票据仍按 application_key 签发（HUMAN-SSO-01），兑换由系统凭据调用，
%% 回显票据归属 (organization_id/application_id) 且不依赖应用启用状态
%%（R07「无应用依赖」）；本套件覆盖全局/租户归属与一次性消费。
outbound_attribution_test_() ->
    {timeout, 180, fun() ->
        State = intbe02_sso_support:setup_all(),
        try
            Connection = maps:get(conn, State),
            Organization = 118149000000000001,
            ok = intbe02_http_support:sql_exec(
                Connection,
                <<
                    "INSERT INTO organization(id,name,owner_id,status,branding,settings) "
                    "VALUES($1,'synthetic-sso-compat',995017,'active','{}','{}')"
                >>,
                [Organization]
            ),
            attribution(State, Organization, <<"compat-owned">>),
            attribution(State, null, <<"compat-global">>)
        after
            try
                intbe02_sso_support:teardown_all(State)
            after
                inttest_marker_db:release(State)
            end
        end
    end}.

application(State, Organization, Key) ->
    Connection = maps:get(conn, State),
    Redirect = <<"https://oa.customer.example.com/sso/cb">>,
    {ok, Application} = enterprise_application_repo:create_tx(
        Connection, Organization, Key, Key, null, [Redirect]
    ),
    {maps:get(<<"id">>, Application), Redirect}.

attribution(State, Organization, Key) ->
    Connection = maps:get(conn, State),
    {ApplicationId, Redirect} = application(State, Organization, Key),
    Nonce = <<"synthetic_compat_nonce_0123456789">>,
    {ok, #{<<"code">> := Code}} = enterprise_oa_sso_logic:issue_code_tx(
        Connection,
        995017,
        #{
            <<"application_key">> => Key,
            <<"redirect_uri">> => Redirect,
            <<"nonce">> => Nonce
        }
    ),
    Params = #{<<"code">> => Code, <<"redirect_uri">> => Redirect, <<"nonce">> => Nonce},
    Port = maps:get(port, State),
    Path = <<"/api/internal/v1/oa/sso/exchange">>,
    Missing = intbe02_http_support:http(Port, <<"POST">>, Path, Params, #{}),
    ?assertEqual(401, maps:get(status, Missing)),
    Headers = intbe02_sso_support:sys_headers(State),
    Result = intbe02_http_support:http(Port, <<"POST">>, Path, Params, Headers),
    ?assertEqual(200, maps:get(status, Result)),
    Payload = jsone:decode(maps:get(body, Result)),
    ?assertEqual(Organization, maps:get(<<"organization_id">>, Payload)),
    ?assertEqual(ApplicationId, maps:get(<<"application_id">>, Payload)),
    ?assertEqual(995017, maps:get(<<"user_id">>, Payload)),
    ?assertEqual(<<"995017">>, maps:get(<<"external_user_id">>, Payload)),
    ?assert(is_binary(maps:get(<<"consumed_at">>, Payload))),
    ?assertEqual(5, map_size(Payload)),
    Replay = intbe02_http_support:http(Port, <<"POST">>, Path, Params, Headers),
    ?assertEqual(404, maps:get(status, Replay)),
    disabled_application(State, Key, ApplicationId, Headers, Params, Redirect).

%% 应用停用不再阻断 ibs_ 系统腿的票据兑换（R07：SSO 无应用依赖），
%% 但票据仍是一次性：同一 code 二次兑换 404。
disabled_application(State, Key, ApplicationId, Headers, Params, Redirect) ->
    Connection = maps:get(conn, State),
    Port = maps:get(port, State),
    Path = <<"/api/internal/v1/oa/sso/exchange">>,
    Nonce = maps:get(<<"nonce">>, Params),
    {ok, #{<<"code">> := RevokedCode}} = enterprise_oa_sso_logic:issue_code_tx(
        Connection,
        995017,
        #{
            <<"application_key">> => Key,
            <<"redirect_uri">> => Redirect,
            <<"nonce">> => Nonce
        }
    ),
    ok = intbe02_http_support:sql_exec(
        Connection,
        <<"UPDATE enterprise_application SET status='disabled' WHERE id=$1">>,
        [ApplicationId]
    ),
    Exchanged = intbe02_http_support:http(
        Port,
        <<"POST">>,
        Path,
        Params#{<<"code">> => RevokedCode},
        Headers
    ),
    ?assertEqual(200, maps:get(status, Exchanged)),
    Payload = jsone:decode(maps:get(body, Exchanged)),
    ?assertEqual(ApplicationId, maps:get(<<"application_id">>, Payload)),
    ?assert(is_binary(maps:get(<<"consumed_at">>, Payload))),
    #{<<"consumed_at">> := ConsumedAt} = intbe02_http_support:one(
        Connection,
        <<
            "SELECT consumed_at FROM enterprise_oa_sso_code"
            " WHERE code_digest=$1"
        >>,
        [enterprise_oa_sso_code_repo:digest_hex(RevokedCode)]
    ),
    ?assertNotEqual(null, ConsumedAt),
    Replay = intbe02_http_support:http(
        Port,
        <<"POST">>,
        Path,
        Params#{<<"code">> => RevokedCode},
        Headers
    ),
    ?assertEqual(404, maps:get(status, Replay)).
