-module(rtc_room_handler_tests).

-include_lib("eunit/include/eunit.hrl").
-include("error_code.hrl").

group_join_without_journal_room_is_rejected_test_() ->
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {cowboy_req, [{method, 1, <<"POST">>}]},
                {elib_req, [{post_params, 1, #{<<"kind">> => <<"group">>, <<"target_id">> => 100}}]},
                {rtc_room_logic, [{join, 4, {ok, #{}}}]},
                {elib_response, [{error, 3, fun(Req, _, Code) -> Req#{code => Code} end}]}
            ],
            fun() ->
                State = #{action => join, rtc_journal_identity => #{current_uid => 1}},
                {ok, Response, _} = rtc_room_handler:init(#{}, State),
                ?assertEqual(?ERR_SERVICE_UNAVAILABLE, maps:get(code, Response)),
                ?assertEqual(0, meck:num_calls(rtc_room_logic, join, '_'))
            end
        )
    end).

rtc_signatures_use_configured_keys_without_postgres_fallback_test_() ->
    pure_mock_fixture:isolated(fun() ->
        Setting = journal_rtc_http_signing_keys,
        Previous = application:get_env(imboy, Setting),
        Key = binary:copy(<<"k">>, 32),
        Env = #{handler_opts => #{jwt_purpose => rtc_native}},
        Sign = elib_hasher:hmac_sha256(<<"did|1|android|pkg">>, Key),
        Req = #{
            headers => #{
                <<"did">> => <<"did">>,
                <<"vsn">> => <<"1">>,
                <<"cos">> => <<"android">>,
                <<"pkg">> => <<"pkg">>,
                <<"sign">> => Sign,
                <<"method">> => <<"sha256">>
            }
        },
        try
            pure_mock_fixture:with_mocks(
                [
                    {app_version_ds, [{sign_key, 3, Key}]},
                    {elib_response, [{error, 3, signature_rejected}]}
                ],
                fun() ->
                    application:set_env(imboy, Setting, #{}),
                    ?assertEqual({stop, signature_rejected}, auth_ds:verify_sign(Req, Env)),
                    application:set_env(imboy, Setting, #{
                        {<<"pkg">>, <<"android">>, <<"1">>} => Key
                    }),
                    ?assertEqual({ok, Req, Env}, auth_ds:verify_sign(Req, Env)),
                    ?assertEqual(0, meck:num_calls(app_version_ds, sign_key, '_'))
                end
            )
        after
            case Previous of
                undefined -> application:unset_env(imboy, Setting);
                {ok, Value} -> application:set_env(imboy, Setting, Value)
            end
        end
    end).
