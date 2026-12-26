-module(enterprise_oa_login_logic_tests).
-include_lib("eunit/include/eunit.hrl").
pkce_rfc7636_test() ->
    ?assertEqual(
        <<"E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM">>,
        enterprise_oa_login_logic:pkce(<<"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk">>)
    ).
issue_input_test() ->
    P = #{
        <<"external_user_id">> => <<"employee-1">>,
        <<"intent">> => <<"login">>,
        <<"code_challenge_method">> => <<"S256">>,
        <<"code_challenge">> => enterprise_oa_login_logic:pkce(<<"verifier">>)
    },
    ?assertEqual(ok, enterprise_oa_login_logic:validate_issue(P)),
    lists:foreach(
        fun(Bad) ->
            ?assertEqual(
                {error, invalid_request},
                enterprise_oa_login_logic:validate_issue(Bad)
            )
        end,
        [
            P#{<<"external_user_id">> => <<>>},
            P#{<<"intent">> => <<"admin">>},
            P#{<<"code_challenge_method">> => <<"plain">>},
            P#{<<"code_challenge">> => <<"x">>}
        ]
    ).

login_start_origin_test() ->
    Old = application:get_env(imboy, oa_login_start_uris),
    Key = <<"test-oa">>,
    try
        lists:foreach(
            fun({Uri, Expected}) ->
                application:set_env(imboy, oa_login_start_uris, #{Key => Uri}),
                ?assertEqual(
                    Expected,
                    enterprise_oa_sso_logic:login_start_fields(
                        Key, <<"https://oa.example/callback">>
                    )
                )
            end,
            [
                {<<"https://oa.example:443/login">>, #{
                    <<"login_start_uri">> => <<"https://oa.example:443/login">>
                }},
                {<<"https://other.example/login">>, #{}},
                {<<"http://oa.example/login">>, #{}},
                {<<"https://oa.example:444/login">>, #{}},
                {<<"https://user@oa.example/login">>, #{}},
                {<<"https://oa.example/login#fragment">>, #{}},
                {undefined, #{}}
            ]
        )
    after
        case Old of
            {ok, V} -> application:set_env(imboy, oa_login_start_uris, V);
            undefined -> application:unset_env(imboy, oa_login_start_uris)
        end
    end.

invalid_registration_never_allocates_test() ->
    Mods = [elib_pg, enterprise_oa_login_repo, account_ds, passport_logic],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Mods),
    try
        meck:expect(elib_pg, with_tx, fun(F) ->
            try
                F(test_connection)
            catch
                throw:{abort_tx, R} -> {error, R}
            end
        end),
        meck:expect(
            enterprise_oa_login_repo,
            lock_tx,
            fun(_, _, _) -> {error, invalid_ticket} end
        ),
        meck:expect(account_ds, allocate, fun() -> error(unexpected_allocation) end),
        P = #{
            <<"confirm_create">> => true,
            <<"pending_token">> => binary:copy(<<"a">>, 43),
            <<"code_verifier">> => binary:copy(<<"b">>, 43),
            <<"did">> => <<"test-device">>,
            <<"application_key">> => <<"expected">>
        },
        ?assertEqual({error, invalid_ticket}, enterprise_oa_login_logic:register(P)),
        ?assertEqual(
            {error, invalid_request},
            enterprise_oa_login_logic:register(P#{<<"pending_token">> => <<>>})
        ),
        ?assertEqual(0, meck:num_calls(account_ds, allocate, []))
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.

%% ===================================================================
%% FIND-FL08-3：exchange 会话形态与调用面同源（W16.6 工作台 401 根因）。
%% Web Human（proof 固定带 cos=<<"web">>）必须签发 web 形态会话
%% （issue_web_session：dsid 绑定 + web_device_tx 活跃 web 设备行），
%% 否则 /api/v1/web/* 别名面 verify_web_token 恒 706/401。
%% ===================================================================

exchange_web_surface_issues_web_session_test() ->
    Mods = [
        elib_pg,
        enterprise_oa_login_repo,
        enterprise_directory_sync_logic,
        enterprise_audit_event_repo,
        token_ds
    ],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Mods),
    try
        expect_exchange_happy_path(),
        meck:expect(
            enterprise_oa_login_repo,
            web_device_tx,
            fun(_C, _Uid, _Did, _P) -> {ok, #{<<"id">> => 9001}} end
        ),
        meck:expect(
            token_ds,
            issue_web_session,
            fun(88, <<"test-device">>, 3, 9001) ->
                #{<<"token">> => <<"web-tk">>, <<"refreshtoken">> => <<"web-rtk">>}
            end
        ),
        P = exchange_params(<<"web">>),
        {ok, Payload} = enterprise_oa_login_logic:exchange(P),
        ?assertEqual(1, meck:num_calls(enterprise_oa_login_repo, web_device_tx, 4)),
        ?assertEqual(0, meck:num_calls(enterprise_oa_login_repo, device_tx, 4)),
        ?assertEqual(1, meck:num_calls(token_ds, issue_web_session, 4)),
        ?assertEqual(0, meck:num_calls(token_ds, issue_device_session, 3)),
        ?assertEqual(1, meck:num_calls(enterprise_oa_login_repo, consume_tx, 2)),
        ?assertEqual(<<"web-tk">>, maps:get(<<"token">>, Payload)),
        ?assertEqual(<<"web-rtk">>, maps:get(<<"refreshtoken">>, Payload)),
        ?assertEqual(88, maps:get(<<"uid">>, Payload)),
        ?assertEqual(true, maps:get(<<"projection_pending">>, Payload))
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.

exchange_native_surface_keeps_device_session_test() ->
    Mods = [
        elib_pg,
        enterprise_oa_login_repo,
        enterprise_directory_sync_logic,
        enterprise_audit_event_repo,
        token_ds
    ],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Mods),
    try
        expect_exchange_happy_path(),
        meck:expect(
            enterprise_oa_login_repo,
            device_tx,
            fun(_C, _Uid, _Did, _P) -> {ok, #{<<"id">> => 9002}} end
        ),
        meck:expect(
            token_ds,
            issue_device_session,
            fun(88, <<"test-device">>, 3) ->
                #{<<"token">> => <<"nat-tk">>, <<"refreshtoken">> => <<"nat-rtk">>}
            end
        ),
        P = exchange_params(<<"android">>),
        {ok, Payload} = enterprise_oa_login_logic:exchange(P),
        ?assertEqual(1, meck:num_calls(enterprise_oa_login_repo, device_tx, 4)),
        ?assertEqual(0, meck:num_calls(enterprise_oa_login_repo, web_device_tx, 4)),
        ?assertEqual(1, meck:num_calls(token_ds, issue_device_session, 3)),
        ?assertEqual(0, meck:num_calls(token_ds, issue_web_session, 4)),
        ?assertEqual(<<"nat-tk">>, maps:get(<<"token">>, Payload)),
        %% cos 缺失（旧客户端形态）与 cos=平台值同走 native 形态。
        {ok, _} = enterprise_oa_login_logic:exchange(maps:remove(<<"cos">>, P)),
        ?assertEqual(2, meck:num_calls(token_ds, issue_device_session, 3))
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.

exchange_web_device_conflict_burns_no_ticket_test() ->
    Mods = [
        elib_pg,
        enterprise_oa_login_repo,
        enterprise_directory_sync_logic,
        enterprise_audit_event_repo,
        token_ds
    ],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Mods),
    try
        expect_exchange_happy_path(),
        meck:expect(
            enterprise_oa_login_repo,
            web_device_tx,
            fun(_C, _Uid, _Did, _P) -> {error, invalid_session} end
        ),
        P = exchange_params(<<"web">>),
        ?assertEqual({error, invalid_session}, enterprise_oa_login_logic:exchange(P)),
        %% fail-closed：设备腿失败即整事务回滚，票据不消费、不签发废票。
        ?assertEqual(0, meck:num_calls(enterprise_oa_login_repo, consume_tx, 2)),
        ?assertEqual(0, meck:num_calls(token_ds, issue_web_session, 4)),
        ?assertEqual(0, meck:num_calls(token_ds, issue_device_session, 3))
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.

exchange_params(Cos) ->
    #{
        <<"ticket">> => binary:copy(<<"t">>, 43),
        <<"code_verifier">> => binary:copy(<<"v">>, 43),
        <<"did">> => <<"test-device">>,
        <<"application_key">> => <<"expected">>,
        <<"cos">> => Cos,
        <<"dname">> => <<"Web Browser">>,
        <<"dvsn">> => <<"{\"ua\":\"x\"}">>
    }.

expect_exchange_happy_path() ->
    meck:expect(elib_pg, with_tx, fun(F) ->
        try
            F(test_connection)
        catch
            throw:{abort_tx, R} -> {rollback, R}
        end
    end),
    meck:expect(
        enterprise_oa_login_repo,
        lock_tx,
        fun(_C, _Digest, <<"issued">>) ->
            {ok, #{
                <<"stage">> => <<"issued">>,
                <<"intent">> => <<"login">>,
                <<"challenge">> => enterprise_oa_login_logic:pkce(binary:copy(<<"v">>, 43)),
                <<"integration_system_id">> => 997301,
                <<"integration_key_id">> => 997302,
                <<"organization_id">> => 997300,
                <<"external_user_id">> => <<"employee-1">>
            }}
        end
    ),
    meck:expect(
        enterprise_oa_login_repo,
        authority_system_tx,
        fun(_C, 997301, 997302, 997300) ->
            {ok, #{<<"application_key">> => <<"expected">>}}
        end
    ),
    meck:expect(
        enterprise_oa_login_repo,
        person_system_tx,
        fun(_C, 997301, <<"employee-1">>) ->
            {ok, [
                #{
                    <<"user_id">> => 88,
                    <<"status">> => <<"active">>,
                    <<"binding_retired">> => false
                }
            ]}
        end
    ),
    meck:expect(
        enterprise_oa_login_repo,
        human_tx,
        fun(_C, 88) -> {ok, #{<<"account">> => <<"employee-1">>}} end
    ),
    meck:expect(
        enterprise_oa_login_repo,
        epoch_tx,
        fun(_C, 88) -> {ok, #{<<"epoch">> => 3}} end
    ),
    meck:expect(
        enterprise_oa_login_repo,
        consume_tx,
        fun(_C, _Digest) -> {ok, consumed} end
    ),
    meck:expect(
        enterprise_directory_sync_logic,
        claim_login_tx,
        fun(_C, _Ctx, <<"employee-1">>, 88) -> {ok, #{<<"projection_pending">> => true}} end
    ),
    meck:expect(
        enterprise_audit_event_repo,
        append_tx,
        fun(_C, _Id, _Event) -> {ok, appended} end
    ).
