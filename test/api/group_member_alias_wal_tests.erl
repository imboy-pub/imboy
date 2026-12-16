-module(group_member_alias_wal_tests).
-include_lib("eunit/include/eunit.hrl").

signed_put_binds_jwt_device_and_dispatches_exact_alias_request_test() ->
    pure_mock_fixture:run(
        fun signed_put_binds_jwt_device_and_dispatches_exact_alias_request_case/0
    ).

signed_put_binds_jwt_device_and_dispatches_exact_alias_request_case() ->
    Identity = #{current_uid => 71, auth_did => <<"did-71">>},
    Proof = #{actor => 71, device => <<"did-71">>},
    State = #{action => alias},
    Env = #{handler_opts => State},
    Req = #{
        method => <<"PUT">>,
        path => <<"/api/v1/group_member/alias">>,
        headers => #{<<"authorization">> => <<"Bearer fixture">>, <<"did">> => <<"did-71">>}
    },
    Body = #{
        <<"gid">> => <<"42">>,
        <<"journal_member_epoch">> => <<"3">>,
        <<"journal_member_version">> => <<"5">>,
        <<"request_id">> => <<"request-1">>,
        <<"alias">> => <<"new name">>
    },
    pure_mock_fixture:with_mocks(
        [
            {config_ds, [{env, 2, fun(api_auth_switch, _) -> <<"off">> end}]},
            {auth_ds, [
                {remove_last_forward_slash, 1, fun(Path) -> Path end},
                {verify_sign, 2, fun
                    (#{unsigned := true} = R, _) -> {stop, R#{status => 902}};
                    (R, E) -> {ok, R, E}
                end},
                {native_journal_identity, 1, fun(<<"Bearer fixture">>) -> {ok, Identity} end}
            ]},
            {imboy_router, [{open, 0, fun() -> [] end}, {option, 0, fun() -> [] end}]},
            {msg_journal_ws_session, [
                {authorize_http, 1, fun(I) -> {ok, I#{test_grant => true}} end},
                {proof, 1, fun(#{test_grant := true}) -> {ok, Proof} end}
            ]},
            {elib_param, [{post, 1, fun(_) -> Body end}]},
            {elib_response, [
                {success, 2, fun(R, Value) -> R#{status => 200, value => Value} end},
                {error_with_status, 4, fun(R, Status, Msg, _) ->
                    R#{status => Status, message => Msg}
                end}
            ]},
            {imboy_journal, [
                {group_alias_member_context, 3, fun(42, P, _) when P =:= Proof ->
                    {ok, {ok, 3, 5}, leader}
                end},
                {append_group_alias, 6, fun(
                    42,
                    3,
                    5,
                    #{
                        request_id := <<"request-1">>,
                        alias := <<"new name">>,
                        description := <<>>
                    },
                    P,
                    _
                ) when P =:= Proof ->
                    {ok, {ok, committed, <<"group-alias:exact">>, <<"c2gctl:42">>, 13}, leader}
                end}
            ]}
        ],
        fun() ->
            application:set_env(imboy, journal_lease_tenant, {dedicated, <<"fixture">>}),
            {stop, #{status := 902}} = auth_middleware_api_v1:execute(Req#{unsigned => true}, Env),
            Headers = maps:get(headers, Req),
            {stop, #{status := 401, message := <<"device_identity_mismatch">>}} =
                auth_middleware_api_v1:execute(
                    Req#{headers := Headers#{<<"did">> := <<"other">>}}, Env
                ),
            ?assertEqual(0, meck:num_calls(msg_journal_ws_session, authorize_http, 1)),
            {ok, Req, #{handler_opts := Bound}} = auth_middleware_api_v1:execute(Req, Env),
            {ok, #{status := 200, value := Value}, _} = group_member_handler:init(Req, Bound),
            ?assertEqual(<<"13">>, maps:get(<<"journal_control_seq">>, Value)),
            ?assertEqual(1, meck:num_calls(imboy_journal, append_group_alias, 6)),
            Get = Req#{method := <<"GET">>, qs => <<"gid=42">>},
            {ok, Get, #{handler_opts := ReadBound}} = auth_middleware_api_v1:execute(Get, Env),
            {ok, #{status := 200, value := Context}, _} = group_member_handler:init(Get, ReadBound),
            ?assertEqual(
                #{
                    <<"gid">> => <<"42">>,
                    <<"journal_owned">> => true,
                    <<"journal_member_epoch">> => <<"3">>,
                    <<"journal_member_version">> => <<"5">>
                },
                Context
            ),
            ?assertEqual(1, meck:num_calls(imboy_journal, append_group_alias, 6))
        end
    ).
