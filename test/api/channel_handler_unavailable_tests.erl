-module(channel_handler_unavailable_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% channel_handler 详情读取在无法证明订阅 / 成员关系时的应答：
%%% 返回可重试的 HTTP 状态，同时保留业务错误码。
%%%===================================================================

detail_subscription_failure_preserves_unavailable_code_test_() ->
    ?WITH_MECKS(
        [
            {workspace_resolver, [
                {guard_channel_custom_id, 2, fun(_, _) -> ok end}
            ]},
            {cowboy_req, [
                {binding, 2, fun(_, _) -> <<"42">> end}
            ]},
            {channel_logic, [
                {get_channel, 2, fun(_, _) -> {error, {503, <<"subscription_unavailable">>}} end},
                {get_channel_by_custom_id, 2, fun(_, _) ->
                    {error, {503, <<"subscription_unavailable">>}}
                end}
            ]},
            {elib_response, [
                {error, 3, fun(_, Msg, Code) -> {error_resp, Code, Msg} end},
                {error_with_status, 4, fun(_, Status, Msg, Code) -> {Status, Code, Msg} end}
            ]}
        ],
        fun() ->
            Expected = {error_resp, 503, <<"subscription_unavailable">>},
            ?assertEqual(
                {503, 503, <<"subscription_unavailable">>},
                channel_handler:handle_action(show, req_mock(), #{current_uid => 1001})
            ),
            ?assertEqual(
                Expected,
                channel_handler:handle_action(by_custom_id, req_mock(), #{current_uid => 1001})
            )
        end
    ).

%% A membership lookup that cannot be proven answers 503 with the business
%% code, so the client retries instead of treating the channel as forbidden.
show_sends_retryable_http_status_test_() ->
    ?_test(
        pure_mock_fixture:run(fun() ->
            pure_mock_fixture:with_mocks(
                [
                    {cowboy_req, [{binding, 2, fun(channel_id, _) -> <<"42">> end}]},
                    {channel_logic, [
                        {get_channel, 2, fun(<<"42">>, 1001) ->
                            {error, {503, <<"channel_role_unavailable">>}}
                        end}
                    ]},
                    {elib_response, [
                        {error_with_status, 4, fun(_, Status, Msg, Code) -> {Status, Msg, Code} end}
                    ]}
                ],
                fun() ->
                    ?assertEqual(
                        {503, <<"channel_role_unavailable">>, 503},
                        channel_handler:handle_action(show, req_mock(), #{current_uid => 1001})
                    )
                end
            )
        end)
    ).

req_mock() ->
    #{mock_req => true}.
