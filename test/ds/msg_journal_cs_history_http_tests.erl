-module(msg_journal_cs_history_http_tests).
-include_lib("eunit/include/eunit.hrl").

owned_history_rejects_legacy_cursor_without_facade_test() ->
    Req = #{method => <<"GET">>},
    Params = #{workspace_id => 22, conversation_id => 33, after_id => 44},
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {eb_enterprise_http, [
                    {org_id, 1, fun(_) -> {ok, 11} end},
                    {authorize, 4, fun(_, _, _, _) -> {ok, #{user_id => 55}} end},
                    {read_body, 1, fun(_) -> {ok, #{}} end},
                    {workspace_id, 2, fun(_, _) -> {ok, 22} end},
                    {build_params, 5, fun(_, _, _, _, _) -> {ok, Params} end},
                    {respond, 3, fun(_, _, Response) -> Response end}
                ]},
                {eb_enterprise_facade_call, []},
                {msg_journal_cs_http_route, [{route, 1, fun({11, 22, 33}) -> wal end}]}
            ],
            fun() ->
                ?assertEqual(
                    {error, {invalid_argument, after_seq}},
                    eb_tenant_handler:handle(conversation_messages, Req, #{})
                )
            end
        )
    end).

invalid_page_cursor_is_a_client_error_on_both_surfaces_test() ->
    Req = #{method => <<"GET">>},
    Cursor = #{after_seq => 1, through_seq => 3, limit => 5, history_mode => <<"recover">>},
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {eb_enterprise_http, [{build_params, 5, fun(_, _, _, _, _) -> {ok, Cursor} end}]},
                {msg_journal_cs_history_splice, [
                    {read, 2, fun({seat, {11, 22, 33}, #{}}, Spec) ->
                        ?assertEqual(maps:remove(history_mode, Cursor), Spec),
                        {error, invalid_page_cursor}
                    end}
                ]},
                {eb_enterprise_facade_call, []},
                {elib_response, [
                    {error_with_status, 4, fun(_, 400, <<"invalid_page_cursor">>, 400) ->
                        bad_cursor
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(bad_cursor, cs_http:reply_error(Req, invalid_page_cursor)),
                ?assertMatch(
                    {ok, bad_cursor, _},
                    eb_tenant_handler:init(Req, #{
                        cs_owned_replay => {11, 22, 33}, journal_http_auth => #{}
                    })
                )
            end
        )
    end).
