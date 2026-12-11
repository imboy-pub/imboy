-module(msg_c2c_offline_storage_tests).
-include_lib("eunit/include/eunit.hrl").

storage_failure_is_not_an_empty_page_test_() ->
    [
        {Label ++ " " ++ binary_to_list(Did), fun() ->
            check_offline_response(Did, Body, Count, Status, Total)
        end}
     || Did <- [<<"device-b">>, <<>>],
        {Label, Body, Count, Status, Total} <- [
            {"read failure", {error, unavailable}, {ok, [#{<<"count">> => 7}]}, 503, 0},
            {"count failure", {ok, []}, {error, unavailable}, 503, 0},
            {"both failures", {error, unavailable}, {error, unavailable}, 503, 0},
            {"healthy empty page", {ok, []}, {ok, [#{<<"count">> => 0}]}, 200, 0}
        ]
    ].

check_offline_response(Did, Body, Count, Status, Total) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [{query, 2, fun(Sql, _) -> query_result(Sql, Body, Count) end}]},
                {msg_c2g_ds, [
                    {count_unread_timeline_since, 2, 0},
                    {read_msg, 3, []}
                ]},
                {msg_s2c_ds, [
                    {read_offline_page, 4, []},
                    {count_offline_pending, 3, 0}
                ]}
            ],
            fun() ->
                Req = #{
                    pid => self(),
                    streamid => 1,
                    method => <<"GET">>,
                    qs => <<"did=", Did/binary, "&limit=2">>,
                    headers => #{}
                },
                ?assertEqual([], msg_c2c_ds:read_msg_for_device(71002, Did, 2, undefined)),
                _ = msg_handler:offline(Req, #{current_uid => 71002, current_did => Did}),
                receive
                    {{_, 1}, {response, Status, _, Json}} ->
                        assert_response(Status, Total, jsone:decode(Json))
                after 1000 ->
                    error({missing_offline_response, Status})
                end
            end
        )
    end).

query_result(Sql, Body, Count) ->
    case {binary:match(Sql, <<"count(*) as count">>), binary:match(Sql, <<"max(conv_seq)">>)} of
        {{_, _}, _} -> Count;
        {_, {_, _}} -> {ok, [#{<<"max_seq">> => 520}]};
        _ -> Body
    end.

assert_response(503, _, Response) ->
    ?assertMatch(#{<<"code">> := 503}, Response);
assert_response(200, Total, Response) ->
    ?assertMatch(
        #{
            <<"code">> := 0,
            <<"payload">> := #{
                <<"c2c">> := #{
                    <<"list">> := [],
                    <<"has_more">> := false,
                    <<"total">> := Total,
                    <<"committed_seq">> := 520
                }
            }
        },
        Response
    ).
