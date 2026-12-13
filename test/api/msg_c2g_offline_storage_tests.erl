-module(msg_c2g_offline_storage_tests).
-include_lib("eunit/include/eunit.hrl").

storage_failure_returns_503_test_() ->
    [
        {Label, fun() -> check_response(Cursor, Timeline) end}
     || {Label, Cursor, Timeline} <- [
            {"time cursor timeline failure", <<>>, {error, unavailable}},
            {"sequence cursor timeline failure", {marks, [{11, 1}]}, {error, unavailable}},
            {"time cursor content failure", <<>>, {ok, [#{<<"msg_id">> => <<"m1">>}]}},
            {"sequence cursor content failure", {marks, [{11, 1}]},
                {ok, [#{<<"msg_id">> => <<"m1">>}]}}
        ]
    ].

safe_head_failure_returns_503_test() ->
    Timeline = {ok, [#{<<"msg_id">> => <<"m1">>, <<"conv_seq">> => 2}]},
    Contents =
        {ok, [
            #{
                <<"msg_id">> => <<"m1">>,
                <<"to_id">> => 11,
                <<"from_id">> => 71003,
                <<"payload">> => #{}
            }
        ]},
    check_response({marks, [{11, 1}]}, Timeline, Contents).

check_response(Cursor, Timeline) ->
    check_response(Cursor, Timeline, {error, unavailable}).

check_response(Cursor, Timeline, Contents) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_c2g_timeline_repo, [
                    {count_pending_by_uid, 2, 1},
                    {count_after_marks, 2, 1},
                    {list_by_uid, 3, Timeline},
                    {list_by_uid_after_seq, 4, Timeline}
                ]},
                {msg_c2g_repo, [{list_by_ids, 2, Contents}]},
                {msg_archive_ds, [
                    {conv_key_c2g, 1, <<"c2g:11">>},
                    {safe_heads, 2, {error, unavailable}}
                ]},
                {msg_c2c_ds, [
                    {read_offline_page, 4, []},
                    {count_offline_pending, 3, 0},
                    {pg_committed_seq, 1, 0}
                ]},
                {msg_s2c_ds, [
                    {read_offline_page, 4, []},
                    {count_offline_pending, 3, 0}
                ]},
                {msg_c2c_read_model_ds, [{pg_committed_seq, 1, 0}]}
            ],
            fun() ->
                Token =
                    case Cursor of
                        <<>> -> <<>>;
                        _ -> msg_offline_cursor:encode(Cursor)
                    end,
                Req = #{
                    pid => self(),
                    streamid => 1,
                    method => <<"GET">>,
                    qs => <<"c2g_cursor=", Token/binary>>,
                    headers => #{}
                },
                _ = msg_handler:offline(Req, #{current_uid => 71002}),
                receive
                    {{_, 1}, {response, 503, _, Json}} ->
                        ?assertMatch(#{<<"code">> := 503}, jsone:decode(Json))
                after 1000 ->
                    error(missing_offline_response)
                end
            end
        )
    end).
