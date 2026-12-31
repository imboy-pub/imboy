-module(msg_c2c_input_tests).
-include_lib("eunit/include/eunit.hrl").


%%%===================================================================
%%% c2c_input/3（typing 输入状态转发）测试
%%% fire-and-forget：好友且在线直发；离线/非好友静默丢弃。
%%%===================================================================

input_forwards_when_friend_online_test_() ->
    isolated_mocks(
        [
            {friend_ds, [{'is_friend', 2, fun(7, 5) -> true end}]},
            {user_logic, [{'is_online', 1, fun(7) -> true end}]},
            {message_ds, [
                {'send_next', 4, fun(ToId, MsgId, Msg, Type) ->
                    self() ! {sent, ToId, MsgId, maps:get(<<"action">>, jsone:decode(Msg)), Type},
                    ok
                end}
            ]}
        ],
        fun() ->
            %% coalesce window is node-local and persists across faces — reset it
            catch ets:delete(typing_coalesce_window),
            Data = #{
                <<"to">> => <<"7">>,
                <<"action">> => <<"message_input">>,
                <<"payload">> => #{<<"status">> => <<"start">>}
            },
            ?assertEqual(ok, msg_c2c_logic:c2c_input(<<"typ1">>, 5, Data)),
            receive
                {sent, ToId, MsgId, Action, Type} ->
                    ?assertEqual(7, ToId),
                    ?assertEqual(<<"typ1">>, MsgId),
                    ?assertEqual(<<"message_input">>, Action),
                    ?assertEqual([0], Type),
                    ?assertEqual(1, meck:num_calls(message_ds, send_next, 4))
            after 100 ->
                ?assert(false, "input not forwarded")
            end
        end
    ).

input_forwards_when_online_status_is_hidden_test_() ->
    isolated_mocks(
        [
            {friend_ds, [{'is_friend', 2, fun(7, 5) -> true end}]},
            {user_logic, [{'is_online', 1, fun(7) -> true end}]},
            {user_setting_ds, [{'chat_state_hide', 1, fun(7) -> true end}]},
            {message_ds, [
                {'send_next', 4, fun(ToId, _MsgId, _Msg, _Type) ->
                    self() ! {sent, ToId},
                    ok
                end}
            ]}
        ],
        fun() ->
            %% coalesce window is node-local and persists across faces — reset it
            catch ets:delete(typing_coalesce_window),
            Data = #{
                <<"to">> => <<"7">>,
                <<"action">> => <<"message_input">>,
                <<"payload">> => #{<<"status">> => <<"start">>}
            },
            ?assertEqual(ok, msg_c2c_logic:c2c_input(<<"typ-hidden">>, 5, Data)),
            receive
                {sent, ToId} ->
                    ?assertEqual(7, ToId)
            after 100 ->
                ?assert(false, "hidden online status must not block typing delivery")
            end
        end
    ).

input_dropped_when_offline_test_() ->
    isolated_mocks(
        [
            {friend_ds, [{'is_friend', 2, fun(_, _) -> true end}]},
            {user_logic, [{'is_online', 1, fun(_) -> false end}]},
            {message_ds, [
                {'send_next', 4, fun(_, _, _, _) ->
                    self() ! sent_unexpected,
                    ok
                end}
            ]}
        ],
        fun() ->
            %% coalesce window is node-local and persists across faces — reset it
            catch ets:delete(typing_coalesce_window),
            Data = #{<<"to">> => <<"7">>, <<"payload">> => #{}},
            ?assertEqual(ok, msg_c2c_logic:c2c_input(<<"typ2">>, 5, Data)),
            receive
                sent_unexpected -> ?assert(false, "offline should drop")
            after 50 -> ok
            end
        end
    ).

input_dropped_when_not_friend_test_() ->
    isolated_mocks(
        [
            {friend_ds, [{'is_friend', 2, fun(_, _) -> false end}]},
            {user_logic, [{'is_online', 1, fun(_) -> true end}]},
            {message_ds, [
                {'send_next', 4, fun(_, _, _, _) ->
                    self() ! sent_unexpected,
                    ok
                end}
            ]}
        ],
        fun() ->
            %% coalesce window is node-local and persists across faces — reset it
            catch ets:delete(typing_coalesce_window),
            Data = #{<<"to">> => <<"7">>, <<"payload">> => #{}},
            ?assertEqual(ok, msg_c2c_logic:c2c_input(<<"typ3">>, 5, Data)),
            receive
                sent_unexpected -> ?assert(false, "non-friend should drop")
            after 50 -> ok
            end
        end
    ).

%%===================================================================
%% coalesce 参数化合同（PG30-ACTIONS-24H 残余 #3）
%%===================================================================

coalesce_drops_second_input_within_window_test_() ->
    isolated_mocks(
        [
            {friend_ds, [{'is_friend', 2, fun(7, 5) -> true end}]},
            {user_logic, [{'is_online', 1, fun(7) -> true end}]},
            {message_ds, [
                {'send_next', 4, fun(_ToId, MsgId, _Msg, _Type) ->
                    self() ! {sent, MsgId},
                    ok
                end}
            ]}
        ],
        fun() ->
            application:set_env(
                imboy, typing_relay_coalesce, #{min_interval_ms => 1000, event_ttl_ms => 0}
            ),
            catch ets:delete(typing_coalesce_window),
            Data = #{<<"to">> => <<"7">>, <<"payload">> => #{<<"status">> => <<"start">>}},
            ok = msg_c2c_logic:c2c_input(<<"typ-c1">>, 5, Data),
            ok = msg_c2c_logic:c2c_input(<<"typ-c2">>, 5, Data),
            receive
                {sent, <<"typ-c1">>} -> ok
            after 100 -> ?assert(false, "first input must pass the window")
            end,
            receive
                {sent, <<"typ-c2">>} -> ?assert(false, "second input inside the window must drop")
            after 60 -> ok
            end
        end
    ).

coalesce_passes_after_window_expires_test_() ->
    isolated_mocks(
        [
            {friend_ds, [{'is_friend', 2, fun(7, 5) -> true end}]},
            {user_logic, [{'is_online', 1, fun(7) -> true end}]},
            {message_ds, [
                {'send_next', 4, fun(_ToId, MsgId, _Msg, _Type) ->
                    self() ! {sent, MsgId},
                    ok
                end}
            ]}
        ],
        fun() ->
            application:set_env(
                imboy, typing_relay_coalesce, #{min_interval_ms => 30, event_ttl_ms => 0}
            ),
            catch ets:delete(typing_coalesce_window),
            Data = #{<<"to">> => <<"7">>, <<"payload">> => #{<<"status">> => <<"start">>}},
            ok = msg_c2c_logic:c2c_input(<<"typ-w1">>, 5, Data),
            timer:sleep(40),
            ok = msg_c2c_logic:c2c_input(<<"typ-w2">>, 5, Data),
            Sent = receive_all(2),
            ?assert(lists:member(<<"typ-w1">>, Sent)),
            ?assert(lists:member(<<"typ-w2">>, Sent))
        end
    ).

stale_client_ts_dropped_test_() ->
    isolated_mocks(
        [
            {friend_ds, [{'is_friend', 2, fun(7, 5) -> true end}]},
            {user_logic, [{'is_online', 1, fun(7) -> true end}]},
            {message_ds, [
                {'send_next', 4, fun(_ToId, MsgId, _Msg, _Type) ->
                    self() ! {sent, MsgId},
                    ok
                end}
            ]}
        ],
        fun() ->
            application:set_env(
                imboy, typing_relay_coalesce, #{min_interval_ms => 0, event_ttl_ms => 1000}
            ),
            catch ets:delete(typing_coalesce_window),
            Stale = #{
                <<"to">> => <<"7">>,
                <<"ts">> => elib_dt:millisecond() - 2000,
                <<"payload">> => #{<<"status">> => <<"start">>}
            },
            ok = msg_c2c_logic:c2c_input(<<"typ-stale">>, 5, Stale),
            Fresh = #{
                <<"to">> => <<"7">>,
                <<"ts">> => elib_dt:millisecond(),
                <<"payload">> => #{<<"status">> => <<"start">>}
            },
            ok = msg_c2c_logic:c2c_input(<<"typ-fresh">>, 5, Fresh),
            receive
                {sent, <<"typ-stale">>} ->
                    ?assert(false, "stale client ts must drop")
            after 50 -> ok
            end,
            receive
                {sent, <<"typ-fresh">>} -> ok
            after 100 -> ?assert(false, "fresh input must pass")
            end
        end
    ).

min_zero_passes_everything_test_() ->
    isolated_mocks(
        [
            {friend_ds, [{'is_friend', 2, fun(7, 5) -> true end}]},
            {user_logic, [{'is_online', 1, fun(7) -> true end}]},
            {message_ds, [
                {'send_next', 4, fun(_ToId, MsgId, _Msg, _Type) ->
                    self() ! {sent, MsgId},
                    ok
                end}
            ]}
        ],
        fun() ->
            application:set_env(
                imboy, typing_relay_coalesce, #{min_interval_ms => 0, event_ttl_ms => 0}
            ),
            catch ets:delete(typing_coalesce_window),
            Data = #{<<"to">> => <<"7">>, <<"payload">> => #{<<"status">> => <<"start">>}},
            ok = msg_c2c_logic:c2c_input(<<"typ-p1">>, 5, Data),
            ok = msg_c2c_logic:c2c_input(<<"typ-p2">>, 5, Data),
            Sent = receive_all(2),
            ?assert(lists:member(<<"typ-p1">>, Sent)),
            ?assert(lists:member(<<"typ-p2">>, Sent)),
            application:unset_env(imboy, typing_relay_coalesce)
        end
    ).

receive_all(N) -> receive_all(N, []).
receive_all(0, Acc) ->
    Acc;
receive_all(N, Acc) ->
    receive
        {sent, MsgId} -> receive_all(N - 1, [MsgId | Acc])
    after 200 -> Acc
    end.

isolated_mocks(Mocks, Test) ->
    pure_mock_fixture:isolated(fun() -> pure_mock_fixture:with_mocks(Mocks, Test) end).
