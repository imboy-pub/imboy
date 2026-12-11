-module(s2c_control_policy_tests).
-include_lib("eunit/include/eunit.hrl").

key_change_ack_is_only_a_correlated_reply_test() ->
    with_mocks([elib_log, msg_store_ds, msg_delivery_repo, msg_s2c_repo], fun() ->
        meck:expect(elib_log, internal_log, fun(_, _, _, _) -> ok end),
        {reply, Frame} = msg_s2c_logic:s2c(
            <<"e2ee_key_changed_ack">>,
            <<"request">>,
            17,
            #{<<"payload">> => #{<<"uid">> => <<"9">>, <<"key_id">> => <<"test">>}}
        ),
        ?assertMatch(
            #{
                <<"type">> := <<"S2C">>,
                <<"id">> := <<"request">>,
                <<"action">> := <<"e2ee_key_changed_ack">>,
                <<"payload">> := #{<<"status">> := <<"acknowledged">>}
            },
            Frame
        ),
        ?assertEqual([], meck:history(msg_store_ds)),
        ?assertEqual([], meck:history(msg_delivery_repo)),
        ?assertEqual([], meck:history(msg_s2c_repo))
    end).

moment_like_publishes_online_without_inbox_test() ->
    with_mocks([elib_id, message_ds, imboy_syn, msg_store_ds, msg_s2c_repo], fun() ->
        meck:expect(elib_id, gen, fun("s2c") -> <<"test-like">> end),
        meck:expect(message_ds, assemble_msg, fun(T, F, To, P, I, _, A, _) ->
            #{
                <<"type">> => T,
                <<"from">> => F,
                <<"to">> => To,
                <<"payload">> => P,
                <<"id">> => I,
                <<"action">> => A
            }
        end),
        meck:expect(imboy_syn, publish, fun(17, B) ->
            ?assertMatch(#{<<"action">> := <<"moment_like">>}, jsone:decode(B)),
            ok
        end),
        ok = moment_logic_notify:notify_post_liked(9, 73, 17),
        ?assertEqual(1, meck:num_calls(imboy_syn, publish, 2)),
        ?assertEqual([], meck:history(msg_store_ds)),
        ?assertEqual([], meck:history(msg_s2c_repo))
    end).

with_mocks(Modules, Run) ->
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        Run()
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.
