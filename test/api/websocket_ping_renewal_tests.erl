-module(websocket_ping_renewal_tests).
-include_lib("eunit/include/eunit.hrl").

%% 2026-12-10 属主裁决：大写 PING 与 lowercase 同语义——必须走
%% msg_journal_ws_session:renew_heartbeat/1（续租+设备/epoch 重校验），
%% 不允许再出现"只回 PONG 不续租"的纯存活路径。

with_renew(Return, Fun) ->
    ok = meck:new(msg_journal_ws_session, [non_strict, no_link]),
    ok = meck:expect(msg_journal_ws_session, renew_heartbeat, 1, fun(_) -> Return end),
    try
        Fun()
    after
        meck:unload(msg_journal_ws_session)
    end.

uppercase_ping_renews_test() ->
    State = #{},
    with_renew({active, State}, fun() ->
        ?assertEqual(
            {reply, {text, <<"PONG">>}, State, hibernate},
            websocket_handler:websocket_handle({text, <<"PING">>}, State)
        ),
        ?assert(meck:called(msg_journal_ws_session, renew_heartbeat, 1, '_'))
    end).

lowercase_ping_still_renews_test() ->
    State = #{},
    with_renew({active, State}, fun() ->
        ?assertEqual(
            {reply, {text, <<"pong">>}, State, hibernate},
            websocket_handler:websocket_handle({text, <<"ping">>}, State)
        ),
        ?assert(meck:called(msg_journal_ws_session, renew_heartbeat, 1, '_'))
    end).

uppercase_ping_fails_closed_like_lowercase_test() ->
    State = #{},
    with_renew(unavailable, fun() ->
        ?assertEqual(
            {reply, {close, 1013, <<"session_check_unavailable">>}, State},
            websocket_handler:websocket_handle({text, <<"PING">>}, State)
        )
    end).
