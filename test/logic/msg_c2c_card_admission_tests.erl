%%-------------------------------------------------------------------
%%% #325 面聊记录卡片（T17 分享卡）的 Journal C2C 受理契约（独立套件：
%%% 主受理套件 msg_c2c_logic_tests 已超文件行数棘轮上限，只许缩）。
%%% 受理链 handler -> msg_c2c_logic:c2c -> journal_text_context，共享
%%% msg_c2c_journal_fixture.hrl 的 WAL-only harness。
%%%-------------------------------------------------------------------
-module(msg_c2c_card_admission_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").
-include("msg_c2c_journal_fixture.hrl").

%% #325：面聊记录卡片（T17 分享卡）在 Journal 通道逐键放行——受控定位
%% 载荷（content/title/record_id 数字串）与 text 同一受理链，落定即投递。
c2c_talk_record_card_commits_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{
            peer_checks => [],
            agent_reply => false,
            lease_result => {ok, test_lease, c2c_wal_proof()},
            append_result => {ok, new, c2c_wal_partition(), 1}
        }),
        fun() ->
            MsgId = <<"msg_c2c_card_001">>,
            Stamped = message_ds:stamp_sender_device(
                c2c_wal_card_data(), #{did => <<"server-device">>, dtype => <<"android">>}
            ),
            ?assertEqual(ok, msg_c2c_logic:c2c(MsgId, 123, Stamped)),
            Ack = receive_journal_ack(MsgId),
            ?assertEqual(<<"C2C_SERVER_ACK">>, maps:get(<<"type">>, Ack)),
            Context = meck:capture(1, msg_journal_writer, append_context_with_lease, 4, 1),
            ?assertEqual(<<"talk_record_card">>, maps:get(msg_type, Context)),
            PayloadJson = jsone:decode(maps:get(payload_json, Context), [{object_format, map}]),
            ?assertEqual(
                #{
                    <<"content">> => <<"面聊记录"/utf8>>,
                    <<"title">> => <<"面聊记录"/utf8>>,
                    <<"record_id">> => <<"9007199254740993">>
                },
                PayloadJson
            )
        end
    ).

%% 卡片只认纯定位形态：引用/焚毁元数据（payload 回声键或顶层 expire_secs）
%% 都会被投递回放面拒脸——落定不可达的消息必须在受理面直接拒绝。
c2c_talk_record_card_rejects_metadata_test_() ->
    [
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"reply_to">> => <<"m-1">>}))
            end)
        ),
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"expire_secs">> => 60}))
            end)
        ),
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(top_level_expire_card())
            end)
        )
    ].

%% record_id 必须是非空十进制数字串（与客户端 sender 的正则同口径）。
c2c_talk_record_card_rejects_bad_locator_test_() ->
    [
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"record_id">> => <<"12ab">>}))
            end)
        ),
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"record_id">> => <<>>}))
            end)
        ),
        ?_test(
            ?WITH_MECKS(card_reject_mecks(), fun() ->
                assert_card_rejected(card_data_with(#{<<"record_id">> => 123}))
            end)
        )
    ].

card_reject_mecks() ->
    c2c_journal_mecks(#{peer_checks => [], agent_reply => false}).

card_data_with(PayloadOverrides) ->
    Data = c2c_wal_card_data(),
    Payload = maps:get(<<"payload">>, Data),
    Data#{<<"payload">> => maps:merge(Payload, PayloadOverrides)}.

top_level_expire_card() ->
    (card_data_with(#{}))#{<<"expire_secs">> => 60}.

assert_card_rejected(Data) ->
    MsgId = <<"msg_c2c_card_reject">>,
    Stamped = message_ds:stamp_sender_device(
        Data, #{did => <<"server-device">>, dtype => <<"android">>}
    ),
    Result = msg_c2c_logic:c2c(MsgId, 123, Stamped),
    assert_service_unavailable(MsgId, Result),
    ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)).

%% Real friend/denylist facts gate lives in msg_journal_lease_repo:read/5
%% (covered by msg_journal_m05_lease_pg_tests); the WAL lease boundary is
%% fail-closed and the send path no longer calls friend_ds.
c2c_not_friend_returns_reply_test_() ->
    ?WITH_MECKS(
        c2c_journal_mecks(#{lease_result => {error, denied}}),
        fun() ->
            MsgId = <<"msg_c2c_card_not_friend">>,
            Stamped = message_ds:stamp_sender_device(
                c2c_wal_card_data(), #{did => <<"server-device">>, dtype => <<"android">>}
            ),
            Result = msg_c2c_logic:c2c(MsgId, 123, Stamped),
            assert_service_unavailable(MsgId, Result),
            ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4))
        end
    ).
