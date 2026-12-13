-module(msg_journal_c2c_cutover_tests).
-include_lib("eunit/include/eunit.hrl").

explicit_unowned_requires_cutover_test() ->
    with_mocked_owner({ok, {ok, unowned}, node_a}, fun() ->
        ?assertEqual(unowned, msg_c2c_logic:journal_cutover_route(101, 202))
    end).

active_cutover_uses_journal_route_test() ->
    Mapping = #{
        partition_key => <<"c2c:101:202">>,
        tenant => <<"tenant-a">>,
        cutover_epoch => 7,
        journal_start_seq => 1,
        conv_start_seq => 901,
        legacy_high_water_seq => 900
    },
    with_mocked_owner({ok, {ok, Mapping}, node_a}, fun() ->
        ?assertEqual(
            {journal, Mapping},
            msg_c2c_logic:journal_cutover_route(101, 202)
        )
    end).

unknown_owner_must_not_fall_back_to_postgres_test_() ->
    {timeout, 5, fun() ->
        with_mocked_owner({timeout, journal_server}, fun() ->
            ?assertEqual(
                unavailable,
                msg_c2c_logic:journal_cutover_route(101, 202)
            )
        end)
    end}.

invalid_owner_result_must_not_fall_back_to_postgres_test() ->
    with_mocked_owner({ok, {error, partition_owner_mismatch}, node_a}, fun() ->
        ?assertEqual(
            unavailable,
            msg_c2c_logic:journal_cutover_route(101, 202)
        )
    end).

ordinary_text_payload_is_narrowly_admitted_test() ->
    Payload = #{
        <<"content">> => <<"hello">>,
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>
    },
    ?assert(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

payload_with_burn_echo_keys_is_admitted_test() ->
    %% PG30 quote/burn 白名单扩展：payload 内 burn 回声键（客户端 metadata
    %% 形态）放行；权威时长在信封顶层 expire_secs。
    Payload = #{
        <<"content">> => <<"hello">>,
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>,
        <<"expire_secs">> => 60,
        <<"burn">> => true,
        <<"burn_after_ms">> => 60000
    },
    ?assert(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

payload_with_quote_keys_is_admitted_test() ->
    Payload = #{
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>,
        <<"quote_text">> => <<"re: hello">>,
        <<"quote_msg">> => #{<<"id">> => <<"src-1">>},
        <<"quote_msg_author_name">> => <<"peer">>
    },
    ?assert(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

payload_with_extra_business_fields_is_rejected_test() ->
    Payload = #{
        <<"content">> => <<"hello">>,
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>,
        <<"coupon_code">> => <<"x">>
    },
    ?assertNot(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

quote_text_and_plain_text_are_mutually_exclusive_test() ->
    Payload = #{
        <<"text">> => <<"hello">>,
        <<"quote_text">> => <<"re: hello">>,
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>
    },
    ?assertNot(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

%%%===================================================================
%%% journal_text_context：quote/burn 元数据进 journal 事件
%%%===================================================================

client_send_timestamp_is_not_part_of_the_journal_payload_test() ->
    Data = text_data(),
    Payload = maps:get(<<"payload">>, Data),
    First = Data#{<<"payload">> := Payload#{<<"client_send_ts">> => 1764500000123}},
    {ok, Context, _} = msg_c2c_logic:journal_text_context(<<"same">>, 101, 202, First),
    {ok, Retry, _} = msg_c2c_logic:journal_text_context(<<"same">>, 101, 202, Data),
    ?assertEqual(maps:get(payload_json, Retry), maps:get(payload_json, Context)),
    Malformed = First#{<<"payload">> := Payload#{<<"unexpected">> => true}},
    ?assertMatch(
        {error, unsupported_journal_c2c_message},
        msg_c2c_logic:journal_text_context(<<"bad">>, 101, 202, Malformed)
    ).

burn_context_carries_accepted_at_anchored_expire_at_test() ->
    Data = (text_data())#{<<"expire_secs">> => 60},
    {ok, Context, _Event} = msg_c2c_logic:journal_text_context(<<"m-burn">>, 101, 202, Data),
    AcceptedMs = elib_dt:rfc3339_to(maps:get(accepted_at, Context), millisecond),
    ExpireMs = elib_dt:rfc3339_to(maps:get(expire_at, Context), millisecond),
    ?assert(is_integer(AcceptedMs)),
    %% R05-A：期限锚定服务端接受时刻（非客户端 created_at / 投影时点）
    ?assertEqual(60000, ExpireMs - AcceptedMs).

invalid_expire_secs_is_ignored_not_fatal_test() ->
    %% 非白名单时长与 legacy 语义一致：忽略自毁元数据，消息照常受理
    Data = (text_data())#{<<"expire_secs">> => 7},
    {ok, Context, _Event} = msg_c2c_logic:journal_text_context(<<"m-burn7">>, 101, 202, Data),
    ?assertEqual(null, maps:get(expire_at, Context)).

reply_context_passes_through_msg_id_test() ->
    Data = (text_data())#{<<"reply_to">> => #{<<"msg_id">> => <<"src-9">>}},
    {ok, Context, _Event} = msg_c2c_logic:journal_text_context(<<"m-reply">>, 101, 202, Data),
    ?assertEqual(<<"src-9">>, maps:get(reply_to_msg_id, Context)),
    %% journal 受理不查 PG：from_id/snippet 置 null，同会话完整性由 PG 读取
    %% 面 visible_reply_snippet_sql 的会话配对约束兜底
    ?assertEqual(null, maps:get(reply_to_from_id, Context)),
    ?assertEqual(null, maps:get(reply_snippet, Context)).

legacy_quote_payload_without_reply_to_is_admitted_test() ->
    Payload = #{
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>,
        <<"quote_text">> => <<"re: hello">>,
        <<"quote_msg">> => #{<<"id">> => <<"src-legacy">>}
    },
    Data = (text_data(Payload))#{<<"msg_type">> => <<"quote">>},
    {ok, Context, _Event} = msg_c2c_logic:journal_text_context(<<"m-quote">>, 101, 202, Data),
    ?assertEqual(<<"quote">>, maps:get(msg_type, Context)),
    ?assertEqual(<<"src-legacy">>, maps:get(reply_to_msg_id, Context)).

quote_with_top_level_reply_to_is_admitted_test() ->
    Payload = #{
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>,
        <<"quote_text">> => <<"re: hello">>,
        <<"quote_msg">> => #{<<"id">> => <<"src-1">>}
    },
    Data =
        ((text_data(Payload))#{<<"msg_type">> => <<"quote">>})#{
            <<"reply_to">> => #{<<"msg_id">> => <<"src-1">>}
        },
    {ok, Context, _Event} = msg_c2c_logic:journal_text_context(<<"m-quote2">>, 101, 202, Data),
    ?assertEqual(<<"src-1">>, maps:get(reply_to_msg_id, Context)).

malformed_reply_to_is_still_rejected_test() ->
    Data = (text_data())#{<<"reply_to">> => #{<<"msg_id">> => <<>>}},
    ?assertEqual(
        {error, unsupported_journal_c2c_message},
        msg_c2c_logic:journal_text_context(<<"m-badreply">>, 101, 202, Data)
    ).

quote_message_with_plain_text_msg_type_stays_rejected_test() ->
    %% msg_type 未声明为 quote 时 quote_msg 仅是未知业务键：payload 白名单放行
    %% 该键，但 msg_type=text + 无 text 正文仍不符合窄合同 → 拒绝
    Payload = #{
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>,
        <<"quote_msg">> => #{<<"id">> => <<"src-1">>}
    },
    Data = text_data(Payload),
    ?assertEqual(
        {error, unsupported_journal_c2c_message},
        msg_c2c_logic:journal_text_context(<<"m-notquote">>, 101, 202, Data)
    ).

text_data() ->
    text_data(#{
        <<"content">> => <<"hello">>,
        <<"peer_id">> => <<"202">>,
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>
    }).

text_data(Payload) ->
    #{
        <<"to">> => <<"202">>,
        <<"payload">> => Payload,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"created_at">> => 1764500000000,
        %% websocket_handler:stamp_sender_device 盖到信封顶层的发送者设备标识
        <<"sender_did">> => <<"device-a">>,
        <<"sender_dtype">> => <<"android">>
    }.

payload_sender_device_mismatch_is_rejected_test() ->
    Payload = #{
        <<"text">> => <<"hello">>,
        <<"peer_id">> => 202,
        <<"sender_did">> => <<"forged-device">>,
        <<"sender_dtype">> => <<"android">>
    },
    ?assertNot(msg_c2c_logic:journal_plain_text(Payload, 202, <<"device-a">>)).

with_mocked_owner(Result, Fun) ->
    meck:new(msg_journal_writer, [non_strict]),
    meck:expect(msg_journal_writer, c2c_partition_key, fun(101, 202) -> <<"c2c:101:202">> end),
    meck:new(imboy_journal, [non_strict]),
    meck:expect(imboy_journal, partition_cutover, fun(<<"c2c:101:202">>, _Timeout) -> Result end),
    try
        Fun()
    after
        meck:unload(imboy_journal),
        meck:unload(msg_journal_writer)
    end.
