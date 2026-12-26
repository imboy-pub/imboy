-module(msg_journal_c2g_quote_burn_tests).
-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% PG30-ACTIONS-24H T-D：C2G journal 群文本 quote/burn 白名单扩展。
%%% 链路：msg_journal_c2g_send:plain_text（受理）→ msg_journal_writer:
%%% append_group_text（WAL body）→ msg_journal_c2g_event:decode（读出）。
%%% 投影端（msg_journal_c2g_projection）expire_at 锚定事件原始 accepted_at。
%%%===================================================================

%% 受理面：顶层 expire_secs 放行并进受理产物。
plain_text_ignores_client_send_timestamp_test() ->
    Retry = group_text_data(),
    Payload = maps:get(<<"payload">>, Retry),
    First = Retry#{<<"payload">> := Payload#{<<"client_send_ts">> => 1764500000123}},
    ?assertEqual(
        msg_journal_c2g_send:plain_text(20, Retry), msg_journal_c2g_send:plain_text(20, First)
    ).

plain_text_admits_burn_secs_test() ->
    Data = (group_text_data())#{<<"expire_secs">> => 300},
    {ok, Text, Created, Extra} = msg_journal_c2g_send:plain_text(20, Data),
    ?assertEqual(<<"hello group">>, Text),
    ?assert(is_integer(Created)),
    ?assertEqual(#{expire_secs => 300}, Extra).

plain_text_admits_reply_to_test() ->
    ReplyTo = #{<<"msg_id">> => <<"gsrc-1">>, <<"from_id">> => 9},
    Data = (group_text_data())#{<<"reply_to">> => ReplyTo},
    {ok, _Text, _Created, Extra} = msg_journal_c2g_send:plain_text(20, Data),
    ?assertEqual(#{reply_to => #{msg_id => <<"gsrc-1">>, from_id => 9}}, Extra).

plain_text_admits_burn_and_reply_together_test() ->
    Data =
        (group_text_data())#{
            <<"expire_secs">> => 60,
            <<"reply_to">> => #{<<"msg_id">> => <<"gsrc-2">>}
        },
    {ok, _Text, _Created, Extra} = msg_journal_c2g_send:plain_text(20, Data),
    ?assertEqual(
        #{expire_secs => 60, reply_to => #{msg_id => <<"gsrc-2">>, from_id => 0}},
        Extra
    ).

plain_text_strips_burn_echo_payload_keys_test() ->
    %% 客户端 metadata 形态：burn 键在 payload 内（回声），顶层无 expire_secs
    %% ——回声键剥离后正文唯一，照常受理且不产生元数据（与 legacy 语义一致：
    %% 权威时长只在顶层）。
    Data = group_text_data(#{
        <<"text">> => <<"hello group">>,
        <<"peer_id">> => 20,
        <<"burn">> => true,
        <<"burn_after_ms">> => 60000,
        <<"expire_secs">> => 60
    }),
    {ok, _Text, _Created, Extra} = msg_journal_c2g_send:plain_text(20, Data),
    ?assertEqual(#{}, Extra).

plain_text_rejects_non_whitelisted_expire_secs_test() ->
    Data = (group_text_data())#{<<"expire_secs">> => 7},
    ?assertEqual(unsupported, msg_journal_c2g_send:plain_text(20, Data)).

plain_text_rejects_malformed_reply_to_test() ->
    Data = (group_text_data())#{<<"reply_to">> => <<"not-a-map">>},
    ?assertEqual(unsupported, msg_journal_c2g_send:plain_text(20, Data)).

plain_text_rejects_unknown_payload_keys_still_test() ->
    Data = group_text_data(#{
        <<"text">> => <<"hello group">>,
        <<"peer_id">> => 20,
        <<"coupon_code">> => <<"x">>
    }),
    ?assertEqual(unsupported, msg_journal_c2g_send:plain_text(20, Data)).

plain_text_without_meta_keeps_legacy_shape_test() ->
    {ok, _Text, Created, Extra} = msg_journal_c2g_send:plain_text(20, group_text_data()),
    ?assertEqual(#{}, Extra),
    ?assert(is_integer(Created)).

%%%===================================================================
%%% WAL 写入边：append_group_text 编码可选键（additive），旧形态逐位不变。
%%%===================================================================

append_group_text_encodes_meta_keys_test_() ->
    {timeout, 10, fun() ->
        meck:new(imboy_journal, [non_strict, no_link]),
        meck:new(msg_archive_repo, [non_strict, no_link]),
        meck:expect(imboy_journal, group_send_context, fun(_Group, _Epoch, _Proof, _T) ->
            {ok, {ok, #{member_version => 3, recipient_uids => [7, 20]}}, leader}
        end),
        meck:expect(imboy_journal, append_group_with_sequence, fun(
            Request, _Group, _Epoch, _V, _P, _B
        ) ->
            self() ! {wal_body, maps:get(payload, Request)},
            EventId = maps:get(event_id, Request),
            {ok, {ok, committed, EventId, maps:get(partition_key, Request), 1, 104}, leader}
        end),
        meck:expect(msg_archive_repo, conv_key, fun(<<"c2g">>, 7, 20) -> <<"c2g:7:20">> end),
        try
            Mapping = #{cutover_epoch => 1, journal_start_seq => 1, conv_start_seq => 100},
            Proof = #{actor => 7, device => <<"dev-a">>},
            Body = #{
                group_id => 20,
                from_id => 7,
                sender_did => <<"dev-a">>,
                msg_id => <<"gm-1">>,
                text => <<"hello group">>,
                created_at => 1764500000000,
                expire_secs => 60,
                reply_to => #{<<"msg_id">> => <<"gsrc-1">>, <<"from_id">> => 9}
            },
            {ok, new, 104, _Committed} =
                msg_journal_writer:append_group_text(Body, Mapping, Proof, 5000),
            receive
                {wal_body, Json} ->
                    Decoded = jsone:decode(Json, [{object_format, map}]),
                    ?assertEqual(60, maps:get(<<"expire_secs">>, Decoded)),
                    ?assertEqual(
                        #{<<"msg_id">> => <<"gsrc-1">>, <<"from_id">> => 9},
                        maps:get(<<"reply_to">>, Decoded)
                    ),
                    %% 基础键不丢
                    ?assertEqual(<<"hello group">>, maps:get(<<"text">>, Decoded)),
                    ?assertEqual(20, maps:get(<<"group_id">>, Decoded))
            after 500 ->
                ?assert(false, "wal body not captured")
            end
        after
            meck:unload(imboy_journal),
            meck:unload(msg_archive_repo)
        end
    end}.

append_group_text_without_meta_keeps_legacy_body_test_() ->
    {timeout, 10, fun() ->
        meck:new(imboy_journal, [non_strict, no_link]),
        meck:new(msg_archive_repo, [non_strict, no_link]),
        meck:expect(imboy_journal, group_send_context, fun(_Group, _Epoch, _Proof, _T) ->
            {ok, {ok, #{member_version => 3, recipient_uids => [7, 20]}}, leader}
        end),
        meck:expect(imboy_journal, append_group_with_sequence, fun(
            Request, _Group, _Epoch, _V, _P, _B
        ) ->
            self() ! {wal_body, maps:get(payload, Request)},
            EventId = maps:get(event_id, Request),
            {ok, {ok, committed, EventId, maps:get(partition_key, Request), 1, 100}, leader}
        end),
        meck:expect(msg_archive_repo, conv_key, fun(<<"c2g">>, 7, 20) -> <<"c2g:7:20">> end),
        try
            Mapping = #{cutover_epoch => 1, journal_start_seq => 1, conv_start_seq => 100},
            Proof = #{actor => 7, device => <<"dev-a">>},
            Body = #{
                group_id => 20,
                from_id => 7,
                sender_did => <<"dev-a">>,
                msg_id => <<"gm-2">>,
                text => <<"plain">>,
                created_at => 1764500000000
            },
            {ok, new, 100, _Committed} =
                msg_journal_writer:append_group_text(Body, Mapping, Proof, 5000),
            receive
                {wal_body, Json} ->
                    Decoded = jsone:decode(Json, [{object_format, map}]),
                    ?assertEqual(6, map_size(Decoded)),
                    ?assertNot(maps:is_key(<<"expire_secs">>, Decoded)),
                    ?assertNot(maps:is_key(<<"reply_to">>, Decoded))
            after 500 ->
                ?assert(false, "wal body not captured")
            end
        after
            meck:unload(imboy_journal),
            meck:unload(msg_archive_repo)
        end
    end}.

append_group_text_rejects_invalid_meta_shape_test() ->
    Mapping = #{cutover_epoch => 1, journal_start_seq => 1, conv_start_seq => 100},
    Proof = #{actor => 7, device => <<"dev-a">>},
    Bad = #{
        group_id => 20,
        from_id => 7,
        sender_did => <<"dev-a">>,
        msg_id => <<"gm-3">>,
        text => <<"plain">>,
        created_at => 1764500000000,
        reply_to => <<"not-a-map">>
    },
    ?assertEqual(
        {error, invalid_group_text},
        msg_journal_writer:append_group_text(Bad, Mapping, Proof, 5000)
    ).

%%%===================================================================
%%% 读出边：decode 透出可选元数据；非法形态 fail-closed。
%%%===================================================================

archived_group_text_is_normalized_at_read_time_test() ->
    Payload = #{<<"content">> => <<"legacy">>, <<"origin">> => #{<<"kind">> => <<"fixture">>}},
    Legacy = #{<<"msg_type">> => <<"text">>, <<"payload">> => Payload},
    Modern = Legacy#{<<"payload">> := Payload#{<<"text">> => <<"legacy">>}},
    ?assertEqual(Modern, msg_journal_c2g_event:normalize_history_text(Legacy)),
    ?assertEqual(
        Modern,
        msg_journal_c2g_event:normalize_history_text(Legacy#{<<"payload">> := jsone:encode(Payload)})
    ),
    Retained = [
        Legacy#{<<"payload">> := Payload#{<<"text">> => <<"preferred">>}},
        Legacy#{<<"e2ee">> => #{<<"ciphertext">> => <<"opaque">>}},
        Legacy#{<<"status">> => 30},
        Legacy#{<<"history_action">> => <<"revoke">>},
        Legacy#{<<"payload">> := Payload#{<<"action">> => <<"message_revoke_ack">>}},
        Legacy#{<<"payload">> := Payload#{<<"content">> => <<>>}},
        Legacy#{<<"msg_type">> := <<"link_card">>},
        Legacy#{<<"chat_type">> => <<"c2c">>}
    ],
    lists:foreach(
        fun(Row) -> ?assertEqual(Row, msg_journal_c2g_event:normalize_history_text(Row)) end,
        Retained
    ).

decode_surfaces_burn_and_reply_meta_test() ->
    Body = jsone:encode(#{
        <<"group_id">> => 20,
        <<"from_id">> => 7,
        <<"msg_id">> => <<"gm-1">>,
        <<"created_at">> => 1764500000000,
        <<"sender_did">> => <<"dev-a">>,
        <<"text">> => <<"hello group">>,
        <<"expire_secs">> => 60,
        <<"reply_to">> => #{<<"msg_id">> => <<"gsrc-1">>, <<"from_id">> => 9}
    }),
    {ok, Decoded} = msg_journal_c2g_event:decode(1, Body),
    ?assertEqual(60, maps:get(expire_secs, Decoded)),
    ?assertEqual(#{msg_id => <<"gsrc-1">>, from_id => 9}, maps:get(reply_to, Decoded)),
    %% 基础字段保持
    ?assertEqual(<<"text">>, maps:get(msg_type, Decoded)),
    ?assertEqual(
        #{<<"content">> => <<"hello group">>, <<"text">> => <<"hello group">>},
        maps:get(payload, Decoded)
    ).

decode_without_meta_matches_legacy_shape_test() ->
    Body = jsone:encode(#{
        <<"group_id">> => 20,
        <<"from_id">> => 7,
        <<"msg_id">> => <<"gm-2">>,
        <<"created_at">> => 1764500000000,
        <<"sender_did">> => <<"dev-a">>,
        <<"text">> => <<"plain">>
    }),
    {ok, Decoded} = msg_journal_c2g_event:decode(1, Body),
    ?assertEqual(7, map_size(Decoded)),
    ?assertNot(maps:is_key(expire_secs, Decoded)),
    ?assertNot(maps:is_key(reply_to, Decoded)).

decode_rejects_malformed_meta_test() ->
    Base = #{
        <<"group_id">> => 20,
        <<"from_id">> => 7,
        <<"msg_id">> => <<"gm-4">>,
        <<"created_at">> => 1764500000000,
        <<"sender_did">> => <<"dev-a">>,
        <<"text">> => <<"plain">>
    },
    BadSecs = jsone:encode(Base#{<<"expire_secs">> => <<"60">>}),
    ?assertEqual({error, invalid_c2g_journal_event}, msg_journal_c2g_event:decode(1, BadSecs)),
    BadReply = jsone:encode(Base#{<<"reply_to">> => #{<<"msg_id">> => <<>>}}),
    ?assertEqual({error, invalid_c2g_journal_event}, msg_journal_c2g_event:decode(1, BadReply)).

%%%===================================================================
%%% 投影端 burn 时点保真：expire_at = 事件原始 accepted_at + expire_secs
%%% （R05-A 基准 accepted_at；非投影执行时点，重放结果确定）。
%%% 直接复用 msg_burn_logic:calc_expire_at 的既有接线，此处验证接线公式。
%%%===================================================================

burn_expire_at_is_accepted_at_anchored_test() ->
    AcceptedRfc = <<"2026-12-08T10:00:00.000Z">>,
    ?assertEqual(
        <<"2026-12-08T10:05:00.000Z">>,
        msg_burn_logic:calc_expire_at(AcceptedRfc, 300)
    ),
    %% 无时长/0 = 不自毁
    ?assertEqual(null, msg_burn_logic:calc_expire_at(AcceptedRfc, undefined)),
    ?assertEqual(null, msg_burn_logic:calc_expire_at(AcceptedRfc, 0)).

%%%===================================================================
%%% Helpers
%%%===================================================================

group_text_data() ->
    group_text_data(#{
        <<"text">> => <<"hello group">>,
        <<"peer_id">> => 20
    }).

group_text_data(Payload) ->
    #{
        <<"to">> => <<"20">>,
        <<"payload">> => Payload,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"created_at">> => 1764500000000,
        <<"sender_did">> => <<"dev-a">>,
        <<"sender_dtype">> => <<"android">>
    }.

%% D01: only a top-level TTL uses server acceptance time. The same WAL
%% envelope must be safe both on a live socket and in an offline page.
burn_delivery_test_() ->
    [
        {timeout, 20, fun() -> pure_mock_fixture:run(fun() -> with_burn_events(Check) end) end}
     || Check <-
            [fun live_metadata/3, fun expired_socket/3, fun expired_page/3]
    ].

with_burn_events(Check) ->
    Now = erlang:system_time(millisecond),
    Expired = burn_event(1, Now - 5000, Now),
    Live = burn_event(2, Now, Now - 60000),
    Proof = #{expires_at_ms => Now + 30000},
    pure_mock_fixture:with_mocks(
        [
            {msg_journal_ws_session, [
                {proof, 1, fun(_) -> {ok, Proof} end},
                {same_authority, 2, fun(A, B) -> A =:= B end}
            ]},
            {imboy_journal, [
                {group_replay_ranges, 2, fun(_, _) -> {ok, {ok, [{20, 1, 1, 2}]}, leader} end},
                {read_partition_page, 4, fun(<<"c2g:20">>, 1, 2, _) ->
                    {ok, {ok, [Expired, Live]}, leader}
                end},
                {check_group_replay_tenure, 5, fun(20, 1, #{partition_seq := Seq}, _, _) ->
                    {ok, {ok, pending, Seq, 1}, leader}
                end},
                {group_action_replay_ranges, 2, fun(_, _) -> {ok, {ok, []}, leader} end},
                {check_session_lease, 2, fun(_, _) -> {ok, ok, leader} end}
            ]}
        ],
        fun() -> Check(#{current_uid => 8}, Expired, Live) end
    ).

burn_event(Seq, Accepted, Created) ->
    Id = integer_to_binary(Seq),
    #{
        event_type => <<"message.c2g.accepted">>,
        schema_version => 1,
        accepted_at_ms => Accepted,
        recipient_uids => [8],
        partition_seq => Seq,
        event_id => <<"c2g:", Id/binary>>,
        payload => jsone:encode(#{
            <<"group_id">> => 20,
            <<"from_id">> => 7,
            <<"msg_id">> => Id,
            <<"created_at">> => Created,
            <<"sender_did">> => <<"dev-a">>,
            <<"text">> => <<"body">>,
            <<"expire_secs">> => 5,
            <<"reply_to">> => #{<<"msg_id">> => <<"ref">>, <<"from_id">> => 7}
        })
    }.

live_metadata(Auth, _, Live) ->
    {ok, Binary} = msg_journal_c2g_delivery:frame(20, 1, Live, Auth),
    check_live(jsone:decode(Binary), Live).

expired_socket(Auth, Expired, _) ->
    ?assertEqual({error, expired}, msg_journal_c2g_delivery:frame(20, 1, Expired, Auth)).

expired_page(Auth, _, Live) ->
    {ok, #{<<"list">> := Rows, <<"total">> := Count}} =
        msg_journal_c2g_offline:page(Auth, <<"wal:0:0">>, 3),
    ?assertEqual(1, Count),
    [Row] = Rows,
    check_live(Row, Live).

check_live(Frame, #{accepted_at_ms := Accepted}) ->
    Expires = Accepted + 5000,
    ?assertMatch(
        #{
            <<"conv_seq">> := 2,
            <<"expire_at">> := Expires,
            <<"reply_to">> := #{<<"msg_id">> := <<"ref">>, <<"from_id">> := 7}
        },
        Frame
    ).

burn_expiry_boundary_test() ->
    Frame = #{<<"expire_at">> => 5000},
    ?assert(msg_journal_c2g_delivery:unexpired(Frame, 4999)),
    ?assertNot(msg_journal_c2g_delivery:unexpired(Frame, 5000)),
    ?assertNot(msg_journal_c2g_delivery:unexpired(Frame, 5001)),
    LocalOnly = #{<<"payload">> => #{<<"expire_secs">> => 5, <<"burn">> => true}},
    ?assert(msg_journal_c2g_delivery:unexpired(LocalOnly, 999999)).

enterprise_group_origin_requires_admitted_event_test() ->
    Body = #{
        <<"group_id">> => 19,
        <<"from_id">> => 101,
        <<"sender_did">> => <<"enterprise-http:v1">>,
        <<"msg_id">> => <<"enterprise-19">>,
        <<"created_at">> => 1234,
        <<"text">> => <<"text">>,
        <<"enterprise_attribution">> => #{
            <<"organization_id">> => 2,
            <<"source_kind">> => <<"application">>,
            <<"source_id">> => 1,
            <<"sender_kind">> => <<"human">>,
            <<"row_id">> => 7
        }
    },
    Event = #{schema_version => 1, payload => jsone:encode(Body)},
    ?assertEqual({error, invalid_c2g_journal_event}, msg_journal_c2g_event:decode_event(Event)),
    ?assertMatch(
        {ok, #{
            payload := #{
                <<"content">> := <<"text">>,
                <<"origin">> := #{
                    <<"kind">> := <<"enterprise_application">>,
                    <<"application_id">> := 1,
                    <<"sender_kind">> := <<"human">>,
                    <<"sender_user_id">> := 101
                }
            }
        }},
        msg_journal_c2g_event:decode_event(Event#{enterprise_admitted => true})
    ).

agent_card_requires_server_context_test() ->
    Card = #{<<"task_id">> => <<"local-task">>, <<"status">> => <<"approved">>},
    Wire = group_text_data(#{
        <<"text">> => <<"done">>, <<"content">> => <<"done">>, <<"agent_task">> => Card
    }),
    ?assertEqual(unsupported, msg_journal_c2g_send:plain_text(20, Wire)),
    ?assertMatch(
        {ok, <<"done">>, _, #{agent_task_card := Card}},
        msg_journal_c2g_send:plain_text(20, Wire#{agent_task_card => Card})
    ).
