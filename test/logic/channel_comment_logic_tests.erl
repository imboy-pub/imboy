-module(channel_comment_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

create_parent_id_contract_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                %% G-C13：channel.status 门缺省放行（本套件只测 parent_id 契约）
                {find_by_id, 2, fun(42, <<"status">>) -> #{<<"status">> => 1} end}
            ]},
            {channel_logic_common, [
                {resolve_channel_id, 1, fun(_) -> 42 end},
                {ensure_channel_content_access, 2, fun(_, _) -> ok end}
            ]},
            {channel_message_ds, [{find_by_id, 1, fun(_) -> #{<<"channel_id">> => 42} end}]},
            {user_ds, [{find_by_id, 2, fun(_, _) -> #{} end}]},
            {channel_comment_ds, [
                {add, 1, fun(Data) -> {ok, maps:get(<<"parent_id">>, Data)} end},
                {find_by_id, 1, fun(Id) -> #{<<"parent_id">> => Id} end}
            ]}
        ],
        fun() ->
            Valid = [
                {0, 0},
                {<<"0">>, 0},
                {9007199254740993, 9007199254740993},
                {<<"9007199254740993">>, 9007199254740993},
                {<<"9223372036854775807">>, 9223372036854775807}
            ],
            lists:foreach(
                fun({Input, Expected}) ->
                    ?assertEqual(
                        {ok, #{<<"parent_id">> => Expected}},
                        channel_comment_logic:create(1001, <<"42">>, <<"99">>, <<"ok">>, Input)
                    )
                end,
                Valid
            ),
            Invalid = [
                -1,
                <<"-1">>,
                9223372036854775808,
                <<"9223372036854775808">>,
                1.5,
                <<"1.5">>,
                <<"abc">>,
                <<>>,
                null
            ],
            lists:foreach(
                fun(Input) ->
                    ?assertMatch(
                        {error, {400, _}},
                        channel_comment_logic:create(1001, <<"42">>, <<"99">>, <<"ok">>, Input)
                    )
                end,
                Invalid
            ),
            ?assertEqual(length(Valid), meck:num_calls(channel_comment_ds, add, 1))
        end
    ).

paid_comment_like_requires_content_access_test_() ->
    ?WITH_MECKS(
        [
            {channel_comment_ds, [
                {'find_by_id', 1, fun(7001) -> #{<<"channel_id">> => 42} end},
                {'like', 1, fun(_CommentId) -> {ok, 1} end}
            ]},
            {channel_logic_common, [
                {'ensure_channel_content_access', 2, fun(1001, 42) ->
                    {error, <<"付费频道需要先购买"/utf8>>}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"付费频道需要先购买"/utf8>>},
                channel_comment_logic:like(1001, 7001)
            ),
            ?assertEqual(0, meck:num_calls(channel_comment_ds, like, 1))
        end
    ).

paid_comment_unlike_requires_content_access_test_() ->
    ?WITH_MECKS(
        [
            {channel_comment_ds, [
                {'find_by_id', 1, fun(7001) -> #{<<"channel_id">> => 42} end},
                {'unlike', 1, fun(_CommentId) -> {ok, 0} end}
            ]},
            {channel_logic_common, [
                {'ensure_channel_content_access', 2, fun(1001, 42) ->
                    {error, <<"付费频道需要先购买"/utf8>>}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"付费频道需要先购买"/utf8>>},
                channel_comment_logic:unlike(1001, 7001)
            ),
            ?assertEqual(0, meck:num_calls(channel_comment_ds, unlike, 1))
        end
    ).

comment_like_after_content_access_updates_count_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                %% G-C13：channel.status 门缺省放行（本套件只测点赞计数语义）
                {find_by_id, 2, fun(42, <<"status">>) -> #{<<"status">> => 1} end}
            ]},
            {channel_comment_ds, [
                {'find_by_id', 1, fun(7001) -> #{<<"channel_id">> => 42} end},
                {'like', 1, fun(7001) -> {ok, 3} end}
            ]},
            {channel_logic_common, [
                {'ensure_channel_content_access', 2, fun(1001, 42) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(ok, channel_comment_logic:like(1001, 7001)),
            ?assertEqual(1, meck:num_calls(channel_comment_ds, like, 1))
        end
    ).

comment_like_missing_comment_is_rejected_test_() ->
    ?WITH_MECKS(
        [
            {channel_comment_ds, [
                {'find_by_id', 1, fun(7001) -> {error, not_found} end},
                {'like', 1, fun(_CommentId) -> {ok, 1} end}
            ]},
            {channel_logic_common, [
                {'ensure_channel_content_access', 2, fun(_, _) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"评论不存在"/utf8>>},
                channel_comment_logic:like(1001, 7001)
            ),
            ?assertEqual(0, meck:num_calls(channel_logic_common, ensure_channel_content_access, 2)),
            ?assertEqual(0, meck:num_calls(channel_comment_ds, like, 1))
        end
    ).

%% ===================================================================
%% G-C04（2026-12-08 四链路复审）：评论创建必须过审核门
%% 对照消息侧 do_publish_after_images / inspect_edit 的同型接入：
%% moderation_business:inspect_channel/4 —— {blocked,_} 拒绝、{error,_}
%% 透传、其余放行；{queued,Hits} 先发后审（入队复核，fail-open）。
%% 评论无独立编辑入口（handler 仅 create/list/delete/like/unlike）。
%% ===================================================================

gc04_mocks() ->
    [
        {channel_ds, [
            %% G-C13：channel.status 门缺省放行（本组只测审核门语义）
            {find_by_id, 2, fun(42, <<"status">>) -> #{<<"status">> => 1} end}
        ]},
        {channel_logic_common, [
            {resolve_channel_id, 1, fun(_) -> 42 end},
            {ensure_channel_content_access, 2, fun(_, _) -> ok end}
        ]},
        {channel_message_ds, [{find_by_id, 1, fun(_) -> #{<<"channel_id">> => 42} end}]},
        {user_ds, [{find_by_id, 2, fun(_, _) -> #{<<"nickname">> => <<"u">>} end}]},
        {channel_comment_ds, [
            {add, 1, fun(_Data) -> {ok, 7002} end},
            {find_by_id, 1, fun(7002) -> #{<<"id">> => 7002, <<"content">> => <<"c">>} end}
        ]}
    ].

gc04_moderation_blocked_rejects_comment_create_test_() ->
    ?WITH_MECKS(
        [
            {moderation_business, [
                {inspect_channel, 4, fun(_, _, _, _) -> {blocked, [#{<<"word">> => <<"x">>}]} end}
            ]}
            | gc04_mocks()
        ],
        fun() ->
            ?assertEqual(
                {error, <<"内容包含违规词汇，评论失败"/utf8>>},
                channel_comment_logic:create(1001, <<"42">>, <<"99">>, <<"badword">>, 0)
            ),
            ?assertEqual(0, meck:num_calls(channel_comment_ds, add, 1))
        end
    ).

gc04_moderation_error_rejects_comment_create_test_() ->
    ?WITH_MECKS(
        [
            {moderation_business, [
                {inspect_channel, 4, fun(_, _, _, _) -> {error, <<"无法确认内容可见性"/utf8>>} end}
            ]}
            | gc04_mocks()
        ],
        fun() ->
            ?assertEqual(
                {error, <<"无法确认内容可见性"/utf8>>},
                channel_comment_logic:create(1001, <<"42">>, <<"99">>, <<"c">>, 0)
            ),
            ?assertEqual(0, meck:num_calls(channel_comment_ds, add, 1))
        end
    ).

gc04_moderation_allowed_creates_comment_test_() ->
    ?WITH_MECKS(
        [
            {moderation_business, [
                {inspect_channel, 4, fun(42, <<"text">>, Content, #{}) when is_binary(Content) ->
                    allow
                end}
            ]}
            | gc04_mocks()
        ],
        fun() ->
            {ok, Comment} = channel_comment_logic:create(1001, <<"42">>, <<"99">>, <<"c">>, 0),
            ?assertEqual(7002, maps:get(<<"id">>, Comment)),
            %% 送审形状与消息侧完全同型：(ChannelId, MsgType, Content, Payload)
            ?assertEqual(1, meck:num_calls(moderation_business, inspect_channel, 4))
        end
    ).

gc04_moderation_queued_enqueues_review_test_() ->
    ?WITH_MECKS(
        [
            {moderation_business, [
                {inspect_channel, 4, fun(_, _, _, _) -> {queued, [#{<<"word">> => <<"m">>}]} end},
                {bind_version, 2, fun(V, _Ver) -> V end}
            ]},
            {moderation_policy, [
                {enqueue, 7, fun(channel_message, 7002, 42, 1001, <<>>, Content, Hits) ->
                    ?assertEqual(<<"m">>, Content),
                    ?assertMatch([#{<<"word">> := <<"m">>}], Hits),
                    ok
                end}
            ]}
            | gc04_mocks()
        ],
        fun() ->
            {ok, _Comment} = channel_comment_logic:create(1001, <<"42">>, <<"99">>, <<"m">>, 0),
            ?assertEqual(1, meck:num_calls(moderation_policy, enqueue, 7))
        end
    ).

%% ===================================================================
%% G-C13（2026-12-08 四链路复审）主腿：归档频道内容写路径一致性
%% publish 已拒归档（channel.status≠1）；评论面四条写入口（建/删/点赞/
%% 取消点赞）补同一状态门，稳定错误码 980（workspace_guard 归档拒绝同码）。
%% personal 频道不在 workspace_guard 射程内，必须走 channel.status 门。
%% ===================================================================

gc13_archived_channel_mocks(Status) ->
    [
        {channel_ds, [
            {find_by_id, 2, fun(42, <<"status">>) -> #{<<"status">> => Status} end}
        ]},
        {channel_logic_common, [
            {resolve_channel_id, 1, fun(_) -> 42 end},
            {ensure_channel_content_access, 2, fun(_, _) -> ok end}
        ]},
        {channel_message_ds, [{find_by_id, 1, fun(_) -> #{<<"channel_id">> => 42} end}]},
        {user_ds, [{find_by_id, 2, fun(_, _) -> #{<<"nickname">> => <<"u">>} end}]},
        {moderation_business, [
            {inspect_channel, 4, fun(_, _, _, _) -> allow end}
        ]},
        {channel_comment_ds, [
            {add, 1, fun(_Data) -> {ok, 7003} end},
            {find_by_id, 1, fun(7003) ->
                #{<<"id">> => 7003, <<"user_id">> => 1001, <<"channel_id">> => 42}
            end},
            {delete, 1, fun(_Id) -> {ok, 1} end},
            {like, 1, fun(_Id) -> {ok, 1} end},
            {unlike, 1, fun(_Id) -> {ok, 1} end}
        ]}
    ].

gc13_archived_channel_rejects_comment_create_test_() ->
    ?WITH_MECKS(gc13_archived_channel_mocks(0), fun() ->
        ?assertMatch(
            {error, {980, _}},
            channel_comment_logic:create(1001, <<"42">>, <<"99">>, <<"c">>, 0)
        ),
        ?assertEqual(0, meck:num_calls(channel_comment_ds, add, 1))
    end).

gc13_archived_channel_rejects_comment_delete_test_() ->
    ?WITH_MECKS(gc13_archived_channel_mocks(0), fun() ->
        ?assertMatch(
            {error, {980, _}},
            channel_comment_logic:delete(1001, 7003)
        ),
        ?assertEqual(0, meck:num_calls(channel_comment_ds, delete, 1))
    end).

gc13_archived_channel_rejects_comment_like_test_() ->
    ?WITH_MECKS(gc13_archived_channel_mocks(0), fun() ->
        ?assertMatch(
            {error, {980, _}},
            channel_comment_logic:like(1001, 7003)
        ),
        ?assertEqual(0, meck:num_calls(channel_comment_ds, like, 1))
    end).

gc13_archived_channel_rejects_comment_unlike_test_() ->
    ?WITH_MECKS(gc13_archived_channel_mocks(0), fun() ->
        ?assertMatch(
            {error, {980, _}},
            channel_comment_logic:unlike(1001, 7003)
        ),
        ?assertEqual(0, meck:num_calls(channel_comment_ds, unlike, 1))
    end).

gc13_active_channel_allows_comment_create_test_() ->
    ?WITH_MECKS(gc13_archived_channel_mocks(1), fun() ->
        ?assertMatch(
            {ok, _},
            channel_comment_logic:create(1001, <<"42">>, <<"99">>, <<"c">>, 0)
        ),
        ?assertEqual(1, meck:num_calls(channel_comment_ds, add, 1))
    end).
