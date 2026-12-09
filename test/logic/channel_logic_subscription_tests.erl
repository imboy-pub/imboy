-module(channel_logic_subscription_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

purchase_query_error_never_subscribes_test_() ->
    [
        ?WITH_MECKS(
            [
                {channel_ds, [
                    {find_by_id, 2, fun(_, _) ->
                        #{<<"id">> => 42, <<"access_type">> => 1, <<"join_policy">> => 3}
                    end},
                    {subscribe, 2, fun(_, _) -> error(unexpected_subscribe) end}
                ]},
                {channel_logic_common, [{guard_channel_writable, 1, fun(_) -> ok end}]},
                {channel_order_ds, [{has_purchased, 2, fun(_, _) -> {error, Reason} end}]}
            ],
            fun() ->
                ?assertEqual(
                    {error, Expected}, channel_logic_subscription:subscribe(1001, <<"42">>)
                ),
                ?assertEqual(0, meck:num_calls(channel_ds, subscribe, '_'))
            end
        )
     || {Reason, Expected} <- [
            {connection_closed, <<"connection_closed">>},
            {{980, <<"archived">>}, {980, <<"archived">>}}
        ]
    ].

get_unread_summary_success_filters_invalid_rows_test_() ->
    ?WITH_MECKS(
        [
            {channel_subscription_repo, [
                {'count_unread', 1, fun(1001) -> 9 end},
                {'count_unread_channels', 1, fun(1001) -> 2 end},
                {'list_unread_by_uid', 1, fun(1001) ->
                    {ok, [
                        #{<<"channel_id">> => 11, <<"unread_count">> => 8},
                        #{<<"channel_id">> => 12, <<"unread_count">> => 0},
                        #{<<"channel_id">> => -1, <<"unread_count">> => 3},
                        #{<<"channel_id">> => 13, <<"unread_count">> => <<"bad">>}
                    ]}
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_subscription:get_unread_summary(1001),
            ?assertMatch(
                {ok, #{
                    <<"total_unread">> := 9,
                    <<"unread_channels">> := 2,
                    <<"channels">> := [#{<<"channel_id">> := 11, <<"unread_count">> := 8}]
                }},
                Result
            )
        end
    ).

get_unread_summary_returns_error_when_repo_returns_error_test_() ->
    ?WITH_MECKS(
        [
            {channel_subscription_repo, [
                {'count_unread', 1, fun(1001) -> 0 end},
                {'count_unread_channels', 1, fun(1001) -> 0 end},
                {'list_unread_by_uid', 1, fun(1001) ->
                    {error, db_down}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"db_down">>},
                channel_logic_subscription:get_unread_summary(1001)
            )
        end
    ).

get_unread_summary_returns_error_when_repo_returns_unexpected_payload_test_() ->
    ?WITH_MECKS(
        [
            {channel_subscription_repo, [
                {'count_unread', 1, fun(1001) -> 0 end},
                {'count_unread_channels', 1, fun(1001) -> 0 end},
                {'list_unread_by_uid', 1, fun(1001) ->
                    unexpected_payload
                end}
            ]}
        ],
        fun() ->
            Result = channel_logic_subscription:get_unread_summary(1001),
            ?assertMatch({error, _}, Result),
            {error, ErrorBin} = Result,
            ?assert(is_binary(ErrorBin))
        end
    ).

subscribe_preserves_workspace_archived_code_test_() ->
    %% 归档竞态兜底：入口前置检查通过后、DS 同事务守卫拒绝 {error,{980,Msg}}，
    %% logic 层必须保留 tuple 透传给 handler envelope，不得 safe_to_binary 压平。
    ?WITH_MECKS(
        [
            {channel_ds, [
                {'find_by_id', 2, fun(11, _Cols) ->
                    #{<<"id">> => 11, <<"access_type">> => 0, <<"join_policy">> => 0}
                end},
                {'subscribe', 2, fun(11, 1001) ->
                    {error, {980, <<"工作区已归档，写操作被拒绝"/utf8>>}}
                end}
            ]},
            {channel_logic_common, [
                {'guard_channel_writable', 1, fun(11) -> ok end}
            ]},
            {channel_logic_notify, [
                {'notify_channel_subscribed', 2, fun(_, _) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, {980, <<"工作区已归档，写操作被拒绝"/utf8>>}},
                channel_logic_subscription:subscribe(1001, <<"11">>)
            )
        end
    ).

unsubscribe_preserves_workspace_archived_code_test_() ->
    %% 入口前置检查通过后、DS 事务内归档（竞态窗口）：980 仍须 tuple 透传。
    ?WITH_MECKS(
        [
            {channel_logic_common, [
                {'guard_channel_writable', 1, fun(11) -> ok end}
            ]},
            {channel_ds, [
                {'unsubscribe', 2, fun(11, 1001) ->
                    {error, {980, <<"工作区已归档，写操作被拒绝"/utf8>>}}
                end}
            ]},
            {channel_logic_notify, [
                {'notify_channel_unsubscribed', 2, fun(_, _) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, {980, <<"工作区已归档，写操作被拒绝"/utf8>>}},
                channel_logic_subscription:unsubscribe(1001, <<"11">>)
            )
        end
    ).

prewrite_rejections_are_coded_test_() ->
    [
        ?WITH_MECKS(
            [
                {channel_ds, [
                    {find_by_id, 2, fun(_, _) -> #{<<"join_policy">> => Policy} end},
                    {subscribe, 2, fun(_, _) -> error(unexpected_write) end}
                ]},
                {channel_logic_common, [{guard_channel_writable, 1, fun(_) -> ok end}]},
                {channel_invitation_ds, [{is_invited, 2, fun(_, _) -> false end}]},
                {channel_order_ds, [{has_purchased, 2, fun(_, _) -> false end}]}
            ],
            fun() ->
                ?assertEqual(
                    {error, {Code, Msg}}, channel_logic_subscription:subscribe(1001, <<"42">>)
                ),
                ?assertEqual(0, meck:num_calls(channel_ds, subscribe, '_'))
            end
        )
     || {Policy, Code, Msg} <- [
            {1, 990, <<"私有频道需要邀请才能订阅"/utf8>>},
            {3, 991, <<"付费频道需要先购买"/utf8>>},
            {2, 992, <<"该加入策略暂未开放"/utf8>>}
        ]
    ].

invitation_query_failure_is_not_prewrite_rejection_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [{find_by_id, 2, fun(_, _) -> #{<<"join_policy">> => 1} end}]},
            {channel_logic_common, [{guard_channel_writable, 1, fun(_) -> ok end}]},
            {channel_invitation_ds, [{is_invited, 2, fun(_, _) -> {error, secret_db_password} end}]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"邀请状态暂不可用，请稍后重试"/utf8>>},
                channel_logic_subscription:subscribe(1001, <<"42">>)
            )
        end
    ).

%%%===================================================================
%%% G-C12：付费组合漂移——付费频道（access_type=1）可被免费 join_policy
%%% 直连订阅，落免费订阅行（DB CHECK 00000072:74-76 只拦「免费+购买」，
%%% 「付费+免费/邀请」组合无 DB 防线，须在 subscribe 入口复查 access_type）。
%%% 付费权益唯一来源是购买（join_policy=3 分支已有 has_purchased 把关）；
%%% jp=0/1 直连入口对 access_type=1 必须拒绝并返回购买前置错误（991）。
%%%===================================================================

paid_channel_free_join_policy_rejected_test_() ->
    [
        ?WITH_MECKS(
            [
                {channel_ds, [
                    {find_by_id, 2, fun(_, _) ->
                        #{<<"id">> => 42, <<"access_type">> => 1, <<"join_policy">> => Policy}
                    end},
                    {subscribe, 2, fun(_, _) -> error(unexpected_free_subscribe) end}
                ]},
                {channel_logic_common, [{guard_channel_writable, 1, fun(_) -> ok end}]},
                {channel_invitation_ds, [
                    {is_invited, 2, fun(_, _) -> true end},
                    {find_pending_by_channel_and_invitee, 2, fun(_, _) ->
                        {ok, #{<<"id">> => 7}}
                    end},
                    {accept, 2, fun(_, _) -> ok end}
                ]},
                {channel_order_ds, [{has_purchased, 2, fun(_, _) -> false end}]}
            ],
            fun() ->
                ?assertEqual(
                    {error, {991, <<"付费频道需要先购买"/utf8>>}},
                    channel_logic_subscription:subscribe(1001, <<"42">>)
                ),
                ?assertEqual(0, meck:num_calls(channel_ds, subscribe, '_')),
                %% 权益门在邀请流程之前：付费频道不得借邀请通道白拿订阅行
                ?assertEqual(0, meck:num_calls(channel_invitation_ds, accept, '_'))
            end
        )
     || Policy <- [0, 1]
    ].

%% G-C12 对照：免费频道 join_policy=0 直连订阅行为不变。
free_channel_direct_subscribe_unaffected_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {find_by_id, 2, fun(_, _) ->
                    #{<<"id">> => 11, <<"access_type">> => 0, <<"join_policy">> => 0}
                end},
                {subscribe, 2, fun(11, 1001) -> ok end}
            ]},
            {channel_logic_common, [{guard_channel_writable, 1, fun(_) -> ok end}]},
            {channel_logic_notify, [{notify_channel_subscribed, 2, fun(_, _) -> ok end}]}
        ],
        fun() ->
            ?assertEqual(ok, channel_logic_subscription:subscribe(1001, <<"11">>)),
            ?assertEqual(1, meck:num_calls(channel_ds, subscribe, '_'))
        end
    ).

%%%===================================================================
%%% G-C13（subscribe 腿，主腿归 L3）：channel.status≠1（禁用/删除）的频道
%%% 必须在 subscribe 入口拒绝——与 ensure_channel_content_access /
%%% create_order 的 status 口径一致。workspace 归档守卫（980）之外的状态位。
%%%===================================================================

disabled_channel_subscribe_rejected_test_() ->
    [
        ?WITH_MECKS(
            [
                {channel_ds, [
                    {find_by_id, 2, fun(_, _) ->
                        #{
                            <<"id">> => 11,
                            <<"access_type">> => 0,
                            <<"join_policy">> => 0,
                            <<"status">> => Status
                        }
                    end},
                    {subscribe, 2, fun(_, _) -> error(unexpected_subscribe_disabled) end}
                ]},
                {channel_logic_common, [{guard_channel_writable, 1, fun(_) -> ok end}]}
            ],
            fun() ->
                ?assertEqual(
                    {error, <<"频道已禁用或删除"/utf8>>},
                    channel_logic_subscription:subscribe(1001, <<"11">>)
                ),
                ?assertEqual(0, meck:num_calls(channel_ds, subscribe, '_'))
            end
        )
     || Status <- [0, 2]
    ].

accepted_invitation_then_subscription_failure_is_not_prewrite_rejection_test_() ->
    ?WITH_MECKS(
        [
            {channel_ds, [
                {find_by_id, 2, fun(_, _) -> #{<<"join_policy">> => 1} end},
                {subscribe, 2, fun(_, _) -> {error, db_down} end}
            ]},
            {channel_logic_common, [{guard_channel_writable, 1, fun(_) -> ok end}]},
            {channel_invitation_ds, [
                {is_invited, 2, fun(_, _) -> true end},
                {find_pending_by_channel_and_invitee, 2, fun(_, _) -> {ok, #{<<"id">> => 7}} end},
                {accept, 2, fun(_, _) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, <<"db_down">>}, channel_logic_subscription:subscribe(1001, <<"42">>)
            ),
            ?assertEqual(1, meck:num_calls(channel_invitation_ds, accept, '_'))
        end
    ).

pending_invitation_query_is_distinguished_test_() ->
    [
        ?WITH_MECKS(
            [
                {channel_ds, [{find_by_id, 2, fun(_, _) -> #{<<"join_policy">> => 1} end}]},
                {channel_logic_common, [{guard_channel_writable, 1, fun(_) -> ok end}]},
                {channel_invitation_ds, [
                    {is_invited, 2, fun(_, _) -> true end},
                    {find_pending_by_channel_and_invitee, 2, fun(_, _) -> Lookup end},
                    {accept, 2, fun(_, _) -> error(unexpected_accept) end}
                ]}
            ],
            fun() ->
                ?assertEqual(Expected, channel_logic_subscription:subscribe(1001, <<"42">>)),
                ?assertEqual(0, meck:num_calls(channel_invitation_ds, accept, '_'))
            end
        )
     || {Lookup, Expected} <- [
            {{error, not_found}, {error, {990, <<"邀请不存在或已过期"/utf8>>}}},
            {{error, secret_db_password}, {error, <<"邀请状态暂不可用，请稍后重试"/utf8>>}}
        ]
    ].
