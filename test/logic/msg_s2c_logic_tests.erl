-module(msg_s2c_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% msg_s2c_ds 模块的 EUnit 测试
%%%
%%% 目标：验证系统消息业务逻辑功能
%%% 覆盖：发送系统消息、消息路由、边界条件
%%%===================================================================

%% ===================================================================
%% msg_s2c_ds:send/7 测试
%% ===================================================================

send_system_message_success_test_() ->
    ?WITH_MECKS(
        [
            {elib_id, [
                {'gen', 1, fun(_Prefix) -> <<"msg_id_s2c">> end}
            ]},
            {message_ds, [
                {'assemble_msg', 8, fun(
                    _Type, _From, _To, _Payload, _MsgId, _MsgType, _Action, _E2EE
                ) ->
                    #{<<"type">> => <<"S2C">>, <<"id">> => <<"msg_id_s2c">>}
                end},
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2024-01-01T00:00:00Z">> end}
            ]},
            {msg_store_ds, [
                {stage, 10, fun(_, _, _, _, _, _, _, _, _, _) -> {ok, new} end},
                {enqueue, 3, fun(_, _, _) -> ok end}
            ]},
            {msg_s2c_repo, [
                {'count_by_to_id', 1, fun(_ToUid) -> 0 end},
                {'write_msg', 9, fun(
                    _CreatedAt, _Id, _Payload, _From, _To, _ServerTS, _Action, _MsgType, _E2EE
                ) ->
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            FromId = 0,
            ToUids = [100],
            Action = <<"notification">>,
            MsgType = <<>>,
            E2EE = null,
            Payload = #{<<"body">> => <<"系统消息"/utf8>>},
            Save = save,

            Result = msg_s2c_ds:send(FromId, ToUids, Action, MsgType, E2EE, Payload, Save),
            ?assertEqual(ok, Result)
        end
    ).

send_with_action_test_() ->
    ?WITH_MECKS(
        [
            {elib_id, [
                {'gen', 1, fun(_Prefix) -> <<"msg_id_action">> end}
            ]},
            {message_ds, [
                {'assemble_msg', 8, fun(
                    _Type, _From, _To, _Payload, _MsgId, _MsgType, _Action, _E2EE
                ) ->
                    #{<<"type">> => <<"S2C">>, <<"id">> => <<"msg_id_action">>}
                end},
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2024-01-01T00:00:00Z">> end}
            ]},
            {msg_store_ds, [
                {stage, 10, fun(_, _, _, _, _, _, _, _, _, _) -> {ok, new} end},
                {enqueue, 3, fun(_, _, _) -> ok end}
            ]},
            {msg_s2c_repo, [
                {'count_by_to_id', 1, fun(_ToUid) -> 0 end},
                {'write_msg', 9, fun(
                    _CreatedAt, _Id, _Payload, _From, _To, _ServerTS, _Action, _MsgType, _E2EE
                ) ->
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            FromId = 0,
            ToUids = [100],
            Action = <<"notification">>,
            MsgType = <<>>,
            E2EE = null,
            Payload = #{
                <<"body">> => <<"操作成功"/utf8>>,
                <<"action">> => <<"notification">>
            },
            Save = save,

            Result = msg_s2c_ds:send(FromId, ToUids, Action, MsgType, E2EE, Payload, Save),
            ?assertEqual(ok, Result)
        end
    ).

send_with_multiple_recipients_test_() ->
    ?WITH_MECKS(
        [
            {elib_id, [
                {'gen', 1, fun(_Prefix) -> <<"msg_id_multi">> end}
            ]},
            {message_ds, [
                {'assemble_msg', 8, fun(
                    _Type, _From, _To, _Payload, _MsgId, _MsgType, _Action, _E2EE
                ) ->
                    #{<<"type">> => <<"S2C">>, <<"id">> => <<"msg_id_multi">>}
                end},
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2024-01-01T00:00:00Z">> end}
            ]},
            {msg_store_ds, [
                {stage, 10, fun(_, _, _, _, _, _, _, _, _, _) -> {ok, new} end},
                {enqueue, 3, fun(_, _, _) -> ok end}
            ]},
            {msg_s2c_repo, [
                {'count_by_to_id', 1, fun(_ToUid) -> 0 end},
                {'write_msg', 9, fun(
                    _CreatedAt, _Id, _Payload, _From, _To, _ServerTS, _Action, _MsgType, _E2EE
                ) ->
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            FromId = 0,
            ToUids = [100, 200, 300],
            Action = <<"broadcast">>,
            MsgType = <<>>,
            E2EE = null,
            Payload = #{<<"body">> => <<"广播消息"/utf8>>},
            Save = save,

            Result = msg_s2c_ds:send(FromId, ToUids, Action, MsgType, E2EE, Payload, Save),
            ?assertEqual(ok, Result)
        end
    ).

send_with_empty_body_test_() ->
    ?WITH_MECKS(
        [
            {elib_id, [
                {'gen', 1, fun(_Prefix) -> <<"msg_id_empty">> end}
            ]},
            {message_ds, [
                {'assemble_msg', 8, fun(
                    _Type, _From, _To, _Payload, _MsgId, _MsgType, _Action, _E2EE
                ) ->
                    #{<<"type">> => <<"S2C">>, <<"id">> => <<"msg_id_empty">>}
                end},
                {'send_next', 4, fun(_Uid, _MsgId, _Msg, _MsLi) -> ok end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2024-01-01T00:00:00Z">> end}
            ]},
            {msg_store_ds, [
                {stage, 10, fun(_, _, _, _, _, _, _, _, _, _) -> {ok, new} end},
                {enqueue, 3, fun(_, _, _) -> ok end}
            ]},
            {msg_s2c_repo, [
                {'count_by_to_id', 1, fun(_ToUid) -> 0 end},
                {'write_msg', 9, fun(
                    _CreatedAt, _Id, _Payload, _From, _To, _ServerTS, _Action, _MsgType, _E2EE
                ) ->
                    {ok, 1}
                end}
            ]}
        ],
        fun() ->
            FromId = 0,
            ToUids = [100],
            Action = <<"notification">>,
            MsgType = <<>>,
            E2EE = null,
            Payload = #{<<"body">> => <<>>},
            Save = save,

            Result = msg_s2c_ds:send(FromId, ToUids, Action, MsgType, E2EE, Payload, Save),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% msg_s2c_logic:s2c/4 测试
%% ===================================================================

s2c_sends_to_user_test_() ->
    delete_reply_case(
        <<"C2C_DEL_EVERYONE">>,
        1,
        2,
        <<"old_msg_1">>,
        ok,
        <<"C2C_DEL_EVERYONE">>
    ).

s2c_with_pull_offline_msg_action_test_() ->
    delete_reply_case(
        <<"C2G_DEL_FOR_ME">>,
        1,
        1,
        <<"old_msg_2">>,
        ok,
        <<"C2G_DEL_FOR_ME">>
    ).

%% ===================================================================
%% 边界条件测试
%% ===================================================================

send_with_empty_recipients_test_() ->
    ?TEST_SIMPLE(fun() ->
        FromId = 0,
        ToUids = [],
        Action = <<"notification">>,
        MsgType = <<>>,
        E2EE = null,
        Payload = #{<<"body">> => <<"测试消息"/utf8>>},
        Save = save,

        % 空接收者列表应该直接返回 ok
        Result = msg_s2c_ds:send(FromId, ToUids, Action, MsgType, E2EE, Payload, Save),
        ?assertEqual(ok, Result)
    end).

send_direct_without_save_test_() ->
    ?WITH_MECKS(
        [
            {elib_id, [
                {'gen', 1, fun(_Prefix) -> <<"msg_direct">> end}
            ]},
            {message_ds, [
                {'assemble_msg', 8, fun(
                    _Type, _From, _To, _Payload, _MsgId, _MsgType, _Action, _E2EE
                ) ->
                    #{<<"type">> => <<"S2C">>, <<"id">> => <<"msg_direct">>}
                end}
            ]},
            {imboy_syn, [
                {'publish', 2, fun(_ToUid, _EncodedMsg) -> ok end}
            ]}
        ],
        fun() ->
            FromId = 0,
            ToUids = [100],
            Action = <<"notification">>,
            MsgType = <<>>,
            E2EE = null,
            Payload = #{<<"body">> => <<"直发消息"/utf8>>},
            Save = no_save,

            Result = msg_s2c_ds:send(FromId, ToUids, Action, MsgType, E2EE, Payload, Save),
            ?assertEqual(ok, Result)
        end
    ).

%% ===================================================================
%% s2c/4 C2G_DEL_FOR_ME / C2G_DEL_EVERYONE 权限安全回归测试
%% 修复前：非群成员也能触发群消息"删除"广播，且 C2G_DEL_EVERYONE
%%         误调用了单聊删除函数（群消息实际未被删除）。
%% ===================================================================

c2g_del_for_me_rejects_non_member_test_() ->
    delete_reply_case(
        <<"C2G_DEL_FOR_ME">>,
        456,
        101,
        <<"old_1">>,
        {error, group_delivery_denied},
        <<"permission_denied">>
    ).

c2g_del_for_me_allows_member_test_() ->
    delete_reply_case(
        <<"C2G_DEL_FOR_ME">>,
        456,
        101,
        <<"old_1">>,
        ok,
        <<"C2G_DEL_FOR_ME">>
    ).

c2g_del_everyone_rejects_non_member_test_() ->
    delete_reply_case(
        <<"C2G_DEL_EVERYONE">>,
        456,
        101,
        <<"old_2">>,
        {error, group_delivery_denied},
        <<"permission_denied">>
    ).

c2g_del_everyone_rejects_non_owner_test_() ->
    delete_reply_case(
        <<"C2G_DEL_EVERYONE">>,
        456,
        101,
        <<"old_3">>,
        {error, delete_unauthorized},
        <<"permission_denied">>
    ).

c2g_del_everyone_allows_owner_and_uses_group_delete_test_() ->
    delete_reply_case(
        <<"C2G_DEL_EVERYONE">>,
        456,
        101,
        <<"old_4">>,
        ok,
        <<"C2G_DEL_EVERYONE">>
    ).

%% 兜底回归：未注册的 S2C action 必须返回 unknown_action，
%% 而不是 function_clause 崩溃被外层 catch 误报为 invalid_json
s2c_unknown_action_returns_unknown_action_test_() ->
    ?WITH_MECKS(
        [
            {message_ds, [
                {'assemble_s2c', 3, fun(MsgId, <<"unknown_action">>, _To) ->
                    #{<<"id">> => MsgId, <<"action">> => <<"unknown_action">>}
                end}
            ]}
        ],
        fun() ->
            {reply, Reply} = msg_s2c_logic:s2c(
                <<"totally_unknown_action">>, <<"msg_x_001">>, 42, #{}
            ),
            ?assertEqual(<<"unknown_action">>, maps:get(<<"action">>, Reply))
        end
    ).

%% Q06（AC13-R4）：保留历史用例名。授权竞态现在由 Ra lease fence 拒绝，
%% 必须受控回复 permission_denied，不得 badmatch 崩溃断开 WS 连接。
c2g_del_everyone_ds_rejection_returns_permission_denied_test_() ->
    delete_reply_case(
        <<"C2G_DEL_EVERYONE">>,
        456,
        101,
        <<"old_5">>,
        {error, lease_fence_mismatch},
        <<"permission_denied">>
    ).

delete_reply_case(Action, Actor, Scope, Target, Outcome, Expected) ->
    Auth = #{current_uid => Actor},
    Proof = #{actor => Actor},
    Type =
        case Action of
            <<"C2C_DEL_EVERYONE">> -> <<"c2c">>;
            _ -> <<"c2g">>
        end,
    Source = msg_archive_repo:conv_key(Type, Actor, Scope),
    Partition = <<"s2cdel:", Source/binary>>,
    Result =
        case Outcome of
            ok -> {ok, committed, <<"delete-id">>, Partition, 1};
            {error, _} = Error -> Error
        end,
    ?WITH_MECKS(
        [
            {msg_journal_c2c_lease_cache, [{get, 3, fun(_, _, _) -> {ok, lease, Proof} end}]},
            {msg_journal_ws_session, [{group_text_proof, 1, fun(_) -> {ok, Proof} end}]},
            {imboy_journal, [
                {partition_cutover, 2, fun(_, _) -> {ok, {ok, #{cutover_epoch => 3}}, node()} end},
                {append_s2c_delete, 6, fun(A, S, T, 3, P, _) ->
                    ?assertEqual({Action, Scope, Target, Proof}, {A, S, T, P}),
                    {ok, Result, node()}
                end}
            ]}
        ],
        fun() ->
            {reply, Reply} = msg_s2c_logic:s2c(
                Action,
                <<"req">>,
                Actor,
                #{
                    journal_auth_context => Auth,
                    <<"to">> => integer_to_binary(Scope),
                    <<"payload">> => #{<<"old_msg_id">> => Target}
                }
            ),
            ?assertEqual(Expected, maps:get(<<"action">>, Reply)),
            ?assertEqual(<<"req">>, maps:get(<<"id">>, Reply)),
            ?assertEqual(1, meck:num_calls(imboy_journal, append_s2c_delete, 6))
        end
    ).
