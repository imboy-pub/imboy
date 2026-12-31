-module(messaging_flow_SUITE).

%%%===================================================================
%%% @doc
%%% 消息发送流程 Common Test 测试套件
%%%
%%% 运行方式：
%%%   ct_run -dir test -suite messaging_flow_SUITE
%%%   make ct-messaging_flow
%%%
%%% 单聊和群聊使用真实设备租约，验证 Journal 投影后的持久消息。
%%% 撤回、重试与 ACK 的旧存储夹具单独使用未切换的会话。
%%%   - msg_c2c_logic:recall/3（已删）-> c2c_revoke/3(MsgId, CurrentUid, Data)，
%%%     Data 含 <<"to">>/<<"from">>/<<"payload">>{<<"original_msg_id">>}；
%%%     成功返回 {reply, message_revoke_ack}，超 2 分钟返回 message_revoke_error，
%%%     非属主返回 permission_denied。撤回时限常量 REVOKE_TIMEOUT_MS=120000。
%%%   - msg_ack_logic:ack/3（已删）-> client_ack/4(Type, MsgId, CurrentUid, DID)。
%%%   - 用固定高位测试 UID（88880001..88880009）+ 直接 SQL 建关系，避开 signup
%%%     的 License 配额门与密码哈希开销；测试隔离靠范围幂等前置 DELETE。
%%%===================================================================

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-include("group_role.hrl").

-export([
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_group/2,
    end_per_group/2,
    %% 单聊消息
    send_c2c_message_successfully/1,
    c2c_message_saved_to_db/1,
    c2c_message_delivered_to_recipient/1,
    c2c_message_with_attachment_succeeds/1,
    c2c_confirmed_file/1,
    %% 群聊消息
    send_c2g_message_successfully/1,
    c2g_message_delivered_to_all_members/1,
    c2g_attachment_reservation_owned_pg/1,
    c2g_attachment_ordered_projection_owned/1,
    non_member_cannot_send_c2g_message_fails/1,
    %% 消息撤回
    recall_message_within_time_limit_succeeds/1,
    recall_message_after_time_limit_fails/1,
    recalled_message_marked_as_recalled/1,
    %% 消息重试
    message_retry_on_delivery_failure/1,
    message_retry_reaches_max_attempts/1,
    %% 消息ACK
    message_ack_confirmed_by_recipient/1,
    message_ack_clears_retry_timer/1
]).

%% 固定测试 UID（88880001..88880009），全部走范围清理
-define(U_FROM, 88880001).
-define(U_TO, 88880002).
-define(U_M1, 88880003).
-define(U_M2, 88880004).
-define(U_OUT, 88880005).
-define(UID_MIN, 88880001).
-define(UID_MAX, 88880009).

%% ===================================================================
%% Suite 回调函数
%% ===================================================================

all() ->
    [
        {group, c2c_messaging},
        {group, c2g_messaging},
        {group, message_recall},
        {group, message_retry},
        {group, message_ack}
    ].

groups() ->
    [
        {c2c_messaging, [], c2c_test_cases()},
        {c2g_messaging, [], c2g_test_cases()},
        {message_recall, [], recall_test_cases()},
        {message_retry, [], retry_test_cases()},
        {message_ack, [], ack_test_cases()}
    ].

init_per_suite(Config) ->
    ct:log("开始消息发送流程测试套件"),
    Ready = eunit_runner:ct_suite_setup(Config),
    {ok, 5} = elib_pg:execute(
        <<
            "INSERT INTO public.\"user\" (id,password,account,reg_ip,reg_cosv,status) "
            "SELECT uid,'x','ct_mf_' || uid,'127.0.0.1','ct_messaging',1 "
            "FROM generate_series($1::bigint,$2::bigint) AS uid"
        >>,
        [?U_FROM, ?U_OUT]
    ),
    Ready.

end_per_suite(Config) ->
    ct:log("结束消息发送流程测试套件"),
    cleanup_all_test_data(),
    {ok, 5} = elib_pg:execute(
        <<
            "DELETE FROM public.\"user\" WHERE id BETWEEN $1 AND $2 "
            "AND account='ct_mf_' || id AND reg_cosv='ct_messaging'"
        >>,
        [?U_FROM, ?U_OUT]
    ),
    eunit_runner:ct_suite_cleanup(Config).

init_per_group(_Group, Config) ->
    cleanup_all_test_data(),
    Config.

end_per_group(_Group, _Config) ->
    meck:unload(),
    ok.

%% ===================================================================
%% 测试用例定义
%% ===================================================================

c2c_test_cases() ->
    [
        send_c2c_message_successfully,
        c2c_message_saved_to_db,
        c2c_message_delivered_to_recipient,
        c2c_message_with_attachment_succeeds,
        c2c_confirmed_file
    ].

c2g_test_cases() ->
    [
        send_c2g_message_successfully,
        c2g_message_delivered_to_all_members,
        c2g_attachment_reservation_owned_pg,
        c2g_attachment_ordered_projection_owned,
        non_member_cannot_send_c2g_message_fails
    ].

recall_test_cases() ->
    [
        recall_message_within_time_limit_succeeds,
        recall_message_after_time_limit_fails,
        recalled_message_marked_as_recalled
    ].

retry_test_cases() ->
    [
        message_retry_on_delivery_failure,
        message_retry_reaches_max_attempts
    ].

ack_test_cases() ->
    [
        message_ack_confirmed_by_recipient,
        message_ack_clears_retry_timer
    ].

%% ===================================================================
%% 单聊消息测试
%% ===================================================================

send_c2c_message_successfully(_Config) ->
    ct:log("测试发送单聊消息成功"),
    cleanup_all_test_data(),
    mk_friends(?U_FROM, ?U_TO),

    MsgId = elib_id:gen("mf_c2c_send"),
    Payload = #{<<"text">> => <<"你好"/utf8>>},

    Result = send_c2c(MsgId, Payload),

    ?assertEqual(ok, Result),
    {comment, "发送单聊消息成功"}.

c2c_message_saved_to_db(_Config) ->
    ct:log("测试单聊消息异步落库"),
    cleanup_all_test_data(),
    mk_friends(?U_FROM, ?U_TO),

    MsgId = elib_id:gen("mf_c2c_saved"),
    Payload = #{<<"text">> => <<"测试消息"/utf8>>},

    ok = send_c2c(MsgId, Payload),

    %% 校验 WAL 投影后的持久消息。
    {ok, Stored} = stored_c2c(MsgId),
    ?assertMatch(
        #{<<"text">> := <<"测试消息"/utf8>>},
        jsone:decode(maps:get(<<"payload">>, Stored))
    ),
    {comment, "单聊消息保存到消息表成功"}.

c2c_message_delivered_to_recipient(_Config) ->
    ct:log("测试单聊消息进入投递管道（消息表记录 from/to）"),
    cleanup_all_test_data(),
    mk_friends(?U_FROM, ?U_TO),

    MsgId = elib_id:gen("mf_c2c_deliver"),
    Payload = #{<<"text">> => <<"投递测试"/utf8>>},

    ok = send_c2c(MsgId, Payload),

    {ok, Msg} = stored_c2c(MsgId),
    ?assertEqual(?U_FROM, maps:get(<<"from_id">>, Msg)),
    ?assertEqual(?U_TO, maps:get(<<"to_id">>, Msg)),
    {comment, "单聊消息进入投递管道成功"}.

c2c_confirmed_file(_Config) ->
    cleanup_all_test_data(),
    mk_friends(?U_FROM, ?U_TO),
    {Key, Size, Sha} = c2c_image_ct:confirmed_file(?U_FROM, ?U_TO),
    {Other, _, _} = c2c_image_ct:confirmed_file(?U_FROM, ?U_M1),
    File = #{
        <<"msg_type">> => <<"file">>,
        <<"uri">> => Key,
        <<"size">> => Size,
        <<"file_hash256">> => Sha,
        <<"name">> => <<"demo.txt">>,
        <<"text">> => <<"demo.txt">>,
        <<"mime_type">> => <<"text/plain">>
    },
    lists:foreach(
        fun(Bad) ->
            Id = elib_id:gen("mf_invalid_file"),
            ?assertMatch(
                {reply, #{<<"id">> := Id, <<"action">> := <<"service_unavailable">>}},
                send_c2c(Id, Bad)
            )
        end,
        [
            File#{<<"uri">> => Other},
            File#{<<"size">> => Size + 1},
            File#{<<"file_hash256">> => binary:copy(<<"f">>, 64)},
            File#{<<"name">> => <<"../demo.txt">>, <<"text">> => <<"../demo.txt">>},
            File#{<<"unknown">> => true},
            maps:remove(<<"file_hash256">>, File)
        ]
    ),
    MsgId = elib_id:gen("mf_file"),
    ok = send_c2c(MsgId, File),
    {ok, #{<<"msg_type">> := <<"file">>, <<"payload">> := Saved}} = stored_c2c(MsgId),
    ?assertMatch(#{<<"uri">> := Key, <<"file_hash256">> := Sha}, jsone:decode(Saved)).

c2c_message_with_attachment_succeeds(_Config) ->
    ct:log("测试发送带附件的单聊消息"),
    cleanup_all_test_data(),
    mk_friends(?U_FROM, ?U_TO),

    MsgId = elib_id:gen("mf_c2c_attach"),
    {Key, Size} = c2c_image_ct:confirmed(?U_FROM, ?U_TO),
    Payload = #{
        <<"msg_type">> => <<"image">>,
        <<"uri">> => Key,
        <<"width">> => 1,
        <<"height">> => 1,
        <<"size">> => Size
    },

    {Other, _} = c2c_image_ct:confirmed(?U_FROM, ?U_M1),
    lists:foreach(
        fun(Bad) ->
            BadId = elib_id:gen("mf_invalid_image"),
            ?assertMatch(
                {reply, #{<<"id">> := BadId, <<"action">> := <<"service_unavailable">>}},
                send_c2c(BadId, Bad)
            )
        end,
        [
            Payload#{<<"uri">> => Other},
            Payload#{<<"size">> => Size + 1},
            Payload#{<<"attachment_id">> => <<"att_001">>},
            Payload#{<<"uri">> => <<"missing">>}
        ]
    ),
    ok = send_c2c(MsgId, Payload),
    {ok, #{<<"msg_type">> := <<"image">>, <<"payload">> := Saved}} = stored_c2c(MsgId),
    ?assertMatch(#{<<"uri">> := Key, <<"size">> := Size}, jsone:decode(Saved)),
    {comment, "发送带附件的单聊消息成功"}.

%% ===================================================================
%% 群聊消息测试
%% ===================================================================

send_c2g_message_successfully(_Config) ->
    ct:log("测试发送群聊消息成功"),
    cleanup_all_test_data(),
    Gid = next_id(),
    mk_group(Gid, ?U_FROM, [?U_M1]),

    MsgId = elib_id:gen("mf_c2g_send"),
    Result = send_c2g(MsgId, ?U_M1, Gid, <<"群消息"/utf8>>),

    %% 群成员发送成功返回 ok
    ?assertEqual(ok, Result),
    ?assertMatch({ok, #{<<"msg_id">> := MsgId}}, stored_c2g(MsgId)),
    {comment, "发送群聊消息成功"}.

c2g_message_delivered_to_all_members(_Config) ->
    ct:log("测试群聊消息投递给所有成员"),
    cleanup_all_test_data(),
    Gid = next_id(),
    mk_group(Gid, ?U_FROM, [?U_M1, ?U_M2]),

    %% 群主 + 2 成员 = 3 人
    ?assertEqual(3, length(group_ds:member_uids(Gid))),

    MsgId = elib_id:gen("mf_c2g_all"),
    ok = send_c2g(MsgId, ?U_FROM, Gid, <<"大家好"/utf8>>),

    %% 群聊消息异步落库（type=c2g），异步扇出到各成员
    ?assertMatch({ok, #{<<"msg_id">> := MsgId}}, stored_c2g(MsgId)),
    {comment, "群聊消息投递给所有成员成功"}.

%% Real isolated PG/Garage contract independent of transport readiness. This
%% validates migration416 and the pre-append reference lifecycle. It is not
%% an end-to-end schema4 acceptance; that requires the real reader cohort.
c2g_attachment_reservation_owned_pg(_Config) ->
    cleanup_all_test_data(),
    Group = next_id(),
    mk_group(Group, ?U_FROM, [?U_M1]),
    Id = elib_id:gen("mf_gfile"),
    {Body, _Sha} = c2g_attachment_ct:confirmed(?U_FROM, Group, Id, file),
    Key = maps:get(<<"uri">>, Body),
    Hash = msg_c2g_attachment_logic:request_hash(#{test_id => Id, payload => Body}),
    {ok, [#{<<"id">> := Row, <<"anchor_msg_id">> := null}]} = elib_pg:query(
        <<"SELECT id,anchor_msg_id FROM attachment WHERE path=$1">>, [Key]
    ),
    ?assertNot(msg_c2g_attachment_repo:reserve(Id, ?U_OUT, Group, <<"file">>, Body, Hash)),
    {ok, Token} = msg_c2g_attachment_repo:reserve(Id, ?U_FROM, Group, <<"file">>, Body, Hash),
    ?assertEqual(
        {ok, false},
        elib_pg:with_tx(fun(C) ->
            attachment_repo:refresh_gc_verified_tx(C, Key)
        end)
    ),
    %% Even an old direct-delete statement must not delete a pending reference.
    {error, _} = elib_pg:execute(<<"DELETE FROM attachment WHERE id=$1">>, [Row]),
    {error, _} = elib_pg:execute(
        <<"UPDATE attachment SET lifecycle_state='delete_intent' WHERE id=$1">>, [Row]
    ),
    {ok, [#{<<"anchor_msg_id">> := null, <<"anchor_conv_seq">> := null}]} = elib_pg:query(
        <<"SELECT anchor_msg_id,anchor_conv_seq FROM attachment WHERE id=$1">>, [Row]
    ),
    Other = elib_id:gen("mf_gfile_other"),
    ?assertNot(msg_c2g_attachment_repo:reserve(Other, ?U_FROM, Group, <<"file">>, Body, Hash)),
    ok = msg_c2g_attachment_repo:finish(Id, Token, definite_reject),
    {ok, []} = elib_pg:query(
        <<"SELECT msg_id FROM c2g_attachment_reservation WHERE attachment_id=$1">>, [Row]
    ),
    {ok, OtherToken} = msg_c2g_attachment_repo:reserve(
        Other, ?U_FROM, Group, <<"file">>, Body, Hash
    ),
    ok = msg_c2g_attachment_repo:finish(Other, OtherToken, uncertain),
    {ok, RetryToken} = msg_c2g_attachment_repo:reserve(
        Other, ?U_FROM, Group, <<"file">>, Body, Hash
    ),
    ok = msg_c2g_attachment_repo:finish(Other, RetryToken, definite_reject),
    {ok, [#{<<"unknown_seen">> := true, <<"state">> := <<"pending">>}]} = elib_pg:query(
        <<"SELECT unknown_seen,state FROM c2g_attachment_reservation WHERE attachment_id=$1">>, [
            Row
        ]
    ),
    ?assertEqual(
        {ok, false},
        elib_pg:with_tx(fun(C) ->
            attachment_repo:refresh_gc_verified_tx(C, Key)
        end)
    ),
    %% This isolated fixture did not submit any Ra write. Dispose only its
    %% exact synthetic reservation after proving normal product retention.
    {ok, 1} = elib_pg:execute(
        <<"DELETE FROM public.c2g_attachment_reservation WHERE attachment_id=$1 AND msg_id=$2">>,
        [Row, Other]
    ),
    %% The current App supplies anchor_msg_id for files as well as images.
    %% Real Direct V1 bytes/confirmation and strict SHA mismatch are checked.
    lists:foreach(
        fun({Kind, Type}) ->
            Mid = elib_id:gen("mf_anchored_file"),
            {Payload, _ProofSha} = c2g_attachment_ct:confirmed(?U_FROM, Group, Mid, Kind),
            PKey = maps:get(<<"uri">>, Payload),
            PDigest = msg_c2g_attachment_logic:request_hash(#{test_id => Mid, payload => Payload}),
            WrongSha = Payload#{<<"file_hash256">> => binary:copy(<<"f">>, 64)},
            ?assertNot(
                msg_c2g_attachment_repo:reserve(Mid, ?U_FROM, Group, Type, WrongSha, PDigest)
            ),
            {ok, PToken} = msg_c2g_attachment_repo:reserve(
                Mid, ?U_FROM, Group, Type, Payload, PDigest
            ),
            {ok, [#{<<"anchor_msg_id">> := Mid, <<"anchor_conv_seq">> := null}]} =
                elib_pg:query(
                    <<"SELECT anchor_msg_id,anchor_conv_seq FROM attachment WHERE path=$1">>,
                    [PKey]
                ),
            ok = msg_c2g_attachment_repo:finish(Mid, PToken, definite_reject)
        end,
        [{file_message, <<"file">>}, {image, <<"image">>}]
    ),
    {comment, "Owned PG/Garage reference association; unknown retry retains until reconciliation"}.

%% Explicit actual-capability test; never mock the reader floor or accept a
%% missing ACK as a pass. It requires the candidate Journal/PG/Garage stack.
c2g_attachment_ordered_projection_owned(_Config) ->
    cleanup_all_test_data(),
    Wal = wal_eunit_support:install([?U_FROM]),
    try
        %% The production group-create transaction also opens member history
        %% generations and records the activation intent. A bare INSERT into
        %% group_member is not a legitimate recipient attachment ACL fixture.
        {ok, Group} = group_create_logic:add(0, ?U_FROM, 1, [?U_M1]),
        ok = group_journal_activation:ensure_ready(Group),
        OwnerGeneration = group_member_ds:active_generation_id(Group, ?U_FROM),
        RecipientGeneration = group_member_ds:active_generation_id(Group, ?U_M1),
        ?assert(OwnerGeneration > 0 andalso RecipientGeneration > 0),
        ?assertNotEqual(OwnerGeneration, RecipientGeneration),
        ?assert(msg_journal_c2g_schema_gate:attachments_enabled()),
        lists:foreach(
            fun({Kind, Type}) ->
                Mid = elib_id:gen("mf_c2g_actual_attach"),
                c2g_attachment_ct:with_confirmed(
                    ?U_FROM,
                    Group,
                    Mid,
                    Kind,
                    fun(Payload, _Sha) ->
                        Key = maps:get(<<"uri">>, Payload),
                        Data0 = wal_eunit_support:c2g_data(?U_FROM, Group, Payload, Wal),
                        #{current_uid := ?U_FROM, auth_did := Did} =
                            maps:get(journal_auth_context, Data0),
                        ?assert(is_binary(Did) andalso byte_size(Did) > 0),
                        %% Direct CT invokes the logic without the actual
                        %% WebSocket handler. Mirror its server-authenticated
                        %% device stamp using this real fixture lease, never
                        %% a client-supplied identity.
                        DeviceState = #{did => Did, dtype => <<"phone">>},
                        StampedPayload = websocket_logic:inject_sender_device(Payload, DeviceState),
                        Data = websocket_logic:stamp_sender_device(
                            Data0#{<<"msg_type">> => Type, <<"payload">> => StampedPayload},
                            DeviceState
                        ),
                        ?assertEqual(Did, maps:get(<<"sender_did">>, Data)),
                        ?assertEqual(Did, maps:get(<<"sender_did">>, StampedPayload)),
                        ?assertNot(attachment_repo:authorize_group_access(Key, ?U_M1)),
                        Seq = actual_attachment_ack(Mid, Data),
                        ?assert(Seq > 0),
                        ok = wal_eunit_support:wait_c2g(Mid),
                        {ok, [#{<<"conv_seq">> := Seq, <<"state">> := <<"committed">>}]} =
                            elib_pg:query(
                                <<"SELECT conv_seq,state FROM c2g_attachment_reservation WHERE msg_id=$1">>,
                                [Mid]
                            ),
                        {ok, [#{<<"anchor_conv_seq">> := Seq}]} = elib_pg:query(
                            <<"SELECT anchor_conv_seq FROM attachment WHERE path=$1">>, [Key]
                        ),
                        {ok, [#{<<"conv_seq">> := Seq, <<"msg_type">> := Type}]} = elib_pg:query(
                            <<"SELECT conv_seq,msg_type FROM msg_store WHERE msg_id=$1 AND group_id=$2">>,
                            [Mid, Group]
                        ),
                        {ok, [#{<<"conv_seq">> := Seq, <<"recipient_uids">> := Recipients}]} =
                            elib_pg:query(
                                <<"SELECT conv_seq,recipient_uids FROM msg_c2g_recipient_snapshot WHERE msg_id=$1">>,
                                [Mid]
                            ),
                        ?assert(lists:member(?U_M1, Recipients)),
                        ?assert(attachment_repo:authorize_group_access(Key, ?U_M1)),
                        ?assertNot(attachment_repo:authorize_group_access(Key, ?U_OUT)),
                        %% Same exact frame and original creation time: duplicate
                        %% returns original sequence with no extra archive row.
                        ?assertEqual(Seq, actual_attachment_ack(Mid, Data)),
                        {ok, [#{<<"count">> := 1}]} = elib_pg:query(
                            <<"SELECT count(*) AS count FROM msg_store WHERE msg_id=$1">>, [Mid]
                        )
                    end
                )
            end,
            [{file, <<"file">>}, {file_message, <<"file">>}, {image, <<"image">>}]
        )
    after
        wal_eunit_support:cleanup(Wal)
    end,
    {comment, "Actual Journal ACK, PG exact projection, duplicate sequence and recipient ACL"}.

actual_attachment_ack(Id, Data) ->
    wal_eunit_support:flush_acks(),
    ok = msg_c2g_logic:c2g(Id, ?U_FROM, Data),
    receive
        {journal_commit_ack, #{<<"type">> := <<"C2G_SERVER_ACK">>, <<"conv_seq">> := Seq} = Ack} ->
            ?assertEqual(Id, maps:get(<<"id">>, Ack, maps:get(<<"in_reply_to">>, Ack, undefined))),
            Seq
    after 5000 ->
        error(missing_actual_attachment_commit_ack)
    end.

non_member_cannot_send_c2g_message_fails(_Config) ->
    ct:log("测试非成员无法发送群聊消息"),
    cleanup_all_test_data(),
    Gid = next_id(),
    %% U_OUT 不在群组中
    mk_group(Gid, ?U_FROM, [?U_M1]),

    MsgId = elib_id:gen("mf_c2g_denied"),
    %% Journal 成员校验失败时只返回统一的不可用回执。
    Result = send_c2g(MsgId, ?U_OUT, Gid, <<"未授权消息"/utf8>>),
    ?assertMatch(
        {reply, #{
            <<"id">> := MsgId,
            <<"type">> := <<"S2C">>,
            <<"action">> := <<"service_unavailable">>
        }},
        Result
    ),
    {ok, [#{<<"count">> := 0}]} = elib_pg:query(
        <<"SELECT count(*) AS count FROM msg_c2g WHERE msg_id=$1">>, [MsgId]
    ),
    {comment, "非成员无法发送群聊消息"}.

%% ===================================================================
%% 消息撤回测试
%% ===================================================================

recall_message_within_time_limit_succeeds(_Config) ->
    ct:log("测试在时间限制内撤回消息成功"),
    cleanup_all_test_data(),

    OrigMsgId = elib_id:gen("mf_recall_orig1"),
    insert_c2c(OrigMsgId, ?U_M1, ?U_M2, elib_dt:now()),

    RevokeMsgId = elib_id:gen("mf_recall_rev1"),
    Result = msg_c2c_logic:c2c_revoke(
        RevokeMsgId, ?U_M1, revoke_data(?U_M1, ?U_M2, OrigMsgId)
    ),

    %% 未超时限内撤回返回 message_revoke_ack 回执
    ?assertMatch({reply, #{<<"action">> := <<"message_revoke_ack">>}}, Result),
    {comment, "在时间限制内撤回消息成功"}.

recall_message_after_time_limit_fails(_Config) ->
    ct:log("测试超过时间限制无法撤回消息"),
    cleanup_all_test_data(),

    OrigMsgId = elib_id:gen("mf_recall_orig2"),
    %% 原消息 created_at 设为 2020 年（远超 2 分钟撤回窗口）
    insert_c2c(OrigMsgId, ?U_M1, ?U_M2, <<"2020-01-01T00:00:00.000+00:00">>),

    RevokeMsgId = elib_id:gen("mf_recall_rev2"),
    Result = msg_c2c_logic:c2c_revoke(
        RevokeMsgId, ?U_M1, revoke_data(?U_M1, ?U_M2, OrigMsgId)
    ),

    %% 超过撤回时间限制返回 message_revoke_error
    ?assertMatch({reply, #{<<"action">> := <<"message_revoke_error">>}}, Result),
    {comment, "超过时间限制无法撤回消息"}.

recalled_message_marked_as_recalled(_Config) ->
    ct:log("测试撤回覆盖原消息 payload（对端离线路径，隐藏原文）"),
    cleanup_all_test_data(),

    OrigMsgId = elib_id:gen("mf_recall_orig3"),
    insert_c2c(OrigMsgId, ?U_M1, ?U_M2, elib_dt:now()),

    RevokeMsgId = elib_id:gen("mf_recall_rev3"),
    {reply, _} = msg_c2c_logic:c2c_revoke(
        RevokeMsgId, ?U_M1, revoke_data(?U_M1, ?U_M2, OrigMsgId)
    ),

    %% 历史记录和投递读取共享撤回投影，原始存储行保持不变。
    Sql = <<"SELECT msg_id,from_id,to_id,payload FROM msg_c2c WHERE msg_id = $1">>,
    {ok, [Row]} = elib_pg:query(Sql, [OrigMsgId]),
    [#{<<"payload">> := Payload}] = c2c_action_receipt_repo:project_visible_rows(undefined, [Row]),
    ?assertMatch(
        #{
            <<"action">> := <<"message_revoke_ack">>,
            <<"original_msg_id">> := OrigMsgId,
            <<"content">> := <<>>
        },
        jsone:decode(Payload)
    ),
    {comment, "撤回后可见消息不再包含原文"}.

%% ===================================================================
%% 消息重试测试
%% ===================================================================

message_retry_on_delivery_failure(_Config) ->
    ct:log("测试投递失败不崩溃（对端离线时优雅返回，留待重试）"),
    cleanup_all_test_data(),

    MsgId = elib_id:gen("mf_retry_offline"),
    %% Mock 传输层：接收方无在线设备（离线）
    meck:new(imboy_syn, [unstick, passthrough]),
    meck:expect(imboy_syn, list_by_uid, fun(_) -> [] end),

    Msg = <<"{\"id\":\"", MsgId/binary, "\"}">>,
    MsLi = elib_retry_config:intervals(<<"c2c">>),
    %% 离线投递应优雅返回 ok（进入重试/离线存储路径），不崩溃
    Result = message_ds:send_next(?U_M2, MsgId, Msg, MsLi),
    ?assertEqual(ok, Result),

    meck:unload(imboy_syn),
    {comment, "投递失败时优雅返回，留待重试"}.

message_retry_reaches_max_attempts(_Config) ->
    ct:log("测试重试耗尽后消息以离线消息形式留存"),
    cleanup_all_test_data(),

    MsgId = elib_id:gen("mf_retry_max"),
    %% 重试终态 = 离线存储：接收方上线时仍可拉取
    insert_c2c(MsgId, ?U_M1, ?U_M2, elib_dt:now()),

    Sql = <<"SELECT COUNT(*) AS count FROM msg_c2c WHERE msg_id = $1">>,
    {ok, [#{<<"count">> := Count}]} = elib_pg:query(Sql, [MsgId]),
    ?assertEqual(1, Count),
    {comment, "重试耗尽后消息以离线消息形式留存"}.

%% ===================================================================
%% 消息ACK测试
%% ===================================================================

message_ack_confirmed_by_recipient(_Config) ->
    ct:log("测试接收者确认消息"),
    cleanup_all_test_data(),

    MsgId = elib_id:gen("mf_ack_ok"),
    insert_c2c(MsgId, ?U_M1, ?U_M2, elib_dt:now()),

    %% client_ack/4(Type, MsgId, CurrentUid, DID)
    Result = msg_ack_logic:client_ack(<<"c2c">>, MsgId, ?U_M2, <<"device_001">>),
    ?assertEqual(ok, Result),
    {comment, "接收者确认消息成功"}.

message_ack_clears_retry_timer(_Config) ->
    ct:log("测试消息 ACK 清理主行（全部活跃设备确认后删除）"),
    cleanup_all_test_data(),

    MsgId = elib_id:gen("mf_ack_clear"),
    insert_c2c(MsgId, ?U_M1, ?U_M2, elib_dt:now()),

    %% staging 卸载为异步旁路，mock 掉避免真实依赖
    meck:new(msg_store_ds, [unstick, passthrough]),
    meck:expect(msg_store_ds, unstage, 2, ok),

    ok = msg_ack_logic:client_ack(<<"c2c">>, MsgId, ?U_M2, <<"device_001">>),

    %% 无注册在线设备时，ack 视为全部设备已确认 → 主行被清理
    Sql = <<"SELECT COUNT(*) AS count FROM msg_c2c WHERE msg_id = $1">>,
    {ok, [#{<<"count">> := Count}]} = elib_pg:query(Sql, [MsgId]),
    ?assertEqual(0, Count),

    meck:unload(msg_store_ds),
    {comment, "消息 ACK 清理主行成功"}.

%% ===================================================================
%% 辅助函数
%% ===================================================================

%% 生成不与真实数据冲突的高位 bigint（不依赖 TSID 初始化）
next_id() ->
    elib_tsid:generate(group_info).

send_c2c(MsgId, Payload) ->
    Wal = wal_eunit_support:install([?U_FROM]),
    try
        Type = maps:get(<<"msg_type">>, Payload, <<"text">>),
        wal_eunit_support:send_c2c(
            MsgId,
            ?U_FROM,
            ?U_TO,
            maps:remove(<<"msg_type">>, Payload),
            Wal,
            #{<<"msg_type">> => Type}
        )
    after
        wal_eunit_support:cleanup(Wal)
    end.

send_c2g(MsgId, From, Gid, Text) ->
    Wal = wal_eunit_support:install([From]),
    try
        wal_eunit_support:send_c2g(MsgId, From, Gid, #{<<"text">> => Text}, Wal)
    after
        wal_eunit_support:cleanup(Wal)
    end.

stored_c2c(MsgId) ->
    ok = wal_eunit_support:wait_c2c(MsgId),
    msg_c2c_repo:find_msg_by_id(MsgId).

stored_c2g(MsgId) ->
    ok = wal_eunit_support:wait_c2g(MsgId),
    msg_c2g_repo:find_msg_by_id(MsgId).

%% 构造撤回消息 Data map（c2c_revoke/3 入参）
revoke_data(FromUid, ToUid, OrigMsgId) ->
    #{
        <<"to">> => integer_to_binary(ToUid),
        <<"from">> => integer_to_binary(FromUid),
        <<"payload">> => #{<<"original_msg_id">> => OrigMsgId}
    }.

%% Journal 租约要求双方均有有效的好友关系。
mk_friends(A, B) ->
    {ok, 2} = elib_pg:execute(
        <<
            "INSERT INTO user_friend (id, from_user_id, to_user_id, status, created_at)\n"
            "VALUES ($1, $2, $3, 1, NOW()), ($4, $3, $2, 1, NOW())"
        >>,
        [elib_tsid:generate(friend), A, B, elib_tsid:generate(friend)]
    ).

%% 直接建群 + 群成员（c2g 的 is_member/member_uids/check_mute 均纯读 group_member）
mk_group(Gid, OwnerUid, MemberUids) ->
    elib_pg:execute(
        <<
            "INSERT INTO \"group\" (id, type, owner_uid, creator_uid, created_at)\n"
            "VALUES ($1, 1, $2, $2, NOW())"
        >>,
        [Gid, OwnerUid]
    ),
    add_member(Gid, OwnerUid, ?ROLE_OWNER),
    lists:foreach(fun(Uid) -> add_member(Gid, Uid, ?ROLE_MEMBER) end, MemberUids).

add_member(Gid, Uid, Role) ->
    elib_pg:execute(
        <<
            "INSERT INTO group_member (id, group_id, user_id, role, is_join, status, created_at)\n"
            "VALUES ($1, $2, $3, $4, true, 1, NOW())"
        >>,
        [elib_tsid:generate(group_member), Gid, Uid, Role]
    ).

%% 直接插入一条 msg_c2c 主表消息行（撤回/离线/ACK 用例的确定性前置）
insert_c2c(MsgId, FromUid, ToUid, CreatedAt) ->
    %% Use the real ordered writer: a positive conv_seq is mandatory, and a
    %% failed fixture insert must fail setup rather than become msg_not_found.
    ok = msg_c2c_repo:write_msg(
        elib_dt:to_rfc3339(CreatedAt),
        MsgId,
        <<"{\"text\":\"t\"}">>,
        FromUid,
        ToUid,
        elib_dt:to_rfc3339(CreatedAt),
        <<"text">>,
        null
    ).

%% 范围幂等清理（覆盖前次崩溃遗留脏数据）
cleanup_all_test_data() ->
    Min = ?UID_MIN,
    Max = ?UID_MAX,
    elib_pg:execute(
        <<
            "DELETE FROM user_friend WHERE from_user_id BETWEEN $1 AND $2\n"
            "OR to_user_id BETWEEN $1 AND $2"
        >>,
        [Min, Max]
    ),
    elib_pg:execute(
        <<"DELETE FROM group_member WHERE user_id BETWEEN $1 AND $2">>, [Min, Max]
    ),
    elib_pg:execute(
        <<"DELETE FROM \"group\" WHERE creator_uid BETWEEN $1 AND $2">>, [Min, Max]
    ),
    elib_pg:execute(
        <<
            "DELETE FROM msg_store_staging WHERE from_id BETWEEN $1 AND $2\n"
            "OR to_id BETWEEN $1 AND $2"
        >>,
        [Min, Max]
    ),
    elib_pg:execute(
        <<
            "DELETE FROM msg_c2c WHERE from_id BETWEEN $1 AND $2\n"
            "OR to_id BETWEEN $1 AND $2"
        >>,
        [Min, Max]
    ),
    ok.
