%% @doc 消息引用回复功能集成测试
%% 测试范围：
%% - 单聊引用回复
%% - 群聊引用回复
%% - 嵌套引用
%% - 引用消息摘要
%% - 引用不存在的消息
-module(msg_reply_integration_tests).

-include_lib("eunit/include/eunit.hrl").

%% 测试夹具
msg_reply_test_() ->
    _ = eunit_runner:eunit_setup(),
    %% 真库套件防 mock 污染：全量 VM 中前序 meck 套件若泄漏未卸载
    %% （run 41417571502 实证 elib_pg mock 残留致本套件查询返回 mock
    %% 夹具数据 badmap），先全量卸载再连库。meck:unload() 对无 mock
    %% 状态是 no-op，catch 兜底防未初始化异常。
    _ = (catch meck:unload()),
    application:set_env(imboy, env, test),
    case eunit_runner:eunit_try_db() of
        {ok, Driver, Conn} ->
            %% This is a readiness probe, not a suite-owned checkout.
            ok = pooler:return_member(Driver, Conn, ok),
            %% 组级预算 30s（照 msg_forward_integration_tests 同款样板）：
            %% 轮询自有预算 5.1-6.5s 恒大于 eunit 默认 5s 单测超时，负载下
            %% eunit 必先开枪（门十七 blame [1,2,1,1] = test_c2g_reply 超时）。
            %% 放宽预算不弱化断言：超预算仍失败并给出明确诊断。
            {foreach, fun setup/0, fun cleanup/1, [
                {"单聊引用回复", {timeout, 30, fun test_c2c_reply/0}},
                {"单聊客户端引用格式", {timeout, 30, fun test_c2c_client_quote/0}},
                {"群聊引用回复", {timeout, 30, fun test_c2g_reply/0}},
                {"引用消息摘要生成", {timeout, 30, fun test_reply_snippet/0}},
                {"引用不存在的消息", {timeout, 30, fun test_reply_nonexistent_msg/0}},
                {"引用回复消息列表查询", {timeout, 30, fun test_get_reply_chain/0}},
                {"批量引用回复", {timeout, 30, fun test_batch_reply/0}}
            ]};
        {error, _Reason} ->
            %% eunit 无 skip 语义：{skip,...} 被计 cancel 使整轮失败
            %% （同 talk_record t06 已修模式），改空清单让位。
            io:format(user, "MSG_REPLY_EUNIT_YIELD reason=db_not_available~n"),
            []
    end.

setup() ->
    % 创建测试用户
    {ok, User1} = create_test_user(<<"user1_reply">>),
    {ok, User2} = create_test_user(<<"user2_reply">>),
    % 创建好友关系
    ok = ensure_friends(User1, User2),
    % 创建测试群组
    {ok, Group} = create_test_group(User1, <<"reply_test_group">>),
    ok = group_member_ds:add_member(Group, User2),
    Wal = wal_eunit_support:install([User1, User2]),
    Context = #{user1 => User1, user2 => User2, group => Group, wal => Wal},
    persistent_term:put({?MODULE, test_context}, Context),
    Context.

cleanup(Context) ->
    persistent_term:erase({?MODULE, test_context}),
    wal_eunit_support:cleanup(maps:get(wal, Context)),
    ok.

%% ===================================================================
%% 测试用例
%% ===================================================================

test_c2c_reply() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),

    % 1. 发送原始消息
    OriginalContent = <<"这是一条原始消息，用于测试引用回复功能"/utf8>>,
    OriginalMsgId = send_c2c_message(
        User1, User2, #{<<"text">> => OriginalContent}
    ),

    % 2. 发送引用回复（WAL 受理契约：顶层 reply_to，action 为空）
    ReplyContent = <<"这是回复内容"/utf8>>,
    ReplyMsgId = send_c2c_message(
        User2,
        User1,
        #{<<"text">> => ReplyContent},
        #{
            <<"reply_to">> => #{
                <<"msg_id">> => OriginalMsgId,
                <<"from_id">> => User1
            }
        }
    ),

    % 3. 验证回复消息已落库，正文与引用键按 WAL 投影契约持久化
    {ok, ReplyMsg} = msg_c2c_repo:find_msg_by_id(ReplyMsgId),
    ?assertEqual(User2, maps:get(<<"from_id">>, ReplyMsg)),
    ?assertEqual(
        #{<<"text">> => ReplyContent},
        jsone:decode(maps:get(<<"payload">>, ReplyMsg), [{object_format, map}])
    ),
    ?assertMatch(
        {ok, [
            #{
                <<"msg_id">> := ReplyMsgId,
                <<"reply_to_msg_id">> := OriginalMsgId,
                <<"reply_to_from_id">> := null,
                <<"reply_snippet">> := null
            }
        ]},
        msg_c2c_repo:find_by_reply_to_msg_id(OriginalMsgId)
    ),
    ok.

test_c2c_client_quote() ->
    #{user1 := User1, user2 := User2} = get_context(),
    OriginalId = send_c2c_message(
        User1, User2, #{<<"text">> => <<"server original">>}
    ),
    ReplyId = send_c2c_message(
        User2,
        User1,
        #{
            <<"quote_msg">> => #{<<"id">> => OriginalId, <<"text">> => <<"client copy">>},
            <<"quote_text">> => <<"reply body">>
        },
        #{<<"msg_type">> => <<"quote">>}
    ),
    {ok, ReplyMsg} = msg_c2c_repo:find_msg_by_id(ReplyId),
    ?assertEqual(<<"quote">>, maps:get(<<"msg_type">>, ReplyMsg)),
    Payload = jsone:decode(maps:get(<<"payload">>, ReplyMsg), [{object_format, map}]),
    ?assertEqual(<<"reply body">>, maps:get(<<"quote_text">>, Payload)),
    ?assertMatch(
        #{
            <<"text">> := <<"client copy">>
        },
        maps:get(<<"quote_msg">>, Payload)
    ),
    ?assertMatch(
        {ok, [
            #{
                <<"msg_id">> := ReplyId,
                <<"reply_to_msg_id">> := OriginalId,
                <<"reply_to_from_id">> := null,
                <<"reply_snippet">> := null
            }
        ]},
        msg_c2c_repo:find_by_reply_to_msg_id(OriginalId)
    ),
    ok.

test_c2g_reply() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    Group = maps:get(group, Context),

    % 1. 发送原始群聊消息
    OriginalMsgId = send_c2g_message(
        User1, Group, #{<<"content">> => <<"群聊原始消息"/utf8>>}
    ),

    % 2. 发送引用回复（WAL 受理契约：顶层 reply_to，action 为空）
    ReplyContent = <<"群聊回复内容"/utf8>>,
    ReplyMsgId = send_c2g_message(
        User1,
        Group,
        #{<<"content">> => ReplyContent},
        #{
            <<"reply_to">> => #{
                <<"msg_id">> => OriginalMsgId,
                <<"from_id">> => User1
            }
        }
    ),

    % 3. 验证回复消息已落库，引用三列按投影契约持久化
    {ok, ReplyMsg} = msg_c2g_repo:find_msg_by_id(ReplyMsgId),
    ?assertEqual(User1, maps:get(<<"from_id">>, ReplyMsg)),
    PayloadJson = maps:get(<<"payload">>, ReplyMsg),
    Payload = jsone:decode(PayloadJson, [{object_format, map}]),
    ?assertEqual(ReplyContent, maps:get(<<"content">>, Payload)),
    ?assertEqual(ReplyContent, maps:get(<<"text">>, Payload)),
    {ok, ReplyColumns} = elib_pg:one(
        <<
            "SELECT reply_to_msg_id, reply_to_from_id, reply_snippet "
            "FROM public.msg_c2g WHERE msg_id=$1"
        >>,
        [ReplyMsgId]
    ),
    ?assertEqual(
        #{
            <<"reply_to_msg_id">> => OriginalMsgId,
            <<"reply_to_from_id">> => User1,
            <<"reply_snippet">> => <<>>
        },
        ReplyColumns
    ),
    ok.

test_reply_snippet() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),

    % 1. 发送一条长消息
    OriginalMsgId = integer_to_binary(elib_tsid:generate(msg_c2c)),
    LongContent = <<"这是一条很长的消息，用于测试消息摘要功能。消息摘要应该只截取前50个字符，以便在引用回复时显示简洁的预览。"/utf8>>,
    NowTs = elib_dt:now(),
    ok = msg_c2c_repo:write_msg(
        NowTs, OriginalMsgId, LongContent, User1, User2, NowTs, <<"text">>, null
    ),

    % 2. 基于当前实现直接提取引用摘要
    ReplyData = #{
        <<"payload">> => <<"回复"/utf8>>,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<"reply">>,
        <<"reply_to">> => #{
            <<"msg_id">> => OriginalMsgId,
            <<"from_id">> => integer_to_binary(User1)
        },
        <<"created_at">> => elib_dt:millisecond()
    },
    {ReplyToMsgId, ReplyToFromId, ReplySnippet} = msg_c2c_logic:extract_reply_info(ReplyData),

    % 3. 验证摘要提取结果
    OriginalChars = unicode:characters_to_list(LongContent),
    {Prefix, Rest} = lists:split(min(length(OriginalChars), 50), OriginalChars),
    ExpectedSnippet = unicode:characters_to_binary(
        case Rest of
            [] -> Prefix;
            _ -> Prefix ++ "..."
        end
    ),
    ?assertEqual(OriginalMsgId, ReplyToMsgId),
    ?assertEqual(User1, ReplyToFromId),
    ?assertEqual(ExpectedSnippet, ReplySnippet).

test_reply_nonexistent_msg() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),

    % WAL 受理契约：引用不存在的消息不查 PG、不拒收，记录 reply_to_msg_id；
    % 读取面因无法配对来源而返回空摘要。
    MissingId = integer_to_binary(elib_tsid:generate(msg_c2c)),
    ?assertEqual({error, not_found}, msg_c2c_repo:find_msg_by_id(MissingId)),
    ?assertEqual({ok, []}, msg_c2c_repo:find_by_reply_to_msg_id(MissingId)),
    ReplyMsgId = send_c2c_message(
        User1,
        User2,
        #{<<"text">> => <<"回复不存在消息"/utf8>>},
        #{
            <<"reply_to">> => #{
                <<"msg_id">> => MissingId,
                <<"from_id">> => User2
            }
        }
    ),
    ?assertMatch(
        {ok, [
            #{
                <<"msg_id">> := ReplyMsgId,
                <<"reply_to_msg_id">> := MissingId,
                <<"reply_to_from_id">> := null,
                <<"reply_snippet">> := null
            }
        ]},
        msg_c2c_repo:find_by_reply_to_msg_id(MissingId)
    ),
    ok.

test_get_reply_chain() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),

    % 1. 写入一条原始消息
    MsgId1 = integer_to_binary(elib_tsid:generate(msg_c2c)),
    NowTs = elib_dt:now(),
    ok = msg_c2c_repo:write_msg(
        NowTs, MsgId1, <<"消息1"/utf8>>, User1, User2, NowTs, <<"text">>, null
    ),

    % 2. 当前 repo 尚未支持按 reply_to 查询，保持兼容返回空列表
    {ok, Chain} = msg_c2c_repo:find_by_reply_to_msg_id(MsgId1),

    % 3. 验证兼容返回
    ?assertEqual([], Chain).

test_batch_reply() ->
    Context = get_context(),
    User1 = maps:get(user1, Context),
    User2 = maps:get(user2, Context),

    % 1. 发送多条消息
    MsgIds = lists:map(
        fun(N) ->
            send_c2c_message(User1, User2, #{<<"text">> => <<N/integer, "批量回复测试消息"/utf8>>})
        end,
        lists:seq(1, 3)
    ),

    % 2. 对多条消息进行引用回复
    ReplyIds = lists:map(
        fun(OriginalMsgId) ->
            send_c2c_message(
                User2,
                User1,
                #{<<"text">> => <<"批量回复"/utf8>>},
                #{
                    <<"reply_to">> => #{
                        <<"msg_id">> => OriginalMsgId,
                        <<"from_id">> => User1
                    }
                }
            )
        end,
        MsgIds
    ),
    ?assertEqual(3, length(ReplyIds)),

    % 3. 每条回复均可按引用目标查询并持久化 reply_to_msg_id
    lists:foreach(
        fun({OriginalMsgId, ReplyMsgId}) ->
            ?assertMatch(
                {ok, [
                    #{
                        <<"msg_id">> := ReplyMsgId,
                        <<"reply_to_msg_id">> := OriginalMsgId,
                        <<"reply_snippet">> := null
                    }
                ]},
                msg_c2c_repo:find_by_reply_to_msg_id(OriginalMsgId)
            )
        end,
        lists:zip(MsgIds, ReplyIds)
    ),
    ok.

%% ===================================================================
%% 辅助函数
%% ===================================================================

get_context() ->
    persistent_term:get({?MODULE, test_context}).

wait_for_c2c_messages(MsgIds) ->
    lists:foreach(fun wait_for_c2c_message/1, MsgIds),
    ok.

wait_for_c2c_message(MsgId) ->
    wait_for_c2c_message(MsgId, 100).

wait_for_c2c_message(_MsgId, 0) ->
    error(c2c_message_not_ready);
wait_for_c2c_message(MsgId, AttemptsLeft) ->
    case msg_c2c_repo:find_msg_by_id(MsgId) of
        {ok, _Msg} ->
            ok;
        _ ->
            timer:sleep(50),
            wait_for_c2c_message(MsgId, AttemptsLeft - 1)
    end.

wait_for_c2g_message(MsgId) ->
    wait_for_c2g_message(MsgId, 100).

wait_for_c2g_message(_MsgId, 0) ->
    error(c2g_message_not_ready);
wait_for_c2g_message(MsgId, AttemptsLeft) ->
    case msg_c2g_repo:find_msg_by_id(MsgId) of
        {ok, _Msg} ->
            ok;
        _ ->
            timer:sleep(50),
            wait_for_c2g_message(MsgId, AttemptsLeft - 1)
    end.

send_c2c_message(From, To, Payload) ->
    send_c2c_message(From, To, Payload, #{}).

send_c2c_message(From, To, Payload, Extra) ->
    Context = get_context(),
    MsgId = integer_to_binary(elib_tsid:generate(msg_c2c)),
    ok = wal_eunit_support:send_c2c(
        MsgId, From, To, Payload, maps:get(wal, Context), Extra
    ),
    ok = wal_eunit_support:wait_c2c(MsgId),
    MsgId.

send_c2g_message(From, Group, Payload) ->
    send_c2g_message(From, Group, Payload, #{}).

send_c2g_message(From, Group, Payload, Extra) ->
    Context = get_context(),
    MsgId = integer_to_binary(elib_tsid:generate(msg_c2g)),
    ok = wal_eunit_support:send_c2g(
        MsgId, From, Group, Payload, maps:get(wal, Context), Extra
    ),
    ok = wal_eunit_support:wait_c2g(MsgId),
    MsgId.

wait_for_c2g_timeline_message(MsgId) ->
    wait_for_c2g_timeline_message(MsgId, 100).

wait_for_c2g_timeline_message(_MsgId, 0) ->
    error(c2g_timeline_message_not_ready);
wait_for_c2g_timeline_message(MsgId, AttemptsLeft) ->
    case msg_c2g_timeline_repo:find_by_msg_id(MsgId) of
        {ok, [_ | _]} ->
            ok;
        _ ->
            timer:sleep(50),
            wait_for_c2g_timeline_message(MsgId, AttemptsLeft - 1)
    end.

ensure_friends(User1, User2) ->
    NowTs = elib_dt:now(),
    ok = friend_ds:confirm_friend(
        friend_ds:is_friend(User1, User2),
        User1,
        User2,
        <<>>,
        #{<<"is_from">> => 1, <<"source">> => <<"test">>},
        <<>>,
        NowTs
    ),
    ok = friend_ds:confirm_friend(
        friend_ds:is_friend(User2, User1),
        User2,
        User1,
        <<>>,
        #{<<"source">> => <<"test">>},
        <<>>,
        NowTs
    ),
    ok = friend_ds:invalidate_cache(User1, User2),
    imboy_cache:flush({check_relationship3, User1, User2}),
    imboy_cache:flush({check_relationship3, User2, User1}),
    ok.

create_test_user(Nickname) ->
    Uid = elib_tsid:generate(user),
    %% 后缀用 uid 本身：phash2(Uid, 1e9) 在共享库多轮累计下会撞
    %% account/email 唯一索引（23505）
    Suffix = integer_to_binary(Uid),
    User = #{
        <<"nickname">> => Nickname,
        <<"account">> => <<Nickname/binary, "_", Suffix/binary>>,
        <<"mobile">> => <<"13", (integer_to_binary(Uid))/binary>>,
        <<"email">> => <<"test_", Suffix/binary, "@example.com">>,
        <<"password">> => <<"password123">>,
        <<"reg_ip">> => <<"127.0.0.1">>,
        <<"reg_cosv">> => <<"perf-test">>
    },
    %% 套件隔离治理：user_repo:save/1 强制服务端生成 TSID（create/1 只返回
    %% ok 且丢弃调用方 uid），必须取返回的真实 id；否则成员/好友/消息等
    %% 全部引用一个不存在的用户行（孤儿用户）。
    {ok, RealUid} = user_ds:insert_and_get_id(User),
    {ok, RealUid}.

create_test_group(OwnerId, Name) ->
    %% 套件隔离治理：group_repo:add/2 会重新生成 group_info TSID 作为群行
    %% 真实 id（8fba5140 修 42701 重复列引入），调用方自造 gid 被丢弃，
    %% 且 create/1 只返回 ok。直接走 add/2 拿真实 id，成员行/断言才有
    %% 正确的 group_id；此前沿用自造 gid 时成员行挂在孤儿 group_id 上，
    %% 「按 Gid 反查群行」类断言（如转让守卫）随生成器序列对齐与否假绿或炸。
    Data = #{
        <<"owner_uid">> => OwnerId,
        <<"creator_uid">> => OwnerId,
        <<"title">> => Name,
        <<"status">> => 1,
        <<"created_at">> => elib_dt:now(),
        <<"updated_at">> => elib_dt:now()
    },
    {ok, Gid} = elib_pg:with_tx(fun(Conn) -> group_repo:add(Conn, Data) end),
    ok = group_member_ds:add_member(Gid, OwnerId),
    {ok, Gid}.
