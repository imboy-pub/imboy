%% @doc E2EE C2G（群聊）消息全链路（staging → msg_store_worker 异步落库 →
%% 正式表和 archive）密文保真与 conv_seq 一致性集成测试。
%%
%% 与 C2C 的关键差异（真库审查确认）：msg_c2c.payload 是 text 列、staging
%% 时裸密文会被包装成 JSON 字符串再在 worker 落库前 unwrap 还原；而
%% msg_c2g.payload 是 **jsonb** 列，且 msg_c2g_logic:do_send_c2g/5 在 staging
%% 前就把整条消息（含 to/e2ee 等）jsone:encode 成完整 JSON 信封，staging 阶段
%% 天然是合法 JSON，不会触发 payload 包装/unwrap 路径。E2EE 密文实际保真的
%% 关键点在于 e2ee 字段（map envelope）本身能否在 staging→worker→
%% msg_c2g_repo:write_accepted_msg 全链路中不被结构破坏地存回
%% msg_c2g.e2ee（jsonb）列，且 archive 必须复用 staging 固化的 conv_seq。
-module(e2ee_c2g_message_pipeline_integration_tests).

-include_lib("eunit/include/eunit.hrl").
-include("e2ee_pipeline_enabled_fixture.hrl").

e2ee_c2g_pipeline_test_() ->
    _ = eunit_runner:eunit_setup(),
    application:set_env(imboy, env, test),
    case eunit_runner:eunit_try_db() of
        {ok, _Driver, _Conn} ->
            {foreach, fun setup/0, fun cleanup/1, [
                {"经 msg_c2g_logic:c2g/3 的群聊 e2ee 发送按 WAL fail-closed 拒收且不落库",
                    enabled_e2ee_pipeline_test(fun test_via_c2g_logic_e2ee_fail_closed/0)},
                {"RC 默认关闭 E2EE：真实 C2G 入口拒绝并且无落库、无 ACK",
                    fun test_via_c2g_logic_e2ee_default_off/0},
                {"直接 staging 边界：group_to_id_list 多接收者 + e2ee envelope 落正式表保真",
                    fun test_raw_stage_multi_recipient_survives_pipeline/0}
            ]};
        {error, _Reason} ->
            {"Database not available", fun() -> {skip, "Database not available"} end}
    end.

setup() ->
    {ok, Owner} = create_test_user(<<"e2ee_c2g_owner">>),
    {ok, Member} = create_test_user(<<"e2ee_c2g_member">>),
    {ok, Gid} = create_test_group(Owner, <<"e2ee_c2g_test_group">>),
    ok = group_member_ds:add_member(Gid, Member),
    wal_eunit_support:with_wal_setup([Owner, Member], fun(Wal) ->
        wal_eunit_support:scoped_setup(?MODULE, [{msg_archive_enabled, true}], fun() ->
            #{owner => Owner, member => Member, gid => Gid, wal => Wal}
        end)
    end).

cleanup(Context) ->
    wal_eunit_support:scoped_cleanup(?MODULE, Context).

get_context() ->
    persistent_term:get({?MODULE, test_context}).

%% ===================================================================
%% 测试用例
%% ===================================================================

test_via_c2g_logic_e2ee_fail_closed() ->
    {MsgId, Owner, Data} = c2g_e2ee_test_frame(),
    assert_e2ee_enabled_frame_fixture(),
    ?assertMatch(
        {reply, #{
            <<"id">> := MsgId,
            <<"type">> := <<"S2C">>,
            <<"action">> := <<"service_unavailable">>
        }},
        msg_c2g_logic:c2g(MsgId, Owner, Data)
    ),
    assert_c2g_e2ee_not_persisted(MsgId),
    ok.

test_via_c2g_logic_e2ee_default_off() ->
    {MsgId, Owner, Data} = c2g_e2ee_test_frame(),
    %% This case has no compiled-bit or policy snapshot mocks.
    ?assertEqual({error, <<"e2ee_disabled">>}, imboy_policy:validate_e2ee_frame(
        <<"text">>, <<>>, maps:get(<<"e2ee">>, Data)
    )),
    ?assertMatch(
        {reply, #{
            <<"id">> := MsgId,
            <<"type">> := <<"S2C">>,
            <<"action">> := <<"policy_violation">>,
            <<"payload">> := #{<<"reason">> := <<"e2ee_disabled">>}
        }},
        msg_c2g_logic:c2g(MsgId, Owner, Data)
    ),
    assert_c2g_e2ee_not_persisted(MsgId),
    ok.

c2g_e2ee_test_frame() ->
    #{owner := Owner, gid := Gid} = get_context(),
    ok = wal_eunit_support:prepare_group(Gid),
    MsgId = integer_to_binary(elib_tsid:generate(msg_c2g)),
    E2EE = #{
        <<"ciphertext">> => <<"Z3JvdXBfZW5jcnlwdGVkX2NpcGhlcnRleHQ">>,
        <<"iv">> => <<"MTIzNDU2Nzg5MDEy">>,
        <<"tag">> => <<"YWJjZGVmZ2hpams">>,
        <<"alg">> => <<"AES-256-GCM">>
    },
    Data = #{
        <<"to">> => integer_to_binary(Gid),
        <<"payload">> => #{<<"text">> => <<"[E2EE]"/utf8>>},
        <<"created_at">> => elib_dt:millisecond(),
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => E2EE
    },
    {MsgId, Owner, Data}.

assert_c2g_e2ee_not_persisted(MsgId) ->
    ?assertEqual({error, not_found}, msg_c2g_repo:find_msg_by_id(MsgId)),
    ?assertEqual(
        {ok, []},
        elib_pg:query(
            <<"SELECT 1 FROM public.msg_c2g_timeline WHERE msg_id=$1">>,
            [MsgId]
        )
    ),
    ?assertEqual(
        {ok, []},
        elib_pg:query(
            <<"SELECT 1 FROM public.msg_store_staging WHERE type='c2g' AND msg_id=$1">>,
            [MsgId]
        )
    ),
    receive
        {journal_commit_ack, #{<<"in_reply_to">> := MsgId}} -> ?assert(false)
    after 0 ->
        ok
    end,
    ok.

test_raw_stage_multi_recipient_survives_pipeline() ->
    #{owner := Owner, member := Member, gid := Gid} = get_context(),
    MsgId = integer_to_binary(elib_tsid:generate(msg_c2g)),
    E2EE = #{
        <<"ciphertext">> => <<"14bVkXq8ZpQ2mR7sT9uWaBcDeFgHiJkLmNoPqRsTuVwXyZ">>,
        <<"iv">> => <<"OTg3NjU0MzIxMDk4">>,
        <<"tag">> => <<"a2ptaWhnZmVkY2Jh">>,
        <<"alg">> => <<"AES-256-GCM">>
    },
    Envelope = #{
        <<"id">> => MsgId,
        <<"type">> => <<"C2G">>,
        <<"from">> => Owner,
        <<"to">> => Gid,
        <<"payload">> => #{<<"body">> => <<"raw stage 群消息"/utf8>>},
        <<"e2ee">> => E2EE
    },
    Msg2 = jsone:encode(Envelope, [native_utf8]),
    Now = elib_dt:now(),

    {ok, new, ConvSeq, RecipientUids} = msg_store_ds:stage(
        <<"c2g">>, MsgId, <<"text">>, <<"send">>, E2EE, Msg2, Owner, Gid, Now, Now
    ),
    ?assertEqual(lists:sort([Owner, Member]), lists:sort(RecipientUids)),
    ok = msg_store_ds:enqueue(<<"c2g">>, MsgId, Envelope),

    {ok, Row} = wait_for_final_row(MsgId),
    E2EEDecoded = jsone:decode(maps:get(<<"e2ee">>, Row), [{object_format, map}]),
    ?assertEqual(E2EE, E2EEDecoded),
    assert_archive_matches_timeline_seq(MsgId, ConvSeq),

    %% 时间线表必须给两个接收者都建行（多接收者投递）
    {ok, TimelineRows} = elib_pg:query(
        <<"SELECT to_uid FROM public.msg_c2g_timeline WHERE msg_id = $1">>, [MsgId]
    ),
    ToUids = lists:sort([maps:get(<<"to_uid">>, R) || R <- TimelineRows]),
    ?assertEqual(lists:sort([Owner, Member]), ToUids).

%% ===================================================================
%% 辅助函数
%% ===================================================================

wait_for_final_row(MsgId) ->
    wait_for_final_row(MsgId, 100).

wait_for_final_row(_MsgId, 0) ->
    error(final_row_not_ready);
wait_for_final_row(MsgId, AttemptsLeft) ->
    case
        elib_pg:query(
            <<"SELECT payload, e2ee FROM public.msg_c2g WHERE msg_id = $1 LIMIT 1">>, [MsgId]
        )
    of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            timer:sleep(50),
            wait_for_final_row(MsgId, AttemptsLeft - 1);
        {error, Reason} ->
            {error, Reason}
    end.

assert_archive_matches_timeline_seq(MsgId) ->
    {ok, [#{<<"conv_seq">> := TimelineSeq}]} = elib_pg:query(
        <<"SELECT DISTINCT conv_seq FROM public.msg_c2g_timeline WHERE msg_id = $1">>, [MsgId]
    ),
    ?assertEqual(TimelineSeq, wait_for_archive_seq(MsgId, 100)),
    TimelineSeq.

assert_archive_matches_timeline_seq(MsgId, ExpectedSeq) ->
    ?assertEqual(ExpectedSeq, assert_archive_matches_timeline_seq(MsgId)).

wait_for_archive_seq(_MsgId, 0) ->
    error(archive_row_not_ready);
wait_for_archive_seq(MsgId, AttemptsLeft) ->
    case
        elib_pg:query(
            <<"SELECT conv_seq FROM public.msg_store WHERE msg_id = $1 LIMIT 1">>, [MsgId]
        )
    of
        {ok, [#{<<"conv_seq">> := ConvSeq}]} ->
            ConvSeq;
        {ok, []} ->
            timer:sleep(50),
            wait_for_archive_seq(MsgId, AttemptsLeft - 1);
        {error, Reason} ->
            error({archive_query_failed, Reason})
    end.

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
