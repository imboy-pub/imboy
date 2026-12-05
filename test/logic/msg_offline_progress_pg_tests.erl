-module(msg_offline_progress_pg_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% R01（IMBOY-TIMEZONE-REPAIR-V1）：离线同步进度脱离客户端创建时间。
%%%
%%% 真实 PG（隔离库）验证：
%%%   R01-1 晚到旧 created_at（11:51 < 已保存游标 12:00）仍可获取：
%%%         带 DID 的按设备拉取不再按 created_at 过滤（pending 集合语义）
%%%   R01-2 时钟 ±10 分钟偏移不遗漏；ACK 后集合收缩（重复拉取有界）
%%%   R01-3 C2G 跨群 v2 cursor：服务端投递进度（per-group conv_seq，B 边界
%%%         钳制）跨群推进，重复拉取无丢失、无无限循环
%%%   R01-4 cursor 版本化：旧 v1 token 继续解码；v2 roundtrip；坏 token 拒绝
%%%   R01-5 补扫恢复位置可断言：批次推进、终点=已消费 seq、B 钳制
%%%   R01-S2C（IMBOY_SYNC_V2_5_20261204/T09）：S2C 通道同款对齐——带 DID 的
%%%         按设备拉取不再按 created_at 过滤（晚到旧 created_at 不漏）；
%%%         ACK 后 per-device 集合收缩（重复拉取有界）
%%%   R01-C2C-MARK（IMBOY_SYNC_V2_5_20261204/T-扩展）：E2EE per_device 信封行
%%%         的 PG 级标记路径——本设备不可交付（devices 无本机 DID）的 C2C 行
%%%         带 DID 拉取时被滤除并按 (uid, did) 标记 msg_delivery（出 pending
%%%         集合，重复拉取不再取回，主行保留），结果空页不报 has_more=true；
%%%         可交付行（devices 含本机 DID）保持 R01 pending 集合语义（ACK 收缩）
%%%===================================================================

-define(R1_GA, 997001).
-define(R1_GB, 997002).
-define(R1_GC, 997003).
-define(R1_GD, 997004).
-define(R1_UID, 99701001).
-define(R1_SENDER, 99701002).
-define(C2C_A, 99702001).
-define(C2C_B, 99702002).
-define(S2C_UID, 99702003).
-define(S2C_SENDER, 99702004).
-define(C2C_KEY, <<"c2c:99702001:99702002">>).
-define(DID, <<"d1">>).

%% 客户端已保存游标：12:00:00Z（毫秒）
-define(CURSOR_1200_MS, 1789601600000).
-define(CURSOR_1200, <<"2026-09-16T23:33:20Z">>).

cursor_1200_rfc() -> elib_dt:to_rfc3339(?CURSOR_1200_MS, millisecond, "Z").
before_cursor_rfc(MinutesAgo) ->
    elib_dt:to_rfc3339(?CURSOR_1200_MS - MinutesAgo * 60000, millisecond, "Z").

%% ------------------------------------------------------------------
%% fixture
%% ------------------------------------------------------------------

cleanup() ->
    %% 迁移 255/256 起 staging 插入经触发器写入 forward source fact 表；
    %% 本套件 msg_id 固定，中断运行残留的事实行会撞唯一键——先清事实行。
    _ = elib_pg:execute(<<"DELETE FROM c2g_forward_source_fact WHERE msg_id LIKE $1">>, [
        <<"r01%">>
    ]),
    _ = elib_pg:execute(<<"DELETE FROM c2c_forward_source_fact WHERE msg_id LIKE $1">>, [
        <<"r01%">>
    ]),
    _ = elib_pg:execute(<<"DELETE FROM public.msg_c2c WHERE msg_id LIKE $1">>, [<<"r01c2c_%">>]),
    _ = elib_pg:execute(
        <<"DELETE FROM public.msg_store WHERE msg_id LIKE $1">>, [<<"r01c2c_%">>]
    ),
    _ = elib_pg:execute(
        <<"DELETE FROM public.msg_store_staging WHERE msg_id LIKE $1 OR msg_id LIKE $2">>,
        [<<"r01c2c_%">>, <<"r01stg_%">>]
    ),
    _ = elib_pg:execute(
        <<"DELETE FROM public.msg_s2c WHERE msg_id LIKE $1">>, [<<"r01s2c_%">>]
    ),
    _ = elib_pg:execute(<<"DELETE FROM public.msg_delivery WHERE uid = $1">>, [?C2C_A]),
    _ = elib_pg:execute(<<"DELETE FROM public.msg_delivery WHERE uid = $1">>, [?S2C_UID]),
    %% user_device fixture（r01_s2c_2 的第二未 ACK 活跃设备），随套件自清
    _ = elib_pg:execute(
        <<"DELETE FROM public.user_device WHERE user_id = $1">>, [?S2C_UID]
    ),
    %% msg_delivery 实际列是 to_uid（上面两条 uid 语句为历史遗留，恒 {error,_}
    %% 被忽略，ACK/标记行会跨运行残留）；R01-C2C-MARK 的标记路径依赖
    %% 「首轮拉取前 (uid, did) 无标记」这一前提，故按本套件 msg_id 前缀补一条
    %% 有效的清理（S2C/C2C 的 ACK 行同受益，全部 msg_id 均以 r01 开头）。
    _ = elib_pg:execute(
        <<"DELETE FROM public.msg_delivery WHERE msg_id LIKE $1">>, [<<"r01%">>]
    ),
    _ = elib_pg:execute(<<"DELETE FROM public.msg_store_seq WHERE conv_key = $1">>, [?C2C_KEY]),
    _ = elib_pg:execute(<<"DELETE FROM msg_c2g_timeline WHERE to_gid = $1">>, [?R1_GA]),
    _ = elib_pg:execute(<<"DELETE FROM msg_c2g_timeline WHERE to_gid = $1">>, [?R1_GB]),
    _ = elib_pg:execute(<<"DELETE FROM msg_c2g_timeline WHERE to_gid = $1">>, [?R1_GC]),
    _ = elib_pg:execute(<<"DELETE FROM msg_c2g_timeline WHERE to_gid = $1">>, [?R1_GD]),
    _ = elib_pg:execute(
        <<"DELETE FROM msg_c2g WHERE to_id IN ($1, $2, $3, $4)">>,
        [?R1_GA, ?R1_GB, ?R1_GC, ?R1_GD]
    ),
    _ = elib_pg:execute(
        <<"DELETE FROM msg_store WHERE conv_key IN ($1, $2, $3, $4)">>,
        [<<"c2g:997001">>, <<"c2g:997002">>, <<"c2g:997003">>, <<"c2g:997004">>]
    ),
    _ = elib_pg:execute(
        <<"DELETE FROM msg_store_staging WHERE type='c2g' AND to_id IN ($1, $2, $3, $4)">>,
        [?R1_GA, ?R1_GB, ?R1_GC, ?R1_GD]
    ),
    _ = elib_pg:execute(
        <<"DELETE FROM msg_store_seq WHERE conv_key IN ($1, $2, $3, $4)">>,
        [<<"c2g:997001">>, <<"c2g:997002">>, <<"c2g:997003">>, <<"c2g:997004">>]
    ),
    _ = elib_pg:execute(<<"DELETE FROM group_member_generation WHERE group_id IN ($1, $2)">>, [
        ?R1_GA, ?R1_GB
    ]),
    _ = elib_pg:execute(<<"DELETE FROM group_member_generation WHERE group_id IN ($1, $2)">>, [
        ?R1_GC, ?R1_GD
    ]),
    _ = elib_pg:execute(<<"DELETE FROM group_member WHERE group_id IN ($1, $2)">>, [
        ?R1_GA, ?R1_GB
    ]),
    _ = elib_pg:execute(<<"DELETE FROM group_member WHERE group_id IN ($1, $2)">>, [
        ?R1_GC, ?R1_GD
    ]),
    _ = elib_pg:execute(<<"DELETE FROM \"group\" WHERE id IN ($1, $2)">>, [?R1_GA, ?R1_GB]),
    _ = elib_pg:execute(<<"DELETE FROM \"group\" WHERE id IN ($1, $2)">>, [?R1_GC, ?R1_GD]),
    ok.

setup_group(Gid) ->
    {ok, _} =
        elib_pg:execute(
            <<"INSERT INTO \"group\" (id, owner_uid, creator_uid, title, status) ",
                "VALUES ($1, $2, $2, 'r01_fixture', 1)">>,
            [Gid, ?R1_SENDER]
        ),
    {ok, _} =
        elib_pg:execute(
            <<"INSERT INTO group_member (id, group_id, user_id, role, is_join, status) ",
                "VALUES ($1, $2, $3, 4, true, 1), ($4, $2, $5, 1, true, 1)">>,
            [Gid * 10 + 1, Gid, ?R1_SENDER, Gid * 10 + 2, ?R1_UID]
        ),
    {ok, _} =
        elib_pg:execute(
            <<"INSERT INTO group_member_generation (group_id, user_id, generation_no, start_seq) ",
                "VALUES ($1, $2, 1, 1), ($1, $3, 1, 1)">>,
            [Gid, ?R1_SENDER, ?R1_UID]
        ),
    ok.

%% C2C 直插正式行（已持久接受，未 ACK；conv_seq 显式给出）
insert_c2c(MsgId, FromId, ToId, CreatedAtRfc, Seq) ->
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO msg_c2c (id, from_id, to_id, msg_id, msg_type, payload, "
                "created_at, server_ts, conv_seq) ",
                "VALUES ($1, $2, $3, $4, 'text', '{}', $5, $5, $6)"
            >>,
            [99710000 + Seq, FromId, ToId, MsgId, CreatedAtRfc, Seq]
        ),
    ok.

%% C2C 直插正式行（带 E2EE per_device fan-out 信封）。信封形态对齐 PFv3 客户端
%% 上报（meta_version/fan_out/devices，设备项形态与
%% test/lib/messaging_envelope_filter_tests.erl 的纯判定矩阵一致）；
%% DevicesJson 是 devices 对象的 JSON 文本——是否含本机 DID（"d1"）决定
%% filter_c2c_for_device 的 keep/drop（drop 分支会按 (uid, did) 标记 msg_delivery）。
insert_c2c_envelope(MsgId, FromId, ToId, CreatedAtRfc, Seq, DevicesJson) ->
    E2ee =
        <<"{\"meta_version\":3,\"fan_out\":\"per_device\",\"devices\":", DevicesJson/binary, "}">>,
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO msg_c2c (id, from_id, to_id, msg_id, msg_type, payload, e2ee, "
                "created_at, server_ts, conv_seq) ",
                "VALUES ($1, $2, $3, $4, 'text', '{}', $5::jsonb, $6, $6, $7)"
            >>,
            [99710000 + Seq, FromId, ToId, MsgId, E2ee, CreatedAtRfc, Seq]
        ),
    ok.

%% C2G 直插正文 + timeline + 归档行（conv_seq 显式给出）。
%% msg_store 行是 B 边界的正式表 max 来源（worker 归档后的产物）。
insert_c2g(Gid, MsgId, Seq) ->
    {ok, _} =
        elib_pg:execute(
            <<"INSERT INTO msg_c2g (id, from_id, to_id, msg_id, msg_type, payload, created_at) ",
                "VALUES ($1, $2, $3, $4, 'text', '{}', $5)">>,
            [Gid * 100 + Seq, ?R1_SENDER, Gid, MsgId, cursor_1200_rfc()]
        ),
    {ok, _} =
        elib_pg:execute(
            <<"INSERT INTO msg_c2g_timeline (msg_id, to_uid, to_gid, created_at, conv_seq) ",
                "VALUES ($1, $2, $3, $4, $5)">>,
            [MsgId, ?R1_UID, Gid, cursor_1200_rfc(), Seq]
        ),
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO msg_store (id, msg_id, chat_type, conv_key, conv_seq, msg_type, "
                "from_id, to_id, group_id, e2ee, sender_did, payload, created_at, server_ts) ",
                "VALUES ($1, $2, 'c2g', $3, $4, 'text', $5, $6, null, null, null, '{}', $7, $7)"
            >>,
            [
                Gid * 200 + Seq,
                MsgId,
                <<"c2g:", (integer_to_binary(Gid))/binary>>,
                Seq,
                ?R1_SENDER,
                Gid,
                cursor_1200_rfc()
            ]
        ),
    ok.

c2c_offline_ids(CursorMs) ->
    Payload = messaging_logic:offline(?C2C_A, 50, CursorMs, 0, 0, ?DID, undefined),
    lists:sort([
        maps:get(<<"msg_id">>, M)
     || M <- maps:get(<<"list">>, maps:get(<<"c2c">>, Payload))
    ]).

%% S2C 直插正式行（未 ACK；created_at 显式给出，action/msg_type 取 S2C 系统通知常规值）
insert_s2c(MsgId, CreatedAtRfc, N) ->
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO msg_s2c (id, from_id, to_id, msg_id, action, msg_type, e2ee, "
                "payload, server_ts, created_at) ",
                "VALUES ($1, $2, $3, $4, 'notification', 'system', null, '{}', $5, $5)"
            >>,
            [99730000 + N, ?S2C_SENDER, ?S2C_UID, MsgId, CreatedAtRfc]
        ),
    ok.

%% 带 DID 的 S2C 按设备拉取：pending 集合语义（时间游标被丢弃）
s2c_offline_ids(CursorMs) ->
    Payload = messaging_logic:offline(?S2C_UID, 50, 0, 0, CursorMs, ?DID, undefined),
    lists:sort([
        maps:get(<<"id">>, M)
     || M <- maps:get(<<"list">>, maps:get(<<"s2c">>, Payload))
    ]).

%% ------------------------------------------------------------------
%% R01-S2C-1：晚到旧 created_at 带 DID 不漏；无 DID（旧客户端）仍按时间过滤
%% ------------------------------------------------------------------
r01_s2c_1_late_old_created_at_reachable_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        MsgLate = <<"r01s2c_late">>,
        %% 服务端在游标之后新接受的 created_at=11:51（客户端时钟慢 9 分钟）
        insert_s2c(MsgLate, before_cursor_rfc(9), 1),

        %% 旧客户端（无 DID）保持时间游标语义：该消息按 created_at 过滤不取回
        PayloadOld = messaging_logic:offline(?S2C_UID, 50, 0, 0, ?CURSOR_1200_MS, <<>>, undefined),
        ?assertEqual(
            [],
            maps:get(<<"list">>, maps:get(<<"s2c">>, PayloadOld))
        ),

        %% 新语义（带 DID，按设备未 ACK 集合）：晚到旧时间消息不漏
        ?assertEqual([MsgLate], s2c_offline_ids(?CURSOR_1200_MS))
    end).

%% ------------------------------------------------------------------
%% R01-S2C-2：时钟 ±10 分钟不遗漏；按设备 ACK 后集合收缩（有界）
%% ------------------------------------------------------------------
r01_s2c_2_clock_skew_no_miss_and_bounded_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        MsgA = <<"r01s2c_sk1">>,
        MsgB = <<"r01s2c_sk2">>,
        %% 服务端接受顺序 1、2，created_at 分别比游标早 10 分钟 / 8 分钟
        insert_s2c(MsgA, before_cursor_rfc(10), 1),
        insert_s2c(MsgB, before_cursor_rfc(8), 2),

        ?assertEqual(
            lists:sort([MsgA, MsgB]), s2c_offline_ids(?CURSOR_1200_MS)
        ),

        %% 注册第二台活跃设备（从不 ACK）：delete_delivered_batch 的
        %% 「全部活跃设备均有标记才删主行」谓词因此不删主行——
        %% 下方 ACK 后的 [] 必须来自 pending_filter 读侧排除，而非主行删除，
        %% 本腿才真正钉住 per-device 未确认集合语义。
        {ok, _} =
            elib_pg:execute(
                <<
                    "INSERT INTO public.user_device (id, user_id, device_id, status, "
                    "last_active_at) VALUES (99740001, $1, 'd2', 1, NOW())"
                >>,
                [?S2C_UID]
            ),

        %% 按设备 ACK 后未确认集合收缩：重复拉取有界（不再重取；主行仍在）
        {ok, _} = msg_operation_ds:ack_s2c_batch([MsgA, MsgB], ?S2C_UID, ?DID),
        ?assertEqual([], s2c_offline_ids(?CURSOR_1200_MS)),
        %% 主行确实存活（排除来自 pending_filter 而非删除）
        {ok, [_Alive1, _Alive2]} =
            elib_pg:query(
                <<
                    "SELECT msg_id FROM public.msg_s2c WHERE msg_id = ANY($1::varchar[]) "
                    "ORDER BY msg_id"
                >>,
                [[MsgA, MsgB]]
            )
    end).

%% ------------------------------------------------------------------
%% R01-C2C-MARK-1：本设备不可交付的 per_device 信封行（devices 无本机 DID）
%% 带 DID 拉取时被滤除，且被按 (uid, did) 标记 msg_delivery——出 pending
%% 集合（重复拉取不再取回），主行保留（标记是排除不是删除）；
%% 滤除后的空页不报 has_more=true（total 同步收缩）
%% ------------------------------------------------------------------
r01_c2c_mark_1_denied_envelope_marked_off_pending_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        MsgDeny = <<"r01c2c_dn1">>,
        %% 换设备场景：信封只装对端设备 d2（无本机 d1），本设备永远解不开
        insert_c2c_envelope(
            MsgDeny,
            ?C2C_B,
            ?C2C_A,
            before_cursor_rfc(9),
            1,
            <<"{\"d2\":{\"ciphertext\":\"x\"}}">>
        ),

        Payload = messaging_logic:offline(?C2C_A, 50, 0, 0, 0, ?DID, undefined),
        C2c = maps:get(<<"c2c">>, Payload),
        %% 不可交付行不下发
        ?assertEqual([], maps:get(<<"list">>, C2c)),
        %% 先读后数：被滤行已按 (uid, did) 标记，total 不再计入
        ?assertEqual(0, maps:get(<<"total">>, C2c)),
        %% 结果空页绝不报 has_more=true
        ?assertEqual(false, maps:get(<<"has_more">>, C2c)),

        %% PG 级证明：filter 副作用已写 msg_delivery（c2c, msg_id, uid, did）
        {ok, [Marked]} =
            elib_pg:query(
                <<"SELECT to_did FROM public.msg_delivery WHERE msg_kind = 'c2c' ",
                    "AND msg_id = $1 AND to_uid = $2 AND to_did = $3">>,
                [MsgDeny, ?C2C_A, ?DID]
            ),
        ?assertMatch(#{<<"to_did">> := <<"d1">>}, Marked),

        %% 标记是排除不是删除：主行仍在 msg_c2c
        {ok, [Main]} =
            elib_pg:query(<<"SELECT msg_id FROM public.msg_c2c WHERE msg_id = $1">>, [MsgDeny]),
        ?assertMatch(#{<<"msg_id">> := MsgDeny}, Main),

        %% pending 集合已排除：重复拉取有界（不再取回）
        ?assertEqual([], c2c_offline_ids(?CURSOR_1200_MS))
    end).

%% ------------------------------------------------------------------
%% R01-C2C-MARK-2：可交付的 per_device 信封行（devices 含本机 DID）保持
%% R01 pending 集合语义——与同页不可交付行（devices 无本机 DID）精确切分；
%% ACK 后集合收缩（重复拉取有界）
%% ------------------------------------------------------------------
r01_c2c_mark_2_deliverable_envelope_keeps_pending_semantics_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        MsgKeep = <<"r01c2c_kp1">>,
        MsgDeny = <<"r01c2c_dn2">>,
        %% 同页两行 per_device 信封：kp1 装本机 d1（可交付）、dn2 只装对端 d2
        insert_c2c_envelope(
            MsgKeep,
            ?C2C_B,
            ?C2C_A,
            before_cursor_rfc(10),
            1,
            <<"{\"d1\":{\"ciphertext\":\"x\"}}">>
        ),
        insert_c2c_envelope(
            MsgDeny,
            ?C2C_B,
            ?C2C_A,
            before_cursor_rfc(8),
            2,
            <<"{\"d2\":{\"ciphertext\":\"x\"}}">>
        ),

        Payload = messaging_logic:offline(?C2C_A, 50, 0, 0, 0, ?DID, undefined),
        C2c = maps:get(<<"c2c">>, Payload),
        %% 不可交付行被切分滤除，可交付行照常下发
        ?assertEqual(
            [MsgKeep],
            [maps:get(<<"msg_id">>, M) || M <- maps:get(<<"list">>, C2c)]
        ),
        %% 被滤行首轮已标记：total 只计可交付行，has_more 不被钉成 true
        ?assertEqual(1, maps:get(<<"total">>, C2c)),
        ?assertEqual(false, maps:get(<<"has_more">>, C2c)),

        %% 可交付行保持 pending 集合语义：未 ACK 重复拉取仍取回（时间游标被丢弃）
        ?assertEqual([MsgKeep], c2c_offline_ids(?CURSOR_1200_MS)),

        %% ACK 后集合收缩：重复拉取有界（kp1 出集合；dn2 首轮已被标记不再取回）
        {ok, _} = msg_operation_ds:ack_c2c_batch([MsgKeep], ?C2C_A, ?DID),
        ?assertEqual([], c2c_offline_ids(?CURSOR_1200_MS))
    end).

%% ------------------------------------------------------------------
%% R01-1：晚到旧 created_at 仍可获取（11:51 < 游标 12:00）
%% ------------------------------------------------------------------
r01_1_late_old_created_at_reachable_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        MsgLate = <<"r01c2c_late">>,
        %% 服务端在游标之后新接受的 created_at=11:51（客户端时钟慢 9 分钟）
        insert_c2c(MsgLate, ?C2C_B, ?C2C_A, before_cursor_rfc(9), 1),

        %% 旧客户端（无 DID）保持时间游标语义：该消息按 created_at 过滤不取回
        PayloadOld = messaging_logic:offline(?C2C_A, 50, ?CURSOR_1200_MS, 0, 0, <<>>, undefined),
        ?assertEqual(
            [],
            maps:get(<<"list">>, maps:get(<<"c2c">>, PayloadOld))
        ),

        %% 新语义（带 DID，按设备未 ACK 集合）：晚到旧时间消息不漏
        ?assertEqual([MsgLate], c2c_offline_ids(?CURSOR_1200_MS))
    end).

%% ------------------------------------------------------------------
%% R01-2：时钟 ±10 分钟不遗漏；ACK 后集合收缩（有界）
%% ------------------------------------------------------------------
r01_2_clock_skew_no_miss_and_bounded_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        MsgA = <<"r01c2c_sk1">>,
        MsgB = <<"r01c2c_sk2">>,
        %% 服务端接受顺序 1、2，created_at 分别比游标早 10 分钟 / 8 分钟
        insert_c2c(MsgA, ?C2C_B, ?C2C_A, before_cursor_rfc(10), 1),
        insert_c2c(MsgB, ?C2C_B, ?C2C_A, before_cursor_rfc(8), 2),

        ?assertEqual(
            lists:sort([MsgA, MsgB]), c2c_offline_ids(?CURSOR_1200_MS)
        ),

        %% ACK 后未确认集合收缩：重复拉取有界（不再重取）
        {ok, _} = msg_operation_ds:ack_c2c_batch([MsgA, MsgB], ?C2C_A, ?DID),
        ?assertEqual([], c2c_offline_ids(?CURSOR_1200_MS))
    end).

%% ------------------------------------------------------------------
%% R01-3：C2G 跨群 v2 cursor 推进，无丢失、无无限循环
%% ------------------------------------------------------------------
r01_3_cross_group_v2_cursor_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        ok = setup_group(?R1_GA),
        ok = setup_group(?R1_GB),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GA, <<"r01ga_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 2)
        ),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GB, <<"r01gb_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 2)
        ),

        Cursor0 = {marks, [{?R1_GA, 0}, {?R1_GB, 0}]},
        Payload1 = messaging_logic:offline(?R1_UID, 10, 0, 0, 0, <<>>, Cursor0),
        C2g1 = maps:get(<<"c2g">>, Payload1),
        Ids1 =
            lists:sort([maps:get(<<"msg_id">>, M) || M <- maps:get(<<"list">>, C2g1)]),
        ?assertEqual(4, length(Ids1)),

        %% next_cursor v2：marks 推进到各群最大 conv_seq（<= safe_head）
        {ok, {marks, Marks1}} =
            msg_offline_cursor:decode(maps:get(<<"next_cursor">>, C2g1)),
        ?assertMatch([{?R1_GA, 2}, {?R1_GB, 2}], lists:sort(Marks1)),

        %% 用新 cursor 再拉：0 条（无重复、无无限循环）
        Payload2 = messaging_logic:offline(?R1_UID, 10, 0, 0, 0, <<>>, {marks, Marks1}),
        C2g2 = maps:get(<<"c2g">>, Payload2),
        ?assertEqual([], maps:get(<<"list">>, C2g2)),
        ?assertEqual(0, maps:get(<<"total">>, C2g2))
    end).

%% ------------------------------------------------------------------
%% R01-5：补扫/推进恢复位置可断言 + B 边界钳制
%% ------------------------------------------------------------------
r01_5_seq_batch_recovery_and_safe_head_clamp_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        ok = setup_group(?R1_GA),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GA, <<"r01rc_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 3)
        ),
        %% 故障注入：一条 c2g staging 非终态行 seq=4（暂未归档，可重试）
        {ok, _} =
            elib_pg:execute(
                <<
                    "INSERT INTO msg_store_staging (id, type, msg_id, payload, from_id, to_id, "
                    "to_id_list, created_at, server_ts, conv_seq) ",
                    "VALUES (99799001, 'c2g', 'r01rc_stuck', '{}', $1, $2, '{3}'::bigint[], NOW(), NOW(), 4)"
                >>,
                [?R1_SENDER, ?R1_GA]
            ),

        %% 安全推进边界：正式 max=3，staging 非终态 min=4 → B=3
        {ok, B} = msg_archive_repo:safe_head(<<"c2g:997001">>, <<"c2g">>, ?R1_GA, 0),
        ?assertEqual(3, B),

        %% 批次 limit=2：返回 2 条，marks 恢复位置=2
        Cursor0 = {marks, [{?R1_GA, 0}]},
        P1 = messaging_logic:offline(?R1_UID, 2, 0, 0, 0, <<>>, Cursor0),
        C2g1 = maps:get(<<"c2g">>, P1),
        ?assertEqual(2, length(maps:get(<<"list">>, C2g1))),
        {ok, {marks, Marks1}} =
            msg_offline_cursor:decode(maps:get(<<"next_cursor">>, C2g1)),
        ?assertEqual([{?R1_GA, 2}], Marks1),

        %% 续扫批次：拿到第 3 条，marks=3（不超过 B）
        P2 = messaging_logic:offline(?R1_UID, 2, 0, 0, 0, <<>>, {marks, Marks1}),
        C2g2 = maps:get(<<"c2g">>, P2),
        ?assertEqual(1, length(maps:get(<<"list">>, C2g2))),
        {ok, {marks, Marks2}} =
            msg_offline_cursor:decode(maps:get(<<"next_cursor">>, C2g2)),
        ?assertEqual([{?R1_GA, 3}], Marks2)
    end).

%% ------------------------------------------------------------------
%% R08-P2：批量 safe_heads 与逐群 safe_head 一致（多群混合语义）
%% ------------------------------------------------------------------

%% staging 行 fixture：non_terminal=可重试（钳 B），terminal=终态失败（空洞不阻塞）
insert_staging_row(Id, Gid, Seq, non_terminal) ->
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO msg_store_staging (id, type, msg_id, payload, from_id, to_id, "
                "to_id_list, created_at, server_ts, conv_seq) ",
                "VALUES ($1, 'c2g', $2, '{}', $3, $4, '{}'::bigint[], NOW(), NOW(), $5)"
            >>,
            [Id, <<"r01stg_", (integer_to_binary(Id))/binary>>, ?R1_SENDER, Gid, Seq]
        ),
    ok;
insert_staging_row(Id, Gid, Seq, terminal) ->
    {ok, _} =
        elib_pg:execute(
            <<
                "INSERT INTO msg_store_staging (id, type, msg_id, payload, from_id, to_id, "
                "to_id_list, created_at, server_ts, conv_seq, processed_at) ",
                "VALUES ($1, 'c2g', $2, '{}', $3, $4, '{}'::bigint[], NOW(), NOW(), $5, NOW())"
            >>,
            [Id, <<"r01stg_", (integer_to_binary(Id))/binary>>, ?R1_SENDER, Gid, Seq]
        ),
    ok.

%% @doc R08-P2a：三群混合（GA 正常 / GC 终态空洞 / GD staging 钳制），
%% safe_heads 批量结果与逐群 safe_head 一一对应，且语义逐群可推导：
%%   GA formal_max=2、无非终态 → B=2
%%   GC formal_max=1、终态行 seq=2 不入阻塞集 → B=1
%%   GD formal_max=5、非终态 staging min=3 → B=min(5, 3-1)=2
r08_p2a_safe_heads_batch_matches_per_group_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        ok = setup_group(?R1_GA),
        ok = setup_group(?R1_GC),
        ok = setup_group(?R1_GD),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GA, <<"r01ga_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 2)
        ),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GC, <<"r01gc_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 1)
        ),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GD, <<"r01gd_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 5)
        ),
        ok = insert_staging_row(99799101, ?R1_GC, 2, terminal),
        ok = insert_staging_row(99799102, ?R1_GD, 3, non_terminal),

        Items = [
            {<<"c2g:997001">>, ?R1_GA, 0},
            {<<"c2g:997003">>, ?R1_GC, 0},
            {<<"c2g:997004">>, ?R1_GD, 0}
        ],
        {ok, Heads} = msg_archive_repo:safe_heads(<<"c2g">>, Items),

        %% 批量与逐群一一对应（复用 safe_head_tx 同一窗口判定语义）
        PerGroup = [
            begin
                {ok, B} = msg_archive_repo:safe_head(K, <<"c2g">>, A, B0),
                {K, B}
            end
         || {K, A, B0} <- Items
        ],
        ?assertEqual(lists:sort(PerGroup), lists:sort(maps:to_list(Heads))),

        %% 语义逐群可推导（终态空洞不阻塞、非终态 staging 钳制）
        ?assertEqual(2, maps:get(<<"c2g:997001">>, Heads)),
        ?assertEqual(1, maps:get(<<"c2g:997003">>, Heads)),
        ?assertEqual(2, maps:get(<<"c2g:997004">>, Heads))
    end).

%% ------------------------------------------------------------------
%% R08-P2b：offline v2 cursor 推进走批量取 B——三群仅 1 次 with_tx
%% ------------------------------------------------------------------

%% @doc R08-P2b：marks 三群均有新行时，next_cursor 推进的 B 边界批量取
%% 收敛为单事务（原逐群 safe_head 为 N 次 with_tx）；推进值仍被各群 B 钳制。
r08_p2b_offline_single_tx_for_heads_test_() ->
    ?TEST_WITH_DB(fun() ->
        cleanup(),
        ok = setup_group(?R1_GA),
        ok = setup_group(?R1_GB),
        ok = setup_group(?R1_GD),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GA, <<"r01ga_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 2)
        ),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GB, <<"r01gb_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 2)
        ),
        lists:foreach(
            fun(N) -> insert_c2g(?R1_GD, <<"r01gd_", (integer_to_binary(N))/binary>>, N) end,
            lists:seq(1, 5)
        ),
        ok = insert_staging_row(99799102, ?R1_GD, 3, non_terminal),

        Cursor0 = {marks, [{?R1_GA, 0}, {?R1_GB, 0}, {?R1_GD, 0}]},
        meck:new(elib_pg, [passthrough, no_link, non_strict]),
        meck:expect(elib_pg, with_tx, fun(F) -> meck:passthrough([F]) end),
        try
            Payload = messaging_logic:offline(?R1_UID, 50, 0, 0, 0, <<>>, Cursor0),
            C2g = maps:get(<<"c2g">>, Payload),
            {ok, {marks, Marks}} =
                msg_offline_cursor:decode(maps:get(<<"next_cursor">>, C2g)),
            %% 各群推进到自身返回最大 conv_seq 且被 B 钳制（GD 钳到 2）
            ?assertEqual(
                [{?R1_GA, 2}, {?R1_GB, 2}, {?R1_GD, 2}], lists:sort(Marks)
            ),
            %% 批量路径：三群 B 边界单事务（修复前为 3 次独立 with_tx）
            ?assertEqual(1, meck:num_calls(elib_pg, with_tx, 1))
        after
            catch meck:unload(elib_pg)
        end
    end).

%% ------------------------------------------------------------------
%% R01-4：cursor 版本化兼容（旧 token 可解码、v2 roundtrip、坏 token 拒绝）
%% ------------------------------------------------------------------
r01_4_cursor_version_compat_test_() ->
    {"R01-4 cursor 兼容", [
        ?_assertEqual(
            {ok, {<<"2026-10-07T02:00:00Z">>, <<"m1">>}},
            msg_offline_cursor:decode(
                base64:encode(
                    <<"{\"v\":1,\"at\":\"2026-10-07T02:00:00Z\",\"id\":\"m1\"}">>
                )
            )
        ),
        ?_assertEqual(
            {ok, {marks, [{997001, 3}, {997002, 7}]}},
            msg_offline_cursor:decode(
                msg_offline_cursor:encode({marks, [{997001, 3}, {997002, 7}]})
            )
        ),
        ?_assertEqual(
            <<>>,
            msg_offline_cursor:encode(undefined)
        ),
        ?_assertMatch(
            {error, invalid_offline_cursor},
            msg_offline_cursor:decode(<<"not-a-cursor">>)
        ),
        %% v2 缺 marks / 空 marks / 非法成员一律拒绝（fail-closed）
        ?_assertMatch(
            {error, invalid_offline_cursor},
            msg_offline_cursor:decode(base64:encode(<<"{\"v\":2,\"marks\":[]}">>))
        ),
        ?_assertMatch(
            {error, invalid_offline_cursor},
            msg_offline_cursor:decode(base64:encode(<<"{\"v\":2}">>))
        ),
        %% v1 时间非法值仍按旧逻辑 fail-closed（rfc3339 校验）
        ?_assertMatch(
            {error, invalid_offline_cursor},
            msg_offline_cursor:decode(
                base64:encode(<<"{\"v\":1,\"at\":\"nope\",\"id\":\"m\"}">>)
            )
        )
    ]}.
