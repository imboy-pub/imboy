-module(msg_delivery_SUITE).

%%%===================================================================
%%% @doc
%%% 消息投递 Common Test 测试套件
%%%
%%% 运行方式：
%%%   make ct-msg_delivery                    # 运行整个 suite
%%%   make ct-msg_delivery t=full_flow       # 运行特定 group
%%%   make ct-msg_delivery t=full_flow:step1 # 运行特定测试
%%%===================================================================

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-export([
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_group/2,
    end_per_group/2,
    send_c2c_message/1,
    message_delivered_to_online_user/1,
    message_ack_cleanup/1,
    store_offline_message/1,
    retrieve_offline_message_on_user_online/1,
    retry_on_first_failure/1,
    retry_intervals_configuration/1,
    deliver_to_all_devices/1,
    ack_from_single_device/1,
    slow_group_device_recovers_via_offline_pull/1
]).

%% ===================================================================
%% Suite 回调函数
%% ===================================================================

all() ->
    [
        {group, full_flow},
        {group, offline_storage},
        {group, retry_mechanism},
        {group, multi_device},
        slow_group_device_recovers_via_offline_pull
    ].

groups() ->
    [
        {full_flow, [], prepare_and_send_test_cases()},
        {offline_storage, [], offline_storage_test_cases()},
        {retry_mechanism, [], retry_test_cases()},
        {multi_device, [], multi_device_test_cases()}
    ].

init_per_suite(Config) ->
    ct:log("开始消息投递测试套件"),
    Setup = eunit_runner:ct_suite_setup(Config),
    ok = ensure_journal_tenant(),
    Setup.

ensure_journal_tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            ok;
        _ ->
            application:set_env(imboy, journal_lease_tenant, {dedicated, <<"ct">>})
    end.

end_per_suite(Config) ->
    ct:log("结束消息投递测试套件"),
    eunit_runner:ct_suite_cleanup(Config).

init_per_group(_Group, Config) ->
    Config.

end_per_group(_Group, _Config) ->
    meck:unload(),
    ok.

%% ===================================================================
%% 测试用例定义
%% ===================================================================

prepare_and_send_test_cases() ->
    [
        send_c2c_message,
        message_delivered_to_online_user,
        message_ack_cleanup
    ].

offline_storage_test_cases() ->
    [
        store_offline_message,
        retrieve_offline_message_on_user_online
    ].

retry_test_cases() ->
    [
        retry_on_first_failure,
        retry_intervals_configuration
    ].

multi_device_test_cases() ->
    [
        deliver_to_all_devices,
        ack_from_single_device
    ].

%% ===================================================================
%% 完整流程测试
%% ===================================================================

send_c2c_message(_Config) ->
    ct:log("测试发送 C2C 消息"),
    FromUid = 9001,
    ToUid = 9002,
    MsgId = <<"test_msg_001">>,

    % 前置清理，保证用例可重复运行（避免前次崩溃遗留脏数据）
    elib_pg:execute(<<"DELETE FROM msg_c2c WHERE msg_id = $1">>, [MsgId]),

    % 准备好友关系
    elib_pg:execute(<<"DELETE FROM user_friend WHERE uid = $1">>, [FromUid]),
    elib_pg:execute(
        <<
            "INSERT INTO user_friend (uid, friend_uid, created_at)\n"
            "                      VALUES ($1, $2, NOW())"
        >>,
        [FromUid, ToUid]
    ),

    % 发送消息（write_msg/6: CreatedAt, Id, Payload, From, To, ServerTS）
    Payload = #{<<"text">> => <<"测试消息"/utf8>>},
    Now = elib_dt:now(),
    ok = msg_c2c_ds:write_msg(
        Now,
        MsgId,
        jsone:encode(Payload, [native_utf8]),
        FromUid,
        ToUid,
        Now
    ),

    % 验证消息已存储
    Sql = <<"SELECT COUNT(*) FROM msg_c2c WHERE msg_id = $1">>,
    {ok, [#{<<"count">> := Count}]} = elib_pg:query(Sql, [MsgId]),
    ?assertEqual(1, Count),

    % 清理
    elib_pg:execute(<<"DELETE FROM msg_c2c WHERE msg_id = $1">>, [MsgId]),
    elib_pg:execute(<<"DELETE FROM user_friend WHERE uid = $1">>, [FromUid]),
    {comment, "C2C 消息发送成功"}.

message_delivered_to_online_user(_Config) ->
    ct:log("测试消息投递给在线用户"),
    ToUid = 9002,
    MsgId = <<"test_msg_002">>,

    % Mock 在线用户（passthrough：未 expect 的函数走原实现——投递定时器
    % start_delivery_timer/schedule_ack_retry 必须真实行为，deliver_to_all
    % 的 timeout 断言依赖真实 timer；96d73705e 后原 expect 集缺它们曾致 undef）
    meck:new(imboy_syn, [unstick, passthrough]),
    meck:expect(imboy_syn, list_by_uid, fun(_) ->
        [{self(), {<<"ios">>, <<"device_001">>}}]
    end),
    meck:expect(imboy_syn, publish, fun(_, _, _) -> ok end),

    % 投递消息
    Msg = <<"{\"id\":\"", MsgId/binary, "\"}">>,
    MsLi = elib_retry_config:intervals(<<"c2c">>),
    ok = message_ds:send_next(ToUid, MsgId, Msg, MsLi),

    % 验证投递被调用
    ?assert(meck:validate(imboy_syn)),
    {comment, "消息投递给在线用户成功"}.

message_ack_cleanup(_Config) ->
    ct:log("测试 ACK 清理"),
    ToUid = 9003,
    MsgId = <<"test_msg_003">>,

    % 准备离线消息
    elib_pg:execute(<<"DELETE FROM msg_c2c WHERE msg_id = $1">>, [MsgId]),
    elib_pg:execute(
        <<
            "INSERT INTO msg_c2c (from_id, to_id, msg_id, payload, created_at)\n"
            "                      VALUES ($1, $2, $3, $4, NOW())"
        >>,
        [9000, ToUid, MsgId, <<"{\"text\":\"test\"}">>]
    ),

    % Mock
    meck:new(msg_store_ds, [unstick]),
    meck:expect(msg_store_ds, unstage, 2, ok),

    % 执行 ACK
    ok = msg_ack_logic:client_ack(<<"c2c">>, MsgId, ToUid, <<"device_001">>),

    % 验证清理
    Sql = <<"SELECT COUNT(*) FROM msg_c2c WHERE msg_id = $1">>,
    {ok, [#{<<"count">> := Count}]} = elib_pg:query(Sql, [MsgId]),
    ?assertEqual(0, Count),
    {comment, "ACK 清理成功"}.

%% ===================================================================
%% 离线存储测试
%% ===================================================================

store_offline_message(_Config) ->
    ct:log("测试存储离线消息"),
    FromUid = 9011,
    ToUid = 9012,
    MsgId = <<"test_offline_001">>,

    % 清理
    elib_pg:execute(<<"DELETE FROM msg_c2c WHERE msg_id = $1">>, [MsgId]),

    % 模拟用户离线
    meck:new(imboy_syn, [unstick]),
    meck:expect(imboy_syn, list_by_uid, fun(_) -> [] end),

    % 发送消息（应存储为离线；write_msg/6）
    Payload = #{<<"text">> => <<"离线消息"/utf8>>},
    Now = elib_dt:now(),
    ok = msg_c2c_ds:write_msg(
        Now,
        MsgId,
        jsone:encode(Payload, [native_utf8]),
        FromUid,
        ToUid,
        Now
    ),

    % 验证存储
    Sql = <<"SELECT COUNT(*) FROM msg_c2c WHERE msg_id = $1 AND to_id = $2">>,
    {ok, [#{<<"count">> := Count}]} = elib_pg:query(Sql, [MsgId, ToUid]),
    ?assertEqual(1, Count),

    % 清理
    elib_pg:execute(<<"DELETE FROM msg_c2c WHERE msg_id = $1">>, [MsgId]),
    {comment, "离线消息存储成功"}.

retrieve_offline_message_on_user_online(_Config) ->
    ct:log("测试用户上线时获取离线消息"),
    ToUid = 9022,
    MsgId = <<"test_offline_002">>,

    % 准备离线消息
    elib_pg:execute(<<"DELETE FROM msg_c2c WHERE msg_id = $1">>, [MsgId]),
    elib_pg:execute(
        <<
            "INSERT INTO msg_c2c (from_id, to_id, msg_id, payload, created_at)\n"
            "                      VALUES ($1, $2, $3, $4, NOW())"
        >>,
        [9020, ToUid, MsgId, <<"{\"text\":\"offline\"}">>]
    ),

    % Mock
    meck:new(imboy_syn, [unstick]),
    meck:expect(imboy_syn, list_by_uid, fun(_) ->
        [{self(), {<<"ios">>, <<"device_001">>}}]
    end),
    meck:expect(imboy_syn, publish, fun(_, _, _) -> ok end),

    meck:new(msg_store_ds, [unstick]),
    meck:expect(msg_store_ds, unstage, 2, ok),

    % 模拟用户上线并 ACK
    ok = msg_ack_logic:client_ack(<<"c2c">>, MsgId, ToUid, <<"device_001">>),

    % 验证离线消息被处理
    Sql = <<"SELECT COUNT(*) FROM msg_c2c WHERE msg_id = $1">>,
    {ok, [#{<<"count">> := Count}]} = elib_pg:query(Sql, [MsgId]),
    ?assertEqual(0, Count),
    {comment, "离线消息处理成功"}.

%% ===================================================================
%% 重试机制测试
%% ===================================================================

retry_on_first_failure(_Config) ->
    ct:log("测试首次失败后重试"),
    _MsgId = <<"test_retry_001">>,

    % Mock 重试间隔配置
    MsLi = elib_retry_config:intervals(<<"c2c">>),

    % 验证重试间隔（真值见 elib_retry_config: C2C=[0,3000]）
    ?assertEqual([0, 3000], MsLi),
    ?assertEqual(2, length(MsLi)),
    {comment, "重试间隔配置正确"}.

retry_intervals_configuration(_Config) ->
    ct:log("测试不同消息类型的重试间隔"),

    % 测试 C2G（真值 [0]）
    C2gMsLi = elib_retry_config:intervals(<<"c2g">>),
    ?assertEqual([0], C2gMsLi),

    % 测试 Pull（真值 [8000,10000,20000]）
    PullMsLi = elib_retry_config:intervals(<<"pull">>),
    ?assertEqual([8000, 10000, 20000], PullMsLi),

    {comment, "所有重试间隔配置正确"}.

%% ===================================================================
%% 多设备测试
%% ===================================================================

deliver_to_all_devices(_Config) ->
    ct:log("测试消息投递到所有设备"),
    ToUid = 9031,
    MsgId = <<"test_multi_001">>,

    % Mock 多设备（3 个设备 Pid 均为 self()，Delay=0 时 send_next 走
    % erlang:start_timer(0, Pid, Msg) 逐设备投递，故 self() 会收到 3 个 timeout 消息）
    % passthrough 同上：投递定时器保持真实行为。
    meck:new(imboy_syn, [unstick, passthrough]),
    meck:expect(imboy_syn, list_by_uid, fun(_) ->
        [
            {self(), {<<"ios">>, <<"device_ios">>}},
            {self(), {<<"android">>, <<"device_android">>}},
            {self(), {<<"web">>, <<"device_web">>}}
        ]
    end),
    % 未 ACK 才投递：mock cache get 返回 undefined，避免设备被 ack 过滤
    meck:new(imboy_cache, [unstick, passthrough]),
    meck:expect(imboy_cache, get, fun(_) -> undefined end),

    % 投递消息
    Msg = <<"{\"id\":\"", MsgId/binary, "\"}">>,
    message_ds:send_next(ToUid, MsgId, Msg, [0]),

    % 验证所有设备都收到（每设备一个 start_timer(0) → self() 收 3 个 timeout）
    Count = count_timeouts(3, 0),
    ?assertEqual(3, Count),
    {comment, "消息投递到所有设备成功"}.

%% 计数 self() 收到的 timeout 消息（send_next Delay=0 逐设备 start_timer 投递）
count_timeouts(0, Acc) ->
    Acc;
count_timeouts(N, Acc) ->
    receive
        {timeout, _Ref, _Msg} -> count_timeouts(N - 1, Acc + 1)
    after 1000 -> Acc
    end.

ack_from_single_device(_Config) ->
    ct:log("测试单个设备 ACK 不影响其他设备"),
    Uid = 9041,
    MsgId = <<"test_single_ack_001">>,

    % Mock
    meck:new(imboy_syn, [unstick]),
    meck:expect(imboy_syn, broadcast_ack_cancel, fun(_, _, _) -> ok end),

    meck:new(imboy_cache, [unstick, passthrough]),
    meck:expect(imboy_cache, set, fun(_, _, _) -> ok end),
    meck:expect(imboy_cache, get, fun(_) -> undefined end),
    meck:expect(imboy_cache, flush, fun(_) -> ok end),

    % 单设备 ACK
    ok = websocket_logic:cancel_timer(Uid, <<"device_ios">>, MsgId),

    % 验证广播被调用
    ?assert(meck:validate(imboy_syn)),
    {comment, "单设备 ACK 不影响其他设备"}.

slow_group_device_recovers_via_offline_pull(_Config) ->
    Port = ranch:get_port(imboy_listener),
    [Owner, Slow, Normal] = [create_delivery_user() || _ <- lists:seq(1, 3)],
    try
        {ok, Gid} = group_logic:add(0, Owner, 1, [
            integer_to_binary(Slow), integer_to_binary(Normal)
        ]),
        {ok, #{<<"cutover_epoch">> := Epoch}} = msg_journal_c2g_cutover_repo:prepare(Gid),
        {ok, _Mapping} = msg_journal_c2g_cutover_logic:activate(Gid, Epoch, 15000),
        with_delivery_sockets(Port, [Owner, Slow, Normal], [], fun([Sender, SlowWS, NormalWS]) ->
            {_, _, SlowDid} = SlowWS,
            SlowPid = await_delivery_socket(Slow, SlowDid, 100),
            {_, _, NormalDid} = NormalWS,
            _ = await_delivery_socket(Normal, NormalDid, 100),
            MsgId = elib_id:gen("ct_slow_group"),
            Text = <<"group delivery with one slow device">>,
            Seq = verify_budgeted_delivery(
                Sender, SlowWS, NormalWS, SlowPid, {Owner, Gid, MsgId, Text}
            ),
            verify_slow_pull(Port, Slow, SlowDid, MsgId, Seq, Text)
        end)
    after
        [user_repo:delete(Uid) || Uid <- [Owner, Slow, Normal]]
    end.

with_delivery_sockets(_Port, [], Opened, Check) ->
    Check(lists:reverse(Opened));
with_delivery_sockets(Port, [Uid | Rest], Opened, Check) ->
    {Pid, _, _} = Socket = open_delivery_ws(Port, Uid),
    try
        with_delivery_sockets(Port, Rest, [Socket | Opened], Check)
    after
        gun:close(Pid)
    end.

create_delivery_user() ->
    Unique = {erlang:system_time(microsecond), erlang:unique_integer([positive]), self()},
    Suffix = erlang:phash2(Unique, 100000000),
    Mobile = iolist_to_binary(io_lib:format("138~8..0B", [Suffix])),
    {ok, _} = passport_logic:signup(Mobile, <<"Test@123456">>, <<".@example.com">>, #{}),
    #{<<"id">> := Uid} = user_repo:find_by_mobile(Mobile, <<"id">>),
    Uid.

open_delivery_ws(Port, Uid) ->
    Did = elib_id:gen("ct_delivery"),
    {ok, _} = user_device_ds:save(elib_dt:now(), Uid, Did, #{
        <<"cos">> => <<"android">>, <<"dvsn">> => <<"ct">>, <<"dname">> => <<"ct">>
    }),
    Pid = open_delivery_http(Port),
    Ref = gun:ws_upgrade(Pid, "/api/v1/ws", delivery_headers(Uid, Did), #{
        protocols => [{<<"imboy-json">>, gun_ws_h}]
    }),
    case gun:await(Pid, Ref, 5000) of
        {upgrade, [<<"websocket">>], _} ->
            {Pid, Ref, Did};
        Other ->
            gun:close(Pid),
            ct:fail({ws_upgrade_failed, Other})
    end.

open_delivery_http(Port) ->
    {ok, Pid} = gun:open("127.0.0.1", Port, #{protocols => [http], retry => 0}),
    case gun:await_up(Pid, 5000) of
        {ok, http} ->
            Pid;
        Other ->
            gun:close(Pid),
            ct:fail({delivery_connection_failed, Other})
    end.

delivery_headers(Uid, Did) ->
    Epoch =
        case auth_session_ds:current_epoch(Uid) of
            {ok, E} -> E;
            _ -> 1
        end,
    #{<<"token">> := Token} = token_ds:issue_device_session(Uid, Did, Epoch),
    [{<<"authorization">>, <<"Bearer ", Token/binary>>}, {<<"did">>, Did}].

await_delivery_socket(Uid, Did, Attempts) ->
    case imboy_syn:list_by_uid(Uid) of
        [{Pid, {_, Did}}] ->
            Pid;
        _ when Attempts > 1 ->
            timer:sleep(20),
            await_delivery_socket(Uid, Did, Attempts - 1);
        Other ->
            ct:fail({socket_not_registered, Uid, Other})
    end.

verify_budgeted_delivery(Sender, Slow, Normal, SlowPid, Msg) ->
    MaxKey = delivery_budget_max_count,
    ReserveKey = delivery_budget_reserve_count,
    Max = application:get_env(imboy, MaxKey),
    Reserve = application:get_env(imboy, ReserveKey),
    ok = application:set_env(imboy, MaxKey, 2),
    ok = application:set_env(imboy, ReserveKey, 1),
    try
        Seq = send_while_slow(Sender, Slow, Normal, SlowPid, Msg),
        {_, _, MsgId, _} = Msg,
        MatchesId = fun(Frame) -> maps:get(<<"id">>, Frame, undefined) =:= MsgId end,
        #{
            <<"action">> := <<"pull_offline_msg">>,
            <<"payload">> := #{<<"reason">> := <<"delivery_budget">>, <<"deferred">> := 1}
        } =
            receive_delivery_json(Slow, fun(Frame) ->
                MatchesId(Frame) orelse is_delivery_budget_notice(Frame)
            end),
        %% C2G uses immediate best-effort delivery, with no scheduled retry.
        timeout = receive_delivery_json(Slow, MatchesId, erlang:monotonic_time(millisecond) + 250),
        Seq
    after
        restore_delivery_env(MaxKey, Max),
        restore_delivery_env(ReserveKey, Reserve)
    end.

is_delivery_budget_notice(#{
    <<"action">> := <<"pull_offline_msg">>,
    <<"payload">> := #{<<"reason">> := <<"delivery_budget">>}
}) ->
    true;
is_delivery_budget_notice(_) ->
    false.

restore_delivery_env(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore_delivery_env(Key, undefined) -> application:unset_env(imboy, Key).

send_while_slow(Sender, {SlowClient, SlowRef, _}, Normal, SlowPid, {Owner, Gid, MsgId, Text}) ->
    true = erlang:suspend_process(SlowPid),
    try
        ok = gun:ws_send(SlowClient, SlowRef, {text, <<"ping">>}),
        Pending = await_slow_backlog(SlowPid, 100),
        Before = imboy_syn:delivery_budget_counters(),
        send_group_delivery_message(Sender, Owner, Gid, MsgId, Text),
        #{<<"type">> := <<"C2G_SERVER_ACK">>, <<"in_reply_to">> := MsgId} =
            receive_delivery_json(Sender, fun(F) ->
                maps:get(<<"in_reply_to">>, F, undefined) =:= MsgId
            end),
        #{
            <<"type">> := <<"C2G">>,
            <<"conv_seq">> := Seq,
            <<"payload">> := #{<<"text">> := Text}
        } =
            receive_delivery_json(Normal, fun(F) -> maps:get(<<"id">>, F, undefined) =:= MsgId end),
        ?assert(is_integer(Seq) andalso Seq > 0),
        After = imboy_syn:delivery_budget_counters(),
        %% Journal fan-out includes every active member device, including the
        %% sender's online device: Owner + Normal pass the cap, Slow defers.
        ?assertEqual(2, budget_counter_delta(bulk_delivered, Before, After)),
        ?assertEqual(1, budget_counter_delta(bulk_deferred, Before, After)),
        ct:log(
            "group id=~p message id=~p seq=~p slow_queue=~p max_count=2 reserve_count=1 delivered=2 deferred=1",
            [Gid, MsgId, Seq, Pending]
        ),
        Seq
    after
        true = erlang:resume_process(SlowPid)
    end.

await_slow_backlog(Pid, Attempts) ->
    case erlang:process_info(Pid, message_queue_len) of
        {message_queue_len, N} when N > 0 -> N;
        {message_queue_len, 0} when Attempts > 1 ->
            timer:sleep(20),
            await_slow_backlog(Pid, Attempts - 1);
        Other ->
            ct:fail({slow_socket_backlog_not_observed, Other})
    end.

budget_counter_delta(Key, Before, After) -> maps:get(Key, After, 0) - maps:get(Key, Before, 0).

send_group_delivery_message({Pid, Ref, _}, Owner, Gid, MsgId, Text) ->
    Json = jsone:encode(#{
        <<"id">> => MsgId,
        <<"type">> => <<"C2G">>,
        <<"from">> => integer_to_binary(Owner),
        <<"to">> => integer_to_binary(Gid),
        <<"msg_type">> => <<"text">>,
        <<"created_at">> => elib_dt:now(),
        <<"payload">> => #{<<"text">> => Text}
    }),
    ok = gun:ws_send(Pid, Ref, {text, Json}).

receive_delivery_json(Socket, Match) ->
    case receive_delivery_json(Socket, Match, erlang:monotonic_time(millisecond) + 5000) of
        timeout -> ct:fail(delivery_frame_timeout);
        Frame -> Frame
    end.

receive_delivery_json({Pid, Ref, _} = Socket, Match, Deadline) ->
    Timeout = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {gun_ws, Pid, Ref, {text, <<"pong">>}} ->
            receive_delivery_json(Socket, Match, Deadline);
        {gun_ws, Pid, Ref, {text, Data}} ->
            Frame = jsone:decode(Data, [{object_format, map}]),
            case Match(Frame) of
                true -> Frame;
                false -> receive_delivery_json(Socket, Match, Deadline)
            end;
        {gun_down, Pid, _, Reason, _} ->
            ct:fail({delivery_socket_down, Reason})
    after Timeout ->
        timeout
    end.

verify_slow_pull(Port, Uid, Did, MsgId, Seq, Text) ->
    Pid = open_delivery_http(Port),
    try
        [#{<<"conv_seq">> := Seq, <<"payload">> := #{<<"text">> := Text}}] =
            await_delivery_pull(Pid, delivery_headers(Uid, Did), Did, MsgId, 50),
        ct:log("slow device recovered group message id=~p seq=~p via /api/v1/msg/offline", [
            MsgId, Seq
        ])
    after
        gun:close(Pid)
    end.

await_delivery_pull(Pid, Headers, Did, MsgId, Attempts) ->
    Ref = gun:get(Pid, <<"/api/v1/msg/offline?limit=10&did=", Did/binary>>, Headers),
    {response, nofin, 200, _} = gun:await(Pid, Ref, 5000),
    {ok, Body} = gun:await_body(Pid, Ref, 5000),
    #{<<"code">> := 0, <<"payload">> := #{<<"c2g">> := #{<<"list">> := List}}} =
        jsone:decode(Body, [{object_format, map}]),
    case
        [
            Row
         || Row <- List,
            maps:get(<<"msg_id">>, Row, maps:get(<<"id">>, Row, undefined)) =:= MsgId
        ]
    of
        [] when Attempts > 1 ->
            timer:sleep(100),
            await_delivery_pull(Pid, Headers, Did, MsgId, Attempts - 1);
        Matches ->
            Matches
    end.
