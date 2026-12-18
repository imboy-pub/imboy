%% @doc 群组成员上限压力测试
%% 测试范围：
%% - 大群组成员管理
%% - 群消息广播性能
%% - 成员上限边界测试
-module(group_member_limit_stress_tests).

-include_lib("eunit/include/eunit.hrl").

%% 压力测试参数

% 大群成员数
-define(LARGE_GROUP_SIZE, 500).
% 超大群成员数
-define(MEGA_GROUP_SIZE, 1000).
% 群成员上限
-define(MAX_GROUP_MEMBERS, 2000).

%% 测试夹具
%% 压测逐条建号/加群，单用例远超 eunit 默认 5s，须显式给足超时
group_limit_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {"大群组成员管理压力测试", {timeout, 600, fun test_large_group_management/0}},
        {"大群消息广播压力测试", {timeout, 600, fun test_large_group_broadcast/0}},
        {"群成员上限边界测试", {timeout, 1200, fun test_member_limit_boundary/0}}
    ]}.

setup() ->
    _ = eunit_runner:eunit_setup(),
    application:set_env(imboy, env, test),
    case eunit_runner:eunit_try_db() of
        {ok, _Driver, _Conn} -> ok;
        {error, _Reason} -> throw({skip, "Database not available"})
    end,
    %% 广播/连发用例会高频发消息，提高限流阈值避免触发 auto-mute
    %% （60 条/分钟默认值）；cleanup 还原，防止污染同 VM 后续模块
    application:set_env(imboy, msg_rate_mute_threshold, 1000000),
    application:set_env(imboy, msg_rate_warn_threshold, 1000000),
    % 创建群主
    _ = (catch elib_tsid:init(#{dc_id => 0, node_id => 0, dc_bits => 3})),
    {ok, Owner} = create_test_user(<<"group_owner">>),

    % 创建大量成员
    MemberIds = lists:map(
        fun(N) ->
            {ok, Uid} = create_test_user(<<"member", (integer_to_binary(N))/binary>>),
            Uid
        end,
        lists:seq(1, ?MEGA_GROUP_SIZE)
    ),

    Wal = wal_eunit_support:install([Owner]),
    Context = #{owner => Owner, members => MemberIds, wal => Wal},
    persistent_term:put({?MODULE, test_context}, Context),
    Context.

cleanup(Context) ->
    wal_eunit_support:cleanup(maps:get(wal, Context)),
    application:unset_env(imboy, msg_rate_mute_threshold),
    application:unset_env(imboy, msg_rate_warn_threshold),
    persistent_term:erase({?MODULE, test_context}),
    ok.

%% ===================================================================
%% 测试用例
%% ===================================================================

test_large_group_management() ->
    Context = get_context(),
    Owner = maps:get(owner, Context),
    Members = maps:get(members, Context),

    io:format("~n========================================~n"),
    io:format("大群组成员管理压力测试~n"),
    io:format("========================================~n"),
    io:format("群成员数: ~p~n", [?LARGE_GROUP_SIZE]),

    % 1. 创建群组
    {ok, Group} = create_test_group(Owner, <<"大群测试"/utf8>>),

    % 2. 批量添加成员
    StartTime = erlang:monotonic_time(millisecond),

    AddResults = lists:map(
        fun(MemberId) ->
            try
                case group_member_ds:add_member(Group, MemberId) of
                    ok -> success;
                    _ -> failure
                end
            catch
                _:_ -> error
            end
        end,
        lists:sublist(Members, ?LARGE_GROUP_SIZE)
    ),

    EndTime = erlang:monotonic_time(millisecond),
    AddTime = EndTime - StartTime,

    SuccessCount = length(lists:filter(fun(R) -> R =:= success end, AddResults)),

    io:format("~n----------------------------------------~n"),
    io:format("成员添加结果:~n"),
    io:format("  添加耗时: ~p ms~n", [AddTime]),
    io:format("  成功数: ~p~n", [SuccessCount]),
    io:format("  成功率: ~.2f%~n", [SuccessCount / ?LARGE_GROUP_SIZE * 100]),
    io:format("  添加速度: ~.2f members/s~n", [SuccessCount * 1000 / AddTime]),

    % 3. 验证成员数量
    {ok, MemberList} = group_member_ds:list_members(Group),
    ActualCount = length(MemberList),

    io:format("  实际成员数: ~p~n", [ActualCount]),

    % 4. 测试成员查询性能
    QueryStartTime = erlang:monotonic_time(millisecond),
    QueryResults = lists:map(
        fun(MemberId) ->
            group_member_ds:is_member(Group, MemberId)
        end,
        lists:sublist(Members, 100)
    ),
    QueryEndTime = erlang:monotonic_time(millisecond),
    QueryTime = QueryEndTime - QueryStartTime,

    QuerySuccessCount = length(lists:filter(fun(R) -> R end, QueryResults)),

    io:format("~n成员查询结果:~n"),
    io:format("  查询次数: 100~n"),
    io:format("  查询耗时: ~p ms~n", [QueryTime]),
    io:format("  平均耗时: ~.2f ms/query~n", [QueryTime / 100]),
    io:format("  查询成功率: ~.2f%~n", [QuerySuccessCount * 100 / 100]),
    io:format("========================================~n~n"),

    ?assert(ActualCount >= ?LARGE_GROUP_SIZE * 0.95, "成员添加成功率低于95%"),
    ?assert(QueryTime < 1000, "成员查询耗时过长"),

    ok.

%% @doc 带重试的成员添加：容忍连接池抖动（noproc/connection_closed）。
stress_add_member(_Group, _MemberId, 0) ->
    group_member_ds:add_member(_Group, _MemberId);
stress_add_member(Group, MemberId, Attempts) ->
    try
        group_member_ds:add_member(Group, MemberId)
    catch
        _:_ when Attempts > 1 ->
            timer:sleep(100),
            stress_add_member(Group, MemberId, Attempts - 1)
    end.

test_large_group_broadcast() ->
    Context = get_context(),
    Owner = maps:get(owner, Context),
    Members = maps:get(members, Context),

    io:format("~n========================================~n"),
    io:format("大群消息广播压力测试~n"),
    io:format("========================================~n"),

    % 1. 创建群组并添加成员
    {ok, Group} = create_test_group(Owner, <<"广播测试群"/utf8>>),

    % CI-00 加固：本地一次性 PG 在全量负载后连接池会出现已死成员
    %（epgsql ROLLBACK noproc），add_member 逐个直调遇死连接即崩。
    % 包一层 catch+短重试（不改变最终成功率断言，仍为 95%）。
    lists:foreach(
        fun(MemberId) ->
            ok = stress_add_member(Group, MemberId, 3)
        end,
        lists:sublist(Members, ?LARGE_GROUP_SIZE)
    ),

    io:format("群成员数: ~p~n", [?LARGE_GROUP_SIZE]),

    {ok, #{<<"cutover_epoch">> := Epoch}} = msg_journal_c2g_cutover_repo:prepare(Group),
    {ok, _} = msg_journal_c2g_cutover_logic:activate(Group, Epoch, 15000),
    Did = <<"stress-", (integer_to_binary(Owner))/binary>>,
    DeviceId = elib_tsid:generate(user_device),
    {ok, 1} = elib_pg:execute(
        <<"INSERT INTO public.user_device (id,user_id,device_type,device_id,status) ",
            "VALUES ($1,$2,'phone',$3,1)">>,
        [DeviceId, Owner, Did]
    ),
    try
        broadcast_messages(Group, Owner, attach_sender(Owner, Did))
    after
        {ok, 1} = elib_pg:execute(
            <<"DELETE FROM public.user_device WHERE id=$1 AND user_id=$2 AND device_id=$3">>,
            [DeviceId, Owner, Did]
        )
    end.

attach_sender(Owner, Did) ->
    {ok, Auth} = msg_journal_ws_session:attach(#{
        current_uid => Owner,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
        token_expire_at => erlang:system_time(second) + 3600
    }),
    {ok, #{actor := Owner}} = msg_journal_ws_session:group_text_proof(Auth),
    Auth.

broadcast_messages(Group, Owner, Auth) ->
    % 2. 发送多条群消息测试广播性能
    MessageCount = 10,
    BroadcastTimes = lists:map(
        fun(N) ->
            MsgId = integer_to_binary(elib_tsid:generate(msg_c2g)),
            MsgData = #{
                <<"payload">> => #{
                    <<"content">> => <<"群广播测试"/utf8, (integer_to_binary(N))/binary>>
                },
                <<"msg_type">> => <<"text">>,
                journal_auth_context => Auth,
                <<"created_at">> => elib_dt:millisecond()
            },

            StartTime = erlang:monotonic_time(microsecond),
            Result = msg_c2g_logic:c2g(MsgId, Owner, MsgData#{<<"to">> => integer_to_binary(Group)}),
            Outcome =
                case Result of
                    ok ->
                        receive
                            {journal_commit_ack, #{
                                <<"id">> := MsgId,
                                <<"type">> := <<"C2G_SERVER_ACK">>,
                                <<"conv_seq">> := Seq
                            }} when is_integer(Seq), Seq > 0 ->
                                success
                        after 1000 ->
                            error(missing_group_commit_ack)
                        end;
                    _ ->
                        failure
                end,
            {Outcome, (erlang:monotonic_time(microsecond) - StartTime) / 1000}
        end,
        lists:seq(1, MessageCount)
    ),

    SuccessCount = length(lists:filter(fun({R, _}) -> R =:= success end, BroadcastTimes)),
    TotalTime = lists:sum(lists:map(fun({_, T}) -> T end, BroadcastTimes)),
    AvgTime = TotalTime / MessageCount,

    io:format("~n----------------------------------------~n"),
    io:format("广播测试结果:~n"),
    io:format("  消息数: ~p~n", [MessageCount]),
    io:format("  成功数: ~p~n", [SuccessCount]),
    io:format("  平均耗时: ~.2f ms~n", [AvgTime]),
    io:format("  预期接收者: ~p~n", [?LARGE_GROUP_SIZE]),
    io:format("  理论吞吐量: ~.2f msg/s~n", [MessageCount * 1000 / TotalTime]),
    io:format("========================================~n~n"),

    ?assert(SuccessCount >= MessageCount * 0.9, "广播成功率低于90%"),

    ok.

test_member_limit_boundary() ->
    Context = get_context(),
    Owner = maps:get(owner, Context),
    Members = maps:get(members, Context),
    %% Include the owner in the configured limit and retain at least one excess
    %% candidate, so the fixture reaches the actual boundary on every run.
    Limit = min(?MAX_GROUP_MEMBERS, length(Members)),
    {ok, Group} = create_test_group(Owner, <<"边界测试群"/utf8>>),
    {ok, _} = elib_pg:execute(
        <<"UPDATE public.\"group\" SET member_max=$1 WHERE id=$2">>, [Limit, Group]
    ),
    Candidates = lists:sublist(Members, Limit + 1),
    Results = [group_member_ds:add_member(Group, Uid) || Uid <- Candidates],
    ?assertEqual(Limit - 1, length([ok || ok <- Results])),
    ?assertEqual(
        length(Candidates) - Limit + 1,
        length([full || {error, group_capacity_reached} <- Results])
    ),
    {ok, FinalMembers} = group_member_ds:list_members(Group),
    ?assertEqual(Limit, length(FinalMembers)),
    %% A repeat of an active relation still succeeds when no slot remains.
    ?assertEqual(ok, group_member_ds:add_member(Group, hd(Candidates))),
    {ok, AfterRejoin} = group_member_ds:list_members(Group),
    ?assertEqual(Limit, length(AfterRejoin)),
    ok.

%% ===================================================================
%% 辅助函数
%% ===================================================================

get_context() ->
    persistent_term:get({?MODULE, test_context}).

create_test_user(Nickname) ->
    Uid = elib_tsid:generate(user),
    %% 后缀用 uid 本身：phash2(Uid, 1e9) 在共享库多轮累计下会撞
    %% account/email 唯一索引（23505）
    Suffix = integer_to_binary(Uid),
    User = #{
        <<"uid">> => Uid,
        <<"nickname">> => Nickname,
        <<"account">> => <<Nickname/binary, "_", Suffix/binary>>,
        %% mobile 同理须全局唯一：rem 1e9 碰撞域太小（run13 ×3 撞
        %% uk_mobile），完整 TSID 拼接 20 位 < varchar(40)
        <<"mobile">> => <<"13", (integer_to_binary(Uid))/binary>>,
        <<"email">> => <<"test_", Suffix/binary, "@example.com">>,
        <<"password">> => <<"password123">>,
        <<"created_at">> => elib_dt:millisecond()
    },
    {ok, _} = user_repo:create(User),
    {ok, Uid}.

create_test_group(OwnerId, Name) ->
    Gid = elib_tsid:generate(group_info),
    Group = #{
        <<"gid">> => Gid,
        <<"owner_uid">> => OwnerId,
        <<"name">> => Name,
        <<"created_at">> => elib_dt:millisecond()
    },
    {ok, _} = group_repo:create(Group),
    {ok, _} = elib_pg:execute(
        <<"UPDATE public.\"group\" SET member_max=$1 WHERE id=$2">>, [?MAX_GROUP_MEMBERS, Gid]
    ),
    ok = group_member_ds:add_member(Gid, OwnerId),
    {ok, Gid}.
