-module(be01_supervision_shutdown_tests).

%%%===================================================================
%%% @doc BE-01（PRD.md:255）监督/生命周期矩阵：shutdown timeout 与在途
%%% 工作、terminate/清理与资源释放、child 重启后的状态语义。
%%%
%%% 全部用真实 supervisor 模块 imboy_plugin_generic_sup（可注入合成
%%% child，不依赖 PG、不 boot 应用）；资源为 named ETS + 本地注册名，
%%% 断言一律落在 supervisor 保证与外部可观察状态上。
%%%
%%% BE-01 硬约束：不得断言 brutal kill 之后 terminate/2 会运行。本文件
%%% 中带 terminate_delay_ms 的用例走**正常 shutdown**（terminate 必然
%%% 参与）；brutal kill 用例只断言 owner 死亡后 ETS 的 VM 回收保证
%%% （外部可观察），并明确注明这不是 terminate 断言。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% ===================================================================
%% 公共夹具
%% ===================================================================

unique(Name) ->
    list_to_atom(atom_to_list(Name) ++ "_" ++ integer_to_list(erlang:unique_integer([positive]))).

start_generic_sup(Name) ->
    {ok, Pid} = imboy_plugin_generic_sup:start_link(Name),
    Pid.

stop_sup(Pid) ->
    case is_process_alive(Pid) of
        true ->
            unlink(Pid),
            exit(Pid, shutdown),
            await_dead(Pid, 50);
        false ->
            ok
    end.

await_dead(_Pid, 0) ->
    error(child_not_dead);
await_dead(Pid, N) ->
    case is_process_alive(Pid) of
        false ->
            ok;
        true ->
            timer:sleep(20),
            await_dead(Pid, N - 1)
    end.

await_fun(_Fun, 0) ->
    error(await_timeout);
await_fun(Fun, N) ->
    case Fun() of
        true ->
            ok;
        false ->
            timer:sleep(20),
            await_fun(Fun, N - 1)
    end.

attach_child(SupPid, Id, Opts, Restart, Shutdown) ->
    {ok, ChildPid} =
        supervisor:start_child(
            SupPid, be01_sup_child_fixture:spec(Id, Opts, Restart, Shutdown)
        ),
    ChildPid.

%% ===================================================================
%% 1. shutdown timeout：terminate 拖延超时 → 被杀，sup 仍完成关停
%% ===================================================================

%% 正侧：child terminate/2 拖延 2000ms 而 shutdown=100ms 时，
%% supervisor:terminate_child 在超时上界内返回、child 已死、sup 存活
%% 并能继续服务新的 child 启动（关停路径未被在途 terminate 卡死）。
%% 负侧：若超时机制失效（terminate 拖延被无限等待），该断言的耗时
%% 上界必然被突破——elapsed 边界本身就是负例探针。
shutdown_timeout_kills_stalling_child_test_() ->
    {timeout, 30, fun() ->
        Name = unique(be01_shut_sup),
        RegName = unique(be01_shut_child),
        Setup = fun() ->
            SupPid = start_generic_sup(Name),
            Opts = #{name => RegName, terminate_delay_ms => 2000},
            Pid = attach_child(SupPid, stuck_child, Opts, transient, 100),
            {SupPid, Pid}
        end,
        Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
        {setup, Setup, Cleanup, fun({SupPid, ChildPid}) ->
            T0 = erlang:monotonic_time(millisecond),
            ok = supervisor:terminate_child(SupPid, stuck_child),
            Elapsed = erlang:monotonic_time(millisecond) - T0,
            ok = await_dead(ChildPid, 50),
            %% sup 完成关停后必须能继续启动新 child（同一个 sup 实例）
            NewOpts = #{name => unique(be01_shut_replacement)},
            ReplaceRes =
                supervisor:start_child(
                    SupPid,
                    be01_sup_child_fixture:spec(replacement, NewOpts, transient, 5000)
                ),
            [
                ?_assert(is_process_alive(SupPid)),
                ?_assertEqual(undefined, whereis(RegName)),
                %% 100ms 超时 + 余量；拖延 2000ms 未拖住关停
                ?_assert(Elapsed < 1500),
                ?_assertMatch({ok, _}, ReplaceRes)
            ]
        end}
    end}.

%% ===================================================================
%% 2. 在途工作：shutdown 到点即杀，未完成的工作不落产物
%% ===================================================================

%% 正侧：child 派发的在途工作（2500ms 后写 ETS）在 100ms shutdown 下
%% 被中止——ETS 中永远不出现完成标记（工作被显式中止而非静默丢失为
%% 已完成）。
%% 负侧：sup 存活、注册名消失；若 child 未被杀（shutdown 失效），
%% await_registered_gone 超时报错。
shutdown_aborts_in_flight_work_test_() ->
    {timeout, 30, fun() ->
        Name = unique(be01_inflight_sup),
        RegName = unique(be01_inflight_child),
        EtsName = unique(be01_inflight_ets),
        Setup = fun() ->
            SupPid = start_generic_sup(Name),
            Opts = #{name => RegName, ets => EtsName, cleanup_ets => true},
            Pid = attach_child(SupPid, inflight_child, Opts, transient, 100),
            be01_sup_child_fixture:start_inflight_work(RegName),
            {SupPid, Pid}
        end,
        Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
        {setup, Setup, Cleanup, fun({SupPid, ChildPid}) ->
            %% 在途工作还在睡（2500ms >> 100ms shutdown），立即关停
            ok = supervisor:terminate_child(SupPid, inflight_child),
            ok = await_dead(ChildPid, 50),
            [
                ?_assertNot(be01_sup_child_fixture:inflight_done(EtsName)),
                ?_assert(is_process_alive(SupPid)),
                ?_assertEqual(undefined, whereis(RegName))
            ]
        end}
    end}.

%% ===================================================================
%% 3. terminate/清理与资源释放（正常 shutdown，非 brutal kill）
%% ===================================================================

%% 正侧：正常 shutdown 路径（supervisor:terminate_child → shutdown
%% 信号 → terminate/2 显式清理）后：进程死、注册名消失、named ETS
%% 被删除——三者都是外部可观察状态。
%% 负侧：关停前资源确实存在（用例先建正侧锚点，防止"空转通过"）。
normal_shutdown_releases_resources_test_() ->
    Name = unique(be01_res_sup),
    RegName = unique(be01_res_child),
    EtsName = unique(be01_res_ets),
    Setup = fun() ->
        SupPid = start_generic_sup(Name),
        Opts = #{name => RegName, ets => EtsName, cleanup_ets => true},
        Pid = attach_child(SupPid, res_child, Opts, transient, 5000),
        {SupPid, Pid}
    end,
    Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
    {setup, Setup, Cleanup, fun({SupPid, ChildPid}) ->
        %% 正侧锚点：关停前进程、注册名、ETS 全部在位
        PreAlive = is_process_alive(ChildPid),
        PreEts = ets:info(EtsName) =/= undefined,
        ok = supervisor:terminate_child(SupPid, res_child),
        ok = await_dead(ChildPid, 50),
        [
            ?_assert(PreAlive),
            ?_assert(PreEts),
            ?_assertEqual(undefined, whereis(RegName)),
            %% 资源已释放：ETS 表不再存在，且同名可立即重建（already_exists
            %% 即为清理失败）；重建表归测试进程，用后即删不留残影
            ?_assertEqual(undefined, ets:info(EtsName)),
            ?_assertEqual(EtsName, ets:new(EtsName, [named_table, public])),
            ?_assert(true =:= ets:delete(EtsName))
        ]
    end}.

%% ===================================================================
%% 4. owner 死亡的 ETS 回收保证（brutal kill；非 terminate 断言）
%% ===================================================================

%% BE-01 允许且只允许在这里这样断言：brutal kill 后不验证 terminate/2
%% 是否运行，只验证**外部可观察的清理**——named ETS 的 owner 是 child
%% 进程，owner 死亡时 VM 强制回收表（与 terminate/2 是否执行无关）。
%% 这就是 supervisor/VM 层对"kill 不泄漏资源"的保证。
%% 负侧：kill 前表在位（防空转）。
brutal_kill_releases_owned_ets_test_() ->
    Name = unique(be01_brutal_sup),
    RegName = unique(be01_brutal_child),
    EtsName = unique(be01_brutal_ets),
    Setup = fun() ->
        SupPid = start_generic_sup(Name),
        %% cleanup_ets=false：terminate 不删表；表回收只能来自 owner 死亡。
        %% restart=temporary：brutal kill 后不重启，否则新 child 会立即重建
        %% 同名 ETS，"表已回收"这一外部可观察状态就无法稳定断言。
        Opts = #{name => RegName, ets => EtsName, cleanup_ets => false},
        Pid = attach_child(SupPid, brutal_child, Opts, temporary, 5000),
        {SupPid, Pid}
    end,
    Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
    {setup, Setup, Cleanup, fun({SupPid, ChildPid}) ->
        PreEts = ets:info(EtsName) =/= undefined,
        PreAlive = is_process_alive(ChildPid),
        unlink(ChildPid),
        exit(ChildPid, kill),
        ok = await_fun(fun() -> ets:info(EtsName) =:= undefined end, 50),
        [
            ?_assert(PreEts),
            ?_assert(PreAlive),
            ?_assertEqual(undefined, ets:info(EtsName)),
            ?_assert(is_process_alive(SupPid))
        ]
    end}.

%% ===================================================================
%% 5. child 重启后的状态语义：显式状态丢失（无恢复机制）
%% ===================================================================

%% 正侧：child 存活期间内存态（计数）持续累积并可读——2 次 bump 后
%% count=2；
%% 负侧：异常死亡重启后 count 回到 0（本监督树未声明任何状态恢复，
%% 语义为"重启即全新 init"），且 sup 存活。新进程可正常应答业务调用。
child_restart_declares_state_loss_test_() ->
    Name = unique(be01_state_sup),
    RegName = unique(be01_state_child),
    Setup = fun() ->
        SupPid = start_generic_sup(Name),
        Pid = attach_child(SupPid, state_child, #{name => RegName}, transient, 5000),
        {SupPid, Pid}
    end,
    Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
    {setup, Setup, Cleanup, fun({SupPid, Pid0}) ->
        be01_sup_child_fixture:bump(RegName),
        be01_sup_child_fixture:bump(RegName),
        %% gen_server cast 异步：轮询到计数可见，避免竞态假失败
        ok = await_fun(
            fun() -> be01_sup_child_fixture:count(RegName) =:= 2 end, 50
        ),
        CountBeforeKill = be01_sup_child_fixture:count(RegName),
        unlink(Pid0),
        exit(Pid0, kill),
        ok = await_fun(
            fun() ->
                P = whereis(RegName),
                is_pid(P) andalso P =/= Pid0
            end,
            100
        ),
        CountAfterRestart = be01_sup_child_fixture:count(RegName),
        [
            ?_assertEqual(2, CountBeforeKill),
            %% 显式状态丢失：重启后无任何恢复
            ?_assertEqual(0, CountAfterRestart),
            ?_assert(is_process_alive(SupPid)),
            ?_assertEqual(pong, be01_sup_child_fixture:ping(RegName))
        ]
    end}.

%% ===================================================================
%% 6. 正常 shutdown 后 sup 可重建同名资源（无残影）
%% ===================================================================

%% 正侧：正常 shutdown 之后，同注册名/同 ETS 名可立即重建成功；
%% 负侧：若清理路径残留（进程未死透/表未删），重建会撞 already_started
%% 或 already_exists——重建成功本身就是清理完成的负例探针。
%% 注：用例 3 末尾的重建断言与此互补，这里用独立 sup 实例避免耦合。
shutdown_leaves_no_rebuild_conflict_test_() ->
    Name = unique(be01_rebuild_sup),
    RegName = unique(be01_rebuild_child),
    EtsName = unique(be01_rebuild_ets),
    Setup = fun() ->
        SupPid = start_generic_sup(Name),
        Opts = #{name => RegName, ets => EtsName, cleanup_ets => true},
        Pid = attach_child(SupPid, rebuild_child, Opts, transient, 5000),
        {SupPid, Pid}
    end,
    Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
    {setup, Setup, Cleanup, fun({SupPid, _FirstPid}) ->
        ok = supervisor:terminate_child(SupPid, rebuild_child),
        ok = await_fun(fun() -> whereis(RegName) =:= undefined end, 50),
        ok = await_fun(fun() -> ets:info(EtsName) =:= undefined end, 50),
        %% 同名重建：注册名与 ETS 名都可复用
        RebuildRes =
            supervisor:start_child(
                SupPid,
                be01_sup_child_fixture:spec(
                    rebuild_child2, #{name => RegName, ets => EtsName}, transient, 5000
                )
            ),
        [
            ?_assertMatch({ok, _}, RebuildRes),
            ?_assert(is_pid(whereis(RegName))),
            ?_assert(ets:info(EtsName) =/= undefined)
        ]
    end}.
