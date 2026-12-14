-module(be01_supervision_lifecycle_tests).

%%%===================================================================
%%% @doc BE-01（PRD.md:255）监督/生命周期矩阵：注册与重复启动、依赖不可
%%% 用、child 重启策略与 restart intensity。
%%%
%%% 真实 supervisor 模块做动力学验证（不 boot 应用、不连 PG）：
%%%   - imboy_plugin_generic_sup：可带任意 local name 启动的真实生产
%%%     supervisor（intensity=5/period=10），合成 child 经
%%%     supervisor:start_child/2 注入；
%%%   - msg_store_sup：真实消息写入队列监督树，msg_store_staging_verify
%%%     测试位关闭后 init 不触 PG（ensure_table_exists 仅 mock 验证
%%%     依赖不可用路径）；
%%%   - 静态 childspec 断言保留在既有 test/ds/msg_store_sup_tests.erl。
%%%
%%% 断言纪律（BE-01 硬约束）：不断言 brutal kill 之后 terminate/2 会
%%% 运行；断言 supervisor 保证与外部可观察状态（进程生死、注册名、
%%% which_children、start_child 回执）。每个用例含正/负两侧断言。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% ===================================================================
%% 公共夹具
%% ===================================================================

unique(Name) ->
    list_to_atom(atom_to_list(Name) ++ "_" ++ integer_to_list(erlang:unique_integer([positive]))).

%% 启动真实 imboy_plugin_generic_sup（注册任意 local name）。
start_generic_sup(Name) ->
    {ok, Pid} = imboy_plugin_generic_sup:start_link(Name),
    Pid.

%% 收尾：先 unlink（防 shutdown EXIT 传播进 eunit 测试进程），再 shutdown，
%% 等待死亡。imboy_plugin_sup_tests 同款惯例。
stop_sup(Pid) ->
    case is_process_alive(Pid) of
        true ->
            unlink(Pid),
            exit(Pid, shutdown),
            ok = await_dead(Pid, 50);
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

%% 轮询至条件成立（重启/让位等异步动作的上界等待）。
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

%% 给真实 sup 注入合成 child 并返回 child pid。
attach_child(SupPid, Id, Opts, Restart, Shutdown) ->
    {ok, ChildPid} =
        supervisor:start_child(
            SupPid, be01_sup_child_fixture:spec(Id, Opts, Restart, Shutdown)
        ),
    ChildPid.

kill_child(ChildPid) ->
    unlink(ChildPid),
    exit(ChildPid, kill).

await_registered_gone(Name) ->
    await_fun(fun() -> whereis(Name) =:= undefined end, 50).

%% ===================================================================
%% 1. 重复注册（supervisor 自身）
%% ===================================================================

%% 正侧：首次启动成功且注册名指向该进程；
%% 负侧：同名二次启动显式 {error, {already_started, _}}，注册名仍是
%% 原进程（不产生静默重复进程）。
duplicate_sup_start_is_rejected_test_() ->
    Name = unique(be01_dup_sup),
    {setup, fun() -> start_generic_sup(Name) end, fun stop_sup/1, fun(FirstPid) ->
        {error, {already_started, FirstPid}} = imboy_plugin_generic_sup:start_link(Name),
        [
            ?_assertEqual(FirstPid, whereis(Name)),
            ?_assert(is_process_alive(FirstPid))
        ]
    end}.

%% ===================================================================
%% 2. 重复注册（child）
%% ===================================================================

duplicate_child_start_is_rejected_test_() ->
    Name = unique(be01_dup_child_sup),
    RegName = unique(be01_dup_child),
    Setup = fun() ->
        SupPid = start_generic_sup(Name),
        Opts = #{name => RegName},
        FirstPid = attach_child(SupPid, dup_child, Opts, transient, 5000),
        {SupPid, FirstPid}
    end,
    Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
    {setup, Setup, Cleanup, fun({SupPid, FirstPid}) ->
        %% 同 id 二次动态启动：显式 already_present（OTP 契约），不新增进程。
        SameIdRes =
            supervisor:start_child(
                SupPid,
                be01_sup_child_fixture:spec(dup_child, #{name => RegName}, transient, 5000)
            ),
        %% 不同 id 但同一注册名：child 自身 start_link 报 already_started，
        %% supervisor 把启动失败显式上抛（不静默吞掉成第二个进程）。
        DiffIdRes =
            supervisor:start_child(
                SupPid,
                be01_sup_child_fixture:spec(dup_child_2, #{name => RegName}, transient, 5000)
            ),
        Children = supervisor:which_children(SupPid),
        %% 同名 gen_server 直接二次启动：与 supervisor 自身重复注册同形
        DirectRes = be01_sup_child_fixture:start_link(#{name => RegName}),
        [
            %% 运行中的同 id 二次 start_child：显式 {error, {already_started, Pid}}
            ?_assertEqual({ok, FirstPid}, already_started_result(SameIdRes)),
            ?_assertEqual({ok, FirstPid}, already_started_result(DiffIdRes)),
            ?_assertEqual({ok, FirstPid}, already_started_result(DirectRes)),
            %% 负侧：仍然只有 id=dup_child 一个 child，注册名指向首个 pid
            ?_assertEqual(1, length(Children)),
            ?_assertEqual(FirstPid, whereis(RegName))
        ]
    end}.

%% ===================================================================
%% 3. 依赖不可用：child init 显式失败
%% ===================================================================

%% 正侧：start_child 显式返回启动错误（依赖不可用不被静默跳过）；
%% 负侧：sup 内没有任何 child 进程残影，sup 自身仍存活可服务后续启动。
dependency_unavailable_child_start_is_rejected_test_() ->
    Name = unique(be01_dep_sup),
    {setup, fun() -> start_generic_sup(Name) end, fun stop_sup/1, fun(SupPid) ->
        Opts = #{name => unique(be01_dep_child), fail_init => dep_down},
        Res =
            supervisor:start_child(
                SupPid, be01_sup_child_fixture:spec(dep_child, Opts, transient, 5000)
            ),
        Children = supervisor:which_children(SupPid),
        [
            ?_assert(is_start_error(Res)),
            ?_assertEqual([], [C || C <- Children, element(2, C) =/= undefined]),
            ?_assert(is_process_alive(SupPid))
        ]
    end}.

%% OTP ≥26 把动态 start_child 的启动错误包装为 {Reason, ChildInfo}（实测
%% OTP 28/29：{error, {dep_down, #{}=ChildInfo}}）；旧形态为裸 Reason 或
%% 三元组。三种形态都必须是显式 error 且原因即注入的依赖错误。
is_start_error({error, dep_down}) ->
    true;
is_start_error({error, dep_down, _Offender}) ->
    true;
is_start_error({error, {dep_down, _ChildInfo}}) ->
    true;
is_start_error(_) ->
    false.

%% 重复注册回执归一：兼容 {error, {already_started, Pid}} 与 OTP ≥26 的
%% {{already_started, Pid}, ChildInfo} 包装；返回命中的既有 pid 供比对。
already_started_result({error, {already_started, Pid}}) ->
    {ok, Pid};
already_started_result({error, {already_started, Pid}, _Offender}) ->
    {ok, Pid};
already_started_result({error, {{already_started, Pid}, _ChildInfo}}) ->
    {ok, Pid};
already_started_result(_) ->
    error.

%% ===================================================================
%% 4. 依赖不可用（真实模块）：msg_store_sup 的 staging 校验失败拒启
%% ===================================================================

%% 生产 fail-fast 合同：迁移/建表校验不通过 → msg_store_ds init 失败 →
%% msg_store_sup start_link 显式 {error, _}，监督树不进入运行态
%% （无半启动孤儿：sup 与 msg_store_ds 注册名都不存在）。
%% 仅在无应用实例的 VM（core-eunit 轨道）运行；full 轨道返回空清单让位
%% （imboy_real_lifecycle_tests 同款约定）。
msg_store_sup_dependency_failure_rejects_start_test_() ->
    case app_msg_store_sup_present() of
        true ->
            [];
        false ->
            {setup, fun setup_dep_failure/0, fun cleanup_dep_failure/1, fun() ->
                %% start_link 会把监督者 link 到调用进程：init 失败的监督者
                %% 以 shutdown 退出，直接在测试进程里调用会被 EXIT 信号打死
                %% （eunit "unexpected termination"）——在隔离进程里发起，
                %% EXIT 由隔离进程吸收。
                Res = run_isolated(fun() -> msg_store_sup:start_link() end),
                [
                    ?_assertMatch({error, _}, Res),
                    ?_assertEqual(undefined, whereis(msg_store_sup)),
                    ?_assertEqual(undefined, whereis(msg_store_ds)),
                    ?_assertEqual(undefined, whereis(msg_store_worker))
                ]
            end}
    end.

%% PG30 场景 C 回归：连接暂态（no_connection，停库窗 VM 重启是其中一例）
%% 与迁移缺失区分——sup 正常启动、msg_store_ds 注册在位（延后探测态），
%% 连接恢复后经 retry_ensure_table 自愈翻转 pending。仅在无应用实例的
%% VM（core-eunit 轨道）运行；full 轨道返回空清单让位。
msg_store_sup_no_connection_defers_boot_test_() ->
    case app_msg_store_sup_present() of
        true ->
            [];
        false ->
            {setup, fun setup_no_connection/0, fun cleanup_no_connection/1, fun() ->
                {ok, SupPid} = msg_store_sup:start_link(),
                DsPid = wait_registered(msg_store_ds, 100),
                Pending0 = pending_flag(DsPid),
                %% 重探成功：pending 翻转（不依赖真实 5s 定时器）
                ok = meck:expect(msg_store_repo, ensure_table_exists, fun() -> ok end),
                DsPid ! retry_ensure_table,
                Pending1 = wait_pending(DsPid, Pending0, 100),
                [
                    ?_assert(is_pid(DsPid)),
                    ?_assert(Pending0),
                    ?_assertNot(Pending1),
                    ?_assert(is_process_alive(SupPid))
                ]
            end}
    end.

setup_no_connection() ->
    meck:new(msg_store_repo, [no_link, non_strict]),
    meck:expect(msg_store_repo, ensure_table_exists, fun() -> {error, no_connection} end),
    #{staging_verify_saved => application:get_env(imboy, msg_store_staging_verify)}.

cleanup_no_connection(Saved) ->
    cleanup_dep_failure(Saved),
    case whereis(msg_store_sup) of
        undefined ->
            ok;
        SupPid ->
            stop_sup(SupPid),
            ok = await_registered_gone(msg_store_ds),
            ok = await_registered_gone(msg_store_worker)
    end.

%% sys:get_state 读 gen_server 内部 #state{}：{state, LastFlush, Pending}
pending_flag(Pid) when is_pid(Pid) ->
    {state, _, Pending} = sys:get_state(Pid),
    Pending.

wait_registered(Name, Tries) when Tries =< 0 ->
    error({not_registered, Name});
wait_registered(Name, Tries) ->
    case whereis(Name) of
        undefined ->
            timer:sleep(20),
            wait_registered(Name, Tries - 1);
        Pid ->
            Pid
    end.

wait_pending(Pid, _Current, Tries) when Tries =< 0 ->
    pending_flag(Pid);
wait_pending(Pid, Current, Tries) ->
    case pending_flag(Pid) of
        Current ->
            timer:sleep(20),
            wait_pending(Pid, Current, Tries - 1);
        Flipped ->
            Flipped
    end.

%% 隔离进程执行 Fun：监督者 link 到隔离进程而非 eunit 测试进程；
%% 启动失败的 EXIT 信号被隔离进程 trap 后吸收，结果带回主进程。
run_isolated(Fun) ->
    Parent = self(),
    Helper = spawn(fun() ->
        process_flag(trap_exit, true),
        Res =
            try
                Fun()
            catch
                Class:Reason:_Stack ->
                    {isolated_error, Class, Reason}
            end,
        receive
            {'EXIT', _, _} ->
                ok
        after 500 ->
            ok
        end,
        Parent ! {self(), Res}
    end),
    receive
        {Helper, Res} ->
            Res
    after 10000 ->
        error(isolated_start_timeout)
    end.

app_msg_store_sup_present() ->
    whereis(msg_store_sup) =/= undefined.

setup_dep_failure() ->
    meck:new(msg_store_repo, [no_link, non_strict]),
    meck:expect(msg_store_repo, ensure_table_exists, fun() ->
        {error, staging_schema_unavailable}
    end),
    #{staging_verify_saved => application:get_env(imboy, msg_store_staging_verify)}.

cleanup_dep_failure(Saved) ->
    meck:unload(msg_store_repo),
    case maps:get(staging_verify_saved, Saved) of
        undefined ->
            application:unset_env(imboy, msg_store_staging_verify);
        {ok, V} ->
            application:set_env(imboy, msg_store_staging_verify, V)
    end,
    %% 夹具失败遗留的 sup 兜底回收（正常路径不存在）
    case whereis(msg_store_sup) of
        undefined ->
            ok;
        Pid ->
            unlink(Pid),
            exit(Pid, kill),
            ok
    end.

%% ===================================================================
%% 5. 真实 msg_store_sup：正常启停 + permanent child 重启 + 重复启动
%% ===================================================================

%% 正侧：staging 校验测试位关闭后监督树正常启动，两个 permanent child
%% 就位；杀 worker 后 one_for_one 独立重启（ds 不受影响，pid 不变）。
%% 负侧：杀 worker 的瞬间旧 pid 已死；运行中的 sup 同名二次启动被拒。
%% 静态 childspec（intensity 10/60 等）由 test/ds/msg_store_sup_tests
%% 钉住，本用例只做动力学行为。
real_msg_store_sup_children_restart_policy_test_() ->
    case app_msg_store_sup_present() of
        true ->
            [];
        false ->
            {setup, fun setup_real_msg_store_sup/0, fun cleanup_real_msg_store_sup/1, fun(_) ->
                DsPid = whereis(msg_store_ds),
                WorkerPid0 = whereis(msg_store_worker),
                ok = await_fun(
                    fun() -> is_process_alive(whereis(msg_store_worker)) end, 50
                ),
                kill_child(WorkerPid0),
                ok = await_fun(
                    fun() ->
                        P = whereis(msg_store_worker),
                        is_pid(P) andalso P =/= WorkerPid0 andalso is_process_alive(P)
                    end,
                    100
                ),
                DupRes = msg_store_sup:start_link(),
                [
                    ?_assert(is_pid(whereis(msg_store_ds))),
                    ?_assertEqual(DsPid, whereis(msg_store_ds)),
                    ?_assertNotEqual(WorkerPid0, whereis(msg_store_worker)),
                    %% 负侧：运行中的 sup 同名二次启动被显式拒绝
                    ?_assertMatch({error, {already_started, _}}, DupRes)
                ]
            end}
    end.

setup_real_msg_store_sup() ->
    application:set_env(imboy, msg_store_staging_verify, false),
    {ok, SupPid} = msg_store_sup:start_link(),
    SupPid.

cleanup_real_msg_store_sup(SupPid) ->
    stop_sup(SupPid),
    ok = await_registered_gone(msg_store_ds),
    ok = await_registered_gone(msg_store_worker),
    application:unset_env(imboy, msg_store_staging_verify).

%% ===================================================================
%% 6. restart intensity：period 内超限 → supervisor 放弃并退出
%% ===================================================================

%% 真实 sup imboy_plugin_generic_sup（intensity=5/period=10）：
%% 正侧：前 5 次异常死亡全部重启（child 换 pid、sup 存活）——
%% restart_count 未超 intensity 时监督有效；
%% 负侧：第 6 次异常死亡触发放弃，supervisor 以 shutdown 退出。
restart_intensity_exceeded_sup_gives_up_test_() ->
    Name = unique(be01_intensity_sup),
    RegName = unique(be01_intensity_child),
    Setup = fun() ->
        %% sup 经 start_link link 到 eunit 的 **fixture 进程**；本用例按设计
        %% 会让 sup 放弃退出（reason=shutdown）——fixture 进程不 trap 会被
        %% EXIT 信号打死并取消整轮。注意：eunit 的 ?_test body 在与 setup
        %% 不同的进程执行，跨进程 monitor 收不到 DOWN，body 内自行监控。
        process_flag(trap_exit, true),
        SupPid = start_generic_sup(Name),
        Pid0 = attach_child(SupPid, intensity_child, #{name => RegName}, transient, 5000),
        {SupPid, Pid0}
    end,
    Cleanup = fun({SupPid, _}) ->
        stop_sup(SupPid),
        %% 排空 sup 放弃退出产生的 EXIT 消息后再解除 trap
        receive
            {'EXIT', SupPid, _} -> ok
        after 200 ->
            ok
        end,
        process_flag(trap_exit, false)
    end,
    {setup, Setup, Cleanup, fun({SupPid, Pid0}) ->
        ?_test(begin
            %% 1..5：每次异常死亡后 child 换新 pid（正侧重启保证）
            LastPid = kill_and_await_restart(SupPid, RegName, Pid0, 5),
            %% 负侧前置：intensity 未超限时 sup 必须还活着
            ?assert(is_process_alive(SupPid)),
            ?assert(is_pid(LastPid)),
            %% 第 6 次：重启数将超过 intensity → sup 放弃并退出
            %%（body 进程自建 monitor：DOWN 只投递给 monitor 所在进程）
            BodyMonitor = erlang:monitor(process, SupPid),
            unlink(LastPid),
            exit(LastPid, kill),
            Down =
                receive
                    {'DOWN', BodyMonitor, process, SupPid, Reason} -> {ok, Reason}
                after 3000 ->
                    error(sup_did_not_give_up)
                end,
            ?assertEqual({ok, shutdown}, Down)
        end)
    end}.

kill_and_await_restart(SupPid, RegName, PrevPid, N) when N > 0 ->
    unlink(PrevPid),
    exit(PrevPid, kill),
    ok = await_fun(
        fun() ->
            P = whereis(RegName),
            is_pid(P) andalso P =/= PrevPid andalso is_process_alive(P)
        end,
        100
    ),
    kill_and_await_restart(SupPid, RegName, whereis(RegName), N - 1);
kill_and_await_restart(_SupPid, _RegName, Pid, 0) ->
    Pid.

%% ===================================================================
%% 7. restart intensity 负控制：低频异常死亡不拖垮 sup
%% ===================================================================

%% 负侧锚点：无 intensity 超限场景（异常死亡 3 次 < intensity=5）sup
%% 必须存活且持续重启；正侧锚点：重启后的 child 可正常应答。
restart_intensity_within_limit_sup_survives_test_() ->
    Name = unique(be01_intensity2_sup),
    RegName = unique(be01_intensity2_child),
    Setup = fun() ->
        SupPid = start_generic_sup(Name),
        Pid0 = attach_child(SupPid, intensity2_child, #{name => RegName}, transient, 5000),
        {SupPid, Pid0}
    end,
    Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
    {setup, Setup, Cleanup, fun({SupPid, Pid0}) ->
        LastPid = kill_and_await_restart(SupPid, RegName, Pid0, 3),
        [
            ?_assert(is_process_alive(SupPid)),
            ?_assertEqual(pong, be01_sup_child_fixture:ping(RegName)),
            ?_assert(is_pid(LastPid)),
            ?_assertNotEqual(Pid0, LastPid)
        ]
    end}.

%% ===================================================================
%% 8. child 重启策略：transient 正常退出不重启
%% ===================================================================

%% 正侧：transient child 以 normal 退出后保持退出态（不重启）；
%% 负侧：sup 存活，child 列表内该 child 已无进程（which_children pid
%% 变为 undefined 之外的语义由 OTP 保证——这里断言注册名消失）。
transient_child_normal_exit_is_not_restarted_test_() ->
    Name = unique(be01_transient_sup),
    RegName = unique(be01_transient_child),
    Setup = fun() ->
        SupPid = start_generic_sup(Name),
        Pid = attach_child(SupPid, transient_child, #{name => RegName}, transient, 5000),
        {SupPid, Pid}
    end,
    Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
    {setup, Setup, Cleanup, fun({SupPid, Pid}) ->
        %% 注意：exit(Pid, normal) 对未 trap 的进程是**被忽略的信号**，
        %% 不会令其退出——真正的 normal 退出经 gen_server:stop 触发。
        ok = gen_server:stop(RegName, normal, 1000),
        ok = await_registered_gone(RegName),
        Children = supervisor:which_children(SupPid),
        [
            ?_assertEqual(undefined, whereis(RegName)),
            ?_assertNot(is_process_alive(Pid)),
            ?_assert(is_process_alive(SupPid)),
            %% 负侧：不产生任何静默替代进程
            ?_assertEqual(1, length(Children))
        ]
    end}.

%% ===================================================================
%% 9. child 重启策略：permanent 正常退出也重启
%% ===================================================================

%% 正侧：permanent child 即便 normal 退出也被重启（新 pid、可应答）；
%% 负侧：原 pid 已死，不再可达。
permanent_child_normal_exit_is_restarted_test_() ->
    Name = unique(be01_perm_sup),
    RegName = unique(be01_perm_child),
    Setup = fun() ->
        SupPid = start_generic_sup(Name),
        Pid = attach_child(SupPid, perm_child, #{name => RegName}, permanent, 5000),
        {SupPid, Pid}
    end,
    Cleanup = fun({SupPid, _}) -> stop_sup(SupPid) end,
    {setup, Setup, Cleanup, fun({SupPid, Pid0}) ->
        %% permanent child 即便 normal 退出也被重启（gen_server:stop 产生
        %% 真实的 normal 退出；exit(Pid, normal) 信号对未 trap 进程无效）
        ok = gen_server:stop(RegName, normal, 1000),
        ok = await_fun(
            fun() ->
                P = whereis(RegName),
                is_pid(P) andalso P =/= Pid0 andalso is_process_alive(P)
            end,
            100
        ),
        Pid1 = whereis(RegName),
        [
            ?_assert(is_pid(Pid1)),
            ?_assertNotEqual(Pid0, Pid1),
            ?_assertEqual(pong, be01_sup_child_fixture:ping(RegName)),
            ?_assert(is_process_alive(SupPid))
        ]
    end}.

%% ===================================================================
%% 10. 依赖不可用（真实 sup 托管链）：不可启动的 child 不留孤儿
%% ===================================================================

%% 正侧：对真实 sup 动态注入依赖失败 child，start_child 显式 error；
%% 负侧：失败 child 的注册名从未存在（init 未创建任何资源/注册），
%% sup 的 child 列表不出现运行中的假象。
dependency_unavailable_leaves_no_registered_orphan_test_() ->
    Name = unique(be01_orphan_sup),
    RegName = unique(be01_orphan_child),
    EtsName = unique(be01_orphan_ets),
    {setup, fun() -> start_generic_sup(Name) end, fun stop_sup/1, fun(SupPid) ->
        Opts = #{name => RegName, ets => EtsName, fail_init => dep_down},
        Res =
            supervisor:start_child(
                SupPid, be01_sup_child_fixture:spec(orphan_child, Opts, transient, 5000)
            ),
        [
            ?_assert(is_start_error(Res)),
            %% init 失败发生在注册/建表之前：不留半套资源
            ?_assertEqual(undefined, whereis(RegName)),
            ?_assertEqual(undefined, ets:info(EtsName))
        ]
    end}.
