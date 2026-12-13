-module(be01_sup_child_fixture).
-behaviour(gen_server).

%%%===================================================================
%%% @doc BE-01 监督/生命周期矩阵的可注入合成 child。
%%%
%%% BE-01（PRD.md:255）要求对 restart intensity / shutdown timeout /
%%% 资源释放 / 状态丢失 / 重复注册 / 依赖不可用逐项断言。真实 worker
%%% （msg_store_ds 等）的这些行为依赖 PG 或生产定时器，无法在无 PG 的
%%% core-eunit 轨道做动力学验证——本 fixture 把每个维度做成 Opts 注入项，
%%% 由真实 supervisor（imboy_plugin_generic_sup / msg_store_sup）监督，
%%% 断言对象是 supervisor 保证与外部可观察状态（进程生死、named ETS、
%%% 注册名、调用回执），不断言 brutal kill 后 terminate/2 会运行。
%%%
%%% 仅被 be01_supervision_*_tests 引用；删除需连同两个测试文件一起回滚。
%%% @end
%%%===================================================================

-export([start_link/1, spec/4, spec/5]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).
-export([bump/1, count/1, start_inflight_work/1, inflight_done/1, ping/1]).

%% Opts（全部可选，name 必填）：
%%   name            本地注册名（必填）
%%   ets             named ETS 表名；init 建表，owner 死亡即随进程回收
%%   cleanup_ets     terminate/2 是否显式 ets:delete（默认 true；
%%                   false 时 ETS 释放只能靠 owner 死亡的 VM 保证——
%%                   这是外部可观察保证，不是 terminate 断言）
%%   fail_init       非 undefined 时 init 直接 {error, Reason}（依赖不可用）
%%   terminate_delay_ms  terminate/2 拖延的毫秒数（shutdown timeout 用）
%%   work_delay_ms   {work} 调用拖延的毫秒数（在途工作占用用）
-opaque opts() :: map().

-export_type([opts/0]).

%% @doc 生成 supervisor:start_child/2 用的 child_spec。
%% Restart / Shutdown 由测试注入（intensity 测试用 transient，
%% shutdown timeout 用小毫秒值）。
-spec spec(atom(), opts(), supervisor:restart(), supervisor:shutdown()) ->
    supervisor:child_spec().
spec(Id, Opts, Restart, Shutdown) ->
    #{
        id => Id,
        start => {?MODULE, start_link, [Opts]},
        restart => Restart,
        shutdown => Shutdown,
        type => worker,
        modules => [?MODULE]
    }.

-spec spec(atom(), opts(), supervisor:restart(), supervisor:shutdown(), atom()) ->
    supervisor:child_spec().
spec(Id, Opts, Restart, Shutdown, SupName) ->
    M = spec(Id, Opts, Restart, Shutdown),
    %% 注册名冲突排查用：modules 指向监督者自身不影响 worker 语义，
    %% 仅在 which_children 输出中可辨识。
    M#{id => Id, start => {?MODULE, start_link, [Opts]}, modules => [SupName, ?MODULE]}.

-spec start_link(opts()) -> {ok, pid()} | {error, term()}.
start_link(Opts) ->
    Name = maps:get(name, Opts),
    gen_server:start_link({local, Name}, ?MODULE, Opts, []).

%% ---- 测试面 API（经注册名） ----

-spec bump(atom()) -> ok.
bump(Name) ->
    gen_server:cast(Name, bump).

-spec count(atom()) -> non_neg_integer().
count(Name) ->
    gen_server:call(Name, count).

-spec ping(atom()) -> pong.
ping(Name) ->
    gen_server:call(Name, ping).

%% @doc 派发一段与 child link 的在途工作：睡 ?INFLIGHT_MS 后往 child 的
%% ETS 写 {inflight_done, true}。child 在完成前被杀则链接进程同死、
%% 永不落行——外部可观察的"在途工作未完成"。
-define(INFLIGHT_MS, 2500).
-spec start_inflight_work(atom()) -> ok.
start_inflight_work(Name) ->
    gen_server:cast(Name, start_inflight).

-spec inflight_done(atom()) -> boolean().
inflight_done(EtsName) ->
    case ets:info(EtsName) of
        undefined ->
            false;
        _ ->
            ets:lookup(EtsName, inflight_done) =/= []
    end.

%% ===================================================================
%% gen_server callbacks
%% ===================================================================

init(Opts) ->
    %% 依赖不可用模拟必须先于任何资源创建：失败路径不得留半套资源。
    case maps:get(fail_init, Opts, undefined) of
        undefined ->
            init_ok(Opts);
        Reason ->
            {error, Reason}
    end.

init_ok(Opts) ->
    Name = maps:get(name, Opts),
    %% 同名二次启动显式拒绝：他人占用注册名时以 {stop, {already_started,
    %% Pid}} 终止，使 start_link 恰好回 {error, {already_started, Pid}}——
    %% 与 supervisor 自身重复注册语义同形，且不产生静默重复进程。
    %% 注意 OTP ≥25：gen_server 对 {local, Name} 在 init 之前已完成**本
    %% 进程**的注册，whereis(Name) =:= self() 是首次启动的正常形态。
    case erlang:whereis(Name) of
        P when P =:= self() ->
            init_state(Opts, Name);
        undefined ->
            %% 兜底：若所在 OTP 未提前注册，由 init 显式注册
            true = erlang:register(Name, self()),
            init_state(Opts, Name);
        Existing ->
            {stop, {already_started, Existing}}
    end.

init_state(Opts, Name) ->
    EtsName = maps:get(ets, Opts, undefined),
    _ =
        case EtsName of
            undefined ->
                ok;
            T ->
                ets:new(T, [named_table, public, set, {read_concurrency, true}])
        end,
    State = #{
        name => Name,
        ets => EtsName,
        cleanup_ets => maps:get(cleanup_ets, Opts, true),
        terminate_delay_ms => maps:get(terminate_delay_ms, Opts, 0),
        work_delay_ms => maps:get(work_delay_ms, Opts, 0),
        count => 0
    },
    {ok, State}.

handle_call(count, _From, #{count := C} = State) ->
    {reply, C, State};
handle_call(ping, _From, State) ->
    {reply, pong, State};
handle_call(work, _From, #{work_delay_ms := Ms} = State) when Ms > 0 ->
    timer:sleep(Ms),
    {reply, done, State};
handle_call(_Req, _From, State) ->
    {reply, error, State}.

handle_cast(bump, #{count := C} = State) ->
    {noreply, State#{count => C + 1}};
handle_cast(start_inflight, #{ets := EtsName} = State) when EtsName =/= undefined ->
    Parent = self(),
    _ =
        spawn_link(fun() ->
            timer:sleep(?INFLIGHT_MS),
            ets:insert(EtsName, {inflight_done, true, Parent})
        end),
    {noreply, State};
handle_cast(_Req, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

%% 正常 shutdown 路径的显式清理：延迟（shutdown timeout 维度）+ 可选
%% ETS 删除（资源释放维度）。brutal kill 时本函数不运行（BE-01 禁止
%% 对此断言），ETS 释放由 owner 死亡的 VM 保证承担。
terminate(_Reason, #{terminate_delay_ms := Ms} = State) when Ms > 0 ->
    timer:sleep(Ms),
    maybe_delete_ets(State);
terminate(_Reason, State) ->
    maybe_delete_ets(State).

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%% ===================================================================
%% Internal
%% ===================================================================

maybe_delete_ets(#{cleanup_ets := true, ets := EtsName}) when EtsName =/= undefined ->
    try
        ets:delete(EtsName),
        ok
    catch
        _:_ ->
            ok
    end;
maybe_delete_ets(_State) ->
    ok.
