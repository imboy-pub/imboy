-module(eunit_runner).
-export([
    run/0,
    run/1,
    run_fast/0,
    ct_suite_setup/1,
    ct_suite_cleanup/1,
    eunit_setup/0,
    eunit_cleanup/1,
    eunit_cleanup_db/1,
    eunit_try_db/0,
    eunit_setup_with_db/0,
    eunit_setup_db_or_skip/0,
    ensure_named_server/1,
    ensure_boot_coordinator/0,
    ensure_default_pool/0,
    ensure_cache/0,
    ensure_limiter_ip_authority/1,
    ensure_tsid_runtime/0,
    quiesce_background/0,
    restore_background/1
]).

-ifdef(TEST).
-export([boot_retry_remaining/3, project_root_dir/1, test_config_path/0, load_test_config/0]).
-endif.

%%%===================================================================
%%% @doc
%%% 简化的 EUnit 运行器
%%% 可以直接在 erlang shell 中调用
%%%===================================================================

%% @doc 运行所有测试
run() ->
    run([]).

%% @doc 运行指定模块的测试
%% @param Modules 模块列表，如 [user_repo_tests, group_repo_tests]
run(Modules) when is_list(Modules) ->
    % 使用 eunit_setup 启动应用
    State = eunit_setup(),
    try
        case Modules of
            [] ->
                eunit:test([], [verbose]);
            _ ->
                %% 组内逐 root 自愈：夹具族（cs_quick_reply 等）setup 用未设
                %% 的 T05 密码覆盖 pg_conf 且 teardown 不恢复，full 同 VM
                %% 下游连环 invalid_password/no_members（full-20261104T081330Z
                %% 实证 48 新增根；group-20261104T094* 单 VM 顺序复现实证）。
                %% boot 只钉一次接不住组内泄漏，逐 root 前重跑钉容量 + 基线
                %% 恢复（幂等；listener 按事件收，不依赖单次调用返回值）。
                lists:foreach(
                    fun(M) ->
                        enforce_pool_capacity(),
                        _ = eunit:test([M], [verbose])
                    end,
                    Modules
                )
        end
    after
        eunit_cleanup(State)
    end.

%% @doc 快速测试（只测试不需要数据库的模块）
run_fast() ->
    % 不启动应用，只测试纯函数模块
    FastTestModules = [
        elib_pg_sql_tests
    ],
    eunit:test(FastTestModules, [verbose]).

%% @doc 为 Common Test suite 设置统一的项目根目录和应用启动流程
ct_suite_setup(Config) ->
    {ok, OldCwd} = file:get_cwd(),
    ProjectRoot = project_root_dir(OldCwd),
    case file:set_cwd(ProjectRoot) of
        ok ->
            %% Journal 只写 staging 的路径依赖定时转存。仅真实投递套件按需开启。
            Tick = proplists:get_value(msg_store_worker_tick_ms, Config, 0),
            ok = application:set_env(imboy, ct_store_tick_ms, Tick),
            SetupState = try eunit_setup()
                after application:unset_env(imboy, ct_store_tick_ms)
                end,
            [{setup_state, SetupState}, {old_cwd, OldCwd} | Config];
        {error, Reason} ->
            {skip,
                io_lib:format("Unable to set cwd to project root (~p): ~p", [ProjectRoot, Reason])}
    end.

%% @doc 清理 Common Test suite 运行状态
ct_suite_cleanup(Config) ->
    case lists:keyfind(setup_state, 1, Config) of
        {setup_state, SetupState} ->
            eunit_cleanup(SetupState);
        false ->
            ok
    end,
    case lists:keyfind(old_cwd, 1, Config) of
        {old_cwd, OldCwd} ->
            _ = file:set_cwd(OldCwd),
            ok;
        false ->
            ok
    end.

%% ===================================================================
%% 内部函数
%% ===================================================================

%% @doc 启动所有必要的应用（测试环境）
%% @return A started app state; startup failure raises before test execution.
%% 为测试环境设置必要的配置并启动应用
eunit_setup() ->
    % 设置测试环境变量
    case application:load(imboy) of
        ok -> ok;
        {error, {already_loaded, imboy}} -> ok;
        _ -> ok
    end,

    %% limiter-v1 L3 顺序依赖消毒（rv7 全量 94 红实证）：共享 VM 里先行的
    %% 独立 HTTP 链夹具（orgdir/org-invite/intbe02 同款）会向 {throttle,
    %% rates} 注入 api_per_ip 且不恢复；imboy_app 的启动校验读到「旧
    %% throttle + 新 owner」混跑 rates 即拒启（max_boot_attempts 连环失败，
    %% 该 VM 后续所有 app 根全灭）。boot 前一律清掉运行时注入，交由下方
    %% load_test_config 按 -config 真值回填——补缺不覆写语义下必须先 unset
    %% 才能覆写。启动结果自此与根调度顺序解耦。
    application:unset_env(throttle, rates),
    load_test_config(),
    maybe_start_lee5_dependency_guard(),
    %% Journal is a normal OTP dependency in the test VM. Isolate its single-node
    %% WAL in a per-VM absolute temp directory; tests never use checkout data/.
    %% M06-B（2026-12-06）：imboy_journal 段已进 sys.config.example（M03-B 起），
    %% -config 口径会在 application:load 时覆写 load 前的 set_env（OTP 语义），
    %% data_dir 回落 /var/lib/imboy/journal → ensure_storage_format_marker 的
    %% ensure_dir 在 macOS enoent → imboy_journal_sup start_error 循环 →
    %% eunit_app_boot_failed（worker_pg/recovery_pg 实证）。先 load 再 set_env，
    %% 与 msg_journal_projector_tests 的 wal_replay 夹具同序。
    %% G-9（2026-12-06，M08 车道发现）：共享测试 VM 中 imboy_journal 可能已被
    %% 先行套件 load，严格 ok= 断言在此 badmatch → message_ds_tests 等三套件
    %% setup 全灭（基线 db4250727 实证）。already_loaded 语义等价（set_env
    %% 对已 load 未 start 的 app 依旧生效），容忍之。
    case application:load(imboy_journal) of
        ok -> ok;
        {error, {already_loaded, imboy_journal}} -> ok
    end,
    application:set_env(imboy_journal, mode, single),
    %% required_consumers 必须在 load 之后补设：journal main .app 文件默认
    %% [pg_projector]，application:load 覆写 load 前的 set_env（OTP 语义，同
    %% data_dir 注释）——不补则整 app boot 的 projector 契约校验 fail-closed
    %% （projector_not_required_consumer，E2EE gate 2026-12-06 实证）。
    application:set_env(imboy_journal, required_consumers, [<<"postgres-projector-v1">>]),
    application:set_env(imboy_journal, data_dir, journal_test_data_dir()),
    snapshot_pg_conf_baseline(),
    enforce_pool_capacity(),
    application:set_env(imboy, sql_driver, pgsql),
    application:set_env(imboy, env, test),
    %% 一次性测试 VM 明确批准应用启动空态；不开放 child 自动重启。
    application:set_env(imboy, limiter_allow_empty_start, true),
    %% eunit 轨道环境声明：IMBOYENV OS 变量优先于 application env
    %% （imboy_env:current/0 合同），显式 putenv 覆盖外部启动方式
    %% （如 IMBOYENV=local make eunit），保证 VM 内 current() 恒 <<"test">>
    %% ——lock_provider 分档（registry）与自举 seam 透传都以此为准。
    %% eunit VM 一次性，无需还原。
    os:putenv("IMBOYENV", "test"),
    application:set_env(imboy, http_port, test_http_port()),
    application:set_env(imboy, dsync_enabled, false),
    %% 普通 EUnit app fixture 是单节点；不得继承示例配置中不可达的集群节点。
    %% The ordinary app fixture is single-node; cluster tests set their own topology.
    application:set_env(imboy, cluster_nodes, []),
    %% TSID V10：无 guard/无持久化/无 seam 配置——sup init 纯内存建
    %% runtime（fixed offset + atomics 游标 + 静态 namespace 清单），
    %% 测试轨道无需任何 TSID 注入；VM 隔离语义天然成立（游标不跨 VM）。
    % 启动核心依赖应用
    CoreApps = [crypto, asn1, public_key, ssl, inets, jsone, lager, depcache],
    lists:foreach(
        fun(App) ->
            case application:ensure_all_started(App) of
                {ok, _} -> ok;
                {error, {already_started, _}} -> ok;
                _ -> ok
            end
        end,
        CoreApps
    ),

    % 启动 imboy 应用：全部经由单例启动协调进程串行化。
    % eunit 各模块 setup 并发进入时，若无协调器会出现并发 cleanup/并发
    % ensure_all_started：互杀对方 boot 中的 barrel/ranch listener，
    % 制造半启动孤儿（run #6 的开机 eaddrinuse + 'm:imboy_cache' 表丢失
    % 连锁 badarg 即此类）。协调器由长驻进程持有 boot，调用方 5s 测试
    % 超时被杀也不再中止启动，下个 setup 自愈拿到已启动的 app。
    ensure_boot_coordinator(),
    Ref = make_ref(),
    eunit_boot_coordinator ! {boot, self(), Ref},
    State =
        receive
            {Ref, {ok, S}} ->
                S;
            {Ref, {error, {cache_boot_not_ready, _} = Reason}} ->
                %% 不把未就绪的 app 交给测试体，也不改写生产恢复状态。
                %% Fail the fixture without forcing READY or bypassing recovery.
                error(Reason);
            {Ref, {error, Reason}} ->
                %% WH-04：io:format 会被 eunit 输出捕获吞掉（final5 全量实证
                %% 342 次 boot 失败 0 条告警），改走 logger 直落原始日志。
                logger:error("[eunit_setup] boot failed, app-dependent tests will error: ~120p", [
                    Reason
                ]),
                error({eunit_app_boot_failed, Reason})
        after 120000 ->
            %% WH-04：60s→120s——migration_dirty 长预算重试（见 do_boot
            %% 的 ?BOOT_MAX_ATTEMPTS_DIRTY）最坏 75s+启动耗时，原 60s
            %% 会在重试中途先行超时使长预算失效。
            logger:error("[eunit_setup] boot coordinator timeout"),
            error(eunit_app_boot_timeout)
        end,
    %% LEE-5 owns a disposable dependency-guard fixture. Bootstrap it before
    %% app startup for workers, then re-assert it after coordinated boot because
    %% app boot may replace test runtime state. Without this post-boot check,
    %% QR repository tests fail closed with {dependency_unavailable,pgsql}
    %% even though the disposable PostgreSQL is reachable and migrated.
    ok = ensure_lee5_dependency_guard_ready(),
    %% 禁用 sync 热重载器（IMBOYENV=local 时它随 DEPS 进 VM）。实证
    %% （2026-09-29 probe3/probe4）：sync 重编任一模块（如 config_ds）后
    %% 数百毫秒内 msg_store_worker 无声消失（无 crash、无 terminate 日志，
    %% whereis=undefined）→ staging 永不转运 → 全部消息等待型集成测试
    %% c2c/c2g_message_not_ready（eunit 全量 16932 行 staging 0 处理的根因）。
    %% 主防线在 do_boot：预启动 sync 并 pause（防 boot 窗口内的编译赛跑）。
    %% 此处 post-boot stop(sync) 是第二道保险：sync 是开发期工具，测试 VM
    %% 里零价值且直接破坏被测系统——boot 返回后彻底移除（含防 scanner
    %% 崩溃重启后 paused 复位的尾部窗口）；不在依赖链上，stop 不影响
    %% imboy 生命周期。
    case State of
        {app_started, _} ->
            try
                application:stop(sync)
            catch
                _:_ -> ok
            end;
        _ ->
            ok
    end,
    %% WH-01 让位：imboy_sup 的 bot_webhook_delivery_worker 每 1s poll
    %% claim_due，会抢在用例断言前认领测试刚插入的 pending 投递并真实
    %% 外发 HTTP（重试耗尽后 status=dead，claim_due 断言 false——实证
    %% be-02 第七轮 claim_due_only_due 偶发失败）。测试 VM 里 terminate
    %% 让位（elib_metric/plugin 族同款惯例）；一次性 VM 不复原；worker
    %% 专属单测走 execute/1 直调、不经 sup 实例，不受影响。
    case State of
        {app_started, _} ->
            _ =
                try
                    supervisor:terminate_child(imboy_sup, bot_webhook_delivery_worker)
                catch
                    _:_ -> ok
                end,
            ok;
        _ ->
            ok
    end,
    % 缓存实例自愈（详见 do_ensure_cache）：每次 setup 顺带检查命名表
    Ref2 = make_ref(),
    eunit_boot_coordinator ! {ensure_cache, self(), Ref2},
    receive
        {Ref2, ok} -> ok
    after 10000 -> ok
    end,
    State.

ensure_boot_coordinator() ->
    case whereis(eunit_boot_coordinator) of
        undefined ->
            Pid = erlang:spawn(fun boot_coord_loop/0),
            case
                try
                    erlang:register(eunit_boot_coordinator, Pid)
                catch
                    _:_ -> error
                end
            of
                true ->
                    ok;
                _ ->
                    % 并发竞争输家：赢家已注册，回收自己的进程
                    exit(Pid, kill),
                    ok
            end;
        _Pid ->
            ok
    end.

%% @doc 幂等拉起名为 imboy_cache 的 depcache 实例（挂在长驻 boot
%% coordinator 名下，VM 一次性无需回收）。WH-05（2026-10-02）：纯 HTTP 链
%% 套件（intbe02 / organization_directory 等 marker DB 型，不启动 imboy
%% app）里真 config_ds:set/get 会 call imboy_cache——app 未启动时该实例
%% 缺位，set_sign_key 等配置写入直接 noproc 崩溃（单跑 mobile_bootstrap
%% 902 / orgdir setup badmatch 实证）。app 已启动时 whereis 命中即 no-op，
%% 与 app 侧 sup 托管实例互不干扰。
ensure_cache() ->
    ok = ensure_boot_coordinator(),
    Ref = make_ref(),
    eunit_boot_coordinator ! {ensure_cache, self(), Ref},
    receive
        {Ref, ok} -> ok
    after 10000 -> ok
    end.

boot_coord_loop() ->
    %% A1c（CP-TD-A02）：trap_exit——do_ensure_cache 重建的 imboy_cache 挂在本
    %% 协程名下，cleanup_start_orphans 黑名单击杀幸存缓存时 EXIT(shutdown/killed)
    %% 会传染本协程（非 trap 即死），后续所有 eunit_setup 的 send 全部 badarg、
    %% 整段 app 套件连锁 cancel。trap 后 EXIT 信号降级为可丢弃消息。
    process_flag(trap_exit, true),
    boot_coord_loop_().
boot_coord_loop_() ->
    receive
        {boot, From, Ref} ->
            From ! {Ref, do_boot()},
            boot_coord_loop_();
        {ensure_cache, From, Ref} ->
            From ! {Ref, do_ensure_cache()},
            boot_coord_loop_();
        {'EXIT', _Pid, _Reason} ->
            %% 被杀链接子进程的 EXIT 残留，丢弃
            boot_coord_loop_();
        _ ->
            boot_coord_loop_()
    end.

do_ensure_cache() ->
    case ets:whereis('m:imboy_cache') of
        undefined ->
            %% 套件隔离治理自愈：imboy_cache:start_link 内部
            %% `_ = depcache:start_link(...)` 吞掉 {already_started} 且返回
            %% {ok, self()}，使 sup 记录的 child pid 失真——测试窗口中的
            %% imboy_cache/depcache meck 误杀实例后，sup 既感知不到也不重启，
            %% 命名表 'm:imboy_cache' 永久消失 → 所有缓存调用 badarg。
            %% 此处由长驻协调进程重建一个挂在自身上的实例恢复命名表。
            case whereis(imboy_cache) of
                undefined ->
                    ok;
                StalePid ->
                    try
                        gen_server:stop(StalePid, normal, 300)
                    catch
                        _:_ -> ok
                    end
            end,
            timer:sleep(30),
            _ = imboy_cache:start_link([{depcache_memory_max, 100}]),
            ok;
        _ ->
            ok
    end.

%% WH-04：boot 重试参数。常规失败最坏 4×(启动耗时+3s)≈20s，远小于 setup
%% 的 boot 接收超时。migration_dirty 属「可自愈型」失败单独给长预算：
%% 共享测试库会被并发会话/本套件的迁移churn测试（cs_pg_widget_tests
%% a01_roundtrip 对共享库跑 erlang_migrate:down 20+ 步 DDL 再 up，见其
%% 139-168 行）短暂置 dirty，churn 完成自动复清，窗口可达 60-120s；此间
%% 所有 app boot 在 imboy_migrate:maybe_migrate() 处中止（早于 TSID/syn
%% init，下游呈 TSID not_registered / syn badarg 误导形态——final5 全量
%% 实证 342 次失败）。长预算 25×3s≈75s+启动耗时 < setup 120s 超时，
%% 等 churn 自然让出；真·死 dirty（迁移被杀无人恢复）也只是更慢地失败
%% 且每次失败都有 logger 直落的可见日志。其余失败（eaddrinuse/配置错）
%% 保持短预算快速失败，不被单点故障拖慢整轮。
-define(BOOT_MAX_ATTEMPTS, 4).
-define(BOOT_MAX_ATTEMPTS_DIRTY, 25).
-define(BOOT_RETRY_SLEEP_MS, 3000).
-define(CACHE_READY_TIMEOUT_MS, 5000).

do_boot() ->
    case app_running(imboy) of
        true ->
            %% app 已在而 runtime 被清的残骸窗口：TSID 自家套件测后
            %% reset_for_test/0 清空 runtime，后续套件走本捷径无人补 init
            %% → 自该点起全量轨道所有 elib_tsid:generate 级联全灭（run#2
            %% 实证 61/64 失败同此单点；单套件复现全绿反证首启链路健康）。
            %% 兜底必须在 app 启动确认之后：首启分支由 guard publish 建立
            %% runtime（含 catalog 校验），setup 前抢跑 init 会扰乱 guard
            %% 前置状态（round2 实证 56 连发 catalog_changed 拒启）。
            %% 参数复刻 sup publish（imboy_sup:tsid_guard_config/0 默认
            %% 1/1/3）；V10 静态清单在 init 内全量注册，无 names 参数
            %% 会让按名 generate 的 ds 层（bot_ds:generate(user) 等）全灭。
            ok = ensure_tsid_runtime(),
            cache_ready_boot_state({app_already_started, imboy});
        false ->
            %% sync 禁编（主防线）：imboy.app applications 含 sync（DEPS +=
            %% sync），ensure_all_started 链式拉起 sync_scanner 后，其扫描链
            %% compare_beams（首跑 2s 定时）→ compare_src_files →
            %% process_queue 会在 imboy start/2 完成之前重编过期 beam 并
            %% code:purge 静默击杀在役 worker（probe4 铁证：Recompiled →
            %% 250ms 内 msg_store_worker whereis=undefined，无 crash 无
            %% terminate）。post-boot stop(sync) 必输赛跑（solo-mr5：编译在
            %% stop 前 85ms 已发生，即 boot 返回之前）。故在拉起 imboy 链
            %% 之前先预启动 sync 并立即 pause：paused=true 吸收全部扫描/
            %% 编译 cast（首编译最早 ~2s 后，pause 在 ~ms 内落地且早于一切
            %% 定时器首跑），后续 ensure_all_started(imboy) 对已启动的 sync
            %% 直接跳过。双保险见 eunit_setup 的 post-boot stop(sync)。
            _ =
                (case application:ensure_all_started(sync) of
                    {ok, _} ->
                        try
                            gen_server:cast(sync_scanner, pause)
                        catch
                            _:_ -> ok
                        end;
                    _ ->
                        ok
                end),
            cleanup_start_orphans(),
            %% 测试模式禁用 msg_store_worker 周期 tick（纯 kick 驱动）：
            %% worker 现已常驻（见 PERIODIC_WORKER_STOP_SPECS 注释），但其
            %% 每秒 tick 的异步 drain 会在其他套件的 meck 窗口内调用 elib_pg
            %% 池化版（mark_processed 走 query/2），污染全局调用计数类白盒
            %% 断言（adm_message_handler 审计 fails-closed 用例 R1B1 实证：
            %% num_calls(elib_pg, query, 2) 期望 0）。正常发送路径 stage 后
            %% enqueue 必发 kick，集成套件的真实异步转正不受影响；须在 app
            %% 启动前 set_env，worker init 读取后决定是否武装 tick 定时器。
            Tick = application:get_env(imboy, ct_store_tick_ms, 0),
            application:set_env(imboy, msg_store_worker_tick_ms, Tick),
            %% mock 轨道空 schema 免迁移启动：C10 起 ensure_table_exists 由
            %% 动态建表改为只读校验（生产 fail-fast 正确），但 eunit-local
            %% 全 mock 门（vanilla PG、AUTO_MIGRATE=false）会因此 boot 失败
            %% （adm_moment_handler_tests 实证 staging_schema_unavailable →
            %% eunit_app_boot_failed）。与 tick_ms 同款 test-env 让位。
            application:set_env(imboy, msg_store_staging_verify, false),
            %% A1c（CP-TD-A02）：上一次启动中途夭折会遗留 ranch 监听孤儿——
            %% 黑名单（按原子名 whereis）够不到 {ranch_listener_sup, Ref} 元组名
            %% sup，残留 19980/19970 绑定 → 重试恒 eaddrinuse（run14/16 实证
            %% 重试风暴 169 连发）。显式停监听后再重试。
            _ =
                (try
                    ranch:stop_listener(imboy_listener)
                catch
                    _:_ -> ok
                end),
            _ =
                (try
                    cowboy:stop_listener(imboy_listener)
                catch
                    _:_ -> ok
                end),
            _ =
                (try
                    ranch:stop_listener(imboy_listener_tls)
                catch
                    _:_ -> ok
                end),
            _ =
                (try
                    cowboy:stop_listener(imboy_listener_tls)
                catch
                    _:_ -> ok
                end),
            boot_attempt(?BOOT_MAX_ATTEMPTS)
    end.

%% WH-04：有界退避重试。Reason 含 migration_dirty 时升级为长预算
%%（?BOOT_MAX_ATTEMPTS_DIRTY），其余按 ?BOOT_MAX_ATTEMPTS 短预算。
boot_attempt(AttemptsLeft) ->
    boot_attempt(AttemptsLeft, 0).

boot_attempt(AttemptsLeft, _AttemptsDone) when AttemptsLeft =< 0 ->
    {error, max_boot_attempts};
boot_attempt(AttemptsLeft, AttemptsDone) ->
    case application:ensure_all_started(imboy) of
        {ok, _} ->
            quiesce_periodic_workers(),
            cache_ready_boot_state({app_started, imboy});
        {error, {already_started, imboy}} ->
            cache_ready_boot_state({app_already_started, imboy});
        {error, Reason} ->
            %% A1c：首次尝试若被 eunit 5s 测试超时打断（caller 被杀 → app
            %% master 中止），会留下 barrel 单例与 ranch listener 孤儿；清掉
            %% 后重试，避免一次超时毒化整轮。
            logger:error(
                "[eunit_boot_failed] attempts_left=~p reason=~120p",
                [AttemptsLeft, Reason]
            ),
            cleanup_start_orphans(),
            _ =
                (try
                    ranch:stop_listener(imboy_listener)
                catch
                    _:_ -> ok
                end),
            _ =
                (try
                    cowboy:stop_listener(imboy_listener)
                catch
                    _:_ -> ok
                end),
            _ =
                (try
                    ranch:stop_listener(imboy_listener_tls)
                catch
                    _:_ -> ok
                end),
            _ =
                (try
                    cowboy:stop_listener(imboy_listener_tls)
                catch
                    _:_ -> ok
                end),
            timer:sleep(?BOOT_RETRY_SLEEP_MS),
            Next = boot_retry_remaining(AttemptsLeft, AttemptsDone, Reason),
            boot_attempt(Next, AttemptsDone + 1)
    end.

%% Count all attempted starts, including those before the first dirty response.
%% Repeated dirty responses must not replenish the extended retry allowance.
boot_retry_remaining(AttemptsLeft, AttemptsDone, Reason) ->
    case is_migration_dirty(Reason) of
        true -> erlang:max(0, ?BOOT_MAX_ATTEMPTS_DIRTY - AttemptsDone - 1);
        false -> AttemptsLeft - 1
    end.

%% app 启动成功早于缓存异步发现完成；在安装全局 mock/失效缓存之前等真实屏障。
%% Application start precedes async discovery. Wait before mocks or invalidations run.
cache_ready_boot_state(State) ->
    Deadline = erlang:monotonic_time(millisecond) + ?CACHE_READY_TIMEOUT_MS,
    case wait_for_cache_ready(Deadline) of
        ok -> {ok, State};
        {error, _} = Error -> Error
    end.

wait_for_cache_ready(Deadline) ->
    case imboy_cache_sync:status() of
        ready ->
            ok;
        degraded ->
            {error, {cache_boot_not_ready, degraded}};
        Status ->
            Remaining = Deadline - erlang:monotonic_time(millisecond),
            case Remaining > 0 of
                true ->
                    timer:sleep(erlang:min(25, Remaining)),
                    wait_for_cache_ready(Deadline);
                false ->
                    {error, {cache_boot_not_ready, Status}}
            end
    end.

%% WH-04：识别可自愈的 migration_dirty 失败（ensure_all_started 的错误
%% 形状随 OTP 版本有 {imboy, {migration_dirty,_}} / 平铺等变体，按格式化
%% 串匹配最稳）。
is_migration_dirty(Reason) ->
    string:find(lists:flatten(io_lib:format("~0p", [Reason])), "migration_dirty") =/= nomatch.

app_running(App) ->
    lists:keymember(App, 1, application:which_applications()).

%% @doc 清理上次启动残骸（仅在 imboy 未运行时调用）。
%% 两类孤儿都会毒化后续所有 app 启动，必须先清：
%% ① barrel_mcp_registry / barrel_mcp_session 单例：mcp 测试 fixture 直接
%%    start_link 后随 fixture 正常退出——normal exit 信号被对端忽略，进程
%%    不死（套件隔离治理前的历史泄漏）；或 app 启动中途被杀泄漏。名字被占
%%    → 之后每次 imboy_sup child start 都 {already_started}。
%% ② ranch listener：启动中途被杀时已绑定 http_port，之后每次启动 eaddrinuse。
%% TSID 残骸兜底（语义见 do_boot 调用点注释）：仅在 app 已启动确认后调用。
%% runtime 缺失时按 sup publish 同款参数幂等补建（names 用全集，供 ds 层
%% 按名 generate；guard 已就绪的场合零开销跳过）。
ensure_tsid_runtime() ->
    %% 模块自愈（2026-10-01）：elib_tsid 全量中段被观测到整体卸载（meck
    %% purge 竞态，见 eunit_tsid_module_loaded/0 注释）——丢模块后本函数的
    %% readiness 直调自身就会 undef，必须先恢复模块。
    ensure_tsid_module_loaded(),
    case elib_tsid:readiness() of
        ready ->
            ok;
        not_initialized ->
            %% 参数复刻 sup publish（imboy_sup:tsid_init_config/0 默认
            %% 1/1/3）；V10 静态清单在 init 内全量注册，无 names 参数
            elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3});
        clock_unsafe ->
            %% 测试轨道自愈（2026-10-10 全量实证）：with_runtime_drift 注入
            %% 漂移后测试进程被 timetrap 击杀，after 还原不执行 → runtime
            %% offset 永久带毒 → readiness 恒 clock_unsafe，boot 协调者
            %% case_clause 崩溃后全部后续套件级联取消（本轮 10:47 首崩、
            %% 无统计跑满 2.5h）。固定 Offset 时钟的漂移不会自愈，测试轨道
            %% 直接重建干净 runtime；漂移测试本体已加 {timeout, 60} 防 5s
            %% 击杀，此处为纵深防御。
            elib_tsid:reset_for_test(),
            elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3})
    end.

%% elib_tsid 模块自愈：恢复被卸载的模块（ebin 在 code path 上，可重载）。
%% 背景（2026-10-01 run3/run4 全量实证）：elib_tsid 在模块序 ~82% 处整体
%% 不可调用（guard/测试进程均 `call to undefined function elib_tsid:*`，
%% 归因 meck(elib_tsid) 套件的 purge 竞态；当时未实测 code:which 读数），
%% 其后 guard 在 cursor_horizon/guarded_publish 处 undef → permanent 重启
%% 循环，每轮 boot_ready 持久化 fence=prev+1s 滚雪球出 20-36s 超前 floor，
%% 一次 publish 成功即把超前固化进 cursor → 23 个套件 capacity_exhausted
%% 级联。自愈在每次 do_boot/cleanup 时把模块从 ebin 重新加载，断掉链条
%% 第 1 环；guard 侧配套 init 前置检查 + cursor_horizon catch 兜底（不动
%% fence 单调协议）。
ensure_tsid_module_loaded() ->
    %% code:which/1 对「beam 在 path 但未加载/已 delete」都返回路径，拿它
    %% 探测缺失是死分支（undefined 永不出现）——直接无条件 ensure_loaded：
    %% 已加载零开销；真缺失（beam 不在/损坏）只记日志不崩，由调用点的
    %% fail-closed 语义接管。
    case code:ensure_loaded(elib_tsid) of
        {module, elib_tsid} ->
            ok;
        {error, Reason} ->
            logger:error("[eunit_runner] elib_tsid module reload failed: ~p", [Reason]),
            ok
    end.

cleanup_start_orphans() ->
    lists:foreach(
        fun(Name) ->
            case whereis(Name) of
                undefined ->
                    ok;
                Pid ->
                    exit(Pid, kill)
            end
        end,
        %% imboy 单例孤儿黑名单（覆盖 imboy_sup/imboy_plugin_sup/msg_store_sup
        %% 全部 {local} 注册的子进程）：app 死亡时这些 gen_server 可能经
        %% normal-exit 吞信号幸存（run #11 实测 imboy_ws_action_registry 幸存
        %% → 之后每次 boot 的 plugin_sup child 必 {already_started} → 级联）。
        %% 仅在 app 未运行时执行，杀掉的必然是幸存残骸而非在役实例。
        [
            ack_retry_cache,
            agent_payment_compensation_worker,
            agent_rate_limiter,
            ai_agent_runtime,
            barrel_mcp_registry,
            barrel_mcp_session,
            billing_invoice_worker,
            elib_metric,
            imboy_cache,
            imboy_cache_sync,
            imboy_domain_event,
            imboy_mcp_tools,
            imboy_plugin_loader,
            imboy_plugin_sup,
            imboy_router_registry,
            imboy_ws_action_registry,
            login_attempt_ds,
            msg_burn_logic,
            msg_store_ds,
            msg_store_sup,
            msg_store_worker,
            olm_otk_cleanup_worker,
            user_deletion_logic,
            user_server
        ]
    ),
    %% registry 的 ETS 表随属主进程消失；persistent_term 由其 terminate 清理，
    %% kill 路径不触发 terminate，这里兜底擦除。
    try
        persistent_term:erase(barrel_mcp_handlers)
    catch
        _:_ -> ok
    end,
    timer:sleep(20),
    try
        ranch:stop_listener(imboy_listener)
    catch
        _:_ -> ok
    end,
    try
        ranch:stop_listener(imboy_listener_tls)
    catch
        _:_ -> ok
    end,
    %% TSID F-12 残骸：前序套件（guard_tests 以 ?NODE=129 启停 guard）经
    %% guarded_publish 留下的 elib_tsid VM 级 persistent_term 状态，会让
    %% 本 VM 后续真实 app boot 的 guard publish 撞 already_initialized
    %% 红线 → app 启动失败级联 cancel（全量轨道顺序依赖性波动的根因）。
    %% 本函数仅在 imboy 未运行时被调用——此刻 reset 恰为安全窗口；
    %% 测试 seam 语义见 elib_tsid:reset_for_test/0 头注（F-12 冻结要求）。
    _ = elib_tsid:reset_for_test(),
    ok.

%% ===================================================================
%% 周期 worker 测试静默（CP-TD-01F 跨套件隔离）
%% ===================================================================
%% 问题（W3 全量两次实证）：imboy_sup 拉起的周期 worker 在全量 eunit 期间
%% 持续真实轮询 PG，与套件的 elib_pg meck 竞态：
%%   * msg_store_worker（1s tick staging 表）：meck 期间撞套件期望（收到
%%     mock_conn 参数）→ meck:unload 窗口 undef（'function not exported'
%%     {elib_pg,query,3}/{elib_pg,with_tx,1}）→ sup 反复重启风暴；
%%   * bot_webhook_delivery_worker（1s claim_due outbox）：[WH01] batch
%%     crash error:undef；
%%   * msg_burn / moderation_sweep / user_deletion / credential_retention /
%%     agent_payment_compensation 等周期 sweep 在 meck 窗口内打真库
%%     （pg_down / purge failed / release_failed），白占 pooler 名额
%%     （max_count=80 vs PG max_connections=100，并发套件高峰偶发
%%     econnrefused）。
%% 修法（仅测试基建）：app 首次启动成功后由本长驻协调进程串行
%% terminate_child 静默下列周期 worker。测试侧一律直调导出函数
%% （msg_store_worker:do_write / bot_webhook_delivery_worker:execute /
%% agent_payment_compensation_worker:process_once）或 whereis-undefined
%% 时自建受控实例（user_deletion_logic / msg_burn_logic 套件为该写法），
%% 均不依赖常驻实例；套件自身的让位/自建实例不经 sup 注册，不受影响。
%% terminate_child 为显式管理操作，permanent child 不会因此自动重启；
%% app_already_started 分支不重复执行，不干扰运行中的套件状态。
-define(PERIODIC_WORKER_STOP_SPECS, [
    %% 每秒真实轮询型（W3 全量 CRASH 主角）。msg_store_worker 已移出本名单
    %% （2026-09-29 probe6 铁证）：worker 本体健康——探针 VM boot 后 1s tick
    %% 即清空 36 行 staging 积压（pending 36→0, processed 36）；而集成套件
    %% （msg_reaction 等 c2c/c2g_message_not_ready 9 败）stage 后轮询等真实
    %% 异步转正，依赖常驻 worker。历史上它是"W3 全量 CRASH 主角"，但该不稳
    %% 的真实根因已被本轮修复消除：sync 热重载 code:purge 静默杀 worker
    %% （do_boot 现预启动+pause+post stop 三重禁编）与双库分裂（补缺不覆写）。
    %% claim 设计本身并发安全（FOR UPDATE SKIP LOCKED + 30s 租约 + 退避重试）。
    {imboy_sup, bot_webhook_delivery_worker},
    %% 周期 sweep / 清理 / 补偿型（meck 窗口内真库错误 + 池名额占用）
    {imboy_sup, msg_burn_logic},
    {imboy_sup, moderation_sweep_logic},
    {imboy_sup, user_deletion_logic},
    {imboy_sup, credential_retention_worker},
    {imboy_sup, agent_payment_compensation_worker},
    %% LEE-5：QR 过期会话清扫（5min 周期真 DELETE qr_login_session）——
    %% 常驻实例会干扰 repo 套件 delete_expired 的精确计数断言，且
    %% qr_login_cleanup_worker_tests 的 start_link 唯一名用例在全量跑
    %% 必撞 sup 已注册实例；静默后两者均直调/自建，不受影响。
    {imboy_sup, qr_login_cleanup_worker},
    %% Group parent authority recovery polls msg_journal_c2g_parent_authority_intent
    %% through elib_pg; an unrelated suite's meck window would poison its query.
    {imboy_sup, group_parent_authority_recovery}
]).

quiesce_periodic_workers() ->
    lists:foreach(
        fun({Sup, Id}) ->
            _ =
                try
                    supervisor:terminate_child(Sup, Id)
                catch
                    _:_ -> ok
                end,
            ok
        end,
        ?PERIODIC_WORKER_STOP_SPECS
    ).

%% @doc 清理资源
%% @param State setup 返回的状态
%% 套件隔离治理：app 在全量跑期间常驻，不再逐模块 stop/start。
%% 逐模块启停（数百次/全量）会撞启动竞态：barrel_mcp_registry 单例
%% {already_started} 使 imboy 拒绝启动、连接池反复重建、syn 集群表重置，
%% 之后所有模块连锁 noproc/{503,数据库忙}。各模块的 env/meck 隔离
%% 仍由各自 setup/after 负责，应用级状态由 imboy_app 的 test 分支保证。
eunit_cleanup({app_started, imboy}) ->
    ok;
eunit_cleanup({app_already_started, imboy}) ->
    ok;
eunit_cleanup({app_not_started, test_continues}) ->
    % 应用没有启动，不需要清理
    ok;
eunit_cleanup(_State) ->
    ok.

%% @doc 确保 imboy app（及其 sup 持有的命名 gen_server：barrel_mcp_*、
%% imboy_router_registry、imboy_ws_action_registry 等）可用，返回实例 pid。
%% 测试进程绝不能对这些 app 级命名服务自行 start_link：链接父进程（eunit
%% fixture）正常退出时 normal 信号杀不死未 trap_exit 的 gen_server，僵尸
%% 持名后 imboy app 每次启动都在 sup 失败，半启动/拆除循环直至
%% "Too many processes"（CI-00 run5 全量翻车根因）。
ensure_named_server(Mod) when is_atom(Mod) ->
    _ = eunit_setup(),
    case erlang:whereis(Mod) of
        Pid when is_pid(Pid) -> {ok, Pid};
        undefined -> {error, {not_started, Mod}}
    end.

%% @doc 尝试建立数据库连接
%% @return {ok, Conn} | {error, Reason}
eunit_try_db() ->
    eunit_try_db(30).

eunit_try_db(0) ->
    {error, no_connection};
eunit_try_db(AttemptsLeft) ->
    Driver = test_sql_driver(),
    try pooler:take_member(Driver, 100) of
        Pid when is_pid(Pid) ->
            {ok, Driver, Pid};
        error_no_members ->
            timer:sleep(100),
            case AttemptsLeft of
                1 -> {error, no_members};
                _ -> eunit_try_db(AttemptsLeft - 1)
            end
    catch
        exit:{noproc, _} ->
            %% 池注册缺失自愈（2026-10-01 CS 全组 no_pool 级联根治）：
            %% intbe02/organization_directory 两个 support 的 release_pool/0
            %% teardown 只 rm_pool(pgsql) 不重建——api 链最后一个套件结束后
            %% 共享 pgsql 池永久缺失，其后的 features/customer_service 全组
            %% take_member noproc → suite setup erlang:error → cancelled，
            %% erlang.mk eunit 以 halt(2) 收场（用户视角即 make eunit 报错）。
            %% 此处按 pg_conf 重建默认池后重试；重建失败维持原 no_pool 语义。
            _ = ensure_default_pool(),
            timer:sleep(100),
            case AttemptsLeft of
                1 -> {error, no_pool};
                _ -> eunit_try_db(AttemptsLeft - 1)
            end;
        _:_ ->
            timer:sleep(100),
            case AttemptsLeft of
                1 -> {error, no_connection};
                _ -> eunit_try_db(AttemptsLeft - 1)
            end
    end.

%% @doc 启动应用并尝试连接数据库
%% @return {ok, Conn} | {error, Reason}
eunit_setup_with_db() ->
    SetupState = eunit_setup(),
    case eunit_try_db() of
        {ok, Driver, ConnPid} ->
            persistent_term:put({?MODULE, db_conn, ConnPid}, {Driver, SetupState}),
            {ok, ConnPid};
        {error, Reason} ->
            eunit_cleanup(SetupState),
            {error, Reason}
    end.

%%%===================================================================
%% @doc 夹具隔离（full199 修复轮）：暂停全量 VM 中常驻的后台 DB 子系统。
%%
%% eunit_setup boot 的 imboy_app 是 VM 单例且跨模块常驻，msg_store_worker /
%% msg_store_ds / msg_journal_projector 会按固定节奏对默认池轮询/重试。全量
%% 形态下默认池背后有上千模块留下的待重试行（full198 全程可见
%% journal_tenant_unavailable 重试），而许多 pg 套件用模块级 meck 把
%% elib_pg 的池化入口重定向到自己的测试事务 Conn——meck 是全 VM 全局的，
%% 后台进程的轮询调用同样被劫持到测试 Conn 上：轻则把错误语句插进测试
%% 事务（fts_group_discover 25P02：事务内 INSERT 成功后下一条 SELECT 命中
%% 25P02，说明 INSERT 与 SELECT 之间有第三方语句在同连接上失败）、重则扰动
%% 拿锁/捕获窗口（group_invite wait_group_lock 观察到瞬态阻塞态、
%% push_token wire 捕获超时）。
%%
%% quiesce_background/0 在套件/用例窗口内按 child id 暂停这三个 supervised
%% 后台子进程；restore_background/1 在收尾原样复活（子进程均 supervisor
%% permanent，restart_child 后自愈续跑）。只摘环境噪声：不改任何断言、
%% 不放宽任何超时、不引入重试。
quiesce_background() ->
    Targets = [
        {msg_store_sup, msg_store_worker},
        {msg_store_sup, msg_store_ds},
        {imboy_sup, msg_journal_projector}
    ],
    lists:filtermap(
        fun({Sup, Id}) ->
            case whereis(Id) of
                undefined ->
                    %% 单模块干净 VM 没有 app 单例：无需隔离。
                    false;
                _ ->
                    case supervisor:terminate_child(Sup, Id) of
                        ok ->
                            {true, {Sup, Id}};
                        {error, Reason} ->
                            %% 摘不下就不摘（保持原状继续套件），但把异常留在
                            %% 日志里——不因环境隔离失败而制造新失败形态。
                            io:format(
                                user, "QUIESCE_SKIP sup=~p id=~p reason=~p~n",
                                [Sup, Id, Reason]
                            ),
                            false
                    end
            end
        end,
        Targets
    ).

%% @doc 见 quiesce_background/0：窗口收尾原样复活被暂停的后台子进程。
restore_background(Stopped) ->
    lists:foreach(
        fun({Sup, Id}) ->
            case whereis(Id) of
                %% 窗口内被他人复活/从未停过：原样保留。
                undefined ->
                    case restart_background_child(Sup, Id, 3) of
                        ok ->
                            ok;
                        {error, Reason} ->
                            %% 复活失败不得改写本套件测试结果（after 阶段 crash
                            %% 会掩盖原结果），但必须大声留痕：后续套件依赖这些
                            %% 常驻子系统。
                            io:format(
                                user, "RESTORE_FAILED sup=~p id=~p reason=~p~n",
                                [Sup, Id, Reason]
                            )
                    end;
                _ ->
                    ok
            end
        end,
        Stopped
    ).

restart_background_child(_Sup, _Id, 0) ->
    {error, restart_exhausted};
restart_background_child(Sup, Id, N) ->
    %% supervisor:restart_child 成功返回 ok 或 {ok, Pid}（OTP 两态都算成功）。
    case supervisor:restart_child(Sup, Id) of
        ok ->
            ok;
        {ok, _Pid} ->
            ok;
        {error, _Reason} ->
            timer:sleep(200),
            restart_background_child(Sup, Id, N - 1)
    end.

%% @doc 归还测试数据库连接并清理应用状态
eunit_cleanup_db(ConnPid) when is_pid(ConnPid) ->
    %% TSID 模块自愈：undef 崩溃循环可能在本套件运行中途开始（app 常驻、
    %% 下一次 do_boot 前不再走 boot 序列）——cleanup 时恢复模块，保证
    %% 下个套件 boot 的 guard start 不再撞 undef（详见
    %% ensure_tsid_module_loaded/0 注释）。
    ensure_tsid_module_loaded(),
    Key = {?MODULE, db_conn, ConnPid},
    case persistent_term:get(Key, undefined) of
        {Driver, SetupState} ->
            persistent_term:erase(Key),
            _ =
                try
                    pooler:return_member(Driver, ConnPid, ok)
                catch
                    _:_ -> ok
                end,
            eunit_cleanup(SetupState);
        undefined ->
            ok
    end;
eunit_cleanup_db(_) ->
    %% 无连接路径（setup 阶段即失败的套件）同样自愈：undef 崩溃循环可能在
    %% 本套件运行中途开始，任何 cleanup 时机都是恢复窗口（见
    %% ensure_tsid_module_loaded/0 注释）。
    ensure_tsid_module_loaded(),
    ok.

%% @doc 启动应用，如果数据库不可用则返回 skip
%% @return ok | {skip, Reason}
eunit_setup_db_or_skip() ->
    case eunit_setup_with_db() of
        {ok, _Conn} -> ok;
        {error, Reason} -> {skip, "Database connection not available", Reason}
    end.

%% Each BEAM gets a fresh Journal directory; reusing only os:getpid() can
%% collide with a stale /tmp directory after PID reuse and fail startup with
%% ra_member_config_mismatch.
journal_test_data_dir() ->
    Key = {?MODULE, journal_test_data_dir},
    case persistent_term:get(Key, undefined) of
        Dir when is_list(Dir) ->
            Dir;
        undefined ->
            Suffix = lists:flatten([
                os:getpid(),
                "-",
                integer_to_list(os:system_time(microsecond)),
                "-",
                integer_to_list(erlang:phash2(make_ref()))
            ]),
            Dir = filename:join("/tmp", "imboy-journal-eunit-" ++ Suffix),
            persistent_term:put(Key, Dir),
            Dir
    end.

load_test_config() ->
    ConfigPath = test_config_path(),
    case file:consult(ConfigPath) of
        {ok, [ConfigList]} when is_list(ConfigList) ->
            load_config_entries(ConfigList);
        {ok, ConfigList} when is_list(ConfigList) ->
            load_config_entries(ConfigList);
        {error, Reason} ->
            io:format("Warning: Failed to load config ~p: ~p~n", [ConfigPath, Reason])
    end.

%% 补缺不覆写：-config（eunit-local 的 sys.eunit-relay，或 CI 物化口径）先于本函数
%% 加载并提供全套 env；此处再无条件 set_env 会用 config/sys.config（example 物化）
%% 的库指向覆盖它，造成「池化连接（app 启动时 env）与测试体连接（覆盖后 env）
%% 指向不同数据库」——实证（2026-09-29）：sys.local 指向 imboy_test_v1，覆盖后
%% 测试写 staging 进 imboy_v1，而 msg_store_worker 的池仍在 imboy_test_v1 claim
%% （恒空）→ staging 16932 行 0 转运 → 全部消息等待型集成测试
%% c2c/c2g_message_not_ready。改为仅补 undefined 键：有 -config 时保持其口径
%% （写/读同库），无 -config 裸跑时 fallback 加载语义不变。
load_config_entries(ConfigList) ->
    lists:foreach(
        fun
            ({App, Env}) when is_atom(App) andalso is_list(Env) ->
                lists:foreach(
                    fun({Key, Value}) ->
                        case application:get_env(App, Key) of
                            undefined ->
                                application:set_env(App, Key, Value);
                            {ok, _} ->
                                ok
                        end
                    end,
                    Env
                );
            (_) ->
                ok
        end,
        ConfigList
    ).

test_config_path() ->
    case os:getenv("IMBOY_TEST_CONFIG") of
        false ->
            filename:join([project_root_dir(), "config", "sys.config"]);
        "" ->
            filename:join([project_root_dir(), "config", "sys.config"]);
        Path ->
            filename:absname(Path)
    end.

%% LEE-5 uses an explicitly enabled dependency guard with a disposable, enlarged
%% PostgreSQL pool. Production does not start this optional guard implicitly;
%% the acceptance VM must start it before app workers and test calls use elib_pg.
ensure_lee5_dependency_guard_ready() ->
    case os:getenv("LEE5_ACCEPTANCE") of
        "1" ->
            maybe_start_lee5_dependency_guard(),
            case ets:lookup(imboy_dependency_guard, pgsql) of
                [{pgsql, _Policy}] -> ok;
                _ -> error(lee5_dependency_guard_not_ready)
            end;
        _ ->
            ok
    end.

maybe_start_lee5_dependency_guard() ->
    case {os:getenv("LEE5_ACCEPTANCE"), application:get_env(imboy, dependency_guards, false)} of
        {"1", Policies} when is_map(Policies) ->
            %% The LEE-5 suite injects deliberate PG failures but verifies row-lock
            %% arbitration, not circuit-breaker behavior. Disable only this fixture's
            %% fuse so one failure-injection case cannot poison later cases in the VM.
            #{pgsql := PgPolicy} = Policies,
            TestPolicies = Policies#{pgsql := PgPolicy#{circuit => false}},
            ok = application:set_env(imboy, dependency_guards, TestPolicies),
            {ok, _} = application:ensure_all_started(fuse),
            case whereis(imboy_dependency_guard) of
                undefined ->
                    {ok, Guard} = imboy_dependency_guard:start_link(),
                    unlink(Guard),
                    ok;
                _Pid ->
                    ok
            end;
        _ ->
            ok
    end.

%% ===================================================================
%% 测试池容量下限（CP-TD-01F 跨套件隔离）
%% ===================================================================
%% pooler:take_member/1（elib_pg:with_conn 所用）在无空闲成员时立即返回
%% error_no_members——该 API 形态（Timeout=0）不入等待队列、不触发扩容，
%% 池成员数永远停留在建池时的 init_count。配置漂移/污染路径会把 init_count
%% 压回个位数（cs_preflight_facts_pg_tests:ensure_test_pg_conf 的
%% set_env(imboy, pg_conf, #{init_count => 5, max_count => 40, ...}) 无条件
%% 覆写且不恢复），重并发用例（agent_task 32 worker 等）在共享的小池上
%% 集中 no_connection（W3/CP12 全量三轮实证）。
%% 此处在 app 启动前把测试池容量钉到下限之上：只影响本测试节点的基础
%% 设备就绪度，不改变任何业务语义与断言。
-define(MIN_POOL_INIT_COUNT, 40).

enforce_pool_capacity() ->
    case application:get_env(imboy, pg_conf) of
        {ok, PgConf} when is_map(PgConf) ->
            case capacity_ok(PgConf) of
                true ->
                    realign_default_pool(PgConf);
                false ->
                    %% 夹具可能把 pg_conf 恢复成仅含连接键/自管池指向的形态
                    %% 且 teardown 未还原（cs_quick_reply、owned fixture 等
                    %% 同族）——先恢复本 VM boot 时的 -config 基线再钉容量，
                    %% 泄漏形态不再污染下游全部套件（full-20261104T044151Z
                    %% group_2 badkey 148 根、group_3 no_connection 实证）。
                    Repaired = ensure_capacity(baseline_pg_conf(PgConf)),
                    application:set_env(imboy, pg_conf, Repaired),
                    realign_default_pool(Repaired)
            end;
        _ ->
            ok
    end.

%% boot 时（load_test_config 之后、任何夹具动手之前）的 -config 口径快照。
snapshot_pg_conf_baseline() ->
    case application:get_env(imboy, pg_conf) of
        {ok, Conf} when is_map(Conf) ->
            case maps:size(Conf) > 1 of
                true -> persistent_term:put({?MODULE, pg_conf_baseline}, Conf);
                false -> ok
            end;
        _ ->
            ok
    end.

%% 形态完整且容量达下限才算 OK；缺任一容量键都触发基线自愈。
capacity_ok(#{init_count := IC, max_count := MC}) when is_integer(IC), is_integer(MC) ->
    IC >= ?MIN_POOL_INIT_COUNT;
capacity_ok(_) ->
    false.

%% 基线不可用时退回现值（=> 补默认容量，78ef5987b 语义延续）。
baseline_pg_conf(PgConf) ->
    case persistent_term:get({?MODULE, pg_conf_baseline}, undefined) of
        Conf when is_map(Conf) ->
            case maps:size(Conf) > 1 of
                true -> Conf;
                false -> PgConf
            end;
        _ ->
            PgConf
    end.

ensure_capacity(PgConf) ->
    Max = maps:get(max_count, PgConf, 0),
    NewMax = erlang:max(Max, ?MIN_POOL_INIT_COUNT + 8),
    PgConf#{init_count => ?MIN_POOL_INIT_COUNT, max_count => NewMax}.

%% 容量代际对齐（rv4 full-20261030T225326Z 根A snapshot_default_pool L318
%% 第三形态实证，group-20261031T015444Z 复现：conf_init=40 vs dump_init=5，
%% 连接参数与 start_mfa 完全同代）：默认池可能由前序套件的恢复路径
%% （intbe02/organization_directory restore 的 absent 分支、eunit_try_db
%% 自愈）按**钉容量之前**的 env（init_count=5）建出；随后本函数把 env 钉成
%% init_count=40，而 imboy_sup boot 对已存在池的 pooler:new_pool 是 no-op
%% ——env(40) 与池(5) 永久失配，下一个形状快照校验即 badmatch。此处发现
%% 池容量与钉后 env 不一致时 rm+按当前 env 重建（与 ensure_default_pool
%% 同语义）。name/start_mfa/连接参数**不在此判定**——跨套件配置漂移仍由
%% 各 fixture 快照逐字段把关，此处只收敛本函数自己制造的容量代际差。
realign_default_pool(PgConf) ->
    case whereis(pgsql) of
        undefined ->
            ok;
        Pid ->
            case catch gen_server:call(Pid, dump_pool, 5000) of
                #{init_count := IC, max_count := MC} when is_integer(IC), is_integer(MC) ->
                    case
                        IC =:= maps:get(init_count, PgConf, IC) andalso
                            MC =:= maps:get(max_count, PgConf, MC)
                    of
                        true ->
                            ok;
                        false ->
                            _ = ensure_default_pool(),
                            ok
                    end;
                _ ->
                    ok
            end
    end.

%% @doc 按当前 pg_conf 重建默认共享池（pgsql）。
%% 供 eunit_try_db 的 noproc 自愈与 api 链 support 的 release_pool/0
%% teardown 复用；pg_conf 已由 enforce_pool_capacity 钉过容量下限，
%% 直接透传 pooler:new_pool（name/start_mfa/init_count/max_count 齐备）。
%% pg_conf 缺位或建池失败返回 error，由调用方决定降级语义。
ensure_default_pool() ->
    _ = application:ensure_all_started(pooler),
    try
        pooler:rm_pool(pgsql)
    catch
        _:_ -> ok
    end,
    case application:get_env(imboy, pg_conf) of
        {ok, #{start_mfa := _MFA} = Conf} when is_map(Conf) ->
            case pooler:new_pool(Conf#{name => pgsql}) of
                {ok, _} -> ok;
                _ -> error
            end;
        _ ->
            error
    end.

%% @doc limiter-v1 L3 owner 就绪（rv7 全量 94 红实证的另一半）：独立 HTTP
%% 链夹具（intbe02/orgdir/org-invite/oa-workbench 同款）不起 imboy app，
%% throttle_middleware 未认证分支委托的 login_attempt_ds 缺席时 admit 恒
%% unavailable → 503——历史上只在「同 VM 先行 app boot 残留 DS」时侥幸
%% 通过，与根调度顺序耦合。缺席才就地补齐：start_link + set_ip_rates +
%% activate_empty（空态批准与 imboy_rate_limit:maybe_activate_limiter 同一 seam，
%% 本模块 eunit_setup 已置 limiter_allow_empty_start=true）；已存在则原样
%% 复用（含 degraded 等真实状态，不掩盖）。RatesOverride 按 scope 覆写
%% 默认三联（夹具放大配额防自限流），其余键保持生产默认。
-spec ensure_limiter_ip_authority(#{atom() => {pos_integer(), pos_integer()}}) -> ok.
ensure_limiter_ip_authority(RatesOverride) ->
    case whereis(login_attempt_ds) of
        undefined ->
            Rates = maps:merge(
                #{
                    passport_per_ip => {10, 60000},
                    api_per_ip => {60, 60000},
                    oidc_request => {100, 3600000}
                },
                RatesOverride
            ),
            {ok, Owner} = login_attempt_ds:start_link(),
            try
                ok = login_attempt_ds:set_ip_rates(Rates),
                ok = login_attempt_ds:activate_empty(Owner),
                %% unlink：owner 与调用套件进程解耦，跨套件存活（与
                %% intbe02_http_support:ensure_limiter_owner 同语义）；无监督
                %% 直启（imboy app 未 boot 时没有 imboy_sup 可挂）。
                unlink(Owner),
                ok
            catch
                %% start_link 成功但后续失败：无监督 owner 若不自停会带着
                %% 注册名泄漏到后续根（intbe02 同款防线）。
                Class:Reason:Stack ->
                    case whereis(login_attempt_ds) of
                        undefined -> ok;
                        Leaked -> catch gen_server:stop(Leaked)
                    end,
                    erlang:raise(Class, Reason, Stack)
            end;
        _ ->
            ok
    end.

test_http_port() ->
    case os:getenv("TEST_HTTP_PORT") of
        false ->
            19800;
        "" ->
            19800;
        Value ->
            try list_to_integer(Value) of
                Port -> Port
            catch
                _:_ -> 19800
            end
    end.

test_sql_driver() ->
    case application:get_env(imboy, sql_driver) of
        {ok, Driver} when is_atom(Driver) ->
            Driver;
        _ ->
            pgsql
    end.

project_root_dir() ->
    project_root_dir(".").

project_root_dir(StartDir) ->
    find_project_root(filename:absname(StartDir), 10).

find_project_root(Dir, 0) ->
    Dir;
find_project_root(Dir, N) ->
    %% sys.config 是可选本地配置，不能用其存在性跨越 worktree 边界找主仓。
    AppPath = filename:join([Dir, "src", "imboy_app.erl"]),
    MakefilePath = filename:join([Dir, "Makefile"]),
    case filelib:is_regular(AppPath) andalso filelib:is_regular(MakefilePath) of
        true ->
            Dir;
        false ->
            Parent = filename:dirname(Dir),
            case Parent =:= Dir of
                true ->
                    Dir;
                false ->
                    find_project_root(Parent, N - 1)
            end
    end.
