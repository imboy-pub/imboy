%% IMBOY_ERLANG_QUALITY P1-10/P1-12：分片全量执行器（纯 OTP）。
%% 从真实 U（EUNIT_MODS 规则重算：src 模块 + 非伴随 test 模块）构造 roots，
%% 以模块原子为根（EUnit 自动带入 M_tests 伴随），按 LPT 分到有界 peer 组，
%% 每组一 VM 顺序执行，结果按根落盘。独占根（Excl 清单）作为 U 成员单列。
-module(imboy_quality_full).
-include_lib("kernel/include/file.hrl").
-export([
    inventory/1,
    code_paths/1,
    summarize/2,
    combine_cleanup/2,
    finalize_run/4,
    finalize_run/5,
    fallback_config_cleanup/0,
    write_terminal_result/2,
    ensure_lib_alias/1,
    maybe_remove_lib_alias/2,
    maybe_remove_lib_alias/3,
    run/3,
    root_identity_set/1,
    observed_leaf_manifest/3,
    compare_leaf_manifests/2,
    excluded/0,
    long_root_hints/0, long_root_hints/1,
    audio_window/1,
    run_group_rotating/6,
    ordered_affinity/0,
    apply_ordered_affinity/2
]).

-define(EXCL, [
    elib_tsid,
    agent_grant_pg,
    agent_run_pg,
    agent_grant_pg_tests,
    agent_recovery_pg_tests,
    agent_run_pg_tests,
    agent_tool_authorizer_pg_tests,
    cs_pg_widget,
    healthz_handler,
    imboy_real_lifecycle_tests,
    enterprise_directory_sync_pg_tests,
    talk_record_parent_fixture,
    adm_organization_create_tests,
    adm_organization_handler,
    enterprise_channel_message_v323_pg_tests,
    adm_owner_activation_tests,
    attach_direct_bind_tests,
    push_token_contract_pg_tests,
    cs_seat_console_pg_tests,
    imboy_hird_acceptance_tests,
    imboy_hird_replay_offline_tests,
    agent_hird_mini_spike_tests,
    imboy_hird_p1_auth_tool_tests,
    imboy_hird_gates_tests,
    imboy_hird_p2_replay_tests,
    imboy_hird_p3_compare_tests,
    talk_record_cleanup_retry_pg_checks,
    talk_record_delete_tests,
    attachment_lifecycle_v5_w403_gateway_protocol_tests,
    attachment_lifecycle_v5_w403_driver_matrix_tests,
    attachment_lifecycle_v5_confirm_pg_tests,
    attachment_ordinary_http_protocol_tests,
    eb_asset_frozen_storage_protocol_tests,
    enterprise_asset_driver_pg_tests,
    attachment_pending_location_pg_tests,
    message_result_pg_tests,
    group_schedule_remind_pg_tests,
    %% 顺序依赖根（opt-run5~8 实证：独立执行即过，共享 VM/库中被前序根污染——
    %% throttle 的 limiter 迁移态、oa_direct 的 intbe02 默认池快照前置）。
    %% EUNIT_120S §3.2：全局状态敏感的根在独立 VM 串行；各自 fresh VM + fresh 克隆库。
    throttle_middleware,
    oa_direct_cloud_retention_pg_tests,
    %% 2026-10-29 二分实证：与 intbe02 快照根（workspace_unread / enterprise_internal_wiring）
    %% 同 VM 共跑时，后两者 setup 的 snapshot_default_pool 断言（池状态 vs imboy.pg_conf env）
    %% badmatch 2/2 复现，异 VM 不复现；本根自身 mock 大量全局模块。同 §3.2：全局状态
    %% 敏感根独立 VM 串行。
    adm_group_handler,
    %% 2026-10-30 二分实证（probe2 库 seq 审计）：与 msg_expire_read_filter_pg_tests
    %% 共享 UID 对 920001/920002；后者直插 msg_c2c 残留（tzd01x_% 行，conv_seq 1..3）
    %% 抬高 observed_head，本根 r02 断言 accept=1 实测得 4。字母序同库必复发；
    %% 独占车道专属克隆库无残留，断言恢复成立。
    msg_safe_boundary_pg_tests,
    %% 2026-11-09 attempt13 全量红根接入（均已在独占车道单根复绿）：
    %% - cs_first_reply_pg_tests / login_security_logic：普通分片共享克隆库残留致
    %%   42501(trg_enterprise_message_purge_guard) 与 2 cancel；独立克隆库无残留。
    %% - talk_record_assembly_relay_tests：普通 VM 内 owned 夹具 summary 不完整，
    %%   独占 fresh VM 下 pass=1。
    cs_first_reply_pg_tests,
    login_security_logic,
    talk_record_assembly_relay_tests,
    %% 2026-10-30 att-v5 集成接入：与 imboy_quality_env ?W403_ROOTS 同名追加
    %% （EXCL 缺→落普通车道拿不到 W403/garage 资源 env；清单缺→env overlay 为空
    %% 且回退共享库，均静默错配）。含 W6-01 W2/W3/W4 电池、w403_storage/
    %% w401_rollback（garage no_go）与 V5 marker provision 面 7 根。
    attachment_lifecycle_v5_w601_w2_confirm_tests,
    %% 2026-11-09 attempt13 红根：W2 confirm 的两个变体同样依赖 W403 HTTP 夹具，
    %% meck 缝已按 C10 字节链补齐（?FW register/put/upload_put），本车道复绿。
    attachment_lifecycle_v5_w601_w2_confirm_sequence_tests,
    attachment_lifecycle_v5_w601_w2_resume_surface_tests,
    attachment_lifecycle_v5_w601_w2_pending_tests,
    attachment_lifecycle_v5_w601_w2_upload_tests,
    attachment_lifecycle_v5_w601_w3_bind_tests,
    attachment_lifecycle_v5_w601_w3_hold_tests,
    attachment_lifecycle_v5_w601_w3_race_tests,
    attachment_lifecycle_v5_w601_w4_activation_tests,
    attachment_lifecycle_v5_w601_w4_hold_tests,
    attachment_lifecycle_v5_w601_w4_intent_tests,
    attachment_lifecycle_v5_w601_w4_purged_tests,
    attachment_lifecycle_v5_w601_w4_queue_tests,
    attachment_lifecycle_v5_w601_w4_race_tests,
    attachment_lifecycle_v5_w601_w4_worker_tests,
    attachment_lifecycle_v5_w403_storage_tests,
    attachment_lifecycle_v5_w401_rollback_tests,
    attachment_lifecycle_v5_w401_entrypoints_tests,
    attachment_lifecycle_v5_w402_purged_recovery_tests,
    attachment_lifecycle_v5_w402_worker_tests,
    attachment_lifecycle_v5_w403_predecessor_tests,
    attachment_lifecycle_v5_hold_protocol_tests,
    attachment_lifecycle_v5_pg_tests,
    attachment_lifecycle_v5_w404_activation_tests,
    %% 2026-10-31 textguard 三根接入（att-v5 同口径）：isolated_pg_fixture 车道需要
    %% TG16/TG19/TG20/TEXTGUARD_* 专属资源 env（marker 服务器连接、密钥文件、schema
    %% 子集、服务二进制、每根独立 evidence 目录）；普通车道无 per-root env overlay，
    %% 不注入即 setup fail-closed（textguard_missing_env → cancel，2026-10-30 两轮
    %% full/group 实证）。exclusive_env_fn 按 root 注入后根照常在独占车道真实执行，
    %% 失败归 exclusive_failed_roots——根集合与 roots_total 不变，不缩分母。
    textguard_business_tests,
    textguard_integration_tests,
    textguard_shadow_tests,
    %% 2026-10-31 textguard_export 接入（同上口径的第四根）：src/moderation/
    %% textguard_export.erl 的 src 伴随根，inventory/1 下根名不带 _tests（Companions
    %% 剔除 test/lib/textguard_export_tests.erl，保留 src 根）——与三根的 _tests
    %% 形态不同，EXCL/TEXTGUARD_ROOTS 必须用同名 `textguard_export`。full 轮
    %% rv4（full-20261030T225326Z）实证普通车道共 VM 失败：isolated 内部 8 pass
    %% 2 cancel（第 9、10 case），机制为长跑共享 VM 对本地 PG 的新建 TCP 连接被
    %% macOS Docker 端口转发层瞬态 econnrefused（inttest_marker_db A1c 口径）——
    %% 并发快照用例的 writer 经 safe_connect 直连不重试，连接失败 → writer
    %% badmatch 死亡 → spawn_link EXIT 杀死 eunit Runner → 该 case 及后续 case
    %% cancel（单跑 fresh VM 十 case 全过，evidence/group-20261031T002355Z）。
    %% 独占车道 fresh VM 消除瞬态窗口；资源面按根差异化（env.erl textguard/4）。
    textguard_export,
    %% 2026-11-13 textguard_publisher 接入（export 同口径第五根）：src/moderation/
    %% textguard_publisher.erl 的 src 伴随根，inventory/1 下根名不带 _tests。
    %% 资源面与 textguard_export 完全一致（test/lib/textguard_publisher_tests.erl
    %% pg_only_setup → textguard_export_tests:owned_pg_setup → TG16 marker 一次性库，
    %% 不消费 TG19/TG20/TEXTGUARD_*/服务二进制）。门十七实证未登记时落普通车道：
    %% TG16_* 无 overlay + pg_conf 无 password fallback → isolated cancel
    %% （textguard_publisher_tests:publisher_fixture）；门十八 fallback 生效后可跑但
    %% 仍受 53300 容量牵连。EXCL 登记后照常在独占车道真实执行（根集合/roots_total
    %% 不变，不缩分母），失败归 exclusive_failed_roots。

    textguard_publisher
]).

%% 已知与 peer 宿主不兼容的根：直接走独立非 peer VM（imboy_quality_runner:run_standalone）。
%% isolated_pg_fixture(_tests) 在 worker peer VM 内 meck(peer) 会关停宿主 VM（opt-run5
%% 实证；2026-10-31 诊断复现：run_group_in_worker 单根 360-395ms 内 peer 控制进程终止、
%% worker_crashed）。legacy 全量在非 peer 顶层 VM 执行同一用例（EUnit 伴随语义：
%% eunit:test(isolated_pg_fixture) 自动附带 isolated_pg_fixture_tests）不受影响；
%% standalone 车道同为非 peer VM，等价复刻 legacy 执行形态。根仍入 roots_total 并在
%% standalone 车道真实执行、结果如实归属（不缩分母）；不预标 vm_killer_in_peer——
%% 该标记保留给 peer 侧意外致死的历史证据（run_standalone_fallback 仍兜底）。
-define(STANDALONE_ROOTS, [
    isolated_pg_fixture,
    isolated_pg_fixture_tests,
    %% 自举/独占 VM 合同根：套件声明必须独占非 peer VM（user_region 断言
    %% whereis(pgsql)=undefined），本车道 2026-11-30 实证落进共享 worker 即
    %% 被先前夹具的 pooler 污染（run15/16 {badmatch,<pid>} 双复现）。
    user_region_pg_tests,
    %% T07 requires TSID node 9, incompatible with the node 1 used by INTBE04.
    enterprise_workspace_member_receipt_pg_tests,
    %% talk_record owned 夹具族（原车道 standalone 形态：夹具自启全套）；
    %% run18 实证：普通根身份落进共享 peer worker 仍致 owned_talk_incomplete。
    talk_record_capture_tests,
    talk_record_t12_tests
]).

%% 自举夹具根（独占名单内的 standalone 形态执行：夹具 ensure_loaded/
%% ensure_started 自启全套，不依赖 boot 协调器）：attv5 HTTP 夹具族。
%% 2026-11-30 run15/16 双复现： exclusive fresh VM 内协调器先起 app、夹具
%% setup_owned 再手工建池/设 env，seed 阶段 app 已停机（crypto/inets 停机级联）。
%% 走 standalone 形态=复刻原车道执行形态（仍保留独占 env 覆盖与私有 -config）。
-define(SELF_BOOT_ROOTS, [
    attachment_lifecycle_v5_w403_driver_matrix_tests,
    attachment_lifecycle_v5_w601_w2_confirm_tests,
    attachment_lifecycle_v5_w601_w2_pending_tests,
    attachment_lifecycle_v5_w601_w2_upload_tests
]).

excluded() -> ?EXCL.

%% client_audio:cleanup_source/1 仍按原始 PG 时钟等待上传能力到期。
%% gateway 自 72780872a 已改为有界 drain；沿用实测值，不再预占一个小时的槽位。
audio_window(false) -> original;
audio_window("original") -> original;
audio_window("short") -> {short, 20};
audio_window(_) -> error(invalid_audio_window).

long_root_hints() -> long_root_hints(original).
long_root_hints(original) -> #{talk_record_client_audio_http_pg_tests => 3700000};
long_root_hints({short, 20}) -> #{talk_record_client_audio_http_pg_tests => 30000}.

%% 跨根有序亲和：{先决根, 依赖根}。
%% 1) ac04_s5_readback_tests 读写入根落盘的 /tmp manifest 并在同一数据库回读历史；
%% 2) enterprise_oa_context_binding_tests 自身不 init elib_tsid，依赖同 VM 前序根
%%    （intbe02 setup_all 首行幂等 elib_tsid:init）先行——2026-10-29 分片扫描实证
%%    其单独前置即挂 {elib_tsid_not_initialized}，legacy 单 VM 字母序天然满足。
%% 依赖根不在本次根集时不干预；先决根缺席时依赖根按自身规则如实失败（不伪造）。
-define(ORDERED_AFFINITY, [
    {ac04_e2ee_off_archive_db_tests, ac04_s5_readback_tests},
    {enterprise_oa_login_http_tests, enterprise_oa_context_binding_tests}
]).

ordered_affinity() -> ?ORDERED_AFFINITY.

%% 在 pool:schedule 之后施加：把回读根移到写入根所在组、紧随其后；同组但顺序颠倒
%% 时也调整。只移动元素不改内容，LPT 均衡偏差以回读根自身 estimated_ms 为界。
apply_ordered_affinity(Groups, Pairs) ->
    lists:foldl(fun({W, R}, Gs) -> place_after(Gs, W, R) end, Groups, Pairs).

place_after(Groups, W, R) ->
    case {group_index(Groups, W), group_index(Groups, R)} of
        {undefined, _} ->
            Groups;
        {_, undefined} ->
            Groups;
        {Wi, Ri} ->
            Gr = lists:nth(Ri, Groups),
            [RRoot] = [Rt || Rt <- Gr, maps:get(test_mod, Rt) =:= R],
            Groups1 = set_nth(Ri, [Rt || Rt <- Gr, maps:get(test_mod, Rt) =/= R], Groups),
            Gw = lists:nth(Wi, Groups1),
            set_nth(Wi, insert_after(Gw, W, RRoot), Groups1)
    end.

group_index(Groups, M) -> group_index(Groups, M, 1).

group_index([], _M, _I) ->
    undefined;
group_index([G | Rest], M, I) ->
    case lists:any(fun(Rt) -> maps:get(test_mod, Rt) =:= M end, G) of
        true -> I;
        false -> group_index(Rest, M, I + 1)
    end.

insert_after([Rt | Rest], W, RRoot) ->
    case maps:get(test_mod, Rt) =:= W of
        true -> [Rt, RRoot | Rest];
        false -> [Rt | insert_after(Rest, W, RRoot)]
    end.

set_nth(I, V, L) ->
    {A, [_ | B]} = lists:split(I - 1, L),
    A ++ [V | B].

%% ---- U 盘点（与 P1-02 口径一致，运行时重算） ----

inventory(Repo) ->
    Src = mods(filelib:wildcard(filename:join(Repo, "src/**/*.erl"))),
    Test = mods(filelib:wildcard(filename:join(Repo, "test/**/*.erl"))),
    Companions = sets:from_list([list_to_atom(atom_to_list(M) ++ "_tests") || M <- Src]),
    TestRoots = [M || M <- Test, not sets:is_element(M, Companions)],
    All = lists:usort(Src ++ TestRoots),
    Ordinary = [M || M <- All, not lists:member(M, ?EXCL)],
    Excl = [M || M <- All, lists:member(M, ?EXCL)],
    #{ordinary => Ordinary, excluded => Excl, total => length(All)}.

mods(Paths) ->
    lists:usort([list_to_atom(filename:rootname(filename:basename(P))) || P <- Paths]).

%% ---- 执行 ----

run(Roots0, Opts, RunId) ->
    Repo = maps:get(repo, Opts),
    Ctrl = maps:get(ctrl, Opts),
    Prefix = maps:get(out_prefix, Opts, "full-"),
    Relative = filename:join("evidence", Prefix ++ RunId),
    {ok, OutDir} = imboy_quality_state:new_path(Ctrl, Relative),
    ok = filelib:ensure_dir(filename:join(filename:dirname(OutDir), "x")),
    {ok, OutDir} = imboy_quality_state:new_path(Ctrl, Relative),
    ok = file:make_dir(OutDir),
    T0 = erlang:monotonic_time(millisecond),
    Est = maps:get(estimates, Opts, #{}),
    AliasState = ensure_lib_alias(Repo),
    try run_locked(Roots0, Opts, RunId, Repo, OutDir, T0, Est) of
        {Result, OutDir} ->
            AliasCleanup = maybe_remove_lib_alias(Repo, AliasState),
            {Result#{<<"alias_cleanup">> => alias_cleanup_result(AliasCleanup)}, OutDir}
    catch
        Class:Reason:Stack ->
            case maybe_remove_lib_alias(Repo, AliasState) of
                ok -> ok;
                Error -> io:format(standard_error, "library alias cleanup failed: ~0p~n", [Error])
            end,
            erlang:raise(Class, Reason, Stack)
    end.

run_locked(Roots0, Opts, RunId, Repo, OutDir, T0, Est) ->
    %% 分片原则：恰好 worker_count 个长驻 VM，每 VM 内顺序执行其份额，app 由
    %% 既有 boot 协调器每 VM 启动一次（legacy opt-run1 实证：app 启动 1 次不
    %% 退出）。不按 root 打独占资源标签（opt-run2 教训：pg 标签→165 组→165
    %% 次 app 启动→大量 context setup failed）；真正独占的 Excl 根单列不入
    %% 普通分片（legacy EUNIT_TEST_SPEC 同样整体剔除）。
    Window = audio_window(os:getenv("IMBOY_EUNIT_AUDIO_WINDOW")),
    Hints = long_root_hints(Window),
    Roots = [
        #{
            id => M,
            test_mod => M,
            resources => [],
            estimated_ms => max(maps:get(M, Est, 3000), maps:get(M, Hints, 0))
        }
     || M <- Roots0, not lists:member(M, ?STANDALONE_ROOTS)
    ],
    {ok, Groups0} = imboy_quality_pool:schedule(Roots, maps:get(worker_count, Opts, 2)),
    Groups = apply_ordered_affinity(Groups0, ?ORDERED_AFFINITY),
    Paths = code_paths(Repo),
    Parent = self(),
    Ref = make_ref(),
    CfgFn = maps:get(worker_config_fn, Opts, fun(_) -> undefined end),
    Indexed = lists:zip(lists:seq(0, length(Groups) - 1), Groups),
    OrdinaryStarted = erlang:monotonic_time(millisecond),
    Pending = maps:from_list([
        begin
            {Pid, Monitor} = spawn_monitor(fun() ->
                Mods = [maps:get(test_mod, R) || R <- G],
                {PR, Rotation} = run_group_rotating(K, Mods, Opts, Paths, CfgFn, OutDir),
                Parent ! {grp, Ref, self(), PR, Rotation}
            end),
            {Pid, {Monitor, K}}
        end
     || {K, G} <- Indexed, G =/= []
    ]),
    {Ordinary, Unreported} = collect(Ref, Pending, #{}, []),
    StandaloneStarted = erlang:monotonic_time(millisecond),
    PerRoot0 = run_standalone_fallback(Ordinary, Opts, Paths, CfgFn, OutDir),
    %% 独占车道（EQ02/INV03）：普通分片结束、其 VM 已回收后，每个独占根各起一个
    %% fresh VM 顺序执行（TSID 并发、专属 PG 池、HIRD、attv5 等的"独立 VM 池"
    %% 合同在 fresh VM 内天然成立）；缺资源按各套件 no-skip 铁律硬失败，
    %% 失败原因进入事件记录（可归属），不再以"排除理由"替代执行。
    Excl = maps:get(exclusive_roots, Opts, []),
    %% 已知与 peer 宿主不兼容的根（?STANDALONE_ROOTS）在普通分片前预分流：
    %% 不进 peer worker，直接独立非 peer VM 执行一次（legacy 同形态），避免
    %% 先两轮致死后才由 run_standalone_fallback 兜底的浪费与 vm_killer 误记。
    PerRoot1 = run_standalone_direct(
        [M || M <- Roots0, lists:member(M, ?STANDALONE_ROOTS)],
        Opts,
        Paths,
        CfgFn,
        OutDir,
        PerRoot0
    ),
    ExclusiveStarted = erlang:monotonic_time(millisecond),
    PerRoot = run_exclusive(Excl, Opts, Paths, CfgFn, OutDir, PerRoot1),
    ExclusiveFinished = erlang:monotonic_time(millisecond),
    Wall = ExclusiveFinished - T0,
    AllRoots = Roots0 ++ Excl,
    Summary = summarize(PerRoot, AllRoots),
    ExclBad = [M || M <- Excl, maps:get(exit, maps:get(M, PerRoot, #{exit => missing}), ok) =/= ok],
    Killers = lists:sort([
        M
     || {M, R0} <- maps:to_list(PerRoot),
        is_atom(M),
        maps:get(exit, R0, undefined) =:= vm_killer orelse
            maps:get(vm_killer_in_peer, R0, false) =:= true
    ]),
    Standalone = [
        #{<<"root">> => atom_to_binary(M), <<"exit">> => atom_to_binary(maps:get(exit, R0))}
     || {M, #{lane := standalone} = R0} <- maps:to_list(PerRoot), is_atom(M)
    ],
    Restarts = lists:sum([
        length(maps:get(attempts, Rot, [])) - 1
     || {{worker_info, _}, #{rotation := Rot}} <- maps:to_list(PerRoot)
    ]),
    Result = Summary#{
        <<"run_id">> => list_to_binary(RunId),
        <<"wall_ms">> => Wall,
        %% Wall-clock phases on the critical path, not a sum of concurrent worker clocks.
        <<"lane_wall_ms">> => #{
            <<"ordinary_workers">> => StandaloneStarted - OrdinaryStarted,
            <<"standalone">> => ExclusiveStarted - StandaloneStarted,
            <<"exclusive">> => ExclusiveFinished - ExclusiveStarted
        },
        <<"audio_window">> =>
            case Window of
                original -> <<"original">>;
                {short, 20} -> <<"short_20s">>
            end,
        <<"worker_count">> => maps:get(worker_count, Opts, 2),
        <<"groups">> => map_size(Pending),
        <<"unreported_groups">> => Unreported,
        <<"roots_total">> => length(AllRoots),
        <<"ordinary_count">> => length(Roots0),
        <<"exclusive_count">> => length(Excl),
        <<"exclusive_roots">> => [atom_to_binary(M) || M <- Excl],
        <<"exclusive_failed_roots">> => [atom_to_binary(M) || M <- lists:sort(ExclBad)],
        <<"vm_restarts">> => Restarts,
        <<"vm_killer_roots">> => [atom_to_binary(M) || M <- Killers],
        <<"standalone_fallback">> => Standalone
    },
    ok = imboy_quality_timing:save(filename:join(OutDir, "root-times.json"), PerRoot),
    ok = file:write_file(filename:join(OutDir, "per_root.etf"), term_to_binary(PerRoot), [exclusive]),
    ok = file:write_file(
        filename:join(OutDir, "per_root.term"),
        io_lib:format("~p.~n", [PerRoot]),
        [exclusive]
    ),
    {Result, OutDir}.

combine_cleanup(#{<<"ok">> := ResourceOk} = Cleanup, ConfigResult) when is_boolean(ResourceOk) ->
    ConfigOk = ConfigResult =:= ok,
    Cleanup#{
        <<"ok">> => ResourceOk andalso ConfigOk,
        <<"config_cleanup">> =>
            case ConfigResult of
                ok -> <<"ok">>;
                _ -> unicode:characters_to_binary(io_lib:format("~0p", [ConfigResult]))
            end
    };
combine_cleanup(Other, ConfigResult) ->
    #{
        <<"ok">> => false,
        <<"resource_cleanup_error">> => unicode:characters_to_binary(io_lib:format("~0p", [Other])),
        <<"config_cleanup">> => unicode:characters_to_binary(io_lib:format("~0p", [ConfigResult]))
    }.

finalize_run(OutDir, Result0, Release, CleanupConfigs) ->
    finalize_run(OutDir, Result0, Release, CleanupConfigs, fun(R) -> R end).

%% Verification runs after resource/config cleanup and before the immutable terminal receipt.
finalize_run(OutDir, Result0, Release, CleanupConfigs, Verify) ->
    %% 2026-11-13（门二十四/二十五实证）：资源收尾（PG 收停）存在停止竞态
    %% （idle backend 断开慢/fast shutdown 等待），曾使 verify 与 result.json
    %% 被无限期阻断（普通车道完赛后主进程静默挂死 68/23 分钟）。收尾步骤
    %% 套 60s 超时壳：超时即降级为 cleanup_error（诚实呈现收尾失败），
    %% verify 与 terminal receipt 照常执行——verdict 不再被收尾竞态劫持。
    CleanupStarted = erlang:monotonic_time(millisecond),
    ResourceCleanup = try_cleanup_timeout(Release, 60000),
    ConfigCleanup = try_cleanup(CleanupConfigs),
    BaseCleanup = combine_cleanup(ResourceCleanup, ConfigCleanup),
    AliasCleanup = maps:get(
        <<"alias_cleanup">>,
        Result0,
        #{<<"ok">> => false, <<"error">> => <<"alias_cleanup_unverified">>}
    ),
    AliasOk = is_map(AliasCleanup) andalso maps:get(<<"ok">>, AliasCleanup, false) =:= true,
    Cleanup = BaseCleanup#{
        <<"ok">> => maps:get(<<"ok">>, BaseCleanup) andalso AliasOk,
        <<"alias">> => AliasCleanup
    },
    CleanupFinished = erlang:monotonic_time(millisecond),
    Cleaned =
        case maps:take(<<"_quality_full_started_ms">>, Result0) of
            {FullStarted, PublicResult} when is_integer(FullStarted) ->
                Timings = maps:get(<<"phase_timings_ms">>, PublicResult, #{}),
                PublicResult#{
                    <<"cleanup">> => Cleanup,
                    <<"phase_timings_ms">> => Timings#{
                        <<"resource_cleanup">> => CleanupFinished - CleanupStarted,
                        <<"eunit_dispatch">> => CleanupFinished - FullStarted
                    }
                };
            error ->
                Result0#{<<"cleanup">> => Cleanup}
        end,
    Result =
        try
            Verify(Cleaned)
        catch
            Class:Reason ->
                Cleaned#{
                    <<"input_binding">> => <<"NOT_VERIFIED">>,
                    <<"binding_error">> => unicode:characters_to_binary(
                        io_lib:format("~tp:~tp", [Class, Reason])
                    )
                }
        end,
    ok = write_terminal_result(OutDir, Result),
    {Result, OutDir}.

try_cleanup(Fun) ->
    try
        Fun()
    catch
        Class:Reason -> {error, {Class, Reason}}
    end.

%% 资源收尾的硬超时壳（见 finalize_run 注释）：Cleanup 进程挂死（如 PG
%% fast shutdown 对 idle backend 的停止竞态）不再阻断 verify 与 terminal
%% receipt。超时后 kill 子进程并返回结构化 error，由 result 的 cleanup
%% 字段如实呈现。
try_cleanup_timeout(Fun, TimeoutMs) ->
    Parent = self(),
    Ref = make_ref(),
    %% pdict 快照传递（门二十六 full_summary_tests 实证）：Cleanup fun 可读写
    %% 调用方进程字典（如 cleanup_order），spawn 子进程不继承——启动前把父
    %% 进程 pdict 全量注入，完成后把子进程最终 pdict 回传，由父进程还原，
    %% 保持与直调完全一致的进程字典可见性。
    Snapshot = get(),
    Worker =
        spawn_link(fun() ->
            lists:foreach(fun({K, V}) -> put(K, V) end, Snapshot),
            Result = try_cleanup(Fun),
            Parent ! {Ref, Result, get()}
        end),
    receive
        {Ref, Result, FinalPdict} ->
            lists:foreach(fun({K, _}) -> erase(K) end, get()),
            lists:foreach(fun({K, V}) -> put(K, V) end, FinalPdict),
            Result;
        {'EXIT', Worker, Reason} ->
            {error, {cleanup_crashed, Reason}}
    after TimeoutMs ->
        exit(Worker, kill),
        erlang:error(resource_cleanup_timeout)
    end.

fallback_config_cleanup() ->
    case try_cleanup(fun imboy_quality_resources:cleanup_config_receipts/0) of
        ok -> ok;
        Error -> io:format(standard_error, "configuration cleanup failed: ~0p~n", [Error])
    end.

write_terminal_result(OutDir, Result) ->
    Path = filename:join(OutDir, "result.json"),
    Temp = Path ++ ".tmp." ++ os:getpid(),
    {ok, Handle} = file:open(Temp, [write, binary, raw, exclusive]),
    try
        try
            ok = file:write(Handle, json:encode(Result)),
            ok = file:sync(Handle)
        after
            ok = file:close(Handle)
        end,
        ok = file:make_link(Temp, Path),
        ok = file:delete(Temp)
    catch
        Class:Reason:Stack ->
            _ = file:delete(Temp),
            erlang:raise(Class, Reason, Stack)
    end.

%% vm_killer 根（两次致 peer 宿主 VM 死亡）改在独立非 peer VM 兜底执行一次：
%% 保留 peer 侧历史（vm_killer_in_peer），结果以独立 VM 为准（可通过/可失败/可超时）。
run_standalone_fallback(PerRoot, Opts, Paths, CfgFn, OutDir) ->
    Killers = [M || {M, #{exit := vm_killer}} <- maps:to_list(PerRoot), is_atom(M)],
    WOpts = Opts#{schedulers => maps:get(schedulers, Opts, 2), config => CfgFn(0)},
    Deadline = maps:get(exclusive_deadline_ms, Opts, 900000),
    lists:foldl(
        fun(M, Acc) ->
            Old = maps:get(M, Acc),
            R = imboy_quality_runner:run_standalone(M, WOpts, Paths, OutDir, Deadline),
            Acc#{M => R#{vm_killer_in_peer => true, peer_history => Old}}
        end,
        PerRoot,
        Killers
    ).

%% ?STANDALONE_ROOTS 预分流：根从未进入 peer worker，直接非 peer VM 执行一次。
%% 与 run_standalone_fallback 的差异仅在不标 vm_killer_in_peer（无 peer 侧历史）。
run_standalone_direct([], _Opts, _Paths, _CfgFn, _OutDir, Acc) ->
    Acc;
run_standalone_direct([M | Rest], Opts, Paths, CfgFn, OutDir, Acc) ->
    WOpts = Opts#{schedulers => maps:get(schedulers, Opts, 2), config => CfgFn(0)},
    Deadline = maps:get(exclusive_deadline_ms, Opts, 900000),
    R = imboy_quality_runner:run_standalone(M, WOpts, Paths, OutDir, Deadline),
    run_standalone_direct(Rest, Opts, Paths, CfgFn, OutDir, Acc#{M => R#{lane => standalone}}).

run_exclusive([], _Opts, _Paths, _CfgFn, _OutDir, Acc) ->
    Acc;
run_exclusive([M | Rest], Opts, Paths, CfgFn, OutDir, Acc) ->
    %% 按根 env 覆盖（如 PG*/AG31_PG_*）：仅注入本根的 fresh VM，绝不进入普通 worker
    Overlay =
        case maps:get(exclusive_env_fn, Opts, undefined) of
            undefined -> [];
            Fn -> Fn(M)
        end,
    %% 按根配置：需要 app 启动即连到专属库的根（attv5 清单库、顺序依赖根的 fresh 克隆）
    %% 由 exclusive_config_fn 提供私有 -config；其余沿用 worker 0 配置。
    Config =
        case maps:get(exclusive_config_fn, Opts, undefined) of
            undefined -> CfgFn(0);
            CFn -> CFn(M)
        end,
    WOpts = Opts#{
        schedulers => maps:get(schedulers, Opts, 2),
        config => Config,
        env => maps:get(env, Opts, []) ++ Overlay
    },
    Deadline = maps:get(exclusive_deadline_ms, Opts, 900000),
    T0 = erlang:monotonic_time(millisecond),
    %% 自举夹具根走 standalone 非 peer VM（复刻原车道形态：夹具自启全套，
    %% 无 boot 协调器抢跑）；独占 env 覆盖与私有 -config 经 WOpts 原样带入。
    R =
        case lists:member(M, ?SELF_BOOT_ROOTS) of
            true ->
                RS = imboy_quality_runner:run_standalone(M, WOpts, Paths, OutDir, Deadline),
                RS#{lane => exclusive};
            false ->
                imboy_quality_runner:run_group_in_worker([M], WOpts, Deadline, Paths)
        end,
    Entry =
        case R of
            #{per_root := #{M := PR}} ->
                PR#{lane => exclusive};
            #{exit := Exit} ->
                %% VM 级失败/超时：根身份保留为失败（非 missing），整体非通过
                #{
                    exit => Exit,
                    wall_ms => erlang:monotonic_time(millisecond) - T0,
                    counts => #{pass => 0, fail => 0, skip => 0, cancel => 0},
                    events => [],
                    lane => exclusive,
                    vm_failure => maps:without([per_root], R)
                }
        end,
    run_exclusive(Rest, Opts, Paths, CfgFn, OutDir, Acc#{M => Entry}).

%% ---- 有界 VM 轮换（SCHED05/SCHED08） ----
%% 一组的份额在一个长驻 VM 顺序执行；VM 死亡/超时时：已完成根从流文件恢复，
%% 在途根计一次"嫌疑 VM 杀手"，剩余根换 fresh VM 继续；同根两次致死即永久
%% 排除并记 vm_killer 失败（不无限重试）；总轮换次数与组总 deadline 有界。
%% 整体结果仍非通过（组级失败进入 rotation 记录），但不丢已开始/未开始身份。
-define(MAX_ROTATIONS, 5).
-define(KILLER_THRESHOLD, 2).

run_group_rotating(K, Mods, Opts, Paths, CfgFn, OutDir) ->
    T0 = erlang:monotonic_time(millisecond),
    rotate(K, Mods, Opts, Paths, CfgFn, OutDir, T0, #{}, #{}, [], ?MAX_ROTATIONS).

rotate(_K, [], _Opts, _Paths, _CfgFn, _OutDir, _T0, Acc, _Killers, Attempts, _Left) ->
    {Acc, #{attempts => lists:reverse(Attempts), exit => ok}};
rotate(_K, Mods, _Opts, _Paths, _CfgFn, _OutDir, _T0, Acc, _Killers, Attempts, 0) ->
    {Acc, #{
        attempts => lists:reverse(Attempts),
        exit => rotation_budget_exhausted,
        remaining => Mods
    }};
rotate(K, Mods, Opts, Paths, CfgFn, OutDir, T0, Acc, Killers, Attempts, Left) ->
    TryNo = length(Attempts) + 1,
    Stream = filename:join(
        OutDir, lists:flatten(io_lib:format("group_~p_try_~p.stream", [K, TryNo]))
    ),
    _ = file:delete(Stream),
    WOpts = Opts#{
        schedulers => maps:get(schedulers, Opts, 2),
        config => CfgFn(K),
        stream => Stream
    },
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    Deadline = max(60000, maps:get(deadline_ms, Opts, 3000000) - Elapsed),
    R = imboy_quality_runner:run_group_in_worker(Mods, WOpts, Deadline, Paths),
    {ok, Events} = imboy_quality_runner:stream_read(Stream),
    Done = maps:from_list([{M, Res} || {done, M, Res} <- Events]),
    Started = [M || {start, M} <- Events],
    Acc1 = maps:merge(Acc, Done),
    Attempt0 = #{
        try_no => TryNo,
        exit => maps:get(exit, R),
        wall_ms => maps:get(wall_ms, R),
        roots_done => map_size(Done),
        reason => maps:get(reason, R, undefined),
        env => maps:get(env, R, undefined)
    },
    case R of
        #{exit := ok, per_root := PR} ->
            %% 正常完成：peer 返回值为权威（与流一致）
            {maps:merge(Acc1, PR), #{attempts => lists:reverse([Attempt0 | Attempts]), exit => ok}};
        #{exit := Exit} ->
            Inflight = [M || M <- lists:reverse(Started), not is_map_key(M, Done)],
            Killers1 = lists:foldl(
                fun(M, Ks) -> maps:update_with(M, fun(N) -> N + 1 end, 1, Ks) end,
                Killers,
                Inflight
            ),
            Remaining0 = [M || M <- Mods, not is_map_key(M, Acc1)],
            {Excluded, Remaining} = lists:partition(
                fun(M) -> maps:get(M, Killers1, 0) >= ?KILLER_THRESHOLD end, Remaining0
            ),
            Acc2 = lists:foldl(
                fun(M, A) ->
                    A#{
                        M => #{
                            exit => vm_killer,
                            wall_ms => 0,
                            counts => #{pass => 0, fail => 0, skip => 0, cancel => 0},
                            events => [],
                            vm_exit => Exit,
                            vm_reason => maps:get(reason, R, undefined)
                        }
                    }
                end,
                Acc1,
                Excluded
            ),
            Attempt = Attempt0#{inflight => Inflight, excluded_as_killer => Excluded},
            rotate(
                K,
                Remaining,
                Opts,
                Paths,
                CfgFn,
                OutDir,
                T0,
                Acc2,
                Killers1,
                [Attempt | Attempts],
                Left - 1
            )
    end.

%% 仓库根 lib_dir 别名：legacy eunit-local 的 `ln -sfn . imboy` 同口径。
%% worktree 目录名为 worktree，code:lib_dir(imboy)/code:priv_dir(imboy) 依赖
%% 路径条目的父目录名恰为 <app>；无此别名 app 启动即 terminology_priv_dir_error
%% （opt-run3 根因）。软链已在 .gitignore:123（/imboy），结束删除。
ensure_lib_alias(Repo) ->
    Alias = filename:join(Repo, "imboy"),
    case file:read_link(Alias) of
        {ok, "."} ->
            existing;
        {ok, Other} ->
            erlang:error({lib_alias_conflict, Alias, Other});
        {error, enoent} ->
            ok = file:make_symlink(".", Alias),
            {ok, #file_info{type = symlink} = Info} = file:read_link_info(Alias),
            {created, alias_identity(Info)};
        {error, Reason} ->
            error({lib_alias_conflict, Alias, Reason})
    end.

maybe_remove_lib_alias(Repo, AliasState) ->
    maybe_remove_lib_alias(Repo, AliasState, fun file:delete/1).

maybe_remove_lib_alias(_Repo, existing, _Delete) ->
    ok;
maybe_remove_lib_alias(Repo, {created, Identity}, Delete) ->
    Alias = filename:join(Repo, "imboy"),
    case {file:read_link_info(Alias), file:read_link(Alias)} of
        {{ok, #file_info{type = symlink} = Info}, {ok, "."}} ->
            case alias_identity(Info) =:= Identity of
                true -> Delete(Alias);
                false -> {error, alias_identity_changed}
            end;
        _ ->
            {error, alias_identity_changed}
    end.

alias_identity(Info) ->
    {Info#file_info.major_device, Info#file_info.minor_device, Info#file_info.inode}.

alias_cleanup_result(ok) ->
    #{<<"ok">> => true};
alias_cleanup_result(Error) ->
    #{
        <<"ok">> => false,
        <<"error">> => unicode:characters_to_binary(io_lib:format("~0p", [Error]))
    }.

%% A local worker's report precedes its DOWN. Consume exactly one terminal
%% event per group; never swallow monitors owned by other controller code.
collect(_Ref, Pending, Acc, Missing) when map_size(Pending) =:= 0 ->
    {Acc, lists:sort(Missing)};
collect(Ref, Pending, Acc, Missing) ->
    receive
        {grp, Ref, Pid, PR, Rotation} when is_map_key(Pid, Pending) ->
            {{Monitor, K}, Rest} = maps:take(Pid, Pending),
            erlang:demonitor(Monitor, [flush]),
            Info = #{group_index => K, rotation => Rotation},
            collect(Ref, Rest, maps:merge(Acc#{{worker_info, K} => Info}, PR), Missing);
        {'DOWN', Monitor, process, Pid, _Reason} when
            element(1, map_get(Pid, Pending)) =:= Monitor
        ->
            {{Monitor, K}, Rest} = maps:take(Pid, Pending),
            %% No invented results or retries: summarize/2 marks every missing root.
            collect(Ref, Rest, Acc, [K | Missing])
    end.

summarize(PerRoot, Roots) ->
    Fold = fun(M, {P, F, Sk, Cn, Ok, Bad, Missing, Zero}) ->
        case maps:get(M, PerRoot, undefined) of
            #{counts := C} = Entry ->
                {Pass, Fail, Skip, Cancel} = verified_counts(C),
                ExitOk = maps:get(exit, Entry, undefined) =:= ok,
                {NextOk, NextBad, NextZero} =
                    case {ExitOk, Pass, Fail, Skip, Cancel} of
                        {true, 0, 0, 0, 0} -> {Ok, Bad, [M | Zero]};
                        {true, _, 0, 0, 0} -> {[M | Ok], Bad, Zero};
                        _ -> {Ok, [M | Bad], Zero}
                    end,
                {P + Pass, F + Fail, Sk + Skip, Cn + Cancel, NextOk, NextBad, Missing, NextZero};
            undefined ->
                {P, F, Sk, Cn, Ok, Bad, [M | Missing], Zero}
        end
    end,
    {P, F, Sk, Cn, Ok, Bad, Missing, Zero} =
        lists:foldl(Fold, {0, 0, 0, 0, [], [], [], []}, Roots),
    #{
        <<"pass">> => P,
        <<"fail">> => F,
        <<"skip">> => Sk,
        <<"cancel">> => Cn,
        <<"roots_ok">> => length(Ok),
        <<"roots_failed">> => length(Bad),
        <<"roots_missing">> => length(Missing),
        <<"roots_zero_leaf">> => length(Zero),
        <<"zero_leaf_roots">> => [atom_to_binary(M) || M <- lists:sort(Zero)],
        <<"failed_roots">> => [atom_to_binary(M) || M <- lists:sort(Bad)],
        <<"missing_roots">> => [atom_to_binary(M) || M <- lists:sort(Missing)]
    }.

verified_counts(C) ->
    Values = {maps:get(pass, C), maps:get(fail, C), maps:get(skip, C), maps:get(cancel, C)},
    case lists:all(fun(V) -> is_integer(V) andalso V >= 0 end, tuple_to_list(Values)) of
        true -> Values;
        false -> error({invalid_counts, C})
    end.

%% Legacy count diagnostic only: this is NOT exact leaf equivalence evidence.
root_identity_set(PerRoot) ->
    lists:sort([
        {M, lists:sum(tuple_to_list(verified_counts(C)))}
     || {M, #{counts := C}} <- maps:to_list(PerRoot), is_atom(M)
    ]).

%% Roots here must be explicit obligations, not filename inventory helpers.
observed_leaf_manifest(Context, Roots, PerRoot) ->
    imboy_quality_leaf_identity:observed_manifest(Context, Roots, PerRoot).

compare_leaf_manifests(Expected, Observed) ->
    imboy_quality_leaf_identity:compare(Expected, Observed).

code_paths(Repo) ->
    %% 与 legacy EUNIT_ERL_OPTS 同序（-pa 后者优先 → 列表尾部优先级最高，
    %% runner 按原序逐个 -pa，FrameworkPath 垫底）：
    %%   imboy/ebin（lib_dir 别名，opt-run3 修复） < ebin < test
    %%   < feature-test-ebin（Makefile:269，ERLC_EXCLUDE 特性的单元 beam）。
    %% deps 不走 -pa：legacy 经 ERL_LIBS 进路径（优先级低于全部 -pa），
    %% 由调用方经 Opts.env 传 ERL_LIBS。
    Base = [
        filename:join(Repo, "imboy/ebin"),
        filename:join(Repo, "ebin"),
        filename:join(Repo, "test")
    ],
    Feature = filename:join(Repo, ".erlang.mk/feature-test-ebin"),
    Base ++ [Feature || filelib:is_dir(Feature)].
