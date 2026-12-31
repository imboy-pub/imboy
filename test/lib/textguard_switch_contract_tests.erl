-module(textguard_switch_contract_tests).
%% TextGuard 全局开关契约（RC v2.2 DF683）。
%%
%% 开关 = `{moderation_detector, mode}`，缺省 legacy 即关：
%%   * 关（legacy，缺省）：全部检测面走内置词表，不触碰影子采样、不选传输器、
%%     不发任何远程调用；moderation_shadow 进程首轮轮询后休眠，不再有空转定时器；
%%   * 影子（shadow）：判定仍出自内置词表，公开面同时向影子采样提交一份；
%%     非公开面不提交；
%%   * 开（rust）：全部检测面改走远程检测器，内置词表不再参与；
%%   * 非法取值：按关闭处理；启动期读到非法值留 ERROR 日志，不得静默。
%% 配置键之外的开关入口（环境变量 / ctl / 运行期切换）本期不提供。

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

-define(HIT, #{<<"rule">> => <<"r1">>}).

%% ===================================================================
%% 桩
%% ===================================================================

%% 开关配置桩；undefined 表示没有配置 mode（缺省）。
mode_meck(undefined) ->
    {config_ds, [
        {'env', 2, fun
            (moderation_detector, []) -> [];
            (_Key, Default) -> Default
        end}
    ]};
mode_meck(Mode) ->
    {config_ds, [
        {'env', 2, fun
            (moderation_detector, []) -> [{mode, Mode}];
            (_Key, Default) -> Default
        end}
    ]}.

legacy_policy_meck(Verdict) ->
    {moderation_policy, [
        {'inspect', 2, fun(_Surface, _Text) -> Verdict end},
        {'inspect_snapshot', 2, fun(_Surface, _Fields) -> {Verdict, [?HIT]} end}
    ]}.

%% 关闭态下这两个入口一旦被调用即测试失败。
textguard_must_not_run_mecks() ->
    [
        {moderation_shadow, [
            {'submit', 3, fun(_, _, _) -> meck:exception(error, shadow_must_not_run) end}
        ]},
        {moderation_detector_transport, [
            {'select', 0, fun() -> meck:exception(error, remote_must_not_run) end}
        ]}
    ].

remote_allow_mecks() ->
    [
        {moderation_detector_transport, [{'select', 0, fun() -> moderation_detector_http end}]},
        {moderation_detector_http, [
            {'check', 2, fun(_Detection, _Options) -> {ok, #{decision => allow}} end}
        ]}
    ].

%% 三个公开检测面：动态、资料字段、公开频道消息。
public_surfaces() ->
    [
        fun() -> moderation_business:inspect_moment(0, <<"hello">>) end,
        fun() -> moderation_business:inspect_profile(<<"nickname">>, <<"nick">>) end,
        fun() ->
            moderation_business:inspect_channel_visibility(true, <<"text">>, <<"hello">>, #{})
        end
    ].

run_surfaces() ->
    [Fun() || Fun <- public_surfaces()].

%% ===================================================================
%% 业务面：三态与非法值
%% ===================================================================

default_off_never_touches_textguard_test_() ->
    ?WITH_MECKS(
        [mode_meck(undefined), legacy_policy_meck(allow) | textguard_must_not_run_mecks()],
        fun() ->
            ?assertEqual([allow, allow, allow], run_surfaces()),
            ?assertEqual(3, meck:num_calls(moderation_policy, inspect, 2))
        end
    ).

explicit_legacy_never_touches_textguard_test_() ->
    ?WITH_MECKS(
        [mode_meck(legacy), legacy_policy_meck({blocked, [?HIT]}) | textguard_must_not_run_mecks()],
        fun() ->
            ?assertEqual([{blocked, [?HIT]} || _ <- public_surfaces()], run_surfaces())
        end
    ).

invalid_mode_value_is_off_test_() ->
    ?WITH_MECKS(
        [mode_meck(rstt), legacy_policy_meck(allow) | textguard_must_not_run_mecks()],
        fun() ->
            ?assertEqual([allow, allow, allow], run_surfaces())
        end
    ).

rust_on_routes_every_surface_to_remote_detector_test_() ->
    ?WITH_MECKS(
        [mode_meck(rust), legacy_policy_meck(allow) | remote_allow_mecks()],
        fun() ->
            ?assertEqual([allow, allow, allow], run_surfaces()),
            ?assertEqual(3, meck:num_calls(moderation_detector_http, check, 2)),
            ?assertEqual(0, meck:num_calls(moderation_policy, inspect, 2))
        end
    ).

shadow_on_dual_runs_without_changing_the_verdict_test_() ->
    %% 内置词表对同一内容的原判：单字段经 legacy/2 聚合后原样返回
    Verdict = {queued, [?HIT]},
    ?WITH_MECKS(
        [
            mode_meck(shadow),
            legacy_policy_meck(Verdict),
            {moderation_shadow, [
                {'submit', 3, fun(Scene, Fields, Snapshot) ->
                    self() ! {shadow_submit, Scene, Fields, Snapshot},
                    accepted
                end}
            ]},
            {moderation_detector_transport, [
                {'select', 0, fun() -> meck:exception(error, remote_must_not_run) end}
            ]}
        ],
        fun() ->
            %% 公开面：判定与原判一致，同时提交一份影子采样
            ?assertEqual(Verdict, moderation_business:inspect_moment(0, <<"hello">>)),
            receive
                {shadow_submit, moment_post, [{<<"content">>, <<"hello">>}], Snapshot} ->
                    ?assertEqual([?HIT], Snapshot)
            after 1000 ->
                ?assert(false)
            end,
            ?assertEqual(1, meck:num_calls(moderation_shadow, submit, 3)),
            %% 非公开面：只走内置词表，不提交
            ?assertEqual(Verdict, moderation_business:inspect_moment(1, <<"private">>)),
            ?assertEqual(1, meck:num_calls(moderation_shadow, submit, 3))
        end
    ).

%% A stale transport setting cannot override the global OFF switch; rule
%% publication is rejected before starting a process or scheduling export.
default_off_ignores_remote_transport_and_publisher_test_() ->
    ?WITH_MECKS(
        [{config_ds, [{'env', 2, fun
            (moderation_detector, []) -> [{transport, grpc}];
            (_Key, Default) -> Default
        end}]}],
        fun() ->
            ?assertEqual(false, moderation_detector_transport:enabled()),
            ?assertEqual(moderation_detector_transport, moderation_detector_transport:select()),
            ?assertEqual({error, textguard_disabled}, textguard_publisher:start_link())
        end
    ).

%% ===================================================================
%% 进程面：影子进程随开关休眠
%% ===================================================================

shadow_server_test_() ->
    [
        {"开关关闭时进程首轮轮询后休眠", shadow_fixture([], fun dormant_when_off/1)},
        {"影子模式唤醒轮询、切回后再度休眠", shadow_fixture([], fun wakes_for_shadow_and_sleeps_again/1)},
        {"直接配置 OFF 丢弃已排队样本，不采纳新样本", shadow_fixture(
            [{mode, shadow}], fun direct_mode_off_discards_queued/1
        )},
        {"非法开关值按关闭启动并留 ERROR 日志",
            shadow_fixture([{mode, bogus}], fun invalid_boot_mode_is_logged/1)}
    ].

shadow_fixture(Conf, Test) ->
    {setup, fun() -> shadow_setup(Conf) end, fun shadow_cleanup/1, fun(State) ->
        ?_test(Test(State))
    end}.

shadow_setup(Conf) ->
    Holder = ets:new(tg683_switch_log, [public, set]),
    SavedEnv = application:get_env(imboy, moderation_detector),
    ok = application:set_env(imboy, moderation_detector, Conf),
    meck:new(config_ds, [non_strict, passthrough]),
    meck:expect(config_ds, env, fun
        (moderation_detector, []) -> application:get_env(imboy, moderation_detector, []);
        (_Key, Default) -> Default
    end),
    meck:new(elib_log, [non_strict, passthrough]),
    meck:expect(elib_log, internal_log, fun(Level, Msg, _Mod, _Line) ->
        ets:insert(Holder, {{log, erlang:unique_integer([monotonic])}, {Level, Msg}}),
        ok
    end),
    %% 应用在跑时（全量轨道）moderation_shadow 是 imboy_sup 的常驻子进程：init 已经
    %% 跑过、进程名被占。显式 terminate_child 后 supervisor 不会自动重启 permanent
    %% child（child spec 保留），这里自起一个独占实例走 init，结束后 restart_child
    %% 恢复——不 delete_child，否则 spec 丢失无法恢复。
    Detached =
        case whereis(moderation_shadow) of
            undefined ->
                false;
            SupPid ->
                Mref = erlang:monitor(process, SupPid),
                ok = supervisor:terminate_child(imboy_sup, moderation_shadow),
                receive
                    {'DOWN', Mref, process, SupPid, _} -> true
                after 10000 ->
                    erlang:error(shadow_terminate_timeout)
                end
        end,
    {ok, Pid} = moderation_shadow:start_link(),
    unlink(Pid),
    #{
        holder => Holder,
        pid => Pid,
        detached => Detached,
        saved_env => SavedEnv
    }.

%% 先卸桩、复原 application env，再让 supervisor 以真实配置重起常驻实例。
shadow_cleanup(#{pid := Pid, holder := Holder, detached := Detached, saved_env := SavedEnv}) ->
    gen_server:stop(Pid, normal, 2000),
    meck:unload([elib_log, config_ds]),
    case SavedEnv of
        {ok, Value} -> application:set_env(imboy, moderation_detector, Value);
        undefined -> application:unset_env(imboy, moderation_detector)
    end,
    case Detached of
        true -> {ok, _} = supervisor:restart_child(imboy_sup, moderation_shadow);
        false -> ok
    end,
    ets:delete(Holder).

poll_ref(Pid) ->
    maps:get(poll_ref, sys:get_state(Pid)).

%% 最多等约 2 秒，直到条件成立。
await(_Predicate, 0) ->
    ?assert(false);
await(Predicate, Attempts) ->
    try Predicate() of
        true ->
            ok;
        false ->
            timer:sleep(10),
            await(Predicate, Attempts - 1)
    catch
        _:_ ->
            timer:sleep(10),
            await(Predicate, Attempts - 1)
    end.

logged(Holder) ->
    [Entry || {_Key, Entry} <- ets:tab2list(Holder)].

dormant_when_off(#{pid := Pid, holder := Holder}) ->
    await(fun() -> poll_ref(Pid) =:= undefined end, 200),
    %% 再等若干个轮询周期：确认不是"两次轮询之间"，而是轮询链真的停了。
    timer:sleep(80),
    ?assertEqual(undefined, poll_ref(Pid)),
    ?assertEqual({message_queue_len, 0}, process_info(Pid, message_queue_len)),
    ?assertMatch(#{mode := legacy, queued := 0, running := 0}, moderation_shadow:status()),
    ?assertEqual([], logged(Holder)).

wakes_for_shadow_and_sleeps_again(#{pid := Pid}) ->
    await(fun() -> poll_ref(Pid) =:= undefined end, 200),
    ok = moderation_shadow:set_mode(shadow),
    ?assert(is_reference(poll_ref(Pid))),
    %% 影子模式下持续轮询：外部进程直接写表，进程必须一直在看
    timer:sleep(80),
    ?assert(is_reference(poll_ref(Pid))),
    ?assertMatch(#{mode := shadow}, moderation_shadow:status()),
    ok = moderation_shadow:set_mode(legacy),
    await(fun() -> poll_ref(Pid) =:= undefined end, 200),
    timer:sleep(40),
    ?assertEqual(undefined, poll_ref(Pid)),
    ?assertMatch(#{mode := legacy}, moderation_shadow:status()).

direct_mode_off_discards_queued(#{pid := Pid}) ->
    Modules = [moderation_detector_http, moderation_detector_grpc, elib_metric],
    lists:foreach(fun(M) -> meck:new(M, [non_strict]) end, Modules),
    meck:expect(elib_metric, increment, fun(_, _, _) -> ok end),
    Fields = [{<<"content">>, <<"synthetic">>}],
    try
        ok = sys:suspend(Pid),
        ?assertEqual(accepted, moderation_shadow:submit(moment_post, Fields, #{})),
        ok = application:set_env(imboy, moderation_detector, [{mode, legacy}, {transport, grpc}]),
        ?assertEqual(dropped, moderation_shadow:submit(moment_post, Fields, #{})),
        ok = sys:resume(Pid),
        await(fun() -> poll_ref(Pid) =:= undefined end, 200),
        ?assertMatch(#{queued := 0, running := 0}, moderation_shadow:status()),
        ?assertEqual([], meck:history(moderation_detector_http)),
        ?assertEqual([], meck:history(moderation_detector_grpc))
    after
        _ = try sys:resume(Pid) catch _:_ -> ok end,
        lists:foreach(fun(M) -> meck:unload(M) end, lists:reverse(Modules))
    end.

invalid_boot_mode_is_logged(#{pid := Pid, holder := Holder}) ->
    ?assertMatch(#{mode := legacy}, moderation_shadow:status()),
    ?assert(
        lists:member(
            {error, ["textguard_invalid_mode_fallback", bogus]},
            logged(Holder)
        )
    ),
    await(fun() -> poll_ref(Pid) =:= undefined end, 200).
