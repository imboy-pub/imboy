-module(imboy_env_talk_record_worker_tests).

%%%===================================================================
%%% @doc 面聊记录后台作业 worker 开关：
%%% IMBOY_TALK_RECORD_JOB_WORKER_ENABLED -> {imboy, talk_record_job_worker_enabled}。
%%%
%%% worker 关闭时 talk_record_job 队列不被消费（录完的记录停在 assembling、
%%% 删除后的清理不推进）；容器部署无 sys.config 可写，只能经本变量开启。
%%% 缺失/空值保留部署配置，非法值 fail-fast（对齐其余布尔覆盖）。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").

-define(FLAG, "IMBOY_TALK_RECORD_JOB_WORKER_ENABLED").
-define(SENTINEL, configured_value_sentinel).

override_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun flag_unset_keeps_configured_value/0,
        fun flag_empty_keeps_configured_value/0,
        fun flag_true_enables_worker/0,
        fun flag_false_disables_worker/0,
        fun flag_accepts_1_0_and_case/0,
        fun invalid_flag_value_is_rejected/0
    ]}.

setup() ->
    Saved = application:get_env(imboy, talk_record_job_worker_enabled),
    os:unsetenv(?FLAG),
    application:set_env(imboy, talk_record_job_worker_enabled, ?SENTINEL),
    Saved.

cleanup(undefined) ->
    os:unsetenv(?FLAG),
    application:unset_env(imboy, talk_record_job_worker_enabled);
cleanup({ok, Value}) ->
    os:unsetenv(?FLAG),
    application:set_env(imboy, talk_record_job_worker_enabled, Value).

flag_unset_keeps_configured_value() ->
    ?assertEqual(ok, imboy_env:override_talk_record_job_worker()),
    ?assertEqual(
        {ok, ?SENTINEL},
        application:get_env(imboy, talk_record_job_worker_enabled)
    ).

flag_empty_keeps_configured_value() ->
    os:putenv(?FLAG, ""),
    ?assertEqual(ok, imboy_env:override_talk_record_job_worker()),
    ?assertEqual(
        {ok, ?SENTINEL},
        application:get_env(imboy, talk_record_job_worker_enabled)
    ).

flag_true_enables_worker() ->
    os:putenv(?FLAG, "true"),
    ?assertEqual(ok, imboy_env:override_talk_record_job_worker()),
    ?assertEqual(
        {ok, true},
        application:get_env(imboy, talk_record_job_worker_enabled)
    ).

flag_false_disables_worker() ->
    os:putenv(?FLAG, "false"),
    ?assertEqual(ok, imboy_env:override_talk_record_job_worker()),
    ?assertEqual(
        {ok, false},
        application:get_env(imboy, talk_record_job_worker_enabled)
    ).

flag_accepts_1_0_and_case() ->
    lists:foreach(
        fun({Raw, Expected}) ->
            os:putenv(?FLAG, Raw),
            ?assertEqual(ok, imboy_env:override_talk_record_job_worker()),
            ?assertEqual(
                {ok, Expected},
                application:get_env(imboy, talk_record_job_worker_enabled)
            )
        end,
        [{"1", true}, {"0", false}, {" TRUE ", true}, {"False", false}]
    ).

invalid_flag_value_is_rejected() ->
    os:putenv(?FLAG, "yes"),
    ?assertError(
        {invalid_env, ?FLAG, "yes"},
        imboy_env:override_talk_record_job_worker()
    ),
    %% 拒启前不留下半套覆盖。
    ?assertEqual(
        {ok, ?SENTINEL},
        application:get_env(imboy, talk_record_job_worker_enabled)
    ).
