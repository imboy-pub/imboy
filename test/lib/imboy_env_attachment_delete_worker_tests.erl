-module(imboy_env_attachment_delete_worker_tests).

%%%===================================================================
%%% @doc 附件删除 worker 开关：
%%% IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED -> {imboy, attachment_delete_worker_enabled}。
%%%
%%% 代码缺省关闭（关闭时 delete_intent 附件的字节不会被物理删除，删除记录后的
%%% 存储清理一直停在 pending）；生产部署模板（compose 生产档 / helm / native-shell）
%%% 缺省开启，dev/test 档保持关闭，容器部署经本变量覆盖。
%%% 缺失/空值保留部署配置，非法值 fail-fast（对齐其余布尔覆盖）。
%%% @end
%%%===================================================================

-include_lib("eunit/include/eunit.hrl").

-define(FLAG, "IMBOY_ATTACHMENT_DELETE_WORKER_ENABLED").
-define(KEY, attachment_delete_worker_enabled).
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
    Saved = application:get_env(imboy, ?KEY),
    os:unsetenv(?FLAG),
    application:set_env(imboy, ?KEY, ?SENTINEL),
    Saved.

cleanup(undefined) ->
    os:unsetenv(?FLAG),
    application:unset_env(imboy, ?KEY);
cleanup({ok, Value}) ->
    os:unsetenv(?FLAG),
    application:set_env(imboy, ?KEY, Value).

flag_unset_keeps_configured_value() ->
    ?assertEqual(ok, imboy_env:override_attachment_delete_worker()),
    ?assertEqual({ok, ?SENTINEL}, application:get_env(imboy, ?KEY)).

flag_empty_keeps_configured_value() ->
    os:putenv(?FLAG, ""),
    ?assertEqual(ok, imboy_env:override_attachment_delete_worker()),
    ?assertEqual({ok, ?SENTINEL}, application:get_env(imboy, ?KEY)).

flag_true_enables_worker() ->
    os:putenv(?FLAG, "true"),
    ?assertEqual(ok, imboy_env:override_attachment_delete_worker()),
    ?assertEqual({ok, true}, application:get_env(imboy, ?KEY)).

flag_false_disables_worker() ->
    os:putenv(?FLAG, "false"),
    ?assertEqual(ok, imboy_env:override_attachment_delete_worker()),
    ?assertEqual({ok, false}, application:get_env(imboy, ?KEY)).

flag_accepts_1_0_and_case() ->
    lists:foreach(
        fun({Raw, Expected}) ->
            os:putenv(?FLAG, Raw),
            ?assertEqual(ok, imboy_env:override_attachment_delete_worker()),
            ?assertEqual({ok, Expected}, application:get_env(imboy, ?KEY))
        end,
        [{"1", true}, {"0", false}, {" TRUE ", true}, {"False", false}]
    ).

invalid_flag_value_is_rejected() ->
    os:putenv(?FLAG, "yes"),
    ?assertError(
        {invalid_env, ?FLAG, "yes"},
        imboy_env:override_attachment_delete_worker()
    ),
    %% 拒启前不留下半套覆盖。
    ?assertEqual({ok, ?SENTINEL}, application:get_env(imboy, ?KEY)).
