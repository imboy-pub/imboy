-module(imboy_ws_action_registry_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% WS action 注册表测试（数据驱动路由的基石）
%% 验证：内置 action 注册、查表、动态注册（插件扩展）、unknown 兜底。

%% @doc 确保注册表 gen_server 已启动，并记录归属（套件隔离治理）。
%% app 未启动时本测试 start_link 的实例若不归还，会随测试进程正常退出
%% 遗留为不死孤儿（normal exit 信号被对端忽略），占住注册名后整轮
%% app 启动在 plugin_sup child 阶段必 {already_started}（run #11 实测）。
ensure_started() ->
    case imboy_ws_action_registry:start_link() of
        {ok, Pid} -> {owned, Pid};
        {error, {already_started, Pid}} -> {borrowed, Pid}
    end.

%% @doc 只回收本测试启动的实例；borrowed（app 所有）归其所有者。
stop_owned({owned, Pid}) ->
    try gen:stop(Pid, normal, 1000) of
        _ -> ok
    catch
        _:_ -> ok
    end;
stop_owned(_) ->
    ok.

%% @doc init_builtin 后内置 C2C/C2G action 可查
builtin_actions_test_() ->
    ?TEST_SIMPLE(fun() ->
        Reg = ensure_started(),
        ok = imboy_ws_action_registry:init_builtin(),
        %% C2C 内置 action
        ?assertEqual(
            {ok, {msg_journal_c2c_mutation_ingress, revoke}},
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"message_revoke">>)
        ),
        ?assertEqual(
            {ok, {msg_c2c_logic, c2c_edit_ack}},
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"message_edit_ack">>)
        ),
        ?assertEqual(
            {ok, {msg_journal_c2c_mutation_ingress, read}},
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"message_read">>)
        ),
        ?assertEqual(
            {ok, {msg_c2c_logic, prepare_journal_lease}},
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"journal_c2c_lease">>)
        ),
        %% C2G 内置 action
        ?assertEqual(
            {ok, {msg_journal_c2g_action, revoke_action}},
            imboy_ws_action_registry:lookup(<<"c2g">>, <<"message_revoke">>)
        ),
        ?assertEqual(
            {ok, {msg_journal_c2g_action, edit_action}},
            imboy_ws_action_registry:lookup(<<"c2g">>, <<"message_edit">>)
        ),
        ?assertEqual(
            {ok, {msg_journal_c2g_action, read_action}},
            imboy_ws_action_registry:lookup(<<"c2g">>, <<"message_read">>)
        ),
        stop_owned(Reg)
    end).

%% @doc 未注册的 action 返回 undefined
unknown_action_test_() ->
    ?TEST_SIMPLE(fun() ->
        Reg = ensure_started(),
        ok = imboy_ws_action_registry:init_builtin(),
        ?assertEqual(
            undefined,
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"no_such_action_xyz">>)
        ),
        ?assertEqual(
            undefined,
            imboy_ws_action_registry:lookup(<<"c2x">>, <<"message_revoke">>)
        ),
        stop_owned(Reg)
    end).

%% @doc 动态 register（插件扩展场景）后可查，且不影响内置
dynamic_register_test_() ->
    ?TEST_SIMPLE(fun() ->
        Reg = ensure_started(),
        ok = imboy_ws_action_registry:init_builtin(),
        ok = imboy_ws_action_registry:register(
            <<"c2c">>, <<"plugin_custom_action">>, {my_plugin_logic, handle}
        ),
        ?assertEqual(
            {ok, {my_plugin_logic, handle}},
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"plugin_custom_action">>)
        ),
        %% 内置 action 仍在
        ?assertEqual(
            {ok, {msg_journal_c2c_mutation_ingress, revoke}},
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"message_revoke">>)
        ),
        stop_owned(Reg)
    end).

%% @doc unregister 后查不到
unregister_test_() ->
    ?TEST_SIMPLE(fun() ->
        Reg = ensure_started(),
        ok = imboy_ws_action_registry:init_builtin(),
        ok = imboy_ws_action_registry:register(
            <<"c2c">>, <<"temp_action">>, {temp_mod, temp_fn}
        ),
        ?assertEqual(
            {ok, {temp_mod, temp_fn}},
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"temp_action">>)
        ),
        ok = imboy_ws_action_registry:unregister(<<"c2c">>, <<"temp_action">>),
        ?assertEqual(
            undefined,
            imboy_ws_action_registry:lookup(<<"c2c">>, <<"temp_action">>)
        ),
        stop_owned(Reg)
    end).
