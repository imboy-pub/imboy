-module(user_denylist_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% Run the unchanged unit body in an isolated peer; the parent app is untouched.
-define(LOCAL_MOCKS(Configs, Test),
    {timeout, 45, fun() ->
        pure_mock_fixture:run(fun() -> pure_mock_fixture:with_mocks(Configs, Test) end)
    end}
).
-define(LOCAL_MOCK(Module, Expectations, Test),
    ?LOCAL_MOCKS([{Module, Expectations}], Test)
).

%%% @doc user_denylist_logic 模块测试
add_to_denylist_success_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_denylist_ds, [
                {'add', 3, fun(_Uid, _DeniedUid, _Remark) -> {ok, 1} end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> 1000000 end}
            ]},
            {imboy_cache, [
                {'invalidate', 1, fun(_Key) -> ok end}
            ]}
        ],
        fun() ->
            Result = user_denylist_logic:add(100, 101, <<"原因"/utf8>>),
            %% BUG-008（API 验收 2026-12-19）后合同：add/2 失败不再 erlang:error
            %% 崩进程，成功返回 {ok, Now}（elib_dt:now mock=1000000），add/3 透传。
            ?assertEqual({ok, 1000000}, Result)
        end
    ).

remove_from_denylist_success_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_denylist_ds, [
                {'remove', 2, fun(_Uid, _DeniedUid) -> ok end}
            ]},
            {imboy_cache, [
                {'invalidate', 1, fun(_Key) -> ok end}
            ]}
        ],
        fun() ->
            Result = user_denylist_logic:remove(100, 101),
            ?assertEqual(ok, Result)
        end
    ).

in_denylist_true_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_denylist_ds, [
                {'in_denylist', 2, fun(_Uid, _DeniedUid) -> 1 end}
            ]},
            {imboy_cache, [
                {'memo', 3, fun(Fun, _Key, _TTL) -> Fun() end}
            ]}
        ],
        fun() ->
            Result = user_denylist_logic:in_denylist(100, 101),
            ?assertEqual(1, Result)
        end
    ).

%% B-01：双向拉黑判定（邀请撮合门）
blocked_between_true_when_inviter_blocked_invitee_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_denylist_ds, [
                {'in_denylist', 2, fun
                    (100, 101) -> 1;
                    (_, _) -> 0
                end}
            ]},
            {imboy_cache, [
                {'memo', 3, fun(Fun, _Key, _TTL) -> Fun() end}
            ]}
        ],
        fun() ->
            ?assertEqual(true, user_denylist_logic:blocked_between(100, 101)),
            ?assertEqual(false, user_denylist_logic:blocked_between(300, 400))
        end
    ).

blocked_between_true_when_invitee_blocked_inviter_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_denylist_ds, [
                {'in_denylist', 2, fun
                    (101, 100) -> 1;
                    (_, _) -> 0
                end}
            ]},
            {imboy_cache, [
                {'memo', 3, fun(Fun, _Key, _TTL) -> Fun() end}
            ]}
        ],
        fun() ->
            %% 反向：被邀请方拉黑了邀请方，同样拒绝撮合
            ?assertEqual(true, user_denylist_logic:blocked_between(100, 101))
        end
    ).

blocked_between_fail_closed_on_db_error_test_() ->
    ?LOCAL_MOCKS(
        [
            {user_denylist_ds, [
                {'in_denylist', 2, fun(_, _) -> erlang:error(pg_down) end}
            ]},
            {imboy_cache, [
                {'memo', 3, fun(Fun, _Key, _TTL) -> Fun() end}
            ]}
        ],
        fun() ->
            %% 邀请链 fail-closed：DB 异常按存在拉黑拒绝（对齐 B-01 测试矩阵口径）
            ?assertEqual(true, user_denylist_logic:blocked_between(100, 101))
        end
    ).
