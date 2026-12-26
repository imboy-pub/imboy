%% test_pg_guard 的行为测试：共享 dev PG 端口（4323/15432）默认拒绝、
%% 显式放行（IMBOY_ALLOW_SHARED_PG=1）与 CI runner 豁免（GITHUB_ACTIONS=true）。
%% 环境变量在用例内临时改写并在 cleanup 恢复（os:putenv 影响全 VM，
%% 保存-恢复保证不影响同一 VM 里的其他套件）。
-module(test_pg_guard_tests).
-include_lib("eunit/include/eunit.hrl").

-define(GUARD_ENV_VARS, ["IMBOY_ALLOW_SHARED_PG", "GITHUB_ACTIONS"]).

test_pg_guard_test_() ->
    {setup, fun save_guard_env/0, fun restore_guard_env/1, fun(_Saved) ->
        [
            {"4323/15432 refused without opt-in", fun refused_without_opt_in/0},
            {"4323 allowed with IMBOY_ALLOW_SHARED_PG=1", fun allowed_with_opt_in/0},
            {"GITHUB_ACTIONS runner exempt (CI-local 4323 container)", fun ci_runner_exempt/0},
            {"non-shared ports never refused", fun non_shared_ports_pass/0},
            {"non-integer port (unix socket form) never refused", fun socket_form_pass/0},
            {"shared_pg_port predicate matches the deny set", fun predicate_matches/0}
        ]
    end}.

refused_without_opt_in() ->
    meck_env(""),
    ?assertError({shared_pg_refused, 4323, _}, test_pg_guard:refuse_shared_pg(4323)),
    ?assertError({shared_pg_refused, 15432, _}, test_pg_guard:refuse_shared_pg("127.0.0.1", 15432)),
    %% 单参形态同样拒绝
    ?assertError({shared_pg_refused, 15432, _}, test_pg_guard:refuse_shared_pg(15432)).

allowed_with_opt_in() ->
    meck_env(""),
    os:putenv("IMBOY_ALLOW_SHARED_PG", "1"),
    ok = test_pg_guard:refuse_shared_pg(4323),
    ok = test_pg_guard:refuse_shared_pg(15432).

ci_runner_exempt() ->
    meck_env(""),
    os:putenv("GITHUB_ACTIONS", "true"),
    ok = test_pg_guard:refuse_shared_pg(4323),
    ok = test_pg_guard:refuse_shared_pg(15432).

non_shared_ports_pass() ->
    meck_env(""),
    ok = test_pg_guard:refuse_shared_pg(55432),
    ok = test_pg_guard:refuse_shared_pg(30001),
    ok = test_pg_guard:refuse_shared_pg("localhost", 15447).

socket_form_pass() ->
    meck_env(""),
    ok = test_pg_guard:refuse_shared_pg("{local, /tmp/.s.PGSQL.5432}", 0),
    ok = test_pg_guard:refuse_shared_pg("127.0.0.1", undefined).

predicate_matches() ->
    ?assert(test_pg_guard:shared_pg_port(4323)),
    ?assert(test_pg_guard:shared_pg_port(15432)),
    ?assertNot(test_pg_guard:shared_pg_port(55432)),
    ?assertNot(test_pg_guard:shared_pg_port(undefined)).

%% ------------------------------------------------------------------
%% Internal
%% ------------------------------------------------------------------

%% 把两个判定环境变量置为「未放行」形态（空串 / 非 true），保证用例
%% 判定不受外部环境影响（本地误 export、CI 注入 GITHUB_ACTIONS 等）。
meck_env(GithubActions) ->
    os:putenv("IMBOY_ALLOW_SHARED_PG", ""),
    os:putenv("GITHUB_ACTIONS", GithubActions).

save_guard_env() ->
    [{V, os:getenv(V)} || V <- ?GUARD_ENV_VARS].

restore_guard_env(Saved) ->
    %% 原本未设置的变量必须真正 unset，而不是残留 putenv 的值
    lists:foreach(
        fun
            ({V, false}) -> os:unsetenv(V);
            ({V, Val}) -> os:putenv(V, Val)
        end,
        Saved
    ),
    ok.
