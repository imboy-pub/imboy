%%% @doc i152 聚焦回归：list_by_system_tx SQL 构造。
%%% 缺陷史：WhereExtra 曾是无 `/binary` 说明符的隐式段——Erlang 构造位语法
%%% 下隐式段默认 integer/8，已绑定二进制（含 `<<>>` 空二进制）入段即
%%% badarg（i152 探针实证两条腿全崩，编译模块复现）。修复为显式
%%% `WhereExtra/binary`。本套件 meck elib_pg:query 捕获 SQL/参数，
%%% 钉死「无 badarg + 两腿占位符/参数位形」断言。
-module(enterprise_webhook_config_repo_tests).

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

-define(SYS_ID, 991301).

%%%===================================================================
%%% helper：meck elib_pg:query 捕获 (Sql, Params) 后按需回放
%%%===================================================================

capture_query(TestFun) ->
    Self = self(),
    meck:new(elib_pg, [passthrough, no_link, unstick]),
    meck:expect(elib_pg, query, fun(_Conn, Sql, Params) ->
        Self ! {i152_captured, Sql, Params},
        {ok, []}
    end),
    try
        TestFun(),
        receive
            {i152_captured, Sql, Params} -> {Sql, Params}
        after 2000 -> erlang:error(no_query_captured)
        end
    after
        meck:unload(elib_pg)
    end.

%%%===================================================================
%%% 无 status 过滤腿（undefined）
%%%===================================================================

list_no_filter_builds_sql_without_badarg_test_() ->
    ?TEST_SIMPLE(fun() ->
        {Sql, Params} = capture_query(fun() ->
            Ret =
                enterprise_webhook_config_repo:list_by_system_tx(
                    fake_conn, ?SYS_ID, undefined, 0, 10
                ),
            ?assertEqual({ok, []}, Ret)
        end),
        %% 修复前：本腿在 Sql 构造即 badarg，捕获不到任何查询。
        ?assert(nomatch =/= binary:match(Sql, <<"WHERE c.integration_system_id = $1">>)),
        ?assert(nomatch =:= binary:match(Sql, <<" AND c.status = $">>)),
        ?assert(nomatch =/= binary:match(Sql, <<"LIMIT $2">>)),
        ?assert(nomatch =/= binary:match(Sql, <<"OFFSET $3">>)),
        ?assertEqual([?SYS_ID, 10, 0], Params)
    end).

%%%===================================================================
%%% 带 status 过滤腿（整数过滤）
%%%===================================================================

list_with_filter_builds_sql_without_badarg_test_() ->
    ?TEST_SIMPLE(fun() ->
        {Sql, Params} = capture_query(fun() ->
            Ret =
                enterprise_webhook_config_repo:list_by_system_tx(
                    fake_conn, ?SYS_ID, 1, 0, 10
                ),
            ?assertEqual({ok, []}, Ret)
        end),
        ?assert(nomatch =/= binary:match(Sql, <<"WHERE c.integration_system_id = $1">>)),
        ?assert(nomatch =/= binary:match(Sql, <<" AND c.status = $2">>)),
        %% 过滤腿分页占位符后移一位
        ?assert(nomatch =/= binary:match(Sql, <<"LIMIT $3">>)),
        ?assert(nomatch =/= binary:match(Sql, <<"OFFSET $4">>)),
        ?assertEqual([?SYS_ID, 1, 10, 0], Params)
    end).
