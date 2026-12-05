%% enterprise_webhook_cursor_system_tests
%% BE15-c1 — INT-53（GET /api/internal/v1/integration/webhook/deliveries）
%% CURSOR-V2 keyset system 族读面测试腿（GI-22 处置：GI-22=INT-53 同端点
%% 两编号，INT01-FROZEN F-10「端点缺」以已落 INT-53 销项——本模块钉住
%% 编号映射 + system 族游标方言对外契约）。
%%
%% 单元层真链路：logic ↔ 真 enterprise_cursor_v2（非 mock）；仓储 meck
%% （无 PG 依赖；配方同 enterprise_webhook_cursor_tests 的 App 族姊妹篇）。
%% 契约钉点：
%%   * 注册表：GET 该路径 → INT-53 + domain=integration_system + org_policy=binding
%%   * 旧 offset 参数（page/size）→ {error, {<<"cursor_required_v1">>, _}}，
%%     仓储零触达
%%   * 首页/续页：pivot {created_at, delivery_id} 原样透传 repo；has_more
%%     多取一行判定；末页 next_cursor=null
%%   * 绑定：family=webhook_deliveries_system + (org, system, filter) 逐字段
%%     对照——外族（App 族）/外来 org /外来 system 游标一律
%%     {error, {<<"invalid_request">>, _}}（400，不回显原因）
-module(enterprise_webhook_cursor_system_tests).

-include_lib("eunit/include/eunit.hrl").

-define(KEY_CFG, enterprise_internal_cursor_signing_key).
-define(KEY, <<"be15c1_cursor_signing_key_0123456789abcdef">>).

-define(ORG, 984601).
-define(SYS, 984602).
-define(CTX, #{organization_id => ?ORG, integration_system_id => ?SYS}).

-define(FAMILY, <<"webhook_deliveries_system">>).
-define(PATH, <<"/api/internal/v1/integration/webhook/deliveries">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

setup() ->
    ok = application:set_env(imboy, ?KEY_CFG, ?KEY),
    meck:new(enterprise_webhook_repo, [no_passthrough_cover]),
    ok.

teardown(_) ->
    try
        meck:unload(enterprise_webhook_repo)
    catch
        _:_ -> ok
    end,
    application:unset_env(imboy, ?KEY_CFG),
    ok.

%%%===================================================================
%%% ① GI-22=INT-53 编号钉死（处置机械证据）
%%%===================================================================

gi22_alias_pin_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        {ok, Route} = enterprise_internal_routes:match(<<"GET">>, ?PATH),
        ?assertEqual(<<"INT-53">>, maps:get(id, Route)),
        ?assertEqual(integration_system, maps:get(domain, Route)),
        %% FIND-BE20-1：org_policy 随 E2E09（A0 拍板，F-6）翻 binding——
        %% per-(system,org) 企业域合同（anchor_scan E2E09 pin 同口径）。
        ?assertEqual(binding, maps:get(org_policy, Route)),
        ?assertEqual(<<"GET">>, maps:get(method, Route)),
        ok
    end}.

%%%===================================================================
%%% ② legacy offset 参数 → versioned 400
%%%===================================================================

legacy_offset_params_rejected_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        ?assertMatch(
            {error, {<<"cursor_required_v1">>, _}},
            enterprise_webhook_logic:deliveries_system_tx(test_conn, ?CTX, #{page => 1}, 20)
        ),
        ?assertMatch(
            {error, {<<"cursor_required_v1">>, _}},
            enterprise_webhook_logic:deliveries_system_tx(test_conn, ?CTX, #{size => 20}, 20)
        ),
        ?assertEqual(0, repo_page_calls(), "旧 offset 参数不得触达仓储")
    end}.

%%%===================================================================
%%% ③ 首页/续页：pivot 透传 + 末页终止
%%%===================================================================

system_page_walk_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        meck:expect(
            enterprise_webhook_repo,
            page_deliveries_system_tx,
            fun
                (_Conn, ?ORG, ?SYS, undefined, undefined, 2) ->
                    {ok, [row(ts(2), <<"d-02">>), row(ts(1), <<"d-01">>)]};
                (_Conn, ?ORG, ?SYS, undefined, Pivot, 2) ->
                    put(t_pivot, Pivot),
                    {ok, [row(ts(1), <<"d-01">>)]}
            end
        ),
        {ok, P1} =
            enterprise_webhook_logic:deliveries_system_tx(test_conn, ?CTX, #{page_size => 1}, 20),
        %% system 族页信封：items/page_size/has_more/next_cursor（无 summary——
        %% 信封键集封闭，与 App 族 summary 面有意区分）
        ?assertEqual([<<"d-02">>], item_ids(P1)),
        ?assertEqual(true, maps:get(<<"has_more">>, P1)),
        ?assertEqual(1, maps:get(<<"page_size">>, P1)),
        ?assertEqual(
            [<<"has_more">>, <<"items">>, <<"next_cursor">>, <<"page_size">>],
            lists:sort(maps:keys(P1))
        ),
        C1 = maps:get(<<"next_cursor">>, P1),
        ?assert(is_binary(C1), "has_more 页必须签发下一页游标"),
        ?assertEqual(2, length(binary:split(C1, <<".">>, [global]))),
        [EncP, EncM] = binary:split(C1, <<".">>, [global]),
        ?assertEqual(nomatch, binary:match(EncP, <<"=">>)),
        ?assertEqual(nomatch, binary:match(EncM, <<"=">>)),
        %% 续页：pivot = 游标 sort_tuple（上一页末行，created_at DESC,
        %% delivery_id DESC；repo 收 {CreatedAt, DeliveryId} keyset 边界）
        {ok, P2} =
            enterprise_webhook_logic:deliveries_system_tx(
                test_conn, ?CTX, #{cursor => C1, page_size => 1}, 20
            ),
        ?assertEqual({ts(2), <<"d-02">>}, erase(t_pivot)),
        ?assertEqual(false, maps:get(<<"has_more">>, P2)),
        ?assertEqual(null, maps:get(<<"next_cursor">>, P2)),
        ?assertEqual([<<"d-01">>], item_ids(P2)),
        ok
    end}.

%%%===================================================================
%%% ④ 绑定：外族/外来 org/外来 system 游标一律拒
%%%===================================================================

foreign_bind_cursor_rejected_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        Now = os:system_time(second),
        AppFamily = payload(<<"webhook_deliveries">>, ?ORG, ?SYS, #{}, Now),
        ForeignOrg = payload(?FAMILY, ?ORG + 1, ?SYS, #{}, Now),
        ForeignSys = payload(?FAMILY, ?ORG, ?SYS + 1, #{}, Now),
        ForeignFilter = payload(?FAMILY, ?ORG, ?SYS, #{<<"status">> => <<"dead">>}, Now),
        lists:foreach(
            fun(Payload) ->
                {ok, Cursor} = enterprise_cursor_v2:sign(Payload, ?KEY),
                ?assertMatch(
                    {error, {<<"invalid_request">>, _}},
                    enterprise_webhook_logic:deliveries_system_tx(
                        test_conn, ?CTX, #{cursor => Cursor}, 20
                    )
                )
            end,
            [AppFamily, ForeignOrg, ForeignSys, ForeignFilter]
        ),
        ?assertEqual(0, repo_page_calls(), "绑定拒绝不得触达仓储")
    end}.

%%%===================================================================
%%% Internal
%%%===================================================================

%% 行夹具：created_at 用定长可比 binary（repo 层是 RFC3339 binary，形状无差）
ts(N) ->
    <<"2026-12-03T00:00:0", (integer_to_binary(N))/binary, ".000000+00:00">>.

row(CreatedAt, Id) ->
    #{
        <<"delivery_id">> => Id,
        <<"event_type">> => <<"file.confirmed">>,
        <<"status">> => <<"success">>,
        <<"attempt_count">> => 1,
        <<"webhook_host">> => <<"hook.example.com">>,
        <<"created_at">> => CreatedAt,
        <<"updated_at">> => CreatedAt
    }.

item_ids(Page) ->
    [maps:get(<<"delivery_id">>, I) || I <- maps:get(<<"items">>, Page)].

payload(Family, OrgId, SystemId, Filter, IssuedAt) ->
    enterprise_cursor_v2:build_payload(
        Family, OrgId, SystemId, Filter, [ts(1), <<"d-01">>], IssuedAt
    ).

repo_page_calls() ->
    meck:num_calls(enterprise_webhook_repo, page_deliveries_system_tx, 6).
