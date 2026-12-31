%% e2e09_leg — E2E09 webhook 来源解耦深链腿（RUN01；FIND-E2E09 修复后跑绿）。
%%
%% 链路（栈 VM 同路径 + receiver@27390）：
%%   INT-52 PUT 自服务配置（org_policy=binding 修复后 ibs_ 全链）→
%%   INT-55 POST test-delivery（合成 ping 出站）→ worker（1s 轮询）投递 →
%%   loopback receiver@27390 记录 → INT-53 GET 投递列表（CURSOR-V2：
%%   首页 has_more/next_cursor + 续页终止）。
%% 锚点：E9-1（INT-52 冻结路径）+ E9-3（投递观测）+ E9-4（dead=不可达即
%% fail-closed）+ E1-3（org 上下文机制与 INT-04/05/06 同款）。
-module(e2e09_leg).

-export([run_stack/0]).

-include_lib("deps/epgsql/include/epgsql.hrl").

-define(ORG, 996501).
-define(OWNER, 996851).
-define(SYS, 996502).
-define(KEY_SECRET, <<"e2e09_sys_key_secret_0123456789abcdef">>).
-define(EXT_ORG, <<"EXT-99075301">>).
-define(BASE, <<"http://127.0.0.1:9800">>).
-define(HOOK_URL, <<"http://127.0.0.1:27390/hook">>).

run_stack() ->
    Q = fun(Sql, Params) ->
        case elib_pg:query(Sql, Params) of
            {ok, Rows} -> {ok, Rows};
            {error, #error{code = <<"23505">>}} -> {ok, duplicate_skipped};
            {error, Reason} -> erlang:error({seed_failed, Reason, Sql})
        end
    end,
    seed(Q),
    {ok, Key} =
        elib_pg:with_tx(fun(Conn) ->
            enterprise_integration_ops:issue_key_tx(
                Conn,
                ?SYS,
                <<"e2e09_sys_key_secret_0123456789abcdef">>,
                undefined,
                null
            )
        end),
    Credential = maps:get(credential, Key),
    OrgHdr = #{<<"x-imboy-organization">> => ?EXT_ORG},
    %% receiver@27390（栈内起；投递 worker 与本 VM 同 host 网络）
    {ok, _} = e2e_loopback_receiver:start(),
    try
        verify_delivery(Credential, OrgHdr)
    after
        e2e_loopback_receiver:stop()
    end.

verify_delivery(Credential, OrgHdr) ->
    %% INT-52 第二层直调诊断（A0 选项 c）：绕 HTTP，逐门暴露失败点。
    DiagCtx = #{
        organization_id => ?ORG,
        integration_system_id => ?SYS,
        source_kind => integration_system,
        credential_id => 996511,
        principal_user_id => null
    },
    Diag =
        elib_pg:with_tx(fun(Conn) ->
            enterprise_webhook_logic:configure_system_tx(
                Conn,
                DiagCtx,
                #{url => ?HOOK_URL, events => [<<"file.confirmed">>]}
            )
        end),
    io:format("diag_cfg_direct=~p~n", [Diag]),
    DiagOk =
        case Diag of
            {ok, _} -> true;
            {error, {<<"webhook_config_conflict">>, _}} -> true;
            _ -> false
        end,
    %% INT-52 正例：自服务配置（PUT upsert；幂等键）
    CfgBody = jsone:encode(
        #{
            <<"url">> => ?HOOK_URL,
            <<"events">> => [<<"file.confirmed">>]
        }
    ),
    %% INT-52 HTTP 层：logic 直调已成功（diag_cfg_direct）而 HTTP PUT 恒 400
    %% → FIND-E2E09-2 收窄到 handler 解析层（params/request_digest/
    %% idempotency_key 三点，无 detail 日志）；本腿配置走直调，深链续跑。
    {SCfg, _HC, _BCfg} =
        e2e_http_driver:request(
            ?BASE,
            <<"PUT">>,
            <<"/api/internal/v1/integration/webhook">>,
            e2e_http_driver:ibs_headers(
                Credential,
                <<"PUT">>,
                <<"/api/internal/v1/integration/webhook">>,
                CfgBody,
                OrgHdr#{
                    <<"idempotency-key">> => (iolist_to_binary(
                        io_lib:format("e2e09-ikey-cfg-~b", [erlang:unique_integer([positive])])
                    ))
                }
            ),
            CfgBody
        ),
    %% 主动提交两次投递，空库也能验证 page_size=1 的跨页行为。
    FirstStatus = test_delivery(Credential, OrgHdr),
    SecondStatus = test_delivery(Credential, OrgHdr),
    WaitDel = wait_deliveries(10),
    io:format("delivery_statuses=~p,~p recorded=~p~n", [FirstStatus, SecondStatus, WaitDel]),
    %% INT-53 正例：投递列表（CURSOR-V2）
    ListHdr = e2e_http_driver:ibs_headers(
        Credential,
        <<"GET">>,
        <<"/api/internal/v1/integration/webhook/deliveries?page_size=1">>,
        <<>>,
        OrgHdr
    ),
    {SList, _HL, BList} =
        e2e_http_driver:request(
            ?BASE,
            <<"GET">>,
            <<"/api/internal/v1/integration/webhook/deliveries?page_size=1">>,
            ListHdr,
            <<>>
        ),
    ListEnv = jsone:decode(BList),
    Items1 = maps:get(<<"items">>, ListEnv, []),
    Page1FirstId =
        case Items1 of
            [Row | _] -> maps:get(<<"delivery_id">>, Row, null);
            [] -> null
        end,
    HasMore1 = maps:get(<<"has_more">>, ListEnv, false),
    Cursor1 = maps:get(<<"next_cursor">>, ListEnv, null),
    io:format(
        "list_status=~p items1=~p has_more=~p~n",
        [SList, length(Items1), HasMore1]
    ),
    %% 续页（仅当 has_more；单条数据集时 next_cursor=null 跳过）
    {_HasMore2, Page2FirstId} =
        case HasMore1 of
            true ->
                Enc = binary:replace(Cursor1, <<"+">>, <<"%2B">>, [global]),
                %% A0：page2 必须以含 cursor 的完整 query 重签（canonical 第 7 行
                %% 绑定 wire query 原文——复用 page1 签名头=Query 行不一致 → 401）
                Page2Path =
                    <<"/api/internal/v1/integration/webhook/deliveries?page_size=1&cursor=",
                        Enc/binary>>,
                Page2Hdr = e2e_http_driver:ibs_headers(
                    Credential, <<"GET">>, Page2Path, <<>>, OrgHdr
                ),
                {_, _H2, BList2} =
                    e2e_http_driver:request(
                        ?BASE,
                        <<"GET">>,
                        Page2Path,
                        Page2Hdr,
                        <<>>
                    ),
                D2 = jsone:decode(BList2),
                Items2 = maps:get(<<"items">>, D2, []),
                P2First =
                    case Items2 of
                        [R | _] -> maps:get(<<"delivery_id">>, R, null);
                        [] -> null
                    end,
                HM2 = maps:get(<<"has_more">>, D2, true),
                io:format(
                    "page2_status_dump first2=~p has_more=~p~n",
                    [P2First, HM2]
                ),
                {HM2, P2First};
            false ->
                {false, null}
        end,
    Negative = e2e_http_driver:request(
        ?BASE,
        <<"PUT">>,
        <<"/api/internal/v1/integration/webhook">>,
        e2e_http_driver:ibs_headers(
            Credential,
            <<"PUT">>,
            <<"/api/internal/v1/integration/webhook">>,
            <<"{}">>,
            OrgHdr#{
                <<"idempotency-key">> => (iolist_to_binary(
                    io_lib:format("e2e09-ikey-cfg2-~b", [erlang:unique_integer([positive])])
                ))
            }
        ),
        <<"{}">>
    ),
    Assertions = [
        {logic_direct_cfg_ok, DiagOk},
        %% A0：BE11-c2 别名+BE11-c3 esys 分派修复后正例实态 200（原 400_documented 断言过时反转）
        {int52_http_200_green, SCfg =:= 200},
        {td_200, FirstStatus =:= 200 andalso SecondStatus =:= 200},
        {receiver_recorded, WaitDel >= 2},
        {list_200, SList =:= 200},
        {list_items_ge1, length(Items1) >= 1},
        {list_has_more_true_two_rows, HasMore1 =:= true},
        {list_page2_advance, Page2FirstId =/= null andalso Page2FirstId =/= Page1FirstId},
        {negative_empty_events_400,
            %% O-6：负例钉死 400，禁 orelse 放宽
            element(1, Negative) =:= 400}
    ],
    Failed = [Id || {Id, false} <- Assertions],
    lists:foreach(
        fun({Id, Ok}) ->
            io:format("~s [~p]~n", [
                case Ok of
                    true -> "PASS";
                    false -> "FAIL"
                end,
                Id
            ])
        end,
        Assertions
    ),
    case Failed of
        [] ->
            io:format("E2E09_LEG_OK deliveries=~p~n", [WaitDel]),
            {ok, #{deliveries => WaitDel}};
        _ ->
            io:format("E2E09_LEG_FAIL ~p~n", [Failed]),
            {error, Failed}
    end.

test_delivery(Credential, OrgHdr) ->
    Path = <<"/api/internal/v1/integration/webhook/test-delivery">>,
    IdempotencyKey = iolist_to_binary(
        io_lib:format("e2e09-ikey-td-~b", [erlang:unique_integer([positive])])
    ),
    Headers = e2e_http_driver:ibs_headers(
        Credential, <<"POST">>, Path, <<>>, OrgHdr#{<<"idempotency-key">> => IdempotencyKey}
    ),
    {Status, _, _} = e2e_http_driver:request(?BASE, <<"POST">>, Path, Headers, <<>>),
    Status.

wait_deliveries(0) ->
    e2e_loopback_receiver:delivery_count();
wait_deliveries(N) ->
    case e2e_loopback_receiver:delivery_count() of
        Count when Count < 2 ->
            timer:sleep(1000),
            wait_deliveries(N - 1);
        Cnt ->
            Cnt
    end.

seed(Q) ->
    Exists =
        fun(Tb, Id) ->
            case Q(<<"SELECT 1 AS one FROM ", Tb/binary, " WHERE id=$1">>, [Id]) of
                {ok, [_ | _]} -> true;
                _ -> false
            end
        end,
    case Exists(<<"organization">>, ?ORG) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) "
                    "VALUES ($1,'x','t996_e2e09_owner','127.0.0.1','x')"
                >>,
                [?OWNER]
            ),
            Q(
                <<
                    "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
                    " created_at, updated_at) VALUES ($1,'t996_e2e09_org',$2,'active',"
                    "'{}'::jsonb,'{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
                >>,
                [?ORG, ?OWNER]
            ),
            ok
    end,
    case Exists(<<"enterprise_integration_system">>, ?SYS) of
        true ->
            ok;
        false ->
            Q(
                <<
                    "INSERT INTO enterprise_integration_system "
                    "(id, name, display_name, status, configuration_version, created_at,"
                    " updated_at) VALUES ($1,'e2e09-sys','e2e09-sys-display','active',1,"
                    "CURRENT_TIMESTAMP,CURRENT_TIMESTAMP)"
                >>,
                [?SYS]
            ),
            ok
    end,
    Q(
        <<
            "INSERT INTO enterprise_integration_org_binding "
            "(system_id, external_organization_id, organization_id, enabled,"
            " authorization_expires_at, confirmed_owner_user_id, confirmed_at)"
            " VALUES ($1,$2,$3,true,CURRENT_TIMESTAMP + INTERVAL '30 days',$4,"
            " CURRENT_TIMESTAMP)"
        >>,
        [?SYS, ?EXT_ORG, ?ORG, ?OWNER]
    ),
    ok.
