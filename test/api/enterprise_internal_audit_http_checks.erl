%% Audit insertion failures must roll back the same real HTTP transaction.
-module(enterprise_internal_audit_http_checks).
-export([
    reset/0,
    assert_complete/0,
    http/6,
    request/5,
    directory_sync/1,
    directory_provision/1,
    oa_login/1,
    seats/1,
    binding/1,
    announcement_delivery/1,
    quiesce_background/0,
    restore_background/1
]).
-include_lib("eunit/include/eunit.hrl").

reset() ->
    put(?MODULE, []),
    ok.

assert_complete() ->
    Required = enterprise_internal_audit_policy:required_ids(),
    %% R09：INT-52/54/55 升格 required_audit（33 → 36）。
    ?assertEqual(36, length(Required)),
    Seen = seen(),
    ?assertEqual(
        lists:sort(Required),
        lists:sort(Seen),
        {missing_audit_operations, lists:sort(Required -- Seen), unexpected_audit_operations,
            lists:sort(Seen -- Required)}
    ),
    io:format("INTERNAL_REQUIRED_AUDIT_RESULT=ok operations=~B~n", [length(Required)]).

announcement_delivery(#{conn := C, port := Port} = S) ->
    Org = intbe02_http_support:fixture(org_a, S),
    {System, {ExternalOrg, Credential}} = enterprise_announcement_group_http_pg_tests:source(
        C, Org, <<"synthetic-audit-announcement-system">>
    ),
    ok = enterprise_announcement_target_grant_repo:replace_tx(C, System, Org, [{organization, Org}]),
    Headers = #{
        signed_credential => Credential,
        <<"x-imboy-organization">> => ExternalOrg,
        <<"idempotency-key">> => <<"t19-audit-matrix">>
    },
    Body = #{
        <<"title">> => <<"Audit matrix">>,
        <<"body">> => <<"Synthetic notice">>,
        <<"url">> => <<"https://oa.example.test/audit">>,
        <<"targets">> => [#{<<"type">> => <<"organization">>, <<"id">> => Org}]
    },
    http(C, Port, <<"POST">>, <<"/api/internal/v1/announcements/t19-audit-matrix">>, Body, Headers).

seats(S) ->
    Path = <<"/api/internal/v1/customer-service/seats">>,
    Workspace = intbe02_http_support:fixture(ws_a1, S),
    Created = request(
        S,
        <<"POST">>,
        Path,
        #{<<"workspace_id">> => Workspace, <<"business_identity_id">> => 995701},
        <<"audit-seat-create">>
    ),
    #{<<"business_identity_id">> := 995701, <<"version">> := Version} =
        jsone:decode(maps:get(body, Created)),
    Updated = request(
        S,
        <<"PATCH">>,
        <<Path/binary, "/995701">>,
        #{
            <<"workspace_id">> => Workspace,
            <<"expected_version">> => Version,
            <<"enabled">> => false
        },
        <<"audit-seat-update">>
    ),
    #{<<"enabled">> := false, <<"version">> := Next} = jsone:decode(maps:get(body, Updated)),
    ?assertEqual(Version + 1, Next).

directory_sync(#{conn := C} = S) ->
    %% R05 家族迁移：App 域 source 行随 R04 腿退役——种子换 ibs_ 系统域
    %% 行（INT-43 bootstrap 决议 (system, ext_org) 后同步落同一源）。
    Org = intbe02_http_support:fixture(org_a, S),
    SysId = maps:get(system_id, maps:get(sso, S)),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_directory_organization_source "
            "(integration_system_id,external_organization_id,organization_id,enabled) "
            "VALUES($1,'intapi-sso-ext-org',$2,true) ON CONFLICT DO NOTHING"
        >>,
        [SysId, Org]
    ),
    Reply = request(
        S,
        <<"POST">>,
        <<"/api/internal/v1/directory/sync">>,
        #{
            <<"organization">> => #{
                %% uq_edos_source_org：一个 (system, org) 只容一个源行——
                %% wiring 链内 admin exercise 已以 'intapi-sso-ext-org' 占住
                %% (SysId, Org) 槽位；DO NOTHING 幂等兼独立跑自备，版本经
                %% Spec version=2 前向推进。
                <<"external_id">> => <<"intapi-sso-ext-org">>,
                <<"name">> => <<"Synthetic audited directory">>,
                <<"version">> => 2
            },
            <<"departments">> => [],
            <<"persons">> => []
        },
        <<"audit-directory-sync">>
    ),
    ?assertEqual(200, maps:get(status, Reply)),
    ?assertEqual(
        #{<<"organization_id">> => Org, <<"synced">> => true},
        jsone:decode(maps:get(body, Reply))
    ),
    intbe02_http_support:cover(<<"INT-43">>, ok).

oa_login(State = #{conn := C, port := Port}) ->
    Path = <<"/api/internal/v1/oa/login/tickets">>,
    Auth = intbe02_sso_support:sys_headers(State),
    Params = #{
        <<"external_user_id">> => <<"audit-oa-login">>,
        <<"intent">> => <<"login">>,
        <<"code_challenge_method">> => <<"S256">>,
        <<"code_challenge">> => enterprise_oa_login_logic:pkce(
            <<"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk">>
        )
    },
    Post = fun(Body, Headers) ->
        intbe02_http_support:http(Port, <<"POST">>, Path, Body, Headers)
    end,
    assert_error(Post(Params, #{}), <<"invalid_credential">>),
    Before = snapshot(C),
    assert_error(Post(Params#{<<"intent">> => <<"invalid">>}, Auth), <<"invalid_request">>),
    ?assertEqual(Before, snapshot(C)),
    _ = http(C, Port, <<"POST">>, Path, Params, Auth),
    intbe02_http_support:cover(<<"INT-44">>, ok).

binding(#{conn := C, port := Port}) ->
    Name = <<"audit-integration-binding">>,
    {ok, #{<<"id">> := Sys}} = enterprise_integration_ops:create_system_tx(C, Name, Name, null),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Sys, 1, <<"active">>),
    Secret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, #{credential := Credential}} = enterprise_integration_ops:issue_key_tx(
        C, Sys, Secret, undefined, null
    ),
    Org = <<"audit-external-org">>,
    H = #{
        signed_credential => Credential,
        <<"x-imboy-organization">> => Org,
        <<"idempotency-key">> => <<"audit-binding">>
    },
    _ = http(
        C,
        Port,
        <<"POST">>,
        <<"/api/internal/v1/integration/bindings">>,
        #{<<"external_organization_id">> => Org},
        H
    ),
    intbe02_http_support:cover(<<"INT-51">>, ok).

%% INT-57（OA 免人工接入）审计演练腿：fresh ibs_ 系统 + 密钥自举一个外部
%% 组织（INT-43 此前已 seen，直通不重复审计），随后以同一系统批量开通 1 人
%% ——经 audited/8 完成「审计写入被拒 → 整批回滚 500 → 放行 → 恰 +1 行审计
%% → 原 key replay 零写且字节回放」。租户域（App 域）请求在 INT-57 上被
%% 设计拒绝（凭证域隔离），故必须自建 integration_system 腿。
directory_provision(#{conn := C, port := Port}) ->
    Name = <<"audit-provision-system">>,
    {ok, #{<<"id">> := Sys}} = enterprise_integration_ops:create_system_tx(C, Name, Name, null),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Sys, 1, <<"active">>),
    Secret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, #{credential := Credential, key_id := KeyId}} = enterprise_integration_ops:issue_key_tx(
        C, Sys, Secret, undefined, null
    ),
    Org = <<"audit-provision-org">>,
    H = #{
        signed_credential => Credential,
        <<"x-imboy-organization">> => Org,
        <<"idempotency-key">> => <<"audit-provision-bootstrap">>
    },
    Bootstrap = intbe02_http_support:http(
        Port,
        <<"POST">>,
        <<"/api/internal/v1/directory/sync">>,
        #{
            <<"organization">> => #{
                <<"external_id">> => Org,
                <<"name">> => <<"Audited provision org">>,
                <<"version">> => 1
            },
            <<"departments">> => [],
            <<"persons">> => [
                #{
                    <<"external_user_id">> => <<"audit-prov-person">>,
                    <<"display_name">> => <<"Audited Person">>,
                    <<"source_status">> => <<"active">>,
                    <<"source_version">> => 1,
                    <<"membership">> => #{
                        <<"version">> => 1,
                        <<"status">> => <<"active">>,
                        <<"department_external_ids">> => []
                    }
                }
            ]
        },
        H
    ),
    ?assertEqual(200, maps:get(status, Bootstrap), {bootstrap, KeyId, Bootstrap}),
    Reply = http(
        C,
        Port,
        <<"POST">>,
        <<"/api/internal/v1/directory/persons/provision">>,
        #{
            <<"persons">> => [
                #{
                    <<"external_user_id">> => <<"audit-prov-person">>,
                    <<"mobile">> => <<"13900001111">>
                }
            ]
        },
        H#{<<"idempotency-key">> => <<"audit-provision">>}
    ),
    ?assertEqual(200, maps:get(status, Reply), {provision, Reply}),
    #{<<"linked">> := 1} = jsone:decode(maps:get(body, Reply)),
    intbe02_http_support:cover(<<"INT-57">>, ok).

assert_error(Reply, Code) ->
    ?assertEqual(enterprise_internal_error:http_status(Code), maps:get(status, Reply)),
    #{<<"error">> := #{<<"code">> := Actual}} = jsone:decode(maps:get(body, Reply)),
    ?assertEqual(Code, Actual).

request(S, M, P, B, K) ->
    H = maps:merge(
        intbe02_sso_support:sys_headers(S),
        intbe02_http_support:idem(K)
    ),
    http(maps:get(conn, S), maps:get(port, S), M, P, B, H).

http(C, Port, M, P, B, H) ->
    case enterprise_internal_routes:match(M, P) of
        {ok, #{id := Id}} ->
            case
                lists:member(Id, enterprise_internal_audit_policy:required_ids()) andalso
                    not lists:member(Id, seen())
            of
                true -> audited(C, Port, M, P, B, H, Id);
                false -> intbe02_http_support:http(Port, M, P, B, H)
            end;
        _ ->
            intbe02_http_support:http(Port, M, P, B, H)
    end.

seen() ->
    case get(?MODULE) of
        undefined -> [];
        L -> L
    end.

audited(C, Port, M, P, B, H, Id) ->
    Before = snapshot(C),
    BeforeTickets = ticket_count(C),
    AuditCount = audit_count(C, Id),
    reject_audits(C, true),
    try
        Failed = intbe02_http_support:http(Port, M, P, B, H),
        assert_audit_failure(Id, Failed),
        ?assertEqual(Before, snapshot(C), {audit_rollback, Id})
    after
        reject_audits(C, false)
    end,
    First = intbe02_http_support:http(Port, M, P, B, H),
    ?assertEqual(200, maps:get(status, First), {audit_restored, Id}),
    ?assertEqual(AuditCount + 1, audit_count(C, Id), {required_audit_inserted, Id}),
    After = snapshot(C),
    TicketCount = ticket_count(C),
    case Id of
        <<"INT-44">> -> ?assertEqual(BeforeTickets + 1, TicketCount);
        _ -> ok
    end,
    Replay = intbe02_http_support:http(Port, M, P, B, H),
    assert_replay(C, Id, First, Replay, {After, TicketCount, AuditCount + 1}),
    put(?MODULE, [Id | seen()]),
    record(Id),
    First.

assert_audit_failure(<<"INT-66">>, #{status := 200, body := Body}) ->
    ?assertMatch(
        #{
            <<"targets">> := [
                #{<<"state">> := <<"failed">>, <<"failure_code">> := <<"internal_error">>}
            ]
        },
        jsone:decode(Body)
    );
assert_audit_failure(Id, Failed) ->
    ?assertEqual(500, maps:get(status, Failed), {audit_failure, Id, maps:get(body, Failed)}),
    Json = jsone:decode(maps:get(body, Failed)),
    ?assertEqual(<<"internal_error">>, maps:get(<<"code">>, maps:get(<<"error">>, Json))).

assert_replay(C, <<"INT-66">> = Id, First, Replay, {After, _, AuditCount}) ->
    ?assertEqual(200, maps:get(status, Replay)),
    ?assertEqual(jsone:decode(maps:get(body, First)), jsone:decode(maps:get(body, Replay))),
    ?assertEqual(After, snapshot(C), {replay_no_write, Id}),
    ?assertEqual(AuditCount, audit_count(C, Id));
assert_replay(C, <<"INT-44">> = Id, First, Replay, {_After, TicketCount, AuditCount}) ->
    ?assertNotEqual(ticket(First), ticket(Replay)),
    ?assertNotEqual(
        <<"true">>, intbe02_http_support:json_header_val(Replay, <<"idempotent-replayed">>)
    ),
    ?assertEqual(TicketCount + 1, ticket_count(C)),
    ?assertEqual(AuditCount + 1, audit_count(C, Id));
assert_replay(C, Id, First, Replay, {After, _TicketCount, _AuditCount}) ->
    case Id of
        <<"INT-14">> ->
            ?assertEqual(404, maps:get(status, Replay)),
            ?assertEqual(
                <<"resource_not_found">>,
                maps:get(<<"code">>, maps:get(<<"error">>, jsone:decode(maps:get(body, Replay))))
            );
        _ ->
            ?assertEqual(200, maps:get(status, Replay)),
            ?assertEqual(maps:get(body, First), maps:get(body, Replay)),
            ?assertEqual(
                <<"true">>, intbe02_http_support:json_header_val(Replay, <<"idempotent-replayed">>)
            )
    end,
    Snapshot2 = snapshot(C),
    case Snapshot2 =:= After of
        true ->
            ok;
        false ->
            %% full199 诊断增量（断言语义不变，见下方原样 assertEqual）：失败时
            %% 打印漂移表（表名+前后摘要），把「哪张表被环境写噪声改了」留在
            %% 日志里，避免下次分诊只能靠 47000 行 suite.log 逐段猜。
            Drift = [
                {T, D1, D2}
             || {T, D1} <- After,
                {T2, D2} <- Snapshot2,
                T2 =:= T,
                D1 =/= D2
            ],
            io:format(user, "REPLAY_SNAPSHOT_DRIFT id=~ts drift=~0p~n", [Id, Drift]),
            ?assertEqual(After, Snapshot2, {replay_no_write, Id})
    end.

%%% ===================================================================
%%% 夹具隔离（full199 修复轮）
%%% ===================================================================

%% full198 replay_no_write（INT-19/INT-11）的夹具隔离修复：全量 VM 中先行
%% pg 套件经 eunit_runner:eunit_setup boot 的 imboy_app 单例会常驻到后续
%% 模块，其 msg_store_worker / msg_store_ds / msg_journal_projector 等后台
%% 子进程的失败重试与轮询属于与本套件无关的环境写噪声——一旦落在 replay
%% 快照窗口内，snapshot/1 全库摘要即漂移（INT-19/INT-11 同窗口均见
%% msg_store_worker journal_tenant_unavailable 重试日志）。
%% 实现统一收口在 eunit_runner:quiesce_background/0（注释含 ③ 族三例同族
%% 机制说明），此处仅保留本 helper 的既有导出面供 audit/wiring 套件调用。
quiesce_background() ->
    eunit_runner:quiesce_background().

restore_background(Stopped) ->
    eunit_runner:restore_background(Stopped).

ticket(Reply) ->
    ?assertEqual(200, maps:get(status, Reply)),
    #{<<"code">> := 0, <<"payload">> := #{<<"ticket">> := Ticket, <<"expires_in">> := 60}} =
        jsone:decode(maps:get(body, Reply)),
    ?assert(is_binary(Ticket)),
    ?assertEqual(43, byte_size(Ticket)),
    Ticket.

ticket_count(C) ->
    #{<<"n">> := Count} = intbe02_http_support:one(
        C,
        <<"SELECT count(*) AS n FROM enterprise_oa_login_ticket">>
    ),
    Count.

audit_count(C, Id) ->
    Table =
        case Id of
            I when I =:= <<"INT-35">>; I =:= <<"INT-36">> -> <<"customer_service_event">>;
            _ -> <<"enterprise_audit_event">>
        end,
    Filter =
        case Id of
            <<"INT-44">> ->
                %% R05 家族迁移：App/系统两臂各自按 audit_source 落
                %% resource_type——计数对两臂形态都成立。
                <<"action=$1 AND resource_type IN ('enterprise_application','enterprise_integration_system')">>;
            <<"INT-43">> ->
                <<"action=$1 AND resource_type='directory_sync'">>;
            <<"INT-51">> ->
                <<"action=$1 AND organization_id IS NULL AND resource_type='enterprise_integration_org_binding'">>;
            %% INT-57 自举出的是新组织（非 995101）；action 全局唯一，按
            %% action+resource_type 计数（本 marker 库仅本腿写该 action）。
            <<"INT-57">> ->
                <<"action=$1 AND resource_type='directory_provision'">>;
            _ ->
                <<"organization_id=995101 AND action=$1">>
        end,
    {ok, [Row]} = elib_pg:query(
        C,
        <<"SELECT count(*) AS n FROM ", Table/binary, " WHERE ", Filter/binary>>,
        [enterprise_internal_audit_policy:audit_action(Id)]
    ),
    maps:get(<<"n">>, Row).

reject_audits(C, true) ->
    lists:foreach(
        fun(T) ->
            ok = intbe02_http_support:sql_exec(
                C,
                <<"ALTER TABLE ", T/binary,
                    " ADD CONSTRAINT synthetic_matrix_audit_reject CHECK(false) NOT VALID">>
            )
        end,
        [<<"enterprise_audit_event">>, <<"customer_service_event">>]
    );
reject_audits(C, false) ->
    lists:foreach(
        fun(T) ->
            ok = intbe02_http_support:sql_exec(
                C,
                <<"ALTER TABLE ", T/binary, " DROP CONSTRAINT synthetic_matrix_audit_reject">>
            )
        end,
        [<<"enterprise_audit_event">>, <<"customer_service_event">>]
    ).

snapshot(C) ->
    {ok, Tables} = elib_pg:query(
        C,
        %% Successful HMAC authentication consumes its nonce even if the later
        %% business transaction rolls back. Only auth metadata is excluded.
        <<"SELECT tablename FROM pg_tables WHERE schemaname='public' AND tablename<>'enterprise_internal_request_nonce' ORDER BY tablename">>,
        []
    ),
    Names = [maps:get(<<"tablename">>, Row) || Row <- Tables],
    lists:append([snapshot_batch(C, Batch) || Batch <- snapshot_batches(Names)]).

snapshot_batches([]) ->
    [];
snapshot_batches(Names) when length(Names) =< 32 ->
    [Names];
snapshot_batches(Names) ->
    {Batch, Rest} = lists:split(32, Names),
    [Batch | snapshot_batches(Rest)].

%% Bound each statement and keep the original table order, even for equal digests.
snapshot_batch(C, Names) ->
    Parts = [snapshot_select(I, T) || {I, T} <- lists:enumerate(Names)],
    Sql = iolist_to_binary([lists:join(<<" UNION ALL ">>, Parts), <<" ORDER BY ordinal">>]),
    {ok, Rows} = elib_pg:query(C, Sql, []),
    lists:zip(Names, [maps:get(<<"digest">>, Row) || Row <- Rows]).

snapshot_select(I, T) ->
    %% Credential use time legitimately changes on every authenticated request.
    Expr =
        case T of
            KeyTable when
                KeyTable =:= <<"enterprise_application_credential">>;
                KeyTable =:= <<"enterprise_integration_access_key">>
            ->
                <<"to_jsonb(t)-'last_used_at'">>;
            _ ->
                <<"to_jsonb(t)">>
        end,
    Safe = binary:replace(T, <<"\"">>, <<"\"\"">>, [global]),
    [<<"SELECT ">>, integer_to_binary(I), <<" AS ordinal, md5(COALESCE(jsonb_agg(">>,
        Expr, <<" ORDER BY ">>, Expr, <<"::text)::text,'[]')) AS digest FROM public.\"">>,
        Safe, <<"\" t">>].

record(Id) ->
    case os:getenv("IMBOY_GATE_RUN_DIR") of
        false ->
            ok;
        Dir ->
            ok = file:write_file(
                filename:join(Dir, "internal-audit-matrix.jsonl"),
                [
                    jsone:encode(#{
                        id => Id,
                        audit_failure_status =>
                            case Id of
                                <<"INT-66">> -> 200;
                                _ -> 500
                            end,
                        rollback => true,
                        retry_status => 200,
                        replay_no_write => Id =/= <<"INT-44">>,
                        replay_semantics =>
                            case Id of
                                <<"INT-44">> -> fresh_ticket;
                                <<"INT-14">> -> consumed_code_rejected;
                                <<"INT-66">> -> target_result_replay;
                                _ -> idempotent_replay
                            end
                    }),
                    "\n"
                ],
                [append]
            )
    end.
