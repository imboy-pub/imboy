%%% @doc P07 INT-57 批量幂等与并发验收（RUN IMBOY-OA-ZERO-TOUCH-V2）：
%%% 真实 HTTP（cowboy）+ 真实 PostgreSQL（disposable marker 库）。
%%%
%%% 覆盖（DECISIONS D-07/P07）：
%%%  1. 同 Idempotency-Key 并发 → 一次执行 + 一次 replay（advisory 串行化），
%%%     用户/审计各一份；
%%%  2. 同手机号不同 key 并发 → user.uk_mobile 竞态：后到者经 SAVEPOINT
%%%     + 重查收敛为 A/C，绝不 500、绝不建第二个账号（本用例用第二个连接
%%%     持有未提交 INSERT 制造确定性阻塞，验证 23505 恢复路径）；
%%%  3. 审计写入被拒 → 整批 500 + 全回滚零残留；原 key 重试全量重执行；
%%%  4. 批内 DB 错误（user 表 CHECK 注入）→ 整批回滚零残留；修复后原 key
%%%     重试 200；
%%%  5. 100 人批事务时长实测（记录 PROVISION_BATCH100_MS，含数量与投影断言）。
-module(enterprise_oa_provision_idempotency_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(SYNC_PATH, <<"/api/internal/v1/directory/sync">>).
-define(PROV_PATH, <<"/api/internal/v1/directory/persons/provision">>).

provision_idempotency_test_() ->
    isolated_pg_fixture:test_with_journal(fun provision_fixture/0).

provision_fixture() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    try
        State0#{sys => mk_system(maps:get(conn, State0))}
    catch
        Class:Reason:Stack ->
            teardown(State0),
            erlang:raise(Class, Reason, Stack)
    end.

teardown(State) ->
    try
        intbe02_http_support:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-43">>, State),
    ok = intbe02_http_support:cover(<<"INT-57">>, State),
    [
        {<<"P07-01 same idempotency key concurrent -> one apply + one replay">>, fun() ->
            t_same_key(State)
        end},
        {<<"P07-02 same mobile different keys -> no duplicate account (23505 recovery)">>, fun() ->
            t_same_mobile_race(State)
        end},
        {<<"P07-03 audit reject -> whole batch rollback, same-key retry applies">>, fun() ->
            t_audit_rollback(State)
        end},
        {<<"P07-04 mid-batch DB failure -> zero residue, same-key retry applies">>, fun() ->
            t_db_failure_rollback(State)
        end},
        {<<"P07-05 batch of 100 duration + projection completeness">>, fun() ->
            t_batch_100(State)
        end}
    ].

%%%===================================================================
%%% Cases
%%%===================================================================

t_same_key(#{conn := C, sys := #{cred := Cred}} = S) ->
    Org = <<"p07-org-1">>,
    ok = bootstrap(S, Cred, Org, [
        #{ext => <<"p07-1a">>, name => <<"P07 1a">>},
        #{ext => <<"p07-1b">>, name => <<"P07 1b">>}
    ]),
    Body = #{
        <<"persons">> => [
            #{<<"external_user_id">> => <<"p07-1a">>, <<"mobile">> => <<"13900030001">>},
            #{<<"external_user_id">> => <<"p07-1b">>, <<"mobile">> => <<"13900030002">>}
        ]
    },
    [R1, R2] = run_concurrent([
        fun() -> prov(S, Cred, Org, <<"p07-same-key">>, Body) end,
        fun() -> prov(S, Cred, Org, <<"p07-same-key">>, Body) end
    ]),
    ?assertEqual(200, maps:get(status, R1), {r1, R1}),
    ?assertEqual(200, maps:get(status, R2), {r2, R2}),
    ?assertEqual(maps:get(body, R1), maps:get(body, R2)),
    Replayed = [
        R
     || R <- [R1, R2],
        intbe02_http_support:json_header_val(R, <<"idempotent-replayed">>) =:= <<"true">>
    ],
    ?assertEqual(1, length(Replayed), {replayed, R1, R2}),
    #{<<"linked">> := 2} = json(R1),
    OrgId = org_id(C, maps:get(sys, S), Org),
    ?assertEqual(2, user_count(C, [<<"13900030001">>, <<"13900030002">>])),
    ?assertEqual(2, member_count(C, OrgId)),
    ?assertEqual(1, provision_audit_count(C, OrgId)),
    ok.

%% 确定性竞态：另一连接先 INSERT 同号未提交 → 本请求的 INSERT 阻塞在唯一
%% 索引上；测试随后 COMMIT，本请求拿 23505 → SAVEPOINT 回滚 + 重查 → C 桥。
t_same_mobile_race(#{conn := C, sys := #{cred := Cred}} = S) ->
    Org = <<"p07-org-2">>,
    ok = bootstrap(S, Cred, Org, [#{ext => <<"p07-2a">>, name => <<"P07 2a">>}]),
    Mobile = <<"13900030003">>,
    Canon = <<"+86", Mobile/binary>>,
    Other = second_conn(S),
    try
        {ok, _, _} = epgsql:squery(Other, "BEGIN"),
        ok = intbe02_http_support:sql_exec(
            Other,
            <<
                "INSERT INTO \"user\" (id,password,account,account_type,status,mobile,"
                " reg_ip,reg_cosv) VALUES (996001,'x','p07-race-user',0,1,$1,'127.0.0.1','x')"
            >>,
            [Canon]
        ),
        Parent = self(),
        _ = spawn(fun() ->
            Parent !
                {provision_result,
                    prov(S, Cred, Org, <<"p07-race">>, #{
                        <<"persons">> => [
                            #{<<"external_user_id">> => <<"p07-2a">>, <<"mobile">> => Mobile}
                        ]
                    })}
        end),
        %% 等请求进入唯一索引阻塞窗口，再提交冲突行。
        timer:sleep(400),
        {ok, _, _} = epgsql:squery(Other, "COMMIT"),
        Reply =
            receive
                {provision_result, R} -> R
            after 60000 -> erlang:error(provision_timeout)
            end,
        ?assertEqual(200, maps:get(status, Reply), {race_reply, Reply}),
        #{<<"items">> := [#{<<"status">> := <<"link_required">>, <<"user_id">> := 996001}]} =
            json(Reply),
        %% 唯一账号（后到者未建第二个）+ 配对行已备料
        ?assertEqual(1, user_count(C, [Canon])),
        ?assertEqual(1, pending_count(C, maps:get(sys, S), <<"p07-2a">>)),
        ok
    after
        _ = epgsql:close(Other)
    end.

t_audit_rollback(#{conn := C, sys := #{sys := Sys, cred := Cred}} = S) ->
    Org = <<"p07-org-3">>,
    ok = bootstrap(S, Cred, Org, [
        #{ext => <<"p07-3a">>, name => <<"P07 3a">>},
        #{ext => <<"p07-3b">>, name => <<"P07 3b">>}
    ]),
    Mobiles = [<<"13900030004">>, <<"13900030005">>],
    Body = prov_body([{<<"p07-3a">>, <<"13900030004">>}, {<<"p07-3b">>, <<"13900030005">>}]),
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "ALTER TABLE enterprise_audit_event"
            " ADD CONSTRAINT synthetic_p07_audit_reject CHECK(false) NOT VALID"
        >>
    ),
    try
        Failed = prov(S, Cred, Org, <<"p07-audit">>, Body),
        ?assertEqual(500, maps:get(status, Failed), {failed, Failed})
    after
        ok = intbe02_http_support:sql_exec(
            C, <<"ALTER TABLE enterprise_audit_event DROP CONSTRAINT synthetic_p07_audit_reject">>
        )
    end,
    %% 零残留：无 user/claim/member/审计/幂等行
    ?assertEqual(0, user_count(C, Mobiles)),
    ?assertEqual(0, claimed_count(C, Sys, [<<"p07-3a">>, <<"p07-3b">>])),
    ?assertEqual(0, member_count(C, org_id(C, maps:get(sys, S), Org))),
    ?assertEqual(0, idem_count(C, <<"p07-audit">>)),
    %% 原 key 重试 = 空集上全量重执行
    R = prov(S, Cred, Org, <<"p07-audit">>, Body),
    ?assertEqual(200, maps:get(status, R), {retry, R}),
    #{<<"linked">> := 2} = json(R),
    ?assertEqual(2, user_count(C, Mobiles)),
    ?assertEqual(2, claimed_count(C, Sys, [<<"p07-3a">>, <<"p07-3b">>])),
    ?assertEqual(1, idem_count(C, <<"p07-audit">>)),
    ok.

t_db_failure_rollback(#{conn := C, sys := #{sys := Sys, cred := Cred}} = S) ->
    Org = <<"p07-org-4">>,
    ok = bootstrap(S, Cred, Org, [
        #{ext => <<"p07-4a">>, name => <<"P07 4a">>},
        #{ext => <<"p07-4b">>, name => <<"P07 4b">>},
        #{ext => <<"p07-4c">>, name => <<"P07 4c">>}
    ]),
    Mobiles = [<<"13900030006">>, <<"13900030007">>, <<"13900030008">>],
    Body = prov_body([
        {<<"p07-4a">>, <<"13900030006">>},
        {<<"p07-4b">>, <<"13900030007">>},
        {<<"p07-4c">>, <<"13900030008">>}
    ]),
    %% 批中第 2 人的建号失败（DB 层确定性错误）
    ok = intbe02_http_support:sql_exec(
        C,
        <<
            "ALTER TABLE \"user\" ADD CONSTRAINT synthetic_p07_user_fail"
            " CHECK (mobile <> '+8613900030007') NOT VALID"
        >>
    ),
    try
        Failed = prov(S, Cred, Org, <<"p07-dbfail">>, Body),
        ?assertEqual(500, maps:get(status, Failed), {failed, Failed})
    after
        ok = intbe02_http_support:sql_exec(
            C, <<"ALTER TABLE \"user\" DROP CONSTRAINT synthetic_p07_user_fail">>
        )
    end,
    ?assertEqual(0, user_count(C, Mobiles)),
    ?assertEqual(0, claimed_count(C, Sys, [<<"p07-4a">>, <<"p07-4b">>, <<"p07-4c">>])),
    ?assertEqual(0, member_count(C, org_id(C, maps:get(sys, S), Org))),
    ?assertEqual(0, idem_count(C, <<"p07-dbfail">>)),
    R = prov(S, Cred, Org, <<"p07-dbfail">>, Body),
    ?assertEqual(200, maps:get(status, R), {retry, R}),
    #{<<"linked">> := 3} = json(R),
    ?assertEqual(3, user_count(C, Mobiles)),
    ok.

t_batch_100(#{conn := C, sys := #{sys := Sys, cred := Cred}} = S) ->
    Org = <<"p07-org-5">>,
    Indexed = lists:seq(1, 100),
    Persons = [
        #{
            ext => ext100(I),
            name => <<"P07-100-", (integer_to_binary(I))/binary>>,
            mobile => mobile100(I)
        }
     || I <- Indexed
    ],
    ok = bootstrap(S, Cred, Org, Persons),
    Body = prov_body([{maps:get(ext, P), maps:get(mobile, P)} || P <- Persons]),
    Started = erlang:monotonic_time(millisecond),
    R = prov(S, Cred, Org, <<"p07-b100">>, Body),
    Elapsed = erlang:monotonic_time(millisecond) - Started,
    ?assertEqual(200, maps:get(status, R), {batch, R}),
    #{<<"linked">> := 100} = json(R),
    ?assertEqual(100, user_count(C, [maps:get(mobile, P) || P <- Persons])),
    ?assertEqual(100, claimed_count(C, Sys, [maps:get(ext, P) || P <- Persons])),
    ?assertEqual(100, member_count(C, org_id(C, maps:get(sys, S), Org))),
    io:format("PROVISION_BATCH100_MS=~B~n", [Elapsed]),
    record_measurement(Elapsed),
    ?assert(Elapsed < 120000, {batch_too_slow_ms, Elapsed}),
    ok.

%% 时长实测落盘（eunit 会吞 io:format；门禁运行目录存在时写 jsonl 供台账引用）。
record_measurement(Elapsed) ->
    case os:getenv("IMBOY_GATE_RUN_DIR") of
        false ->
            ok;
        Dir ->
            ok = file:write_file(
                filename:join(Dir, "provision-batch100.jsonl"),
                [jsone:encode(#{batch_size => 100, elapsed_ms => Elapsed}), "\n"],
                [append]
            )
    end.

%%%===================================================================
%%% Helpers — fixture
%%%===================================================================

mk_system(C) ->
    Name = <<"p07-idem-sys">>,
    {ok, #{<<"id">> := Sys}} = enterprise_integration_ops:create_system_tx(C, Name, Name, null),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, Sys, 1, <<"active">>),
    Secret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, #{credential := Cred}} = enterprise_integration_ops:issue_key_tx(
        C, Sys, Secret, undefined, null
    ),
    #{sys => Sys, cred => Cred}.

bootstrap(S, Cred, Org, Persons) ->
    Body = #{
        <<"organization">> => #{
            <<"external_id">> => Org,
            <<"name">> => <<"P07 Org">>,
            <<"version">> => 1
        },
        <<"departments">> => [],
        <<"persons">> => [
            #{
                <<"external_user_id">> => maps:get(ext, P),
                <<"display_name">> => maps:get(name, P),
                <<"source_status">> => <<"active">>,
                <<"source_version">> => 1,
                <<"membership">> =>
                    #{
                        <<"version">> => 1,
                        <<"status">> => <<"active">>,
                        <<"department_external_ids">> => []
                    }
            }
         || P <- Persons
        ]
    },
    R = signed_post(S, ?SYNC_PATH, Body, <<"p07-boot-", Org/binary>>, Cred, Org),
    ?assertEqual(200, maps:get(status, R), {bootstrap, Org, R}),
    ok.

prov(S, Cred, Org, Key, Body) ->
    signed_post(S, ?PROV_PATH, Body, Key, Cred, Org).

prov_body(Pairs) ->
    #{
        <<"persons">> => [
            #{<<"external_user_id">> => Ext, <<"mobile">> => Mobile}
         || {Ext, Mobile} <- Pairs
        ]
    }.

signed_post(S, Path, Body, Key, Cred, Org) ->
    Extra = maps:merge(
        intbe02_http_support:idem(Key),
        #{<<"x-imboy-organization">> => Org}
    ),
    intbe02_http_support:http(
        maps:get(port, S),
        <<"POST">>,
        Path,
        Body,
        maps:merge(Extra, #{signed_credential => Cred})
    ).

run_concurrent(Funs) ->
    Parent = self(),
    Pids = [
        spawn(fun() ->
            receive
                go -> ok
            end,
            Parent ! {self(), (catch Fun())}
        end)
     || Fun <- Funs
    ],
    lists:foreach(fun(P) -> P ! go end, Pids),
    [
        receive
            {P, Result} -> Result
        after 120000 -> erlang:error(concurrent_timeout)
        end
     || P <- Pids
    ].

second_conn(State) ->
    #{host := Host, port := Port, username := User, password := Pass} = maps:get(server, State),
    {ok, Conn} = epgsql:connect(#{
        host => Host,
        port => Port,
        username => User,
        password => Pass,
        database => maps:get(db, State),
        ssl => false,
        timeout => 10000,
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    }),
    Conn.

ext100(I) ->
    <<"p07-100-", (integer_to_binary(I))/binary>>.

mobile100(I) ->
    iolist_to_binary(io_lib:format("1394~7..0B", [I])).

%%%===================================================================
%%% Helpers — SQL
%%%===================================================================

org_id(C, #{sys := Sys}, Ext) ->
    #{<<"organization_id">> := OrgId} =
        intbe02_http_support:one(
            C,
            <<
                "SELECT organization_id FROM enterprise_integration_org_binding"
                " WHERE system_id=$1 AND external_organization_id=$2"
            >>,
            [Sys, Ext]
        ),
    OrgId.

user_count(C, Mobiles) ->
    Canon = [canon(M) || M <- Mobiles],
    #{<<"n">> := N} =
        intbe02_http_support:one(
            C,
            <<"SELECT count(*) AS n FROM \"user\" WHERE mobile = ANY($1::text[])">>,
            [Canon]
        ),
    N.

canon(<<"+86", _/binary>> = M) -> M;
canon(M) -> <<"+86", M/binary>>.

claimed_count(C, Sys, Exts) ->
    #{<<"n">> := N} =
        intbe02_http_support:one(
            C,
            <<
                "SELECT count(*) AS n FROM enterprise_source_person"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id = ANY($2::text[]) AND user_id IS NOT NULL"
            >>,
            [Sys, Exts]
        ),
    N.

member_count(C, OrgId) ->
    #{<<"n">> := N} =
        intbe02_http_support:one(
            C,
            <<
                "SELECT count(*) AS n FROM organization_member m"
                " WHERE m.organization_id=$1"
            >>,
            [OrgId]
        ),
    N.

provision_audit_count(C, OrgId) ->
    #{<<"n">> := N} =
        intbe02_http_support:one(
            C,
            <<
                "SELECT count(*) AS n FROM enterprise_audit_event"
                " WHERE action='directory.persons_provisioned' AND organization_id=$1"
            >>,
            [OrgId]
        ),
    N.

idem_count(C, Key) ->
    #{<<"n">> := N} =
        intbe02_http_support:one(
            C,
            <<
                "SELECT count(*) AS n FROM enterprise_internal_idempotency"
                " WHERE resource_type='directory_provision' AND idempotency_key=$1"
            >>,
            [Key]
        ),
    N.

pending_count(C, #{sys := Sys}, Ext) ->
    #{<<"n">> := N} =
        intbe02_http_support:one(
            C,
            <<
                "SELECT count(*) AS n FROM enterprise_directory_pending_link"
                " WHERE source_kind='integration_system' AND source_id=$1"
                " AND external_user_id=$2 AND consumed_at IS NULL"
            >>,
            [Sys, Ext]
        ),
    N.

json(R) ->
    jsone:decode(maps:get(body, R)).
