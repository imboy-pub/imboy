-module(enterprise_oa_expiry_http_checks).
-export([run/1]).
-include_lib("eunit/include/eunit.hrl").

run(S) ->
    C = maps:get(conn, S),
    {Digest, Body} = issue(S),
    {ok, _} = elib_pg:query(
        C,
        <<"UPDATE enterprise_oa_sso_code SET expires_at=clock_timestamp()+interval '3 seconds' WHERE code_digest=$1">>,
        [Digest]
    ),
    Before = audit_count(C),
    [R] = hold_exchange(S, Digest, Body, 1, true),
    save("oa-expiry-response.json", [R]),
    ?assertEqual(404, maps:get(status, R)),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    {ok, [Row]} = enterprise_query(C, Digest),
    ?assertEqual(null, maps:get(<<"consumed_at">>, Row)),
    ?assertEqual(Before, audit_count(C)),
    concurrent_once(S),
    audit_failure_retry(S),
    identity_revocation(S),
    authority_revocation(S),
    credential_deadline(S),
    authority_deadline(S).

issue(S) ->
    Redirect = <<"https://oa.customer.example.com/sso/cb">>,
    Nonce = <<"expiry_http_nonce_0123456789">>,
    {ok, #{<<"code">> := Code}} = enterprise_oa_sso_logic:issue_code_tx(
        maps:get(conn, S), 995017, #{
            <<"application_key">> => <<"intbe02-oa-sso">>,
            <<"redirect_uri">> => Redirect,
            <<"nonce">> => Nonce
        }
    ),
    {enterprise_oa_sso_code_repo:digest_hex(Code), #{
        <<"code">> => Code, <<"redirect_uri">> => Redirect, <<"nonce">> => Nonce
    }}.

concurrent_once(S) ->
    C = maps:get(conn, S),
    {Digest, Body} = issue(S),
    Before = audit_count(C),
    Results = hold_exchange(S, Digest, Body, 2, false),
    save("oa-concurrent-responses.json", Results),
    ?assertEqual([200, 404], lists:sort([maps:get(status, R) || R <- Results])),
    [Denied] = [R || R <- Results, maps:get(status, R) =:= 404],
    ?assertEqual(<<"resource_not_found">>, error_code(Denied)),
    {ok, [Row]} = enterprise_query(C, Digest),
    ?assertNotEqual(null, maps:get(<<"consumed_at">>, Row)),
    ?assertEqual(Before + 1, audit_count(C)).

audit_failure_retry(S) ->
    C = maps:get(conn, S),
    {Digest, Body} = issue(S),
    Before = audit_count(C),
    ok = intbe02_http_support:sql_exec(
        C,
        <<"CREATE FUNCTION gate_drop_oa_audit() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN IF NEW.action='oa.sso.exchanged' THEN RETURN NULL; END IF; RETURN NEW; END $$">>
    ),
    ok = intbe02_http_support:sql_exec(
        C,
        <<"CREATE TRIGGER gate_drop_oa_audit BEFORE INSERT ON enterprise_audit_event FOR EACH ROW EXECUTE FUNCTION gate_drop_oa_audit()">>
    ),
    try
        Failed = exchange(S, Body),
        save("oa-audit-failure-response.json", [Failed]),
        ?assertEqual(500, maps:get(status, Failed)),
        ?assertEqual(<<"internal_error">>, error_code(Failed)),
        {ok, [Row]} = enterprise_query(C, Digest),
        ?assertEqual(null, maps:get(<<"consumed_at">>, Row)),
        ?assertEqual(Before, audit_count(C))
    after
        ok = intbe02_http_support:sql_exec(
            C,
            <<"DROP TRIGGER gate_drop_oa_audit ON enterprise_audit_event">>
        ),
        ok = intbe02_http_support:sql_exec(C, <<"DROP FUNCTION gate_drop_oa_audit()">>)
    end,
    Retry = exchange(S, Body),
    Replay = exchange(S, Body),
    save("oa-audit-retry-responses.json", [Retry, Replay]),
    ?assertEqual(200, maps:get(status, Retry)),
    ?assertEqual(404, maps:get(status, Replay)),
    {ok, [Consumed]} = enterprise_query(C, Digest),
    ?assertNotEqual(null, maps:get(<<"consumed_at">>, Consumed)),
    ?assertEqual(Before + 1, audit_count(C)).

%% 定位修订（ADR 2026-10-12）后语义：
%%   - mapping 撤销 → 回退 user_id，交换**成功**（200；行锁等待语义保留）
%%   - org member 撤销 → 不再参与判定（org 是业务对象，非授权边界），
%%     交换不受 member 行影响（无行锁交互，直接成功）
%%   - 账号停用 → identity_not_mapped（账号级 kill-switch 保留；行锁
%%     等待语义保留）
identity_revocation(S) ->
    MappingFact =
        {"mapping", <<"enterprise_external_identity">>, <<"status">>, <<"removed">>, <<"active">>,
            <<"application_id=(SELECT application_id FROM enterprise_oa_sso_code WHERE code_digest=$1) AND user_id=995017">>},
    revoke_during_exchange_ok(S, MappingFact),
    C = maps:get(conn, S),
    {DigestM, BodyM} = issue(S),
    Before = audit_count(C),
    {ok, _} = elib_pg:query(
        C, <<"UPDATE organization_member SET status='suspended' WHERE user_id=995017">>, []
    ),
    RM = exchange(S, BodyM),
    save("oa-revoke-member-response.json", [RM]),
    ?assertEqual(200, maps:get(status, RM)),
    {ok, [RowM]} = enterprise_query(C, DigestM),
    ?assertNotEqual(null, maps:get(<<"consumed_at">>, RowM)),
    ?assertEqual(Before + 1, audit_count(C)),
    {ok, _} = elib_pg:query(
        C, <<"UPDATE organization_member SET status='active' WHERE user_id=995017">>, []
    ),
    AccountFact =
        {"account", <<"\"user\"">>, <<"status">>, 0, 1,
            <<"id=(SELECT user_id FROM enterprise_oa_sso_code WHERE code_digest=$1)">>},
    revoke_during_exchange(S, AccountFact, 422, <<"identity_not_mapped">>).

revoke_during_exchange(S, {Name, Table, Column, Revoked, Active, Where}, Status, Code) ->
    C = maps:get(conn, S),
    {Digest, Body} = issue(S),
    Sql = fact_update_sql(Table, Column, Where),
    Before = audit_count(C),
    ok = intbe02_http_support:sql_exec(C, <<"BEGIN">>),
    try
        {ok, 1} = write_fact(C, Sql, Digest, Revoked),
        Parent = self(),
        Ref = make_ref(),
        spawn(fun() -> Parent ! {Ref, exchange(S, Body)} end),
        Blocked = wait(
            C,
            <<"SELECT count(*)>0 AS ready FROM pg_stat_activity WHERE cardinality(pg_blocking_pids(pid))>0 AND (query LIKE '%enterprise_external_identity eei%' OR query LIKE '%organization_member%' OR query LIKE '%enterprise_application%' OR query LIKE '%organization o%' OR query LIKE '%enterprise_integration_org_binding b%' OR query LIKE '%enterprise_integration_system s%' OR query LIKE '%enterprise_integration_access_key%')">>,
            [],
            100
        ),
        case Name of
            "application-expired" -> await_deadline(C, Digest, credential);
            _ -> ok
        end,
        ok = intbe02_http_support:sql_exec(C, <<"COMMIT">>),
        R =
            receive
                {Ref, Result} -> Result
            after 10000 -> error(exchange_timeout)
            end,
        save("oa-revoke-" ++ Name ++ "-response.json", [R]),
        ?assertEqual(Status, maps:get(status, R)),
        ?assertEqual(Code, error_code(R)),
        ?assert(Blocked),
        {ok, [Row]} = enterprise_query(C, Digest),
        ?assertEqual(null, maps:get(<<"consumed_at">>, Row)),
        ?assertEqual(Before, audit_count(C))
    after
        intbe02_http_support:sql_exec(C, <<"ROLLBACK">>),
        {ok, 1} = write_fact(C, Sql, Digest, Active)
    end.

%% 撤销后交换**成功**的变体（定位修订：mapping 撤销回退 user_id；org
%% 归属事实撤销不再是拒绝条件）：code 被消费、审计 +1；行锁等待语义
%% 与拒绝变体一致（撤销先取锁时在途交换等待并按最新行判定）。
revoke_during_exchange_ok(S, {Name, Table, Column, Revoked, Active, Where}) ->
    C = maps:get(conn, S),
    {Digest, Body} = issue(S),
    Sql = fact_update_sql(Table, Column, Where),
    Before = audit_count(C),
    ok = intbe02_http_support:sql_exec(C, <<"BEGIN">>),
    try
        {ok, 1} = write_fact(C, Sql, Digest, Revoked),
        Parent = self(),
        Ref = make_ref(),
        spawn(fun() -> Parent ! {Ref, exchange(S, Body)} end),
        Blocked = wait(
            C,
            <<"SELECT count(*)>0 AS ready FROM pg_stat_activity WHERE cardinality(pg_blocking_pids(pid))>0 AND (query LIKE '%enterprise_external_identity eei%' OR query LIKE '%organization_member%' OR query LIKE '%enterprise_application%' OR query LIKE '%organization o%')">>,
            [],
            100
        ),
        ok = intbe02_http_support:sql_exec(C, <<"COMMIT">>),
        R =
            receive
                {Ref, Result} -> Result
            after 10000 -> error(exchange_timeout)
            end,
        save("oa-revoke-" ++ Name ++ "-response.json", [R]),
        ?assertEqual(200, maps:get(status, R)),
        ?assert(Blocked),
        {ok, [Row]} = enterprise_query(C, Digest),
        ?assertNotEqual(null, maps:get(<<"consumed_at">>, Row)),
        ?assertEqual(Before + 1, audit_count(C))
    after
        intbe02_http_support:sql_exec(C, <<"ROLLBACK">>),
        {ok, 1} = write_fact(C, Sql, Digest, Active)
    end.

%% R05b：ibs_ 授权事实三腿（App 面 application/credential 事实随 R04 腿退役；
%% 等价物 = system disabled / binding 停用 / access key 撤销——lock 臂
%% FOR SHARE 行锁，撤销先取锁时在途交换等待并按最新行判定）。
authority_revocation(S) ->
    SysWhere = <<"id=", (integer_to_binary(sys_id(S)))/binary>>,
    KeyWhere = <<"id=", (integer_to_binary(key_id(S)))/binary>>,
    BindWhere =
        <<"system_id=", (integer_to_binary(sys_id(S)))/binary, " AND organization_id=995101">>,
    Facts = [
        %% R05b：系统停用由认证中间件先拒（R04 check_integration_system
        %% fail-closed）——integration_system_disabled → 403，不入业务锁。
        {
            {"system", <<"enterprise_integration_system">>, <<"status">>, <<"disabled">>,
                <<"active">>, SysWhere},
            403,
            %% 实证（本轮 r1）：org 决议 JOIN s.status='active' 先于系统状态
            %% 细分码——停用系统在 auth 面按 organization_boundary_violation 拒。
            <<"organization_boundary_violation">>
        },
        {
            {"binding", <<"enterprise_integration_org_binding">>, <<"enabled">>, false, true,
                BindWhere},
            403,
            %% 实证（本轮 r2）：binding 停用同卡 auth 面 org 决议（403）。
            <<"organization_boundary_violation">>
        },
        {
            {"key", <<"enterprise_integration_access_key">>, <<"status">>, <<"revoked">>,
                <<"active">>, KeyWhere},
            403,
            %% 实证机制：auth 面 org 决议 JOIN 含 c.status='active'——key 非
            %% active 同按 organization_boundary_violation 先拒（403），
            %% 不入业务锁臂。
            <<"organization_boundary_violation">>
        }
    ],
    lists:foreach(
        fun({Fact, Status, Code}) -> revoke_during_exchange(S, Fact, Status, Code) end, Facts
    ),
    %% INT-14 定位修订（ADR 2026-10-12）在 ibs_ 域同构保留：org 归属仅寻址、
    %% 非授权边界——非拒绝性 binding 行更新（updated_at touch）先取行锁时
    %% 在途交换等待，提交后交换按 binding/system/key 现行事实继续 → 成功。
    TouchWhere =
        <<"system_id=", (integer_to_binary(sys_id(S)))/binary, " AND organization_id=995101">>,
    TouchFact =
        {"binding-touch", <<"enterprise_integration_org_binding">>, <<"updated_at">>,
            <<"clock_timestamp()">>, <<"clock_timestamp()">>, TouchWhere},
    revoke_during_exchange_ok(S, TouchFact).

%% R05b：按占位符自适应参数——含 $2 = 旧两参臂（[Digest, Value]）；仅 $1 =
%% ibs_ 事实臂（[Value]）；全无 = binding touch（[]）。
write_fact(C, Sql, Digest, Value) ->
    Has1 = binary:match(Sql, <<"$1">>) =/= nomatch,
    Has2 = binary:match(Sql, <<"$2">>) =/= nomatch,
    case {Has1, Has2} of
        {true, true} -> elib_pg:execute(C, Sql, [Digest, Value]);
        {true, false} -> elib_pg:execute(C, Sql, [Value]);
        {false, false} -> elib_pg:execute(C, Sql, [])
    end.

fact_update_sql(<<"enterprise_application_credential">> = Table, Column, Where) ->
    <<"UPDATE ", Table/binary, " SET ", Column/binary,
        "=$2, revoked_at=CASE WHEN $2='revoked' THEN clock_timestamp() ELSE NULL END WHERE ",
        Where/binary>>;
%% 非拒绝性 touch（updated_at=clock_timestamp() 字面量，不落 $2）。
fact_update_sql(<<"enterprise_integration_org_binding">> = Table, <<"updated_at">>, Where) ->
    <<"UPDATE ", Table/binary, " SET updated_at=clock_timestamp() WHERE ", Where/binary>>;
%% R05b：ibs_ 授权事实臂——单参数语句用 $1（无 WHERE $1，42P18 规避）；
%% 必须排在通配双参臂之前。
fact_update_sql(<<"enterprise_integration_system">> = Table, <<"status">>, Where) ->
    <<"UPDATE ", Table/binary, " SET status=$1 WHERE ", Where/binary>>;
fact_update_sql(<<"enterprise_integration_org_binding">> = Table, <<"enabled">>, Where) ->
    <<"UPDATE ", Table/binary, " SET enabled=$1 WHERE ", Where/binary>>;
fact_update_sql(<<"enterprise_integration_access_key">> = Table, <<"status">>, Where) ->
    <<"UPDATE ", Table/binary,
        " SET status=$1, revoked_at=CASE WHEN $1='revoked'"
        " THEN clock_timestamp() ELSE NULL END WHERE ", Where/binary>>;
fact_update_sql(Table, Column, Where) ->
    <<"UPDATE ", Table/binary, " SET ", Column/binary, "=$2 WHERE ", Where/binary>>.

%% R05b：时效事实迁 ibs_ 凭证（access key expires_at；App 凭证链随 R04 腿退役）。
credential_deadline(S) ->
    C = maps:get(conn, S),
    {Digest, Body} = issue(S),
    KeyId = key_id(S),
    {ok, 1} = elib_pg:execute(
        C,
        <<"UPDATE enterprise_integration_access_key SET expires_at=clock_timestamp()+interval '3 seconds' WHERE id=$1">>,
        [KeyId]
    ),
    Before = audit_count(C),
    try
        [R] = hold_exchange(S, Digest, Body, 1, {key, KeyId}),
        save("oa-credential-deadline-response.json", [R]),
        %% R05b 实证：key 过期=独立时效检查（行命中后 expires_at 判定）——
        %% auth 面 invalid_credential 401，不入业务锁臂；key 撤销才掉
        %% org 决议 JOIN（403 organization_boundary_violation，见
        %% authority_revocation）。
        ?assertEqual(401, maps:get(status, R)),
        %% 实证（本轮 r7）：auth 面时效码=credential_expired（与撤销的
        %% org 决议 403 分流）。
        ?assertEqual(<<"credential_expired">>, error_code(R)),
        {ok, [Row]} = enterprise_query(C, Digest),
        ?assertEqual(null, maps:get(<<"consumed_at">>, Row)),
        ?assertEqual(Before, audit_count(C))
    after
        {ok, 1} = elib_pg:execute(
            C,
            <<"UPDATE enterprise_integration_access_key SET expires_at=NULL WHERE id=$1">>,
            [KeyId]
        )
    end.

%% R05b：authority 双事实 = key 时效 + 系统停用（撤销先取锁时在途交换等待，
%% 提交后按 authority 门判定——system 门先于 key 时效 → invalid_credential）。
authority_deadline(S) ->
    C = maps:get(conn, S),
    KeyId = key_id(S),
    {ok, 1} = elib_pg:execute(
        C,
        <<"UPDATE enterprise_integration_access_key SET expires_at=clock_timestamp()+interval '3 seconds' WHERE id=$1">>,
        [KeyId]
    ),
    try
        Fact =
            {"system-expired", <<"enterprise_integration_system">>, <<"status">>, <<"disabled">>,
                <<"active">>, <<"id=", (integer_to_binary(sys_id(S)))/binary>>},
        revoke_during_exchange(S, Fact, 403, <<"organization_boundary_violation">>)
    after
        {ok, 1} = elib_pg:execute(
            C,
            <<"UPDATE enterprise_integration_access_key SET expires_at=NULL WHERE id=$1">>,
            [KeyId]
        )
    end.

hold_exchange(S, Digest, Body, Count, Expire) ->
    C = maps:get(conn, S),
    ok = intbe02_http_support:sql_exec(C, <<"BEGIN">>),
    try
        {ok, [_]} = elib_pg:query(
            C, <<"SELECT id FROM enterprise_oa_sso_code WHERE code_digest=$1 FOR UPDATE">>, [Digest]
        ),
        Parent = self(),
        Ref = make_ref(),
        lists:foreach(
            fun(_) -> spawn(fun() -> Parent ! {Ref, exchange(S, Body)} end) end, lists:seq(1, Count)
        ),
        await_waiters(C, Count),
        await_deadline(C, Digest, Expire),
        ok = intbe02_http_support:sql_exec(C, <<"COMMIT">>),
        [
            receive
                {Ref, R} -> R
            after 10000 -> error(exchange_timeout)
            end
         || _ <- lists:seq(1, Count)
        ]
    after
        intbe02_http_support:sql_exec(C, <<"ROLLBACK">>)
    end.

await_deadline(_C, _Digest, false) ->
    ok;
await_deadline(C, Digest, true) ->
    Sql =
        <<"SELECT expires_at<=clock_timestamp() AS ready FROM enterprise_oa_sso_code WHERE code_digest=$1">>,
    ?assert(wait(C, Sql, [Digest], 100));
%% R05b：时效事实 = access key 行（id 直取，不经 code 反查）。
await_deadline(C, _Digest, {key, KeyId}) ->
    Sql =
        <<"SELECT expires_at<=clock_timestamp() AS ready FROM enterprise_integration_access_key WHERE id=$1">>,
    ?assert(wait(C, Sql, [KeyId], 100)).

await_waiters(C, Count) ->
    %% Queued contenders can block on each other, not directly on the holder.
    ?assert(
        wait(
            C,
            <<"SELECT count(*) >= $1 AS ready FROM pg_stat_activity WHERE cardinality(pg_blocking_pids(pid))>0 AND query LIKE '%enterprise_oa_sso_code%'">>,
            [Count],
            100
        )
    ).

%% R05b（IMBOY_Internal_API_ROOT）：R04 删 App 凭证腿后全链走 ibs_ 系统腿。
exchange(S, Body) ->
    intbe02_http_support:http(
        maps:get(port, S),
        <<"POST">>,
        <<"/api/internal/v1/oa/sso/exchange">>,
        Body,
        intbe02_sso_support:sys_headers(S)
    ).

%% 本套件演练的 ibs_ 授权事实坐标（sso_support 种子）。
key_id(S) -> maps:get(key_id, maps:get(sso, S)).
sys_id(S) -> maps:get(system_id, maps:get(sso, S)).
wait(_C, _Sql, _Params, 0) ->
    false;
wait(C, Sql, Params, Left) ->
    %% Refresh transaction-cached activity columns; lock dependencies remain native.
    {ok, _} = elib_pg:query(C, <<"SELECT pg_stat_clear_snapshot()">>, []),
    case elib_pg:query(C, Sql, Params) of
        {ok, [#{<<"ready">> := true}]} ->
            true;
        _ ->
            timer:sleep(50),
            wait(C, Sql, Params, Left - 1)
    end.
enterprise_query(C, Digest) ->
    elib_pg:query(C, <<"SELECT consumed_at FROM enterprise_oa_sso_code WHERE code_digest=$1">>, [
        Digest
    ]).
audit_count(C) ->
    {ok, [#{<<"n">> := N}]} = elib_pg:query(
        C,
        <<"SELECT count(*) AS n FROM enterprise_audit_event WHERE action='oa.sso.exchanged'">>,
        []
    ),
    N.
error_code(R) ->
    maps:get(<<"code">>, maps:get(<<"error">>, jsone:decode(maps:get(body, R)))).
save(Name, Responses) ->
    case os:getenv("IMBOY_GATE_RUN_DIR") of
        false ->
            ok;
        Directory ->
            file:write_file(
                filename:join(Directory, Name),
                jsone:encode([
                    #{status => maps:get(status, R), body => jsone:decode(maps:get(body, R))}
                 || R <- Responses
                ])
            )
    end.
