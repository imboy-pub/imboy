%%% Actual pooled governance logic and disposable native PG; no mocked audit result.
%%% R10（IMBOY_Internal_API_ROOT）：application 凭证签发/轮换/吊销运维入口已删，
%%% 本门禁保留 application 状态治理（审计失败回滚、并发 CAS、跨租户拒绝）与
%%% 系统密钥/系统凭据生命周期及旧应用凭据退役拒绝验证。
-module(enterprise_admin_governance_pg_checks).
-export([run/0]).
-include_lib("eunit/include/eunit.hrl").

admin_governance_pg_test_() ->
    {timeout, 900, fun run/0}.

run() ->
    H = intbe02_sso_support:setup_all(),
    try
        Cases = [status],
        Evidence = [audit_failure(K, Mode) || K <- Cases, Mode <- [drop, raise]],
        concurrent_cas(),
        tenant_denial(),
        enterprise_webhook_write_http_checks:run(H),
        ok = enterprise_app_credential_lifecycle_http_pg_tests:run(H),
        write_evidence(Evidence)
    after
        try
            intbe02_sso_support:teardown_all(H)
        after
            inttest_marker_db:release(H)
        end
    end.

audit_failure(Kind, Mode) ->
    S = fixture(),
    Before = snapshot(S),
    install_failure(Mode),
    Result =
        try
            operation(Kind, S)
        after
            remove_failure()
        end,
    After = snapshot(S),
    ?assertEqual(Before, After),
    ?assertMatch({error, {audit_failed, _}}, Result),
    ?assertEqual(0, audit_count(S)),
    ?assert(success(operation(Kind, S))),
    ?assertEqual(1, audit_count(S)),
    assert_safe_audit(S),
    #{operation => Kind, failure => Mode, rolled_back => true, retry_pass => true}.

fixture() ->
    S = cs_pg_test_fixture:new_scope(),
    Org = maps:get(org_id, S),
    App = cs_pg_test_fixture:id(),
    ok = cs_pg_test_fixture:exec(
        <<"INSERT INTO enterprise_application(id,organization_id,principal_user_id,application_key,name) VALUES($1,$2,$3,$4,'synthetic governance audit')">>,
        [App, Org, maps:get(actor_user_id, S), integer_to_binary(App)]
    ),
    S#{app_id => App}.

actor() -> #{account => <<"synthetic-platform-admin">>, adm_user_id => 12345}.

operation(status, S) ->
    enterprise_admin_governance_logic:set_status(
        maps:get(org_id, S), maps:get(app_id, S), 1, <<"disabled">>, actor()
    ).

success(ok) -> true;
success({ok, _}) -> true;
success(_) -> false.

install_failure(Mode) ->
    Body =
        case Mode of
            drop -> <<"RETURN NULL;">>;
            raise -> <<"RAISE EXCEPTION 'synthetic audit unavailable';">>
        end,
    ok = cs_pg_test_fixture:exec(
        <<"CREATE FUNCTION gate_drop_admin_audit() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN IF NEW.actor_role='platform_admin' THEN ",
            Body/binary, " END IF; RETURN NEW; END $$">>,
        []
    ),
    cs_pg_test_fixture:exec(
        <<"CREATE TRIGGER gate_drop_admin_audit BEFORE INSERT ON enterprise_audit_event FOR EACH ROW EXECUTE FUNCTION gate_drop_admin_audit()">>,
        []
    ).

remove_failure() ->
    ok = cs_pg_test_fixture:exec(
        <<"DROP TRIGGER gate_drop_admin_audit ON enterprise_audit_event">>, []
    ),
    cs_pg_test_fixture:exec(<<"DROP FUNCTION gate_drop_admin_audit()">>, []).

%% Compare every persisted column and child row; do not archive credential digests.
snapshot(S) ->
    Org = maps:get(org_id, S),
    App = maps:get(app_id, S),
    Tables = [
        <<"enterprise_application">>,
        <<"enterprise_application_credential">>,
        <<"enterprise_application_grant">>
    ],
    Parent = [
        cs_pg_test_fixture:scalar(
            <<"SELECT md5(coalesce(jsonb_agg(to_jsonb(t) ORDER BY id)::text,'[]')) FROM ", T/binary,
                " t WHERE organization_id=$1 AND ",
                (case T of
                    <<"enterprise_application">> -> <<"id">>;
                    _ -> <<"application_id">>
                end)/binary, "=$2">>,
            [Org, App],
            undefined
        )
     || T <- Tables
    ],
    Children = [
        cs_pg_test_fixture:scalar(
            <<"SELECT md5(coalesce(jsonb_agg(to_jsonb(t) ORDER BY to_jsonb(t)::text)::text,'[]')) FROM ",
                T/binary,
                " t WHERE grant_id IN (SELECT id FROM enterprise_application_grant WHERE organization_id=$1 AND application_id=$2)">>,
            [Org, App],
            undefined
        )
     || T <- [
            <<"enterprise_application_grant_scope">>,
            <<"enterprise_application_grant_workspace">>
        ]
    ],
    Parent ++ Children.

audit_count(S) ->
    cs_pg_test_fixture:scalar(
        <<"SELECT count(*) FROM enterprise_audit_event WHERE organization_id=$1 AND resource_id=$2 AND actor_role='platform_admin'">>,
        [maps:get(org_id, S), maps:get(app_id, S)],
        -1
    ).

assert_safe_audit(S) ->
    {ok, [Row]} = elib_pg:query(
        <<"SELECT actor_user_id,detail FROM enterprise_audit_event WHERE organization_id=$1 AND resource_id=$2 AND actor_role='platform_admin'">>,
        [maps:get(org_id, S), maps:get(app_id, S)]
    ),
    ?assertEqual(null, maps:get(<<"actor_user_id">>, Row)),
    Detail = maps:get(<<"detail">>, Row),
    Encoded =
        case is_binary(Detail) of
            true -> Detail;
            false -> jsone:encode(Detail)
        end,
    ?assertNotEqual(nomatch, binary:match(Encoded, <<"synthetic-platform-admin">>)),
    [
        ?assertEqual(nomatch, binary:match(Encoded, Key))
     || Key <-
            [<<"secret">>, <<"digest">>]
    ].

concurrent_cas() ->
    S = fixture(),
    Parent = self(),
    Refs = [
        begin
            Ref = make_ref(),
            spawn(fun() -> Parent ! {Ref, operation(status, S)} end),
            Ref
        end
     || _ <- [1, 2]
    ],
    Results = [
        receive
            {R, Result} -> Result
        after 10000 -> error(cas_timeout)
        end
     || R <- Refs
    ],
    ?assertEqual(lists:sort([{error, version_conflict}, ok]), lists:sort(Results)),
    ?assertEqual(1, audit_count(S)).

tenant_denial() ->
    S = fixture(),
    Before = snapshot(S),
    ?assertEqual(
        {error, not_found},
        enterprise_admin_governance_logic:set_status(
            maps:get(other_org_id, S), maps:get(app_id, S), 1, <<"disabled">>, actor()
        )
    ),
    ?assertEqual(Before, snapshot(S)),
    ?assertEqual(0, audit_count(S)).

write_evidence(Evidence) ->
    case os:getenv("IMBOY_GATE_RUN_DIR") of
        false ->
            ok;
        Dir ->
            file:write_file(
                filename:join(Dir, "governance-audit-checks.json"),
                jsone:encode(#{
                    audit_failures => Evidence,
                    concurrent_cas_one_winner => true,
                    tenant_denial => true,
                    application_credential_lifecycle_verified => true
                })
            )
    end.
