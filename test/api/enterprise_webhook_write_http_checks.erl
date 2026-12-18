-module(enterprise_webhook_write_http_checks).
-export([run/1]).
-include_lib("eunit/include/eunit.hrl").

webhook_write_http_test_() ->
    {timeout, 900,
        {setup, fun intbe02_sso_support:setup_all/0, fun teardown_sso/1, fun(S) ->
            {timeout, 900, fun() -> run(S) end}
        end}}.

teardown_sso(S) ->
    try
        intbe02_sso_support:teardown_all(S)
    after
        inttest_marker_db:release(S)
    end.

run(S) ->
    secret_snapshot(S),
    lists:foreach(
        fun({Kind, Mode}) -> failed_write(S, Kind, Mode) end,
        [{K, M} || K <- [secret, config], M <- [drop, raise]]
    ).

secret_snapshot(S) ->
    Input = #{
        <<"url">> => <<"https://oa.customer.example.com/intbe02/hook">>,
        <<"events">> => [<<"file.confirmed">>],
        <<"rotate">> => true
    },
    Key = <<"webhook-secret-snapshot">>,
    First = request(S, Input, Key),
    ?assertEqual(200, maps:get(status, First)),
    #{<<"secret_once">> := #{<<"secret">> := Secret}} = jsone:decode(maps:get(body, First)),
    Stored = cs_pg_test_fixture:scalar(
        <<"SELECT response_body FROM enterprise_internal_idempotency WHERE organization_id=995101 AND source_kind='integration_system' AND source_id=$1 AND idempotency_key=$2">>,
        [system_id(S), Key],
        <<>>
    ),
    ?assert(byte_size(Stored) > 0),
    Retry = request(S, Input, Key),
    Contains = binary:match(Stored, Secret) =/= nomatch,
    Matches = maps:get(body, First) =:= maps:get(body, Retry),
    ok = write_gate_file(
        "webhook-secret-snapshot.json",
        jsone:encode(#{
            raw_contains_secret => Contains,
            replay_matches => Matches,
            first_status => maps:get(status, First),
            replay_status => maps:get(status, Retry)
        })
    ),
    ?assertNot(Contains),
    ?assert(Matches),
    ?assertEqual(200, maps:get(status, Retry)),
    legacy_snapshot(S, Input, Key, Stored, maps:get(body, First)),
    snapshot_faults(S, Input, Key, Stored).

legacy_snapshot(S, Input, Key, Stored, Body) ->
    Sql =
        <<"UPDATE enterprise_internal_idempotency SET response_body=$3 WHERE organization_id=995101 AND source_kind='integration_system' AND source_id=$1 AND idempotency_key=$2">>,
    Params = [system_id(S), Key],
    try
        ok = cs_pg_test_fixture:exec(Sql, Params ++ [Body]),
        Replay = request(S, Input, Key),
        ?assertEqual(200, maps:get(status, Replay)),
        ?assert(Body =:= maps:get(body, Replay))
    after
        ok = cs_pg_test_fixture:exec(Sql, Params ++ [Stored])
    end.

snapshot_faults(S, Input, Key, Stored) ->
    Before = snapshot(S),
    Count = audit_count(S),
    Params = [system_id(S), Key],
    Update =
        <<"UPDATE enterprise_internal_idempotency SET response_body=$3 WHERE organization_id=995101 AND source_kind='integration_system' AND source_id=$1 AND idempotency_key=$2">>,
    try
        ok = cs_pg_test_fixture:exec(Update, Params ++ [<<"{\"_imboy_snapshot_v1\":\"broken\"}">>]),
        assert_snapshot_failure(request(S, Input, Key)),
        ?assertEqual(Before, snapshot(S)),
        ?assertEqual(Count, audit_count(S))
    after
        ok = cs_pg_test_fixture:exec(Update, Params ++ [Stored])
    end,
    Move =
        <<"UPDATE enterprise_internal_idempotency SET idempotency_key=$3 WHERE organization_id=995101 AND source_kind='integration_system' AND source_id=$1 AND idempotency_key=$2">>,
    Other = <<Key/binary, "-copied">>,
    try
        ok = cs_pg_test_fixture:exec(Move, Params ++ [Other]),
        assert_snapshot_failure(request(S, Input, Other)),
        ?assertEqual(Before, snapshot(S)),
        ?assertEqual(Count, audit_count(S))
    after
        ok = cs_pg_test_fixture:exec(Move, [system_id(S), Other, Key])
    end,
    snapshot_key_fault(S, Input, Key),
    ?assertEqual(Before, snapshot(S)),
    ?assertEqual(Count, audit_count(S)),
    ok = write_gate_file(
        "webhook-snapshot-faults.json",
        jsone:encode(#{
            tampered_cipher => 500,
            copied_key => 500,
            missing_key => 401,
            wrong_key => 401,
            previous_key_replay => 200,
            business_state_unchanged => true,
            audit_delta => 0
        })
    ).

snapshot_key_fault(S, Input, Key) ->
    {ok, Master} = application:get_env(imboy, postgre_aes_key),
    Original = request(S, Input, Key),
    ?assertEqual(200, maps:get(status, Original)),
    try
        application:set_env(imboy, postgre_aes_key, <<>>),
        assert_key_rejection(request(S, Input, Key)),
        Update = Input#{
            <<"rotate">> => false,
            <<"url">> => <<"https://oa.customer.example.com/intbe02/missing-key">>
        },
        assert_key_rejection(request(S, Update, <<Key/binary, "-missing-key-write">>)),
        application:set_env(imboy, postgre_aes_key, <<"SYNTHETIC-WRONG-KEY">>),
        assert_key_rejection(request(S, Input, Key)),
        application:set_env(imboy, postgre_aes_key_old, Master),
        Previous = request(S, Input, Key),
        ?assertEqual(200, maps:get(status, Previous)),
        ?assert(maps:get(body, Original) =:= maps:get(body, Previous))
    after
        application:set_env(imboy, postgre_aes_key, Master),
        application:unset_env(imboy, postgre_aes_key_old)
    end.

assert_snapshot_failure(R) ->
    ?assertEqual(500, maps:get(status, R)),
    Json = jsone:decode(maps:get(body, R)),
    ?assertEqual(<<"internal_error">>, error_code(Json)),
    ?assertNot(maps:is_key(<<"secret">>, Json)),
    ?assertNot(maps:is_key(<<"secret_once">>, Json)).

failed_write(S, Kind, Mode) ->
    Prefix = <<(atom_to_binary(Kind))/binary, "-", (atom_to_binary(Mode))/binary>>,
    Initial = #{
        <<"url">> => <<"https://oa.customer.example.com/intbe02/hook">>,
        <<"events">> => [<<"file.confirmed">>],
        <<"rotate">> => true
    },
    First = request(S, Initial, <<Prefix/binary, "-initial">>),
    assert_persisted_secret(S, First, secret),
    FirstSecret = persisted_secret(S),
    Before = snapshot(S),
    Count = audit_count(S),
    install_failure(Kind, Mode),
    Input =
        case Kind of
            secret ->
                Initial;
            config ->
                Initial#{
                    <<"rotate">> => false,
                    <<"url">> => <<"https://oa.customer.example.com/intbe02/new-hook">>
                }
        end,
    Key = <<Prefix/binary, "-failed">>,
    R =
        try
            request(S, Input, Key)
        after
            remove_failure()
        end,
    Json = jsone:decode(maps:get(body, R)),
    ok = record_failure(S, Kind, Mode, R, Before, Count, Json),
    %% config/drop skips update_endpoint_tx's row -> {ok,0} maps to CAS
    %% version_conflict (409); all other fault shapes surface internal_error.
    {ExpectedStatus, ExpectedCode} =
        case {Kind, Mode} of
            {config, drop} -> {409, <<"version_conflict">>};
            _ -> {500, <<"internal_error">>}
        end,
    ?assertEqual(ExpectedStatus, maps:get(status, R)),
    ?assertEqual(ExpectedCode, error_code(Json)),
    ?assertEqual(Before, snapshot(S)),
    ?assertEqual(Count, audit_count(S)),
    ?assertNot(maps:is_key(<<"secret">>, Json)),
    ?assertNot(maps:is_key(<<"secret_once">>, Json)),
    Retry = request(S, Input, Key),
    assert_persisted_secret(S, Retry, Kind),
    case Kind of
        config -> ?assertEqual(FirstSecret, persisted_secret(S));
        secret -> ok
    end,
    ?assertEqual(Count + 1, audit_count(S)).

record_failure(S, Kind, Mode, R, Before, Count, Json) ->
    StoredMatches =
        case secret_from_result(Json) of
            {ok, Secret} -> persisted_secret(S) =:= {ok, Secret};
            error -> null
        end,
    Safe = #{
        operation => Kind,
        failure => Mode,
        http_status => maps:get(status, R),
        state_unchanged => Before =:= snapshot(S),
        audit_delta => audit_count(S) - Count,
        returned_secret_matches_storage => StoredMatches
    },
    append_gate_file("webhook-write-failures.jsonl", [jsone:encode(Safe), <<"\n">>]).

assert_persisted_secret(S, R, Kind) ->
    ?assertEqual(200, maps:get(status, R)),
    Json = jsone:decode(maps:get(body, R)),
    case Kind of
        secret ->
            Secret = secret_of(Json),
            ?assertEqual({ok, Secret}, persisted_secret(S));
        config ->
            ?assertNot(maps:is_key(<<"secret_once">>, Json))
    end.

persisted_secret(S) ->
    Enc = cs_pg_test_fixture:scalar(
        <<"SELECT signing_secret_enc FROM enterprise_webhook_config WHERE organization_id=995101 AND integration_system_id=$1 AND deleted_at IS NULL LIMIT 1">>,
        [system_id(S)],
        <<>>
    ),
    case Enc of
        Bin when is_binary(Bin), Bin =/= <<>> ->
            enterprise_webhook_config_repo:decrypt_secret(Bin);
        _ ->
            {error, missing_secret}
    end.

request(S, Input, Key) ->
    intbe02_http_support:with_public_dns(fun() ->
        intbe02_sso_support:sys_http(
            S,
            <<"PUT">>,
            <<"/api/internal/v1/integration/webhook">>,
            Input,
            intbe02_http_support:idem(Key)
        )
    end).

install_failure(Kind, Mode) ->
    Field =
        case Kind of
            secret -> <<"signing_secret_enc">>;
            config -> <<"url">>
        end,
    Failure =
        case Mode of
            drop -> <<"RETURN NULL;">>;
            raise -> <<"RAISE EXCEPTION 'synthetic webhook write failure';">>
        end,
    ok = cs_pg_test_fixture:exec(
        <<"CREATE FUNCTION gate_skip_webhook_write() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN IF NEW.",
            Field/binary, " IS DISTINCT FROM OLD.", Field/binary, " THEN ", Failure/binary,
            " END IF; RETURN NEW; END $$">>,
        []
    ),
    cs_pg_test_fixture:exec(
        <<"CREATE TRIGGER gate_skip_webhook_write BEFORE UPDATE ON enterprise_webhook_config FOR EACH ROW EXECUTE FUNCTION gate_skip_webhook_write()">>,
        []
    ).

remove_failure() ->
    ok = cs_pg_test_fixture:exec(
        <<"DROP TRIGGER gate_skip_webhook_write ON enterprise_webhook_config">>, []
    ),
    cs_pg_test_fixture:exec(<<"DROP FUNCTION gate_skip_webhook_write()">>, []).

snapshot(S) ->
    cs_pg_test_fixture:scalar(
        <<"SELECT md5(to_jsonb(c)::text) FROM enterprise_webhook_config c WHERE c.organization_id=995101 AND c.integration_system_id=$1">>,
        [system_id(S)],
        undefined
    ).

audit_count(S) ->
    cs_pg_test_fixture:scalar(
        <<"SELECT count(*) FROM enterprise_audit_event WHERE organization_id=995101 AND resource_id=$1 AND action='webhook.configured'">>,
        [system_id(S)],
        -1
    ).

%% Credential decryption uses the same master key, so rejection precedes snapshot replay.
assert_key_rejection(R) ->
    ?assertEqual(401, maps:get(status, R)),
    #{<<"error">> := #{<<"code">> := <<"invalid_credential">>}} = jsone:decode(maps:get(body, R)),
    ok.

system_id(S) ->
    maps:get(system_id, maps:get(sso, S)).

secret_of(Json) ->
    maps:get(<<"secret">>, maps:get(<<"secret_once">>, Json)).

secret_from_result(#{<<"secret_once">> := #{<<"secret">> := Secret}}) ->
    {ok, Secret};
secret_from_result(#{<<"secret">> := Secret}) ->
    {ok, Secret};
secret_from_result(_) ->
    error.

error_code(Json) ->
    maps:get(<<"code">>, maps:get(<<"error">>, Json)).

write_gate_file(Name, Bin) ->
    case os:getenv("IMBOY_GATE_RUN_DIR") of
        false ->
            ok;
        Dir ->
            file:write_file(filename:join(Dir, Name), Bin)
    end.

append_gate_file(Name, Bin) ->
    case os:getenv("IMBOY_GATE_RUN_DIR") of
        false ->
            ok;
        Dir ->
            file:write_file(filename:join(Dir, Name), Bin, [append])
    end.
