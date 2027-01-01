-module(msg_journal_enterprise_idempotency_tests).
-include_lib("eunit/include/eunit.hrl").

scope_is_shared_across_message_routes_test() ->
    with_ttl(86400, fun() ->
        Ctx = #{organization_id => 31, source_kind => integration_system, source_id => 42},
        Direct = prepare(Ctx, <<"/api/internal/v1/messages/direct">>, #{<<"body">> => <<"hello">>}),
        Group = prepare(Ctx, <<"/api/internal/v1/groups/7/messages">>, #{<<"body">> => <<"hello">>}),
        Channel = prepare(Ctx, <<"/api/internal/v1/channels/7/messages">>, #{
            <<"body">> => <<"hello">>
        }),
        #{key := Key, digest := Digest, ttl_ms := 86400000} = Direct,
        ?assertMatch(#{key := Key}, Group),
        ?assertMatch(#{key := Key}, Channel),
        ?assertNotEqual(Digest, maps:get(digest, Group)),
        ?assertNotEqual(Digest, maps:get(digest, Channel)),
        ?assertNotEqual(maps:get(digest, Group), maps:get(digest, Channel)),
        ?assertNotEqual(
            Key,
            maps:get(
                key,
                prepare(
                    Ctx#{organization_id := 32},
                    <<"/api/internal/v1/messages/direct">>,
                    #{}
                )
            )
        ),
        ?assertNotEqual(
            Key,
            maps:get(
                key,
                prepare(
                    Ctx#{source_id := 43},
                    <<"/api/internal/v1/messages/direct">>,
                    #{}
                )
            )
        ),
        ?assertMatch(
            #{key := Key, digest := Digest},
            prepare(
                Ctx#{credential_id => 81},
                <<"/api/internal/v1/messages/direct">>,
                #{<<"body">> => <<"hello">>}
            )
        )
    end).

same_request_replays_exact_committed_response_test() ->
    with_ttl(3, fun() ->
        Ctx = #{organization_id => 31, source_kind => integration_system, source_id => 42},
        Path = <<"/api/internal/v1/messages/direct">>,
        Request = prepare(Ctx, Path, <<"{\"y\":2,\"x\":1}">>),
        CanonicalTwin = prepare(Ctx, Path, <<"{\"x\":1,\"y\":2}">>),
        Changed = prepare(Ctx, Path, <<"{\"x\":2,\"y\":2}">>),
        OtherScope = prepare(Ctx#{organization_id := 32}, Path, #{<<"x">> => 1, <<"y">> => 2}),
        Body = <<"{ \"accepted_at\": 1000, \"msg_id\": \"stored\" }">>,
        {ok, Receipt} = msg_journal_enterprise_idempotency:committed_receipt(
            Request, 1000, 21, 200, Body
        ),
        ?assertEqual(
            {ok, Receipt},
            msg_journal_enterprise_idempotency:committed_receipt(CanonicalTwin, 1000, 21, 200, Body)
        ),
        ?assertEqual(new, msg_journal_enterprise_idempotency:lookup(Request, missing, 1000)),
        ?assertEqual(
            {replay, #{resource_id => 21, response_code => 200, response_body => Body}},
            msg_journal_enterprise_idempotency:lookup(CanonicalTwin, Receipt, 3999)
        ),
        ?assertEqual(
            {error, digest_conflict},
            msg_journal_enterprise_idempotency:lookup(Changed, Receipt, 3999)
        ),
        ?assertEqual(
            {error, invalid_receipt},
            msg_journal_enterprise_idempotency:lookup(OtherScope, Receipt, 3999)
        ),
        ?assertEqual(
            {error, invalid_receipt},
            msg_journal_enterprise_idempotency:lookup(Request, Receipt, 999)
        ),
        ?assertEqual(
            {error, digest_conflict},
            msg_journal_enterprise_idempotency:lookup(Changed, Receipt, 4000)
        ),
        ?assertEqual(new, msg_journal_enterprise_idempotency:lookup(Changed, Receipt, 4001)),
        ?assertEqual(new, msg_journal_enterprise_idempotency:lookup(Request, Receipt, 4001)),
        {ok, Replacement} = msg_journal_enterprise_idempotency:committed_receipt(
            Changed, 4001, null, 201, <<"{}">>
        ),
        ?assertEqual(
            {replay, #{resource_id => null, response_code => 201, response_body => <<"{}">>}},
            msg_journal_enterprise_idempotency:lookup(Changed, Replacement, 4001)
        ),
        ?assertEqual(
            {error, invalid_receipt},
            msg_journal_enterprise_idempotency:lookup(Request, <<1, 0>>, 4000)
        )
    end).

request_identity_uses_existing_canonical_contract_test() ->
    with_ttl(86400, fun() ->
        Ctx = #{organization_id => 31, source_kind => integration_system, source_id => 42},
        Path = <<"/api/internal/v1/messages/direct">>,
        ?assertEqual(
            {error, invalid_request},
            msg_journal_enterprise_idempotency:prepare(Ctx, <<"\n">>, <<"POST">>, Path, #{})
        ),
        %% 退役 application 域：无 credential 域（source_id）的 Ctx 一律 invalid_request。
        ?assertEqual(
            {error, invalid_request},
            msg_journal_enterprise_idempotency:prepare(
                #{organization_id => 31, source_kind => application, application_id => 42},
                <<"k">>,
                <<"POST">>,
                Path,
                #{}
            )
        ),
        ?assertEqual(
            {error, non_canonical},
            msg_journal_enterprise_idempotency:prepare(
                Ctx, <<"k">>, <<"POST">>, Path, <<"invalid">>
            )
        ),
        Post = prepare(Ctx, Path, #{}),
        {ok, OtherMethod} = msg_journal_enterprise_idempotency:prepare(
            Ctx, <<"key-1">>, <<"PUT">>, Path, #{}
        ),
        ?assertNotEqual(maps:get(digest, Post), maps:get(digest, OtherMethod))
    end).

pg_receipt_preserves_scope_expiry_and_original_bytes_test() ->
    with_ttl(86400, fun() ->
        Ctx = #{organization_id => 31, source_kind => integration_system, source_id => 42},
        Direct = prepare(Ctx, <<"/api/internal/v1/messages/direct">>, #{}),
        Digest = maps:get(digest, Direct),
        Body = <<"{ \"msg_id\": \"original\", \"accepted\": true }">>,
        Base = #{
            <<"organization_id">> => 31,
            <<"source_kind">> => <<"integration_system">>,
            <<"source_id">> => 42,
            <<"idempotency_key">> => <<"key-1">>,
            <<"request_digest">> => binary:encode_hex(Digest, lowercase),
            <<"resource_type">> => <<"enterprise_message">>,
            <<"resource_id">> => 123,
            <<"response_code">> => 200,
            <<"response_body">> => Body,
            <<"expires_at_ms">> => 56999
        },
        ?assertEqual(
            {ok, #{
                key => maps:get(key, Direct),
                digest => Digest,
                expires_at_ms => 56999,
                response => #{resource_id => 123, response_code => 200, response_body => Body}
            }},
            msg_journal_enterprise_idempotency:prepare_pg_receipt(Base)
        ),
        External = Base#{<<"resource_type">> := <<"enterprise_webhook_config">>},
        ?assertEqual(
            {ok, #{
                key => maps:get(key, Direct),
                digest => Digest,
                expires_at_ms => 56999,
                occupancy => external_route
            }},
            msg_journal_enterprise_idempotency:prepare_pg_occupancy(External)
        ),
        ?assertEqual(
            {error, invalid_receipt}, msg_journal_enterprise_idempotency:prepare_pg_occupancy(Base)
        ),
        ?assertEqual(
            {ok, #{
                key => maps:get(key, Direct),
                digest => Digest,
                expires_at_ms => 56999,
                response => #{resource_id => 123, response_code => 200, response_body => Body}
            }},
            msg_journal_enterprise_idempotency:prepare_pg_receipt(
                Base#{<<"source_kind">> := <<"integration_system">>}
            )
        ),
        lists:foreach(
            fun(Change) ->
                ?assertEqual(
                    {error, invalid_receipt},
                    msg_journal_enterprise_idempotency:prepare_pg_receipt(maps:merge(Base, Change))
                )
            end,
            [
                #{<<"resource_type">> => <<"enterprise_webhook_config">>},
                #{<<"response_code">> => null, <<"response_body">> => null},
                #{<<"response_body">> => binary:copy(<<"a">>, 4097)},
                #{<<"request_digest">> => binary:encode_hex(Digest)},
                #{<<"expires_at_ms">> => 0}
            ]
        )
    end).

prepare(Ctx, Path, Body) ->
    {ok, Request} = msg_journal_enterprise_idempotency:prepare(
        Ctx, <<"key-1">>, <<"POST">>, Path, Body
    ),
    Request.

with_ttl(Seconds, Test) ->
    Key = enterprise_internal_idempotency_ttl_seconds,
    Old = application:get_env(imboy, Key),
    ok = application:set_env(imboy, Key, Seconds),
    try
        Test()
    after
        case Old of
            {ok, Value} -> application:set_env(imboy, Key, Value);
            undefined -> application:unset_env(imboy, Key)
        end
    end.

sealed_existing_route_replays_with_read_only_pg_lookup_test() ->
    with_sealed_idempotency(fun(Ctx, Key, Digest) ->
        Resource = <<"enterprise_friend_request">>,
        Reply = #{
            <<"request_digest">> => Digest,
            <<"resource_type">> => Resource,
            <<"expires_at_ms">> => 4010,
            <<"expired">> => false,
            <<"response_code">> => 200,
            <<"response_body">> => <<"{ \"ok\": true }">>
        },
        meck:expect(
            msg_journal_enterprise_external_receipt,
            admit_tx,
            fun(
                conn,
                11,
                #{organization_id := 3, source_kind := integration_system, source_id := 7},
                _
            ) ->
                {ok, existing, 4010}
            end
        ),
        meck:expect(
            enterprise_internal_idempotency_repo,
            find_tx,
            [conn, 3, integration_system, 7, Key],
            meck:seq([{ok, Reply}, {ok, Reply#{<<"expires_at_ms">> := 4011}}, {error, not_found}])
        ),
        ?assertMatch(
            {ok, replay, #{response_body := <<"{ \"ok\": true }">>}},
            enterprise_internal_idempotency:begin_tx(conn, Ctx, Resource, Key, Digest)
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_idempotency:begin_tx(conn, Ctx, Resource, Key, Digest)
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_idempotency:begin_tx(conn, Ctx, Resource, Key, Digest)
        ),
        ?assertEqual(0, meck:num_calls(enterprise_internal_idempotency_repo, record_tx, '_')),
        ?assertEqual(3, meck:num_calls(
            enterprise_group_system_mutation_repo, pending_tx, [conn, 3, 7, Key]
        ))
    end).

sealed_external_new_grant_records_only_allowed_resource_test() ->
    with_sealed_idempotency(fun(Ctx, Key, Digest) ->
        meck:expect(
            msg_journal_enterprise_external_receipt,
            admit_tx,
            fun(conn, 11, _, _) -> {ok, claimed, #{}} end
        ),
        meck:expect(
            enterprise_internal_idempotency_repo,
            record_tx,
            fun(
                conn,
                3,
                integration_system,
                7,
                KeyArg,
                <<"enterprise_friend_request">>,
                DigestArg,
                _
            ) when
                KeyArg =:= Key, DigestArg =:= Digest
            ->
                {ok, inserted, #{}}
            end
        ),
        ?assertEqual(
            {ok, inserted},
            enterprise_internal_idempotency:begin_tx(
                conn, Ctx, <<"enterprise_friend_request">>, Key, Digest
            )
        ),
        ?assertEqual(
            {error, security_gate_closed},
            enterprise_internal_idempotency:begin_tx(
                conn, Ctx, <<"enterprise_message">>, Key, Digest
            )
        ),
        ?assertEqual(1, meck:num_calls(msg_journal_enterprise_external_receipt, admit_tx, '_')),
        ?assertEqual(1, meck:num_calls(enterprise_internal_idempotency_repo, record_tx, '_')),
        ?assertEqual(2, meck:num_calls(
            enterprise_group_system_mutation_repo, pending_tx, [conn, 3, 7, Key]
        ))
    end).

sealed_pending_typed_membership_preempts_ordinary_receipt_test() ->
    with_sealed_idempotency(fun(Ctx, Key, Digest) ->
        %% Typed membership stores raw SHA256 in its durable intent, whereas
        %% ordinary receipt begin takes the HTTP canonical hex digest.
        Raw = binary:decode_hex(Digest),
        Different = binary:copy(<<"b">>, 64),
        Pending = {ok, #{<<"request_digest">> => Raw}},
        meck:expect(
            enterprise_group_system_mutation_repo,
            pending_tx,
            [conn, 3, 7, Key],
            meck:seq([Pending, Pending, {error, simulated_pending_lookup_failure}])
        ),
        Resource = <<"enterprise_friend_request">>,
        ?assertEqual(
            {ok, pending},
            enterprise_internal_idempotency:begin_tx(conn, Ctx, Resource, Key, Digest)
        ),
        ?assertEqual(
            {error, digest_conflict},
            enterprise_internal_idempotency:begin_tx(conn, Ctx, Resource, Key, Different)
        ),
        ?assertEqual(
            {error, simulated_pending_lookup_failure},
            enterprise_internal_idempotency:begin_tx(conn, Ctx, Resource, Key, Digest)
        ),
        ?assertEqual(3, meck:num_calls(
            enterprise_internal_idempotency_repo, serialize_tx, [conn, integration_system, 7, Key]
        )),
        ?assertEqual(3, meck:num_calls(
            enterprise_group_system_mutation_repo, pending_tx, [conn, 3, 7, Key]
        )),
        ?assertEqual(0, meck:num_calls(enterprise_receipt_snapshot_repo, state, '_')),
        ?assertEqual(0, meck:num_calls(msg_journal_enterprise_external_receipt, admit_tx, '_')),
        ?assertEqual(0, meck:num_calls(enterprise_internal_idempotency_repo, record_tx, '_')),
        ?assertEqual(0, meck:num_calls(enterprise_internal_idempotency_repo, find_tx, '_'))
    end).

with_sealed_idempotency(Test) ->
    Modules = [
        enterprise_receipt_snapshot_repo,
        enterprise_internal_idempotency_repo,
        msg_journal_enterprise_external_receipt,
        enterprise_group_system_mutation_repo
    ],
    meck:new(Modules, [non_strict]),
    try
        meck:expect(
            enterprise_receipt_snapshot_repo,
            state,
            fun(conn) -> {ok, #{epoch => 11, total => 1, sealed_digest => <<1:256>>}} end
        ),
        meck:expect(enterprise_internal_idempotency_repo, serialize_tx, fun(
            conn, integration_system, 7, <<"scope-key">>
        ) ->
            ok
        end),
        meck:expect(
            enterprise_group_system_mutation_repo,
            pending_tx,
            fun(conn, 3, 7, <<"scope-key">>) -> {ok, missing} end
        ),
        Test(
            #{organization_id => 3, source_kind => integration_system, source_id => 7},
            <<"scope-key">>,
            binary:copy(<<"a">>, 64)
        )
    after
        meck:unload(Modules)
    end.
