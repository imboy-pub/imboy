-module(eb_pg_canonical_material_tests).
-include_lib("eunit/include/eunit.hrl").

prepare_sealed_material_test() ->
    Clock = 1_767_225_600,
    Policy = #{policy_id => 21, policy_version => 2, retention_days => 30},
    Body = <<"synthetic enterprise direct text">>,
    KeyRef = #{key => <<1:256>>, key_version => 5},
    Params = #{
        conversation_id => 11,
        message_id => 12,
        client_msg_id => <<"direct-1">>,
        accepted_at => Clock - 1,
        sender_type => business_identity,
        identity_id => 15,
        actor_user_id => 16,
        body => Body,
        key_ref => KeyRef
    },
    {ok, #{accepted_at := Accepted, message := Message, sealed := Sealed} = Material} =
        eb_pg_canonical_tx:prepare_accepted_message(9, 10, Policy, Params, Clock),
    ?assertEqual(Clock - 1, Accepted),
    ?assertMatch(
        #{
            id := 12,
            conversation_id := 11,
            sender_business_identity_id := 15,
            actor_user_id := 16,
            client_msg_id := <<"direct-1">>,
            key_version := 5,
            policy_id := 21,
            policy_version := 2,
            retention_days := 30
        },
        Message
    ),
    ?assertEqual(Accepted + 30 * 86400, maps:get(retain_until, Message)),
    Cipher = maps:get(body_cipher, Message),
    ?assertEqual(
        binary:encode_hex(crypto:hash(sha256, Cipher), lowercase), maps:get(content_hash, Message)
    ),
    Aad = #{organization_id => 9, workspace_id => 10, conversation_id => 11, message_id => 12},
    ?assertEqual({ok, Body}, eb_managed_crypto:open(Aad, Sealed, KeyRef)),
    ?assertMatch({error, _}, eb_managed_crypto:open(Aad#{workspace_id := 17}, Sealed, KeyRef)),
    ?assertEqual(nomatch, binary:match(term_to_binary(Material), Body)),
    Future = Clock + 1,
    ?assertEqual(
        {error, {accepted_at_in_future, Future, Clock}},
        eb_pg_canonical_tx:prepare_accepted_message(
            9, 10, Policy, Params#{accepted_at := Future}, Clock
        )
    ).

project_sealed_material_test() ->
    pure_mock_fixture:run(fun check_sealed_projection/0).

check_sealed_projection() ->
    Accepted = 1_767_225_600,
    Policy = #{policy_id => 21, policy_version => 2, retention_days => 30},
    Params = #{
        conversation_id => 11,
        message_id => 12,
        client_msg_id => <<"direct-1">>,
        sender_type => business_identity,
        identity_id => 15,
        actor_user_id => 16,
        body => <<"synthetic">>,
        key_ref => #{key => <<1:256>>, key_version => 5}
    },
    {ok, #{message := Message} = Material} =
        eb_pg_canonical_tx:prepare_accepted_message(9, 10, Policy, Params, Accepted),
    Effects = #{audit_id => 18, asset_ids => [99], actor_role => <<"seat">>},
    KeepUntil = maps:get(retain_until, Message),
    Stored = Message#{created_at => Accepted},
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [{abort, 1, fun(Failure) -> meck:passthrough([Failure]) end}]},
            {eb_pg_store, [
                {append_projected_message_in, 5, fun(conn, 9, 10, M, At) when
                    M =:= Message, At =:= Accepted
                ->
                    case get(projection_state) of
                        conflict ->
                            {ok, Stored#{replayed => true, id := 13}};
                        wrong_retention_days ->
                            {ok, Stored#{replayed => true, retention_days := 31}};
                        wrong_retain_until ->
                            {ok, Stored#{replayed => true, retain_until := KeepUntil + 1}};
                        existing ->
                            {ok, Stored#{replayed => true}};
                        _ ->
                            {ok, Stored#{replayed => false}}
                    end
                end},
                {lock_assets_in, 4, fun(conn, 9, 10, [99]) ->
                    {ok, [
                        #{
                            id => 99,
                            status => active,
                            conversation_id => 11,
                            uploaded_by_user_id => 16
                        }
                    ]}
                end},
                {bind_asset_message_in, 6, fun(conn, 9, 10, 99, 12, Ts) when Ts =:= KeepUntil -> ok
                end},
                {message_asset_ids_in, 4, fun(conn, 9, 10, 12) -> {ok, [99]} end}
            ]},
            {eb_pg_audit, [
                {append_in, 3, fun(conn, 9, Event) ->
                    assert_audit_event(Event, Accepted),
                    case get(projection_state) of
                        audit_failed -> {error, fake_audit_failure};
                        _ -> {ok, 18}
                    end
                end},
                {verify_in, 3, fun(conn, 9, Event) ->
                    assert_audit_event(Event, Accepted),
                    case get(verify_failure) of
                        true -> {error, audit_projection_conflict};
                        _ -> ok
                    end
                end}
            ]}
        ],
        fun() ->
            Project = fun(Input) ->
                eb_pg_canonical_tx:project_accepted_in(conn, 9, 10, Input, Effects)
            end,
            ?assertEqual(ok, Project(Material)),
            put(projection_state, existing),
            ?assertEqual(ok, Project(Material)),
            ?assertEqual(1, meck:num_calls(eb_pg_store, bind_asset_message_in, 6)),
            ?assertEqual(1, meck:num_calls(eb_pg_audit, append_in, 3)),
            put(verify_failure, true),
            ?assertThrow(
                {rollback, {enterprise_canonical_projection_failed, audit_projection_conflict}},
                Project(Material)
            ),
            lists:foreach(
                fun(State) ->
                    put(projection_state, State),
                    ?assertThrow(
                        {rollback,
                            {enterprise_canonical_projection_failed, canonical_projection_conflict}},
                        Project(Material)
                    )
                end,
                [conflict, wrong_retention_days, wrong_retain_until]
            ),
            put(projection_state, audit_failed),
            ?assertThrow(
                {rollback, {enterprise_canonical_projection_failed, fake_audit_failure}},
                Project(Material)
            ),
            ?assertThrow(
                {rollback, {enterprise_canonical_projection_failed, invalid_canonical_projection}},
                Project(Material#{message := Message#{aad_hash := <<"wrong-tenant">>}})
            )
        end
    ).

assert_audit_event(Event, Accepted) ->
    ?assertMatch(
        #{
            id := 18,
            resource_type := <<"enterprise_message">>,
            resource_id := 12,
            action := <<"message.accept">>,
            business_identity_id := 15,
            actor_user_id := 16,
            actor_role := <<"seat">>
        },
        Event
    ),
    Detail = maps:get(detail, Event),
    ?assertEqual(Accepted, maps:get(<<"accepted_at">>, Detail)),
    ?assertEqual(lists:sort(eb_pg_canonical_tx:audit_detail_keys()), lists:sort(maps:keys(Detail))).
