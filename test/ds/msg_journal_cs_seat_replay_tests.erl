-module(msg_journal_cs_seat_replay_tests).
-include_lib("eunit/include/eunit.hrl").

current_authority_and_page_boundary_test() ->
    fixture(fun() ->
        ?assertEqual(
            {ok, #{
                messages => [],
                head => 3,
                through_seq => 3,
                next_after => 3,
                has_more => false
            }},
            page(3, latest)
        ),
        ?assertEqual({error, cs_journal_replay_unavailable}, page(2, latest)),
        ?assertEqual({error, cs_journal_replay_unavailable}, page(3, 4)),
        ?assertEqual({error, invalid_cs_replay_request}, page(3, 2)),
        ?assertEqual(3, meck:num_calls(imboy_journal, cs_conversation_replay, 3))
    end).

invalidated_or_mismatched_authority_does_not_replay_test() ->
    fixture(fun() ->
        meck:expect(msg_journal_cs_send_authority, resolve, fun(_, _) ->
            {error, revision_guard_pending}
        end),
        ?assertEqual({error, revision_guard_pending}, page(0, latest)),
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"other">>}),
        ?assertEqual({error, cs_journal_tenant_mismatch}, page(0, latest)),
        ?assertEqual(0, meck:num_calls(imboy_journal, cs_conversation_replay, 3))
    end).

historical_key_and_cross_session_rejection_test() ->
    fixture(fun() ->
        ok = application:set_env(imboy, eb_enterprise_keyring, #{
            active_version => 2,
            keys => #{1 => binary:encode_hex(<<1:256>>), 2 => binary:encode_hex(<<2:256>>)}
        }),
        serve(event(66)),
        ?assertMatch(
            {ok, #{
                messages := [
                    #{
                        id := 99,
                        body := <<"text">>,
                        wal_seq := 1,
                        organization_id := 11,
                        workspace_id := 22,
                        conversation_id := 33,
                        created_at := 1234
                    }
                ],
                next_after := 1
            }},
            page(0, latest)
        ),
        serve(event(67)),
        ?assertEqual({error, invalid_cs_replay_event}, page(0, latest))
    end).

serve(Event) ->
    meck:expect(imboy_journal, cs_conversation_replay, fun(_, _, _) ->
        {ok,
            {ok, #{
                head => 1,
                through_seq => 1,
                next_after => 1,
                has_more => false,
                events => [Event]
            }},
            leader}
    end).

event(Session) ->
    {ok, KeyRef} = eb_env_keyring:key_ref(),
    AadFields = #{
        organization_id => 11, workspace_id => 22, conversation_id => 33, message_id => 99
    },
    {ok, #{cipher := Cipher, aad_hash := Aad}} = eb_managed_crypto:seal(
        AadFields, <<"text">>, KeyRef#{key_version := 1}
    ),
    Message = #{
        id => 99,
        conversation_id => 33,
        sender_type => business_identity,
        sender_contact_id => undefined,
        sender_business_identity_id => 55,
        actor_user_id => 44,
        client_msg_id => <<"message">>,
        body_cipher => Cipher,
        key_version => 1,
        aad_hash => Aad,
        content_hash => binary:encode_hex(crypto:hash(sha256, Cipher), lowercase),
        policy_id => 77,
        policy_version => 2,
        retention_days => 1
    },
    {ok, Payload} = msg_journal_cs_accepted_event:encode(11, 22, Message, #{
        session_id => Session,
        event_id => 100,
        audit_id => 101,
        asset_ids => [],
        response_effect => none
    }),
    EventId = <<"fenced-event:", (binary:copy(<<"0">>, 64))/binary>>,
    #{
        event_id => EventId,
        partition_key => <<"partition">>,
        partition_seq => 1,
        event_type => <<"event.fenced.v1">>,
        schema_version => 1,
        accepted_at_ms => 1234999,
        payload => Payload
    }.

page(After, Upper) ->
    msg_journal_cs_seat_replay:page({11, 22, 33}, #{}, #{
        after_seq => After, limit => 4, through_seq => Upper
    }).

fixture(Work) ->
    Proof = #{aud => session, actor => 44, tenant => <<"tenant">>},
    Key = <<"cs-conversation:11:22:33">>,
    Fence = [{Key, 12, <<1, 1, 44:64, 55:64>>}],
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_ws_session, [{proof, 1, fun(#{}) -> {ok, Proof} end}]},
                {msg_journal_cs_send_authority, [
                    {resolve, 2, fun({11, 22, 33}, 44) ->
                        {ok, #{expected_revisions => Fence, session_id => 66}}
                    end}
                ]},
                {msg_journal_cs_conversation_revision, [
                    {scope_key, 1, fun({11, 22, 33}) -> Key end}
                ]},
                {msg_journal_projector, [{timeout_ms, 0, fun() -> 500 end}]},
                {imboy_journal, [
                    {fenced_event_partition, 2, fun(<<"tenant">>, KeyArg) when KeyArg =:= Key ->
                        <<"partition">>
                    end},
                    {cs_conversation_replay, 3, fun(
                        #{scope := KeyArg, expected_revisions := FenceArg, limit := 4},
                        ProofArg,
                        500
                    ) when KeyArg =:= Key, FenceArg =:= Fence, ProofArg =:= Proof ->
                        {ok,
                            {ok, #{
                                head => 3,
                                through_seq => 3,
                                next_after => 3,
                                has_more => false,
                                events => []
                            }},
                            leader}
                    end}
                ]}
            ],
            fun() ->
                Previous = application:get_env(imboy, journal_lease_tenant),
                ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
                try
                    Work()
                after
                    case Previous of
                        {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value);
                        undefined -> application:unset_env(imboy, journal_lease_tenant)
                    end
                end
            end
        )
    end).
