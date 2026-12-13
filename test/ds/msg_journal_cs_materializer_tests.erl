-module(msg_journal_cs_materializer_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SCOPE, {11, 22, 33}).

exact_active_version_and_managed_seal_test() ->
    fixture(fun() ->
        {ok, Message, Effects} = prepare(admission(completed), text(), 0),
        ?assertMatch(
            #{
                sender_type := business_identity,
                sender_business_identity_id := 55,
                actor_user_id := 44,
                key_version := 2,
                policy_id := 77,
                policy_version := 8,
                retention_days := 60
            },
            Message
        ),
        ?assertEqual(false, maps:is_key(body, Message)),
        ?assertEqual(false, maps:is_key(key_ref, Message)),
        ?assertMatch(
            #{session_id := 66, event_id := 100, audit_id := 101, response_effect := none}, Effects
        ),
        {ok, KeyRef} = eb_env_keyring:key_ref(),
        #{id := Id, body_cipher := Cipher, aad_hash := Aad, content_hash := Hash} = Message,
        ?assertEqual(binary:encode_hex(crypto:hash(sha256, Cipher), lowercase), Hash),
        ?assertEqual(
            {ok, <<"fixture-body">>},
            eb_managed_crypto:open_message_body(
                11, 22, 33, Id, Cipher, 2, Aad, KeyRef
            )
        ),
        ?assertMatch(
            {error, _}, eb_managed_crypto:open_message_body(11, 22, 34, Id, Cipher, 2, Aad, KeyRef)
        ),
        ?assertEqual(
            {error, cs_key_version_not_active},
            prepare((admission(completed))#{key_version := 1}, text(), 0)
        )
    end).

unavailable_authority_has_no_defaults_test() ->
    fixture(fun() ->
        ?assertEqual(
            {error, cs_response_state_unavailable},
            prepare(maps:remove(response_state, admission(completed)), text(), 0)
        ),
        ?assertEqual(
            {error, cs_journal_asset_reservation_unavailable},
            prepare(admission(completed), (text())#{asset_ids := [123]}, 0)
        ),
        ok = application:unset_env(imboy, eb_enterprise_keyring),
        ?assertEqual({error, cs_keyring_unavailable}, prepare(admission(completed), text(), 0)),
        ?assertEqual(0, meck:num_calls(elib_tsid, generate, 1))
    end).

first_response_uses_trusted_visitor_fact_test() ->
    fixture(fun() ->
        {ok, _, #{response_effect := Effect}} =
            prepare(admission({awaiting_first_human, 88, 1234}), text(), 0),
        ?assertEqual({first_human, 88, 1234}, Effect)
    end).

durable_no_visitor_or_completed_after_advanced_head_test_() ->
    [
        ?_test(
            fixture(fun() ->
                #{response_state := State} = Admission = admission(Kind),
                {ok, _, #{response_effect := none}} =
                    prepare(Admission#{response_state := State#{head := Head}}, text(), Head)
            end)
        )
     || {Kind, Head} <- [{no_visitor, 4}, {completed, 10000}]
    ].

mismatched_state_session_or_head_fails_before_sealing_test() ->
    fixture(fun() ->
        #{response_state := State} = Admission = admission(completed),
        ?assertEqual(
            {error, cs_response_state_unavailable},
            prepare(Admission#{response_state := State#{session_id := 67}}, text(), 0)
        ),
        ?assertEqual(
            {error, cs_response_state_unavailable},
            prepare(Admission, text(), 1)
        ),
        ?assertEqual(
            {error, cs_response_state_unavailable},
            prepare(Admission#{response_state := State#{state := unknown}}, text(), 0)
        ),
        ?assertEqual(0, meck:num_calls(elib_tsid, generate, 1))
    end).

visitor_seals_and_only_sets_the_first_effect_test() ->
    fixture(fun() ->
        Visitor = fun(State, Head) ->
            msg_journal_cs_materializer:prepare_visitor(?SCOPE, 45, admission(State), text(), Head)
        end,
        {ok,
            #{
                id := Id,
                body_cipher := Cipher,
                aad_hash := Aad,
                sender_type := contact,
                sender_contact_id := 45,
                actor_user_id := undefined
            },
            #{response_effect := first_visitor}} = Visitor(no_visitor, 0),
        {ok, KeyRef} = eb_env_keyring:key_ref(),
        ?assertEqual(
            {ok, <<"fixture-body">>},
            eb_managed_crypto:open_message_body(11, 22, 33, Id, Cipher, 2, Aad, KeyRef)
        ),
        ?assertMatch(
            {ok, _, #{response_effect := none}}, Visitor({awaiting_first_human, 88, 1234}, 0)
        ),
        ?assertMatch({ok, _, #{response_effect := none}}, Visitor(completed, 0)),
        ?assertEqual({error, cs_response_state_unavailable}, Visitor(no_visitor, 1))
    end).

fixture(Work) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_tsid, [
                    {generate, 1, fun
                        (enterprise_message) -> 99;
                        (cs_event) -> 100;
                        (enterprise_audit) -> 101
                    end}
                ]}
            ],
            fun() ->
                ok = application:set_env(imboy, eb_enterprise_keyring, #{
                    active_version => 2,
                    keys => #{1 => binary:encode_hex(<<1:256>>), 2 => binary:encode_hex(<<2:256>>)}
                }),
                Work()
            end
        )
    end).

admission(State) ->
    #{
        identity => 55,
        session_id => 66,
        policy_id => 77,
        policy_version => 8,
        retention_days => 60,
        key_version => 2,
        response_state => #{head => 0, session_id => 66, state => State}
    }.

text() -> #{body => <<"fixture-body">>, client_msg_id => <<"client-id">>, asset_ids => []}.

prepare(Admission, Input, Head) ->
    msg_journal_cs_materializer:prepare(?SCOPE, 44, Admission, Input, Head).
