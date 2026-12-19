-module(msg_journal_enterprise_credential_tests).
-include_lib("eunit/include/eunit.hrl").

-define(NOW, 1800000000000).
-define(EXPIRES, (?NOW + 3600000)).

roundtrip_and_bound_test() ->
    with_config(fun() ->
        lists:foreach(
            fun({Domain, Principal, Extras}) ->
                Binding = binding(Domain),
                Input = maps:merge(grant(Principal, 96), Extras),
                {ok, Value} = msg_journal_enterprise_credential:seal(Binding, Input, ?NOW),
                ?assert(byte_size(Value) =< 256),
                ?assertEqual(
                    nomatch, binary:match(base64:decode(Value), maps:get(signing_secret, Input))
                ),
                ?assertEqual(
                    {ok, Input},
                    msg_journal_enterprise_credential:open(Binding, ?EXPIRES, Value, ?NOW)
                ),
                {ok, OtherValue} = msg_journal_enterprise_credential:seal(Binding, Input, ?NOW),
                ?assertNotEqual(Value, OtherValue)
            end,
            [
                {integration_system, null, #{}}
            ]
        )
    end).

scope_and_expiry_are_authenticated_test() ->
    with_config(fun() ->
        Binding = binding(integration_system),
        Grant = grant(null, 43),
        %% Application credential domain is retired from Journal grants.
        ?assertEqual(
            {error, invalid_grant}, msg_journal_enterprise_credential:key(binding(application))
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:seal(binding(application), Grant, ?NOW)
        ),
        {ok, Value} = msg_journal_enterprise_credential:seal(Binding, Grant, ?NOW),
        {ok, Key} = msg_journal_enterprise_credential:key(Binding),
        lists:foreach(
            fun(Other) ->
                ?assertNotEqual({ok, Key}, msg_journal_enterprise_credential:key(Other)),
                ?assertEqual(
                    {error, invalid_grant},
                    msg_journal_enterprise_credential:open(Other, ?EXPIRES, Value, ?NOW)
                )
            end,
            [
                Binding#{credential_domain := application},
                Binding#{organization_id := 16},
                Binding#{credential_id := 12}
            ]
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open(Binding, ?EXPIRES + 1, Value, ?NOW)
        ),
        ?assertEqual(
            {error, expired},
            msg_journal_enterprise_credential:open(Binding, ?EXPIRES, Value, ?EXPIRES)
        ),
        Bin = base64:decode(Value),
        <<First, Rest/binary>> = Bin,
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open(
                Binding, ?EXPIRES, base64:encode(<<(First bxor 1), Rest/binary>>), ?NOW
            )
        ),
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"other">>}),
        ?assertNotEqual({ok, Key}, msg_journal_enterprise_credential:key(Binding)),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open(Binding, ?EXPIRES, Value, ?NOW)
        )
    end).

invalid_grants_and_configuration_fail_closed_test() ->
    with_config(fun() ->
        Binding = binding(integration_system),
        Grant = grant(null, 43),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:seal(
                Binding, Grant#{principal_user_id := 73}, ?NOW
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:seal(
                Binding, Grant#{application_organization_id => 15}, ?NOW
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:seal(
                Binding, Grant#{source_id := 16#8000000000000000}, ?NOW
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:seal(
                Binding, Grant#{expires_at_ms := ?NOW + 36000001}, ?NOW
            )
        ),
        ?assertEqual(
            {error, expired},
            msg_journal_enterprise_credential:seal(
                Binding, Grant, ?EXPIRES
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:key(
                Binding#{credential_id := 0}
            )
        ),
        ok = application:unset_env(imboy, journal_lease_tenant),
        ?assertEqual({error, security_gate_closed}, msg_journal_enterprise_credential:key(Binding)),
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test">>}),
        ok = application:set_env(imboy, postgre_aes_key, <<"short">>),
        ?assertEqual(
            {error, security_gate_closed},
            msg_journal_enterprise_credential:seal(
                Binding, Grant, ?NOW
            )
        )
    end).

configured_previous_key_reads_only_unexpired_grants_test() ->
    with_config(fun() ->
        Binding = binding(integration_system),
        Grant = grant(null, 43),
        {ok, Value} = msg_journal_enterprise_credential:seal(Binding, Grant, ?NOW),
        Previous = application:get_env(imboy, postgre_aes_key_old),
        try
            {ok, Current} = application:get_env(imboy, postgre_aes_key),
            ok = application:set_env(imboy, postgre_aes_key_old, Current),
            ok = application:set_env(imboy, postgre_aes_key, binary:copy(<<"new">>, 32)),
            ?assertEqual(
                {ok, Grant},
                msg_journal_enterprise_credential:open(Binding, ?EXPIRES, Value, ?NOW)
            ),
            ?assertEqual(
                {error, expired},
                msg_journal_enterprise_credential:open(Binding, ?EXPIRES, Value, ?EXPIRES)
            ),
            ok = application:unset_env(imboy, postgre_aes_key_old),
            ?assertEqual(
                {error, invalid_grant},
                msg_journal_enterprise_credential:open(Binding, ?EXPIRES, Value, ?NOW)
            )
        after
            restore(postgre_aes_key_old, Previous)
        end
    end).

wire_envelope_binds_locator_and_database_identity_test() ->
    with_config(fun() ->
        Scope = wire(integration_system, <<"ibs_12345">>, <<"alias-a">>),
        Ctx = #{
            authentication => hmac,
            source_kind => integration_system,
            source_id => 14,
            credential_id => 11,
            organization_id => 15,
            principal_user_id => null,
            organization_revision => 17,
            organization_binding => {18, 0}
        },
        Secret = binary:copy(<<"s">>, 96),
        {ok, Value} = msg_journal_enterprise_credential:seal_wire(
            Scope, Ctx, Secret, ?EXPIRES, ?NOW, 99, 5, 7
        ),
        ?assert(byte_size(Value) =< 256),
        {ok, Binding, Grant, 99, 5, 7, 17, {18, 0}, 0} = msg_journal_enterprise_credential:open_wire(
            Scope, ?EXPIRES, Value, ?NOW
        ),
        ?assertEqual(binding(integration_system), Binding),
        ?assertEqual(Secret, maps:get(signing_secret, Grant)),
        {ok, Key} = msg_journal_enterprise_credential:wire_key(Scope),
        lists:foreach(
            fun(Other) ->
                ?assertNotEqual({ok, Key}, msg_journal_enterprise_credential:wire_key(Other)),
                ?assertEqual(
                    {error, invalid_grant},
                    msg_journal_enterprise_credential:open_wire(Other, ?EXPIRES, Value, ?NOW)
                )
            end,
            [
                wire(application, <<"r10legacy_54321">>, <<"alias-a">>),
                wire(application, <<"r10legacy_12345">>, <<"alias-b">>),
                wire(integration_system, <<"ibs_54321">>, <<"alias-a">>),
                wire(application, <<"r10legacy_12345">>, absent)
            ]
        ),
        <<8, 11:64, 15:64, 99:64, 5:64, 7:64, 17:64, 18:64, 0:64, 0:64, Cipher/binary>> = Value,
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open_wire(
                Scope,
                ?EXPIRES,
                <<8, 12:64, 15:64, 99:64, 5:64, 7:64, 17:64, 18:64, 0:64, 0:64, Cipher/binary>>,
                ?NOW
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open_wire(
                Scope,
                ?EXPIRES,
                <<8, 11:64, 16:64, 99:64, 5:64, 7:64, 17:64, 18:64, 0:64, 0:64, Cipher/binary>>,
                ?NOW
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open_wire(
                Scope,
                ?EXPIRES,
                <<8, 11:64, 15:64, 100:64, 5:64, 7:64, 17:64, 18:64, 0:64, 0:64, Cipher/binary>>,
                ?NOW
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open_wire(
                Scope,
                ?EXPIRES,
                <<8, 11:64, 15:64, 99:64, 6:64, 7:64, 17:64, 18:64, 0:64, 0:64, Cipher/binary>>,
                ?NOW
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open_wire(
                Scope,
                ?EXPIRES,
                <<8, 11:64, 15:64, 99:64, 5:64, 8:64, 17:64, 18:64, 0:64, 0:64, Cipher/binary>>,
                ?NOW
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open_wire(Scope, ?EXPIRES + 1, Value, ?NOW)
        ),
        ?assertEqual(
            {error, expired},
            msg_journal_enterprise_credential:open_wire(Scope, ?EXPIRES, Value, ?EXPIRES)
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:seal_wire(
                Scope, Ctx#{organization_id := null}, Secret, ?EXPIRES, ?NOW, 99, 5, 7
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:seal_wire(
                Scope, Ctx#{authentication := bearer}, Secret, ?EXPIRES, ?NOW, 99, 5, 7
            )
        ),
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"other">>}),
        ?assertNotEqual({ok, Key}, msg_journal_enterprise_credential:wire_key(Scope)),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open_wire(Scope, ?EXPIRES, Value, ?NOW)
        )
    end).

wire_distinguishes_absent_organization_and_accepts_verified_system_test() ->
    with_config(fun() ->
        Absent = wire(integration_system, <<"ibs_12345">>, absent),
        Empty = wire(integration_system, <<"ibs_12345">>, <<>>),
        ?assertNotEqual(
            msg_journal_enterprise_credential:wire_key(Absent),
            msg_journal_enterprise_credential:wire_key(Empty)
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:wire_key(
                wire(application, <<"ibs_12345">>, <<>>)
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:wire_key(
                wire(application, <<"r10legacy_12345">>, <<>>)
            )
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:wire_key(
                wire(integration_system, <<"r10legacy_12345">>, <<>>)
            )
        ),
        Signed = wire(integration_system, <<"ibs_12345">>, <<"system-alias">>),
        Ctx = #{
            authentication => hmac,
            source_kind => integration_system,
            source_id => 14,
            credential_id => 11,
            organization_id => 15,
            principal_user_id => null,
            organization_binding => {8, 0},
            organization_revision => 17
        },
        Secret = binary:copy(<<"s">>, 32),
        {ok, Value} = msg_journal_enterprise_credential:seal_wire(
            Signed, Ctx, Secret, ?EXPIRES, ?NOW, 99, 5, 7
        ),
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:seal_wire(
                Signed,
                Ctx#{organization_binding := {8, ?EXPIRES - 1}},
                Secret,
                ?EXPIRES,
                ?NOW,
                99,
                5,
                7
            )
        ),
        <<Prefix:49/binary, 8:64, 0:64, 0:64, Cipher/binary>> = Value,
        ?assertEqual(
            {error, invalid_grant},
            msg_journal_enterprise_credential:open_wire(
                Signed, ?EXPIRES, <<Prefix/binary, 9:64, 0:64, 0:64, Cipher/binary>>, ?NOW
            )
        ),
        ?assertEqual(
            {ok, binding(integration_system), (grant(null, 32))#{signing_secret := Secret}, 99, 5,
                7, 17, {8, 0}, 0},
            msg_journal_enterprise_credential:open_wire(Signed, ?EXPIRES, Value, ?NOW)
        )
    end).

wire(Domain, Prefix, Organization) ->
    Headers =
        case Organization of
            absent -> #{};
            _ -> #{<<"x-imboy-organization">> => Organization}
        end,
    #{credential_domain => Domain, prefix => Prefix, headers => Headers}.

binding(Domain) ->
    #{credential_domain => Domain, credential_id => 11, organization_id => 15}.

grant(Principal, Length) ->
    #{
        source_id => 14,
        principal_user_id => Principal,
        signing_secret => binary:copy(<<"e">>, Length),
        expires_at_ms => ?EXPIRES
    }.

with_config(Test) ->
    OldTenant = application:get_env(imboy, journal_lease_tenant),
    OldKey = application:get_env(imboy, postgre_aes_key),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test">>}),
    ok = application:set_env(imboy, postgre_aes_key, binary:copy(<<"k">>, 32)),
    try
        Test()
    after
        restore(journal_lease_tenant, OldTenant),
        restore(postgre_aes_key, OldKey)
    end.

restore(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore(Key, undefined) -> application:unset_env(imboy, Key).
