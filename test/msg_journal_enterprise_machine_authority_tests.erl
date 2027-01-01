-module(msg_journal_enterprise_machine_authority_tests).
-include_lib("eunit/include/eunit.hrl").

exact_machine_witness_test() ->
    Required = #{
        nonce_epoch => 7,
        grant_key => <<0, 255, 128>>,
        grant_digest => <<255:256>>,
        authority_revisions => [{<<"authority">>, 17, <<1>>}],
        credential_domain => integration_system,
        organization_id => 9,
        organization_selection => explicit,
        nonce_key => <<255, 0, 128>>,
        signed_at_ms => 123456789,
        message_fingerprint => <<128:256>>
    },
    Local = #{
        canonical_request_sha256 => <<1:256>>,
        binding => #{credential_id => 8, organization_id => 9},
        grant => #{principal_user_id => null, source_id => 10}
    },
    Witness = maps:merge(Required, Local),
    ?assertEqual(Required, msg_journal_enterprise_machine_authority:from_witness(Witness)),
    %% Projection must not alter cryptographic bytes or omit a machine key.
    ?assertEqual(10, map_size(msg_journal_enterprise_machine_authority:from_witness(Witness))),
    ?assertEqual(Witness, maps:merge(Required, Local)).

unknown_fields_are_not_wire_contract_test() ->
    ?assertEqual(#{nonce_epoch => 9},
        msg_journal_enterprise_machine_authority:from_witness(
            #{nonce_epoch => 9, backend_only_extra => <<"not a machine key">>})).
