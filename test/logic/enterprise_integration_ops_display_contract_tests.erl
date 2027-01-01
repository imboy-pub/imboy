-module(enterprise_integration_ops_display_contract_tests).
-include_lib("eunit/include/eunit.hrl").

%% Exercise the actual display CAS boundary independently of PG: a malformed
%% persisted nonpositive identity cannot prepare a Journal revision or write.
display_cas_positive_and_invalid_identity_test_() ->
    pure_mock_fixture:isolated(fun display_cas_positive_and_invalid_identity/0).

display_cas_positive_and_invalid_identity() ->
    pure_mock_fixture:with_mocks(
        [
            {enterprise_integration_system_repo, [
                {lock_tx, 2, fun
                    (owned_conn, 55) -> {ok, #{<<"configuration_version">> => 3}};
                    (owned_conn, -7) -> {ok, #{<<"configuration_version">> => 3}};
                    (owned_conn, -8) -> {error, not_found}
                end},
                {update_display_name_cas_tx, 4, fun(owned_conn, 55, 3, <<"new">>) ->
                    {ok, 4}
                end}
            ]},
            {enterprise_announcement_group_revision, [
                {prepare_display_tx, 2, fun(owned_conn, 55) -> ok end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, version_conflict},
                enterprise_integration_ops:set_display_name_cas_tx(owned_conn, -7, 3, <<"new">>)
            ),
            ?assertEqual(
                {error, not_found},
                enterprise_integration_ops:set_display_name_cas_tx(owned_conn, -8, 3, <<"new">>)
            ),
            ?assertEqual(
                {error, invalid_request},
                enterprise_integration_ops:set_display_name_cas_tx(owned_conn, 55, 3, <<>>)
            ),
            ?assertEqual(0, meck:num_calls(enterprise_announcement_group_revision, prepare_display_tx, 2)),
            ?assertEqual(0, meck:num_calls(enterprise_integration_system_repo, update_display_name_cas_tx, 4)),
            ?assertEqual(
                {ok, 4},
                enterprise_integration_ops:set_display_name_cas_tx(owned_conn, 55, 3, <<"new">>)
            ),
            ?assertEqual(1, meck:num_calls(enterprise_announcement_group_revision, prepare_display_tx, 2)),
            ?assertEqual(1, meck:num_calls(enterprise_integration_system_repo, update_display_name_cas_tx, 4))
        end
    ).
