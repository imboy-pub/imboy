-module(msg_journal_c2c_cutover_repo_tests).
-include_lib("eunit/include/eunit.hrl").

unchanged_legacy_high_water_allows_activation_test() ->
    ?assertEqual(ok, msg_journal_c2c_cutover_repo:validate_high_water(4200, 4200)).

changed_legacy_high_water_rejects_stale_mapping_test() ->
    ?assertEqual(
        {error, {legacy_high_water_changed_since_prepare, 4200, 4201}},
        msg_journal_c2c_cutover_repo:validate_high_water(4200, 4201)
    ).

invalid_legacy_high_water_rejected_test() ->
    ?assertEqual(
        {error, invalid_legacy_high_water},
        msg_journal_c2c_cutover_repo:validate_high_water(-1, 0)
    ).
