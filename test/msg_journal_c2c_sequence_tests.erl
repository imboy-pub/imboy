-module(msg_journal_c2c_sequence_tests).
-include_lib("eunit/include/eunit.hrl").

maps_first_journal_event_to_cutover_conv_sequence_test() ->
    ?assertEqual({ok, 4201}, msg_journal_c2c_sequence:map(17, 17, 4201)).

maps_forward_without_sequence_reset_test() ->
    ?assertEqual({ok, 4202}, msg_journal_c2c_sequence:map(18, 17, 4201)),
    ?assertEqual({ok, 4300}, msg_journal_c2c_sequence:map(116, 17, 4201)).

rejects_pre_cutover_journal_sequence_test() ->
    ?assertEqual({error, journal_sequence_before_cutover},
                 msg_journal_c2c_sequence:map(16, 17, 4201)).

rejects_invalid_mapping_inputs_test() ->
    ?assertEqual({error, invalid_sequence_mapping},
                 msg_journal_c2c_sequence:map(1, 0, 1)),
    ?assertEqual({error, invalid_sequence_mapping},
                 msg_journal_c2c_sequence:map(1, 1, 0)).
