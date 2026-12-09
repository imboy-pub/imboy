-module(msg_journal_c2g_action_contract_tests).

-moduledoc """
journal_c2g_actions supply: the manifest key is the client's only activation
signal, so its absence must be provable while the cutover is incomplete.
""".

-include_lib("eunit/include/eunit.hrl").

disabled_by_default_test() ->
    clear(),
    ?assertEqual({error, disabled}, msg_journal_c2g_action_contract:supply()),
    ?assertNot(msg_journal_c2g_action_contract:enabled()).

enabled_ships_version_one_test() ->
    application:set_env(imboy, c2g_action_wal, true),
    try
        ?assertEqual(
            {ok, #{<<"journal_c2g_actions">> => 1}},
            msg_journal_c2g_action_contract:supply()
        )
    after
        clear()
    end.

only_a_true_flag_enables_the_lane_test() ->
    lists:foreach(
        fun(Value) ->
            application:set_env(imboy, c2g_action_wal, Value),
            ?assertEqual({error, disabled}, msg_journal_c2g_action_contract:supply())
        end,
        [false, <<"true">>, "true", 1, undefined]
    ),
    clear().

%% The merge only ever adds this key: sibling suppliers keep shipping.
supply_shape_matches_the_handler_merge_test() ->
    application:set_env(imboy, c2g_action_wal, true),
    try
        {ok, Contract} = msg_journal_c2g_action_contract:supply(),
        ?assertEqual([<<"journal_c2g_actions">>], maps:keys(Contract))
    after
        clear()
    end.

clear() ->
    application:unset_env(imboy, c2g_action_wal).
