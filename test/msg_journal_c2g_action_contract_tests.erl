-module(msg_journal_c2g_action_contract_tests).

-moduledoc """
journal_c2g_actions supply: the key is always shipped (PG30 owner rule
2026-12-10 removed the `imboy.c2g_action_wal` business switch). The cutover
prerequisite is enforced by the pre-start backfill command and the startup
health gate, never by withholding the contract.
""".

-include_lib("eunit/include/eunit.hrl").

always_supplies_version_one_test() ->
    clear(),
    ?assertEqual(
        {ok, #{<<"journal_c2g_actions">> => 1}},
        msg_journal_c2g_action_contract:supply()
    ).

%% The removed switch must not resurrect: no legacy env value withholds the key.
legacy_env_cannot_withhold_the_contract_test() ->
    lists:foreach(
        fun(Value) ->
            application:set_env(imboy, c2g_action_wal, Value),
            ?assertEqual(
                {ok, #{<<"journal_c2g_actions">> => 1}},
                msg_journal_c2g_action_contract:supply()
            )
        end,
        [false, true, <<"false">>, "0", 0]
    ),
    clear().

%% The switch API is gone, not merely defaulted on.
enabled_api_is_absent_test() ->
    _ = msg_journal_c2g_action_contract:module_info(),
    ?assertNot(erlang:function_exported(msg_journal_c2g_action_contract, enabled, 0)).

%% The merge only ever adds this key: sibling suppliers keep shipping.
supply_shape_matches_the_handler_merge_test() ->
    {ok, Contract} = msg_journal_c2g_action_contract:supply(),
    ?assertEqual([<<"journal_c2g_actions">>], maps:keys(Contract)).

clear() ->
    application:unset_env(imboy, c2g_action_wal).
