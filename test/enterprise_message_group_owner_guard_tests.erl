-module(enterprise_message_group_owner_guard_tests).
-include_lib("eunit/include/eunit.hrl").

%% Both legacy PG entrypoints must refuse a committed Journal fence before
%% allocating a message ID or writing any message/recipient/audit row.
owned_group_forbids_legacy_insert_test_() ->
    pure_mock_fixture:isolated(fun owned_group_forbids_legacy_insert/0).
owned_group_forbids_legacy_insert() ->
    pure_mock_fixture:with_mocks([
        {elib_pg,[{query,3,fun(fixture,Sql,[19]) ->
            ?assertEqual(<<"SELECT id FROM public.\"group\" WHERE id=$1 FOR UPDATE">>,Sql),
            {ok,[#{<<"id">>=>19}]}
        end}]},
        {msg_journal_c2g_cutover_repo,[{group_epoch_tx,2,fun(fixture,19) -> {ok,1} end}]}
    ],fun() ->
        ?assertEqual({error,group_not_pg_owned},enterprise_message_repo:insert_group_tx(
            fixture,<<"msg">>,101,19,<<"text">>,#{})),
        ?assertEqual({error,group_not_pg_owned},enterprise_message_repo:insert_system_group_tx(
            fixture,<<"msg">>,999,19,<<"text">>,#{})),
        ?assertEqual(2,meck:num_calls(elib_pg,query,3)),
        ?assertEqual(2,meck:num_calls(msg_journal_c2g_cutover_repo,group_epoch_tx,2))
    end).

missing_group_never_reads_owner_or_inserts_test_() ->
    pure_mock_fixture:isolated(fun missing_group_never_reads_owner_or_inserts/0).
missing_group_never_reads_owner_or_inserts() ->
    pure_mock_fixture:with_mocks([
        {elib_pg,[{query,3,{ok,[]}}]},
        {msg_journal_c2g_cutover_repo,[{group_epoch_tx,2,unowned}]}
    ],fun() ->
        ?assertEqual({error,group_not_pg_owned},enterprise_message_repo:insert_group_tx(
            fixture,<<"msg">>,101,19,<<"text">>,#{})),
        ?assertEqual(1,meck:num_calls(elib_pg,query,3)),
        ?assertEqual(0,meck:num_calls(msg_journal_c2g_cutover_repo,group_epoch_tx,2))
    end).
