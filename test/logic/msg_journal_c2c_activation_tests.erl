-module(msg_journal_c2c_activation_tests).
-include_lib("eunit/include/eunit.hrl").

raft_failure_retries_same_committed_fence_test() ->
    with_cutover(fun() ->
        meck:expect(imboy_journal, activate_partition_cutover, 7, {timeout, leader}),
        ?assertEqual(
            {error, journal_cutover_unavailable}, msg_journal_c2c_cutover:ensure(11, 22, 5000)
        ),
        meck:expect(
            imboy_journal,
            activate_partition_cutover,
            7,
            {ok, {ok, #{conv_start_seq => 91}}, leader}
        ),
        ?assertEqual({ok, #{conv_start_seq => 91}}, msg_journal_c2c_cutover:ensure(11, 22, 5000)),
        ?assertEqual(
            2,
            meck:num_calls(imboy_journal, activate_partition_cutover, [
                <<"c2c:11:22">>, <<"test-tenant">>, 7, 1, 91, 90, 5000
            ])
        )
    end).

batch_returns_cursor_at_last_successful_partition_test() ->
    with_cutover(fun() ->
        meck:expect(
            msg_journal_c2c_cutover_repo,
            backfill_keys,
            2,
            {ok, [
                #{<<"partition_key">> => <<"c2c:11:22">>}, #{<<"partition_key">> => <<"c2c:11:33">>}
            ]}
        ),
        meck:expect(imboy_journal, activate_partition_cutover, 7, {ok, {ok, #{}}, leader}),
        ?assertEqual(
            {error, #{
                cursor => <<"c2c:11:22">>,
                partition => <<"c2c:11:33">>,
                reason => cutover_retired
            }},
            msg_journal_c2c_cutover:backfill(<<>>, 10)
        )
    end).

with_cutover(Fun) ->
    pure_mock_fixture:run(fun() ->
        Old = application:get_env(imboy, journal_lease_tenant),
        application:set_env(imboy, journal_lease_tenant, {dedicated, <<"test-tenant">>}),
        try
            pure_mock_fixture:with_mocks(
                [
                    {imboy_journal, [{activate_partition_cutover, 7, {error, unset}}]},
                    {msg_journal_c2c_cutover_repo, [
                        {backfill_keys, 2, {ok, []}},
                        {ensure_fence, 2, fun
                            (11, 22) ->
                                {ok, #{
                                    <<"partition_key">> => <<"c2c:11:22">>,
                                    <<"cutover_epoch">> => 7,
                                    <<"journal_start_seq">> => 1,
                                    <<"conv_start_seq">> => 91,
                                    <<"legacy_high_water_seq">> => 90
                                }};
                            (_, _) ->
                                {error, cutover_retired}
                        end}
                    ]}
                ],
                Fun
            )
        after
            case Old of
                undefined -> application:unset_env(imboy, journal_lease_tenant);
                {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value)
            end
        end
    end).
