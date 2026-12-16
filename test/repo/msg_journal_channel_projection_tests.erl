-module(msg_journal_channel_projection_tests).
-include_lib("eunit/include/eunit.hrl").

fenced_projection_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> check(Mode) end))
     || Mode <- [
            valid, enterprise, replayed_enterprise, forged, unverified, wrong_partition, wrong_actor
        ]
    ].

check(Mode) ->
    Tenant = <<"test-tenant">>,
    Partition = <<"fenced:test">>,
    Base = #{
        <<"domain">> => <<"channel_feed">>,
        <<"kind">> => <<"edit">>,
        <<"channel_id">> => 10,
        <<"message_id">> => 20,
        <<"actor_id">> => 30,
        <<"content">> => <<"updated">>,
        <<"revision">> => binary:copy(<<"a">>, 32)
    },
    Attribution = #{
        <<"organization_id">> => 2,
        <<"sender_kind">> => <<"human">>,
        <<"source_kind">> => <<"application">>,
        <<"source_id">> => 8,
        <<"msg_id">> => <<"wire-id">>
    },
    Payload =
        case Mode of
            M when M =:= enterprise; M =:= replayed_enterprise; M =:= forged ->
                Base#{
                    <<"kind">> := <<"publish">>,
                    <<"msg_type">> => <<"text">>,
                    <<"message_payload">> => #{},
                    <<"enterprise_attribution">> => Attribution
                };
            _ ->
                Base
        end,
    Verify =
        case Mode of
            unverified -> {ok, {error, untrusted_fenced_event}, leader};
            _ -> {ok, ok, leader}
        end,
    ExpectedPartition =
        case Mode of
            wrong_partition -> <<"fenced:other">>;
            _ -> Partition
        end,
    Producer =
        case Mode of
            wrong_actor -> <<"31">>;
            _ -> <<"30">>
        end,
    Event = #{
        partition_key => Partition,
        partition_seq => 3,
        accepted_at_ms => 500000,
        producer_id => Producer,
        event_type => <<"event.fenced.v1">>,
        schema_version => 1,
        payload => iolist_to_binary(json:encode(Payload)),
        enterprise_admitted => (Mode =:= enterprise orelse Mode =:= replayed_enterprise)
    },
    Prev = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, Tenant}),
    try
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {abort, 1, fun(Error) -> throw(Error) end},
                    {query, 3, fun(tx, _, [<<"10">>]) -> {ok, [#{<<"channel">> => <<"10">>}]} end}
                ]},
                {imboy_journal, [
                    {verify_fenced_event, 2, fun(E, _) when E =:= Event -> Verify end},
                    {fenced_event_partition, 2, fun(T, <<"channel:10">>) when T =:= Tenant ->
                        ExpectedPartition
                    end}
                ]},
                {enterprise_channel_message_repo, [
                    {project_tx, 9, fun(
                        tx,
                        20,
                        10,
                        2,
                        30,
                        <<"wire-id">>,
                        <<"text">>,
                        #{},
                        _
                    ) ->
                        ok
                    end}
                ]},
                {enterprise_message_origin_repo, [
                    {project_channel_tx, 6, fun(tx, <<"wire-id">>, 20, 30, 10, Origin) when
                        Origin =:= Attribution
                    ->
                        ok
                    end}
                ]},
                {channel_message_ds, [
                    {stage_feed_notice, 5, fun(tx, 10, 20, 500000, Body) when
                        Body =:= Payload
                    ->
                        ok
                    end}
                ]},
                {channel_message_repo, [
                    {project_feed_tx, 6, fun(tx, 10, 20, 30, Ts, Body) when
                        is_binary(Ts), Body =:= Payload
                    ->
                        case Mode of
                            replayed_enterprise -> already_projected;
                            _ -> ok
                        end
                    end}
                ]}
            ],
            fun() ->
                Result =
                    try
                        msg_journal_channel_projection:project(tx, Partition, 3, Event)
                    catch
                        throw:{abort_tx, Error} -> Error;
                        throw:Error -> Error
                    end,
                case Mode of
                    valid ->
                        ?assertEqual(ok, Result);
                    enterprise ->
                        ?assertEqual(ok, Result);
                    replayed_enterprise ->
                        ?assertEqual(ok, Result);
                    forged ->
                        ?assertEqual({rollback, untrusted_enterprise_channel_origin}, Result);
                    unverified ->
                        ?assertEqual({rollback, {channel_feed_event_not_verified, Verify}}, Result);
                    wrong_partition ->
                        ?assertEqual({rollback, channel_feed_partition_mismatch}, Result);
                    wrong_actor ->
                        ?assertEqual({rollback, channel_feed_identity_mismatch}, Result)
                end,
                Count =
                    case Mode of
                        M1 when M1 =:= valid; M1 =:= enterprise -> 1;
                        _ -> 0
                    end,
                EnterpriseCount =
                    case Mode of
                        M2 when M2 =:= enterprise; M2 =:= replayed_enterprise -> 1;
                        _ -> 0
                    end,
                ProjectionCount =
                    case Mode of
                        M3 when M3 =:= forged; M3 =:= replayed_enterprise -> 1;
                        _ -> Count
                    end,
                ?assertEqual(ProjectionCount, meck:num_calls(elib_pg, query, 3)),
                ?assertEqual(
                    ProjectionCount, meck:num_calls(channel_message_repo, project_feed_tx, '_')
                ),
                ?assertEqual(Count, meck:num_calls(channel_message_ds, stage_feed_notice, 5)),
                ?assertEqual(
                    EnterpriseCount, meck:num_calls(enterprise_channel_message_repo, project_tx, 9)
                ),
                ?assertEqual(
                    EnterpriseCount,
                    meck:num_calls(enterprise_message_origin_repo, project_channel_tx, 6)
                )
            end
        )
    after
        case Prev of
            {ok, Previous} -> application:set_env(imboy, journal_lease_tenant, Previous);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

publish_replay_keeps_sequence_and_unread_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun publish_replay_keeps_sequence_and_unread/0)
    end}.

publish_replay_keeps_sequence_and_unread() ->
    At = <<"2026-12-12T00:00:00Z">>,
    Event = #{
        <<"kind">> => <<"publish">>,
        <<"content">> => <<"text">>,
        <<"msg_type">> => <<"text">>,
        <<"message_payload">> => #{},
        <<"author_name">> => <<>>,
        <<"author_avatar">> => <<>>
    },
    Digest = crypto:hash(
        sha256, term_to_binary({10, 20, 30, At, Event}, [deterministic, {minor_version, 2}])
    ),
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {query, 3, fun(tx, _, [20]) ->
                    {ok, [#{<<"journal_publish_sha256">> => Digest}]}
                end},
                {abort, 1, fun(Reason) -> throw(Reason) end},
                {execute, 3, fun(_, _, _) -> error(unexpected_unread_update) end},
                {execute_count, 3, fun(_, _, _) -> error(unexpected_publish_write) end}
            ]}
        ],
        fun() ->
            already_projected = channel_message_repo:project_feed_tx(tx, 10, 20, 30, At, Event),
            ?assertThrow(
                {rollback, channel_publish_projection_conflict},
                channel_message_repo:project_feed_tx(tx, 10, 20, 30, At, Event#{
                    <<"content">> := <<"different">>
                })
            ),
            ?assertEqual(2, meck:num_calls(elib_pg, query, 3)),
            ?assertEqual(0, meck:num_calls(elib_pg, execute, 3)),
            ?assertEqual(0, meck:num_calls(elib_pg, execute_count, 3))
        end
    ).
