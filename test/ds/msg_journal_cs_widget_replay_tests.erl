-module(msg_journal_cs_widget_replay_tests).
-include_lib("eunit/include/eunit.hrl").

explicit_wal_cursor_and_no_canonical_fallback_test() ->
    Params = #{session_id => 66, installation_id => 77, secret => <<"fixture">>},
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_cs_widget_send, [{route, 1, fun(66) -> wal end}]},
                {msg_journal_cs_widget_replay, [
                    {page, 5, fun(
                        0,
                        77,
                        66,
                        <<"fixture">>,
                        #{after_seq := 0, limit := 64, through_seq := latest}
                    ) ->
                        {ok, #{messages => [], next_after_seq => 0}}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual({error, {invalid_param, after_seq}}, history(Params)),
                ?assertEqual(
                    {error, {invalid_param, after_seq}},
                    history(Params#{after_id => 88, after_seq => 0})
                ),
                ?assertEqual(
                    {ok, #{messages => [], next_after_seq => 0}}, history(Params#{after_seq => 0})
                ),
                ?assertEqual(1, meck:num_calls(msg_journal_cs_widget_replay, page, 5))
            end
        )
    end).

authorized_request_binds_owned_tenant_and_session_test() ->
    Proof = #{
        tenant => <<"tenant">>, installation_id => 77, session_id => 66, token_sha256 => <<0:256>>
    },
    Scope = <<"cs-conversation:11:22:33">>,
    Fence = [{Scope, 1, <<"fixture-fence">>}],
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_cs_widget_authority, [
                    {owned_context, 4, fun(read, 77, 66, <<"fixture">>) ->
                        {ok, #{scope => {11, 22, 33}, proof => Proof, expected_revisions => Fence}}
                    end}
                ]},
                {imboy_policy, [
                    {cached_effective_features, 0, fun() ->
                        {ok, #{enterprise_business => true, customer_service => true}}
                    end}
                ]},
                {msg_journal_projector, [{timeout_ms, 0, fun() -> 800 end}]},
                {imboy_journal, [
                    {fenced_event_partition, 2, fun(<<"tenant">>, S) when S =:= Scope ->
                        <<"partition">>
                    end},
                    {cs_widget_replay, 3, fun(
                        #{
                            scope := S,
                            session_id := 66,
                            expected_revisions := F,
                            after_seq := 2,
                            through_seq := 2,
                            limit := 8
                        },
                        P,
                        800
                    ) when
                        S =:= Scope, F =:= Fence, P =:= Proof
                    ->
                        {ok,
                            {ok, #{
                                head => 3,
                                through_seq => 2,
                                next_after => 2,
                                has_more => false,
                                events => []
                            }},
                            leader}
                    end}
                ]}
            ],
            fun() ->
                Cursor = #{after_seq => 2, through_seq => 2, limit => 8},
                ?assertEqual(
                    {error, visit_token_invalid},
                    msg_journal_cs_widget_replay:page(12, 77, 66, <<"fixture">>, Cursor)
                ),
                ?assertEqual(
                    {ok, #{
                        messages => [],
                        head => 3,
                        through_seq => 2,
                        next_after_seq => 2,
                        has_more => false
                    }},
                    msg_journal_cs_widget_replay:page(0, 77, 66, <<"fixture">>, Cursor)
                ),
                ?assertEqual(1, meck:num_calls(imboy_journal, cs_widget_replay, 3))
            end
        )
    end).

history(Params) -> customer_service_facade:widget_history_after(0, Params).

mode_discovery_requires_authorized_current_scope_test() ->
    Params = #{
        session_id => 66,
        installation_id => 77,
        secret => <<"fixture">>,
        history_mode => <<"discover">>,
        at => 100
    },
    Digest = binary:encode_hex(crypto:hash(sha256, <<"fixture">>)),
    Token = #{organization_id => 11, contact_id => 33, expires_at => 101},
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_cs_widget_send, [{route, 1, fun(66) -> wal end}]},
                {msg_journal_cs_widget_replay, [
                    {page, 5, fun(
                        0,
                        77,
                        66,
                        Secret,
                        #{after_seq := 0, through_seq := 0, limit := 1}
                    ) ->
                        case Secret of
                            <<"fixture">> -> {ok, #{messages => []}};
                            _ -> {error, visit_token_invalid}
                        end
                    end}
                ]},
                {cs_widget_env, [
                    {merge_visitor, 2, fun(11, Data) ->
                        {ok, Data#{default_workspace => fun(11) -> {ok, 22} end}}
                    end}
                ]},
                {cs_pg_store, [
                    {fetch_widget_bootstrap_token_by_digest_global, 2, fun(77, Key) ->
                        case Key =:= Digest of
                            true -> {ok, Token};
                            false -> {error, not_found}
                        end
                    end},
                    {fetch_widget_bootstrap_token_by_digest, 3, fun(11, 77, Key) when
                        Key =:= Digest
                    ->
                        {ok, Token}
                    end},
                    {fetch_widget_installation, 2, fun(11, 77) -> {ok, #{status => active}} end},
                    {fetch_session, 3, fun(11, 22, 66) ->
                        {ok, #{id => 66, contact_id => get(session_contact)}}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual({error, visit_token_invalid}, history(Params#{secret := <<"other">>})),
                ?assertEqual(
                    {ok, #{history_mode => <<"wal">>, cursor => <<"after_seq">>}}, history(Params)
                ),
                ?assertEqual(
                    {error, {invalid_param, history_mode}}, history(Params#{after_seq => 0})
                ),
                ?assertEqual(
                    0, meck:num_calls(cs_pg_store, fetch_widget_bootstrap_token_by_digest_global, 2)
                ),
                meck:expect(msg_journal_cs_widget_send, route, fun(66) -> unavailable end),
                ?assertEqual({error, cs_journal_unavailable}, history(Params)),
                ?assertEqual(
                    0, meck:num_calls(cs_pg_store, fetch_widget_bootstrap_token_by_digest_global, 2)
                ),
                meck:expect(msg_journal_cs_widget_send, route, fun(66) -> pg end),
                ?assertEqual({error, visit_token_invalid}, history(Params#{secret := <<"other">>})),
                ?assertEqual({error, token_expired}, history(Params#{at := 101})),
                put(session_contact, 34),
                ?assertEqual({error, {not_session_contact, 33, 34}}, history(Params)),
                put(session_contact, 33),
                ?assertEqual(
                    {ok, #{history_mode => <<"canonical">>, cursor => <<"after_id">>}},
                    history(Params)
                ),
                ?assertEqual(
                    2, meck:num_calls(cs_pg_store, fetch_widget_bootstrap_token_by_digest, 3)
                ),
                ?assertEqual(2, meck:num_calls(cs_pg_store, fetch_session, 3))
            end
        )
    end).

authorized_reclaimed_floor_uses_exact_decimal_cursor_test() ->
    Req = #{},
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_response, [
                    {error_with_status, 5, fun(
                        #{},
                        409,
                        <<"cs_history_recovery_required">>,
                        #{reclaimed_through_seq := <<"9007199254740993">>} = Details,
                        409
                    ) when
                        map_size(Details) =:= 1
                    ->
                        exact_gap
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    exact_gap, cs_http:reply_error(Req, {sequence_reclaimed, 9007199254740993})
                )
            end
        )
    end).
