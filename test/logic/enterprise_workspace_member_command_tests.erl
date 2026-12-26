-module(enterprise_workspace_member_command_tests).

-include_lib("eunit/include/eunit.hrl").

governance_actions_test() ->
    lists:foreach(
        fun(Action) ->
            ?assertEqual(
                {ok, #{action => Action, external_user_id => <<"staff-42">>}},
                enterprise_workspace_member_command:parse(#{
                    <<"action">> => atom_to_binary(Action),
                    <<"external_user_id">> => <<"staff-42">>
                })
            )
        end,
        [admit, suspend, remove, restore]
    ).

rejects_user_supplied_identity_scope_and_invalid_values_test() ->
    Valid = #{<<"action">> => <<"restore">>, <<"external_user_id">> => <<"staff-42">>},
    Invalid = [
        Valid#{<<"user_id">> => 12},
        Valid#{<<"organization_id">> => 13},
        Valid#{<<"role">> => <<"owner">>},
        Valid#{<<"restore_removed">> => true},
        Valid#{<<"action">> => <<"unknown">>},
        Valid#{<<"external_user_id">> => <<>>},
        Valid#{<<"external_user_id">> => <<"staff", 0, "42">>},
        Valid#{<<"external_user_id">> => binary:copy(<<"a">>, 257)},
        Valid#{<<"external_user_id">> => <<255>>}
    ],
    lists:foreach(
        fun(Request) ->
            ?assertEqual(
                {error, invalid_request}, enterprise_workspace_member_command:parse(Request)
            )
        end,
        Invalid
    ).

accepts_directory_identity_byte_limit_test() ->
    ExternalId = binary:copy(<<"é"/utf8>>, 128),
    ?assertEqual(
        {ok, #{action => restore, external_user_id => ExternalId}},
        enterprise_workspace_member_command:parse(#{
            <<"action">> => <<"restore">>, <<"external_user_id">> => ExternalId
        })
    ).

rejects_other_authentication_domains_before_database_access_test() ->
    Contexts = [
        #{
            authentication => hmac,
            source_kind => application,
            source_id => 12,
            organization_id => 4
        },
        #{
            authentication => jwt,
            source_kind => integration_system,
            source_id => 12,
            organization_id => 4
        }
    ],
    lists:foreach(
        fun(Ctx) ->
            ?assertEqual(
                {error, forbidden},
                enterprise_workspace_member_command:lock_active_target_tx(
                    no_connection, Ctx, 3, <<"staff-42">>
                )
            )
        end,
        Contexts
    ).

public_response_preserves_action_and_shared_departure_status_test() ->
    lists:foreach(
        fun({Action, Status}) ->
            ?assertEqual(
                #{
                    <<"workspace_id">> => 9007199254740993,
                    <<"external_user_id">> => <<"staff-42">>,
                    <<"action">> => atom_to_binary(Action),
                    <<"status">> => Status
                },
                enterprise_workspace_member_command:response(
                    9007199254740993, #{action => Action, external_user_id => <<"staff-42">>}
                )
            )
        end,
        [
            {admit, <<"active">>},
            {restore, <<"active">>},
            {suspend, <<"removed">>},
            {remove, <<"removed">>}
        ]
    ).

departure_does_not_call_journal_after_authorization_denial_test() ->
    ok = meck:new(elib_pg, [passthrough, no_link]),
    try
        ok = meck:expect(elib_pg, with_tx, fun(Check) -> Check(no_connection) end),
        App = #{
            authentication => hmac,
            source_kind => application,
            source_id => 12,
            organization_id => 4
        },
        Command = #{action => remove, external_user_id => <<"staff-42">>},
        ?assertEqual(
            {error, forbidden},
            enterprise_workspace_member_command:depart(App, 3, <<"key">>, Command)
        )
    after
        meck:unload(elib_pg)
    end.

sealed_authority_claims_ra_receipt_in_final_departure_transaction_test() ->
    with_sealed_departure_mocks(
        #{begin_result => {ok, inserted}},
        fun() ->
            Body = #{<<"action">> => <<"remove">>, <<"external_user_id">> => <<"staff-42">>},
            ?assertEqual(
                {ok, #{
                    <<"workspace_id">> => 27,
                    <<"external_user_id">> => <<"staff-42">>,
                    <<"action">> => <<"remove">>,
                    <<"status">> => <<"removed">>
                }},
                enterprise_workspace_member_command:write(
                    ctx(), governance, <<"key">>, <<"digest">>, 27, Body
                )
            ),
            Events = events(),
            FinalConn = get(final_conn),
            ?assertEqual([FinalConn], [Conn || {begin_tx, Conn} <- Events]),
            ?assertEqual([FinalConn], [Conn || {complete_tx, Conn} <- Events]),
            ?assertEqual(1, count_events(authorize, Events)),
            ?assertEqual(1, count_events(before_write, Events)),
            ?assertEqual(1, count_events(member_removed, Events))
        end
    ).

sealed_authority_claim_failure_rolls_back_without_mutation_test() ->
    with_sealed_departure_mocks(
        #{begin_result => {error, security_gate_closed}},
        fun() ->
            Body = #{<<"action">> => <<"suspend">>, <<"external_user_id">> => <<"staff-42">>},
            ?assertEqual(
                {rollback, {internal_error_code, <<"security_gate_closed">>}},
                enterprise_workspace_member_command:write(
                    ctx(), governance, <<"key">>, <<"digest">>, 27, Body
                )
            ),
            Events = events(),
            FinalConn = get(final_conn),
            ?assertEqual([FinalConn], [Conn || {begin_tx, Conn} <- Events]),
            ?assertEqual(0, count_events(complete_tx, Events)),
            ?assertEqual(0, count_events(member_removed, Events))
        end
    ).

sealed_authority_replays_existing_receipt_without_departure_test() ->
    with_sealed_departure_mocks(
        #{
            find =>
                {ok, #{
                    <<"request_digest">> => <<"digest">>,
                    <<"response_code">> => 200,
                    <<"response_body">> => <<"{\"replayed\":true}">>,
                    <<"expired">> => false
                }},
            begin_result =>
                {ok, replay, #{response_code => 200, response_body => <<"{\"replayed\":true}">>}}
        },
        fun() ->
            Body = #{<<"action">> => <<"remove">>, <<"external_user_id">> => <<"staff-42">>},
            ?assertEqual(
                {ok, 200, <<"{\"replayed\":true}">>, [
                    {<<"idempotent-replayed">>, <<"true">>}
                ]},
                enterprise_workspace_member_command:write(
                    ctx(), governance, <<"key">>, <<"digest">>, 27, Body
                )
            ),
            Events = events(),
            ?assertEqual(0, count_events(authorize, Events)),
            ?assertEqual(0, count_events(before_write, Events)),
            ?assertEqual(0, count_events(member_removed, Events)),
            ?assertEqual(1, count_events(begin_tx, Events)),
            ?assertEqual(0, count_events(complete_tx, Events))
        end
    ).

sealed_authority_digest_conflict_fails_closed_without_departure_test() ->
    with_sealed_departure_mocks(
        #{
            find =>
                {ok, #{
                    <<"request_digest">> => <<"other-digest">>,
                    <<"response_code">> => 200,
                    <<"response_body">> => <<"{\"replayed\":true}">>,
                    <<"expired">> => false
                }}
        },
        fun() ->
            Body = #{<<"action">> => <<"remove">>, <<"external_user_id">> => <<"staff-42">>},
            ?assertEqual(
                {rollback, {internal_error_code, <<"idempotency_conflict">>}},
                enterprise_workspace_member_command:write(
                    ctx(), governance, <<"key">>, <<"digest">>, 27, Body
                )
            ),
            Events = events(),
            ?assertEqual(0, count_events(begin_tx, Events)),
            ?assertEqual(0, count_events(member_removed, Events))
        end
    ).

sealed_authority_replay_revalidation_fails_closed_test() ->
    with_sealed_departure_mocks(
        #{
            find =>
                {ok, #{
                    <<"request_digest">> => <<"digest">>,
                    <<"response_code">> => 200,
                    <<"response_body">> => <<"{\"replayed\":true}">>,
                    <<"expired">> => false
                }},
            begin_result => {error, security_gate_closed}
        },
        fun() ->
            Body = #{<<"action">> => <<"remove">>, <<"external_user_id">> => <<"staff-42">>},
            ?assertEqual(
                {rollback, {internal_error_code, <<"security_gate_closed">>}},
                enterprise_workspace_member_command:write(
                    ctx(), governance, <<"key">>, <<"digest">>, 27, Body
                )
            ),
            Events = events(),
            ?assertEqual(1, count_events(begin_tx, Events)),
            ?assertEqual(0, count_events(member_removed, Events))
        end
    ).

sealed_authority_pending_same_digest_returns_idempotency_conflict_test() ->
    with_sealed_departure_mocks(
        #{
            find =>
                {ok, #{
                    <<"request_digest">> => <<"digest">>,
                    <<"expired">> => false
                }}
        },
        fun() ->
            Body = #{<<"action">> => <<"remove">>, <<"external_user_id">> => <<"staff-42">>},
            ?assertEqual(
                {rollback, {internal_error_code, <<"idempotency_conflict">>}},
                enterprise_workspace_member_command:write(
                    ctx(), governance, <<"key">>, <<"digest">>, 27, Body
                )
            ),
            Events = events(),
            ?assertEqual(0, count_events(member_removed, Events)),
            ?assertEqual(0, count_events(complete_tx, Events))
        end
    ).

sealed_authority_unexpected_begin_decision_fails_closed_test() ->
    with_sealed_departure_mocks(
        #{
            find =>
                {ok, #{
                    <<"request_digest">> => <<"digest">>,
                    <<"response_code">> => 200,
                    <<"response_body">> => <<"{\"replayed\":true}">>,
                    <<"expired">> => false
                }},
            begin_result => {ok, inserted}
        },
        fun() ->
            Body = #{<<"action">> => <<"remove">>, <<"external_user_id">> => <<"staff-42">>},
            ?assertEqual(
                {rollback, {internal_error_code, <<"idempotency_conflict">>}},
                enterprise_workspace_member_command:write(
                    ctx(), governance, <<"key">>, <<"digest">>, 27, Body
                )
            ),
            ?assertEqual(0, count_events(member_removed, events()))
        end
    ).

with_sealed_departure_mocks(Config, Test) ->
    Modules = [
        elib_pg,
        enterprise_receipt_snapshot_repo,
        enterprise_internal_idempotency,
        enterprise_internal_idempotency_repo,
        enterprise_internal_access_repo,
        workspace_repo,
        enterprise_external_identity_repo,
        organization_member_repo,
        workspace_journal_departure_logic,
        workspace_ds,
        enterprise_audit_event_repo
    ],
    ok = meck:new(Modules, [passthrough, no_link]),
    try
        put(events, []),
        put(tx_counter, 0),
        erase(final_conn),
        Record = fun(Event) -> put(events, [Event | get(events)]) end,
        ok = meck:expect(elib_pg, with_tx, fun(Write) ->
            N = get(tx_counter) + 1,
            put(tx_counter, N),
            Conn = {tx, N},
            try
                Write(Conn)
            catch
                throw:{rollback, Reason} -> {rollback, Reason};
                throw:{abort_tx, Reason} -> {error, Reason}
            end
        end),
        ok = meck:expect(enterprise_receipt_snapshot_repo, state, fun(_Conn) ->
            {ok, #{epoch => 1, total => 1, sealed_digest => <<0:256>>}}
        end),
        ok = meck:expect(enterprise_internal_idempotency, serialize_tx, fun(_, _, _) -> ok end),
        ok = meck:expect(enterprise_internal_idempotency, begin_tx, fun(Conn, _, _, _, _) ->
            Record({begin_tx, Conn}),
            maps:get(begin_result, Config, {ok, inserted})
        end),
        ok = meck:expect(
            enterprise_internal_idempotency,
            complete_tx,
            fun(Conn, _, _, _, _, _, _) ->
                Record({complete_tx, Conn}),
                ok
            end
        ),
        ok = meck:expect(enterprise_internal_idempotency_repo, find_tx, fun(_, _, _, _, _) ->
            maps:get(find, Config, {error, not_found})
        end),
        ok = meck:expect(enterprise_internal_access_repo, organization_tx, fun(_, _) -> ok end),
        ok = meck:expect(workspace_repo, internal_lock_tx, fun(_, _, _) ->
            {ok, #{<<"status">> => <<"active">>, <<"owner_id">> => 999}}
        end),
        ok = meck:expect(
            enterprise_external_identity_repo,
            active_human_snapshot_tx,
            fun(_, _, _, _, _) -> {ok, 42} end
        ),
        ok = meck:expect(organization_member_repo, find_active_for_share_tx, fun(_, _, _, _) ->
            {ok, #{}}
        end),
        ok = meck:expect(workspace_ds, member_removed, fun(_) ->
            Record(member_removed),
            ok
        end),
        ok = meck:expect(enterprise_audit_event_repo, append_tx, fun(_, _, _) -> {ok, 1} end),
        ok = meck:expect(workspace_journal_departure_logic, remove_member, fun(_, _, Opts) ->
            elib_pg:with_tx(fun(Conn) ->
                put(final_conn, Conn),
                ok = departure_hook_ok(Record(authorize), (maps:get(authorize, Opts))(Conn)),
                ok = departure_hook_ok(
                    Record(before_write), (maps:get(before_write, Opts))(Conn)
                ),
                Result = #{
                    workspace_id => 27,
                    user_id => 42,
                    status => <<"removed">>,
                    affected_groups => [],
                    affected_channels => []
                },
                ok = departure_hook_ok(
                    Record(on_committed), (maps:get(on_committed, Opts))(Conn, Result)
                ),
                Result
            end)
        end),
        Test()
    after
        erase(events),
        erase(tx_counter),
        erase(final_conn),
        meck:unload(Modules)
    end.

departure_hook_ok(_, ok) -> ok;
departure_hook_ok(_, {error, Reason}) -> throw({abort_tx, Reason}).

ctx() ->
    #{
        organization_id => 4,
        source_kind => integration_system,
        source_id => 12,
        authentication => hmac,
        correlation_id => <<"corr">>
    }.

events() ->
    lists:reverse(get(events)).

count_events(Tag, Events) ->
    length([Event || Event <- Events, event_tag(Event) =:= Tag]).

event_tag(Event) when is_tuple(Event) -> element(1, Event);
event_tag(Event) -> Event.

departure_audit_failure_preserves_denial_reason_test() ->
    ok = meck:new(elib_pg, [passthrough, no_link]),
    ok = meck:new(workspace_journal_departure_logic, [passthrough, no_link]),
    ok = meck:new(enterprise_audit_event_repo, [passthrough, no_link]),
    try
        Calls = counters:new(1, []),
        ok = meck:expect(elib_pg, with_tx, fun(Write) ->
            case counters:get(Calls, 1) of
                0 ->
                    counters:add(Calls, 1, 1),
                    {ok, 42};
                _ ->
                    Write(no_connection)
            end
        end),
        ok = meck:expect(workspace_journal_departure_logic, remove_member, fun(_, _, _) ->
            {error, {workspace_departure_authorization_denied, workspace_archived}}
        end),
        ok = meck:expect(enterprise_audit_event_repo, append_tx, fun(_, _, _) ->
            {error, pg_down}
        end),
        Ctx = #{organization_id => 4, source_id => 12},
        Cmd = #{action => remove, external_user_id => <<"staff-42">>},
        ?assertEqual(
            {error, workspace_archived},
            enterprise_workspace_member_command:depart(Ctx, 3, <<"key">>, Cmd)
        )
    after
        meck:unload(enterprise_audit_event_repo),
        meck:unload(workspace_journal_departure_logic),
        meck:unload(elib_pg)
    end.
