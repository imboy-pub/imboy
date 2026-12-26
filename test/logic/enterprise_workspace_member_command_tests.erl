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

sealed_authority_cannot_start_coordinated_departure_test() ->
    ok = meck:new(elib_pg, [passthrough, no_link]),
    try
        ok = meck:new(enterprise_receipt_snapshot_repo, [passthrough, no_link]),
        try
            ok = meck:expect(enterprise_receipt_snapshot_repo, state, fun(no_connection) ->
                {ok, #{epoch => 1, sealed_digest => <<0:256>>}}
            end),
            ok = meck:expect(elib_pg, with_tx, fun(Write) ->
                try
                    Write(no_connection)
                catch
                    throw:{rollback, Reason} -> {rollback, Reason}
                end
            end),
            Body = #{<<"action">> => <<"remove">>, <<"external_user_id">> => <<"fixture">>},
            ?assertEqual(
                {rollback, {internal_error_code, <<"security_gate_closed">>}},
                enterprise_workspace_member_command:write(
                    #{}, governance, <<"key">>, <<"digest">>, 1, Body
                )
            )
        after
            meck:unload(enterprise_receipt_snapshot_repo)
        end
    after
        meck:unload(elib_pg)
    end.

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
