-module(enterprise_directory_member_logic_tests).
-include_lib("eunit/include/eunit.hrl").

transition_provenance_test() ->
    R = row(),
    ?assertEqual(ok, transition(R, <<"suspended">>, 42)),
    ?assertEqual({error, version_conflict}, transition(R, <<"suspended">>, 41)),
    Paused = R#{<<"member_status">> => <<"suspended">>},
    ?assertEqual({error, resource_conflict}, transition(Paused, <<"active">>, 42)),
    Owned = Paused#{<<"suspension_member_version">> => 42},
    ?assertEqual(ok, transition(Owned, <<"active">>, 42)),
    ?assertEqual(
        {error, resource_conflict},
        transition(
            Owned#{<<"member_version">> => 43}, <<"active">>, 43
        )
    ),
    ?assertEqual(
        {error, resource_conflict},
        transition(
            Owned#{<<"member_status">> => <<"removed">>}, <<"active">>, 42
        )
    ).

protected_members_test() ->
    [
        begin
            ?assertEqual(
                {error, resource_conflict}, transition((row())#{K => V}, <<"suspended">>, 42)
            )
        end
     || {K, V} <- [
            {<<"role">>, <<"owner">>},
            {<<"role">>, <<"admin">>},
            {<<"managed">>, false},
            {<<"valid_user">>, false},
            {<<"binding_retired">>, true},
            {<<"projected_user_id">>, 2},
            {<<"membership_status">>, <<"removed">>},
            {<<"source_status">>, <<"removed">>}
        ]
    ].

validation_test() ->
    Q = #{<<"external_organization_id">> => <<"oa">>, <<"external_user_id">> => <<"employee">>},
    B = Q#{<<"status">> => <<"suspended">>, <<"expected_member_version">> => 42},
    ?assertEqual(ok, enterprise_directory_member_logic:validate(read, Q)),
    ?assertEqual(ok, enterprise_directory_member_logic:validate(write, B)),
    [
        ?assertEqual(
            {error, invalid_request}, enterprise_directory_member_logic:validate(write, Bad)
        )
     || Bad <- [
            B#{<<"user_id">> => 1},
            B#{<<"role">> => <<"admin">>},
            B#{<<"status">> => <<"removed">>},
            B#{<<"expected_member_version">> => 0},
            B#{<<"expected_member_version">> => <<"42">>},
            maps:remove(<<"external_user_id">>, B)
        ]
    ].

idempotency_preflight_precedes_any_journal_hold_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun idempotency_preflight_precedes_any_journal_hold/0)
    end}.

idempotency_preflight_precedes_any_journal_hold() ->
    Body = #{
        <<"external_organization_id">> => <<"oa">>,
        <<"external_user_id">> => <<"employee">>,
        <<"status">> => <<"suspended">>,
        <<"expected_member_version">> => 42
    },
    Ctx = #{source_kind => integration_system, source_id => 23},
    Bytes = <<"{\"member_status\":\"suspended\"}">>,
    Mocks = [
        {elib_pg, [
            {with_tx, 1, fun(F) -> F(conn) end},
            {query, 3, fun(conn, Sql, []) ->
                self() ! Sql,
                {ok, []}
            end}
        ]},
        {enterprise_directory_source_repo, [
            {lock_source_tx, 2, fun(conn, _) -> {ok, #{}} end},
            {organization_tx, 3, fun(conn, _, <<"oa">>) -> {ok, #{}} end},
            {membership_tx, 4, fun(conn, _, 71, <<"employee">>) -> {ok, #{}} end}
        ]},
        {enterprise_directory_source_read_repo, [
            {organization_tx, 3, fun(conn, _, <<"oa">>) -> {ok, #{<<"organization_id">> => 71}} end}
        ]},
        {enterprise_source_person_repo, [
            {find_tx, 3, fun(conn, _, <<"employee">>) -> {ok, #{<<"user_id">> => 1}} end}
        ]},
        {organization_member_repo, [{find_for_update_tx, 4, fun(conn, 71, 1, _) -> {ok, #{}} end}]},
        {enterprise_directory_member_repo, [
            {target_tx, 4, fun(conn, _, 71, <<"employee">>) -> {ok, row()} end}
        ]},
        {enterprise_internal_idempotency, [
            {serialize_tx, 3, fun(conn, _, _) -> ok end},
            {begin_tx, 5, fun(conn, _, <<"directory_member_status">>, Key, _) ->
                case Key of
                    <<"existing">> -> {ok, replay, #{response_code => 200, response_body => Bytes}};
                    <<"new">> -> {ok, inserted}
                end
            end},
            {replay_header, 0, fun() -> {<<"idempotent-replayed">>, <<"true">>} end}
        ]},
        {workspace_journal_lifecycle, [
            {change_organization_member, 5, fun(
                71, 1, {_, <<"new">>, <<"digest">>}, {source_first, Validate}, _
            ) ->
                ok = Validate(conn),
                self() ! pending_hold,
                {error, workspace_journal_lifecycle_pending}
            end}
        ]}
    ],
    pure_mock_fixture:with_mocks(Mocks, fun() ->
        ?assertMatch(
            {ok, 200, Bytes, [_]},
            enterprise_directory_member_logic:write(
                Ctx, update, <<"existing">>, <<"digest">>, 0, Body
            )
        ),
        ?assertEqual(0, meck:num_calls(workspace_journal_lifecycle, change_organization_member, 5)),
        ?assertEqual(
            {rollback, {internal_error_code, <<"security_gate_closed">>}},
            enterprise_directory_member_logic:write(Ctx, update, <<"new">>, <<"digest">>, 0, Body)
        ),
        ?assertEqual(1, meck:num_calls(workspace_journal_lifecycle, change_organization_member, 5)),
        lists:foreach(
            fun(Expected) ->
                ?assertEqual(
                    Expected,
                    receive
                        Message -> Message
                    after 100 -> missing
                    end
                )
            end,
            [
                <<"SAVEPOINT directory_member_preflight">>,
                <<"ROLLBACK TO SAVEPOINT directory_member_preflight">>,
                <<"RELEASE SAVEPOINT directory_member_preflight">>,
                <<"SAVEPOINT directory_member_preflight">>,
                <<"ROLLBACK TO SAVEPOINT directory_member_preflight">>,
                <<"RELEASE SAVEPOINT directory_member_preflight">>,
                pending_hold
            ]
        )
    end).

transition(R, S, V) -> enterprise_directory_member_logic:transition(R, S, V).
row() ->
    #{
        <<"managed">> => true,
        <<"membership_status">> => <<"active">>,
        <<"source_status">> => <<"active">>,
        <<"binding_retired">> => false,
        <<"valid_user">> => true,
        <<"role">> => <<"member">>,
        <<"user_id">> => 1,
        <<"projected_user_id">> => 1,
        <<"member_status">> => <<"active">>,
        <<"member_version">> => 42,
        <<"suspension_member_version">> => null
    }.
