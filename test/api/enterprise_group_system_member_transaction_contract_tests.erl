-module(enterprise_group_system_member_transaction_contract_tests).
-include_lib("eunit/include/eunit.hrl").

%% Actual HTTP and reserve functions; the transaction seam returns the
%% same concrete rollback shapes as elib_pg:connection_result/2.
reserve_business_rollback_preserves_code_test() ->
    check_reserve({ok, 9}, {rollback, {business_error, <<"invalid_request">>}},
        <<"invalid_request">>, 2).
reserve_plain_rollback_preserves_reason_test() ->
    check_reserve({ok, 9}, {rollback, {identity_not_mapped, <<"external">>}},
        <<"identity_not_mapped">>, 2).
reserve_error_preserves_existing_mapping_test() ->
    check_reserve({ok, 9}, {error, digest_conflict}, <<"idempotency_conflict">>, 2).
malformed_boundary_result_remains_fail_closed_test() ->
    check_reserve(malformed, {error, unexpected_reserve}, <<"security_gate_closed">>, 1).
boundary_business_denial_unchanged_test() ->
    check_reserve({error, {<<"resource_not_found">>, group_not_found}}, {error, unexpected_reserve},
        <<"resource_not_found">>, 1).

check_reserve(Boundary, ReserveResult, ExpectedCode, TxCount) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(F) ->
                        case erlang:fun_info(F, module) of
                            {module, enterprise_group_system_member_http} ->
                                %% Concrete transaction catcher turns a body
                                %% exception into db_exception, not success.
                                try F(tx) catch Class:Reason -> {error, {db_exception, Class, Reason}} end;
                            {module, enterprise_group_system_mutation_reserve} ->
                                ReserveResult
                        end
                    end},
                    {query, 3, fun(tx, Sql, [101]) ->
                        ?assertNotEqual(nomatch, binary:match(Sql, <<"cutover_epoch">>)),
                        {ok, [#{<<"cutover_epoch">> => 3}]}
                    end}
                ]},
                {enterprise_group_logic, [
                    {boundary_workspace_tx, 3, fun(tx, #{organization_id := 1}, 101) -> Boundary end}
                ]},
                {cowboy_req, [
                    {header, 2, fun
                        (<<"x-imboy-organization">>, req0) -> <<"org">>;
                        (<<"x-imboy-timestamp">>, req0) -> <<"1000">>
                    end}
                ]},
                {enterprise_internal_request, [
                    {params, 1, fun(req0) -> #{<<"external_user_ids">> => [<<"user">>]} end}
                ]},
                {enterprise_internal_error, [
                    {reply, 2, fun(req0, Code) -> {rejected, Code} end}
                ]}
            ],
            fun() ->
                Legacy = fun() -> error(unexpected_legacy_mutation) end,
                ?assertEqual(
                    {rejected, ExpectedCode},
                    enterprise_group_system_member_http:dispatch(
                        req0, #{organization_id => 1}, 101, add, <<"idempotency">>,
                        <<"digest">>, Legacy)
                ),
                ?assertEqual(TxCount, meck:num_calls(elib_pg, with_tx, 1)),
                ?assertEqual(0, meck:num_calls(elib_pg, execute, 3)),
                case Boundary of {ok, _} -> ?assertEqual(1, meck:num_calls(elib_pg, query, 3));
                    _ -> ?assertEqual(0, meck:num_calls(elib_pg, query, 3)) end
            end
        )
    end).

%% Recovery caller must retain transaction rollback rather than fabricate a
%% successful response or lose the specific business rejection.
finalize_propagates_decide_rollback_test() ->
    pure_mock_fixture:run(fun() ->
        R = {rollback, {business_error, <<"invalid_request">>}},
        pure_mock_fixture:with_mocks([
            {enterprise_group_system_mutation_decide, [
                {advance, 2, fun(<<"operation">>, 10) -> R end}
            ]}
        ], fun() ->
            ?assertEqual(R, enterprise_group_system_mutation_finalize:advance(<<"operation">>, 10))
        end)
    end).

projector_abort_preserves_real_rollback_exception_test() ->
    ?assertThrow({rollback, invalid_system_member_control},
        enterprise_group_system_mutation_projector:project(tx, <<"partition">>, 1, #{})).
