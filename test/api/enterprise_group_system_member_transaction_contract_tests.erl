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

missing_or_malformed_timestamp_denied_before_reserve_test() ->
    lists:foreach(fun(Timestamp) ->
        check_reserve({ok, 9}, {error, unexpected_reserve}, <<"security_gate_closed">>, 1, Timestamp)
    end, [undefined, <<"not-a-timestamp">>, <<"01000">>]).

check_reserve(Boundary, ReserveResult, ExpectedCode, TxCount) ->
    check_reserve(Boundary, ReserveResult, ExpectedCode, TxCount, <<"1000">>).

check_reserve(Boundary, ReserveResult, ExpectedCode, TxCount, Timestamp) ->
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
                        (<<"x-imboy-timestamp">>, req0) -> Timestamp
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


recipient_connection_dispatch_preserves_exact_query_path_test() ->
    pure_mock_fixture:run(fun() ->
        Caller = self(),
        pure_mock_fixture:with_mocks([
            {elib_pg, [
                {query, 2, fun(Sql, [10, 20]) ->
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"c2c_attachment_ref">>)),
                    {ok, [#{<<"allowed">> => false}]}
                end},
                {query, 3, fun(Conn, Sql, [10, 20]) ->
                    ?assertEqual(Caller, Conn),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"c2c_attachment_ref">>)),
                    {ok, [#{<<"allowed">> => true}]}
                end}
            ]}
        ], fun() ->
            ?assertEqual(false, c2c_attachment_ref_repo:recipient_allowed(10, 20, undefined)),
            ?assertEqual(true, c2c_attachment_ref_repo:recipient_allowed(10, 20, Caller)),
            ?assertEqual(1, meck:num_calls(elib_pg, query, 2)),
            ?assertEqual(1, meck:num_calls(elib_pg, query, 3))
        end)
    end).

owned_member_intent_rejects_non_array_persisted_fields_test() ->
    Row = intent_row(),
    {ok, Intent} = enterprise_group_system_mutation_reserve:intent(Row),
    ?assertEqual([29], maps:get(targets, Intent)),
    ?assertEqual(#{29 => absent}, maps:get(expected, Intent)),
    ?assertEqual([{<<"key">>, 1, <<1>>}], maps:get(revisions, Intent)),
    lists:foreach(fun({Field, Bytes}) ->
        ?assertEqual({error, invalid_system_member_intent},
            enterprise_group_system_mutation_reserve:intent(Row#{Field => Bytes}))
    end, [
        {<<"target_expectation">>, <<"{}">>},
        {<<"entitlement_revisions">>, <<"null">>},
        {<<"normalized_input">>, jsone:encode(#{<<"max_active">> => 50,
            <<"deadline_ms">> => 1000, <<"targets">> => #{}})}
    ]).

intent_row() ->
    #{<<"state">> => <<"held">>, <<"operation_id">> => <<0:128>>, <<"organization_id">> => 1,
      <<"source_id">> => 2, <<"group_id">> => 3, <<"cutover_epoch">> => 1,
      <<"request_digest">> => <<1:256>>, <<"parent_revision">> => 1, <<"parent_token">> => <<"token">>,
      <<"mutation_kind">> => <<"add">>, <<"credential_id">> => 4, <<"credential_revision">> => 1,
      <<"binding_revision_key">> => <<"binding">>, <<"workspace_id">> => 5, <<"tenant">> => <<"tenant">>,
      <<"entitlement_digest">> => crypto:hash(sha256, term_to_binary([{<<"key">>, 1, <<1>>}],
          [deterministic, {minor_version, 2}])),
      <<"owner_uid">> => 6, <<"normalized_input">> => jsone:encode(#{<<"max_active">> => 50,
          <<"deadline_ms">> => 1000, <<"targets">> => [29]}),
      <<"target_expectation">> => jsone:encode([#{<<"user_id">> => 29, <<"status">> => <<"absent">>}]),
      <<"entitlement_revisions">> => jsone:encode([#{<<"key">> => <<"key">>,
          <<"revision">> => 1, <<"value_hex">> => <<"01">>}])}.

recovery_cursor_uses_last_actual_nonempty_row_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks([
            {enterprise_group_system_mutation_repo, [{recovery_page, 3, fun(<<"cursor">>, 16, 10) ->
                {ok, [#{<<"operation_id">> => <<"first">>}, #{<<"operation_id">> => <<"last">>}]}
            end}]},
            {enterprise_group_system_mutation_decide, [{advance, 2, fun(_, 10) -> {error, pending} end}]}
        ], fun() ->
            ?assertEqual({ok, <<"last">>, [{<<"first">>, {error, pending}}, {<<"last">>, {error, pending}}]},
                enterprise_group_system_mutation_finalize:recover_page(<<"cursor">>, 10))
        end)
    end).

completed_receipt_invalid_persisted_object_remains_non_success_test() ->
    Row = #{<<"state">> => <<"completed">>, <<"operation_id">> => <<"op">>,
        <<"settled_at">> => <<"settled">>, <<"receipt_digest">> => <<0:256>>, <<"parent_token">> => <<"token">>,
        <<"response_digest">> => <<0:256>>, <<"group_id">> => 3, <<"mutation_kind">> => <<"add">>,
        <<"receipt_bytes">> => term_to_binary(#{decision => committed, receipt => #{effects => []}}),
        <<"projection_summary">> => <<"{}">>, <<"normalized_input">> => <<"[]">>},
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks([
            {enterprise_group_system_mutation_decide, [{advance, 2, fun(<<"op">>, 10) -> {ok, Row} end}]}
        ], fun() ->
            ?assertError({badmap, []}, enterprise_group_system_mutation_finalize:advance(<<"op">>, 10))
        end)
    end).

followup_codec_error_remains_transaction_rollback_test() ->
    Op = <<0:128>>, Digest = <<1:256>>, Receipt = #{},
    Event = #{event_type => <<"group.member.system.item.v1">>,
        payload => term_to_binary({#{operation_id => Op}, Digest, 1, 2})},
    Bytes = term_to_binary(#{decision => committed, receipt => Receipt, receipt_digest => Digest}),
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks([
            {elib_pg, [{query, 3, fun(tx, _, [ObservedOp, ObservedDigest]) ->
                ?assertEqual(Op, ObservedOp), ?assertEqual(Digest, ObservedDigest),
                {ok, [#{<<"receipt">> => Bytes}]}
            end}, {abort, 1, fun(Failure) -> throw(Failure) end}]},
            {imboy_journal_enterprise_group_member_event, [{verify_followup, 4,
                fun(<<"partition">>, 1, ObservedEvent, ObservedReceipt) ->
                    ?assertEqual(Event, ObservedEvent), ?assertEqual(Receipt, ObservedReceipt),
                    {error, invalid_system_member_followup}
                end}]}
        ], fun() ->
            ?assertThrow({rollback, invalid_system_member_followup},
                enterprise_group_system_mutation_projector:project(tx, <<"partition">>, 1, Event))
        end)
    end).
