%%% Missing claimant scope is an unavailable dependency, never fresh quota.
%%% Healthy and exhausted controls protect normal OTK admission semantics.
-module(e2ee_claimant_scope_drift_tests).

-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

mecks(ThrottleResult) ->
    [
        {imboy_policy, [{'e2ee_enabled', 0, fun() -> true end}]},
        {auth_ds, [{'current_uid', 1, fun(_) -> 100 end}]},
        {throttle, [{'check', 2, fun(_, _) -> ThrottleResult end}]},
        {elib_param, [
            {'post', 1, fun(_) ->
                #{
                    <<"target_uid">> => <<"200">>,
                    <<"device_id">> => <<"dev-X">>,
                    <<"device_ids">> => [<<"dev-X">>]
                }
            end}
        ]},
        {olm_identity_logic, [
            {'claim_keys', 3, fun(_, _, _) -> {ok, #{<<"type">> => <<"one_time">>}} end},
            {'batch_claim_keys', 3, fun(_, _, _) -> {ok, #{<<"claimed">> => #{}}} end}
        ]},
        {elib_response, [
            {'success', 2, fun(_, _) -> {responded, success} end},
            {'error', 3, fun(_, Msg, Code) -> {responded, error, Msg, Code} end},
            {'error_with_status', 4, fun(_, Status, Msg, Code) ->
                {responded, Status, Msg, Code}
            end}
        ]}
    ].

claim_key_missing_claimant_scope_returns_503_test_() ->
    missing_scope_test(claim_key, claim_keys).

batch_claim_missing_claimant_scope_returns_503_test_() ->
    missing_scope_test(batch_claim, batch_claim_keys).

missing_scope_test(Action, LogicFunction) ->
    ?WITH_MECKS(mecks(rate_not_set), fun() ->
        {ok, Result, _} = olm_handler:init(cowboy_req_ok, #{action => Action}),
        ?assertEqual({responded, 503, <<"service_unavailable">>, 503}, Result),
        ?assertEqual(0, meck:num_calls(olm_identity_logic, LogicFunction, 3))
    end).

claim_key_healthy_scope_is_available_test_() ->
    ?WITH_MECKS(mecks({ok, 29, 60000}), fun() ->
        {ok, Result, _} = olm_handler:init(cowboy_req_ok, #{action => claim_key}),
        ?assertEqual({responded, success}, Result),
        ?assertEqual(1, meck:num_calls(olm_identity_logic, claim_keys, 3))
    end).

claim_key_limit_exceeded_still_429_test_() ->
    exhausted_scope_test(claim_key).

batch_claim_limit_exceeded_still_429_test_() ->
    exhausted_scope_test(batch_claim).

exhausted_scope_test(Action) ->
    ?WITH_MECKS(mecks({limit_exceeded, 0, 60000}), fun() ->
        {ok, Result, _} = olm_handler:init(cowboy_req_ok, #{action => Action}),
        ?assertEqual({responded, error, <<"rate_limited">>, 429}, Result)
    end).
