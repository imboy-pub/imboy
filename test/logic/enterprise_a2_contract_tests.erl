-module(enterprise_a2_contract_tests).

-include_lib("eunit/include/eunit.hrl").

%% Existing public input guards run before any database access.
webhook_application_invalid_config_test() ->
    ?assertEqual(
        {error, {<<"invalid_request">>, invalid_webhook_config}},
        enterprise_webhook_logic:configure_tx(requires_no_connection, #{}, #{})
    ).

webhook_application_legacy_offset_guards_test() ->
    Expected = {error, {<<"cursor_required_v1">>, legacy_offset_params_removed}},
    ?assertEqual(
        Expected,
        enterprise_webhook_logic:deliveries_tx(requires_no_connection, #{}, #{page => 2}, 20)
    ),
    ?assertEqual(
        Expected,
        enterprise_webhook_logic:deliveries_tx(requires_no_connection, #{}, #{size => 20}, 20)
    ).

webhook_application_invalid_status_test() ->
    Ctx = #{organization_id => 801, application_id => 802},
    ?assertEqual(
        {error, {<<"invalid_request">>, invalid_status}},
        enterprise_webhook_logic:deliveries_tx(
            requires_no_connection, Ctx, #{status => <<"unsupported">>}, 20
        )
    ).

group_detail_invalid_id_before_io_test() ->
    Ctx = #{organization_id => 801, source_kind => integration_system, source_id => 802},
    ?assertEqual(
        {error, {<<"invalid_request">>, invalid_group_id}},
        enterprise_group_logic:group_detail_tx(requires_no_connection, Ctx, 0)
    ).
