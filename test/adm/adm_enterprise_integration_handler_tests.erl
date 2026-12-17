-module(adm_enterprise_integration_handler_tests).

-include_lib("eunit/include/eunit.hrl").

%% Cowboy compiles the :aud route segment to the atom aud, while its value
%% remains binary. The previous binary lookup key raised function_clause.
sso_audience_route_binding_test() ->
    Aud = <<"synthetic-audience">>,
    Req = #{bindings => #{system_id => <<"123">>, aud => Aud}},
    ?assertEqual(Aud, adm_enterprise_integration_handler:binding_aud(Req)).

sso_audience_route_binding_absent_test() ->
    ?assertEqual(
        <<>>,
        adm_enterprise_integration_handler:binding_aud(#{bindings => #{system_id => <<"123">>}})
    ).
