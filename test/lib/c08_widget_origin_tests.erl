-module(c08_widget_origin_tests).
-include_lib("eunit/include/eunit.hrl").
%% B13：edge_base 断言已随下载边缘退役删除，仅保留 widget origin 独立性断言。
origins_are_independent_test() ->
    Base = application:get_env(imboy, base_url),
    Widget = application:get_env(imboy, widget_base_url),
    Domain = application:get_env(imboy, widget_domain),
    try
        application:set_env(imboy, base_url, <<"https://api.example.org">>),
        application:set_env(imboy, widget_base_url, <<"https://cs.example.org">>),
        application:set_env(imboy, widget_domain, <<"cs.example.org">>),
        ?assertEqual(<<"https://cs.example.org">>, cs_widget_support:api_base()),
        lists:foreach(
            fun(Bad) ->
                application:set_env(imboy, widget_base_url, Bad),
                ?assertEqual(<<>>, cs_widget_support:api_base())
            end,
            [
                <<"https://">>,
                <<"https://cs.example.org/path">>,
                <<"https://cs.example.org?x=1">>,
                <<"https://x@cs.example.org">>,
                <<"https://other.example.org">>,
                <<"http://cs.example.org">>
            ]
        ),
        application:set_env(imboy, widget_domain, <<"localhost:8443">>),
        application:set_env(imboy, widget_base_url, <<"https://localhost:8443">>),
        ?assertEqual(<<"https://localhost:8443">>, cs_widget_support:api_base()),
        application:unset_env(imboy, widget_base_url),
        ?assertEqual(<<>>, cs_widget_support:api_base())
    after
        restore(base_url, Base),
        restore(widget_base_url, Widget),
        restore(widget_domain, Domain)
    end.
restore(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore(Key, undefined) -> application:unset_env(imboy, Key).
