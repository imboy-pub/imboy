-module(channel_handler_order_confirm_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

confirm_method_test_() ->
    ?WITH_MECKS(
        [{cowboy_req, [{reply, 3, fun(Status, Headers, Req) -> {Status, Headers, Req} end}]}],
        fun() ->
            lists:foreach(
                fun(Method) ->
                    Req = #{method => Method},
                    ?assertEqual(
                        {ok, {405, #{<<"allow">> => <<"POST">>}, Req}, #{}},
                        channel_handler_order_confirm:init(Req, #{action => confirm_order})
                    )
                end,
                [<<"GET">>, <<"DELETE">>, <<"HEAD">>, <<"PATCH">>, <<"PUT">>]
            )
        end
    ).
