-module(msg_journal_c2g_gateway_tests).
-include_lib("eunit/include/eunit.hrl").

%% Use the same MFA dispatch as a remote gateway. A local direct call inside
%% the sender module would not detect a missing RPC export.
journal_group_gateway_test_() ->
    %% Bulk admission depends on the destination mailbox. Keep unrelated
    %% messages in the shared EUnit process out of this delivery check.
    {spawn, fun journal_group_gateway/0}.

journal_group_gateway() ->
    Event = #{event_id => <<"gateway-test">>},
    Args = [self(), 1002, 2401, 7, Event],
    ?assertEqual(ok, erpc:call(node(), msg_journal_c2g_send, offer_journal_c2g, Args, 2000)),
    receive
        {journal_c2g_delivery, 2401, 7, Event} -> ok
    after 1000 ->
        ?assert(false)
    end.
