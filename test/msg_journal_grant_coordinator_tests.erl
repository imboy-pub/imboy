-module(msg_journal_grant_coordinator_tests).
-include_lib("eunit/include/eunit.hrl").
-define(C, msg_journal_grant_coordinator).

%% Preflight rejections must neither touch PG nor erase a later grant.
invalid_plan_preserves_grant_test() ->
    denied(#{epoch => 43}, invalid_installation).

delayed_plan_preserves_grant_test() ->
    denied(#{epoch => 41}, stale_installation).

same_epoch_other_actor_preserves_grant_test() ->
    denied(#{epoch => 42, instance => <<"other">>}, stale_installation).

denied(Next, Reason) ->
    K = {<<"c">>, <<"partition">>},
    S = {self(), #{authority => root, server => unreachable}, #{
        K => #{epoch => 42, instance => <<"current">>}
    }},
    ?assertEqual(
        {reply, {error, Reason}, S},
        ?C:handle_call({install, K, none, Next, 1000}, {self(), make_ref()}, S)
    ).

untrusted_install_test() ->
    S = {self(), #{}, #{}},
    ?assertEqual(
        {reply, {error, unauthorized}, S},
        ?C:handle_call({install, key, none, #{}, 1000}, {not_parent, make_ref()}, S)
    ).
