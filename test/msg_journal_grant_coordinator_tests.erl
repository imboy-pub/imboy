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

wrong_incarnation_test() ->
    pure_mock_fixture:run(fun() ->
        K = {<<"c">>, <<"partition">>},
        true = register(msg_journal_owned_lane, self()),
        Worker = spawn_link(fun() ->
            receive
                stop -> ok
            end
        end),
        true = register(msg_journal_projector, Worker),
        try
            Grant = #{instance => <<"actor">>, projector_pid => self()},
            State = {self(), #{authority => root}, #{K => Grant}},
            From = {self(), make_ref()},
            Request = {grant, root, K, <<"actor">>},
            ?assertMatch(
                {reply, {error, grant_unavailable}, State}, ?C:handle_call(Request, From, State)
            ),
            Current = setelement(3, State, #{K => Grant#{projector_pid => Worker}}),
            ?assertMatch({reply, {ok, _, _}, Current}, ?C:handle_call(Request, From, Current)),
            ?assertMatch(
                {reply, {error, grant_unavailable}, Current},
                ?C:handle_call(Request, {Worker, make_ref()}, Current)
            )
        after
            Worker ! stop,
            unregister(msg_journal_owned_lane)
        end
    end).

renewal_requires_installer_and_live_projector_test() ->
    K = {<<"c">>, <<"p">>},
    Plan = #{instance => <<"blue">>, epoch => 1},
    S = {self(), #{}, #{K => Plan#{projector_pid => self()}}},
    Request = {renew, K, Plan, 1000},
    ?assertEqual({reply, {error, unauthorized}, S}, ?C:handle_call(Request, {other, tag}, S)),
    ?assertEqual({reply, {error, stale_renewal}, S}, ?C:handle_call(Request, {self(), tag}, S)),
    [
        ?assertEqual({error, invalid_renewal}, ?C:renew(K, Plan, Bad))
     || Bad <- [0, -1, 3600001, undefined]
    ].
