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

post_apply_lease_test_() ->
    pure_mock_fixture:isolated(fun() ->
        Remote = msg_journal_projection_remote,
        ok = meck:new([Remote, epgsql], [no_link]),
        try
            K = {<<"c">>, <<"p">>},
            Root = {{<<"d">>, <<"t">>, <<"l">>}, <<0:256>>},
            A = {<<"blue">>, 1, <<"h">>},
            Before = {ok, {Root, {active, A, 0}, 0, 0, 1}, remote},
            Applied = {ok, {Root, {active, A, 1}, 1, 0, 1}, remote},
            Row =
                {<<"ACTIVE">>, <<"blue">>, 1, <<"h">>, 1, true, <<"blue">>, 1, <<"h">>, <<"id">>,
                    <<"e">>, 1001},
            Ctx = #{
                server => remote,
                reader => reader,
                authority => Root,
                sign => fun(_) -> <<0:512>> end
            },
            Check = fun(AfterRa, AfterPg, Expected) ->
                meck:expect(Remote, progress, 1, meck:seq([Before, AfterRa])),
                meck:expect(Remote, submit, 2, {ok, {ok, checkpointed, 1}, remote}),
                meck:expect(
                    epgsql,
                    equery,
                    3,
                    meck:seq([
                        {ok, [], [Row]}, {ok, [], [Row]}, {ok, [], [AfterPg]}
                    ])
                ),
                ?assertEqual(Expected, msg_journal_decision_relay:step(Ctx, K))
            end,
            meck:expect(Remote, progress, 1, Before),
            meck:expect(Remote, submit, 2, {ok, {ok, checkpointed, 1}, remote}),
            lists:foreach(
                fun(Changed) ->
                    meck:expect(
                        epgsql, equery, 3, meck:seq([{ok, [], [Row]}, {ok, [], [Changed]}])
                    ),
                    ?assertEqual({error, decision_fence}, msg_journal_decision_relay:step(Ctx, K))
                end,
                [
                    setelement(6, Row, false),
                    setelement(3, Row, 2),
                    setelement(10, Row, <<"changed">>)
                ]
            ),
            ?assertEqual(0, meck:num_calls(Remote, submit, 2)),
            Unknown = {error, decision_outcome_unknown},
            Check(Applied, Row, {ok, checkpointed, 1}),
            Check(Before, Row, Unknown),
            Check({error, timeout}, Row, Unknown),
            Check(Applied, setelement(6, Row, false), Unknown),
            Check(Applied, setelement(3, Row, 2), Unknown),
            Check(Applied, setelement(10, Row, <<"other">>), Unknown)
        after
            meck:unload([Remote, epgsql])
        end
    end).
