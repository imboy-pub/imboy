-module(msg_journal_projection_remote_tests).
-include_lib("eunit/include/eunit.hrl").
-define(M, msg_journal_projection_remote).

%% The wire forms below are the ones the dedicated Journal sends and accepts. A binding reply
%% restores to the term the witness path matches on; an unknown outcome stays the reader's refusal.
binding_restore_test() ->
    Enc = fun base64:encode/1,
    Progress = [
        [Enc(<<"d">>), Enc(<<"t">>), Enc(<<"l">>), Enc(<<1:256>>)],
        [<<"active">>, Enc(<<"blue">>), 1, Enc(<<"h">>), 0],
        0,
        0,
        1
    ],
    Wire = [Progress, Enc(<<"id">>), 200, 9, 1, Enc(<<2:256>>)],
    ?assertMatch(
        {ok, {{_, {active, _, 0}, 0, 0, 1}, {<<"id">>, 200, 9, 1, <<2:256>>}}, remote},
        ?M:restore(projection_binding, Wire)
    ),
    ?assertEqual(
        {error, decision_outcome_unknown},
        ?M:restore(projection_binding, <<"unknown">>)
    ).

progress_restore_test() ->
    Enc = fun base64:encode/1,
    Wire = fun(Owner, J, R, Head) ->
        [[Enc(<<"d">>), Enc(<<"t">>), Enc(<<"l">>), Enc(<<1:256>>)], Owner, J, R, Head]
    end,
    Actor = fun(Tag) -> [Tag, Enc(<<"blue">>), 1, Enc(<<"h">>), 0] end,
    ?assertMatch(
        {ok, {{_, <<1:256>>}, {active, {<<"blue">>, 1, <<"h">>}, 0}, 3, 2, 5}, remote},
        ?M:restore(projection_progress, Wire(Actor(<<"active">>), 3, 2, 5))
    ),
    ?assertMatch(
        {ok, {_, {installed, {<<"blue">>, 1, <<"h">>}, 0}, 3, 2, 5}, remote},
        ?M:restore(projection_progress, Wire(Actor(<<"installed">>), 3, 2, 5))
    ),
    ?assertMatch(
        {ok, {_, {frozen, {<<"blue">>, 1, <<"h">>}, 0}, 3, 2, 5}, remote},
        ?M:restore(projection_progress, Wire(Actor(<<"frozen">>), 3, 2, 5))
    ),
    ?assertMatch(
        {ok, {_, none, 0, 0, 0}, remote},
        ?M:restore(projection_progress, Wire(<<"none">>, 0, 0, 0))
    ),
    %% reclaimed through may run neither ahead of the checkpoint nor of the partition head
    ?assertException(error, _, ?M:restore(projection_progress, Wire(<<"none">>, 1, 2, 5))),
    ?assertException(error, _, ?M:restore(projection_progress, Wire(<<"none">>, 6, 0, 5))).

submit_restore_test() ->
    ?assertEqual({ok, ok, remote}, ?M:restore(projection_submit, <<"accepted">>)),
    ?assertEqual(
        {ok, {ok, checkpointed, 7}, remote},
        ?M:restore(projection_submit, [<<"checkpointed">>, 7])
    ),
    ?assertEqual(
        {ok, {error, decision_rejected}, remote},
        ?M:restore(projection_submit, <<"rejected">>)
    ),
    ?assertEqual(
        {error, decision_outcome_unknown},
        ?M:restore(projection_submit, <<"other">>)
    ).

args_test() ->
    Enc = fun base64:encode/1,
    K = {<<"pg">>, <<"part">>},
    Sig = <<3:512>>,
    Id = {<<"blue">>, 1, <<"h">>},
    ?assertEqual(#{<<"key">> => [Enc(<<"pg">>), Enc(<<"part">>)]}, ?M:args(K)),
    V1 = {{imboy_projection_v1, {<<"d">>, <<"t">>, <<"l">>}, K, Id, {install, 0}}, Sig},
    ?assertEqual(
        #{
            <<"key">> => [Enc(<<"pg">>), Enc(<<"part">>)],
            <<"domain">> => [Enc(<<"d">>), Enc(<<"t">>), Enc(<<"l">>)],
            <<"actor">> => [Enc(<<"blue">>), 1, Enc(<<"h">>)],
            <<"action">> => [<<"install">>, 0],
            <<"signature">> => Enc(Sig)
        },
        ?M:args(V1)
    ),
    %% the deadline travels only with the v2 form; a checkpoint action carries its origin and event
    Op = {commit, Id, <<"decision">>, 0, 1, <<"e1">>, 1},
    V2 = {{imboy_projection_v2, {<<"d">>, <<"t">>, <<"l">>}, K, Id, Op, 9000}, Sig},
    #{<<"lease_until_ms">> := 9000, <<"action">> := [<<"commit">>, Actor, D, 0, 1, E, 1]} =
        ?M:args(V2),
    ?assertEqual([Enc(<<"blue">>), 1, Enc(<<"h">>)], Actor),
    ?assertEqual(Enc(<<"decision">>), D),
    ?assertEqual(Enc(<<"e1">>), E).
