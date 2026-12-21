-module(imboy_cluster_reconnect_tests).
-include_lib("eunit/include/eunit.hrl").

explicit_peers_only_test() ->
    Peer = 'rc_peer@127.0.0.1',
    ?assertEqual([], imboy_cluster_reconnect:child_specs([])),
    ?assertEqual([], imboy_cluster_reconnect:child_specs([node()])),
    ?assertEqual([], imboy_cluster_reconnect:child_specs([bad_peer])),
    ?assertEqual([], imboy_cluster_reconnect:child_specs([Peer, <<"invalid">>])),
    ?assertEqual(
        [],
        imboy_cluster_reconnect:child_specs(
            lists:duplicate(imboy_cache_policy:peer_max() + 2, Peer)
        )
    ),
    [Spec] = imboy_cluster_reconnect:child_specs([node(), Peer, Peer]),
    ?assertMatch(
        #{start := {imboy_cluster_reconnect, start_link, [Peer]}, restart := transient}, Spec
    ).

single_timer_test() ->
    Peer = 'rc_peer@127.0.0.1',
    Idle = {Peer, undefined, 1000},
    {noreply, Pending = {Peer, Ref, 2000}} =
        imboy_cluster_reconnect:handle_info({nodedown, Peer}, Idle),
    try
        ?assert(is_reference(Ref)),
        ?assertEqual(
            {noreply, Pending}, imboy_cluster_reconnect:handle_info({nodedown, Peer}, Pending)
        ),
        ?assertEqual(
            {noreply, Pending},
            imboy_cluster_reconnect:handle_info({nodeup, 'other@127.0.0.1'}, Pending)
        ),
        ?assertEqual(
            {noreply, Pending},
            imboy_cluster_reconnect:handle_info({timeout, make_ref(), retry}, Pending)
        ),
        ?assertEqual({noreply, Idle}, imboy_cluster_reconnect:handle_info({nodeup, Peer}, Pending)),
        ?assertEqual(false, erlang:read_timer(Ref)),
        ?assertEqual(
            {noreply, Idle}, imboy_cluster_reconnect:handle_info({timeout, Ref, retry}, Idle)
        )
    after
        erlang:cancel_timer(Ref)
    end.

bounded_backoff_test() ->
    Peer = 'rc_peer@127.0.0.1',
    lists:foldl(
        fun(Expected, Delay) ->
            {noreply, {Peer, Ref, Next}} = imboy_cluster_reconnect:handle_info(
                {nodedown, Peer}, {Peer, undefined, Delay}
            ),
            erlang:cancel_timer(Ref),
            ?assertEqual(Expected, Next),
            Next
        end,
        1000,
        [2000, 4000, 8000, 16000, 30000, 30000]
    ),
    ok.

removed_peer_stops_before_connect_test() ->
    Peer = 'rc_removed@127.0.0.1',
    ?assertNot(lists:member(Peer, application:get_env(imboy, cluster_nodes, []))),
    Ref = make_ref(),
    Pending = {Peer, Ref, 30000},
    ?assertEqual(
        {stop, normal, Pending}, imboy_cluster_reconnect:handle_info({timeout, Ref, retry}, Pending)
    ).
