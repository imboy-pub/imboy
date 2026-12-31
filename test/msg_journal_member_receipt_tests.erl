-module(msg_journal_member_receipt_tests).
-include_lib("eunit/include/eunit.hrl").
-define(M, msg_journal_member_receipt).
-define(T, msg_journal_witness_transport).
-define(W, msg_journal_projection_witness).
-define(K, {<<"pg">>, <<"part">>}).

pin_set_test() ->
    Pins = #{{j, a} => <<1:256>>, {j, b} => <<2:256>>, {j, c} => <<3:256>>},
    C = #{
        authority => {{<<"d">>, <<"t">>, <<"l">>}, <<4:256>>},
        server => {j, a},
        member_pins => Pins,
        recovery_keys => [{<<"c">>, <<"p">>}]
    },
    ?assert(is_function(maps:get(attest, ?M:bind(C)), 2)),
    ?assert(is_function(maps:get(attest, ?M:bind(C#{server => remote})), 2)),
    ?assertError(invalid_receipt_configuration, ?M:bind(C#{server => undefined})),
    ?assertError(invalid_receipt_configuration, ?M:bind(C#{recovery_keys => []})),
    ?assertException(error, _, ?M:bind(C#{member_pins => Pins#{{j, c} => <<2:256>>}})),
    ?assertException(error, _, ?M:bind(C#{member_pins => maps:remove({j, c}, Pins)})),
    ?assertError(member_pins_required, ?M:ready(#{}, {<<"c">>, <<"p">>})).

signed_scope_test() ->
    {Pub, Secret} = crypto:generate_key(eddsa, ed25519),
    Root = {{<<"lab">>, <<"tenant">>, <<"line">>}, Pub},
    Pins = #{{j, a} => <<1:256>>, {j, b} => <<2:256>>, {j, c} => <<3:256>>},
    Keys = [{<<"pg">>, <<"scope">>}],
    Bytes = fun(P, K) -> term_to_binary({imboy_inventory_v1, Root, P, K}, [deterministic]) end,
    Sign = fun(P, K) -> crypto:sign(eddsa, none, Bytes(P, K), [Secret, ed25519]) end,
    Sig = Sign(Pins, Keys),
    Verify = fun(P, K, S) -> msg_journal_projection_supply:verify_inventory(Root, P, K, S) end,
    ?assertEqual({ok, crypto:hash(sha256, Bytes(Pins, Keys))}, Verify(Pins, Keys, Sig)),
    Bad = {error, invalid_inventory},
    ?assertEqual(Bad, Verify(Pins#{{j, a} := <<2:256>>, {j, b} := <<1:256>>}, Keys, Sig)),
    ?assertEqual(Bad, Verify(Pins, [{<<"pg">>, <<"other">>}], Sig)),
    Aliased = Pins#{{j, a} := Pub},
    ?assertEqual(Bad, Verify(Aliased, Keys, Sign(Aliased, Keys))),
    ?assertEqual(Bad, Verify(Pins, Keys ++ Keys, Sign(Pins, Keys ++ Keys))).

%% The attest fun bound by bind/1 asks the three voters through erpc and keeps the two signatures
%% that share one message digest under this inventory; a single signature, or signatures over
%% different digests, are no quorum.
collect_test() ->
    Root = {{<<"d">>, <<"t">>, <<"l">>}, <<4:256>>},
    Pins = #{{j, a} => <<1:256>>, {j, b} => <<2:256>>, {j, c} => <<3:256>>},
    C = #{authority => Root, server => {j, a}, member_pins => Pins, recovery_keys => [?K]},
    #{attest := Votes} = ?M:bind(C),
    Bytes = term_to_binary({imboy_inventory_v1, Root, Pins, [?K]}, [deterministic]),
    Hash = crypto:hash(sha256, Bytes),
    Good = fun(S) -> {ok, Hash, <<7:256>>, <<S:512>>} end,
    OtherDigest = {ok, Hash, <<8:256>>, <<1:512>>},
    %% same digest, smallest signature: only the inventory check can keep it out of the pair
    OtherInventory = {ok, <<"other">>, <<7:256>>, <<0:512>>},
    meck:new(erpc, [unstick]),
    try
        Reply = fun(Replies) ->
            meck:expect(erpc, send_request, fun(N, M, F, A) -> {N, M, F, A} end),
            meck:expect(erpc, receive_response, fun({N, imboy_journal_member_receipt, _, _}, _) ->
                maps:get(N, Replies)
            end)
        end,
        Reply(#{a => Good(1), b => Good(2), c => Good(3)}),
        ?assertEqual({<<1:512>>, <<2:512>>}, Votes(?K, pending)),
        %% one voter silent: the two that answer still form the pair
        Reply(#{a => Good(3), b => unknown, c => Good(1)}),
        ?assertEqual({<<1:512>>, <<3:512>>}, Votes(?K, terminal)),
        %% a receipt for another inventory is not counted
        Reply(#{a => Good(3), b => Good(1), c => OtherInventory}),
        ?assertEqual({<<1:512>>, <<3:512>>}, Votes(?K, pending)),
        %% one signature over this digest is no quorum
        Reply(#{a => Good(1), b => unknown, c => unknown}),
        ?assertException(error, _, Votes(?K, pending)),
        %% a signature over another digest never counts for this one
        Reply(#{a => OtherDigest, b => Good(2), c => Good(3)}),
        ?assertEqual({<<2:512>>, <<3:512>>}, Votes(?K, pending)),
        Reply(#{a => OtherDigest, b => Good(2), c => unknown}),
        ?assertException(error, _, Votes(?K, pending))
    after
        meck:unload(erpc)
    end.

%% One recovery key per tick: a pending or terminal publication is resumed with the reader as the
%% primary session and its outcome passed on; anything else the transport says about the key is
%% idle, a failing transport is unknown.
tick_test() ->
    K2 = {<<"pg">>, <<"other">>},
    Ctx = #{server => {j, a}, reader => reader, recovery_keys => [?K, K2]},
    States = #{?K => {pending, payload}, K2 => {terminal, actor, slot, 7000}},
    meck:new(?T, [non_strict]),
    meck:new(?W, [non_strict]),
    try
        meck:expect(?T, query, fun(_S, publication, K) -> {ok, maps:get(K, States), server} end),
        meck:expect(?W, resume, fun(#{primary := reader}, K) ->
            put(resumed, [K | get(resumed)]),
            {ok, materialized}
        end),
        put(resumed, []),
        [?assertEqual({ok, materialized}, ?M:tick(Ctx, N)) || N <- [0, 1, 2]],
        ?assertEqual([?K, K2, ?K], lists:reverse(get(resumed))),
        meck:expect(?W, resume, fun(_, _) -> {error, fenced} end),
        ?assertEqual({error, fenced}, ?M:tick(Ctx, 0)),
        meck:expect(?T, query, fun(_S, publication, _K) -> {ok, unknown, server} end),
        ?assertEqual(idle, ?M:tick(Ctx, 0)),
        meck:expect(?T, query, fun(_S, publication, _K) ->
            {ok, {released, actor, slot, 7000}, server}
        end),
        ?assertEqual(idle, ?M:tick(Ctx, 0)),
        meck:expect(?T, query, fun(_S, publication, _K) -> error(transport_down) end),
        ?assertEqual(unknown, ?M:tick(Ctx, 0))
    after
        meck:unload(?T),
        meck:unload(?W),
        erase(resumed)
    end.
