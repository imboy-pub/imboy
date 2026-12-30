-module(msg_journal_projection_plan_tests).
-include_lib("eunit/include/eunit.hrl").
-export([readonly_plan/0]).

escrow_binding_test() ->
    {Pub, Key} = crypto:generate_key(eddsa, ed25519),
    Root = {{<<"d">>, <<"t">>, <<"l">>}, Pub},
    Hash = crypto:strong_rand_bytes(32),
    K = {<<"pg">>, <<"p">>},
    Actor = #{
        authority => Root,
        instance => <<"blue">>,
        epoch => 1,
        handoff => <<"a">>,
        capability => crypto:strong_rand_bytes(32)
    },
    Next = Actor#{
        instance := <<"green">>,
        epoch := 2,
        handoff := <<"b">>,
        capability := crypto:strong_rand_bytes(32)
    },
    Seal = fun(Prev, N, T) ->
        Bytes = term_to_binary({imboy_plan_v1, Hash, K, Prev, N, T}, [deterministic]),
        Sig = crypto:sign(eddsa, none, Bytes, [Key, ed25519]),
        <<Sig/binary, Bytes/binary>>
    end,
    Verify = fun(B, D, I) -> msg_journal_projection_plan:verify(B, D, {Root, I}, Pub) end,
    Read = fun(B) -> Verify(B, crypto:hash(sha256, B), Hash) end,
    Original = Seal(Actor, Next, 9000),
    {K, Actor, Next, 9000} = Read(Original),
    ?assertException(error, _, Verify(Original, <<0:256>>, Hash)),
    ?assertException(error, _, Verify(Original, crypto:hash(sha256, Original), <<0:256>>)),
    <<_:512, Rest/binary>> = Original,
    ?assertException(error, _, Read(<<0:512, Rest/binary>>)),
    ?assertException(error, _, Read(Seal(Actor, Next#{epoch := 3}, 9000))),
    ?assertException(
        error, _, Read(Seal(Actor, Next#{capability := maps:get(capability, Actor)}, 9000))
    ),
    ?assertException(error, _, Read(Seal(Actor, Next#{handoff := <<"a">>}, 9000))),
    ?assertException(error, _, Read(Seal(Actor, Next, 0))),
    ?assertException(error, _, Read(Seal(Actor, Next, 3600001))).

%% The suite VM can already own a projector and deployment environment.
readonly_plan_test_() ->
    {timeout, 30, fun() ->
        Modules = [?MODULE, msg_journal_projection_plan, msg_journal_projection_supply],
        Paths = lists:usort([filename:dirname(filename:absname(code:which(M))) || M <- Modules]),
        Opts = #{connection => standard_io, args => ["+S", "2", "-pa" | Paths]},
        {ok, Peer, _} = peer:start_link(Opts),
        try
            ok = peer:call(Peer, ?MODULE, readonly_plan, [], 10000)
        after
            peer:stop(Peer)
        end
    end}.

readonly_plan() ->
    undefined = whereis(msg_journal_projector),
    Env = [
        {imboy_journal, projection_authority}, {imboy, projection_supply}, {imboy, projection_plan}
    ],
    [] = [V || {A, N} <- Env, {ok, V} <- [application:get_env(A, N)]],
    {Pub, Key} = crypto:generate_key(eddsa, ed25519),
    Root = {{<<"d">>, <<"t">>, <<"l">>}, Pub},
    Pins = maps:from_list([{{s, N}, crypto:strong_rand_bytes(32)} || N <- [n1, n2, n3]]),
    K = {<<"pg">>, <<"p">>},
    Bytes = term_to_binary({imboy_inventory_v1, Root, Pins, [K]}, [deterministic]),
    Sign = fun(B) -> crypto:sign(eddsa, none, B, [Key, ed25519]) end,
    Supply = #{member_pins => Pins, recovery_keys => [K], inventory_signature => Sign(Bytes)},
    Hash = crypto:hash(sha256, Bytes),
    Actor = #{
        instance => <<"i">>,
        epoch => 1,
        handoff => <<"h">>,
        authority => Root,
        capability => crypto:strong_rand_bytes(32)
    },
    Payload = term_to_binary({imboy_plan_v1, Hash, K, none, Actor, 9000}, [deterministic]),
    File = <<(Sign(Payload))/binary, Payload/binary>>,
    Digest = crypto:hash(sha256, File),
    Path = filename:absname(
        "plan-" ++ binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(12)))
    ),
    ok = file:write_file(Path, File, [exclusive]),
    P = spawn(fun() -> reply_status([<<"i">>, <<"other">>]) end),
    try
        ok = file:change_mode(Path, 8#600),
        true = register(msg_journal_projector, P),
        application:set_env(imboy_journal, projection_authority, Root),
        application:set_env(imboy, projection_supply, Supply),
        application:set_env(imboy, projection_plan, #{file => Path, sha256 => Digest}),
        Check = fun msg_journal_projection_plan:preflight/0,
        ?assertEqual({ok, #{inventory_sha256 => Hash, plan_sha256 => Digest}}, Check()),
        ?assertEqual({error, unconfirmed_plan}, Check()),
        application:set_env(imboy, projection_supply, Supply#{recovery_keys => []}),
        ?assertEqual({error, unconfirmed_plan}, Check())
    after
        exit(P, kill),
        file:delete(Path),
        [application:unset_env(A, N) || {A, N} <- Env]
    end.

reply_status([I | Rest]) ->
    receive
        {'$gen_call', From, status} ->
            gen_server:reply(From, #{
                managed => true,
                callback_is_owned => true,
                halted => false,
                instance => I,
                consumer_id => <<"pg">>
            }),
            reply_status(Rest)
    end;
reply_status([]) ->
    receive
        stop -> ok
    end.
