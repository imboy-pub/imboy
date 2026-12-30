-module(msg_journal_projection_witness_tests).
-include_lib("eunit/include/eunit.hrl").
-define(M, msg_journal_projection_witness).
-define(T, msg_journal_witness_transport).
-define(K, {<<"pg">>, <<"part">>}).
-define(A, {<<"blue">>, 1, <<"h">>}).
-define(SLOT, {<<"decision">>, 9000, 9, 1, <<2:256>>}).
-define(REF_PARAMS, [
    <<"pg">>, <<"part">>, <<"blue">>, 1, <<"h">>, <<"decision">>, 9000, 9, 1, <<2:256>>
]).

%% The coordinator's witness path against scripted answers of the Journal transport and of the two
%% database sessions: what is asked and in which order, which messages get signed, and that every
%% failure is reported as unknown without a verdict of its own.
resume_materialized_test() ->
    with_mocks(
        [{pending, payload()}, {terminal, ?A, ?SLOT, 7000}],
        fun(Ctx, Pub) ->
            ?assertEqual({ok, materialized}, ?M:resume(Ctx, ?K)),
            ?assertEqual([pending, terminal], stages()),
            %% pending votes pin the publication, terminal votes release it, with the same reference
            ?assertMatch([#{finish := false}, #{finish := true}], records()),
            [Pin, Release] = [Params || #{params := Params} <- records()],
            ?assertEqual(lists:sublist(Pin, 13), lists:sublist(Release, 13)),
            ?assertEqual(?REF_PARAMS ++ [Pub, <<1:512>>, <<2:512>>], lists:sublist(Pin, 13)),
            ?assertMatch([{settle, ?K, 7000, _}, {release, ?K, _}], commands()),
            [{settle, ?K, 7000, Settle}, {release, ?K, ReleaseSig}] = commands(),
            ?assert(crypto:verify(eddsa, none, settle_msg(Pub, 7000), Settle, [Pub, ed25519])),
            ?assert(crypto:verify(eddsa, none, release_msg(Pub, 7000), ReleaseSig, [Pub, ed25519])),
            ?assertEqual([read, released], reads())
        end
    ).

%% PostgreSQL closes the publication: upper_ms is -1, the settle carries it, the outcome is fenced.
resume_closed_test() ->
    with_mocks(
        [{pending, payload()}, {terminal, ?A, ?SLOT, -1}],
        fun(Ctx, Pub) ->
            ?assertEqual({error, fenced}, ?M:resume(Ctx, ?K)),
            ?assertMatch([{settle, ?K, -1, _}, {release, ?K, _}], commands()),
            [{settle, ?K, -1, Settle}, {release, ?K, ReleaseSig}] = commands(),
            ?assert(crypto:verify(eddsa, none, settle_msg(Pub, -1), Settle, [Pub, ed25519])),
            ?assert(crypto:verify(eddsa, none, release_msg(Pub, -1), ReleaseSig, [Pub, ed25519])),
            ?assertMatch([#{finish := false}, #{finish := true}], records())
        end,
        #{upper => -1}
    ).

%% A publication found already terminal only needs the release; a released one is only reported.
resume_terminal_test() ->
    with_mocks([{terminal, ?A, ?SLOT, 7000}], fun(Ctx, Pub) ->
        ?assertEqual({ok, materialized}, ?M:resume(Ctx, ?K)),
        ?assertEqual([terminal], stages()),
        ?assertMatch([{release, ?K, _}], commands()),
        [{release, ?K, ReleaseSig}] = commands(),
        ?assert(crypto:verify(eddsa, none, release_msg(Pub, 7000), ReleaseSig, [Pub, ed25519]))
    end).

resume_released_test() ->
    with_mocks([{released, ?A, ?SLOT, 7000}], fun(Ctx, _Pub) ->
        ?assertEqual({ok, materialized}, ?M:resume(Ctx, ?K)),
        ?assertEqual([], commands()),
        ?assertEqual([], records())
    end),
    with_mocks([{released, ?A, ?SLOT, -1}], fun(Ctx, _Pub) ->
        ?assertEqual({error, fenced}, ?M:resume(Ctx, ?K)),
        ?assertEqual([], commands())
    end).

%% No verdict from a wrong setup or a failing step: the same session for both roles is refused before
%% anything is asked; a failed pin, a read that disagrees with the pin, a transport that raises, or a
%% reader that does not confirm the release leaves the publication without a verdict of its own.
resume_unknown_test() ->
    with_mocks([{pending, payload()}], fun(Ctx, _Pub) ->
        ?assertEqual(unknown, ?M:resume(Ctx#{writer := reader}, ?K)),
        ?assertEqual(0, meck:num_calls(?T, query, '_')),
        ?assertEqual(0, meck:num_calls(epgsql, equery, '_'))
    end),
    with_mocks([unknown], fun(Ctx, _Pub) ->
        ?assertEqual(unknown, ?M:resume(Ctx, ?K)),
        ?assertEqual([], stages()),
        ?assertEqual([], records())
    end),
    with_mocks(
        [{pending, payload()}],
        fun(Ctx, _Pub) ->
            ?assertEqual(unknown, ?M:resume(Ctx, ?K)),
            ?assertEqual([], commands())
        end,
        #{record => {error, witness_no_quorum}}
    ),
    with_mocks(
        [{pending, payload()}],
        fun(Ctx, _Pub) ->
            ?assertEqual(unknown, ?M:resume(Ctx, ?K)),
            ?assertEqual([], commands())
        end,
        #{read => -1}
    ),
    with_mocks(
        [{pending, payload()}],
        fun(Ctx, _Pub) ->
            ?assertEqual(unknown, ?M:resume(Ctx, ?K)),
            ?assertEqual([], records())
        end,
        #{raise => true}
    ),
    %% the settle stands; without the reader's confirmation nothing is released
    with_mocks(
        [{pending, payload()}, {terminal, ?A, ?SLOT, 7000}],
        fun(Ctx, _Pub) ->
            ?assertEqual(unknown, ?M:resume(Ctx, ?K)),
            ?assertMatch([{settle, ?K, 7000, _}], commands()),
            ?assertEqual([read, released], reads())
        end,
        #{released => false}
    ).

%% The two sessions keep their roles in the statements themselves, and map only the replies they expect.
record_read_test() ->
    meck:new(epgsql, [non_strict]),
    try
        Pub = <<4:256>>,
        Ref = {{{<<"d">>, <<"t">>, <<"l">>}, Pub}, ?K, ?A, ?SLOT},
        Votes = {<<1:512>>, <<2:512>>},
        All = ?REF_PARAMS ++ [Pub, <<1:512>>, <<2:512>>],
        Pin = All ++ [false],
        meck:expect(epgsql, equery, fun(writer, Sql, Params) when Params =:= Pin ->
            put(sql, Sql),
            {ok, [], [{7000}]}
        end),
        ?assertEqual({ok, 7000}, ?M:record(writer, Ref, Votes, false)),
        ?assertEqual(
            <<
                "SELECT public.fn_projection_witness($1,$2,$3,$4,$5,$6,$7,$8,$9,$10,$11,$12,$13,$14) "
                "WHERE current_user='imboy_journal_decision_coordinator'"
            >>,
            get(sql)
        ),
        meck:expect(epgsql, equery, fun(writer, _, _) -> {error, witness_no_quorum} end),
        ?assertEqual(unknown, ?M:record(writer, Ref, Votes, false)),
        meck:expect(epgsql, equery, fun(reader, Sql, _) ->
            put(sql, Sql),
            {ok, [], [{7000}]}
        end),
        ?assertEqual({ok, Ref, {witness, 7000}}, ?M:read(reader, Ref)),
        Read = binary_to_list(get(sql)),
        [
            ?assertNotEqual(nomatch, string:find(Read, Guard))
         || Guard <-
                [
                    "pg_is_in_recovery",
                    "current_user='imboy_journal_decision_reader'",
                    "transaction_read_only')='on'",
                    "transaction_isolation')='read committed'",
                    "pg_current_xact_id_if_assigned() IS NULL",
                    "o.phase='ACTIVE'"
                ]
        ],
        meck:expect(epgsql, equery, fun(reader, _, _) -> {ok, [], [{-1}]} end),
        ?assertEqual({ok, Ref, closed}, ?M:read(reader, Ref)),
        meck:expect(epgsql, equery, fun(reader, _, _) -> {ok, [], []} end),
        ?assertEqual(unknown, ?M:read(reader, Ref)),
        meck:expect(epgsql, equery, fun(reader, _, _) -> {error, gone} end),
        ?assertEqual(unknown, ?M:read(reader, Ref))
    after
        meck:unload(epgsql),
        erase(sql)
    end.

%% ---- scripted Journal transport and database sessions ------------------------------------------

payload() ->
    {imboy_publish_v1, {<<"d">>, <<"t">>, <<"l">>}, ?K, ?A,
        {commit, ?A, <<"decision">>, 0, 1, <<"e1">>, 1}, 9000}.

settle_msg(Pub, U) ->
    term_to_binary({imboy_settle_v1, Pub, ?K, ?A, ?SLOT, U}, [deterministic]).

release_msg(Pub, U) ->
    term_to_binary({imboy_release_v1, Pub, ?K, ?A, ?SLOT, U}, [deterministic]).

progress() ->
    {{{<<"d">>, <<"t">>, <<"l">>}, get(authority)}, {active, ?A, 1}, 1, 0, 2}.

keys() ->
    [
        publications,
        stages,
        records,
        commands,
        reads,
        authority,
        upper,
        record,
        read,
        released,
        raise
    ].

%% Options: upper (what the pin and the read report, default 7000), record (the writer's reply instead
%% of a pin), read (what the reader reports instead of upper), released (what the reader says about
%% the release, default true), raise (the transport raises).
with_mocks(Publications, Fun) ->
    with_mocks(Publications, Fun, #{}).

with_mocks(Publications, Fun, Options) ->
    {Pub, Secret} = crypto:generate_key(eddsa, ed25519),
    Ctx = #{
        server => {j, a},
        authority => {{<<"d">>, <<"t">>, <<"l">>}, Pub},
        writer => writer,
        primary => reader,
        attest => fun(_K, Stage) ->
            put(stages, [Stage | get(stages)]),
            {<<1:512>>, <<2:512>>}
        end,
        sign => fun(M) -> crypto:sign(eddsa, none, M, [Secret, ed25519]) end
    },
    Upper = maps:get(upper, Options, 7000),
    [
        put(K, V)
     || {K, V} <- [
            {publications, Publications},
            {stages, []},
            {records, []},
            {commands, []},
            {reads, []},
            {authority, Pub},
            {upper, Upper},
            {record, maps:get(record, Options, pin)},
            {read, maps:get(read, Options, Upper)},
            {released, maps:get(released, Options, true)},
            {raise, maps:get(raise, Options, false)}
        ]
    ],
    meck:new(?T, [non_strict]),
    meck:new(epgsql, [non_strict]),
    try
        meck:expect(?T, query, fun
            (_S, publication, _K) ->
                raise_if_asked(),
                [P | Rest] = get(publications),
                put(publications, Rest ++ [P]),
                {ok, P, server};
            (_S, progress, _K) ->
                raise_if_asked(),
                {ok, progress(), server};
            (_S, binding, _K) ->
                raise_if_asked(),
                {ok, {progress(), ?SLOT}, server}
        end),
        meck:expect(?T, command, fun
            (_S, {projection_settle, K, U, Sig}) ->
                note(commands, {settle, K, U, Sig}),
                {ok, {ok, checkpointed, 1}, server};
            (_S, {projection_release, K, Sig}) ->
                note(commands, {release, K, Sig}),
                {ok, ok, server}
        end),
        meck:expect(epgsql, equery, fun
            (writer, _Sql, Params) ->
                case get(record) of
                    pin ->
                        Finish = lists:last(Params),
                        note(records, #{params => lists:droplast(Params), finish => Finish}),
                        {ok, [], [{get(upper)}]};
                    Reply ->
                        Reply
                end;
            (reader, <<"SELECT released", _/binary>>, _) ->
                note(reads, released),
                {ok, [], [{get(released)}]};
            (reader, _Sql, _Params) ->
                note(reads, read),
                {ok, [], [{get(read)}]}
        end),
        Fun(Ctx, Pub)
    after
        meck:unload(?T),
        meck:unload(epgsql),
        [erase(K) || K <- keys()]
    end.

raise_if_asked() ->
    case get(raise) of
        true -> error(transport_down);
        false -> ok
    end.

note(Key, Item) ->
    put(Key, [Item | get(Key)]).

stages() ->
    lists:reverse(get(stages)).

records() ->
    lists:reverse(get(records)).

commands() ->
    lists:reverse(get(commands)).

reads() ->
    lists:reverse(get(reads)).
