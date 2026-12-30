%% The trusted controller supplies an explicit map of Ra server IDs to public keys.
-module(msg_journal_member_receipt).
-export([bind/1, ready/2, tick/2]).

bind(
    #{
        authority := {_, <<_:256>>} = Root,
        member_pins := Pins,
        recovery_keys := [_ | _] = Keys,
        server := S
    } = Ctx
) when
    map_size(Pins) =:= 3, S =:= remote;
    map_size(Pins) =:= 3, is_tuple(S)
->
    3 = length(lists:usort([N || {_, N} <- maps:keys(Pins), is_atom(N)])),
    3 = length(lists:usort([P || <<_:256>> = P <- maps:values(Pins)])),
    true = lists:all(fun({C, P}) -> is_binary(C) andalso is_binary(P) end, Keys),
    Hash = crypto:hash(
        sha256, term_to_binary({imboy_inventory_v1, Root, Pins, Keys}, [deterministic])
    ),
    Votes =
        case S of
            remote -> fun(K, Stage) -> msg_journal_witness_transport:votes(K, Stage, Hash) end;
            _ -> fun(K, Stage) -> collect(Pins, K, Stage, Hash) end
        end,
    Ctx#{attest => Votes};
bind(#{member_pins := _}) ->
    error(invalid_receipt_configuration);
bind(Ctx) ->
    Ctx.

%% Pin the entire approved mapping, including recovery scope.
ready(
    #{
        member_pins := Pins,
        server := S,
        authority := {_, Pub} = Root,
        reader := R,
        recovery_keys := Keys
    },
    {C, P} = K
) ->
    true = lists:member(K, Keys),
    {ok, _, [{true}]} = epgsql:equery(
        R,
        "SELECT public.fn_witness_ready($1,$2,$3,$4,$5,$6) "
        "WHERE current_user='imboy_journal_decision_reader' AND current_setting('transaction_read_only')='on'",
        [C, P, Pub | maps:values(Pins)]
    ),
    Bytes = term_to_binary({imboy_inventory_v1, Root, Pins, Keys}, [deterministic]),
    check(S, Pins, K, crypto:hash(sha256, Bytes));
ready(_, _) ->
    error(member_pins_required).

check(remote, Pins, K, Hash) ->
    msg_journal_witness_transport:ready(Pins, K, Hash);
check(S, Pins, _, Hash) ->
    {ok, Members, _} = ra:members(S, 2000),
    true = lists:sort(Members) =:= lists:sort(maps:keys(Pins)),
    Results = calls(Pins, capability, []),
    Digests = [
        Digest
     || {Server, {v2, Key, H, Digest}} <- Results, H =:= Hash, maps:get(Server, Pins) =:= Key
    ],
    3 = length(Digests),
    [_] = lists:usort(Digests),
    ok.

calls(Pins, F, Args) ->
    Reqs = [
        {S, erpc:send_request(N, imboy_journal_member_receipt, F, [S | Args])}
     || S = {_, N} <- maps:keys(Pins)
    ],
    End = erlang:monotonic_time(millisecond) + 2000,
    [
        {S,
            try
                erpc:receive_response(R, max(0, End - erlang:monotonic_time(millisecond)))
            catch
                _:_ -> unknown
            end}
     || {S, R} <- Reqs
    ].

collect(Pins, K, Stage, Hash) ->
    Replies = calls(Pins, receipt, [K, Stage]),
    Groups = lists:foldl(
        fun
            ({_, {ok, H, <<_:256>> = D, <<_:512>> = Sig}}, M) when H =:= Hash ->
                maps:update_with(D, fun(L) -> lists:usort([Sig | L]) end, [Sig], M);
            (_, M) ->
                M
        end,
        #{},
        Replies
    ),
    [{X, Y}] = [{A, B} || [A, B | _] <- maps:values(Groups)],
    {X, Y}.

%% One partition per tick. Never create an intent during recovery.
tick(#{server := S, reader := R, recovery_keys := Keys} = Ctx, N) ->
    K = lists:nth(1 + N rem length(Keys), Keys),
    try
        {ok, State, _} = msg_journal_witness_transport:query(S, publication, K),
        case State of
            {pending, _} -> msg_journal_projection_witness:resume(Ctx#{primary => R}, K);
            {terminal, _, _, _} -> msg_journal_projection_witness:resume(Ctx#{primary => R}, K);
            _ -> idle
        end
    catch
        _:_ -> unknown
    end.
