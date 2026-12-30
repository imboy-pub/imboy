-module(msg_journal_witness_transport).
-export([query/3, command/2, ready/3, votes/3]).

query(remote, progress, K) ->
    msg_journal_projection_remote:progress(K);
query(remote, binding, K) ->
    msg_journal_transport_client:call_op(projection_binding, [K, 5000]);
query(remote, publication, K) ->
    State =
        case call(K, state, #{}) of
            <<"empty">> ->
                unknown;
            <<"pending">> ->
                {pending, remote};
            [Label, A, E, Tag, Id, D, I, T, H, U] when is_integer(U), (U =:= -1 orelse U > 0) ->
                Stage =
                    case Label of
                        <<"terminal">> -> terminal;
                        <<"released">> -> released
                    end,
                <<_:256>> = Hash = base64:decode(H),
                true = U < seq(D),
                {Stage, {field(A), seq(E), field(Tag)}, {field(Id), D, seq(I), seq(T), Hash}, U}
        end,
    {ok, State, remote};
query(S, F, K) ->
    ra:consistent_query(S, {imboy_journal_decision_machine, F, [K]}, 5000).

command(remote, {projection_publish, {imboy_publish_v1, D, K, A, Op, U}, Sig}) ->
    Args = msg_journal_projection_remote:args({{imboy_projection_v2, D, K, A, Op, U}, Sig}),
    [<<"published">>, I, T, H] = call(K, publish, Args),
    <<_:256>> = Hash = base64:decode(H),
    {ok, {published, seq(I), seq(T), Hash}, remote};
command(remote, {projection_settle, K, U, Sig}) ->
    case call(K, settle, #{<<"stamp">> => U, <<"signature">> => base64:encode(Sig)}) of
        <<"fenced">> when U =:= -1 -> {ok, {error, fenced}, remote};
        [<<"checkpointed">>, N] when U > 0 -> {ok, {ok, checkpointed, seq(N)}, remote}
    end;
command(remote, {projection_release, K, Sig}) ->
    <<"ok">> = call(K, release, #{<<"signature">> => base64:encode(Sig)}),
    {ok, ok, remote};
command(S, Cmd) ->
    ra:process_command(S, Cmd, 5000).

ready(Pins, K, Hash) ->
    [Encoded, Members] = call(K, ready, #{}),
    Hash = base64:decode(Encoded),
    Expected = lists:sort(maps:values(Pins)),
    Expected = lists:sort([base64:decode(P) || P <- Members]),
    ok.

votes(K, Stage, Hash) ->
    Rs = [
        {base64:decode(D), base64:decode(S)}
     || [H, D, S] <- call(K, Stage, #{}), base64:decode(H) =:= Hash
    ],
    [{X, Y} | _] = [
        {A, B}
     || {<<_:256>> = Digest, <<_:512>> = A} <- Rs,
        {D, <<_:512>> = B} <- Rs,
        D =:= Digest,
        A < B
    ],
    {X, Y}.

call(K, Op, M) ->
    remote = msg_journal_route_dispatch:mode(),
    Args = maps:merge(msg_journal_projection_remote:args(K), M#{<<"op">> => atom_to_binary(Op)}),
    msg_journal_transport_client:call_op(projection_witness, [Args, 5000]).

seq(N) when is_integer(N), N > 0, N < 1 bsl 63 -> N.
field(B) ->
    Bin = base64:decode(B),
    true = byte_size(Bin) > 0 andalso byte_size(Bin) =< 256,
    Bin.
