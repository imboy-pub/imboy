%% Only public authority data and signed decisions cross the Journal transport.
-module(msg_journal_projection_remote).
-export([server/0, progress/1, submit/2, args/1, restore/2, page/4]).

server() ->
    case msg_journal_route_dispatch:mode() of
        local -> imboy_journal_cluster:server_id();
        remote -> {ok, remote}
    end.

progress(K) -> call(projection_progress, K).
submit(Payload, Sig) -> call(projection_submit, {Payload, Sig}).

call(Op, Data) ->
    remote = msg_journal_route_dispatch:mode(),
    msg_journal_transport_client:call_op(Op, [Data, 5000]).

page(remote, P, From, Timeout) ->
    remote = msg_journal_route_dispatch:mode(),
    msg_journal_transport_client:call_op(read_partition_page, [P, From, 1, Timeout]);
page(S, P, From, Timeout) ->
    local = msg_journal_route_dispatch:mode(),
    imboy_journal:read_partition_page(S, P, From, 1, Timeout).

args({{imboy_projection_v2, Domain, K, A, Op, Until}, Sig}) ->
    (args({{imboy_projection_v1, Domain, K, A, Op}, Sig}))#{<<"lease_until_ms">> => Until};
args({{imboy_projection_v1, {D, T, L}, K, A, Op}, Sig}) ->
    (args(K))#{
        <<"domain">> => [enc(X) || X <- [D, T, L]],
        <<"actor">> => actor(A),
        <<"action">> => action(Op),
        <<"signature">> => enc(Sig)
    };
args({C, P}) ->
    #{<<"key">> => [enc(C), enc(P)]}.

enc(B) -> base64:encode(B).
actor({I, E, H}) -> [enc(I), E, enc(H)].
action({Mode, P}) -> [atom_to_binary(Mode), P];
action({Mode, A, D, F, T, E, P}) -> [atom_to_binary(Mode), actor(A), enc(D), F, T, enc(E), P].

restore(projection_binding, [Progress, Id, U, I, T, H]) ->
    {ok, P, remote} = restore(projection_progress, Progress),
    Key = base64:decode(Id),
    <<_:256>> = Digest = base64:decode(H),
    true = byte_size(Key) > 0 andalso byte_size(Key) =< 256,
    true = seq(U) > 0 andalso seq(I) > 0 andalso seq(T) > 0,
    {ok, {P, {Key, U, I, T, Digest}}, remote};
restore(projection_progress, [[D, T, L, Key], Owner, J, R, Head]) ->
    [Domain, Tenant, Lineage, <<_:256>> = Pub] = [base64:decode(X) || X <- [D, T, L, Key]],
    true = seq(R) =< seq(J) andalso J =< seq(Head),
    {ok, {{{Domain, Tenant, Lineage}, Pub}, owner(Owner), J, R, Head}, remote};
restore(projection_submit, <<"accepted">>) ->
    {ok, ok, remote};
restore(projection_submit, [<<"checkpointed">>, N]) when N > 0 ->
    {ok, {ok, checkpointed, seq(N)}, remote};
restore(projection_submit, <<"rejected">>) ->
    {ok, {error, decision_rejected}, remote};
restore(_, _) ->
    {error, decision_outcome_unknown}.

seq(N) when is_integer(N), N >= 0, N < 1 bsl 63 -> N.

owner(<<"none">>) ->
    none;
owner([Tag, I, E, H, F]) when E > 0 ->
    Phase =
        case Tag of
            <<"active">> -> active;
            <<"installed">> -> installed;
            <<"frozen">> -> frozen
        end,
    {Phase, {base64:decode(I), seq(E), base64:decode(H)}, seq(F)}.
