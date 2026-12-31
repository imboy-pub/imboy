%% Dedicated, trusted primary connection in autocommit mode. Never use a
%% caller-supplied connection or a replica. Missing schema is not a verdict.
-module(msg_journal_projection_witness).
-export([read/2, record/4, resume/2]).

read(Db, Ref) ->
    {{{D, T, L}, Pub}, {C, P}, {Instance, Epoch, Handoff}, {Id, Until, I, Term, Hash}} = Ref,
    Sql = <<
        "SELECT w.upper_ms FROM public.msg_journal_projection_witness w "
        "JOIN public.msg_journal_projector_owner o USING (consumer_id,partition_key) "
        "JOIN public.msg_journal_projector_scope s USING (consumer_id,partition_key) "
        "WHERE NOT pg_catalog.pg_is_in_recovery() AND s.deployment=$1 AND s.tenant=$2 "
        "AND s.lineage=$3 AND w.authority=$4 AND o.consumer_id=$5 AND o.partition_key=$6 "
        "AND w.instance_id=$7 AND w.epoch=$8 AND w.handoff_id=$9 "
        "AND (w.upper_ms=-1 OR (o.phase='ACTIVE' AND o.instance_id=$7 AND o.epoch=$8 AND o.handoff_id=$9)) "
        "AND current_user='imboy_journal_decision_reader' AND current_setting('transaction_read_only')='on' "
        "AND current_setting('transaction_isolation')='read committed' AND pg_current_xact_id_if_assigned() IS NULL "
        "AND w.decision_id=$10 AND w.deadline_ms=$11 AND w.publish_index=$12 "
        "AND w.publish_term=$13 AND w.payload_hash=$14"
    >>,
    case
        epgsql:equery(Db, Sql, [
            D, T, L, Pub, C, P, Instance, Epoch, Handoff, Id, Until, I, Term, Hash
        ])
    of
        {ok, _, [{-1}]} -> {ok, Ref, closed};
        {ok, _, [{U}]} when is_integer(U), U > 0 -> {ok, Ref, {witness, U}};
        _ -> unknown
    end.

record(Db, {{_, Pub}, {C, P}, {A, G, Tag}, {D, Lim, I, T, H}}, {X, Y}, Finish) ->
    Sql = <<
        "SELECT public.fn_projection_witness($1,$2,$3,$4,$5,$6,$7,$8,$9,$10,$11,$12,$13,$14) "
        "WHERE current_user='imboy_journal_decision_coordinator'"
    >>,
    Params = tuple_to_list({C, P, A, G, Tag, D, Lim, I, T, H, Pub, X, Y, Finish}),
    case epgsql:equery(Db, Sql, Params) of
        {ok, _, [{U}]} when is_integer(U) -> {ok, U};
        _ -> unknown
    end.

%% Only sign an independently committed primary result.
resume(
    #{server := S, authority := Root, writer := W, primary := R, attest := Votes, sign := Sign}, K
) when
    W =/= R
->
    try
        case query(S, publication, K) of
            {pending, _} ->
                {{Root, {active, A, _}, _, _, _}, Slot} = query(S, binding, K),
                Ref = {Root, K, A, Slot},
                {ok, U} = record(W, Ref, Votes(K, pending), false),
                {ok, Ref, Result} = read(R, Ref),
                true = ((Result =:= closed andalso U =:= -1) orelse Result =:= {witness, U}),
                Msg = {imboy_settle_v1, element(2, Root), K, A, Slot, U},
                Cmd = {projection_settle, K, U, Sign(term_to_binary(Msg, [deterministic]))},
                {ok, _, _} = msg_journal_witness_transport:command(S, Cmd),
                {terminal, A, Slot, U} = query(S, publication, K),
                release({W, R, S, Sign}, Ref, Votes, U);
            {terminal, A, Slot, U} ->
                release({W, R, S, Sign}, {progress_root(S, K), K, A, Slot}, Votes, U);
            {released, _, _, U} ->
                _ = progress_root(S, K),
                outcome(U);
            _ ->
                unknown
        end
    catch
        _:_ -> unknown
    end;
resume(_, _) ->
    unknown.

release({W, R, S, Sign}, {{_, Pub}, K = {C, P}, A, Slot = {_, _, I, T, H}} = Ref, Votes, U) ->
    {ok, U} = record(W, Ref, Votes(K, terminal), true),
    Sql = <<
        "SELECT released FROM public.msg_journal_projection_witness "
        "WHERE consumer_id=$1 AND partition_key=$2 AND publish_index=$3 AND publish_term=$4 "
        "AND payload_hash=$5 AND upper_ms=$6 AND authority=$7 AND NOT pg_is_in_recovery() "
        "AND current_user='imboy_journal_decision_reader' AND current_setting('transaction_read_only')='on' "
        "AND current_setting('transaction_isolation')='read committed' AND pg_current_xact_id_if_assigned() IS NULL"
    >>,
    {ok, _, [{true}]} = epgsql:equery(R, Sql, tuple_to_list({C, P, I, T, H, U, Pub})),
    Sig = Sign(term_to_binary({imboy_release_v1, Pub, K, A, Slot, U}, [deterministic])),
    {ok, ok, _} = msg_journal_witness_transport:command(S, {projection_release, K, Sig}),
    outcome(U).

outcome(U) ->
    case U of
        -1 -> {error, fenced};
        _ -> {ok, materialized}
    end.

query(S, F, K) ->
    {ok, Value, _} = msg_journal_witness_transport:query(S, F, K),
    Value.

progress_root(S, K) ->
    {Root, _, _, _, _} = query(S, progress, K),
    Root.
