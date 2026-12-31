%% Private coordinator API. The reader is a separate, read-only primary
%% connection. No request argument supplies the decision or the signing key.
-module(msg_journal_decision_relay).
-export([step/2, step_owned/3, progress/2, transition/5, caught_up/3]).

progress(remote, K) ->
    msg_journal_projection_remote:progress(K);
progress(Server, K) ->
    ra:consistent_query(Server, {imboy_journal_decision_machine, progress, [K]}, 5000).

%% Only the trusted coordinator owns the witness writer. Resume an unfinished
%% release before attempting any new work, even after lease expiry.
step(#{attest := _, server := Server, reader := Reader} = Ctx, K) ->
    try
        {ok, State, _} = msg_journal_witness_transport:query(Server, publication, K),
        case State of
            unknown -> dispatch(Ctx, K, coordinator);
            {released, _, _, _} -> dispatch(Ctx, K, coordinator);
            _ -> msg_journal_projection_witness:resume(Ctx#{primary => Reader}, K)
        end
    catch
        _:_ -> {error, decision_outcome_unknown}
    end;
step(Context, K) ->
    dispatch(Context, K, coordinator).

step_owned(#{witness_owner := Pid}, K, Auth) when is_pid(Pid) ->
    gen_server:call(Pid, {witness_step, K, Auth}, 30000);
step_owned(#{authority := Root} = Ctx, K, #{
    instance := I, epoch := E, handoff := H, authority := Root
}) ->
    dispatch(Ctx, K, {worker, {I, E, H}}).

owner_progress(Server, K, Authority) ->
    {ok, {Authority, Owner, J, R, Head}, _} = progress(Server, K),
    true = R =< J,
    {Owner, J, R, Head}.

transition_owner({Owner, J, _, Head}) when J =< Head ->
    Owner.

dispatch(
    #{server := Server, reader := Reader, authority := {Domain, _} = Authority, sign := Sign} = Ctx,
    K,
    Scope
) ->
    try
        {Owner, J, R, Head} = owner_progress(Server, K, Authority),
        true = is_integer(R) andalso R >= 0,
        Evidence = read(Reader, Domain, K, J),
        {Phase, Actor, P, Valid, Receipt, Until} = Evidence,
        true = J =< P andalso P =< Head,
        %% Repeat the caller fence on the exact evidence used for signing.
        %% A previously checked worker must never sign on behalf of a successor.
        true = permitted(Scope, Owner, Phase, Actor),
        case action(Phase, Owner, Actor, J, P, Valid, Receipt) of
            idle ->
                {ok, caught_up};
            invalid ->
                {error, decision_fence};
            Op ->
                Raw = payload(Domain, K, Actor, Op, Phase, Until),
                Payload = publication_payload(Ctx, Scope, Raw),
                Signature = Sign(term_to_binary(Payload, [deterministic])),
                %% Signing may block. Revalidate before handing an ACTIVE command to Ra.
                case submit_current(Ctx, K, J, Evidence, Payload, Signature) of
                    stale ->
                        {error, decision_fence};
                    {ok, {ok, checkpointed, Seq}, _} when Seq =:= J + 1, Valid ->
                        confirm_applied(Server, Reader, Authority, K, Actor, Receipt, P, Seq);
                    {ok, {error, _} = Error, _} ->
                        Error;
                    {ok, ok, _} when tuple_size(Op) =:= 2 -> ok;
                    _ ->
                        {error, decision_outcome_unknown}
                end
        end
    catch
        _:_ -> {error, decision_unavailable}
    end.

publication_payload(
    #{attest := Votes, writer := W, reader := R},
    Scope,
    {imboy_projection_v2, D, K, A, Op, U}
) when
    Scope =:= coordinator,
    tuple_size(Op) =:= 7,
    is_function(Votes, 2),
    is_pid(W),
    is_pid(R),
    W =/= R;
    element(1, Scope) =:= worker,
    tuple_size(Op) =:= 7,
    is_function(Votes, 2),
    is_pid(W),
    is_pid(R),
    W =/= R
->
    {imboy_publish_v1, D, K, A, Op, U};
publication_payload(#{attest := _}, _, Payload) when tuple_size(element(5, Payload)) =:= 7 ->
    error(witness_coordinator_required);
publication_payload(_, _, Payload) ->
    Payload.

payload(Domain, K, Actor, Op, Phase, Until) ->
    case {Phase, application:get_env(imboy_journal, projection_deadline)} of
        {<<"ACTIVE">>, {ok, true}} when is_integer(Until), Until > 0 ->
            {imboy_projection_v2, Domain, K, Actor, Op, Until};
        {<<"ACTIVE">>, undefined} ->
            {imboy_projection_v1, Domain, K, Actor, Op};
        {Other, _} when Other =/= <<"ACTIVE">> ->
            {imboy_projection_v1, Domain, K, Actor, Op}
    end.

submit_current(
    #{server := Server, reader := Reader, authority := {Domain, _}} = Ctx,
    K,
    J,
    {<<"ACTIVE">>, _, _, true, _, _} = Evidence,
    Payload,
    Signature
) ->
    case read(Reader, Domain, K, J) of
        Evidence when element(1, Payload) =:= imboy_publish_v1 ->
            ok = msg_journal_member_receipt:ready(Ctx, K),
            {ok, {published, _, _, _}, _} = msg_journal_witness_transport:command(
                Server, {projection_publish, Payload, Signature}
            ),
            case msg_journal_projection_witness:resume(Ctx#{primary => Reader}, K) of
                {ok, materialized} -> {ok, {ok, checkpointed, J + 1}, Server};
                {error, fenced} -> {ok, {error, fenced}, Server};
                _ -> unknown
            end;
        Evidence ->
            submit(Server, Payload, Signature);
        _ ->
            stale
    end;
submit_current(#{server := Server}, _, _, _, Payload, Signature) ->
    submit(Server, Payload, Signature).

%% A successful response needs a consistent read after Ra applied the
%% checkpoint, followed by another committed PG read. Never use Ra command
%% creation time as an apply clock. An ambiguous outcome is not a rollback.
confirm_applied(Server, Reader, {Domain, _} = Root, K, Actor, Receipt, P, Seq) ->
    try
        {ok, {Root, {active, Actor, Seq}, Seq, R, Head}, _} = progress(Server, K),
        true = is_integer(R) andalso R >= 0 andalso R =< Seq andalso Seq =< P andalso P =< Head,
        %% A committed receipt survives natural expiry. This read confirms only
        %% the exact operation already applied. It grants no new write or renewal.
        {<<"ACTIVE">>, Actor, P, Live, Receipt, Deadline} = read(Reader, Domain, K, Seq - 1),
        case {Live, Deadline} of
            {true, _} ->
                ok;
            {false, null} ->
                {ok, true} = application:get_env(imboy_journal, projection_deadline),
                ok
        end,
        {ok, checkpointed, Seq}
    catch
        _:_ -> {error, decision_outcome_unknown}
    end.

submit(remote, Payload, Signature) ->
    msg_journal_projection_remote:submit(Payload, Signature);
submit(Server, Payload, Signature) ->
    ra:process_command(Server, {projection_decision, Payload, Signature}, 5000).

permitted(coordinator, _, _, _) -> true;
permitted({worker, A}, {active, A, _}, <<"ACTIVE">>, A) -> true;
permitted({transition, A, <<"ACTIVE">>}, {installed, A, _}, <<"ACTIVE">>, A) -> true;
permitted({transition, A, <<"HANDOFF">>}, _, <<"HANDOFF">>, A) -> true;
permitted({transition, A, <<"FROZEN">>}, {_, A, _}, <<"FROZEN">>, A) -> true;
permitted(_, _, _, _) -> false.

action(<<"HANDOFF">>, none, {_, 1, _}, 0, 0, _, _) ->
    {install, 0};
action(<<"HANDOFF">>, {frozen, _, P}, _, _, P, _, _) ->
    {install, P};
action(<<"HANDOFF">>, {installed, A, P}, A, _, P, _, _) ->
    {install, P};
action(<<"FROZEN">>, _, _, _, P, _, _) ->
    {freeze, P};
action(<<"ACTIVE">>, {installed, A, P}, A, _, P, true, _) ->
    {activate, P};
action(<<"ACTIVE">>, {active, A, P}, A, P, P, true, _) ->
    idle;
action(<<"ACTIVE">>, {active, A, Floor}, A, J, P, true, {Origin, Id, Event}) when
    J < P, P >= Floor
->
    Mode =
        case A =:= Origin of
            true -> commit;
            false -> recover
        end,
    {Mode, Origin, Id, J, J + 1, Event, P};
action(_, _, _, _, _, _, _) ->
    invalid.

%% One statement snapshot. An empty or discontinuous receipt chain cannot
%% authorize a restore. Never borrow the business connection for this read.
read(Reader, {_, _, _} = Domain, {C, Part}, J) ->
    Deadline =
        case application:get_env(imboy_journal, projection_deadline) of
            {ok, true} ->
                <<"public.fn_msg_journal_reader_deadline(o.consumer_id,o.partition_key)">>;
            undefined ->
                <<"NULL::bigint">>
        end,
    SQL = <<
        "SELECT o.phase,o.instance_id,o.epoch,o.handoff_id,p.last_partition_seq,"
        "public.fn_msg_journal_reader_live(o.consumer_id,o.partition_key),"
        "d.instance_id,d.epoch,d.handoff_id,d.decision_id::text,d.event_id,",
        Deadline/binary,
        " "
        "FROM public.msg_journal_projector_scope s "
        "JOIN public.msg_journal_projector_owner o USING(consumer_id,partition_key) "
        "JOIN public.msg_journal_projector_checkpoint p USING(consumer_id,partition_key) "
        "LEFT JOIN public.msg_journal_projector_decision d ON "
        "d.consumer_id=s.consumer_id AND d.partition_key=s.partition_key "
        "AND d.through_seq=($6::bigint + 1) AND d.from_seq=$6::bigint "
        "WHERE s.deployment=$1 AND s.tenant=$2 AND s.lineage=$3 AND s.consumer_id=$4 "
        "AND s.partition_key=$5 AND NOT pg_is_in_recovery() "
        "AND current_user='imboy_journal_decision_reader' "
        "AND pg_current_xact_id_if_assigned() IS NULL "
        "AND current_setting('transaction_read_only')='on' "
        "AND current_setting('transaction_isolation')='read committed' "
        "AND p.last_partition_seq=(SELECT count(*) FROM public.msg_journal_projector_decision x "
        "WHERE x.consumer_id=s.consumer_id AND x.partition_key=s.partition_key "
        "AND x.deployment=s.deployment AND x.tenant=s.tenant AND x.lineage=s.lineage "
        "AND x.protocol=2 AND x.through_seq<=p.last_partition_seq) "
    >>,
    {Phase, I, E, H, P, Valid, OI, OE, OH, Id, Event, Until} =
        single_row(Reader, SQL, tuple_to_list(Domain) ++ [C, Part, J]),
    {Phase, {I, E, H}, P, Valid, {{OI, OE, OH}, Id, Event}, Until}.

single_row(Conn, SQL, Params) ->
    {ok, _, [Row]} = epgsql:equery(Conn, SQL, Params),
    Row.

%% One serialized coordinator per K. Writer uses a dedicated autocommit
%% connection. A transport error is ambiguous: reconcile with step/2 before
%% retrying. Never issue a new generation before both frozen records agree.
transition(
    #{server := S, writer := W, authority := {{D, T, L}, _} = Authority} = Ctx,
    {C, Part} = K,
    Action,
    #{
        instance := I,
        epoch := E,
        handoff := H,
        capability := Cap,
        authority := Authority
    },
    TTL
) ->
    try
        Owner = transition_owner(owner_progress(S, K, Authority)),
        Id = {I, E, H},
        Expected = previous(Action, Owner, Id),
        SQL = <<
            "SELECT public.fn_msg_journal_owner_transition("
            "$1,$2,$3,$4,$5,$6,$7,$8) FROM public.msg_journal_projector_scope "
            "WHERE consumer_id=$1 AND partition_key=$2 "
            "AND deployment=$9 AND tenant=$10 AND lineage=$11"
        >>,
        Params = [C, Part, atom_to_binary(Action), I, Expected, H, TTL, Cap, D, T, L],
        {E} = single_row(W, SQL, Params),
        Target =
            case Action of
                reserve -> installed;
                activate -> active;
                renew -> active;
                freeze -> frozen
            end,
        %% An acknowledged transition may have lost its reply. Repeating an
        %% activation must never consume the next business receipt.
        case Owner of
            {Target, Id, _} ->
                ok;
            _ ->
                Required =
                    case Action of
                        reserve -> <<"HANDOFF">>;
                        activate -> <<"ACTIVE">>;
                        freeze -> <<"FROZEN">>
                    end,
                ok = dispatch(Ctx, K, {transition, Id, Required})
        end,
        {ok, {Authority, {Target, Id, Floor}, J2, R2, Head2}, _} = progress(S, K),
        {Phase, Id, P, Live, _, _} = read(maps:get(reader, Ctx), {D, T, L}, K, J2),
        true = R2 =< J2 andalso J2 =< Floor,
        true = Floor =< P andalso P =< Head2,
        true = confirmed(Target, Phase, Live, Floor, P),
        ok
    catch
        _:_ -> {error, transition_requires_reconciliation}
    end;
transition(_, _, _, _, _) ->
    {error, invalid_transition}.

confirmed(active, <<"ACTIVE">>, true, _, _) -> true;
confirmed(installed, <<"HANDOFF">>, _, P, P) -> true;
confirmed(frozen, <<"FROZEN">>, _, P, P) -> true;
confirmed(_, _, _, _, _) -> false.

previous(renew, {active, Id, _}, Id) -> element(2, Id);
previous(reserve, {installed, Id, _}, Id) -> element(2, Id) - 1;
previous(activate, {active, Id, _}, Id) -> element(2, Id);
previous(freeze, {frozen, Id, _}, Id) -> element(2, Id);
previous(reserve, none, {_, 1, _}) -> 0;
previous(reserve, {frozen, {_, Old, _}, _}, {_, E, _}) when E =:= Old + 1 -> Old;
previous(activate, {installed, Id, _}, Id) -> element(2, Id);
previous(freeze, {Phase, Id, _}, Id) when Phase =:= installed; Phase =:= active -> element(2, Id).

caught_up(
    #{server := S, reader := Reader, authority := {Domain, _} = Root},
    K,
    #{instance := I, epoch := E, handoff := H, authority := Root}
) ->
    try
        {ok, {Root, {active, {I, E, H}, J}, J, R, J}, _} = progress(S, K),
        {<<"ACTIVE">>, {I, E, H}, J, true, _, _} = read(Reader, Domain, K, J),
        R =< J
    catch
        _:_ -> false
    end.
