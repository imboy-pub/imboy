-module(msg_journal_c2g_reader_controller).
-moduledoc """
Pure reader-cohort transition planner for the trusted single-Journal deployment
controller. Deployment must separately prove slot process/WS/worker drain,
immutable release identity, and complete single-host topology; a plan is not
write readiness.
""".

-export([plan/5]).

%% Actions:
%% legacy_first: old reader is drained, prior floor absent.
%% compatible_add: old reader remains available and already understands floor 4.
%% compatible_retire: old reader drained; retain only new compatible reader.
-spec plan(atom(), map(), map(), legacy | {binary(), binary()}, binary()) ->
    {ok, pos_integer(), [binary()], [binary()], binary()} | {error, invalid_reader_transition}.
plan(Action, Inventory, Candidate, Old, DrainReceipt) ->
    try
        #{floor := Floor, backend_fingerprints := Allowed, observed_backend := Observed} =
            Inventory,
        #{fingerprint := New, digest := NewDigest, admission := Admission} = Candidate,
        true = valid_fp(New),
        true = valid_digest(NewDigest),
        true = lists:member(New, Allowed),
        true = lists:member(New, Observed),
        true = valid_digest(DrainReceipt),
        {Epoch, Cohort, Retiring} = transition(
            Action, Floor, Allowed, Observed, New, Admission, Old
        ),
        Receipt = crypto:hash(
            sha256,
            term_to_binary(
                {c2g_reader_transition_v1, Action, Epoch, Cohort, Retiring, Candidate, Old,
                    DrainReceipt},
                [deterministic]
            )
        ),
        {ok, Epoch, Cohort, Retiring, Receipt}
    catch
        _:_ -> {error, invalid_reader_transition}
    end.

transition(legacy_first, legacy, [New], [New], New, legacy, legacy) ->
    {1, [New], []};
transition(legacy_first, legacy, Allowed, Observed, New, legacy, {Old, OldDigest}) ->
    true = valid_fp(Old) andalso Old =/= New,
    true = valid_digest(OldDigest),
    true = lists:member(Old, Allowed),
    true = lists:sort(Allowed) =:= lists:sort([Old, New]),
    true = lists:sort(Observed) =:= lists:sort([Old, New]),
    {1, [New], [Old]};
transition(
    compatible_add,
    #{epoch := Epoch, cohort := [Old], retired := Retired},
    Allowed,
    Observed,
    New,
    {inactive, Epoch},
    {Old, OldDigest}
) ->
    true = valid_fp(Old) andalso Old =/= New,
    true = valid_digest(OldDigest),
    true = lists:member(Old, Allowed) andalso lists:member(Old, Observed),
    true = not lists:member(New, Retired),
    {Epoch + 1, lists:sort([Old, New]), []};
transition(
    compatible_retire,
    #{epoch := Epoch, cohort := Cohort, retired := Retired},
    _Allowed,
    _Observed,
    New,
    {active, Epoch},
    {Old, OldDigest}
) ->
    true = valid_fp(Old) andalso Old =/= New,
    true = valid_digest(OldDigest),
    true = Cohort =:= lists:sort([Old, New]),
    true = not lists:member(New, Retired),
    {Epoch + 1, [New], [Old]}.

valid_digest(B) -> is_binary(B) andalso byte_size(B) =:= 32.
valid_fp(B) when is_binary(B), byte_size(B) =:= 64 ->
    lists:all(
        fun(C) -> (C >= $0 andalso C =< $9) orelse (C >= $a andalso C =< $f) end,
        binary_to_list(B)
    );
valid_fp(_) ->
    false.
