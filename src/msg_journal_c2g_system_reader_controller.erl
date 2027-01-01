-module(msg_journal_c2g_system_reader_controller).
-moduledoc "Explicit schema-5/V68 reader-floor plans. No automatic rollout or downgrade.".
-export([plan/5, resume/4, embedded_plan/5]).
-spec plan(atom(), map(), map(), legacy | {binary(),binary()}, binary()) -> term().
plan(Action, Inventory, Candidate, Old, Drain) ->
    try
        #{floor:=Floor,backend_fingerprints:=Allowed,observed_backend:=Observed}=Inventory,
        #{fingerprint:=New,digest:=Digest,admission:=Admission}=Candidate,
        true=fp(New),true=digest(Digest),true=digest(Drain),
        {Epoch,Retiring}=remote_plan(Action,Floor,Allowed,Observed,New,Admission,Old),
        Receipt=receipt({remote_v68,Action,Epoch,New,Digest,Old,Retiring,Drain}),
        {ok,Epoch,[New],Retiring,Receipt}
    catch _:_->{error,invalid_system_reader_transition} end.
remote_plan(fresh,legacy,[New],[New],New,legacy,legacy)->{1,[]};
remote_plan(fresh,legacy,Allowed,Observed,New,legacy,{Old,OldDigest})->
    true=fp(Old) andalso Old=/=New andalso digest(OldDigest),
    Pair=lists:sort([New,Old]), Pair=lists:sort(Allowed),Pair=lists:sort(Observed),
    {1,[Old]};
remote_plan(upgrade,#{schema:=4,epoch:=Epoch,cohort:=[Old],retired:=Retired},
            Allowed,Observed,New,{inactive,Epoch},{Old,OldDigest})->
    true=fp(Old) andalso Old=/=New andalso digest(OldDigest),
    true=not lists:member(New,Retired),
    Pair=lists:sort([New,Old]),Pair=lists:sort(Allowed),Pair=lists:sort(Observed),
    {Epoch+1,[Old]}.
%% Repair only an already committed identical receipt. Recompute the
%% original receipt from actual current loaded digest and the original drain
%% and old identity inputs; possession of a receipt alone cannot rebind code.
-spec resume(map(),map(),legacy|{binary(),binary()},binary())->term().
resume(#{floor:=#{schema:=5,epoch:=Epoch,cohort:=[New],retired:=Retired,receipt:=Receipt},
         backend_fingerprints:=Allowed,observed_backend:=Observed},
       #{fingerprint:=New,digest:=Digest,admission:={active,Epoch}},Old,Drain)->
    try
        true=fp(New) andalso digest(Digest) andalso digest(Drain),
        true=lists:member(New,Allowed) andalso lists:member(New,Observed),
        true=not lists:member(New,Retired),
        true=lists:all(fun(F)->F=:=New orelse lists:member(F,Retired) end,Allowed++Observed),
        {Action,Retiring}=case {Epoch,Old} of
            {1,legacy}->{fresh,[]};
            {1,{OldFp,OldDigest}} when OldFp=/=New->
                true=fp(OldFp) andalso digest(OldDigest) andalso lists:member(OldFp,Retired),
                {fresh,[OldFp]};
            {N,{OldFp,OldDigest}} when N>1,OldFp=/=New->
                true=fp(OldFp) andalso digest(OldDigest) andalso lists:member(OldFp,Retired),
                {upgrade,[OldFp]}
        end,
        Receipt=receipt({remote_v68,Action,Epoch,New,Digest,Old,Retiring,Drain}),
        {ok,Epoch,[New],[],Receipt}
    catch _:_->{error,invalid_system_reader_transition} end;
resume(_,_,_,_)->{error,invalid_system_reader_transition}.
-spec embedded_plan(atom(),term(),map(),binary(),binary())->term().
embedded_plan(Action,Floor,#{fingerprint:=New,digest:=Digest},Drain,ResumeOld)->
    try
        true=fp(New),true=digest(Digest),true=digest(Drain),
        case {Action,Floor,ResumeOld} of
            {fresh,legacy,<<>>}->{ok,1,[],receipt({embedded_v68,1,New,Digest,legacy,Drain})};
            {upgrade,#{schema:=4,epoch:=Prior,cohort:=[Old]},<<>>} when Old=/=New ->
                {ok,Prior+1,[Old],receipt({embedded_v68,Prior+1,New,Digest,Old,Drain})};
            {resume,#{schema:=5,epoch:=1,cohort:=[New],receipt:=Receipt},<<>>}->
                Receipt=receipt({embedded_v68,1,New,Digest,legacy,Drain}),{ok,1,[],Receipt};
            {resume,#{schema:=5,epoch:=Epoch,cohort:=[New],receipt:=Receipt,retired:=Retired},Old}
                when Epoch>1, Old=/=New->
                true=fp(Old) andalso lists:member(Old,Retired),
                Receipt=receipt({embedded_v68,Epoch,New,Digest,Old,Drain}),{ok,Epoch,[],Receipt};
            _->{error,invalid_system_reader_transition}
        end
    catch _:_->{error,invalid_system_reader_transition} end;
embedded_plan(_,_,_,_,_)->{error,invalid_system_reader_transition}.
receipt(Term)->crypto:hash(sha256,term_to_binary(Term,[deterministic])).
digest(B)->is_binary(B) andalso byte_size(B)=:=32.
fp(B) when is_binary(B),byte_size(B)=:=64->
    lists:all(fun(C)->(C>=$0 andalso C=<$9) orelse (C>=$a andalso C=<$f) end,binary_to_list(B));
fp(_)->false.
