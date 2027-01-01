-module(enterprise_group_system_mutation_decide).
-moduledoc "Recover a reserved system batch and submit exactly one typed durable Journal decision.".
-export([advance/2]).
-define(R,enterprise_group_system_mutation_repo).
-define(A,imboy_journal_enterprise_group_member_authority).
-define(T,msg_journal_route_enterprise).

%% No business HTTP success here; caller must complete projection, parent
%% publication, exact audit + idempotent response, then settle. Every retry
%% uses the SAME immutable operation id/intent and reserved parent token.
-spec advance(binary(),pos_integer()) -> {ok,map()} | {error,term()} | {rollback,term()}.
advance(Id,Timeout) ->
    case row(Id) of
        {ok,#{<<"state">>:= <<"reserved">>,<<"tenant">>:=T,<<"group_id">>:=G,
                <<"cutover_epoch">>:=E,<<"parent_token">>:=Token}} ->
            case group_parent_authority_logic:hold(T,G,E,Token,Timeout) of
                {ok,held,Rev} ->
                    case elib_pg:with_tx(fun(C)->must(?R:mark_held_tx(C,Id,Rev)) end) of
                        ok -> advance(Id,Timeout);
                        Error -> Error
                    end;
                _ -> {error,system_member_parent_pending}
            end;
        {ok,#{<<"state">>:= <<"held">>}=Row} ->
            case enterprise_group_system_mutation_reserve:intent(Row) of
                {ok,Intent}->decide(Id,Intent,Timeout);
                Error->Error
            end;
        {ok,#{<<"state">>:=State}=Row} when State=:=<<"decided">>;State=:=<<"projected">>;
                State=:=<<"published">>;State=:=<<"completed">>;State=:=<<"rejected">> ->
            {ok,Row};
        _ -> {error,system_member_intent_unavailable}
    end.

row(Id)->elib_pg:with_tx(fun(C)->?R:lock_tx(C,Id) end).

decide(Id,#{identity:=#{group_id:=G,epoch:=E}}=Intent,Timeout) ->
    %% Receipt lookup is mandatory before publishing/replaying after transport
    %% ambiguity, expiry or crash. Never generate a new operation.
    case ?T:enterprise_system_group_member_receipt(G,E,Intent,Timeout) of
        {ok,{ok,Result},_}->persist(Id,Intent,Result);
        {ok,missing,_}->case capability(Id,Intent) of
            {ok,Rev}->request_decision(Id,#{capability_revision=>Rev,intent=>Intent},Timeout);
            Error->Error
        end;
        _->{error,system_member_receipt_pending}
    end.

%% Publish only from committed held intent. Snapshot rereads that row inside
%% revision-guard reconciliation; never uses caller input as authority.
capability(Id,Intent)->
    case ?A:capability_binding(Intent) of
        {ok,Key,Digest}->
            Snapshot=fun(C)->snapshot(C,Id,Key,Digest) end,
            case elib_pg:with_tx(fun(C)->
                case ?R:lock_tx(C,Id) of
                    {ok,#{<<"state">>:= <<"held">>}} ->
                        %% Resolved old group/epoch capability can be replaced
                        %% only under the new durable held parent reservation.
                        case journal_revision_guard:verified_revision_tx(C,Key,Snapshot) of
                            {ok,Rev,Digest}->{ok,Rev};
                            {error,revision_fence_conflict}->
                                Rev=journal_revision_guard:prepare_tx(C,Key,Snapshot),
                                {ok,Rev};
                            E->must(E)
                        end;
                    _->throw({abort_tx,system_member_intent_unavailable})
                end
            end) of
                {ok,_}->elib_pg:with_tx(fun(C)->
                    case journal_revision_guard:verified_revision_tx(C,Key,Snapshot) of
                        {ok,R,Digest}->{ok,R};
                        _->throw({abort_tx,system_member_capability_pending})
                    end
                end);
                _->{error,system_member_capability_pending}
            end;
        E->E
    end.

snapshot(C,Id,Key,Digest)->
    case ?R:lock_tx(C,Id) of
        {ok,Row}->
            case enterprise_group_system_mutation_reserve:intent(Row) of
                {ok,Intent}->
                    case ?A:capability_binding(Intent) of
                        {ok,Key,Digest}->{ok,Digest};
                        _->{error,system_member_capability_conflict}
                    end;
                _->{error,system_member_capability_conflict}
            end;
        _->{error,system_member_capability_conflict}
    end.

request_decision(Id,#{intent:=Intent}=Command,Timeout) ->
    case ?T:enterprise_system_group_member_context(Command,Timeout) of
        {ok,{ok,duplicate,Result},_}->persist(Id,Intent,Result);
        {ok,{ok,Receipt,Events},_}->mutate(Id,Command,Receipt,Events,Timeout);
        {ok,{rejected,_},_}->mutate(Id,Command,undefined,[],Timeout);
        _->{error,system_member_context_pending}
    end.

mutate(Id,#{intent:=Intent}=Command,Receipt,Events,Timeout)->
    case ?T:mutate_enterprise_system_group_members(Command,Receipt,Events,Timeout) of
        {ok,{ok,Status,Result},_} when Status=:=committed;Status=:=duplicate;Status=:=rejected ->
            persist(Id,Intent,Result);
        _->{error,system_member_receipt_pending}
    end.

persist(Id,#{identity:=Identity},Result)->
    case result(Identity,Result) of
        {ok,Kind,Digest}->
            Bytes=term_to_binary(Result,[deterministic,{minor_version,2}]),
            elib_pg:with_tx(fun(C)->
                case ?R:lock_tx(C,Id) of
                    {ok,#{<<"state">>:= <<"held">>}} ->
                        ok=must(?R:record_decision_tx(C,Id,Kind,Digest,Bytes)),
                        ?R:lock_tx(C,Id);
                    {ok,#{<<"receipt_digest">>:=Digest,<<"receipt_bytes">>:=Bytes}=Row}->{ok,Row};
                    _->throw({abort_tx,system_member_receipt_conflict})
                end
            end);
        E->E
    end.

result(I,#{decision:=committed,receipt:=#{identity:=I,receipt_digest:=D}=R,receipt_digest:=D})->
    case hash(maps:remove(receipt_digest,R))=:=D of
        true->{ok,committed,D};false->{error,system_member_receipt_conflict}
    end;
result(I,#{decision:=rejected,identity:=I,receipt_digest:=D}=R)->
    case hash(maps:remove(receipt_digest,R))=:=D of
        true->{ok,rejected,D};false->{error,system_member_receipt_conflict}
    end;
result(_,_) -> {error,system_member_receipt_conflict}.
hash(X)->crypto:hash(sha256,term_to_binary(X,[deterministic,{minor_version,2}])).
must({error,R})->throw({abort_tx,R});
must(X)->X.
