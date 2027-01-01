-module(enterprise_group_system_mutation_reserve).
-moduledoc "Commit one authenticated whole-batch intent and matching parent reservation.".
-export([reserve/7, intent/1]).

-define(P, enterprise_group_system_mutation_prepare).
-define(R, enterprise_group_system_mutation_repo).
-define(I, enterprise_internal_idempotency).

%% Not an HTTP route yet: coordinator must dispatch by current owned fence
%% under the same group lock and run the state/recovery coordinator. Never
%% interpret not_owned as permission to bypass a pending activation.
-spec reserve(map(),binary(),pos_integer(),add|remove|roles,binary(),binary(),term()) ->
    {ok,binary()} | {ok,replay,map()} | {ok,pending} | {error,term()} | {rollback,term()}.
reserve(Ctx,Alias,G,Kind,Key,Digest,Input) ->
    case parse(Kind,Input) of
        {ok,Ordered} ->
            elib_pg:with_tx(fun(C)->
                case reserve_tx(C,Ctx,Alias,G,Kind,Key,Digest,Ordered) of
                    {error,Reason}->throw({abort_tx,Reason});
                    Result->Result
                end
            end);
        {error,Detail}->{error,{<<"invalid_request">>,Detail}}
    end.

parse(roles,Input)->enterprise_group_input:parse_roles_input(Input);
parse(Kind,Input) when Kind=:=add;Kind=:=remove->
    case enterprise_group_input:parse_member_list(Input) of
        {ok,Ids}->{ok,lists:usort(Ids)};
        E->E
    end;
parse(_,_) -> {error,invalid_request}.

reserve_tx(C,#{organization_id:=Org,source_id:=S}=Ctx,Alias,G,Kind,Key,Digest,Ordered)->
    try
        <<_:256>>=Raw=binary:decode_hex(Digest),
        ok=?I:serialize_tx(C,Ctx,Key),
        case ?R:pending_tx(C,Org,S,Key) of
            {ok,#{<<"operation_id">>:=Id,<<"request_digest">>:=Raw,<<"group_id">>:=G,
                    <<"mutation_kind">>:=Stored}} ->
                true=Stored=:=atom_to_binary(Kind,utf8),
                {ok,Id};
            {ok,missing}->
                case ?I:peek_member_tx(C,Ctx,type(Kind),Key,Digest) of
                    {ok,new}->reserve_new(C,Ctx,Alias,G,Kind,Key,Raw,Ordered);
                    Other->Other
                end;
            {ok,_}->{error,digest_conflict};
            E->E
        end
    catch
        throw:{abort_tx,Reason}->{error,Reason};
        _:_->{error,security_gate_closed}
    end.

reserve_new(C,#{organization_id:=Org,source_id:=S,credential_id:=Cred}=Ctx,Alias,G,Kind,Key,Raw,Ordered)->
    {ok,Ws}=must(enterprise_group_logic:boundary_workspace_tx(C,Ctx,G)),
    ok=must(enforce_boundary(C,Ctx,Kind,Ws)),
    ok=must(?P:lock_scope_tx(C,Org,Ws)),
    {ok,Tenant}=must(journal_revision_guard:tenant_opt()),
    {ok,Deadline}=must(?P:lock_principal_tx(C,Ctx,Alias,erlang:system_time(millisecond))),
    {ok,Targets,Uids,_Mapping}=must(?P:resolve_targets_tx(C,Org,S,Kind,Ordered)),
    Backfilled=case Kind of
        add -> must(admission_precheck(C,Ws,Uids));
        _ -> []
    end,
    {ok,#{<<"owner_uid">>:=Owner,<<"member_max">>:=Max,<<"cutover_epoch">>:=Epoch}}=
        must(?P:lock_group_tx(C,Ws,G)),
    %% Re-verify route boundary inside the scope lock; no stale classification.
    ok=must(enforce_boundary(C,Ctx,Kind,Ws)),
    %% Owner cannot be removed or assigned a role by integration system.
    case Kind=/=add andalso lists:member(Owner,Uids) of
        true->throw({abort_tx,invalid_request});
        false->ok
    end,
    {ok,Expected,ExpectedJson}=must(?P:expected_tx(C,G,Epoch,Uids)),
    ok=must(projection_preflight(C,G,Kind,Expected,Backfilled)),
    ok=must(member_precheck(C,G,Kind,Expected,Max)),
    {ok,Revs}=must(?P:revisions_tx(C,Org,Ws,Ctx,Alias,Uids)),
    CredKey=enterprise_credential_revision:key(integration_system,Cred),
    {CredKey,CredRev,<<1>>}=lists:keyfind(CredKey,1,Revs),
    Binding=enterprise_binding_revision:key(S,Alias),
    %% NEW only: exact live typed V68 and admitted member reader before
    %% any durable intent/parent reservation. Pending/replay paths retain
    %% their original identity and do not create another operation.
    ok=must(member_control_ready()),
    Id=crypto:strong_rand_bytes(16),
    Token= <<"enterprise-member:",(binary:encode_hex(Id,lowercase))/binary>>,
    Input=#{<<"max_active">>=>Max,<<"deadline_ms">>=>Deadline,<<"backfill">>=>Backfilled,<<"correlation_id">>=>maps:get(correlation_id,Ctx,null),
        <<"targets">>=>target_json(Kind,Targets),<<"external">>=>external_json(Kind,Ordered)},
    %% The parent reservation is committed in the same transaction. The
    %% reusable Journal capability is NOT published before this commit.
    ok=must(?R:reserve_tx(C,#{operation_id=>Id,organization_id=>Org,source_id=>S,credential_id=>Cred,
        credential_revision=>CredRev,binding_revision_key=>Binding,entitlement_revisions=>Revs,
        idempotency_key=>Key,request_digest=>Raw,group_id=>G,epoch=>Epoch,workspace_id=>Ws,tenant=>Tenant,
        kind=>Kind,owner_uid=>Owner,normalized_input=>Input,target_expectation=>ExpectedJson,
        entitlement_digest=>hash(Revs),parent_token=>Token,target_uids=>Uids})),
    {ok,_,<<"reserved">>}=must(group_parent_authority_intent_repo:reserve_tx(C,Tenant,G,Epoch,Token)),
    {ok,Id}.

%% Exact positive result only: failure, unsupported version, stale reader
%% or missing member marker all fail closed.
member_control_ready() ->
    Probe=#{<<"capability_probe">>=><<"member-control-v68">>},
    case msg_journal_route_enterprise:enterprise_system_group_member_context(Probe,5000) of
        {ok,<<"member-control-v68">>,_}->ok;
        _->{error,security_gate_closed}
    end.

%% Preserve existing stable boundary/input codes. A business rejection is
%% distinct from a DB/authority failure; no badmatch-driven 503 for a known
%% rejected batch and no mutation/reservation on such invalid inputs.
enforce_boundary(C,Ctx,Kind,Ws)->
    case enterprise_internal_boundary:enforce(C,Ctx,route(Kind),Ws) of
        ok->ok;
        {error,Code}->{error,{enterprise_internal_boundary:error_code(Code),resource_attribution}}
    end.

admission_precheck(C,Ws,Uids)->
    case group_member_admission_ds:evaluate_batch_tx(C,Ws,undefined,Uids,#{scope=>internal}) of
        {ok,#{rejected:=[],will_join_workspace:=Ids}} when is_list(Ids)->Ids;
        {ok,#{rejected:=Rejected}} when is_list(Rejected),Rejected=/=[]->
            {error,{<<"invalid_request">>,{batch_member_rejected,Rejected}}};
        {error,_}=Err->enterprise_group_admission:error_result(Err);
        _->{error,security_gate_closed}
    end.

member_precheck(C,G,add,Expected,Max)->
    %% PG precheck under group lock preserves historical capacity 400 before
    %% durable reservation. J still independently checks exact authoritative
    %% roster at apply, so a projection gap cannot falsely grant capacity.
    New=length([U||{U,V}<-maps:to_list(Expected),V=:=absent orelse element_or_revoked(V)]),
    case elib_pg:query(C,<<"SELECT count(*)::int AS n FROM public.group_member WHERE group_id=$1 ",
        "AND status=1 AND public.fn_msg_journal_c2g_current_member(group_id,user_id)">>,[G]) of
        {ok,[#{<<"n">>:=Count}]} when is_integer(Count),Count+New=<Max->ok;
        {ok,[#{<<"n">>:=Count}]} when is_integer(Count)->{error,{<<"invalid_request">>,group_capacity_reached}};
        _->{error,security_gate_closed}
    end;
member_precheck(_,_,roles,Expected,_)->
    case lists:all(fun({active,_,_})->true;(_)->false end,maps:values(Expected)) of
        true->ok;
        false->{error,{<<"invalid_request">>,not_member}}
    end;
member_precheck(_,_,remove,_,_)->ok.
element_or_revoked({revoked,_})->true;
element_or_revoked(_)->false.

%% Do not admit a Journal mutation whose PG projection is already known
%% impossible in the current reader/projection version. Legacy inactive rows
%% and older human revocations without a proven closed PG history boundary
%% remain explicitly unavailable, never commit then strand an exclusive receipt.
projection_preflight(C,G,add,Expected,Backfilled) ->
    try
        lists:foreach(fun(U)->
            case maps:get(U,Expected) of
                absent -> ok;
                {revoked,_}->ok;
                _->throw(system_member_noop_backfill_invariant)
            end
        end,Backfilled),
        maps:foreach(fun(U,Status)->
            case Status of
                absent ->
                    case elib_pg:query(C,<<"SELECT 1 FROM public.group_member WHERE group_id=$1 AND user_id=$2">>,[G,U]) of
                        {ok,[]}->ok;
                        _->throw(legacy_member_reactivation_unverified)
                    end;
                {revoked,_}->
                    case elib_pg:query(C,<<"SELECT 1 FROM public.group_member_generation WHERE group_id=$1 AND user_id=$2 AND end_seq IS NULL">>,[G,U]) of
                        {ok,[]}->ok;
                        _->throw(legacy_member_history_boundary_unverified)
                    end;
                _->ok
            end
        end,Expected),
        ok
    catch throw:Reason->{error,Reason} end;
projection_preflight(_,_,_,_,_)->ok.

%% Construct typed Journal request from the exact committed, HELD row.
%% JSON fields explicitly decode known symbols; no dynamic atoms.
-spec intent(map()) -> {ok,map()} | {error,term()}.
intent(#{<<"state">>:= State,<<"operation_id">>:=Id,<<"organization_id">>:=Org,
    <<"source_id">>:=S,<<"group_id">>:=G,<<"cutover_epoch">>:=E,<<"request_digest">>:=D,
    <<"parent_revision">>:=PR,<<"parent_token">>:=Token,<<"mutation_kind">>:=K,
    <<"credential_id">>:=Cred,<<"credential_revision">>:=CR,<<"binding_revision_key">>:=BK,
    <<"workspace_id">>:=Ws,<<"tenant">>:=T,<<"entitlement_digest">>:=ED,
    <<"owner_uid">>:=Owner,<<"normalized_input">>:=InputBin,<<"target_expectation">>:=ExpectedBin,
    <<"entitlement_revisions">>:=RevsBin}) when State=:=<<"held">>;State=:=<<"decided">>;State=:=<<"projected">>;
        State=:=<<"published">>;State=:=<<"completed">>;State=:=<<"rejected">> ->
    try
        Kind=kind(K),
        #{<<"max_active">>:=Max,<<"deadline_ms">>:=Deadline,<<"targets">>:=RawTargets}=
            jsone:decode(InputBin),
        Targets=targets(Kind,require_list(RawTargets)),
        Expected=maps:from_list([expected(X)||X<-require_list(jsone:decode(ExpectedBin))]),
        Revs=lists:sort([revision(X)||X<-require_list(jsone:decode(RevsBin))]),
        true=hash(Revs)=:=ED,
        {ok,#{identity=>#{tenant=>T,organization_id=>Org,source_id=>S,group_id=>G,epoch=>E,
            operation_id=>Id,request_digest=>D,parent_revision=>PR,parent_token_digest=>crypto:hash(sha256,Token),
            operation=>Kind,credential_epoch=>CR,credential_id=>Cred,binding_revision_key=>BK,
            workspace_id=>Ws,entitlement_digest=>ED},
            owner_uid=>Owner,targets=>Targets,expected=>Expected,max_active=>Max,deadline_ms=>Deadline,
            parent_token=>Token,revisions=>Revs}}
    catch _:_->{error,invalid_system_member_intent} end;
intent(_) -> {error,invalid_system_member_intent}.

%% A persisted array cannot be interpreted as a scalar, null or object.
-spec require_list(term()) -> list().
require_list(X) when is_list(X)->X;
require_list(X)->erlang:error({bad_generator,X}).

expected(#{<<"user_id">>:=U,<<"status">>:= <<"absent">>})->{U,absent};
expected(#{<<"user_id">>:=U,<<"status">>:= <<"active">>,<<"version">>:=V,<<"rank">>:=R})->{U,{active,V,R}};
expected(#{<<"user_id">>:=U,<<"status">>:= <<"revoked">>,<<"version">>:=V})->{U,{revoked,V}}.
revision(#{<<"key">>:=K,<<"revision">>:=R,<<"value_hex">>:=V})->{K,R,binary:decode_hex(V)}.
targets(roles,X)->[parse_role_target(T)||T<-X];
targets(K,X) when K=:=add;K=:=remove->X.
parse_role_target([U,R])->{U,R}.
target_json(roles,X)->[[U,R]||{U,R}<-X];
target_json(_,X)->X.
external_json(roles,X)->[[U,R]||{U,R}<-X];
external_json(_,X)->X.
kind(<<"add">>)->add;
kind(<<"remove">>)->remove;
kind(<<"roles">>)->roles.
route(add)-><<"INT-05">>;
route(remove)-><<"INT-06">>;
route(roles)-><<"INT-20">>.
type(roles)-><<"group_member_roles">>;
type(_)-><<"group_members">>.
hash(X)->crypto:hash(sha256,term_to_binary(X,[deterministic,{minor_version,2}])).
must({error,R})->throw({abort_tx,R});
must(X)->X.
