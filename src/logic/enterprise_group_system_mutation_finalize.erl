-module(enterprise_group_system_mutation_finalize).
-moduledoc "Finish projected system group mutation with exact parent publication, audit, response and settlement.".
-export([advance/2, recover_page/2]).
-define(R,enterprise_group_system_mutation_repo).
-define(I,enterprise_internal_idempotency).
-define(T,msg_journal_route_enterprise).
-spec advance(binary(),pos_integer()) -> {ok,binary()} | {error,term()} | {rollback,term()}.
advance(Id,Timeout) ->
    case enterprise_group_system_mutation_decide:advance(Id,Timeout) of
        {ok,#{<<"state">>:= <<"decided">>,<<"decision">>:= <<"committed">>}=Row}->
            case no_op(Row) of
                true->case project_noop(Row) of ok->advance(Id,Timeout);E->E end;
                false->{error,system_member_projection_pending}
            end;
        {ok,#{<<"state">>:= <<"decided">>,<<"decision">>:= <<"rejected">>}=Row}->
            case publish(Row,Timeout) of ok->advance(Id,Timeout);E->E end;
        {ok,#{<<"state">>:= <<"projected">>}=Row}->
            case publish(Row,Timeout) of ok->advance(Id,Timeout);E->E end;
        {ok,#{<<"state">>:= <<"published">>}=Row}->
            case complete(Row) of ok->advance(Id,Timeout);E->E end;
        {ok,#{<<"state">>:=State}=Row} when State=:=<<"completed">>;State=:=<<"rejected">>->
            case settle(Row,Timeout) of ok->terminal(Row);E->E end;
        E->E
    end.

no_op(Row)->
    case receipt(Row) of
        #{decision:=committed,receipt:=#{effects:=Effects,coordinates:=[]}} ->
            lists:all(fun(#{changed:=false})->true;(_)->false end,Effects);
        _->false
    end.

project_noop(#{<<"operation_id">>:=Id,<<"group_id">>:=G,<<"normalized_input">>:=Input,
        <<"receipt_digest">>:=D})->
    case jsone:decode(Input) of
        #{<<"backfill">>:=[]} ->
            elib_pg:with_tx(fun(C)->
                case ?R:lock_tx(C,Id) of
                    {ok,#{<<"state">>:= <<"decided">>}=Row}->
                        true=no_op(Row),
                        {ok,[#{<<"member_count">>:=Count}]}=elib_pg:query(C,
                            <<"SELECT member_count FROM public.\"group\" WHERE id=$1 FOR UPDATE">>,[G]),
                        must(?R:mark_projected_tx(C,Id,D,#{<<"member_count">>=>Count,
                            <<"backfilled_workspace_members">>=>0}));
                    {ok,#{<<"state">>:= <<"projected">>}}->ok;
                    _->throw({abort_tx,system_member_projection_pending})
                end
            end);
        _->{error,system_member_noop_backfill_invariant}
    end.

publish(#{<<"operation_id">>:=Id,<<"group_id">>:=G,<<"cutover_epoch">>:=E,
    <<"tenant">>:=Tenant,<<"parent_revision">>:=R,<<"parent_token">>:=Token,
    <<"receipt_digest">>:=D},Timeout) ->
    case group_parent_authority_intent_repo:pending_snapshot(G,E,R,Token) of
        {ok,published}->confirm_publication(Id,Tenant,G,E,Token,D,Timeout);
        {ok,{Tenant,G,E,R,Token,Grants}}->
            case msg_journal_route_group_write:publish_group_parent_authority(Tenant,G,E,R,Token,Grants,Timeout) of
                {ok,ok,_}->case group_parent_authority_intent_repo:mark_published(G,E,R,Token) of
                    ok->confirm_publication(Id,Tenant,G,E,Token,D,Timeout);
                    _->{error,system_member_parent_pending}
                end;
                _->{error,system_member_parent_pending}
            end;
        _ ->
            %% No ready snapshot yet: only a committed projection or an
            %% authoritative rejection can stage an actual current parent snapshot.
            case elib_pg:with_tx(fun(C)->
                case ?R:lock_tx(C,Id) of
                    {ok,#{<<"state">>:= <<"projected">>}}->
                        must(group_parent_authority_logic:stage_workspace_tx(C,G,E,R,Token));
                    {ok,#{<<"state">>:= <<"decided">>,<<"decision">>:= <<"rejected">>}}->
                        must(group_parent_authority_logic:stage_workspace_tx(C,G,E,R,Token));
                    _->throw({abort_tx,system_member_parent_pending})
                end
            end) of
                ok->case group_parent_authority_intent_repo:pending_snapshot(G,E,R,Token) of
                    {ok,{Tenant,G,E,R,Token,_}}->publish(#{<<"operation_id">>=>Id,<<"group_id">>=>G,
                        <<"cutover_epoch">>=>E,<<"tenant">>=>Tenant,<<"parent_revision">>=>R,
                        <<"parent_token">>=>Token,<<"receipt_digest">>=>D},Timeout);
                    _->{error,system_member_parent_pending}
                end;
                _->{error,system_member_parent_pending}
            end
    end.

confirm_publication(Id,_Tenant,_G,_E,_Token,D,Timeout)->
    case elib_pg:with_tx(fun(C)->?R:lock_tx(C,Id) end) of
        {ok,Row}->
            {ok,Intent}=enterprise_group_system_mutation_reserve:intent(Row),
            case ?T:enterprise_system_group_member_publication(Intent,D,Timeout) of
                {ok,true,_}->elib_pg:with_tx(fun(C)->must(?R:mark_published_tx(C,Id,D)) end);
                _->{error,system_member_parent_pending}
            end;
        _->{error,system_member_parent_pending}
    end.

complete(#{<<"operation_id">>:=Id,<<"decision">>:= <<"rejected">>})->
    elib_pg:with_tx(fun(C)->must(?R:reject_tx(C,Id)) end);
complete(#{<<"operation_id">>:=Id,<<"decision">>:= <<"committed">>}=Row)->
    Ctx=ctx(Row), Key=maps:get(<<"idempotency_key">>,Row),
    Type=resource_type(Row), Digest=binary:encode_hex(maps:get(<<"request_digest">>,Row),lowercase),
    G=maps:get(<<"group_id">>,Row),
    elib_pg:with_tx(fun(C)->
        %% Lock order matches the generic idempotency entry.
        ok=?I:serialize_tx(C,Ctx,Key),
        case ?R:lock_tx(C,Id) of
            {ok,#{<<"state">>:= <<"published">>}=Current}->
                case ?I:begin_member_completion_tx(C,Ctx,Type,Key,Digest,Id) of
                    {ok,inserted}->
                        Result=result(Current),
                        ok=must(audit(C,Ctx,G,Current,Result)),
                        ok=emit(C,Ctx,G,Current,Result),
                        Body=jsone:encode(Result),
                        ok=?I:must_complete_tx(C,Ctx,Type,Key,G,200,Body),
                        must(?R:complete_tx(C,Id,crypto:hash(sha256,Body)));
                    _->throw({abort_tx,system_member_receipt_completion_pending})
                end;
            {ok,#{<<"state">>:= <<"completed">>}}->ok;
            _->throw({abort_tx,system_member_receipt_completion_pending})
        end
    end).

settle(#{<<"operation_id">>:=Id,<<"settled_at">>:=Settled,
         <<"receipt_digest">>:=D,<<"parent_token">>:=Token}=Row,Timeout)->
    case Settled of
        null->
            {ok,Intent}=enterprise_group_system_mutation_reserve:intent(Row),
            case ?T:settle_enterprise_system_group_member_receipt(Intent,D,Token,Timeout) of
                {ok,ok,_}->elib_pg:with_tx(fun(C)->must(?R:mark_settled_tx(C,Id,D)) end);
                _->{error,system_member_settlement_pending}
            end;
        _->ok
    end.

terminal(#{<<"state">>:= <<"rejected">>}=Row)->
    case receipt(Row) of
        #{decision:=rejected,reason:=system_member_entitlement_stale}->{error,security_gate_closed};
        #{decision:=rejected,reason:=_}->{error,invalid_request};
        _->{error,system_member_receipt_conflict}
    end;
terminal(#{<<"state">>:= <<"completed">>,<<"response_digest">>:=D}=Row)->
    Body=jsone:encode(result(Row)),
    case crypto:hash(sha256,Body)=:=D of
        true->{ok,Body};
        false->{error,system_member_response_conflict}
    end.

ctx(#{<<"organization_id">>:=O,<<"source_id">>:=S,<<"credential_id">>:=C,
        <<"normalized_input">>:=Input})->
    M=decode_map(Input),#{authentication=>hmac,source_kind=>integration_system,source_id=>S,
        integration_system_id=>S,organization_id=>O,credential_id=>C,principal_user_id=>null,
        correlation_id=>maps:get(<<"correlation_id">>,M,null)}.

receipt(#{<<"receipt_bytes">>:=Bytes}) when is_binary(Bytes),byte_size(Bytes)=<1048576->
    {module,imboy_journal_enterprise_group_member_event}=code:ensure_loaded(imboy_journal_enterprise_group_member_event),
    <<131,T,_/binary>>=Bytes,true=T=/=80,binary_to_term(Bytes,[safe]).

resource_type(#{<<"mutation_kind">>:= <<"roles">>})-><<"group_member_roles">>;
resource_type(_)-><<"group_members">>.

result(#{<<"mutation_kind">>:=Kind,<<"group_id">>:=G,
        <<"projection_summary">>:=SummaryBin,<<"normalized_input">>:=InputBin}=Row)->
    #{decision:=committed,receipt:=#{effects:=Effects}}=receipt(Row),
    Changed=length([E||#{changed:=true}=E<-Effects]),Same=length(Effects)-Changed,
    Input=decode_map(InputBin),Summary=decode_map(SummaryBin),
    Base=#{<<"group_id">>=>G},
    case Kind of
        <<"add">>->Base#{<<"member_count">>=>maps:get(<<"member_count">>,Summary),
            <<"added">>=>Changed,<<"already_member">>=>Same,
            <<"backfilled_workspace_members">>=>maps:get(<<"backfilled_workspace_members">>,Summary)};
        <<"remove">>->Base#{<<"member_count">>=>maps:get(<<"member_count">>,Summary),
            <<"removed">>=>Changed,<<"already_absent">>=>Same};
        <<"roles">>->Base#{<<"updated">>=>Changed,<<"unchanged">>=>Same,
            <<"members">>=>lists:zipwith(fun role_response/2,maps:get(<<"external">>,Input),Effects)}
    end.
role_response([Ext,Role],#{uid:=Uid,before:={active,_,OldRank}})->
    #{<<"external_user_id">>=>Ext,<<"user_id">>=>Uid,<<"role">>=>Role,<<"previous_role">>=>db_role(OldRank)}.
db_role(4)->5;
db_role(5)->4;
db_role(R)->R.

audit(C,Ctx,G,#{<<"mutation_kind">>:=Kind},Result)->
    {Action,Keys}=case Kind of
        <<"add">>->{<<"group.members.added">>,[<<"added">>,<<"already_member">>]};
        <<"remove">>->{<<"group.members.removed">>,[<<"removed">>,<<"already_absent">>]};
        <<"roles">>->{<<"group.member_roles.set">>,[<<"updated">>,<<"unchanged">>]}
    end,
    Detail=maps:merge(maps:with(Keys,Result),#{<<"correlation_id">>=>maps:get(correlation_id,Ctx,null)}),
    case enterprise_audit_event_repo:append_tx(C,maps:get(organization_id,Ctx),#{
        resource_type=><<"group">>,resource_id=>G,action=>Action,actor_user_id=>null,
        actor_role=>enterprise_internal_auth:audit_actor_role(Ctx),
        detail=>maps:merge(Detail,enterprise_internal_auth:audit_detail(Ctx))}) of
        {ok,_}->ok;E->E
    end.

emit(C,Ctx,G,#{<<"operation_id">>:=Id},Result)->
    case maps:get(<<"added">>,Result,0)+maps:get(<<"removed">>,Result,0)>0 of
        true->
            _=enterprise_webhook_logic:emit_event_tx(C,Ctx,<<"group.member.changed">>,
                #{resource_type=><<"enterprise_group">>,resource_id=>G,
                  event_id=><<"egsm:",(binary:encode_hex(Id,lowercase))/binary>>}),ok;
        false->ok
    end.

-spec recover_page(binary(),pos_integer()) -> {ok,binary(),list()} | {error,term()}.
recover_page(Cursor,Timeout)->
    case ?R:recovery_page(Cursor,16,Timeout) of
        {ok,[]}->{ok,<<>>,[]};
        {ok,[First|Rest]}->
            Ids=[maps:get(<<"operation_id">>,First)|[maps:get(<<"operation_id">>,Row)||Row<-Rest]],
            Outcomes=[{Id,advance(Id,Timeout)}||Id<-Ids],
            {ok,lists:last(Ids),Outcomes};
        E->E
    end.
%% Persisted JSON is authoritative only after its expected object shape.
%% Preserve the old maps:get badmap failure instead of treating invalid input as empty.
-spec decode_map(binary()) -> map().
decode_map(Bytes)->
    case jsone:decode(Bytes) of
        M when is_map(M)->M;
        Other->erlang:error({badmap,Other})
    end.
must({error,R})->throw({abort_tx,R});
must(X)->X.
