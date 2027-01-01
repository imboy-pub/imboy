-module(enterprise_group_system_mutation_projector).
-moduledoc "Project one canonical system member batch and ordered control receipt on the dedicated role connection.".
-export([project/4]).
-define(CODEC, imboy_journal_enterprise_group_member_event).

-spec project(pid(),binary(),pos_integer(),map()) -> ok.
project(C,P,S,#{event_type:= <<"group.member.system.batch.v1">>}=Event) ->
    {module,?CODEC}=code:ensure_loaded(?CODEC),
    case ?CODEC:decode_first(P,S,Event) of
        {ok,Receipt}->project_batch(C,Receipt);
        _->abort(invalid_system_member_batch)
    end;
project(C,P,S,#{event_type:= <<"group.member.system.item.v1">>,payload:=Payload}=Event)
    when is_binary(Payload), byte_size(Payload)=<1048576 ->
    {module,?CODEC}=code:ensure_loaded(?CODEC),
    try
        <<131,Tag,_/binary>>=Payload,true=Tag=/=80,
        {#{operation_id:=Op},Digest,_,_}=binary_to_term(Payload,[safe]),
        {ok,[#{<<"receipt">>:=Bytes}]}=elib_pg:query(C,
            <<"SELECT public.fn_egsm_projected_receipt($1,$2) AS receipt">>,[Op,Digest]),
        #{decision:=committed,receipt:=Receipt,receipt_digest:=Digest}=safe_term(Bytes),
        case ?CODEC:verify_followup(P,S,Event,Receipt) of
            ok->ok;
            {error,_}=Failure->erlang:error({badmatch,Failure})
        end
    catch
        Class:_ ->
            logger:warning("Enterprise group member followup projection failed class=~p", [Class]),
            abort(invalid_system_member_followup)
    end;
project(_,_,_,_)->abort(invalid_system_member_control).

project_batch(C,#{identity:=I,effects:=Effects,coordinates:=Coords,group_position:=Pos,
    receipt_digest:=Digest}=Receipt)->
    #{operation_id:=Op,group_id:=G,epoch:=E,organization_id:=Org,workspace_id:=Ws,source_id:=Src}=I,
    project_verified(C,I,Effects,Coords,Pos,Digest,Receipt,Op,G,E,Org,Ws,Src).

%% No generic runtime role grant: caller is existing role-specific projector
%% transaction selected by event family. SQL helper compares committed intent
%% and exact actor-free identity; owner constraint read from persisted row.
project_verified(C,I,Effects,Coords,Pos,Digest,Receipt,Op,G,E,Org,Ws,Src)->
    #{tenant:=Tenant,parent_revision:=PR,parent_token_digest:=TokenDigest,credential_id:=Cred,
        credential_epoch:=CR,binding_revision_key:=BK,request_digest:=ReqDigest,
        entitlement_digest:=EntDigest,operation:=Kind}=I,
    {ok,{dedicated,Tenant}}=application:get_env(imboy,journal_lease_tenant),
    Bytes=term_to_binary(#{decision=>committed,receipt=>Receipt,receipt_digest=>Digest},
        [deterministic,{minor_version,2}]),
    Sql= <<"SELECT public.fn_egsm_lock_projection($1,$2,$3,$4,$5,$6,$7,$8,$9,$10,$11,$12,$13,$14,$15,$16,$17)::text AS lock_info">>,
    case elib_pg:query(C,Sql,[Op,Digest,Bytes,G,E,Org,Ws,Src,PR,TokenDigest,Cred,CR,BK,ReqDigest,EntDigest,Tenant,atom_to_binary(Kind,utf8)]) of
        {ok,[#{<<"lock_info">>:=Raw}]} when is_binary(Raw)->
            case jsone:decode(Raw) of
                #{<<"replay">>:=true,<<"backfill">>:=[]}->ok;
                #{<<"replay">>:=false,<<"backfill">>:=Backfill}->
                    %% Each exact missing target gets a genuine canonical Ra
                    %% revision prepare AND post-commit reconcile. The SQL
                    %% helper carries per-row GUC only after successful prepare.
                    lists:foreach(fun(U)->backfill(C,Op,Digest,Ws,U) end,Backfill),
                    EffectJson=effect_json(Effects,Coords),
                    must_true(C,<<"SELECT public.fn_egsm_apply_projection($1,$2,$3::jsonb,$4) AS applied">>,
                        [Op,Digest,jsone:encode(EffectJson),Pos]),
                    elib_pg:after_commit(C,{system_member_projection,Op},fun()->
                        %% Shared existing cache refresh once per changed target.
                        lists:foreach(fun
                            (#{kind:=K,uid:=Uid}) when K=:=admit;K=:=rejoin->_=group_ds:join(Uid,G),ok;
                            (#{kind:=revoke,uid:=Uid})->_=group_ds:leave(Uid,G),ok;
                            (_)->ok
                        end,Effects),ok
                    end);
                _->abort(invalid_system_member_projection_lock)
            end;
        _->abort(system_member_projection_lock_unavailable)
    end.

backfill(C,Op,Digest,Ws,U) ->
    Key= <<"workspace-member:",(integer_to_binary(Ws))/binary,$:,(integer_to_binary(U))/binary>>,
    Snapshot=fun(Conn)->
        case elib_pg:query(Conn,<<"SELECT public.fn_egsm_workspace_revision_snapshot($1,$2) AS value">>,[Op,U]) of
            {ok,[#{<<"value">>:=V}]} when V=:=<<0>>;V=:=<<1>>->{ok,V};
            _->{error,system_member_workspace_revision_unavailable}
        end
    end,
    Rev=journal_revision_guard:prepare_tx(C,Key,Snapshot),
    must_true(C,<<"SELECT public.fn_egsm_backfill_projection($1,$2,$3,$4) AS applied">>,[Op,Digest,U,Rev]).

effect_json(Effects,Coords)->
    ByOrdinal=maps:from_list([{maps:get(ordinal,C),C}||C<-Coords]),
    [effect(E,ByOrdinal)||E<-Effects].
effect(#{uid:=U,ordinal:=O,kind:=K,before:=Before,'after':=After,changed:=Changed},Cs)->
    Base=#{<<"uid">>=>U,<<"ordinal">>=>O,<<"kind">>=>atom_to_binary(K,utf8),
        <<"before">>=>state(Before),<<"after">>=>state(After),<<"changed">>=>Changed},
    case Changed of
        true ->
            #{seq:=S,event_id:=Id}=maps:get(O,Cs),
            Full=Base#{<<"seq">>=>S,<<"event_id">>=>Id},
            case K of admit->Full#{<<"member_id">>=>elib_tsid:generate(group_member)};_->Full end;
        false -> Base
    end.
state(absent)->[<<"absent">>];
state({revoked,V})->[<<"revoked">>,V];
state({active,V,R})->[<<"active">>,V,R].

safe_term(Bytes) when is_binary(Bytes),byte_size(Bytes)=<1048576->
    <<131,Tag,_/binary>>=Bytes,true=Tag=/=80,binary_to_term(Bytes,[safe]).
must_true(C,Sql,Args)->
    case elib_pg:query(C,Sql,Args) of
        {ok,[#{<<"applied">>:=true}]}->ok;
        _->abort(system_member_projection_mismatch)
    end.
-spec abort(term()) -> no_return().
abort(Reason)->elib_pg:abort({rollback,Reason}).
