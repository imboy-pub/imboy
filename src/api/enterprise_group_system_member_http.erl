-module(enterprise_group_system_member_http).
-moduledoc "Dispatch owned OA member mutations to durable typed authority; retain legacy unowned transaction.".
-export([dispatch/7]).
-spec dispatch(cowboy_req:req(),map(),pos_integer(),add|remove|roles,binary(),binary(),fun(()->term())) -> term().
dispatch(Req,Ctx,G,Kind,Key,Digest,Legacy) ->
    case classify(Ctx,G) of
        unowned -> Legacy();
        owned ->
            Alias=cowboy_req:header(<<"x-imboy-organization">>,Req),
            Params=enterprise_internal_request:params(Req),
            Input=case Kind of roles->roles(maps:get(<<"roles">>,Params,undefined));
                _->maps:get(<<"external_user_ids">>,Params,undefined) end,
            case signed_deadline(Req) of
                {ok,D}->reserve_reply(Req,Ctx#{request_deadline_ms=>D},Alias,G,Kind,Key,Digest,Input);
                _->error_reply(Req,security_gate_closed)
            end;
        {error,Code}->error_reply(Req,Code)
    end.

reserve_reply(Req,Ctx,Alias,G,Kind,Key,Digest,Input)->
    case enterprise_group_system_mutation_reserve:reserve(Ctx,Alias,G,Kind,Key,Digest,Input) of
                {ok,Id} when is_binary(Id),byte_size(Id)=:=16->
                    %% Bounded synchronous completion; background recovery owns
                    %% same exact pending operation if not yet visible.
                    Deadline=erlang:monotonic_time(millisecond)+3000,
                    respond(Req,drive(Id,Deadline));
                {ok,replay,#{response_code:=Code,response_body:=Body}}->
                    reply(Req,Code,Body,maps:from_list([enterprise_internal_idempotency:replay_header()]));
                {ok,pending}->error_reply(Req,idempotency_conflict);
                Other->respond(Req,Other)
    end.

%% The HMAC middleware already verified these exact wire bytes. Never extend
%% the original signature window when a background mutation is recovered.
signed_deadline(Req)->
    try
        case cowboy_req:header(<<"x-imboy-timestamp">>,Req) of
            Raw when is_binary(Raw) ->
                S=binary_to_integer(Raw),true=integer_to_binary(S)=:=Raw,
                {ok,(S+300)*1000};
            _ -> {error,security_gate_closed}
        end
    catch _:_->{error,security_gate_closed} end.

classify(Ctx,G) ->
    %% Classification is advisory only: ordinary legacy mutations still take
    %% canonical PG group-member fence. A cutover racing classification cannot
    %% be written via PG (existing DB fence), and owned reserve rechecks scope.
    case elib_pg:with_tx(fun(C)->
        case enterprise_group_logic:boundary_workspace_tx(C,Ctx,G) of
            {ok,_}->
                case elib_pg:query(C,<<"SELECT c.cutover_epoch, a.group_id AS activating FROM public.\"group\" g ",
                    "LEFT JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id ",
                    "LEFT JOIN public.msg_journal_c2g_activation_intent a ON a.group_id=g.id WHERE g.id=$1">>,[G]) of
                    {ok,[#{<<"cutover_epoch">>:=E}]} when is_integer(E),E>0->owned;
                    {ok,[#{<<"cutover_epoch">>:=null,<<"activating">>:=null}]}->unowned;
                    _->{error,security_gate_closed}
                end;
            {error,{Code,_}}->{error,Code}
        end
    end) of
        V when V=:=owned;V=:=unowned->V;
        {error,_}=E->E;
        _->{error,security_gate_closed}
    end.

roles(X) when is_list(X)->
    [case R of #{<<"external_user_id">>:=U,<<"role">>:=V}->#{external_user_id=>U,role=>V};_->R end||R<-X];
roles(X)->X.

drive(Id,Deadline) ->
    Left=Deadline-erlang:monotonic_time(millisecond),
    case Left>0 of
        false->{error,security_gate_closed};
        true->
            case enterprise_group_system_mutation_finalize:advance(Id,min(Left,1000)) of
                {error,system_member_projection_pending}->timer:sleep(min(Left,100)),drive(Id,Deadline);
                {ok,_}=Ok->Ok;
                E->E
            end
    end.
respond(Req,{ok,Body}) when is_binary(Body)->reply(Req,200,Body,#{});
respond(Req,{rollback,{business_error,Code}})->error_reply(Req,Code);
respond(Req,{rollback,Reason})->error_reply(Req,Reason);
respond(Req,{error,Reason})->error_reply(Req,Reason);
respond(Req,_)->error_reply(Req,security_gate_closed).

error_reply(Req,{abort_tx,R})->error_reply(Req,R);
error_reply(Req,{Code,_}) when is_binary(Code)->error_reply(Req,Code);
error_reply(Req,{identity_not_mapped,_})->error_reply(Req,identity_not_mapped);
error_reply(Req,digest_conflict)->error_reply(Req,idempotency_conflict);
error_reply(Req,Code) when Code=:=invalid_request;Code=:=idempotency_conflict;
    Code=:=resource_not_found;Code=:=identity_not_mapped;Code=:=security_gate_closed->
    error_reply(Req,atom_to_binary(Code,utf8));
error_reply(Req,Code) when is_binary(Code)->enterprise_internal_error:reply(Req,Code);
error_reply(Req,_)->enterprise_internal_error:reply(Req,<<"security_gate_closed">>).
reply(Req,Code,Body,Headers) when is_binary(Body),is_integer(Code),Code>=200,Code<300 ->
    cowboy_req:reply(Code,Headers#{<<"content-type">>=><<"application/json">>},Body,Req);
reply(Req,_,_,_)->error_reply(Req,security_gate_closed).
