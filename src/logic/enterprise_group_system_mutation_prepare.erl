-module(enterprise_group_system_mutation_prepare).
-moduledoc "Acquire OA member-batch authority locks and capture a canonical revision vector.".
-export([lock_scope_tx/3, lock_group_tx/3, lock_principal_tx/4, resolve_targets_tx/5, expected_tx/4, revisions_tx/6]).

%% All helpers must run inside the same READ COMMITTED transaction that
%% commits the durable reservation; returning an error requires caller rollback.
%% Canonical scope locks first, NOWAIT for potentially inverted account/credential locks.
-spec lock_scope_tx(pid(), pos_integer(), pos_integer()) ->
    ok | {error,term()}.
lock_scope_tx(C,Org,Ws) ->
    case one(C, <<"SELECT id FROM public.organization WHERE id=$1 AND status='active' FOR SHARE NOWAIT">>,[Org]) of
        {ok,_} ->
            case one(C, <<"SELECT id FROM public.workspace WHERE id=$1 AND organization_id=$2 AND status='active' FOR UPDATE NOWAIT">>,[Ws,Org]) of
                {ok,_} -> ok;
                E -> E
            end;
        E -> E
    end.

-spec lock_group_tx(pid(),pos_integer(),pos_integer()) -> {ok,map()} | {error,term()}.
lock_group_tx(C,Ws,G) ->
    %% Match the existing channel-before-group ordering; NOWAIT makes
    %% contention explicit and forces rollback rather than lock inversion.
    case elib_pg:query(C,<<"LOCK TABLE public.channel IN ROW EXCLUSIVE MODE NOWAIT">>,[]) of
        {ok,_}->lock_group_bound(C,Ws,G);
        _->{error,security_gate_closed}
    end.

lock_group_bound(C,Ws,G) ->
    case one(C, <<"SELECT id,owner_uid,member_max FROM public.\"group\" WHERE id=$1 AND workspace_id=$2 AND scope='workspace' AND status=1 FOR UPDATE NOWAIT">>,[G,Ws]) of
        {ok,Row} ->
            case elib_pg:query(C, <<"SELECT cutover_epoch FROM public.msg_journal_c2g_cutover WHERE group_id=$1">>, [G]) of
                {ok,[#{<<"cutover_epoch">>:=Epoch}]} when Epoch>0 ->
                    case elib_pg:query(C, <<"SELECT 1 FROM public.channel WHERE discussion_group_id=$1">>,[G]) of
                        {ok,[]} -> {ok,Row#{<<"cutover_epoch">>=>Epoch}};
                        _ -> {error,security_gate_closed}
                    end;
                {ok,[]} -> {error,not_owned}; %% Caller must NOT treat this as permission to bypass pending activation.
                _ -> {error,security_gate_closed}
            end;
        E -> E
    end.

-spec lock_principal_tx(pid(), map(), binary(), integer()) -> {ok,integer()} | {error,term()}.
lock_principal_tx(C,#{authentication:=hmac,source_kind:=integration_system,source_id:=Source,
    credential_id:=Credential,organization_id:=Org,request_deadline_ms:=ReqDeadline},External,Now)
    when is_binary(External),byte_size(External)>0,is_integer(Now),Now>0,is_integer(ReqDeadline),ReqDeadline>Now ->
    %% Bind this credential to precisely the authenticated integration source.
    %% No secret or hash from access-key storage is selected.
    case one(C,<<"SELECT id FROM public.enterprise_integration_system WHERE id=$1 AND status='active' FOR SHARE NOWAIT">>,[Source]) of
        {ok,_} ->
            case one(C,<<"SELECT CASE WHEN expires_at IS NULL THEN least($3::bigint+300000,$4::bigint) ELSE least($3::bigint+300000,$4::bigint,(extract(epoch FROM expires_at)*1000)::bigint) END AS deadline_ms FROM public.enterprise_integration_access_key WHERE id=$1 AND integration_system_id=$2 AND status='active' AND (expires_at IS NULL OR expires_at>clock_timestamp()) FOR SHARE NOWAIT">>,[Credential,Source,Now,ReqDeadline]) of
                {ok,#{<<"deadline_ms">>:=Deadline}} when Deadline>Now ->
                    case one(C,<<"SELECT organization_id FROM public.enterprise_integration_org_binding WHERE system_id=$1 AND external_organization_id=$2 AND organization_id=$3 FOR SHARE NOWAIT">>,[Source,External,Org]) of
                        {ok,_} -> {ok,Deadline};
                        E -> E
                    end;
                _ -> {error,security_gate_closed}
            end;
        E -> E
    end;
lock_principal_tx(_,_,_,_) -> {error,security_gate_closed}.

-spec resolve_targets_tx(pid(),pos_integer(),pos_integer(),add|remove|roles,list()) ->
    {ok,list(),list(),map()} | {error,term()}.
resolve_targets_tx(C,Org,Source,Kind,Ordered) ->
    ExternalIds=case Kind of roles->[X||{X,_}<-Ordered]; _->Ordered end,
    Unique=lists:usort(ExternalIds),
    case enterprise_external_identity_repo:resolve_system_tx(C,Org,Source,Unique) of
        {ok,Rows} ->
            %% Detect unexpected duplicates rather than choosing arbitrary mapping.
            M=maps:from_list([{Ext,U}||#{<<"external_user_id">>:=Ext,<<"user_id">>:=U}<-Rows,
                is_integer(U),U>0]),
            case map_size(M)=:=length(Rows) andalso lists:sort(maps:keys(M))=:=Unique of
                true ->
                    Targets=case Kind of roles->[{maps:get(X,M),rank(R)}||{X,R}<-Ordered];_->[maps:get(X,M)||X<-Ordered] end,
                    Uids=lists:usort(maps:values(M)),
                    case lock_accounts(C,Uids) of ok->{ok,Targets,Uids,M}; E->E end;
                false -> {error,{identity_not_mapped,[X||X<-Unique,not maps:is_key(X,M)]}}
            end;
        _ -> {error,security_gate_closed}
    end.

rank(1)->1;
rank(2)->2;
rank(3)->3;
rank(5)->4.

existing_rank(4)->5;
existing_rank(R)->rank(R).

lock_accounts(_,[]) -> ok;
lock_accounts(C,[U|Rest]) ->
    case one(C,<<"SELECT id FROM public.\"user\" WHERE id=$1 FOR SHARE NOWAIT">>,[U]) of
        {ok,_}->lock_accounts(C,Rest);
        E->E
    end.

%% Capture each target's retained generation from projected current facts.
%% Group/parent authority must be held before this snapshot is published.
%% A legacy inactive physical row outside the cutover baseline is *not*
%% evidence of a revoked Journal generation; leave it absent for Ra to
%% compare, and require the projector to handle/reject that historical row.
-spec expected_tx(pid(),pos_integer(),pos_integer(),[pos_integer()]) ->
    {ok,map(),[map()]} | {error,term()}.
expected_tx(C,G,E,Uids) ->
    try
        Pairs=[{U,expected_one(C,G,E,U)}||U<-lists:usort(Uids)],
        {ok,maps:from_list(Pairs),[expected_json(U,V)||{U,V}<-Pairs]}
    catch
        Class:_ ->
            logger:warning("Enterprise group member generation snapshot failed class=~p", [Class]),
            {error,security_gate_closed}
    end.

expected_one(C,G,E,U) ->
    Sql = <<"SELECT gm.status,gm.role,COALESCE(rv.v,0) AS revoked_version,COALESCE(rj.v,0) AS rejoin_version ",
        "FROM public.msg_journal_c2g_cutover gc ",
        "LEFT JOIN public.group_member gm ON gm.group_id=gc.group_id AND gm.user_id=$3 ",
        "LEFT JOIN LATERAL (SELECT max(member_version) AS v FROM public.msg_journal_c2g_member_revocation WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3) rv ON true ",
        "LEFT JOIN LATERAL (SELECT max(member_version) AS v FROM public.msg_journal_c2g_member_rejoin WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3) rj ON true ",
        "WHERE gc.group_id=$1 AND gc.cutover_epoch=$2">>,
    case one(C,Sql,[G,E,U]) of
        {ok,#{<<"revoked_version">>:=R,<<"rejoin_version">>:=J}} when R>J -> {revoked,R};
        {ok,#{<<"status">>:=1,<<"role">>:=Role,<<"rejoin_version">>:=J}} ->
            {active,max(1,J),existing_rank(Role)};
        {ok,#{<<"rejoin_version">>:=0,<<"revoked_version">>:=0}} -> absent;
        _ -> error(inconsistent_member_snapshot)
    end.

expected_json(U,absent)->#{<<"user_id">>=>U,<<"status">>=><<"absent">>};
expected_json(U,{revoked,V})->#{<<"user_id">>=>U,<<"status">>=><<"revoked">>,<<"version">>=>V};
expected_json(U,{active,V,R})->#{<<"user_id">>=>U,<<"status">>=><<"active">>,<<"version">>=>V,<<"rank">>=>R}.

%% The caller already locked source, binding, organization, workspace and
%% sorted target accounts, then resolved the exact source mapping in that scope.
%% Reuse canonical writer-side keys/snapshots, including inactive values.
-spec revisions_tx(pid(),pos_integer(),pos_integer(),map(),binary(),[pos_integer()]) ->
    {ok,[{binary(),pos_integer(),binary()}]} | {error,term()}.
revisions_tx(C,Org,Ws,#{source_id:=S,credential_id:=K},External,Uids) ->
    try
        Source=verified(C,enterprise_source_revision:key(integration_system,S),
            fun(X)->enterprise_source_revision:snapshot_tx(X,integration_system,S) end),
        {_,_,<<1>>}=Source,
        Credential=verified(C,enterprise_credential_revision:key(integration_system,K),
            fun(X)->enterprise_credential_revision:snapshot_tx(X,integration_system,K) end),
        {_,_,<<1>>}=Credential,
        {ok,Binding,Org,null}=enterprise_binding_revision:verified_tx(C,S,External),
        {ok,OrgRev}=msg_journal_organization_lifecycle_revision:verified_tx(C,Org),
        OrgEntry={msg_journal_organization_lifecycle_revision:key(Org),OrgRev,<<"active">>},
        {ok,Mapping}=msg_journal_enterprise_identity_revision:verified_tx(C,Org,integration_system,S),
        TargetEntries=lists:append([target_revisions(C,Org,Ws,U)||U<-lists:usort(Uids)]),
        {ok,lists:sort([Source,Credential,Binding,OrgEntry,Mapping|TargetEntries])}
    catch
        Class:_ ->
            logger:warning("Enterprise group member authority revision snapshot failed class=~p", [Class]),
            {error,security_gate_closed}
    end.

target_revisions(C,Org,Ws,U) ->
    [verified(C,key(<<"enterprise-account">>,[U]),fun(X)->account(X,U) end),
     verified(C,key(<<"organization-member">>,[Org,U]),fun(X)->org_member(X,Org,U) end),
     verified(C,key(<<"workspace-member">>,[Ws,U]),fun(X)->workspace_member(X,Ws,U) end)].

account(C,U) ->
    case elib_pg:query(C,<<"SELECT status,account_type FROM public.\"user\" WHERE id=$1">>,[U]) of
        {ok,[#{<<"status">>:=1,<<"account_type">>:=A}]} when is_integer(A)->{ok,<<"active:",(integer_to_binary(A))/binary>>};
        {ok,[#{<<"status">>:=S}]} when is_integer(S),S=/=1->{ok,<<"inactive">>};
        {ok,[]}->{ok,<<"inactive">>};
        _->{error,security_gate_closed}
    end.
org_member(C,O,U)->
    case organization_member_repo:find_active_tx(C,O,U,<<"role">>) of
        {ok,#{<<"role">>:=R}}->{ok,R};
        {error,not_found}->{ok,<<"inactive">>};
        _->{error,security_gate_closed}
    end.
workspace_member(C,W,U)->
    case workspace_member_repo:direct_active_tx(C,W,U) of
        {ok,true}->{ok,<<1>>};
        {ok,false}->{ok,<<0>>};
        _->{error,security_gate_closed}
    end.
key(P,Ids)->iolist_to_binary([P|[[$:,integer_to_binary(I)]||I<-Ids]]).
verified(C,K,F)->{ok,R,V}=journal_revision_guard:verified_revision_tx(C,K,F),{K,R,V}.
one(C,Sql,Params)->
    case elib_pg:query(C,Sql,Params) of
        {ok,[Row]}->{ok,Row};
        {ok,[]}->{error,resource_not_found};
        %% Includes NOWAIT contention and SQL error: never continue this txn.
        _->{error,security_gate_closed}
    end.
