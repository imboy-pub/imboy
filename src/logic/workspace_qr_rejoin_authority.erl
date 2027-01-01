-module(workspace_qr_rejoin_authority).
-moduledoc "Targeted parent snapshot for a verified workspace QR rejoin.".

-export([stage_tx/5, publish/1]).

%% Called inside the authenticated QR transaction, after workspace/group
%% and inviter locks, exact revoked generation and durable rejoin intent.
%% A rejoin predecessor grant authorizes no normal read/write while revoked.
-spec stage_tx(pid(), binary(), tuple(), tuple(), revoked | active) ->
    {ok, tuple()} | {error, term()}.
stage_tx(Conn, Tenant, {Group, Epoch, Uid, Revoked} = Key,
        {Issuer, IV, RequestHash}, Status) ->
    ScopeSql = <<"SELECT scope FROM public.\"group\" WHERE id=$1 AND status=1">>,
    case elib_pg:query(Conn, ScopeSql, [Group]) of
        {ok, [#{<<"scope">> := <<"personal">>}]} -> {ok, Key};
        {ok, [#{<<"scope">> := <<"workspace">>}]} ->
            case target_eligible(Conn,Group,Epoch,Uid,Revoked,Issuer,Status) of
                ok when Status =:= active ->
                    %% Existing exact stored invite identity was checked by
                    %% matches_request_tx; this path can only replay WAL.
                    {ok, {workspace_qr, Key,
                        {workspace_inviter_replay, Issuer, IV, RequestHash}, none}};
                ok when Status =:= revoked ->
                    stage_workspace_tx(Conn, Tenant, Key, {Issuer, IV, RequestHash});
                {error, _} = Error -> Error
            end;
        {error, _} = Error -> Error;
        _ -> {error, group_workspace_scope_unavailable}
    end.

stage_workspace_tx(Conn, Tenant, {Group, Epoch, _, _} = Key, Authority) ->
    Latest = <<"SELECT revision,token,state FROM public.msg_journal_c2g_parent_authority_intent ",
        "WHERE group_id=$1 AND cutover_epoch=$2 AND tenant=$3 ORDER BY revision DESC LIMIT 1">>,
    case elib_pg:query(Conn, Latest, [Group, Epoch, Tenant]) of
        {ok, [#{<<"revision">> := Revision, <<"token">> := Token, <<"state">> := State}]}
            when is_integer(Revision), Revision > 0 ->
            case matching_token(Tenant, Key, Authority, Revision, Token) of
                true when State =:= <<"ready">>; State =:= <<"published">> ->
                    staged_result(Tenant, Key, Authority, Revision, Token);
                false when State =:= <<"published">> ->
                    reserve_snapshot(Conn, Tenant, Key, Authority, Revision);
                _ -> {error, group_parent_intent_conflict}
            end;
        {error, _} = Error -> Error;
        _ -> {error, group_parent_authority_unavailable}
    end.

matching_token(Tenant, Key, Authority, Revision, Token) when Revision > 1 ->
    case request_token(Tenant, Key, Authority, Revision - 1) of
        {ok, Token} -> true;
        _ -> false
    end;
matching_token(_, _, _, _, _) -> false.

request_token(Tenant, {G,E,U,V}, {I,IV,H}, Base) ->
    imboy_journal_group_auth:workspace_rejoin_token(Tenant,G,E,U,V,I,IV,H,Base).

reserve_snapshot(Conn, Tenant, {G,E,_,_} = Key, Authority, Base) ->
    Revision = Base + 1,
    case request_token(Tenant, Key, Authority, Base) of
        {ok, Token} ->
            case group_parent_authority_intent_repo:reserve_tx(Conn,Tenant,G,E,Token) of
                {ok, Revision, <<"reserved">>} ->
                    case targeted_grants(Conn, Key, Authority) of
                        {ok, Grants} ->
                            case group_parent_authority_intent_repo:stage_tx(
                                Conn,G,E,Revision,Token,Grants) of
                                ok -> staged_result(Tenant,Key,Authority,Revision,Token);
                                {error, _} = Error -> Error
                            end;
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error -> Error;
                _ -> {error, group_parent_intent_conflict}
            end;
        {error, _} = Error -> Error
    end.

staged_result(Tenant,{G,E,_,_}=Key,{I,IV,H},Revision,Token) ->
    {ok,{workspace_qr,Key,{workspace_inviter,I,IV,H,Revision,Token},
        {Tenant,G,E,Revision,Token}}}.

%% All active grants use the normal current-entitlement snapshot. A second
%% exact query admits only this QR target, not every previously revoked user.
targeted_grants(Conn,{G,E,U,V},{I,IV,_}) ->
    Ttl = application:get_env(imboy,journal_lease_ttl_seconds,2040),
    case is_integer(Ttl) andalso Ttl > 0 of
        true ->
            case group_parent_authority_intent_repo:workspace_grants_tx(Conn,G,E,Ttl*1000) of
                {ok,Grants} when map_size(Grants) < 5000 ->
                    case {maps:get(I,Grants,undefined), maps:is_key(U,Grants)} of
                        {{IV,Deadline},false} ->
                            {ok,Grants#{U=>{V-1,Deadline}}};
                        _ -> {error,invalid_group_invitation}
                    end;
                {ok,_} -> {error,group_parent_grant_capacity_exceeded};
                {error,_}=Error -> Error
            end;
        false -> {error,invalid_group_parent_grants}
    end.

target_eligible(Conn,G,E,U,V,I,Status) ->
    Entitlement = organization_resource_access_repo:workspace_predicate_sql(
        <<"g.workspace_id">>, <<"gm.user_id">>),
    IssuerEntitlement = organization_resource_access_repo:workspace_predicate_sql(
        <<"g.workspace_id">>, <<"issuer.id">>),
    Generation = target_generation_sql(Status),
    Sql = <<"SELECT 1 AS eligible FROM public.\"group\" g ",
        "JOIN public.workspace w ON w.id=g.workspace_id AND w.status='active' ",
        "JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id AND c.cutover_epoch=$2 ",
        "JOIN public.group_member gm ON gm.group_id=g.id AND gm.user_id=$3 ",
        "JOIN public.\"user\" target ON target.id=gm.user_id AND target.status=1 AND target.account_type=0 ",
        "JOIN public.\"user\" issuer ON issuer.id=$5 AND issuer.status=1 AND issuer.account_type=0 ",
        "WHERE g.id=$1 AND g.status=1 AND g.scope='workspace' AND gm.status=1 AND gm.role=1 ",
        "AND NOT EXISTS (SELECT 1 FROM public.channel ch WHERE ch.discussion_group_id=g.id) ",
        Generation/binary,
        "AND EXISTS (SELECT 1 FROM public.workspace_member wm WHERE wm.workspace_id=w.id ",
        "AND wm.user_id=gm.user_id AND wm.status='active') AND ", Entitlement/binary,
        " AND ", IssuerEntitlement/binary>>,
    case elib_pg:query(Conn,Sql,[G,E,U,V,I]) of
        {ok,[#{<<"eligible">>:=1}]} -> ok;
        {ok,_} -> {error,invalid_group_invitation};
        {error,_}=Error -> Error
    end.

target_generation_sql(revoked) ->
    <<"AND NOT public.fn_msg_journal_c2g_current_member(g.id,gm.user_id) ",
        "AND (SELECT max(rv.member_version) FROM public.msg_journal_c2g_member_revocation rv ",
        "WHERE rv.group_id=g.id AND rv.cutover_epoch=$2 AND rv.user_id=$3)=$4 ">>;
%% The caller has already observed authoritative active V+1 and matched
%% the exact stored invitation. Projection can still show the exact prior
%% revoke V; that only permits receipt replay, never a fresh grant or join.
target_generation_sql(active) ->
    <<"AND ((public.fn_msg_journal_c2g_current_member(g.id,gm.user_id) ",
        "AND (SELECT max(r.member_version) FROM public.msg_journal_c2g_member_rejoin r ",
        "WHERE r.group_id=g.id AND r.cutover_epoch=$2 AND r.user_id=$3)=$4::bigint+1) ",
        "OR (NOT public.fn_msg_journal_c2g_current_member(g.id,gm.user_id) ",
        "AND (SELECT max(rv.member_version) FROM public.msg_journal_c2g_member_revocation rv ",
        "WHERE rv.group_id=g.id AND rv.cutover_epoch=$2 AND rv.user_id=$3)=$4)) ">>.

%% Publication is outside the PG transaction. On ambiguous publication the
%% durable exact ready snapshot is left for ordinary recovery; never rebuild.
-spec publish(none | tuple()) -> ok | {error, term()}.
publish(none) -> ok;
publish({Tenant,G,E,Rev,Token}) ->
    case group_parent_authority_intent_repo:pending_snapshot(G,E,Rev,Token) of
        {ok,{Tenant,G,E,Rev,Token,Grants}} ->
            Timeout=msg_journal_projector:timeout_ms(),
            case msg_journal_route_group_write:publish_group_parent_authority(
                Tenant,G,E,Rev,Token,Grants,Timeout) of
                {ok,ok,_} ->
                    group_parent_authority_intent_repo:mark_published(G,E,Rev,Token);
                Other -> {error,{group_parent_publish_unconfirmed,Other}}
            end;
        {ok,published} -> ok;
        {error,_}=Error -> Error;
        _ -> {error,group_parent_intent_conflict}
    end.
