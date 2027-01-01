-module(enterprise_group_system_mutation_repo).
-moduledoc "Durable CAS for typed enterprise group membership intent; no direct group-member mutation.".

-export([reserve_tx/2, pending_tx/4, lock_tx/2, target_pending_tx/4, pending_credential_tx/2, pending_source_tx/2, pending_binding_tx/2,
    pending_mapping_tx/3, pending_org_tx/2, pending_org_user_tx/3, pending_workspace_tx/2, pending_workspace_user_tx/3, pending_user_tx/2,
    mark_held_tx/3, record_decision_tx/5, mark_projected_tx/4,
    mark_published_tx/3, complete_tx/3, reject_tx/2, mark_settled_tx/3, recovery_page/3]).

-define(TABLE, <<"public.enterprise_group_system_mutation_intent">>).
-define(COLUMNS, <<"operation_id,organization_id,source_id,credential_id,credential_revision,binding_revision_key,",
    "idempotency_key,request_digest,group_id,cutover_epoch,workspace_id,tenant,mutation_kind,owner_uid,",
    "normalized_input::text AS normalized_input,target_expectation::text AS target_expectation,",
    "entitlement_digest,entitlement_revisions::text AS entitlement_revisions,parent_token,parent_revision,state,decision,receipt_digest,receipt_bytes,",
    "projection_summary::text AS projection_summary,response_digest,created_at,updated_at,completed_at,settled_at">>).

%% Caller has acquired documented organization/workspace/group locks and
%% verified current system credential, source-scoped mappings and admission
%% preconditions. This inserts *only* an intent/target reservation. Ordinary
%% PG receipt begin and parent reservation belong to the coordinating txn.
-spec reserve_tx(pid(), map()) -> ok | {error, term()}.
reserve_tx(Conn, #{operation_id := <<_:128>> = Id, organization_id := Org,
        source_id := Source, credential_id := Credential, credential_revision := CredentialRevision,
        binding_revision_key := BindingKey, entitlement_revisions := Revisions,
        idempotency_key := Key, request_digest := <<_:256>> = Digest,
        group_id := Group, epoch := Epoch, workspace_id := Workspace, tenant := Tenant,
        kind := Kind, owner_uid := Owner, normalized_input := Input,
        target_expectation := Expected, entitlement_digest := <<_:256>> = Entitlement,
        parent_token := Token, target_uids := Uids})
    when is_integer(Org), Org > 0, is_integer(Source), Source > 0,
         is_integer(Credential), Credential > 0, is_integer(CredentialRevision), CredentialRevision > 0,
         is_binary(Key), byte_size(Key) > 0, byte_size(Key) =< 128,
         is_binary(BindingKey), byte_size(BindingKey)>0, byte_size(BindingKey)=<256,
         is_list(Revisions), length(Revisions)>0, length(Revisions)=<610,
         is_integer(Group), Group > 0, is_integer(Epoch), Epoch > 0,
         is_integer(Workspace), Workspace > 0, is_binary(Tenant), byte_size(Tenant) > 0,
         byte_size(Tenant) =< 128, is_integer(Owner), Owner > 0,
         (Kind =:= add orelse Kind =:= remove orelse Kind =:= roles),
         is_map(Input), is_list(Expected), length(Expected) > 0, length(Expected) =< 200,
         is_binary(Token), byte_size(Token) > 0, byte_size(Token) =< 128,
         is_list(Uids), length(Uids) > 0, length(Uids) =< 200 ->
    %% Bind reservation to actual active workspace group and owned cutover.
    %% Never manufacture a cutover or use an arbitrary workspace/owner.
    Sql = <<"INSERT INTO ", ?TABLE/binary,
        " (operation_id,organization_id,source_id,credential_id,credential_revision,",
        "idempotency_key,request_digest,group_id,cutover_epoch,workspace_id,tenant,",
        "mutation_kind,owner_uid,normalized_input,target_expectation,entitlement_digest,parent_token,",
        "binding_revision_key,entitlement_revisions) ",
        "SELECT $1,$2,$3,$4,$5,$6,$7,g.id,c.cutover_epoch,w.id,$11,$12,g.owner_uid,$14::jsonb,$15::jsonb,$16,$17,$18,$19::jsonb ",
        "FROM public.\"group\" g JOIN public.workspace w ON w.id=g.workspace_id ",
        "JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id ",
        "JOIN public.enterprise_integration_system s ON s.id=$3 AND s.status='active' ",
        "WHERE g.id=$8 AND w.id=$10 AND w.organization_id=$2 AND w.status='active' ",
        "AND c.cutover_epoch=$9 AND g.scope='workspace' AND g.status=1 AND g.owner_uid=$13 ",
        "AND NOT EXISTS (SELECT 1 FROM public.channel ch WHERE ch.discussion_group_id=g.id) ",
        "ON CONFLICT DO NOTHING RETURNING operation_id">>,
    case {valid_targets(Uids, Expected), encode_revisions(Revisions, Entitlement)} of
        {true,{ok,RevisionJson}} ->
            Params = [Id,Org,Source,Credential,CredentialRevision,Key,Digest,Group,Epoch,Workspace,
                Tenant,atom_to_binary(Kind,utf8),Owner,jsone:encode(Input),jsone:encode(Expected),
                Entitlement,Token,BindingKey,RevisionJson],
            case elib_pg:query(Conn, Sql, Params) of
                {ok, [#{<<"operation_id">> := Id}]} -> insert_targets(Conn, Id, lists:usort(Uids));
                {ok, []} -> {error, system_member_intent_conflict};
                {error, _} = Error -> Error
            end;
        _ -> {error, invalid_system_member_targets}
    end;
reserve_tx(_, _) -> {error, invalid_system_member_intent}.

valid_uids(Uids) -> lists:all(fun(U) -> is_integer(U) andalso U > 0 end, Uids).
valid_targets(Uids, Expected) ->
    ExpectedUids = [Uid || #{<<"user_id">> := Uid} <- Expected],
    length(ExpectedUids) =:= length(Expected) andalso
        valid_uids(Uids) andalso valid_uids(ExpectedUids) andalso
        length(lists:usort(ExpectedUids)) =:= length(ExpectedUids) andalso
        lists:usort(Uids) =:= lists:sort(ExpectedUids).

%% Raw revision values are arbitrary binary (binding value includes integer
%% fields). Never pass them through jsone as UTF-8. The canonical vector is
%% sorted and digest-bound; persisted JSON stores reversible lowercase hex.
encode_revisions(Revisions, Digest) ->
    case lists:all(fun
        ({K,V,Value}) -> is_binary(K) andalso byte_size(K)>0 andalso byte_size(K)=<256
            andalso is_integer(V) andalso V>0 andalso is_binary(Value) andalso byte_size(Value)=<1024;
        (_) -> false
    end, Revisions) of
        false -> {error, invalid_system_member_revisions};
        true ->
            Ordered = lists:sort(Revisions),
            Keys = [K || {K,_,_} <- Ordered],
            case length(lists:usort(Keys)) =:= length(Keys) andalso
                crypto:hash(sha256, term_to_binary(Ordered,[deterministic,{minor_version,2}])) =:= Digest of
                true ->
                    {ok,jsone:encode([#{<<"key">> => K,<<"revision">> => V,
                        <<"value_hex">> => binary:encode_hex(Value,lowercase)}
                        || {K,V,Value} <- Ordered])};
                false -> {error,invalid_system_member_revisions}
            end
    end.

insert_targets(_, _, []) -> ok;
insert_targets(Conn, Id, [Uid | Rest]) ->
    Sql = <<"INSERT INTO public.enterprise_group_system_mutation_target(operation_id,user_id) VALUES($1,$2)">>,
    case elib_pg:execute(Conn, Sql, [Id,Uid]) of
        {ok, 1} -> insert_targets(Conn, Id, Rest);
        {error, _} = Error -> Error;
        Other -> {error, {unexpected_target_insert, Other}}
    end.

%% Must be checked BEFORE ordinary begin_tx/TTL claim on retry. A pending
%% row is scoped to integration source and key, not resource_type path alone.
-spec pending_tx(pid(), pos_integer(), pos_integer(), binary()) -> {ok, map() | missing} | {error, term()}.
pending_tx(Conn, Org, Source, Key) ->
    Sql = <<"SELECT ", ?COLUMNS/binary, " FROM ", ?TABLE/binary,
        " WHERE organization_id=$1 AND source_id=$2 AND idempotency_key=$3 ",
        "AND settled_at IS NULL FOR UPDATE">>,
    one(elib_pg:query(Conn, Sql, [Org,Source,Key])).

-spec lock_tx(pid(), binary()) -> {ok, map() | missing} | {error, term()}.
lock_tx(Conn, Id) ->
    Sql = <<"SELECT ", ?COLUMNS/binary, " FROM ", ?TABLE/binary,
        " WHERE operation_id=$1 FOR UPDATE">>,
    one(elib_pg:query(Conn, Sql, [Id])).

%% Canonical entitlement writers use this in their already-held lock order
%% or an equivalent ordered J revision fence. Projection coordinator must
%% deliberately identify its own operation; never add a generic SQL bypass.
-spec target_pending_tx(pid(), pos_integer(), pos_integer(), pos_integer()) -> {ok, [map()]} | {error, term()}.
target_pending_tx(Conn, Org, Workspace, Uid) ->
    Sql = <<"SELECT i.operation_id,i.group_id,i.cutover_epoch,i.state FROM ", ?TABLE/binary,
        " i JOIN public.enterprise_group_system_mutation_target t USING(operation_id) ",
        "WHERE i.organization_id=$1 AND i.workspace_id=$2 AND t.user_id=$3 ",
        "AND i.settled_at IS NULL ORDER BY i.group_id">>,
    elib_pg:query(Conn, Sql, [Org,Workspace,Uid]).

%% Narrow pending checks for existing canonical revision writers in PG mode.
%% Mutations must already hold corresponding credential/source/binding/org/
%% workspace locks, matching reserve. They still use existing revision guard;
%% this is only a condition to activate it for relevant pending membership.
pending_credential_tx(Conn, Credential) ->
    exists_pending(Conn, <<"credential_id=$1">>, [Credential]).
pending_source_tx(Conn, Source) ->
    exists_pending(Conn, <<"source_id=$1">>, [Source]).
pending_binding_tx(Conn, BindingKey) ->
    exists_pending(Conn, <<"binding_revision_key=$1">>, [BindingKey]).
pending_mapping_tx(Conn, Org, Source) ->
    exists_pending(Conn, <<"organization_id=$1 AND source_id=$2">>, [Org,Source]).
pending_org_tx(Conn, Org) ->
    exists_pending(Conn, <<"organization_id=$1">>, [Org]).
pending_workspace_tx(Conn, Workspace) ->
    exists_pending(Conn, <<"workspace_id=$1">>, [Workspace]).
pending_user_tx(Conn, User) ->
    exists_pending(Conn,
        <<"EXISTS (SELECT 1 FROM public.enterprise_group_system_mutation_target t ",
          "WHERE t.operation_id=i.operation_id AND t.user_id=$1)">>, [User]).
pending_org_user_tx(Conn, Org, User) ->
    exists_pending(Conn,
        <<"organization_id=$1 AND EXISTS (SELECT 1 FROM public.enterprise_group_system_mutation_target t ",
          "WHERE t.operation_id=i.operation_id AND t.user_id=$2)">>, [Org,User]).
pending_workspace_user_tx(Conn, Workspace, User) ->
    exists_pending(Conn,
        <<"workspace_id=$1 AND EXISTS (SELECT 1 FROM public.enterprise_group_system_mutation_target t ",
          "WHERE t.operation_id=i.operation_id AND t.user_id=$2)">>, [Workspace,User]).

exists_pending(Conn, Predicate, Params) ->
    Sql = <<"SELECT EXISTS(SELECT 1 FROM ", ?TABLE/binary,
        " i WHERE i.settled_at IS NULL AND ",Predicate/binary,") AS pending">>,
    case elib_pg:query(Conn, Sql, Params) of
        {ok,[#{<<"pending">> := Pending}]} when is_boolean(Pending) -> {ok,Pending};
        {error,_}=Error -> Error;
        _ -> {error,system_member_intent_lookup_failed}
    end.

-spec mark_held_tx(pid(), binary(), pos_integer()) -> ok | {error, term()}.
mark_held_tx(Conn, Id, Revision) when is_integer(Revision), Revision > 0 ->
    Sql = <<"UPDATE ", ?TABLE/binary, " SET state='held',parent_revision=$2,updated_at=clock_timestamp() ",
        "WHERE operation_id=$1 AND (state='reserved' OR (state='held' AND parent_revision=$2))">>,
    updated(elib_pg:execute(Conn, Sql, [Id,Revision]));
mark_held_tx(_, _, _) -> {error, invalid_parent_revision}.

%% Persist exact verified J decision before projection. Retried same decision
%% does not move a later row backwards; caller reads/compares existing receipt.
-spec record_decision_tx(pid(), binary(), committed | rejected, binary(), binary()) -> ok | {error, term()}.
record_decision_tx(Conn, Id, Decision, <<_:256>> = Digest, Receipt)
    when (Decision =:= committed orelse Decision =:= rejected),
         is_binary(Receipt), byte_size(Receipt) > 0, byte_size(Receipt) =< 1048576 ->
    Sql = <<"UPDATE ", ?TABLE/binary, " SET state='decided',decision=$2,receipt_digest=$3,",
        "receipt_bytes=$4,updated_at=clock_timestamp() WHERE operation_id=$1 AND ",
        "(state='held' OR (state='decided' AND decision=$2 AND receipt_digest=$3 AND receipt_bytes=$4))">>,
    updated(elib_pg:execute(Conn, Sql, [Id,atom_to_binary(Decision,utf8),Digest,Receipt]));
record_decision_tx(_, _, _, _, _) -> {error, invalid_system_member_decision}.

-spec mark_projected_tx(pid(), binary(), binary(), map()) -> ok | {error, term()}.
mark_projected_tx(Conn, Id, <<_:256>> = Digest,Summary) when is_map(Summary) ->
    Sql = <<"UPDATE ", ?TABLE/binary, " SET state='projected',projection_summary=$3::jsonb,updated_at=clock_timestamp() ",
        "WHERE operation_id=$1 AND receipt_digest=$2 AND decision='committed' ",
        "AND (state='decided' OR (state='projected' AND projection_summary=$3::jsonb))">>,
    updated(elib_pg:execute(Conn, Sql, [Id,Digest,jsone:encode(Summary)]));
mark_projected_tx(_, _, _, _) -> {error, invalid_system_member_decision}.

%% Commit requires projection; known rejection releases held parent by a
%% validated unchanged snapshot. The caller confirms exact publication first.
-spec mark_published_tx(pid(), binary(), binary()) -> ok | {error, term()}.
mark_published_tx(Conn, Id, <<_:256>> = Digest) ->
    Sql = <<"UPDATE ", ?TABLE/binary, " SET state='published',updated_at=clock_timestamp() ",
        "WHERE operation_id=$1 AND receipt_digest=$2 AND ",
        "(state='published' OR (state='projected' AND decision='committed') ",
        "OR (state='decided' AND decision='rejected'))">>,
    updated(elib_pg:execute(Conn, Sql, [Id,Digest]));
mark_published_tx(_, _, _) -> {error, invalid_system_member_decision}.

%% Call exactly in same completing PG txn as required OA audit, nonzero
%% webhook and existing exact HTTP response snapshot. No arbitrary success.
-spec complete_tx(pid(), binary(), binary()) -> ok | {error, term()}.
complete_tx(Conn, Id, <<_:256>> = ResponseDigest) ->
    Sql = <<"UPDATE ", ?TABLE/binary, " SET state='completed',response_digest=$2,",
        "completed_at=clock_timestamp(),updated_at=clock_timestamp() ",
        "WHERE operation_id=$1 AND state='published' AND decision='committed'">>,
    updated(elib_pg:execute(Conn, Sql, [Id,ResponseDigest]));
complete_tx(_, _, _) -> {error, invalid_system_member_response}.

-spec reject_tx(pid(), binary()) -> ok | {error, term()}.
reject_tx(Conn, Id) ->
    Sql = <<"UPDATE ", ?TABLE/binary, " SET state='rejected',completed_at=clock_timestamp(),",
        "updated_at=clock_timestamp() WHERE operation_id=$1 AND state='published' AND decision='rejected'">>,
    updated(elib_pg:execute(Conn, Sql, [Id])).

%% Do not release the exclusive scope before actual J receipt settlement.
-spec mark_settled_tx(pid(),binary(),binary()) -> ok | {error,term()}.
mark_settled_tx(C,Id,<<_:256>>=Digest) ->
    Sql= <<"UPDATE ",?TABLE/binary," SET settled_at=COALESCE(settled_at,clock_timestamp()),updated_at=clock_timestamp() ",
        "WHERE operation_id=$1 AND receipt_digest=$2 AND state IN ('completed','rejected')">>,
    updated(elib_pg:execute(C,Sql,[Id,Digest]));
mark_settled_tx(_,_,_) -> {error,invalid_system_member_receipt}.
%% Bound recovery page; caller records a stable cursor and processes only
%% exact scope/token. It must not scan/call new requests on uncertain outcome.
-spec recovery_page(binary(), pos_integer(), pos_integer()) -> {ok, [map()]} | {error, term()}.
recovery_page(AfterId, Limit, Timeout)
    when is_binary(AfterId), is_integer(Limit), Limit > 0, Limit =< 16,
         is_integer(Timeout), Timeout > 0 ->
    %% Explicit Timeout reserved for coordinator budget. PG query configured
    %% pool statement timeout remains in effect.
    Sql = <<"SELECT ", ?COLUMNS/binary, " FROM ", ?TABLE/binary,
        " WHERE settled_at IS NULL AND operation_id>$1 ",
        "ORDER BY operation_id LIMIT $2">>,
    elib_pg:query(Sql, [AfterId,Limit]);
recovery_page(_, _, _) -> {error, invalid_system_member_recovery_page}.

one({ok, [Row]}) -> {ok, Row};
one({ok, []}) -> {ok, missing};
one({error, _} = Error) -> Error;
one(_) -> {error, system_member_intent_conflict}.

updated({ok, 1}) -> ok;
updated({ok, 0}) -> {error, system_member_intent_conflict};
updated({error, _} = Error) -> Error;
updated(Other) -> {error, {unexpected_intent_update, Other}}.
