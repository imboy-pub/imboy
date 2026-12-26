-module(enterprise_workspace_member_command).

-moduledoc """
INT-65 工作区成员治理命令输入。

Departure authority coordination:
  * PG authority keeps the original flow: the prepare transaction registers the
    PG idempotency intent and every departure phase re-checks PG authority.
  * Sealed (WAL/Ra) authority admits the Ra receipt in the FINAL mutation
    transaction (workspace_journal_departure_logic before_write hook), in the
    same PG transaction as the membership mutation, audit row and idempotency
    completion. The prepare transaction only validates the sealed snapshot and
    re-validates an already completed receipt through Ra without claiming a new
    one. A failed/pending/conflicting admission aborts the final transaction,
    so no partial membership change, audit or receipt can commit.
""".

-export([
    write/6,
    parse/1,
    lock_active_target_tx/4,
    authorize_target_tx/5,
    depart/4,
    complete_tx/6,
    response/2
]).

-define(RECEIPT_TYPE, <<"workspace_member_governance">>).

-type action() :: admit | suspend | remove | restore.
-type command() :: #{action := action(), external_user_id := binary()}.

write(Ctx, governance, Key, Digest, Workspace, Body) ->
    case parse(Body) of
        {ok, #{action := Action} = Command} when Action =:= admit; Action =:= restore ->
            coordinated_admission(Ctx, Workspace, Key, Digest, Command);
        {ok, Command} ->
            coordinated_departure(Ctx, Workspace, Key, Digest, Command);
        {error, Reason} ->
            {rollback, {internal_error_code, error_code(Reason)}}
    end.

coordinated_admission(
    #{organization_id := Org} = Ctx,
    Workspace,
    Key,
    Digest,
    #{external_user_id := External} = Command
) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            admission_preflight(Conn, Ctx, Workspace, Key, Digest, Command)
        end)
    of
        {admit, Uid} ->
            ScopeKey = {enterprise_source_scope:from_context(Ctx), Key, Digest},
            %% Lock idempotency then organization before checking the live target.
            %% The lifecycle will keep that same organization lock for its hold plan.
            Validate = fun(Conn) ->
                ok = enterprise_internal_idempotency:serialize_tx(Conn, Ctx, Key),
                _ = require(organization_repo:find_for_update_tx(Conn, Org)),
                ok = require(authorize_target_tx(Conn, Ctx, Workspace, External, Uid))
            end,
            case
                workspace_journal_lifecycle:change_organization_member(
                    Org,
                    Uid,
                    ScopeKey,
                    {source_first, Validate},
                    fun(Conn) -> admit(Conn, Ctx, Workspace, Uid, Key, Digest, Command) end
                )
            of
                {error, workspace_journal_lifecycle_pending} ->
                    {rollback, {internal_error_code, <<"security_gate_closed">>}};
                Result ->
                    Result
            end;
        Result ->
            Result
    end;
coordinated_admission(_, _, _, _, _) ->
    {rollback, {internal_error_code, <<"organization_boundary_violation">>}}.

admission_preflight(Conn, Ctx, Workspace, Key, Digest, #{external_user_id := External}) ->
    ok = enterprise_internal_idempotency:serialize_tx(Conn, Ctx, Key),
    Uid = require(admission_target(Conn, Ctx, External)),
    _ = admission_options(Conn, Ctx, Workspace, Uid, External),
    case enterprise_receipt_snapshot_repo:state(Conn) of
        {ok, pg} ->
            pg_admission_intent(Conn, Ctx, Uid, Key, Digest);
        {ok, #{sealed_digest := <<_:32/binary>>}} ->
            %% Only the final mutation transaction may claim the Ra receipt.
            {admit, Uid};
        _ ->
            fail(security_gate_closed)
    end.

pg_admission_intent(Conn, #{organization_id := Org, source_id := Source}, Uid, Key, Digest) ->
    case enterprise_internal_idempotency_repo:find_tx(Conn, Org, integration_system, Source, Key) of
        {error, not_found} ->
            {admit, Uid};
        {ok, #{<<"expired">> := true}} ->
            {admit, Uid};
        {ok, #{
            <<"request_digest">> := Digest,
            <<"response_code">> := Status,
            <<"response_body">> := Body
        }} when
            is_integer(Status), is_binary(Body)
        ->
            replay({ok, replay, #{response_code => Status, response_body => Body}});
        {ok, #{<<"request_digest">> := Digest}} ->
            fail(idempotency_conflict);
        {ok, _} ->
            fail(digest_conflict);
        {error, _} ->
            fail(security_gate_closed)
    end.

admit(Conn, Ctx, Workspace, Uid, Key, Digest, #{external_user_id := External} = Command) ->
    Opts = admission_options(Conn, Ctx, Workspace, Uid, External),
    case enterprise_internal_idempotency:begin_tx(Conn, Ctx, ?RECEIPT_TYPE, Key, Digest) of
        {ok, inserted} ->
            case
                group_member_admission_ds:admit_batch_tx(Conn, Workspace, undefined, [Uid], Opts)
            of
                {ok, _, _} ->
                    {ok, 200, require(complete_tx(Conn, Ctx, Workspace, Uid, Key, Command)), []};
                {error, Reason} ->
                    fail(Reason)
            end;
        Decision ->
            replay(Decision)
    end.

admission_options(Conn, Ctx, Workspace, Uid, External) ->
    Opts = #{
        scope => internal,
        restore_removed => true,
        restore_authorize => fun(C, User) ->
            authorize_target_tx(C, Ctx, Workspace, External, User)
        end
    },
    _ = require(
        group_member_admission_ds:evaluate_batch_tx(Conn, Workspace, undefined, [Uid], Opts)
    ),
    ok = require(authorize_target_tx(Conn, Ctx, Workspace, External, Uid)),
    Opts.

admission_target(
    Conn,
    #{
        authentication := hmac,
        source_kind := integration_system,
        source_id := System,
        organization_id := Org
    } = Ctx,
    External
) ->
    case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
        ok -> mapped_uid(Conn, Org, System, External);
        {error, _} = Error -> Error
    end;
admission_target(_, _, _) ->
    {error, forbidden}.

mapped_uid(Conn, Org, System, External) ->
    case
        enterprise_external_identity_repo:active_human_snapshot_tx(
            Conn, Org, integration_system, System, External
        )
    of
        {ok, Uid} when is_integer(Uid), Uid > 0 -> {ok, Uid};
        {ok, inactive} -> {error, identity_not_mapped};
        {error, _} = Error -> Error
    end.

coordinated_departure(Ctx, Workspace, Key, Digest, #{external_user_id := External} = Command) ->
    Prepare = elib_pg:with_tx(fun(Conn) ->
        Authority = require(departure_authority(Conn)),
        ok = enterprise_internal_idempotency:serialize_tx(Conn, Ctx, Key),
        Uid = require(lock_active_target_tx(Conn, Ctx, Workspace, External)),
        case Authority of
            pg ->
                Decision = enterprise_internal_idempotency:begin_tx(
                    Conn, Ctx, ?RECEIPT_TYPE, Key, Digest
                ),
                ok = require(pg_departure_authority_tx(Conn)),
                case Decision of
                    {ok, inserted} -> {depart, Uid, pg};
                    {ok, pending} -> {depart, Uid, pg};
                    Other -> replay(Other)
                end;
            sealed ->
                case sealed_departure_intent(Conn, Ctx, Key, Digest) of
                    continue -> {depart, Uid, sealed};
                    Decision -> replay(Decision)
                end
        end
    end),
    case Prepare of
        {depart, Uid, Authority} ->
            case depart_authorized(Ctx, Workspace, Uid, Key, Digest, Command, Authority) of
                {ok, _} = Success ->
                    Success;
                {replay, Status, Body} ->
                    {ok, Status, Body, [enterprise_internal_idempotency:replay_header()]};
                {error, Reason} when Authority =:= sealed ->
                    sealed_departure_fallback(Ctx, Key, Digest, Reason);
                {error, Reason} ->
                    {rollback, {internal_error_code, error_code(Reason)}}
            end;
        Other ->
            Other
    end.

departure_authority(Conn) ->
    case enterprise_receipt_snapshot_repo:state(Conn) of
        {ok, pg} -> {ok, pg};
        {ok, #{sealed_digest := <<_:32/binary>>}} -> {ok, sealed};
        _ -> {error, security_gate_closed}
    end.

%% Sealed prepare never claims a new Ra receipt: the final write transaction is
%% the only one allowed to tie a claim to its PG xid. An already completed
%% receipt is re-validated through Ra (a read-only existing lookup) so replay
%% still fails closed when the authority rejects it.
sealed_departure_intent(
    Conn,
    #{organization_id := Org, source_kind := integration_system, source_id := Source} = Ctx,
    Key,
    Digest
) ->
    case enterprise_internal_idempotency_repo:find_tx(Conn, Org, integration_system, Source, Key) of
        {error, not_found} ->
            continue;
        {ok, #{<<"expired">> := true}} ->
            continue;
        {ok, #{
            <<"request_digest">> := Digest,
            <<"response_code">> := Status,
            <<"response_body">> := Body
        }} when
            is_integer(Status), is_binary(Body)
        ->
            enterprise_internal_idempotency:begin_tx(Conn, Ctx, ?RECEIPT_TYPE, Key, Digest);
        {ok, #{<<"request_digest">> := Digest}} ->
            {error, idempotency_conflict};
        {ok, _} ->
            {error, digest_conflict};
        {error, _} ->
            {error, security_gate_closed}
    end;
sealed_departure_intent(_, _, _, _) ->
    {error, security_gate_closed}.

%% A concurrent request can complete the same receipt after prepare, leaving
%% remove_member on its already-removed branch. Re-check the completed receipt
%% before reporting the conflict so replay semantics stay intact.
sealed_departure_fallback(Ctx, Key, Digest, Reason) when
    Reason =:= already_removed; Reason =:= member_not_active
->
    case
        elib_pg:with_tx(fun(Conn) ->
            case sealed_departure_intent(Conn, Ctx, Key, Digest) of
                continue -> no_replay;
                Decision -> replay(Decision)
            end
        end)
    of
        no_replay -> {rollback, {internal_error_code, error_code(Reason)}};
        {rollback, _} = Rollback -> Rollback;
        Replay -> Replay
    end;
sealed_departure_fallback(_, _, _, Reason) ->
    {rollback, {internal_error_code, error_code(Reason)}}.

replay({ok, replay, #{response_code := Status, response_body := Body}}) when is_binary(Body) ->
    {ok, Status, Body, [enterprise_internal_idempotency:replay_header()]};
replay({ok, pending}) ->
    fail(idempotency_conflict);
replay({error, Reason}) ->
    fail(Reason);
replay(_) ->
    %% Defensive: never crash with function_clause on an unexpected begin_tx
    %% decision inside a transaction (e.g. {ok, inserted} from a stale lookup).
    fail(idempotency_conflict).

require(ok) -> ok;
require({ok, Value}) -> Value;
require({error, Reason}) -> fail(Reason).

-spec fail(term()) -> no_return().
fail(Reason) ->
    elib_pg:abort({rollback, {internal_error_code, error_code(Reason)}}).

error_code(invalid_request) -> <<"invalid_request">>;
error_code(forbidden) -> <<"organization_boundary_violation">>;
error_code(organization_boundary_violation) -> <<"organization_boundary_violation">>;
error_code(security_gate_closed) -> <<"security_gate_closed">>;
error_code(identity_not_mapped) -> <<"identity_not_mapped">>;
error_code(resource_not_found) -> <<"resource_not_found">>;
error_code({workspace_not_found, _}) -> <<"resource_not_found">>;
error_code({workspace_archived, _}) -> <<"resource_not_found">>;
error_code({batch_member_rejected, _}) -> <<"resource_conflict">>;
error_code({membership_conflict, _}) -> <<"resource_conflict">>;
error_code(already_removed) -> <<"resource_conflict">>;
error_code(member_not_active) -> <<"resource_conflict">>;
error_code(workspace_journal_departure_pending) -> <<"resource_conflict">>;
error_code(idempotency_conflict) -> <<"idempotency_conflict">>;
error_code(digest_conflict) -> <<"idempotency_conflict">>;
error_code(_) -> <<"internal_error">>.

-spec parse(term()) -> {ok, command()} | {error, invalid_request}.
parse(#{<<"action">> := Action, <<"external_user_id">> := ExternalUserId} = Body) when
    map_size(Body) =:= 2,
    is_binary(ExternalUserId),
    byte_size(ExternalUserId) > 0,
    byte_size(ExternalUserId) =< 256
->
    case {parse_action(Action), valid_external_id(ExternalUserId)} of
        {invalid, _} -> {error, invalid_request};
        {_, false} -> {error, invalid_request};
        {Parsed, true} -> {ok, #{action => Parsed, external_user_id => ExternalUserId}}
    end;
parse(_) ->
    {error, invalid_request}.

parse_action(<<"admit">>) -> admit;
parse_action(<<"suspend">>) -> suspend;
parse_action(<<"remove">>) -> remove;
parse_action(<<"restore">>) -> restore;
parse_action(_) -> invalid.

valid_external_id(Id) ->
    binary:match(Id, <<0>>) =:= nomatch andalso
        unicode:characters_to_binary(Id, utf8, utf8) =:= Id.

%% Admission and explicit recovery mutate in this transaction. A coordinated
%% Journal departure needs the same authorization rechecked in its final write.
-spec lock_active_target_tx(any(), map(), pos_integer(), binary()) ->
    {ok, pos_integer()} | {error, term()}.
lock_active_target_tx(
    Conn,
    #{
        authentication := hmac,
        source_kind := integration_system,
        source_id := SystemId,
        organization_id := OrgId
    } = Ctx,
    WorkspaceId,
    ExternalId
) ->
    case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
        ok -> lock_workspace_target(Conn, OrgId, SystemId, WorkspaceId, ExternalId);
        {error, _} = Error -> Error
    end;
lock_active_target_tx(_, _, _, _) ->
    {error, forbidden}.

%% Use at each Journal departure phase, or as the explicit restoration guard
%% after T05 has acquired the workspace and membership locks in this transaction.
-spec authorize_target_tx(any(), map(), pos_integer(), binary(), pos_integer()) ->
    ok | {error, term()}.
authorize_target_tx(Conn, Ctx, WorkspaceId, ExternalId, ExpectedUid) ->
    case lock_active_target_tx(Conn, Ctx, WorkspaceId, ExternalId) of
        {ok, ExpectedUid} -> ok;
        {ok, _} -> {error, identity_not_mapped};
        {error, _} = Error -> Error
    end.

lock_workspace_target(Conn, OrgId, SystemId, WorkspaceId, ExternalId) ->
    case workspace_repo:internal_lock_tx(Conn, OrgId, WorkspaceId) of
        {ok, #{<<"status">> := <<"active">>, <<"owner_id">> := Owner}} ->
            lock_mapped_member(Conn, OrgId, SystemId, ExternalId, Owner);
        {ok, _} ->
            {error, resource_not_found};
        {error, not_found} ->
            {error, resource_not_found};
        {error, _} ->
            {error, internal_error}
    end.

lock_mapped_member(Conn, OrgId, SystemId, ExternalId, Owner) ->
    case
        enterprise_external_identity_repo:active_human_snapshot_tx(
            Conn, OrgId, integration_system, SystemId, ExternalId
        )
    of
        {ok, Owner} ->
            {error, invalid_request};
        {ok, Uid} when is_integer(Uid), Uid > 0 ->
            case
                organization_member_repo:find_active_for_share_tx(Conn, OrgId, Uid, <<"user_id">>)
            of
                {ok, _} -> {ok, Uid};
                {error, not_found} -> {error, identity_not_mapped};
                {error, _} -> {error, internal_error}
            end;
        {ok, inactive} ->
            {error, identity_not_mapped};
        {ok, _} ->
            {error, internal_error};
        {error, _} ->
            {error, internal_error}
    end.

%% The caller reserves the idempotency key before entering the multi-phase
%% departure. Successful audit and receipt writes occur in its final transaction.
-spec depart(map(), pos_integer(), binary(), command()) -> {ok, map()} | {error, term()}.
depart(Ctx, Workspace, Key, #{action := Action, external_user_id := External} = Cmd) when
    Action =:= suspend; Action =:= remove
->
    Preflight = elib_pg:with_tx(fun(Conn) ->
        lock_active_target_tx(Conn, Ctx, Workspace, External)
    end),
    case Preflight of
        {ok, Uid} -> depart_authorized(Ctx, Workspace, Uid, Key, Cmd);
        {error, _} = Error -> Error;
        {rollback, Reason} -> {error, Reason}
    end.

depart_authorized(Ctx, Workspace, Uid, Key, Cmd) ->
    depart_authorized(Ctx, Workspace, Uid, Key, undefined, Cmd, pg).

depart_authorized(
    Ctx, Workspace, Uid, Key, Digest, #{external_user_id := External} = Cmd, Authority
) ->
    Opts = #{
        authorize => fun(Conn) ->
            case departure_authority_tx(Conn, Authority) of
                ok -> authorize_target_tx(Conn, Ctx, Workspace, External, Uid);
                {error, _} = Error -> Error
            end
        end,
        before_write => departure_before_write(Authority, Ctx, Key, Digest),
        on_committed => fun(Conn, _Result) ->
            case complete_tx(Conn, Ctx, Workspace, Uid, Key, Cmd) of
                {ok, _} -> ok;
                {error, _} = Error -> Error
            end
        end
    },
    case workspace_journal_departure_logic:remove_member(Workspace, Uid, Opts) of
        Result when is_map(Result) ->
            ok = workspace_ds:member_removed(Result),
            {ok, response(Workspace, Cmd)};
        {already_removed, _} ->
            {error, already_removed};
        {error, {idempotent_replay, Status, Body}} when is_integer(Status), is_binary(Body) ->
            {replay, Status, Body};
        {error, {workspace_departure_authorization_denied, Reason}} ->
            case audit_pending_departure(Ctx, Workspace, Uid, Reason, Cmd) of
                ok ->
                    {error, Reason};
                {error, AuditError} ->
                    %% The denial is the authoritative outcome; a failed audit
                    %% write must not mask it as an internal error.
                    logger:warning(
                        "workspace departure audit failed; preserving denial reason",
                        #{
                            workspace_id => Workspace,
                            user_id => Uid,
                            denial_reason => Reason,
                            audit_error => AuditError
                        }
                    ),
                    {error, Reason}
            end;
        {error, _} = Error ->
            Error
    end.

%% PG authority must still hold in every departure transaction.
pg_departure_authority_tx(Conn) ->
    case enterprise_receipt_snapshot_repo:state(Conn) of
        {ok, pg} -> ok;
        _ -> {error, security_gate_closed}
    end.

departure_authority_tx(Conn, pg) ->
    pg_departure_authority_tx(Conn);
departure_authority_tx(Conn, sealed) ->
    case enterprise_receipt_snapshot_repo:state(Conn) of
        {ok, #{sealed_digest := <<_:32/binary>>}} -> ok;
        _ -> {error, security_gate_closed}
    end.

%% A sealed authority claims its Ra receipt in the final mutation transaction,
%% where it can share the PG xid with the completed receipt row. Multi-phase
%% departure phases only re-check the sealed snapshot.
departure_before_write(pg, _Ctx, _Key, _Digest) ->
    fun(_Conn) -> ok end;
departure_before_write(sealed, Ctx, Key, Digest) ->
    fun(Conn) -> sealed_departure_claim(Conn, Ctx, Key, Digest) end.

sealed_departure_claim(Conn, Ctx, Key, Digest) ->
    case enterprise_internal_idempotency:begin_tx(Conn, Ctx, ?RECEIPT_TYPE, Key, Digest) of
        {ok, inserted} ->
            ok;
        {ok, pending} ->
            {error, idempotency_conflict};
        {ok, replay, #{response_code := Status, response_body := Body}} when
            is_integer(Status), is_binary(Body)
        ->
            {error, {idempotent_replay, Status, Body}};
        {ok, replay, _} ->
            {error, security_gate_closed};
        {error, _} = Error ->
            Error
    end.

audit_pending_departure(Ctx, Workspace, Uid, Reason, #{action := Action}) ->
    Event = #{
        resource_type => <<"workspace">>,
        resource_id => Workspace,
        action => <<"workspace.member.departure_authorization_denied">>,
        actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
        detail => (enterprise_internal_auth:audit_detail(Ctx))#{
            user_id => Uid,
            requested_action => atom_to_binary(Action),
            reason => error_code(Reason),
            correlation_id => maps:get(correlation_id, Ctx, null)
        }
    },
    case
        elib_pg:with_tx(fun(Conn) ->
            enterprise_audit_event_repo:append_tx(Conn, maps:get(organization_id, Ctx), Event)
        end)
    of
        {ok, _} -> ok;
        {error, _} = Error -> Error;
        {rollback, RollbackReason} -> {error, {rollback, RollbackReason}}
    end.

%% Called only inside the transaction completing the membership mutation.
%% A callback failure must roll back the mutation, audit and receipt together.
-spec complete_tx(any(), map(), pos_integer(), pos_integer(), binary(), command()) ->
    {ok, binary()} | {error, term()}.
complete_tx(Conn, Ctx, WorkspaceId, Uid, Key, #{action := Action} = Command) ->
    Encoded = jsone:encode(response(WorkspaceId, Command)),
    Detail = (enterprise_internal_auth:audit_detail(Ctx))#{
        user_id => Uid,
        requested_action => atom_to_binary(Action),
        correlation_id => maps:get(correlation_id, Ctx, null)
    },
    Event = #{
        resource_type => <<"workspace">>,
        resource_id => WorkspaceId,
        action => <<"workspace.member.governed">>,
        actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
        detail => Detail
    },
    case enterprise_audit_event_repo:append_tx(Conn, maps:get(organization_id, Ctx), Event) of
        {ok, _} ->
            case
                enterprise_internal_idempotency:complete_tx(
                    Conn, Ctx, ?RECEIPT_TYPE, Key, WorkspaceId, 200, Encoded
                )
            of
                ok -> {ok, Encoded};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

-spec response(pos_integer(), command()) -> map().
response(WorkspaceId, #{action := Action, external_user_id := ExternalId}) ->
    #{
        <<"workspace_id">> => WorkspaceId,
        <<"external_user_id">> => ExternalId,
        <<"action">> => atom_to_binary(Action),
        <<"status">> => target_status(Action)
    }.

target_status(admit) -> <<"active">>;
target_status(restore) -> <<"active">>;
target_status(suspend) -> <<"removed">>;
target_status(remove) -> <<"removed">>.
