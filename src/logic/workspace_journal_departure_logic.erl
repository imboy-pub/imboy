-module(workspace_journal_departure_logic).
-moduledoc "Remove workspace membership after its WAL-owned child revocations project.".

-export([remove_member/2, remove_member/3, prepare_targets/3]).
-export([pending_departure/2, pending_departure_tx/3]).

%% remove_member/3 is the thin hook entry for callers that own extra state a
%% removal must stay consistent with (e.g. integration-system user mappings).
%% It keeps every rule of remove_member/2 and adds two caller-supplied hooks.
%% This module owns NO business rules (source / organization / owner protection
%% live in the caller's callbacks).
%%
%% == authorize :: fun((Conn) -> ok | {error, Reason}) ==
%%
%% Runs as the FIRST statement of every write transaction of this module,
%% before this module touches any row:
%%   * tx 1 (reserve_or_remove): before workspace_journal_departure_repo:
%%     reserve_tx/4, i.e. before the workspace_member row lock is taken.
%%   * tx 2 (finish): before workspace_journal_departure_repo:lock_current_tx/4.
%% The callback takes its own locks in the caller's global lock order and
%% validates; everything it locks stays pinned until the transaction ends.
%% It may pre-lock the workspace_member row itself (re-locking within the same
%% transaction is a no-op) and must never open a transaction of its own - it
%% receives this module's transaction Conn.
%%
%% GLOBAL LOCK ORDER (the only one; A-line and T05 callers must follow it):
%%   organization row (callback, FOR SHARE/UPDATE as needed)
%%   -> workspace row (FOR UPDATE)
%%   -> workspace_member row (FOR UPDATE, taken by reserve_tx / lock_current_tx)
%%   -> channel bindings
%%   -> group rows.
%% Rationale in-tree: organization_join_orchestrator.erl:29 (join lock order),
%% organization_member_logic:directory_remove_tx (authorize_tx first, org row
%% FOR UPDATE, then removal), and organization_journal_departure_logic:
%% remove_member/4:19,36 - the org-level twin of this hook, which likewise
%% validates as the first statement of reserve and finish.
%%
%% Rejection contract (phase-tagged since A REQUEST--0033):
%%   * tx 1 (before reserve_tx): {error, Reason} -> throw({abort_tx, Reason});
%%     the caller observes {error, Reason}. Nothing was written, no
%%     reservation exists (query pending_departure/2 to confirm: none).
%%   * tx 2 (finish, a pending reservation already exists): the caller
%%     observes {error, {workspace_departure_authorization_denied, Reason}}.
%%     The reservation from tx 1 stays pending (existing semantics); the
%%     caller can write a reconciliation audit only for this tagged shape,
%%     or query pending_departure/2 / pending_departure_tx/3 (read-only,
%%     unlocked) at any time for the authoritative pending state.
%% Other errors keep their existing shapes (e.g. workspace_journal_departure_pending).
%%
%% No hook holds any lock between the two transactions (the WAL window); the
%% tx 2 re-authorization is what guarantees "every write happens while the
%% authorization holds".
%%
%% == before_write :: fun((Conn) -> ok | {error, Reason}) ==
%%
%% Runs exactly once inside the FINAL write transaction, immediately before
%% the first membership mutation:
%%   * no-journal path: in tx 1, after reserve_tx/4 returned
%%     no_journal_groups and before workspace_ds:remove_member_tx/3;
%%   * journal path: in tx 2 (finish), after the reservation and departure
%%     proofs are locked and before bind_operation_tx/2, remove_member_tx/3,
%%     stage_departure_tx/2 and complete_tx/4.
%% Use it for authority that must be admitted in the same PG transaction as
%% the mutation and its on_committed receipt (e.g. sealed Ra receipt claim).
%% {error, Reason} -> require_ok turns it into throw({abort_tx, Reason}):
%% the whole transaction rolls back and nothing is mutated or completed.
%% Not called on the {already_removed, _} path.
%%
%% == on_committed :: fun((Conn, Result) -> ok | {error, Reason}) ==
%%
%% Runs INSIDE the same transaction, after this module's writes are done, with
%% the final result map (same shape as the /2 return: workspace_id, user_id,
%% status => <<"removed">>, affected_groups, affected_channels; on the journal
%% path affected_groups also carries the departure targets). Use it for audit
%% rows / idempotency receipts. {error, Reason} -> require_ok turns it into
%% throw({abort_tx, Reason}): the whole transaction rolls back and the member
%% stays active. Placement: no-journal path right after workspace_ds:
%% remove_member_tx/3 succeeds; journal path right after complete_tx/4
%% succeeds. Not called on the {already_removed, _} path.
%%
%% All hooks default to no-op, so remove_member/2 behaves exactly as before.

remove_member(Workspace, Uid) ->
    remove_member(Workspace, Uid, #{}).

remove_member(Workspace, Uid, Opts) when is_map(Opts) ->
    Authorize = maps:get(authorize, Opts, fun(_Conn) -> ok end),
    BeforeWrite = maps:get(before_write, Opts, fun(_Conn) -> ok end),
    OnCommitted = maps:get(on_committed, Opts, fun(_Conn, _Result) -> ok end),
    NewToken = binary:encode_hex(crypto:strong_rand_bytes(16)),
    case
        elib_pg:with_tx(fun(Conn) ->
            reserve_or_remove(
                Conn, Workspace, Uid, NewToken, Authorize, BeforeWrite, OnCommitted
            )
        end)
    of
        {journal_departure, #{completed := true, targets := Targets}} ->
            {already_removed,
                add_groups(
                    #{
                        workspace_id => Workspace,
                        user_id => Uid,
                        status => <<"removed">>,
                        affected_groups => [],
                        affected_channels => []
                    },
                    Targets
                )};
        {journal_departure, Plan} ->
            prepare(Workspace, Uid, Plan, Authorize, BeforeWrite, OnCommitted);
        Other ->
            Other
    end.

reserve_or_remove(Conn, Workspace, Uid, Token, Authorize, BeforeWrite, OnCommitted) ->
    ok = require_ok(Authorize(Conn)),
    case workspace_journal_departure_repo:reserve_tx(Conn, Workspace, Uid, Token) of
        {ok, no_journal_groups} ->
            ok = require_ok(BeforeWrite(Conn)),
            Result = workspace_ds:remove_member_tx(Conn, Workspace, Uid),
            ok = require_ok(OnCommitted(Conn, Result)),
            Result;
        {ok, #{completed := false} = Plan} ->
            ok = workspace_ds:ensure_removal_dependencies_tx(Conn, Workspace, Uid),
            {journal_departure, Plan};
        {ok, Plan} ->
            {journal_departure, Plan};
        {error, _} = Error ->
            Error
    end.

prepare(
    Workspace,
    Uid,
    #{token := Token, targets := Targets} = Plan,
    Authorize,
    BeforeWrite,
    OnCommitted
) ->
    case prepare_targets(Targets, Uid, Token) of
        {ok, Proofs} ->
            finish(Workspace, Uid, Plan, Proofs, Authorize, BeforeWrite, OnCommitted);
        {error, _} = Error ->
            Error
    end.

prepare_targets(Targets, Uid, Token) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
            case
                lists:all(
                    fun([Group, Epoch | _]) ->
                        Timeout = Deadline - erlang:monotonic_time(millisecond),
                        Timeout > 0 andalso
                            case
                                msg_journal_route_group_read:group_parent_departure_ready(
                                    Tenant, Group, Epoch, Token, Timeout
                                )
                            of
                                {ok, {ok, true}, _} -> true;
                                _ -> false
                            end
                    end,
                    Targets
                )
            of
                true ->
                    case prepare_groups(Targets, Tenant, Uid, Token, Deadline, []) of
                        {ok, _} = Ready -> Ready;
                        {error, _} -> {error, workspace_journal_departure_pending}
                    end;
                false ->
                    {error, workspace_journal_departure_pending}
            end;
        _ ->
            {error, workspace_journal_departure_pending}
    end.

prepare_groups([], _, _, _, _, Acc) ->
    {ok, lists:reverse(Acc)};
prepare_groups([Target | Rest], Tenant, Uid, Token, Deadline, Acc) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Timeout when Timeout > 0 ->
            case prepare_target(Target, Tenant, Uid, Token, Timeout) of
                {ok, Proof} -> prepare_groups(Rest, Tenant, Uid, Token, Deadline, [Proof | Acc]);
                Other -> {error, Other}
            end;
        _ ->
            {error, timeout}
    end.

prepare_target([Group, Epoch, Version], Tenant, Uid, Token, Timeout) ->
    group_parent_authority_logic:prepare_departure(
        Tenant, Group, Epoch, Uid, Version, Token, Timeout
    );
prepare_target([Group, Epoch, Version, Seq], Tenant, Uid, Token, Timeout) ->
    group_parent_authority_logic:prepare_revoked_departure(
        Tenant, Group, Epoch, Uid, Version, Seq, Token, Timeout
    ).

finish(
    Workspace,
    Uid,
    #{joined_at := Joined, targets := Targets, token := Token},
    Proofs,
    Authorize,
    BeforeWrite,
    OnCommitted
) ->
    elib_pg:with_tx(fun(Conn) ->
        ok = require_finish_authorize(Authorize(Conn)),
        case workspace_journal_departure_repo:lock_current_tx(Conn, Workspace, Uid, Joined) of
            {ok, #{token := Token, targets := Targets, completed := false}} ->
                lists:foreach(
                    fun(Proof) ->
                        case group_parent_authority_logic:lock_departure_tx(Conn, Proof) of
                            ok ->
                                ok;
                            {error, group_parent_revocation_not_projected} ->
                                throw({abort_tx, workspace_journal_departure_pending});
                            {error, Reason} ->
                                throw({abort_tx, Reason})
                        end
                    end,
                    Proofs
                ),
                ok = require_ok(BeforeWrite(Conn)),
                ok = require_ok(workspace_journal_departure_repo:bind_operation_tx(Conn, Token)),
                Result = workspace_ds:remove_member_tx(Conn, Workspace, Uid),
                lists:foreach(
                    fun(Proof) ->
                        require_ok(group_parent_authority_logic:stage_departure_tx(Conn, Proof))
                    end,
                    Proofs
                ),
                ok = require_ok(
                    workspace_journal_departure_repo:complete_tx(Conn, Workspace, Uid, Joined)
                ),
                FinalResult = add_groups(Result, Targets),
                ok = require_ok(OnCommitted(Conn, FinalResult)),
                FinalResult;
            _ ->
                {error, workspace_journal_departure_pending}
        end
    end).

add_groups(#{affected_groups := Existing} = Result, Targets) ->
    Groups = lists:usort(Existing ++ [#{group_id => Group} || [Group | _] <- Targets]),
    Result#{affected_groups := Groups}.

%% tx2（预约已存在）授权拒绝：带阶段标识，便于调用方只对已留存 pending
%% 的拒绝写对账审计；tx1 拒绝仍返回裸 Reason（此时零写入、无预约）。
require_finish_authorize(ok) ->
    ok;
require_finish_authorize({error, Reason}) ->
    throw({abort_tx, {workspace_departure_authorization_denied, Reason}}).

%% @doc 只读查询该成员是否存在未完成的离场预约（自开事务）。
-spec pending_departure(pos_integer(), pos_integer()) ->
    {pending, list()} | none | {error, term()}.
pending_departure(Workspace, Uid) ->
    elib_pg:with_tx(fun(Conn) -> pending_departure_tx(Conn, Workspace, Uid) end).

%% @doc 调用方已有事务连接时的只读查询（无锁）：{pending, Targets} | none | {error, Reason}。
-spec pending_departure_tx(any(), pos_integer(), pos_integer()) ->
    {pending, list()} | none | {error, term()}.
pending_departure_tx(Conn, Workspace, Uid) ->
    workspace_journal_departure_repo:pending_tx(Conn, Workspace, Uid).

require_ok(ok) -> ok;
require_ok({error, Reason}) -> throw({abort_tx, Reason}).
