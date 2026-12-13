-module(organization_journal_departure_logic).
-moduledoc "Commit organization departure after each fenced child revocation reaches PostgreSQL.".

-export([remove_member/4]).

remove_member(Org, Uid, Validate, Mutate) ->
    Token = binary:encode_hex(crypto:strong_rand_bytes(16)),
    case elib_pg:with_tx(fun(Conn) -> reserve(Conn, Org, Uid, Token, Validate, Mutate) end) of
        {organization_journal_departure, #{targets := Targets, token := Stable} = Plan} ->
            case workspace_journal_departure_logic:prepare_targets(Targets, Uid, Stable) of
                {ok, Proofs} -> finish(Org, Uid, Plan, Validate, Mutate, Proofs);
                {error, _} -> {error, organization_journal_departure_pending}
            end;
        Other ->
            Other
    end.

reserve(Conn, Org, Uid, Token, Validate, Mutate) ->
    ok = Validate(Conn),
    case organization_journal_departure_repo:reserve_tx(Conn, Org, Uid, Token) of
        {ok, no_journal_groups} ->
            Mutate(Conn);
        {ok, #{completed := false} = Plan} ->
            ok = workspace_ds:ensure_organization_removal_dependencies_tx(Conn, Org, Uid),
            {organization_journal_departure, Plan};
        {ok, #{completed := true}} ->
            {error, member_not_active};
        {error, _} = Error ->
            Error
    end.

finish(
    Org, Uid, #{joined_at := Joined, token := Token, targets := Targets}, Validate, Mutate, Proofs
) ->
    elib_pg:with_tx(fun(Conn) ->
        ok = Validate(Conn),
        case organization_journal_departure_repo:lock_current_tx(Conn, Org, Uid, Joined) of
            {ok, #{token := Token, targets := Targets, completed := false}} ->
                finish_locked(Conn, Org, Uid, Joined, Token, Targets, Mutate, Proofs);
            _ ->
                {error, organization_journal_departure_pending}
        end
    end).

finish_locked(Conn, Org, Uid, Joined, Token, Targets, Mutate, Proofs) ->
    case workspace_journal_departure_repo:targets_tx(Conn, {organization, Org}, Uid) of
        {ok, Current} -> validate_target_scope(Targets, Current);
        {error, Reason} -> abort(Reason)
    end,
    lists:foreach(
        fun(Proof) ->
            case group_parent_authority_logic:lock_departure_tx(Conn, Proof) of
                ok ->
                    ok;
                {error, group_parent_revocation_not_projected} ->
                    abort(organization_journal_departure_pending);
                {error, Reason1} ->
                    abort(Reason1)
            end
        end,
        Proofs
    ),
    ok = require_ok(workspace_journal_departure_repo:bind_operation_tx(Conn, Token)),
    case Mutate(Conn) of
        {ok, _} = Result ->
            lists:foreach(
                fun(Proof) ->
                    ok = require_ok(group_parent_authority_logic:stage_departure_tx(Conn, Proof))
                end,
                Proofs
            ),
            ok = require_ok(
                organization_journal_departure_repo:complete_tx(Conn, Org, Uid, Joined)
            ),
            Result;
        {error, Reason2} ->
            abort(Reason2)
    end.

validate_target_scope(Targets, Current) ->
    case
        [{Group, Epoch} || [Group, Epoch | _] <- Targets] =:=
            [{Group, Epoch} || [Group, Epoch | _] <- Current]
    of
        true -> ok;
        false -> abort(organization_journal_departure_pending)
    end.

require_ok(ok) -> ok;
require_ok({error, Reason}) -> abort(Reason).

abort(Reason) -> throw({abort_tx, Reason}).
