-module(workspace_journal_departure_logic).
-moduledoc "Remove workspace membership after its WAL-owned child revocations project.".

-export([remove_member/2, prepare_targets/3]).

remove_member(Workspace, Uid) ->
    NewToken = binary:encode_hex(crypto:strong_rand_bytes(16)),
    case elib_pg:with_tx(fun(Conn) -> reserve_or_remove(Conn, Workspace, Uid, NewToken) end) of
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
            prepare(Workspace, Uid, Plan);
        Other ->
            Other
    end.

reserve_or_remove(Conn, Workspace, Uid, Token) ->
    case workspace_journal_departure_repo:reserve_tx(Conn, Workspace, Uid, Token) of
        {ok, no_journal_groups} ->
            workspace_ds:remove_member_tx(Conn, Workspace, Uid);
        {ok, #{completed := false} = Plan} ->
            ok = workspace_ds:ensure_removal_dependencies_tx(Conn, Workspace, Uid),
            {journal_departure, Plan};
        {ok, Plan} ->
            {journal_departure, Plan};
        {error, _} = Error ->
            Error
    end.

prepare(Workspace, Uid, #{token := Token, targets := Targets} = Plan) ->
    case prepare_targets(Targets, Uid, Token) of
        {ok, Proofs} -> finish(Workspace, Uid, Plan, Proofs);
        {error, _} = Error -> Error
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
                                imboy_journal:group_parent_departure_ready(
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

finish(Workspace, Uid, #{joined_at := Joined, targets := Targets, token := Token}, Proofs) ->
    elib_pg:with_tx(fun(Conn) ->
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
                add_groups(Result, Targets);
            _ ->
                {error, workspace_journal_departure_pending}
        end
    end).

add_groups(#{affected_groups := Existing} = Result, Targets) ->
    Groups = lists:usort(Existing ++ [#{group_id => Group} || [Group | _] <- Targets]),
    Result#{affected_groups := Groups}.

require_ok(ok) -> ok;
require_ok({error, Reason}) -> throw({abort_tx, Reason}).
