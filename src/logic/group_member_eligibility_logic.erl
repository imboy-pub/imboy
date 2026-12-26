-module(group_member_eligibility_logic).

-moduledoc "将批量入群资格评估转换为 App 选人所需的只读结果。".

-export([evaluate/4, project/2]).

-type evaluation() :: #{
    organization_id => pos_integer(),
    eligible := [pos_integer()],
    will_join_workspace := [pos_integer()],
    already_group_member := [pos_integer()],
    rejected := [{term(), term()}]
}.

-spec evaluate(pos_integer(), pos_integer(), pos_integer() | undefined, [pos_integer()]) ->
    {ok, [map()]} | {error, term()}.
evaluate(Actor, WsId, Gid, Uids) ->
    case authorize(Actor, WsId, Gid) of
        ok ->
            Result = elib_pg:with_tx(fun(Conn) ->
                case
                    group_member_admission_ds:evaluate_batch_tx(
                        Conn, WsId, Gid, Uids, #{scope => app_jwt}
                    )
                of
                    {ok, Evaluation} -> {ok, project(Uids, Evaluation)};
                    {error, _} = Error -> Error
                end
            end),
            %% Recheck permission before returning the advisory result.
            case authorize(Actor, WsId, Gid) of
                ok -> evaluation_result(Result);
                {error, _} = Denied -> Denied
            end;
        {error, _} = Error ->
            Error
    end.

evaluation_result({rollback, Reason}) -> {error, Reason};
evaluation_result(Result) -> Result.

authorize(Actor, WsId, undefined) ->
    workspace_logic:ensure_can_create_resource(WsId, Actor);
authorize(Actor, WsId, Gid) ->
    case group_logic:find_by_id(Gid, <<"workspace_id,scope,status">>) of
        #{<<"workspace_id">> := WsId, <<"scope">> := <<"workspace">>, <<"status">> := 1} ->
            case group_member_logic:find_by_gid_and_uid(Gid, Actor, <<"gm.id">>) of
                Member when map_size(Member) > 0 -> ok;
                _ -> {error, forbidden}
            end;
        _ ->
            {error, forbidden}
    end.

-spec project([pos_integer()], evaluation()) -> [map()].
project(Uids, #{
    eligible := Eligible,
    will_join_workspace := Backfill,
    already_group_member := Already,
    rejected := Rejected
}) ->
    EligibleSet = sets:from_list(Eligible),
    BackfillSet = sets:from_list(Backfill),
    AlreadySet = sets:from_list(Already),
    Reasons = maps:from_list([{Uid, eligibility_reason(Reason)} || {Uid, Reason} <- Rejected]),
    lists:map(
        fun(Uid) ->
            Reason = maps:get(Uid, Reasons, null),
            AlreadyMember = sets:is_element(Uid, AlreadySet),
            CanSelect =
                Reason =:= null andalso not AlreadyMember andalso sets:is_element(Uid, EligibleSet),
            #{
                <<"user_id">> => Uid,
                <<"eligible">> => CanSelect,
                <<"will_join_workspace">> => CanSelect andalso sets:is_element(Uid, BackfillSet),
                <<"already_group_member">> => AlreadyMember,
                <<"reason">> => Reason
            }
        end,
        lists:uniq(Uids)
    ).

%% Advisory reads must keep a rejected user unselectable even when the
%% evaluator returns a structured internal reason.
eligibility_reason(Reason) when is_atom(Reason) -> atom_to_binary(Reason);
eligibility_reason(_) -> <<"eligibility_unavailable">>.
