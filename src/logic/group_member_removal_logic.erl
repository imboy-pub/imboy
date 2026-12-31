-module(group_member_removal_logic).
-moduledoc "Remove peers after ordinary HTTP authentication. Self-leave is a separate route.".
-export([remove/5, leave_id/1]).

-spec remove([pos_integer()], pos_integer(), pos_integer(), map(), map()) ->
    ok | {ok, map()} | {error, term()}.
remove(Members, Group, Actor, Req, State) ->
    case group_member_logic:journal_group_epoch(Group) of
        unowned ->
            case map_size(tenure_fields(maps:get(body, Req, #{}))) of
                0 -> remove_pg(Members, Group, Actor);
                _ -> {error, <<"membership_changed">>}
            end;
        {ok, Epoch} ->
            remove_owned(Members, Group, Epoch, Actor, Req, State);
        _ ->
            unavailable()
    end.

remove_owned(
    [_ | _] = Targets, Group, Epoch, Actor, Req, #{current_uid := Actor, current_did := Did} = State
) when
    length(Targets) =< 128, is_binary(Did), byte_size(Did) > 0
->
    case
        maps:get(jwt_purpose, State, human) =:= human andalso
            maps:get(did, Req) =:= Did andalso not lists:member(Actor, Targets) andalso
            length(lists:usort(Targets)) =:= length(Targets)
    of
        true ->
            case tenure(maps:get(body, Req), Epoch) of
                {AV, TV} ->
                    Rows = [
                        #{target => U, actor_version => AV, target_version => TV}
                     || U <- Targets
                    ],
                    Input =
                        case Rows of
                            [One] -> One;
                            _ -> Rows
                        end,
                    authorize(Group, Epoch, Actor, Input, TV, Did, Req);
                invalid ->
                    {error, <<"membership_changed">>}
            end;
        false ->
            unavailable()
    end;
remove_owned(_, _, _, _, _, _) ->
    unavailable().

tenure_fields(Body) ->
    maps:with(
        [<<"journal_member_epoch">>, <<"journal_actor_version">>, <<"journal_member_version">>],
        Body
    ).

%% Unversioned requests cannot be replayed against a later tenure.
tenure(Body, Epoch) ->
    case tenure_fields(Body) of
        Empty when map_size(Empty) =:= 0 -> {1, 1};
        #{
            <<"journal_member_epoch">> := E,
            <<"journal_actor_version">> := A,
            <<"journal_member_version">> := T
        } ->
            case {leave_id(E), leave_id(A), leave_id(T)} of
                {Epoch, AV, TV} when AV > 0, TV > 0 -> {AV, TV};
                _ -> invalid
            end;
        _ ->
            invalid
    end.

authorize(Group, Epoch, Actor, Input, TV, Did, Req) ->
    Authorization = maps:get(authorization, Req),
    try
        {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
        {ok, #{current_uid := Actor, auth_did := Did} = Identity} =
            auth_ds:native_journal_identity(Authorization),
        {ok, Auth} = msg_journal_ws_session:authorize_http(Identity),
        {ok, #{actor := Actor, device := Did, tenant := Tenant} = Proof} =
            msg_journal_ws_session:proof(Auth),
        Timeout = msg_journal_projector:timeout_ms(),
        Next = TV + 1,
        case
            result(
                msg_journal_route_group_write:remove_group_member(
                    Group, Epoch, Input, Proof, Timeout
                ),
                Next
            )
        of
            ok ->
                Targets =
                    case Input of
                        #{target := Uid} -> [Uid];
                        Rows when is_list(Rows) -> [Uid || #{target := Uid} <- Rows]
                    end,
                Visible = msg_journal_c2g_cutover_repo:await_revocations(
                    Group, Epoch, Targets, Next
                ),
                {ok, #{
                    <<"journal_member_epoch">> => Epoch,
                    <<"journal_member_version">> => Next,
                    <<"projection_pending">> => not Visible
                }};
            {error, _} = Error ->
                Error
        end
    catch
        error:{badmatch, _} -> unavailable();
        exit:_ -> unavailable()
    end.

result({ok, {ok, Kind, Next}, _}, Next) when Kind =:= revoked; Kind =:= already_revoked -> ok;
result({ok, {error, group_moderation_denied}, _}, _) -> {error, <<"permission_denied">>};
result({ok, {error, group_member_version_mismatch}, _}, _) -> {error, <<"membership_changed">>};
result(_, _) -> unavailable().

unavailable() -> {error, <<"service_unavailable">>}.

remove_pg([], _, _) ->
    ok;
remove_pg([Uid | Rest], Group, Actor) ->
    case group_member_logic:leave(Uid, Group, Actor) of
        ok -> remove_pg(Rest, Group, Actor);
        {error, _} = Error -> Error
    end.

-spec leave_id(term()) -> non_neg_integer().
leave_id(Id) when is_integer(Id), Id > 0, Id =< 16#7fffffffffffffff -> Id;
leave_id(<<First, _/binary>> = Bin) when First >= $1, First =< $9, byte_size(Bin) =< 19 ->
    try binary_to_integer(Bin) of
        Id -> leave_id(Id)
    catch
        error:badarg -> 0
    end;
leave_id(_) ->
    0.
