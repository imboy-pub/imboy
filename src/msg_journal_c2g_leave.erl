-module(msg_journal_c2g_leave).
-moduledoc "Native self-leave for fenced ordinary groups.".

-export([route/4, peer_status/6]).

%% A recipient can only recheck its own WAL notice, never enumerate the group.
-spec peer_status(binary(), pos_integer(), pos_integer(), pos_integer(), pos_integer(), map()) ->
    {ok, map()} | {error, unavailable}.
peer_status(
    Id,
    Group,
    Actor,
    Epoch,
    Version,
    #{
        current_uid := Recipient,
        current_did := Did,
        journal_http_auth := #{current_uid := Recipient, auth_did := Did} = Auth
    } = State
) when
    is_integer(Recipient),
    Recipient > 0,
    Recipient =/= Actor,
    is_binary(Did),
    byte_size(Did) > 0
->
    try
        human = maps:get(jwt_purpose, State, human),
        {ok, #{actor := Recipient, device := Did, tenant := Tenant} = Proof} =
            msg_journal_ws_session:proof(Auth),
        Timeout = msg_journal_projector:timeout_ms(),
        {ok, {ok, Result}, _} = msg_journal_route_ops:peer_leave_status(
            Id, Tenant, Recipient, Group, Epoch, Actor, Version, Timeout
        ),
        {ok, Fresh} = msg_journal_ws_session:proof(Auth),
        true = msg_journal_ws_session:same_authority(Proof, Fresh),
        {ok, ok, _} = msg_journal_route_ops:check_session_lease(Fresh, Timeout),
        {ok, Current} = msg_journal_ws_session:proof(Auth),
        true = msg_journal_ws_session:same_authority(Fresh, Current),
        peer_result(Result)
    catch
        error:_ -> {error, unavailable};
        exit:_ -> {error, unavailable}
    end;
peer_status(_, _, _, _, _, _) ->
    {error, unavailable}.

peer_result(false) ->
    {ok, #{<<"current">> => false}};
peer_result(Version) when is_integer(Version), Version > 0 ->
    {ok, #{<<"current">> => true, <<"journal_member_version">> => integer_to_binary(Version)}};
peer_result(_) ->
    {error, unavailable}.

-spec route(pos_integer(), pos_integer(), binary() | undefined, map()) ->
    ok | {error, binary()}.
route(
    Group,
    Actor,
    _Authorization,
    #{
        current_did := Did, journal_http_auth := #{current_uid := Actor, auth_did := Did} = Auth
    } = State
) when
    is_integer(Group),
    Group > 0,
    is_integer(Actor),
    Actor > 0,
    is_binary(Did),
    byte_size(Did) > 0
->
    case maps:get(jwt_purpose, State, human) of
        human ->
            case msg_journal_ws_session:proof(Auth) of
                {ok, #{actor := Actor, device := Did, tenant := Tenant} = Proof} ->
                    leave_owned(Group, Actor, Tenant, Proof);
                _ ->
                    unavailable()
            end;
        _ ->
            unavailable()
    end;
route(_, _, _, _) ->
    unavailable().

leave_owned(Group, Actor, Tenant, Proof) ->
    Timeout = msg_journal_projector:timeout_ms(),
    Key = msg_archive_repo:conv_key(<<"c2g">>, Actor, Group),
    case msg_journal_route_lease:partition_cutover(Key, Timeout) of
        {ok, {ok, #{tenant := Tenant, cutover_epoch := Epoch}}, _} ->
            case
                msg_journal_route_group_read:personal_group_scope_ready(
                    Tenant, Group, Epoch, Timeout
                )
            of
                {ok, {ok, true}, _} -> leave(Group, Epoch, Proof, Timeout);
                _ -> unavailable()
            end;
        _ ->
            unavailable()
    end.

%% Unversioned client requests can only revoke the initial tenure. Ra rechecks
%% the lease and current owner rank when committing the membership change.
leave(Group, Epoch, Proof, Timeout) ->
    case msg_journal_route_group_write:leave_group(Group, Epoch, 1, Proof, Timeout) of
        {ok, {ok, revoked, 2}, _} ->
            ok;
        {ok, {ok, already_revoked, 2}, _} ->
            ok;
        {ok, {error, owner_must_transfer_or_disband}, _} ->
            {error, <<"owner_must_transfer_or_disband">>};
        _ ->
            unavailable()
    end.

unavailable() ->
    {error, <<"service_unavailable">>}.
