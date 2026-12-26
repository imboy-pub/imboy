-module(group_parent_authority_logic).
-moduledoc "Hold and recover committed C2G parent authority revisions.".

-export([
    hold/5,
    prepare_departure/7,
    prepare_revoked_departure/8,
    lock_departure_tx/2,
    stage_departure_tx/2,
    stage_initial_workspace_tx/4,
    recover_page/2
]).
-export([
    stage_workspace_tx/5,
    stage_channel_tx/5,
    initialize_workspace/6,
    initialize_channel/6,
    refresh_workspace_page/1,
    backfill_parent_roles_page/1
]).

initialize_workspace(Group, Epoch, Tenant, HighWater, Members, Timeout) ->
    initialize_parent(
        Group,
        Epoch,
        Tenant,
        HighWater,
        Members,
        Timeout,
        <<"workspace">>,
        fun stage_workspace_tx/5
    ).

initialize_channel(Group, Epoch, Tenant, HighWater, Members, Timeout) ->
    initialize_parent(
        Group,
        Epoch,
        Tenant,
        HighWater,
        Members,
        Timeout,
        <<"channel">>,
        fun stage_channel_tx/5
    ).

initialize_parent(Group, Epoch, Tenant, HighWater, Members, Timeout, Scope, Stage) ->
    Token =
        <<Scope/binary, "-initial:", (integer_to_binary(Group))/binary, ":",
            (integer_to_binary(Epoch))/binary>>,
    case msg_journal_route_group_read:supports_read_only_group_parent(Timeout) of
        {ok, ok, _} ->
            case
                elib_pg:with_tx(fun(Conn) ->
                    group_parent_authority_intent_repo:reserve_tx(Conn, Tenant, Group, Epoch, Token)
                end)
            of
                {ok, 1, State} when State =:= <<"reserved">>; State =:= <<"held">> ->
                    initialize_parent_hold(
                        Group, Epoch, Tenant, HighWater, Members, Token, Timeout, Stage
                    );
                {ok, 1, State} when State =:= <<"ready">>; State =:= <<"published">> ->
                    finish_initial_parent(Group, Epoch, Tenant, HighWater, Token, State, Timeout);
                {ok, _, _} ->
                    {error, group_parent_intent_conflict};
                {error, _} = Error ->
                    Error
            end;
        _ ->
            {error, group_parent_authority_unavailable}
    end.

initialize_parent_hold(Group, Epoch, Tenant, HighWater, Members, Token, Timeout, Stage) ->
    case
        msg_journal_route_group_write:activate_parent_group_baseline(
            Group, Tenant, Epoch, HighWater, Members, Token, Timeout
        )
    of
        {ok, {ok, Mapping}, _} ->
            case group_parent_authority_intent_repo:mark_held(Group, Epoch, 1, Token) of
                ok ->
                    case elib_pg:with_tx(fun(Conn) -> Stage(Conn, Group, Epoch, 1, Token) end) of
                        ok -> publish_initial_parent(Group, Epoch, Token, Mapping, Timeout);
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {ok, {error, Reason}, _} ->
            {error, Reason};
        _ ->
            {error, group_parent_authority_unavailable}
    end.

finish_initial_parent(Group, Epoch, Tenant, HighWater, Token, Status, Timeout) ->
    Partition = <<"c2g:", (integer_to_binary(Group))/binary>>,
    case msg_journal_route_lease:partition_cutover(Partition, Timeout) of
        {ok,
            {ok,
                #{tenant := Tenant, cutover_epoch := Epoch, legacy_high_water_seq := HighWater} =
                    Mapping},
            _} ->
            finish_initial_snapshot(Group, Epoch, Tenant, Token, Status, Mapping, Timeout);
        {ok, {error, Reason}, _} ->
            {error, Reason};
        _ ->
            {error, group_parent_authority_unavailable}
    end.

finish_initial_snapshot(Group, Epoch, Tenant, Token, <<"published">>, Mapping, Timeout) ->
    case
        msg_journal_route_group_read:group_parent_departure_ready(
            Tenant, Group, Epoch, Token, Timeout
        )
    of
        {ok, {ok, true}, _} -> {ok, Mapping};
        _ -> {error, group_parent_authority_unavailable}
    end;
finish_initial_snapshot(Group, Epoch, _, Token, <<"ready">>, Mapping, Timeout) ->
    publish_initial_parent(Group, Epoch, Token, Mapping, Timeout).

publish_initial_parent(Group, Epoch, Token, Mapping, Timeout) ->
    case group_parent_authority_intent_repo:pending_snapshot(Group, Epoch, 1, Token) of
        {ok, published} ->
            {ok, Mapping};
        {ok, Snapshot} ->
            case publish(Snapshot, Timeout) of
                ok -> {ok, Mapping};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

%% A published or already staged token may be retried safely, but must not
%% authorize running the original policy mutation again.
hold(Tenant, Group, Epoch, Token, Timeout) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            group_parent_authority_intent_repo:reserve_tx(Conn, Tenant, Group, Epoch, Token)
        end)
    of
        {ok, Revision, Status} when Status =:= <<"reserved">>; Status =:= <<"held">> ->
            case
                msg_journal_route_group_write:hold_group_parent_authority(
                    Tenant, Group, Epoch, Revision, Token, Timeout
                )
            of
                {ok, ok, _} ->
                    case
                        group_parent_authority_intent_repo:mark_held(Group, Epoch, Revision, Token)
                    of
                        ok -> {ok, held, Revision};
                        {error, _} = Error -> Error
                    end;
                Other ->
                    {error, {group_parent_hold_unconfirmed, Other}}
            end;
        {ok, Revision, <<"ready">>} ->
            {ok, ready, Revision};
        {ok, Revision, <<"published">>} ->
            {ok, published, Revision};
        {error, _} = Error ->
            Error
    end.

%% The caller checks the workspace operation's business constraints and uses
%% a token stable across retries. Every subsequent step uses this exact proof.
prepare_departure(Tenant, Group, Epoch, Uid, Version, Token, Timeout) ->
    case
        msg_journal_route_group_read:group_parent_departure_ready(
            Tenant, Group, Epoch, Token, Timeout
        )
    of
        {ok, {ok, true}, _} ->
            prepare_departure_ready(Tenant, Group, Epoch, Uid, Version, Token, Timeout);
        _ ->
            {error, group_parent_authority_unavailable}
    end.

prepare_departure_ready(Tenant, Group, Epoch, Uid, Version, Token, Timeout) ->
    case hold(Tenant, Group, Epoch, Token, Timeout) of
        {ok, held, Revision} ->
            case
                msg_journal_route_group_write:revoke_group_parent_member(
                    Tenant, Group, Epoch, Uid, Version, Revision, Token, Timeout
                )
            of
                {ok, {ok, Kind, _, _, Seq}, _} when Kind =:= committed; Kind =:= duplicate ->
                    fetch_departure(
                        Tenant, {Group, Epoch, Uid, Version + 1, Seq, Revision, Token}, Timeout
                    );
                Other ->
                    {error, {group_parent_revocation_unconfirmed, Other}}
            end;
        Other ->
            Other
    end.

%% An already projected self-leave still needs its parent grant removed.
prepare_revoked_departure(Tenant, Group, Epoch, Uid, Version, Seq, Token, Timeout) ->
    case hold(Tenant, Group, Epoch, Token, Timeout) of
        {ok, held, Revision} ->
            fetch_departure(Tenant, {Group, Epoch, Uid, Version, Seq, Revision, Token}, Timeout);
        Other ->
            Other
    end.

fetch_departure(Tenant, {Group, Epoch, Uid, Version, Seq, Revision, Token}, Timeout) ->
    case
        msg_journal_route_group_read:group_parent_departure_snapshot(
            Tenant, Group, Epoch, Revision, Token, Uid, Timeout
        )
    of
        {ok, {ok, Grants}, _} when is_map(Grants), not is_map_key(Uid, Grants) ->
            {ok, {Group, Epoch, Uid, Version, Seq, Revision, Token, Grants}};
        Other ->
            {error, {group_parent_departure_unconfirmed, Other}}
    end.

%% Acquire inside the eventual business transaction, before any changes.
lock_departure_tx(Conn, {Group, Epoch, Uid, Version, Seq, Revision, Token, _}) ->
    case
        group_parent_authority_intent_repo:lock_reservation_tx(Conn, Group, Epoch, Revision, Token)
    of
        ok ->
            group_parent_authority_intent_repo:verify_departure_projection_tx(
                Conn, Group, Epoch, Uid, Version, Seq
            );
        {error, _} = Error ->
            Error
    end.

%% The caller stages in the same transaction as the workspace member removal.
stage_departure_tx(Conn, {Group, Epoch, Uid, _, _, Revision, Token, Grants}) when
    is_map(Grants), not is_map_key(Uid, Grants)
->
    group_parent_authority_intent_repo:stage_tx(Conn, Group, Epoch, Revision, Token, Grants).

%% Only called for a previously reserved and confirmed revision-1 hold.
%% Scope mutations must be protected before this snapshot is used for admission.
stage_initial_workspace_tx(Conn, Group, Epoch, Token) ->
    stage_workspace_tx(Conn, Group, Epoch, 1, Token).

stage_workspace_tx(Conn, Group, Epoch, Revision, Token) ->
    stage_parent_tx(
        Conn,
        Group,
        Epoch,
        Revision,
        Token,
        fun group_parent_authority_intent_repo:workspace_grants_tx/4
    ).

stage_channel_tx(Conn, Group, Epoch, Revision, Token) ->
    stage_parent_tx(
        Conn,
        Group,
        Epoch,
        Revision,
        Token,
        fun group_parent_authority_intent_repo:channel_grants_tx/4
    ).

stage_parent_tx(Conn, Group, Epoch, Revision, Token, GrantsSource) ->
    case
        group_parent_authority_intent_repo:lock_reservation_tx(Conn, Group, Epoch, Revision, Token)
    of
        ok ->
            Ttl = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
            case is_integer(Ttl) andalso Ttl > 0 of
                true ->
                    case GrantsSource(Conn, Group, Epoch, Ttl * 1000) of
                        {ok, Grants} ->
                            group_parent_authority_intent_repo:stage_tx(
                                Conn, Group, Epoch, Revision, Token, Grants
                            );
                        {error, _} = Error ->
                            Error
                    end;
                false ->
                    {error, invalid_group_parent_grants}
            end;
        {error, _} = Error ->
            Error
    end.

%% Return a cursor even when an individual group fails, so the next page can
%% progress. After the last page the caller starts again at zero.
recover_page(AfterGroup, Timeout) ->
    case group_parent_authority_intent_repo:ready(AfterGroup, 16) of
        {ok, []} ->
            {ok, 0, []};
        {ok, Rows} ->
            {_, LastGroup, _, _, _, _} = lists:last(Rows),
            Failures = lists:filtermap(
                fun(Row) ->
                    case publish(Row, Timeout) of
                        ok -> false;
                        {error, Reason} -> {true, {element(2, Row), Reason}}
                    end
                end,
                Rows
            ),
            {ok, LastGroup, Failures};
        {error, _} = Error ->
            Error
    end.

publish({Tenant, Group, Epoch, Revision, Token, Grants}, Timeout) ->
    case
        msg_journal_route_group_write:publish_group_parent_authority(
            Tenant, Group, Epoch, Revision, Token, Grants, Timeout
        )
    of
        {ok, ok, _} ->
            group_parent_authority_intent_repo:mark_published(Group, Epoch, Revision, Token);
        Other ->
            {error, {group_parent_publish_unconfirmed, Other}}
    end.

refresh_workspace_page(Cursor) ->
    case application:get_env(imboy, journal_lease_ttl_seconds, 2040) of
        Ttl when is_integer(Ttl), Ttl > 0 -> refresh_workspace_page(Cursor, Ttl);
        _ -> {error, invalid_group_parent_grants}
    end.

refresh_workspace_page(Cursor, Ttl) ->
    case group_parent_authority_intent_repo:workspace_refresh_due(Cursor, max(1, Ttl div 3)) of
        {ok, []} ->
            {ok, 0, []};
        {ok, Rows} ->
            Failures = lists:filtermap(
                fun(
                    #{
                        <<"group_id">> := Group,
                        <<"cutover_epoch">> := Epoch,
                        <<"tenant">> := Tenant,
                        <<"scope">> := Scope
                    }
                ) ->
                    Token =
                        <<"workspace-refresh:",
                            (binary:encode_hex(crypto:strong_rand_bytes(16)))/binary>>,
                    case
                        elib_pg:with_tx(fun(Conn) ->
                            case
                                group_parent_authority_intent_repo:stage_parent_refresh_tx(
                                    Conn,
                                    Tenant,
                                    Group,
                                    Epoch,
                                    Token,
                                    Ttl * 1000,
                                    refresh_grants(Scope)
                                )
                            of
                                ok -> ok;
                                {error, Reason} -> throw({abort_tx, Reason})
                            end
                        end)
                    of
                        ok -> false;
                        {error, Reason} -> {true, {Group, Reason}}
                    end
                end,
                Rows
            ),
            #{<<"group_id">> := Last} = lists:last(Rows),
            {ok, Last, Failures};
        {error, _} = Error ->
            Error
    end.

backfill_parent_roles_page(Cursor) ->
    case group_parent_authority_intent_repo:parent_role_backfill_page(Cursor) of
        {ok, []} ->
            {ok, 0, []};
        {ok, Rows} ->
            Failures = lists:filtermap(
                fun(
                    #{
                        <<"group_id">> := Group,
                        <<"cutover_epoch">> := Epoch,
                        <<"tenant">> := Tenant,
                        <<"role_scope">> := RoleScope
                    }
                ) ->
                    Scope =
                        case RoleScope of
                            <<"workspace">> -> workspace;
                            <<"channel">> -> channel
                        end,
                    case
                        msg_journal_c2g_cutover_repo:ensure_parent_moderation_roles(
                            Tenant, Group, Epoch, 1000, Scope
                        )
                    of
                        ok -> false;
                        {error, Reason} -> {true, {Group, Reason}}
                    end
                end,
                Rows
            ),
            #{<<"group_id">> := Last} = lists:last(Rows),
            {ok, Last, Failures};
        {error, _} = Error ->
            Error
    end.

refresh_grants(<<"workspace">>) -> fun group_parent_authority_intent_repo:workspace_grants_tx/4;
refresh_grants(<<"personal">>) -> fun group_parent_authority_intent_repo:channel_grants_tx/4.
