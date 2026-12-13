-module(group_journal_rejoin_logic).
-moduledoc "Submit a durably staged group rejoin and recover ambiguous Journal results.".

-export([
    submit/2,
    join_invited/4,
    stage_channel_tx/5,
    submit_channel_admission/1,
    recover_channel_admissions/1
]).

%% The QR route supplies only a verified issuer, never an issuer from raw
%% request fields. The PG fallback is selected only when no fence exists.
-spec join_invited(pos_integer(), pos_integer(), pos_integer(), binary()) ->
    {ok, journal_rejoined} | unowned | {error, term()}.
join_invited(Gid, Uid, Issuer, RequestId) ->
    case
        elib_pg:with_tx(
            fun(Conn) ->
                case group_member_ds:authorize_journal_rejoin_tx(Conn, Gid, Uid, Issuer) of
                    {ok, Epoch, Capacity} ->
                        stage_invited_tx(Conn, Gid, Epoch, Uid, Issuer, Capacity, RequestId);
                    Other ->
                        Other
                end
            end,
            [{reraise, false}]
        )
    of
        {ok, Key} ->
            case submit(Key, Issuer) of
                {ok, _, _} -> {ok, journal_rejoined};
                {error, _} = Error -> Error
            end;
        {rollback, {abort_tx, Reason}} ->
            {error, Reason};
        {rollback, {rollback, Reason}} ->
            {error, Reason};
        {rollback, Reason} ->
            {error, Reason};
        Other ->
            Other
    end.

stage_invited_tx(Conn, Gid, Epoch, Uid, Issuer, Capacity, RequestId) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            case imboy_journal:group_member_status(Gid, Tenant, Epoch, Issuer, timeout()) of
                {ok, {ok, active, IssuerVersion}, _} ->
                    stage_for_member_tx(
                        Conn, Tenant, Gid, Epoch, Uid, {Issuer, IssuerVersion, RequestId}, Capacity
                    );
                {ok, {ok, _, _}, _} ->
                    {error, invalid_group_invitation};
                {ok, {ok, absent}, _} ->
                    {error, invalid_group_invitation};
                _ ->
                    {error, group_rejoin_unavailable}
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end.

stage_for_member_tx(Conn, Tenant, Gid, Epoch, Uid, {Issuer, _, RequestId} = Authority, Capacity) ->
    case imboy_journal:group_rejoin_context(Tenant, Gid, Epoch, Uid, timeout()) of
        {ok, {ok, Version, Position}, _} ->
            Key = {Gid, Epoch, Uid, Version},
            case group_rejoin_intent_repo:stage_tx(Conn, Key, Authority, {Capacity, Position}) of
                {ok, _} -> {ok, Key};
                {error, _} = Error -> Error
            end;
        {ok, {error, group_member_version_mismatch}, _} ->
            case imboy_journal:group_member_status(Gid, Tenant, Epoch, Uid, timeout()) of
                {ok, {ok, active, Version}, _} when Version > 2 ->
                    Key = {Gid, Epoch, Uid, Version - 1},
                    case
                        group_rejoin_intent_repo:matches_request_tx(Conn, Key, Issuer, RequestId)
                    of
                        ok -> {ok, Key};
                        {error, _} = Error -> Error
                    end;
                {ok, {ok, _, _}, _} ->
                    {error, group_member_version_mismatch};
                {ok, {ok, absent}, _} ->
                    {error, group_member_version_mismatch};
                _ ->
                    {error, group_rejoin_unavailable}
            end;
        _ ->
            {error, group_rejoin_unavailable}
    end.

%% The caller holds the channel and group locks and has checked current entitlement.
%% Ra still requires a published parent grant for this exact revoked generation.
stage_channel_tx(Conn, Gid, Epoch, Uid, Capacity) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            case imboy_journal:group_member_status(Gid, Tenant, Epoch, Uid, timeout()) of
                {ok, {ok, active, _}, _} ->
                    case
                        imboy_journal:check_group_parent_authority(
                            Tenant, Gid, Epoch, Uid, timeout()
                        )
                    of
                        {ok, {ok, _, _}, _} -> already_member;
                        {ok, {error, Reason}, _} -> {error, Reason};
                        _ -> {error, group_rejoin_unavailable}
                    end;
                {ok, {ok, revoked, Version}, _} ->
                    stage_channel_rejoin_tx(Conn, Tenant, Gid, Epoch, Uid, Capacity, Version);
                {ok, {ok, absent}, _} ->
                    stage_channel_admission_tx(Conn, Tenant, Gid, Epoch, Uid, Capacity);
                _ ->
                    {error, group_rejoin_unavailable}
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end.

stage_channel_admission_tx(Conn, Tenant, Gid, Epoch, Uid, Capacity) ->
    case imboy_journal:supports_channel_admission(timeout()) of
        {ok, ok, _} -> reserve_channel_admission_tx(Conn, Tenant, Gid, Epoch, Uid, Capacity);
        _ -> {error, group_rejoin_unavailable}
    end.

reserve_channel_admission_tx(Conn, Tenant, Gid, Epoch, Uid, Capacity) ->
    Token = <<"channel-admit:", (binary:encode_hex(crypto:strong_rand_bytes(16)))/binary>>,
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_channel_admission_intent AS i ",
            "(group_id,cutover_epoch,user_id,token,max_members) ",
            "SELECT $1,$2,$3,$4,$5 WHERE NOT EXISTS ",
            "(SELECT 1 FROM public.group_member WHERE group_id=$1 AND user_id=$3) ",
            "ON CONFLICT (group_id,cutover_epoch,user_id) DO NOTHING">>,
    case elib_pg:execute(Conn, Sql, [Gid, Epoch, Uid, Token, Capacity]) of
        {ok, _} -> read_channel_admission_tx(Conn, Tenant, Gid, Epoch, Uid);
        {error, _} = Error -> Error
    end.

read_channel_admission_tx(Conn, Tenant, Gid, Epoch, Uid) ->
    Sql =
        <<"SELECT max_members,token FROM public.msg_journal_c2g_channel_admission_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3">>,
    case elib_pg:query(Conn, Sql, [Gid, Epoch, Uid]) of
        {ok, [#{<<"max_members">> := Capacity, <<"token">> := Token}]} ->
            case group_parent_authority_intent_repo:reserve_tx(Conn, Tenant, Gid, Epoch, Token) of
                {ok, _, _} -> {channel_admission, {Tenant, Gid, Epoch, Uid, Capacity, Token}};
                {error, _} = Error -> Error
            end;
        {ok, []} ->
            {error, channel_admission_member_history_conflict};
        {error, _} = Error ->
            Error
    end.

submit_channel_admission({Tenant, Gid, Epoch, Uid, Capacity, Token}) ->
    Timeout = timeout(),
    case group_parent_authority_logic:hold(Tenant, Gid, Epoch, Token, Timeout) of
        {ok, held, Revision} ->
            submit_held_admission(Tenant, Gid, Epoch, Uid, Capacity, Token, Revision, Timeout);
        {ok, ready, _} ->
            {error, channel_admission_projection_pending};
        {ok, published, _} ->
            {error, channel_admission_projection_pending};
        {error, _} = Error ->
            Error
    end.

recover_channel_admissions(Tenant) ->
    Sql =
        <<"SELECT a.group_id,a.cutover_epoch,a.user_id,a.max_members,a.token ",
            "FROM public.msg_journal_c2g_channel_admission_intent a ",
            "JOIN public.msg_journal_c2g_parent_authority_intent i ",
            "ON i.group_id=a.group_id AND i.cutover_epoch=a.cutover_epoch AND i.token=a.token ",
            "WHERE i.tenant=$1 AND i.state IN ('reserved','held') ORDER BY i.reserved_at,a.group_id LIMIT 16">>,
    case elib_pg:query(Sql, [Tenant]) of
        {ok, Rows} ->
            lists:foreach(
                fun(
                    #{
                        <<"group_id">> := Gid,
                        <<"cutover_epoch">> := Epoch,
                        <<"user_id">> := Uid,
                        <<"max_members">> := Capacity,
                        <<"token">> := Token
                    }
                ) ->
                    _ = submit_channel_admission({Tenant, Gid, Epoch, Uid, Capacity, Token})
                end,
                Rows
            );
        {error, Reason} ->
            logger:debug("channel admission recovery deferred reason=~p", [Reason])
    end.

submit_held_admission(Tenant, Gid, Epoch, Uid, Capacity, Token, Revision, Timeout) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        Sql = <<"SELECT c.id FROM public.channel c WHERE c.discussion_group_id=$1 FOR UPDATE">>,
        case elib_pg:query(Conn, Sql, [Gid]) of
            {ok, [#{<<"id">> := Channel}]} ->
                lock_channel_admission_tx(
                    Conn, Tenant, Gid, Epoch, Uid, Capacity, Token, Revision, Timeout, Channel
                );
            {error, _} = Error ->
                Error;
            _ ->
                {error, channel_admission_scope_changed}
        end
    end),
    case Result of
        {rejected, Reason} -> {error, Reason};
        pending -> {error, channel_admission_projection_pending};
        {error, _} = Error -> Error
    end.

lock_channel_admission_tx(
    Conn, Tenant, Gid, Epoch, Uid, Capacity, Token, Revision, Timeout, Channel
) ->
    Sql =
        <<"SELECT token FROM public.msg_journal_c2g_channel_admission_intent ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 AND token=$4">>,
    case elib_pg:query(Conn, Sql, [Gid, Epoch, Uid, Token]) of
        {ok, [_]} ->
            case imboy_journal:group_member_status(Gid, Tenant, Epoch, Uid, Timeout) of
                {ok, {ok, absent}, _} ->
                    apply_channel_admission_tx(
                        Conn, Tenant, Gid, Epoch, Uid, Capacity, Token, Revision, Timeout, Channel
                    );
                {ok, {ok, active, 1}, _} ->
                    pending;
                _ ->
                    {error, group_rejoin_unavailable}
            end;
        {ok, []} ->
            {error, channel_admission_intent_changed};
        {error, _} = Error ->
            Error
    end.

apply_channel_admission_tx(
    Conn, Tenant, Gid, Epoch, Uid, Capacity, Token, Revision, Timeout, Channel
) ->
    Eligible =
        try micro_community_binding_repo:read_tx(Conn, Uid, Channel) of
            {ok, #{discussion_group_id := Gid}} -> true
        catch
            throw:{rollback, forbidden} -> false
        end,
    case Eligible of
        false ->
            release_channel_admission_tx(
                Conn, Gid, Epoch, Revision, Token, discussion_access_denied
            );
        true ->
            case
                imboy_journal:admit_channel_group_member(
                    Tenant,
                    Gid,
                    Epoch,
                    Uid,
                    Capacity,
                    Revision,
                    Token,
                    Timeout
                )
            of
                {ok, {ok, Outcome, _, _, _}, _} when Outcome =:= committed; Outcome =:= duplicate ->
                    pending;
                {ok, {error, group_member_capacity_exceeded = Reason}, _} ->
                    release_channel_admission_tx(Conn, Gid, Epoch, Revision, Token, Reason);
                {ok, {error, Reason}, _} ->
                    {error, Reason};
                _ ->
                    {error, group_rejoin_unavailable}
            end
    end.

release_channel_admission_tx(Conn, Gid, Epoch, Revision, Token, Reason) ->
    case group_parent_authority_logic:stage_channel_tx(Conn, Gid, Epoch, Revision, Token) of
        ok ->
            Sql = <<"DELETE FROM public.msg_journal_c2g_channel_admission_intent WHERE token=$1">>,
            case elib_pg:execute(Conn, Sql, [Token]) of
                {ok, 1} -> {rejected, Reason};
                {error, _} = Error -> Error;
                _ -> {error, channel_admission_intent_changed}
            end;
        {error, _} = Error ->
            Error
    end.

stage_channel_rejoin_tx(Conn, Tenant, Gid, Epoch, Uid, Capacity, Version) ->
    Sql =
        <<"SELECT 1 AS ordinary FROM public.group_member WHERE group_id=$1 ",
            "AND user_id=$2 AND status=1 AND role=1">>,
    case elib_pg:query(Conn, Sql, [Gid, Uid]) of
        {ok, [#{<<"ordinary">> := 1}]} ->
            RequestId = crypto:hash(
                sha256,
                term_to_binary(
                    {channel_discussion_self, Gid, Epoch, Uid, Version}, [deterministic]
                )
            ),
            stage_for_member_tx(Conn, Tenant, Gid, Epoch, Uid, {Uid, 0, RequestId}, Capacity);
        {ok, _} ->
            {error, journal_rejoin_requires_ordinary_member};
        {error, _} = Error ->
            Error
    end.

%% Call after the authenticated admission transaction commits. A repeated
%% attempt must use the same revoked generation and authorized caller.
-spec submit(group_rejoin_intent_repo:generation_key(), pos_integer()) ->
    {ok, binary(), pos_integer()} | {error, term()}.
submit(Key, Authorizer) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            case group_rejoin_intent_repo:fetch(Key, Authorizer) of
                {ok, Capacity, Position, Authority} ->
                    submit_intent(Tenant, Key, Capacity, Position, Authority, true);
                {error, _} = Error ->
                    Error
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end.

submit_intent(Tenant, {Group, Epoch, Uid, Version} = Key, Capacity, Position, Authority, Retry) ->
    case
        imboy_journal:rejoin_group(
            Tenant, Group, Epoch, Uid, Version, Position, Capacity, Authority, timeout()
        )
    of
        {ok, {ok, Outcome, Id, _, Seq}, _} when Outcome =:= committed; Outcome =:= duplicate ->
            {ok, Id, Seq};
        {ok, {error, group_rejoin_position_changed}, _} when Retry ->
            retry_at_current_position(Tenant, Key, Capacity, Position, Authority);
        {ok, {error, Reason}, _} ->
            {error, Reason};
        _ ->
            {error, group_rejoin_unavailable}
    end.

retry_at_current_position(Tenant, {Group, Epoch, Uid, Version} = Key, Capacity, Old, Authority) ->
    case imboy_journal:group_rejoin_context(Tenant, Group, Epoch, Uid, timeout()) of
        {ok, {ok, Version, New}, _} when New > Old ->
            case
                elib_pg:with_tx(fun(Conn) ->
                    group_rejoin_intent_repo:advance_position_tx(Conn, Key, Old, New)
                end)
            of
                ok -> submit_intent(Tenant, Key, Capacity, New, Authority, false);
                {error, _} = Error -> Error;
                _ -> {error, group_rejoin_unavailable}
            end;
        {ok, {ok, _, _}, _} ->
            {error, group_rejoin_intent_changed};
        {ok, {error, Reason}, _} ->
            {error, Reason};
        _ ->
            {error, group_rejoin_unavailable}
    end.

timeout() ->
    msg_journal_projector:timeout_ms().
