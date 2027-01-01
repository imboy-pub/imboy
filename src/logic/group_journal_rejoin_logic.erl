-module(group_journal_rejoin_logic).
-moduledoc "Submit a durably staged group rejoin and recover ambiguous Journal results.".

-include_lib("epgsql/include/epgsql.hrl").

-export([
    submit/2,
    join_invited/4,
    stage_channel_tx/5,
    submit_channel_admission/1,
    recover_channel_admissions/1,
    join_admission/5,
    submit_member_admission/2,
    recover_member_admissions/1
]).

%% The QR route supplies only a verified issuer, never an issuer from raw
%% request fields. The PG fallback is selected only when no fence exists.
-spec join_invited(pos_integer(), pos_integer(), pos_integer(), binary()) ->
    ok | {ok, journal_rejoined} | unowned | {error, term()}.
join_invited(Gid, Uid, Issuer, RequestId) ->
    case
        elib_pg:with_tx(
            fun(Conn) ->
                case group_member_ds:authorize_journal_rejoin_tx(Conn, Gid, Uid, Issuer) of
                    {ok, Epoch, Capacity} ->
                        stage_invited_tx(Conn, Gid, Epoch, Uid, Issuer, Capacity, RequestId, true);
                    {self_read_candidate, Epoch} when Uid =:= Issuer ->
                        read_original_self_member(Gid, Epoch, Uid);
                    Other ->
                        Other
                end
            end,
            [{reraise, false}]
        )
    of
        {ok, {workspace_qr, Key, Authority, Publication}} ->
            case workspace_qr_rejoin_authority:publish(Publication) of
                ok ->
                    case submit_workspace_qr(Key, Authority) of
                        {ok, _, _} -> {ok, journal_rejoined};
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error -> Error
            end;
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

%% No admission intent or append is reachable from the non-ordinary self-read
%% tag. Later generations keep the existing ordinary request-matching contract.
read_original_self_member(Gid, Epoch, Uid) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            case msg_journal_route_group_read:group_member_status(Gid, Tenant, Epoch, Uid, timeout()) of
                {ok, {ok, active, 1}, _} -> ok;
                {ok, {ok, _, _}, _} -> {error, invalid_group_invitation};
                {ok, {ok, absent}, _} -> {error, invalid_group_invitation};
                _ -> {error, group_rejoin_unavailable}
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end.

stage_invited_tx(Conn, Gid, Epoch, Uid, Issuer, Capacity, RequestId) ->
    stage_invited_tx(Conn, Gid, Epoch, Uid, Issuer, Capacity, RequestId, false).

stage_invited_tx(Conn, Gid, Epoch, Uid, Issuer, Capacity, RequestId, QR) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            case
                msg_journal_route_group_read:group_member_status(
                    Gid, Tenant, Epoch, Issuer, timeout()
                )
            of
                %% An original member scanning their own verified QR only reads
                %% their current card. Later generations retain request matching.
                {ok, {ok, active, 1}, _} when Issuer =:= Uid ->
                    ok;
                {ok, {ok, active, IssuerVersion}, _} ->
                    stage_for_member_tx(
                        Conn, Tenant, Gid, Epoch, Uid, {Issuer, IssuerVersion, RequestId}, Capacity, QR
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

stage_for_member_tx(Conn, Tenant, Gid, Epoch, Uid, Authority, Capacity) ->
    stage_for_member_tx(Conn, Tenant, Gid, Epoch, Uid, Authority, Capacity, false).

stage_for_member_tx(Conn, Tenant, Gid, Epoch, Uid, {Issuer, _, RequestId} = Authority, Capacity, QR) ->
    case msg_journal_route_group_read:group_rejoin_context(Tenant, Gid, Epoch, Uid, timeout()) of
        {ok, {ok, Version, Position}, _} ->
            Key = {Gid, Epoch, Uid, Version},
            case group_rejoin_intent_repo:stage_tx(Conn, Key, Authority, {Capacity, Position}) of
                {ok, _} ->
                    stage_qr_authority(Conn, Tenant, Key, Authority, QR, revoked);
                {error, _} = Error -> Error
            end;
        {ok, {error, group_member_version_mismatch}, _} ->
            case
                msg_journal_route_group_read:group_member_status(Gid, Tenant, Epoch, Uid, timeout())
            of
                {ok, {ok, active, Version}, _} when Version > 2 ->
                    Key = {Gid, Epoch, Uid, Version - 1},
                    case
                        group_rejoin_intent_repo:matches_request_tx(Conn, Key, Issuer, RequestId)
                    of
                        ok ->
                            stage_qr_authority(Conn, Tenant, Key, Authority, QR, active);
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

%% Only the verified QR entry stages a targeted workspace parent grant.
%% Other admission routes retain their existing authority contract.
stage_qr_authority(Conn, Tenant, Key, Authority, true, Status) ->
    case workspace_qr_rejoin_authority:stage_tx(Conn, Tenant, Key, Authority, Status) of
        {error, Reason} -> elib_pg:abort({abort_tx, Reason});
        Result -> Result
    end;
stage_qr_authority(_, _, Key, _, false, _) ->
    {ok, Key}.

%% The caller holds the channel and group locks and has checked current entitlement.
%% Ra still requires a published parent grant for this exact revoked generation.
stage_channel_tx(Conn, Gid, Epoch, Uid, Capacity) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            case
                msg_journal_route_group_read:group_member_status(Gid, Tenant, Epoch, Uid, timeout())
            of
                {ok, {ok, active, _}, _} ->
                    case
                        msg_journal_route_group_read:check_group_parent_authority(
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
    case msg_journal_route_ops:supports_channel_admission(timeout()) of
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
            case
                msg_journal_route_group_read:group_member_status(Gid, Tenant, Epoch, Uid, Timeout)
            of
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
                msg_journal_route_group_write:admit_channel_group_member(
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

submit_workspace_qr(Key, {workspace_inviter, Issuer, IV, _, _, _} = Authority) ->
    submit_workspace_qr(Key, Issuer, IV, Authority);
submit_workspace_qr(Key, {workspace_inviter_replay, Issuer, IV, _} = Authority) ->
    submit_workspace_qr(Key, Issuer, IV, Authority).

submit_workspace_qr(Key, Issuer, IssuerVersion, Authority) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            case group_rejoin_intent_repo:fetch(Key, Issuer) of
                {ok, Capacity, Position, {inviter, Issuer, IssuerVersion}} ->
                    submit_intent(Tenant, Key, Capacity, Position, Authority, true);
                {error, _} = Error -> Error;
                _ -> {error, invalid_group_invitation}
            end;
        _ -> {error, journal_tenant_unavailable}
    end.

submit_intent(Tenant, {Group, Epoch, Uid, Version} = Key, Capacity, Position, Authority, Retry) ->
    case
        msg_journal_route_group_write:rejoin_group(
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
    case msg_journal_route_group_read:group_rejoin_context(Tenant, Group, Epoch, Uid, timeout()) of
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

%% ===================================================================
%% F-1：已 cutover 普通群的 join 入口（Journal admission）
%% PG intent 暂存（事务内，含邀请授权/工作区资格/容量预留）→ 事务提交后
%% WAL set_group_member（成员权威）→ SECURITY DEFINER 投影行。
%% 停库/权威不可达显式拒绝（group_member_admission_unavailable），不静默。
%% 语义按现有合同：已在群 = 幂等成功；被踢/退出（revoked/retained 行）=
%% group_member_requires_rejoin（指定路径为 QR rejoin）；retained 行 +
%% Journal absent = group_member_history_conflict。
%% ===================================================================

%% Batch staging commits atomically (any failed target aborts the whole
%% batch, matching join_members_tx). WAL submission and projection then run
%% per member after the commit; a mid-batch failure returns the explicit
%% error while earlier members stay durably admitted — a retry converges
%% because already-admitted members take the idempotent active/0 path.
-spec join_admission(pos_integer(), [pos_integer()], binary(), map(), pos_integer()) ->
    {ok, [pos_integer()]} | {error, term()}.
join_admission(Gid, Uids, JoinMode, Authorization, Epoch) ->
    case
        elib_pg:with_tx(
            fun(Conn) ->
                stage_member_admissions_tx(Conn, Gid, Uids, JoinMode, Authorization, Epoch)
            end,
            [{reraise, false}]
        )
    of
        {ok, Intents} -> settle_member_admissions(lease_tenant(), Gid, Epoch, Intents, []);
        {rollback, {abort_tx, Reason}} -> {error, Reason};
        {rollback, {rollback, Reason}} -> {error, Reason};
        {rollback, Reason} -> {error, Reason};
        {error, _} = Error -> Error;
        _ -> {error, group_member_admission_unavailable}
    end.

stage_member_admissions_tx(_Conn, _Gid, [], _JoinMode, _Authorization, _Epoch) ->
    elib_pg:abort({abort_tx, group_member_admission_empty});
stage_member_admissions_tx(
    Conn, Gid, Uids, JoinMode, #{admission_scope := Scope} = Authorization, Epoch
) ->
    case Scope of
        {workspace_invite, Workspace, Issuer} ->
            ok = group_member_logic:admit_workspace_invite_batch_tx(
                Conn, Workspace, Gid, Uids, Issuer
            );
        existing_join ->
            ok
    end,
    Auth1 =
        case Scope of
            existing_join -> maps:remove(admission_scope, Authorization);
            _ -> maps:without([admission_scope, direct_rejoin_request], Authorization)
        end,
    stage_member_admissions_tx(
        Conn, Gid, Uids, JoinMode, Auth1, Epoch
    );
stage_member_admissions_tx(Conn, Gid, Uids, JoinMode, Authorization, Epoch) ->
    {ok,
        lists:map(
            fun(Uid) ->
                case
                    group_member_ds:stage_member_admission_tx(Conn, Gid, Epoch, Uid, Authorization#{
                        join_mode => JoinMode
                    })
                of
                    {ok, already_member} ->
                        {Uid, already_member};
                    {ok, Intent} ->
                        Intent;
                    {error, group_member_requires_rejoin} ->
                        stage_direct_rejoin_tx(Conn, Gid, Epoch, Uid, Authorization);
                    {error, Reason} ->
                        elib_pg:abort({abort_tx, Reason})
                end
            end,
            Uids
        )}.

%% Reuse the existing durable inviter authorization and request-ID uniqueness
%% across revoked versions. Legacy clients without a request_id get one
%% deterministic ID for this actor/target/group, so a delayed replay cannot
%% bind a later revoked tenure. New client operations supply a fresh ID.
stage_direct_rejoin_tx(
    Conn, Gid, Epoch, Uid, #{invite_issuer := Issuer, direct_rejoin_request := ClientId}
) ->
    Sql =
        <<"SELECT 1 AS ordinary FROM public.\"group\" g ",
            "WHERE g.id=$1 AND g.scope='personal' AND g.status=1 ",
            "AND NOT EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=g.id)">>,
    case elib_pg:query(Conn, Sql, [Gid]) of
        {ok, [#{<<"ordinary">> := 1}]} ->
            case group_member_ds:authorize_journal_rejoin_tx(Conn, Gid, Uid, Issuer) of
                {ok, Epoch, Capacity} ->
                    RequestID = crypto:hash(
                        sha256,
                        term_to_binary(
                            {direct_invite, Gid, Epoch, Uid, Issuer, ClientId},
                            [deterministic, {minor_version, 2}]
                        )
                    ),
                    case stage_invited_tx(Conn, Gid, Epoch, Uid, Issuer, Capacity, RequestID) of
                        {ok, Key} -> {direct_rejoin, Key, Issuer};
                        {error, Reason} -> elib_pg:abort({abort_tx, Reason});
                        _ -> elib_pg:abort({abort_tx, group_member_requires_rejoin})
                    end;
                {error, Reason} ->
                    elib_pg:abort({abort_tx, Reason});
                _ ->
                    elib_pg:abort({abort_tx, group_member_requires_rejoin})
            end;
        _ ->
            elib_pg:abort({abort_tx, group_member_requires_rejoin})
    end;
stage_direct_rejoin_tx(_, _, _, _, _) ->
    elib_pg:abort({abort_tx, group_member_requires_rejoin}).

settle_member_admissions(_Tenant, _Gid, _Epoch, [], Admitted) ->
    {ok, lists:reverse(Admitted)};
settle_member_admissions(Tenant, Gid, Epoch, [{_Uid, already_member} | Rest], Admitted) ->
    settle_member_admissions(Tenant, Gid, Epoch, Rest, Admitted);
settle_member_admissions(
    Tenant, Gid, Epoch, [{direct_rejoin, {Gid, Epoch, Uid, Version} = Key, Issuer} | Rest], Admitted
) ->
    case submit(Key, Issuer) of
        {ok, _, _} ->
            %% Existing join API reads projected members before responding. Use
            %% the confirmed tenure to wait briefly for the real projection.
            _ = msg_journal_c2g_cutover_repo:await_rejoin(Gid, Epoch, Uid, Version + 1),
            settle_member_admissions(Tenant, Gid, Epoch, Rest, [Uid | Admitted]);
        {error, _} = Error ->
            Error
    end;
settle_member_admissions(Tenant, Gid, Epoch, [{Uid, Capacity, Token, NeedsWal} | Rest], Admitted) ->
    case submit_member_admission(Tenant, {Gid, Epoch, Uid, Capacity, Token, NeedsWal}) of
        {ok, admitted} ->
            settle_member_admissions(Tenant, Gid, Epoch, Rest, [Uid | Admitted]);
        {error, _} = Error ->
            Error
    end.

%% WAL set_group_member (when the member is still absent) then the SECURITY
%% DEFINER projection. Both stages are idempotent: the WAL command tolerates
%% an ambiguous earlier commit (active → straight to projection), and the
%% projection function returns 0 for an already-projected member.
-spec submit_member_admission(
    binary(), {pos_integer(), pos_integer(), pos_integer(), pos_integer(), binary(), boolean()}
) -> {ok, admitted} | {error, term()}.
submit_member_admission(
    Tenant, {Gid, Epoch, Uid, _Capacity, Token, NeedsWal} = _Intent
) when is_binary(Tenant) ->
    case needs_wal_status(Tenant, Gid, Epoch, Uid, NeedsWal) of
        {ok, absent} ->
            case
                msg_journal_route_group_write:set_group_member(
                    Gid,
                    Tenant,
                    Epoch,
                    Uid,
                    #{version => 1, status => active, muted_until_ms => 0},
                    timeout()
                )
            of
                {ok, ok, _} -> project_member_admission(Gid, Epoch, Uid, Token);
                {ok, {error, Reason}, _} -> {error, Reason};
                _ -> {error, group_member_admission_unavailable}
            end;
        {ok, active} ->
            project_member_admission(Gid, Epoch, Uid, Token);
        {error, Reason} ->
            {error, Reason}
    end.

needs_wal_status(_Tenant, _Gid, _Epoch, _Uid, false) ->
    {ok, active};
needs_wal_status(Tenant, Gid, Epoch, Uid, true) ->
    case msg_journal_route_group_read:group_member_status(Gid, Tenant, Epoch, Uid, timeout()) of
        {ok, {ok, absent}, _} -> {ok, absent};
        {ok, {ok, active, _}, _} -> {ok, active};
        {ok, {ok, revoked, _}, _} -> {error, group_member_requires_rejoin};
        _ -> {error, group_member_admission_unavailable}
    end.

project_member_admission(Gid, Epoch, Uid, Token) ->
    case
        elib_pg:with_tx(
            fun(Conn) -> project_member_admission_tx(Conn, Gid, Epoch, Uid, Token) end,
            [{reraise, false}]
        )
    of
        {ok, ok} -> {ok, admitted};
        {rollback, {rollback, Reason}} -> projection_error(Reason);
        {rollback, Reason} -> projection_error(Reason);
        {error, _} = Error -> Error;
        _ -> {error, group_member_admission_unavailable}
    end.

project_member_admission_tx(Conn, Gid, Epoch, Uid, Token) ->
    MemberId = elib_tsid:generate(group_member),
    Sql =
        <<"SELECT public.fn_msg_journal_c2g_project_member_admission($1,$2,$3,$4,$5) AS projected">>,
    case elib_pg:query(Conn, Sql, [Gid, Epoch, Uid, Token, MemberId]) of
        {ok, [#{<<"projected">> := Projected}]} when Projected =:= 0; Projected =:= 1 ->
            ok = refresh_admission_member_count(Conn, Gid),
            ok = msg_journal_c2g_member_admission_repo:delete_tx(Conn, Gid, Epoch, Uid),
            elib_pg:after_commit(Conn, {group_members, Gid}, fun() ->
                _ = group_ds:join(Uid, Gid),
                ok
            end),
            {ok, ok};
        {ok, [#{<<"projected">> := null}]} ->
            elib_pg:abort({rollback, group_member_admission_intent_changed});
        {error, Reason} ->
            elib_pg:abort({rollback, {group_member_admission_projection_failed, Reason}});
        _ ->
            elib_pg:abort({rollback, group_member_admission_projection_mismatch})
    end.

refresh_admission_member_count(Conn, Group) ->
    Sql = <<"SELECT public.fn_msg_journal_c2g_refresh_member_count($1) AS updated">>,
    case elib_pg:query(Conn, Sql, [Group]) of
        {ok, [#{<<"updated">> := true}]} -> ok;
        Other -> elib_pg:abort({rollback, {c2g_member_count_projection_failed, Other}})
    end.

projection_error(
    {group_member_admission_projection_failed, #error{
        code = <<"55000">>, message = <<"member admission capacity exceeded">>
    }}
) ->
    {error, group_capacity_reached};
projection_error(group_member_admission_intent_changed) ->
    {error, group_member_admission_intent_changed};
projection_error(_) ->
    {error, group_member_admission_unavailable}.

%% Recovery sweep: intents left over after a crash between staging and the
%% WAL/projected outcome. Journal status decides the leg: absent → WAL then
%% projection; active → projection only; revoked → the admission is dead
%% (contract moved on), release the intent and log.
recover_member_admissions(Tenant) when is_binary(Tenant) ->
    Sql =
        <<"SELECT a.group_id,a.cutover_epoch,a.user_id,a.token ",
            "FROM public.msg_journal_c2g_member_admission_intent a ",
            "WHERE NOT EXISTS (SELECT 1 FROM public.group_member gm ",
            "WHERE gm.group_id=a.group_id AND gm.user_id=a.user_id) ",
            "ORDER BY a.group_id,a.user_id LIMIT 16">>,
    case elib_pg:query(Sql, []) of
        {ok, Rows} ->
            lists:foreach(
                fun(Row) ->
                    recover_member_admission(Tenant, Row)
                end,
                Rows
            );
        {error, Reason} ->
            logger:debug("member admission recovery deferred reason=~p", [Reason])
    end.

recover_member_admission(Tenant, #{
    <<"group_id">> := Gid, <<"cutover_epoch">> := Epoch, <<"user_id">> := Uid, <<"token">> := Token
}) ->
    case msg_journal_route_group_read:group_member_status(Gid, Tenant, Epoch, Uid, timeout()) of
        {ok, {ok, absent}, _} ->
            case
                msg_journal_route_group_write:set_group_member(
                    Gid,
                    Tenant,
                    Epoch,
                    Uid,
                    #{version => 1, status => active, muted_until_ms => 0},
                    timeout()
                )
            of
                {ok, ok, _} ->
                    project_member_admission(Gid, Epoch, Uid, Token);
                {ok, {error, Reason}, _} ->
                    logger:debug("member admission WAL deferred group=~p user=~p reason=~p", [
                        Gid, Uid, Reason
                    ]);
                _ ->
                    logger:debug("member admission WAL unavailable group=~p user=~p", [Gid, Uid])
            end;
        {ok, {ok, active, _}, _} ->
            case project_member_admission(Gid, Epoch, Uid, Token) of
                {ok, admitted} ->
                    ok;
                {error, Reason} ->
                    logger:debug(
                        "member admission projection deferred group=~p user=~p reason=~p", [
                            Gid, Uid, Reason
                        ]
                    )
            end;
        {ok, {ok, revoked, _}, _} ->
            release_dead_admission(Gid, Epoch, Uid);
        _ ->
            logger:debug("member admission recovery unavailable group=~p user=~p", [Gid, Uid])
    end;
recover_member_admission(_Tenant, _Row) ->
    ok.

release_dead_admission(Gid, Epoch, Uid) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            msg_journal_c2g_member_admission_repo:delete_tx(Conn, Gid, Epoch, Uid)
        end)
    of
        {ok, _} ->
            logger:debug("member admission released group=~p user=~p (authority revoked)", [
                Gid, Uid
            ]);
        _ ->
            logger:debug("member admission release deferred group=~p user=~p", [Gid, Uid])
    end.

lease_tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 -> Tenant;
        _ -> undefined
    end.

timeout() ->
    msg_journal_projector:timeout_ms().
