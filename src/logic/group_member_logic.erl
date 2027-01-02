%%--------------------------------------------------------------------
%% @doc 群组成员业务逻辑模块
%%--------------------------------------------------------------------
-module(group_member_logic).
-compile([nowarn_deprecated_catch]).
-include("error_code.hrl").

%% API 导出
-export([
    % 获取 Conn 并调用事务版本
    join_group/4,
    % 事务内部核心逻辑
    join_group/5,
    admit_workspace_invite_batch_tx/5,
    leave/3,
    alias/4,
    alias_wal/2,
    alias_context/2,
    % 管理端踢出（免群内角色校验，权限由 adm_acl 门禁把守）
    admin_kick/3,
    % 更新群成员角色
    update_role/4,
    role_change_http/6,
    % 群成员禁言
    mute/4, mute/5,
    mute_http/5,
    % 群成员解禁
    unmute/3, unmute/4,
    % 检查禁言状态
    check_mute/2,
    send_precheck/2,
    list_member/1,
    list_member/2,
    % 查询两用户共同群组 ID 列表
    list_same_group/2,
    % 批量获取共同群组详情
    list_same_group_detail/2,
    % 构造邀请 join_mode 字符串
    build_invite_join_mode/1,
    % 获取群组容量信息
    get_group_capacity/1,
    allows_public_join/1,
    % F-1：群是否已 cutover（Journal 权威）及其世代探测
    journal_group_epoch/1,
    % 查询指定群成员记录
    find_by_gid_and_uid/3,
    % 分页获取群成员列表（含用户信息）
    roster_member_current/2, page_with_user_info/3,
    % 新增权限验证函数

    % 检查是否有管理权限
    has_admin_permission/2,
    % 检查是否有高级管理权限
    has_senior_admin_permission/2,
    % 检查是否是群主或副群主
    is_owner_or_vice_owner/2,
    % 获取角色名称
    role_name/1
]).

-include("log.hrl").
-include("group_role.hrl").

%% ===================================================================
%% 公共方法
%% ===================================================================

allows_public_join(Gid) -> group_invite_logic:allows_public_join(Gid).

%% F-1：cutover 探测转发（handler → logic → ds → repo）。unowned = 未
%% cutover（走既有 PG 直写路径）；{error,_} = fence 读不可达（调用方显式 503）。
-spec journal_group_epoch(integer()) -> {ok, pos_integer()} | unowned | {error, term()}.
journal_group_epoch(Gid) ->
    group_member_ds:journal_group_epoch(Gid).

%% 获取群成员列表（最多 50000）
-spec list_member(integer()) -> {ok, [map()]} | {error, term()}.
list_member(Gid) when is_integer(Gid) ->
    list_member(Gid, []).

%% 获取群成员列表，可指定用户ID列表
-spec list_member(integer(), list()) -> {ok, [map()]} | {error, term()}.
list_member(Gid, MemberUids) ->
    % 使用 DS 层接口
    group_member_ds:list_member(Gid, MemberUids).

%% ===================================================================
%% join_group/4
%% 自动获取事务连接并调用 join_group/5
%% ===================================================================
-spec join_group(binary(), integer(), integer(), map()) ->
    ok | {ok, journal_rejoined} | {error, term()}.
join_group(
    <<"scan_qr_code">> = JoinMode,
    Uid,
    Gid,
    #{invite_issuer := Issuer, journal_request_id := RequestId} = OptData
) ->
    case group_journal_rejoin_logic:join_invited(Gid, Uid, Issuer, RequestId) of
        unowned -> join_group_pg(JoinMode, Uid, Gid, OptData);
        Result -> Result
    end;
join_group(JoinMode, Uid, Gid, OptData) when is_map(OptData) ->
    join_group_pg(JoinMode, Uid, Gid, OptData).

%% Cached capacity hints cannot reject an idempotent rejoin or reserve slots.
%% The DS checks current active rows while holding the group lock.
join_group_pg(JoinMode, Uid, Gid, OptData) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            ok = workspace_guard:abort_on_error(
                workspace_guard:ensure_writable_tx(Conn, {group, Gid})
            ),
            join_group(Conn, JoinMode, Uid, Gid, OptData)
        end)
    of
        {ok, 0} ->
            ok;
        {ok, _UidSum} ->
            imboy_domain_event:publish([{member_added, Gid, Uid}]),
            ok;
        {error, Reason} ->
            {error, Reason};
        {rollback, Reason} ->
            {error, Reason}
    end.

%% ===================================================================
%% join_group/5
%% @doc 用户加入群组（事务内部版本）
%% 调用 DS 层执行数据操作
%% ===================================================================
-spec join_group(epgsql:connection(), binary(), integer(), integer(), map()) ->
    {ok, integer()} | {error, term()}.
join_group(Conn, JoinMode, Uid, Gid, OptData) when is_map(OptData) ->
    % 使用 DS 层接口
    group_member_ds:join_group(Conn, JoinMode, Uid, Gid, OptData).

%% ===================================================================
%% leave 群组成员
%% ===================================================================
-spec leave(integer(), integer(), integer()) -> ok | {error, binary()}.
leave(Uid, Gid, CurrentUid) when CurrentUid =:= Uid ->
    %% 群主必须先转让群主权或解散群，避免产生 owner_uid 指向非成员的幽灵群。
    case group_member_ds:get_member_info(Gid, Uid, <<"role">>) of
        {ok, #{<<"role">> := ?ROLE_OWNER}} ->
            {error, <<"owner_must_transfer_or_disband">>};
        {error, not_found} ->
            leave_execute(Uid, Gid, CurrentUid);
        {error, _} ->
            {error, <<"service_unavailable">>};
        {ok, _} ->
            leave_execute(Uid, Gid, CurrentUid)
    end;
leave(Uid, Gid, CurrentUid) ->
    %% 踢除他人：必须是管理员及以上，且目标当前等级严格低于操作者。
    case validate_role_permission(CurrentUid, Gid, Uid) of
        ok -> leave_execute(Uid, Gid, CurrentUid);
        {error, _Reason} = Error -> Error
    end.

%% @doc 管理端踢出群成员：管理员不在群成员表，不能走 leave/3 的群内角色
%% 校验（否则恒返回「你不是群成员」且被吞成假成功）。调用方（adm handler）
%% 必须已通过 adm_acl 权限门禁。
-spec admin_kick(integer(), integer(), integer()) -> ok | {error, binary()}.
admin_kick(Uid, Gid, AdminUid) ->
    leave_execute(Uid, Gid, AdminUid).

-spec leave_execute(integer(), integer(), integer()) -> ok | {error, binary()}.
leave_execute(Uid, Gid, CurrentUid) ->
    % 使用事务执行离开操作
    case
        elib_pg:with_tx(fun(Conn) ->
            %% T7 归档写守卫（P0 收口）：退群与守卫同事务（{group, Gid} 行锁）；
            %% personal 群直通。archived → 事务回滚 → 落入下方既有静默 ok 分支
            %% （freeze 语义：归档群成员冻结，leave 为 fire-and-forget 契约）。
            ok = workspace_guard:abort_on_error(
                workspace_guard:ensure_writable_tx(Conn, {group, Gid})
            ),
            leave_internal(Conn, Uid, Gid, CurrentUid)
        end)
    of
        {ok, absent} ->
            %% Q05/F07 幂等：成员行已不存在（重复退群/重复踢人/竞态）——
            %% 不 publish、不清缓存，HTTP 假成功契约保持不变。
            ok;
        {ok, _UidSum, _GM} ->
            % 更新内存缓存
            group_ds:leave(Uid, Gid),
            ok;
        {error, {after_commit_failed, {ok, _UidSum, _GM}, Failures}} ->
            %% 持久化通知已与成员删除提交；在线推送失败不能伪装成回滚。
            ?ERROR_LOG([group_leave_online_delivery_failed, Gid, Failures]),
            group_ds:leave(Uid, Gid),
            ok;
        {rollback, journal_group_authority_fenced} ->
            {error, <<"service_unavailable">>};
        {error, _} ->
            {error, <<"service_unavailable">>};
        {rollback, {group_member_delete_failed, _}} ->
            {error, <<"service_unavailable">>};
        _ ->
            ok
    end.

%% @doc 内部离开操作（事务内）
-spec leave_internal(pid(), integer(), integer(), integer()) ->
    {ok, integer(), map()} | {error, any()}.
leave_internal(Conn, Uid, Gid, CurrentUid) ->
    case group_member_ds:leave(Conn, Uid, Gid, CurrentUid) of
        {ok, _Count, GM} = Result ->
            case
                group_event_handler:stage_tx(
                    Conn, {member_removed, Gid, Uid}, maps:get(<<"id">>, GM)
                )
            of
                ok ->
                    Result;
                {error, Reason} ->
                    ?ERROR_LOG([group_leave_notice_stage_failed, Gid, Reason]),
                    throw({abort_tx, <<"群通知持久化失败"/utf8>>})
            end;
        Other ->
            Other
    end.

%% ===================================================================
%% alias 设置群成员昵称/别名
%% ===================================================================
-spec alias(integer(), integer(), binary(), binary()) -> ok | {error, term()}.
alias(Uid, Gid, Alias, Description) ->
    % 使用 DS 层接口
    case group_member_ds:alias(Uid, Gid, Alias, Description) of
        ok ->
            ToUidLi = group_ds:member_uids(Gid),
            Now = elib_dt:now(),
            Data = #{alias => Alias, description => Description, updated_at => Now},
            % v2.0: 使用 send/7 API
            Action = <<"group_member_alias">>,
            Payload = maps:put(<<"gid">>, Gid, Data),
            _ = msg_s2c_ds:send(Uid, ToUidLi, Action, <<>>, null, Payload, save),
            ok;
        {error, Reason} ->
            ?ERROR_LOG([<<"group_member_logic alias error">>, Reason]),
            {error, Reason}
    end.

-spec alias_context(pos_integer(), map()) -> {ok, map()} | {error, atom()}.
alias_context(Group, #{current_uid := Actor, auth_did := Device} = Auth) when
    is_integer(Group), Group > 0, Group =< 16#7fffffffffffffff
->
    case msg_journal_ws_session:proof(Auth) of
        {ok, #{actor := Actor, device := Device} = Proof} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_route_group_read:group_alias_member_context(Group, Proof, Timeout) of
                {ok, {ok, unowned}, _} ->
                    {ok, #{<<"gid">> => integer_to_binary(Group), <<"journal_owned">> => false}};
                {ok, {ok, Epoch, Version}, _} ->
                    {ok, #{
                        <<"gid">> => integer_to_binary(Group),
                        <<"journal_owned">> => true,
                        <<"journal_member_epoch">> => integer_to_binary(Epoch),
                        <<"journal_member_version">> => integer_to_binary(Version)
                    }};
                _ ->
                    {error, unavailable}
            end;
        _ ->
            {error, unavailable}
    end;
alias_context(_, _) ->
    {error, invalid_group_alias}.

%% WAL form preserves the caller's original request ID and membership coordinates.
%% Recomputing the current version would let a retry act on a later tenure.
-spec alias_wal(map(), map()) -> {ok, map()} | {error, atom()}.
alias_wal(
    #{
        <<"gid">> := Group0,
        <<"journal_member_epoch">> := Epoch0,
        <<"journal_member_version">> := Version0,
        <<"request_id">> := RequestId,
        <<"alias">> := Alias
    } = Data,
    #{current_uid := Actor, auth_did := Device} = Auth
) ->
    Group = elib_cnv:safe_to_integer(Group0),
    Epoch = elib_cnv:safe_to_integer(Epoch0),
    Version = elib_cnv:safe_to_integer(Version0),
    Request = #{
        request_id => RequestId,
        alias => Alias,
        description => maps:get(<<"description">>, Data, <<>>)
    },
    case msg_journal_ws_session:proof(Auth) of
        {ok, #{actor := Actor, device := Device} = Proof} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            alias_wal_result(
                Group,
                msg_journal_route_group_write:append_group_alias(
                    Group, Epoch, Version, Request, Proof, Timeout
                )
            );
        _ ->
            {error, unavailable}
    end;
alias_wal(_, _) ->
    {error, invalid_group_alias}.

alias_wal_result(Group, {ok, {ok, Kind, Id, _, Seq}, _}) when
    Kind =:= committed; Kind =:= duplicate
->
    {ok, #{
        <<"gid">> => integer_to_binary(Group),
        <<"journal_event_id">> => Id,
        <<"journal_control_seq">> => integer_to_binary(Seq)
    }};
alias_wal_result(_, {ok, {error, Reason}, _}) when
    Reason =:= idempotency_conflict; Reason =:= group_member_version_mismatch
->
    {error, Reason};
alias_wal_result(_, {error, invalid_group_alias}) ->
    {error, invalid_group_alias};
alias_wal_result(_, _) ->
    {error, unavailable}.

%% @doc 更新群成员角色
%% 更新指定群成员的角色
%%
%% @param CurrentUid 当前操作用户ID
%% @param Gid 群组ID
%% @param UserId 要更新的用户ID
%% @param Role 新的角色值（1-普通成员，2-管理员，3-群主）
%% @return ok | {error, binary()}
%% @end
-spec update_role(integer(), integer(), integer(), integer()) -> ok | {error, binary()}.
update_role(CurrentUid, Gid, UserId, Role) ->
    case validate_assignable_role(CurrentUid, Gid, Role) of
        {error, Reason} -> {error, Reason};
        ok -> update_role_authorized(CurrentUid, Gid, UserId, Role)
    end.

-spec role_change_http(pos_integer(), pos_integer(), set_role | transfer, integer(), term(), map()) ->
    {ok, map()} | {error, invalid_request | forbidden | conflict | rate_limited | unavailable}.
role_change_http(Group, Target, Kind, Role, RequestId, #{journal_http_auth := Auth}) when
    is_integer(Group),
    Group > 0,
    is_integer(Target),
    Target > 0,
    is_binary(RequestId),
    byte_size(RequestId) >= 16,
    byte_size(RequestId) =< 128
->
    Rank = role_rank(Role),
    case Auth of
        #{current_uid := Target} ->
            {error, forbidden};
        #{current_uid := Actor, auth_did := Device} ->
            case msg_journal_ws_session:proof(Auth) of
                {ok, #{actor := Actor, device := Device} = Proof} ->
                    Input = #{
                        target => Target, kind => Kind, rank => Rank, request_id => RequestId
                    },
                    append_http_role_change(Group, Input, Proof);
                _ ->
                    {error, unavailable}
            end;
        _ ->
            {error, unavailable}
    end;
role_change_http(_, _, _, _, _, #{journal_http_auth := _}) ->
    {error, invalid_request};
role_change_http(_, _, _, _, _, _) ->
    {error, unavailable}.

append_http_role_change(Group, Input, Proof) ->
    Timeout = msg_journal_projector:timeout_ms(),
    Reply =
        case imboy_pg_connection:role_projector_ready() of
            true ->
                append_role_with_activation(Group, Input, Proof, Timeout);
            false ->
                msg_journal_route_group_read:group_role_receipt(Group, Input, Proof, Timeout)
        end,
    role_http_result(Reply).

%% Only a definitive missing-scope decision permits activation/retry. An
%% ambiguous append, timeout or denial is never retried by this helper.
append_role_with_activation(Group, Input, Proof, Timeout) ->
    case
        msg_journal_route_group_write:append_group_role_change(
            Group, Input, Proof, Timeout
        )
    of
        {ok, {error, group_role_scope_unavailable}, _} = Original ->
            case group_journal_activation:ensure_ready(Group) of
                ok ->
                    msg_journal_route_group_write:append_group_role_change(
                        Group, Input, Proof, Timeout
                    );
                {error, _} ->
                    Original
            end;
        Reply ->
            Reply
    end.

role_http_result({ok, {ok, Kind, Id, _, Seq}, _}) when Kind =:= committed; Kind =:= duplicate ->
    {ok, #{
        <<"result">> => atom_to_binary(Kind),
        <<"journal_event_id">> => Id,
        <<"journal_control_seq">> => integer_to_binary(Seq)
    }};
role_http_result({ok, {error, idempotency_conflict}, _}) ->
    {error, conflict};
role_http_result({ok, {error, group_role_rate_limited}, _}) ->
    {error, rate_limited};
role_http_result({ok, {error, Reason}, _}) when
    Reason =:= group_role_change_denied; Reason =:= channel_discussion_owner_transfer_denied
->
    {error, forbidden};
role_http_result({error, invalid_group_role_change}) ->
    {error, invalid_request};
role_http_result(_) ->
    {error, unavailable}.

update_role_authorized(CurrentUid, Gid, UserId, Role) ->
    % 验证操作权限（目标等级必须低于操作者，且不能通过此 API 授予群主权）
    case validate_role_permission(CurrentUid, Gid, UserId) of
        {error, Reason} ->
            {error, Reason};
        ok ->
            % 获取当前时间
            Now = elib_dt:now(),
            % 使用事务执行角色更新操作
            case
                elib_pg:with_tx(fun(Conn) ->
                    %% T7 归档写守卫（P0 收口）：角色变更与守卫同事务
                    ok = workspace_guard:abort_on_error(
                        workspace_guard:ensure_writable_tx(Conn, {group, Gid})
                    ),
                    update_role_internal(Conn, CurrentUid, Gid, UserId, Role, Now)
                end)
            of
                ok ->
                    % 发送角色变更通知
                    role_change_notice(CurrentUid, Gid, UserId, Role),
                    ok;
                {rollback, Reason} ->
                    % 透传原始 Reason，由 handler 层 fmt_reason/1 统一中文化兜底
                    % （此前 safe_to_binary dump term 会把英文/技术细节直达用户）
                    {error, Reason};
                {error, Reason} ->
                    {error, Reason}
            end
    end.

%% @doc 群成员禁言
%% 禁言指定群成员
%%
%% @param CurrentUid 当前操作用户ID
%% @param Gid 群组ID
%% @param UserId 要禁言的用户ID
%% @param Duration 禁言时长（秒）
%% @return ok | {error, binary()}
%% @end
-spec mute(integer(), integer(), integer(), integer()) -> ok | {error, binary()}.
mute(CurrentUid, Gid, UserId, Duration) ->
    mute(CurrentUid, Gid, UserId, Duration, #{}).

mute(CurrentUid, Gid, UserId, Duration, Request) ->
    update_mute_request(CurrentUid, Gid, UserId, Duration, Request).

%% @doc 群成员解禁（slice-9b）
%% 解除指定群成员的禁言状态。
%%
%% 语义：
%%   - 将数据库 `group_member.mute_until` 置 NULL
%%   - 复用 `mute_notice/4` 广播 S2C `group_member_mute` action，
%%     但 payload `mute_until == 0` 作为解禁信号（客户端据此切到 Unmute 分支）
%%   - 权限矩阵与 `mute/4` 一致（复用 `validate_mute_permission`）
%%
%% @param CurrentUid 当前操作用户ID
%% @param Gid 群组ID
%% @param UserId 要解禁的用户ID
%% @return ok | {error, binary()}
%% @end
-spec unmute(integer(), integer(), integer()) -> ok | {error, binary()}.
unmute(CurrentUid, Gid, UserId) ->
    unmute(CurrentUid, Gid, UserId, #{}).

unmute(CurrentUid, Gid, UserId, Request) ->
    update_mute_request(CurrentUid, Gid, UserId, 0, Request).

update_mute_request(Actor, Group, Target, Duration, Request) ->
    Now = elib_dt:millisecond(),
    case mute_request_identity(Request, Now) of
        {ok, Id, IssuedAt} ->
            Until =
                case Duration of
                    0 -> 0;
                    _ -> IssuedAt + Duration * 1000
                end,
            update_mute_authority(Actor, Group, Target, Until, Id);
        {error, _} = Error ->
            Error
    end.

mute_http(Group, Target, Duration, Request, #{current_uid := Actor, auth_did := Device} = Auth) ->
    Now = elib_dt:millisecond(),
    case {mute_request_identity(Request, Now), msg_journal_ws_session:proof(Auth)} of
        {{ok, Id, IssuedAt}, {ok, #{actor := Actor, device := Device} = Proof}} ->
            Until =
                case Duration of
                    0 -> 0;
                    _ -> IssuedAt + Duration * 1000
                end,
            Input = #{target => Target, request_id => Id, until_ms => Until},
            Timeout = msg_journal_projector:timeout_ms(),
            mute_http_result(
                msg_journal_route_group_write:append_authorized_group_mute(
                    Group, Input, Proof, Timeout
                ),
                Actor,
                Group,
                Target,
                Until,
                Id
            );
        {{error, _} = Error, _} ->
            Error;
        _ ->
            {error, <<"service_unavailable">>}
    end.

mute_http_result({ok, {ok, Kind, _, _, _}, _}, _, _, _, _, _) when
    Kind =:= committed; Kind =:= duplicate
->
    ok;
mute_http_result({ok, {ok, unowned}, _}, Actor, Group, Target, Until, Id) ->
    update_mute_authority(Actor, Group, Target, Until, Id);
mute_http_result({ok, {error, idempotency_conflict}, _}, _, _, _, _, _) ->
    {error, <<"idempotency_conflict">>};
mute_http_result({ok, {error, group_mute_deadline_elapsed}, _}, _, _, _, _, _) ->
    {error, <<"invalid_mute_request">>};
mute_http_result({ok, {error, group_moderation_denied}, _}, _, _, _, _, _) ->
    {error, <<"mute_permission_denied">>};
mute_http_result(_, _, _, _, _, _) ->
    {error, <<"service_unavailable">>}.

mute_request_identity(#{<<"request_id">> := Id, <<"issued_at_ms">> := IssuedAt0}, Now) when
    is_binary(Id), byte_size(Id) >= 16, byte_size(Id) =< 128
->
    IssuedAt = elib_cnv:safe_to_integer(IssuedAt0),
    case IssuedAt >= Now - 1800000 andalso IssuedAt =< Now + 60000 of
        true -> {ok, Id, IssuedAt};
        false -> {error, <<"invalid_mute_request">>}
    end;
mute_request_identity(Empty, Now) when map_size(Empty) =:= 0 ->
    {ok, binary:encode_hex(crypto:strong_rand_bytes(16)), Now};
mute_request_identity(_, _) ->
    {error, <<"invalid_mute_request">>}.

update_mute_authority(Actor, Group, Target, Until, RequestId) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            ok = micro_community_access_repo:lock_group_tx(Conn, Group),
            ok = workspace_guard:abort_on_error(
                workspace_guard:ensure_writable_tx(Conn, {group, Group})
            ),
            case msg_journal_c2g_cutover_repo:dissolution_epoch_tx(Conn, Group) of
                unowned ->
                    case validate_mute_permission(Actor, Group, Target) of
                        ok ->
                            Deadline =
                                case Until of
                                    0 -> null;
                                    _ -> Until
                                end,
                            group_member_ds:update_mute(Conn, Group, Target, Deadline);
                        Error ->
                            Error
                    end;
                {ok, Epoch} ->
                    mute_wal_authority(Conn, Actor, Group, Target, Epoch)
            end
        end)
    of
        ok ->
            mute_notice(Actor, Group, Target, Until);
        {journal, Epoch, ActorVersion, TargetVersion} ->
            append_mute_wal(
                Actor, Group, Target, Epoch, ActorVersion, TargetVersion, Until, RequestId
            );
        {error, unavailable} ->
            {error, <<"service_unavailable">>};
        {error, _} = Error ->
            Error
    end.

mute_wal_authority(Conn, Actor, Group, Target, Epoch) ->
    Entitlement = micro_community_access_repo:predicate_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Sql =
        <<"SELECT gm.user_id,gm.role,coalesce((SELECT max(rj.member_version) ",
            "FROM public.msg_journal_c2g_member_rejoin rj WHERE rj.group_id=$1 AND rj.cutover_epoch=$4 ",
            "AND rj.user_id=gm.user_id),1) AS version FROM public.group_member gm ",
            "WHERE gm.group_id=$1 AND gm.user_id IN ($2,$3) AND gm.status=1 ",
            "AND public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id) AND ",
            Entitlement/binary>>,
    case elib_pg:query(Conn, Sql, [Group, Actor, Target, Epoch]) of
        {ok, Rows} ->
            ByUser = maps:from_list([{maps:get(<<"user_id">>, Row), Row} || Row <- Rows]),
            case ByUser of
                #{
                    Actor := #{<<"role">> := ActorRole, <<"version">> := ActorVersion},
                    Target := #{<<"role">> := TargetRole, <<"version">> := TargetVersion}
                } ->
                    case
                        ?IS_ADMIN_ROLE(ActorRole) andalso
                            role_rank(TargetRole) < role_rank(ActorRole)
                    of
                        true -> {journal, Epoch, ActorVersion, TargetVersion};
                        false -> {error, <<"mute_permission_denied">>}
                    end;
                _ ->
                    {error, <<"mute_permission_denied">>}
            end;
        {error, _} ->
            {error, <<"service_unavailable">>}
    end.

append_mute_wal(Actor, Group, Target, Epoch, ActorVersion, TargetVersion, Until, RequestId) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            Request = #{
                actor => Actor,
                actor_version => ActorVersion,
                target => Target,
                target_version => TargetVersion,
                until_ms => Until,
                request_id => RequestId
            },
            case
                msg_journal_route_group_write:append_group_mute(
                    Tenant, Group, Epoch, Request, msg_journal_projector:timeout_ms()
                )
            of
                {ok, {ok, Kind, _, _, _}, _} when Kind =:= committed; Kind =:= duplicate -> ok;
                {ok, {error, idempotency_conflict}, _} ->
                    {error, <<"idempotency_conflict">>};
                {ok, {error, group_mute_deadline_elapsed}, _} ->
                    {error, <<"invalid_mute_request">>};
                {ok, {error, group_mute_authority_changed}, _} ->
                    {error, <<"mute_permission_denied">>};
                _ ->
                    {error, <<"service_unavailable">>}
            end;
        _ ->
            {error, <<"service_unavailable">>}
    end.

%% @doc 检查用户是否被禁言
%%
%% @param Gid 群组ID
%% @param UserId 用户ID
%% @return true | false
%% @end
-spec check_mute(integer(), integer()) -> boolean().
check_mute(Gid, UserId) ->
    case group_member_ds:get_member_info(Gid, UserId, <<"mute_until">>) of
        {ok, MemberInfo} -> muted_now(MemberInfo);
        {error, _} -> false
    end.

-spec send_precheck(integer(), integer()) -> member | muted | not_member | unavailable.
send_precheck(Gid, UserId) ->
    case group_member_ds:get_member_info(Gid, UserId, <<"gm.id, gm.mute_until">>) of
        {ok, #{<<"id">> := _} = MemberInfo} ->
            case muted_now(MemberInfo) of
                true -> muted;
                false -> member
            end;
        {error, not_found} ->
            not_member;
        _ ->
            unavailable
    end.

muted_now(MemberInfo) ->
    case to_millisecond(maps:get(<<"mute_until">>, MemberInfo, null)) of
        null -> false;
        MuteUntil when is_integer(MuteUntil) -> MuteUntil >= elib_dt:millisecond()
    end.

-spec to_millisecond(term()) -> integer() | null.
to_millisecond(null) ->
    null;
to_millisecond(Value) when is_integer(Value), Value >= 0 ->
    Value;
to_millisecond(Value) when is_binary(Value); is_list(Value) ->
    ValueBin = elib_cnv:safe_to_binary(Value),
    try elib_dt:rfc3339_to(ValueBin, millisecond) of
        Ts when is_integer(Ts), Ts >= 0 ->
            Ts;
        _ ->
            parse_int_or_null(ValueBin)
    catch
        _:_ -> parse_int_or_null(ValueBin)
    end;
to_millisecond(_) ->
    null.

parse_int_or_null(ValueBin) ->
    try binary_to_integer(ValueBin) of
        Int when is_integer(Int), Int >= 0 -> Int;
        _ -> null
    catch
        _:_ -> null
    end.

%% @doc 验证禁言权限
-spec validate_mute_permission(integer(), integer(), integer()) -> ok | {error, binary()}.
validate_mute_permission(CurrentUid, Gid, TargetUid) ->
    case group_member_ds:get_member_info(Gid, CurrentUid, <<"role">>) of
        {ok, MemberInfo} ->
            CallerRole = maps:get(<<"role">>, MemberInfo, 0),
            case ?IS_ADMIN_ROLE(CallerRole) of
                true -> validate_mute_target(Gid, TargetUid, CallerRole);
                false -> {error, <<"你没有权限禁言群成员"/utf8>>}
            end;
        {error, not_found} ->
            {error, <<"你不是群成员"/utf8>>};
        {error, _} ->
            {error, <<"service_unavailable">>}
    end.

-spec validate_mute_target(integer(), integer(), integer()) -> ok | {error, binary()}.
validate_mute_target(Gid, TargetUid, CallerRole) ->
    case group_member_ds:get_member_info(Gid, TargetUid, <<"role">>) of
        {ok, TargetInfo} ->
            TargetRole = maps:get(<<"role">>, TargetInfo, 0),
            case role_rank(TargetRole) < role_rank(CallerRole) of
                true -> ok;
                false -> {error, <<"无权禁言同级或更高权限成员"/utf8>>}
            end;
        {error, not_found} ->
            {error, <<"目标用户不是群成员"/utf8>>};
        {error, _} ->
            {error, <<"service_unavailable">>}
    end.

%% 角色权威序：member < guest < admin < vice-owner < owner。
%% 数值 5（副群主）并不高于数值 4（群主）。
-spec role_rank(integer()) -> integer().
role_rank(Role) -> ?GROUP_ROLE_RANK(Role).

-spec validate_assignable_role(integer(), integer(), integer()) -> ok | {error, binary()}.
validate_assignable_role(CurrentUid, Gid, Role) ->
    case lists:member(Role, [?ROLE_MEMBER, ?ROLE_GUEST, ?ROLE_ADMIN, ?ROLE_VICE_OWNER]) of
        false ->
            {error, <<"角色值不合法，群主角色只能通过群主转让变更"/utf8>>};
        true ->
            case group_member_ds:get_member_info(Gid, CurrentUid, <<"role">>) of
                {ok, CallerInfo} ->
                    CallerRole = maps:get(<<"role">>, CallerInfo, 0),
                    case role_rank(Role) < role_rank(CallerRole) of
                        true -> ok;
                        false -> {error, <<"不能授予与自己同级或更高的角色"/utf8>>}
                    end;
                {error, _} ->
                    {error, <<"service_unavailable">>}
            end
    end.

%% @doc 发送禁言 / 解禁通知。
%%
%% slice-1-finalize：Payload 新增 `user_id` 字段，客户端据此定位被禁成员行。
%% slice-9b：`MuteUntil == 0` 为**解禁信号**，客户端据此将本地 `mute_until`
%%          列置 NULL 并切换到 UnmutePayload 分支；`duration_text` 留空、
%%          `remaining_seconds` 为 0。
-spec mute_notice(integer(), integer(), integer(), integer()) -> ok.
mute_notice(AdminUid, Gid, UserId, MuteUntil) ->
    % 获取群成员列表
    ToUidLi = group_ds:member_uids(Gid),
    Admin = user_ds:find_by_id(AdminUid, <<"nickname">>),
    Now = elib_dt:millisecond(),

    % slice-9b：MuteUntil == 0 作为解禁信号，跳过时长计算
    {RemainingSec, DurationText} =
        case MuteUntil of
            0 ->
                {0, <<>>};
            _ ->
                R = round((MuteUntil - Now) / 1000),
                {R, format_duration(R)}
        end,

    % 构建通知数据
    Payload = #{
        <<"gid">> => Gid,
        <<"user_id">> => UserId,
        <<"mute_until">> => MuteUntil,
        <<"remaining_seconds">> => RemainingSec,
        <<"duration_text">> => DurationText,
        <<"admin_nickname">> => maps:get(<<"nickname">>, Admin, <<>>)
    },

    % 发送禁言通知
    Action = <<"group_member_mute">>,
    _ = msg_s2c_ds:send(AdminUid, ToUidLi, Action, <<>>, null, Payload, save),
    ok.

%% @doc 格式化禁言时长文本
-spec format_duration(integer()) -> binary().
format_duration(Seconds) when Seconds > 86400 ->
    Days = Seconds div 86400,
    <<(ec_cnv:to_binary(Days))/binary, "天"/utf8>>;
format_duration(Seconds) when Seconds > 3600 ->
    Hours = Seconds div 3600,
    <<(ec_cnv:to_binary(Hours))/binary, "小时"/utf8>>;
format_duration(Seconds) when Seconds > 60 ->
    Minutes = Seconds div 60,
    <<(ec_cnv:to_binary(Minutes))/binary, "分钟"/utf8>>;
format_duration(Seconds) ->
    <<(ec_cnv:to_binary(Seconds))/binary, "秒"/utf8>>.

%% @doc 查询两个用户共同加入的群组 ID 列表
-spec list_same_group(integer(), integer()) -> [integer()].
list_same_group(UidA, UidB) ->
    group_member_ds:list_same_group(UidA, UidB).

%% @doc 根据群组 ID 列表批量获取群组详情字段
-spec list_same_group_detail(list(integer()), binary()) -> {ok, list(map())} | {error, any()}.
list_same_group_detail(Ids, Column) ->
    group_ds:list_by_ids(Ids, Column).

%% @doc 获取当前用户昵称并构造邀请加入模式字符串（invite_{uid}_{title}）
-spec build_invite_join_mode(integer()) -> binary().
build_invite_join_mode(Uid) ->
    UserTitle = user_ds:title(Uid),
    <<"invite_", (ec_cnv:to_binary(Uid))/binary, "_", UserTitle/binary>>.

%% @doc 查询群组容量信息；写入容量以 DS 锁内计数为准。
-spec get_group_capacity(integer()) -> map() | {error, any()}.
get_group_capacity(Gid) ->
    group_ds:find_by_id(Gid, <<"member_max,member_count">>).

%% The read-only evaluation acquires the shared admission lock sequence.
%% Recheck the invitation before returning target details or preparing any writes.
-spec admit_workspace_invite_batch_tx(
    any(), pos_integer(), pos_integer(), [pos_integer()], pos_integer()
) ->
    ok | no_return().
admit_workspace_invite_batch_tx(Conn, Workspace, Group, Uids, Issuer) ->
    Opts = #{scope => app_jwt},
    case group_member_admission_ds:evaluate_batch_tx(Conn, Workspace, Group, Uids, Opts) of
        {ok, #{organization_id := Org, rejected := Rejected}} ->
            require_workspace_inviter(Conn, Org, Workspace, Group, Issuer),
            case Rejected of
                [] ->
                    case
                        group_member_admission_ds:admit_batch_tx(Conn, Workspace, Group, Uids, Opts)
                    of
                        {ok, _, _} -> ok;
                        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
                    end;
                [_ | _] ->
                    elib_pg:abort({abort_tx, {batch_member_rejected, Rejected}})
            end;
        {error, {group_capacity_reached, _} = Reason} ->
            require_inviter(Conn, Group, Issuer),
            elib_pg:abort({abort_tx, Reason});
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

require_workspace_inviter(Conn, Org, Workspace, Group, Issuer) ->
    case enterprise_group_repo:find_group_in_org_tx(Conn, Org, Group) of
        {ok, #{<<"workspace_id">> := Workspace}} -> require_inviter(Conn, Group, Issuer);
        {ok, _} -> elib_pg:abort({abort_tx, invalid_group_invitation});
        {error, not_found} -> elib_pg:abort({abort_tx, invalid_group_invitation});
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

require_inviter(Conn, Group, Issuer) ->
    case group_member_repo:lock_inviter_tx(Conn, Group, Issuer) of
        {ok, [_ | _]} -> ok;
        {ok, []} -> elib_pg:abort({abort_tx, invalid_group_invitation});
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

%% @doc 查询指定群中指定用户的成员记录（用于鉴权检查）
-spec find_by_gid_and_uid(integer(), integer(), binary()) -> map().
find_by_gid_and_uid(Gid, Uid, Column) ->
    group_member_ds:find_by_gid_and_uid(Gid, Uid, Column).

%% Read-only current resource authority, shared with creation receipt reads.
%% No change to historical membership or write authorization predicates.
-spec roster_member_current(integer(), integer()) -> boolean().
roster_member_current(Gid, Uid) ->
    group_member_ds:is_receipt_member(Gid, Uid).

%% @doc 分页获取群成员列表（含用户信息）
-spec page_with_user_info(integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, any()}.
page_with_user_info(Gid, Page, Size) ->
    group_member_ds:page_with_user_info(Gid, Page, Size).

%% ===================================================================
%% Internal
%% ===================================================================

%% ===================================================================
%% EUnit 测试示例
%% ===================================================================

%% @doc 内部角色更新操作（事务内）
-spec update_role_internal(pid(), integer(), integer(), integer(), binary() | integer(), binary()) ->
    ok | {error, any()}.
update_role_internal(Conn, _CurrentUid, Gid, UserId, Role, Now) ->
    % 使用 DS 层接口执行角色更新
    group_member_ds:update_role(Conn, Gid, UserId, Role, Now).

%% @doc 验证角色更新权限
-spec validate_role_permission(integer(), integer(), integer()) -> ok | {error, binary()}.
validate_role_permission(CurrentUid, Gid, TargetUid) ->
    % 检查当前用户是否是群管理员或群主
    case group_member_ds:get_member_info(Gid, CurrentUid, <<"role">>) of
        {ok, MemberInfo} ->
            CallerRole = maps:get(<<"role">>, MemberInfo, 0),
            case CallerRole >= ?ROLE_ADMIN andalso CallerRole =< ?ROLE_VICE_OWNER of
                true -> validate_target_role(Gid, TargetUid, CallerRole);
                false -> {error, <<"你没有权限修改群成员角色"/utf8>>}
            end;
        {error, not_found} ->
            {error, <<"你不是群成员"/utf8>>};
        {error, _} ->
            {error, <<"service_unavailable">>}
    end.

%% @doc 目标成员当前等级必须严格低于操作者，防止管理员罢免/降级群主、副群主或同级管理员
-spec validate_target_role(integer(), integer(), integer()) -> ok | {error, binary()}.
validate_target_role(Gid, TargetUid, CallerRole) ->
    case group_member_ds:get_member_info(Gid, TargetUid, <<"role">>) of
        {ok, TargetInfo} ->
            TargetRole = maps:get(<<"role">>, TargetInfo, 0),
            case role_rank(TargetRole) < role_rank(CallerRole) of
                true -> ok;
                false -> {error, <<"无权修改同级或更高权限成员的角色"/utf8>>}
            end;
        {error, not_found} ->
            {error, <<"目标用户不是群成员"/utf8>>};
        {error, _} ->
            {error, <<"service_unavailable">>}
    end.

%% @doc 发送角色变更通知
-spec role_change_notice(integer(), integer(), integer(), integer()) -> ok.
role_change_notice(AdminUid, Gid, UserId, Role) ->
    % 获取群成员列表
    ToUidLi = group_ds:member_uids(Gid),
    Admin = user_ds:find_by_id(AdminUid, <<"nickname">>),
    User = user_ds:find_by_id(UserId, <<"nickname">>),
    Now = elib_dt:now(),

    % 获取角色文本
    RoleText = group_member_logic:role_name(Role),

    % 构建通知数据
    Payload = #{
        <<"gid">> => Gid,
        <<"user_id">> => UserId,
        <<"role">> => Role,
        <<"role_text">> => RoleText,
        <<"nickname">> => maps:get(<<"nickname">>, User, <<>>),
        <<"admin_nickname">> => maps:get(<<"nickname">>, Admin, <<>>),
        <<"updated_at">> => Now
    },

    % 发送角色变更通知
    Action = <<"group_member_role">>,
    _ = msg_s2c_ds:send(AdminUid, ToUidLi, Action, <<>>, null, Payload, save),
    ok.

%% ===================================================================
%% 权限验证函数（增强功能）
%% ===================================================================

%% @doc 检查用户是否有管理权限（群主、副群主、管理员）
%% @param Gid 群组ID
%% @param Uid 用户ID
%% @return true | false
-spec has_admin_permission(integer(), integer()) -> boolean().
has_admin_permission(Gid, Uid) ->
    case group_member_ds:get_member_info(Gid, Uid, <<"role">>) of
        {ok, MemberInfo} ->
            Role = maps:get(<<"role">>, MemberInfo, 0),
            Role >= ?ROLE_ADMIN andalso Role =< ?ROLE_VICE_OWNER;
        {error, _} ->
            false
    end.

%% @doc 检查用户是否有高级管理权限（群主、副群主）
%% @param Gid 群组ID
%% @param Uid 用户ID
%% @return true | false
-spec has_senior_admin_permission(integer(), integer()) -> boolean().
has_senior_admin_permission(Gid, Uid) ->
    case group_member_ds:get_member_info(Gid, Uid, <<"role">>) of
        {ok, MemberInfo} ->
            Role = maps:get(<<"role">>, MemberInfo, 0),
            Role =:= ?ROLE_OWNER orelse Role =:= ?ROLE_VICE_OWNER;
        {error, _} ->
            false
    end.

%% @doc 检查用户是否是群主或副群主
%% @param Gid 群组ID
%% @param Uid 用户ID
%% @return true | false
-spec is_owner_or_vice_owner(integer(), integer()) -> boolean().
is_owner_or_vice_owner(Gid, Uid) ->
    case group_member_ds:get_member_info(Gid, Uid, <<"role">>) of
        {ok, MemberInfo} ->
            Role = maps:get(<<"role">>, MemberInfo, 0),
            Role =:= ?ROLE_OWNER orelse Role =:= ?ROLE_VICE_OWNER;
        {error, _} ->
            false
    end.

%% @doc 获取角色名称
%% @param Role 角色值
%% @return binary() 角色名称
-spec role_name(integer()) -> binary().
role_name(Role) when Role >= ?ROLE_MEMBER andalso Role =< ?ROLE_VICE_OWNER ->
    maps:get(Role, ?ROLE_NAMES, <<"未知角色"/utf8>>);
role_name(_) ->
    <<"未知角色"/utf8>>.
