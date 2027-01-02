-module(group_member_handler).
-export([role_change_response/3]).
-moduledoc "群组成员 API 处理器 / Group member API —— 按 action 分发的成员管理端点。".
-dialyzer({nowarn_function, [payload_list_key/1]}).

-behaviour(cowboy_rest).

-export([init/2, leave_id/1]).
-ifdef(TEST).
-export([join_with_capacity/6, join_admission_failure_response/3]).
-endif.

-include("log.hrl").

%% @doc 初始化群组成员处理器
%% 根据请求中的 action 参数调用相应的处理函数
%%
%% @param Req0 Cowboy请求对象
%% @param State0 状态映射，包含 action 和 current_uid 等信息
%% @return {ok, Req1, State} 处理后的请求对象和状态
%% @end
-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    % ?DEBUG_LOG(State),
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Req1 =
        case Action of
            join ->
                join(Req0, State);
            leave ->
                leave(Req0, State);
            alias ->
                alias(Req0, State);
            page ->
                page(Req0, State);
            same_group ->
                same_group(Req0, State);
            mute ->
                mute(Req0, State);
            unmute ->
                unmute(Req0, State);
            role ->
                role(Req0, State);
            % alias -> % 设置群内昵称
            %     alias(Req0, State);
            false ->
                Req0
        end,
    {ok, Req1, State}.

%% @doc 查询共同群组
%% 查询两个用户共同加入的群组列表
%%
%% @param Req0 Cowboy请求对象，包含两个用户ID
%% @param State 状态映射，包含 current_uid
%% @return 返回包含群组列表的响应
%% @end
-spec same_group(cowboy_req:req(), map()) -> cowboy_req:req().
same_group(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    Qs0 = cowboy_req:parse_qs(Req0),
    A = proplists:get_value(<<"uid1">>, Qs0, <<>>),
    B = proplists:get_value(<<"uid2">>, Qs0, <<>>),

    A1 = elib_cnv:safe_to_integer(A),
    B1 = elib_cnv:safe_to_integer(B),

    {Count, Li4} =
        case true of
            _ when CurrentUid == A1; CurrentUid == B1 ->
                Li = group_member_logic:list_same_group(A1, B1),
                Column =
                    <<
                        "id as gid, type, join_limit, content_limit, owner_uid, creator_uid, "
                        "member_max, member_count, introduction, avatar, title, updated_at, "
                        "created_at"
                    >>,
                Li2 =
                    case group_member_logic:list_same_group_detail(Li, Column) of
                        {ok, Rows} ->
                            Rows;
                        _ ->
                            []
                    end,
                Li3 = [group_logic:group_transfer(M) || M <- Li2],
                {length(Li), Li3};
            _ ->
                {0, []}
        end,
    elib_response:success(Req0, #{<<"count">> => Count, <<"list">> => Li4}, "success.").

%% @doc 加入群组
%% 将指定用户加入到群组中
%%
%% @param Req0 Cowboy请求对象，包含群组ID和成员列表
%% @param State 状态映射，包含 current_uid
%% @return 返回包含成员列表的响应
%% @end
-spec join(cowboy_req:req(), map()) -> cowboy_req:req().
join(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    MemberUids = maps:get(<<"member_uids">>, PostVals, []),
    JoinMode = maps:get(<<"join_mode">>, PostVals, <<>>),
    RejoinRequest = maps:get(<<"request_id">>, PostVals, undefined),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    JoinMode2 =
        case JoinMode of
            <<>> ->
                group_member_logic:build_invite_join_mode(CurrentUid);
            _ ->
                JoinMode
        end,
    %% Client-supplied join_mode and self-join are not invitation credentials.
    %% QR and face-to-face have their own server-authorized entry points.
    IsSelfJoin =
        is_list(MemberUids) andalso
            [ec_cnv:to_binary(U) || U <- MemberUids] ==
                [ec_cnv:to_binary(CurrentUid)],
    case imboy_rate_limit:check(three_second_once, {group_member, CurrentUid}) of
        {error, unavailable} ->
            elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
        {limit_exceeded, _, _} ->
            elib_response:error(Req0, <<"在处理中，请稍后重试"/utf8>>);
        _ when Gid2 == 0 ->
            elib_response:error(Req0, <<"group id 格式有误"/utf8>>);
        _ when
            RejoinRequest =/= undefined andalso
                (not is_binary(RejoinRequest) orelse byte_size(RejoinRequest) < 16 orelse
                    byte_size(RejoinRequest) > 128)
        ->
            elib_response:error_with_status(Req0, 400, <<"invalid_request_id">>, 400);
        _ when is_list(MemberUids) == false ->
            elib_response:error(Req0, <<"member_uids 必须是list"/utf8>>);
        _ when MemberUids == [] ->
            elib_response:error(Req0, <<"member_uids 不能为空"/utf8>>);
        _ ->
            case is_group_member(Gid2, CurrentUid) of
                true ->
                    join_with_capacity(
                        Req0,
                        Gid,
                        Gid2,
                        MemberUids,
                        JoinMode2,
                        #{invite_issuer => CurrentUid, direct_rejoin_request => RejoinRequest}
                    );
                false ->
                    case IsSelfJoin andalso group_member_logic:allows_public_join(Gid2) of
                        true ->
                            join_with_capacity(
                                Req0,
                                Gid,
                                Gid2,
                                MemberUids,
                                <<"public">>,
                                #{public_self_join => true}
                            );
                        false ->
                            elib_response:error(Req0, <<"你不是群成员"/utf8>>)
                    end
            end
    end.

%% @private 自己是否已在群内
is_group_member(Gid, Uid) ->
    Gid /= 0 andalso
        maps:size(group_member_logic:find_by_gid_and_uid(Gid, Uid, <<"id">>)) > 0.

%% @private Capacity is decided by the DS inside the shared batch transaction.
%% 已 cutover 普通群（Journal 权威）分流到 admission 路径：PG intent 暂存 →
%% WAL set_group_member → SECURITY DEFINER 投影行（F-1）。fence 探测不可达
%% 时显式 503，绝不当作未 cutover 直写（fence 触发器会拒绝，但合同要求
%% 显式拒绝而非触发器兜底）。
join_with_capacity(Req0, Gid, Gid2, MemberUids, JoinMode2, JoinAuthorization) ->
    case group_member_logic:get_group_capacity(Gid2) of
        Group when is_map(Group), map_size(Group) > 0 ->
            MemberUids2 = lists:usort([elib_cnv:safe_to_integer(Id) || Id <- MemberUids]),
            case lists:all(fun(Uid) -> Uid > 0 end, MemberUids2) of
                true ->
                    case invite_scope(Gid2, JoinAuthorization) of
                        unavailable ->
                            elib_response:error_with_status(
                                Req0, 503, <<"service_unavailable">>, 503
                            );
                        InviteScope ->
                            case group_member_logic:journal_group_epoch(Gid2) of
                                {ok, Epoch} ->
                                    join_journal_admission(
                                        Req0,
                                        Gid,
                                        Gid2,
                                        MemberUids2,
                                        JoinMode2,
                                        JoinAuthorization#{admission_scope => InviteScope},
                                        Epoch
                                    );
                                unowned ->
                                    JoinTx = elib_pg:with_tx(fun(Conn) ->
                                        ok = prepare_join_batch(
                                            Conn, InviteScope, Gid2, MemberUids2
                                        ),
                                        join_members_tx(
                                            Conn, Gid2, MemberUids2, JoinMode2, JoinAuthorization
                                        )
                                    end),
                                    join_response(Req0, Gid, Gid2, MemberUids2, JoinTx);
                                {error, ProbeError} ->
                                    ?ERROR_LOG([
                                        group_member_join_journal_probe_failed, Gid2, ProbeError
                                    ]),
                                    elib_response:error_with_status(
                                        Req0, 503, <<"service_unavailable">>, 503
                                    )
                            end
                    end;
                false ->
                    elib_response:error(Req0, <<"member_uids 包含无效用户ID"/utf8>>)
            end;
        _ ->
            elib_response:error(Req0, <<"群组不存在"/utf8>>)
    end.

invite_scope(Group, #{invite_issuer := Issuer}) ->
    case group_logic:find_by_id(Group, <<"scope,workspace_id">>) of
        #{<<"scope">> := <<"workspace">>, <<"workspace_id">> := Workspace} when
            is_integer(Workspace), Workspace > 0
        ->
            {workspace_invite, Workspace, Issuer};
        #{<<"scope">> := <<"personal">>, <<"workspace_id">> := null} ->
            existing_join;
        _ ->
            unavailable
    end;
invite_scope(_, _) ->
    existing_join.

prepare_join_batch(Conn, {workspace_invite, Workspace, Issuer}, Group, Uids) ->
    group_member_logic:admit_workspace_invite_batch_tx(Conn, Workspace, Group, Uids, Issuer);
prepare_join_batch(Conn, existing_join, Group, _) ->
    workspace_guard:abort_on_error(workspace_guard:ensure_writable_tx(Conn, {group, Group})).
%% F-1：Journal 权威群的加入路径。成功后复用既有 join_response 合同
%% （返回成员列表，含幂等 already-member 目标）。
join_journal_admission(Req0, Gid, Gid2, Uids, JoinMode2, JoinAuthorization, Epoch) ->
    case
        group_journal_rejoin_logic:join_admission(Gid2, Uids, JoinMode2, JoinAuthorization, Epoch)
    of
        {ok, _Admitted} ->
            join_response(Req0, Gid, Gid2, Uids, ok);
        {error, {Code, _}} = Error when
            Code =:= batch_member_rejected;
            Code =:= group_capacity_reached;
            Code =:= workspace_archived
        ->
            join_response(Req0, Gid, Gid2, Uids, Error);
        {error, Reason} ->
            join_admission_failure_response(Req0, Gid2, Reason)
    end.

join_admission_failure_response(Req, _Gid, workspace_membership_required) ->
    elib_response:error(
        Req,
        <<"workspace_membership_required：群成员必须先是该工作区的 active 工作区成员"/utf8>>,
        409
    );
join_admission_failure_response(Req, _Gid, group_capacity_reached) ->
    elib_response:error(Req, <<"群成员已满"/utf8>>, 409);
join_admission_failure_response(Req, _Gid, group_member_requires_rejoin) ->
    elib_response:error_with_status(Req, 409, <<"group_member_requires_rejoin">>, 409);
join_admission_failure_response(Req, _Gid, group_rejoin_fence_changed) ->
    elib_response:error_with_status(Req, 409, <<"group_rejoin_intent_conflict">>, 409);
join_admission_failure_response(Req, _Gid, group_rejoin_intent_conflict) ->
    elib_response:error_with_status(Req, 409, <<"group_rejoin_intent_conflict">>, 409);
join_admission_failure_response(Req, _Gid, group_member_history_conflict) ->
    elib_response:error_with_status(Req, 409, <<"group_member_history_conflict">>, 409);
join_admission_failure_response(Req, _Gid, group_member_admission_intent_changed) ->
    elib_response:error_with_status(Req, 409, <<"group_member_admission_intent_changed">>, 409);
join_admission_failure_response(Req, _Gid, discussion_access_denied) ->
    elib_response:error_with_status(Req, 403, <<"discussion_access_denied">>, 403);
join_admission_failure_response(Req, Gid, invalid_group_invitation) ->
    join_response(Req, undefined, Gid, [], {error, invalid_group_invitation});
join_admission_failure_response(Req, _Gid, journal_tenant_unavailable) ->
    elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503);
join_admission_failure_response(Req, _Gid, group_member_admission_unavailable) ->
    elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503);
join_admission_failure_response(Req, Gid, Reason) ->
    ?ERROR_LOG([group_member_journal_admission_failed, Gid, Reason]),
    elib_response:error(Req, <<"入群失败，请稍后重试"/utf8>>).

%% Existing members do not consume capacity or skip later targets. A failed
%% target aborts the whole batch, including any earlier new membership rows.
join_members_tx(Conn, Gid, Uids, Mode, Authorization) ->
    lists:foreach(
        fun(Uid) ->
            case group_member_logic:join_group(Conn, Mode, Uid, Gid, Authorization) of
                {ok, Count} when is_integer(Count), Count >= 0 -> ok;
                {error, Reason} -> elib_pg:abort({abort_tx, Reason});
                Other -> elib_pg:abort({abort_tx, {invalid_join_result, Other}})
            end
        end,
        Uids
    ).

join_response(Req, Gid, Gid2, Uids, ok) ->
    case group_member_logic:list_member(Gid2, Uids) of
        {ok, Members} when is_list(Members) ->
            elib_response:success(
                Req,
                #{
                    <<"gid">> => Gid,
                    <<"member_list">> => group_member_transfer:member_list(Members)
                },
                "success."
            );
        Error ->
            join_failure_response(Req, Gid2, Error)
    end;
join_response(Req, _Gid, _Gid2, _Uids, {error, {batch_member_rejected, Rejected}}) ->
    Rows = [
        #{<<"user_id">> => Uid, <<"reason">> => atom_to_binary(Reason)}
     || {Uid, Reason} <- Rejected
    ],
    elib_response:error_with_status(
        Req, 409, <<"batch_member_rejected">>, #{<<"rejected">> => Rows}, 409
    );
join_response(Req, _Gid, _Gid2, _Uids, {error, {group_capacity_reached, _}}) ->
    elib_response:error_with_status(Req, 409, <<"group_capacity_reached">>, 409);
join_response(Req, _Gid, _Gid2, _Uids, {error, workspace_membership_required}) ->
    elib_response:error(
        Req,
        <<"workspace_membership_required：群成员必须先是该工作区的 active 工作区成员"/utf8>>,
        409
    );
join_response(Req, _Gid, _Gid2, _Uids, {error, group_capacity_reached}) ->
    elib_response:error(Req, <<"群成员已满"/utf8>>, 409);
join_response(Req, _Gid, _Gid2, _Uids, {error, {workspace_archived, _}}) ->
    elib_response:error_with_status(Req, 409, <<"workspace_archived">>, 980);
join_response(Req, _Gid, _Gid2, _Uids, {error, invalid_group_invitation}) ->
    elib_response:error_with_status(Req, 403, <<"invalid_group_invitation">>, 403);
join_response(Req, _Gid, _Gid2, _Uids, {error, 980}) ->
    elib_response:error(Req, <<"工作区已归档，禁止加入其群组"/utf8>>, 980);
join_response(Req, _Gid, _Gid2, _Uids, {error, {980, Msg}}) ->
    elib_response:error(Req, Msg, 980);
join_response(Req, _Gid, Gid2, _Uids, Error) ->
    join_failure_response(Req, Gid2, Error).

join_failure_response(Req, Gid, Error) ->
    ?ERROR_LOG([group_member_join_tx_failed, Gid, Error]),
    elib_response:error(Req, <<"入群失败，请稍后重试"/utf8>>).

%% @doc 离开群组
%% 将指定用户从群组中移除
%%
%% @param Req0 Cowboy请求对象，包含群组ID和成员列表
%% @param State 状态映射，包含 current_uid
%% @return 返回成功响应
%% @end
-spec leave(cowboy_req:req(), map()) -> cowboy_req:req().
leave(#{method := <<"GET">>} = Req, State) ->
    Check = cowboy_req:set_resp_header(<<"cache-control">>, <<"no-store">>, Req),
    case leave_query(cowboy_req:parse_qs(Req)) of
        {Id, Group, Actor, Epoch, Version} ->
            case msg_journal_c2g_leave:peer_status(Id, Group, Actor, Epoch, Version, State) of
                {ok, Payload} ->
                    elib_response:success(Check, Payload);
                {error, unavailable} ->
                    elib_response:error_with_status(Check, 503, <<"service_unavailable">>, 503)
            end;
        invalid ->
            elib_response:error_with_status(Check, 400, <<"invalid_leave_notice">>, 400)
    end;
leave(#{method := <<"POST">>} = Req0, State) ->
    leave_post(Req0, State);
leave(Req, _) ->
    elib_response:error_with_status(Req, 405, <<"method_not_allowed">>, 405).

%% Require each field exactly once. Notice IDs use the uppercase SHA-256 wire format.
leave_query(Params) when length(Params) =:= 5 ->
    case maps:from_list(Params) of
        #{
            <<"notice_id">> := <<"s2cnotice:", Hex:64/binary>> = Id,
            <<"gid">> := G,
            <<"leave_uid">> := A,
            <<"leave_epoch">> := E,
            <<"leave_version">> := V
        } ->
            Group = leave_id(G),
            Actor = leave_id(A),
            Epoch = leave_id(E),
            Version = leave_id(V),
            case
                Group > 0 andalso Actor > 0 andalso Epoch > 0 andalso Version > 1 andalso
                    re:run(Hex, <<"^[A-F0-9]{64}$">>, [{capture, none}]) =:= match
            of
                true -> {Id, Group, Actor, Epoch, Version};
                false -> invalid
            end;
        _ ->
            invalid
    end;
leave_query(_) ->
    invalid.

leave_post(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    MemberUids = maps:get(<<"member_uids">>, PostVals, []),
    Gid2 = leave_id(Gid),
    case imboy_rate_limit:check(three_second_once, {group_member, CurrentUid}) of
        {error, unavailable} ->
            elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
        {limit_exceeded, _, _} ->
            elib_response:error(Req0, <<"在处理中，请稍后重试"/utf8>>);
        _ when Gid2 =< 0 orelse Gid2 > 16#7fffffffffffffff ->
            elib_response:error_with_status(Req0, 400, <<"invalid_group_id">>, 400);
        _ ->
            case leave_members(MemberUids, Gid2, CurrentUid, Req0, State) of
                ok ->
                    elib_response:success(Req0, #{<<"gid">> => Gid}, "success.");
                {ok, Receipt} ->
                    elib_response:success(Req0, Receipt#{<<"gid">> => Gid}, "success.");
                {error, <<"owner_must_transfer_or_disband">>} ->
                    elib_response:error_with_status(
                        Req0, 409, <<"owner_must_transfer_or_disband">>, 409
                    );
                {error, <<"service_unavailable">>} ->
                    elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
                {error, Reason} ->
                    elib_response:error(Req0, fmt_reason(Reason))
            end
    end.

%% Lease admission is exclusively for this device's own single-member leave.
leave_members(
    [Uid],
    Gid,
    Actor,
    Req,
    #{
        current_did := Did, journal_http_auth := #{current_uid := Actor, auth_did := Did}
    } = State
) when is_integer(Actor), Actor > 0 ->
    case leave_id(Uid) of
        Actor ->
            msg_journal_c2g_leave:route(
                Gid, Actor, cowboy_req:header(<<"authorization">>, Req), State
            );
        _ ->
            {error, <<"service_unavailable">>}
    end;
leave_members(_, _, _, _, #{journal_http_auth := _}) ->
    {error, <<"service_unavailable">>};
leave_members([_ | _] = Uids, Gid, Actor, Req, State) when is_list(Uids) ->
    %% Validate the entire batch before any removal can take effect.
    Members = [leave_id(Uid) || Uid <- Uids],
    case lists:member(0, Members) orelse lists:member(Actor, Members) of
        true ->
            {error, <<"service_unavailable">>};
        false ->
            Context = #{
                did => cowboy_req:header(<<"did">>, Req),
                authorization => cowboy_req:header(<<"authorization">>, Req),
                body => elib_param:post(Req)
            },
            group_member_removal_logic:remove(Members, Gid, Actor, Context, State)
    end;
leave_members(_, _, _, _, _) ->
    {error, <<"invalid_member_uids">>}.

-spec leave_id(term()) -> non_neg_integer().
leave_id(Id) -> group_member_removal_logic:leave_id(Id).

%% @doc 设置群内昵称
%% 设置用户在群组中的昵称和描述
%%
%% @param Req0 Cowboy请求对象，包含群组ID、昵称和描述
%% @param State 状态映射，包含 current_uid
%% @return 返回成功或错误响应
%% @end
-spec alias(cowboy_req:req(), map()) -> cowboy_req:req().
alias(Req0, State) ->
    case cowboy_req:method(Req0) of
        <<"PUT">> -> alias_wal(Req0, State);
        <<"GET">> -> alias_wal_context(Req0, State);
        <<"POST">> -> alias_compat(Req0, State);
        _ -> elib_response:error_with_status(Req0, 405, <<"method_not_allowed">>, 405)
    end.

alias_wal_context(Req, #{journal_http_auth := Auth}) ->
    Group = elib_cnv:safe_to_integer(
        proplists:get_value(<<"gid">>, cowboy_req:parse_qs(Req), <<"0">>)
    ),
    case group_member_logic:alias_context(Group, Auth) of
        {ok, Context} ->
            elib_response:success(Req, Context);
        {error, invalid_group_alias} ->
            elib_response:error_with_status(Req, 400, <<"invalid_group_alias">>, 400);
        {error, unavailable} ->
            elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)
    end;
alias_wal_context(Req, _) ->
    elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503).

alias_wal(Req, #{journal_http_auth := Auth}) ->
    Data = elib_param:post(Req),
    case group_member_logic:alias_wal(Data, Auth) of
        {ok, Receipt} ->
            elib_response:success(Req, Receipt);
        {error, invalid_group_alias} ->
            elib_response:error_with_status(Req, 400, <<"invalid_group_alias">>, 400);
        {error, idempotency_conflict} ->
            elib_response:error_with_status(Req, 409, <<"idempotency_conflict">>, 409);
        {error, group_member_version_mismatch} ->
            elib_response:error_with_status(Req, 409, <<"group_member_version_mismatch">>, 409);
        {error, unavailable} ->
            elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)
    end;
alias_wal(Req, _) ->
    elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503).

alias_compat(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    case Gid2 of
        0 ->
            elib_response:error(Req0, <<"group id 必须"/utf8>>);
        _ ->
            Alias = maps:get(<<"alias">>, PostVals, <<>>),
            Description = maps:get(<<"description">>, PostVals, <<>>),
            case group_member_logic:alias(CurrentUid, Gid2, Alias, Description) of
                ok ->
                    elib_response:success(Req0, #{<<"gid">> => Gid}, "success.");
                {error, unavailable} ->
                    elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
                {error, Reason} ->
                    elib_response:error(Req0, fmt_reason(Reason))
            end
    end.

%% @doc 群组成员分页
%% 获取群组成员列表（分页）
%%
%% @param Req0 Cowboy请求对象，包含群组ID和分页参数
%% @param State 状态映射，包含 current_uid
%% @return 返回包含成员列表的响应
%% @end
-spec page(cowboy_req:req(), map()) -> cowboy_req:req().
page(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    Qs1 = cowboy_req:parse_qs(Req0),
    Gid = proplists:get_value(<<"gid">>, Qs1, undefined),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    case roster_access(Gid2, CurrentUid) of
        invalid ->
            elib_response:error(Req0, <<"group id 必须"/utf8>>);
        denied ->
            elib_response:error(Req0, <<"你不是群成员"/utf8>>);
        Access ->
            {Page, Size} = elib_param:page(Req0),
            case group_member_logic:page_with_user_info(Gid2, Page, Size) of
                {ok, #{total := Total, list := Rows}} ->
                    case roster_still_current(Access, Gid2, CurrentUid) of
                        true ->
                            Rows2 = page_member_rows(
                                group_member_transfer:member_list(Rows), State
                            ),
                            Payload = #{total => Total, page => Page, size => Size, list => Rows2},
                            elib_response:success(Req0, page_transfer(Payload));
                        false ->
                            elib_response:error(Req0, <<"你不是群成员"/utf8>>)
                    end;
                {error, Reason} ->
                    %% 不吞错：把数据层故障伪装成「空群 success」会让客户端停在不完整的第一页。
                    ?ERROR_LOG("group_member page error: ~p, gid=~p", [Reason, Gid2]),
                    elib_response:error(Req0, <<"获取群成员列表失败"/utf8>>)
            end
    end.

%% A verified rejoin grants only this read, never invitation, admin or history rights.
roster_access(Gid, _) when not is_integer(Gid); Gid =< 0 -> invalid;
roster_access(Gid, Uid) when is_integer(Uid), Uid > 0 ->
    %% PG membership rows are retained for history after a Journal
    %% dissolution. Require current live authority before exposing a roster.
    case group_member_logic:roster_member_current(Gid, Uid) of
        true ->
            case is_group_member(Gid, Uid) of
                true -> member;
                false -> rejoined_tenure(Gid, Uid)
            end;
        false -> denied
    end;
roster_access(_, _) ->
    denied.

rejoined_tenure(Gid, Uid) ->
    case group_logic:find_rejoined_qrcode_member(Gid, Uid) of
        #{
            <<"group_id">> := Gid,
            <<"user_id">> := Uid,
            <<"role">> := 1,
            <<"status">> := 1,
            <<"journal_member_epoch">> := Epoch,
            <<"journal_member_version">> := Version
        } when
            is_binary(Epoch), is_binary(Version)
        ->
            case
                elib_cnv:safe_to_integer(Epoch) > 0 andalso elib_cnv:safe_to_integer(Version) > 2
            of
                true -> {rejoined, Epoch, Version};
                false -> denied
            end;
        _ ->
            denied
    end.

roster_still_current(member, Gid, Uid) ->
    group_member_logic:roster_member_current(Gid, Uid) andalso is_group_member(Gid, Uid);
roster_still_current({rejoined, _, _} = Tenure, Gid, Uid) ->
    group_member_logic:roster_member_current(Gid, Uid) andalso
        rejoined_tenure(Gid, Uid) =:= Tenure.

%% Web reads do not expose login aliases: account can contain a phone number.
%% Keep the existing native member contract and pagination/identity fields.
page_member_rows(Rows, #{surface := web_human}) ->
    PrivateKeys = [<<"account">>, <<"mobile">>, <<"email">>, account, mobile, email],
    [maps:without(PrivateKeys, Row) || Row <- Rows];
page_member_rows(Rows, _State) ->
    Rows.

%% @doc 群成员禁言
%% 禁言指定群成员
%%
%% @param Req0 Cowboy请求对象，包含群组ID、用户ID和禁言时长
%% @param State 状态映射，包含 current_uid
%% @return 返回成功或错误响应
%% @end
-spec mute(cowboy_req:req(), map()) -> cowboy_req:req().
mute(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    UserId = maps:get(<<"user_id">>, PostVals, 0),
    Duration = elib_cnv:safe_to_integer(maps:get(<<"duration">>, PostVals, 0)),

    Gid2 = elib_cnv:safe_to_integer(Gid),
    UserId2 = elib_cnv:safe_to_integer(UserId),

    case imboy_rate_limit:check(three_second_once, {group_member_mute, CurrentUid}) of
        {error, unavailable} ->
            elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
        {limit_exceeded, _, _} ->
            elib_response:error(Req0, <<"在处理中，请稍后重试"/utf8>>);
        _ when Gid2 == 0 ->
            elib_response:error(Req0, <<"群组ID格式有误"/utf8>>);
        _ when UserId2 == 0 ->
            elib_response:error(Req0, <<"用户ID格式有误"/utf8>>);
        _ when Duration =< 0 ->
            elib_response:error(Req0, <<"禁言时长必须大于0"/utf8>>);
        _ ->
            case submit_mute(State, CurrentUid, Gid2, UserId2, Duration, mute_request(PostVals)) of
                ok ->
                    elib_response:success(
                        Req0, #{<<"gid">> => Gid, <<"user_id">> => UserId}, "success."
                    );
                {error, <<"invalid_mute_request">>} ->
                    elib_response:error_with_status(Req0, 400, <<"invalid_mute_request">>, 400);
                {error, <<"idempotency_conflict">>} ->
                    elib_response:error_with_status(Req0, 409, <<"idempotency_conflict">>, 409);
                {error, <<"service_unavailable">>} ->
                    elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
                {error, Reason} ->
                    elib_response:error(Req0, fmt_reason(Reason))
            end
    end.

%% @doc 解除群成员禁言（slice-9b）
%% 对应 `POST /v1/group_member/unmute`，将目标成员的 `mute_until`
%% 置为 NULL 并广播 `group_member_mute` 通知（payload `mute_until == 0`
%% 作为解禁信号）。
%%
%% @param Req0 Cowboy请求对象，包含 gid / user_id
%% @param State 状态映射，包含 current_uid
%% @end
-spec unmute(cowboy_req:req(), map()) -> cowboy_req:req().
unmute(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    UserId = maps:get(<<"user_id">>, PostVals, 0),

    Gid2 = elib_cnv:safe_to_integer(Gid),
    UserId2 = elib_cnv:safe_to_integer(UserId),

    case imboy_rate_limit:check(three_second_once, {group_member_unmute, CurrentUid}) of
        {error, unavailable} ->
            elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
        {limit_exceeded, _, _} ->
            elib_response:error(Req0, <<"在处理中，请稍后重试"/utf8>>);
        _ when Gid2 == 0 ->
            elib_response:error(Req0, <<"群组ID格式有误"/utf8>>);
        _ when UserId2 == 0 ->
            elib_response:error(Req0, <<"用户ID格式有误"/utf8>>);
        _ ->
            case submit_mute(State, CurrentUid, Gid2, UserId2, 0, mute_request(PostVals)) of
                ok ->
                    elib_response:success(
                        Req0, #{<<"gid">> => Gid, <<"user_id">> => UserId}, "success."
                    );
                {error, <<"invalid_mute_request">>} ->
                    elib_response:error_with_status(Req0, 400, <<"invalid_mute_request">>, 400);
                {error, <<"idempotency_conflict">>} ->
                    elib_response:error_with_status(Req0, 409, <<"idempotency_conflict">>, 409);
                {error, <<"service_unavailable">>} ->
                    elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
                {error, Reason} ->
                    elib_response:error(Req0, fmt_reason(Reason))
            end
    end.

submit_mute(#{journal_http_auth := Auth}, _, Group, Target, Duration, Request) ->
    group_member_logic:mute_http(Group, Target, Duration, Request, Auth);
submit_mute(_, Actor, Group, Target, 0, Request) ->
    group_member_logic:unmute(Actor, Group, Target, Request);
submit_mute(_, Actor, Group, Target, Duration, Request) ->
    group_member_logic:mute(Actor, Group, Target, Duration, Request).

mute_request(PostVals) ->
    maps:with([<<"request_id">>, <<"issued_at_ms">>], PostVals).

%% @doc 更新群成员角色
%% 更新指定群成员的角色
%%
%% @param Req0 Cowboy请求对象，包含群组ID、用户ID和角色
%% @param State 状态映射，包含 current_uid
%% @return 返回成功或错误响应
%% @end
-spec role(cowboy_req:req(), map()) -> cowboy_req:req().
role(Req0, State) ->
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    UserId = maps:get(<<"user_id">>, PostVals, 0),
    Role = elib_cnv:safe_to_integer(maps:get(<<"role">>, PostVals, 0)),

    Gid2 = elib_cnv:safe_to_integer(Gid),
    UserId2 = elib_cnv:safe_to_integer(UserId),

    if
        Gid2 =< 0 ->
            elib_response:error(Req0, <<"群组ID格式有误"/utf8>>);
        UserId2 =< 0 ->
            elib_response:error(Req0, <<"用户ID格式有误"/utf8>>);
        not (Role =:= 1 orelse Role =:= 2 orelse Role =:= 3 orelse Role =:= 5) ->
            elib_response:error(Req0, <<"角色值必须为1、2、3或5；群主角色只能通过转让变更"/utf8>>);
        true ->
            Result = group_member_logic:role_change_http(
                Gid2,
                UserId2,
                set_role,
                Role,
                maps:get(<<"request_id">>, PostVals, undefined),
                State
            ),
            role_change_response(Req0, #{<<"gid">> => Gid, <<"user_id">> => UserId}, Result)
    end.

role_change_response(Req, Details, {ok, Receipt}) ->
    elib_response:success(Req, maps:merge(Details, Receipt), "success.");
role_change_response(Req, _, {error, invalid_request}) ->
    elib_response:error_with_status(Req, 400, <<"invalid_group_role_change">>, 400);
role_change_response(Req, _, {error, conflict}) ->
    elib_response:error_with_status(Req, 409, <<"idempotency_conflict">>, 409);
role_change_response(Req, _, {error, forbidden}) ->
    elib_response:error_with_status(Req, 403, <<"group_role_change_denied">>, 403);
role_change_response(Req, _, {error, rate_limited}) ->
    elib_response:error_with_status(Req, 429, <<"group_role_rate_limited">>, 429);
role_change_response(Req, _, {error, unavailable}) ->
    elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503).

%% @doc 转换群组成员分页数据
%% 将群组成员数据进行编码转换
%%
%% @param Payload 原始分页数据
%% @return 转换后的分页数据
%% @end
-spec page_transfer(map()) -> map().
page_transfer(Payload) ->
    Key = payload_list_key(Payload),
    Li = maps:get(Key, Payload, []),
    Li2 = group_member_transfer:member_list(Li),
    Payload#{Key => Li2}.

-spec payload_list_key(map()) -> list | binary().
payload_list_key(Payload) ->
    case maps:is_key(list, Payload) of
        true ->
            list;
        false ->
            case maps:is_key(<<"list">>, Payload) of
                true -> <<"list">>;
                false -> list
            end
    end.

%% @doc 错误原因安全转文案：binary（logic 层已中文化的业务消息，
%% 如「你没有权限禁言群成员」）直接透传；atom / 复杂 term
%% （如 epgsql 错误元组）记录日志后兜底为通用中文，
%% 避免英文码和 term dump 直达用户。
%% 与 group_vote_handler:fmt_reason/1 同一约定。
-spec fmt_reason(term()) -> binary().
fmt_reason(Reason) when is_binary(Reason) ->
    Reason;
fmt_reason(Reason) ->
    ?ERROR_LOG([<<"group_member_handler op failed">>, Reason]),
    <<"操作失败，请稍后重试"/utf8>>.
