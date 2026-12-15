-module(group_handler).
-dialyzer(
    {nowarn_function, [
        add/2,
        payload_list_key/1,
        receipt_request_id/1,
        recover_only_flag/1,
        respond_group_add_receipt/4
    ]}
).
%% Thin HTTP adapter for the core group_collab boundary.
%% Keep transport parsing here and route domain work through group_logic.

-dialyzer({nowarn_function, [validate_gid/1, process_group_edit/5, edit/2, handle_action/3]}).

-behaviour(cowboy_rest).

-export([init/2]).
-export([handle_action/3]).

-include("log.hrl").
%% W04.b（channel-group-ux v2.2 §6.4）：创建受理稳定错误符号。
-include("error_code.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 初始化群组处理器
%% 根据请求中的 action 参数调用相应的处理函数
%%
%% @param Req0 Cowboy请求对象
%% @param State0 状态映射，包含 action 和 current_uid 等信息
%% @return {ok, Req1, State} 处理后的请求对象和状态
%% @end
-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Req1 = handle_action(Action, Req0, State),
    {ok, Req1, State}.

%% @doc Action 分发处理
%% 将不同的 action 分发到对应的处理函数
-spec handle_action(atom() | false, cowboy_req:req(), map()) -> cowboy_req:req().
handle_action(face2face, Req, State) ->
    face2face(Req, State);
handle_action(face2face_save, Req, State) ->
    face2face_save(Req, State);
handle_action(add, Req, State) ->
    add(Req, State);
handle_action(edit, Req, State) ->
    edit(Req, State);
handle_action(set_e2ee_mode, Req, State) ->
    set_e2ee_mode(Req, State);
handle_action(dissolve, Req, State) ->
    dissolve(Req, State);
handle_action(detail, Req, State) ->
    detail(Req, State);
handle_action(transfer, Req, State) ->
    transfer(Req, State);
handle_action(page, Req, State) ->
    Qs0 = cowboy_req:parse_qs(Req),
    Attr = proplists:get_value(<<"attr">>, Qs0, undefined),
    %% W07.b（C2 个人群 cursor 协议）：显式 pagination=cursor 才走新协议
    %% （J27.a：旧客户端不带该参数 → 旧 page/size envelope 逐字不变）。
    case proplists:get_value(<<"pagination">>, Qs0, <<>>) of
        <<"cursor">> -> page_cursor(Req, State, Attr);
        _ -> page(Req, State, Attr)
    end;
handle_action(msg_page, Req, State) ->
    msg_page(Req, State);
handle_action(qrcode, Req, State) ->
    qrcode(Req, State);
handle_action(qrcode_token, Req, State) ->
    qrcode_token(Req, State);
handle_action(remark, Req, State) ->
    remark(Req, State);
handle_action(false, Req, _State) ->
    Req.

%% @doc 获取群组详情
%% 查询指定群组的详细信息
%%
%% @param Req0 Cowboy请求对象，包含群组ID
%% @param _State 状态映射
%% @return 返回包含群组详情的响应
%% @end
%% T5（双体验 v2.5.2）：workspace 群要求请求者为 active 工作区成员（403 边界）；
%% 未绑定讨论区的 personal 群保留旧规则；绑定群另验当前权益与 active 成员。
-spec detail(cowboy_req:req(), map()) -> cowboy_req:req().
detail(Req0, State) ->
    Uid = maps:get(current_uid, State, 0),
    Qs1 = cowboy_req:parse_qs(Req0),
    Gid = proplists:get_value(<<"gid">>, Qs1, <<>>),
    IncludeSendPermission =
        proplists:get_value(<<"include_send_permission">>, Qs1) =:= <<"1">> andalso
            cowboy_req:method(Req0) =:= <<"GET">>,
    Req1 =
        case IncludeSendPermission of
            true -> cowboy_req:set_resp_header(<<"cache-control">>, <<"no-store">>, Req0);
            false -> Req0
        end,
    case workspace_resolver:guard_group_gid(Uid, Gid) of
        {error, {403, Msg}} ->
            elib_response:error(Req1, Msg, 403);
        %% 边界守卫 DB 异常 fail-closed（503，不吞异常放行）
        {error, {503, Msg}} ->
            elib_response:error(Req1, Msg, 503);
        ok ->
            detail_allowed(Req1, Gid, Uid, IncludeSendPermission)
    end.

-spec detail_allowed(cowboy_req:req(), binary(), integer(), boolean()) -> cowboy_req:req().
detail_allowed(Req0, Gid, Uid, IncludeSendPermission) ->
    case imboy_error:validate_id(Req0, Gid) of
        {error, Req} ->
            Req;
        {ok, Gid2} ->
            case micro_community_access_logic:guard_group_detail(Uid, Gid2) of
                ok -> detail_read(Req0, Gid2, Uid, IncludeSendPermission);
                {error, {Code, Msg}} -> elib_response:error(Req0, Msg, Code)
            end
    end.

detail_read(Req0, Gid2, Uid, IncludeSendPermission) ->
    % P1-7b: 显式安全列（排除 chat_aes_key）
    % e2ee_mode 必须随详情下发：客户端（group_api.dart P0-B B4）依赖它
    % 同步本地加密旗标，覆盖「开关广播后才入群」的成员；此前列清单
    % 遗漏该字段属 P1-7b 收紧时引入的契约回退（2026-09-03 真机夹具
    % flow 定案：set_e2ee_mode 落库+S2C 广播均正常，唯 detail 回读恒 0）。
    GroupCols =
        <<
            "id,type,join_limit,content_limit,owner_uid,creator_uid,member_max,member_count,introduction,avatar,title,"
            "status,scope,workspace_id,e2ee_mode,updated_at,created_at,group_edit_revision"
        >>,
    case group_logic:find_by_id(Gid2, GroupCols) of
        {error, _Reason} ->
            elib_response:error(Req0, "群组不存在");
        G ->
            Detail = group_logic:group_transfer(G),
            Payload = maybe_send_permission(IncludeSendPermission, Detail, G, Gid2, Uid),
            elib_response:success(Req0, Payload, "success.")
    end.

maybe_send_permission(true, Detail, Group, Gid, Uid) when is_integer(Uid), Uid > 0 ->
    Detail#{
        <<"send_permission">> => #{
            <<"gid">> => Gid,
            <<"self_uid">> => Uid,
            <<"send_allowed">> => send_allowed(Group, Gid, Uid)
        }
    };
maybe_send_permission(_, Detail, _, _, _) ->
    Detail.

send_allowed(#{<<"status">> := 1}, Gid, Uid) ->
    try
        group_member_logic:send_precheck(Gid, Uid) =:= member
    catch
        _:_ -> false
    end;
send_allowed(_, _, _) ->
    false.

%% @doc 面对面建群
%% 通过面对面建群功能创建群组
%%
%% @param Req0 Cowboy请求对象，包含位置信息和验证码
%% @param State 状态映射，包含 current_uid
%% @return 返回包含群组信息的响应
%% @end
-spec face2face(cowboy_req:req(), map()) -> cowboy_req:req().
face2face(Req0, State) ->
    Qs2 = cowboy_req:parse_qs(Req0),
    Lng = proplists:get_value(<<"longitude">>, Qs2, undefined),
    Lat = proplists:get_value(<<"latitude">>, Qs2, undefined),
    Code = proplists:get_value(<<"code">>, Qs2, <<>>),
    Uid = maps:get(current_uid, State),
    case imboy_rate_limit:check(three_second_once, Uid) of
        {error, unavailable} ->
            elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
        {limit_exceeded, _, _} ->
            elib_response:error(Req0, "在处理中，请稍后重试");
        _ ->
            case group_logic:face2face(Uid, Code, Lng, Lat) of
                {ok, Gid} ->
                    Gid2 = Gid,
                    #{to_uid_list := ToUidLi2, payload := Payload} =
                        group_logic:face2face_notify_payload(Uid, Gid),
                    ToUidLi = group_logic:member_uids(Gid),
                    %% v2.0: 使用 send/7 API
                    Action = <<"group_member_join">>,
                    group_logic:notify_member_join(Uid, ToUidLi2, Action, Payload),

                    MemberListRes =
                        group_logic:member_list_by_uids(ToUidLi),
                    MemberList =
                        case MemberListRes of
                            {ok, L} ->
                                L;
                            _ ->
                                []
                        end,
                    elib_response:success(
                        Req0,
                        #{
                            gid => Gid2,
                            member_list =>
                                group_member_transfer:member_list(MemberList)
                        },
                        "success."
                    );
                {error, Msg} ->
                    elib_response:error(Req0, Msg)
            end
    end.

%% @doc 面对面建群保存
%% 保存面对面建群的验证码和群组信息
%%
%% @param Req0 Cowboy请求对象，包含验证码和群组ID
%% @param State 状态映射，包含 current_uid
%% @return 返回包含群组信息和成员列表的响应
%% @end
-spec face2face_save(cowboy_req:req(), map()) -> cowboy_req:req().
face2face_save(Req0, State) ->
    PostVals = elib_param:post(Req0),
    Code = maps:get(<<"code">>, PostVals, []),
    Gid = maps:get(<<"gid">>, PostVals, []),
    Uid = maps:get(current_uid, State),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    case group_logic:face2face_save(Code, Gid2, Uid) of
        {ok, _} ->
            case group_member_logic:list_member(Gid2) of
                {error, Reason} ->
                    elib_response:error(Req0, Reason);
                {ok, MemberList} ->
                    % P1-7b: 显式安全列（排除 chat_aes_key）
                    GroupCols =
                        <<
                            "id,type,join_limit,content_limit,owner_uid,creator_uid,member_max,member_count,"
                            "introduction,avatar,title,status,updated_at,created_at"
                        >>,
                    case group_logic:find_by_id(Gid2, GroupCols) of
                        {error, Reason2} ->
                            elib_response:error(Req0, Reason2);
                        G2 ->
                            elib_response:success(
                                Req0,
                                #{
                                    group => group_logic:group_transfer(G2),
                                    member_list =>
                                        group_member_transfer:member_list(MemberList)
                                },
                                "success."
                            )
                    end
            end;
        {error, Reason} ->
            elib_response:error(Req0, Reason)
        %% 旧 {rollback,_} 分支已删：group_logic:face2face_save/3 将一切失败
        %% （含事务回滚形状）规约为 {error, Binary}，文案兜底在 logic 层。
    end.

%% @doc 创建群组
%% 创建一个新的群组
%%
%% @param Req0 Cowboy请求对象，包含群组信息和成员列表
%% @param State 状态映射，包含 current_uid
%% @return 返回包含群组信息的响应
%% @end
%% T5（双体验 v2.5.2）：接受可选 scope+workspace_id；
%% 缺省/personal 与既有行为完全一致（回归红线）。
-spec add(cowboy_req:req(), map()) -> cowboy_req:req().
add(Req0, State) ->
    Uid = maps:get(current_uid, State),
    % 类型: 1 公开群组  2 私有群组
    Type = 2,
    case imboy_rate_limit:check(three_second_once, Uid) of
        {error, unavailable} ->
            elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
        {limit_exceeded, _, _} ->
            elib_response:error(Req0, "在处理中，请稍后重试");
        _ ->
            Count = group_logic:count_by_owner(Uid),
            PostVals = elib_param:post(Req0),
            MemberUids = maps:get(<<"member_uids">>, PostVals, []),
            % 确保 MemberUids 是一个列表
            MemberUids2 =
                case MemberUids of
                    List when is_list(List) -> List;
                    _ -> []
                end,
            Scope = maps:get(<<"scope">>, PostVals, <<"personal">>),
            WorkspaceId = elib_cnv:safe_to_integer(maps:get(<<"workspace_id">>, PostVals, 0)),
            %% F2-C：legacy 与 receipt 共用同一 title 源。legacy 无受理回执，
            %% title 交给 group_logic:add/6 在同一建群事务内写入（与 receipt
            %% 路径同序同校验口径）。
            Title = elib_cnv:safe_to_binary(maps:get(<<"title">>, PostVals, <<>>)),
            %% W04.b（channel-group-ux v2.2 §6.4 C1）：携带非空 request_id 的
            %% 请求走受理合同（占位/重放/recover_only）；缺失或空串走旧路径，
            %% 行为零变化（回归红线）。绝不剥离客户端已携带的键。
            case receipt_request_id(PostVals) of
                <<>> ->
                    case
                        group_logic:add(Count, Uid, Type, MemberUids2, {Scope, WorkspaceId}, Title)
                    of
                        {ok, Gid} ->
                            case group_logic:find_by_id(Gid, <<"*">>) of
                                {error, Reason} ->
                                    elib_response:error(Req0, Reason);
                                GData ->
                                    GData3 = group_logic:group_transfer(GData),
                                    case group_member_logic:list_member(Gid) of
                                        {error, Reason2} ->
                                            elib_response:error(Req0, Reason2);
                                        {ok, MemberList} ->
                                            elib_response:success(
                                                Req0,
                                                #{
                                                    group => GData3,
                                                    member_list =>
                                                        group_member_transfer:member_list(
                                                            MemberList
                                                        )
                                                },
                                                "success."
                                            )
                                    end
                            end;
                        {error, {Code, Msg}} ->
                            %% T5：scope 校验错误（400/403/409）带稳定错误码
                            elib_response:error(Req0, Msg, Code);
                        {error, Msg} ->
                            elib_response:error(Req0, Msg);
                        %% 兜底：with_tx reraise 的 throw 形态 {error, throw, Reason}
                        %% 不让 handler crash，统一转成可读错误返回前端。
                        {error, throw, ThrowReason} ->
                            ?ERROR_LOG([group_add_handler_throw, Uid, ThrowReason]),
                            elib_response:error(Req0, <<"群创建失败，请稍后重试"/utf8>>);
                        Unexpected ->
                            ?ERROR_LOG([group_add_handler_unexpected, Uid, Unexpected]),
                            elib_response:error(Req0, <<"群创建失败，请稍后重试"/utf8>>)
                    end;
                RequestId ->
                    RecoverOnly = recover_only_flag(PostVals),
                    respond_group_add_receipt(
                        Req0,
                        Uid,
                        RequestId,
                        group_logic:add_with_receipt(
                            Count,
                            Uid,
                            Type,
                            MemberUids2,
                            {Scope, WorkspaceId},
                            RequestId,
                            Title,
                            RecoverOnly
                        )
                    )
            end
    end.

%% ===================================================================
%% W04.b（channel-group-ux v2.2 §6.4 C1）：创建受理合同响应
%% ===================================================================

%% request_id 解析：非空二进制视为新合同意图；缺失/空串走旧路径。
-spec receipt_request_id(map()) -> binary().
receipt_request_id(PostVals) when is_map(PostVals) ->
    Raw =
        case maps:get(<<"request_id">>, PostVals, <<>>) of
            Bin when is_binary(Bin) -> Bin;
            Other -> elib_cnv:safe_to_binary(Other)
        end,
    elib_str:trunc(string:trim(Raw), 128);
receipt_request_id(_) ->
    <<>>.

%% recover_only 只查标志（§6.4：>=24h 的未知意图绝不创建，只查）。
-spec recover_only_flag(map()) -> boolean().
recover_only_flag(PostVals) when is_map(PostVals) ->
    case maps:get(<<"recover_only">>, PostVals, false) of
        true -> true;
        <<"true">> -> true;
        1 -> true;
        <<"1">> -> true;
        _ -> false
    end;
recover_only_flag(_) ->
    false.

%% 受理结果 → HTTP 响应：成功附 request_id/creation_state 增量字段；
%% 四个稳定错误符号分开（§6.4），错误 envelope payload 携带核对元信息
%%（request_id，可达时附 gid），不泄露名称/成员。
-spec respond_group_add_receipt(cowboy_req:req(), integer(), binary(), term()) ->
    cowboy_req:req().
respond_group_add_receipt(Req0, _Uid, RequestId, {ok, Gid, CreationState}) ->
    case group_logic:find_by_id(Gid, <<"*">>) of
        {error, Reason} ->
            elib_response:error(Req0, Reason);
        GData ->
            GData3 = group_logic:group_transfer(GData),
            case group_member_logic:list_member(Gid) of
                {error, Reason2} ->
                    elib_response:error(Req0, Reason2);
                {ok, MemberList} ->
                    elib_response:success(
                        Req0,
                        #{
                            group => GData3,
                            member_list => group_member_transfer:member_list(MemberList),
                            request_id => RequestId,
                            creation_state => CreationState
                        },
                        "success."
                    )
            end
    end;
respond_group_add_receipt(Req0, _Uid, RequestId, {error, request_id_conflict}) ->
    elib_response:error_with_status(
        Req0,
        409,
        <<"request_id_conflict：同一 request_id 已绑定不同的创建内容"/utf8>>,
        #{<<"request_id">> => RequestId},
        ?ERR_CREATE_REQUEST_ID_CONFLICT
    );
respond_group_add_receipt(Req0, _Uid, RequestId, {error, create_not_accepted}) ->
    %% 仅表示查询时未见已提交受理，不证明在途请求不会迟到（§6.4）。
    elib_response:error_with_status(
        Req0,
        404,
        <<"create_not_accepted：查询时未见该 request_id 的受理记录"/utf8>>,
        #{<<"request_id">> => RequestId},
        ?ERR_CREATE_NOT_ACCEPTED
    );
respond_group_add_receipt(Req0, _Uid, RequestId, {error, {create_recovery_expired, Gid}}) ->
    elib_response:error_with_status(
        Req0,
        410,
        <<"create_recovery_expired：受理结果已超过7天保留窗口，仅可用于核对"/utf8>>,
        #{<<"request_id">> => RequestId, <<"gid">> => Gid},
        ?ERR_CREATE_RECOVERY_EXPIRED
    );
respond_group_add_receipt(Req0, _Uid, RequestId, {error, {create_resource_unavailable, Gid}}) ->
    Payload =
        case is_integer(Gid) andalso Gid > 0 of
            true -> #{<<"request_id">> => RequestId, <<"gid">> => Gid};
            false -> #{<<"request_id">> => RequestId}
        end,
    elib_response:error_with_status(
        Req0,
        409,
        <<"create_resource_unavailable：该创建结果当前不可用"/utf8>>,
        Payload,
        ?ERR_CREATE_RESOURCE_UNAVAILABLE
    );
respond_group_add_receipt(Req0, _Uid, _RequestId, {error, {Code, Msg}}) ->
    elib_response:error(Req0, Msg, Code);
respond_group_add_receipt(Req0, _Uid, _RequestId, {error, Msg}) when is_binary(Msg) ->
    elib_response:error(Req0, Msg);
respond_group_add_receipt(Req0, Uid, RequestId, Unexpected) ->
    ?ERROR_LOG([group_add_receipt_unexpected, Uid, RequestId, Unexpected]),
    elib_response:error(Req0, <<"群创建失败，请稍后重试"/utf8>>).

%% @doc 编辑群组信息
%% 修改群组的标题、头像、简介等信息
%%
%% @param Req0 Cowboy请求对象，包含群组ID和要修改的信息
%% @param State 状态映射，包含 current_uid
%% @return 返回成功或错误响应
%% @end
-spec edit(cowboy_req:req(), map()) -> cowboy_req:req().
edit(Req0, State) ->
    Uid = maps:get(current_uid, State),
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    Gid2 = elib_cnv:safe_to_integer(Gid),

    % 构建更新数据
    Data = build_group_update_data(PostVals),

    case validate_gid(Gid2) of
        {error, Msg} ->
            elib_response:error(Req0, Msg);
        ok ->
            %% T5（双体验 v2.5.2）：scope/workspace_id 创建后不可变（§1.4.2 规则 9）。
            %% build_group_update_data 白名单本就不含这两个键，此处显式拒绝
            %% 提交了这两个字段的请求（400，不静默忽略）。
            case
                maps:is_key(<<"scope">>, PostVals) orelse maps:is_key(<<"workspace_id">>, PostVals)
            of
                true ->
                    elib_response:error(Req0, <<"scope 与 workspace_id 创建后不可修改"/utf8>>, 400);
                false ->
                    process_group_edit(Req0, Uid, Gid, Gid2, Data)
            end
    end.

%% @doc 开启群级 E2EE（仅群主，0→1 单向，P0-B B4）
-spec set_e2ee_mode(cowboy_req:req(), map()) -> cowboy_req:req().
set_e2ee_mode(Req0, State) ->
    Uid = maps:get(current_uid, State),
    PostVals = elib_param:post(Req0),
    Gid = elib_cnv:safe_to_integer(maps:get(<<"gid">>, PostVals, 0)),
    Mode = elib_cnv:safe_to_integer(maps:get(<<"e2ee_mode">>, PostVals, -1)),
    %% 参数/业务规则错误（含 0→1 单向限制）→ 400；越权 → 403（security-reviewer L1）
    case is_integer(Gid) andalso Gid > 0 andalso Mode =:= 1 of
        false ->
            elib_response:error(Req0, <<"参数不合法，仅支持 gid>0 且 e2ee_mode=1"/utf8>>, 400);
        true ->
            case group_logic:set_e2ee_mode(Uid, Gid, Mode) of
                ok ->
                    elib_response:success(Req0, #{
                        <<"gid">> => Gid, <<"e2ee_mode">> => Mode
                    });
                {error, unavailable} ->
                    elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
                {error, Msg} ->
                    elib_response:error(Req0, Msg, 403)
            end
    end.

%% @doc 构建群组更新数据
-spec build_group_update_data(map()) -> map().
build_group_update_data(PostVals) ->
    Fields = [<<"title">>, <<"avatar">>, <<"introduction">>],
    lists:foldl(
        fun(Field, Acc) ->
            case maps:get(Field, PostVals, undefined) of
                undefined -> Acc;
                Val -> Acc#{Field => Val}
            end
        end,
        #{},
        Fields
    ).

%% @doc 验证群组 ID
-spec validate_gid(integer()) -> ok | {error, binary()}.
validate_gid(0) -> {error, "group id 必须"};
validate_gid(Gid) when Gid > 0 -> ok;
validate_gid(_) -> {error, "group id 格式有误"}.

%% @doc 处理群组编辑
-spec process_group_edit(cowboy_req:req(), integer(), binary(), integer(), map()) ->
    cowboy_req:req().
process_group_edit(Req0, Uid, Gid, Gid2, Data) ->
    case group_logic:edit_snapshot(Uid, Gid2, Data) of
        {ok, Snapshot} ->
            elib_response:success(Req0, Snapshot#{<<"gid">> => Gid}, "success.");
        ok ->
            elib_response:success(Req0, #{<<"gid">> => Gid}, "success.");
        {error, EditReason} ->
            ?ERROR_LOG({group_edit_failed, Gid2, EditReason}),
            case EditReason of
                Msg when is_binary(Msg) -> elib_response:error(Req0, Msg, 403);
                _ -> elib_response:error(Req0, <<"群资料更新失败，请稍后重试"/utf8>>, 500)
            end
    end.

%% @doc 解散群组
%% 解散指定的群组（仅群主可操作）
%%
%% @param Req0 Cowboy请求对象，包含群组ID
%% @param State 状态映射，包含 current_uid
%% @return 返回成功或错误响应
%% @end
-spec dissolve(cowboy_req:req(), map()) -> cowboy_req:req().
dissolve(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    case imboy_rate_limit:check(per_hour_once, {group, Gid2}) of
        {error, unavailable} ->
            elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
        {limit_exceeded, _, _} ->
            elib_response:error(Req0, "在处理中，请稍后重试");
        _ when Gid2 == 0 ->
            elib_response:error(Req0, "group id 必须");
        _ when Gid2 > 0 ->
            case group_logic:dissolve(CurrentUid, Gid2) of
                ok ->
                    elib_response:success(Req0, #{<<"gid">> => Gid}, "success.");
                {error, unavailable} ->
                    elib_response:error_with_status(Req0, 503, <<"service_unavailable">>, 503);
                {error, Msg} ->
                    elib_response:error(Req0, Msg)
            end;
        _ ->
            elib_response:error(Req0, "group id 格式有误")
    end.

%% @doc 我拥有的群
%% 获取当前用户创建的群组列表（分页）
%%
%% @param Req0 Cowboy请求对象，包含分页参数
%% @param State 状态映射，包含 current_uid
%% @return 返回包含群组列表的响应
%% @end
-spec page(cowboy_req:req(), map(), term()) -> cowboy_req:req().
page(Req0, State, <<"owner">>) ->
    CurrentUid = auth_ds:current_uid(State),
    {Page, Size} = elib_param:page(Req0),
    % W07.a（C2 个人群）：可选服务端搜索词（授权交集内过滤，尾页可达）。
    Q = q_param(Req0),
    Payload =
        case group_logic:page_by_owner(CurrentUid, Page, Size, Q) of
            {ok, #{total := Total, list := Rows}} ->
                #{
                    total => Total,
                    page => Page,
                    size => Size,
                    list => Rows
                };
            _ ->
                #{
                    total => 0,
                    page => Page,
                    size => Size,
                    list => []
                }
        end,
    elib_response:success(Req0, page_transfer(Payload));
%% 我加入的群
page(Req0, State, <<"join">>) ->
    CurrentUid = auth_ds:current_uid(State),
    {Page, Size} = elib_param:page(Req0),
    % W07.a（C2 个人群）：可选服务端搜索词（授权交集内过滤，尾页可达）。
    Q = q_param(Req0),
    Payload =
        case group_logic:page_joined(CurrentUid, Page, Size, Q) of
            {ok, #{total := Total, list := Rows}} ->
                #{
                    total => Total,
                    page => Page,
                    size => Size,
                    list => Rows
                };
            _ ->
                #{
                    total => 0,
                    page => Page,
                    size => Size,
                    list => []
                }
        end,
    elib_response:success(Req0, page_transfer(Payload));
%% 我管理的群（群主/副群主/管理员）
page(Req0, State, <<"manager">>) ->
    CurrentUid = auth_ds:current_uid(State),
    {Page, Size} = elib_param:page(Req0),
    % W07.a（C2 个人群）：可选服务端搜索词（授权交集内过滤，尾页可达）。
    Q = q_param(Req0),
    Payload =
        case group_logic:page_managed(CurrentUid, Page, Size, Q) of
            {ok, #{total := Total, list := Rows}} ->
                #{
                    total => Total,
                    page => Page,
                    size => Size,
                    list => Rows
                };
            _ ->
                #{
                    total => 0,
                    page => Page,
                    size => Size,
                    list => []
                }
        end,
    elib_response:success(Req0, page_transfer(Payload));
%% 兜底：未传 attr 或传入未知 attr 时，默认返回 owner 视图
page(Req0, State, _Attr) ->
    page(Req0, State, <<"owner">>).

%% @doc 群组消息分页
%% 获取群组的消息列表（分页）
%%
%% @param Req0 Cowboy请求对象，包含群组ID和分页参数
%% @param State 状态映射，包含 current_uid
%% @return 返回包含消息列表的响应
%% @end
-spec msg_page(cowboy_req:req(), map()) -> cowboy_req:req().
msg_page(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    Qs3 = cowboy_req:parse_qs(Req0),
    Gid = proplists:get_value(<<"gid">>, Qs3, undefined),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    %% T5（双体验 v2.5.2）：workspace 群消息直访不能绕过 Workspace 边界；
    %% personal 群零行为变化。
    case workspace_resolver:guard_group_gid(CurrentUid, Gid2) of
        {error, {403, Msg}} ->
            elib_response:error(Req0, Msg, 403);
        %% 边界守卫 DB 异常 fail-closed（503，不吞异常放行）
        {error, {503, Msg}} ->
            elib_response:error(Req0, Msg, 503);
        ok ->
            msg_page_allowed(Req0, CurrentUid, Gid2)
    end.

-spec msg_page_allowed(cowboy_req:req(), integer(), integer()) -> cowboy_req:req().
msg_page_allowed(Req0, CurrentUid, Gid2) ->
    GM = group_logic:is_member(Gid2, CurrentUid),
    GMSize = maps:size(GM),
    %% msg_c2g 的群列是 to_id（见 00000006_msg_c2g.up.sql），不是 to_groupid
    Where0 = #{to_id => Gid2},
    Where =
        case elib_param:int(last_time, Req0, 0) of
            {ok, Last} when Last > 0 ->
                Where0#{created_at => {op, <<">=">>, elib_dt:to_rfc3339(Last)}};
            _ ->
                Where0
        end,
    case Gid2 of
        0 ->
            elib_response:error(Req0, "group id 必须");
        _ when GMSize == 0 ->
            elib_response:error(Req0, "你不是群成员");
        _ ->
            {Page, Size} = elib_param:page(Req0),
            Payload =
                case group_logic:msg_page(Where, Page, Size) of
                    {ok, #{total := Total, list := Rows}} ->
                        #{
                            total => Total,
                            page => Page,
                            size => Size,
                            list => Rows
                        };
                    _ ->
                        #{
                            total => 0,
                            page => Page,
                            size => Size,
                            list => []
                        }
                end,
            elib_response:success(Req0, msg_page_transfer(Payload))
    end.

%% @doc 群转让
%% 将群组转让给指定的新群主
%%
%% @param Req0 Cowboy请求对象，包含群组ID和新群主ID
%% @param State 状态映射，包含 current_uid
%% @return 返回成功或错误响应
%% @end
-spec transfer(cowboy_req:req(), map()) -> cowboy_req:req().
transfer(Req0, State) ->
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    NewOwnerUid = maps:get(<<"new_owner_uid">>, PostVals, 0),
    NewOwnerUid2 = elib_cnv:safe_to_integer(NewOwnerUid),

    if
        Gid2 =< 0 ->
            elib_response:error(Req0, "group id 必须");
        NewOwnerUid2 =< 0 ->
            elib_response:error(Req0, "新群主 id 必须");
        true ->
            Result = group_member_logic:role_change_http(
                Gid2,
                NewOwnerUid2,
                transfer,
                1,
                maps:get(<<"request_id">>, PostVals, undefined),
                State
            ),
            group_member_handler:role_change_response(Req0, #{<<"gid">> => Gid}, Result)
    end.

%% @doc 扫描群二维码
%% 通过扫描群二维码加入群组
%%
%% @param Req0 Cowboy请求对象，包含群组ID和验证信息
%% @param State 状态映射，包含 current_uid
%% @return 返回包含群组信息的响应
%% @end
-spec qrcode_token(cowboy_req:req(), map()) -> cowboy_req:req().
qrcode_token(Req, State) ->
    case cowboy_req:method(Req) of
        <<"POST">> ->
            Values = elib_param:post(Req),
            Gid = elib_cnv:safe_to_integer(maps:get(<<"gid">>, Values, 0)),
            case group_logic:issue_qrcode_invite(auth_ds:current_uid(State), Gid) of
                {ok, Invite} -> elib_response:success(Req, Invite);
                {error, {Code, Msg}} -> elib_response:error(Req, Msg, Code)
            end;
        _ ->
            elib_response:error(Req, <<"method not allowed">>, 405)
    end.

-spec qrcode(cowboy_req:req(), map()) -> cowboy_req:req().
qrcode(Req, State) ->
    Qs = cowboy_req:parse_qs(Req),
    Gid = elib_cnv:safe_to_integer(proplists:get_value(<<"id">>, Qs, 0)),
    Token = proplists:get_value(<<"tk">>, Qs, <<>>),
    Uid = auth_ds:current_uid(State),
    %% Legacy md5(exp + app key) is deliberately rejected. The query's exp is
    %% only a display hint; signed claims are the sole expiration authority.
    case group_logic:redeem_qrcode_invite(Uid, Gid, Token) of
        ok ->
            qrcode_group_card(Req, Gid, Uid, fun group_logic:find_member/2);
        {ok, journal_rejoined} ->
            qrcode_group_card(Req, Gid, Uid, fun group_logic:find_rejoined_qrcode_member/2);
        {error, {Code, Msg}} when is_integer(Code) ->
            elib_response:error(Req, Msg, Code);
        {error, workspace_membership_required} ->
            elib_response:error(Req, <<"workspace_membership_required"/utf8>>, 409);
        {error, JoinError} ->
            elib_response:error(Req, JoinError)
    end.

qrcode_group_card(Req, Gid, Uid, ReadMember) ->
    Columns = <<"id,title,avatar,member_count,member_max">>,
    case group_logic:find_by_id(Gid, Columns) of
        Group when is_map(Group), map_size(Group) > 0 ->
            case ReadMember(Gid, Uid) of
                Member when is_map(Member), map_size(Member) > 0 ->
                    [Card] = group_member_transfer:member_list([Member]),
                    elib_response:success(
                        Req,
                        group_logic:group_transfer(
                            Group#{<<"type">> => <<"group">>, <<"group_member">> => Card}
                        )
                    );
                _ ->
                    elib_response:error(Req, <<"群成员状态暂不可用"/utf8>>, 503)
            end;
        _ ->
            elib_response:error(Req, <<"群组不存在"/utf8>>, 404)
    end.

%% @doc 获取或更新群备注（仅自己可见）
%% GET  /v1/group/remark?gid=<gid>       → 返回当前用户对该群的备注
%% POST /v1/group/remark {gid, remark}   → 更新备注
%%
%% @param Req0 Cowboy请求对象
%% @param State 状态映射，包含 current_uid
%% @return 返回备注信息或成功响应
%% @end
-spec remark(cowboy_req:req(), map()) -> cowboy_req:req().
remark(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    Method = cowboy_req:method(Req0),
    remark(Method, Req0, State, CurrentUid).

remark(<<"GET">>, Req0, _State, CurrentUid) ->
    Qs = cowboy_req:parse_qs(Req0),
    Gid = proplists:get_value(<<"gid">>, Qs, <<>>),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    case Gid2 of
        0 ->
            elib_response:error(Req0, <<"group id 必须"/utf8>>);
        _ ->
            Member = group_logic:get_remark(Gid2, CurrentUid),
            Remark = maps:get(<<"remark">>, Member, <<"">>),
            elib_response:success(Req0, #{<<"remark">> => Remark, <<"gid">> => Gid}, "success.")
    end;
remark(<<"POST">>, Req0, _State, CurrentUid) ->
    PostVals = elib_param:post(Req0),
    Gid = maps:get(<<"gid">>, PostVals, 0),
    Gid2 = elib_cnv:safe_to_integer(Gid),
    case Gid2 of
        0 ->
            elib_response:error(Req0, <<"group id 必须"/utf8>>);
        _ ->
            Remark = maps:get(<<"remark">>, PostVals, <<"">>),
            case group_logic:update_remark(Gid2, CurrentUid, Remark) of
                {ok, _} ->
                    elib_response:success(Req0, #{<<"gid">> => Gid}, "success.");
                {error, <<"你不是该群成员"/utf8>> = ErrMsg} ->
                    elib_response:error(Req0, ErrMsg);
                {error, Reason} ->
                    ?ERROR_LOG(["group remark update error: ", Reason]),
                    elib_response:error(Req0, <<"更新失败"/utf8>>)
            end
    end;
remark(_, Req0, _State, _CurrentUid) ->
    Req0.

%% ===================================================================
%% EUnit tests.
%% ===================================================================

%% @doc 转换群组分页数据
%% 将群组数据进行编码转换
%%
%% @param Payload 原始分页数据
%% @return 转换后的分页数据
%% @end
-spec page_transfer(map()) -> map().
page_transfer(Payload) ->
    Key = payload_list_key(Payload),
    Li = maps:get(Key, Payload, []),
    Li2 = [group_logic:group_transfer(M) || M <- Li],
    Payload#{Key => Li2}.

%% @doc 转换群组消息分页数据
%% 将群组消息数据进行编码转换
%%
%% @param Payload 原始分页数据
%% @return 转换后的分页数据
%% @end
-spec msg_page_transfer(map()) -> map().
msg_page_transfer(Payload) ->
    Key = payload_list_key(Payload),
    Li = maps:get(Key, Payload, []),
    Li2 = [
        msg_journal_c2g_event:normalize_history_text(group_logic:group_transfer(M))
     || M <- Li
    ],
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

%% W07.a（C2 个人群）：page 列表的可选服务端搜索词。
%% 缺席/空白 → <<>>（旧客户端行为零变化）；trim + 64 字符截断 + LIKE 转义
%% 在 ds 层统一处理。
-spec q_param(cowboy_req:req()) -> binary().
q_param(Req) ->
    Qs = cowboy_req:parse_qs(Req),
    Raw = proplists:get_value(<<"q">>, Qs, <<>>),
    case is_binary(Raw) of
        true -> Raw;
        false -> elib_cnv:safe_to_binary(Raw)
    end.

%% ===================================================================
%% W07.b（C2 个人群 cursor 协议）：pagination=cursor 分支
%% ===================================================================

%% 合同（C2/J20/J27.c）：
%%   * envelope：{list, has_more, next_cursor}；末页 next_cursor=null(<<>>)
%%     且 has_more=false；非终止游标必须前进（upper=本页末行 id）；
%%   * 游标绑定 uid/scope/list_kind/规范 q/排序版本/上界——绑定不符
%%     （关键词/范围换代、跨账号、篡改）一律 400 invalid_request，
%%     **绝不回落第 1 页**；过期单独 400；
%%   * 签名密钥缺失 → 503（fail-closed，不以弱密钥继续）；
%%   * list 行投影与旧 page/size 路径一致（group_transfer）。
-spec page_cursor(cowboy_req:req(), map(), term()) -> cowboy_req:req().
page_cursor(Req0, State, Attr) ->
    case attr_kind(Attr) of
        {ok, Kind} ->
            Uid = auth_ds:current_uid(State),
            Qs = cowboy_req:parse_qs(Req0),
            Q = q_param(Req0),
            Ctx = #{scope => <<"personal">>, workspace_id => 0, q => Q},
            case resolve_cursor_limit(Qs, Uid, Kind, Ctx) of
                {ok, BeforeId, Limit} ->
                    respond_cursor_page(Req0, Uid, Kind, Ctx, BeforeId, Limit);
                {error, Status, Msg} ->
                    elib_response:error(Req0, Msg, Status)
            end;
        error ->
            %% 未知 attr 在旧路径已有行为（page/3 无匹配子句 → cowboy rest
            %% false 分支）；游标协议不扩其语义。
            page(Req0, State, Attr)
    end.

-spec attr_kind(term()) -> {ok, binary()} | error.
attr_kind(<<"owner">>) -> {ok, <<"group_owned">>};
attr_kind(<<"join">>) -> {ok, <<"group_joined">>};
attr_kind(<<"manager">>) -> {ok, <<"group_managed">>};
attr_kind(_) -> error.

%% 解析 cursor/limit 并验游标绑定 → {BeforeId, Limit} | {error, Status, Msg}。
-spec resolve_cursor_limit(list(), integer(), binary(), map()) ->
    {ok, integer(), pos_integer()} | {error, integer(), binary()}.
resolve_cursor_limit(Qs, Uid, Kind, Ctx) ->
    Limit = parse_qs_int(proplists:get_value(<<"limit">>, Qs), 20, 1, 200),
    CursorBin = proplists:get_value(<<"cursor">>, Qs, <<>>),
    case CursorBin of
        <<>> ->
            %% 首页：上界取 bigint 正向最大（id keyset：id < max）。
            {ok, 16#7FFFFFFFFFFFFFFF, Limit};
        _ ->
            case list_cursor:resolve(CursorBin, Uid, Kind, Ctx) of
                {ok, Upper} ->
                    {ok, Upper, Limit};
                {error, expired} ->
                    {error, 400, <<"invalid_request：游标已过期"/utf8>>};
                {error, key_unavailable} ->
                    {error, 503, <<"security_gate_closed"/utf8>>};
                {error, _} ->
                    {error, 400, <<"invalid_request：游标无效"/utf8>>}
            end
    end.

-spec respond_cursor_page(cowboy_req:req(), integer(), binary(), map(), integer(), pos_integer()) ->
    cowboy_req:req().
respond_cursor_page(Req0, Uid, Kind, Ctx, BeforeId, Limit) ->
    Fetcher =
        case Kind of
            <<"group_owned">> -> fun group_logic:page_by_owner_cursor/4;
            <<"group_joined">> -> fun group_logic:page_joined_cursor/4;
            <<"group_managed">> -> fun group_logic:page_managed_cursor/4
        end,
    case Fetcher(Uid, BeforeId, Limit, maps:get(q, Ctx, <<>>)) of
        {ok, #{list := Rows, has_more := HasMore, upper := Upper}} ->
            case next_cursor_for(HasMore, Uid, Kind, Ctx, Upper) of
                {ok, NextCursor} ->
                    elib_response:success(Req0, #{
                        list => Rows,
                        has_more => HasMore,
                        next_cursor => NextCursor,
                        limit => Limit
                    });
                {error, Status, Msg} ->
                    elib_response:error(Req0, Msg, Status)
            end;
        {error, _Reason} ->
            elib_response:error(Req0, <<"查询失败，请稍后重试"/utf8>>)
    end.

%% 末页 next_cursor 为 JSON null；非终止页以本页末行 id 为上界签发游标。
-spec next_cursor_for(boolean(), integer(), binary(), map(), integer()) ->
    {ok, binary() | null} | {error, integer(), binary()}.
next_cursor_for(false, _Uid, _Kind, _Ctx, _Upper) ->
    {ok, null};
next_cursor_for(true, Uid, Kind, Ctx, Upper) ->
    case list_cursor:issue(Uid, Kind, Ctx#{upper => Upper}, os:system_time(second)) of
        {ok, Token} ->
            {ok, Token};
        {error, key_unavailable} ->
            {error, 503, <<"security_gate_closed"/utf8>>};
        {error, _} ->
            {error, 400, <<"invalid_request"/utf8>>}
    end.

%% parse_qs_int 的本地副本（channel_handler 同款语义；本模块此前无此需求）。
-spec parse_qs_int(term(), integer(), integer(), integer()) -> integer().
parse_qs_int(Raw, Default, Min, Max) ->
    case elib_cnv:safe_to_integer(Raw) of
        0 when Default =/= 0 -> Default;
        N when is_integer(N), N >= Min, N =< Max -> N;
        _ -> Default
    end.
