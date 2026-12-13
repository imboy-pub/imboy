%%% @doc 企业**租户面**薄 Handler（EB-09，plan §5.1）。
%%%
%%% 依据：plan v4.1 §5.1、§5.4、EB-09-A01..A06、`docs/architecture/feature-slice-rules.md`
%%% 铁律 2（层名与依赖方向）。
%%%
%%% Handler 只做四件事，顺序固定：
%%%
%%%   1. **解析**：路径绑定（`org_id` / 资源 id）+ `workspace_id` + JSON 正文；
%%%   2. **验证**：方法门（405）、动作表白名单投影（表外键忽略、客户端派生键 400、
%%%      缺必填 422）、租户归属（`org_id` 必须来自 path）；
%%%   3. **授权**：`eb_auth_app:authorize/2`（principal 由 route metadata 决定；
%%%      逐请求加载事实；suspended/removed 立即失效）；
%%%   4. **调用 + 映射**：`eb_enterprise_facade_call:call/3`（**只**进 facade），
%%%      结果 → HTTP（200 / 流式 200 / 400 / 401 / 403 / 404 / 409 / 422 / 500）。
%%%
%%% 三条红线在本模块的落点：
%%%   * **asset content** 走 `proxy_content` 动作 ⇒ 经 facade 取流后**流式**写出，
%%%     不调个人 `view_url`、不签发 GET URL、响应里不含 object key / storage
%%%     endpoint / presigned（见 `eb_enterprise_http:reply_content/2`）；
%%%   * **message ACK** 是 `delivery_only` 动作 ⇒ 只调 delivery 用例，响应**不含**
%%%     删除/归档/回收语义（A06；契约断言见 `eb_route_contract_tests`）；
%%%   * 平台面不在本模块（见 `eb_platform_handler`）。
%%%
%%% CS-BE-01B（坐席发送面协议补全）的两个线格式落点：
%%%   * presign 的 **PUT 用例**是字节上传（原始体注入 `payload`，非 JSON），
%%%     与 presign POST 同路径、同路由级授权门，凭证复核在
%%%     direct-v1 descriptor（s3_put 直传，BEAM 零正文）——历史字节代理
%%%   * presign POST 成功视图补 `upload.url`（本 API 的 PUT 目标；短 TTL
%%%     凭证在查询串，object key / 存储引用零出站）。
%%%
%%% **本模块不做**：不读库、不写 SQL、不做业务判定、不拼 SQL、不缓存事实。
-module(eb_tenant_handler).

-moduledoc "企业租户面薄 Handler（EB-09，plan §5.1）。".
-export([init/2, handle/3]).

%% cowboy 普通 handler：State = route Opts（含 route metadata + 中间件会话键）。
-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0, undefined),
    Req =
        case State0 of
            #{cs_owned_send := {Scope, Body}, journal_http_auth := Auth} ->
                handle_owned_send(Req0, Scope, Body, Auth);
            #{cs_owned_replay := Scope, cs_replay_discover := true, journal_http_auth := Auth} ->
                handle_owned_discovery(Req0, Scope, Auth);
            #{cs_owned_replay := Scope, journal_http_auth := Auth} ->
                handle_owned_replay(Req0, Scope, Auth);
            #{cs_owned_ack := {Scope, Body}, journal_http_auth := Auth} ->
                handle_owned_ack(Req0, Scope, Body, Auth);
            _ ->
                handle(Action, Req0, State0)
        end,
    {ok, Req, State0}.

%% @doc 单动作处理（导出以便契约测试直接驱动；生产路径由 `init/2` 调用）。
-spec handle(atom() | undefined, cowboy_req:req(), map()) -> cowboy_req:req().
handle(Action, Req0, State0) ->
    case eb_enterprise_actions:tenant(Action) of
        {error, {unknown_action, _}} ->
            eb_enterprise_http:reply_error(Req0, {unknown_action, Action});
        {ok, Entry} ->
            case eb_enterprise_actions:case_for(Entry, cowboy_req:method(Req0)) of
                {error, method_not_allowed} ->
                    eb_enterprise_http:reply_error(Req0, method_not_allowed);
                {ok, Case} ->
                    dispatch(Entry, Case, Req0, State0)
            end
    end.

dispatch(Entry, Case, Req0, State0) ->
    case eb_enterprise_http:org_id(Req0) of
        {error, Reason} ->
            eb_enterprise_http:reply_error(Req0, Reason);
        {ok, OrgId} ->
            State = State0#{organization_id => OrgId},
            case eb_enterprise_http:authorize(Entry, Case, Req0, State) of
                {error, Reason} ->
                    eb_enterprise_http:reply_error(Req0, Reason);
                {ok, AuthContext} ->
                    case State of
                        #{cs_replay_discover_pg := true} ->
                            invoke_parsed(Entry, Case, Req0, OrgId, AuthContext, #{}, discover);
                        #{cs_send_body := Parsed} ->
                            invoke_parsed(Entry, Case, Req0, OrgId, AuthContext, Parsed);
                        _ ->
                            invoke(Entry, Case, Req0, OrgId, AuthContext)
                    end
            end
    end.

invoke(Entry, Case, Req0, OrgId, AuthContext) ->
    %% C10：字节上传线格式（CS-BE-01B put_object PUT 用例）随 S3-only 直传
    %% 退役——presign 视图只发 direct descriptor，正文不再过 BEAM。
    invoke_json(Entry, Case, Req0, OrgId, AuthContext).

invoke_json(Entry, Case, Req0, OrgId, AuthContext) ->
    case eb_enterprise_http:read_body(Req0) of
        {error, Reason} ->
            eb_enterprise_http:reply_error(Req0, Reason);
        {ok, Body} ->
            invoke_parsed(Entry, Case, Req0, OrgId, AuthContext, Body)
    end.

invoke_parsed(Entry, Case, Req0, OrgId, AuthContext, Body) ->
    invoke_parsed(Entry, Case, Req0, OrgId, AuthContext, Body, ordinary).

invoke_parsed(Entry, Case, Req0, OrgId, AuthContext, Body, Mode) ->
    case eb_enterprise_http:workspace_id(Req0, Body) of
        {error, Reason} ->
            eb_enterprise_http:reply_error(Req0, Reason);
        {ok, WorkspaceId} ->
            Ctx = #{
                organization_id => OrgId,
                workspace_id => WorkspaceId,
                actor_user_id => actor_user_id(Entry, AuthContext),
                %% F-SEC-01：调用者自己的业务身份（认证事实派生，客户端不可报）。
                caller_identity_id => caller_identity_id(AuthContext),
                %% BE-S01a：调用者的职能类型（同源认证事实派生）——
                %% eb_message_app 的 ACK 坐席经办门据此分流（customer_service
                %% 走 ACL；sales 保持原行为），客户端不可申报。
                caller_function_key => caller_function_key(AuthContext)
            },
            case eb_enterprise_http:build_params(Entry, Case, Req0, Body, Ctx) of
                {error, Reason} ->
                    eb_enterprise_http:reply_error(Req0, Reason);
                {ok, Params} ->
                    Result = facade_result(
                        Mode, maps:get(facade, Case), OrgId, Params, AuthContext
                    ),
                    eb_enterprise_http:respond(Entry, Req0, Result)
            end
    end.

facade_result(
    Mode,
    list_messages,
    Org,
    #{workspace_id := Workspace, conversation_id := Conversation} = Params,
    Auth
) ->
    %% Covers both native and browser seat requests after ordinary authorization.
    %% An owned conversation must never return canonical history for an old cursor.
    case msg_journal_cs_http_route:route({Org, Workspace, Conversation}) of
        wal ->
            {error, {invalid_argument, after_seq}};
        pg when Mode =:= discover ->
            case eb_enterprise_facade_call:call(list_messages, Org, Params#{limit => 1}, Auth) of
                {ok, _} -> {ok, #{history_mode => <<"canonical">>, cursor => <<"after_id">>}};
                {error, _} = Error -> Error
            end;
        pg ->
            eb_enterprise_facade_call:call(list_messages, Org, Params, Auth);
        unavailable ->
            {error, cs_journal_unavailable}
    end;
facade_result(ordinary, Action, Org, Params, Auth) ->
    eb_enterprise_facade_call:call(Action, Org, Params, Auth).

handle_owned_send(Req, {Org, Workspace, _} = Scope, Body, Auth) ->
    {ok, Entry} = eb_enterprise_actions:tenant(conversation_messages),
    {ok, Case} = eb_enterprise_actions:case_for(Entry, <<"POST">>),
    Context = #{organization_id => Org, workspace_id => Workspace},
    case eb_enterprise_http:build_params(Entry, Case, Req, Body, Context) of
        {ok, Params} ->
            respond_owned(Entry, Req, msg_journal_cs_http_route:send(Scope, Auth, Params));
        {error, Reason} ->
            eb_enterprise_http:reply_error(Req, Reason)
    end.

handle_owned_discovery(Req, Scope, Auth) ->
    {ok, Entry} = eb_enterprise_actions:tenant(conversation_messages),
    Cursor = #{after_seq => 0, through_seq => 0, limit => 1},
    Result =
        case msg_journal_cs_seat_replay:page(Scope, Auth, Cursor) of
            {ok, _} -> {ok, #{history_mode => <<"wal">>, cursor => <<"after_seq">>}};
            {error, _} = Error -> Error
        end,
    respond_owned(Entry, Req, Result).

handle_owned_replay(Req, {Org, Workspace, _} = Scope, Auth) ->
    {ok, Entry} = eb_enterprise_actions:tenant(conversation_messages),
    {ok, Case} = eb_enterprise_actions:case_for(Entry, <<"GET">>),
    Context = #{organization_id => Org, workspace_id => Workspace},
    case eb_enterprise_http:build_params(Entry, Case, Req, #{}, Context) of
        {ok, #{after_seq := After} = Params} when
            not is_map_key(after_id, Params),
            not is_map_key(before_id, Params),
            not is_map_key(order, Params)
        ->
            Cursor = #{
                after_seq => After,
                through_seq => maps:get(through_seq, Params, latest),
                limit => maps:get(limit, Params, 64)
            },
            Result =
                case maps:get(history_mode, Params, undefined) of
                    undefined ->
                        msg_journal_cs_seat_replay:page(Scope, Auth, Cursor);
                    <<"recover">> ->
                        msg_journal_cs_history_splice:read({seat, Scope, Auth}, Cursor);
                    _ ->
                        {error, {invalid_argument, history_mode}}
                end,
            respond_owned(Entry, Req, Result);
        {ok, _} ->
            eb_enterprise_http:reply_error(Req, {invalid_argument, after_seq});
        {error, Reason} ->
            eb_enterprise_http:reply_error(Req, Reason)
    end.

handle_owned_ack(Req, {Org, Workspace, _} = Scope, Body, Auth) ->
    {ok, Entry} = eb_enterprise_actions:tenant(ack_delivery),
    {ok, Case} = eb_enterprise_actions:case_for(Entry, <<"POST">>),
    Context = #{organization_id => Org, workspace_id => Workspace},
    case eb_enterprise_http:build_params(Entry, Case, Req, Body, Context) of
        {ok, Params} -> respond_owned(Entry, Req, msg_journal_cs_seat_ack:ack(Scope, Auth, Params));
        {error, Reason} -> eb_enterprise_http:reply_error(Req, Reason)
    end.

respond_owned(Entry, Req, {ok, _} = Accepted) ->
    eb_enterprise_http:respond(Entry, Req, Accepted);
respond_owned(_Entry, Req, {error, Reason}) when
    Reason =:= idempotency_conflict;
    Reason =:= legacy_idempotency_conflict;
    Reason =:= fenced_event_identity_conflict
->
    elib_response:error_with_status(Req, 409, atom_to_binary(Reason), 409);
respond_owned(_Entry, Req, {error, Reason}) when
    Reason =:= cs_conversation_closed;
    Reason =:= cs_conversation_seat_mismatch;
    Reason =:= cs_seat_inactive;
    Reason =:= cs_seat_assignment_changed;
    Reason =:= cs_workspace_archived;
    Reason =:= workspace_membership_revoked;
    Reason =:= organization_membership_revoked;
    Reason =:= organization_inactive;
    Reason =:= lease_expired;
    Reason =:= lease_revoked
->
    elib_response:error_with_status(Req, 403, atom_to_binary(Reason), 403);
respond_owned(_Entry, Req, {error, Reason}) when
    Reason =:= cs_ack_target_mismatch;
    Reason =:= cs_ack_legacy_target_required;
    Reason =:= cs_ack_target_unavailable
->
    elib_response:error_with_status(Req, 409, atom_to_binary(Reason), 409);
respond_owned(_Entry, Req, {error, {invalid_argument, _} = Reason}) ->
    eb_enterprise_http:reply_error(Req, Reason);
respond_owned(_Entry, Req, {error, Reason}) when
    Reason =:= invalid_cs_replay_request; Reason =:= invalid_cs_history_range
->
    eb_enterprise_http:reply_error(Req, {invalid_argument, after_seq});
respond_owned(_Entry, Req, {error, Reason}) ->
    case msg_journal_cs_history_http:reply_error(Req, Reason) of
        {ok, Response} -> Response;
        unhandled -> elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)
    end.

%% C10：presign 视图只发 direct descriptor（upload.url 注入已随字节链退役）。
%% 操作人（审计快照）：租户面取自**认证主体**（`eb_auth_app` 判定出的 `user_id`），
%% 客户端无法自报（动作表把 `actor_user_id` 列为禁止的客户端键）。
actor_user_id(_Entry, #{user_id := Uid}) when is_integer(Uid) -> Uid;
actor_user_id(_Entry, _AuthContext) -> undefined.

%% F-SEC-01：调用者本人的业务身份（active assignment 派生）。发送者归属的
%% 权威来源：application 层用它覆盖/校验客户端自报的 identity_id。
caller_identity_id(#{business_identity_id := Bid}) when is_integer(Bid) -> Bid;
caller_identity_id(_AuthContext) -> undefined.

%% BE-S01a：调用者的职能类型（eb_auth_app 选中的 assignment 派生；同样不可
%% 自报）。ACK 等动作的坐席经办 ACL 用它区分 sales / customer_service 行为。
caller_function_key(#{function_key := Fk}) when is_binary(Fk) -> Fk;
caller_function_key(_AuthContext) -> undefined.
