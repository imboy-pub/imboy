-module(auth_middleware_api_v1).

-moduledoc "API v1 认证中间件的纯路径谓词导出层 —— 供离线合同测试直接调用，无副作用。".
-behaviour(cowboy_middleware).

-export([execute/2]).
%% C12 / AC-25：导出纯路径谓词供离线合同测试
%% （scripts/test/e2ee_version_gate_test.sh）直接调用；无副作用。
-export([is_e2ee_api_path/1]).

-include("log.hrl").
-include("error_code.hrl").
-include("generated/imboy_product_features.hrl").

%% @doc Cowboy中间件执行函数
%% 处理 /v1 路由的认证和授权验证
%%
%% @param Req Cowboy请求对象
%% @param Env 环境变量映射
%% @return 中间件执行结果
-spec execute(cowboy_req:req(), map()) ->
    {ok, cowboy_req:req(), map()} | {stop, cowboy_req:req()}.
execute(Req, Env) ->
    RouteOpts = maps:get(handler_opts, Env, #{}),
    case maps:get(surface, RouteOpts, undefined) of
        web_human -> execute_web(Req, Env, RouteOpts);
        _ -> execute_native(Req, Env, RouteOpts)
    end.

execute_native(Req, Env, RouteOpts) ->
    case maps:get(jwt_methods, RouteOpts, undefined) of
        Methods when is_list(Methods) ->
            case lists:member(cowboy_req:method(Req), Methods) of
                true ->
                    execute_authorized(Req, Env);
                false ->
                    Req405 = cowboy_req:set_resp_header(
                        <<"allow">>,
                        iolist_to_binary(lists:join(<<", ">>, Methods)),
                        Req
                    ),
                    {stop,
                        elib_response:error_with_status(
                            Req405, 405, <<"Method Not Allowed">>, ?ERR_BAD_REQUEST
                        )}
            end;
        _ ->
            execute_authorized(Req, Env)
    end.

execute_web(Req, Env, Opts) ->
    Action = cowboy_req:binding(action, Req, undefined),
    case imboy_router:web_methods(Opts, Action) of
        {error, invalid_metadata} ->
            web_error(Req, 401, <<"Invalid Web route">>);
        {error, unknown_action} ->
            web_error(Req, 404, <<"Unknown action">>);
        {ok, Methods} ->
            case lists:member(cowboy_req:method(Req), Methods) of
                false ->
                    Req1 = cowboy_req:set_resp_header(
                        <<"allow">>, iolist_to_binary(lists:join(<<", ">>, Methods)), Req
                    ),
                    web_error(Req1, 405, <<"Method Not Allowed">>);
                true ->
                    web_action(Req, Env, Opts)
            end
    end.

web_action(Req, Env, #{action := history_backfill} = Opts) ->
    Actions = [V || {<<"action">>, V} <- cowboy_req:parse_qs(Req)],
    case {cowboy_req:method(Req), Actions} of
        {_, []} -> web_authorize(Req, Env, Opts);
        {_, [<<"history_backfill">>]} -> web_authorize(Req, Env, Opts);
        {<<"GET">>, [<<"history_actions">>]} -> web_authorize(Req, Env, Opts);
        _ -> web_error(Req, 400, <<"Invalid action">>)
    end;
web_action(Req, Env, Opts) ->
    web_authorize(Req, Env, Opts).

web_authorize(Req, Env, #{web_auth := access}) ->
    auth_ds:condition(false, false, cowboy_req:header(<<"authorization">>, Req), Req, Env);
web_authorize(Req, Env, #{web_auth := ws}) ->
    case cors_middleware:web_origin_allowed(cowboy_req:header(<<"origin">>, Req)) of
        false -> web_error(Req, 403, <<"CORS origin not allowed">>);
        true -> web_ws_authorize(Req, Env)
    end;
web_authorize(Req, Env, #{web_auth := Mode}) when
    Mode =:= bootstrap; Mode =:= login; Mode =:= qr; Mode =:= refresh
->
    %% 这些真实 handler 自行验证密码、QR capability 或 refresh token。
    {ok, Req, Env}.

web_ws_authorize(Req, Env) ->
    QueryKeys = [
        <<"token">>,
        <<"auth">>,
        <<"authorization">>,
        <<"did">>,
        <<"cos">>,
        <<"tk">>,
        <<"rtk">>,
        <<"access_token">>,
        <<"refresh_token">>,
        <<"imboy-refreshtoken">>
    ],
    HeaderKeys = [<<"authorization">>, <<"token">>, <<"auth">>, <<"imboy-refreshtoken">>],
    HasCredential =
        lists:any(fun(K) -> cowboy_req:header(K, Req) =/= undefined end, HeaderKeys) orelse
            lists:any(
                fun({K, _}) -> lists:member(string:lowercase(K), QueryKeys) end,
                cowboy_req:parse_qs(Req)
            ),
    case {HasCredential, web_ws_token(cowboy_req:header(<<"sec-websocket-protocol">>, Req))} of
        {false, {ok, Token}} ->
            Headers = maps:get(headers, Req, #{}),
            CleanReq = Req#{headers => Headers#{<<"sec-websocket-protocol">> => <<"imboy.v2">>}},
            auth_ds:condition(false, false, <<"Bearer ", Token/binary>>, CleanReq, Env);
        _ ->
            web_error(Req, 400, <<"Invalid WebSocket credentials">>)
    end.

web_ws_token(Raw) when is_binary(Raw), byte_size(Raw) =< 8224 ->
    Parts = [string:trim(P) || P <- binary:split(Raw, <<",">>, [global])],
    case lists:sort(Parts) of
        [<<"imboy.auth.", Encoded/binary>> = Auth, <<"imboy.v2">>] when byte_size(Auth) =< 8192 ->
            web_ws_decode(Encoded);
        _ ->
            error
    end;
web_ws_token(_) ->
    error.

web_ws_decode(Encoded) ->
    try
        match = re:run(Encoded, <<"^[A-Za-z0-9_-]+$">>, [{capture, none}]),
        Standard = binary:replace(
            binary:replace(Encoded, <<"-">>, <<"+">>, [global]),
            <<"_">>,
            <<"/">>,
            [global]
        ),
        Padding = binary:copy(<<"=">>, (4 - byte_size(Standard) rem 4) rem 4),
        Token = base64:decode(<<Standard/binary, Padding/binary>>),
        true = byte_size(Token) > 0,
        Token = unicode:characters_to_binary(Token, utf8, utf8),
        Canonical = binary:replace(
            binary:replace(
                binary:replace(
                    base64:encode(Token),
                    <<"=">>,
                    <<>>,
                    [global]
                ),
                <<"+">>,
                <<"-">>,
                [global]
            ),
            <<"/">>,
            <<"_">>,
            [global]
        ),
        Encoded = Canonical,
        {ok, Token}
    catch
        _:_ -> error
    end.

web_error(Req, Status, Msg) ->
    {stop, elib_response:error_with_status(Req, Status, Msg, ?ERR_BAD_REQUEST)}.

execute_authorized(Req, Env) ->
    IsSeatConsoleRoute = maps:get(jwt_purpose, maps:get(handler_opts, Env, #{}), human) =:= seat,
    Path = auth_ds:remove_last_forward_slash(cowboy_req:path(Req)),

    OpenLi = imboy_router:open(),
    OptionLi = imboy_router:option(),
    %% 支付回调来自第三方服务器无 JWT，仅 /api/v1/payment/callback/:gateway 免认证。
    %% :gateway 为变量段无法在 open/0 精确枚举，
    %% 并把前缀命中折叠进 InOpenLi —— 这样既跳过 verify_sign，又能让下游
    %% auth_ds:condition/5 以「开放路由」放行（否则 condition 仍会因无 token 而 stop）。
    IsPaymentCallback = is_single_segment_route(Path, <<"/api/v1/payment/callback/">>),
    %% 频道 incoming webhook 同款范式：token 即凭证（:token 变量段无法在 open/0
    %% 精确枚举），限流/token 校验在 channel_webhook_logic:incoming/2 完成。
    IsChannelWebhook = is_single_segment_route(Path, <<"/api/v1/webhook/channel/">>),
    %% MCP Server（MCP-01）：该路由只接受 MCP client credential（Bearer mck 场景
    %% 的 secret 无 JWT 语义），认证收敛于 mcp_handler（digest 查找+fail-closed），
    %% 中间件直通。
    IsMcpPath = Path =:= <<"/api/v1/mcp">>,
    %% EB-04（EB-D10）：企业租户面（/api/v1/enterprise/*、/api/v1/cs/*）的 principal
    %% 类别由 route metadata 决定（eb_auth_principal:principal_for_route/1 在
    %% handler 侧消费），中间件不按 URL 字符串猜 principal，只判定「是否租户面」。
    %% 租户面一律**不得进入开放直通**：即使企业路径被误登记进 open()，也必须照常
    %% 走签名门 + condition，避免企业资源被当公开路由放行（fail-closed）。
    %% 平台运营面 /api/adm/* 在 auth_middleware 已先分流给 adm_auth_middleware，
    %% 因此企业身份无路径从租户面越权到 Admin 面。
    %% F-EB10-1：租户面判定收进 is_enterprise_tenant_path/1（函数级 -ifdef 保护，
    %% 见定义处）。中间件是全站 /api/v1 必经路径，不能在表达式序列中间直接
    %% 调用被裁模块 —— 未选中档的编译产物必须零引用（beam 级验证）。
    IsEnterpriseTenantPath = is_enterprise_tenant_path(Path),
    %% CS-02（EB-D10 五类身份的凭证面）：/api/v1/cs/* 里**访客/门店**动作
    %% （queue、列自己的会话、入站消息、评分）的凭证是专用传输头
    %% （x-cs-visit-token / x-cs-shop-key），不是 IMBoy JWT、也没有设备签名——
    %% 商城访客不是 IMBoy 设备。这些路径免 verify_sign + 免 JWT 直通，由
    %% cs_tenant_handler 侧 cs_auth:authorize/3 fail-closed 校验（digest/过期/
    %% 吊销/租户作用域全部在 handler 裁决，直通 ≠ 放行）。
    %% 路径形状判定收进 is_cs_credential_path/1（函数级 -ifdef 保护，见定义处，
    %% 与 F-EB10-1 同款）；其余 /api/v1/cs/*（seat/治理动作）照常走签名 + JWT 门。
    IsCsCredentialPath = is_cs_credential_path(Path),
    %% 2026-09-23 生产 902 修复：Web 坐席工作台（imboyadmin seat/）浏览器端
    %% 无法持有 APP 设备签名密钥（HMAC 材料不能下发浏览器），QR 登录后消费
    %% 的坐席合同路径族免 verify_sign；JWT 门不变（不在 open/option 名单，
    %% condition 照常 do_authorization）。路径形状由
    %% cs_http:is_web_seat_surface_path/1 冻结声明（cs_route_contract_tests
    %% 双向核对）。与 IsCsCredentialPath 同款函数级 -ifdef 保护（见定义处）。
    IsWebSeatPath = IsSeatConsoleRoute orelse is_web_seat_path(Path),
    InOpenLi =
        (not IsSeatConsoleRoute) andalso (not IsEnterpriseTenantPath) andalso
            (IsPaymentCallback orelse IsChannelWebhook orelse IsMcpPath orelse
                lists:member(Path, OpenLi)),
    InOptionLi = (not IsSeatConsoleRoute) andalso lists:member(Path, OptionLi),
    Switch = ec_cnv:to_binary(config_ds:env(api_auth_switch, <<"on">>)),
    JournalRtc = Path =:= <<"/api/v1/rtc/room/join">>,
    JournalAlias =
        Path =:= <<"/api/v1/group_member/alias">> andalso
            lists:member(cowboy_req:method(Req), [<<"GET">>, <<"PUT">>]),
    JournalMute = journal_group_mute_route(Path, cowboy_req:method(Req)),
    GroupLeave =
        Path =:= <<"/api/v1/group_member/leave">> andalso
            lists:member(cowboy_req:method(Req), [<<"GET">>, <<"POST">>]),
    %% ws/init/refreshtoken/passport 是 JWT-open 但仍需设备签名校验的端点
    %% （open() 命中会让 InOpenLi=true，若不在此显式拦截会被直接放行，
    %% 丢失签名防篡改校验）。2026-07-08 v0 裸 /api/* 路由已下架，
    %% 只保留 /api/v1/* 形态。
    IsPassportPath =
        string:sub_string(binary_to_list(Path), 1, 17) == "/api/v1/passport/",
    %% Web 坐席在登录前无法生成移动端设备签名；这四条 QR 会话路由本身
    %% 已在 open/0 精确登记。手机端 scan/confirm 不在此列，仍走签名 + JWT。
    IsWebQrLoginPath =
        lists:member(Path, [
            <<"/api/v1/passport/qr_login/create">>,
            <<"/api/v1/passport/qr_login/status">>,
            <<"/api/v1/passport/qr_login/cancel">>,
            <<"/api/v1/passport/qr_login/subscribe">>
        ]),
    Res1 =
        case true of
            _ when JournalRtc orelse JournalAlias orelse JournalMute orelse GroupLeave ->
                auth_ds:verify_sign(Req, Env);
            _ when Path == <<"/api/v1/ws">>, Switch == <<"on">> ->
                auth_ds:verify_sign(Req, Env);
            _ when Path == <<"/api/v1/init">>, Switch == <<"on">> ->
                auth_ds:verify_sign(Req, Env);
            _ when Path == <<"/api/v1/refreshtoken">>, Switch == <<"on">> ->
                auth_ds:verify_sign(Req, Env);
            _ when IsPassportPath, not IsWebQrLoginPath, Switch == <<"on">> ->
                auth_ds:verify_sign(Req, Env);
            _ when
                InOpenLi == false, not IsCsCredentialPath, not IsWebSeatPath, Switch == <<"on">>
            ->
                auth_ds:verify_sign(Req, Env);
            _ ->
                {ok, Req, Env}
        end,
    case Res1 of
        {ok, Req, Env} ->
            %% C12 / AC-25：E2EE REST 面硬版本门（verify_sign 之后、JWT 之前——
            %% 签名门保证 vsn/cos 头真实，版本门再按头裁决）。低于生效最低版本
            %% 的旧端在此被拒绝，不进入任何 E2EE 业务逻辑（handler 不再可达）。
            case e2ee_version_gate(Path, Req) of
                ok ->
                    Authorization = cowboy_req:header(<<"authorization">>, Req),
                    %% CS credential 面：无 Authorization 头也放行（凭证在专用头），
                    %% handler 侧 fail-closed；带 JWT 的误用请求会在 cs_auth 处
                    %% credential_missing（principal 只认专用头，不混淆）。
                    %% CSB-02R：CS credential 面改走 option 语义——无 Authorization 的
                    %% 访客/门店请求照旧直通（凭证在专用头）；**带** Authorization 的
                    %% 请求照常过 JWT 门并注入会话键（current_uid），支撑同路径
                    %% method+auth_context 分流（GET /sessions/queue 的坐席主体）。
                    %% 主体混淆仍由 cs_auth 按 route metadata/case_auth 裁决：JWT 在场
                    %% 不采信为 visit/shop_key，反之亦然。
                    authorize_request(
                        Path,
                        Req,
                        Env,
                        Authorization,
                        InOptionLi orelse IsCsCredentialPath,
                        InOpenLi andalso not IsCsCredentialPath
                    );
                {stop, ReqGated} ->
                    {stop, ReqGated}
            end;
        Res2 ->
            Res2
    end.

authorize_request(
    <<"/api/v1/group_member/leave">> = Path,
    #{method := <<"GET">>} = Req,
    #{handler_opts := #{action := leave} = Opts} = Env,
    Authorization,
    _,
    _
) ->
    case native_journal_tenant(Opts) of
        true -> authorize_device_request(Path, Req, Env, Opts, Authorization);
        false -> {stop, elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)}
    end;
authorize_request(
    <<"/api/v1/group_member/leave">> = Path,
    #{method := <<"POST">>} = Req,
    #{handler_opts := #{action := leave} = Opts} = Env,
    Authorization,
    Optional,
    Open
) ->
    %% The same endpoint removes other members. Never grant a device lease to a kick.
    case self_leave_identity(Req, Opts, Authorization) of
        {ok, #{auth_did := Did} = Identity} ->
            authorize_journal_http(Path, Req, Env, Opts, Did, Identity);
        ordinary ->
            auth_ds:condition(Optional, Open, Authorization, Req, Env)
    end;
authorize_request(
    <<"/api/v1/enterprise/organizations/", Rest/binary>> = Path,
    #{method := <<"GET">>} = Req,
    #{
        handler_opts := #{
            action := conversation_messages,
            auth_context := enterprise_member
        } = Opts
    } = Env,
    Authorization,
    Optional,
    Open
) ->
    Params = cowboy_req:parse_qs(Req),
    ExplicitWal =
        lists:keymember(<<"after_seq">>, 1, Params) orelse
            lists:keymember(<<"through_seq">>, 1, Params),
    Discover =
        lists:keyfind(<<"history_mode">>, 1, Params) =:= {<<"history_mode">>, <<"discover">>},
    ExplicitMode = lists:keymember(<<"history_mode">>, 1, Params),
    case
        {
            maps:get(jwt_purpose, Opts, human),
            binary:split(Rest, <<"/">>, [global]),
            ExplicitWal orelse ExplicitMode
        }
    of
        {human, [Org, <<"conversations">>, Conv, <<"messages">>], true} when
            Org =/= <<>>, Conv =/= <<>>
        ->
            case
                Discover andalso
                    (ExplicitWal orelse lists:keymember(<<"after_id">>, 1, Params) orelse
                        lists:keymember(<<"before_id">>, 1, Params))
            of
                true -> bad_enterprise_history_mode(Req);
                false -> prepare_enterprise_replay(Path, Req, Env, Opts, Authorization, Discover)
            end;
        _ ->
            authorize_general(Path, Req, Env, Opts, Authorization, Optional, Open)
    end;
authorize_request(
    <<"/api/v1/enterprise/organizations/", Rest/binary>> = Path,
    #{method := <<"POST">>} = Req,
    #{
        handler_opts := #{
            action := conversation_messages,
            auth_context := enterprise_member
        } = Opts
    } = Env,
    Authorization,
    Optional,
    Open
) ->
    case {maps:get(jwt_purpose, Opts, human), binary:split(Rest, <<"/">>, [global])} of
        {human, [Org, <<"conversations">>, Conv, <<"messages">>]} when
            Org =/= <<>>, Conv =/= <<>>
        ->
            prepare_enterprise_send(Path, Req, Env, Opts, Authorization);
        _ ->
            authorize_general(Path, Req, Env, Opts, Authorization, Optional, Open)
    end;
authorize_request(
    <<"/api/v1/enterprise/organizations/", Rest/binary>> = Path,
    #{method := <<"POST">>} = Req,
    #{
        handler_opts := #{
            action := ack_delivery,
            auth_context := enterprise_member
        } = Opts
    } = Env,
    Authorization,
    Optional,
    Open
) ->
    case {maps:get(jwt_purpose, Opts, human), binary:split(Rest, <<"/">>, [global])} of
        {human, [Org, <<"conversations">>, Conv, <<"messages">>, Message, <<"ack">>]} when
            Org =/= <<>>, Conv =/= <<>>, Message =/= <<>>
        ->
            prepare_enterprise_ack(Path, Req, Env, Opts, Authorization);
        _ ->
            authorize_general(Path, Req, Env, Opts, Authorization, Optional, Open)
    end;
authorize_request(Path, Req, #{handler_opts := Opts} = Env, Authorization, Optional, Open) ->
    authorize_general(Path, Req, Env, Opts, Authorization, Optional, Open);
authorize_request(_Path, Req, Env, Authorization, Optional, Open) ->
    auth_ds:condition(Optional, Open, Authorization, Req, Env).

authorize_general(Path, Req, Env, Opts, Authorization, Optional, Open) ->
    case journal_device_route(Path, cowboy_req:method(Req), Opts) of
        true ->
            authorize_device_request(Path, Req, Env, Opts, Authorization);
        false ->
            case channel_mutation_wal_route(Path, Req, Opts) of
                wal -> authorize_device_request(Path, Req, Env, Opts, Authorization);
                ordinary -> auth_ds:condition(Optional, Open, Authorization, Req, Env);
                {error, Reason} -> channel_mutation_auth_error(Req, Authorization, Reason)
            end
    end.

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
bad_enterprise_history_mode(Req) ->
    {stop, eb_enterprise_http:reply_error(Req, {invalid_argument, history_mode})}.

prepare_enterprise_send(Path, Req, Env, Opts, Authorization) ->
    case auth_ds:native_journal_identity(Authorization) of
        {ok, Identity} ->
            route_enterprise_send(Path, Req, Env, Opts, Authorization, {native, Identity});
        {error, _, _} ->
            %% Keep valid legacy credentials on the existing authentication
            %% path, and only dispatch after explicitly proving PG ownership.
            case auth_ds:condition(false, false, Authorization, Req, Env) of
                {ok, Req1, #{handler_opts := AuthOpts} = Env1} ->
                    route_enterprise_send(Path, Req1, Env1, AuthOpts, Authorization, legacy);
                {stop, _} = Stop ->
                    Stop
            end
    end.

prepare_enterprise_replay(Path, Req, Env, Opts, Authorization, Discover) ->
    {ok, Entry} = eb_enterprise_actions:tenant(conversation_messages),
    {ok, Case} = eb_enterprise_actions:case_for(Entry, <<"GET">>),
    case
        {
            auth_ds:native_journal_identity(Authorization),
            msg_journal_cs_http_route:scope(Req, #{}, Case)
        }
    of
        {{ok, #{auth_did := Did} = Identity}, {ok, Scope}} ->
            authorize_enterprise_replay(
                Path, Req, Env, Opts, Authorization, Scope, Did, Identity, Discover
            );
        {{error, Code, Message}, _} ->
            {stop, elib_response:error_with_status(Req, 401, Message, Code)};
        {_, {error, Reason}} ->
            {stop, eb_enterprise_http:reply_error(Req, Reason)}
    end.

authorize_enterprise_replay(Path, Req, Env, Opts, _, Scope, Did, Identity, false) ->
    authorize_journal_http(Path, Req, Env, Opts#{cs_owned_replay => Scope}, Did, Identity);
authorize_enterprise_replay(Path, Req, Env, Opts, Authorization, Scope, Did, Identity, true) ->
    case msg_journal_cs_http_route:discover_route(Scope) of
        wal ->
            authorize_journal_http(
                Path,
                Req,
                Env,
                Opts#{cs_owned_replay => Scope, cs_replay_discover => true},
                Did,
                Identity
            );
        pg ->
            auth_ds:condition(
                false,
                false,
                Authorization,
                Req,
                Env#{handler_opts := Opts#{cs_replay_discover_pg => true}}
            );
        _ ->
            {stop, elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)}
    end.

route_enterprise_send(Path, Req, Env, Opts, Authorization, Principal) ->
    case read_enterprise_send_body(Req) of
        {ok, Body} ->
            {ok, Entry} = eb_enterprise_actions:tenant(conversation_messages),
            {ok, Case} = eb_enterprise_actions:case_for(Entry, <<"POST">>),
            case msg_journal_cs_http_route:scope(Req, Body, Case) of
                {ok, Scope} ->
                    Route = msg_journal_cs_http_route:route(Scope),
                    authorize_enterprise_send(
                        Route,
                        Path,
                        Req,
                        Env,
                        Opts,
                        Authorization,
                        Principal,
                        Scope,
                        Body
                    );
                {error, Reason} ->
                    {stop, eb_enterprise_http:reply_error(Req, Reason)}
            end;
        {error, Reason} ->
            {stop, eb_enterprise_http:reply_error(Req, Reason)}
    end.

prepare_enterprise_ack(Path, Req, Env, Opts, Authorization) ->
    case auth_ds:native_journal_identity(Authorization) of
        {ok, Identity} ->
            route_enterprise_ack(Path, Req, Env, Opts, Authorization, {native, Identity});
        {error, _, _} ->
            case auth_ds:condition(false, false, Authorization, Req, Env) of
                {ok, Req1, #{handler_opts := AuthOpts} = Env1} ->
                    route_enterprise_ack(Path, Req1, Env1, AuthOpts, Authorization, legacy);
                {stop, _} = Stop ->
                    Stop
            end
    end.

route_enterprise_ack(Path, Req, Env, Opts, Authorization, Principal) ->
    case read_enterprise_send_body(Req) of
        {ok, Body} ->
            {ok, Entry} = eb_enterprise_actions:tenant(ack_delivery),
            {ok, Case} = eb_enterprise_actions:case_for(Entry, <<"POST">>),
            case msg_journal_cs_http_route:scope(Req, Body, Case) of
                {ok, Scope} ->
                    authorize_enterprise_ack(
                        msg_journal_cs_http_route:route(Scope),
                        Path,
                        Req,
                        Env,
                        Opts,
                        Authorization,
                        Principal,
                        Scope,
                        Body
                    );
                {error, Reason} ->
                    {stop, eb_enterprise_http:reply_error(Req, Reason)}
            end;
        {error, Reason} ->
            {stop, eb_enterprise_http:reply_error(Req, Reason)}
    end.

authorize_enterprise_ack(
    wal, Path, Req, Env, Opts, _, {native, #{auth_did := Did} = Identity}, Scope, Body
) ->
    authorize_journal_http(Path, Req, Env, Opts#{cs_owned_ack => {Scope, Body}}, Did, Identity);
authorize_enterprise_ack(wal, _, Req, _, _, _, legacy, _, _) ->
    {stop,
        elib_response:error_with_status(
            Req, 401, <<"device_login_required">>, ?ERR_TOKEN_MALFORMED
        )};
authorize_enterprise_ack(pg, _, Req, Env, Opts, Authorization, Principal, _, Body) ->
    Query = cowboy_req:parse_qs(Req),
    case
        maps:is_key(target_event_id, Body) orelse maps:is_key(target_partition_seq, Body) orelse
            lists:keymember(<<"target_event_id">>, 1, Query) orelse
            lists:keymember(<<"target_partition_seq">>, 1, Query)
    of
        true ->
            {stop, eb_enterprise_http:reply_error(Req, {invalid_argument, wal_ack_target})};
        false ->
            ParsedEnv = Env#{handler_opts := Opts#{cs_send_body => Body}},
            case Principal of
                legacy -> {ok, Req, ParsedEnv};
                {native, _} -> auth_ds:condition(false, false, Authorization, Req, ParsedEnv)
            end
    end;
authorize_enterprise_ack(unavailable, _, Req, _, _, _, _, _, _) ->
    {stop, elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)}.

read_enterprise_send_body(Req) ->
    try
        eb_enterprise_http:read_body(Req)
    catch
        error:{badmatch, {more, _, _}} -> {error, {invalid_argument, body}}
    end.

authorize_enterprise_send(pg, _Path, Req, Env, Opts, _Authorization, legacy, _Scope, Body) ->
    {ok, Req, Env#{handler_opts := Opts#{cs_send_body => Body}}};
authorize_enterprise_send(pg, _Path, Req, Env, Opts, Authorization, {native, _}, _Scope, Body) ->
    auth_ds:condition(false, false, Authorization, Req, Env#{
        handler_opts := Opts#{cs_send_body => Body}
    });
authorize_enterprise_send(
    wal,
    Path,
    Req,
    Env,
    Opts,
    _Authorization,
    {native, #{auth_did := Did} = Identity},
    Scope,
    Body
) ->
    authorize_journal_http(Path, Req, Env, Opts#{cs_owned_send => {Scope, Body}}, Did, Identity);
authorize_enterprise_send(wal, _, Req, _, _, _, legacy, _, _) ->
    {stop,
        elib_response:error_with_status(
            Req, 401, <<"device_login_required">>, ?ERR_TOKEN_MALFORMED
        )};
authorize_enterprise_send(unavailable, _, Req, _, _, _, _, _, _) ->
    {stop, elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)}.

-else.
bad_enterprise_history_mode(Req) ->
    enterprise_route_unavailable(Req).

prepare_enterprise_send(_, Req, _, _, _) ->
    enterprise_route_unavailable(Req).

prepare_enterprise_replay(_, Req, _, _, _, _) ->
    enterprise_route_unavailable(Req).

prepare_enterprise_ack(_, Req, _, _, _) ->
    enterprise_route_unavailable(Req).

enterprise_route_unavailable(Req) ->
    {stop, elib_response:error_with_status(Req, 404, <<"not_found">>, 404)}.
-endif.

authorize_device_request(Path, Req, Env, Opts, Authorization) ->
    case auth_ds:native_journal_identity(Authorization) of
        {ok, #{auth_did := Did} = Identity} ->
            authorize_journal_http(Path, Req, Env, Opts, Did, Identity);
        {error, Code, Msg} ->
            {stop, elib_response:error_with_status(Req, 401, Msg, Code)}
    end.

self_leave_identity(Req, Opts, Authorization) ->
    case native_journal_tenant(Opts) andalso auth_ds:native_journal_identity(Authorization) of
        {ok, #{current_uid := Actor} = Identity} ->
            %% elib_param:post/1 caches the parsed body for the handler.
            case elib_param:post(Req) of
                #{<<"gid">> := Group, <<"member_uids">> := [Uid]} when
                    is_integer(Group) orelse is_binary(Group)
                ->
                    Gid = group_member_handler:leave_id(Group),
                    case
                        Gid > 0 andalso Gid =< 16#7fffffffffffffff andalso
                            (Uid =:= Actor orelse Uid =:= integer_to_binary(Actor))
                    of
                        true -> {ok, Identity};
                        false -> ordinary
                    end;
                _ ->
                    ordinary
            end;
        _ ->
            ordinary
    end.

%% Only Ra can opt an existing channel into the outage-capable route.
channel_mutation_wal_route(<<"/api/v1/channel/", _/binary>>, Req, #{action := Action} = Opts) when
    Action =:= revoke_message;
    Action =:= delete_message;
    Action =:= edit_message;
    Action =:= publish_message
->
    Channel = channel_logic_common:decode_positive_id(cowboy_req:binding(channel_id, Req)),
    case {cowboy_req:method(Req), maps:get(jwt_purpose, Opts, human), Channel} of
        {<<"POST">>, human, Id} when is_integer(Id), Id > 0, Id =< 16#7fffffffffffffff ->
            case msg_journal_channel_cutover:ownership_precondition(Id) of
                {ok, _} ->
                    case channel_mutation_wal_precondition(Action, Id) of
                        {ok, _} -> wal;
                        {error, _} = Error -> Error
                    end;
                {error, channel_feed_not_owned} ->
                    ordinary;
                {error, _} = Error ->
                    Error
            end;
        _ ->
            ordinary
    end;
channel_mutation_wal_route(_, _, _) ->
    ordinary.

channel_mutation_auth_error(Req, Authorization, Reason) ->
    case auth_ds:native_journal_identity(Authorization) of
        {ok, _} ->
            {Code, Msg} = channel_mutation_error(Reason),
            {stop, elib_response:error_with_status(Req, Code, Msg, Code)};
        {error, Code, Msg} ->
            {stop, elib_response:error_with_status(Req, 401, Msg, Code)}
    end.

channel_mutation_error(channel_parent_authority_required) ->
    {403, <<"channel_parent_authority_required">>};
channel_mutation_error(channel_feed_inactive) ->
    {409, <<"channel_feed_inactive">>};
channel_mutation_error(_) ->
    {503, <<"service_unavailable">>}.

channel_mutation_wal_precondition(publish_message, Channel) ->
    case msg_journal_channel_cutover:publish_moderation_precondition(Channel) of
        {ok, _, Fence} -> {ok, Fence};
        {error, _} = Error -> Error
    end;
channel_mutation_wal_precondition(_, Channel) ->
    msg_journal_channel_cutover:mutation_status_precondition(Channel).

authorize_journal_http(Path, Req, Env, Opts, Did, Identity) ->
    DeviceBound =
        maps:is_key(cs_owned_send, Opts) orelse maps:is_key(cs_owned_replay, Opts) orelse
            maps:is_key(cs_owned_ack, Opts) orelse
            agent_task_route(Path, cowboy_req:method(Req)) orelse
            Path =:= <<"/api/v1/msg/forward">> orelse
            Path =:= <<"/api/v1/group_member/alias">> orelse
            Path =:= <<"/api/v1/group_member/leave">> orelse
            Path =:= <<"/api/v1/group_member/role">> orelse
            Path =:= <<"/api/v1/group/transfer">> orelse
            journal_group_mute_route(Path, cowboy_req:method(Req)) orelse
            lists:member(maps:get(action, Opts, undefined), [
                revoke_message, delete_message, edit_message, publish_message
            ]),
    case DeviceBound andalso cowboy_req:header(<<"did">>, Req) =/= Did of
        true ->
            {stop,
                elib_response:error_with_status(
                    Req, 401, <<"device_identity_mismatch">>, ?ERR_TOKEN_MALFORMED
                )};
        false ->
            case msg_journal_ws_session:authorize_http(Identity) of
                {ok, Auth} ->
                    {ok, Req, Env#{
                        handler_opts := Opts#{
                            current_uid => maps:get(current_uid, Auth),
                            current_did => Did,
                            journal_http_auth => Auth
                        }
                    }};
                {error, revoked} ->
                    {stop, elib_response:error_with_status(Req, 403, <<"device_revoked">>, 403)};
                {error, unavailable} ->
                    {stop,
                        elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503)}
            end
    end.

agent_task_route(Path, <<"POST">>) ->
    lists:member(Path, [
        <<"/api/v1/agent_task/demo">>,
        <<"/api/v1/agent_task/approve">>,
        <<"/api/v1/agent_task/reject">>
    ]);
agent_task_route(_, _) ->
    false.

journal_device_route(Path, Method, Opts) ->
    Route = {Path, Method, maps:get(action, Opts, undefined)},
    NativeJournal =
        agent_task_route(Path, Method) orelse
            Route =:= {<<"/api/v1/msg/forward">>, <<"POST">>, forward} orelse
            Route =:= {<<"/api/v1/msg/offline">>, <<"GET">>, offline} orelse
            Route =:= {<<"/api/v1/msg/offline_ack">>, <<"POST">>, offline_ack} orelse
            Route =:= {<<"/api/v1/group_member/alias">>, <<"PUT">>, alias} orelse
            Route =:= {<<"/api/v1/group_member/alias">>, <<"GET">>, alias} orelse
            Route =:= {<<"/api/v1/group_member/role">>, <<"POST">>, role} orelse
            Route =:= {<<"/api/v1/group/transfer">>, <<"POST">>, transfer} orelse
            (journal_group_mute_route(Path, Method) andalso
                lists:member(maps:get(action, Opts, undefined), [mute, unmute])),
    NativeJournal andalso native_journal_tenant(Opts).

native_journal_tenant(Opts) ->
    maps:get(jwt_purpose, Opts, human) =:= human andalso
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, {dedicated, Tenant}} when is_binary(Tenant), Tenant =/= <<>> -> true;
            _ -> false
        end.

journal_group_mute_route(<<"/api/v1/group_member/mute">>, <<"POST">>) -> true;
journal_group_mute_route(<<"/api/v1/group_member/unmute">>, <<"POST">>) -> true;
journal_group_mute_route(_, _) -> false.

is_single_segment_route(Path, Prefix) ->
    PrefixSize = byte_size(Prefix),
    case Path of
        <<Prefix:PrefixSize/binary, Segment/binary>> when Segment =/= <<>> ->
            binary:match(Segment, <<"/">>) =:= nomatch;
        _ ->
            false
    end.

%% ===================================================================
%% C12 / AC-25：E2EE REST 面硬版本门
%% -------------------------------------------------------------------
%% 覆盖 /api/v1/e2ee/* 全部端点（user_keys / group_member_keys /
%% group_history_grant / report_device_key / key/status /
%% notifications/pull / recovery/start / compliance_key / backup/* /
%% olm/* / devices* / trust/record）与 /api/v1/group/set_e2ee_mode。
%% 门未配置（app_version 无该平台记录或 min_vsn=0.0.0）时恒 allow，
%% 现网行为零变化；rollout 顺序（客户端先发布→后端配置 min_vsn→开
%% required E2EE）见 docs/archive/design/2026-10-03-e2ee-production-excellence/
%% runbook。判定真源复用 app_version_logic:e2ee_gate/2（与升级提示
%% check/3 同一套 min_vsn），阻断响应错误码 ?ERR_E2EE_APP_VERSION_TOO_LOW。
%% ===================================================================
-spec e2ee_version_gate(binary(), cowboy_req:req()) ->
    ok | {stop, cowboy_req:req()}.
e2ee_version_gate(Path, Req) ->
    case is_e2ee_api_path(Path) of
        false ->
            ok;
        true ->
            try
                Vsn = cowboy_req:header(<<"vsn">>, Req, undefined),
                Cos = cowboy_req:header(<<"cos">>, Req, <<>>),
                case app_version_logic:e2ee_gate(Vsn, Cos) of
                    allow ->
                        ok;
                    {block, MinVsn} ->
                        Msg = iolist_to_binary([
                            <<"客户端版本过低，E2EE 功能要求版本 >= "/utf8>>,
                            MinVsn,
                            <<"，请升级客户端"/utf8>>
                        ]),
                        {stop, elib_response:error(Req, Msg, ?ERR_E2EE_APP_VERSION_TOO_LOW)}
                end
            catch
                _:_ ->
                    %% 判定链故障（如 DB 不可用）不阻塞 E2EE 业务：本门是协议
                    %% rollout 门而非安全边界，fail-open 与 WS 升级提醒
                    %% maybe_send_upgrade_notice 的容错语义一致。
                    ok
            end
    end.

-spec is_e2ee_api_path(binary()) -> boolean().
is_e2ee_api_path(<<"/api/v1/e2ee/", _/binary>>) ->
    true;
is_e2ee_api_path(<<"/api/v1/group/set_e2ee_mode">>) ->
    true;
is_e2ee_api_path(_Path) ->
    false.

%% ===================================================================
%% F-EB10-1：企业租户面判定的特性裁剪保护
%% -------------------------------------------------------------------
%% eb_auth_principal 属 enterprise_business 特性专属模块：未选中时被
%% ERLC_EXCLUDE 物理排除（编译期不报错、运行期 undef）。中间件是全站
%% /api/v1 的必经路径，因此该调用以**函数级** -ifdef 保护（先例：
%% imboy_router 的 moment_api_routes/0）—— 未选中档编译产物零引用被裁
%% 模块，判定恒 false：企业路由在生成期 fail-closed 从未注册，普通
%% /api/v1 请求不受影响；选中档语义与原先完全一致。
%% ===================================================================
-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
-spec is_enterprise_tenant_path(binary()) -> boolean().
is_enterprise_tenant_path(Path) ->
    eb_auth_principal:is_tenant_surface_path(Path).
-else.
-spec is_enterprise_tenant_path(binary()) -> boolean().
is_enterprise_tenant_path(_Path) ->
    false.
-endif.

%% ===================================================================
%% CS-02：客服凭证面判定的特性裁剪保护
%% -------------------------------------------------------------------
%% cs_http 属 customer_service 特性专属模块：未选中时被 ERLC_EXCLUDE 物理排除。
%% 中间件是全站 /api/v1 必经路径，因此该调用同样以**函数级** -ifdef 保护
%% （F-EB10-1 同款）：未选中档编译产物零引用被裁模块，判定恒 false——
%% 访客/门店路径照常走签名 + JWT 门（即 fail-closed，不会误放行）；
%% 选中档语义见 cs_http:is_credential_surface_path/1。
%% ===================================================================
-ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE).
-spec is_cs_credential_path(binary()) -> boolean().
is_cs_credential_path(Path) ->
    cs_http:is_credential_surface_path(Path).
-else.
-spec is_cs_credential_path(binary()) -> boolean().
is_cs_credential_path(_Path) ->
    false.
-endif.

%% ===================================================================
%% Web 坐席面判定的特性裁剪保护（IsCsCredentialPath 同款）：未选中
%% customer_service 档时恒 false——相关路由在生成期从未注册，普通 /api/v1
%% 请求不受影响；选中档语义见 cs_http:is_web_seat_surface_path/1。
%% ===================================================================
-ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE).
-spec is_web_seat_path(binary()) -> boolean().
is_web_seat_path(Path) ->
    cs_http:is_web_seat_surface_path(Path).
-else.
-spec is_web_seat_path(binary()) -> boolean().
is_web_seat_path(_Path) ->
    false.
-endif.
