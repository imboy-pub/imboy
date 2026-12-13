%%% @doc 客服 HTTP 协议适配（CS-02）：解析 → 验证 → 认证 → 调用 → 映射，**零业务规则**。
%%%
%%% 依据：plan v4.1 §5.2/§5.3、CS-02-A01..A05、`docs/architecture/feature-slice-rules.md`
%%% 铁律 2/5。与 `eb_enterprise_http` 同职责但不跨单元复用其模块（铁律 5：跨 Feature
%%% 只准引用 facade）——本模块只依赖 core（elib_response/elib_cnv/elib_tsid）、
%%% 本 feature 的 cs_actions/cs_auth/cs_facade_call，以及两个 facade。
%%%
%%% 固定纪律：
%%%
%%%   * TSID 以 JSON string 传输，投影成 integer 交给 application，出站编回 string；
%%%   * 服务端派生键（动作表 `client_forbidden`：操作人/时钟/坐席与访客身份）客户端
%%%     **提供即 400**；
%%%   * **必填键前置结构化校验**（CS-01 审查观察项：application 对 `client_msg_id`
%%%     用无默认 maps:get）——缺失/类型错在 handler 返回 4xx，绝不把 badarg 泄漏
%%%     成 500；
%%%   * F6（RULING-2026-09-15 §七）：主密钥材料不经 HTTP/JSON 面——`key_ref` 等
%%%     密钥键客户端提交即 422（unexpected_argument.*）；缺 key_ref 正常放行，
%%%     密钥由服务端 env 装配；
%%%   * 错误映射默认 **500 fail-closed**；offboarding 降级 = **HTTP 409 + envelope
%%%     `offboarding_required`**（A0 客户端契约基准，双通道语义）；
%%%   * credential 面（visit/shop key 凭证路径）由 `is_credential_surface_path/1`
%%%     声明，`auth_middleware_api_v1` 据此免 JWT/签名直通——handler 侧照常
%%%     fail-closed 校验凭证。
%%%
%%% **本模块不做**：不读库、不写 SQL、不引 `elib_pg`/`cs_pg_*`/`eb_pg_*`、
%%% 不做业务判定、不签发任何 URL。
-module(cs_http).

-export([
    read_body/1,
    org_id/3,
    workspace_id/2,
    path_params/2,
    build_params/5,
    respond/3,
    reply_error/2,
    status/1,
    tag/1,
    encode_entity/1,
    is_tsid_key/1,
    tsid/1,
    is_credential_surface_path/1,
    is_web_seat_surface_path/1,
    credential_in_query_string/1,
    check_forbidden/3,
    now_ms/0,
    now_sec/0
]).

-include("error_code.hrl").

%% TSID 在 JSON 里的载体是 string；版本/评分/时间戳不是 TSID，保持 number。
-define(TSID_KEY_SUFFIX, <<"_id">>).
%% 客户端**不得**提供的 Workspace 归属之外的派生归属键。
-define(FORBIDDEN_SCOPE_KEYS, [workspace_organization_id]).
%% 五类身份的凭证传输头（与 cs_auth 的头常量同值；中间件免签/免 JWT 面判定用）。
-define(VISIT_HEADER, <<"x-cs-visit-token">>).
-define(SHOP_KEY_HEADER, <<"x-cs-shop-key">>).

%% ===================================================================
%% credential 面（auth_middleware_api_v1 精确行经本函数判定；F-EB10-1 同款
%% -ifdef 保护在中间件侧。判据是**冻结路径形状**，不是 URL 猜测：与动作表的
%% principal 声明由 cs_route_contract_tests 双向核对）。
%% ===================================================================

%% @doc 访客/门店凭证面路径：这些路径不走 JWT/设备签名（访客没有 IMBoy 设备），
%% 凭证在专用头里由 handler fail-closed 校验。其余 /api/v1/cs/* 一律照常走
%% 中间件签名 + JWT 门。
-spec is_credential_surface_path(binary()) -> boolean().
is_credential_surface_path(Path) when is_binary(Path) ->
    imboy_route_shape:is_cs_widget_frame_path(Path) orelse
        %% seat-console-embed SC-BE：/seat/:id 零凭证导航面同款免签直通。
        imboy_route_shape:is_cs_seat_console_frame_path(Path) orelse
        case segments(Path) of
            %% GET /api/v1/cs/sessions（访客列自己的会话）
            [<<"api">>, <<"v1">>, <<"cs">>, <<"sessions">>] ->
                true;
            %% POST /api/v1/cs/organizations/:org_id/sessions/queue（门店开会话——
            %% T-2 后 org 显式在路径；GET 坐席队列视图同路径，凭证面以门店 POST
            %% 为准，坐席 GET 照常由 handler 的 cs_seat 分支校验 JWT）。
            [
                <<"api">>,
                <<"v1">>,
                <<"cs">>,
                <<"organizations">>,
                _OrgId,
                <<"sessions">>,
                <<"queue">>
            ] ->
                true;
            %% BE13：POST /api/v1/cs/organizations/:org_id/contact/human-link
            %% （访客升级 Human 关联——双凭证面：x-cs-visit-token 头 + 带 EZ
            %% Authorization 时中间件照常过 JWT 门注入 current_uid，缺任一由
            %% cs_auth credential_missing fail-closed；PREP-08 §A.1）。
            [
                <<"api">>,
                <<"v1">>,
                <<"cs">>,
                <<"organizations">>,
                _OrgId,
                <<"contact">>,
                <<"human-link">>
            ] ->
                true;
            %% POST /api/v1/cs/sessions/:id/messages | /rating（访客消息/评分）
            [<<"api">>, <<"v1">>, <<"cs">>, <<"sessions">>, _Id, Last] when
                Last =:= <<"messages">>; Last =:= <<"rating">>
            ->
                true;
            %% CSB-03：POST /api/v1/cs/widget/bootstrap（widget 引导，签发点本身）
            [<<"api">>, <<"v1">>, <<"cs">>, <<"widget">>, <<"bootstrap">>] ->
                true;
            %% CSB-03：POST /api/v1/cs/widget/identity/exchange（签名身份换绑）
            [<<"api">>, <<"v1">>, <<"cs">>, <<"widget">>, <<"identity">>, <<"exchange">>] ->
                true;
            %% BE-W01 A05：GET /api/v1/cs/widget/frame/:id（动态 frame HTML，
            %% iframe 导航落点——零凭证面）已由 imboy_route_shape 前置判定。
            %% CSB-03：GET+POST /api/v1/cs/widget/sessions（访客会话建立/列表）
            [<<"api">>, <<"v1">>, <<"cs">>, <<"widget">>, <<"sessions">>] ->
                true;
            %% CSB-03：GET+POST .../sessions/:id/messages、GET .../:id/events（SSE）、
            %% POST .../:id/rating（访客消息/事件流/评分——令牌在专用头）
            [<<"api">>, <<"v1">>, <<"cs">>, <<"widget">>, <<"sessions">>, _Id, Last] when
                Last =:= <<"messages">>; Last =:= <<"events">>; Last =:= <<"rating">>
            ->
                true;
            %% CSB-03：POST .../sessions/:id/assets/presign | /confirm（访客附件面）
            [<<"api">>, <<"v1">>, <<"cs">>, <<"widget">>, <<"sessions">>, _Id, <<"assets">>, _Last] ->
                true;
            %% BE-S01b：GET .../sessions/:id/assets/:asset_id/content（访客附件
            %% 内容代理——令牌在专用头，与 presign/confirm 同一面）
            [
                <<"api">>,
                <<"v1">>,
                <<"cs">>,
                <<"widget">>,
                <<"sessions">>,
                _Id,
                <<"assets">>,
                _AssetId,
                <<"content">>
            ] ->
                true;
            _ ->
                false
        end;
is_credential_surface_path(_Path) ->
    false.

%% @doc Web 坐席面路径（2026-09-23 生产 902 修复）：浏览器坐席工作台
%% （imboyadmin `seat/`）经 QR 登录拿到 JWT 后消费的 /api/v1 坐席合同路径族。
%%
%% 为什么免**设备签名**（不是免 JWT）：`auth_middleware_api_v1` 的签名门
%% （`auth_ds:verify_sign`）校验的是移动端设备 HMAC（did|vsn|cos|pkg），
%% 密钥是 APP 内置 solidified key——**不能下发到浏览器**（等于公开）。
%% SEAT-02 已为登录前四条 QR 会话路由做过同款豁免（IsWebQrLoginPath）；
%% 本面把豁免延到登录后的坐席消费路径。这些路径不在 open/option 名单，
%% 中间件 condition 照常走 do_authorization：缺 Bearer 即 401，JWT 门
%% **没有**放宽。
%%
%% 判据是**冻结路径形状**（is_credential_surface_path 同款纪律）：与
%% `cs_route_contract_tests` 的 web_seat_surface 双向核对——tenant 面
%% cs_seat 主体（route metadata 或 case_auth）的路径必须命中本面；
%% enterprise 面被工作台复用的两条消息路径也在列（浏览器与 APP 共用
%% 同一合同，形状层面统一免签）。开发期 api_auth_switch=off 掩盖了这
%% 一缺口；生产该开关是启动强制 on（imboy_app:ensure_api_auth_switch_on）。
-spec is_web_seat_surface_path(binary()) -> boolean().
is_web_seat_surface_path(<<"/api/v1/seat/", Suffix/binary>>) ->
    is_web_seat_surface_path(<<"/api/v1/", Suffix/binary>>);
is_web_seat_surface_path(Path) when is_binary(Path) ->
    case segments(Path) of
        %% BE-S01a：坐席上下文清单（工作台登录后第一跳）。
        [<<"api">>, <<"v1">>, <<"cs">>, <<"me">>, <<"seat-contexts">>] ->
            true;
        %% 坐席会话面（T-2 后 org 显式在路径）：queue（GET=坐席 case_auth /
        %% POST=门店凭证面，同形状双方免签语义一致）；会话详情；
        %% claim/transfer/close 生命周期。
        [<<"api">>, <<"v1">>, <<"cs">>, <<"organizations">>, _OrgId, <<"sessions">>, <<"queue">>] ->
            true;
        [<<"api">>, <<"v1">>, <<"cs">>, <<"organizations">>, _OrgId, <<"sessions">>, _SessionId] ->
            true;
        [
            <<"api">>,
            <<"v1">>,
            <<"cs">>,
            <<"organizations">>,
            _OrgId,
            <<"sessions">>,
            _SessionId,
            Action
        ] when
            Action =:= <<"claim">>;
            Action =:= <<"transfer">>;
            Action =:= <<"close">>;
            %% CS-BE-03：客户上下文只读投影（工作台右栏；cs_seat 主体）。
            Action =:= <<"context">>;
            %% CS-BE-04：会话已读游标（GET 读状态 / POST ACK；cs_seat 主体）。
            Action =:= <<"read-cursor">>
        ->
            true;
        %% 工作台 active/closed 两视图 / 转接目标 / 坐席 SSE 事件流。
        [<<"api">>, <<"v1">>, <<"cs">>, <<"organizations">>, _OrgId, <<"seats">>, <<"sessions">>] ->
            true;
        [<<"api">>, <<"v1">>, <<"cs">>, <<"organizations">>, _OrgId, <<"transfer-targets">>] ->
            true;
        %% V3-27 子能力：坐席快捷回复只读清单（工作台侧栏；cs_seat 主体）。
        [<<"api">>, <<"v1">>, <<"cs">>, <<"organizations">>, _OrgId, <<"quick-replies">>] ->
            true;
        [
            <<"api">>,
            <<"v1">>,
            <<"cs">>,
            <<"organizations">>,
            _OrgId,
            <<"seats">>,
            <<"me">>,
            <<"events">>
        ] ->
            true;
        %% CS-BE-06：席位 entitlement 治理（PUT 配置/清除 + GET 视图）。
        [
            <<"api">>,
            <<"v1">>,
            <<"cs">>,
            <<"organizations">>,
            _OrgId,
            <<"seat-limit">>
        ] ->
            true;
        %% CS-BE-05：presence 心跳（POST）与手动状态/运行态视图（PUT/GET）。
        [
            <<"api">>,
            <<"v1">>,
            <<"cs">>,
            <<"organizations">>,
            _OrgId,
            <<"seats">>,
            <<"me">>,
            <<"heartbeat">>
        ] ->
            true;
        [
            <<"api">>,
            <<"v1">>,
            <<"cs">>,
            <<"organizations">>,
            _OrgId,
            <<"seats">>,
            <<"me">>,
            <<"presence">>
        ] ->
            true;
        [
            <<"api">>,
            <<"v1">>,
            <<"cs">>,
            <<"organizations">>,
            _OrgId,
            <<"seats">>,
            <<"presence">>
        ] ->
            true;
        %% A0 契约：坐席侧企业消息历史 + 发送（enterprise 真源复用路径）。
        [<<"api">>, <<"v1">>, <<"enterprise">>, <<"conversations">>, _ConvId, <<"messages">>] ->
            true;
        [
            <<"api">>,
            <<"v1">>,
            <<"enterprise">>,
            <<"organizations">>,
            _OrgId,
            <<"conversations">>,
            _ConvId,
            <<"messages">>
        ] ->
            true;
        %% 浏览器附件接口只免设备签名；JWT、职能及经办权限仍由原认证链验证。
        [
            <<"api">>,
            <<"v1">>,
            <<"enterprise">>,
            <<"organizations">>,
            _OrgId,
            <<"assets">>,
            Action
        ] when Action =:= <<"presign">>; Action =:= <<"confirm">> ->
            true;
        [
            <<"api">>,
            <<"v1">>,
            <<"enterprise">>,
            <<"organizations">>,
            _OrgId,
            <<"assets">>,
            _AssetId,
            <<"content">>
        ] ->
            true;
        _ ->
            false
    end;
is_web_seat_surface_path(_Path) ->
    false.

%% @doc 查询串里出现凭证样式的键即 true（widget 面凭证只准走专用头，
%% 查询串会进访问日志/代理日志——发现即 400，绝不解析其值）。
-spec credential_in_query_string(cowboy_req:req()) -> boolean().
credential_in_query_string(Req) ->
    Qs = cowboy_req:parse_qs(Req),
    lists:any(fun(K) -> proplists:is_defined(K, Qs) end, credential_qs_keys()).

credential_qs_keys() ->
    [
        <<"token">>,
        <<"secret">>,
        <<"access_token">>,
        <<"visit_token">>,
        <<"shop_key">>,
        <<"x-cs-visit-token">>,
        <<"x-cs-shop-key">>
    ].

segments(Path) ->
    [S || S <- binary:split(Path, <<"/">>, [global]), S =/= <<>>].

%% ===================================================================
%% 路径 / 查询 / 正文
%% ===================================================================

%% @doc 读取并规范化请求正文（JSX binary 键 → 动作表白名单 atom；空正文 = #{}）。
-spec read_body(cowboy_req:req()) -> {ok, map()} | {error, term()}.
read_body(Req) ->
    case cowboy_req:has_body(Req) of
        false ->
            {ok, #{}};
        true ->
            {ok, Raw, _} = cowboy_req:read_body(Req, #{length => 1024 * 1024, period => 5000}),
            decode(Raw)
    end.

decode(<<>>) ->
    {ok, #{}};
decode(Raw) ->
    try jsone:decode(Raw) of
        Map when is_map(Map) -> {ok, normalize_body(Map)};
        _NotObject -> {error, body_not_object}
    catch
        _:_ -> {error, malformed_json}
    end.

normalize_body(Map) ->
    Known = known_keys(),
    maps:from_list([
        {maps:get(K, Known, K), V}
     || {K, V} <- maps:to_list(Map)
    ]).

%% 动作表全部参数键 + 面级键的 binary→atom 白名单（惰性构建；不做 binary_to_atom）。
known_keys() ->
    case persistent_term:get({?MODULE, known_keys}, undefined) of
        undefined ->
            %% 服务端派生键必须进白名单：它们不是任何动作的参数，但不进
            %% binary→atom 白名单的话，客户端提供时 forbidden 检查看不见。
            Keys =
                param_keys() ++
                    [organization_id, workspace_id, workspace_organization_id] ++
                    server_derived_keys(),
            Known = maps:from_list([{atom_to_binary(K, utf8), K} || K <- lists:usort(Keys)]),
            persistent_term:put({?MODULE, known_keys}, Known),
            Known;
        Known ->
            Known
    end.

param_keys() ->
    Tables = action_tables(),
    lists:usort([
        K
     || {ok, Entry} <- Tables,
        Case <- maps:get(cases, Entry),
        {K, _Type, _Req} <- maps:get(params, Case)
    ]).

%% 三张动作表（租户/平台/widget）的统一读取点——新增面漏改这里会在
%% cs_route_contract_tests 的白名单核对处显式红。
action_tables() ->
    [cs_actions:tenant(A) || A <- cs_actions:tenant_actions()] ++
        [cs_actions:platform(A) || A <- cs_actions:platform_actions()] ++
        [cs_actions:widget(A) || A <- cs_actions:widget_actions()].

%% @doc OrgId 解析（cs_actions:org_source/1 决定来源）：
%%   * `path` —— cowboy 绑定 `org_id`（T-2 后坐席/治理/门店面）；
%%   * `param` —— A0 冻结访客路径（path 无 org 段）取查询/正文的必填
%%     `organization_id`，作为**申报值**交由 cs_auth 用凭证/事实证明；
%%   * `self` —— 主体自身作用域（BE-S01a 坐席上下文清单）：无 Org 键，
%%     返回 0 占位（facade 的 self 用例不读 OrgId，作用域是 actor 本人）；
%%   * `derived` —— CSD-BE-01R/01S（hosted-widget-contract S3 v1.1）：widget
%%     面的浏览器零申报面——无 Org 输入，返回 0 占位（facade 调用点同构），
%%     租户由 application 权威派生（bootstrap：public_widget_id 全局反查；
%%     持 token 动作面：(installation_id, secret) 的 digest 全局命中行）；
%%     客户端申报 `organization_id` 被动作表 client_forbidden 拦为
%%     400 `server_derived_key_rejected`；
%%   * `param_optional` —— 平台全局面（p_platform_seats）：organization_id 是
%%     **可选**过滤参数——缺失 = 跨企业全局列举（OrgId=0 占位，同 self/derived
%%     的占位语义），给出则收窄到该企业（非法值仍 422，不静默全局）。
-spec org_id(map(), cowboy_req:req(), map()) -> {ok, integer()} | {error, term()}.
org_id(Entry, Req, Body) ->
    case cs_actions:org_source(Entry) of
        path ->
            path_tsid(Req, org_id, missing_org_id);
        self ->
            {ok, 0};
        derived ->
            {ok, 0};
        param ->
            case value(organization_id, Req, Body) of
                undefined ->
                    {error, missing_org_id};
                Raw ->
                    case tsid(Raw) of
                        {ok, Id} -> {ok, Id};
                        error -> {error, invalid_org_id}
                    end
            end;
        param_optional ->
            case value(organization_id, Req, Body) of
                undefined ->
                    {ok, 0};
                Raw ->
                    case tsid(Raw) of
                        {ok, Id} -> {ok, Id};
                        error -> {error, invalid_org_id}
                    end
            end
    end.

%% @doc 显式 Workspace 归属：GET 走查询串，写走正文；缺一即 422，不取默认值。
-spec workspace_id(cowboy_req:req(), map()) -> {ok, integer()} | {error, term()}.
workspace_id(Req, Body) ->
    case value(workspace_id, Req, Body) of
        undefined ->
            {error, missing_workspace_id};
        Raw ->
            case tsid(Raw) of
                {ok, Id} -> {ok, Id};
                error -> {error, invalid_workspace_id}
            end
    end.

%% @doc 路径参数（id / conversation_id 等）→ 动作表登记的 facade 键。
-spec path_params(map(), cowboy_req:req()) -> {ok, map()} | {error, term()}.
path_params(Case, Req) ->
    path_params(maps:get(path_params, Case), Req, #{}).

path_params([], _Req, Acc) ->
    {ok, Acc};
path_params([{Binding, Key} | Rest], Req, Acc) ->
    case path_tsid(Req, Binding, {missing_path_param, Key}) of
        {ok, Id} -> path_params(Rest, Req, Acc#{Key => Id});
        {error, _} = Err -> Err
    end.

%% cowboy 的 binding 名必须是 atom（cowboy_req:binding/3 守卫）。
path_tsid(Req, Name, MissingTag) when is_atom(Name) ->
    case cowboy_req:binding(Name, Req) of
        undefined ->
            {error, MissingTag};
        Raw ->
            case tsid(Raw) of
                {ok, Id} -> {ok, Id};
                error -> {error, invalid_tsid}
            end
    end.

%% ===================================================================
%% 参数投影（白名单 + 类型收敛 + 服务端派生键守卫）
%% ===================================================================

%% @doc 按动作表把请求投影成 facade 的 `Params`。
%%
%% `Derived` 是服务端派生键（organization_id / workspace_id / actor_user_id / at /
%% business_identity_id / contact_id / created_by_* 等，来自认证上下文与服务端时钟，
%% 一个都不来自客户端）；动作表 `client_forbidden` 里的键客户端提供即 400。
-spec build_params(
    map(), map(), cowboy_req:req(), map(), map()
) ->
    {ok, map()} | {error, term()}.
build_params(Entry, Case, Req, Body, Derived) ->
    Forbidden = maps:get(client_forbidden, Entry, []),
    Qs = cowboy_req:parse_qs(Req),
    case check_forbidden(Body, Qs, Forbidden ++ ?FORBIDDEN_SCOPE_KEYS) of
        {error, _} = Err ->
            Err;
        ok ->
            %% F6：密钥材料键统一守卫（见 check_forbidden_crypto_keys/2）。
            case check_forbidden_crypto_keys(Req, Body) of
                {error, _} = Err ->
                    Err;
                ok ->
                    case path_params(Case, Req) of
                        {error, _} = Err ->
                            Err;
                        {ok, PathParams} ->
                            Base = maps:merge(server_derived(), PathParams),
                            collect(
                                maps:get(params, Case), Req, Body, maps:merge(Base, Derived)
                            )
                    end
            end
    end.

%% 服务端派生键全集（动作表 client_forbidden 的并集 + 面级归属键）。
server_derived_keys() ->
    lists:usort(lists:append([maps:get(client_forbidden, E, []) || {ok, E} <- action_tables()])).

server_derived() ->
    #{}.

%% R2-F2（hosted-widget-contract S3 查询串面）：派生键申报面 = 正文**与**
%% 查询串双查——与 check_forbidden_crypto_keys/2 同口径。派生事实永不来自
%% 客户端，query 里的申报显式 400 而非静默忽略。
check_forbidden(Body, Qs, Keys) when is_map(Body), is_list(Qs) ->
    case
        [
            K
         || K <- Keys,
            is_map_key(K, Body) orelse is_map_key(key_bin(K), Body) orelse
                proplists:is_defined(key_bin(K), Qs)
        ]
    of
        [] ->
            ok;
        [Key | _] ->
            %% CSD-BE-01R（hosted-widget-contract S3）：400 `server_derived_key_rejected`。
            {error, {server_derived_key_rejected, Key}}
    end.

%% F6（RULING-2026-09-15 §七）：主密钥材料键在任何动作的 HTTP/JSON 面（正文与
%% 查询串）都不被接受——动作表不声明它们，这里再统一守卫：客户端显式提交即
%% 结构化 422（`unexpected_argument.key_ref`；FND-5 body_cipher 同款先例），
%% 请求不抵达 application。密钥只由服务端经 `imboy.eb_enterprise_keyring` 装配。
forbidden_crypto_keys() ->
    [key_ref, key, key_version, keyring, key_material, master_key].

check_forbidden_crypto_keys(Req, Body) ->
    Qs = cowboy_req:parse_qs(Req),
    case
        [
            K
         || K <- forbidden_crypto_keys(),
            Bin <- [key_bin(K)],
            is_map_key(Bin, Body) orelse proplists:is_defined(Bin, Qs)
        ]
    of
        [] -> ok;
        [Key | _] -> {error, {unexpected_argument, Key}}
    end.

collect([], _Req, _Body, Acc) ->
    {ok, Acc};
collect([{Key, Type, Requiredness} | Rest], Req, Body, Acc) ->
    case coerce(Type, value(Key, Req, Body)) of
        {ok, undefined} when Requiredness =:= optional ->
            collect(Rest, Req, Body, Acc);
        {ok, undefined} ->
            {error, {missing_param, Key}};
        {ok, Value} ->
            collect(Rest, Req, Body, Acc#{Key => Value});
        {error, _} ->
            {error, {invalid_param, Key}}
    end.

%% 正文优先（键已按白名单规范成 atom），其次查询串。
value(Key, Req, Body) ->
    AsBin = key_bin(Key),
    BodyKey = maps:get(AsBin, known_keys(), AsBin),
    case is_map_key(BodyKey, Body) of
        true ->
            maps:get(BodyKey, Body);
        false ->
            proplists:get_value(AsBin, cowboy_req:parse_qs(Req))
    end.

key_bin(K) when is_binary(K) -> K;
key_bin(K) when is_atom(K) -> atom_to_binary(K, utf8).

coerce(_Type, undefined) ->
    {ok, undefined};
%% 空串与缺省同义（游标习惯 `?after_id=`）：optional 静默跳过，required 走
%% missing_param——这不是取值错误。
coerce(_Type, <<>>) ->
    {ok, undefined};
coerce(tsid, Raw) ->
    case tsid(Raw) of
        {ok, V} -> {ok, V};
        error -> {error, invalid_value}
    end;
coerce(int, Raw) when is_integer(Raw) ->
    {ok, Raw};
coerce(int, Raw) when is_binary(Raw) ->
    try binary_to_integer(Raw) of
        Int -> {ok, Int}
    catch
        _:_ -> {error, invalid_value}
    end;
coerce(binary, Raw) when is_binary(Raw), Raw =/= <<>> ->
    {ok, Raw};
coerce(list, Raw) when is_list(Raw) ->
    {ok, Raw};
%% 嵌套 JSON 对象（widget 断言 assertion 等）原样透传；形状/取值由
%% application 的 claims 全查承担（缺键/类型错在 claims 判定处结构化失败）。
coerce(map, Raw) when is_map(Raw) ->
    {ok, Raw};
coerce(_Type, _Raw) ->
    {error, invalid_value}.

%% @doc 入站 TSID：十进制字符串（A02 传输形态）或 JSON number（兼容），必须 > 0。
-spec tsid(term()) -> {ok, integer()} | error.
tsid(Raw) when is_integer(Raw), Raw > 0 ->
    {ok, Raw};
tsid(Raw) when is_binary(Raw) ->
    elib_tsid:from_binary(Raw);
tsid(_Raw) ->
    error.

%% @doc 服务端时钟（动作表把 `at` 列为服务端派生键；客户端不可报时）。
-spec now_ms() -> integer().
now_ms() ->
    os:system_time(millisecond).

%% @doc Unix **秒**（CSB-02S D2/D3）：widget 面的统一时间基准——bootstrap
%% 令牌 TTL（秒）、identity key expires_at（epoch 秒）、JWT claims exp/iat
%% （秒）与 nonce to_timestamp（秒）全部以此为口径。毫秒基准（now_ms/0）仍
%% 是租户面既有约定，不在本卡范围。
-spec now_sec() -> integer().
now_sec() ->
    os:system_time(second).

%% ===================================================================
%% 响应映射
%% ===================================================================

-spec respond(map(), cowboy_req:req(), term()) -> cowboy_req:req().
respond(Entry, Req, {ok, View}) ->
    elib_response:success_rfc3339(Req, encode_entity(public_payload(Entry, View)));
%% 无载荷成功（revoke_shop_key/revoke_visit_token 返回裸 ok）——空载荷 200，
%% 缺此子句会 function_clause 500（DEFECT-4 收尾，CS-04 E2E 发现）。
respond(_Entry, Req, ok) ->
    elib_response:success_rfc3339(Req, #{});
respond(_Entry, Req, {error, Reason}) ->
    reply_error(Req, Reason).

%% 本 feature 的 HTTP 边界独立投影，避免跨 feature 直接调用 EB interfaces。
%% accepted 的通知诊断不出线；凭证创建只回一次明文，摘要与未知存储列不出线。
public_payload(_Entry, #{accepted := true, message := Message} = View) ->
    (maps:with([accepted, message_id, replayed, audit_id], View))#{
        message => public_message(Message)
    };
public_payload(#{action := shop_key_list}, #{secret := _} = View) ->
    maps:with(
        [
            id,
            organization_id,
            workspace_id,
            display_hint,
            status,
            created_by_user_id,
            version,
            created_at,
            updated_at,
            revoked_at,
            secret
        ],
        View
    );
public_payload(#{action := visit_token_list}, #{secret := _} = View) ->
    maps:with(
        [
            id,
            organization_id,
            workspace_id,
            contact_id,
            display_hint,
            expires_at,
            revoked_at,
            created_by_business_identity_id,
            created_by_user_id,
            version,
            created_at,
            updated_at,
            secret
        ],
        View
    );
public_payload(_Entry, View) ->
    View.

public_message(Message) ->
    Public = maps:with(
        [
            id,
            organization_id,
            workspace_id,
            conversation_id,
            sender_type,
            sender_contact_id,
            sender_business_identity_id,
            actor_user_id,
            client_msg_id,
            body,
            body_cipher,
            key_version,
            aad_hash,
            content_hash,
            policy_id,
            policy_version,
            retention_days,
            retain_until,
            visibility,
            version,
            created_at
        ],
        Message
    ),
    case maps:find(assets, Message) of
        {ok, Assets} when is_list(Assets) ->
            Public#{
                assets => [
                    maps:with([id, message_id, mime, size_bytes, file_name, status], A)
                 || A <- Assets
                ]
            };
        error ->
            Public
    end.

-spec reply_error(cowboy_req:req(), term()) -> cowboy_req:req().
%% F-6（REVIEW-3）：CAS 失败对外契约——409 + `cas_mismatch` 标签，envelope
%% payload 携带期望/当前 version（纯整数，无其他内部细节；调用方据此提示
%% 「已被他人更新」并刷新重试）。classify({cas_mismatch, _}) → 409 既有映射
%% 不变，本子句只是把 Detail 展开进响应体。
reply_error(Req, {cas_mismatch, Detail}) when is_map(Detail) ->
    Data = maps:with([expected_version, actual_version], Detail),
    elib_response:error_with_status(Req, ?ERR_CONFLICT, <<"cas_mismatch">>, Data, ?ERR_CONFLICT);
reply_error(Req, Reason) ->
    case msg_journal_cs_history_http:reply_error(Req, Reason) of
        {ok, Response} ->
            Response;
        unhandled ->
            Status = status(Reason),
            elib_response:error_with_status(Req, Status, tag(Reason), Status)
    end.

%% ===================================================================
%% 错误 → HTTP 状态 / 标签：映射表在 cs_http_error（纯函数，默认 500 fail-closed）
%% ===================================================================

-spec status(term()) -> pos_integer().
status(Reason) ->
    cs_http_error:status(Reason).

-spec tag(term()) -> binary().
tag(Reason) ->
    cs_http_error:tag(Reason).

%% ===================================================================
%% 出站编码（TSID → string）
%% ===================================================================

-spec encode_entity(term()) -> term().
encode_entity(Map) when is_map(Map) ->
    maps:from_list([{K, encode_value(K, V)} || {K, V} <- maps:to_list(Map)]);
encode_entity(List) when is_list(List) ->
    [encode_entity(V) || V <- List];
encode_entity(Other) ->
    Other.

encode_value(_Key, undefined) ->
    %% contracts-w2 C1~C4：`next_after_id: string|null` 等可空出站键——undefined
    %% 统一编为 JSON null（jsone 默认把 undefined atom 写成字符串 "undefined"，
    %% 语义错误；JSON 惯例空值是 null）。
    null;
encode_value(Key, Value) when is_integer(Value) ->
    case is_tsid_key(Key) of
        true -> integer_to_binary(Value);
        false -> Value
    end;
encode_value(_Key, Value) when is_map(Value) ->
    encode_entity(Value);
encode_value(_Key, Value) when is_list(Value) ->
    encode_entity(Value);
encode_value(_Key, Value) ->
    Value.

%% @doc 该键承载的是 TSID 吗：`id`、`*_id` 或快捷回复的 `created_by`。
%% 排除长得像但不是 TSID 的键
%% （device_id/client_msg_id 是字符串语义；key_ref 已从 HTTP 面整体删除，F6）。
-spec is_tsid_key(term()) -> boolean().
is_tsid_key(Key) when is_atom(Key) ->
    is_tsid_key(atom_to_binary(Key, utf8));
is_tsid_key(Key) when is_binary(Key) ->
    (Key =:= <<"id">> orelse Key =:= <<"created_by">> orelse has_tsid_suffix(Key)) andalso
        not lists:member(Key, non_tsid_id_keys());
is_tsid_key(_Key) ->
    false.

has_tsid_suffix(Key) ->
    Size = byte_size(Key),
    case Size > 3 of
        true -> binary:part(Key, Size - 3, 3) =:= ?TSID_KEY_SUFFIX;
        false -> false
    end.

non_tsid_id_keys() ->
    %% F6：key_ref 已从 HTTP 面整体删除（提交即 422），不再是出站键候选。
    [<<"trace_id">>, <<"device_id">>, <<"client_msg_id">>].
