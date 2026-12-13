%%% @doc 客服平台运营面（§5.3）的 HTTP 动作表：从 cs_actions 的 table(platform) 归位。
%%% 纯数据 + 纯函数，与租户面 / widget 面共用同一 application（CS-02-A02：不复制业务
%%% 逻辑）；每条路径显式带 :org_id + workspace_id 必填。表构造的公共原语（kase /
%%% with_case_auth / server_common）仍在 cs_actions，本模块只持有平台面自己的部分。
-module(cs_platform_actions).
-moduledoc "Platform (admin) action table of the customer service HTTP contract.".
-export([table/0]).

table() ->
    [
        %% 平台运营面坐席分页（跨企业）：`/api/adm/customer-service/seats`，
        %% organization_id 是可选过滤（org_source=param_optional，缺失 = 全局，
        %% cs_http 传 OrgId=0 占位）；workspace 可选（坐席是 Org 级事实，
        %% workspace_id 仅 suspend/resume 审计事件需要，行投影带默认 Workspace）。
        %% 与 p_seats 的差别：不按 enabled 过滤（运营面要能定位并恢复已停用坐席），
        %% 投影带 organization_name / display_name。
        {p_platform_seats, (platform_entry(
            [
                {<<"GET">>, list_platform_seats,
                    [{after_id, binary, optional}, {limit, binary, optional}], [], #{
                        workspace => optional
                    }}
            ],
            platform_auth(<<"customer_service:read">>)
        ))#{
            org_source => param_optional
        }},
        {p_seats,
            platform_entry(
                [
                    {<<"GET">>, list_dispatchable_seats,
                        [{after_id, binary, optional}, {limit, binary, optional}], []}
                ],
                platform_auth(<<"customer_service:read">>)
            )},
        %% BE-S01b（api-surface-freeze admin_provisioning）：平台面事务化开通/
        %% 修复坐席（identity + assignment + enabled seat 单事务 + 不可抵赖审计；
        %% 幂等）。workspace_id 仍是 handler 强制的 face 级必填（Derived 注入）；
        %% adm_user_id 是认证派生键（进审计 detail，客户端提供即 400）。
        {p_seat_provision,
            platform_entry(
                [
                    {<<"POST">>, provision_seat,
                        [
                            {user_id, tsid, required},
                            {display_name, binary, required},
                            {max_concurrent, int, optional}
                        ],
                        []}
                ],
                platform_auth(<<"customer_service:write">>)
            )},
        %% C1（contracts-w2）：平台 session 列表（只读）。workspace_id 是 handler
        %% 强制的 face 级必填（Derived 注入）；status 白名单 / after_id / limit 由
        %% application 校验（非法取值 422 原子）。
        {p_session_list,
            platform_entry(
                [
                    {<<"GET">>, list_sessions,
                        [
                            {status, binary, optional},
                            {after_id, binary, optional},
                            {limit, binary, optional}
                        ],
                        []}
                ],
                platform_auth(<<"customer_service:read">>)
            )},
        %% CS-ADM-02（CS-GOV-03B）：平台运营面按需统计——只读 GET 统计视图。
        %% 复用 CS-BE-07 租户面同一 session_stats facade 与窗口语义
        %% （date 缺省=UTC 当日 + tz_offset 缺省 0，界 ±840 分钟；显式窗口
        %% epoch 秒回显）；workspace 可选（缺省 org-wide，与租户面一致）。
        %% 零预聚合零缓存——Admin UI 只投影服务端事实，不客户端重算。
        {p_session_stats,
            platform_entry(
                [
                    {<<"GET">>, session_stats,
                        [
                            {date, binary, optional},
                            {tz_offset, int, optional},
                            {zone, binary, optional}
                        ],
                        [], #{
                            workspace => optional,
                            clock_unit => second
                        }}
                ],
                platform_auth(<<"customer_service:read">>)
            )},
        {p_seat_suspend,
            platform_entry(
                [
                    {<<"POST">>, suspend_seat, [{reason, binary, optional}], [
                        {id, business_identity_id}
                    ]}
                ],
                platform_auth(<<"customer_service:write">>)
            )},
        {p_seat_resume,
            platform_entry(
                [{<<"POST">>, resume_seat, [], [{id, business_identity_id}]}],
                platform_auth(<<"customer_service:write">>)
            )},
        {p_session,
            platform_entry(
                [{<<"GET">>, fetch_session, [], [{id, session_id}]}],
                platform_auth(<<"customer_service:read">>)
            )},
        {p_session_transfer,
            platform_entry(
                [
                    {<<"POST">>, transfer,
                        [{to_identity_id, tsid, required}, {expected_version, int, required}], [
                            {id, session_id}
                        ]}
                ],
                platform_auth(<<"customer_service:write">>)
            )},
        {p_session_close,
            platform_entry(
                [{<<"POST">>, close, [{expected_version, int, required}], [{id, session_id}]}],
                platform_auth(<<"customer_service:write">>)
            )},
        %% V3-27 子能力：快捷回复（合同 v3/specs/cs-quick-reply.md）。
        %% 读 customer_service:read；写 POST/PUT/DELETE customer_service:write
        %% （case_auth 分流）。organization_id 显式参数（param）、workspace_id
        %% 必填（face 级门）；update/delete 的 :id 在路径（param_entry path id）。
        {p_quick_replies,
            cs_actions:with_case_auth(
                platform_param_entry(
                    [
                        {<<"GET">>, quick_reply_page,
                            [
                                {workspace_id, tsid, required},
                                {page, int, optional},
                                {size, int, optional},
                                {search, binary, optional}
                            ],
                            []},
                        {<<"POST">>, quick_reply_create,
                            [
                                {workspace_id, tsid, required},
                                {title, binary, required},
                                {content, binary, required},
                                {sort, int, optional}
                            ],
                            [], #{clock_unit => second}}
                    ],
                    platform_auth(<<"customer_service:read">>),
                    []
                ),
                #{<<"POST">> => platform_auth(<<"customer_service:write">>)}
            )},
        %% PUT/DELETE 同路径双方法（合同 §2.3/§2.4；cowboy 按 path 匹配，
        %% 本表按 method 分派 case）。
        {p_quick_reply_mutate,
            platform_param_entry(
                [
                    {<<"PUT">>, quick_reply_update,
                        [
                            {workspace_id, tsid, required},
                            {title, binary, required},
                            {content, binary, required},
                            {sort, int, optional}
                        ],
                        [{id, id}], #{clock_unit => second}},
                    {<<"DELETE">>, quick_reply_delete, [{workspace_id, tsid, required}], [{id, id}],
                        #{clock_unit => second}}
                ],
                platform_auth(<<"customer_service:write">>),
                [id]
            )},
        {p_widget_installations,
            cs_actions:with_case_auth(
                platform_param_entry(
                    [
                        {<<"GET">>, list_widget_installations,
                            [{after_id, binary, optional}, {limit, binary, optional}], []},
                        {<<"POST">>, create_widget_installation,
                            [
                                {display_name, binary, required},
                                {allowed_origins, list, required},
                                {branding, map, required},
                                {consent_version, binary, required}
                            ],
                            [], #{clock_unit => second}}
                    ],
                    platform_auth(<<"customer_service:read">>),
                    [id, store, new_public_widget_id]
                ),
                #{<<"POST">> => platform_auth(<<"customer_service:write">>)}
            )},
        {p_widget_installation_update,
            platform_param_entry(
                [
                    {<<"PUT">>, update_widget_installation,
                        [
                            {display_name, binary, required},
                            {allowed_origins, list, required},
                            {branding, map, required},
                            {consent_version, binary, required}
                        ],
                        [{id, id}], #{clock_unit => second}}
                ],
                platform_auth(<<"customer_service:write">>),
                [id, store, new_public_widget_id]
            )},
        {p_widget_installation_revoke,
            platform_param_entry(
                [
                    {<<"POST">>, revoke_widget_installation, [], [{id, id}], #{
                        clock_unit => second
                    }}
                ],
                platform_auth(<<"customer_service:write">>),
                [store]
            )},
        %% —— seat console 嵌入（seat-console-embed SC-BE）：workspace 坐席
        %% 工作台的嵌入配置 CRUD。列表 GET 与创建 POST 同路径动作（cowboy 只
        %% 按 path 匹配——widget-installations 同款先例）；organization_id 是
        %% 显式请求参数（org_source=param），workspace_id 必填（face 级门）。
        %% 创建生成 public_seat_console_id（TSID 十进制 string，服务端事实，
        %% 客户端提供即 400）；同 (Org, Workspace) 活跃槽位唯一（409）。
        {p_seat_consoles,
            cs_actions:with_case_auth(
                platform_param_entry(
                    [
                        {<<"GET">>, list_seat_consoles,
                            [{after_id, binary, optional}, {limit, binary, optional}], []},
                        {<<"POST">>, create_seat_console, [{allowed_origins, list, required}], [],
                            #{clock_unit => second}}
                    ],
                    platform_auth(<<"customer_service:read">>),
                    [id, store, new_public_seat_console_id]
                ),
                #{<<"POST">> => platform_auth(<<"customer_service:write">>)}
            )},
        %% PUT 只改 allowed_origins（public id / 作用域 / status 不可经本面
        %% 变更——动作表白名单本就不投影这些键；app 层另有纵深防御门）。
        %% F-6（REVIEW-3）：expected_version 可选（rating 的 expected_version
        %% in-body 同形状；缺省 = 旧 LWW 行为，既有调用方零破坏）——提供即
        %% 乐观并发控制，不匹配 → 409 cas_mismatch（响应携带当前 version）。
        {p_seat_console_update,
            platform_param_entry(
                [
                    {<<"PUT">>, update_seat_console,
                        [{allowed_origins, list, required}, {expected_version, int, optional}],
                        [{id, id}], #{clock_unit => second}}
                ],
                platform_auth(<<"customer_service:write">>),
                [id, store, new_public_seat_console_id]
            )},
        {p_seat_console_revoke,
            platform_param_entry(
                [
                    {<<"POST">>, revoke_seat_console, [], [{id, id}], #{
                        clock_unit => second
                    }}
                ],
                platform_auth(<<"customer_service:write">>),
                [store]
            )}
    ].

%% 平台面权限（§5.3：read 只读 / write 纠错）。
platform_auth(Permission) ->
    #{auth_context => platform_admin, required_permission => Permission}.

%% 平台面路径动作构造：org 默认来自 path；服务端派生键 = 公共集。
platform_entry(Cases, Auth) ->
    #{
        owner => platform,
        cases => [cs_actions:kase(C) || C <- Cases],
        auth => Auth,
        client_forbidden => cs_actions:server_common(),
        org_source => path
    }.

platform_param_entry(Cases, Auth, ExtraForbidden) ->
    (platform_entry(Cases, Auth))#{
        client_forbidden => cs_actions:server_common() ++ ExtraForbidden,
        org_source => param
    }.
