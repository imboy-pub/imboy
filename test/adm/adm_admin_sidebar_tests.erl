-module(adm_admin_sidebar_tests).
-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% @doc
%%% EADM-02 企业管理菜单契约测试
%%%
%%% 权威源: W0 冻结合同 C1 表（MENU_CONTRACT 比较 =
%%% 归一化后的 path + permission + roles 集合双向匹配）。
%%% 纯函数测试，仅调用 default_sidebar_config/0，不依赖 DB。
%%%===================================================================

%% §13.1 目标菜单冻结表（ent-org-internal-v1 统一计划）: {Label, Path, Permission, Roles}
-define(C1_LEAVES, [
    {<<"组织治理"/utf8>>, <<"/organizations">>, <<"organizations:read">>, [1, 2, 3]},
    {<<"工作区"/utf8>>, <<"/workspaces">>, <<"workspaces:read">>, [1, 2]},
    {<<"企业项目"/utf8>>, <<"/projects">>, <<"workspaces:read">>, [1, 2]},
    {<<"企业群"/utf8>>, <<"/groups?preset=enterprise">>, <<"groups:read">>, [1, 2]},
    {<<"企业频道"/utf8>>, <<"/channels?preset=enterprise">>, <<"channels:read">>, [1, 2]},
    {<<"客服坐席"/utf8>>, <<"/customer-service">>, <<"customer_service:read">>, [1, 2]},
    {<<"应用与集成"/utf8>>, <<"/enterprise/applications">>, <<"enterprise_business:read">>, [1, 2]},
    {<<"离岗交接"/utf8>>, <<"/enterprise-business/offboarding">>, <<"enterprise_business:read">>, [
        1, 2
    ]},
    {<<"企业审计/业务数据"/utf8>>, <<"/enterprise-business">>, <<"enterprise_business:read">>, [1, 2]}
]).

%% 已合入的 AI 客服扩展；C1 九项核心合同保持独立。
-define(AI_LEAVES, [
    {<<"AI 客服配置"/utf8>>, <<"/customer-service/ai/config">>, <<"customer_service:read">>, [1, 2]},
    {<<"AI FAQ 知识库"/utf8>>, <<"/customer-service/ai/faq">>, <<"customer_service:read">>, [1, 2]},
    {<<"AI 会话记录"/utf8>>, <<"/customer-service/ai/sessions">>, <<"customer_service:read">>, [1, 2]},
    {<<"AI 满意度统计"/utf8>>, <<"/customer-service/ai/metrics">>, <<"customer_service:read">>, [1, 2]}
]).

%% BE18（AD07 needs_review 闭合）：后端下发菜单补集成系统入口；
%% C1 九项核心与 AI 四项扩展合同保持独立，BE18 叶单列。
%% 叶形态逐字镜像前端兜底 public/sidebar-menu.json（admin 仓，只读参考）。
-define(BE18_LEAVES, [
    {<<"系统集成接入"/utf8>>, <<"/enterprise/integration-systems">>, <<"enterprise_business:read">>, [
        1, 2
    ]}
]).

current_leaves() ->
    {Before, After} = lists:split(6, ?C1_LEAVES),
    %% BE18 叶插入「应用与集成」之后（After 首元素即 /enterprise/applications）
    [ApplicationsLeaf | Rest] = After,
    Before ++ ?AI_LEAVES ++ [ApplicationsLeaf] ++ ?BE18_LEAVES ++ Rest.

-define(SEAT_WORKBENCH_PATH, <<"/customer-service/workspace">>).

sidebar_config() ->
    adm_admin_handler:default_sidebar_config().

sidebar_items() ->
    maps:get(<<"items">>, sidebar_config()).

%% 取唯一「企业管理」组；不存在或多于一个即显式报错
enterprise_group() ->
    Groups = [I || I = #{<<"label">> := <<"企业管理"/utf8>>} <- sidebar_items()],
    case Groups of
        [Group] -> Group;
        Count -> erlang:error({enterprise_group_count_unexpected, Count})
    end.

enterprise_children() ->
    maps:get(<<"children">>, enterprise_group()).

%% 摘取契约三元组 {path, permission, roles}（roles 归一化排序，与
%% MENU_CONTRACT「roles 数字归一为 int 后集合比较」口径一致）
contract_triples(Children) ->
    lists:usort([
        {
            maps:get(<<"path">>, C),
            maps:get(<<"permission">>, C),
            lists:usort(maps:get(<<"roles">>, C))
        }
     || C <- Children
    ]).

%%--------------------------------------------------------------------
%% 1. 「企业管理」顶级组存在，C1 九项核心与 AI 四项扩展
%%--------------------------------------------------------------------

sidebar_enterprise_group_exists_test_() ->
    [
        ?_assertMatch(#{<<"children">> := [_ | _]}, enterprise_group()),
        ?_assertEqual(
            length(?C1_LEAVES) + length(?AI_LEAVES) + length(?BE18_LEAVES),
            length(enterprise_children())
        )
    ].

%%--------------------------------------------------------------------
%% 2. 核心与扩展逐条精确匹配（label + path + permission + roles，含顺序）
%%--------------------------------------------------------------------

sidebar_seat_workbench_removed_test_() ->
    Paths = [maps:get(<<"path">>, C) || C <- enterprise_children()],
    [
        ?_assertNot(lists:member(?SEAT_WORKBENCH_PATH, Paths)),
        ?_assert(lists:member(<<"/customer-service">>, Paths))
    ].

sidebar_enterprise_leaves_exact_test_() ->
    Children = enterprise_children(),
    Actual = [
        {
            maps:get(<<"label">>, C),
            maps:get(<<"path">>, C),
            maps:get(<<"permission">>, C),
            maps:get(<<"roles">>, C)
        }
     || C <- Children
    ],
    [
        ?_assertEqual(current_leaves(), Actual)
    ].

%%--------------------------------------------------------------------
%% 3. MENU_CONTRACT 双向集合匹配：归一化 (path, permission, roles) 集合
%%    实际 ⊆ 期望 且 期望 ⊆ 实际（等价即双向成立）
%%--------------------------------------------------------------------

sidebar_enterprise_contract_bidirectional_test_() ->
    ActualSet = contract_triples(enterprise_children()),
    ExpectedSet = lists:usort([
        {Path, Permission, lists:usort(Roles)}
     || {_, Path, Permission, Roles} <- current_leaves()
    ]),
    [
        ?_assertEqual(ExpectedSet, ActualSet),
        ?_assertEqual([], ActualSet -- ExpectedSet),
        ?_assertEqual([], ExpectedSet -- ActualSet)
    ].

%%--------------------------------------------------------------------
%% 4. 结构一致性：每个叶子含全部 binary key（path/icon/label/roles/permission），
%%    roles 为整数数组、permission 为 binary
%%--------------------------------------------------------------------

sidebar_enterprise_leaf_structure_test_() ->
    Children = enterprise_children(),
    [
        ?_assertEqual(
            [true],
            lists:usort([
                begin
                    Keys = [<<"path">>, <<"icon">>, <<"label">>, <<"roles">>, <<"permission">>],
                    ValuesOk =
                        is_binary(maps:get(<<"path">>, C)) andalso
                            is_binary(maps:get(<<"icon">>, C)) andalso
                            is_binary(maps:get(<<"label">>, C)) andalso
                            is_binary(maps:get(<<"permission">>, C)) andalso
                            lists:all(fun erlang:is_integer/1, maps:get(<<"roles">>, C)),
                    lists:all(fun(K) -> maps:is_key(K, C) end, Keys) andalso ValuesOk
                end
             || C <- Children
            ])
        )
    ].

%%--------------------------------------------------------------------
%% 5. 旧菜单组保留：顶级组与既有叶子完全不动
%%--------------------------------------------------------------------

sidebar_legacy_top_level_preserved_test_() ->
    Labels = [maps:get(<<"label">>, I) || I <- sidebar_items()],
    [
        ?_assertEqual(
            [
                <<"仪表盘"/utf8>>,
                <<"运营中心"/utf8>>,
                <<"治理中心"/utf8>>,
                <<"审计中心"/utf8>>,
                <<"企业管理"/utf8>>,
                <<"系统配置"/utf8>>
            ],
            Labels
        )
    ].

sidebar_legacy_children_preserved_test_() ->
    Config = sidebar_config(),
    ChildrenByGroup = fun(Label) ->
        ChildrenOf = fun(I) ->
            case maps:find(<<"children">>, I) of
                {ok, C} -> C;
                error -> []
            end
        end,
        [
            Child
         || Group <- [G || G = #{<<"label">> := L} <- maps:get(<<"items">>, Config), L =:= Label],
            Child <- ChildrenOf(Group)
        ]
    end,
    LegacyLeafPaths = fun(Label) ->
        [maps:get(<<"path">>, C) || C <- ChildrenByGroup(Label), maps:is_key(<<"path">>, C)]
    end,
    [
        ?_assertEqual(
            [<<"/users">>, <<"/groups">>, <<"/channels">>, <<"/moments">>],
            LegacyLeafPaths(<<"运营中心"/utf8>>)
        ),
        ?_assertEqual([<<"/reports">>, <<"/feedback">>], LegacyLeafPaths(<<"治理中心"/utf8>>)),
        ?_assertEqual(
            [<<"/groups/context">>, <<"/messages">>, <<"/logout-applications">>, <<"/logs">>],
            LegacyLeafPaths(<<"审计中心"/utf8>>)
        ),
        ?_assertEqual(
            [
                <<"/settings">>,
                <<"/settings/product-experience">>,
                <<"/admins">>,
                <<"/roles">>,
                <<"/plugins">>,
                <<"/storage">>,
                <<"/system-health">>
            ],
            LegacyLeafPaths(<<"系统配置"/utf8>>)
        ),
        %% 仪表盘为顶级叶子（无 children）
        ?_assertEqual(
            #{<<"path">> => <<"/dashboard">>, <<"permission">> => <<"dashboard:view">>},
            maps:with([<<"path">>, <<"permission">>], hd(sidebar_items()))
        ),
        %% 「工作区管理」保留在运营中心语义不变：运营中心仍含 4 个既有叶子
        ?_assertEqual(4, length(ChildrenByGroup(<<"运营中心"/utf8>>)))
    ].

%%--------------------------------------------------------------------
%% 6. 禁止项守护：不得新增"企业总览"大屏 / Application/Credential/Grant 菜单
%%--------------------------------------------------------------------

sidebar_enterprise_forbidden_entries_absent_test_() ->
    AllPaths = lists:usort([
        maps:get(<<"path">>, C)
     || I <- sidebar_items(),
        C <-
            case maps:find(<<"children">>, I) of
                {ok, Cs} -> Cs;
                error -> []
            end
    ]),
    Forbidden = [
        <<"/enterprise-overview">>,
        <<"/enterprise/overview">>,
        <<"/applications">>,
        <<"/credentials">>,
        <<"/grants">>
    ],
    [
        ?_assertEqual([], [P || P <- Forbidden, lists:member(P, AllPaths)])
    ].

%%--------------------------------------------------------------------
%% 7. BE18：items 树含 /enterprise/integration-systems 叶（唯一），
%%    icon/label/roles/permission 形态与前端兜底逐字段一致
%%    （oracle：fetchSidebarMenuConfig first-success-wins 无合并，
%%    后端下发形态即生产部署形态的菜单入口真源）
%%--------------------------------------------------------------------

sidebar_integration_systems_entry_test_() ->
    ByPath = [
        C
     || C <- enterprise_children(),
        maps:get(<<"path">>, C) =:= <<"/enterprise/integration-systems">>
    ],
    [
        ?_assertMatch(
            [
                #{
                    <<"icon">> := <<"KeyRound">>,
                    <<"label">> := <<"系统集成接入"/utf8>>
                }
            ],
            [maps:with([<<"icon">>, <<"label">>], C) || C <- ByPath]
        ),
        ?_assertEqual(
            [
                #{
                    <<"roles">> => [1, 2],
                    <<"permission">> => <<"enterprise_business:read">>
                }
            ],
            [maps:with([<<"roles">>, <<"permission">>], C) || C <- ByPath]
        )
    ].
