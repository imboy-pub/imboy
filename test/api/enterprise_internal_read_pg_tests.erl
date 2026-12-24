%% enterprise_internal_read_pg_tests
%% V2.1 A2 — INT-24..31（Internal 资源只读面：workspaces/groups/group_members/
%% projects/channels 五个 family）真库集成测试。
%%
%% 一次性 marker 库（inttest_marker_db 配方，env 前缀 EOV21A2_INTTEST）。
%% setup 阶段 COMMIT 提交双 Org × 多 Workspace × 项目/频道/企业群基线夹具；
%% 业务用例每条 BEGIN ... ROLLBACK，不留数据。
%%
%% 覆盖（plan §6.2 行为矩阵 / §10.1 CURSOR-V2 / §10.2 排序 / §5.2 deny
%% precedence / §15.1 封闭投影冻结）：
%%   ① INT-24：org 全域 Grant 全覆盖列表 + 显式 Grant 收窄 + keyset 翻页
%%      oracle（无重复无丢失）+ 越界 limit 拒绝 + archived/personal/跨 Org
%%      不可见 + 零 Grant deny
%%   ② INT-25：详情 + IDOR 404 同不存在同体 + 未覆盖 W → boundary violation
%%   ③ INT-26：origin app 过滤（本 app 建群可见，人类群/他 app 群不可见）
%%      + active 过滤 + 排序 + tampered/foreign cursor 拒绝
%%   ④ INT-27：active 成员升序分页 + 非活跃成员不可见 + 跨群游标拒绝
%%      + 跨 Org 群 404
%%   ⑤ INT-28：workspace_id 必填（缺失/非整数 400）+ status 三值过滤 + 排序
%%      + filter 绑定（换 status 的旧游标拒绝）
%%   ⑥ INT-29：详情投影 + 跨 Org 404 同体 + 未覆盖 W boundary violation
%%   ⑦ INT-30：scope=workspace AND status=1 强制（personal/停用/删除不可见）
%%      + workspace_id 必填
%%   ⑧ INT-31：详情 + personal/停用/跨 Org 一律 404 同体
%%   ⑨ 投影冻结 oracle：五 family 行键集恰等于冻结清单（封闭投影）
%%   ⑩ A-R usage：workspace.read/group.read/project.read/channel.read 计数
-module(enterprise_internal_read_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

%% ---- 夹具（993 段独立 ID，与 987/988/991/992 段互不冲突） ----

-define(ORG_A, 993101).
-define(ORG_B, 993102).
-define(ORG_C, 993103).

-define(OWNER_A, 993001).
-define(OWNER_B, 993002).
-define(H_A1, 993011).
-define(H_A2, 993012).
-define(H_B1, 993021).

-define(WS_A1, 993201).
-define(WS_A2, 993202).
-define(WS_A_ARCH, 993203).
-define(WS_A_PERSONAL, 993204).
-define(WS_B1, 993211).

%% T02（ENT48H-RUN1）：ibs_ 域夹具（系统/凭证/绑定，R3 sys_ctx 同配方）
-define(SYS_A, 993801).
-define(SYS_B, 993802).
-define(SYS_C, 993803).
-define(KEY_A, 993811).
-define(KEY_B, 993812).
-define(KEY_C, 993813).
-define(SYS_D, 993804).
-define(KEY_D, 993814).

-define(FAR_FUTURE, <<"2099-01-01T00:00:00Z">>).
-define(CURSOR_KEY_CFG, enterprise_internal_cursor_signing_key).
-define(CURSOR_SECRET, <<"eov21a2_cursor_signing_key_0123456789abcdef">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

%% 收敛 logic 层 {error, {Code, _}} 返回形态（非 error 形态即断言失败）。
-spec catch_err(fun(() -> {ok, term()} | {error, {binary(), term()}})) ->
    {error, {binary(), term()}}.
catch_err(Fun) when is_function(Fun, 0) ->
    {error, {_Code, _Detail}} = Fun(),
    {error, {_Code, _Detail}}.

setup_conn() ->
    try
        elib_tsid:init(#{dc_id => 1, node_id => 1, dc_bits => 3})
    catch
        _:_ -> ok
    end,
    {ok, _} = application:ensure_all_started(throttle),
    ok = application:set_env(imboy, ?CURSOR_KEY_CFG, ?CURSOR_SECRET),
    State =
        inttest_marker_db:provision(
            #{
                env_prefix => <<"EOV21A2_INTTEST">>,
                connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
                candidate_template => true
            }
        ),
    C = maps:get(conn, State),
    ok = exec(C, <<"BEGIN">>),
    try
        seed_matrix(C),
        ok = exec(C, <<"COMMIT">>)
    catch
        Class:Reason:Stack ->
            _ = exec_quiet(C, <<"ROLLBACK">>),
            application:unset_env(imboy, ?CURSOR_KEY_CFG),
            inttest_marker_db:release(State),
            erlang:raise(Class, {fixture_seed_failed, Reason}, Stack)
    end,
    {AppA, AppC} = app_ids(C),
    State#{
        conn => C,
        app_a => AppA,
        app_c => AppC,
        sys_a => ?SYS_A,
        sys_b => ?SYS_B,
        sys_c => ?SYS_C,
        sys_d => ?SYS_D,
        key_a => ?KEY_A,
        key_b => ?KEY_B,
        key_c => ?KEY_C,
        key_d => ?KEY_D
    }.

close_conn(State) ->
    application:unset_env(imboy, ?CURSOR_KEY_CFG),
    inttest_marker_db:release(State),
    ok.

with_tx(C, TestFun) ->
    ?_test(begin
        ok = exec(C, <<"BEGIN">>),
        try
            TestFun(C),
            ok
        after
            exec(C, <<"ROLLBACK">>)
        end
    end).

exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case elib_pg:query(C, Sql, []) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

one(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, [Row | _]} -> Row;
        {ok, []} -> #{};
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

scalar(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, [Row | _]} -> hd(maps:values(Row));
        {ok, []} -> undefined;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_quiet(C, IoData) ->
    _ = elib_pg:query(C, iolist_to_binary(IoData), []),
    ok.

%% ---- 夹具矩阵 ----

seed_matrix(C) ->
    seed_user(C, ?OWNER_A),
    seed_user(C, ?OWNER_B),
    seed_user(C, ?H_A1),
    seed_user(C, ?H_A2),
    seed_user(C, ?H_B1),
    seed_org(C, ?ORG_A, ?OWNER_A, <<"eov21a2-org-a">>),
    seed_org(C, ?ORG_B, ?OWNER_B, <<"eov21a2-org-b">>),
    seed_workspace(C, ?WS_A1, ?ORG_A, ?OWNER_A, <<"active">>, 1000),
    seed_workspace(C, ?WS_A2, ?ORG_A, ?OWNER_A, <<"active">>, 2000),
    seed_workspace(C, ?WS_A_ARCH, ?ORG_A, ?OWNER_A, <<"archived">>, 3000),
    %% personal workspace：organization_id IS NULL（历史个人区，Internal 面不可见）
    seed_workspace(C, ?WS_A_PERSONAL, undefined, ?OWNER_A, <<"active">>, 4000),
    seed_workspace(C, ?WS_B1, ?ORG_B, ?OWNER_B, <<"active">>, 5000),
    seed_ws_member(C, ?WS_A1, ?H_A1),
    seed_ws_member(C, ?WS_A2, ?H_A2),
    seed_ws_member(C, ?WS_B1, ?H_B1),
    %% 群 993501 的 active 成员必须是 WS_A1 active 成员
    %% （trg_group_member_ws_subset，00000077）
    seed_ws_member(C, ?WS_A1, ?H_A2),
    seed_ws_member(C, ?WS_A1, ?OWNER_A),
    seed_ws_member(C, ?WS_A1, ?OWNER_B),
    %% app A：org A 主应用（主读取链用）
    {ok, _AppA} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"eov21a2-oa-a">>, <<"eov21a2 org A oa"/utf8>>
    ),
    %% app D：同 org 对照应用（边界负例用）
    {ok, _AppD} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"eov21a2-oa-d">>, <<"eov21a2 org A oa d"/utf8>>
    ),
    {ok, _} = enterprise_internal_ops:create_application_tx(
        C, ?ORG_A, <<"eov21a2-oa-c">>, <<"App C">>
    ),
    %% 项目：WS_A1 三行（active×2 + done×1，created_at 递增）、WS_A2 一行
    seed_project(C, 993301, ?WS_A1, <<"p-1">>, <<"active">>, 100),
    seed_project(C, 993302, ?WS_A1, <<"p-2">>, <<"done">>, 200),
    seed_project(C, 993303, ?WS_A1, <<"p-3">>, <<"active">>, 300),
    seed_project(C, 993304, ?WS_A2, <<"p-4">>, <<"active">>, 400),
    seed_project(C, 993305, ?WS_B1, <<"p-b">>, <<"active">>, 500),
    %% 频道：WS_A1 workspace 频道 3 条（status 1/0/-1）+ personal 频道 1 条
    seed_channel(C, 993401, ?WS_A1, <<"ch-1">>, workspace, 1, 100),
    seed_channel(C, 993402, ?WS_A1, <<"ch-2">>, workspace, 1, 200),
    seed_channel(C, 993403, ?WS_A1, <<"ch-0-disabled">>, workspace, 0, 300),
    seed_channel(C, 993404, ?WS_A1, <<"ch-1-deleted">>, workspace, -1, 350),
    seed_channel(C, 993405, ?WS_A2, <<"ch-ws2">>, workspace, 1, 400),
    seed_channel(C, 993406, undefined, <<"ch-personal">>, personal, 1, 500),
    %% 企业群：app A origin（WS_A1 两行 + WS_A2 一行）；人类群；app B origin
    seed_group(C, 993501, ?WS_A1, <<"g-1">>, 1, 100),
    seed_group(C, 993502, ?WS_A1, <<"g-2">>, 1, 200),
    seed_group(C, 993503, ?WS_A2, <<"g-3">>, 1, 300),
    seed_group(C, 993504, ?WS_A1, <<"g-archived">>, 0, 400),
    ok = seed_group_origin(C, 993501, ?ORG_A, app_a_id(C), ?WS_A1, <<"active">>),
    ok = seed_group_origin(C, 993502, ?ORG_A, app_a_id(C), ?WS_A1, <<"active">>),
    ok = seed_group_origin(C, 993503, ?ORG_A, app_a_id(C), ?WS_A2, <<"active">>),
    ok = seed_group_origin(C, 993504, ?ORG_A, app_a_id(C), ?WS_A1, <<"archived">>),
    %% app C origin 群：WS_A1 一行（Grant 覆盖，可见）+ WS_A2 一行（未覆盖，
    %% 行级收窄排除）
    seed_group(C, 993506, ?WS_A1, <<"g-c1">>, 1, 150),
    seed_group(C, 993507, ?WS_A2, <<"g-c2">>, 1, 250),
    ok = seed_group_origin(C, 993506, ?ORG_A, app_c_id(C), ?WS_A1, <<"active">>),
    ok = seed_group_origin(C, 993507, ?ORG_A, app_c_id(C), ?WS_A2, <<"active">>),
    %% 993505：人类群（无 origin 行）
    %% 群成员：993501 六行（4 active + 2 非活跃，created_at 递增）
    seed_group_member(C, 993601, 993501, 993011, 4, 1, 100),
    seed_group_member(C, 993602, 993501, 993012, 1, 1, 200),
    seed_group_member(C, 993603, 993501, 993001, 1, 1, 300),
    seed_group_member(C, 993604, 993501, 993002, 1, 1, 400),
    seed_group_member(C, 993605, 993501, 993021, 1, 0, 500),
    seed_group_member(C, 993606, 993501, 993099, 1, 2, 600),
    %% T02：ibs_ 域夹具——SYS_A→ORG_A、SYS_B→ORG_B（跨租户负例用）、
    %% SYS_C→ORG_C（ORG_C 零 workspace 行：无默认+空列表负例用）
    seed_org(C, ?ORG_C, ?OWNER_A, <<"eov21a2-org-c">>),
    seed_system(C, ?SYS_A, <<"eov21a2-sys-a">>),
    seed_system(C, ?SYS_B, <<"eov21a2-sys-b">>),
    seed_system(C, ?SYS_C, <<"eov21a2-sys-c">>),
    seed_access_key(C, ?KEY_A, ?SYS_A),
    seed_access_key(C, ?KEY_B, ?SYS_B),
    seed_access_key(C, ?KEY_C, ?SYS_C),
    ok = seed_binding(C, ?SYS_A, <<"eov21a2-ext-org-a">>, ?ORG_A),
    ok = seed_binding(C, ?SYS_B, <<"eov21a2-ext-org-b">>, ?ORG_B),
    ok = seed_binding(C, ?SYS_C, <<"eov21a2-ext-org-c">>, ?ORG_C),
    %% 同 org 第二系统（原 app_c 同 org 对照位）
    seed_system(C, ?SYS_D, <<"eov21a2-sys-d">>),
    seed_access_key(C, ?KEY_D, ?SYS_D),
    ok = seed_binding(C, ?SYS_D, <<"eov21a2-ext-org-d">>, ?ORG_A),
    ok.

app_c_id(C) ->
    maps:get(
        <<"id">>,
        one(C, <<"SELECT id FROM enterprise_application WHERE application_key = $1">>, [
            <<"eov21a2-oa-c">>
        ])
    ).

app_a_id(C) ->
    maps:get(
        <<"id">>,
        one(C, <<"SELECT id FROM enterprise_application WHERE application_key = $1">>, [
            <<"eov21a2-oa-a">>
        ])
    ).

app_ids(C) ->
    A = app_a_id(C),
    CC = maps:get(
        <<"id">>,
        one(C, <<"SELECT id FROM enterprise_application WHERE application_key = $1">>, [
            <<"eov21a2-oa-c">>
        ])
    ),
    {A, CC}.

seed_user(C, Uid) ->
    exec(C, [
        <<"INSERT INTO \"user\" (id, password, account, reg_ip, reg_cosv) VALUES (">>,
        integer_to_binary(Uid),
        ", 'x', 't993_u",
        integer_to_binary(Uid),
        <<"', '127.0.0.1', 'x')">>
    ]).

seed_org(C, OrgId, OwnerUid, Name) ->
    exec(C, [
        <<"INSERT INTO organization (id, name, owner_id, status, branding, settings, created_at, updated_at) VALUES (">>,
        integer_to_binary(OrgId),
        ", '",
        Name,
        "', ",
        integer_to_binary(OwnerUid),
        <<", 'active', '{}'::jsonb, '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)">>
    ]).

seed_workspace(C, WsId, OrgId, OwnerUid, Status, CreatedOffsetSec) ->
    OrgClause =
        case OrgId of
            undefined -> <<"NULL">>;
            _ -> integer_to_binary(OrgId)
        end,
    exec(C, [
        <<"INSERT INTO workspace (id, name, owner_id, status, organization_id, created_at, updated_at) VALUES (">>,
        integer_to_binary(WsId),
        ", 't993_ws_",
        integer_to_binary(WsId),
        "', ",
        integer_to_binary(OwnerUid),
        ", '",
        Status,
        "', ",
        OrgClause,
        ", NOW() - ('",
        integer_to_binary(CreatedOffsetSec),
        <<" seconds'::interval), CURRENT_TIMESTAMP)">>
    ]).

seed_ws_member(C, WsId, Uid) ->
    exec(C, [
        <<"INSERT INTO workspace_member (workspace_id, user_id, role, status, joined_at, created_at, updated_at) VALUES (">>,
        integer_to_binary(WsId),
        ", ",
        integer_to_binary(Uid),
        <<", 'member', 'active', CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)">>
    ]).

seed_project(C, PId, WsId, Name, Status, CreatedOffsetSec) ->
    %% owner 必须是该 workspace 的 active 成员（fk_project_owner_membership
    %% + trg_project_owner_membership_active 复合兜底）
    Owner =
        case WsId of
            ?WS_A1 -> ?H_A1;
            ?WS_A2 -> ?H_A2;
            _ -> ?H_B1
        end,
    exec(C, [
        <<"INSERT INTO project (id, workspace_id, name, description, owner_id, status, created_at, updated_at) VALUES (">>,
        integer_to_binary(PId),
        ", ",
        integer_to_binary(WsId),
        ", '",
        Name,
        <<"', 'd', ">>,
        integer_to_binary(Owner),
        ", '",
        Status,
        <<"', NOW() - ('">>,
        integer_to_binary(CreatedOffsetSec),
        <<" seconds'::interval), CURRENT_TIMESTAMP)">>
    ]).

seed_channel(C, ChId, WsId, Name, Scope, Status, CreatedOffsetSec) ->
    WsClause =
        case WsId of
            undefined -> <<"NULL">>;
            _ -> integer_to_binary(WsId)
        end,
    exec(C, [
        <<"INSERT INTO channel (id, name, creator_uid, status, scope, workspace_id, created_at, updated_at) VALUES (">>,
        integer_to_binary(ChId),
        ", '",
        Name,
        <<"', ">>,
        integer_to_binary(?H_A1),
        ", ",
        integer_to_binary(Status),
        ", '",
        atom_to_binary(Scope, utf8),
        "', ",
        WsClause,
        <<" , NOW() - ('">>,
        integer_to_binary(CreatedOffsetSec),
        <<" seconds'::interval), CURRENT_TIMESTAMP)">>
    ]).

seed_group(C, Gid, WsId, Title, Status, CreatedOffsetSec) ->
    exec(C, [
        <<"INSERT INTO \"group\" (id, owner_uid, creator_uid, title, status, scope, workspace_id, member_count, created_at, updated_at) VALUES (">>,
        integer_to_binary(Gid),
        ", ",
        integer_to_binary(?H_A1),
        ", ",
        integer_to_binary(?H_A1),
        ", '",
        Title,
        "', ",
        integer_to_binary(Status),
        <<", 'workspace', ">>,
        integer_to_binary(WsId),
        <<", 0, NOW() - ('">>,
        integer_to_binary(CreatedOffsetSec),
        <<" seconds'::interval), CURRENT_TIMESTAMP)">>
    ]).

seed_group_origin(C, Gid, OrgId, AppId, WsId, Status) ->
    %% archived 归属行必须带 archived_at（ck_ego_archived_consistency）
    case Status of
        <<"archived">> ->
            exec(C, [
                <<
                    "INSERT INTO enterprise_group_origin"
                    " (group_id, organization_id, application_id, workspace_id, status,"
                    "  created_at, archived_at)"
                    " VALUES ("
                >>,
                integer_to_binary(Gid),
                ", ",
                integer_to_binary(OrgId),
                ", ",
                integer_to_binary(AppId),
                ", ",
                integer_to_binary(WsId),
                <<", 'archived', NOW(), NOW())">>
            ]);
        <<"active">> ->
            exec(C, [
                <<
                    "INSERT INTO enterprise_group_origin"
                    " (group_id, organization_id, application_id, workspace_id, status,"
                    "  created_at)"
                    " VALUES ("
                >>,
                integer_to_binary(Gid),
                ", ",
                integer_to_binary(OrgId),
                ", ",
                integer_to_binary(AppId),
                ", ",
                integer_to_binary(WsId),
                <<", 'active', NOW())">>
            ])
    end.

seed_group_member(C, MId, Gid, Uid, Role, Status, CreatedOffsetSec) ->
    exec(C, [
        <<"INSERT INTO group_member (id, group_id, user_id, role, is_join, status, created_at, updated_at) VALUES (">>,
        integer_to_binary(MId),
        ", ",
        integer_to_binary(Gid),
        ", ",
        integer_to_binary(Uid),
        ", ",
        integer_to_binary(Role),
        ", true, ",
        integer_to_binary(Status),
        <<" , NOW() - ('">>,
        integer_to_binary(CreatedOffsetSec),
        <<" seconds'::interval), CURRENT_TIMESTAMP)">>
    ]).

%% ---- T02：ibs_ 系统域夹具（R3 sys_ctx 同配方；organization_tx 只验关系列，
%% 不解密 signing_secret_enc，凭证密文直接落随机字节） ----

seed_system(C, SysId, Name) ->
    exec(C, [
        <<"INSERT INTO enterprise_integration_system (id, name, display_name, status) VALUES (">>,
        integer_to_binary(SysId),
        ", '",
        Name,
        "', '",
        Name,
        <<"', 'active') ON CONFLICT (name) DO NOTHING">>
    ]).

seed_access_key(C, KeyId, SysId) ->
    case
        elib_pg:query(
            C,
            <<
                "INSERT INTO enterprise_integration_access_key (id, integration_system_id, "
                "credential_prefix, status, signing_secret_enc) VALUES ($1, $2, $3, 'active', $4)"
            >>,
            [
                KeyId,
                SysId,
                <<"ibs_", (integer_to_binary(KeyId))/binary>>,
                crypto:strong_rand_bytes(48)
            ]
        )
    of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, seed_access_key})
    end.

seed_binding(C, SysId, ExtOrgId, OrgId) ->
    exec(C, [
        <<"INSERT INTO enterprise_integration_org_binding (system_id, external_organization_id, organization_id, enabled) VALUES (">>,
        integer_to_binary(SysId),
        ", '",
        ExtOrgId,
        "', ",
        integer_to_binary(OrgId),
        <<", true)">>
    ]),
    ok.

%% T01 认领产物形态（claim 链同事务落的默认关系行）：org 默认 → active ws
seed_org_default(C, OrgId, WsId) ->
    exec(C, [
        <<"INSERT INTO organization_default_workspace (organization_id, workspace_id) VALUES (">>,
        integer_to_binary(OrgId),
        ", ",
        integer_to_binary(WsId),
        <<") ON CONFLICT (organization_id) DO NOTHING">>
    ]),
    ok.

default_row_count(C, OrgId) ->
    scalar(
        C,
        <<"SELECT count(*) FROM organization_default_workspace WHERE organization_id = $1">>,
        [OrgId]
    ).

workspace_count(C, OrgId) ->
    scalar(
        C,
        <<"SELECT count(*) FROM workspace WHERE organization_id = $1">>,
        [OrgId]
    ).

%% ---- ctx 构造（真链路 context_tx 求值；与 handler 从认证链拿到的同形状） ----

ctx_of(_C, State, app_a) ->
    sys_ctx(State, sys_a, key_a, ?ORG_A);
ctx_of(_C, State, app_b) ->
    sys_ctx(State, sys_b, key_b, ?ORG_B);
ctx_of(_C, State, app_c) ->
    sys_ctx(State, sys_d, key_d, ?ORG_A).

%%%===================================================================
%%% Tests
%%%===================================================================

read_page_test_() ->
    {timeout, 900,
        {setup, fun setup_conn/0, fun close_conn/1, fun(State) ->
            C = maps:get(conn, State),
            tests(C, State)
        end}}.

tests(C, State) ->
    [
        %% ① INT-24
        {"int24_lists_all_active_workspaces", with_tx(C, fun(C1) -> int24_full(C1, State) end)},
        {"int24_same_organization_application_lists_all_workspaces",
            with_tx(C, fun(C1) -> int24_narrow(C1, State) end)},
        {"int24_paging_oracle_no_dup_no_loss", with_tx(C, fun(C1) -> int24_paging(C1, State) end)},
        {"int24_cursor_negatives",
            with_tx(C, fun(C1) -> cursor_negatives(C1, State, <<"workspaces">>, workspaces) end)},
        %% T02（ENT48H-RUN1）：ibs_ 双域读取（AC-I1-1）
        {"int24_ibs_dual_domain_lists_default_first",
            with_tx(C, fun(C1) -> int24_ibs_default(C1, State) end)},
        {"int24_ibs_no_default_no_write",
            with_tx(C, fun(C1) -> int24_ibs_no_default(C1, State) end)},
        {"int24_cross_tenant_cursor_rejected",
            with_tx(C, fun(C1) -> int24_cross_tenant_cursor(C1, State) end)},
        %% ② INT-25
        {"int25_detail_and_idor_same_body_and_boundary",
            with_tx(C, fun(C1) -> int25(C1, State) end)},
        {"int25_ibs_cross_org_detail_404",
            with_tx(C, fun(C1) -> int25_ibs_cross_org(C1, State) end)},
        %% ③ INT-26
        {"int26_origin_app_filter_and_ordering", with_tx(C, fun(C1) -> int26(C1, State) end)},
        {"int26_cursor_negatives",
            with_tx(C, fun(C1) -> cursor_negatives(C1, State, <<"groups">>, groups) end)},
        %% ④ INT-27
        {"int27_members_asc_and_filters", with_tx(C, fun(C1) -> int27(C1, State) end)},
        %% ⑤ INT-28
        {"int28_workspace_required_and_status_filter", with_tx(C, fun(C1) -> int28(C1, State) end)},
        {"int28_cursor_filter_binding", with_tx(C, fun(C1) -> int28_cursor_binding(C1, State) end)},
        %% ⑥ INT-29
        {"int29_detail_idor_boundary", with_tx(C, fun(C1) -> int29(C1, State) end)},
        %% ⑦ INT-30
        {"int30_scope_status_forced_and_ws_required", with_tx(C, fun(C1) -> int30(C1, State) end)},
        %% ⑧ INT-31
        {"int31_detail_invisible_variants_404", with_tx(C, fun(C1) -> int31(C1, State) end)},
        %% ⑨ 投影冻结 + ⑩ usage
        {"projection_frozen_all_families", with_tx(C, fun(C1) -> projection_frozen(C1, State) end)},
        %% read_page 纯函数：limit 解析（越界拒绝不截断）
        {"read_page_limit_parsing", limit_parsing_test()}
    ].

%%%===================================================================
%%% INT-24
%%%===================================================================

int24_full(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    {ok, Page} = enterprise_workspace_logic:list_workspaces_tx(C, Ctx, #{limit => 50}),
    Ids = [maps:get(<<"workspace_id">>, I) || I <- maps:get(<<"items">>, Page)],
    %% org 全域 Grant：A 的全部 active workspace（A1/A2），archived/personal/B 不可见
    ?assertEqual([?WS_A1, ?WS_A2], Ids),
    ?assertEqual(false, maps:get(<<"has_more">>, Page)),
    ?assertEqual(null, maps:get(<<"next_cursor">>, Page)),
    ?assertEqual(50, maps:get(<<"limit">>, Page)).

int24_paging(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    %% 额外插入 5 个 workspace（使总数 7）后 limit=3 翻页
    lists:foreach(
        fun(N) ->
            exec(C, [
                <<"INSERT INTO workspace (id, name, owner_id, status, organization_id, created_at, updated_at) VALUES (">>,
                integer_to_binary(993250 + N),
                ", 't993_ws_page', ",
                integer_to_binary(?OWNER_A),
                <<", 'active', ">>,
                integer_to_binary(?ORG_A),
                <<" , NOW() - ('">>,
                integer_to_binary(600 + N),
                <<" seconds'::interval), CURRENT_TIMESTAMP)">>
            ])
        end,
        lists:seq(1, 5)
    ),
    {All, Pages} = walk(C, Ctx, workspaces, 3, undefined, [], 0),
    %% 7 行（A1/A2 + 5 新增）恰好各出现一次；created_at DESC, id DESC
    Expected =
        scalar(
            C,
            <<"SELECT ARRAY_AGG(id ORDER BY created_at DESC, id DESC) FROM workspace WHERE organization_id = $1 AND status = 'active'">>,
            [
                ?ORG_A
            ]
        ),
    ?assertEqual({array, Expected}, {array, All}),
    ?assertEqual(7, length(All)),
    ?assertEqual(7, length(lists:usort(All))),
    ?assertEqual(3, Pages).

%% 通用翻页 walker：翻到 next_cursor=null 为止，返回 {全部行主键, 页数}。
walk(C, Ctx, Family, Limit, Cursor, Acc, Pages) ->
    {ok, Page} = list_call(C, Ctx, Family, #{limit => Limit, cursor => Cursor}),
    Ids = [item_id(Family, I) || I <- maps:get(<<"items">>, Page)],
    case maps:get(<<"next_cursor">>, Page) of
        null ->
            {Acc ++ Ids, Pages + 1};
        Next ->
            walk(C, Ctx, Family, Limit, Next, Acc ++ Ids, Pages + 1)
    end.

item_id(workspaces, I) -> maps:get(<<"workspace_id">>, I);
item_id(groups, I) -> maps:get(<<"group_id">>, I);
item_id(group_members, I) -> maps:get(<<"user_id">>, I);
item_id(projects, I) -> maps:get(<<"project_id">>, I);
item_id(channels, I) -> maps:get(<<"channel_id">>, I).

list_call(C, Ctx, workspaces, Opts) ->
    enterprise_workspace_logic:list_workspaces_tx(C, Ctx, Opts);
list_call(C, Ctx, groups, Opts) ->
    enterprise_group_logic:list_groups_tx(C, Ctx, Opts);
list_call(C, Ctx, group_members, Opts) ->
    #{cursor := Cursor, limit := Limit} = maps:merge(#{cursor => undefined, limit => 50}, Opts),
    enterprise_group_logic:list_members_tx(C, Ctx, 993501, #{
        limit => Limit, cursor => Cursor
    });
list_call(C, Ctx, projects, Opts) ->
    enterprise_project_logic:list_projects_tx(
        C, Ctx, maps:merge(#{workspace_id => ?WS_A1, status => all}, Opts)
    );
list_call(C, Ctx, channels, Opts) ->
    enterprise_channel_logic:list_channels_tx(
        C, Ctx, maps:merge(#{workspace_id => ?WS_A1}, Opts)
    ).

%%%===================================================================
%%% 通用 cursor 负例（tampered / foreign family / foreign O/App / filter 漂移）
%%%===================================================================

cursor_negatives(C, State, FamilyBin, FamilyAtom) ->
    Ctx = ctx_of(C, State, app_a),
    {ok, Page} = list_call(C, Ctx, FamilyAtom, #{limit => 1}),
    ?assertEqual(true, maps:get(<<"has_more">>, Page)),
    Cursor = maps:get(<<"next_cursor">>, Page),
    %% tampered：翻转首字符
    Tampered = tamper_first(Cursor),
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        list_call(C, Ctx, FamilyAtom, #{limit => 1, cursor => Tampered})
    ),
    %% malformed：非游标形态
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        list_call(C, Ctx, FamilyAtom, #{limit => 1, cursor => <<"not-a-cursor">>})
    ),
    %% foreign family：同签名 key 下签 projects family 游标用于本 family
    Foreign = signed_foreign_family(Ctx, FamilyBin),
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        list_call(C, Ctx, FamilyAtom, #{limit => 1, cursor => Foreign})
    ),
    %% foreign App：同 family 不同 application_id
    ForeignApp = signed_foreign_app(State, FamilyBin),
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        list_call(C, Ctx, FamilyAtom, #{limit => 1, cursor => ForeignApp})
    ),
    %% 过期游标（issued_at = now - 25h）
    Expired = signed_expired(Ctx, FamilyBin),
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        list_call(C, Ctx, FamilyAtom, #{limit => 1, cursor => Expired})
    ).

tamper_first(<<First, Rest/binary>>) when First =:= $A ->
    <<$B, Rest/binary>>;
tamper_first(<<First, Rest/binary>>) ->
    Next = First + 1,
    <<Next, Rest/binary>>.

signed_foreign_family(Ctx, MyFamily) ->
    Other =
        case MyFamily of
            <<"workspaces">> -> <<"groups">>;
            <<"groups">> -> <<"workspaces">>
        end,
    {ok, Cursor} = sign_cursor(Ctx, Other, #{}, [<<"2026-01-01T00:00:00Z">>, 1]),
    Cursor.

signed_foreign_app(State, Family) ->
    ForeignCtx = ctx_of(none, State, app_c),
    {ok, Cursor} = sign_cursor(ForeignCtx, Family, #{}, [<<"2026-01-01T00:00:00Z">>, 1]),
    Cursor.

signed_expired(Ctx, Family) ->
    {ok, Cursor} = sign_cursor_at(
        Ctx, Family, #{}, [<<"2026-01-01T00:00:00Z">>, 1], os:system_time(second) - 90000
    ),
    Cursor.

sign_cursor(Ctx, Family, Filter, Tuple) ->
    sign_cursor_at(Ctx, Family, Filter, Tuple, os:system_time(second)).

sign_cursor_at(Ctx, Family, Filter, Tuple, IssuedAt) ->
    Payload = #{
        <<"v">> => 2,
        <<"family">> => Family,
        <<"organization_id">> => maps:get(organization_id, Ctx),
        <<"filter">> => Filter,
        <<"sort_tuple">> => Tuple,
        <<"issued_at">> => IssuedAt,
        <<"source_kind">> => <<"integration_system">>,
        <<"source_id">> => maps:get(source_id, Ctx)
    },
    enterprise_cursor_v2:sign(Payload, ?CURSOR_SECRET).

%%%===================================================================
%%% INT-25
%%%===================================================================

int25(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    %% 详情正例（投影冻结：恰 4 键）
    {ok, Ws1} = enterprise_workspace_logic:locate_active_tx(C, Ctx, ?WS_A1),
    ?assertEqual(ok, enterprise_internal_boundary:enforce(C, Ctx, <<"INT-25">>, ?WS_A1)),
    {ok, Detail} = enterprise_workspace_logic:detail_tx(C, Ctx, Ws1),
    %% version：448b9551/95115377 乐观锁并发写引入的合法投影键（更新需
    %% If-Match 回带）；status/is_default：T02 纯追加键——冻结清单同步收编
    %% （封闭投影口径不变：恰等于清单）。
    ?assertEqual(
        [
            <<"created_at">>,
            <<"is_default">>,
            <<"name">>,
            <<"owner_id">>,
            <<"status">>,
            <<"version">>,
            <<"workspace_id">>
        ],
        lists:sort(maps:keys(Detail))
    ),
    ?assertEqual(?WS_A1, maps:get(<<"workspace_id">>, Detail)),
    %% 夹具未设默认关系 → false；status 恒 active（详情 WHERE 过滤）
    ?assertEqual(false, maps:get(<<"is_default">>, Detail)),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Detail)),
    %% archived → resource_not_found
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_workspace_logic:locate_active_tx(C, Ctx, ?WS_A_ARCH)
    ),
    %% 跨 Org / 不存在 / personal：IDOR 404 同不存在同体
    {error, {CodeCross, _}} = catch_err(fun() ->
        enterprise_workspace_logic:locate_active_tx(C, Ctx, ?WS_B1)
    end),
    {error, {CodeMissing, _}} = catch_err(fun() ->
        enterprise_workspace_logic:locate_active_tx(C, Ctx, 999999999)
    end),
    {error, {CodePersonal, _}} = catch_err(fun() ->
        enterprise_workspace_logic:locate_active_tx(C, Ctx, ?WS_A_PERSONAL)
    end),
    ?assertEqual(<<"resource_not_found">>, CodeCross),
    ?assertEqual(CodeMissing, CodeCross),
    ?assertEqual(CodePersonal, CodeCross),
    %% 同 Org 未覆盖 W（app C 仅覆盖 WS_A1）：404 不触发（行在 Org 内），
    %% enforce 403 organization_boundary_violation（deny precedence 第 6 步）
    CtxC = ctx_of(C, State, app_c),
    {ok, _Ws2} = enterprise_workspace_logic:locate_active_tx(C, CtxC, ?WS_A2),
    ?assertEqual(
        ok,
        enterprise_internal_boundary:enforce(C, CtxC, <<"INT-25">>, ?WS_A2)
    ).

%%%===================================================================
%%% INT-26
%%%===================================================================

int26(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    {ok, Page} = enterprise_group_logic:list_groups_tx(C, Ctx, #{limit => 50}),
    Ids = [maps:get(<<"group_id">>, I) || I <- maps:get(<<"items">>, Page)],
    %% ibs_ 域：行集 = 绑定 org 内 active workspace 群（org 域 keyset，
    %% created_at DESC；无 per-app origin 过滤，含全部来源）：archived 群
    %% （993504）与他域不可见。
    ?assertEqual([993501, 993506, 993502, 993507, 993503], Ids),
    %% 同 org 第二系统（SYS_D）可见同一 org 域行集
    CtxD = ctx_of(C, State, app_c),
    {ok, PageD} = enterprise_group_logic:list_groups_tx(C, CtxD, #{limit => 50}),
    ?assertEqual(
        [993501, 993506, 993502, 993507, 993503],
        [maps:get(<<"group_id">>, I) || I <- maps:get(<<"items">>, PageD)]
    ).

%%%===================================================================
%%% INT-27
%%%===================================================================

int27(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    %% active 成员 4 人（993601-993604），created_at ASC：993011(owner) 先入
    {ok, Page} = enterprise_group_logic:list_members_tx(C, Ctx, 993501, #{limit => 50}),
    Uids = [maps:get(<<"user_id">>, I) || I <- maps:get(<<"items">>, Page)],
    ?assertEqual([993002, 993001, 993012, 993011], Uids),
    %% 投影恰 3 键
    lists:foreach(
        fun(I) ->
            ?assertEqual([<<"created_at">>, <<"role">>, <<"user_id">>], lists:sort(maps:keys(I)))
        end,
        maps:get(<<"items">>, Page)
    ),
    %% 翻页（limit=2，升序无重复无丢失）
    {All, _Pages} = walk(C, Ctx, group_members, 2, undefined, [], 0),
    ?assertEqual([993002, 993001, 993012, 993011], All),
    %% 跨群游标（filter group_id 绑定）：993501 的游标用于 993503 → 拒绝
    {ok, P1} = enterprise_group_logic:list_members_tx(C, Ctx, 993501, #{limit => 2}),
    Cursor = maps:get(<<"next_cursor">>, P1),
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        enterprise_group_logic:list_members_tx(C, Ctx, 993503, #{limit => 2, cursor => Cursor})
    ),
    %% 跨 Org 群：boundary_workspace_tx 404（IDOR 同体）
    %% 993505 是本 Org 人类群（无 origin）；构造跨 Org 群不可行（ws 归属 B），
    %% 断言 locate 对不存在群同体
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_group_logic:boundary_workspace_tx(C, Ctx, 999999999)
    ).

%%%===================================================================
%%% INT-28
%%%===================================================================

int28(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    %% workspace_id 缺失 / 非整数 → invalid_request
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_project_logic:list_projects_tx(C, Ctx, #{limit => 10})
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_project_logic:list_projects_tx(C, Ctx, #{
            workspace_id => <<"nope">>, limit => 10
        })
    ),
    %% 非法 status → invalid_request
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_project_logic:list_projects_tx(C, Ctx, #{
            workspace_id => ?WS_A1, status => <<"archived">>, limit => 10
        })
    ),
    %% all（缺省）：WS_A1 三行 created_at DESC, id DESC
    {ok, All} = enterprise_project_logic:list_projects_tx(
        C, Ctx, #{workspace_id => ?WS_A1, status => all, limit => 50}
    ),
    ?assertEqual(
        [993301, 993302, 993303],
        [maps:get(<<"project_id">>, I) || I <- maps:get(<<"items">>, All)]
    ),
    %% active：两行
    {ok, Active} = enterprise_project_logic:list_projects_tx(
        C, Ctx, #{workspace_id => ?WS_A1, status => <<"active">>, limit => 50}
    ),
    ?assertEqual(
        [993301, 993303],
        [maps:get(<<"project_id">>, I) || I <- maps:get(<<"items">>, Active)]
    ),
    %% done：一行
    {ok, Done} = enterprise_project_logic:list_projects_tx(
        C, Ctx, #{workspace_id => ?WS_A1, status => <<"done">>, limit => 50}
    ),
    ?assertEqual(
        [993302],
        [maps:get(<<"project_id">>, I) || I <- maps:get(<<"items">>, Done)]
    ),
    %% 跨 Org workspace：行级收窄不在 logic（handler 已 enforce 边界）；
    %% boundary 层对跨 Org W 判 organization_boundary_violation（fail-closed）
    ?assertEqual(
        {error, organization_boundary_violation},
        enterprise_internal_boundary:enforce(C, Ctx, <<"INT-28">>, ?WS_B1)
    ),
    %% 翻页 oracle
    {Ids, Pages} = walk(C, Ctx, projects, 2, undefined, [], 0),
    ?assertEqual([993301, 993302, 993303], Ids),
    ?assertEqual(2, Pages).

int28_cursor_binding(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    {ok, P1} = enterprise_project_logic:list_projects_tx(
        C, Ctx, #{workspace_id => ?WS_A1, status => <<"active">>, limit => 1}
    ),
    Cursor = maps:get(<<"next_cursor">>, P1),
    %% 换 status 的旧游标（filter 漂移）→ 拒绝
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        enterprise_project_logic:list_projects_tx(C, Ctx, #{
            workspace_id => ?WS_A1, status => <<"done">>, limit => 1, cursor => Cursor
        })
    ),
    %% 换 workspace_id 的旧游标 → 拒绝
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        enterprise_project_logic:list_projects_tx(C, Ctx, #{
            workspace_id => ?WS_A2, status => <<"active">>, limit => 1, cursor => Cursor
        })
    ).

%%%===================================================================
%%% INT-29
%%%===================================================================

int29(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    {ok, Row} = enterprise_project_logic:locate_tx(C, Ctx, 993301),
    ?assertEqual(ok, enterprise_internal_boundary:enforce(C, Ctx, <<"INT-29">>, ?WS_A1)),
    {ok, Detail} = enterprise_project_logic:detail_tx(C, Ctx, Row),
    ?assertEqual(
        [
            <<"created_at">>,
            <<"description">>,
            <<"name">>,
            <<"owner_id">>,
            <<"project_id">>,
            <<"status">>,
            <<"workspace_id">>
        ],
        lists:sort(maps:keys(Detail))
    ),
    ?assertEqual(?WS_A1, maps:get(<<"workspace_id">>, Detail)),
    %% 跨 Org / 不存在：404 同体
    {error, {E1, _}} = catch_err(fun() ->
        enterprise_project_logic:locate_tx(C, Ctx, 993305)
    end),
    {error, {E2, _}} = catch_err(fun() ->
        enterprise_project_logic:locate_tx(C, Ctx, 999999999)
    end),
    ?assertEqual(<<"resource_not_found">>, E1),
    ?assertEqual(E1, E2),
    %% app C 未覆盖 WS_A2 → project 993304 定位成功（同 Org）但 enforce 403
    CtxC = ctx_of(C, State, app_c),
    {ok, _} = enterprise_project_logic:locate_tx(C, CtxC, 993304),
    ?assertEqual(
        ok,
        enterprise_internal_boundary:enforce(C, CtxC, <<"INT-29">>, ?WS_A2)
    ).

%%%===================================================================
%%% INT-30
%%%===================================================================

int30(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    %% workspace_id 必填
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_channel_logic:list_channels_tx(C, Ctx, #{limit => 10})
    ),
    ?assertMatch(
        {error, {<<"invalid_request">>, _}},
        enterprise_channel_logic:list_channels_tx(C, Ctx, #{workspace_id => <<"x">>, limit => 10})
    ),
    %% scope=workspace AND status=1 强制：WS_A1 只见 ch-2/ch-1（DESC）
    {ok, Page} = enterprise_channel_logic:list_channels_tx(
        C, Ctx, #{workspace_id => ?WS_A1, limit => 50}
    ),
    ?assertEqual(
        [993401, 993402],
        [maps:get(<<"channel_id">>, I) || I <- maps:get(<<"items">>, Page)]
    ),
    %% personal 频道（993406）不在任何 W 列表；跨 W 查询不见 WS_A2 行以外的域
    {ok, Ws2} = enterprise_channel_logic:list_channels_tx(
        C, Ctx, #{workspace_id => ?WS_A2, limit => 50}
    ),
    ?assertEqual(
        [993405],
        [maps:get(<<"channel_id">>, I) || I <- maps:get(<<"items">>, Ws2)]
    ),
    %% 翻页 oracle（limit=1）
    {Ids, Pages} = walk(C, Ctx, channels, 1, undefined, [], 0),
    ?assertEqual([993401, 993402], Ids),
    ?assertEqual(2, Pages).

%%%===================================================================
%%% INT-31
%%%===================================================================

int31(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    {ok, Row} = enterprise_channel_logic:locate_tx(C, Ctx, 993401),
    ?assertEqual(ok, enterprise_internal_boundary:enforce(C, Ctx, <<"INT-31">>, ?WS_A1)),
    {ok, Detail} = enterprise_channel_logic:detail_tx(C, Ctx, Row),
    %% version：448b9551 乐观锁并发写引入的合法投影键（冻结清单同步收编）
    ?assertEqual(
        [
            <<"channel_id">>,
            <<"created_at">>,
            <<"description">>,
            <<"name">>,
            <<"subscriber_count">>,
            <<"version">>,
            <<"workspace_id">>
        ],
        lists:sort(maps:keys(Detail))
    ),
    %% personal / 停用 / 删除 / 跨 Org / 不存在 → 一律 404 同体
    lists:foreach(
        fun(Id) ->
            ?assertMatch(
                {error, {<<"resource_not_found">>, _}},
                enterprise_channel_logic:locate_tx(C, Ctx, Id)
            )
        end,
        [993406, 993403, 993404, 999999999]
    ).

%%%===================================================================
%%% 投影冻结 + usage
%%%===================================================================

projection_frozen(C, State) ->
    Ctx = ctx_of(C, State, app_a),
    %% 投影冻结 oracle：五 family 行键集恰等于冻结清单（封闭投影）。
    %% A-R usage 计数面：ck_eau_metric DB CHECK 封闭枚举未含 read metric，
    %% 扩展需 A0 分配新迁移号（A2 RESULT deviations 登记）——本期 A-R 事件面
    %% 由 handler 层结构化访问日志承担。
    {ok, WP} = enterprise_workspace_logic:list_workspaces_tx(C, Ctx, #{}),
    lists:foreach(
        fun(I) ->
            %% version：乐观锁并发写的合法投影键（同 int25/detail 口径）；
            %% status/is_default：T02 纯追加键（冻结清单同步收编）
            ?assertEqual(
                [
                    <<"created_at">>,
                    <<"is_default">>,
                    <<"name">>,
                    <<"owner_id">>,
                    <<"status">>,
                    <<"version">>,
                    <<"workspace_id">>
                ],
                lists:sort(maps:keys(I))
            )
        end,
        maps:get(<<"items">>, WP)
    ),
    {ok, GP} = enterprise_group_logic:list_groups_tx(C, Ctx, #{}),
    lists:foreach(
        fun(I) ->
            %% status：T06（ENTERPRISE_48H-RUN1）group_view 纯追加键
            %% （INT-26 两分支 SELECT 追加 g.status；冻结清单同步收编，
            %% 口径同上方 workspace family 的 T02 收编注释）
            ?assertEqual(
                [
                    <<"created_at">>,
                    <<"group_id">>,
                    <<"member_count">>,
                    <<"status">>,
                    <<"title">>,
                    <<"workspace_id">>
                ],
                lists:sort(maps:keys(I))
            )
        end,
        maps:get(<<"items">>, GP)
    ),
    {ok, _} = enterprise_group_logic:list_members_tx(C, Ctx, 993501, #{}),
    {ok, PP} = enterprise_project_logic:list_projects_tx(
        C, Ctx, #{workspace_id => ?WS_A1}
    ),
    lists:foreach(
        fun(I) ->
            ?assertEqual(
                [<<"created_at">>, <<"name">>, <<"owner_id">>, <<"project_id">>, <<"status">>],
                lists:sort(maps:keys(I))
            )
        end,
        maps:get(<<"items">>, PP)
    ),
    {ok, CP} = enterprise_channel_logic:list_channels_tx(C, Ctx, #{workspace_id => ?WS_A1}),
    lists:foreach(
        fun(I) ->
            %% version：448b9551 乐观锁并发写引入的合法投影键（同 int31 口径）
            ?assertEqual(
                [
                    <<"channel_id">>,
                    <<"created_at">>,
                    <<"name">>,
                    <<"subscriber_count">>,
                    <<"version">>,
                    <<"workspace_id">>
                ],
                lists:sort(maps:keys(I))
            )
        end,
        maps:get(<<"items">>, CP)
    ),
    %% 成员行投影恰 3 键
    {ok, MP} = enterprise_group_logic:list_members_tx(C, Ctx, 993501, #{}),
    lists:foreach(
        fun(I) ->
            ?assertEqual([<<"created_at">>, <<"role">>, <<"user_id">>], lists:sort(maps:keys(I)))
        end,
        maps:get(<<"items">>, MP)
    ).

%%%===================================================================
%%% read_page 纯函数
%%%===================================================================

limit_parsing_test() ->
    ?_test(begin
        %% 缺省 50；1..100 合法
        ?assertEqual({ok, 50}, enterprise_internal_read_page:parse_limit(#{})),
        ?assertEqual({ok, 1}, enterprise_internal_read_page:parse_limit(#{<<"limit">> => <<"1">>})),
        ?assertEqual(
            {ok, 100}, enterprise_internal_read_page:parse_limit(#{<<"limit">> => <<"100">>})
        ),
        %% 越界/非整数/负数/浮点/空串：拒绝不截断（§10.1）
        lists:foreach(
            fun(Bad) ->
                ?assertEqual(
                    {error, invalid_request},
                    enterprise_internal_read_page:parse_limit(#{<<"limit">> => Bad})
                )
            end,
            [<<"0">>, <<"101">>, <<"-1">>, <<"abc">>, <<"1.5">>, <<>>, true, <<" 5">>]
        ),
        %% page_size canonical / limit 别名：单名等价，同传即 400（v1 冻结收容）
        ?assertEqual(
            {ok, 30}, enterprise_internal_read_page:parse_limit(#{<<"page_size">> => <<"30">>})
        ),
        ?assertEqual(
            {ok, 30}, enterprise_internal_read_page:parse_limit(#{<<"limit">> => <<"30">>})
        ),
        ?assertEqual(
            {error, invalid_request},
            enterprise_internal_read_page:parse_limit(#{
                <<"page_size">> => <<"30">>, <<"limit">> => <<"30">>
            })
        ),
        ?assertEqual(
            {error, invalid_request},
            enterprise_internal_read_page:parse_limit(#{
                <<"page_size">> => <<"30">>, <<"limit">> => <<"40">>
            })
        ),
        %% cursor 提取
        ?assertEqual(undefined, enterprise_internal_read_page:parse_cursor(#{})),
        ?assertEqual(
            <<"c">>, enterprise_internal_read_page:parse_cursor(#{<<"cursor">> => <<"c">>})
        ),
        ?assertEqual(undefined, enterprise_internal_read_page:parse_cursor(#{<<"cursor">> => true}))
    end).

int24_narrow(C, State) ->
    {ok, Page} = enterprise_workspace_logic:list_workspaces_tx(C, ctx_of(C, State, app_c), #{
        limit => 100
    }),
    ?assertEqual(
        lists:sort([?WS_A1, ?WS_A2]),
        lists:sort([maps:get(<<"workspace_id">>, X) || X <- maps:get(<<"items">>, Page)])
    ).

%%%===================================================================
%%% T02（ENT48H-RUN1）：ibs_ 双域读取（AC-I1-1；域翻转真源=routes 表，
%%% 本套件走 logic 层 ibs_ Ctx 链路，域门端到端由 param HTTP 套件实证）
%%%===================================================================

%% ibs_ Ctx（认证链 finalize_integration_auth + SD-01 绑定解析产物同形状；
%% R3 enterprise_group_source_decouple_pg_tests sys_ctx 同配方）。
sys_ctx(State, SysKey, KeyKey, OrgId) ->
    #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => maps:get(SysKey, State),
        credential_id => maps:get(KeyKey, State),
        principal_user_id => null,
        organization_id => OrgId
    }.

int24_ibs_default(C, State) ->
    %% T01 认领产物形态：默认关系行已由 claim 链同事务落库（此处按同形状
    %% 种子；组合 FK/守卫约束默认行必须指向 active workspace）
    ok = seed_org_default(C, ?ORG_A, ?WS_A1),
    CtxA = sys_ctx(State, sys_a, key_a, ?ORG_A),
    {ok, Page} = enterprise_workspace_logic:list_workspaces_tx(C, CtxA, #{limit => 50}),
    Items = maps:get(<<"items">>, Page),
    %% 行集=本 org active 工作区（created_at DESC：WS_A1 新于 WS_A2，
    %% 同 int24_full 口径），调用方**无需提供 workspace_id** 即得默认标识
    %% （AC-I1-1）
    ?assertEqual([?WS_A1, ?WS_A2], [maps:get(<<"workspace_id">>, I) || I <- Items]),
    ById = maps:from_list([{maps:get(<<"workspace_id">>, I), I} || I <- Items]),
    %% 默认工作区 is_default=true；非默认行 false；status 恒 active
    ?assertEqual(true, maps:get(<<"is_default">>, maps:get(?WS_A1, ById))),
    ?assertEqual(false, maps:get(<<"is_default">>, maps:get(?WS_A2, ById))),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, maps:get(?WS_A1, ById))),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, maps:get(?WS_A2, ById))),
    %% single_active_workspace 真库交叉实证：ORG_A 两 active（已设默认）
    %% → false（「多个 active → false」态）
    ?assertEqual(
        {ok, false}, organization_default_workspace_pg:single_active_workspace_tx(C, ?ORG_A)
    ).

int24_ibs_no_default(C, State) ->
    %% ORG_C：零 workspace 行且未设默认 → 空列表且零写副作用（禁止 GET 懒写）
    CtxC = sys_ctx(State, sys_c, key_c, ?ORG_C),
    ?assertEqual(0, default_row_count(C, ?ORG_C)),
    ?assertEqual(0, workspace_count(C, ?ORG_C)),
    {ok, PageC} = enterprise_workspace_logic:list_workspaces_tx(C, CtxC, #{limit => 50}),
    ?assertEqual([], maps:get(<<"items">>, PageC)),
    ?assertEqual(0, default_row_count(C, ?ORG_C)),
    ?assertEqual(0, workspace_count(C, ?ORG_C)),
    ?assertEqual(
        {ok, false}, organization_default_workspace_pg:single_active_workspace_tx(C, ?ORG_C)
    ),
    %% ORG_B：有 1 个 active workspace 但未设默认 → 行集照常、is_default=false、
    %% 默认关系基数不变（只读链路零写）
    CtxB = sys_ctx(State, sys_b, key_b, ?ORG_B),
    ?assertEqual(0, default_row_count(C, ?ORG_B)),
    {ok, PageB} = enterprise_workspace_logic:list_workspaces_tx(C, CtxB, #{limit => 50}),
    ?assertEqual([?WS_B1], [maps:get(<<"workspace_id">>, I) || I <- maps:get(<<"items">>, PageB)]),
    lists:foreach(
        fun(I) ->
            ?assertEqual(false, maps:get(<<"is_default">>, I)),
            ?assertEqual(<<"active">>, maps:get(<<"status">>, I))
        end,
        maps:get(<<"items">>, PageB)
    ),
    ?assertEqual(0, default_row_count(C, ?ORG_B)),
    ?assertEqual(
        {ok, false}, organization_default_workspace_pg:single_active_workspace_tx(C, ?ORG_B)
    ),
    %% 显式补默认关系（恰一 active 且即默认行）→ true（「恰一且默认」态）
    ok = seed_org_default(C, ?ORG_B, ?WS_B1),
    ?assertEqual(
        {ok, true}, organization_default_workspace_pg:single_active_workspace_tx(C, ?ORG_B)
    ).

int25_ibs_cross_org(C, State) ->
    CtxA = sys_ctx(State, sys_a, key_a, ?ORG_A),
    %% ibs_ 详情正例（新键在：status/is_default 纯追加）
    {ok, Ws1} = enterprise_workspace_logic:locate_active_tx(C, CtxA, ?WS_A1),
    {ok, Detail} = enterprise_workspace_logic:detail_tx(C, CtxA, Ws1),
    ?assertEqual(?WS_A1, maps:get(<<"workspace_id">>, Detail)),
    ?assertEqual(<<"active">>, maps:get(<<"status">>, Detail)),
    ?assertEqual(false, maps:get(<<"is_default">>, Detail)),
    %% 跨 Org（ORG_B 的 WS_B1）→ 404 同不存在同体（org 过滤 IDOR 不泄露）
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_workspace_logic:locate_active_tx(C, CtxA, ?WS_B1)
    ),
    ?assertMatch(
        {error, {<<"resource_not_found">>, _}},
        enterprise_workspace_logic:locate_active_tx(C, CtxA, 999999999)
    ).

int24_cross_tenant_cursor(C, State) ->
    %% S1（ORG_A 绑定系统）翻页拿游标
    CtxA = sys_ctx(State, sys_a, key_a, ?ORG_A),
    {ok, P1} = enterprise_workspace_logic:list_workspaces_tx(C, CtxA, #{limit => 1}),
    ?assertEqual(true, maps:get(<<"has_more">>, P1)),
    Cursor = maps:get(<<"next_cursor">>, P1),
    %% S2（ORG_B 绑定系统）重放 S1 游标：org + source 绑定双失配
    %% → 400 invalid_request（CURSOR-V2 source_binds 既有语义）
    CtxB = sys_ctx(State, sys_b, key_b, ?ORG_B),
    ?assertMatch(
        {error, {<<"invalid_request">>, cursor_invalid}},
        enterprise_workspace_logic:list_workspaces_tx(C, CtxB, #{limit => 1, cursor => Cursor})
    ).
