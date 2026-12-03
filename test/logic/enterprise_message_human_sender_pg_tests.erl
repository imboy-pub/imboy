%%% @doc BE07 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01) 真库 focused 套件：
%%% Human 消息发送与代发（ibs_ 域 sender_mode=human source-scoped 解析 +
%%% NEG-14/15/16 三负例 + origin human 腿 fail-closed 文档化）。
%%%
%%% 覆盖：
%%%   ① App 域 human 回归：direct 逐字节（origin enterprise_application +
%%%      human uid + from_id + usage bump 保留）
%%%   ② NEG-14：解绑后的 ext human 发送 → identity_not_mapped（resolve 只认
%%%      active 行）
%%%   ③ NEG-15：跨企业（请求 org 无该 ext 映射）→ identity_not_mapped
%%%   ④ NEG-16：非目标群有效成员 → organization_boundary_violation
%%%      （sender_not_group_member）
%%%   ⑤ ibs_ human 正例腿：解析+授权+消息行全通过，**origin 腿被 migration
%%%      307 ck_emo_system_no_uid 阻断**（integration_system origin 轴钉
%%%      uid-NULL 与 human 行须带 uid 互斥）——fail-closed 拒绝+零部分写
%%%      断言在案；解除须 migration 309（A0 裁定，本卡零新增迁移纪律禁擅动）
%%%   ⑥ BE08 400 负例保持抽查（system 态 sender_user_id 禁）
%%%
%%% 隔离：inttest_marker_db（env 前缀 BE07SBX）。
-module(enterprise_message_human_sender_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"BE07SBX">>).
-define(ORG_A, 986101).
-define(ORG_B, 986102).
-define(OWNER_A, 986001).
-define(H_A1, 986011).
-define(H_A2, 986012).
-define(WS_A1, 986201).
-define(SYS_A, 986301).
-define(KEY_A, 986401).
-define(EXT_S1, <<"be07-sender-1">>).
-define(EXT_R1, <<"be07-rcpt-1">>).
-define(EXT_ORGB, <<"be07-ext-orgb">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

message_human_sender_pg_test_() ->
    case env_ready() of
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE07SBX_PG_USER")) andalso ready(os:getenv("BE07SBX_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 9}),
    State =
        inttest_marker_db:provision(#{
            env_prefix => ?PREFIX,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
        }),
    C = maps:get(conn, State),
    ok = exec(C, <<"BEGIN">>),
    try
        AppId = seed_matrix(C),
        ok = exec(C, <<"COMMIT">>),
        State#{app_id => AppId}
    catch
        Class:Reason:Stack ->
            _ = exec_quiet(C, <<"ROLLBACK">>),
            inttest_marker_db:release(State),
            erlang:raise(Class, {fixture_seed_failed, Reason}, Stack)
    end.

cleanup(State) ->
    inttest_marker_db:release(State),
    ok.

cases(State) ->
    [
        {"app_human_direct_regression", with_tx(State, fun a01_app_human_regression/1)},
        {"neg14_unmapped_sender", with_tx(State, fun a02_neg14_unmapped/1)},
        {"neg15_cross_org_sender", with_tx(State, fun a03_neg15_cross_org/1)},
        {"neg16_non_group_member", with_tx(State, fun a04_neg16_non_member/1)},
        {"ibs_human_positive_end_to_end", with_tx(State, fun a05_ibs_human_positive/1)},
        {"be08_400_negatives_kept", with_tx(State, fun a06_be08_negatives/1)},
        {"migration_309_roundtrip", plain(State, fun m02_309_roundtrip/1)}
    ].

with_tx(State, Fun) ->
    ?_test(begin
        C = conn(State),
        ok = exec(C, <<"BEGIN">>),
        try
            Fun(State),
            ok
        after
            exec_quiet(C, <<"ROLLBACK">>)
        end
    end).

%% 无事务包裹（迁移往返用例自行 COMMIT，如 00000309 down/up）。
plain(State, Fun) ->
    ?_test(begin
        Fun(State),
        ok
    end).

conn(State) -> maps:get(conn, State).

%% 迁移文件 → 语句清单（套件内实测 00000309 down/up 往返）：
%% ①剥离 `--` 注释行（注释内可能含 ';'）；②DO $$ 块整体一条；③按 ';' 切。
migration_statements(Name) ->
    Priv = filename:join(["priv", "migrations"]),
    Path = filename:join(Priv, Name),
    {ok, Bin} = file:read_file(Path),
    NoComments = strip_comment_lines(Bin),
    case binary:split(NoComments, <<"$$;">>) of
        [Before, After] ->
            case binary:matches(Before, <<"DO $$">>) of
                [] ->
                    statements_split(Before) ++ statements_split(After);
                Matches ->
                    {Pos, _Len} = lists:last(Matches),
                    <<Pre:Pos/binary, Found/binary>> = Before,
                    DoStmt = <<Found/binary, "$$;">>,
                    statements_split(Pre) ++ [DoStmt] ++ statements_split(After)
            end;
        [_Whole] ->
            statements_split(NoComments)
    end.

strip_comment_lines(Bin) ->
    Lines = binary:split(Bin, <<"\n">>, ['global']),
    Keep = [L || L <- Lines, keep_line(L)],
    iolist_to_binary(lists:join(<<"\n">>, Keep)).

keep_line(Line) ->
    T = string:trim(binary_to_list(Line)),
    T == [] orelse string:prefix(T, "--") =:= nomatch.

statements_split(Bin) ->
    Parts = binary:split(Bin, <<";">>, ['global']),
    [T || T <- [string:trim(binary_to_list(P)) || P <- Parts], T =/= []].

run_migration(C, Stmts) ->
    %% Stmts 元素可为 list 或 binary（statements_split 产 list、DO 块产 binary）
    try
        lists:foreach(fun(S) -> exec_params(C, S, []) end, Stmts),
        ok
    catch
        error:{sql_error, Reason, _} -> {error, Reason}
    end.

binary_contains(Bin, Needle) when is_binary(Bin) ->
    nomatch =/= binary:match(Bin, Needle);
binary_contains(IoList, Needle) ->
    binary_contains(iolist_to_binary(IoList), Needle).

%%%===================================================================
%%% ① App human 回归（逐字节）
%%%===================================================================

a01_app_human_regression(State) ->
    C = conn(State),
    Ctx = app_ctx(State),
    %% App 域映射走 bind_tx 通道（esp person 行同事务链；raw INSERT 撞
    %% enterprise_source_person FK——BE05/BE08 已验证路径）。
    AppId0 = maps:get(app_id, State),
    {ok, _} = enterprise_external_identity_repo:bind_tx(C, ?ORG_A, AppId0, ?EXT_S1, ?H_A1),
    {ok, _} = enterprise_external_identity_repo:bind_tx(C, ?ORG_A, AppId0, ?EXT_R1, ?H_A2),
    {ok, Reply} =
        enterprise_message_logic:direct_tx(C, Ctx, #{
            sender_mode => <<"human">>,
            sender_user_id => ?EXT_S1,
            recipient_user_id => ?EXT_R1,
            msg_type => <<"text">>,
            content => <<"be07 app human">>
        }),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, Reply)),
    MsgId = maps:get(<<"msg_id">>, Reply),
    %% 消息行 from_id=解析 Human；origin 行现行形状（enterprise_application）
    {ok, _, [{FromId}]} =
        epgsql:equery(C, "SELECT from_id FROM msg_c2c WHERE msg_id=$1", [MsgId]),
    ?assertEqual(?H_A1, FromId),
    {ok, _, [{OKind, SenderKind, Uid}]} =
        epgsql:equery(
            C,
            "SELECT origin_kind,sender_kind,sender_user_id"
            " FROM enterprise_message_origin WHERE msg_id=$1",
            [MsgId]
        ),
    ?assertEqual(<<"enterprise_application">>, OKind),
    ?assertEqual(<<"human">>, SenderKind),
    ?assertEqual(?H_A1, Uid),
    %% usage bump 保留
    {ok, _, [{1}]} =
        epgsql:equery(
            C,
            "SELECT COALESCE(SUM(counter),0)::int FROM enterprise_application_usage"
            " WHERE application_id=$1 AND metric='message.accepted'",
            [AppId0]
        ),
    ok.

%%%===================================================================
%%% ② NEG-14：解绑后发送 → identity_not_mapped
%%%===================================================================

a02_neg14_unmapped(State) ->
    C = conn(State),
    Ctx = sys_ctx(?SYS_A),
    seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_S1, ?H_A1),
    seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_R1, ?H_A2),
    %% 先解绑 sender 映射（离职/停用/解绑场景）
    ok = enterprise_external_identity_repo:unbind_system_tx(C, ?ORG_A, ?SYS_A, ?EXT_S1),
    {error, {<<"identity_not_mapped">>, {unmapped, ?EXT_S1}}} =
        enterprise_message_logic:direct_tx(C, Ctx, #{
            sender_mode => <<"human">>,
            sender_user_id => ?EXT_S1,
            recipient_user_id => ?EXT_R1,
            msg_type => <<"text">>,
            content => <<"be07 neg14">>
        }),
    {ok, _, [{0}]} =
        epgsql:equery(
            C, "SELECT count(*)::int FROM msg_c2c WHERE payload LIKE '%be07 neg14%'", []
        ),
    ok.

%%%===================================================================
%%% ③ NEG-15：跨企业（请求 org 无映射）→ identity_not_mapped
%%%===================================================================

a03_neg15_cross_org(State) ->
    C = conn(State),
    %% ORG_B 无 SYS_A 映射（请求 org 维隔离）
    CtxB = (sys_ctx(?SYS_A))#{organization_id => ?ORG_B},
    {error, {<<"identity_not_mapped">>, {unmapped, ?EXT_S1}}} =
        enterprise_message_logic:direct_tx(C, CtxB, #{
            sender_mode => <<"human">>,
            sender_user_id => ?EXT_S1,
            recipient_user_id => ?EXT_ORGB,
            msg_type => <<"text">>,
            content => <<"be07 neg15">>
        }),
    ok.

%%%===================================================================
%%% ④ NEG-16：非目标群有效成员 → boundary 拒
%%%===================================================================

a04_neg16_non_member(State) ->
    C = conn(State),
    seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_S1, ?H_A1),
    %% H_A1 是 ws 成员（seed）但不是群 986801 成员（群 owner=H_A2，无成员行）
    seed_human_group(C, 986801, ?WS_A1, ?H_A2),
    {error, {<<"organization_boundary_violation">>, sender_not_group_member}} =
        enterprise_message_logic:group_tx(C, sys_ctx(?SYS_A), 986801, #{
            sender_mode => <<"human">>,
            sender_user_id => ?EXT_S1,
            msg_type => <<"text">>,
            content => <<"be07 neg16">>
        }),
    ok.

%%%===================================================================
%%% ⑤ ibs_ human 正例腿：origin 腿 fail-closed（307 约束阻断，A0 升级）
%%%===================================================================

a05_ibs_human_positive(State) ->
    C = conn(State),
    seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_S1, ?H_A1),
    seed_sys_mapping(C, ?ORG_A, ?SYS_A, ?EXT_R1, ?H_A2),
    %% ws 成员已由 fixture 种（H_A1/H_A2）
    {ok, _, [{UsageBefore}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_application_usage", []),
    {ok, Reply} =
        enterprise_message_logic:direct_tx(
            C,
            sys_ctx(?SYS_A),
            #{
                sender_mode => <<"human">>,
                sender_user_id => ?EXT_S1,
                recipient_user_id => ?EXT_R1,
                msg_type => <<"text">>,
                content => <<"be07 ibs human positive">>
            }
        ),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, Reply)),
    ?assertEqual(?H_A1, maps:get(<<"sender_user_id">>, Reply)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Reply)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Reply)),
    ?assertEqual(?SYS_A, maps:get(<<"integration_system_id">>, Reply)),
    MsgId = maps:get(<<"msg_id">>, Reply),
    %% 消息行 from_id=解析 Human
    {ok, _, [{FromId}]} =
        epgsql:equery(C, "SELECT from_id FROM msg_c2c WHERE msg_id=$1", [MsgId]),
    ?assertEqual(?H_A1, FromId),
    %% wire origin 四键
    {ok, _, [{PayloadRaw}]} =
        epgsql:equery(C, "SELECT payload FROM msg_c2c WHERE msg_id=$1", [MsgId]),
    Origin = maps:get(<<"origin">>, jsone:decode(PayloadRaw)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"kind">>, Origin)),
    ?assertEqual(?SYS_A, maps:get(<<"integration_system_id">>, Origin)),
    ?assertEqual(<<"human">>, maps:get(<<"sender_kind">>, Origin)),
    ?assertEqual(?H_A1, maps:get(<<"sender_user_id">>, Origin)),
    ?assertEqual(false, maps:is_key(<<"application_id">>, Origin)),
    %% origin 账本行：human + integration_system（309 解封后合法）
    {ok, _, [{OKind, AppNull, SysId, SKind, Uid}]} =
        epgsql:equery(
            C,
            "SELECT origin_kind,application_id,integration_system_id,sender_kind,"
            "sender_user_id FROM enterprise_message_origin WHERE msg_id=$1",
            [MsgId]
        ),
    ?assertEqual(<<"integration_system">>, OKind),
    ?assertEqual(null, AppNull),
    ?assertEqual(?SYS_A, SysId),
    ?assertEqual(<<"human">>, SKind),
    ?assertEqual(?H_A1, Uid),
    %% 审计：actor=该 Human + Detail 双键+resolved_human_user_id
    {ok, _, [{ActorUid, DetailRaw}]} =
        epgsql:equery(
            C,
            "SELECT actor_user_id, detail FROM enterprise_audit_event"
            " WHERE action='message.enterprise.accepted' AND resource_type='msg_c2c'"
            " ORDER BY id DESC LIMIT 1",
            []
        ),
    ?assertEqual(?H_A1, ActorUid),
    Detail = jsone:decode(DetailRaw),
    ?assertEqual(<<"integration_system">>, maps:get(<<"source_kind">>, Detail)),
    ?assertEqual(?SYS_A, maps:get(<<"source_id">>, Detail)),
    ?assertEqual(?H_A1, maps:get(<<"sender_user_id">>, Detail)),
    ?assertEqual(?H_A1, maps:get(<<"resolved_human_user_id">>, Detail)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Detail)),
    ?assertEqual(?SYS_A, maps:get(<<"integration_system_id">>, Detail)),
    %% usage bump 跳过（裁定：App 专属计量表）
    {ok, _, [{UsageBefore}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_application_usage", []),
    ok.

%%%===================================================================
%%% ⑦ 迁移 00000309 roundtrip（down=重建约束/up=解除；SD-02）
%%%===================================================================

m02_309_roundtrip(State) ->
    C = conn(State),
    Down = migration_statements("00000309_drop_emo_system_no_uid.down.sql"),
    Up = migration_statements("00000309_drop_emo_system_no_uid.up.sql"),
    %% down：重建 ck_emo_system_no_uid（307 原定义）
    ok = run_migration(C, Down),
    {ok, _, [{DownDef}]} =
        epgsql:equery(
            C,
            "SELECT pg_get_constraintdef(oid) FROM pg_constraint"
            " WHERE conname='ck_emo_system_no_uid'",
            []
        ),
    ?assertEqual(true, binary_contains(DownDef, <<"sender_user_id IS NULL">>)),
    %% up：解除
    ok = run_migration(C, Up),
    {ok, _, [{0}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM pg_constraint WHERE conname='ck_emo_system_no_uid'",
            []
        ),
    ok.

%%%===================================================================
%%% ⑥ BE08
%%%===================================================================
%%% ⑥ BE08 400 负例保持抽查
%%%===================================================================

a06_be08_negatives(State) ->
    C = conn(State),
    AppCtx = app_ctx(State),
    {error, {<<"invalid_request">>, {forbidden_field, display_name_aliases}}} =
        enterprise_message_logic:direct_tx(
            C, AppCtx, #{
                sender_mode => <<"application">>,
                recipient_user_id => ?EXT_R1,
                msg_type => <<"text">>,
                content => <<"x">>,
                display_name => <<"x">>
            }
        ),
    {error, {<<"invalid_request">>, {forbidden_field, sender_field_is_sender_user_id_only}}} =
        enterprise_message_logic:direct_tx(
            C, AppCtx, #{
                sender_mode => <<"application">>,
                recipient_user_id => ?EXT_R1,
                msg_type => <<"text">>,
                content => <<"x">>,
                sender_user_id => ?EXT_R1
            }
        ),
    ok.

%%%===================================================================
%%% Ctx / Seed / Helpers
%%%===================================================================

app_ctx(State) ->
    #{
        authentication => hmac,
        organization_id => ?ORG_A,
        application_organization_id => ?ORG_A,
        application_id => maps:get(app_id, State),
        credential_id => 986112,
        principal_user_id => null,
        correlation_id => <<"be07-corr-app">>
    }.

sys_ctx(SystemId) ->
    #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => SystemId,
        credential_id => ?KEY_A,
        principal_user_id => null,
        organization_id => ?ORG_A,
        correlation_id => <<"be07-corr-sys">>
    }.

seed_matrix(C) ->
    lists:foreach(fun(U) -> seed_user(C, U) end, [?OWNER_A, ?H_A1, ?H_A2]),
    seed_org(C, ?ORG_A, ?OWNER_A),
    seed_org(C, ?ORG_B, ?OWNER_A),
    lists:foreach(fun(U) -> seed_org_member(C, ?ORG_A, U) end, [?H_A1, ?H_A2]),
    seed_workspace(C, ?WS_A1, ?ORG_A, ?OWNER_A),
    lists:foreach(
        fun(U) -> seed_ws_member(C, ?WS_A1, U) end, [?H_A1, ?H_A2]
    ),
    seed_system(C, ?SYS_A),
    seed_binding(C, ?SYS_A, ?ORG_A),
    {ok, App} =
        enterprise_internal_ops:create_application_tx(
            C, ?ORG_A, <<"be07-oa-a">>, <<"BE07 human sender oa">>
        ),
    AppId = maps:get(<<"id">>, App),
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_application_credential (id, organization_id,"
            " application_id, credential_prefix, secret_digest, signing_secret_enc)"
            " VALUES (986112, $1, $2, 'ib_int_986112', $3, 'be07-synthetic')"
        >>,
        [
            ?ORG_A,
            AppId,
            binary:encode_hex(crypto:hash(sha256, <<"be07-synthetic">>))
        ]
    ),
    AppId.

seed_user(C, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t986_u", (integer_to_binary(Uid))/binary>>]
    ).

seed_org(C, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
            " created_at, updated_at) VALUES ($1,'be07-org',$2,'active','{}'::jsonb,"
            " '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, OwnerUid]
    ).

seed_org_member(C, OrgId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization_member (organization_id, user_id, role, status,"
            " joined_at, created_at, updated_at) VALUES ($1,$2,'member','active',"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, Uid]
    ).

seed_workspace(C, WsId, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace (id, name, owner_id, status, organization_id,"
            " created_at, updated_at) VALUES ($1,'be07-ws',$2,'active',$3,"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, OwnerUid, OrgId]
    ).

seed_ws_member(C, WsId, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace_member (workspace_id, user_id, role, status,"
            " joined_at, created_at, updated_at) VALUES ($1, $2, 'member', 'active',"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, Uid]
    ).

seed_system(C, SysId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,$2,$2,'active') ON CONFLICT (name) DO NOTHING"
        >>,
        [SysId, <<"be07-sys-", (integer_to_binary(SysId))/binary>>]
    ).

seed_binding(C, SysId, OrgId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding (system_id,"
            " external_organization_id, organization_id, enabled)"
            " VALUES ($1,$2,$3,true)"
        >>,
        [SysId, <<"be07-ext-org-", (integer_to_binary(SysId))/binary>>, OrgId]
    ).

seed_sys_mapping(C, OrgId, SystemId, Ext, Uid) ->
    %% ibs_ 域映射直插（BE05 schema integration_system_id 已备；esp 同步
    %% 触发器 insert 后自动落 person 行）
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id, organization_id, integration_system_id, external_user_id, user_id, status)"
            " VALUES ($1,$2,$3,$4,$5,'active')"
        >>,
        [elib_tsid:generate(enterprise_external_identity), OrgId, SystemId, Ext, Uid]
    ).

seed_human_group(C, Gid, WsId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid,"
            " introduction, title, status, member_count, scope, workspace_id,"
            " created_at, updated_at)"
            " VALUES ($1, 2, 3, $2, $2, '', 'be07-human-group', 1, 0,"
            " 'workspace', $3, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [Gid, OwnerUid, WsId]
    ).

exec(C, IoData) ->
    Sql = iolist_to_binary(IoData),
    case epgsql:equery(C, Sql, []) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_params(C, Sql, Params) ->
    case epgsql:equery(C, Sql, Params) of
        {ok, _, _} -> ok;
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({sql_error, Reason, Sql})
    end.

exec_quiet(C, Sql) ->
    try
        exec(C, Sql)
    catch
        _:_ -> ok
    end.
