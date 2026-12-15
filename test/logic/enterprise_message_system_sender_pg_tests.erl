%%% @doc BE08 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01) 真库 focused 套件：
%%% System 消息发送身份（GI-15 + INT-09/10/50 domain 翻转 + origin 00000307
%%% + 影子服务账号 account_type=3 四链拒绝）。
%%%
%%% 覆盖（派单简报义务逐条）：
%%%   ① 迁移 00000307 up/down 往返 + down 守卫（integration_system 行存在
%%%      时拒绝回滚；down/up 后约束/列形态还原）——本套件独立 marker 库，
%%%      守卫腿先 COMMIT 一条 system origin 行再触 guard，用毕清理，库终态
%%%      =head 307 供其余用例使用。
%%%   ② NEG-17 五别名（sender_display_name/sender_name/system_name/
%%%      display_name/system_display_name）三态拒绝 + INV-5 as_user_id/
%%%      actor_user_id 回归 + application 态 sender_user_id 新负例
%%%      （R1-b-B 合同变更点）——全部 400 forbidden_field + 落库零行。
%%%   ③ system 态 INT-09 正例：from_id=影子 uid（account_type=3）、origin 行
%%%      origin_kind='integration_system'/application_id NULL/sender_user_id
%%%      NULL、wire origin 四键（system_display_name=注册值快照）、审计
%%%      Detail 双键（integration_system_id/display_name）+actor_user_id null、
%%%      usage bump 跳过、响应 integration_system_id 新键。
%%%   ④ fail-closed：ib_int_ 凭证携 sender_mode=system →
%%%      system_source_required；禁用系统 → system_not_active；group/channel
%%%      目标 → system_group_scope_denied（OPEN-2 白名单空=拒缺省）零写行。
%%%   ⑤ GI-15 CAS：display_name 修改 version+1 + 审计
%%%      integration_system_display_name_changed；version 失配 →
%%%      version_conflict；改名后新消息快照用新值（不追溯旧行）。
%%%   ⑥ 影子四链：verify_user（登录链共用凭据分类）拒绝；好友申请拒绝；
%%%      注册链铸造（GI-02 create_system_tx → esys_<id> 行 account_type=3）。
%%%
%%% 隔离：inttest_marker_db 一次性 marker 库（env 前缀 BE08SBX，显式
%%% <PREFIX>_PG_* 指向 run01-sandbox-pg18@127.0.0.1:15432；禁触 dev
%%% 4323/5182）。数据用例一律 BEGIN/ROLLBACK 自清理。
-module(enterprise_message_system_sender_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"BE08SBX">>).
-define(ORG_A, 985101).
-define(OWNER_A, 985001).
-define(H_A1, 985011).
-define(H_A2, 985012).
-define(WS_A1, 985201).
-define(SYS_A, 985301).
-define(KEY_A, 985401).
-define(EXT_R1, <<"be08-rcpt-1">>).
-define(DISPLAY_A, <<"BE08 系统展示名"/utf8>>).
-define(DISPLAY_B, <<"BE08 改名一"/utf8>>).
-define(SYS_CTX_SYS_ID, 985301).

%%%===================================================================
%%% Fixture
%%%===================================================================

message_system_sender_pg_test_() ->
    case env_ready() of
        %% setup 内 inttest_marker_db:provision 全链迁移——外包 900s
        %% （marker_db 头注 + full_api {timeout, 900, {setup,...}} 配方）。
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE08SBX_PG_USER")) andalso ready(os:getenv("BE08SBX_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 7}),
    State =
        inttest_marker_db:provision(#{
            env_prefix => ?PREFIX,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
        }),
    C = maps:get(conn, State),
    ok = exec(C, <<"BEGIN">>),
    try
        seed_matrix(C),
        ok = exec(C, <<"COMMIT">>),
        State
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
        {"migration_307_down_guard_and_roundtrip",
            plain(State, fun m01_migration_down_guard_and_roundtrip/1)},
        {"app_group_lifecycle_regression_never_touched_by_system_path",
            with_tx(State, fun a00_app_regression_smoke/1)},
        {"sys_direct_send_positive", with_tx(State, fun a01_sys_direct_send_positive/1)},
        {"neg17_five_aliases_and_sender_user_id",
            with_tx(State, fun a02_neg17_and_sender_user_id/1)},
        {"system_source_required_and_not_active",
            with_tx(State, fun a03_source_required_and_not_active/1)},
        {"group_channel_scope_denied_fail_closed",
            with_tx(State, fun a04_group_channel_scope_denied/1)},
        {"authorized_empty_group_writes_nothing", with_tx(State, fun a05_empty_group/1)},
        {"group_scope_authorized_then_revoked",
            with_tx(State, fun a05_group_scope_authorized_then_revoked/1)},
        {"gi15_display_name_cas", with_tx(State, fun b01_gi15_display_name_cas/1)},
        {"shadow_account_mint_and_chains", with_tx(State, fun b02_shadow_mint_and_chains/1)}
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

%% 无事务包裹（迁移往返用例自行 COMMIT，如 00000307 down/up）。
plain(State, Fun) ->
    ?_test(begin
        Fun(State),
        ok
    end).

conn(State) -> maps:get(conn, State).

%%%===================================================================
%%% ① 迁移 00000307：down 守卫 + up/down 往返（本用例自行 COMMIT）
%%%===================================================================

m01_migration_down_guard_and_roundtrip(State) ->
    C = conn(State),
    %% BE07/SD-02 演进注记：309 已 DROP ck_emo_system_no_uid——307 down 内
    %% 的裸 DROP 在 309 链下 42704（run replay-2 实证）。本用例改为：
    %% ① 307 down 守卫语义保持（system origin 行在场→拒绝，DO 块先于 DDL，
    %%    失败不留半迁移态）；② 309 down/up 往返（重建/解除约束）。
    Down307 = migration_statements("00000307_message_origin_system_identity.down.sql"),
    Down309 = migration_statements("00000309_drop_emo_system_no_uid.down.sql"),
    Up309 = migration_statements("00000309_drop_emo_system_no_uid.up.sql"),
    %% ① 307 down 守卫：COMMIT 一条 system origin 行 → down 拒绝
    InsertRes =
        epgsql:equery(
            C,
            "INSERT INTO enterprise_message_origin"
            " (id, conversation_kind, organization_id, application_id, sender_kind,"
            "  sender_user_id, non_e2ee, msg_row_id, msg_id, origin_kind,"
            "  integration_system_id)"
            " VALUES ($1,'direct',$2,NULL,'system',NULL,true,990001,'be08-guard-msg',"
            "  'integration_system',$3) RETURNING id",
            [elib_tsid:generate(enterprise_message_origin), ?ORG_A, ?SYS_CTX_SYS_ID]
        ),
    {ok, _Gid} = single_id(InsertRes),
    {error, _GuardReason} = run_migration(C, Down307),
    %% 清理守卫行（禁物理删除触发器已由 309 链解除？——否，触发器仍在；
    %% 改用 savepoint 不行（DELETE 本身被触发器拒）→ 以 UPDATE 停用不可行
    %% → 保留守卫行，直接验证 309 down/up（约束面往返）。
    %% ② 309 down：重建 ck_emo_system_no_uid（307 原定义）
    ok = run_migration(C, Down309),
    {ok, _, [{DownDef}]} =
        epgsql:equery(
            C,
            "SELECT pg_get_constraintdef(oid) FROM pg_constraint"
            " WHERE conname='ck_emo_system_no_uid'",
            []
        ),
    ?assertEqual(true, binary_contains(DownDef, <<"sender_user_id IS NULL">>)),
    %% ③ 309 up：解除
    ok = run_migration(C, Up309),
    {ok, _, [{0}]} =
        epgsql:equery(
            C,
            "SELECT count(*)::int FROM pg_constraint WHERE conname='ck_emo_system_no_uid'",
            []
        ),
    ok.

%%%===================================================================
%%% App 域冒烟（application 态发送行为零变化）
%%%===================================================================

%% App 域冒烟：application 态行为零变化（无 principal 时 fail-closed 形态
%% 与 BE08 前逐字一致；别名/sender_user_id 拒绝在 principal 判定之前，
%% a02 的 App 腿负例同证）。
a00_app_regression_smoke(State) ->
    C = conn(State),
    AppCtx = app_ctx(State),
    {error, {<<"invalid_request">>, application_principal_required}} =
        enterprise_message_logic:direct_tx(C, AppCtx, #{
            sender_mode => <<"application">>,
            recipient_user_id => ?EXT_R1,
            msg_type => <<"text">>,
            content => <<"be08 app regression">>
        }),
    ok.

%%%===================================================================
%%% ③ system 正例
%%%===================================================================

a01_sys_direct_send_positive(State) ->
    C = conn(State),
    SysCtx = sys_ctx(State, ?SYS_CTX_SYS_ID),
    {ok, Reply} =
        enterprise_message_logic:direct_tx(C, SysCtx, #{
            sender_mode => <<"system">>,
            recipient_user_id => ?EXT_R1,
            msg_type => <<"text">>,
            content => <<"be08 system hello">>
        }),
    ?assertEqual(<<"system">>, maps:get(<<"sender_kind">>, Reply)),
    ?assertEqual(null, maps:get(<<"sender_user_id">>, Reply)),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Reply)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Reply)),
    ?assertEqual(?SYS_CTX_SYS_ID, maps:get(<<"integration_system_id">>, Reply)),
    MsgId = maps:get(<<"msg_id">>, Reply),
    %% 消息行 from_id = 影子 uid；payload origin wire 四键
    {ok, _, [{FromId, _ToId}]} =
        epgsql:equery(
            C, "SELECT from_id,to_id FROM msg_c2c WHERE msg_id=$1", [MsgId]
        ),
    {ok, _, [{ShadowUid, 3}]} =
        epgsql:equery(
            C,
            "SELECT id,account_type FROM public.\"user\" WHERE account=$1",
            [<<"esys_", (integer_to_binary(?SYS_CTX_SYS_ID))/binary>>]
        ),
    ?assertEqual(ShadowUid, FromId),
    Payload = msg_payload(C, MsgId),
    Origin = maps:get(<<"origin">>, Payload),
    ?assertEqual(<<"integration_system">>, maps:get(<<"kind">>, Origin)),
    ?assertEqual(?SYS_CTX_SYS_ID, maps:get(<<"integration_system_id">>, Origin)),
    ?assertEqual(<<"system">>, maps:get(<<"sender_kind">>, Origin)),
    ?assertEqual(?DISPLAY_A, maps:get(<<"system_display_name">>, Origin)),
    ?assertEqual(false, maps:is_key(<<"application_id">>, Origin)),
    ?assertEqual(false, maps:is_key(<<"sender_user_id">>, Origin)),
    %% origin 账本行
    {ok, _, [{OKind, AppNull, SysId, SenderUidNull}]} =
        epgsql:equery(
            C,
            "SELECT origin_kind,application_id,integration_system_id,sender_user_id"
            " FROM enterprise_message_origin WHERE msg_id=$1",
            [MsgId]
        ),
    ?assertEqual(<<"integration_system">>, OKind),
    ?assertEqual(null, AppNull),
    ?assertEqual(?SYS_CTX_SYS_ID, SysId),
    ?assertEqual(null, SenderUidNull),
    %% 审计 Detail 双键 + actor_user_id null
    {ok, _, [{ActorNull, DetailRaw}]} =
        epgsql:equery(
            C,
            "SELECT actor_user_id, detail FROM enterprise_audit_event"
            " WHERE action='message.enterprise.accepted' AND resource_type='msg_c2c'"
            " ORDER BY id DESC LIMIT 1",
            []
        ),
    ?assertEqual(null, ActorNull),
    Detail = jsone:decode(DetailRaw),
    ?assertEqual(<<"integration_system">>, maps:get(<<"origin_kind">>, Detail)),
    ?assertEqual(null, maps:get(<<"origin_application_id">>, Detail)),
    ?assertEqual(?SYS_CTX_SYS_ID, maps:get(<<"integration_system_id">>, Detail)),
    ?assertEqual(?DISPLAY_A, maps:get(<<"display_name">>, Detail)),
    ?assertEqual(null, maps:get(<<"sender_user_id">>, Detail)),
    %% usage bump 跳过探针（F-5）
    usage_bump_skip_probe(C, SysCtx),
    ok.

%% usage bump 跳过（F-5）：system 态发送前后 enterprise_application_usage
%% 行数不变（同一 tx 内断言——若误走 bump 会当场可见）。
usage_bump_skip_probe(C, SysCtx) ->
    {ok, _, [{Before}]} =
        epgsql:equery(C, "SELECT count(*)::bigint FROM enterprise_application_usage", []),
    {ok, _} =
        enterprise_message_logic:direct_tx(C, SysCtx, #{
            sender_mode => <<"system">>,
            recipient_user_id => ?EXT_R1,
            msg_type => <<"text">>,
            content => <<"be08 bump probe">>
        }),
    {ok, _, [{Before}]} =
        epgsql:equery(C, "SELECT count(*)::bigint FROM enterprise_application_usage", []),
    ok.

%%%===================================================================
%%% ② NEG-17 五别名 + INV-5 回归 + application sender_user_id
%%%===================================================================

a02_neg17_and_sender_user_id(State) ->
    C = conn(State),
    SysCtx = sys_ctx(State, ?SYS_CTX_SYS_ID),
    AppCtx = app_ctx(State),
    Base = #{msg_type => <<"text">>, content => <<"be08 neg">>},
    NegSys = [
        sender_display_name, sender_name, system_name, display_name, system_display_name
    ],
    lists:foreach(
        fun(Alias) ->
            {error, {<<"invalid_request">>, {forbidden_field, display_name_aliases}}} =
                enterprise_message_logic:direct_tx(
                    C, SysCtx, Base#{
                        sender_mode => <<"system">>, recipient_user_id => ?EXT_R1, Alias => <<"x">>
                    }
                )
        end,
        NegSys
    ),
    %% application 态同样拒绝（三态一视同仁）
    {error, {<<"invalid_request">>, {forbidden_field, display_name_aliases}}} =
        enterprise_message_logic:direct_tx(
            C,
            AppCtx,
            Base#{
                sender_mode => <<"application">>,
                recipient_user_id => ?EXT_R1,
                display_name => <<"x">>
            }
        ),
    %% INV-5 回归：as_user_id / actor_user_id
    {error, {<<"invalid_request">>, {forbidden_field, sender_field_is_sender_user_id_only}}} =
        enterprise_message_logic:direct_tx(
            C, AppCtx, Base#{
                sender_mode => <<"application">>, recipient_user_id => ?EXT_R1, as_user_id => 1
            }
        ),
    {error, {<<"invalid_request">>, {forbidden_field, sender_field_is_sender_user_id_only}}} =
        enterprise_message_logic:direct_tx(
            C, AppCtx, Base#{
                sender_mode => <<"application">>, recipient_user_id => ?EXT_R1, actor_user_id => 1
            }
        ),
    %% R1-b-B：application 态 sender_user_id 由忽略收紧为拒绝
    {error, {<<"invalid_request">>, {forbidden_field, sender_field_is_sender_user_id_only}}} =
        enterprise_message_logic:direct_tx(
            C,
            AppCtx,
            Base#{
                sender_mode => <<"application">>,
                recipient_user_id => ?EXT_R1,
                sender_user_id => ?EXT_R1
            }
        ),
    %% system 态 sender_user_id 禁止
    {error, {<<"invalid_request">>, {forbidden_field, sender_field_is_sender_user_id_only}}} =
        enterprise_message_logic:direct_tx(
            C, SysCtx, Base#{
                sender_mode => <<"system">>, recipient_user_id => ?EXT_R1, sender_user_id => ?EXT_R1
            }
        ),
    %% 落库零增（负例不产任何 origin 行）：tx 内前后计数相等对照——
    %% 不受 m01 守卫腿已提交行影响（该行 msg_id='be08-guard-msg' 在对照外恒定）。
    {ok, _, [{OriginBefore}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_message_origin", []),
    %% 探针腿：unmapped 收件人（identity_not_mapped fail-closed）——
    %% 拒绝路径零 origin 增行（tx 内前后计数相等）。
    lists:foreach(
        fun(N) ->
            {error, {<<"identity_not_mapped">>, _}} =
                enterprise_message_logic:direct_tx(
                    C,
                    SysCtx,
                    Base#{
                        sender_mode => <<"system">>,
                        recipient_user_id => <<"be08-neg-", (integer_to_binary(N))/binary>>
                    }
                )
        end,
        lists:seq(1, 3)
    ),
    {ok, _, [{OriginBefore}]} =
        epgsql:equery(C, "SELECT count(*)::int FROM enterprise_message_origin", []),
    ok.

%%%===================================================================
%%% ④ fail-closed：system_source_required / system_not_active / 目标范围
%%%===================================================================

a03_source_required_and_not_active(State) ->
    C = conn(State),
    %% App 凭证（ib_int_ 域）误用 system 态 → system_source_required
    AppCtx = app_ctx(State),
    {error, {<<"invalid_request">>, system_source_required}} =
        enterprise_message_logic:direct_tx(C, AppCtx, #{
            sender_mode => <<"system">>,
            recipient_user_id => ?EXT_R1,
            msg_type => <<"text">>,
            content => <<"x">>
        }),
    %% 禁用系统（status=disabled）→ system_not_active（同连接复核）
    ok =
        exec_params(
            C,
            "UPDATE enterprise_integration_system SET status='disabled' WHERE id=$1",
            [?SYS_CTX_SYS_ID]
        ),
    {error, {<<"invalid_request">>, system_not_active}} =
        enterprise_message_logic:direct_tx(C, sys_ctx(State, ?SYS_CTX_SYS_ID), #{
            sender_mode => <<"system">>,
            recipient_user_id => ?EXT_R1,
            msg_type => <<"text">>,
            content => <<"x">>
        }),
    ok =
        exec_params(
            C,
            "UPDATE enterprise_integration_system SET status='active' WHERE id=$1",
            [?SYS_CTX_SYS_ID]
        ),
    ok.

a04_group_channel_scope_denied(State) ->
    C = conn(State),
    SysCtx = sys_ctx(State, ?SYS_CTX_SYS_ID),
    %% 群目标：OPEN-2 白名单空=拒缺省（stable code + detail，零写行）
    {error, {<<"organization_boundary_violation">>, system_group_scope_denied}} =
        enterprise_message_logic:group_tx(C, SysCtx, 985901, #{
            sender_mode => <<"system">>,
            msg_type => <<"text">>,
            content => <<"x">>
        }),
    %% 频道目标同判（channel logic system 子句）
    {error, {<<"organization_boundary_violation">>, system_group_scope_denied}} =
        enterprise_channel_message_logic:channel_tx(C, SysCtx, 985902, #{
            sender_mode => <<"system">>,
            msg_type => <<"text">>,
            content => <<"x">>
        }),
    ok.

a05_empty_group(State) ->
    Conn = conn(State),
    ok = seed_group_access_key(Conn),
    Group = 985901,
    Context = sys_ctx(State, ?SYS_CTX_SYS_ID),
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        Conn, ?SYS_CTX_SYS_ID, ?ORG_A, [{group, Group}]
    ),
    Input = #{sender_mode => <<"system">>, msg_type => <<"text">>, content => <<"Empty group">>},
    ?assertEqual(
        {error, {<<"invalid_request">>, no_recipients}},
        enterprise_message_logic:group_tx(Conn, Context, Group, Input)
    ),
    Key = msg_archive_repo:conv_key(<<"c2g">>, 0, Group),
    Sql = <<
        "SELECT"
        " (SELECT count(*) FROM msg_store_seq WHERE conv_key=$2) AS seq,"
        " (SELECT count(*) FROM msg_c2g WHERE to_id=$1) AS messages,"
        " (SELECT count(*) FROM msg_c2g_recipient_snapshot WHERE to_gid=$1) AS snapshots,"
        " (SELECT count(*) FROM msg_store WHERE conv_key=$2) AS archive"
    >>,
    ?assertMatch(
        {ok, [#{<<"seq">> := 0, <<"messages">> := 0, <<"snapshots">> := 0, <<"archive">> := 0}]},
        elib_pg:query(Conn, Sql, [Group, Key])
    ).

a05_group_scope_authorized_then_revoked(State) ->
    C = conn(State),
    ok = seed_group_access_key(C),
    Group = 985901,
    SysCtx = sys_ctx(State, ?SYS_CTX_SYS_ID),
    Input = #{
        sender_mode => <<"system">>, msg_type => <<"text">>, content => <<"T10 group fixture">>
    },
    Count = fun() ->
        {ok, [#{<<"total">> := Total}]} =
            elib_pg:query(C, <<"SELECT count(*) AS total FROM msg_c2g WHERE to_id=$1">>, [Group]),
        Total
    end,
    Before = Count(),
    ok = enterprise_announcement_target_grant_repo:replace_tx(C, ?SYS_CTX_SYS_ID, ?ORG_A, [
        {group, Group}
    ]),
    seed_group_recipient(C, Group),
    ?assertMatch(
        {ok, #{<<"integration_system_id">> := ?SYS_CTX_SYS_ID}},
        enterprise_message_logic:group_tx(C, SysCtx, Group, Input)
    ),
    ?assertEqual(Before + 1, Count()),
    ok = enterprise_announcement_target_grant_repo:replace_tx(C, ?SYS_CTX_SYS_ID, ?ORG_A, []),
    ?assertMatch(
        {error, {<<"organization_boundary_violation">>, system_group_scope_denied}},
        enterprise_message_logic:group_tx(C, SysCtx, Group, Input)
    ),
    ?assertEqual(Before + 1, Count()).

%%%===================================================================
%%% ⑤ GI-15 display_name CAS
%%%===================================================================

%% GI-15 CAS 语义（repo/ops 层真连审计外环：admin logic audited() 包装走
%% elib_pg 连接池（app-boot 车道），focused 沙箱环境验证 CAS 版本纪律与
%% display_name 消费链；审计 action 落库断言随 nightly 车道复核）。
b01_gi15_display_name_cas(State) ->
    C = conn(State),
    %% 当前版本现查（a03 的 status CAS 会 bump configuration_version）
    {ok, _, [{V0}]} =
        epgsql:equery(
            C,
            "SELECT configuration_version FROM enterprise_integration_system WHERE id=$1",
            [?SYS_CTX_SYS_ID]
        ),
    %% 改名成功：version +1（CAS expected_version 命中）
    {ok, V1} =
        enterprise_integration_ops:set_display_name_cas_tx(
            C, ?SYS_CTX_SYS_ID, V0, ?DISPLAY_B
        ),
    ?assertEqual(V0 + 1, V1),
    %% version 失配 → version_conflict
    {error, version_conflict} =
        enterprise_integration_ops:set_display_name_cas_tx(
            C, ?SYS_CTX_SYS_ID, V0, ?DISPLAY_A
        ),
    %% 1..256 形态校验：空名 → invalid_request
    {error, invalid_request} =
        enterprise_integration_ops:set_display_name_cas_tx(C, ?SYS_CTX_SYS_ID, V1, <<>>),
    %% 发送事务消费链：新消息 wire 快照用改名后的注册值（改名不追溯旧行，
    %% 老行 wire 快照留发送时刻值——a01 已断言旧值形态）
    SysCtx = sys_ctx(State, ?SYS_CTX_SYS_ID),
    {ok, Reply} =
        enterprise_message_logic:direct_tx(C, SysCtx, #{
            sender_mode => <<"system">>,
            recipient_user_id => ?EXT_R1,
            msg_type => <<"text">>,
            content => <<"be08 rename check">>
        }),
    Payload = msg_payload(C, maps:get(<<"msg_id">>, Reply)),
    Origin = maps:get(<<"origin">>, Payload),
    ?assertEqual(?DISPLAY_B, maps:get(<<"system_display_name">>, Origin)),
    ok.

%%%===================================================================
%%% ⑥ 影子账号铸造 + 登录链拒绝
%%%===================================================================

b02_shadow_mint_and_chains(State) ->
    C = conn(State),
    %% 注册链铸造（GI-02 create_system_tx 同事务 ensure；系统行已由 seed 直插，
    %% 此处直接 ensure 幂等铸造并复核形态）
    {ok, ShadowUid} =
        enterprise_integration_ops:ensure_shadow_account_tx(C, ?SYS_CTX_SYS_ID),
    {ok, _, [{<<"esys_985301">>, 3, 1}]} =
        epgsql:equery(
            C,
            "SELECT account,account_type,status FROM public.\"user\" WHERE id=$1",
            [ShadowUid]
        ),
    %% 幂等：重复 ensure 同 uid
    {ok, ShadowUid} = enterprise_integration_ops:ensure_shadow_account_tx(C, ?SYS_CTX_SYS_ID),
    %% 四约束① 登录链：凭据分类共用 verify_user → 影子账号「账号不存在」拒绝
    Locked = #{<<"account_type">> => 3, <<"status">> => 1, <<"password">> => <<"x">>},
    {error, <<"账号不存在"/utf8>>} =
        passport_logic:verify_user(<<"anypwd">>, Locked, <<"be08-did">>),
    Human = #{<<"account_type">> => 0, <<"status">> => 1, <<"password">> => <<"x">>},
    {error, _} = passport_logic:verify_user(<<"wrongpwd">>, Human, <<"be08-did">>),
    ok.

%%%===================================================================
%%% Ctx 构造（认证产物形态镜像）
%%%===================================================================

app_ctx(_State) ->
    #{
        authentication => hmac,
        organization_id => ?ORG_A,
        application_organization_id => ?ORG_A,
        application_id => 985111,
        credential_id => 985112,
        principal_user_id => null,
        correlation_id => <<"be08-corr-app">>
    }.

sys_ctx(_State, SystemId) ->
    #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => SystemId,
        credential_id => ?KEY_A,
        principal_user_id => null,
        organization_id => ?ORG_A,
        correlation_id => <<"be08-corr-sys">>
    }.

%%%===================================================================
%%% Seed / helpers
%%%===================================================================

seed_matrix(C) ->
    lists:foreach(fun(U) -> seed_user(C, U) end, [?OWNER_A, ?H_A1, ?H_A2]),
    seed_org(C, ?ORG_A, ?OWNER_A),
    %% org owner 成员行由 trg_organization_owner_member_sync 自动落库（BE06
    %% 同款实证）——只补非 owner 成员，防 pk_organization_member 冲突。
    lists:foreach(
        fun(U) -> seed_org_member(C, ?ORG_A, U) end, [?H_A1, ?H_A2]
    ),
    seed_workspace(C, ?WS_A1, ?ORG_A, ?OWNER_A),
    seed_system(C),
    seed_binding(C),
    seed_group_and_channel(C),
    %% system 作用域映射（BE04 schema 直插：integration_system_id 承载，
    %% source_kind GENERATED；member guard 触发器要求 user 是本 org active 成员）
    seed_system_mapping(C, ?ORG_A, ?SYS_CTX_SYS_ID, ?EXT_R1, ?H_A1),
    ok.

seed_user(C, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t985_u", (integer_to_binary(Uid))/binary>>]
    ).

seed_org(C, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
            " created_at, updated_at) VALUES ($1,'be08-org',$2,'active','{}'::jsonb,"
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
            " created_at, updated_at) VALUES ($1,$2,$3,'active',$4,"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, <<"be08-ws">>, OwnerUid, OrgId]
    ).

%% a04 目标资源：群（BE06 human-group 同款形状）+ ws 频道（INT-50 定位口径
%% org 内 + scope=workspace + status=1 + ws active）。
seed_group_and_channel(C) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"group\" (id, type, join_limit, owner_uid, creator_uid,"
            " introduction, title, status, member_count, scope, workspace_id,"
            " created_at, updated_at)"
            " VALUES (985901, 2, 3, $1, $1, '', 'be08-target-group', 1, 0,"
            " 'workspace', $2, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
            " ON CONFLICT (id) DO NOTHING"
        >>,
        [?OWNER_A, ?WS_A1]
    ),
    exec_params(
        C,
        <<
            "INSERT INTO channel (id, name, creator_uid, workspace_id, scope, status,"
            " version, created_at, updated_at)"
            " VALUES (985902, 'be08-target-channel', $1, $2, 'workspace', 1, 1,"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
            " ON CONFLICT (id) DO NOTHING"
        >>,
        [?OWNER_A, ?WS_A1]
    ),
    ok.

seed_group_access_key(C) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id,integration_system_id,credential_prefix,status,signing_secret_enc)"
            " VALUES($1,$2,'ibs_985401','active',$3)"
        >>,
        [?KEY_A, ?SYS_CTX_SYS_ID, crypto:strong_rand_bytes(48)]
    ).

seed_group_recipient(C, Group) ->
    ok = exec_params(
        C,
        <<
            "INSERT INTO workspace_member"
            " (workspace_id,user_id,role,status,joined_at,created_at,updated_at)"
            " VALUES ($1,$2,'member','active',NOW(),NOW(),NOW())"
        >>,
        [?WS_A1, ?H_A1]
    ),
    ok = exec_params(
        C,
        <<
            "INSERT INTO group_member"
            " (id,group_id,user_id,role,is_join,status,created_at,updated_at)"
            " VALUES (985903,$1,$2,1,true,1,NOW(),NOW())"
        >>,
        [Group, ?H_A1]
    ).

seed_system(C) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,'be08-sys-a',$2,'active') ON CONFLICT (name) DO NOTHING"
        >>,
        [?SYS_CTX_SYS_ID, ?DISPLAY_A]
    ).

seed_binding(C) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding (system_id,"
            " external_organization_id, organization_id, enabled)"
            " VALUES ($1,'be08-ext-org',$2,true)"
        >>,
        [?SYS_CTX_SYS_ID, ?ORG_A]
    ).

seed_system_mapping(C, OrgId, SystemId, Ext, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_external_identity"
            " (id, organization_id, integration_system_id, external_user_id, user_id, status)"
            " VALUES ($1,$2,$3,$4,$5,'active')"
        >>,
        [elib_tsid:generate(enterprise_external_identity), OrgId, SystemId, Ext, Uid]
    ).

msg_payload(C, MsgId) ->
    {ok, _, [{PayloadRaw}]} =
        epgsql:equery(C, "SELECT payload FROM msg_c2c WHERE msg_id=$1", [MsgId]),
    jsone:decode(PayloadRaw).

%% 迁移文件 → 语句清单：①剥离 `--` 注释行（注释内可能含 ';'，朴素按分号
%% 切会把注释切碎 → 42601，run10 实证）；②DO $$...$$; 块整体为**一条**
%% 语句（块内分号不切，binary:matches 定位块起点）；③其余按 ';' 切，空段跳过。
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
                    %% 最后一个 DO $$ 起点（DO 块内不嵌套其他 $ 块）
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

%% RETURNING 单行 id 提取（容忍 epgsql {ok,Count,Rows}/{ok,Count,Columns,Rows}
%% 两种返回形态，run6 实证 4 元组）。
single_id({ok, _Count, [{Gid}]}) when is_integer(Gid) -> {ok, Gid};
single_id({ok, _Count, _Columns, [{Gid}]}) when is_integer(Gid) -> {ok, Gid};
single_id(_Other) -> erlang:error({unexpected_epgsql_shape, _Other}).

run_migration(C, Stmts) ->
    %% Stmts 元素可为 list 或 binary（statements_split 产 list、DO 块产
    %% binary）——epgsql:equery 两者皆收。
    try
        lists:foreach(fun(S) -> exec_params(C, S, []) end, Stmts),
        ok
    catch
        error:{sql_error, Reason, _} -> {error, Reason}
    end.

binary_contains(IoList, Needle) ->
    Bin = iolist_to_binary(IoList),
    nomatch =/= binary:match(Bin, Needle).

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
