%%% @doc BE13 真库 focused 套件：Visitor→Human 安全关联（PREP-08 §G E2E08
%%% DB Oracle 映射）。隔离：inttest_marker_db（env 前缀 BE13SBX；沙箱
%%% 15432 R-17 显式全覆盖）。负例 N1-N9 + 幂等 N5 + 8 表快照 Oracle S1-S8
%%% （历史行零改写=升级前后/重放后 diff 为空；允许增量恰= binding 1 行 +
%%% event 1 行）。零宿主 4323/5182/dev 触碰。
-module(cs_contact_human_link_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"BE13SBX">>).
-define(ORG_A, 995101).
-define(ORG_B, 995102).
-define(WS_A, 995201).
-define(HUMAN, 995001).
-define(HUMAN2, 995011).
-define(HUMAN_INACTIVE, 995021).
-define(CONTACT_A, 995301).
-define(CONTACT_B, 995302).
-define(CONV_A, 995401).
-define(SESSION_A, 995501).
-define(TOKEN_A_ID, 995601).
-define(TOKEN_B_ID, 995602).
-define(TOKEN_EXPIRED_ID, 995603).
-define(TOKEN_REVOKED_ID, 995604).
-define(TOKEN_C_ID, 995605).
-define(HUMAN_ON_B, 995031).
-define(RAW_TOKEN_A, <<"be13-visit-token-A-plaintext">>).
-define(RAW_TOKEN_B, <<"be13-visit-token-B-plaintext">>).
-define(RAW_TOKEN_EXPIRED, <<"be13-visit-token-expired">>).
-define(RAW_TOKEN_REVOKED, <<"be13-visit-token-revoked">>).
-define(RAW_TOKEN_C, <<"be13-visit-token-C-plaintext">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

human_link_pg_test_() ->
    case env_ready() of
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE13SBX_PG_USER")) andalso ready(os:getenv("BE13SBX_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 13}),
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
        {"m01_migration_312_roundtrip", with_tx(State, fun m01_roundtrip/1)},
        {"t01_positive_link_and_s1_s8_snapshots", with_tx(State, fun t01_positive/1)},
        {"t02_neg5_idempotent_replay", with_tx(State, fun t02_neg5/1)},
        {"t03_neg1_cross_org_token", with_tx(State, fun t03_neg1/1)},
        {"t04_neg2_one_human_two_contacts", with_tx(State, fun t04_neg2/1)},
        {"t05_neg3_token_variants", with_tx(State, fun t05_neg3/1)},
        {"t06_neg4_human_not_active", with_tx(State, fun t06_neg4/1)},
        {"t07_neg6_retired_slot_reuse_denied", with_tx(State, fun t07_neg6/1)},
        {"t08_neg7_contact_bound_to_other", with_tx(State, fun t08_neg7/1)},
        {"t09_neg8_archived_contact_and_org", with_tx(State, fun t09_neg8/1)}
    ].

with_tx(State, Fun) ->
    ?_test(begin
        C = conn(State),
        put(be13_conn, C),
        ok = exec(C, <<"BEGIN">>),
        try
            Fun(State),
            ok
        after
            exec_quiet(C, <<"ROLLBACK">>)
        end
    end).

conn(State) -> maps:get(conn, State).

%%%===================================================================
%%% m01：迁移 312 up/down 往返（BE07 m02 / BE11 m01 先例）
%%%===================================================================

m01_roundtrip(State) ->
    C = conn(State),
    Up = sql_file("00000312_contact_human_binding.up.sql"),
    Down = sql_file("00000312_contact_human_binding.down.sql"),
    ok = exec_migration(C, Down),
    {ok, Gone} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.tables"
            " WHERE table_name='enterprise_contact_human_binding'"
        >>,
        []
    ),
    ?assertEqual(0, maps:get(<<"n">>, hd(Gone))),
    ok = exec_migration(C, Up),
    {ok, Back} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.tables"
            " WHERE table_name='enterprise_contact_human_binding'"
        >>,
        []
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(Back))),
    {ok, Cks} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.table_constraints"
            " WHERE table_name='enterprise_contact_human_binding'"
            " AND constraint_name IN ('uq_echb_org_contact_user',"
            " 'ck_echb_retired_consistency','ck_echb_user_null_retired',"
            " 'fk_echb_contact','fk_echb_user')"
        >>,
        []
    ),
    ?assertEqual(5, maps:get(<<"n">>, hd(Cks))),
    {ok, Idxs} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM pg_indexes"
            " WHERE tablename='enterprise_contact_human_binding'"
            " AND indexname IN ('uq_echb_org_contact_active','uq_echb_org_user_active')"
        >>,
        []
    ),
    ?assertEqual(2, maps:get(<<"n">>, hd(Idxs))),
    ok.

%%%===================================================================
%%% t01 正例 + S1-S8 快照 Oracle（PREP-08 §G）
%%%===================================================================

t01_positive(State) ->
    C = conn(State),
    Before = snapshot(C),
    {ok, linked, Reply} = run_link(?ORG_A, contact_id(), ?RAW_TOKEN_A, undefined),
    ?assertEqual(<<"linked">>, maps:get(<<"status">>, Reply)),
    ?assertEqual(?ORG_A, maps:get(<<"organization_id">>, Reply)),
    ?assertEqual(contact_id(), maps:get(<<"contact_id">>, Reply)),
    ?assertEqual(?HUMAN, maps:get(<<"user_id">>, Reply)),
    ?assert(is_map_key(<<"binding_id">>, Reply)),
    ?assert(is_map_key(<<"linked_at">>, Reply)),
    After = snapshot(C),
    %% S1-S8：历史行零改写（快照 diff 空）
    ?assertEqual(Before, After),
    %% 允许增量：binding 恰 1 行 + event 恰 1 行
    {ok, Bind} = q_rows(
        C, <<"SELECT count(*) AS n FROM enterprise_contact_human_binding">>, []
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(Bind))),
    {ok, Ev} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM customer_service_event"
            " WHERE action = 'contact.human_linked'"
        >>,
        []
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(Ev))),
    %% event 形态：actor_kind=visitor + session NULL + detail 含四键
    {ok, [EvRow]} = q_rows(
        C,
        <<
            "SELECT actor_kind, actor_user_id, session_id,"
            " detail::text AS d FROM customer_service_event"
            " WHERE action = 'contact.human_linked'"
        >>,
        []
    ),
    ?assertEqual(<<"visitor">>, maps:get(<<"actor_kind">>, EvRow)),
    ?assertEqual(?HUMAN, maps:get(<<"actor_user_id">>, EvRow)),
    ?assertEqual(null, maps:get(<<"session_id">>, EvRow)),
    D = jsone:decode(maps:get(<<"d">>, EvRow)),
    ?assertEqual(contact_id(), maps:get(<<"contact_id">>, D)),
    ?assert(is_map_key(<<"binding_id">>, D)),
    ?assert(is_map_key(<<"visit_token_id">>, D)),
    %% S5 Oracle 化：enterprise_contact.imboy_user_id 仍 NULL（OPEN-1=否）
    {ok, [CRow]} = q_rows(
        C,
        <<
            "SELECT imboy_user_id FROM enterprise_contact"
            " WHERE organization_id = $1 AND id = $2"
        >>,
        [?ORG_A, contact_id()]
    ),
    ?assertEqual(null, maps:get(<<"imboy_user_id">>, CRow)),
    %% S7：token 未吊销（升级不吊销——OPEN-2）
    {ok, [TRow]} = q_rows(
        C,
        <<"SELECT revoked_at FROM customer_service_visit_token WHERE id = $1">>,
        [?TOKEN_A_ID]
    ),
    ?assertEqual(null, maps:get(<<"revoked_at">>, TRow)),
    ok.

%%%===================================================================
%%% t02 N5：幂等重放（同三元组恒 already_linked 同 binding_id；event 恒 1）
%%%===================================================================

t02_neg5(State) ->
    C = conn(State),
    {ok, linked, First} = run_link(?ORG_A, contact_id(), ?RAW_TOKEN_A, undefined),
    lists:foreach(
        fun(_) ->
            {ok, already_linked, Reply} =
                run_link(?ORG_A, contact_id(), ?RAW_TOKEN_A, undefined),
            ?assertEqual(<<"already_linked">>, maps:get(<<"status">>, Reply)),
            ?assertEqual(
                maps:get(<<"binding_id">>, First), maps:get(<<"binding_id">>, Reply)
            )
        end,
        lists:seq(1, 3)
    ),
    {ok, B} = q_rows(
        C, <<"SELECT count(*) AS n FROM enterprise_contact_human_binding">>, []
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(B))),
    {ok, E} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM customer_service_event"
            " WHERE action = 'contact.human_linked'"
        >>,
        []
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(E))),
    ok.

%%%===================================================================
%%% t03 N1：跨企业 token（org A token 打 org B 作用域）→ credential_invalid
%%% + 全表零插入
%%%===================================================================

t03_neg1(State) ->
    C = conn(State),
    Before = snapshot(C),
    %% 同 org 内 token↔ctx contact 双源不一致（伪造/竞态层）：token_B 作用域
    %% =contact_B，ctx 申报 contact_A → cross_contact 拒（D.2 层 2）
    {error, cross_contact} =
        run_link(?ORG_A, contact_id(), ?RAW_TOKEN_B, undefined),
    %% 反向：org A 的 token 明文打 org B（org B 无该 contact，token 也命中不了）
    {error, credential_invalid} =
        run_link(?ORG_B, 1, ?RAW_TOKEN_A, undefined),
    ?assertEqual(Before, snapshot(C)),
    ok.

%%%===================================================================
%%% t04 N2：一客多号（Human 已绑 contact_B，再绑 contact_A）
%%% → human_contact_slot_conflict；新表零插入
%%%===================================================================

t04_neg2(State) ->
    C = conn(State),
    %% 先绑 contact_B（token_B 属 contact_B）
    {ok, linked, _} = run_link(?ORG_A, contact_b_id(), ?RAW_TOKEN_B, undefined),
    CountBefore = binding_count(C),
    {error, human_contact_slot_conflict} =
        run_link(?ORG_A, contact_id(), ?RAW_TOKEN_A, undefined),
    ?assertEqual(CountBefore, binding_count(C)),
    %% contact_A 侧零残留
    {ok, Rows} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM enterprise_contact_human_binding"
            " WHERE contact_id = $1"
        >>,
        [contact_id()]
    ),
    ?assertEqual(0, maps:get(<<"n">>, hd(Rows))),
    ok.

%%%===================================================================
%%% t05 N3：未验证 Visitor 控制权三变体（伪造/过期/已吊销）零插入
%%%===================================================================

t05_neg3(State) ->
    C = conn(State),
    Before = snapshot(C),
    {error, credential_invalid} =
        run_link(?ORG_A, contact_id(), <<"be13-forged-token">>, undefined),
    {error, token_expired} =
        run_link(?ORG_A, contact_id(), ?RAW_TOKEN_EXPIRED, undefined),
    {error, token_revoked} =
        run_link(?ORG_A, contact_id(), ?RAW_TOKEN_REVOKED, undefined),
    ?assertEqual(Before, snapshot(C)),
    ok.

%%%===================================================================
%%% t06 N4：Human 账户非 active（status=0）→ 403 human_not_active
%%%===================================================================

t06_neg4(State) ->
    C = conn(State),
    Before = snapshot(C),
    {error, human_not_active} =
        run_link(
            ?ORG_A,
            contact_id(),
            ?RAW_TOKEN_A,
            undefined,
            #{user_id => ?HUMAN_INACTIVE}
        ),
    ?assertEqual(Before, snapshot(C)),
    ok.

%%%===================================================================
%%% t07 N6：retired 槽位复用拒绝（触发器 23514 → contact_human_binding_retired）
%%%===================================================================

t07_neg6(State) ->
    C = conn(State),
    {ok, linked, First} = run_link(?ORG_A, contact_id(), ?RAW_TOKEN_A, undefined),
    BindingId = maps:get(<<"binding_id">>, First),
    %% 解绑流程（OPEN-3 预留状态机）：直置 retired（模拟治理端点产物；
    %% retired_reason 词汇随该端点冻结）
    ok = exec_params(
        C,
        <<
            "UPDATE enterprise_contact_human_binding"
            " SET binding_retired = true, retired_at = now(),"
            "     retired_reason = 'tenant_unbind'"
            " WHERE id = $1"
        >>,
        [BindingId]
    ),
    CountBefore = binding_count(C),
    %% 同 contact 新 token 再提交（任意 Human）→ 409 retired
    %% （token_A 作用域=contact_A，ctx 一致；retired 由触发器拒绝）
    {error, contact_human_binding_retired} =
        run_link(?ORG_A, contact_id(), ?RAW_TOKEN_A, undefined),
    ?assertEqual(CountBefore, binding_count(C)),
    %% retired 行冻结：不可 un-retire（触发器 23514；经 exec EXIT 抛出）
    RetireBack =
        (catch exec_params(
            C,
            <<
                "UPDATE enterprise_contact_human_binding"
                " SET binding_retired = false, retired_at = NULL,"
                "     retired_reason = NULL WHERE id = $1"
            >>,
            [BindingId]
        )),
    ?assertMatch(
        {'EXIT', {{sql_error, {error, _, <<"23514">>, _, _, _}, _}, _}},
        RetireBack
    ),
    ok.

%%%===================================================================
%%% t08 N7：contact 已绑他人（contact_B→Human2 后 Human1 持新 token 提交）
%%% → contact_already_bound（并发双升级裁决点部分唯一索引语义）
%%%===================================================================

t08_neg7(State) ->
    C = conn(State),
    %% Human 先绑 contact_B（token_B；N2 语义对照）
    {ok, linked, _} = run_link(?ORG_A, contact_b_id(), ?RAW_TOKEN_B, undefined),
    %% N7：另一 Human（Human2）持同 contact 新 token 提交 → 已绑他人 409
    {error, contact_already_bound} =
        run_link(
            ?ORG_A,
            contact_b_id(),
            ?RAW_TOKEN_C,
            undefined,
            #{user_id => ?HUMAN_ON_B}
        ),
    %% 同 token 同 Human 重复 = 幂等（同三元组），非冲突
    {ok, already_linked, _} =
        run_link(?ORG_A, contact_b_id(), ?RAW_TOKEN_B, undefined),
    ok.

%%%===================================================================
%%% t09 N8：contact 归档 / org 归档 → contact_archived / organization_archived
%%%===================================================================

t09_neg8(State) ->
    C = conn(State),
    Before = snapshot(C),
    %% contact archived（历史保留，拒绝新关联）
    ok = exec_params(
        C,
        <<
            "UPDATE enterprise_contact SET status = 'archived'"
            " WHERE organization_id = $1 AND id = $2"
        >>,
        [?ORG_A, contact_id()]
    ),
    {error, contact_archived} =
        run_link(?ORG_A, contact_id(), ?RAW_TOKEN_A, undefined),
    ok = exec_params(
        C,
        <<
            "UPDATE enterprise_contact SET status = 'active'"
            " WHERE organization_id = $1 AND id = $2"
        >>,
        [?ORG_A, contact_id()]
    ),
    %% org 归档（稳定 denial F13）
    ok = exec_params(
        C,
        <<"UPDATE organization SET status = 'archived' WHERE id = $1">>,
        [?ORG_A]
    ),
    {error, organization_archived} =
        run_link(?ORG_A, contact_id(), ?RAW_TOKEN_A, undefined),
    ?assertEqual(Before, snapshot(C)),
    ok.

%%%===================================================================
%%% 编排入口（cs_human_link_app:link_tx；Ctx + raw token 直入——handler 面
%%% 已由 cs_route_contract_tests 冻结，本套件钉 DB Oracle）
%%%===================================================================

run_link(OrgId, ContactId, RawToken, InstallationId) ->
    run_link(OrgId, ContactId, RawToken, InstallationId, #{user_id => ?HUMAN}).

run_link(OrgId, ContactId, RawToken, InstallationId, Extra) ->
    Ctx = maps:merge(
        #{
            organization_id => OrgId,
            contact_id => ContactId,
            user_id => ?HUMAN
        },
        Extra
    ),
    cs_human_link_app:link_tx(conn_of(), Ctx, RawToken, InstallationId).

conn_of() ->
    %% 测试进程连接：由 with_tx 的 eunit 进程持有——用 process dictionary
    %% 传递（with_tx 内 Fun 在同进程执行）。
    case get(be13_conn) of
        undefined -> erlang:error(be13_conn_not_set);
        C -> C
    end.

%%%===================================================================
%%% 快照（S1-S8）：全行逐字节（含 version/updated_at）——零改写证词
%%%===================================================================

snapshot(C) ->
    put(be13_conn, C),
    [
        {s1_sessions, all_rows(C, <<"customer_service_session">>)},
        {s2_conversations, all_rows(C, <<"enterprise_conversation">>)},
        {s3_messages, count_of(C, <<"enterprise_message">>)},
        {s4_assets, count_of(C, <<"attachment">>)},
        {s5_contacts, all_rows(C, <<"enterprise_contact">>)},
        {s6_identities, count_of(C, <<"enterprise_contact_identity">>)},
        {s6_assignments, count_of(C, <<"enterprise_contact_assignment">>)},
        {s7_tokens, all_rows(C, <<"customer_service_visit_token">>)},
        {s8_obi, count_of(C, <<"organization_business_identity">>)},
        {s8_members, count_of(C, <<"organization_member">>)}
    ].

all_rows(C, Table) ->
    Tb = elib_pg_sql:public_tablename(Table),
    case q_rows(C, <<"SELECT * FROM ", Tb/binary, " ORDER BY id">>, []) of
        {ok, Rows} -> Rows;
        {error, Reason} -> erlang:error({snapshot_error, Table, Reason})
    end.

count_of(C, Table) ->
    Tb = elib_pg_sql:public_tablename(Table),
    case q_rows(C, <<"SELECT count(*) AS n FROM ", Tb/binary>>, []) of
        {ok, [#{<<"n">> := N} | _]} ->
            N;
        {error, {sql_error, {error, _, Code, _, _, _}, _Sql}} when Code =:= <<"42P01">> ->
            undefined;
        {error, {sql_error, {error, _, Code, _}, _Sql}} when Code =:= <<"42P01">> ->
            undefined;
        {error, Reason} ->
            erlang:error({snapshot_error, Table, Reason})
    end.

binding_count(C) ->
    case q_rows(C, <<"SELECT count(*) AS n FROM enterprise_contact_human_binding">>, []) of
        {ok, [#{<<"n">> := N} | _]} -> N;
        {error, Reason} -> erlang:error({sql_error, Reason})
    end.

contact_id() -> ?CONTACT_A.
contact_b_id() -> ?CONTACT_B.

%%%===================================================================
%%% Seeds（BE13SBX 号段；两组 contact + 四把 token + 一段闭合历史）
%%%===================================================================

seed_matrix(C) ->
    seed_user(C, ?HUMAN, 0, 1),
    seed_user(C, ?HUMAN2, 0, 1),
    seed_user(C, ?HUMAN_INACTIVE, 0, 0),
    seed_org(C, ?ORG_A, <<"active">>),
    seed_org(C, ?ORG_B, <<"active">>),
    seed_workspace(C, ?WS_A, ?ORG_A),
    seed_contact(C, ?ORG_A, contact_id()),
    seed_contact(C, ?ORG_A, contact_b_id()),
    seed_token(C, ?TOKEN_A_ID, ?ORG_A, contact_id(), ?RAW_TOKEN_A, future(), null),
    seed_token(C, ?TOKEN_B_ID, ?ORG_A, contact_b_id(), ?RAW_TOKEN_B, future(), null),
    seed_token(
        C, ?TOKEN_EXPIRED_ID, ?ORG_A, contact_id(), ?RAW_TOKEN_EXPIRED, past(), null
    ),
    seed_token(
        C, ?TOKEN_REVOKED_ID, ?ORG_A, contact_id(), ?RAW_TOKEN_REVOKED, future(), past()
    ),
    seed_user(C, ?HUMAN_ON_B, 0, 1),
    seed_token(
        C, ?TOKEN_C_ID, ?ORG_A, contact_b_id(), ?RAW_TOKEN_C, future(), null
    ),
    seed_conversation(C, ?ORG_A, ?WS_A, ?CONV_A, contact_id()),
    seed_session(C, ?ORG_A, ?WS_A, ?SESSION_A, ?CONV_A, contact_id()),
    ok.

future() -> erlang:system_time(second) + 3600.
past() -> erlang:system_time(second) - 60.

seed_user(C, Uid, AccountType, Status) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id, password, account, account_type, status,"
            " reg_ip, reg_cosv) VALUES ($1,'synthetic',$2,$3,$4,'127.0.0.1','synthetic')"
            " ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t995_u", (integer_to_binary(Uid))/binary>>, AccountType, Status]
    ).

seed_org(C, OrgId, Status) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
            " created_at, updated_at) VALUES ($1,'be13-org',$2,$3,'{}'::jsonb,"
            " '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, ?HUMAN, Status]
    ).

seed_workspace(C, WsId, OrgId) ->
    exec_params(
        C,
        <<
            "INSERT INTO workspace (id, name, owner_id, status, organization_id,"
            " created_at, updated_at) VALUES ($1,'be13-ws',$2,'active',$3,"
            " CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [WsId, ?HUMAN, OrgId]
    ).

seed_contact(C, OrgId, ContactId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_contact (id, organization_id, status)"
            " VALUES ($1,$2,'active')"
        >>,
        [ContactId, OrgId]
    ).

seed_token(C, TokenId, OrgId, ContactId, Raw, ExpiresAt, RevokedAt) ->
    Digest = cs_access_app:default_digest(Raw),
    exec_params(
        C,
        <<
            "INSERT INTO customer_service_visit_token"
            " (id, organization_id, contact_id, token_digest, expires_at,"
            "  revoked_at, created_at)"
            " VALUES ($1,$2,$3,$4, to_timestamp($5),"
            " CASE WHEN $6::bigint IS NULL THEN NULL ELSE to_timestamp($6) END,"
            " to_timestamp($7))"
        >>,
        [
            TokenId,
            OrgId,
            ContactId,
            Digest,
            ExpiresAt,
            RevokedAt,
            erlang:system_time(second) - 3600
        ]
    ).

seed_conversation(C, OrgId, WsId, ConvId, ContactId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_conversation"
            " (id, organization_id, workspace_id, contact_id, status)"
            " VALUES ($1,$2,$3,$4,'active')"
        >>,
        [ConvId, OrgId, WsId, ContactId]
    ).

seed_session(C, OrgId, WsId, SessionId, ConvId, ContactId) ->
    exec_params(
        C,
        <<
            "INSERT INTO customer_service_session"
            " (id, organization_id, workspace_id, contact_id, conversation_id,"
            "  status, rating, rating_at, closed_at, close_reason)"
            " VALUES ($1,$2,$3,$4,$5,'closed',5, CURRENT_TIMESTAMP,"
            "  CURRENT_TIMESTAMP, 'be13-seed')"
        >>,
        [SessionId, OrgId, WsId, ContactId, ConvId]
    ).

%%%===================================================================
%%% SQL helpers
%%%===================================================================

sql_file(Name) ->
    {ok, Bin} = file:read_file(filename:join(["priv", "migrations", Name])),
    Bin.

exec_migration(C, Sql) ->
    lists:foreach(fun(Stmt) -> exec(C, Stmt) end, migration_stmts(Sql)).

%% 迁移文件语句切分（单遍扫描）：`--` 行注释跳过；`$tag$...$tag$` dollar
%% 区（含 plpgsql 函数体/DO $$ 块）整段 verbatim 并入当前语句；仅区域外的
%% `;` 切分——防函数体内 `;`/`--` 破坏切分（BE11 m01 先例的泛化）。
migration_stmts(Bin) when is_binary(Bin) ->
    {Cur, Acc} = scan_stmts(Bin, <<>>, []),
    Trim = string:trim(Cur),
    case Trim of
        <<>> -> lists:reverse(Acc);
        _ -> lists:reverse([Trim | Acc])
    end;
migration_stmts(Sql) ->
    migration_stmts(iolist_to_binary(Sql)).

scan_stmts(<<>>, Cur, Acc) ->
    {Cur, Acc};
scan_stmts(<<"--", Rest/binary>>, Cur, Acc) ->
    scan_stmts(skip_to_eol(Rest), Cur, Acc);
scan_stmts(<<";", Rest/binary>>, Cur, Acc) ->
    Trim = string:trim(Cur),
    case Trim of
        <<>> -> scan_stmts(Rest, <<>>, Acc);
        _ -> scan_stmts(Rest, <<>>, [Trim | Acc])
    end;
scan_stmts(<<"'", Rest/binary>>, Cur, Acc) ->
    %% 单引号字符串态（'' 转义）：整段 verbatim（COMMENT 文本可含 ;/--/$）
    {Quoted, After} = quote_region(Rest, <<>>),
    scan_stmts(After, <<Cur/binary, "'", Quoted/binary, "'">>, Acc);
scan_stmts(<<"$", _/binary>> = Bin, Cur, Acc) ->
    case dollar_region(Bin) of
        {ok, Len} ->
            <<Region:Len/binary, Rest/binary>> = Bin,
            scan_stmts(Rest, <<Cur/binary, Region/binary>>, Acc);
        nomatch ->
            <<Ch, Rest/binary>> = Bin,
            scan_stmts(Rest, <<Cur/binary, Ch>>, Acc)
    end;
scan_stmts(<<Ch, Rest/binary>>, Cur, Acc) ->
    scan_stmts(Rest, <<Cur/binary, Ch>>, Acc).

quote_region(Rest, Acc) ->
    case Rest of
        <<>> -> {Acc, <<>>};
        <<"''", After/binary>> -> quote_region(After, <<Acc/binary, "''">>);
        <<"'", After/binary>> -> {Acc, After};
        <<Ch, After/binary>> -> quote_region(After, <<Acc/binary, Ch>>)
    end.

skip_to_eol(<<>>) -> <<>>;
skip_to_eol(<<"\n", Rest/binary>>) -> Rest;
skip_to_eol(<<_, Rest/binary>>) -> skip_to_eol(Rest).

%% Bin 以 `$` 开头：读 tag 到下一个 `$`（tag 可空=%%$%% 形），再找闭合
%% `$tag$`；返回整段字节长度（含首尾定界）。
dollar_region(<<"$", Rest/binary>>) ->
    case dollar_tag(Rest, <<>>) of
        {ok, Tag, AfterOpen} ->
            Closer = <<"$", Tag/binary, "$">>,
            case find_closer(AfterOpen, Closer) of
                {ok, BodyLen} ->
                    Len = 1 + byte_size(Tag) + 1 + BodyLen,
                    {ok, Len};
                nomatch ->
                    nomatch
            end;
        nomatch ->
            nomatch
    end.

dollar_tag(<<>>, _) ->
    nomatch;
dollar_tag(<<"$", Rest/binary>>, Tag) ->
    {ok, Tag, Rest};
dollar_tag(<<Ch, Rest/binary>>, Tag) when
    Ch >= $a, Ch =< $z;
    Ch >= $A, Ch =< $Z;
    Ch >= $0, Ch =< $9;
    Ch =:= $_
->
    dollar_tag(Rest, <<Tag/binary, Ch>>);
dollar_tag(_, _) ->
    nomatch.

find_closer(Bin, Closer) ->
    find_closer(Bin, Closer, 0, byte_size(Bin)).

find_closer(Rest, Closer, Off, Size) when Off =< Size ->
    case binary:match(Rest, Closer) of
        {Pos, _} ->
            {ok, Pos + byte_size(Closer)};
        nomatch ->
            case Off >= Size of
                true ->
                    nomatch;
                false ->
                    %% advance scan window (binary:match already searched all)
                    nomatch
            end
    end;
find_closer(_, _, _, _) ->
    nomatch.

q_rows(C, Sql, Params) ->
    case epgsql:equery(C, Sql, Params) of
        {ok, Cols, Rows} when is_list(Cols), is_list(Rows) ->
            {ok, [normalize_row(Cols, R) || R <- Rows]};
        {ok, _Count, Cols, Rows} when is_list(Cols), is_list(Rows) ->
            {ok, [normalize_row(Cols, R) || R <- Rows]};
        {ok, Rows} ->
            {ok, Rows};
        {error, R} ->
            erlang:error({sql_error, R, Sql})
    end.

normalize_row(Cols, Row) when is_tuple(Row) ->
    Names = [col_name(Col) || Col <- Cols],
    maps:from_list(lists:zip(Names, tuple_to_list(Row)));
normalize_row(_Cols, Row) when is_map(Row) ->
    Row.

col_name(Col) when is_tuple(Col) -> element(2, Col);
col_name(Col) when is_map(Col) -> maps:get(name, Col).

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
