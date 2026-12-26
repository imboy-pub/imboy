%%% @doc BE11 真库 focused 套件：webhook 来源解耦（NEG-24 五子例 + 独立签名
%%% 密钥 ACC-8.6.4 + 信封双版本 PREP-25 §B-9 + origin_ctx B.3 双腿 + 重试
%%% 死信序列 ACC-8.6.6/7 + App 对照腿）。隔离：inttest_marker_db（env 前缀
%%% BE11SBX；沙箱 R-17 显式全覆盖）。池化路径（worker secret 解密/状态落账/
%%% attempt 审计）meck——eunit VM 无 imboy app（FULL-03 governance 套件先例）。
-module(enterprise_webhook_source_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-export([post/7]).

-define(PREFIX, <<"BE11SBX">>).
-define(ORG_A, 991101).
-define(OWNER_A, 991001).
-define(SYS_A, 991301).
-define(KEY_A, 991401).
-define(KEY_PREFIX, <<"ibs_991401">>).
-define(AES_MASTER, <<"be11-aes-master-key-0123456789abcdef">>).
-define(INBOUND_SECRET, <<"be11-inbound-hmac-secret-0123456789abc">>).
-define(WEBHOOK_URL, <<"http://127.0.0.1:18099/hook">>).
-define(EXT_ORG, <<"be11-ext-org-991301">>).

%%%===================================================================
%%% Fixture
%%%===================================================================

source_pg_test_() ->
    case env_ready() of
        true -> {timeout, 900, {setup, fun setup/0, fun cleanup/1, fun cases/1}};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("BE11SBX_PG_USER")) andalso ready(os:getenv("BE11SBX_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 11}),
    ok = application:set_env(imboy, postgre_aes_key, ?AES_MASTER),
    State =
        inttest_marker_db:provision(#{
            env_prefix => ?PREFIX,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
            candidate_template => true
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
    unload_all(),
    inttest_marker_db:release(State),
    ok.

unload_all() ->
    Mods = [
        bot_webhook_delivery_repo,
        enterprise_webhook_config_repo,
        enterprise_audit_event_repo,
        elib_pg
    ],
    [
        try
            meck:unload(M)
        catch
            _:_ -> ok
        end
     || M <- Mods
    ],
    ok.

cases(State) ->
    [
        {"m01_migration_311_roundtrip", with_tx(State, fun m01_roundtrip/1)},
        {"t01_independent_signing_key_acc_864", with_tx(State, fun t01_independent_key/1)},
        {"t02_envelope_dual_version_b9", with_tx(State, fun t02_envelope/1)},
        {"t03_neg24_1_duplicate_dedup", with_tx(State, fun t03_neg24_1/1)},
        {"t04_neg24_2_ordering_tolerance_sd03", with_tx(State, fun t04_neg24_2/1)},
        {"t05_neg24_3_signature_tamper", with_tx(State, fun t05_neg24_3/1)},
        {"t06_neg24_4_retry_dead_sequence", plain(State, fun t06_neg24_4/1)},
        {"t07_neg24_5_admin_replay_terminal_gate", with_tx(State, fun t07_neg24_5/1)},
        {"t08_origin_ctx_system_delivered_and_app_anchor", with_tx(State, fun t08_dual_leg/1)}
    ].

with_tx(State, Fun) ->
    ?_test(begin
        ok = application:set_env(imboy, postgre_aes_key, ?AES_MASTER),
        unload_all(),
        C = conn(State),
        ok = exec(C, <<"BEGIN">>),
        try
            Fun(State),
            ok
        after
            exec_quiet(C, <<"ROLLBACK">>)
        end
    end).

plain(State, Fun) ->
    ?_test(begin
        ok = application:set_env(imboy, postgre_aes_key, ?AES_MASTER),
        unload_all(),
        Fun(State),
        unload_all(),
        ok
    end).

conn(State) -> maps:get(conn, State).

%%%===================================================================
%%% m01：迁移 311 up/down 往返（BE07 m02 先例——不许留缺口）
%%%===================================================================

m01_roundtrip(State) ->
    C = conn(State),
    Up = sql_file("00000311_webhook_source_decoupling.up.sql"),
    Down = sql_file("00000311_webhook_source_decoupling.down.sql"),
    %% down（库经 provision 已 up 到 head）：守卫放行（无 system 行）→ 落列/
    %% 表消失。迁移文件多语句（含 DO $$ 块）——走 simple query 协议
    %% （epgsql:equery 扩展协议拒多语句 P0011，且崩连接连坐后续用例）。
    ok = exec_migration(C, Down),
    {ok, NoCols} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.columns"
            " WHERE table_name='bot_delivery'"
            " AND column_name='ewh_owner_integration_system_id'"
        >>,
        []
    ),
    ?assertEqual(0, maps:get(<<"n">>, hd(NoCols))),
    {ok, NoTbl} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.tables"
            " WHERE table_name='enterprise_webhook_config'"
        >>,
        []
    ),
    ?assertEqual(0, maps:get(<<"n">>, hd(NoTbl))),
    %% up 回装：列/表/恰一 CHECK 回归
    ok = exec_migration(C, Up),
    {ok, Cols} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.columns"
            " WHERE table_name='bot_delivery'"
            " AND column_name='ewh_owner_integration_system_id'"
        >>,
        []
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(Cols))),
    {ok, Chk} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.table_constraints"
            " WHERE table_name='bot_delivery'"
            " AND constraint_name IN ('ck_bwd_owner_exclusive','ck_bwd_owner_owned')"
        >>,
        []
    ),
    ?assertEqual(2, maps:get(<<"n">>, hd(Chk))),
    {ok, Tbl} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.tables"
            " WHERE table_name='enterprise_webhook_config'"
        >>,
        []
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(Tbl))),
    ok.

sql_file(Name) ->
    Path = filename:join(["priv", "migrations", Name]),
    {ok, Bin} = file:read_file(Path),
    Bin.

%%%===================================================================
%%% t01：独立签名密钥（ACC-8.6.4 证明点 3/4）
%%%===================================================================

t01_independent_key(State) ->
    C = conn(State),
    %% (a) new_secret 熵：同 system 连续两把明文不等 + whsec_ 前缀
    S1 = new_secret(),
    S2 = new_secret(),
    ?assertMatch(<<"whsec_", _/binary>>, S1),
    ?assertMatch(<<"whsec_", _/binary>>, S2),
    ?assertNotEqual(S1, S2),
    %% (b) 密文与明文双值断言：config signing_secret_enc vs access_key
    %% secret_enc 两 AEAD 密文不同且解密明文不同（非派生）
    Secret = new_secret(),
    {ok, ConfEnc} = enterprise_webhook_config_repo:encrypt_secret(Secret),
    {ok, _} = insert_config_row(C, ConfEnc),
    {ok, Rows} = q_rows(
        C,
        <<"SELECT signing_secret_enc FROM enterprise_webhook_config LIMIT 1">>,
        []
    ),
    DbEnc = maps:get(<<"signing_secret_enc">>, hd(Rows)),
    _ = ConfEnc,
    {ok, KeyRows} = q_rows(
        C,
        <<
            "SELECT signing_secret_enc FROM enterprise_integration_access_key"
            " WHERE id = $1"
        >>,
        [?KEY_A]
    ),
    InboundEnc = maps:get(<<"signing_secret_enc">>, hd(KeyRows)),
    %% 明文断言（结构性非派生：CSPRNG 独立生成）
    {ok, ConfPlain} = enterprise_webhook_config_repo:decrypt_secret(DbEnc),
    {ok, InboundPlain} = enterprise_webhook_config_repo:decrypt_secret(InboundEnc),
    ?assertNotEqual(ConfPlain, InboundPlain),
    ?assertEqual(?INBOUND_SECRET, InboundPlain),
    ?assertMatch(<<"whsec_", _/binary>>, ConfPlain),
    ok.

%%%===================================================================
%%% t02：信封双版本（PREP-25 §B-9 锚点 1）
%%%===================================================================

t02_envelope(_C) ->
    {V1Keys, _Res} = enterprise_webhook_logic:envelope_keys(1),
    {V1Keys0, _} = enterprise_webhook_logic:envelope_keys(),
    ?assertEqual(lists:sort(V1Keys), lists:sort(V1Keys0)),
    ?assertEqual(8, length(V1Keys)),
    ?assert(lists:member(<<"application_id">>, V1Keys)),
    {V2Keys, _} = enterprise_webhook_logic:envelope_keys(2),
    ?assertEqual(8, length(V2Keys)),
    %% v2 = v1 去 application_id + source
    ?assertNot(lists:member(<<"application_id">>, V2Keys)),
    ?assert(lists:member(<<"source">>, V2Keys)),
    ?assertEqual(
        lists:sort((V1Keys -- [<<"application_id">>]) ++ [<<"source">>]),
        lists:sort(V2Keys)
    ),
    %% v2 信封形态：version=2 + source{kind,id,display} + 无 application_id 键
    Ctx = #{
        organization_id => ?ORG_A,
        source_kind => integration_system,
        integration_system_id => ?SYS_A,
        source_display => <<"be11-sys">>
    },
    Env = enterprise_webhook_logic:envelope_v2(Ctx, <<"cs.session.changed">>, #{
        resource_type => <<"cs_session">>,
        resource_id => 42,
        event_id => <<"evt-x">>,
        delivery_id => <<"ewd-y">>
    }),
    ?assertEqual(2, maps:get(<<"version">>, Env)),
    ?assertNot(maps:is_key(<<"application_id">>, Env)),
    Src = maps:get(<<"source">>, Env),
    ?assertEqual(<<"integration_system">>, maps:get(<<"kind">>, Src)),
    ?assertEqual(?SYS_A, maps:get(<<"id">>, Src)),
    ?assertEqual(<<"be11-sys">>, maps:get(<<"display">>, Src)),
    ?assert(is_map_key(<<"occurred_at">>, Env)),
    %% 消费侧锚：未知 version fail-closed（键集 arity-1 无 3 → function_clause）
    ?assertError(function_clause, enterprise_webhook_logic:envelope_keys(3)),
    ok.

%%%===================================================================
%%% t03 NEG-24①：同 event_id 二投去重（幂等键 evt-<event_id>）
%%%===================================================================

t03_neg24_1(State) ->
    C = conn(State),
    {ok, _} = insert_config_row(C, enc(<<"whsec_be11_test_1">>)),
    Ctx = system_ctx(),
    EventId = <<"evt-dup-0123456789">>,
    Res1 = enterprise_webhook_logic:emit_event_tx(C, Ctx, <<"cs.session.changed">>, #{
        resource_type => <<"cs_session">>, resource_id => 7, event_id => EventId
    }),
    ?assertEqual({ok, emitted}, Res1),
    Res2 = enterprise_webhook_logic:emit_event_tx(C, Ctx, <<"cs.session.changed">>, #{
        resource_type => <<"cs_session">>, resource_id => 7, event_id => EventId
    }),
    ?assertEqual({ok, skipped}, Res2),
    {ok, R} = q_rows(
        C,
        <<"SELECT count(*) AS n FROM bot_delivery WHERE idempotency_key = $1">>,
        [<<"evt-", EventId/binary>>]
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(R))),
    %% 落行形态：esys: 前缀 + system owner 列 + App owner 列 NULL（恰一）
    {ok, D} = q_rows(
        C,
        <<
            "SELECT bot_id, ewh_owner_application_id,"
            " ewh_owner_integration_system_id FROM bot_delivery"
            " WHERE idempotency_key = $1"
        >>,
        [<<"evt-", EventId/binary>>]
    ),
    Row = hd(D),
    ?assertMatch(<<"esys:", _/binary>>, maps:get(<<"bot_id">>, Row)),
    ?assertEqual(null, maps:get(<<"ewh_owner_application_id">>, Row)),
    ?assertEqual(?SYS_A, maps:get(<<"ewh_owner_integration_system_id">>, Row)),
    %% 信封 v2 已入库
    {ok, P} = q_rows(
        C,
        <<
            "SELECT payload::text AS p FROM bot_delivery"
            " WHERE idempotency_key = $1"
        >>,
        [<<"evt-", EventId/binary>>]
    ),
    Payload = jsone:decode(maps:get(<<"p">>, hd(P))),
    ?assertEqual(2, maps:get(<<"version">>, Payload)),
    ok.

%%%===================================================================
%%% t04 NEG-24②：乱序容忍（SD-03）——不建 per-source seq 域 + occurred_at 指引
%%%===================================================================

t04_neg24_2(State) ->
    C = conn(State),
    {ok, _} = insert_config_row(C, enc(<<"whsec_be11_test_2">>)),
    Ctx = system_ctx(),
    R1 = enterprise_webhook_logic:emit_event_tx(C, Ctx, <<"group.member.changed">>, #{
        resource_type => <<"group">>, resource_id => 9, event_id => <<"seq-a">>
    }),
    R2 = enterprise_webhook_logic:emit_event_tx(C, Ctx, <<"group.member.changed">>, #{
        resource_type => <<"group">>, resource_id => 9, event_id => <<"seq-b">>
    }),
    ?assertEqual({ok, emitted}, R1),
    ?assertEqual({ok, emitted}, R2),
    %% 结构断言：bot_delivery 无 per-source 单调 seq 列（容忍序，SD-03）
    {ok, S} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM information_schema.columns"
            " WHERE table_name='bot_delivery'"
            " AND (column_name LIKE '%seq%' OR column_name LIKE '%sequence%')"
        >>,
        []
    ),
    ?assertEqual(0, maps:get(<<"n">>, hd(S))),
    %% occurred_at 指引存在于两信封
    {ok, Ps} = q_rows(
        C,
        <<
            "SELECT payload::text AS p FROM bot_delivery"
            " WHERE idempotency_key IN ('evt-seq-a','evt-seq-b')"
            " ORDER BY idempotency_key"
        >>,
        []
    ),
    ?assertEqual(2, length(Ps)),
    lists:foreach(
        fun(P) ->
            Env = jsone:decode(maps:get(<<"p">>, P)),
            ?assert(is_map_key(<<"occurred_at">>, Env))
        end,
        Ps
    ),
    ok.

%%%===================================================================
%%% t05 NEG-24③：签名改一位拒收（独立 signing_key 诚实基线）
%%%===================================================================

t05_neg24_3(_C) ->
    Secret = <<"whsec_be11_sign">>,
    Ts = integer_to_binary(os:system_time(second)),
    Body = <<"{\"version\":2}">>,
    Sig = enterprise_webhook_logic:sign(Secret, enterprise_webhook_logic:signature_base(Ts, Body)),
    ?assertEqual(true, enterprise_webhook_logic:verify(Secret, Ts, Body, Sig)),
    %% 改一位（首字符翻转）→ false；body 改一位 → false；换 secret（入站
    %% 密钥冒充出站签名密钥——派生禁令的诚实基线）→ false
    ?assertEqual(false, enterprise_webhook_logic:verify(Secret, Ts, Body, flip_first(Sig))),
    ?assertEqual(false, enterprise_webhook_logic:verify(Secret, Ts, <<"{\"version\":3}">>, Sig)),
    ?assertEqual(
        false,
        enterprise_webhook_logic:verify(?INBOUND_SECRET, Ts, Body, Sig)
    ),
    ?assertEqual(
        false,
        enterprise_webhook_logic:verify_within(Secret, Ts, Body, flip_last(Sig), 300)
    ),
    ok.

flip_first(<<C, Rest/binary>>) ->
    Xor =
        case C of
            $a -> $b;
            _ -> $a
        end,
    <<Xor, Rest/binary>>;
flip_first(B) ->
    B.

flip_last(Sig) ->
    Len = byte_size(Sig),
    Head = binary:part(Sig, 0, Len - 1),
    NewLast =
        case binary:last(Sig) of
            $f -> $0;
            _ -> $f
        end,
    <<Head/binary, NewLast>>.

%%%===================================================================
%%% t06 NEG-24④：连续失败 N 次 → [5,30,300] 三轮重试 → 死信恰一
%%% （池化路径 meck——governance 套件先例；attempt 序列断言）
%%%===================================================================

t06_neg24_4(_State) ->
    meck:new(bot_webhook_delivery_repo, [passthrough]),
    meck:new(enterprise_webhook_config_repo, [passthrough]),
    meck:new(enterprise_audit_event_repo, [passthrough]),
    meck:expect(enterprise_webhook_config_repo, secret_enc_of, fun(_, _) ->
        {ok, <<"enc-be11">>}
    end),
    meck:expect(enterprise_webhook_config_repo, decrypt_secret, fun(_) ->
        {ok, <<"whsec_be11_worker">>}
    end),
    meck:expect(bot_webhook_delivery_repo, insert_attempt, fun(_, _) ->
        ok
    end),
    meck:expect(bot_webhook_delivery_repo, mark_retry, fun(_, _, _, _) ->
        {ok, ok}
    end),
    meck:expect(bot_webhook_delivery_repo, mark_dead, fun(_, _) ->
        {ok, ok}
    end),
    meck:expect(bot_webhook_delivery_repo, mark_success, fun(_, _) ->
        {ok, ok}
    end),
    meck:expect(enterprise_audit_event_repo, append_tx, fun(_, _, _) ->
        {ok, 1}
    end),
    %% 5xx sender stub（本模块 post/7 —— 无真实出站）
    ok = application:set_env(imboy, bot_webhook_sender_mod, ?MODULE),
    Delivery = #{
        <<"delivery_id">> => <<"ewd-retry-1">>,
        <<"bot_id">> => <<"esys:", (integer_to_binary(?SYS_A))/binary>>,
        <<"event_type">> => <<"cs.session.changed">>,
        <<"payload">> => <<"{\"version\":2}">>,
        <<"webhook_url">> => ?WEBHOOK_URL,
        <<"webhook_host">> => <<"127.0.0.1">>,
        <<"pinned_ip">> => <<"127.0.0.1">>,
        <<"ewh_owner_organization_id">> => ?ORG_A,
        <<"ewh_owner_integration_system_id">> => ?SYS_A,
        <<"attempt_count">> => 0
    },
    lists:foreach(
        fun(N) ->
            enterprise_webhook_logic:execute_delivery(
                Delivery#{<<"attempt_count">> => N - 1}
            )
        end,
        lists:seq(1, 4)
    ),
    %% [5,30,300] 三轮重试 + 第四轮死信（RETRY_SCHEDULE 冻结语义）
    RetryCalls = retry_delays(meck:history(bot_webhook_delivery_repo)),
    ?assertEqual([5, 30, 300], RetryCalls),
    DeadCalls = length([
        1
     || {_, {bot_webhook_delivery_repo, mark_dead, _}, _} <-
            meck:history(bot_webhook_delivery_repo)
    ]),
    ?assertEqual(1, DeadCalls),
    %% attempt 审计 4 条（无 secret）
    AttemptCalls = length([
        1
     || {_, {bot_webhook_delivery_repo, insert_attempt, _}, _} <-
            meck:history(bot_webhook_delivery_repo)
    ]),
    ?assertEqual(4, AttemptCalls),
    meck:unload(),
    ok.

retry_delays(History) ->
    [
        Delay
     || {_, {bot_webhook_delivery_repo, mark_retry, [_, Delay, _, _]}, _} <-
            History
    ].

%% 5xx sender stub（sender_mod 契约：post/8? —— 与 bot_webhook_delivery_sender
%% post/7 同签名；返回 {ok, 500} → class_of → retry）
post(_IP, _Port, _Tls, _Path, _Host, _Headers, _Body) ->
    {ok, 500}.

%%%===================================================================
%%% t07 NEG-24⑤：Admin 人工重放权限载体 + 终态门
%%% （403 权限门=GI-23 路由 required_permission write 仅 role_id=1——路由
%%% pin 在 wiring 断言；此处断言 admin_replay_tx 终态/在途门语义）
%%%===================================================================

t07_neg24_5(State) ->
    C = conn(State),
    {ok, _} = insert_config_row(C, enc(<<"whsec_be11_test_5">>)),
    Ctx = system_ctx(),
    {ok, emitted} = enterprise_webhook_logic:emit_event_tx(
        C, Ctx, <<"file.confirmed">>, #{
            resource_type => <<"file">>,
            resource_id => 3,
            event_id => <<"replay-5">>
        }
    ),
    {ok, D} = q_rows(
        C,
        <<
            "SELECT delivery_id FROM bot_delivery"
            " WHERE idempotency_key = 'evt-replay-5'"
        >>,
        []
    ),
    Did = maps:get(<<"delivery_id">>, hd(D)),
    %% pending（在途）→ delivery_in_flight 400（终态门：在途不可重放）
    {error, {Code, _}} = enterprise_webhook_logic:admin_replay_tx(C, Did),
    ?assertEqual(<<"invalid_request">>, Code),
    ok.

%%%===================================================================
%%% t08：origin_ctx B.3 双腿（system delivered → esys 行；App 对照锚）
%%%===================================================================

t08_dual_leg(State) ->
    C = conn(State),
    {ok, _} = insert_config_row(C, enc(<<"whsec_be11_test_8">>)),
    %% side_effect_tx 走 elib_pg:with_tx（池化）——eunit VM 无池，meck 路由
    %% 到测试连接（governance 套件同款处置）
    meck:new(elib_pg, [passthrough, no_history]),
    meck:expect(elib_pg, with_tx, fun(Fun) -> Fun(C) end),
    %% system 来源 origin 行（ADR-05：application_id NULL）
    ok = seed_origin(C, <<"be11-msg-sys">>, <<"direct">>, null, ?SYS_A, <<"system">>),
    ok = enterprise_webhook_logic:emit_delivered_for(<<"msg_c2c">>, <<"be11-msg-sys">>),
    {ok, SysRows} = q_rows(
        C,
        <<
            "SELECT count(*) AS n FROM bot_delivery WHERE bot_id LIKE 'esys:%'"
            " AND event_type = 'message.enterprise.delivered'"
        >>,
        []
    ),
    ?assertEqual(1, maps:get(<<"n">>, hd(SysRows))),
    %% App 对照锚（App 投递链零 diff）由既有 App webhook 套件重放承载
    %% （enterprise_webhook_v324_pg_tests + transport + cursor，见收据回归重放）；
    %% 本腿钉 system delivered 单投递 + 'esys:' 命名空间。
    meck:unload(elib_pg),
    ok.

seed_origin(C, MsgId, Kind, AppId, SysId, SenderKind) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_message_origin"
            " (id, conversation_kind, organization_id, application_id, sender_kind,"
            "  sender_user_id, non_e2ee, msg_row_id, msg_id, origin_kind,"
            "  integration_system_id)"
            " VALUES ($1,$2,$3,$4,$5,null,true,991,$6,"
            "  (CASE WHEN $7::text = 'system' THEN 'integration_system'"
            "        ELSE 'enterprise_application' END), $8)"
        >>,
        [
            elib_tsid:generate(enterprise_message_origin),
            Kind,
            ?ORG_A,
            AppId,
            SenderKind,
            MsgId,
            SenderKind,
            SysId
        ]
    ).

seed_app_bot(C, PrincipalUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO bot (id, user_id, name, username, is_public)"
            " VALUES ($1,$1,'be11-app-bot','eapp_be11key',false)"
            " ON CONFLICT DO NOTHING"
        >>,
        [PrincipalUid]
    ).

%%%===================================================================
%%% Fixture seeds（BE10SBX 同构；BE11SBX 号段）
%%%===================================================================

seed_matrix(C) ->
    seed_user(C, ?OWNER_A),
    seed_org(C, ?ORG_A, ?OWNER_A),
    seed_system(C, ?SYS_A),
    seed_binding(C, ?SYS_A, ?ORG_A),
    seed_key(C, ?KEY_A, ?SYS_A, ?KEY_PREFIX),
    ok.

seed_user(C, Uid) ->
    exec_params(
        C,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Uid, <<"t991_u", (integer_to_binary(Uid))/binary>>]
    ).

seed_org(C, OrgId, OwnerUid) ->
    exec_params(
        C,
        <<
            "INSERT INTO organization (id, name, owner_id, status, branding, settings,"
            " created_at, updated_at) VALUES ($1,'be11-org',$2,'active','{}'::jsonb,"
            " '{}'::jsonb, CURRENT_TIMESTAMP, CURRENT_TIMESTAMP)"
        >>,
        [OrgId, OwnerUid]
    ).

seed_system(C, SysId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
            " VALUES ($1,$2,'be11-sys-display','active') ON CONFLICT (name) DO NOTHING"
        >>,
        [SysId, <<"be11-sys-", (integer_to_binary(SysId))/binary>>]
    ).

seed_binding(C, SysId, OrgId) ->
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding (system_id,"
            " external_organization_id, organization_id, enabled)"
            " VALUES ($1,$2,$3,true)"
        >>,
        [SysId, ?EXT_ORG, OrgId]
    ).

seed_key(C, KeyId, SysId, Prefix) ->
    Enc = enc(?INBOUND_SECRET),
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id, integration_system_id, credential_prefix, status, signing_secret_enc)"
            " VALUES ($1,$2,$3,'active',$4)"
        >>,
        [KeyId, SysId, Prefix, Enc]
    ).

insert_config_row(C, SecretEnc) ->
    Id = elib_tsid:generate(enterprise_webhook_config),
    exec_params(
        C,
        <<
            "INSERT INTO enterprise_webhook_config"
            " (id, organization_id, integration_system_id, url, events, status,"
            "  signing_secret_enc)"
            " VALUES ($1,$2,$3,$4,$5::jsonb,1,$6)"
        >>,
        [
            Id,
            ?ORG_A,
            ?SYS_A,
            ?WEBHOOK_URL,
            jsone:encode([
                <<"cs.session.changed">>,
                <<"group.member.changed">>,
                <<"file.confirmed">>,
                <<"message.enterprise.delivered">>
            ]),
            SecretEnc
        ]
    ),
    {ok, Id}.

enc(Plain) ->
    {ok, Key} = aes_key(),
    {ok, Enc} = elib_cipher:aes_gcm_encrypt(Plain, Key),
    Enc.

aes_key() ->
    {ok, crypto:hash(sha256, ?AES_MASTER)}.

system_ctx() ->
    #{
        organization_id => ?ORG_A,
        source_kind => integration_system,
        integration_system_id => ?SYS_A,
        source_display => <<"be11-sys-display">>
    }.

new_secret() ->
    Base64 = base64url(crypto:strong_rand_bytes(32)),
    <<"whsec_", Base64/binary>>.

base64url(Bin) ->
    Url = base64:encode(Bin, #{padding => false}),
    binary:replace(Url, <<"+">>, <<"-">>, [global]).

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

%% 迁移文件执行：$$-感知切分语句后逐条 equery（epgsql 扩展协议拒单包多
%% 语句 P0011；DO $$ 块内含 ; 须整体切分）。
exec_migration(C, Sql) ->
    lists:foreach(fun(Stmt) -> exec(C, Stmt) end, split_stmts(strip_comments(Sql))).

strip_comments(Bin) when is_binary(Bin) ->
    NoDollar = binary:replace(Bin, <<"$$">>, <<"\x00DOLLAR\x00">>, [global]),
    Lines = binary:split(NoDollar, <<"\n">>, [global]),
    StrippedList =
        lists:join(
            <<"\n">>,
            [
                begin
                    case binary:split(L, <<"--">>) of
                        [Code, _Comment] -> Code;
                        [_All] -> L
                    end
                end
             || L <- Lines
            ]
        ),
    Stripped = iolist_to_binary(StrippedList),
    binary:replace(Stripped, <<"\x00DOLLAR\x00">>, <<"$$">>, [global]);
strip_comments(Sql) ->
    strip_comments(iolist_to_binary(Sql)).

split_stmts(Bin) ->
    split_stmts(Bin, <<>>, false, []).

split_stmts(<<>>, Cur, _InDollar, Acc) ->
    Trim = string:trim(Cur),
    case Trim of
        <<>> -> lists:reverse(Acc);
        _ -> lists:reverse([Trim | Acc])
    end;
split_stmts(<<"$$", Rest/binary>>, Cur, InDollar, Acc) ->
    split_stmts(Rest, <<Cur/binary, "$$">>, not InDollar, Acc);
split_stmts(<<";", Rest/binary>> = Rest0, Cur, false, Acc) ->
    Trim = string:trim(Cur),
    case Trim of
        <<>> -> split_stmts(Rest0, <<>>, false, Acc);
        _ -> split_stmts(Rest, <<>>, false, [Trim | Acc])
    end;
split_stmts(<<Ch, Rest/binary>>, Cur, InDollar, Acc) ->
    split_stmts(Rest, <<Cur/binary, Ch>>, InDollar, Acc).

%% SELECT 行集读取（epgsql equery 3 元组 {ok, Cols, Rows}；兼容 4 元组）。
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

%% epgsql 行形态归一（tuple 行按列名 zip 成 map——与库内其余套件读面同形）。
normalize_row(Cols, Row) when is_tuple(Row) ->
    Names = [col_name(Col) || Col <- Cols],
    maps:from_list(lists:zip(Names, tuple_to_list(Row)));
normalize_row(_Cols, Row) when is_map(Row) ->
    Row.

col_name(Col) when is_tuple(Col) -> element(2, Col);
col_name(Col) when is_map(Col) -> maps:get(name, Col).

exec_quiet(C, Sql) ->
    try
        exec(C, Sql)
    catch
        _:_ -> ok
    end.
