%% IMBOY_ERLANG_QUALITY：一轮执行的资源编排（纯 OTP + epgsql，直连项目配置的真实 PG）。
%% 由 scripts/quality.escript 调用；所有准备在整条命令计时之内（EUNIT_120S §2）。
%%
%% 准备项（缺资源一律 fail-closed 或按根归属硬失败，不以空环境假绿）：
%%   - TALK_OWNED 维护库 + 系统标识 + RUN/SCRATCH_ROOT（talk_record_owned_eunit_fixture 合同）
%%   - 候选模板库（候选 priv/migrations 构建，digest 键缓存）→ 每 worker 私有克隆
%%   - 独占车道按根资源：group_schedule 独占库、AG31×4 隔离库、HIRD（编译器 + PoC 库）、
%%     attv5/W403 清单库 + 清单/配置文件 + 任务私有 Garage、顺序依赖根的 fresh 克隆
%%   - talk_record 网关根：私有 Garage 配置 + 合成 AAC 夹具（普通车道公共 env）
-module(imboy_quality_env).
-export([
    prepare/3,
    release/1,
    release_with/4,
    release_with/5,
    cleanup_result/3,
    orphan_recovery/4,
    write_json_exclusive/2,
    verified_volume_root/3,
    release_once/1,
    worker_config/3,
    cleanup_configs/1,
    attv5_db_name/2,
    planned_db_names/2,
    %% 独占车道的资源合同对任务外的供给方开放（一次性自有栈的采集器复用同一张表）。
    pg_env/1,
    attv5/9,
    isolated/7,
    hird/5,
    textguard/4
]).

-define(HIRD_ROOTS, [
    agent_hird_mini_spike_tests,
    imboy_hird_acceptance_tests,
    imboy_hird_gates_tests,
    imboy_hird_p1_auth_tool_tests,
    imboy_hird_p2_replay_tests,
    imboy_hird_p3_compare_tests,
    imboy_hird_replay_offline_tests
]).
%% W403_RESOURCE_MANIFEST/W403_CONFIG_PATH + W202_GARAGE_*（test/lib/attachment_lifecycle_v5_*）。
%% 第二元为库名短标签：PG 标识符上限 63 字符（NAMEDATALEN-1），全名会被 CREATE DATABASE
%% 静默截断，而清单仍写全名 → 套件 assert_database 失败（2026-10-29 group 实证）。
%% attv5 库名的 slot 段：与 inttest_marker_db 的 ^attv5_<V5_SLOT>_[a-z0-9_]+$ 正则
%% 及车道自测（planned_db_names）共同引用，单一事实源（须先定义后使用）。
-define(ATTV5_SLOT, "chain_imboy_quality").
-define(W403_ROOTS, [
    {attachment_lifecycle_v5_w403_gateway_protocol_tests, "w403gw"},
    {attachment_lifecycle_v5_w403_driver_matrix_tests, "w403dm"},
    {attachment_lifecycle_v5_confirm_pg_tests, "w202cf"},
    {attachment_ordinary_http_protocol_tests, "w403ord"},
    {eb_asset_frozen_storage_protocol_tests, "w403eb"},
    {enterprise_asset_driver_pg_tests, "w403ead"},
    %% 2026-10-30 接入（att-v5 集成后落入普通车道缺 W202_GARAGE_*/W403 资源的根）：
    %% W6-01 W2/W3/W4 电池组（HTTP 面走 attachment_w403_http_fixture）与
    %% w403_storage/w401_rollback（显式 no_go garage_env_missing）。
    {attachment_lifecycle_v5_w601_w2_confirm_tests, "w601w2c"},
    %% 2026-11-09 attempt13 全量红根补录：W2 confirm 的 sequence 变体与
    %% resume_surface 变体同样经 attachment_lifecycle_v5_w601_w2_confirm_tests
    %% → attachment_w403_http_fixture_w601:upload_put 走 HTTP presign/直传，
    %% 普通车道无 W403_RESOURCE_MANIFEST 时 fixture 返回缺 headers 的 map
    %% （{badkey,headers}，confirm_sequence 0P/4F、resume_surface 1P/8F）。
    {attachment_lifecycle_v5_w601_w2_confirm_sequence_tests, "w601w2cs"},
    {attachment_lifecycle_v5_w601_w2_resume_surface_tests, "w601w2rs"},
    {attachment_lifecycle_v5_w601_w2_pending_tests, "w601w2p"},
    {attachment_lifecycle_v5_w601_w2_upload_tests, "w601w2u"},
    {attachment_lifecycle_v5_w601_w3_bind_tests, "w601w3b"},
    {attachment_lifecycle_v5_w601_w3_hold_tests, "w601w3h"},
    {attachment_lifecycle_v5_w601_w3_race_tests, "w601w3r"},
    {attachment_lifecycle_v5_w601_w4_activation_tests, "w601w4a"},
    {attachment_lifecycle_v5_w601_w4_hold_tests, "w601w4h"},
    {attachment_lifecycle_v5_w601_w4_intent_tests, "w601w4i"},
    {attachment_lifecycle_v5_w601_w4_purged_tests, "w601w4p"},
    {attachment_lifecycle_v5_w601_w4_queue_tests, "w601w4q"},
    {attachment_lifecycle_v5_w601_w4_race_tests, "w601w4r"},
    {attachment_lifecycle_v5_w601_w4_worker_tests, "w601w4w"},
    {attachment_lifecycle_v5_w403_storage_tests, "w403st"},
    {attachment_lifecycle_v5_w401_rollback_tests, "w401rb"},
    %% V5 marker provision 面（inttest_marker_db:provision(V5_INTTEST_*)）：
    %% V5_RUN_DIR/V5_SLOT/<PREFIX>_DB 由 attv5/7 统一注入（见下）。
    {attachment_lifecycle_v5_w401_entrypoints_tests, "w401ep"},
    {attachment_lifecycle_v5_w402_purged_recovery_tests, "w402pr"},
    {attachment_lifecycle_v5_w402_worker_tests, "w402wk"},
    {attachment_lifecycle_v5_w403_predecessor_tests, "w403pd"},
    {attachment_lifecycle_v5_hold_protocol_tests, "holdpt"},
    {attachment_lifecycle_v5_pg_tests, "v5pg"},
    {attachment_lifecycle_v5_w404_activation_tests, "w404ac"}
]).
%% ATTACHMENT_REVIEW_MANIFEST/ATTACHMENT_REVIEW_CONFIG（test/repo/message_result_pg_tests 等）
-define(REVIEW_ROOTS, [
    {message_result_pg_tests, "msgres"},
    {attachment_pending_location_pg_tests, "pendloc"}
]).
%% textguard 三根：isolated_pg_fixture 车道的官方资源合同
%% （test/support/textguard_suite_fixture:setup 与 scripts/ci/native-eunit-run.sh:135-140
%% 同口径）。TG16 前缀由 inttest_marker_db:provision 在测试内自建一次性库
%% （integration=full 迁移、business/shadow=empty），车道只注入服务器连接与只读资源；
%% TEXTGUARD_TEST_BINARY 为 pinned Rust 源构建产物（textguard_bin 定位，缺失 fail-closed）。
%% 每根独立 TG19_EVIDENCE 目录：case-results.jsonl 为 append 写（textguard_business_tests:
%% receipt/4、integration/shadow 同名收据），目录独立使收据不交错。
-define(TEXTGUARD_ROOTS, [
    textguard_business_tests,
    textguard_integration_tests,
    textguard_shadow_tests,
    %% 2026-10-31 第四根（src 伴随根，根名不带 _tests，imboy_quality_full ?EXCL
    %% 同名追加）。资源面与三根不同：textguard_export_tests 的 isolated 夹具
    %% owned_pg_setup → inttest_marker_db:provision(env_prefix TG16) 只读
    %% TG16_PG_HOST/_PG_PORT/_PG_USER/_PG_PASSWORD（TG16_MAINT_DB 缺省 postgres），
    %% 不消费 TG19/TG20/TEXTGUARD_* 与服务二进制，textguard/4 对其按根差异化
    %% 仅注入 TG16 服务器连接（最小资源面）；缺连接参数仍 fail-closed
    %% （marker_db_missing_pg_user/password，eunit no-skip 铁律不变）。
    %% 2026-11-13 第五根（export 同口径）：textguard_publisher_tests 的
    %% pg_only_setup 同走 owned_pg_setup → inttest_marker_db:provision(env_prefix
    %% TG16)，只吃 TG16 服务器连接；textguard/4 对其按根差异化仅注入 TG16。
    textguard_export,
    textguard_publisher
]).
%% 顺序依赖根：独占车道 fresh VM + 本根专属克隆（imboy_quality_full ?EXCL 同列）。
%% msg_safe：共享 UID 对 920001/920002 的姊妹根直插残留抬高 observed_head（2026-10-30
%% probe2 seq 审计实证），独占克隆库消除跨根残留，详见 ?EXCL 注释。
-define(ISOLATED_ROOTS, [
    throttle_middleware,
    oa_direct_cloud_retention_pg_tests,
    msg_safe_boundary_pg_tests,
    %% 2026-11-09 attempt13 红根（普通分片共享克隆库残留致 42501 守卫拒绝 / cancel；
    %% 独占 fresh VM + 专属克隆库下分别 13/13、17/17、1/1 复绿）。
    cs_first_reply_pg_tests,
    cs_seat_console_pg_tests,
    cs_pg_widget,
    healthz_handler,
    imboy_real_lifecycle_tests,
    enterprise_directory_sync_pg_tests,
    talk_record_parent_fixture,
    adm_organization_create_tests,
    adm_organization_handler,
    enterprise_channel_message_v323_pg_tests,
    adm_owner_activation_tests,
    attach_direct_bind_tests,
    push_token_contract_pg_tests,
    login_security_logic,
    talk_record_assembly_relay_tests
]).

%% ---- 准备 ----

prepare(Repo, Ctrl, Workers) ->
    true = code:add_patha(filename:join(Repo, "deps/epgsql/ebin")),
    true = code:add_patha(filename:join(Repo, "deps/erlang_migrate/ebin")),
    {ok, _} = application:ensure_all_started(epgsql),
    Base = sys_config_base(),
    Args = imboy_quality_fixture:pg_args_from_config(filename:join(Repo, Base ++ ".config")),
    ResourceRoot = garage_resource_root(Ctrl),
    imboy_quality_pg_owner:with_owner(
        Ctrl,
        ResourceRoot,
        fun imboy_quality_pg_register:register/3,
        fun imboy_quality_pg_register:record_exit/3,
        fun(Handle) -> prepare_started(Ctrl, Workers, Repo, Base, Args, ResourceRoot, Handle) end
    ).

prepare_started(Ctrl, Workers, Repo, Base, Args, ResourceRoot, Handle) ->
    {ok, PG} = imboy_quality_env_cleanup:verify_postgres(Ctrl, Args, ResourceRoot),
    Pid = os:getpid(),
    Journal = imboy_quality_env_cleanup:journal_open(Ctrl, PG),
    Cleanup = fun(Type, Resource) ->
        imboy_quality_env_cleanup:prepare_cleanup(Ctrl, Args, ResourceRoot, PG, Type, Resource)
    end,
    Finalize = fun() ->
        case erase(imboy_prepare_connection) of
            undefined -> ok;
            Conn -> close_quiet(Conn)
        end
    end,
    imboy_quality_env_cleanup:with_transaction(Journal, Cleanup, Finalize, fun() ->
        {ok, C} = imboy_quality_fixture:connect(Args#{database => "postgres"}),
        put(imboy_prepare_connection, C),
        ExpectedSystemId = maps:get(<<"system_identifier">>, PG),
        ExpectedSystemId = list_to_binary(imboy_quality_fixture:system_identifier(C)),
        Reaped = reap_orphans(C, Args, Repo, Ctrl),
        RuntimeNames = [
            filename:join([ResourceRoot, "runtime", D, Pid])
         || D <- ["attv5", "hird", "textguard", "talk_owned"]
        ],
        [
            imboy_quality_env_cleanup:transaction_intent(runtime, list_to_binary(N))
         || N <- RuntimeNames
        ],
        OwnedRuntimeDirs = imboy_quality_env_cleanup:reserve_dirs(ResourceRoot, Pid),
        [
            imboy_quality_env_cleanup:transaction_confirm(
                runtime, list_to_binary(maps:get(path, E)), E
            )
         || E <- OwnedRuntimeDirs
        ],
        Scratch = filename:join([ResourceRoot, "runtime", "talk_owned", Pid]),
        Talk = talk_owned(C, Scratch, Args, Pid),
        imboy_quality_env_cleanup:transaction_intent(template, <<"candidate_template">>),
        Tpl = imboy_quality_resources:ensure_candidate_template(C, Args, Repo),
        imboy_quality_env_cleanup:transaction_confirm(template, <<"candidate_template">>, Tpl),
        Template = maps:get(name, Tpl),
        SrcLiteral = maps:get(database, Args),
        Clone = fun(Name) ->
            imboy_quality_env_cleanup:transaction_intent(clone, list_to_binary(Name)),
            ok = imboy_quality_fixture:clone_live(C, Args, Template, Name),
            imboy_quality_env_cleanup:transaction_confirm(clone, list_to_binary(Name), Name),
            Name
        end,
        Clones = maps:from_list([
            {K, Clone(lists:flatten(io_lib:format("imboy_quality_w~p_~s", [K, Pid])))}
         || K <- lists:seq(0, Workers - 1)
        ]),
        GsDb = Clone("imboy_quality_gsremind_" ++ Pid),
        ok = imboy_quality_fixture:comment_database(
            C, GsDb, "imboy-delivery-v3.2 merge schedule IMBOY_ERLANG_QUALITY exclusive " ++ Pid
        ),
        Ag31 = [
            {R, Clone("imboy_quality_ag31_" ++ Tag ++ "_" ++ Pid)}
         || {R, Tag} <- [
                {agent_grant_pg, "grant"},
                {agent_run_pg, "run"},
                {agent_recovery_pg_tests, "recovery"},
                {agent_tool_authorizer_pg_tests, "toolauth"}
            ]
        ],
        PgEnv = pg_env(Args),
        Hird = hird(Repo, ResourceRoot, Args, Clone, Pid),
        GarageName = list_to_binary("garage_" ++ Pid),
        imboy_quality_env_cleanup:transaction_intent(garage, GarageName),
        Garage = {ok, G} = garage(Ctrl, Pid),
        try
            true = is_map(maps:get(process_identity, G)),
            imboy_quality_env_cleanup:transaction_confirm(garage, GarageName, G)
        catch
            Class:Reason:Stack ->
                Cleanup =
                    try
                        imboy_quality_env_cleanup:prepare_cleanup(
                            Ctrl, Args, ResourceRoot, PG, garage, G
                        )
                    catch
                        CleanupClass:CleanupReason -> {error, {CleanupClass, CleanupReason}}
                    end,
                erlang:raise(Class, {garage_confirmation_failed, Reason, Cleanup}, Stack)
        end,
        AacPath = filename:join([Scratch, "runtime", "fixtures", "synthetic_440hz_1s.aac"]),
        {error, enoent} = file:read_link_info(AacPath),
        Aac = {ok, _} = imboy_quality_resources:ensure_aac_fixture(Scratch),
        Attv5 = attv5(Repo, Base, ResourceRoot, Garage, Clone, SrcLiteral, Pid, Args),
        Iso = isolated(Repo, Base, Clone, SrcLiteral, Pid, PgEnv),
        Textguard = textguard(Repo, ResourceRoot, Args, Pid),
        ExclusiveEnv = maps:merge(
            maps:merge(
                #{
                    group_schedule_remind_pg_tests => [
                        {"PGHOST", maps:get(host, PgEnv)},
                        {"PGPORT", maps:get(port, PgEnv)},
                        {"PGUSER", maps:get(user, PgEnv)},
                        {"PGPASSWORD", maps:get(pass, PgEnv)},
                        {"PGDATABASE", GsDb},
                        {"IMBOY_TEST_EXCLUSIVE_DATABASE", GsDb},
                        {"IMBOY_TEST_PG_SYSTEM_ID", maps:get(sys_id, Talk)}
                    ]
                },
                maps:from_list([
                    {R, [
                        {"AG31_PG_HOST", maps:get(host, PgEnv)},
                        {"AG31_PG_PORT", maps:get(port, PgEnv)},
                        {"AG31_PG_USER", maps:get(user, PgEnv)},
                        {"AG31_PG_PASSWORD", maps:get(pass, PgEnv)},
                        {"AG31_PG_DB", N}
                    ]}
                 || {R, N} <- Ag31
                ])
            ),
            maps:merge(
                maps:merge(maps:get(env, Hird), maps:get(env, Attv5)),
                maps:merge(maps:get(env, Textguard), maps:get(env, Iso))
            )
        ),
        #{
            env => [
                %% Only explicitly opted-in fresh, head-schema fixtures consume this.
                {"IMBOY_EUNIT_MARKER_TEMPLATE",
                    binary_to_list(ExpectedSystemId) ++ ":" ++ maps:get(digest, Tpl)},
                {"T07_INTTEST_PG_USER", maps:get(user, PgEnv)},
                {"I03_TEST_ROOT", Scratch},
                {"I03_TEST_FIXTURE",
                    filename:join(Repo, "test/fixtures/geo_regions/consumer_path.json")}
                | maps:get(env, Talk) ++ talk_garage_env(Scratch, Garage, Aac, Pid)
            ],
            report => #{
                <<"reaped_orphans">> => Reaped,
                <<"talk_owned">> => maps:get(report, Talk),
                <<"template">> => #{
                    <<"name">> => list_to_binary(Template),
                    <<"digest">> => list_to_binary(maps:get(digest, Tpl)),
                    <<"migration_head">> => maps:get(head, Tpl),
                    <<"status">> => atom_to_binary(maps:get(status, Tpl)),
                    <<"environment">> => maps:get(environment, Tpl)
                },
                <<"worker_db_clones">> => #{
                    <<"source">> => list_to_binary(Template),
                    <<"clones">> => [
                        list_to_binary(N)
                     || {_, N} <- lists:sort(maps:to_list(Clones))
                    ]
                },
                <<"exclusive_resources">> => #{
                    <<"group_schedule_remind_pg_tests">> => list_to_binary(GsDb),
                    <<"ag31">> => [list_to_binary(N) || {_, N} <- Ag31],
                    <<"hird">> => maps:get(report, Hird),
                    <<"garage">> => garage_report(Garage),
                    <<"aac_fixture">> => aac_report(Aac),
                    <<"attv5">> => maps:get(report, Attv5),
                    <<"isolated">> => maps:get(report, Iso),
                    <<"textguard">> => maps:get(report, Textguard)
                }
            },
            pg_args => Args,
            pg_identity => PG,
            resource_root => ResourceRoot,
            pg_handle => Handle,
            source_db => SrcLiteral,
            template => Template,
            clones => Clones,
            exclusive_env => ExclusiveEnv,
            exclusive_config => maps:merge(maps:get(config, Attv5), maps:get(config, Iso)),
            drop_dbs =>
                [maps:get(maint_db, Talk), GsDb | [N || {_, N} <- Ag31]] ++ maps:get(drop_dbs, Hird) ++
                maps:get(drop_dbs, Attv5) ++ maps:get(drop_dbs, Iso),
            garage => Garage,
            ctrl => Ctrl,
            runtime_dirs => OwnedRuntimeDirs
        }
    end).

%% TALK_OWNED 合同（test/common/talk_record_owned_eunit_fixture.erl）：维护库的 database
%% COMMENT 为 marker、PG system_identifier 与 env 一致、RUN_ROOT 位于 SCRATCH_ROOT 之下。
%% legacy 入口从不提供这些变量；本入口在计时内自动准备，使这些义务真实执行。
talk_owned(C, Scratch, Args, Pid) ->
    Maint = "imboy_quality_talk_owned_maint_" ++ Pid,
    Marker = "IMBOY_ERLANG_QUALITY:talk_owned:maint",
    imboy_quality_env_cleanup:transaction_intent(clone, list_to_binary(Maint)),
    {ok, _, []} = q(C, ["SELECT 1 FROM pg_database WHERE datname = '", Maint, "'"]),
    ok = imboy_quality_fixture:ensure_marked_database(C, Maint, Marker),
    ok = imboy_quality_fixture:connect_db(Args, Maint, fun imboy_quality_fixture:ensure_marker/1),
    imboy_quality_env_cleanup:transaction_confirm(clone, list_to_binary(Maint), Maint),
    SysId = imboy_quality_fixture:system_identifier(C),
    Run = filename:join(Scratch, "run"),
    ok = file:make_dir(Run),
    PgEnv = pg_env(Args),
    #{
        sys_id => SysId,
        maint_db => Maint,
        env => [
            {"TALK_OWNED_PG_HOST", maps:get(host, PgEnv)},
            {"TALK_OWNED_PG_PORT", maps:get(port, PgEnv)},
            {"TALK_OWNED_PG_USER", maps:get(user, PgEnv)},
            {"TALK_OWNED_PG_PASSWORD", maps:get(pass, PgEnv)},
            {"TALK_OWNED_MAINT_DB", Maint},
            {"TALK_OWNED_PG_MARKER", Marker},
            {"TALK_OWNED_PG_SYSTEM_ID", SysId},
            {"TALK_OWNED_RUN_ROOT", Run},
            {"TALK_OWNED_SCRATCH_ROOT", Scratch}
        ],
        report => #{
            <<"maint_db">> => list_to_binary(Maint),
            <<"marker">> => list_to_binary(Marker),
            <<"pg">> => list_to_binary(maps:get(host, PgEnv) ++ ":" ++ maps:get(port, PgEnv)),
            <<"system_id">> => list_to_binary(SysId),
            <<"run_root">> => list_to_binary(Run)
        }
    }.

%% HIRD 七根：编译器经 IMBOY_HIRD_BIN，PoC 三根另需 HIRDPOC_PG_*（inttest_marker_db 以
%% MAINT_DB 自建一次性 marker 库）。产物根目录放任务 runtime（默认会写 worktree _build）。
hird(Repo, Ctrl, Args, Clone, Pid) ->
    case imboy_quality_resources:hird_bin(Repo) of
        {ok, Bin} ->
            Db = Clone("imboy_quality_hirdpoc_" ++ Pid),
            Out = filename:join([Ctrl, "runtime", "hird", Pid]),
            ok = filelib:ensure_dir(filename:join(Out, "x")),
            PgEnv = pg_env(Args),
            Env = [
                {"IMBOY_HIRD_BIN", Bin},
                {"IMBOY_HIRD_OUT_ROOT", Out},
                {"IMBOY_HIRD_FORCE_REBUILD", "1"},
                {"HIRDPOC_PG_HOST", maps:get(host, PgEnv)},
                {"HIRDPOC_PG_PORT", maps:get(port, PgEnv)},
                {"HIRDPOC_PG_USER", maps:get(user, PgEnv)},
                {"HIRDPOC_PG_PASSWORD", maps:get(pass, PgEnv)},
                {"HIRDPOC_DB", Db},
                {"HIRDPOC_MAINT_DB", Db},
                {"HIRDPOC_PG_DB", Db},
                {"HIRDPOC_PG_MAINT_DB", "postgres"}
            ],
            #{
                env => maps:from_list([{R, Env} || R <- ?HIRD_ROOTS]),
                drop_dbs => [Db],
                report => #{
                    <<"bin">> => list_to_binary(Bin),
                    <<"poc_db">> => list_to_binary(Db),
                    <<"out_root">> => list_to_binary(Out)
                }
            };
        {error, Reason} ->
            #{env => #{}, drop_dbs => [], report => #{<<"error">> => fmt(Reason)}}
    end.

garage(Ctrl, Pid) ->
    try
        Root = garage_resource_root(Ctrl),
        {ok,
            imboy_quality_resources:start_garage(Root, Pid, [
                "imboy-w403-" ++ Pid,
                "talk-record-relay",
                %% 真 Garage gate 链（assembly_io/worker_port/part_upload_direct/
                %% assembly_relay）的夹具固定 bucket=imboy 语义
                "imboy"
            ])}
    catch
        Class:Reason -> {error, {Class, Reason}}
    end.

garage_resource_root(Ctrl) -> imboy_quality_env_cleanup:garage_resource_root(Ctrl).

verified_volume_root(V, C, Evidence) ->
    imboy_quality_env_cleanup:verified_volume_root(V, C, Evidence).

garage_report({ok, G}) ->
    #{
        <<"endpoint">> => list_to_binary(maps:get(endpoint, G)),
        <<"buckets">> => [list_to_binary(B) || B <- maps:get(buckets, G)],
        <<"dir">> => list_to_binary(maps:get(dir, G))
    };
garage_report({error, Reason}) ->
    #{<<"error">> => fmt(Reason)}.

aac_report({ok, Path}) -> #{<<"path">> => list_to_binary(Path)};
aac_report({error, Reason}) -> #{<<"error">> => fmt(Reason)}.

%% attv5/W403（5 根）与 ATTACHMENT_REVIEW（2 根）：每根专属 attv5_chain_* 克隆 + 清单 JSON
%% + 私有 -config（app 启动即以清单库为 pgsql 池，套件 assert_database 才成立）+ W202 Garage。
attv5(Repo, Base, Ctrl, Garage, Clone, SrcLiteral, Pid, Args) ->
    attv5(
        Repo,
        Base,
        Ctrl,
        Garage,
        Clone,
        SrcLiteral,
        Pid,
        Args,
        fun(Tag, K, Binding) ->
            imboy_quality_resources:write_config(Repo, Base, Tag, K, Binding)
        end
    ).

%% Write(Tag, PortIndex, {SrcLiteral, Db}) 落盘一份私有配置并返回 -config 路径：车道经
%% 回执日志写进仓库 config/；任务外的供给方（一次性自有栈的采集器）写进自己的运行目录。
attv5(Repo, _Base, Ctrl, Garage, Clone, SrcLiteral, Pid, Args, Write) ->
    Dir = filename:join([Ctrl, "runtime", "attv5", Pid]),
    GarageEnv =
        case Garage of
            {ok, G} ->
                [
                    {"W202_GARAGE_ENDPOINT", maps:get(endpoint, G)},
                    {"W202_GARAGE_BUCKET", "imboy-w403-" ++ Pid},
                    {"W202_GARAGE_ACCESS_KEY", maps:get(access_key, G)},
                    {"W202_GARAGE_SECRET_KEY", maps:get(secret_key, G)}
                ];
            {error, _} ->
                []
        end,
    %% V5 marker 合约（inttest_marker_db:require_authorized_marker_fixture）：V5_INTTEST*
    %% 前缀的 provision 必须绑定 <PREFIX>_DB（receipt-shaped 库名匹配
    %% ^attv5_<V5_SLOT>_[a-z0-9_]+$），否则 fail-closed。closeout 696c8ad5e 起合约
    %% 收紧，车道根一律走 prebuilt 分支（库由车道预建迁移、release 永不 DROP），
    %% 因此每根注入 V5_SLOT/V5_RUN_DIR + 全部实际使用的 V5_INTTEST 前缀的
    %% <PREFIX>_DB 与 PG 连接覆盖（resolve_server 强制 User/Pass）。VM 隔离下
    %% 前缀全集注入为超集，未用到的键是死 env，不产生串库（各绑各的克隆库）。
    V5Prefixes = v5_scan_prefixes(Repo),
    All = ?W403_ROOTS ++ ?REVIEW_ROOTS,
    Prepared = [
        begin
            Tag = atom_to_list(R),
            Db = Clone(attv5_db_name(Short, Pid)),
            Manifest = filename:join(Dir, Tag ++ ".json"),
            ok = write_json_exclusive(Manifest, #{database => list_to_binary(Db)}),
            Config = Write(Tag, K, {SrcLiteral, Db}),
            ConfigFile = Config ++ ".config",
            Env =
                [
                    {"W403_RESOURCE_MANIFEST", Manifest},
                    {"W403_CONFIG_PATH", ConfigFile},
                    {"ATTACHMENT_REVIEW_MANIFEST", Manifest},
                    {"ATTACHMENT_REVIEW_CONFIG", ConfigFile}
                ] ++ v5_bind_env(?ATTV5_SLOT, Dir, Args, Db, V5Prefixes) ++ GarageEnv,
            {R, Db, Config, Env}
        end
     || {K, {R, Short}} <- lists:zip(lists:seq(20, 20 + length(All) - 1), All)
    ],
    #{
        env => maps:from_list([{R, Env} || {R, _, _, Env} <- Prepared]),
        config => maps:from_list([{R, Config} || {R, _, Config, _} <- Prepared]),
        drop_dbs => [Db || {_, Db, _, _} <- Prepared],
        report => #{
            <<"databases">> => [list_to_binary(Db) || {_, Db, _, _} <- Prepared],
            <<"garage_env">> => GarageEnv =/= []
        }
    }.

isolated(Repo, Base, Clone, SrcLiteral, Pid, PgEnv) ->
    isolated(
        Repo,
        Base,
        Clone,
        SrcLiteral,
        Pid,
        PgEnv,
        fun(Tag, K, Binding) ->
            imboy_quality_resources:write_config(Repo, Base, Tag, K, Binding)
        end
    ).

%% Write 的合同见 attv5/9。
isolated(_Repo, _Base, Clone, SrcLiteral, Pid, PgEnv, Write) ->
    Prepared = [
        begin
            Tag = atom_to_list(R),
            Db = Clone(iso_db_name(R, Pid)),
            {R, Db, K, Write(Tag, K, {SrcLiteral, Db})}
        end
     || {K, R} <- lists:zip(lists:seq(40, 40 + length(?ISOLATED_ROOTS) - 1), ?ISOLATED_ROOTS)
    ],
    #{
        env => maps:from_list([
            {R, isolated_env(R, Db, PgEnv, K)}
         || {R, Db, K, _} <- Prepared
        ]),
        config => maps:from_list([{R, Config} || {R, _, _, Config} <- Prepared]),
        drop_dbs => [Db || {_, Db, _, _} <- Prepared],
        report => #{<<"databases">> => [list_to_binary(Db) || {_, Db, _, _} <- Prepared]}
    }.

isolated_env(cs_seat_console_pg_tests, Db, Pg, _K) ->
    marker_clone_env("CS_CONSOLE_MIGRATION", Db, Pg);
isolated_env(cs_pg_widget, Db, Pg, _K) ->
    marker_clone_env("CS_WIDGET_MIGRATION", Db, Pg);
isolated_env(healthz_handler, Db, Pg, _K) ->
    t02_pg_env(Db, Pg);
isolated_env(imboy_real_lifecycle_tests, Db, Pg, K) ->
    HttpPort = imboy_quality_resources:port_base() + K,
    [
        {"EUNIT_HTTP_PORT", integer_to_list(HttpPort)},
        {"EUNIT_HTTP_ADM_PORT", integer_to_list(HttpPort - 10)}
        | t02_pg_env(Db, Pg)
    ];
isolated_env(enterprise_directory_sync_pg_tests, Db, Pg, _K) ->
    [{"DIRECTORY_SYNC_INTTEST_MAINT_DB", Db} | marker_pg_env("DIRECTORY_SYNC_INTTEST", Pg)];
isolated_env(talk_record_parent_fixture, Db, Pg, _K) ->
    [
        {"TALK_PARENT_FIXTURE_DATABASE", Db},
        {"T06_PG_DATABASE", Db}
        | marker_pg_env("T06", Pg)
    ];
isolated_env(adm_organization_create_tests, Db, Pg, _K) ->
    marker_clone_env("ADM_ORG_CREATE_INTTEST", Db, Pg);
isolated_env(adm_organization_handler, Db, Pg, _K) ->
    marker_clone_env("ADM_ORG_INTTEST", Db, Pg);
isolated_env(enterprise_channel_message_v323_pg_tests, Db, Pg, _K) ->
    marker_clone_env("V323_INTTEST", Db, Pg);
isolated_env(adm_owner_activation_tests, Db, Pg, _K) ->
    marker_clone_env("GZAPP06", Db, Pg);
isolated_env(attach_direct_bind_tests, Db, Pg, _K) ->
    marker_clone_env("ATTACH_BIND_INTTEST", Db, Pg);
isolated_env(push_token_contract_pg_tests, Db, Pg, _K) ->
    marker_clone_env("FULL06_INTTEST", Db, Pg);
isolated_env(_, _, _, _) ->
    [].

t02_pg_env(Db, Pg) ->
    [
        {"T02_REAL_PG_DB", Db},
        {"T02_REAL_PG_HOST", maps:get(host, Pg)},
        {"T02_REAL_PG_PORT", maps:get(port, Pg)},
        {"T02_REAL_PG_USER", maps:get(user, Pg)},
        {"T02_REAL_PG_PASSWORD", maps:get(pass, Pg)}
    ].

%% Each child owns its fresh migration-target fixture. The gate-owned clone
%% remains the maintenance database and the child's isolated app database.
marker_clone_env(Prefix, Db, Pg) ->
    [
        {Prefix ++ "_DB", Db},
        {Prefix ++ "_MAINT_DB", Db}
        | marker_pg_env(Prefix, Pg)
    ].

marker_pg_env(Prefix, Pg) ->
    [
        {Prefix ++ "_PG_HOST", maps:get(host, Pg)},
        {Prefix ++ "_PG_PORT", maps:get(port, Pg)},
        {Prefix ++ "_PG_USER", maps:get(user, Pg)},
        {Prefix ++ "_PG_PASSWORD", maps:get(pass, Pg)}
    ].

attv5_db_name(Short, Pid) -> "attv5_" ++ ?ATTV5_SLOT ++ "_" ++ Short ++ "_" ++ Pid.

%% 扫 test/**/*.erl 中全部 <<"V5_INTTEST...">> 前缀字面量（含 support/context
%% 间接传入的主前缀来源文件），自动跟随测试演进；prefix/1 权威表的值都在这些
%% 字面量中，无需重复维护映射。
v5_scan_prefixes(Repo) ->
    {ok, Re} = re:compile("<<\"(V5_INTTEST[A-Z0-9_]*)\">>"),
    lists:usort(
        lists:append([
            case re:run(Bin, Re, [{capture, [1], binary}, global]) of
                %% global 捕获形态：每个匹配是 [CapturedBin]（列表），元组模式会静默全跳
                {match, Ms} -> [P || [P] <- Ms];
                nomatch -> []
            end
         || Path <- filelib:wildcard(filename:join(Repo, "test/**/*.erl")),
            {ok, Bin} <- [file:read_file(Path)]
        ])
    ).

%% V5 合约绑定 env：全局 V5_SLOT/V5_RUN_DIR + 每个前缀的 <PREFIX>_DB（receipt 库）
%% 与 PG 连接覆盖（inttest_marker_db:resolve_server 对 User/Pass 缺失直接 fail）。
%% 连接参数与车道克隆库同实例（Args 即候选库实例），v5_tls_extra 走 eunit VM
%% 配置默认，不受影响。
v5_bind_env(Slot, RunDir, Args, Db, Prefixes) ->
    Base = [
        {"V5_SLOT", Slot},
        {"V5_RUN_DIR", RunDir}
    ],
    PerPrefix = [
        [
            {binary_to_list(P) ++ "_DB", Db},
            {binary_to_list(P) ++ "_PG_HOST", v5_val(maps:get(host, Args))},
            {binary_to_list(P) ++ "_PG_PORT", v5_val(maps:get(port, Args))},
            {binary_to_list(P) ++ "_PG_USER", v5_val(maps:get(username, Args))},
            %% password 可缺省（trust 认证的隔离 PG 无此键）：门八实证
            %% {prepare_failed, {badkey, password}}，与 801 行的默认 "" 对齐
            {binary_to_list(P) ++ "_PG_PASSWORD", v5_val(maps:get(password, Args, ""))},
            {binary_to_list(P) ++ "_MAINT_DB", "postgres"}
        ]
     || P <- Prefixes
    ],
    Base ++ lists:append(PerPrefix).

v5_val(V) when is_integer(V) -> integer_to_list(V);
v5_val(V) when is_atom(V) -> atom_to_list(V);
v5_val(V) when is_binary(V) -> unicode:characters_to_list(V);
v5_val(V) when is_list(V) -> V.

iso_db_name(enterprise_channel_message_v323_pg_tests, Pid) ->
    iso_db_name(channel_v323, Pid);
iso_db_name(Root, Pid) ->
    "imboy_quality_iso_" ++ atom_to_list(Root) ++ "_" ++ Pid.

%% ---- textguard 资源（?TEXTGUARD_ROOTS，独占车道按根 env overlay） ----

%% 与 scripts/ci/native-eunit-run.sh prepare_database 的 textguard 段同口径：
%% 每根独立 0700 evidence 目录 + 0600 随机密钥文件 + schema 子集 + migration 路径 +
%% 服务器连接（TG16 前缀由 inttest_marker_db:provision 自建一次性库，车道不预建）。
textguard(Repo, Ctrl, Args, Pid) ->
    case imboy_quality_resources:textguard_bin(Repo) of
        {ok, Bin} ->
            PgEnv = pg_env(Args),
            Tg16 = tg16_server_env(PgEnv),
            Root = filename:join([Ctrl, "runtime", "textguard", Pid]),
            ok = filelib:ensure_dir(filename:join(Root, "x")),
            ok = file:change_mode(Root, 8#700),
            Env = maps:from_list([
                begin
                    case R of
                        %% 最小资源面（src 伴随根，provision 自建一次性 marker 库，
                        %% 只吃服务器连接；无 evidence 目录/密钥/二进制消费面）：
                        R when R =:= textguard_export; R =:= textguard_publisher ->
                            {R, Tg16};
                        _ ->
                            Dir = filename:join(Root, atom_to_list(R)),
                            ok = filelib:ensure_dir(filename:join(Dir, "x")),
                            ok = file:change_mode(Dir, 8#700),
                            {R,
                                Tg16 ++
                                    [
                                        {"TG19_EVIDENCE", Dir},
                                        {"TEXTGUARD_T2S_TABLE_ID", "test-t2s-v1"},
                                        {"TEXTGUARD_TEST_BINARY", Bin}
                                    ] ++ textguard_files(Repo, Dir)}
                    end
                end
             || R <- ?TEXTGUARD_ROOTS
            ]),
            #{
                env => Env,
                drop_dbs => [],
                report => #{
                    <<"binary">> => list_to_binary(Bin),
                    <<"evidence_root">> => list_to_binary(Root)
                }
            };
        {error, Reason} ->
            %% fail-closed：不注入 env，车道内全部根（含 textguard_export）setup
            %% 以 textguard_missing_env / textguard_binary_unavailable 硬失败
            %% （与 HIRD 缺编译器同口径：车道资源整体缺失即整体 fail-closed）。
            #{env => #{}, drop_dbs => [], report => #{<<"error">> => fmt(Reason)}}
    end.

%% TG16 marker 服务器连接（resolve_server 必需的 User/Pass 双键 + 可缺省的 Host/Port）。
%% textguard_export 根的唯一资源面；三根在此基础上叠加 evidence/密钥/二进制。
tg16_server_env(PgEnv) ->
    [
        {"TG16_PG_HOST", maps:get(host, PgEnv)},
        {"TG16_PG_PORT", maps:get(port, PgEnv)},
        {"TG16_PG_USER", maps:get(user, PgEnv)},
        {"TG16_PG_PASSWORD", maps:get(pass, PgEnv)}
    ].

%% 从生产迁移抽取 DDL；顺序/正则与原 schema_subset 基准保持字节等价。
%% 正式准备仅使用 OTP，不调用旧 Python 启动器，也不生成其 proof JSON。
textguard_files(Repo, Dir) ->
    Migrations = filename:join(Repo, "priv/migrations"),
    Up = filename:join(Migrations, "00000197_textguard_review_metadata.up.sql"),
    Down = filename:join(Migrations, "00000197_textguard_review_metadata.down.sql"),
    true = filelib:is_regular(Up) orelse erlang:error({textguard_migration_missing, Up}),
    true = filelib:is_regular(Down) orelse erlang:error({textguard_migration_missing, Down}),
    Schema = filename:join(Dir, "business-schema-subset.sql"),
    ok = imboy_quality_textguard_schema:textguard_schema_subset(Repo, Dir),
    true = filelib:is_regular(Schema) orelse erlang:error(textguard_schema_subset_failed),
    Secrets = [
        begin
            Path = filename:join(Dir, Base),
            ok = file:write_file(Path, secret_token(), [write, binary, exclusive]),
            ok = file:change_mode(Path, 8#600),
            {Name, Path}
        end
     || {Name, Base} <- [
            {"TEXTGUARD_CHECK_SECRET_FILE", "check.secret"},
            {"TEXTGUARD_PUBLISH_SECRET_FILE", "publish.secret"}
        ]
    ],
    [
        {"TG20_SCHEMA_FILE", Schema},
        {"TG20_MIGRATION_UP", Up},
        {"TG20_MIGRATION_DOWN", Down}
        | Secrets
    ].

secret_token() ->
    %% secrets.token_urlsafe(48) 等价：64 字符 base64url 无填充。
    base64:encode(crypto:strong_rand_bytes(48), #{mode => urlsafe, padding => false}).

%% 本轮将创建的全部库名（自测用：每个都必须 ≤ 63 字符，PG 会静默截断更长的标识符）。
planned_db_names(Workers, Pid) ->
    [
        lists:flatten(io_lib:format("imboy_quality_w~p_~s", [K, Pid]))
     || K <- lists:seq(0, Workers - 1)
    ] ++
        ["imboy_quality_gsremind_" ++ Pid, "imboy_quality_hirdpoc_" ++ Pid] ++
        ["imboy_quality_ag31_" ++ T ++ "_" ++ Pid || T <- ["grant", "run", "recovery", "toolauth"]] ++
        [attv5_db_name(S, Pid) || {_, S} <- ?W403_ROOTS ++ ?REVIEW_ROOTS] ++
        [iso_db_name(R, Pid) || R <- ?ISOLATED_ROOTS].

%% talk_record 网关根（普通车道）：TALK_RECORD_PRIVATE_GARAGE_CONFIG 要求桶名恒为
%% talk-record-relay、endpoint 为 http://127.0.0.1:*；TALK_HTTP_AAC_FIXTURE 为合成 AAC。
%% JSON 键集 = 全部消费者读取的并集：网关根读连接 5 键，
%% private_garage 根另读 spool_dir（attachment_gateway_tmp_dir），缺键即 setup badkey。
talk_garage_env(Scratch, {ok, G}, Aac, Pid) ->
    Path = filename:join(Scratch, "garage_" ++ Pid ++ ".json"),
    Spool = filename:join(Scratch, "spool_" ++ Pid),
    {error, enoent} = file:read_link_info(Path),
    ok = file:make_dir(Spool),
    ok = write_json_exclusive(Path, #{
        endpoint => list_to_binary(maps:get(endpoint, G)),
        bucket => <<"talk-record-relay">>,
        region => list_to_binary(maps:get(region, G)),
        access_key => list_to_binary(maps:get(access_key, G)),
        secret_key => list_to_binary(maps:get(secret_key, G)),
        spool_dir => list_to_binary(Spool)
    }),
    [
        {"TALK_RECORD_PRIVATE_GARAGE_CONFIG", Path}
        | aac_env(Aac)
        %% 真 Garage gate 链 4 根的 A0_* 约定（scripts/test/*_gate.sh 同名 env）：
        %% 与 harness Garage 同源，夹具守卫 `false = os:getenv(K) =:= false` 必需。
    ] ++
        [
            {K, V}
         || {K, V} <-
                [
                    {"A0_ENDPOINT", maps:get(endpoint, G)},
                    {"A0_AK", maps:get(access_key, G)},
                    {"A0_SK", maps:get(secret_key, G)}
                ],
            V =/= undefined
        ];
talk_garage_env(_Ctrl, {error, _}, Aac, _Pid) ->
    aac_env(Aac).

aac_env({ok, Path}) -> [{"TALK_HTTP_AAC_FIXTURE", Path}];
aac_env({error, _}) -> [].

write_json_exclusive(Path, Map) ->
    ok = filelib:ensure_dir(Path),
    file:write_file(Path, iolist_to_binary(json:encode(Map)), [write, binary, exclusive]).

%% ---- 孤儿回收 ----

%% PID and names alone cannot establish ownership of old resources.
reap_orphans(C, _Args, Repo, Ctrl) ->
    {ok, _, Rows} = q(C, [
        "SELECT datname FROM pg_database WHERE datname LIKE 'imboy_quality_%' ",
        "OR datname LIKE 'attv5_chain_imboy_quality_%'"
    ]),
    DeadDbs = [
        N
     || {B} <- Rows,
        N <- [binary_to_list(B)],
        not lists:prefix("imboy_quality_tpl_", N),
        trailing_pid(N) =/= undefined,
        not pid_alive(trailing_pid(N))
    ],
    GarageDirs = dead_pid_dirs(filename:join([Ctrl, "runtime", "garage"])),
    ScratchDirs = [
        filename:join([Ctrl, "runtime", D, P])
     || D <- ["attv5", "hird", "textguard"], P <- dead_pid_dirs(filename:join([Ctrl, "runtime", D]))
    ],
    Configs = [
        F
     || F <- filelib:wildcard(filename:join(Repo, "config/sys.quality.*")),
        Pid <- [config_pid(F)],
        Pid =/= undefined,
        not pid_alive(Pid)
    ],
    orphan_recovery(DeadDbs, GarageDirs, ScratchDirs, Configs).

orphan_recovery([], [], [], []) ->
    #{<<"status">> => <<"no_unverified_orphans">>};
orphan_recovery(Dbs, Garage, Scratch, Configs) ->
    error(
        {unverified_orphans, #{
            databases => Dbs,
            garage_dirs => Garage,
            scratch_dirs => Scratch,
            config_files => Configs
        }}
    ).

dead_pid_dirs(Parent) ->
    case file:list_dir(Parent) of
        {ok, Names} ->
            [
                N
             || N <- Names,
                re:run(N, "^\\d+$") =/= nomatch,
                filelib:is_dir(filename:join(Parent, N)),
                not pid_alive(list_to_integer(N))
            ];
        _ ->
            []
    end.

trailing_pid(Name) ->
    case re:run(Name, "_(\\d+)$", [{capture, all_but_first, list}]) of
        {match, [P]} -> list_to_integer(P);
        nomatch -> undefined
    end.

%% config/sys.quality.<pid>.<tag>.config
config_pid(Path) ->
    case
        re:run(filename:basename(Path), "^sys\\.quality\\.(\\d+)\\.", [
            {capture, all_but_first, list}
        ])
    of
        {match, [P]} -> list_to_integer(P);
        nomatch -> undefined
    end.

pid_alive(Pid) when is_integer(Pid) ->
    Pid =:= list_to_integer(os:getpid()).

q(C, Sql) ->
    SqlStr = iolist_to_binary(Sql),
    case epgsql:squery(C, SqlStr) of
        {ok, _} = Ok -> Ok;
        {ok, _, _} = Ok -> Ok;
        {ok, _, _, _} = Ok -> Ok;
        {error, E} -> error({sql_failed, SqlStr, E})
    end.

%% ---- 回收 ----

%% 回收所有本轮克隆库（worker VM 已退出，后端断开有界等待）、停止私有 Garage、删除
%% runtime 目录（Garage 日志先存入 evidence）。回收失败不掩盖：记入结果并由退出码体现。
release(P) -> imboy_quality_env_cleanup:release(P).
release_with(P, D, S, C) -> imboy_quality_env_cleanup:release_with(P, D, S, C).
release_with(P, D, S, C, X) -> imboy_quality_env_cleanup:release_with(P, D, S, C, X).
cleanup_result(D, G, R) -> imboy_quality_env_cleanup:cleanup_result(D, G, R).
release_once(P) -> imboy_quality_env_cleanup:release_once(P).

%% ---- 配置副本 ----

%% 与 Makefile eunit-local 相同口径：每 worker K 一份私有 http 端口副本（19980+K /
%% 19970+K），database 指向本 worker 克隆，直连 PG，不写 git。
worker_config(Repo, K, Prepared) ->
    Src = maps:get(source_db, Prepared),
    Db =
        case Prepared of
            #{clones := Clones} when is_map_key(K, Clones) -> maps:get(K, Clones);
            _ -> Src
        end,
    imboy_quality_resources:write_config(Repo, sys_config_base(), integer_to_list(K), K, {Src, Db}).

cleanup_configs(Repo) ->
    case filelib:wildcard(filename:join(Repo, "config/sys.quality.*")) of
        [] -> ok;
        _ -> {error, config_ownership_not_verified}
    end.

%% ---- 辅助 ----

sys_config_base() ->
    case os:getenv("EUNIT_CONFIG") of
        false -> "config/sys.local";
        B -> B
    end.

pg_env(Args) ->
    #{
        host => maps:get(host, Args, "127.0.0.1"),
        port => integer_to_list(maps:get(port, Args, 4323)),
        user => maps:get(username, Args, "imboy_user"),
        pass => maps:get(password, Args, "")
    }.

close_quiet(C) ->
    try
        epgsql:close(C)
    catch
        _:_ -> ok
    end.

fmt(Term) -> iolist_to_binary(io_lib:format("~0p", [Term])).
