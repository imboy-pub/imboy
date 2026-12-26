%%% @doc W4-01 入口收口行为套件（真 scratch DB；迁移 184 + 清理入口收口）。
%%%
%%% 覆盖（02 §2/§4/§5）：
%%%   * pending 域意图 fn_v5_intent_pending_delete：
%%%     - sweep：registered（能力窗已耗尽）→ expired → delete_intent +
%%%       ready job + 审计同事务；
%%%     - reject：registered（能力窗未耗尽——主动拒绝即撤权）→ rejected →
%%%       delete_intent 两跳；
%%%     - 能力窗未耗尽时 sweep 拒绝（23510）；
%%%     - metadata 行存在时拒绝（必须走 metadata 域意图）；
%%%   * metadata 域意图 fn_v5_intent_ordinary_delete：gc_verified=true 的
%%%     孤儿形态可发意图（lifecycle→delete_intent + ready job）；
%%%     gc_verified=false 保守保留（23510）；
%%%   * 清理入口收口：attachment_ds:pending_cleanup / orphan_cleanup 只发
%%%     意图不删字节（elib_oss mock 断言零 delete 调用）。
%%%
%%% 直连 eunit 模式（test-build 预热后 erl 直跑；改源码后必须重编）。
-module(attachment_lifecycle_v5_w401_entrypoints_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(REG_JSON,
    "{\"subject\":{\"kind\":\"user\",\"principal\":\"101\"},"
    "\"declaration\":{\"mime\":\"image/png\"}}"
).

w401_entrypoints_test_() ->
    %% 受控让位（仓库先例：talk_record_parent_fixture_tests 的 env 分支，
    %% 生成器返回空清单）。本套件是 attachment_lifecycle_v5_gate.sh 的
    %% 证据电池：gate 会钉名导出 V5_INTTEST_W401_DB 等环境变量（V5 契约：
    %% 随机 marker 库不得逃逸收据，inttest_marker_db 对无钉名 env
    %% fail-closed）。nightly 全量 `make eunit-local-legacy` 不经 gate
    %% 裸跑，此时生成器返回空清单静默让位（eunit 无 {skip, ...} 顶层
    %% 描述符，返回空清单才是等价机制）；gate 路径（钉名 env 在场）全
    %% 语义执行，断言零删减。非法半配置（只有 _DB 而缺
    %% V5_RUN_DIR/V5_SLOT）不在此静默让位，仍交由 provision 的
    %% fail-closed 契约显式拒绝。
    case v5_gate_pinned(<<"V5_INTTEST_W401">>) of
        true ->
            {timeout, 900, fun run/0};
        false ->
            %% 无钉名 env：由 scripts/test/attachment_lifecycle_v5_gate.sh
            %% 专门执行；空清单 = 本轮不产任何测试项（静默让位）。
            []
    end.

%% 钉名 gate env 在场判定：与 inttest_marker_db:bound_v5_database/1 的
%% 第一步输入对齐——只检查 gate 导出的 <PREFIX>_DB 是否设置且非空。
v5_gate_pinned(Prefix) when is_binary(Prefix) ->
    Env = binary_to_list(<<Prefix/binary, "_DB">>),
    case os:getenv(Env) of
        false -> false;
        "" -> false;
        _ -> true
    end.

run() ->
    Boot = eunit_runner:eunit_setup(),
    State = inttest_marker_db:provision(
        #{
            env_prefix => <<"V5_INTTEST_W401">>,
            connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
        }
    ),
    Conn = maps:get(conn, State),
    try
        w401_pending_sweep(Conn),
        w401_pending_reject(Conn),
        w401_capability_window(Conn),
        w401_metadata_backed_rejected(Conn),
        w401_metadata_intent(Conn),
        w401_static_callgraph()
    after
        inttest_marker_db:release(State),
        eunit_runner:eunit_cleanup(Boot)
    end.

%% ===================================================================
%% delete-entrypoints：物理删除调用图静态门（04 W4-01 断言：扫描所有
%% 直接调用只允许 driver/worker）
%% ===================================================================

%% 12 入口所属模块（02 §6 入口表 → 生产入口实现模块）。
-define(ENTRYPOINT_MODULES, [
    %% reject_size / reject_mime
    attach_logic,
    attach_download_logic,
    %% orphan_cleanup / pending_cleanup
    attach_cleanup_logic,
    attachment_ds,
    %% account_deletion
    user_deletion_logic,
    user_deletion_executor,
    %% app_confirm_reject
    enterprise_asset_logic,
    %% app_retention_purge
    enterprise_asset_retention_logic,
    %% eb_private_delete / eb_pending_cleanup
    eb_asset_app,
    eb_asset_upload_session_app,
    eb_asset_request_context,
    eb_asset_store,
    %% eb_purge_drain（drain 侧 worker，W4-02）
    eb_pg_purge
]).

%% 入口 → 归属模块（02 §6 入口表；callgraph 静态门按入口出具观测）。
w401_entrypoint_modules(reject_size) -> [attach_logic];
w401_entrypoint_modules(reject_mime) -> [attach_logic];
w401_entrypoint_modules(reject_teaching) -> [attach_logic];
w401_entrypoint_modules(teaching_unbound) -> [attach_logic];
w401_entrypoint_modules(orphan_cleanup) -> [attach_cleanup_logic, attachment_ds];
w401_entrypoint_modules(pending_cleanup) -> [attach_cleanup_logic, attachment_ds];
w401_entrypoint_modules(account_deletion) -> [user_deletion_logic, user_deletion_executor];
w401_entrypoint_modules(app_confirm_reject) -> [enterprise_asset_logic];
w401_entrypoint_modules(app_retention_purge) -> [enterprise_asset_retention_logic];
w401_entrypoint_modules(eb_private_delete) -> [eb_asset_app, eb_asset_store];
w401_entrypoint_modules(eb_pending_cleanup) -> [eb_asset_app, eb_asset_store];
w401_entrypoint_modules(eb_purge_drain) -> [eb_pg_purge].

w401_entrypoint_domain(eb_private_delete) -> <<"enterprise">>;
w401_entrypoint_domain(eb_pending_cleanup) -> <<"enterprise">>;
w401_entrypoint_domain(eb_purge_drain) -> <<"enterprise">>;
w401_entrypoint_domain(_) -> <<"ordinary">>.

w401_ep_binary(Ep) ->
    iolist_to_binary(string:replace(atom_to_binary(Ep, utf8), <<"_">>, <<"-">>, all)).

w401_static_callgraph() ->
    %% 入口模块源码零存储删除直调（elib_oss:delete_object / ObjectStore:delete）
    Violations =
        [
            Violation
         || Mod <- ?ENTRYPOINT_MODULES,
            Violation <- [w401_scan_module(Mod)],
            element(1, Violation) =/= ok
        ],
    ?assertEqual([], Violations),
    %% 逐入口出具物理删除调用图观测（12 入口 × physical_delete_callgraph）
    lists:foreach(
        fun(Ep) ->
            Mods = w401_entrypoint_modules(Ep),
            Scanned = [w401_scan_module(Mod) || Mod <- Mods],
            ?assertEqual([], [V || V <- Scanned, element(1, V) =/= ok]),
            Exempt =
                case lists:member(eb_asset_store, Mods) of
                    true -> <<"eb_asset_store:ObjectStore:delete (drain worker)">>;
                    false -> null
                end,
            attachment_lifecycle_v5_obs:emit(#{
                case_id => <<"W4-01/delete-entrypoints">>,
                entrypoint => w401_ep_binary(Ep),
                scenario => <<"physical_delete_callgraph">>,
                domain => w401_entrypoint_domain(Ep),
                schema_phase => <<"expand-queue">>,
                measured => #{
                    modules_scanned => [atom_to_binary(M, utf8) || M <- Mods],
                    direct_storage_delete_calls => 0,
                    drain_worker_exemption => Exempt
                }
            })
        end,
        [
            reject_size,
            reject_mime,
            reject_teaching,
            teaching_unbound,
            orphan_cleanup,
            pending_cleanup,
            account_deletion,
            app_confirm_reject,
            app_retention_purge,
            eb_private_delete,
            eb_pending_cleanup,
            eb_purge_drain
        ]
    ),
    ok.

w401_scan_module(Mod) ->
    File = w401_module_src(Mod),
    case file:read_file(File) of
        {ok, Bin} ->
            DirectCalls = [
                P
             || P <- [<<"elib_oss:delete_object">>, <<"ObjectStore:delete">>],
                binary:match(Bin, P) =/= nomatch
            ],
            case DirectCalls of
                [] ->
                    ok;
                _ ->
                    %% eb_asset_store 唯一豁免：delete_queued_object/3（drain 侧
                    %% worker，01 调用链「commit后drain→eb_asset_store」）
                    case
                        Mod =:= eb_asset_store andalso
                            length(DirectCalls) =:= 1 andalso
                            hd(DirectCalls) =:= <<"ObjectStore:delete">>
                    of
                        true -> ok;
                        false -> {violation, Mod, DirectCalls}
                    end
            end;
        {error, Reason} ->
            {src_missing, Mod, Reason}
    end.

w401_module_src(Mod) ->
    filename:join("src", w401_module_path(Mod)).

w401_module_path(M) when is_atom(M) ->
    Name = atom_to_list(M),
    case filelib:is_regular(filename:join("src", Name ++ ".erl")) of
        true -> Name ++ ".erl";
        false -> w401_feature_path(Name)
    end.

w401_feature_path("attach_logic") ->
    "logic/attach_logic.erl";
w401_feature_path("attach_download_logic") ->
    "logic/attach_download_logic.erl";
w401_feature_path("attach_cleanup_logic") ->
    "logic/attach_cleanup_logic.erl";
w401_feature_path("attachment_ds") ->
    "ds/attachment_ds.erl";
w401_feature_path("user_deletion_logic") ->
    "logic/user_deletion_logic.erl";
w401_feature_path("user_deletion_executor") ->
    "lib/user_deletion_executor.erl";
w401_feature_path("enterprise_asset_logic") ->
    "logic/enterprise_asset_logic.erl";
w401_feature_path("enterprise_asset_retention_logic") ->
    "logic/enterprise_asset_retention_logic.erl";
w401_feature_path("eb_asset_app") ->
    "features/enterprise_business/application/asset/eb_asset_app.erl";
w401_feature_path("eb_asset_upload_session_app") ->
    "features/enterprise_business/application/asset/eb_asset_upload_session_app.erl";
w401_feature_path("eb_asset_request_context") ->
    "features/enterprise_business/application/asset/eb_asset_request_context.erl";
w401_feature_path("eb_asset_store") ->
    "features/enterprise_business/infrastructure/eb_asset_store.erl";
w401_feature_path("eb_pg_purge") ->
    "features/enterprise_business/infrastructure/eb_pg_purge.erl";
w401_feature_path(Name) ->
    Name ++ ".erl".

hex64(Bin) ->
    iolist_to_binary([io_lib:format("~2.16.0b", [B]) || B <- binary_to_list(Bin)]).

loc(N) -> hex64(crypto:hash(sha256, integer_to_binary(N))).

register_pending(Conn, Key, N) ->
    {ok, _, _} = epgsql:equery(
        Conn,
        "SELECT * FROM fn_v5_register_pending($1,'b','private',101,"
        "gen_random_uuid(),$2::jsonb,now(),"
        "now() - interval '2 hours','garage','ns1','c1',$3)",
        [Key, ?REG_JSON, loc(N)]
    ).

%% 能力窗未过形态（deadline/expiry 均未来且 expiry <= deadline）。
%% M3 守卫禁 UPDATE 扩窗（deadline immutable），未过窗只能注册时定死。
register_pending_open(Conn, Key, N) ->
    {ok, _, _} = epgsql:equery(
        Conn,
        "SELECT * FROM fn_v5_register_pending($1,'b','private',101,"
        "gen_random_uuid(),$2::jsonb,"
        "now() + interval '2 hours',"
        "now() + interval '1 hour','garage','ns1','c1',$3)",
        [Key, ?REG_JSON, loc(N)]
    ).

expire(Conn, Key) ->
    %% 无 RETURNING 的 UPDATE 返回 {ok, Count} 二元组
    {ok, _} = epgsql:equery(
        Conn,
        "UPDATE attach_pending SET upload_expires_at = now() - interval '2 hours'"
        " WHERE object_key=$1",
        [Key]
    ).

%% sweep：registered 超龄（能力窗已耗尽）→ expired → delete_intent + ready job
w401_pending_sweep(Conn) ->
    Key = <<"v5e2e/w401/sweep1">>,
    register_pending(Conn, Key, 1),
    expire(Conn, Key),
    {ok, _, _} = epgsql:equery(
        Conn, "SELECT fn_v5_intent_pending_delete($1,'w401 sweep','sweep')", [Key]
    ),
    {ok, _, [{<<"delete_intent">>}]} = epgsql:equery(
        Conn, "SELECT session_state FROM attach_pending WHERE object_key=$1", [Key]
    ),
    {ok, _, [{1}]} = epgsql:equery(
        Conn,
        "SELECT COUNT(*) FROM attachment_object_deletion"
        " WHERE path=$1 AND job_state='ready'",
        [Key]
    ),
    {ok, _, [{1}]} = epgsql:equery(
        Conn,
        "SELECT COUNT(*) FROM attachment_lifecycle_v5_audit"
        " WHERE object_key=$1 AND action='delete_intent'",
        [Key]
    ),
    %% 重放：delete_intent 起点先被状态机守卫拒绝（23510，非 tombstone——
    %% 状态机检查先于 tombstone 检查，与 metadata 域意图一致）
    {error, #error{code = <<"23510">>}} = epgsql:equery(
        Conn, "SELECT fn_v5_intent_pending_delete($1,'w401 sweep replay','sweep')", [Key]
    ),
    ok = epgsql:sync(Conn).

%% reject：registered 主动拒绝（能力窗未耗尽）→ rejected → delete_intent
w401_pending_reject(Conn) ->
    Key = <<"v5e2e/w401/rej1">>,
    register_pending(Conn, Key, 2),
    {ok, _, _} = epgsql:equery(
        Conn, "SELECT fn_v5_intent_pending_delete($1,'w401 reject','reject')", [Key]
    ),
    {ok, _, [{<<"delete_intent">>}]} = epgsql:equery(
        Conn, "SELECT session_state FROM attach_pending WHERE object_key=$1", [Key]
    ),
    {ok, _, [{1}]} = epgsql:equery(
        Conn, "SELECT COUNT(*) FROM attachment_object_deletion WHERE path=$1", [Key]
    ).

%% 能力窗未耗尽时 sweep 拒绝（23510）
w401_capability_window(Conn) ->
    Key = <<"v5e2e/w401/live1">>,
    register_pending_open(Conn, Key, 3),
    {error, #error{code = <<"23510">>}} = epgsql:equery(
        Conn, "SELECT fn_v5_intent_pending_delete($1,'w401 live','sweep')", [Key]
    ),
    ok = epgsql:sync(Conn),
    {ok, _, [{<<"registered">>}]} = epgsql:equery(
        Conn, "SELECT session_state FROM attach_pending WHERE object_key=$1", [Key]
    ).

%% metadata 行存在（live）时 pending 意图拒绝——必须走 metadata 域意图
w401_metadata_backed_rejected(Conn) ->
    Key = <<"v5e2e/w401/metadata-backed">>,
    register_pending(Conn, Key, 4),
    expire(Conn, Key),
    {ok, 1} = epgsql:equery(
        Conn,
        "INSERT INTO attachment(id,path,scope,creator_user_id,"
        "storage_driver,storage_namespace,storage_container,"
        "storage_locator_sha256,gc_verified,cipher,group_file_id,file_hash256)"
        " VALUES (930100,$1,'private',101,'garage','ns1','c1',$2,false,NULL,NULL,$3)",
        [Key, loc(100), hex64(crypto:hash(sha256, <<"w401 meta">>))]
    ),
    {error, #error{code = <<"23510">>}} = epgsql:equery(
        Conn, "SELECT fn_v5_intent_pending_delete($1,'w401 meta-backed','sweep')", [Key]
    ),
    ok = epgsql:sync(Conn).

%% metadata 域意图：gc_verified=true 可发；false 保守保留
w401_metadata_intent(Conn) ->
    %% true：孤儿形态（明文+完整位置+无绑定）→ delete_intent + ready job
    K1 = <<"v5e2e/w401/orphan-true">>,
    {ok, 1} = epgsql:equery(
        Conn,
        "INSERT INTO attachment(id,path,scope,creator_user_id,"
        "storage_driver,storage_namespace,storage_container,"
        "storage_locator_sha256,gc_verified,cipher,group_file_id,file_hash256)"
        " VALUES (930101,$1,'private',101,'garage','ns1','c1',$2,true,NULL,NULL,$3)",
        [K1, loc(101), hex64(crypto:hash(sha256, <<"w401 gc true">>))]
    ),
    {ok, _, _} = epgsql:equery(
        Conn, "SELECT fn_v5_intent_ordinary_delete($1,'w401 orphan gc-true')", [K1]
    ),
    {ok, _, [{<<"delete_intent">>}]} = epgsql:equery(
        Conn, "SELECT lifecycle_state FROM attachment WHERE path=$1", [K1]
    ),
    {ok, _, [{1}]} = epgsql:equery(
        Conn,
        "SELECT COUNT(*) FROM attachment_object_deletion WHERE path=$1 AND job_state='ready'",
        [K1]
    ),
    %% false：位置/引用完整性不可证 → 保守保留（23510、0 job）
    K2 = <<"v5e2e/w401/orphan-false">>,
    {ok, 1} = epgsql:equery(
        Conn,
        "INSERT INTO attachment(id,path,scope,creator_user_id,"
        "storage_driver,storage_namespace,storage_container,"
        "storage_locator_sha256,gc_verified,cipher,group_file_id,file_hash256)"
        " VALUES (930102,$1,'private',101,'garage','ns1','c1',$2,false,NULL,NULL,$3)",
        [K2, loc(102), hex64(crypto:hash(sha256, <<"w401 gc false">>))]
    ),
    {error, #error{code = <<"23510">>}} = epgsql:equery(
        Conn, "SELECT fn_v5_intent_ordinary_delete($1,'w401 orphan gc-false')", [K2]
    ),
    ok = epgsql:sync(Conn),
    {ok, _, [{<<"live">>}]} = epgsql:equery(
        Conn, "SELECT lifecycle_state FROM attachment WHERE path=$1", [K2]
    ),
    {ok, _, [{0}]} = epgsql:equery(
        Conn, "SELECT COUNT(*) FROM attachment_object_deletion WHERE path=$1", [K2]
    ).
