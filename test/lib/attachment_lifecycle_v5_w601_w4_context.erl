%%% @doc W6-01 E 组（W4-01/W4-02/W4-04 共 450 叶）共享 fixture 上下文。
%%% 队列协议原语（claim/ack/reap/drain）在 w601_w4_queueproto。
%%%
%%% 每套件一个 {setup,...}：独立 marker DB（env_prefix 各异）+ 真实 garage
%%% registry（指向 W202_GARAGE_* 真实桶）。身份三元组
%%% (driver, ns, container, locator) 一律由 registry 解析
%%% （attachment_storage:identity），garage 探针字节是真实写读。
%%% V3-20：disk 驱动退役，disk root/disk 探针维度随驱动删除，残存的
%%% disk 叶展开在 ns/container/put_probe 处 fail-closed 暴露。
%%%
%%% schema_phase 恒 <<"integrated">>（合同 W6-01/real-pg-garage 全部叶的
%%% 叶值）；emit 只在场景断言全过后发生。
-module(attachment_lifecycle_v5_w601_w4_context).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-export([
    setup/1,
    cleanup/1,
    leaf/2,
    emit/5,
    ns/2,
    container/2,
    triple/3,
    put_probe/4,
    assert_probe_intact/4,
    seed_tenants/1,
    seed_scoped_asset/7,
    seed_system_asset/7,
    install_system_governance/4,
    seed_group_asset/7,
    seed_pending_session/4,
    seed_orphan_row/5,
    seed_eb_asset_row/7,
    seed_ordinary_job_row/6,
    install_governance/3,
    install_eb_hold/2,
    fixtures/0,
    fixture_index/1,
    await_upload_expiry/2,
    registration_fixture/2,
    receipt_fixture/1,
    barrier_connect/1,
    wait_lock/3,
    token/0,
    unique_key/1,
    hex64/1,
    loc/1,
    leaf_id/1,
    q/2,
    q/3,
    e/2,
    e/3
]).

-define(ORD, <<"ordinary">>).
-define(ENT, <<"enterprise">>).
-define(XDOM, <<"cross_domain">>).
-define(NS_GARAGE, <<"w601-w4-garage">>).
-define(PROBES, w601_w4_probes).

%% ---------------------------------------------------------------- setup

setup(Prefix) ->
    Boot = eunit_runner:eunit_setup(),
    Db = inttest_marker_db:provision(#{
        env_prefix => Prefix,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
    }),
    PriorRegistry = application:get_env(imboy, attachment_storage_registry),
    PriorGarage = application:get_env(imboy, garage),
    Conn = maps:get(conn, Db),
    try
        Garage = garage_env(),
        ok = application:set_env(imboy, garage, Garage),
        ok = ensure_started(inets),
        ok = ensure_started(ssl),
        %% V3-20：disk 驱动退役，registry 只装 garage 根（run-owned 目录不再建）。
        Registry = registry(Garage),
        ok = application:set_env(imboy, attachment_storage_registry, Registry),
        case attachment_storage:validate_registry() of
            ok -> ok;
            Other -> erlang:error({w601_registry_not_executable, Other})
        end,
        Probes = ets:new(?PROBES, [public, ordered_set]),
        ok = seed_tenants(Conn),
        #{
            boot => Boot,
            db => Db,
            conn => Conn,
            garage => Garage,
            probes => Probes,
            prior_registry => PriorRegistry,
            prior_garage => PriorGarage
        }
    catch
        Class:Reason:Stack ->
            restore_env(PriorRegistry, PriorGarage),
            inttest_marker_db:release(Db),
            eunit_runner:eunit_cleanup(Boot),
            erlang:raise(Class, Reason, Stack)
    end.

cleanup(#{
    boot := Boot,
    db := Db,
    probes := Probes,
    prior_registry := PriorRegistry,
    prior_garage := PriorGarage
}) ->
    delete_garage_probes(Probes),
    restore_env(PriorRegistry, PriorGarage),
    inttest_marker_db:release(Db),
    eunit_runner:eunit_cleanup(Boot),
    ok.

delete_garage_probes(Probes) ->
    case application:get_env(imboy, garage) of
        {ok, #{bucket := Bucket}} ->
            [
                case attachment_storage_garage:head_bounded(?NS_GARAGE, Bucket, Key) of
                    {ok, _} ->
                        ok = attachment_storage_garage:delete(?NS_GARAGE, Bucket, Key);
                    %% 场景内已被合法删除（如 kill_after_delete 字节消失证明）
                    {error, _} ->
                        ok
                end
             || {_K, Key} <- ets:tab2list(Probes)
            ],
            ok;
        _ ->
            ok
    end.

restore_env({ok, V}, PG) ->
    ok = application:set_env(imboy, attachment_storage_registry, V),
    restore_garage(PG);
restore_env(undefined, PG) ->
    ok = application:unset_env(imboy, attachment_storage_registry),
    restore_garage(PG).

restore_garage({ok, V}) -> application:set_env(imboy, garage, V);
restore_garage(undefined) -> application:unset_env(imboy, garage).

ensure_started(App) ->
    case application:ensure_all_started(App) of
        {ok, _} -> ok;
        {error, {already_started, _}} -> ok;
        {error, Reason} -> erlang:error({w601_app_start_failed, App, Reason})
    end.

garage_env() ->
    Keys = [
        "W202_GARAGE_ENDPOINT",
        "W202_GARAGE_BUCKET",
        "W202_GARAGE_ACCESS_KEY",
        "W202_GARAGE_SECRET_KEY"
    ],
    Values = [os:getenv(K) || K <- Keys],
    case lists:all(fun(V) -> is_list(V) andalso V =/= "" end, Values) of
        false ->
            erlang:error({no_go, garage_env_missing, lists:zip(Keys, Values)});
        true ->
            [EP, Bucket, AK, SK] = [list_to_binary(V) || V <- Values],
            #{endpoint => EP, bucket => Bucket, access_key => AK, secret_key => SK}
    end.

%% V3-20：disk 驱动退役，disk_base/temp_parent（V5_DISK_ROOT run-owned 目录）
%% 随驱动删除，registry 只装 garage 根。

registry(Garage) ->
    %% w403p-garage namespace（w403_predecessor_support 的 ns()/container()，
    %% intent 回放复用其封印形态）声明为同物理根的 **aliases**：生产冻结校验
    %% attachment_storage:validate_registry（duplicate_physical_root）拒绝两个
    %% root 共享同一物理 locator {driver, endpoint, container}——此前 w403p-garage
    %% 作为独立 root 指向同一 garage endpoint+bucket，setup 直接被拒
    %% （w601_registry_not_executable）。alias 归 canonical root
    %% （resolve/1 namespace_matches），identity/frozen_location 照常解析。
    %% V3-20：w403p-disk alias 随 disk root 一并退役（w403p disk 侧在
    %% predecessor_support fail-closed）。
    %% 生产 attachment_storage:registry/0 只认 version=1 信封（缺 version 的
    %% 值一律替换为空 registry → validate_registry 报 empty_roots），故按
    %% imboy_env 的构造形状包装（对照 w403_storage_tests 的 registry 信封）。
    #{
        version => 1,
        roots => #{
            <<"w601-garage-root">> => #{
                driver => <<"garage">>,
                namespace => ?NS_GARAGE,
                aliases => [<<"w403p-garage">>],
                endpoint => maps:get(endpoint, Garage),
                container => maps:get(bucket, Garage)
            }
        },
        upload_namespaces => #{}
    }.

%% ------------------------------------------------------- identity / probe

%% V3-20：disk 驱动退役，disk 维度子句随驱动删除（残存 disk 叶 case_clause 暴露）。
ns(_State, <<"garage">>) -> ?NS_GARAGE.

container(State, <<"garage">>) -> maps:get(bucket, maps:get(garage, State)).

%% registry 解析的冻结身份三元组（locator digest 含 root endpoint/container）。
triple(State, Driver, Key) ->
    Ns = ns(State, Driver),
    Container = container(State, Driver),
    {ok, #{locator_digest := Digest}} =
        attachment_storage:identity(Ns, Container, Key),
    #{
        driver => Driver,
        namespace => Ns,
        container => Container,
        locator => Digest
    }.

%% 真实 driver 写探针字节；garage 探针登记进 ets，cleanup 时 HEAD-仍在 + DELETE。
%% V3-20：disk 驱动退役，disk 探针分支随驱动删除。
put_probe(State, <<"garage">>, Key, Bytes) ->
    Bucket = container(State, <<"garage">>),
    ok = attachment_storage_garage:put(?NS_GARAGE, Bucket, Key, Bytes),
    {ok, Bytes} = attachment_storage_garage:read(?NS_GARAGE, Bucket, Key),
    true = ets:insert(maps:get(probes, State), {Key, Key}),
    ok.

%% V3-20：disk 驱动退役，disk 探针分支随驱动删除。
assert_probe_intact(State, <<"garage">>, Key, Bytes) ->
    Bucket = container(State, <<"garage">>),
    {ok, Bytes} = attachment_storage_garage:read(?NS_GARAGE, Bucket, Key),
    {ok, #{size := Size}} =
        attachment_storage_garage:head_bounded(?NS_GARAGE, Bucket, Key),
    Size = byte_size(Bytes),
    ok.

%% ------------------------------------------------------------ leaf/emit

leaf({Case, Entry, Driver, Scenario, Domain} = Spec, Fun) ->
    {
        leaf_desc(Spec),
        {timeout, 240, fun() ->
            Measured = Fun(),
            emit(Case, Entry, Scenario, Domain, Measured#{driver => Driver})
        end}
    }.

leaf_desc({Case, Entry, Driver, Scenario, Domain}) ->
    binary_to_list(
        iolist_to_binary([
            short_case(Case), "/", Entry, "/", Driver, "/", Scenario, "/", Domain
        ])
    ).

short_case(Case) ->
    [_, Short] = binary:split(Case, <<"/">>),
    Short.

emit(Case, Entry, Scenario, Domain, Measured) ->
    attachment_lifecycle_v5_obs:emit(#{
        case_id => Case,
        entrypoint => Entry,
        scenario => Scenario,
        domain => Domain,
        schema_phase => <<"integrated">>,
        measured => Measured
    }).

%% -------------------------------------------------------------- SQL 原语

q(Conn, Sql) -> q(Conn, Sql, []).

q(Conn, Sql, Params) ->
    case epgsql:equery(Conn, Sql, Params) of
        {ok, _} -> ok;
        {ok, _, _} -> ok;
        {error, Reason} -> erlang:error({w601_sql_failed, Reason, Sql})
    end.

e(Conn, Sql) -> e(Conn, Sql, []).

e(Conn, Sql, Params) -> epgsql:equery(Conn, Sql, Params).

token() ->
    H = binary:encode_hex(crypto:strong_rand_bytes(16), lowercase),
    <<A:8/binary, B:4/binary, C:4/binary, D:4/binary, E:12/binary>> = H,
    <<A/binary, "-", B/binary, "-", C/binary, "-", D/binary, "-", E/binary>>.

unique_key(Prefix) ->
    <<Prefix/binary, "-", (binary:encode_hex(crypto:strong_rand_bytes(8), lowercase))/binary>>.

hex64(Bin) ->
    iolist_to_binary([io_lib:format("~2.16.0b", [B]) || B <- binary_to_list(Bin)]).

loc(N) -> hex64(crypto:hash(sha256, integer_to_binary(N))).

%% 组内叶序号（进程字典自增）：同组内每叶 key/id 空间隔离。
%% 计数从 per-VM 随机残段（attempt_salt，0..79999）起步而非 1：gate 的
%% w601_w4queue 步 try 1..3 重试共用同一 bound 库（attv5_<slot>_w601，
%% 步内不重建），各模块确定性 id（94x000000000 + (base rem N)*1000 + 序号）
%% 跨 try 重算必撞主键——三跑实证 eunit-w4queue.log:433 起全部种子组
%% unique_violation（首叶即撞，attempt 1 已落行）。盐只平移带内子段：
%% 残段上限 79999 + 叶数（<200）使各模块带内位移 <8.1e7 < 带宽 1e8，
%% 不越界到相邻模块带（941→9419→944→946→…→952），单 attempt 内单调
%% 自增性质不变。对照 w3_support:fresh_hold_id 的键隔离先例；
%% 断言全部经变量引用 id，无字面值断言（不放宽任何断言）。
leaf_id(Tag) ->
    N =
        case get({w601_leaf_seq, Tag}) of
            undefined -> attempt_salt() + 1;
            K -> K + 1
        end,
    put({w601_leaf_seq, Tag}, N),
    N.

%% per-VM 随机残段（同一次 eunit VM = gate 步的一次 try）：取一次缓存于
%% persistent_term，全模块共享；crypto 随机保证跨 try 不重复。
attempt_salt() ->
    case persistent_term:get({?MODULE, w601_attempt_salt}, undefined) of
        undefined ->
            Salt = binary:decode_unsigned(crypto:strong_rand_bytes(3)) rem 80000,
            persistent_term:put({?MODULE, w601_attempt_salt}, Salt),
            Salt;
        S ->
            S
    end.

%% ---------------------------------------------------------------- 种子

seed_tenants(Conn) ->
    q(
        Conn,
        "INSERT INTO public.\"user\" (id, account, nickname, password, status,"
        " account_type, reg_ip, reg_cosv, created_at)"
        " VALUES (101, 'w601-u', 'w601', '', 1, 0, '127.0.0.1', 'w601', now())"
        " ON CONFLICT (id) DO NOTHING"
    ),
    q(
        Conn,
        "INSERT INTO organization(id,name,owner_id) VALUES (9101,'w601-org',101)"
        " ON CONFLICT (id) DO NOTHING"
    ),
    q(
        Conn,
        "INSERT INTO workspace(organization_id,id,name,owner_id,branding)"
        " VALUES (9101,9102,'w601-ws',101,'{}') ON CONFLICT (id) DO NOTHING"
    ),
    q(
        Conn,
        "INSERT INTO enterprise_application"
        " (id, organization_id, application_key, name, status)"
        " VALUES (9103, 9101, 'w601-9103', 'w601 app', 'active')"
        " ON CONFLICT (organization_id, id) DO NOTHING"
    ),
    ok.

registration_fixture(Scope, ScopeRef) ->
    jsone:encode(#{
        <<"subject">> => #{<<"kind">> => <<"user">>, <<"principal">> => <<"101">>},
        <<"declaration">> => #{
            <<"mime">> => <<"image/png">>,
            <<"scope">> => Scope,
            <<"scope_ref">> => ScopeRef
        }
    }).

receipt_fixture(N) ->
    Hex = hex64(crypto:hash(sha256, integer_to_binary(N))),
    [
        "{\"version\":1,\"sha256\":\"",
        Hex,
        "\",\"size_bytes\":\"16\","
        "\"mime\":\"image/png\"}"
    ].

%% confirmed 元数据资产（W4-01 hold/delete/race 面）：注册（driver 三元组 +
%% scope）+ pin + attachment 行（同三元组）+ confirm + 能力窗自然耗尽。
%% fn_v5_register_pending 为 12 参（00000191 定稿）：location 四元组
%% (driver, namespace, container, locator) 必须逐位对齐。
seed_scoped_asset(State, Conn, Key, Id, Driver, Scope, ScopeRef) ->
    Registration = registration_fixture(Scope, ScopeRef),
    seed_asset(State, Conn, Key, Id, Driver, Scope, ScopeRef, 101, Registration).

seed_system_asset(State, Conn, Key, Id, Driver, Ctx, ScopeRef) ->
    Org = maps:get(organization_id, Ctx),
    #{source_kind := integration_system, source_id := Sys} = enterprise_internal_auth:audit_source(
        Ctx
    ),
    Registration = jsone:encode(#{
        <<"subject">> => #{
            <<"kind">> => <<"integration_system">>,
            <<"principal">> => integer_to_binary(Sys),
            <<"org_id">> => integer_to_binary(Org)
        },
        <<"declaration">> => #{
            <<"scope">> => <<"enterprise">>,
            <<"mime">> => <<"image/png">>,
            <<"org_id">> => Org,
            <<"integration_system_id">> => Sys
        }
    }),
    seed_asset(State, Conn, Key, Id, Driver, <<"enterprise">>, ScopeRef, 0, Registration).

seed_asset(State, Conn, Key, Id, Driver, Scope, ScopeRef, Creator, Registration) ->
    Triple = triple(State, Driver, Key),
    q(
        Conn,
        "SELECT * FROM fn_v5_register_pending($1,'b',$2,$8,"
        "gen_random_uuid(),$3::jsonb,now() + interval '2 hours',"
        "now() + interval '3 seconds',$4,$5,$6,$7)",
        [
            Key,
            Scope,
            Registration,
            maps:get(driver, Triple),
            maps:get(namespace, Triple),
            maps:get(container, Triple),
            maps:get(locator, Triple),
            Creator
        ]
    ),
    q(
        Conn,
        "SELECT fn_v5_pin_pending_content($1,$2::jsonb)",
        [Key, receipt_fixture(Id)]
    ),
    q(
        Conn,
        "INSERT INTO attachment(id,path,scope,scope_ref,creator_user_id,"
        "storage_driver,storage_namespace,storage_container,"
        "storage_locator_sha256,gc_verified,cipher,group_file_id,file_hash256,"
        "referer_time)"
        " VALUES ($1,$2,$3,$4,$10,$5,$6,$7,$8,true,NULL,NULL,$9,0)",
        [
            Id,
            Key,
            Scope,
            ScopeRef,
            maps:get(driver, Triple),
            maps:get(namespace, Triple),
            maps:get(container, Triple),
            maps:get(locator, Triple),
            hex64(crypto:hash(sha256, integer_to_binary(Id))),
            Creator
        ]
    ),
    q(Conn, "SELECT fn_v5_confirm_pending($1,$2)", [Key, Id]),
    await_upload_expiry(Conn, Key),
    #{id => Id, key => Key, triple => Triple}.

%% 群文件形态种子（W4-01 reference-gc-race 面）：绑定行按 Bound 保留/释放，
%% 能力窗已过 => gc 资格可证明。
seed_group_asset(State, Conn, Key, Id, GfId, Driver, Bound) ->
    Asset = seed_scoped_asset(State, Conn, Key, Id, Driver, <<"group">>, <<"66">>),
    %% Preserve the historical binding ID even when its group_file row is absent.
    %% The live row's presence then distinguishes bound from released fixtures.
    %% 即便 group_file 行已释放也保留历史绑定 ID，以行是否存在区分绑定/已释放。
    q(Conn, "UPDATE attachment SET group_file_id=$2 WHERE id=$1", [Id, GfId]),
    case Bound of
        true ->
            q(
                Conn,
                "INSERT INTO group_file(id,group_id,file_id,uploader_id,file_name,"
                "file_type,file_category,file_url,file_size) VALUES"
                " ($1,66,$2,'101','t.bin','image/png','image','u',16)",
                [GfId, integer_to_binary(GfId)]
            );
        false ->
            ok
    end,
    Asset#{gf_id => GfId, bound => Bound}.

%% 过期 pending 会话（W4-01 pending 域 hold 面 + W4-02 恢复面）。
seed_pending_session(State, Conn, Key, Driver) ->
    Triple = triple(State, Driver, Key),
    q(
        Conn,
        "SELECT * FROM fn_v5_register_pending($1,'b','private',101,"
        "gen_random_uuid(),$2::jsonb,now(),now() - interval '2 hours',$3,$4,$5,$6)",
        [
            Key,
            jsone:encode(#{
                <<"subject">> => #{<<"kind">> => <<"user">>, <<"principal">> => <<"101">>},
                <<"declaration">> => #{<<"mime">> => <<"image/png">>}
            }),
            maps:get(driver, Triple),
            maps:get(namespace, Triple),
            maps:get(container, Triple),
            maps:get(locator, Triple)
        ]
    ),
    Triple.

%% gc_verified 明文无绑定孤儿。
seed_orphan_row(Conn, Id, Key, Triple, RefererTime) ->
    q(
        Conn,
        "INSERT INTO attachment(id,path,scope,creator_user_id,storage_driver,"
        "storage_namespace,storage_container,storage_locator_sha256,gc_verified,"
        "cipher,group_file_id,file_hash256,referer_time)"
        " VALUES ($1,$2,'private',101,$3,$4,$5,$6,true,NULL,NULL,$7,$8)",
        [
            Id,
            Key,
            maps:get(driver, Triple),
            maps:get(namespace, Triple),
            maps:get(container, Triple),
            maps:get(locator, Triple),
            hex64(crypto:hash(sha256, Key)),
            RefererTime
        ]
    ),
    ok.

seed_eb_asset_row(Conn, Key, Id, Triple, Status, PendingFlag, Lifecycle) ->
    q(
        Conn,
        "INSERT INTO enterprise_asset"
        " (id,organization_id,workspace_id,object_key,object_hash,mime,size_bytes,"
        "  status,pending_object_delete,storage_driver,storage_namespace,"
        "  storage_container,storage_locator_sha256,lifecycle_state,created_at)"
        " VALUES ($1,9101,9102,$2,$3,'text/plain',16,$4,$5,$6,$7,$8,$9,$10,now())",
        [
            Id,
            Key,
            hex64(crypto:hash(sha256, integer_to_binary(Id))),
            Status,
            PendingFlag,
            maps:get(driver, Triple),
            maps:get(namespace, Triple),
            maps:get(container, Triple),
            maps:get(locator, Triple),
            Lifecycle
        ]
    ),
    ok.

seed_ordinary_job_row(Conn, Key, Triple, Attempts, State, LastError) ->
    %% 同库跨驱动重跑时残留行可能处于 leased（lease_token/lease_until 非
    %% NULL）；upsert 改写 job_state 的同时必须清空 lease 双字段，否则违反
    %% 迁移 179 ck_v5_aod_lease（非 leased 态要求 lease 双字段为 NULL）。
    q(
        Conn,
        "INSERT INTO attachment_object_deletion"
        " (path,bucket,storage_driver,storage_namespace,storage_container,"
        "  storage_locator_sha256,job_state,next_retry_at,attempts,last_error_code)"
        " VALUES ($1,'w601-b',$2,$3,$4,$5,$6,now(),$7,$8)"
        " ON CONFLICT (path) DO UPDATE SET storage_driver=EXCLUDED.storage_driver,"
        " storage_namespace=EXCLUDED.storage_namespace,"
        " storage_container=EXCLUDED.storage_container,"
        " storage_locator_sha256=EXCLUDED.storage_locator_sha256,"
        " job_state=EXCLUDED.job_state, attempts=EXCLUDED.attempts,"
        " next_retry_at=now(), last_error_code=EXCLUDED.last_error_code,"
        " lease_token=NULL, lease_until=NULL",
        [
            Key,
            maps:get(driver, Triple),
            maps:get(namespace, Triple),
            maps:get(container, Triple),
            maps:get(locator, Triple),
            State,
            Attempts,
            LastError
        ]
    ),
    ok.

%% ---------------------------------------------------------------- 治理

fixtures() ->
    [
        hold_workspace,
        hold_conversation,
        hold_message,
        hold_attachment,
        future_retention,
        permanent_workspace_retention
    ].

fixture_index(hold_workspace) -> 1;
fixture_index(hold_conversation) -> 2;
fixture_index(hold_message) -> 3;
fixture_index(hold_attachment) -> 4;
fixture_index(future_retention) -> 5;
fixture_index(permanent_workspace_retention) -> 6.

%% 集成系统的治理行不能挂在历史 application 槽位；工作区规则沿用原夹具。
install_system_governance(Conn, AttId, Fixture, Sys) when
    Fixture =:= hold_message; Fixture =:= hold_attachment; Fixture =:= future_retention
->
    Reason =
        case Fixture of
            hold_message -> <<"w601 message hold">>;
            hold_attachment -> <<"w601 attachment hold">>;
            future_retention -> null
        end,
    q(
        Conn,
        "INSERT INTO enterprise_attachment_retention"
        " (attachment_id,organization_id,application_id,source_kind,integration_system_id,"
        " retention_until,hold_state,hold_set_at,hold_reason)"
        " VALUES ($1,9101,NULL,'integration_system',$2,"
        " now()+CASE WHEN $3::text IS NULL THEN interval '50 years' ELSE interval '30 days' END,"
        " CASE WHEN $3 IS NULL THEN 'none' ELSE 'held' END,"
        " CASE WHEN $3 IS NOT NULL THEN now() END,$3)",
        [AttId, Sys, Reason]
    ),
    retain_for_database_cleanup(Conn, <<"enterprise_attachment_retention">>, AttId);
install_system_governance(Conn, AttId, Fixture, _Sys) ->
    install_governance(Conn, AttId, Fixture).

%% workspace_attachment_retention 行受迁移 168 不可变守卫保护（BEFORE
%% UPDATE OR DELETE 一律 23514），故只做一次性 INSERT；同库跨驱动重跑时
%% 行已在（DO NOTHING 跳过），治理前提不变。Cleanup 为 no-op——行不可删。
install_governance(Conn, AttId, hold_workspace) ->
    q(
        Conn,
        "INSERT INTO workspace_attachment_retention(attachment_id,organization_id,"
        "workspace_id,scope,scope_ref) VALUES ($1,9101,9102,'group','66')"
        " ON CONFLICT (attachment_id) DO NOTHING",
        [AttId]
    ),
    retain_for_database_cleanup(Conn, <<"workspace_attachment_retention">>, AttId);
install_governance(Conn, AttId, hold_conversation) ->
    q(
        Conn,
        "INSERT INTO workspace_attachment_retention(attachment_id,organization_id,"
        "workspace_id,scope,scope_ref) VALUES ($1,9101,9102,'channel','66')"
        " ON CONFLICT (attachment_id) DO NOTHING",
        [AttId]
    ),
    retain_for_database_cleanup(Conn, <<"workspace_attachment_retention">>, AttId);
install_governance(Conn, AttId, hold_message) ->
    q(
        Conn,
        "INSERT INTO enterprise_attachment_retention(attachment_id,organization_id,"
        " application_id,retention_until,hold_state,hold_set_at,hold_reason)"
        " VALUES ($1,9101,9103,now()+interval '30 days','held',now(),'w601 message hold')"
        " ON CONFLICT (attachment_id) DO UPDATE SET hold_state='held',"
        " hold_set_at=now(), hold_reason='w601 message hold'",
        [AttId]
    ),
    fun() ->
        q(
            Conn,
            "UPDATE enterprise_attachment_retention SET hold_state='none',"
            " hold_set_at=NULL, hold_reason=NULL WHERE attachment_id=$1",
            [AttId]
        )
    end;
install_governance(Conn, AttId, hold_attachment) ->
    q(
        Conn,
        "INSERT INTO enterprise_attachment_retention(attachment_id,organization_id,"
        " application_id,retention_until,hold_state,hold_set_at,hold_reason)"
        " VALUES ($1,9101,9103,now()+interval '30 days','held',now(),'w601 attachment hold')"
        " ON CONFLICT (attachment_id) DO UPDATE SET hold_state='held',"
        " hold_set_at=now(), hold_reason='w601 attachment hold'",
        [AttId]
    ),
    fun() ->
        q(
            Conn,
            "UPDATE enterprise_attachment_retention SET hold_state='none',"
            " hold_set_at=NULL, hold_reason=NULL WHERE attachment_id=$1",
            [AttId]
        )
    end;
install_governance(Conn, AttId, future_retention) ->
    q(
        Conn,
        "INSERT INTO enterprise_attachment_retention(attachment_id,organization_id,"
        " application_id,retention_until,hold_state,hold_set_at,hold_reason)"
        " VALUES ($1,9101,9103,now() + interval '50 years','none',NULL,NULL)"
        " ON CONFLICT (attachment_id) DO UPDATE SET retention_until=now()+ interval '50 years'",
        [AttId]
    ),
    retain_for_database_cleanup(Conn, <<"enterprise_attachment_retention">>, AttId);
install_governance(Conn, AttId, permanent_workspace_retention) ->
    %% workspace_attachment_retention 行受迁移 168 不可变守卫保护（BEFORE
    %% UPDATE OR DELETE 一律 23514），与 hold_workspace/hold_conversation
    %% 分支同法：只做一次性 INSERT，同库跨驱动重跑时行已在（DO NOTHING
    %% 跳过，scope 已是 'group'/'66-permanent' 不需改写）；Cleanup 为
    %% no-op——行不可删。
    q(
        Conn,
        "INSERT INTO workspace_attachment_retention(attachment_id,organization_id,"
        "workspace_id,scope,scope_ref) VALUES ($1,9101,9102,'group','66-permanent')"
        " ON CONFLICT (attachment_id) DO NOTHING",
        [AttId]
    ),
    retain_for_database_cleanup(Conn, <<"workspace_attachment_retention">>, AttId).

%% Immutable retention belongs to the owned database lifetime. Verify that
%% the case preserved it; the controller later drops the entire owned database.
%% 不可变保留记录归自有数据库生命周期；验证本案例未修改，最终由控制器销毁整库。
retain_for_database_cleanup(Conn, Table, AttId) ->
    Sql = <<"SELECT * FROM ", Table/binary, " WHERE attachment_id=$1">>,
    {ok, _, [_]} = Snapshot = epgsql:equery(Conn, Sql, [AttId]),
    fun() -> ?assertEqual(Snapshot, epgsql:equery(Conn, Sql, [AttId])) end.

%% 企业 workspace hold（append-only：清理走 release 一次性写入）。
install_eb_hold(Conn, HoldId) ->
    q(
        Conn,
        "INSERT INTO enterprise_retention_hold"
        " (id,organization_id,workspace_id,scope_type,reason_code,released_at,actor_user_id,version)"
        " VALUES (" ++ integer_to_list(HoldId) ++
            ",9101,9102,'workspace','w601 eb hold',NULL,101,1)"
    ),
    fun() ->
        q(
            Conn,
            "UPDATE enterprise_retention_hold SET released_at=now(),"
            " released_by_user_id=101 WHERE id=" ++ integer_to_list(HoldId)
        )
    end.

await_upload_expiry(Conn, Key) ->
    {ok, _, [{true}]} = e(
        Conn,
        "SELECT session_state='confirmed' AND upload_content IS NOT NULL"
        " AND upload_expires_at > clock_timestamp()"
        " FROM attach_pending WHERE object_key=$1",
        [Key]
    ),
    {ok, _, [_]} = e(
        Conn,
        "SELECT pg_sleep(LEAST(5.0, GREATEST(0.0,"
        " EXTRACT(EPOCH FROM (upload_expires_at - clock_timestamp())))))"
        " FROM attach_pending WHERE object_key=$1",
        [Key]
    ),
    {ok, _, [{true}]} = e(
        Conn,
        "SELECT upload_expires_at <= clock_timestamp()"
        " FROM attach_pending WHERE object_key=$1",
        [Key]
    ),
    ok.

%% ------------------------------------------------------- 屏障/锁竞争

barrier_connect(State) ->
    DbMap = maps:get(db, State),
    Server = maps:get(server, DbMap),
    Opts = maps:merge(
        maps:without([maint_db, connect_extra], Server),
        (maps:get(connect_extra, Server, #{}))#{
            database => maps:get(db, DbMap),
            timeout => 10000
        }
    ),
    {ok, Other} = inttest_marker_db:safe_connect(Opts),
    Other.

wait_lock(_Conn, _Pid, 0) ->
    erlang:error(intent_did_not_wait_for_lock);
wait_lock(Conn, Pid, Left) ->
    {ok, _, [{Waiting}]} = e(
        Conn,
        "SELECT EXISTS(SELECT 1 FROM pg_stat_activity"
        " WHERE pid=$1 AND wait_event_type='Lock')",
        [Pid]
    ),
    case Waiting of
        true ->
            ok;
        false ->
            timer:sleep(50),
            wait_lock(Conn, Pid, Left - 1)
    end.
