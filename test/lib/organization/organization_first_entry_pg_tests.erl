%%% @doc ENT48H-RUN1 T03（同步人员首次进入 → 默认工作区成员）真库套件：
%%% organization_first_entry_app:ensure_default_member_tx/3 的语义合同
%%% （首次进入恰写一行 member/active 且零群/频道行；重复进入幂等；removed
%%% 不复活；owner/guest 不动；无默认/默认 archived/组织成员非 active 不写；
%%% 并发首次进入收敛一行；事务内后续失败整体回滚无孤儿；GET 读路径零懒写），
%%% 以及真实 claim_login_tx 挂点回归（ibs_ 系统域，R04/R2 单域契约）与
%%% 真实 INT-43 批量同步路径不写工作区成员的负例。
%%%
%%% 隔离：inttest_marker_db 一次性 marker 库（env 前缀 ENT48H_T03，
%%% <PREFIX>_PG_* 变量指向 C 线隔离实例；禁触 dev 4323/5182）。环境半配置
%%% ⇒ 本套件生成器返回空清单（仓库先例：enterprise_owner_claim_pg_tests
%%% 的受控让位）。数据用例一律 BEGIN/ROLLBACK 自清理；并发用例的种子经
%%% marker 连接 autocommit 提交（对池连接可见，与 f4_claim_concurrent 同款）。
%%% elib_tsid:init/1 直接初始化（无 app boot；cs_tsid 先例）。
-module(organization_first_entry_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"ENT48H_T03">>).
-define(SYNC_LOGIC, enterprise_directory_sync_logic).
-define(ENTRY_APP, organization_first_entry_app).

first_entry_pg_test_() ->
    case env_ready() of
        true -> {setup, fun setup/0, fun cleanup/1, fun cases/1};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("ENT48H_T03_PG_USER")) andalso
        ready(os:getenv("ENT48H_T03_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 31}),
    State = inttest_marker_db:provision(#{
        env_prefix => ?PREFIX,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
        candidate_template => true
    }),
    try
        ok = start_entry_pool(State),
        persistent_term:put({?MODULE, marker_state}, State),
        State
    catch
        Class:Reason:Stacktrace ->
            inttest_marker_db:release(State),
            erlang:raise(Class, Reason, Stacktrace)
    end.

cleanup(State) ->
    persistent_term:erase({?MODULE, marker_state}),
    try
        ok = pooler:rm_pool(?MODULE)
    after
        inttest_marker_db:release(State)
    end.

start_entry_pool(#{server := Server, db := Db}) ->
    #{host := Host, port := Port, username := Username, password := Password} = Server,
    Connect = #{
        host => Host,
        port => Port,
        username => Username,
        password => Password,
        database => Db,
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    },
    {ok, _} = application:ensure_all_started(pooler),
    {ok, _} = pooler:new_pool(#{
        name => ?MODULE,
        init_count => 2,
        max_count => 2,
        start_mfa => {epgsql, connect, [Connect]}
    }),
    ok.

with_entry_tx(Fun) ->
    elib_pg:with_tx_on_pool(?MODULE, Fun, [{reraise, true}], 0, 0).

cases(_State) ->
    %% Conn 自 setup 的 marker 状态取用；每例独立 BEGIN/ROLLBACK（并发例除外）。
    [
        {timeout, 120, fun() -> with_conn(fun first_entry_writes_single_default_member/1) end},
        {timeout, 120, fun() -> with_conn(fun repeat_entry_idempotent_single_row/1) end},
        {timeout, 120, fun() -> with_conn(fun removed_member_not_revived/1) end},
        {timeout, 120, fun() -> with_conn(fun owner_not_downgraded/1) end},
        {timeout, 120, fun() -> with_conn(fun guest_untouched/1) end},
        {timeout, 120, fun() -> with_conn(fun no_default_no_write_no_block/1) end},
        {timeout, 120, fun() -> with_conn(fun archived_default_no_write/1) end},
        {timeout, 120, fun() -> with_conn(fun org_member_not_active_no_write/1) end},
        {timeout, 180, fun() -> with_conn(fun concurrent_first_entry_converges/1) end},
        {timeout, 120, fun() -> with_conn(fun tx_failure_rolls_back_no_orphan/1) end},
        {timeout, 120, fun() -> with_conn(fun read_paths_no_lazy_write/1) end},
        {timeout, 180, fun() -> with_conn(fun claim_login_hook_writes_default_member/1) end},
        {timeout, 180, fun() -> with_conn(fun batch_sync_does_not_write_ws_member/1) end}
    ].

with_conn(Fun) ->
    State = persistent_term:get({?MODULE, marker_state}),
    Fun(maps:get(conn, State)).

%%%===================================================================
%%% 语义合同：ensure_default_member_tx 单元面
%%%===================================================================

%% 首次进入：org 成员 active + 默认工作区 active → 恰写一行
%% workspace_member{role=member,status=active,invited_by=null}；
%% 不进 General 群（group_member 零行）、不订阅 Announcements
%% （channel_subscription 零行）、不重复写 organization_member。
first_entry_writes_single_default_member(Conn) ->
    {OrgId, WsId, Uid, _OwnerUid} = seed_default_org(Conn, 7300111, 7300121, 7300131),
    ?assertEqual(0, ws_member_count(Conn, OrgId, Uid)),
    ok = run_entry(Conn, OrgId, Uid),
    ?assertEqual(1, ws_member_count(Conn, OrgId, Uid)),
    [#{<<"role">> := <<"member">>, <<"status">> := <<"active">>, <<"invited_by">> := null}] =
        member_rows(Conn, OrgId, Uid),
    ?assertEqual(0, group_member_count(Conn, WsId, Uid)),
    ?assertEqual(0, channel_sub_count(Conn, WsId, Uid)),
    %% organization_member 由上游（种子模拟投影）写入，本函数不重复写：
    ?assertEqual(1, org_member_count(Conn, OrgId, Uid)),
    ok.

%% 重复进入幂等：任意次调用只收敛一行 member/active。
repeat_entry_idempotent_single_row(Conn) ->
    {OrgId, _WsId, Uid, _OwnerUid} = seed_default_org(Conn, 7300112, 7300122, 7300132),
    ok = run_entry(Conn, OrgId, Uid),
    ok = run_entry(Conn, OrgId, Uid),
    ok = run_entry(Conn, OrgId, Uid),
    ?assertEqual(1, ws_member_count(Conn, OrgId, Uid)),
    [#{<<"role">> := <<"member">>, <<"status">> := <<"active">>}] = member_rows(Conn, OrgId, Uid),
    ok.

%% 主动暂停/离职（removed 行）绝不复活。
removed_member_not_revived(Conn) ->
    {OrgId, _WsId, Uid, _OwnerUid} = seed_default_org(Conn, 7300113, 7300123, 7300133),
    ok = seed_ws_member(Conn, 7300123, Uid, <<"member">>, <<"removed">>),
    ok = run_entry(Conn, OrgId, Uid),
    ?assertEqual(1, ws_member_count(Conn, OrgId, Uid)),
    [#{<<"role">> := <<"member">>, <<"status">> := <<"removed">>}] = member_rows(Conn, OrgId, Uid),
    ok.

%% 既有 owner 行不降级。
owner_not_downgraded(Conn) ->
    {OrgId, _WsId, Uid, _OwnerUid} = seed_default_org(Conn, 7300114, 7300124, 7300134),
    ok = seed_ws_member(Conn, 7300124, Uid, <<"owner">>, <<"active">>),
    ok = run_entry(Conn, OrgId, Uid),
    [#{<<"role">> := <<"owner">>, <<"status">> := <<"active">>}] = member_rows(Conn, OrgId, Uid),
    ?assertEqual(1, ws_member_count(Conn, OrgId, Uid)),
    ok.

%% 既有 guest 行不动（不升级、不删除）。
guest_untouched(Conn) ->
    {OrgId, _WsId, Uid, _OwnerUid} = seed_default_org(Conn, 7300115, 7300125, 7300135),
    ok = seed_ws_member(Conn, 7300125, Uid, <<"guest">>, <<"active">>),
    ok = run_entry(Conn, OrgId, Uid),
    [#{<<"role">> := <<"guest">>, <<"status">> := <<"active">>}] = member_rows(Conn, OrgId, Uid),
    ?assertEqual(1, ws_member_count(Conn, OrgId, Uid)),
    ok.

%% 无默认工作区：ok 跳过，不建库、不写任何行、不阻塞登录（事务正常提交）。
no_default_no_write_no_block(Conn) ->
    {OrgId, Uid, _OwnerUid} = seed_active_org_member(Conn, 7300116, 7300136, 7300146),
    ?assertEqual(0, default_ws_count(Conn, OrgId)),
    ok = run_entry(Conn, OrgId, Uid),
    ?assertEqual(0, ws_member_count(Conn, OrgId, Uid)),
    ok.

%% 默认行指向 archived 工作区（历史脏数据：守卫触发器只管写入时点，
%% 直接 SQL 归档可造出此态）→ 视同无默认跳过，不写、不阻塞。
archived_default_no_write(Conn) ->
    {OrgId, _WsId, Uid, _OwnerUid} = seed_default_org(Conn, 7300117, 7300127, 7300137),
    ok = sql(
        Conn,
        <<
            "UPDATE workspace SET status='archived', archived_at=now()"
            " WHERE organization_id=",
            (integer_to_binary(OrgId))/binary
        >>
    ),
    ok = run_entry(Conn, OrgId, Uid),
    ?assertEqual(0, ws_member_count(Conn, OrgId, Uid)),
    ok.

%% organization_member 非 active（无行 / removed）→ 一律 ok 跳过不写。
org_member_not_active_no_write(Conn) ->
    %% 变体 a：org active 但该用户根本不是组织成员
    OwnerUidA = 7300138,
    ok = seed_user(Conn, OwnerUidA, <<"t03-owner-a8">>),
    OrgIdA = 7300118,
    ok = seed_org(Conn, OrgIdA, OwnerUidA),
    ok = seed_ws(Conn, 7300128, OrgIdA, OwnerUidA, <<"T03 默认 A8">>),
    ok = seed_default(Conn, OrgIdA, 7300128),
    Stranger = 7300148,
    ok = seed_user(Conn, Stranger, <<"t03-stranger">>),
    ok = run_entry(Conn, OrgIdA, Stranger),
    ?assertEqual(0, ws_member_count(Conn, OrgIdA, Stranger)),
    %% 变体 b：曾是成员但已被移除（status=removed）
    {OrgIdB, _WsIdB, UidB, _OwnerUidB} = seed_default_org(Conn, 7300119, 7300129, 7300139),
    ok = sql(
        Conn,
        <<"UPDATE organization_member SET status='removed' WHERE organization_id=",
            (integer_to_binary(OrgIdB))/binary, " AND user_id=", (integer_to_binary(UidB))/binary>>
    ),
    ok = run_entry(Conn, OrgIdB, UidB),
    ?assertEqual(0, ws_member_count(Conn, OrgIdB, UidB)),
    ok.

%% 并发首次进入（两条真实连接）：无行时双方都走 upsert（Journal 修订守卫 +
%% ON CONFLICT 幂等），最终恰一行 member/active，双方均成功（认证写不因
%% 并发误伤回滚）。种子经 marker 连接 autocommit 提交（对池连接可见）。
concurrent_first_entry_converges(Conn) ->
    {OrgId, WsId, Uid, _OwnerUid} = seed_default_org(Conn, 7300120, 7300130, 7300140),
    Entry = fun() -> with_entry_tx(fun(C) -> run_entry(C, OrgId, Uid) end) end,
    Parent = self(),
    Workers = [
        spawn_monitor(fun() ->
            receive
                go -> Parent ! {self(), Entry()}
            end
        end)
     || _ <- [1, 2]
    ],
    [Pid ! go || {Pid, _} <- Workers],
    Results = [entry_worker_result(Pid, Ref) || {Pid, Ref} <- Workers],
    ?assertEqual([ok, ok], lists:sort(Results)),
    ?assertEqual(1, ws_member_count(Conn, OrgId, Uid)),
    [#{<<"role">> := <<"member">>, <<"status">> := <<"active">>}] = member_rows(Conn, OrgId, Uid),
    ?assertEqual(0, group_member_count(Conn, WsId, Uid)),
    ok.

entry_worker_result(Pid, Ref) ->
    receive
        {Pid, Result} ->
            erlang:demonitor(Ref, [flush]),
            Result;
        {'DOWN', Ref, process, Pid, Reason} ->
            error({entry_worker_failed, Reason})
    after 60000 ->
        error(entry_worker_timeout)
    end.

%% 认证写原子：ensure 写入成功后事务内发生真实 DB 失败（除零）→
%% 整体回滚，零孤儿行（登录失败时不残留半份工作区成员）。
tx_failure_rolls_back_no_orphan(Conn) ->
    {OrgId, _WsId, Uid, _OwnerUid} = seed_default_org(Conn, 7300121, 7300131, 7300141),
    in_tx(Conn, fun(C) ->
        ok = run_entry(C, OrgId, Uid),
        ?assertEqual(1, ws_member_count(C, OrgId, Uid)),
        %% 事务内后续步骤真实失败（非合成 throw）：PG 进入 aborted 态
        {error, _} = epgsql:equery(C, "SELECT 1/0", []),
        ok
    end),
    ?assertEqual(0, ws_member_count(Conn, OrgId, Uid)),
    ok.

%% GET 链路零改动（禁止读请求懒写）：目录 me / 工作区列表所用的
%% 事务内只读原语（default find_tx / target_row_tx / member find_active_tx）
%% 调用后基数不变——无默认的 org 仍 0 行，已有默认的 org 仍恰 1 行。
read_paths_no_lazy_write(Conn) ->
    %% OrgA：active org member 但无默认工作区
    {OrgIdA, UidA, _OwnerUidA} = seed_active_org_member(Conn, 7300122, 7300142, 7300152),
    %% OrgB：默认工作区 + 首次进入已完成（1 行）
    {OrgIdB, _WsIdB, UidB, _OwnerUidB} = seed_default_org(Conn, 7300123, 7300132, 7300153),
    ok = run_entry(Conn, OrgIdB, UidB),
    in_tx(Conn, fun(C) ->
        {error, not_found} = organization_default_workspace_pg:find_tx(C, OrgIdA),
        {ok, _} = organization_member_repo:find_active_tx(C, OrgIdA, UidA, <<"role,status">>),
        {ok, WsB} = organization_default_workspace_pg:find_tx(C, OrgIdB),
        {ok, #{<<"status">> := <<"active">>}} =
            organization_default_workspace_pg:target_row_tx(C, WsB),
        {ok, _} = organization_member_repo:find_active_tx(C, OrgIdB, UidB, <<"role,status">>)
    end),
    ?assertEqual(0, ws_member_count(Conn, OrgIdA, UidA)),
    ?assertEqual(1, ws_member_count(Conn, OrgIdB, UidB)),
    ok.

%%%===================================================================
%%% 挂点回归：真实 claim_login_tx（integration_system 域）
%%%===================================================================

%% OA 登录兑换链真实走 claim_login_tx：逐源投影（organization_member 由
%% 上游投影写入）→ 挂点 ensure_default_member_tx 同事务补默认工作区成员。
%% 恰一行 member/active；零 group_member / channel_subscription 行。
claim_login_hook_writes_default_member(Conn) ->
    #{org := OrgId, ws := WsId, uid := Uid, system := Sys, key := Key} =
        seed_system_claim_fixture(Conn, 7300301, <<"t03-hook">>),
    ?assertEqual(0, ws_member_count(Conn, OrgId, Uid)),
    in_tx(Conn, fun(C) ->
        {ok, Person} = ?SYNC_LOGIC:claim_login_tx(
            C,
            #{
                authentication => hmac,
                source_kind => integration_system,
                source_id => Sys,
                credential_id => Key,
                organization_id => OrgId
            },
            <<"t03-hook-member">>,
            Uid
        ),
        ?assertEqual(false, maps:get(<<"projection_pending">>, Person)),
        %% 上游投影已写 organization_member（active member）
        ?assertMatch(
            {ok, #{<<"role">> := <<"member">>}},
            organization_member_repo:find_active_tx(C, OrgId, Uid, <<"role,status">>)
        ),
        %% 挂点生效：默认工作区成员恰一行 member/active
        ?assertEqual(1, ws_member_count(C, OrgId, Uid)),
        [#{<<"role">> := <<"member">>, <<"status">> := <<"active">>}] = member_rows(C, OrgId, Uid),
        %% 不进 General 群、不订阅 Announcements
        ?assertEqual(0, group_member_count(C, WsId, Uid)),
        ?assertEqual(0, channel_sub_count(C, WsId, Uid))
    end),
    %% in_tx ROLLBACK 清场：登录事务回滚则工作区成员同生死
    ?assertEqual(0, ws_member_count(Conn, OrgId, Uid)),
    ok.

%% INT-43 批量同步路径（save_projection 直调）负例：对已映射（预 claim）
%% 人员推进源版本（v1→v2）真实走 sync_tx —— organization_member 被投影
%% 写入（证明命中直调路径），但 workspace_member 基数保持 0（同步瞬间
%% 不得批量写工作区成员，即「首次进入」语义）。
batch_sync_does_not_write_ws_member(Conn) ->
    Fixture = seed_system_claim_fixture(Conn, 7300302, <<"t03-batch">>),
    OrgId = maps:get(org, Fixture),
    Sys = maps:get(system, Fixture),
    Key = maps:get(key, Fixture),
    ExternalOrg = maps:get(external_org, Fixture),
    Source = {<<"integration_system">>, Sys},
    Uid2 = 7300362,
    ok = seed_user(Conn, Uid2, <<"t03-batch-member2">>),
    in_tx(Conn, fun(C) ->
        %% 此前已完成映射（真实原语预 claim）：person 行 user_id=Uid2
        {ok, _} = enterprise_source_person_repo:claim_tx(C, Source, <<"t03-batch-member2">>, Uid2),
        ?assertEqual(
            0,
            ws_member_count(C, OrgId, Uid2),
            "同步前不得有任何工作区成员行"
        ),
        {ok, applied, _} = ?SYNC_LOGIC:sync_tx(
            C,
            #{
                authentication => hmac,
                source_kind => integration_system,
                source_id => Sys,
                credential_id => Key,
                external_organization_id => ExternalOrg,
                organization_id => OrgId
            },
            <<"t03-batch-sync-2">>,
            sync_body_v2(<<"t03-batch">>, <<"t03-batch-member2">>)
        ),
        %% 直调路径确被命中：organization_member 已由批量同步投影写入
        ?assertMatch(
            {ok, #{<<"status">> := <<"active">>}},
            organization_member_repo:find_active_tx(C, OrgId, Uid2, <<"role,status">>)
        ),
        %% 但工作区成员零写入（批量同步路径不挂钩）
        ?assertEqual(0, ws_member_count(C, OrgId, Uid2)),
        {ok, _, [{1}]} =
            epgsql:equery(
                C,
                "SELECT count(*)::int FROM enterprise_directory_membership_source"
                " WHERE integration_system_id=$1 AND external_user_id='t03-batch-member2'"
                " AND projected_user_id=$2",
                [Sys, Uid2]
            )
    end),
    ok.

%%%===================================================================
%%% 种子与断言辅助
%%%===================================================================

run_entry(Conn, OrgId, Uid) ->
    ?ENTRY_APP:ensure_default_member_tx(Conn, OrgId, Uid).

in_tx(Conn, Fun) ->
    ok = sql(Conn, <<"BEGIN">>),
    try Fun(Conn) of
        Result ->
            ok = sql(Conn, <<"ROLLBACK">>),
            Result
    catch
        Class:Reason:Stack ->
            ok = sql(Conn, <<"ROLLBACK">>),
            erlang:raise(Class, Reason, Stack)
    end.

sql(Conn, Sql) ->
    write_ok(epgsql:equery(Conn, Sql, [])).

sql_params(Conn, Sql, Params) ->
    write_ok(epgsql:equery(Conn, Sql, Params)).

write_ok({ok, _}) -> ok;
write_ok({ok, _, _}) -> ok;
write_ok({error, _} = Err) -> erlang:throw({abort_tx, Err}).

%% org(claimed+human owner；113 触发器自动建 owner 成员行) + workspace
%% (active) + 默认关系 + 普通成员 organization_member(active)。
seed_default_org(Conn, OrgId, WsId, OwnerUid) ->
    Uid = OwnerUid + 10,
    ok = seed_user(Conn, OwnerUid, <<"t03-owner-", (integer_to_binary(OrgId))/binary>>),
    ok = seed_user(Conn, Uid, <<"t03-member-", (integer_to_binary(OrgId))/binary>>),
    ok = seed_org(Conn, OrgId, OwnerUid),
    ok = seed_ws(Conn, WsId, OrgId, OwnerUid, <<"T03 默认">>),
    ok = seed_default(Conn, OrgId, WsId),
    ok = seed_org_member(Conn, OrgId, Uid, <<"member">>, <<"active">>),
    {OrgId, WsId, Uid, OwnerUid}.

%% org(claimed+owner) + organization_member(active)，无工作区。
seed_active_org_member(Conn, OrgId, OwnerUid, Uid) ->
    ok = seed_user(Conn, OwnerUid, <<"t03-owner-", (integer_to_binary(OrgId))/binary>>),
    ok = seed_user(Conn, Uid, <<"t03-member-", (integer_to_binary(OrgId))/binary>>),
    ok = seed_org(Conn, OrgId, OwnerUid),
    ok = seed_org_member(Conn, OrgId, Uid, <<"member">>, <<"active">>),
    {OrgId, Uid, OwnerUid}.

%% ibs_ 系统域 claim 链夹具：org + 默认工作区模板（手动种，等价 T01
%% 认领产物）+ active integration_system/access_key/绑定 + 目录组织源 + 成员源 v1
%% （save_membership_tx 存 digest，保证 project_claim 以 replay 命中）。
seed_system_claim_fixture(Conn, Base, Key) ->
    OwnerUid = Base + 1,
    Uid = Base + 11,
    OrgId = Base + 21,
    WsId = Base + 22,
    Sys = Base + 31,
    Cred = Base + 32,
    Prefix = <<"ibs_", (integer_to_binary(Cred))/binary>>,
    ExternalOrg = <<Key/binary, "-ext-org">>,
    ok = seed_user(Conn, OwnerUid, <<Key/binary, "-owner">>),
    ok = seed_user(Conn, Uid, <<Key/binary, "-member">>),
    ok = seed_org(Conn, OrgId, OwnerUid),
    ok = seed_ws(Conn, WsId, OrgId, OwnerUid, <<"T03 默认">>),
    ok = seed_default(Conn, OrgId, WsId),
    ok =
        sql_params(
            Conn,
            <<
                "INSERT INTO enterprise_integration_system(id,name,display_name,status)"
                " VALUES ($1,$2,$3,'active') ON CONFLICT (id) DO NOTHING"
            >>,
            [Sys, <<"t03-sys-", (integer_to_binary(Sys))/binary>>, <<"T03 synthetic system">>]
        ),
    ok =
        sql_params(
            Conn,
            <<
                "INSERT INTO enterprise_integration_access_key"
                " (id,integration_system_id,credential_prefix,status,signing_secret_enc)"
                " VALUES ($1,$2,$3,'active',decode('00','hex')) ON CONFLICT (id) DO NOTHING"
            >>,
            [Cred, Sys, Prefix]
        ),
    ok =
        sql_params(
            Conn,
            <<
                "INSERT INTO enterprise_integration_org_binding"
                " (system_id,external_organization_id,organization_id,enabled)"
                " VALUES ($1,$2,$3,true) ON CONFLICT (system_id,external_organization_id) DO NOTHING"
            >>,
            [Sys, ExternalOrg, OrgId]
        ),
    ok =
        sql_params(
            Conn,
            <<
                "INSERT INTO enterprise_directory_organization_source"
                " (integration_system_id,external_organization_id,organization_id,enabled)"
                " VALUES ($1,$2,$3,true) ON CONFLICT (source_kind,source_id,external_organization_id)"
                " DO NOTHING"
            >>,
            [Sys, ExternalOrg, OrgId]
        ),
    Source = {<<"integration_system">>, Sys},
    %% membership_source 行 FK 指向 enterprise_source_person（fk_edms_source_person）：
    %% 必须先种 person 行（user_id 置空，映射由 claim 链写入；seed_pending 同款）。
    {ok, _} = enterprise_source_person_repo:sync_tx(
        Conn, Source, <<Key/binary, "-member">>, <<"Synthetic">>, <<"active">>, 1
    ),
    ok = enterprise_directory_source_repo:save_membership_tx(
        Conn,
        Source,
        OrgId,
        <<Key/binary, "-member">>,
        false,
        null,
        #{<<"version">> => 1, <<"status">> => <<"active">>, <<"department_external_ids">> => []}
    ),
    #{
        org => OrgId,
        ws => WsId,
        uid => Uid,
        system => Sys,
        key => Cred,
        external_org => ExternalOrg
    }.

sync_body_v2(Key, ExternalUser) ->
    #{
        <<"organization">> => #{
            <<"external_id">> => <<Key/binary, "-ext-org">>,
            <<"name">> => Key,
            <<"version">> => 2
        },
        <<"departments">> => [],
        <<"persons">> => [
            #{
                <<"external_user_id">> => ExternalUser,
                <<"display_name">> => <<"Batch Sync Member">>,
                <<"source_status">> => <<"active">>,
                <<"source_version">> => 2,
                <<"membership">> => #{
                    <<"version">> => 2,
                    <<"status">> => <<"active">>,
                    <<"department_external_ids">> => []
                }
            }
        ]
    }.

seed_user(Conn, Id, Account) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Id, Account]
    ).

seed_org(Conn, Id, OwnerUid) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO organization(id,name,owner_id,owner_claim_status,status)"
            " VALUES ($1,'t03-org',$2,'claimed','active') ON CONFLICT (id) DO NOTHING"
        >>,
        [Id, OwnerUid]
    ).

seed_ws(Conn, Id, OrgId, OwnerUid, Name) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO workspace(id,name,owner_id,organization_id,status)"
            " VALUES ($1,$2,$3,$4,'active') ON CONFLICT (id) DO NOTHING"
        >>,
        [Id, Name, OwnerUid, OrgId]
    ).

seed_default(Conn, OrgId, WsId) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO organization_default_workspace(organization_id,workspace_id)"
            " VALUES ($1,$2) ON CONFLICT (organization_id) DO NOTHING"
        >>,
        [OrgId, WsId]
    ).

seed_org_member(Conn, OrgId, Uid, Role, Status) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO organization_member(organization_id,user_id,role,status)"
            " VALUES ($1,$2,$3,$4) ON CONFLICT (organization_id,user_id) DO NOTHING"
        >>,
        [OrgId, Uid, Role, Status]
    ).

seed_ws_member(Conn, WsId, Uid, Role, Status) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO workspace_member(workspace_id,user_id,role,status,joined_at)"
            " VALUES ($1,$2,$3,$4,now()) ON CONFLICT (workspace_id,user_id) DO NOTHING"
        >>,
        [WsId, Uid, Role, Status]
    ).

member_rows(Conn, OrgId, Uid) ->
    {ok, Rows} =
        elib_pg:query(
            Conn,
            <<
                "SELECT m.role, m.status, m.invited_by FROM workspace_member m"
                " JOIN workspace w ON w.id=m.workspace_id"
                " WHERE w.organization_id=$1 AND m.user_id=$2"
            >>,
            [OrgId, Uid]
        ),
    Rows.

ws_member_count(Conn, OrgId, Uid) ->
    scalar_count(
        Conn,
        "SELECT count(*)::int FROM workspace_member m"
        " JOIN workspace w ON w.id=m.workspace_id"
        " WHERE w.organization_id=$1 AND m.user_id=$2",
        [OrgId, Uid]
    ).

org_member_count(Conn, OrgId, Uid) ->
    scalar_count(
        Conn,
        "SELECT count(*)::int FROM organization_member"
        " WHERE organization_id=$1 AND user_id=$2",
        [OrgId, Uid]
    ).

group_member_count(Conn, WsId, Uid) ->
    scalar_count(
        Conn,
        "SELECT count(*)::int FROM group_member gm"
        " JOIN \"group\" g ON g.id=gm.group_id"
        " WHERE g.workspace_id=$1 AND gm.user_id=$2",
        [WsId, Uid]
    ).

channel_sub_count(Conn, WsId, Uid) ->
    scalar_count(
        Conn,
        "SELECT count(*)::int FROM channel_subscription cs"
        " JOIN channel c ON c.id=cs.channel_id"
        " WHERE c.workspace_id=$1 AND cs.user_id=$2",
        [WsId, Uid]
    ).

default_ws_count(Conn, OrgId) ->
    scalar_count(
        Conn,
        "SELECT count(*)::int FROM organization_default_workspace WHERE organization_id=$1",
        [OrgId]
    ).

scalar_count(Conn, SqlText, Params) ->
    {ok, _, [{Count}]} = epgsql:equery(Conn, SqlText, Params),
    Count.
