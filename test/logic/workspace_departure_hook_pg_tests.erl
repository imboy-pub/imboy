%%% @doc ENT48H-RUN1 DEPARTURE-HOOK-01（remove_member/3 事务内钩子）真库套件：
%%% 无 Journal 群路径的真实 PG 语义——on_committed 审计回执与移除同生共死、
%%% authorize 拒绝零写入零预约行、authorize 自取的 workspace 行锁钉到事务结束
%%% （第二连接 FOR UPDATE NOWAIT 立即 55P03）。
%%%
%%% 隔离：inttest_marker_db 一次性 marker 库（env 前缀 ENT48H_DH1，
%%% <PREFIX>_PG_* 变量指向 C 线隔离实例；禁触 dev 4323/5182）。环境半配置
%%% ⇒ 生成器返回空清单（仓库先例：organization_first_entry_pg_tests）。
%%% 免 app boot 复用生产事务封装：elib_pg:with_tx 经 config_ds:env(sql_driver)
%%% 取池，setup 把 sql_driver 指到本套件自建的 pooler 池（与 pure_mock_fixture
%%% 的 set_env(imboy, ...) 同款、无运行中 app）。elib_tsid:init/1 直接初始化。
%%% 第二连接（probe）为直连 epgsql 连接，用于 NOWAIT 锁探测。
%%% epgsql 依赖固定 4.8.0（deps.mk），#error{} 第 3 元为 SQLSTATE，故
%%% 55P03 断言用 element(3, Err) 而不引入头文件依赖。
%%% 审计回执行落在 "user" 表（无 FK 牵连的独立行，marker 库一次性，无需清理）。
-module(workspace_departure_hook_pg_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(PREFIX, <<"ENT48H_DH1">>).

hook_pg_test_() ->
    case env_ready() of
        true -> {setup, fun setup/0, fun cleanup/1, fun cases/1};
        false -> []
    end.

env_ready() ->
    ready(os:getenv("ENT48H_DH1_PG_USER")) andalso
        ready(os:getenv("ENT48H_DH1_PG_PASSWORD")).

ready(V) when is_list(V) -> V =/= "";
ready(_) -> false.

setup() ->
    ok = elib_tsid:init(#{dc_id => 1, node_id => 41}),
    State = inttest_marker_db:provision(#{
        env_prefix => ?PREFIX,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]},
        candidate_template => true
    }),
    try
        ok = start_pool(State),
        ok = route_sql_driver_to_pool(),
        {ok, Probe} = open_probe_conn(State),
        persistent_term:put({?MODULE, marker_state}, State),
        persistent_term:put({?MODULE, probe_conn}, Probe),
        {State, Probe}
    catch
        Class:Reason:Stacktrace ->
            cleanup_pool(State),
            erlang:raise(Class, Reason, Stacktrace)
    end.

cleanup({State, Probe}) ->
    catch epgsql:close(Probe),
    persistent_term:erase({?MODULE, probe_conn}),
    persistent_term:erase({?MODULE, marker_state}),
    cleanup_pool(State).

cleanup_pool(State) ->
    try
        pooler:rm_pool(?MODULE)
    catch
        _:_ -> ok
    end,
    inttest_marker_db:release(State).

start_pool(#{server := Server, db := Db}) ->
    {ok, _} = application:ensure_all_started(pooler),
    {ok, _} = pooler:new_pool(#{
        name => ?MODULE,
        init_count => 2,
        max_count => 2,
        start_mfa => {epgsql, connect, [pool_connect(Server, Db)]}
    }),
    ok.

%% remove_member/3 内部走 elib_pg:with_tx → config_ds:env(sql_driver) →
%% pooler:take_member(<driver>)：把 sql_driver 指到本套件池，免 app boot 复用
%% 生产事务封装（set_env 对未运行 app 生效：pure_mock_fixture 同款先例）。
route_sql_driver_to_pool() ->
    ok = application:set_env(imboy, sql_driver, ?MODULE),
    ok.

open_probe_conn(#{server := Server, db := Db}) ->
    epgsql:connect(pool_connect(Server, Db)).

pool_connect(#{host := Host, port := Port, username := Username, password := Password}, Db) ->
    #{
        host => Host,
        port => Port,
        username => Username,
        password => Password,
        database => Db,
        codecs => [{epgsql_codec_rfc3339_bin, []}]
    }.

cases(_State) ->
    [
        {timeout, 180, fun() ->
            with_fixture(fun no_journal_success_audit_same_fate/1)
        end},
        {timeout, 180, fun() ->
            with_fixture(fun no_journal_on_committed_failure_rolls_both_back/1)
        end},
        {timeout, 180, fun() ->
            with_fixture(fun no_journal_before_write_failure_rolls_back/1)
        end},
        {timeout, 180, fun() ->
            with_fixture(fun authorize_lock_pinned_to_tx_rejection_clean/1)
        end},
        {timeout, 180, fun() ->
            with_fixture(fun pending_departure_read_tx/1)
        end}
    ].

with_fixture(Fun) ->
    State = persistent_term:get({?MODULE, marker_state}),
    Probe = persistent_term:get({?MODULE, probe_conn}),
    Fun(#{conn => maps:get(conn, State), probe => Probe}).

%%%===================================================================
%%% 用例
%%%===================================================================

%% 无 Journal 群：remove_member/3 成功且返回裸结果 map（与 /2 同形，无
%% {ok, _} 包装）；on_committed 在同一事务被调用、拿到该结果 map，其写入的
%% 审计行随移除一并提交。
no_journal_success_audit_same_fate(#{conn := Conn}) ->
    {WsId, Uid, _OwnerUid} = seed_workspace_member(Conn, 7400111, 7400114),
    AuditUid = 7400115,
    Expected = #{
        workspace_id => WsId,
        user_id => Uid,
        status => <<"removed">>,
        affected_groups => [],
        affected_channels => []
    },
    Result = workspace_journal_departure_logic:remove_member(WsId, Uid, #{
        authorize => fun(Conn2) ->
            ?assert(is_pid(Conn2)),
            ok
        end,
        on_committed =>
            fun(Conn2, R) ->
                ?assert(is_pid(Conn2)),
                ?assertEqual(Expected, R),
                %% 同一事务：移除写入在本事务可见（removed 行恰一），
                %% 审计回执与移除同事务。
                ?assertEqual(1, member_count(Conn2, WsId, Uid, <<"removed">>)),
                ?assertEqual(0, member_count(Conn2, WsId, Uid, <<"active">>)),
                ok = insert_audit_user(Conn2, AuditUid),
                ok
            end
    }),
    ?assertEqual(Expected, Result),
    %% 提交后：成员 removed、审计行存在、预约表无行。
    ?assertEqual(0, member_count(Conn, WsId, Uid, <<"active">>)),
    ?assertEqual(1, member_count(Conn, WsId, Uid, <<"removed">>)),
    ?assertEqual(1, user_row_count(Conn, AuditUid)),
    ?assertEqual(0, departure_row_count(Conn, WsId, Uid)),
    ok.

%% on_committed 失败 → 整个事务回滚：审计行与移除同生共死（成员恢复 active、
%% 审计行不存在），对外 {error, Reason}。
no_journal_on_committed_failure_rolls_both_back(#{conn := Conn}) ->
    {WsId, Uid, _OwnerUid} = seed_workspace_member(Conn, 7400121, 7400124),
    AuditUid = 7400125,
    ?assertEqual(
        {error, audit_write_failed},
        workspace_journal_departure_logic:remove_member(WsId, Uid, #{
            on_committed =>
                fun(Conn2, _R) ->
                    ok = insert_audit_user(Conn2, AuditUid),
                    {error, audit_write_failed}
                end
        })
    ),
    ?assertEqual(1, member_count(Conn, WsId, Uid, <<"active">>)),
    ?assertEqual(0, member_count(Conn, WsId, Uid, <<"removed">>)),
    ?assertEqual(0, user_row_count(Conn, AuditUid)),
    ?assertEqual(0, departure_row_count(Conn, WsId, Uid)),
    ok.

%% before_write 在最终事务、首次成员变更之前执行：拒绝 → 整个事务回滚（成员
%% 仍 active、零写入、on_committed 不被调用），对外 {error, Reason}。
no_journal_before_write_failure_rolls_back(#{conn := Conn}) ->
    {WsId, Uid, _OwnerUid} = seed_workspace_member(Conn, 7400151, 7400154),
    AuditUid = 7400155,
    Result = workspace_journal_departure_logic:remove_member(WsId, Uid, #{
        before_write =>
            fun(Conn2) ->
                ?assert(is_pid(Conn2)),
                ?assertEqual(1, member_count(Conn2, WsId, Uid, <<"active">>)),
                ?assertEqual(0, member_count(Conn2, WsId, Uid, <<"removed">>)),
                {error, security_gate_closed}
            end,
        on_committed => fun(_Conn2, _R) -> error(unexpected_on_committed) end
    }),
    ?assertEqual({error, security_gate_closed}, Result),
    ?assertEqual(1, member_count(Conn, WsId, Uid, <<"active">>)),
    ?assertEqual(0, member_count(Conn, WsId, Uid, <<"removed">>)),
    ?assertEqual(0, user_row_count(Conn, AuditUid)),
    ?assertEqual(0, departure_row_count(Conn, WsId, Uid)),
    ok.

%% authorize 自取 workspace 行 FOR UPDATE（全局锁序的回调职责）：
%% 事务内第二连接 NOWAIT 立即 55P03（锁确实钉在本事务）；随后拒绝 →
%% 事务回滚：零写入、零预约行、成员仍 active。
authorize_lock_pinned_to_tx_rejection_clean(#{conn := Conn, probe := Probe}) ->
    {WsId, Uid, _OwnerUid} = seed_workspace_member(Conn, 7400131, 7400134),
    ?assertEqual(
        {error, ibs_denied},
        workspace_journal_departure_logic:remove_member(WsId, Uid, #{
            authorize =>
                fun(Conn2) ->
                    ?assert(is_pid(Conn2)),
                    %% 按全局锁序先取 workspace 行锁（回调自己的职责）
                    {ok, _, _} = epgsql:equery(
                        Conn2,
                        "SELECT id FROM public.workspace WHERE id=$1 FOR UPDATE",
                        [WsId]
                    ),
                    %% 锁钉在本事务结束：第二连接 NOWAIT 立即 lock_not_available
                    %% （epgsql #error{} 记录：code 为 SQLSTATE 55P03）
                    {error, #error{code = <<"55P03">>}} = epgsql:equery(
                        Probe,
                        "SELECT id FROM public.workspace WHERE id=$1 FOR UPDATE NOWAIT",
                        [WsId]
                    ),
                    {error, ibs_denied}
                end
        })
    ),
    ?assertEqual(1, member_count(Conn, WsId, Uid, <<"active">>)),
    ?assertEqual(0, member_count(Conn, WsId, Uid, <<"removed">>)),
    ?assertEqual(0, departure_row_count(Conn, WsId, Uid)),
    ok.

%% pending_departure/2 只读对账查询：直接种一条未完成预约行 → {pending, Targets}；
%% 标记 completed=true 后 → none（无锁读，不改变业务状态）。
pending_departure_read_tx(#{conn := Conn}) ->
    {WsId, Uid, _OwnerUid} = seed_workspace_member(Conn, 7400141, 7400144),
    Targets = [[7410001, 1, 3]],
    sql_params(
        Conn,
        <<
            "INSERT INTO public.workspace_journal_departure"
            "(workspace_id, user_id, joined_at, operation_token, targets, completed) "
            "VALUES ($1, $2, (SELECT COALESCE(joined_at, created_at) FROM workspace_member "
            "WHERE workspace_id=$1 AND user_id=$2), $3, $4::jsonb, false)"
        >>,
        [WsId, Uid, <<"dh1-pending-token-0001">>, jsone:encode(Targets)]
    ),
    ?assertEqual(
        {pending, Targets}, workspace_journal_departure_logic:pending_departure(WsId, Uid)
    ),
    sql_params(
        Conn,
        <<
            "UPDATE public.workspace_journal_departure SET completed=true "
            "WHERE workspace_id=$1 AND user_id=$2"
        >>,
        [WsId, Uid]
    ),
    ?assertEqual(none, workspace_journal_departure_logic:pending_departure(WsId, Uid)),
    ok.

%%%===================================================================
%%% 种子与断言辅助（形态沿 organization_first_entry_pg_tests）
%%%===================================================================

%% org(claimed+human owner) + workspace(active) + workspace_member(active)；
%% 不种任何群/频道/cutover 行 → reserve_tx 走 no_journal_groups 分支。
seed_workspace_member(Conn, WsId, Uid) ->
    OwnerUid = WsId + 1,
    OrgId = WsId + 2,
    ok = seed_user(Conn, OwnerUid, <<"dh1-owner-", (integer_to_binary(WsId))/binary>>),
    ok = seed_user(Conn, Uid, <<"dh1-member-", (integer_to_binary(WsId))/binary>>),
    ok = seed_org(Conn, OrgId, OwnerUid),
    ok = seed_ws(Conn, WsId, OrgId, OwnerUid),
    ok = seed_ws_member(Conn, WsId, Uid, <<"member">>, <<"active">>),
    {WsId, Uid, OwnerUid}.

sql_params(Conn, Sql, Params) ->
    case epgsql:equery(Conn, Sql, Params) of
        {ok, _} -> ok;
        {ok, _, _} -> ok;
        {error, Reason} -> erlang:error({seed_sql_failed, Sql, Reason})
    end.

seed_user(Conn, Id, Account) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
            " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic') ON CONFLICT DO NOTHING"
        >>,
        [Id, Account]
    ).

insert_audit_user(Conn, Id) ->
    %% account 唯一：本套件同一 marker 库三例共用，前一例成功提交的审计行
    %% 会占住固定 account 值（首跑实证 23505）——按 Id 派生。
    Account = <<"dh1-audit-", (integer_to_binary(Id))/binary>>,
    case epgsql:equery(Conn, insert_audit_sql(), [Id, Account]) of
        {ok, 1} -> ok;
        {error, Reason} -> erlang:error({audit_write_failed, Id, Reason})
    end.

insert_audit_sql() ->
    <<
        "INSERT INTO \"user\"(id,password,account,reg_ip,reg_cosv)"
        " VALUES ($1,'synthetic',$2,'127.0.0.1','synthetic')"
    >>.

seed_org(Conn, Id, OwnerUid) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO organization(id,name,owner_id,owner_claim_status,status)"
            " VALUES ($1,'dh1-org',$2,'claimed','active') ON CONFLICT (id) DO NOTHING"
        >>,
        [Id, OwnerUid]
    ).

seed_ws(Conn, Id, OrgId, OwnerUid) ->
    sql_params(
        Conn,
        <<
            "INSERT INTO workspace(id,name,owner_id,organization_id,status)"
            " VALUES ($1,'dh1-ws',$2,$3,'active') ON CONFLICT (id) DO NOTHING"
        >>,
        [Id, OwnerUid, OrgId]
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

member_count(Conn, WsId, Uid, Status) ->
    scalar(
        Conn,
        "SELECT count(*)::int FROM workspace_member"
        " WHERE workspace_id=$1 AND user_id=$2 AND status=$3",
        [WsId, Uid, Status]
    ).

departure_row_count(Conn, WsId, Uid) ->
    scalar(
        Conn,
        "SELECT count(*)::int FROM workspace_journal_departure"
        " WHERE workspace_id=$1 AND user_id=$2",
        [WsId, Uid]
    ).

user_row_count(Conn, Id) ->
    scalar(Conn, "SELECT count(*)::int FROM \"user\" WHERE id=$1", [Id]).

scalar(Conn, SqlText, Params) ->
    case epgsql:equery(Conn, SqlText, Params) of
        {ok, _, [{Count}]} -> Count;
        Other -> erlang:error({scalar_failed, SqlText, Other})
    end.
