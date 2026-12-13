%%%===================================================================
%%% @doc
%%% PostgreSQL 核心访问模块
%%%
%%% 职责：
%%% - pooler 连接管理
%%% - epgsql 执行
%%% - 事务封装
%%% - 返回值模型统一
%%%
%%% 禁止：
%%% - 拼 SQL 结构
%%% - 理解业务字段
%%%===================================================================
-module(elib_pg).

-include_lib("epgsql/include/epgsql.hrl").

-include_lib("kernel/include/logger.hrl").
-include("log.hrl").

-ifdef(TEST).
-export([with_tx/4]).
-endif.

-export([
    with_conn/1,
    with_conn/2,
    abort/1,
    with_tx/1,
    with_tx/2,
    with_journal_role_projection_tx/1,
    with_deadlock_retry_tx/1,
    with_physical_guard_retry_tx/1,
    after_commit/3,

    execute/2,
    execute/3,
    execute_ok/3,
    execute_count/2,
    execute_count/3,

    query/2,
    query/3,
    query_judged/3,
    query_judged/4,

    %% 命名 prepared 快路径（Q-03 v5 修复：省每次匿名 Parse+Describe 往返，
    %% 并让 PG 复用通用计划；结果与 query/3 同形）
    query_named/2,
    query_named/3,

    one/2,
    one/3,

    pluck/4,
    pluck/5,
    pluck_value/4,
    pluck_value/5,

    insert/2,
    insert/3,
    insert/4,

    update/4,
    update/5,

    insert_batch/3,

    select/2,
    select/3,

    page/4,
    page/6,
    page_with_total/4,
    page_with_total/6,
    page_safe/7,
    page_with_total_safe/7,

    escape_like/1,

    %% 只读单行 seam：one/2 内部消费（2026-11-13 R1 收口，见 one/3 注释）
    query_ro/2,

    %% 内部测试 seam：结果形态守卫直调（elib_tsid reserve_candidate 同款惯例）
    rows_to_maps/2
]).

-define(DEFAULT_TIMEOUT, 1000).
-define(NAMED_STMT_TABLE, elib_pg_named_stmt).

%%--------------------------------------------------------------------
%% @doc
%% 从 pooler 获取连接并执行 Fun
%%--------------------------------------------------------------------
%% ===================================================================
%% 连接获取可重试；取得连接后回调只执行一次。
%% ===================================================================
%% @doc 简化版本的with_conn，使用默认重试参数
-spec with_conn(fun((epgsql:connection()) -> R)) ->
    R | {error, term()}
when
    R :: term().
with_conn(Fun) ->
    with_conn(Fun, ?DEFAULT_TIMEOUT).
-spec with_conn(fun((epgsql:connection()) -> R), pos_integer()) ->
    R | {error, term()}
when
    R :: term().
with_conn(Fun, Timeout) ->
    %% A retryable transaction must use its supplied connection. An implicit
    %% checkout here could commit separately and survive an outer rollback.
    %% 2026-11-13（R1 review）：守卫扩展到普通事务——commit_actions 在任意
    %% 事务路径置位，体内取第二连接独立提交同样破坏外层原子性。
    case in_pg_tx_scope() of
        true -> throw({abort_tx, nested_connection_unsupported});
        _ -> with_conn(pgsql, Fun, 3, Timeout)
    end.

%% 任意事务（retry 或普通 with_tx）作用域内返回 true。
in_pg_tx_scope() ->
    get(elib_pg_retry_tx_active) =:= true orelse
        get(elib_pg_commit_actions) =/= undefined.

%% Fun    : (Conn -> Result)
%% Retries: 最大重试次数
%% Delay  : 初始重试延迟（毫秒）
with_conn(Driver, Fun, Retries, Delay) ->
    imboy_dependency_guard:run(
        pgsql,
        fun
            (infinity) -> with_conn_legacy(Driver, Fun, Retries, Delay);
            (Deadline) -> with_conn_bounded(Driver, Fun, Retries, Delay, Deadline)
        end,
        fun imboy_dependency_guard:postgres_failure/1
    ).

%% Compatibility path when dependency_guards is explicitly disabled.
with_conn_legacy(Driver, Fun, Retries, Delay) ->
    Member =
        case pooler:take_member(Driver) of
            error_no_members when Retries > 0 ->
                %% Let the pool wake this borrower as soon as a member returns.
                take_member_with_retry_delay(Driver, Delay);
            error_no_members when Retries =:= 0, Delay =:= 0 ->
                %% 等待连接不重放事务；池异步扩容时允许现成队列接住请求。
                pooler:take_member(Driver, ?DEFAULT_TIMEOUT);
            Acquired ->
                Acquired
        end,
    case Member of
        error_no_members when Retries > 0 ->
            with_conn_legacy(Driver, Fun, Retries - 1, Delay + 1000);
        error_no_members ->
            {error, no_connection};
        Conn when is_pid(Conn) ->
            %% CI-00 加固：池中可能残留已死连接（epgsql 进程被杀后 pooler 尚未
            %% 剔除），借到即用必 noproc。此处探活，死连接直接 drop 并重试取新
            %% 连接——纯池化基础设施自愈，不改变任何业务语义。
            case is_process_alive(Conn) of
                false when Retries > 0 ->
                    %% fail 归还：池侧剔除/替换死成员（pooler 契约 'ok' | 'fail'）
                    pooler:return_member(Driver, Conn, fail),
                    timer:sleep(Delay),
                    with_conn_legacy(Driver, Fun, Retries - 1, Delay + 1000);
                false ->
                    pooler:return_member(Driver, Conn, fail),
                    {error, dead_connection};
                true ->
                    run_with_conn(Driver, Conn, Fun)
            end
    end.

%% The lease owner bounds pooler acquisition/return as well as connection
%% occupancy. Only connection management moves to that owner; Fun executes
%% here, preserving transaction process-dictionary state and after_commit.
with_conn_bounded(Driver, Fun, Retries, Delay, Deadline) ->
    AcquireMs = acquisition_budget(Retries, Delay, Deadline),
    case elib_pg_deadline:checkout(Driver, AcquireMs, Deadline) of
        {ok, Conn, Lease} ->
            {Result, Health} =
                try
                    elib_pg_deadline:run(Lease, fun() ->
                        case
                            imboy_dependency_guard:remaining_ms(Deadline) > 0 andalso
                                not elib_pg_deadline:expired()
                        of
                            true ->
                                case is_process_alive(Conn) of
                                    true -> connection_result(Conn, Fun);
                                    false -> {{error, dead_connection}, discard}
                                end;
                            false ->
                                {{error, {dependency_timeout, pgsql}}, discard}
                        end
                    end)
                catch
                    Class:Reason:Stack ->
                        _ = elib_pg_deadline:finish(Lease, discard),
                        erlang:raise(Class, Reason, Stack)
                end,
            Finish = elib_pg_deadline:finish(Lease, Health),
            deadline_result(Result, Finish);
        {error, {pool_unavailable, _, _}} ->
            {error, {dependency_unavailable, pgsql}};
        Error ->
            Error
    end.

acquisition_budget(Retries, Delay, Deadline) ->
    %% Keep the historical argument as an acquisition budget, not an operation
    %% timeout. The configured overall deadline now caps all retry windows.
    Legacy =
        case {Retries, Delay} of
            {0, 0} -> ?DEFAULT_TIMEOUT;
            _ -> max(1, Retries * Delay + 1000 * Retries * (Retries - 1) div 2)
        end,
    min(Legacy, imboy_dependency_guard:remaining_ms(Deadline)).

deadline_result(Result, ok) ->
    Result;
deadline_result({Tag, _, Actions} = Confirmed, _Status) when
    is_reference(Tag), is_map(Actions)
->
    %% A confirmed COMMIT must not become a false failure because the timer
    %% fired during bookkeeping. The old connection is still discarded.
    Confirmed;
deadline_result({error, {commit_not_confirmed, _}} = Unknown, _Status) ->
    Unknown;
deadline_result({error, {commit_not_confirmed, _, _}} = Unknown, _Status) ->
    Unknown;
deadline_result(_Result, expired) ->
    {error, {dependency_timeout, pgsql}};
deadline_result(Result, unavailable) ->
    Result.

take_member_with_retry_delay(Driver, Delay) ->
    Deadline = erlang:monotonic_time(millisecond) + Delay,
    case pooler:take_member(Driver, Delay) of
        error_no_members ->
            %% A full or disabled queue may reject immediately. Keep the
            %% remaining retry window without sleeping after a full wait.
            case Deadline - erlang:monotonic_time(millisecond) of
                Remaining when Remaining > 0 -> timer:sleep(Remaining);
                _ -> ok
            end,
            error_no_members;
        Conn ->
            Conn
    end.

run_with_conn(Driver, Conn, Fun) ->
    {Result, Health} =
        try
            connection_result(Conn, Fun)
        catch
            Class:Reason:Stack ->
                pooler:return_member(Driver, Conn, fail),
                erlang:raise(Class, Reason, Stack)
        end,
    return_connection(Driver, Conn, Health),
    Result.

connection_result(Conn, Fun) ->
    try
        {Fun(Conn), reusable}
    catch
        throw:{discard_connection, Result} ->
            {Result, discard};
        throw:{abort_tx, Reason} ->
            {{error, Reason}, safe_rollback(Conn)};
        throw:{rollback, Reason} ->
            {{rollback, Reason}, safe_rollback(Conn)};
        throw:{result_shape_mismatch, Details} ->
            {{error, {result_shape_mismatch, Details}}, safe_rollback(Conn)};
        Class:Reason:Stacktrace ->
            ok = ?ERROR_LOG("DB operation failed: ~p:~p stack=~p~n", [Class, Reason, Stacktrace]),
            Health = safe_rollback(Conn),
            Result =
                case is_process_alive(Conn) of
                    true -> {error, {db_exception, Class, Reason}};
                    false -> {error, dead_connection}
                end,
            {Result, Health}
    end.

%% @doc 回滚未确认时淘汰连接，保留原始业务错误。
%% @private
%% 依赖 epgsql 4.8.0（deps.mk pin）的原子 ROLLBACK 返回形态
%% {ok, [], []} + get_cmd_status {ok, rollback}；升级 epgsql 前必须复核。
safe_rollback(Conn) ->
    try
        case epgsql:squery(Conn, <<"ROLLBACK">>) of
            {ok, _, _} ->
                case epgsql:get_cmd_status(Conn) of
                    {ok, rollback} -> reusable;
                    _ -> discard
                end;
            _ ->
                discard
        end
    catch
        _:_:_ ->
            discard
    end.

%% 死连接必须以 fail 归还，让 pooler 剔除并补建，避免后续请求重复命中 noproc。
return_connection(Driver, Conn, reusable) ->
    case is_process_alive(Conn) of
        true -> pooler:return_member(Driver, Conn);
        false -> pooler:return_member(Driver, Conn, fail)
    end;
return_connection(Driver, Conn, discard) ->
    pooler:return_member(Driver, Conn, fail).

%%--------------------------------------------------------------------
%% @doc
%% 在事务中执行 Fun
%% 禁止业务层自行 BEGIN / COMMIT
%%--------------------------------------------------------------------

%% @doc Abort the transaction using the existing business-failure protocol.
%% Preserve both the exception class and tag consumed by connection_result/2.
-spec abort({abort_tx | rollback, term()}) -> no_return().
abort({Tag, _} = Failure) when Tag =:= abort_tx; Tag =:= rollback ->
    throw(Failure).

%% @doc 事务封装
-spec with_tx(fun((epgsql:connection() | pid()) -> R)) ->
    R | {error, term()} | {rollback, term()}
when
    R :: term().
with_tx(F) ->
    with_tx(F, [{reraise, true}]).

%% 连接获取可有界等待；取得连接后的事务体只执行一次。
%% 网络中断时 COMMIT 是否成功可能未知，禁止通用重试重放写操作。
-spec with_tx(fun((epgsql:connection() | pid()) -> R), epgsql:transaction_opts()) ->
    R | {error, term()} | {rollback, term()}
when
    R :: term().
with_tx(F, Opts0) ->
    with_tx(F, Opts0, 0, 0).

%% ===================================================================
%% 事务封装
%% ===================================================================
-spec with_tx(
    fun((epgsql:connection() | pid()) -> R),
    epgsql:transaction_opts(),
    non_neg_integer(),
    non_neg_integer()
) -> R | {error, term()} | {rollback, term()} when R :: term().
with_tx(F, Opts0, RetriesLeft, Delay) ->
    case get(elib_pg_retry_tx_active) of
        true -> {error, nested_transaction_unsupported};
        %% 2026-11-13（R1 review 后裁决）：普通 with_tx 内嵌套 with_tx 保持
        %% T01 已钉住的语义——独立事务 + commit_actions 队列保存/恢复
        %% （nested_transactions_restore_outer_queue 测试）；仅 retry-tx
        %% 作用域拒绝嵌套（重放体必须用传入连接）。
        _ -> with_tx_unchecked(F, Opts0, RetriesLeft, Delay)
    end.

with_tx_unchecked(F, Opts0, RetriesLeft, Delay) ->
    with_tx_on_pool(config_ds:env(sql_driver), F, Opts0, RetriesLeft, Delay).

-spec with_journal_role_projection_tx(fun((epgsql:connection()) -> term())) -> term().
with_journal_role_projection_tx(F) ->
    case {get(elib_pg_retry_tx_active), application:get_env(imboy, journal_role_pg_conf)} of
        {true, _} -> {error, nested_transaction_unsupported};
        {_, {ok, #{}}} -> with_tx_on_pool(pgsql_journal_role, F, [{reraise, true}], 0, 0);
        _ -> {error, journal_role_projection_credentials_unavailable}
    end.

with_tx_on_pool(Driver, F, Opts0, RetriesLeft, Delay) ->
    Tag = make_ref(),
    case
        with_conn(
            Driver,
            fun(Conn) -> transaction_with_actions(Conn, F, Opts0, Tag) end,
            RetriesLeft,
            Delay
        )
    of
        {Tag, Result, Actions} -> run_commit_actions(Result, Actions);
        Other -> Other
    end.

%% Retry a PostgreSQL deadlock or the physical-key guard's exact conflict only
%% after confirmed ROLLBACK. COMMIT failure is never eligible for a retry.
-spec with_deadlock_retry_tx(fun((pid()) -> term())) -> term().
with_deadlock_retry_tx(F) ->
    case get(elib_pg_commit_actions) of
        undefined ->
            Tag = make_ref(),
            case
                imboy_dependency_guard:run(
                    pgsql,
                    fun(Deadline) -> deadlock_retry_tx(F, 2, Deadline, Tag) end,
                    fun imboy_dependency_guard:postgres_failure/1
                )
            of
                {Tag, Result, Actions} -> run_commit_actions(Result, Actions);
                Other -> Other
            end;
        _ ->
            {error, nested_transaction_unsupported}
    end.

%% Opt-in only for database-only physical-identity transactions.
-spec with_physical_guard_retry_tx(fun((pid()) -> term())) -> term().
with_physical_guard_retry_tx(F) ->
    with_deadlock_retry_tx(F).

deadlock_retry_tx(F, Retries, Deadline, Tag) ->
    Driver = config_ds:env(sql_driver),
    Member =
        case Deadline of
            infinity ->
                pooler:take_member(Driver, ?DEFAULT_TIMEOUT);
            _ ->
                elib_pg_deadline:checkout(
                    Driver,
                    min(?DEFAULT_TIMEOUT, imboy_dependency_guard:remaining_ms(Deadline)),
                    Deadline
                )
        end,
    case Member of
        error_no_members ->
            {error, no_connection};
        {error, {pool_unavailable, _, _}} ->
            {error, {dependency_unavailable, pgsql}};
        {error, _} = Error ->
            Error;
        _ ->
            {Conn, Lease} =
                case Member of
                    C when is_pid(C) -> {C, undefined};
                    {ok, C, L} -> {C, L}
                end,
            {Disposition, Outcome} =
                retry_tx_with_lease(Conn, F, Lease, Deadline),
            Finish =
                case Lease of
                    undefined ->
                        case Disposition of
                            reusable -> pooler:return_member(Driver, Conn);
                            discard -> pooler:return_member(Driver, Conn, fail)
                        end,
                        ok;
                    _ ->
                        elib_pg_deadline:finish(Lease, Disposition)
                end,
            case retry_deadline_outcome(Outcome, Finish) of
                {retry_deadlock, #error{code = <<"40001">>, message = <<"physical key busy">>}} when
                    Retries > 0
                ->
                    timer:sleep((3 - Retries) * 10),
                    deadlock_retry_tx(F, Retries - 1, Deadline, Tag);
                {retry_deadlock, _} when Retries > 0 ->
                    deadlock_retry_tx(F, Retries - 1, Deadline, Tag);
                {retry_deadlock, Reason} ->
                    {error, Reason};
                {committed, Result, Actions} ->
                    %% Release the PostgreSQL admission permit before running
                    %% post-commit work, just as ordinary with_tx does.
                    {Tag, Result, Actions};
                {finished, Result} ->
                    Result
            end
    end.

retry_tx_with_lease(Conn, F, Lease, Deadline) ->
    Attempt = fun() ->
        try
            retry_tx_attempt(Conn, F)
        catch
            Class:BoundaryReason ->
                {discard,
                    {finished, {error, {transaction_boundary_exception, Class, BoundaryReason}}}}
        end
    end,
    case Lease of
        undefined ->
            Attempt();
        _ ->
            elib_pg_deadline:run(Lease, fun() ->
                case
                    imboy_dependency_guard:remaining_ms(Deadline) > 0 andalso
                        not elib_pg_deadline:expired()
                of
                    true -> Attempt();
                    false -> {discard, {finished, {error, {dependency_timeout, pgsql}}}}
                end
            end)
    end.

retry_deadline_outcome(Outcome, ok) ->
    Outcome;
retry_deadline_outcome({committed, _, _} = Confirmed, _Status) ->
    Confirmed;
retry_deadline_outcome({finished, {error, {commit_not_confirmed, _}}} = Unknown, _Status) ->
    Unknown;
retry_deadline_outcome(_Outcome, expired) ->
    {finished, {error, {dependency_timeout, pgsql}}};
retry_deadline_outcome(Outcome, unavailable) ->
    Outcome.

retry_tx_attempt(Conn, F) ->
    Previous = get(elib_pg_commit_actions),
    PreviousRetry = get(elib_pg_retry_tx_active),
    put(elib_pg_commit_actions, {Conn, #{}}),
    put(elib_pg_retry_tx_active, true),
    try
        case retry_tx_command(Conn, <<"BEGIN">>, 'begin') of
            ok -> retry_tx_body(Conn, F);
            {error, Reason} -> {discard, {finished, {error, {begin_not_confirmed, Reason}}}}
        end
    after
        case Previous of
            undefined -> erase(elib_pg_commit_actions);
            _ -> put(elib_pg_commit_actions, Previous)
        end,
        case PreviousRetry of
            undefined -> erase(elib_pg_retry_tx_active);
            _ -> put(elib_pg_retry_tx_active, PreviousRetry)
        end
    end.

retry_tx_body(Conn, F) ->
    Body =
        try F(Conn) of
            {error, Reason} -> {abort, {error, Reason}, Reason};
            {rollback, Reason} -> {abort, {rollback, Reason}, Reason};
            Result -> {success, Result}
        catch
            throw:{abort_tx, Reason} -> {abort, {error, Reason}, Reason};
            throw:{rollback, Reason} -> {abort, {rollback, Reason}, Reason};
            Class:Reason -> {abort, {error, {db_exception, Class, Reason}}, undefined}
        end,
    case Body of
        {abort, Failure, AbortReason} -> retry_tx_rollback(Conn, Failure, AbortReason);
        {success, Value} -> retry_tx_commit(Conn, Value)
    end.

retry_tx_rollback(Conn, Failure, Reason) ->
    case retry_tx_command(Conn, <<"ROLLBACK">>, rollback) of
        ok ->
            case Reason of
                #error{code = <<"40P01">>} ->
                    {reusable, {retry_deadlock, Reason}};
                #error{code = <<"40001">>, message = <<"physical key busy">>} ->
                    {reusable, {retry_deadlock, Reason}};
                _ ->
                    {reusable, {finished, Failure}}
            end;
        {error, RollbackError} ->
            {discard, {finished, {error, {rollback_not_confirmed, Failure, RollbackError}}}}
    end.

retry_tx_commit(Conn, Value) ->
    case retry_tx_command(Conn, <<"COMMIT">>, commit) of
        ok ->
            {Conn, Actions} = get(elib_pg_commit_actions),
            {reusable, {committed, Value, Actions}};
        {error, Reason} ->
            {discard, {finished, {error, {commit_not_confirmed, Reason}}}}
    end.

retry_tx_command(Conn, Sql, Expected) ->
    try
        case epgsql:squery(Conn, Sql) of
            {ok, [], []} ->
                case epgsql:get_cmd_status(Conn) of
                    {ok, Expected} -> ok;
                    Other -> {error, {unexpected_status, Other}}
                end;
            Other ->
                {error, {unexpected_response, Other}}
        end
    catch
        Class:Reason -> {error, {Class, Reason}}
    end.

%% @doc 登记当前连接事务的提交后动作；同 Id 去重，动作须返回 ok。
-spec after_commit(pid(), term(), fun(() -> ok)) -> ok.
after_commit(Conn, Id, Action) when is_function(Action, 0) ->
    case get(elib_pg_commit_actions) of
        {Conn, Actions} when map_size(Actions) < 2048; is_map_key(Id, Actions) ->
            put(elib_pg_commit_actions, {Conn, Actions#{Id => Action}}),
            ok;
        {Conn, _} ->
            throw({abort_tx, commit_actions_full});
        _ ->
            throw({abort_tx, transaction_context_missing})
    end.

transaction_with_actions(Conn, F, Opts, Tag) ->
    Previous = get(elib_pg_commit_actions),
    PreviousPhase = get(elib_pg_commit_phase),
    put(elib_pg_commit_actions, {Conn, #{}}),
    put(elib_pg_commit_phase, body),
    Ref = make_ref(),
    try
        case
            epgsql:with_transaction(
                Conn,
                fun(C) ->
                    Value = F(C),
                    put(elib_pg_commit_phase, committing),
                    {Ref, Value}
                end,
                Opts
            )
        of
            {Ref, Result} ->
                {Conn, Actions} = erase(elib_pg_commit_actions),
                confirm_actions(Conn, Result, Actions, Tag);
            {rollback, _} = RolledBack ->
                case safe_rollback(Conn) of
                    reusable -> RolledBack;
                    discard -> throw({discard_connection, RolledBack})
                end;
            Other ->
                Other
        end
    catch
        Class:Reason:Stack ->
            case get(elib_pg_commit_phase) =:= committing andalso elib_pg_deadline:expired() of
                true ->
                    throw(
                        {discard_connection,
                            {error, {commit_not_confirmed, {dependency_timeout, pgsql}}}}
                    );
                false ->
                    erlang:raise(Class, Reason, Stack)
            end
    after
        case PreviousPhase of
            undefined -> erase(elib_pg_commit_phase);
            _ -> put(elib_pg_commit_phase, PreviousPhase)
        end,
        case Previous of
            undefined -> erase(elib_pg_commit_actions);
            _ -> put(elib_pg_commit_actions, Previous)
        end
    end.

confirm_actions(Conn, Result, Actions, Tag) ->
    %% COMMIT 的 CommandComplete 可能实际为 ROLLBACK，不能只看事务体返回值。
    Status =
        try
            epgsql:get_cmd_status(Conn)
        catch
            C:R -> {error, {C, R}}
        end,
    case {Status, Result} of
        {{ok, commit}, _} ->
            {Tag, Result, Actions};
        {{ok, rollback}, {error, _}} ->
            %% 已确认回滚时保留业务错误；内部封装防止连接层重试，丢弃提交动作。
            {Tag, Result, #{}};
        _ ->
            throw({discard_connection, {error, {commit_not_confirmed, Result, Status}}})
    end.

%% 连接已归还池；动作不得使用旧 Conn，只执行有界提交后操作。
run_commit_actions(Result, Actions) ->
    Failures = maps:fold(
        fun(Id, Action, Acc) ->
            case run_commit_action(Action) of
                ok -> Acc;
                Error -> [{Id, Error} | Acc]
            end
        end,
        [],
        Actions
    ),
    case Failures of
        [] -> Result;
        _ -> {error, {after_commit_failed, Result, Failures}}
    end.

run_commit_action(Action) ->
    try Action() of
        ok -> ok;
        Other -> {unexpected_result, Other}
    catch
        Class:Reason -> {Class, Reason}
    end.

%%--------------------------------------------------------------------
%% @doc
%% 执行无返回行的 SQL（INSERT / UPDATE / DELETE）
%%--------------------------------------------------------------------
-spec execute(iodata(), [term()]) ->
    {ok, non_neg_integer()}
    | {ok, non_neg_integer(), [tuple()]}
    | {ok, [tuple()]}
    | {error, term()}.
execute(Sql, Params) ->
    with_conn(
        fun(C) ->
            execute(C, Sql, Params)
        end,
        ?DEFAULT_TIMEOUT
    ).

-spec execute(epgsql:connection(), iodata(), [term()]) ->
    {ok, non_neg_integer()}
    | {ok, non_neg_integer(), [tuple()]}
    | {ok, [tuple()]}
    | {error, term()}.
execute(Conn, Sql, Params) ->
    ?DEBUG_LOG("sql: ~s", [Sql]),
    %% 关键改动：消除 badmatch 异常传播。任何驱动异常/异常形态都收敛为 {error, Reason}。
    Result =
        try
            case epgsql:parse(Conn, Sql) of
                {ok, Stmt} ->
                    case epgsql:execute_batch(Conn, [{Stmt, Params}]) of
                        [Res2] ->
                            Res2;
                        [] ->
                            {error, {epgsql, empty_batch_result}};
                        Other2 ->
                            {error, {epgsql, unexpected_batch_result, Other2}}
                    end;
                {error, Reason} ->
                    {error, Reason}
            end
        catch
            Class:CatchReason:Stacktrace ->
                _ = ?ERROR_LOG("DB execute failed: ~p:~p stack=~p~n", [
                    Class, CatchReason, Stacktrace
                ]),
                {error, {Class, CatchReason, Stacktrace}}
        end,
    retry_deadlock_result(Conn, Result).
% {ok, 1} | {ok, 1, {ReturningField}} | {ok,1,[{5}]}
% 没有 RETURNING 子句：返回 {ok, 1} （二元组）
% 有 RETURNING 子句：返回 {ok, 1, Result} （三元组），其中 Result 可能是 {Id} 或 [{Id}]

%% @doc 执行无 RETURNING 语句，仅保留成功或错误。
-spec execute_ok(epgsql:connection(), iodata(), [term()]) -> ok | {error, term()}.
execute_ok(Conn, Sql, Params) ->
    case execute(Conn, Sql, Params) of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.

%%--------------------------------------------------------------------
%% @doc execute 的计数契约形态：UPDATE / DELETE 等无 RETURNING 语句专用。
%% 宽结果形态按影响行数契约收敛（行集/三元组对本契约不可达，防御性归零/取计数），
%% 调用方只需处理 {ok, Count} | {error, Reason}。
%%--------------------------------------------------------------------
-spec execute_count(iodata(), [term()]) ->
    {ok, non_neg_integer()} | {error, term()}.
execute_count(Sql, Params) ->
    with_conn(
        fun(C) ->
            execute_count(C, Sql, Params)
        end,
        ?DEFAULT_TIMEOUT
    ).

-spec execute_count(epgsql:connection(), iodata(), [term()]) ->
    {ok, non_neg_integer()} | {error, term()}.
execute_count(Conn, Sql, Params) ->
    case execute(Conn, Sql, Params) of
        {ok, Count} when is_integer(Count) -> {ok, Count};
        {ok, Count, _Rows} -> {ok, Count};
        {ok, _Rows} -> {ok, 0};
        {error, Reason} -> {error, Reason}
    end.

%%--------------------------------------------------------------------
%% @doc
%% 查询多行，返回 map 列表
%%--------------------------------------------------------------------
-spec query(iodata(), [term()]) ->
    {ok, [map()]} | {error, term()}.
query(Sql, Params) ->
    with_conn(
        fun(C) ->
            query(C, Sql, Params)
        end,
        ?DEFAULT_TIMEOUT
    ).

-spec query(epgsql:connection(), iodata(), [term()]) ->
    {ok, [map()]} | {error, term()}.
query(C, Sql, Params) ->
    % ?INFO_LOG(["query ", iolist_to_binary(Sql), Params, epgsql:equery(C, iolist_to_binary(Sql), Params)]),
    Trace = os:getenv("ELIB_PG_TRACE") =/= false,
    Trace andalso
        io:format(
            user,
            "[ELIB_PG_TRACE][q] conn=~p sql=~ts params=~0p~n",
            [whereis(pgsql), iolist_to_binary(Sql), Params]
        ),
    Result =
        case epgsql:equery(C, iolist_to_binary(Sql), Params) of
            {ok, Cols, Rows} ->
                {ok, rows_to_maps(Cols, Rows)};
            {ok, _Count, Cols, Rows} ->
                {ok, rows_to_maps(Cols, Rows)};
            {ok, _Count} ->
                %% 非 SELECT 语句经 query 执行属调用方误用：equery 返回影响行数。
                %% 按公开契约 {ok, [map()]} 收敛为空结果集，不向调用方泄漏计数形态。
                {ok, []};
            Error ->
                Trace andalso
                    io:format(
                        user,
                        "[ELIB_PG_TRACE][q-err] sql=~ts params=~0p err=~0p~n",
                        [iolist_to_binary(Sql), Params, Error]
                    ),
                Error
        end,
    retry_deadlock_result(C, Result).

%% @doc 严格单行查询。空集返回调用方指定的结果，多行触发 case_clause。
-spec query_judged(iodata(), [term()], Empty) -> {ok, map()} | {error, term()} | Empty.
query_judged(Sql, Params, Empty) ->
    judge_query_rows(query(Sql, Params), Empty).

%% @doc 沿用调用方的连接，不向连接池另取连接。
-spec query_judged(epgsql:connection(), iodata(), [term()], Empty) ->
    {ok, map()} | {error, term()} | Empty.
query_judged(Conn, Sql, Params, Empty) ->
    judge_query_rows(query(Conn, Sql, Params), Empty).

judge_query_rows(Result, Empty) ->
    case Result of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> Empty;
        {error, _} = Error -> Error
    end.

%%--------------------------------------------------------------------
%% @doc
%% 命名 prepared 快路径：按 {连接, SQL 文本} 缓存命名语句（ETS，同一条连接的
%% 语句句柄跨进程共享），复用服务端语句与计划，省去每次匿名 Parse+Describe 往返。
%%
%% 适用范围：仅自动提交路径。事务作用域内一律走 query/3 匿名往返——真库探针
%% （PG 18.4 + epgsql 4.8.0，2026-11-24）实证：事务内失败的 Parse/Bind（重名
%% 42P05、语句丢失 26000）都会把整个事务置于 25P02 中止态，重新 Parse 也无法
%% 自愈；而池化连接会被不同进程先后使用，进程级缓存必然遇到“语句已在、缓存不在”。
%%
%% 错误边界（自动提交下单条失败语句不污染连接）：
%% - 语句丢失（26000）：清缓存重建一次，重建后仍失败则如实返回；
%% - 重名（42P05）：describe 复用；
%% - prepare 阶段其余失败：按原匿名 equery 回退一次并告警，不改变结果契约；
%% - 名字 = SQL 文本 sha256 前 50 hex（策略切换产生新文本即新名；服务端语句
%%   按连接有界：每连接每 SQL 变体一条，随连接回收）。
%%--------------------------------------------------------------------
-spec query_named(iodata(), [term()]) ->
    {ok, [map()]} | {error, term()}.
query_named(Sql, Params) ->
    with_conn(
        fun(C) ->
            query_named(C, Sql, Params)
        end,
        ?DEFAULT_TIMEOUT
    ).

-spec query_named(epgsql:connection(), iodata(), [term()]) ->
    {ok, [map()]} | {error, term()}.
query_named(Conn, Sql0, Params) ->
    Sql = iolist_to_binary(Sql0),
    case in_pg_tx_scope() of
        true ->
            query(Conn, Sql, Params);
        false ->
            named_query(Conn, Sql, Params)
    end.

named_query(Conn, Sql, Params) ->
    Key = {Conn, Sql},
    case named_cache_get(Key) of
        #statement{} = S ->
            case epgsql:prepared_query(Conn, S, Params) of
                {error, #error{code = <<"26000">>}} = Lost ->
                    %% 服务端语句丢失（连接换代/人工 DEALLOCATE）：清缓存重建一次。
                    named_cache_del(Key),
                    named_rebuild(Conn, Key, Sql, Params, Lost);
                Other ->
                    named_result(Conn, Other)
            end;
        undefined ->
            named_rebuild(Conn, Key, Sql, Params, undefined)
    end.

named_rebuild(Conn, Key, Sql, Params, Lost) ->
    case prepare_named(Conn, Sql) of
        {ok, #statement{} = S} ->
            named_cache_put(Key, S),
            named_result(Conn, epgsql:prepared_query(Conn, S, Params));
        {error, _} = PrepareError when Lost =:= undefined ->
            ?LOG_WARNING(#{
                msg => "elib_pg_named_prepare_fallback",
                sql => Sql,
                error => PrepareError
            }),
            query(Conn, Sql, Params);
        {error, _} ->
            %% 丢失后重建仍失败：如实返回最初的丢失错误。
            retry_deadlock_result(Conn, Lost)
    end.

named_result(Conn, {ok, Cols, Rows}) ->
    retry_deadlock_result(Conn, {ok, rows_to_maps(Cols, Rows)});
named_result(Conn, {ok, _Count, Cols, Rows}) ->
    retry_deadlock_result(Conn, {ok, rows_to_maps(Cols, Rows)});
named_result(Conn, {ok, _Count}) ->
    %% 与 query/3 的 {ok, []} 收敛语义一致（非 SELECT 经此属调用方误用）。
    retry_deadlock_result(Conn, {ok, []});
named_result(Conn, Other) ->
    retry_deadlock_result(Conn, Other).

prepare_named(Conn, Sql) ->
    Name = named_stmt_name(Sql),
    case epgsql:parse(Conn, Name, Sql, []) of
        {ok, #statement{} = S} ->
            {ok, S};
        {error, #error{code = <<"42P05">>}} ->
            %% 同一连接已有同名语句：describe 复用，不重复 Parse。
            case epgsql:describe(Conn, statement, Name) of
                {ok, #statement{} = S} -> {ok, S};
                Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

named_stmt_name(Sql) ->
    <<Hex:50/binary, _/binary>> = binary:encode_hex(crypto:hash(sha256, Sql)),
    binary_to_list(<<"elib_pg_", Hex/binary>>).

%% 命名语句缓存表：公开命名 ETS。表随创建进程消亡时缓存自然清空，之后首次调用
%% 经 42P05 → describe 重新取回句柄，正确性不依赖表的存活。
named_cache_get(Key) ->
    try ets:lookup(?NAMED_STMT_TABLE, Key) of
        [{_, #statement{} = S}] -> S;
        _ -> undefined
    catch
        _:badarg ->
            undefined
    end.

named_cache_put(Key, S) ->
    ensure_named_table(),
    ets:insert(?NAMED_STMT_TABLE, {Key, S}).

named_cache_del(Key) ->
    try
        ets:delete(?NAMED_STMT_TABLE, Key)
    catch
        _:badarg ->
            ok
    end.

ensure_named_table() ->
    case ets:info(?NAMED_STMT_TABLE) of
        undefined ->
            try
                %% 建表句柄刻意丢弃：全模块按表名访问（named_table），
                %% tid 不外传；显式丢弃消 dialyzer unmatched 告警。
                _ = ets:new(?NAMED_STMT_TABLE, [named_table, public, set, {read_concurrency, true}]),
                ok
            catch
                _:badarg ->
                    %% 并发首用：另一进程已建表。
                    ok
            end;
        _ ->
            ok
    end.

%% Only the active retry transaction's own connection can abort the entire
%% transaction on a PostgreSQL deadlock. Other modes retain their old result.
retry_deadlock_result(Conn, {error, #error{code = <<"40P01">>} = Reason} = Result) ->
    case {get(elib_pg_retry_tx_active), get(elib_pg_commit_actions)} of
        {true, {Conn, _}} -> throw({abort_tx, Reason});
        _ -> Result
    end;
retry_deadlock_result(
    Conn, {error, #error{code = <<"40001">>, message = <<"physical key busy">>} = Reason} = Result
) ->
    case {get(elib_pg_retry_tx_active), get(elib_pg_commit_actions)} of
        {true, {Conn, _}} -> throw({abort_tx, Reason});
        _ -> Result
    end;
retry_deadlock_result(_, Result) ->
    Result.

%%--------------------------------------------------------------------
%% @doc
%% 查询单行：
%% - 1 行 -> {ok, Row}
%% - 多行 -> {ok, FirstRow}
%%--------------------------------------------------------------------
-spec one(iodata(), [term()]) ->
    {ok, map()} | {error, term()}.
one(Sql, Params) ->
    one(Sql, Params, #{}).

-spec one(iodata(), [term()], D) ->
    {ok, map() | D} | {error, term()}
when
    D :: term().
one(Sql, Params, Default) ->
    %% 2026-11-13 R1 收口（全量门二十三实证）：one/2 是只读单行 SELECT，
    %% 无独立 COMMIT、不破坏外层事务原子性——内部走 query_ro 直连
    %% （query_ro 绕过 with_conn/2 的 nested-connection 作用域守卫，该守卫
    %% 针对事务体内第二连接的写/独立提交）。守卫自测负例全部以 query/2
    %% 钉住，不受本豁免影响；mock 面保持 one/2 原名（workspace_guard
    %% 归属解析 autocommit 路径经此恢复 main 等价行为）。
    case query_ro(Sql, Params) of
        {ok, [Row | _Rest]} -> {ok, Row};
        {ok, []} -> {ok, Default};
        Error -> Error
    end.

%% @doc 只读自动提交查询：语义同 query/2，但不受 with_conn/2 的
%% nested-connection 守卫拦截（守卫针对事务体内第二连接的写/独立提交；
%% 纯 SELECT 无独立提交，不破坏外层原子性）。仅供"纯 SELECT 且读取对象
%% 落库不可变"的路径使用（当前消费者：elib_pg:one/2,3 与
%% workspace_resolver 归属解析 autocommit 路径）；事务体内的写路径仍
%% 必须使用传入连接或 with_tx，守卫对它们保持收紧。
-spec query_ro(iodata(), [term()]) ->
    {ok, [map()]} | {error, term()}.
query_ro(Sql, Params) ->
    with_conn(pgsql, fun(C) -> query(C, Sql, Params) end, 3, ?DEFAULT_TIMEOUT).

-spec pluck(
    Table :: binary(),
    Field :: binary(),
    Where :: map(),
    Default :: term()
) -> {ok, term()} | {ok, undefined} | {error, term()}.
pluck(Table, Field, Where, Default) ->
    pluck(Table, Field, Where, #{limit => 1}, Default).

%% @doc
%% 从表中取一个字段值，返回 undefined 或 Value
-spec pluck(
    Table :: binary(),
    Field :: binary(),
    Where :: map(),
    %% #{order_by => [{Field, asc|desc}], limit => pos_integer()},
    Opts :: map(),
    Default :: term()
) -> {ok, term()} | {error, term()}.
pluck(Table, Field, Where, Opts, Default) ->
    Fields = [Field],
    {Sql, Params} =
        elib_pg_sql:build_select(Table, Fields, Where, Opts#{limit => 1}),
    case one(Sql, Params, undefined) of
        {ok, Row} when is_map(Row) ->
            % ?INFO_LOG(["pluck ", Row]),
            % 提取字段别名或函数名
            FieldKey =
                case binary:split(Field, <<" ">>, [global]) of
                    Parts when length(Parts) > 1 ->
                        % 有空格，取最后一个部分作为别名
                        % 支持 "count(*) as count", "count(*) AS count", "sum(price) total" 等
                        lists:last(Parts);
                    _ ->
                        % 没有空格，检查是否是聚合函数。
                        % 先折叠小写：调用方可能写 "COUNT(*)"（PG 返回列名总是小写，
                        % 大写聚合名会因 key 不匹配而恒取默认值）
                        case string:lowercase(Field) of
                            <<"count(", _/binary>> -> <<"count">>;
                            <<"sum(", _/binary>> -> <<"sum">>;
                            <<"avg(", _/binary>> -> <<"avg">>;
                            <<"max(", _/binary>> -> <<"max">>;
                            <<"min(", _/binary>> -> <<"min">>;
                            % 普通字段名直接使用
                            _ -> Field
                        end
                end,
            {ok, maps:get(FieldKey, Row, Default)};
        {ok, undefined} ->
            {ok, Default};
        {error, Reason} ->
            {error, Reason}
    end.

%%--------------------------------------------------------------------
%% @doc
%% 便捷方法：直接返回值或默认值，忽略错误
%% 适用于：配置获取、计数查询等容错性高的场景
%%--------------------------------------------------------------------
-spec pluck_value(binary(), binary(), map(), D) -> D when D :: term().
pluck_value(Table, Field, Where, Default) ->
    pluck_value(Table, Field, Where, #{limit => 1}, Default).

%% @doc
%% 便捷方法：直接返回值或默认值，忽略错误
%% 适用于：配置获取、计数查询等容错性高的场景
-spec pluck_value(binary(), binary(), map(), map(), D) -> D when D :: term().
pluck_value(Table, Field, Where, Opts, Default) ->
    case pluck(Table, Field, Where, Opts, Default) of
        {ok, Value} -> Value;
        {error, _} -> Default
    end.

%% ================== CRUD helpers ==================

-spec insert(binary(), map()) ->
    {ok, term()} | {error, term()}.
insert(Table, Map) ->
    %% RETURNING 为空 ⇒ execute 恒返 {ok, Count} | {error, Reason}；
    %% 桥接 insert/3 的宽结果形态，维持本函数二元组公开契约。
    case insert(Table, Map, <<>>) of
        {ok, Result} -> {ok, Result};
        {ok, Count, _Rows} -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

-spec insert(binary(), map(), binary()) ->
    {ok, term()} | {ok, term(), term()} | {error, term()}.
insert(Table, Map, RETURNING) ->
    {Sql, Params} = elib_pg_sql:insert(Table, Map, RETURNING),
    execute(Sql, Params).

-spec insert(epgsql:connection(), binary(), map(), binary()) ->
    {ok, term()} | {ok, term(), term()} | {error, term()}.
insert(Conn, Table, Map, RETURNING) ->
    {Sql, Params} = elib_pg_sql:insert(Table, Map, RETURNING),
    execute(Conn, Sql, Params).

%%--------------------------------------------------------------------
%% @doc
%% 执行 UPDATE 操作（支持 WHERE 参数化，防止 SQL 注入）
%%
%% 使用场景：
%% - WHERE 条件包含用户输入时，必须使用此函数
%% - WhereSql 中使用占位符（如 $1, $2），WhereParams 提供对应的参数值
%%
%% 示例：
%%   elib_pg:update(<<"user">>, #{name => "Alice", age => 30},
%%                   <<"id = $1 AND status = $2">>, [UserId, Status])
%%
%% 安全性：
%%   ✅ SET 子句的值：参数化，安全
%%   ✅ WHERE 子句的值：参数化，安全
%%   ⚠️  WhereSql 本身：直接拼接，调用方需确保 WhereSql 不包含用户输入
%%--------------------------------------------------------------------
-spec update(binary(), map(), iodata(), [term()]) ->
    {ok, term()} | {error, term()}.
update(Table, Map, WhereSql, WhereParams) ->
    {Sql, Params} = elib_pg_sql:update(Table, Map, WhereSql, WhereParams),
    %% WhereSql 系拼接片段，若被混入 RETURNING 会得到 {ok, Count, Rows}；
    %% 本函数契约是影响行数，按 {ok, Count} 收敛，不向调用方泄漏行形态。
    case execute(Sql, Params) of
        {ok, Count} -> {ok, Count};
        {ok, Count, _Rows} -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

%%--------------------------------------------------------------------
%% @doc
%% 在事务中执行 UPDATE 操作（使用现有连接，支持 WHERE 参数化）
%%
%% 使用场景：
%% - 在事务（with_tx）中执行 UPDATE 操作
%% - 需要复用现有连接对象，避免重复获取连接
%% - WHERE 条件包含用户输入时，必须使用此函数
%%
%% 示例：
%%   elib_pg:with_tx(fun(Conn) ->
%%       elib_pg:update(Conn, <<"user">>, #{name => "Alice", age => 30},
%%                       <<"id = $1 AND status = $2">>, [UserId, Status])
%%   end)
%%
%% 安全性：
%%   ✅ SET 子句的值：参数化，安全
%%   ✅ WHERE 子句的值：参数化，安全
%%   ⚠️  WhereSql 本身：直接拼接，调用方需确保 WhereSql 不包含用户输入
%%
%% @param Conn PostgreSQL 连接对象（通常由 with_tx 提供）
%% @param Table 表名
%% @param Map 要更新的字段和值的映射
%% @param WhereSql WHERE 条件（可以包含占位符如 $1, $2）
%% @param WhereParams WHERE 条件的参数值
%%--------------------------------------------------------------------
-spec update(epgsql:connection(), binary(), map(), iodata(), [term()]) ->
    {ok, term()} | {error, term()}.
update(Conn, Table, Map, WhereSql, WhereParams) ->
    {Sql, Params} = elib_pg_sql:update(Table, Map, WhereSql, WhereParams),
    %% 同 update/4：RETURNING 混入时按影响行数契约收敛。
    case execute(Conn, Sql, Params) of
        {ok, Count} -> {ok, Count};
        {ok, Count, _Rows} -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

-spec insert_batch(binary(), [atom()], [[term()]]) ->
    {ok, term()} | {error, term()}.
insert_batch(Table, Cols, Rows) ->
    {Sql, Params} = elib_pg_sql:insert_batch(Table, Cols, Rows),
    %% 纯 INSERT（无 RETURNING）⇒ {ok, Count} | {error, Reason}；
    %% 桥接 execute 宽结果形态，维持本函数二元组公开契约。
    case execute(Sql, Params) of
        {ok, Count} -> {ok, Count};
        {ok, Count, _Rows} -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

-spec select(binary(), iodata()) ->
    {ok, [map()]} | {error, term()}.
select(Table, WhereSql) ->
    select(Table, WhereSql, []).

-spec select(binary(), iodata(), [term()]) ->
    {ok, [map()]} | {error, term()}.
select(Table, WhereSql, Params) ->
    Sql = elib_pg_sql:select(Table, WhereSql),
    query(Sql, Params).

-spec page(binary(), map(), pos_integer(), pos_integer()) ->
    {ok, [map()]} | {error, term()}.
page(Table, WhereMap, Page, Size) ->
    page(Table, <<"*">>, WhereMap, <<"id desc">>, Page, Size).

-spec page(binary(), binary(), map(), iodata(), pos_integer(), pos_integer()) ->
    {ok, [map()]} | {error, term()}.
page(Table, Column, WhereMap, OrderBy, Page, Size) when Page > 0, Size > 0 ->
    %% Offset 必须内联：渐进类型器对 let 绑定变量丢失算术细化（non_neg→integer），
    %% 传给 elib_pg_sql:page（要求 non_neg_integer()）会误报。
    {Sql, Params} =
        elib_pg_sql:page(Table, Column, WhereMap, OrderBy, Size, (Page - 1) * Size),
    query(Sql, Params).

-spec page_safe(
    binary(),
    binary(),
    map(),
    [{atom() | binary(), asc | desc}],
    [binary()],
    pos_integer(),
    pos_integer()
) ->
    {ok, [map()]} | {error, term()}.
page_safe(Table, Column, WhereMap, OrderSpec, ValidFields, Page, Size) when Page > 0, Size > 0 ->
    Limit = Size,
    Offset = (Page - 1) * Size,
    {Sql, Params} =
        elib_pg_sql:build_select_safe(
            Table,
            Column,
            WhereMap,
            OrderSpec,
            ValidFields,
            #{limit => Limit, offset => Offset}
        ),
    query(Sql, Params).

%%--------------------------------------------------------------------
%% @doc
%% 分页查询（自动查询总数）
%%
%% 返回完整的分页信息，包括总数、当前页、每页大小和数据列表
%%
%% 示例：
%%   {ok, #{total := Total, page := Page, size := Size, list := List}} =
%%       elib_pg:page_with_total(Tb, Column, Where, OrderBy, Page, Size)
%%--------------------------------------------------------------------
-spec page_with_total(binary(), map(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page_with_total(Table, WhereMap, Page, Size) ->
    page_with_total(Table, <<"*">>, WhereMap, <<"id desc">>, Page, Size).

-spec page_with_total(binary(), binary(), map(), iodata(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page_with_total(Table, Column, WhereMap, OrderBy, Page, Size) when Page > 0, Size > 0 ->
    case pluck(Table, <<"count(*)">>, WhereMap, 0) of
        {ok, 0} ->
            {ok, #{
                total => 0,
                page => Page,
                size => Size,
                list => []
            }};
        {ok, Total} ->
            case page(Table, Column, WhereMap, OrderBy, Page, Size) of
                {ok, List} ->
                    {ok, #{
                        total => Total,
                        page => Page,
                        size => Size,
                        list => List
                    }};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

-spec page_with_total_safe(
    binary(),
    binary(),
    map(),
    [{atom() | binary(), asc | desc}],
    [binary()],
    pos_integer(),
    pos_integer()
) ->
    {ok, map()} | {error, term()}.
page_with_total_safe(Table, Column, WhereMap, OrderSpec, ValidFields, Page, Size) when
    Page > 0, Size > 0
->
    case pluck(Table, <<"count(*)">>, WhereMap, 0) of
        {ok, 0} ->
            {ok, #{total => 0, page => Page, size => Size, list => []}};
        {ok, Total} ->
            case page_safe(Table, Column, WhereMap, OrderSpec, ValidFields, Page, Size) of
                {ok, List} ->
                    {ok, #{total => Total, page => Page, size => Size, list => List}};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 转义 LIKE 模式中的特殊字符（%, _, \）
%% 防止用户输入被解释为 LIKE 通配符
-spec escape_like(binary()) -> binary().
escape_like(Bin) when is_binary(Bin) ->
    escape_like(Bin, <<>>).

escape_like(<<>>, Acc) ->
    Acc;
escape_like(<<$\\, Rest/binary>>, Acc) ->
    escape_like(Rest, <<Acc/binary, $\\, $\\>>);
escape_like(<<$%, Rest/binary>>, Acc) ->
    escape_like(Rest, <<Acc/binary, $\\, $%>>);
escape_like(<<$_, Rest/binary>>, Acc) ->
    escape_like(Rest, <<Acc/binary, $\\, $_>>);
escape_like(<<C, Rest/binary>>, Acc) ->
    escape_like(Rest, <<Acc/binary, C>>).

%% ================== internal ==================

%% 结果形态守卫（R-12）：列名与数据行宽不一致（epgsql 形态异常 / 测试 mock
%% 形态误配可致）时不再于 lists:zip 处 function_clause——那会被 run_with_conn
%% 归为通用 DB 异常睡眠重试 3 次（~6s/次，2026-10-10 v2 全量 10 例超时的
%% 放大器）。收敛为 typed throw，由 run_with_conn 原样返回、不重试。
-spec rows_to_maps([#column{}], [tuple()]) -> [map()].
rows_to_maps(Cols, Rows) ->
    Keys = [C#column.name || C <- Cols],
    KeyCount = length(Keys),
    [
        begin
            Values = tuple_to_list(Row),
            case length(Values) =:= KeyCount of
                true ->
                    maps:from_list(lists:zip(Keys, Values));
                false ->
                    throw(
                        {result_shape_mismatch, #{
                            columns => Keys, row_size => length(Values)
                        }}
                    )
            end
        end
     || Row <- Rows
    ].
