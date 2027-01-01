-module(msg_journal_projector).
-behaviour(gen_server).

-callback project_batch(binary(), binary(), [map()]) -> ok | {error, term()}.

-moduledoc """
At-least-once Journal-to-PostgreSQL projection runner.

The configured callback module owns one PostgreSQL transaction that writes the
projection rows and its durable PostgreSQL checkpoint atomically. Only after
that callback confirms commit does this runner advance the Journal checkpoint.
This ordering makes crashes/retries safe: a committed PG batch may be replayed,
so callback writes must be idempotent by event_id.
""".

-define(RECIPIENT_WAKE_INTERVAL_MS, 5000).

-export([
    start_link/0,
    status/0,
    file_committed/2,
    run_partition_once/1,
    project_owned_once/3,
    require_source_checkpoint/3,
    partition_caught_up/1,
    call_timeout_ms/0,
    timeout_ms/0,
    normalize_page_result/1,
    validate_journal_contract/1,
    validate_event_page/3,
    retry_delay/3,
    select_partition_batch/3,
    select_partition_batch/4,
    partition_retry/4,
    partition_retry_due/3,
    c2c_domain_partitions/1
]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-define(DEFAULT_BATCH_SIZE, 100).
-define(DEFAULT_POLL_MS, 1000).
-define(DEFAULT_TIMEOUT_MS, 5000).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

file_committed(Partition, Seq) ->
    gen_server:cast(?MODULE, {file_committed, Partition, Seq}).

status() ->
    gen_server:call(?MODULE, status).

init([]) ->
    case validate_config() of
        ok ->
            ConsumerId = env(projector_consumer_id, <<"postgres-projector-v1">>),
            %% Journal main (4c2c07fd6e) is WAL-only by construction: the
            %% storage_engine/0 facade API is gone and the journal itself
            %% refuses legacy engine markers at startup, so only the
            %% required-consumer contract remains on the projector side.
            case validate_journal_contract(ConsumerId) of
                ok -> init_projector(ConsumerId);
                {error, Reason} -> {stop, Reason}
            end;
        {error, Reason} ->
            {stop, Reason}
    end.

init_projector(ConsumerId) ->
    State = #{
        instance => binary:encode_hex(crypto:strong_rand_bytes(16)),
        managed => application:get_env(imboy_journal, projection_authority) =/= undefined,
        consumer_id => ConsumerId,
        callback => env(projector_callback, undefined),
        batch_size => env(projector_batch_size, ?DEFAULT_BATCH_SIZE),
        poll_ms => env(projector_poll_interval_ms, ?DEFAULT_POLL_MS),
        timeout_ms => timeout_ms(),
        running => false,
        last_error => undefined,
        projected_batches => 0,
        consecutive_failures => 0,
        retry_delay_ms => env(projector_poll_interval_ms, ?DEFAULT_POLL_MS),
        max_partitions_per_poll => env(projector_max_partitions_per_poll, 8),
        partition_cursor => undefined,
        partition_retries => #{},
        %% O-1（M06J 合同 §7）：身份必须与**运行中的 journal** required_consumers
        %% 精确一致——首轮 poll 时经 overview() 探针验证；cluster 模式下 journal
        %% 可能尚未就绪（member_not_ready），此时延迟重试而非失败。
        ownership_verified => false,
        %% 错误动作表（M06J §1/§3）：sequence_reclaimed / 损坏三兄弟 / checkpoint
        %% unknown_consumer·invalid_checkpoint 为 fatal —— fail-closed 停消费
        %% （进程保留以便 status 观测与告警，绝不当作空页继续推进）。
        halted => false,
        halted_reason => undefined
    },
    self() ! poll,
    Projector = self(),
    _ = spawn(fun() -> recipient_wakeup_loop(erlang:monitor(process, Projector)) end),
    _ = spawn(fun() ->
        channel_removal_relay_loop(
            erlang:monitor(process, Projector),
            maps:get(consumer_id, State),
            #{partition => undefined, positions => #{}}
        )
    end),
    {ok, State}.

handle_call(status, _From, State) ->
    Owned = maps:get(callback, State, undefined) =:= msg_journal_c2c_projector_callback,
    {reply,
        (maps:without([callback, previous_watermarks, idle_poll], State))#{
            callback_is_owned => Owned
        },
        State};
handle_call({run_partition, Partition}, _From, State0) ->
    case maps:get(halted, State0, false) of
        true ->
            %% fail-closed halt 生效期：诊断钩子同样短路（M06J 错误动作表）
            Reason = maps:get(halted_reason, State0, undefined),
            {reply, {error, {projection_halted, Reason}}, State0};
        false ->
            run_partition_call(Partition, State0)
    end;
handle_call(_Request, _From, State) ->
    {reply, {error, unsupported_call}, State}.

run_partition_call(Partition, State0) ->
    case ensure_ownership(State0) of
        {ok, State} ->
            {Result, NewState} = project_partition(Partition, State),
            {reply, Result, NewState};
        {{halt, Reason}, State} ->
            Halted = halt_projector(Reason, State),
            {reply, {error, {projection_halted, Reason}}, Halted};
        {defer, State} ->
            {reply, {error, ownership_probe_deferred}, State}
    end.

%% Only shorten a normal idle wait. A burst shares one wakeup. Discovery
%% backoff has no idle timer and partition retries retain their deadlines.
handle_cast(
    {file_committed, Partition, Seq},
    #{
        running := false,
        halted := false,
        consecutive_failures := 0,
        idle_poll := Ref
    } = State
) when
    is_binary(Partition), is_integer(Seq), Seq > 0
->
    High = maps:get(Partition, maps:get(previous_watermarks, State, #{}), unknown),
    case
        (is_integer(High) andalso High >= Seq) orelse
            maps:is_key(Partition, maps:get(partition_retries, State, #{}))
    of
        true -> {noreply, State};
        false -> {noreply, expedite_idle_poll(Ref, State)}
    end;
handle_cast(_Message, State) ->
    {noreply, State}.

expedite_idle_poll(Ref, State) ->
    case erlang:read_timer(Ref) of
        Left when is_integer(Left), Left > 80 ->
            case erlang:cancel_timer(Ref) of
                false ->
                    ok;
                _ ->
                    _ = erlang:send_after(80, self(), poll),
                    ok
            end,
            maps:remove(idle_poll, State);
        _ ->
            State
    end.

handle_info(poll, #{running := false, halted := false} = State0) ->
    case maps:find(idle_poll, State0) of
        {ok, Ref} ->
            _ = erlang:cancel_timer(Ref),
            ok;
        error ->
            ok
    end,
    case ensure_ownership(maps:remove(idle_poll, State0)) of
        {ok, State} ->
            poll_partitions(State);
        {{halt, Reason}, State} ->
            {noreply, halt_projector(Reason, State)};
        {defer, State} ->
            %% journal 未就绪（single 冷启/cluster 引导窗口）：退避重试探针
            {noreply, schedule_discovery_retry(State)}
    end;
handle_info(poll, State) ->
    %% running=true（上一轮未收尾）或 halted=true：halted 不再排程任何轮询
    case maps:get(halted, State, false) of
        true ->
            {noreply, State};
        false ->
            erlang:send_after(maps:get(poll_ms, State), self(), poll),
            {noreply, State}
    end;
handle_info(_Info, State) ->
    {noreply, State}.

%% The hint worker follows the projector lifetime and never waits on its PG
%% transactions. Each iteration completes before scheduling the next one.
recipient_wakeup_loop(Monitor) ->
    receive
        {'DOWN', Monitor, process, _, _} -> ok
    after ?RECIPIENT_WAKE_INTERVAL_MS ->
        try msg_journal_s2c_notice:wake_due_recipients() of
            ok -> ok;
            {error, Reason} -> logger:debug("journal wakeup deferred reason=~p", [Reason])
        catch
            Class:Failure ->
                logger:warning("journal wakeup failed class=~p reason=~p", [Class, Failure])
        end,
        recipient_wakeup_loop(Monitor)
    end.

channel_removal_relay_loop(Monitor, Consumer, State) ->
    receive
        {'DOWN', Monitor, process, _, _} -> ok
    after ?RECIPIENT_WAKE_INTERVAL_MS ->
        Next =
            try
                msg_journal_channel_removal_relay:poll(Consumer, State)
            catch
                Class:_Reason ->
                    logger:warning("Channel removal replay deferred class=~p", [Class]),
                    State
            end,
        channel_removal_relay_loop(Monitor, Consumer, Next)
    end.

poll_partitions(State) ->
    case journal_partitions(State) of
        {ok, Partitions} ->
            State0 = prune_partition_retries(Partitions, State),
            {Selected, NextCursor} = select_partition_batch(
                Partitions,
                maps:get(partition_cursor, State0, undefined),
                maps:get(max_partitions_per_poll, State0),
                maps:get(previous_watermarks, State0, #{})
            ),
            NewState0 = lists:foldl(
                fun({Partition, HighSeq}, AccState) ->
                    %% fail-closed：本批余下分区不再消费（M06J 错误动作表）
                    case maps:get(halted, AccState, false) of
                        true -> AccState;
                        false -> project_partition_if_due(Partition, HighSeq, AccState)
                    end
                end,
                State0#{running => true, previous_watermarks => maps:from_list(Partitions)},
                Selected
            ),
            NewState1 = NewState0#{partition_cursor => NextCursor},
            case maps:get(halted, NewState1, false) of
                true ->
                    %% halted：不再排程任何轮询（进程保留供 status/告警观测）
                    {noreply, NewState1#{running => false}};
                false ->
                    NewState = schedule_partition_poll(NewState1#{running => false}),
                    {noreply, NewState}
            end;
        {error, Reason} ->
            NewState = schedule_discovery_retry(State#{last_error => {list_partitions, Reason}}),
            {noreply, NewState}
    end.

%% O-1：运行时身份探针。已验证 → 直通；journal 不可用 → defer（退避重试）；
%% overview 成功但消费者不在 required_consumers → 配置漂移，fail-closed halt
%% （未注册身份的读取可能撞 sequence_reclaimed，M06J §1）。
ensure_ownership(#{ownership_verified := true} = State) ->
    {ok, State};
ensure_ownership(#{consumer_id := Consumer} = State) ->
    case query_reply(msg_journal_route_ops:overview()) of
        {ok, #{required_consumers := Required}} when is_list(Required) ->
            case lists:member(Consumer, Required) of
                true ->
                    {ok, State#{ownership_verified => true}};
                false ->
                    {{halt, {consumer_not_required_by_journal, Consumer}}, State#{
                        ownership_verified => false
                    }}
            end;
        {ok, Overview} when is_map(Overview) ->
            {{halt, {journal_overview_missing_required_consumers, Overview}}, State#{
                ownership_verified => false
            }};
        _Unavailable ->
            {defer, State}
    end.

halt_projector(Reason, State) ->
    ok = logger:error(
        "[msg_journal_projector] FAIL-CLOSED halt: ~p — consumer stops consuming; "
        "operator intervention required (M06J error-action table)",
        [Reason]
    ),
    State#{
        halted => true,
        halted_reason => Reason,
        last_error => {halted, Reason},
        partition_retries => #{}
    }.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVersion, State, _Extra) ->
    {ok, State}.

run_partition_once(Partition) ->
    gen_server:call(?MODULE, {run_partition, Partition}, call_timeout_ms()).

call_timeout_ms() ->
    timeout_ms() + 1000.

timeout_ms() ->
    env(projector_timeout_ms, ?DEFAULT_TIMEOUT_MS).

%% Fence a subsequent PG read against an already committed WAL receipt.
-spec partition_caught_up(binary()) -> boolean().
partition_caught_up(Partition) ->
    case application:get_env(imboy_journal, projection_authority) of
        undefined ->
            legacy_caught_up(Partition);
        _ ->
            msg_journal_owned_lane:caught_up({
                env(projector_consumer_id, <<"postgres-projector-v1">>), Partition
            })
    end.

legacy_caught_up(Partition) ->
    Consumer = env(projector_consumer_id, <<"postgres-projector-v1">>),
    try
        {ok, Head} = query_reply(msg_journal_route_lease:partition_head(Partition, timeout_ms())),
        {ok, Through} = query_reply(
            msg_journal_route_lease:checkpoint_position(Consumer, Partition)
        ),
        is_integer(Head) andalso Head >= 0 andalso is_integer(Through) andalso Through >= Head andalso
            msg_journal_c2c_projector_callback:check_legacy_prefix(
                Consumer, Partition, Through
            ) =:= ok
    catch
        _:_ -> false
    end.

require_source_checkpoint(Consumer, Partition, Seq) ->
    case query_reply(msg_journal_route_lease:checkpoint_position(Consumer, Partition)) of
        {ok, Last} when is_integer(Last), Last >= Seq -> ok;
        {ok, Last} when is_integer(Last), Last >= 0 ->
            elib_pg:abort({rollback, s2c_source_checkpoint_pending});
        Other ->
            elib_pg:abort({rollback, {s2c_source_checkpoint_unavailable, Other}})
    end.

%% A managed worker never receives the signing key. Read the original WAL
%% event, never a projection body supplied by the coordinator. If P > J the
%% exact PG compare-and-set rejects this attempt before any business effect.
project_owned_once(
    Server,
    {C, P} = K,
    #{
        instance := I,
        epoch := E,
        handoff := H,
        authority := Authority
    } = Auth
) ->
    case msg_journal_decision_relay:progress(Server, K) of
        {ok, {Authority, {active, {I, E, H}, Floor}, J, R, Head}, _} when
            R =< J, Floor =:= J, J < Head
        ->
            case
                normalize_page_result(
                    msg_journal_projection_remote:page(
                        Server, P, J + 1, timeout_ms()
                    )
                )
            of
                {ok, [Event]} ->
                    case validate_event_page(P, J + 1, [Event]) of
                        ok -> msg_journal_c2c_projector_callback:project_owned(C, P, Event, Auth);
                        Error -> Error
                    end;
                _ ->
                    {error, owned_event_unavailable}
            end;
        _ ->
            {error, owned_projection_not_ready}
    end;
project_owned_once(_, _, _) ->
    {error, invalid_projection_authority}.

project_partition(Partition, State) ->
    project_partition(Partition, unknown, State).

project_partition(Partition, _, #{managed := true, consumer_id := C} = State) ->
    case msg_journal_owned_lane:project({C, Partition}) of
        ok -> {ok, State};
        {error, Reason} = Error -> {Error, State#{last_error => {projection, Reason}}}
    end;
project_partition(Partition, HighSeq, State) ->
    Consumer = maps:get(consumer_id, State),
    case query_reply(msg_journal_route_lease:checkpoint_position(Consumer, Partition)) of
        {ok, Position} when is_integer(Position), Position >= 0 ->
            case is_integer(HighSeq) andalso Position >= HighSeq of
                true -> confirm_idle_prefix(Consumer, Partition, Position, State);
                false -> project_from_position(Partition, Position, State)
            end;
        Error ->
            {{error, {checkpoint_position_failed, Error}}, State#{
                last_error => {checkpoint_position, Error}
            }}
    end.

%% A PG restore can roll P behind J even without a new page. Apply this to
%% both the poll watermark shortcut and an explicit empty-page read.
confirm_idle_prefix(Consumer, Partition, Position, State) ->
    case msg_journal_c2c_projector_callback:check_legacy_prefix(Consumer, Partition, Position) of
        ok ->
            {ok, State};
        {error, Reason} ->
            {{error, {projection_failed, Reason}}, State#{last_error => {projection, Reason}}}
    end.

project_validated_page(Callback, Consumer, Partition, Events, State) ->
    Timeout = maps:get(timeout_ms, State),
    case project_and_confirm(Callback, Consumer, Partition, Events) of
        ok ->
            LastSeq = maps:get(partition_seq, lists:last(Events)),
            case msg_journal_route_lease:checkpoint(Consumer, Partition, LastSeq, Timeout) of
                {ok, {ok, checkpointed, LastSeq}, _Leader} ->
                    %% Retry/error state is cleared by clear_partition_retry/2
                    %% for this partition only; keep other partitions' errors visible.
                    {ok, State#{projected_batches => maps:get(projected_batches, State) + 1}};
                {ok, {error, owner_required}, _Leader} ->
                    %% The registration barrier can race the post-commit read.
                    {{error, projection_owner_required}, State#{
                        last_error => {journal_checkpoint, owner_required}
                    }};
                %% O-7：{timeout,_} = unknown-outcome，等值幂等重试——重试轮以
                %% checkpoint_position 复核实际提交值，读取游标不前跳。
                {timeout, _} = TimedOut ->
                    {{error, {journal_checkpoint_failed, TimedOut}}, State#{
                        last_error => {journal_checkpoint, TimedOut}
                    }};
                %% 错误动作表（M06J §3）：unknown_consumer=配置漂移、
                %% invalid_checkpoint=游标回归/超前（程序 bug）——fail-closed
                %% 停机告警，不得静默重试；机器回执与已投影 LastSeq 不等=契约违约。
                CheckpointError ->
                    {
                        {error, {projection_halted, {journal_checkpoint_failed, CheckpointError}}},
                        halt_projector({journal_checkpoint_failed, CheckpointError}, State)
                    }
            end;
        {error, Reason} ->
            {{error, {projection_failed, Reason}}, State#{last_error => {projection, Reason}}}
    end.

validate_event_page(Partition, FromSeq, Events) when
    is_binary(Partition), is_integer(FromSeq), FromSeq > 0, is_list(Events), Events =/= []
->
    validate_event_page_items(Partition, FromSeq, Events);
validate_event_page(_Partition, _FromSeq, []) ->
    ok;
validate_event_page(_Partition, _FromSeq, _Events) ->
    {error, invalid_page_arguments}.

validate_event_page_items(_Partition, _ExpectedSeq, []) ->
    ok;
validate_event_page_items(Partition, ExpectedSeq, [Event | Rest]) when is_map(Event) ->
    EventPartition = maps:get(partition_key, Event, undefined),
    EventSeq = maps:get(partition_seq, Event, undefined),
    case EventPartition =:= Partition andalso EventSeq =:= ExpectedSeq of
        true -> validate_event_page_items(Partition, ExpectedSeq + 1, Rest);
        false -> {error, {sequence_or_partition_mismatch, ExpectedSeq, EventPartition, EventSeq}}
    end;
validate_event_page_items(_Partition, ExpectedSeq, [_ | _]) ->
    {error, {invalid_event, ExpectedSeq}}.

project_from_position(Partition, Position, State) ->
    Consumer = maps:get(consumer_id, State),
    Callback = maps:get(callback, State),
    BatchSize = maps:get(batch_size, State),
    Timeout = maps:get(timeout_ms, State),
    FromSeq = Position + 1,
    case read_page(Partition, FromSeq, BatchSize, Timeout) of
        {ok, Events} when is_list(Events), Events =/= [] ->
            case validate_event_page(Partition, FromSeq, Events) of
                ok ->
                    project_validated_page(Callback, Consumer, Partition, Events, State);
                {error, Reason} ->
                    {{error, {invalid_journal_page, Reason}}, State#{
                        last_error => {invalid_journal_page, Reason}
                    }}
            end;
        {ok, []} ->
            confirm_idle_prefix(Consumer, Partition, Position, State);
        {timeout, _} = TimedOut ->
            {{error, TimedOut}, State#{last_error => TimedOut}};
        %% 错误动作表（M06J §1）：page_size_exceeded 可自愈——按 journal
        %% max_read_page_size 钳制后重读（配置收敛，非数据损坏）。
        {error, page_size_exceeded} ->
            Clamped = journal_max_read_page_size(),
            ok = logger:warning(
                "[msg_journal_projector] batch_size ~p exceeded journal page limit; "
                "clamping to ~p",
                [BatchSize, Clamped]
            ),
            project_from_position(Partition, Position, State#{batch_size => Clamped});
        %% required 消费者读到 sequence_reclaimed = 数据已不可补（回收下界越过
        %% 自己的 checkpoint：配置漂移/外部推进）——告警+停机，绝不当作空页。
        %% 损坏三兄弟（sequence_index_gap/metadata_missing/index_error）同理 fail-closed。
        {error, {Fatal, _}} = Error when
            Fatal =:= sequence_reclaimed;
            Fatal =:= sequence_index_gap;
            Fatal =:= sequence_metadata_missing;
            Fatal =:= sequence_index_error
        ->
            {
                {error, {projection_halted, Error}},
                halt_projector({journal_read_failed, Error}, State)
            };
        Error ->
            {{error, {journal_read_failed, Error}}, State#{last_error => {journal_read, Error}}}
    end.

journal_max_read_page_size() ->
    application:get_env(imboy_journal, max_read_page_size, 1000).

read_page(Partition, FromSeq, BatchSize, Timeout) ->
    %% 双保险钳制：init 校验只看 batch_size>0；journal 侧 page_size_exceeded
    %% 才是硬上限（max_read_page_size 默认 1000）。
    Effective = min(BatchSize, journal_max_read_page_size()),
    normalize_page_result(
        msg_journal_route_ops:read_partition_page(Partition, FromSeq, Effective, Timeout)
    ).

normalize_page_result({ok, {ok, Events}, _ServerId}) when is_list(Events) ->
    {ok, Events};
normalize_page_result({ok, {error, _} = Error, _ServerId}) ->
    Error;
normalize_page_result({ok, Events, _ServerId}) when is_list(Events) ->
    {ok, Events};
normalize_page_result({timeout, _} = TimeoutResult) ->
    TimeoutResult;
normalize_page_result({error, _} = Error) ->
    Error;
normalize_page_result(Other) ->
    {error, {unexpected_journal_page_result, Other}}.

%% v62 has no trusted authorization at Ra apply. Do not dispatch registered
%% partitions through the legacy callback, even if PG currently reports ACTIVE.
%% Preflight protects the business leg. The second read checks the committed
%% prefix independently before the legacy checkpoint is submitted.
project_and_confirm(Callback, C, P, Events) ->
    Before = maps:get(partition_seq, hd(Events)) - 1,
    Through = maps:get(partition_seq, lists:last(Events)),
    maybe
        ok ?= msg_journal_c2c_projector_callback:check_legacy_prefix(C, P, Before),
        ok ?= apply_projection(Callback, C, P, Events),
        msg_journal_c2c_projector_callback:check_legacy_prefix(C, P, Through)
    end.

apply_projection(Callback, Consumer, Partition, Events) when is_atom(Callback) ->
    try Callback:project_batch(Consumer, Partition, Events) of
        ok -> ok;
        {error, _} = Error -> Error;
        Other -> {error, {invalid_projector_callback_result, Other}}
    catch
        Class:Reason:Stack ->
            {error, {projector_callback_crash, Class, Reason, Stack}}
    end;
apply_projection(_Callback, _Consumer, _Partition, _Events) ->
    {error, projector_callback_not_configured}.

journal_partitions(_State) ->
    case query_reply(msg_journal_route_ops:list_partitions()) of
        {ok, Partitions} when is_list(Partitions) ->
            partition_watermarks(c2c_domain_partitions(Partitions), []);
        Error ->
            {error, Error}
    end.

%% F-M09-02（2026-12-06 M09 演练发现）：C2C projector 的消费域=cutover
%% 分区（`c2c:` 前缀）+ 设备 ACK 分区（`devack:` 前缀，M08/C-04 方案A §5 扩域）。
%% Journal 是共享 Ra 系统，探针/工具分区（非 C2C/设备 ACK 事件）
%% 不属于本消费者域——按域跳过并逐分区 WARN 留痕（绝不静默吞掉），而域内
%% 事件损坏仍走既有 fail-closed halt 语义。此前全域轮询会让任何非 C2C 分区
%% 永久停机 projector（实证：m09-smoke-partition → invalid_c2c_event_payload）。
%% devack 分区由回调按 event_type 分型路由，decode 失败 WARN+skip，
%% 不得 halt 消息投影（分型隔离，见 msg_journal_c2c_projector_callback）。
%% PG30-ACTIONS-24H（freeze v1）：`act:` 前缀（C2C 已读/操作确认动作事件，
%% message.c2c.action.v1）同样纳入消费域，由 msg_journal_c2c_action_projection
%% 分型投影——decode 失败 WARN+skip，不 halt 消息投影。
c2c_domain_partitions(Partitions) ->
    lists:filter(fun keep_c2c_partition/1, Partitions).

keep_c2c_partition({Partition, _HighSeq}) when is_binary(Partition) ->
    keep_c2c_partition(Partition);
keep_c2c_partition(Partition) when is_binary(Partition) ->
    case Partition of
        <<"c2c:", _/binary>> ->
            true;
        <<"c2g:", _/binary>> ->
            true;
        <<"c2gctl:", _/binary>> ->
            true;
        <<"c2gact:", _/binary>> ->
            true;
        <<"c2gack:", _/binary>> ->
            true;
        <<"csack:", _/binary>> ->
            true;
        <<"c2cack:", _/binary>> ->
            true;
        <<"s2cack:", _/binary>> ->
            true;
        <<"s2cnotice:", _/binary>> ->
            true;
        <<"fenced:", _/binary>> ->
            true;
        <<"devack:", _/binary>> ->
            true;
        %% PG30-S2C-DELETE：`s2cdel:{source}` 承载受控删除意图
        %% （message.s2c.delete.v1）。投影器把已提交的删除落到业务行，
        %% 未提交的意图对它不可见。
        <<"s2cdel:", _/binary>> ->
            true;
        %% PG30-ACTIONS-24H（freeze v1 §6）：动作事件域——`act:{uid}:{peer}`
        %% 分区承载 read/ack/revoke/edit 动作事件（message.c2c.action.v1）。
        %% 各轨道分支同位追加同一子句，主控合并取并集；事件按 action 分派到
        %% 各轨投影回调（见 msg_journal_c2c_projector_callback 的 act: 路由）。
        <<"c2cmut:", _/binary>> ->
            true;
        <<"act:", _/binary>> ->
            true;
        _ ->
            ok = logger:warning(
                "[msg_journal_projector] skip non-c2c partition ~ts (outside c2c domain)",
                [Partition]
            ),
            false
    end;
keep_c2c_partition(Invalid) ->
    %% 异形条目交给 partition_watermarks 的既有 fail-closed 校验
    ok = logger:warning(
        "[msg_journal_projector] malformed partition entry ~p passthrough",
        [Invalid]
    ),
    true.

%% Ra leader queries attach the index/term of the responding state. Some
%% Journal adapters return the value directly, with or without a server id.
query_reply({ok, {{Index, Term}, Value}, _ServerId}) when is_integer(Index), is_integer(Term) ->
    {ok, Value};
query_reply({ok, Value, _ServerId}) ->
    {ok, Value};
query_reply(Result) ->
    Result.

partition_watermarks([], Acc) ->
    {ok, lists:reverse(Acc)};
partition_watermarks([{Partition, HighSeq} = Entry | Rest], Acc) when
    is_binary(Partition), is_integer(HighSeq), HighSeq >= 0
->
    partition_watermarks(Rest, [Entry | Acc]);
partition_watermarks([Partition | Rest], Acc) when is_binary(Partition) ->
    partition_watermarks(Rest, [{Partition, unknown} | Acc]);
partition_watermarks([Invalid | _], _) ->
    {error, {invalid_partition_entry, Invalid}}.

validate_journal_contract(ConsumerId) when is_binary(ConsumerId), byte_size(ConsumerId) > 0 ->
    RequiredConsumers = application:get_env(
        imboy_journal, required_consumers, [<<"postgres-projector-v1">>]
    ),
    case lists:member(ConsumerId, RequiredConsumers) of
        true -> ok;
        false -> {error, {projector_not_required_consumer, ConsumerId}}
    end;
validate_journal_contract(_ConsumerId) ->
    {error, invalid_projector_consumer_id}.

project_partition_if_due(Partition, HighSeq, State) ->
    Retries = maps:get(partition_retries, State, #{}),
    Now = erlang:monotonic_time(millisecond),
    case partition_retry_due(Partition, Retries, Now) of
        false ->
            State;
        true ->
            case project_partition(Partition, HighSeq, State) of
                {ok, NextState} ->
                    clear_partition_retry(Partition, NextState);
                {{error, Reason}, NextState} ->
                    case maps:get(halted, NextState, false) of
                        true ->
                            %% fail-closed halt：halt 语义不被 per-partition
                            %% retry 状态覆盖（last_error 保持 {halted, _}）
                            NextState;
                        false ->
                            record_partition_retry(Partition, Reason, NextState)
                    end
            end
    end.

%% Process a bounded rotating window of partitions per poll. This keeps
%% one slow PG partition from monopolizing the single Projector process for
%% an unbounded number of sequential timeouts, while ensuring later partitions
%% are eventually visited. Per-partition ordering remains serial.
-spec select_partition_batch([{binary(), term()}], binary() | undefined, pos_integer()) ->
    {[{binary(), term()}], binary() | undefined}.
select_partition_batch([], _Cursor, _Limit) ->
    {[], undefined};
select_partition_batch(Partitions, Cursor, Limit) when
    is_list(Partitions), is_integer(Limit), Limit > 0
->
    Rotated = rotate_after_cursor(Partitions, Cursor),
    Selected = lists:sublist(Rotated, Limit),
    NextCursor =
        case Selected of
            [] -> Cursor;
            _ -> element(1, lists:last(Selected))
        end,
    {Selected, NextCursor}.

%% Reserve at most the last slot for a newly advanced partition. Keep
%% the cursor on the regular prefix so the displaced partition goes first
%% next time. Watermarks are scheduling hints only, never checkpoints.
select_partition_batch(Partitions, Cursor, Limit, Previous) when
    Limit > 1, map_size(Previous) > 0, length(Partitions) > Limit
->
    Rotated = rotate_after_cursor(Partitions, Cursor),
    {Prefix, [Last | Tail]} = lists:split(Limit - 1, Rotated),
    case
        lists:search(
            fun({Key, High}) ->
                is_integer(High) andalso High > maps:get(Key, Previous, 0)
            end,
            [Last | Tail]
        )
    of
        {value, Active} when Active =/= Last ->
            {Prefix ++ [Active], element(1, lists:last(Prefix))};
        _ ->
            {Prefix ++ [Last], element(1, Last)}
    end;
select_partition_batch(Partitions, Cursor, Limit, _Previous) ->
    select_partition_batch(Partitions, Cursor, Limit).

rotate_after_cursor(Partitions, undefined) ->
    Partitions;
rotate_after_cursor(Partitions, Cursor) ->
    case lists:splitwith(fun({Partition, _}) -> Partition =/= Cursor end, Partitions) of
        {_Before, []} -> Partitions;
        {Before, [Current | After]} -> After ++ Before ++ [Current]
    end.

%% Per-partition retry state prevents a single unavailable/slow partition
%% from applying a global backoff to healthy partitions.
-spec partition_retry(binary(), map(), pos_integer(), pos_integer()) -> {map(), pos_integer()}.
partition_retry(Partition, Retries, Base, MaxDelay) when
    is_binary(Partition), is_map(Retries)
->
    Previous = maps:get(Partition, Retries, #{}),
    PreviousFailures = maps:get(failures, Previous, 0),
    {Failures, Delay} = retry_delay(Base, MaxDelay, PreviousFailures),
    %% Retry deadlines are process-local monotonic timestamps. Keep them in
    %% memory only; never persist or compare them across VM restarts.
    RetryAt = erlang:monotonic_time(millisecond) + Delay,
    {maps:put(Partition, #{failures => Failures, retry_after_ms => RetryAt}, Retries), Delay}.

-spec partition_retry_due(binary(), map(), integer()) -> boolean().
partition_retry_due(Partition, Retries, NowMs) when
    is_binary(Partition), is_map(Retries), is_integer(NowMs)
->
    case maps:find(Partition, Retries) of
        error -> true;
        {ok, Entry} -> maps:get(retry_after_ms, Entry, 0) =< NowMs
    end.

record_partition_retry(Partition, Reason, State) ->
    Base = maps:get(poll_ms, State),
    MaxDelay = env(projector_max_poll_interval_ms, 30000),
    {Retries, Delay} = partition_retry(
        Partition, maps:get(partition_retries, State, #{}), Base, MaxDelay
    ),
    State#{
        partition_retries => Retries,
        last_error => {partition_projection, Partition, Reason},
        retry_delay_ms => Delay
    }.

clear_partition_retry(Partition, State) ->
    Retries = maps:remove(Partition, maps:get(partition_retries, State, #{})),
    State#{
        partition_retries => Retries,
        last_error => retry_error_status(Retries, State)
    }.

prune_partition_retries(Partitions, State) ->
    Active = maps:from_list([{Partition, true} || {Partition, _} <- Partitions]),
    Retries = maps:filter(
        fun(Partition, _Entry) -> maps:is_key(Partition, Active) end,
        maps:get(partition_retries, State, #{})
    ),
    State#{
        partition_retries => Retries,
        last_error => retry_error_status(Retries, State)
    }.

retry_error_status(Retries, State) ->
    case map_size(Retries) of
        0 -> undefined;
        _ -> maps:get(last_error, State, undefined)
    end.

schedule_partition_poll(State) ->
    Base = maps:get(poll_ms, State),
    Now = erlang:monotonic_time(millisecond),
    Pending = [
        max(1, maps:get(retry_after_ms, Entry) - Now)
     || {_Partition, Entry} <- maps:to_list(maps:get(partition_retries, State, #{}))
    ],
    %% Base and each pending retry delay are milliseconds. Folding from Base
    %% is the same minimum for empty and nonempty lists, without requiring
    %% the analyzer to infer that the original Pending is nonempty.
    Delay = lists:foldl(fun erlang:min/2, Base, Pending),
    Ref = erlang:send_after(Delay, self(), poll),
    State#{idle_poll => Ref, consecutive_failures => 0, retry_delay_ms => Delay}.

schedule_discovery_retry(State) ->
    {Failures, Delay} = retry_delay(
        maps:get(poll_ms, State),
        env(projector_max_poll_interval_ms, 30000),
        maps:get(consecutive_failures, State, 0)
    ),
    erlang:send_after(Delay, self(), poll),
    State#{consecutive_failures => Failures, retry_delay_ms => Delay}.

%% Pure, bounded retry policy: deterministic exponential base plus bounded
%% positive jitter. Exported for unit tests so the outage policy is verifiable.
-spec retry_delay(pos_integer(), pos_integer(), non_neg_integer()) ->
    {pos_integer(), pos_integer()}.
retry_delay(Base, MaxDelay, PreviousFailures) when
    is_integer(Base),
    Base > 0,
    is_integer(MaxDelay),
    MaxDelay >= Base,
    is_integer(PreviousFailures),
    PreviousFailures >= 0
->
    Failures = min(PreviousFailures + 1, 16),
    Exponent = min(Failures - 1, 10),
    Backoff = min(MaxDelay, Base * (1 bsl Exponent)),
    Jitter = rand:uniform(max(1, Backoff div 4)),
    {Failures, min(MaxDelay, Backoff + Jitter)}.

validate_config() ->
    Callback = env(projector_callback, undefined),
    BatchSize = env(projector_batch_size, ?DEFAULT_BATCH_SIZE),
    PollMs = env(projector_poll_interval_ms, ?DEFAULT_POLL_MS),
    Timeout = timeout_ms(),
    MaxPollMs = env(projector_max_poll_interval_ms, 30000),
    case
        is_atom(Callback) andalso Callback =/= undefined andalso
            code:ensure_loaded(Callback) =:= {module, Callback} andalso
            erlang:function_exported(Callback, project_batch, 3) andalso
            is_integer(BatchSize) andalso BatchSize > 0 andalso
            is_integer(PollMs) andalso PollMs > 0 andalso
            is_integer(MaxPollMs) andalso MaxPollMs >= PollMs andalso
            is_integer(env(projector_max_partitions_per_poll, 8)) andalso
            env(projector_max_partitions_per_poll, 8) > 0 andalso
            is_integer(Timeout) andalso Timeout > 0
    of
        true -> ok;
        false -> {error, invalid_journal_projector_configuration}
    end.

env(Key, Default) ->
    application:get_env(imboy, Key, Default).
