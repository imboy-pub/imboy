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

-export([start_link/0, status/0, run_partition_once/1, call_timeout_ms/0,
         normalize_page_result/1, validate_journal_contract/2,
         validate_event_page/3, retry_delay/3, select_partition_batch/3,
         partition_retry/4, partition_retry_due/3]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-define(DEFAULT_BATCH_SIZE, 100).
-define(DEFAULT_POLL_MS, 1000).
-define(DEFAULT_TIMEOUT_MS, 5000).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

status() ->
    gen_server:call(?MODULE, status).

init([]) ->
    case validate_config() of
        ok ->
            ConsumerId = env(projector_consumer_id, <<"postgres-projector-v1">>),
            case validate_journal_contract(imboy_journal:storage_engine(), ConsumerId) of
                ok -> init_projector(ConsumerId);
                {error, Reason} -> {stop, Reason}
            end;
        {error, Reason} ->
            {stop, Reason}
    end.

init_projector(ConsumerId) ->
    State = #{
                consumer_id => ConsumerId,
                callback => env(projector_callback, undefined),
                batch_size => env(projector_batch_size, ?DEFAULT_BATCH_SIZE),
                poll_ms => env(projector_poll_interval_ms, ?DEFAULT_POLL_MS),
                timeout_ms => env(projector_timeout_ms, ?DEFAULT_TIMEOUT_MS),
                running => false,
                last_error => undefined,
                projected_batches => 0,
                consecutive_failures => 0,
                retry_delay_ms => env(projector_poll_interval_ms, ?DEFAULT_POLL_MS),
                max_partitions_per_poll => env(projector_max_partitions_per_poll, 8),
                partition_cursor => undefined,
                partition_retries => #{}
            },
    self() ! poll,
    {ok, State}.

handle_call(status, _From, State) ->
    {reply, maps:without([callback], State), State};
handle_call({run_partition, Partition}, _From, State) ->
    {Result, NewState} = project_partition(Partition, State),
    {reply, Result, NewState};
handle_call(_Request, _From, State) ->
    {reply, {error, unsupported_call}, State}.

handle_cast(_Message, State) ->
    {noreply, State}.

handle_info(poll, #{running := false} = State) ->
    case journal_partitions(State) of
        {ok, Partitions} ->
            State0 = prune_partition_retries(Partitions, State),
            {Selected, NextCursor} = select_partition_batch(
                Partitions,
                maps:get(partition_cursor, State0, undefined),
                maps:get(max_partitions_per_poll, State0)
            ),
            {NewState0, _Failed} = lists:foldl(
                fun({Partition, HighSeq}, {AccState, HadFailure}) ->
                    case project_partition_if_due(Partition, HighSeq, AccState) of
                        {ok, NextState} ->
                            {NextState, HadFailure};
                        {{error, _Reason}, NextState} ->
                            {NextState, true}
                    end
                end,
                {State0#{running => true}, false},
                Selected
            ),
            NewState1 = NewState0#{partition_cursor => NextCursor},
            NewState = schedule_partition_poll(NewState1#{running => false}),
            {noreply, NewState};
        {error, Reason} ->
            NewState = schedule_next_poll(
                State#{last_error => {list_partitions, Reason}},
                true
            ),
            {noreply, NewState}
    end;
handle_info(poll, State) ->
    erlang:send_after(maps:get(poll_ms, State), self(), poll),
    {noreply, State};
handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVersion, State, _Extra) ->
    {ok, State}.

run_partition_once(Partition) ->
    gen_server:call(?MODULE, {run_partition, Partition}, call_timeout_ms()).

call_timeout_ms() ->
    env(projector_timeout_ms, ?DEFAULT_TIMEOUT_MS) + 1000.

project_partition(Partition, State) ->
    project_partition(Partition, unknown, State).

project_partition(Partition, HighSeq, State) ->
    Consumer = maps:get(consumer_id, State),
    case query_reply(imboy_journal:checkpoint_position(Consumer, Partition)) of
        {ok, Position} when is_integer(Position), Position >= 0 ->
            case is_integer(HighSeq) andalso Position >= HighSeq of
                true -> {ok, State};
                false -> project_from_position(Partition, Position, State)
            end;
        Error ->
            {{error, {checkpoint_position_failed, Error}},
             State#{last_error => {checkpoint_position, Error}}}
    end.

project_validated_page(Callback, Consumer, Partition, Events, State) ->
    Timeout = maps:get(timeout_ms, State),
    case apply_projection(Callback, Consumer, Partition, Events) of
        ok ->
            LastSeq = maps:get(partition_seq, lists:last(Events)),
            case imboy_journal:checkpoint(Consumer, Partition, LastSeq, Timeout) of
                {ok, {ok, checkpointed, LastSeq}, _Leader} ->
                    %% Retry/error state is cleared by clear_partition_retry/2
                    %% for this partition only; keep other partitions' errors visible.
                    {ok, State#{projected_batches => maps:get(projected_batches, State) + 1}};
                Error ->
                    {{error, {journal_checkpoint_failed, Error}},
                     State#{last_error => {journal_checkpoint, Error}}}
            end;
        {error, Reason} ->
            {{error, {projection_failed, Reason}},
             State#{last_error => {projection, Reason}}}
    end.

validate_event_page(Partition, FromSeq, Events)
    when is_binary(Partition), is_integer(FromSeq), FromSeq > 0, is_list(Events), Events =/= [] ->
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
                ok -> project_validated_page(Callback, Consumer, Partition, Events, State);
                {error, Reason} ->
                    {{error, {invalid_journal_page, Reason}},
                     State#{last_error => {invalid_journal_page, Reason}}}
            end;
        {ok, []} ->
            {ok, State};
        {timeout, _} = TimedOut ->
            {{error, TimedOut}, State#{last_error => TimedOut}};
        Error ->
            {{error, {journal_read_failed, Error}}, State#{last_error => {journal_read, Error}}}
    end.

read_page(Partition, FromSeq, BatchSize, Timeout) ->
    normalize_page_result(imboy_journal:read_partition_page(Partition, FromSeq, BatchSize, Timeout)).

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
    case query_reply(imboy_journal:list_partitions()) of
        {ok, Partitions} when is_list(Partitions) -> partition_watermarks(Partitions, []);
        Error -> {error, Error}
    end.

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
partition_watermarks([{Partition, HighSeq} = Entry | Rest], Acc)
    when is_binary(Partition), is_integer(HighSeq), HighSeq >= 0 ->
    partition_watermarks(Rest, [Entry | Acc]);
partition_watermarks([Partition | Rest], Acc) when is_binary(Partition) ->
    partition_watermarks(Rest, [{Partition, unknown} | Acc]);
partition_watermarks([Invalid | _], _) ->
    {error, {invalid_partition_entry, Invalid}}.

validate_journal_contract(wal, ConsumerId) when is_binary(ConsumerId), byte_size(ConsumerId) > 0 ->
    RequiredConsumers = application:get_env(
        imboy_journal, required_consumers, [<<"postgres-projector-v1">>]
    ),
    case lists:member(ConsumerId, RequiredConsumers) of
        true -> ok;
        false -> {error, {projector_not_required_consumer, ConsumerId}}
    end;
validate_journal_contract(wal, _ConsumerId) ->
    {error, invalid_projector_consumer_id};
validate_journal_contract(legacy, _ConsumerId) ->
    {error, projector_requires_wal_storage_engine};
validate_journal_contract(_Engine, _ConsumerId) ->
    {error, invalid_journal_storage_engine}.

project_partition_if_due(Partition, HighSeq, State) ->
    Retries = maps:get(partition_retries, State, #{}),
    Now = erlang:monotonic_time(millisecond),
    case partition_retry_due(Partition, Retries, Now) of
        false ->
            {ok, State};
        true ->
            case project_partition(Partition, HighSeq, State) of
                {ok, NextState} ->
                    {ok, clear_partition_retry(Partition, NextState)};
                {{error, Reason}, NextState} ->
                    {{error, Reason}, record_partition_retry(Partition, Reason, NextState)}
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
select_partition_batch(Partitions, Cursor, Limit)
    when is_list(Partitions), is_integer(Limit), Limit > 0 ->
    Rotated = rotate_after_cursor(Partitions, Cursor),
    Selected = lists:sublist(Rotated, Limit),
    NextCursor = case Selected of
        [] -> Cursor;
        _ -> element(1, lists:last(Selected))
    end,
    {Selected, NextCursor}.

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
partition_retry(Partition, Retries, Base, MaxDelay)
    when is_binary(Partition), is_map(Retries) ->
    Previous = maps:get(Partition, Retries, #{}),
    PreviousFailures = maps:get(failures, Previous, 0),
    {Failures, Delay} = retry_delay(Base, MaxDelay, PreviousFailures),
    %% Retry deadlines are process-local monotonic timestamps. Keep them in
    %% memory only; never persist or compare them across VM restarts.
    RetryAt = erlang:monotonic_time(millisecond) + Delay,
    {maps:put(Partition, #{failures => Failures, retry_after_ms => RetryAt}, Retries), Delay}.

-spec partition_retry_due(binary(), map(), integer()) -> boolean().
partition_retry_due(Partition, Retries, NowMs)
    when is_binary(Partition), is_map(Retries), is_integer(NowMs) ->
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
    State#{partition_retries => Retries,
           last_error => {partition_projection, Partition, Reason},
           retry_delay_ms => Delay}.

clear_partition_retry(Partition, State) ->
    Retries = maps:remove(Partition, maps:get(partition_retries, State, #{})),
    State#{partition_retries => Retries,
           last_error => retry_error_status(Retries, State)}.

prune_partition_retries(Partitions, State) ->
    Active = maps:from_list([{Partition, true} || {Partition, _} <- Partitions]),
    Retries = maps:filter(
        fun(Partition, _Entry) -> maps:is_key(Partition, Active) end,
        maps:get(partition_retries, State, #{})
    ),
    LastError = case map_size(Retries) of
        0 -> undefined;
        _ -> maps:get(last_error, State, undefined)
    end,
    State#{partition_retries => Retries, last_error => LastError}.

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
    Delay = case Pending of
        [] -> Base;
        _ -> min(Base, lists:min(Pending))
    end,
    erlang:send_after(Delay, self(), poll),
    State#{retry_delay_ms => Delay}.

schedule_next_poll(State, false) ->
    Delay = maps:get(poll_ms, State),
    erlang:send_after(Delay, self(), poll),
    State#{consecutive_failures => 0, retry_delay_ms => Delay};
schedule_next_poll(State, true) ->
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
retry_delay(Base, MaxDelay, PreviousFailures)
    when is_integer(Base), Base > 0, is_integer(MaxDelay), MaxDelay >= Base,
         is_integer(PreviousFailures), PreviousFailures >= 0 ->
    Failures = min(PreviousFailures + 1, 16),
    Exponent = min(Failures - 1, 10),
    Backoff = min(MaxDelay, Base * (1 bsl Exponent)),
    Jitter = rand:uniform(max(1, Backoff div 4)),
    {Failures, min(MaxDelay, Backoff + Jitter)}.

validate_config() ->
    Callback = env(projector_callback, undefined),
    BatchSize = env(projector_batch_size, ?DEFAULT_BATCH_SIZE),
    PollMs = env(projector_poll_interval_ms, ?DEFAULT_POLL_MS),
    Timeout = env(projector_timeout_ms, ?DEFAULT_TIMEOUT_MS),
    MaxPollMs = env(projector_max_poll_interval_ms, 30000),
    case is_atom(Callback) andalso Callback =/= undefined andalso
         code:ensure_loaded(Callback) =:= {module, Callback} andalso
         erlang:function_exported(Callback, project_batch, 3) andalso
         is_integer(BatchSize) andalso BatchSize > 0
         andalso is_integer(PollMs) andalso PollMs > 0
         andalso is_integer(MaxPollMs) andalso MaxPollMs >= PollMs
         andalso is_integer(env(projector_max_partitions_per_poll, 8))
         andalso env(projector_max_partitions_per_poll, 8) > 0
         andalso is_integer(Timeout) andalso Timeout > 0 of
        true -> ok;
        false -> {error, invalid_journal_projector_configuration}
    end.

env(Key, Default) ->
    application:get_env(imboy, Key, Default).
