-module(msg_journal_projector).
-behaviour(gen_server).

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
         validate_event_page/3]).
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
            ConsumerId = env(consumer_id, <<"postgres-projector-v1">>),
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
                batch_size => env(batch_size, ?DEFAULT_BATCH_SIZE),
                poll_ms => env(poll_interval_ms, ?DEFAULT_POLL_MS),
                timeout_ms => env(timeout_ms, ?DEFAULT_TIMEOUT_MS),
                running => false,
                last_error => undefined,
                projected_batches => 0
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
            NewState = lists:foldl(
                fun(Partition, AccState) ->
                    element(2, project_partition(Partition, AccState))
                end,
                State#{running => true},
                Partitions
            ),
            erlang:send_after(maps:get(poll_ms, NewState), self(), poll),
            {noreply, NewState#{running => false}};
        {error, Reason} ->
            erlang:send_after(maps:get(poll_ms, State), self(), poll),
            {noreply, State#{last_error => {list_partitions, Reason}}}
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
    env(timeout_ms, ?DEFAULT_TIMEOUT_MS) + 1000.

project_partition(Partition, State) ->
    Consumer = maps:get(consumer_id, State),
    Callback = maps:get(callback, State),
    BatchSize = maps:get(batch_size, State),
    Timeout = maps:get(timeout_ms, State),
    case imboy_journal:checkpoint_position(Consumer, Partition) of
        {ok, Position, _ServerId} when is_integer(Position), Position >= 0 ->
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
                {timeout, _} = TimeoutResult ->
                    {{error, TimeoutResult}, State#{last_error => TimeoutResult}};
                Error ->
                    {{error, {journal_read_failed, Error}},
                     State#{last_error => {journal_read, Error}}}
            end;
        {ok, Position} when is_integer(Position), Position >= 0 ->
            project_from_position(Partition, Position, State);
        Error ->
            {{error, {checkpoint_position_failed, Error}},
             State#{last_error => {checkpoint_position, Error}}}
    end.

project_validated_page(Callback, Consumer, Partition, Events, State) ->
                    case apply_projection(Callback, Consumer, Partition, Events) of
                        ok ->
                            LastSeq = maps:get(partition_seq, lists:last(Events)),
                            case imboy_journal:checkpoint(Consumer, Partition, LastSeq, Timeout) of
                                {ok, _Reply, _Leader} ->
                                    {ok, State#{projected_batches => maps:get(projected_batches, State) + 1,
                                                last_error => undefined}};
                                Error ->
                                    {{error, {journal_checkpoint_failed, Error}},
                                     State#{last_error => {journal_checkpoint, Error}}}
                            end;
                        {error, Reason} ->
                            {{error, {projection_failed, Reason}},
                             State#{last_error => {projection, Reason}}}
                    end;
                {ok, []} ->
                    {ok, State};
                {timeout, _} = TimeoutResult ->
                    {{error, TimeoutResult}, State#{last_error => TimeoutResult}};
                Error ->
                    {{error, {journal_read_failed, Error}},
                     State#{last_error => {journal_read, Error}}}
            end;
        {ok, Position} when is_integer(Position), Position >= 0 ->
            project_from_position(Partition, Position, State);
        Error ->
            {{error, {checkpoint_position_failed, Error}},
             State#{last_error => {checkpoint_position, Error}}}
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
    %% Compatibility for Journal API adapters returning the bare checkpoint.
    Consumer = maps:get(consumer_id, State),
    Callback = maps:get(callback, State),
    BatchSize = maps:get(batch_size, State),
    Timeout = maps:get(timeout_ms, State),
    case read_page(Partition, Position + 1, BatchSize, Timeout) of
        {ok, Events} when is_list(Events), Events =/= [] ->
            case apply_projection(Callback, Consumer, Partition, Events) of
                ok ->
                    LastSeq = maps:get(partition_seq, lists:last(Events)),
                    case imboy_journal:checkpoint(Consumer, Partition, LastSeq, Timeout) of
                        {ok, _Reply, _Leader} ->
                            {ok, State#{projected_batches => maps:get(projected_batches, State) + 1,
                                        last_error => undefined}};
                        Error ->
                            {{error, {journal_checkpoint_failed, Error}},
                             State#{last_error => {journal_checkpoint, Error}}}
                    end;
                {error, Reason} ->
                    {{error, {projection_failed, Reason}},
                     State#{last_error => {projection, Reason}}}
            end;
        {ok, []} ->
            {ok, State};
        Error ->
            {{error, {journal_read_failed, Error}}, State#{last_error => Error}}
    end.

read_page(Partition, FromSeq, BatchSize, Timeout) ->
    case imboy_journal:read_partition_page(Partition, FromSeq, BatchSize, Timeout) of
        %% WAL engine: wal_read_command wraps the effect reply in the Ra command result.
        Result -> normalize_page_result(Result)
    end.

normalize_page_result({ok, {ok, Events}, _ServerId}) when is_list(Events) ->
    {ok, Events};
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
    case imboy_journal:list_partitions() of
        {ok, Partitions, _ServerId} when is_list(Partitions) -> {ok, Partitions};
        {ok, Partitions} when is_list(Partitions) -> {ok, Partitions};
        Error -> {error, Error}
    end.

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

validate_config() ->
    Callback = env(projector_callback, undefined),
    BatchSize = env(batch_size, ?DEFAULT_BATCH_SIZE),
    PollMs = env(poll_interval_ms, ?DEFAULT_POLL_MS),
    Timeout = env(timeout_ms, ?DEFAULT_TIMEOUT_MS),
    case is_atom(Callback) andalso Callback =/= undefined andalso
         code:ensure_loaded(Callback) =:= {module, Callback} andalso
         erlang:function_exported(Callback, project_batch, 3) andalso
         is_integer(BatchSize) andalso BatchSize > 0
         andalso is_integer(PollMs) andalso PollMs > 0
         andalso is_integer(Timeout) andalso Timeout > 0 of
        true -> ok;
        false -> {error, invalid_journal_projector_configuration}
    end.

env(Key, Default) ->
    application:get_env(imboy, Key, Default).
