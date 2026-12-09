-module(msg_burn_logic).
-dialyzer({nowarn_function, [init/1, handle_info/2]}).
%%%===================================================================
%%% @doc 消息自毁定时清理 GenServer
%%%
%%% 功能：
%%% - 定期扫描 msg_c2c / msg_c2g 中 expire_at <= NOW() 的消息
%%% - 批量删除过期消息
%%% - 支持手动触发清理
%%%
%%% 配置 (sys.config):
%%% - {msg_burn_enabled, true}         % 启用自毁功能（默认 true）
%%% - {msg_burn_interval, 60000}       % 扫描间隔，默认 60 秒
%%% - {msg_burn_batch_size, 500}       % 每批删除上限
%%%===================================================================

-behaviour(gen_server).

-include("log.hrl").

%% API
-export([start_link/0]).
-export([cleanup_now/0]).
-export([get_status/0]).
-export([calc_expire_at/2]).
-export([valid_expire_secs/1]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

% 60 秒
-define(DEFAULT_INTERVAL, 60000).
-define(DEFAULT_BATCH_SIZE, 500).
%% 允许的自毁秒数：5s / 30s / 1m / 5m / 1h / 24h
-define(ALLOWED_EXPIRE_SECS, [5, 30, 60, 300, 3600, 86400]).

-record(state, {
    interval :: pos_integer(),
    batch_size :: non_neg_integer(),
    last_cleanup :: erlang:timestamp() | undefined,
    total_cleaned :: non_neg_integer(),
    last_attempt = undefined :: erlang:timestamp() | undefined,
    last_cleanup_result = undefined :: map() | undefined
}).

%%%===================================================================
%%% API Functions
%%%===================================================================

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

%% @doc 手动触发清理
-spec cleanup_now() -> {ok, non_neg_integer()} | {error, term()}.
cleanup_now() ->
    gen_server:call(?MODULE, cleanup_now, 30000).

%% @doc 获取清理状态
-spec get_status() -> map().
get_status() ->
    gen_server:call(?MODULE, get_status).

%% @doc R05-A 可信接受时间的自毁期限计算。纯时间转换委托给共享 helper，
%% 使 Repo 投影层不依赖 Logic 层。
-spec calc_expire_at(binary(), integer() | undefined) -> binary() | null.
calc_expire_at(AcceptedAt, ExpireSecs) ->
    msg_burn_expiry:calc_expire_at(AcceptedAt, ExpireSecs).

%% @doc 验证 expire_secs 是否在允许范围内
-spec valid_expire_secs(integer() | undefined) -> boolean().
valid_expire_secs(undefined) ->
    true;
valid_expire_secs(0) ->
    true;
valid_expire_secs(Secs) when is_integer(Secs) ->
    lists:member(Secs, ?ALLOWED_EXPIRE_SECS);
valid_expire_secs(_) ->
    false.

%%%===================================================================
%%% gen_server callbacks
%%%===================================================================

init([]) ->
    Enabled = application:get_env(imboy, msg_burn_enabled, true),
    case Enabled of
        true ->
            Interval = application:get_env(imboy, msg_burn_interval, ?DEFAULT_INTERVAL),
            BatchSize = application:get_env(imboy, msg_burn_batch_size, ?DEFAULT_BATCH_SIZE),
            State = #state{
                interval = Interval,
                batch_size = BatchSize,
                last_cleanup = undefined,
                total_cleaned = 0
            },
            %% 首次延迟 30 秒执行
            erlang:send_after(30000, self(), do_cleanup),
            ok = ?INFO_LOG([
                msg_burn_logic, started, #{interval => Interval, batch_size => BatchSize}
            ]),
            {ok, State};
        false ->
            ok = ?INFO_LOG([msg_burn_logic, disabled]),
            {ok, #state{interval = 0, batch_size = 0, last_cleanup = undefined, total_cleaned = 0}}
    end.

handle_call(cleanup_now, _From, State) ->
    {Result, NewState} = do_cleanup_internal(State),
    {reply, Result, NewState};
handle_call(get_status, _From, State) ->
    Status = #{
        interval => State#state.interval,
        batch_size => State#state.batch_size,
        last_cleanup => State#state.last_cleanup,
        total_cleaned => State#state.total_cleaned,
        last_attempt => State#state.last_attempt,
        last_cleanup_result => State#state.last_cleanup_result
    },
    {reply, Status, State};
handle_call(_Request, _From, State) ->
    {reply, ok, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(do_cleanup, #state{interval = 0} = State) ->
    %% 功能关闭，不执行
    {noreply, State};
handle_info(do_cleanup, State) ->
    {_Result, NewState} = do_cleanup_internal(State),
    erlang:send_after(State#state.interval, self(), do_cleanup),
    {noreply, NewState};
handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, {state, Interval, BatchSize, LastCleanup, TotalCleaned}, _Extra) ->
    {ok, #state{
        interval = Interval,
        batch_size = BatchSize,
        last_cleanup = LastCleanup,
        total_cleaned = TotalCleaned
    }};
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%%===================================================================
%%% Internal Functions
%%%===================================================================

do_cleanup_internal(State) ->
    BatchSize = State#state.batch_size,
    Now = elib_dt:now(),
    {C2CCount, C2CResult} = cleanup_channel(c2c, fun msg_c2c_ds:delete_expired/2, Now, BatchSize),
    {C2GCount, C2GResult} = cleanup_channel(c2g, fun msg_c2g_ds:delete_expired/2, Now, BatchSize),
    Total = C2CCount + C2GCount,
    Attempt = erlang:timestamp(),
    Outcome =
        case {C2CResult, C2GResult} of
            {#{status := ok}, #{status := ok}} -> ok;
            {#{status := failed}, #{status := failed}} -> failed;
            _ -> partial
        end,
    Report = #{status => Outcome, c2c => C2CResult, c2g => C2GResult},
    case Total > 0 of
        true ->
            ok = ?INFO_LOG([msg_burn_cleanup, #{c2c => C2CCount, c2g => C2GCount, total => Total}]);
        false ->
            ok
    end,
    NewState = State#state{
        last_attempt = Attempt,
        last_cleanup_result = Report,
        total_cleaned = State#state.total_cleaned + Total
    },
    case Outcome of
        ok -> {{ok, Total}, NewState#state{last_cleanup = Attempt}};
        _ -> {{error, Report}, NewState}
    end.

cleanup_channel(Channel, DeleteExpired, Now, BatchSize) ->
    try DeleteExpired(Now, BatchSize) of
        Count when is_integer(Count), Count >= 0 ->
            {Count, #{status => ok, cleaned => Count}};
        {error, _Reason} ->
            cleanup_failed(Channel, storage_error);
        _ ->
            cleanup_failed(Channel, invalid_result)
    catch
        Class:_Reason ->
            cleanup_failed(Channel, Class)
    end.

cleanup_failed(Channel, Category) ->
    ok = ?ERROR_LOG([msg_burn_cleanup_error, Channel, Category]),
    {0, #{status => failed}}.
