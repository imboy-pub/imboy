-module(enterprise_announcement_push_worker).

-moduledoc "组织公告离线触达：提交后持久队列、授权复查与独立投递状态。".

-behaviour(gen_server).

-export([start_link/0, run_once/0]).
-export([init/1, handle_info/2, handle_call/3, handle_cast/2]).

-define(REPO, enterprise_announcement_delivery_state_repo).
-define(TICK_MS, 5000).
-define(MAX_BATCH, 32).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

init([]) ->
    schedule(),
    {ok, #{}}.

handle_info(tick, State) ->
    try run_once() of
        ok -> ok;
        {error, _} -> report_tick_failure(storage)
    catch
        Class:_ -> report_tick_failure(Class)
    end,
    schedule(),
    {noreply, State};
handle_info(_, State) ->
    {noreply, State}.

handle_call(_, _, State) ->
    {reply, {error, unsupported}, State}.

handle_cast(_, State) ->
    {noreply, State}.

report_tick_failure(Class) ->
    logger:warning("organization announcement push worker tick failed", #{
        failure_class => Class
    }).

schedule() ->
    erlang:send_after(?TICK_MS, self(), tick).

-spec run_once() -> ok | {error, term()}.
run_once() ->
    case elib_pg:with_tx(fun ?REPO:expire_tx/1) of
        ok -> dispatch(?MAX_BATCH);
        {error, _} = Error -> Error
    end.

dispatch(0) ->
    ok;
dispatch(Budget) ->
    case elib_pg:with_tx(fun ?REPO:claim_next_tx/1) of
        {ok, none} ->
            ok;
        {ok, Row} ->
            case deliver(Row) of
                ok -> dispatch(Budget - 1);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

deliver(#{<<"organization_id">> := Org, <<"message_id">> := Id, <<"user_id">> := User}) ->
    Guard = fun() -> allowed(Org, Id, User) end,
    Result =
        try
            push_notification_logic:notify_organization_announcement(User, Org, Id, Guard)
        catch
            _:_ -> unknown
        end,
    elib_pg:with_tx(fun(Conn) -> ?REPO:finish_tx(Conn, Id, User, Result) end).

allowed(Org, Id, User) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        case enterprise_organization_announcement_access:authorize_tx(Conn, Org, User) of
            ok -> ?REPO:still_unread_tx(Conn, Id, User);
            {error, not_found} -> false;
            {error, _} = Error -> Error
        end
    end),
    case Result of
        Eligible when is_boolean(Eligible) -> Eligible;
        _ -> error(announcement_push_eligibility_unavailable)
    end.
