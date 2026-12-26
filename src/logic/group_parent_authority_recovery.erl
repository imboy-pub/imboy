-module(group_parent_authority_recovery).
-moduledoc "Recover committed parent authority snapshots without delaying chat delivery.".
-behaviour(gen_server).

-export([start_link/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-define(IDLE_MS, 5000).
-define(PAGE_MS, 100).
-define(PUBLISH_TIMEOUT_MS, 1000).
-define(ROLE_BACKFILL_IDLE_MS, 30000).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

init([]) ->
    _ = erlang:send_after(?IDLE_MS, self(), recover),
    schedule_role_backfill(?ROLE_BACKFILL_IDLE_MS, 0),
    {ok, {0, 0, 0}}.

handle_info(recover, Cursor) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            recover(Tenant, Cursor);
        _ ->
            schedule(?IDLE_MS, {0, 0, 0})
    end;
handle_info({backfill_parent_roles, Cursor}, State) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            backfill_parent_roles(Cursor);
        _ ->
            schedule_role_backfill(?ROLE_BACKFILL_IDLE_MS, 0)
    end,
    {noreply, State};
handle_info(_, Cursor) ->
    {noreply, Cursor}.

backfill_parent_roles(Cursor) ->
    case group_parent_authority_logic:backfill_parent_roles_page(Cursor) of
        {ok, Next, Failures} ->
            lists:foreach(
                fun({Group, Reason}) ->
                    logger:debug("parent role backfill deferred group=~p reason=~p", [Group, Reason])
                end,
                Failures
            ),
            Delay =
                case Next of
                    0 -> ?ROLE_BACKFILL_IDLE_MS;
                    _ -> ?PAGE_MS
                end,
            schedule_role_backfill(Delay, Next);
        {error, Reason} ->
            logger:debug("parent role backfill unavailable reason=~p", [Reason]),
            schedule_role_backfill(?ROLE_BACKFILL_IDLE_MS, Cursor)
    end.

recover(Tenant, {Cursor, Abandoned, Refresh}) ->
    case group_parent_authority_logic:recover_page(Cursor, ?PUBLISH_TIMEOUT_MS) of
        {ok, Next, Failures} ->
            lists:foreach(
                fun({Group, Reason}) ->
                    logger:debug("group parent authority publish deferred group=~p reason=~p", [
                        Group, Reason
                    ])
                end,
                Failures
            ),
            case Next of
                0 ->
                    ok = group_journal_rejoin_logic:recover_channel_admissions(Tenant),
                    ok = group_journal_rejoin_logic:recover_member_admissions(Tenant),
                    NewRefresh = refresh_workspace(Refresh),
                    Delay =
                        case NewRefresh of
                            0 -> ?IDLE_MS;
                            _ -> ?PAGE_MS
                        end,
                    schedule(Delay, {0, recover_abandoned(Abandoned), NewRefresh});
                _ ->
                    schedule(?PAGE_MS, {Next, Abandoned, Refresh})
            end;
        {error, Reason} ->
            logger:debug("group parent authority recovery deferred reason=~p", [Reason]),
            schedule(?IDLE_MS, {Cursor, Abandoned, Refresh})
    end.

refresh_workspace(Cursor) ->
    case group_parent_authority_logic:refresh_workspace_page(Cursor) of
        {ok, Next, Failures} ->
            lists:foreach(
                fun({Group, Reason}) ->
                    logger:debug("workspace parent refresh deferred group=~p reason=~p", [
                        Group, Reason
                    ])
                end,
                Failures
            ),
            Next;
        {error, Reason} ->
            logger:debug("workspace parent refresh unavailable reason=~p", [Reason]),
            0
    end.

recover_abandoned(Cursor) ->
    case workspace_journal_lifecycle:recover_abandoned_page(Cursor, ?PUBLISH_TIMEOUT_MS) of
        {ok, Next} ->
            Next;
        {deferred, Next, Reason} ->
            logger:debug("workspace lifecycle recovery deferred workspace=~p reason=~p", [
                Next, Reason
            ]),
            Next;
        {error, Reason} ->
            logger:debug("workspace lifecycle recovery unavailable reason=~p", [Reason]),
            Cursor
    end.

schedule(Millis, Cursor) ->
    _ = erlang:send_after(Millis, self(), recover),
    {noreply, Cursor}.

schedule_role_backfill(Delay, Cursor) ->
    _ = erlang:send_after(Delay, self(), {backfill_parent_roles, Cursor}),
    ok.

handle_call(_, _From, Cursor) ->
    {reply, {error, unsupported_call}, Cursor}.

handle_cast(_, Cursor) ->
    {noreply, Cursor}.
