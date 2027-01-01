-module(group_journal_activation).
-moduledoc "Recoverable ordinary-group activation, separated from HTTP request privileges.".
-behaviour(gen_server).

-export([start_link/0, enqueue_tx/2, ensure_ready/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-define(IDLE_MS, 5000).
-define(PAGE_MS, 100).
-define(PAGE_LIMIT, 8).
-define(ACTIVATE_TIMEOUT, 3000).
-define(CALL_TIMEOUT, 10000).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

%% Called only after the initial member transaction has staged all members.
%% Production boot requires a dedicated tenant. Legacy isolated tests with no
%% tenant retain their PG-only setup; their Journal routes still fail closed.
-spec enqueue_tx(pid(), pos_integer()) -> ok.
enqueue_tx(Conn, Group) ->
    case tenant() of
        {ok, Tenant} ->
            ok = msg_journal_c2g_activation_repo:enqueue_tx(Conn, Group, Tenant),
            elib_pg:after_commit(Conn, {group_activation, Group}, fun() ->
                %% The commit action runs after releasing the original
                %% connection. In a healthy deployment wait for role binding
                %% before returning the successful create/save response.
                %% A delayed activation remains durably recoverable; never
                %% turn the already committed creation into a false failure.
                case ensure_ready(Group) of
                    ok ->
                        ok;
                    {error, _} ->
                        gen_server:cast(?MODULE, {wake, Group}),
                        ok
                end
            end),
            ok;
        unavailable ->
            ok
    end.

%% A public durable operation may ask the internal coordinator to finish an
%% already-registered intent. It cannot create a fence or supply a baseline.
-spec ensure_ready(pos_integer()) -> ok | {error, term()}.
ensure_ready(Group) ->
    try gen_server:call(?MODULE, {ensure, Group}, ?CALL_TIMEOUT) of
        Result -> Result
    catch
        exit:_ -> {error, group_activation_unavailable}
    end.

init([]) ->
    _ = erlang:send_after(?IDLE_MS, self(), recover),
    {ok, 0}.

handle_call({ensure, Group}, _, Cursor) when is_integer(Group), Group > 0 ->
    {reply, activation(Group), Cursor};
handle_call(_, _, Cursor) ->
    {reply, {error, unsupported_call}, Cursor}.

handle_cast({wake, Group}, Cursor) ->
    %% Periodic recovery is the durable fallback if the wake is lost.
    _ = activation(Group),
    {noreply, Cursor};
handle_cast(_, Cursor) ->
    {noreply, Cursor}.

handle_info(recover, Cursor) ->
    {Next, Delay} = recover_page(Cursor),
    _ = erlang:send_after(Delay, self(), recover),
    {noreply, Next};
handle_info(_, Cursor) ->
    {noreply, Cursor}.

recover_page(Cursor) ->
    case tenant() of
        {ok, Tenant} ->
            case msg_journal_c2g_activation_repo:pending_page(Tenant, Cursor, ?PAGE_LIMIT) of
                {ok, []} ->
                    {0, ?IDLE_MS};
                {ok, Groups} ->
                    lists:foreach(fun(Group) -> _ = activate(Group, Tenant) end, Groups),
                    {lists:last(Groups), ?PAGE_MS};
                {error, _} ->
                    {Cursor, ?IDLE_MS}
            end;
        unavailable ->
            {0, ?IDLE_MS}
    end.

activation(Group) ->
    case tenant() of
        {ok, Tenant} -> activate(Group, Tenant);
        unavailable -> {error, group_activation_unavailable}
    end.

activate(Group, Tenant) ->
    case msg_journal_c2g_activation_repo:scope(Group, Tenant) of
        {ok, Scope} ->
            %% A remote peer lacking this complete control path cannot leave a PG fence.
            case supports(Scope) of
                {ok, ok, _} -> activate_supported(Group, Tenant, Scope);
                _ -> {error, group_activation_control_unsupported}
            end;
        {error, _} = Error ->
            Error
    end.

supports(personal) ->
    msg_journal_route_group_write:supports_personal_group_activation(?ACTIVATE_TIMEOUT);
supports(workspace) ->
    msg_journal_route_group_write:supports_workspace_group_activation(?ACTIVATE_TIMEOUT).

activate_supported(Group, Tenant, Scope) ->
    case msg_journal_c2g_activation_repo:prepare(Group, Tenant) of
        {ok, Epoch} ->
            case activate_scope(Scope, Group, Epoch) of
                {ok, _} -> msg_journal_c2g_activation_repo:complete(Group, Tenant);
                {error, _} = Error -> Error
            end;
        {error, group_activation_not_pending} ->
            %% Another coordinator may have completed the intent. A mapping by
            %% itself is not a published workspace authority or moderation roster.
            verify_completed(Group, Tenant, Scope);
        {error, _} = Error ->
            Error
    end.

activate_scope(personal, Group, Epoch) ->
    msg_journal_c2g_cutover_logic:activate_new_personal(Group, Epoch, ?ACTIVATE_TIMEOUT);
activate_scope(workspace, Group, Epoch) ->
    msg_journal_c2g_cutover_logic:activate_new_workspace(Group, Epoch, ?ACTIVATE_TIMEOUT).

verify_completed(Group, Tenant, Scope) ->
    Partition = msg_archive_repo:conv_key(<<"c2g">>, 0, Group),
    case msg_journal_route_lease:partition_cutover(Partition, ?ACTIVATE_TIMEOUT) of
        {ok, {ok, #{tenant := Tenant, cutover_epoch := Epoch}}, _} when Epoch > 0 ->
            verify_scope(Scope, Tenant, Group, Epoch);
        _ ->
            {error, group_activation_not_pending}
    end.

verify_scope(personal, _Tenant, _Group, _Epoch) ->
    ok;
verify_scope(workspace, Tenant, Group, Epoch) ->
    Token =
        <<"workspace-initial:", (integer_to_binary(Group))/binary, ":",
            (integer_to_binary(Epoch))/binary>>,
    case msg_journal_route_group_read:group_parent_departure_ready(
        Tenant, Group, Epoch, Token, ?ACTIVATE_TIMEOUT
    ) of
        {ok, {ok, true}, _} ->
            case msg_journal_route_group_read:parent_group_moderation_roles_ready(
                Tenant, Group, Epoch, workspace, ?ACTIVATE_TIMEOUT
            ) of
                {ok, {ok, true}, _} -> ok;
                _ -> {error, group_activation_not_pending}
            end;
        _ ->
            {error, group_activation_not_pending}
    end.

tenant() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when
            is_binary(Tenant),
            byte_size(Tenant) > 0,
            byte_size(Tenant) =< 128
        ->
            {ok, Tenant};
        _ ->
            unavailable
    end.
