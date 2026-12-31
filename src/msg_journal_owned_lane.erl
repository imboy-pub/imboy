%% Bound to a single local projector incarnation. An external trusted
%% coordinator must finish installation and activation before granting work.
-module(msg_journal_owned_lane).
-behaviour(gen_server).
-export([start_link/0, project/1, caught_up/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, format_status/1]).

%% Boot without contacting PG. Never cache a grant across a handoff.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

project(K) -> request({project, K}).
caught_up(K) ->
    case request({caught_up, K}) of
        true -> true;
        _ -> false
    end.

request(Req) ->
    try
        gen_server:call(?MODULE, Req, msg_journal_projector:timeout_ms())
    catch
        exit:_ -> {error, owned_lane_unavailable}
    end.

init([]) ->
    {ok, Root} = application:get_env(imboy_journal, projection_authority),
    Pid = whereis(msg_journal_projector),
    Ref = monitor(process, Pid),
    %% Cold polls can outlive a supervisor startup timeout.
    Request = gen_server:send_request(Pid, status),
    {ok, {Pid, Ref, {pending, Root, Request, identity}}}.

handle_call({project, {C, _} = K}, {Pid, _}, {Pid, _, {Root, C, Id}} = State) ->
    Reply = project_bound(Root, K, Id),
    {reply, Reply, State};
handle_call({caught_up, {C, _} = K}, _, {_, _, {Root, C, Id}} = State) ->
    Ready = with_grant(Root, K, Id, fun msg_journal_decision_relay:caught_up/3, false),
    {reply, Ready, State};
handle_call(_, _, State) ->
    {reply, {error, not_projector}, State}.

%% A missing provider, timeout or stale capability must never count as a
%% witnessed rejection of a live non-owner. Only a rooted Ra read can do so.
project_bound(Root, K, Id) ->
    try
        {ok, Root} = application:get_env(imboy_journal, projection_authority),
        {ok, S} = msg_journal_projection_remote:server(),
        case msg_journal_decision_relay:progress(S, K) of
            {ok, {Root, {active, {Id, _, _}, _}, _, _, _}, _} ->
                with_grant(Root, K, Id, fun run/3, {error, missing_projection_grant});
            {ok, {Root, {active, {Other, _, _}, _}, _, _, _}, _} when
                is_binary(Other), Other =/= <<>>, Other =/= Id
            ->
                {error, not_projection_owner};
            _ ->
                {error, owned_projection_unconfirmed}
        end
    catch
        _:_ -> {error, owned_projection_unconfirmed}
    end.

%% Only the deployment's trusted local provider may supply a reader and
%% signing capability. A request never selects a provider, key or generation.
with_grant(Root, K, Id, Fun, Failure) ->
    try
        {ok, Root} = application:get_env(imboy_journal, projection_authority),
        {ok, S} = msg_journal_projection_remote:server(),
        {ok, msg_journal_grant_coordinator} = application:get_env(imboy, projection_grant_provider),
        {ok, #{server := S, authority := Root} = Ctx, #{instance := Id, authority := Root} = Auth} =
            msg_journal_grant_coordinator:grant(Root, K, Id),
        Fun(maps:without([writer], Ctx), K, Auth)
    catch
        _:_ -> Failure
    end.

run(#{server := S, authority := Root} = Ctx, K, #{instance := I, epoch := E, handoff := H} = Auth) ->
    try
        {ok, {Root, {active, {I, E, H}, _}, J, _, Head}, _} = msg_journal_decision_relay:progress(
            S, K
        ),
        case msg_journal_decision_relay:step_owned(Ctx, K, Auth) of
            {ok, caught_up} when Head =:= J -> ok;
            {ok, caught_up} ->
                ok = msg_journal_projector:project_owned_once(S, K, Auth),
                {ok, checkpointed, Next} = msg_journal_decision_relay:step_owned(Ctx, K, Auth),
                true = Next =:= J + 1,
                ok;
            {ok, checkpointed, Next} when Next =:= J + 1 -> ok;
            _ ->
                {error, decision_not_confirmed}
        end
    catch
        _:_ -> {error, owned_projection_unconfirmed}
    end.

handle_info({'DOWN', Ref, process, Pid, _}, {Pid, Ref, _} = State) ->
    {stop, normal, State};
handle_info(Msg, {Pid, Ref, {pending, Root, Request, identity}} = State) ->
    case gen_server:check_response(Msg, Request) of
        {reply, #{instance := Id, consumer_id := C, managed := true, callback_is_owned := true}} ->
            {noreply, {Pid, Ref, {Root, C, Id}}};
        no_reply ->
            {noreply, State};
        _ ->
            {stop, invalid_projector, State}
    end;
handle_info(_, State) ->
    {noreply, State}.
handle_cast(_, State) -> {noreply, State}.
format_status(_Status) -> #{}.
