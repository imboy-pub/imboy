%% Initial cluster join remains in imboy_cluster:init/0. Retry only configured
%% distribution peers. Cache authority, snapshot and readiness remain independent.
-module(imboy_cluster_reconnect).
-behaviour(gen_server).

-export([child_specs/1, start_link/1]).
-export([init/1, handle_info/2, handle_call/3, handle_cast/2]).

-define(FIRST_MS, 1000).
-define(MAX_MS, 30000).

child_specs(Nodes) ->
    [
        #{id => {?MODULE, Peer}, start => {?MODULE, start_link, [Peer]}, restart => transient}
     || Peer <- peers(Nodes)
    ].

peers(Nodes) when is_list(Nodes) ->
    case
        length(Nodes) =< imboy_cache_policy:peer_max() + 1 andalso
            lists:all(fun valid_node/1, Nodes)
    of
        true -> lists:usort(Nodes) -- [node()];
        false -> []
    end;
peers(_) ->
    [].

valid_node(N) when is_atom(N) ->
    re:run(atom_to_binary(N, utf8), <<"^[^@[:space:][:cntrl:]]+@[^@[:space:][:cntrl:]]+$">>, [
        {capture, none}
    ]) =:= match;
valid_node(_) ->
    false.

start_link(Peer) ->
    gen_server:start_link(?MODULE, Peer, []).

init(Peer) ->
    ok = net_kernel:monitor_nodes(true),
    Idle = {Peer, undefined, ?FIRST_MS},
    case lists:member(Peer, nodes()) of
        true -> {ok, Idle};
        false -> {ok, schedule(Idle)}
    end.

handle_info({nodedown, Peer}, {Peer, undefined, _} = State) ->
    {noreply, schedule(State)};
handle_info({nodeup, Peer}, {Peer, Ref, _}) when is_reference(Ref) ->
    _ = erlang:cancel_timer(Ref),
    {noreply, {Peer, undefined, ?FIRST_MS}};
handle_info({timeout, Ref, retry}, {Peer, Ref, Delay} = State) when is_reference(Ref) ->
    case lists:member(Peer, peers(application:get_env(imboy, cluster_nodes, []))) of
        false ->
            {stop, normal, State};
        true ->
            case lists:member(Peer, nodes()) orelse net_kernel:connect_node(Peer) =:= true of
                true -> {noreply, {Peer, undefined, ?FIRST_MS}};
                false -> {noreply, schedule({Peer, undefined, Delay})}
            end
    end;
handle_info(_, State) ->
    {noreply, State}.

schedule({Peer, undefined, Delay}) ->
    Ref = erlang:start_timer(Delay, self(), retry),
    {Peer, Ref, min(Delay * 2, ?MAX_MS)}.

handle_call(_, _, State) ->
    {reply, {error, unsupported}, State}.

handle_cast(_, State) ->
    {noreply, State}.
