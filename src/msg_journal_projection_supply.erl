%% Local supervised controller. Deployment provides a signer handle and two
%% dedicated connection factories, never a key or credentials from the wire.
-module(msg_journal_projection_supply).
-behaviour(gen_server).
-export([verify_inventory/4, preflight/0, plan_status/0]).
-export([
    start_link/0, init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, format_status/1
]).

start_link() -> gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

%% Last reconciliation only. Never use this status as write authority.
plan_status() -> gen_server:call(?MODULE, plan_status).

init([]) ->
    {ok, Root} = application:get_env(imboy_journal, projection_authority),
    process_flag(trap_exit, true),
    Pin =
        case application:get_env(imboy, projection_plan) of
            undefined ->
                none;
            {ok, #{file := Path, sha256 := <<_:256>>} = P} when map_size(P) =:= 2 ->
                absolute = filename:pathtype(Path),
                P
        end,
    put(
        plan_status,
        case Pin of
            none -> disabled;
            _ -> waiting
        end
    ),
    {ok, {{Root, Pin}, none}}.

handle_call(plan_status, _, S) ->
    {reply, get(plan_status), S};
handle_call({projection_context, Root, Pid, Instance}, {Caller, _}, {{Root, Pin} = Config, Old}) ->
    Reply =
        try
            Caller = whereis(msg_journal_grant_coordinator),
            Pid = whereis(msg_journal_projector),
            #{instance := Instance} = gen_server:call(Pid, status),
            close_pair(Old),
            {ok, context(Root)}
        catch
            _:_ -> {error, unavailable}
        end,
    case Reply of
        {ok, #{writer := W, reader := R, inventory_hash := Hash}} ->
            Ref = monitor(process, Caller),
            case Pin of
                none -> ok;
                _ -> schedule(Ref, {Pin, Hash}, install, 0)
            end,
            {reply, Reply, {Config, {Ref, W, R}}};
        _ ->
            {reply, Reply, {Config, Old}}
    end;
handle_call(_, _, S) ->
    {reply, {error, unauthorized}, S}.
handle_cast(_, S) -> {noreply, S}.
handle_info(
    {timeout, Timer, {plan, Ref, {Pin, Hash} = Binding, Action}}, {{Root, Pin}, {Ref, _, _}} = State
) ->
    case get(plan_timer) of
        Timer when is_reference(Timer) ->
            case msg_journal_projection_plan:run(Root, {Pin, Hash}, Action) of
                {ok, Delay} ->
                    put(plan_status, {confirmed, Action}),
                    schedule(Ref, Binding, renew, Delay);
                identity_mismatch ->
                    put(plan_status, identity_mismatch);
                unavailable ->
                    put(plan_status, {unconfirmed, Action}),
                    schedule(Ref, Binding, Action, 1000)
            end;
        _ ->
            ok
    end,
    {noreply, State};
handle_info({'DOWN', Ref, process, _, _}, {Root, {Ref, _, _} = Pair}) ->
    close_pair(Pair),
    {noreply, {Root, none}};
handle_info({'EXIT', Pid, _}, {Root, {_, W, R} = Pair}) when Pid =:= W; Pid =:= R ->
    close_pair(Pair),
    {noreply, {Root, none}};
handle_info(_, S) ->
    {noreply, S}.
terminate(_, {_, Pair}) -> close_pair(Pair).
schedule(Ref, Pin, Action, Delay) ->
    put(plan_timer, erlang:start_timer(Delay, self(), {plan, Ref, Pin, Action})).
close_pair(none) ->
    ok;
close_pair({Ref, W, R}) ->
    case get(plan_status) of
        disabled -> ok;
        _ -> put(plan_status, waiting)
    end,
    %% cancel_timer/1 answers false or the remaining milliseconds; neither matters here.
    _ =
        case erase(plan_timer) of
            undefined -> ok;
            T -> erlang:cancel_timer(T)
        end,
    demonitor(Ref, [flush]),
    lists:foreach(
        fun(P) ->
            try
                epgsql:close(P)
            catch
                _:_ -> ok
            end
        end,
        [W, R]
    ).
format_status(_) -> #{}.

%% Never open a PG connection or return a signing capability to the operator.
preflight() ->
    try
        {ok, Root} = application:get_env(imboy_journal, projection_authority),
        {Hash, _, _, _, _} = checked_supply(Root),
        {ok, Hash}
    catch
        _:_ -> {error, unconfirmed_supply}
    end.

checked_supply({_, <<Pub:32/binary>>} = Root) ->
    {ok, Root} = application:get_env(imboy_journal, projection_authority),
    {ok, #{
        member_pins := Pins,
        recovery_keys := Keys,
        inventory_signature := Sig,
        signer := Signer,
        connections := Factory
    }} = application:get_env(imboy, projection_supply),
    {ok, Hash} = verify_inventory(Root, Pins, Keys, Sig),
    Sign =
        case Signer of
            {module, M} when is_atom(M) -> fun M:sign_projection/1;
            F when is_function(F, 1) -> F
        end,
    Connections =
        case Factory of
            {module, N} when is_atom(N) ->
                {module, N} = code:ensure_loaded(N),
                true = erlang:function_exported(N, projection_connections, 0),
                fun N:projection_connections/0;
            G when is_function(G, 0) -> G
        end,
    Challenge = <<"imboy_projection_boot_v1", (crypto:strong_rand_bytes(32))/binary>>,
    true = crypto:verify(eddsa, none, Challenge, Sign(Challenge), [Pub, ed25519]),
    {Hash, Pins, Keys, Sign, Connections}.

context(Root) ->
    {Hash, Pins, Keys, Sign, Connections} = checked_supply(Root),
    {ok, S} = msg_journal_projection_remote:server(),
    Bound = msg_journal_member_receipt:bind(#{
        authority => Root,
        member_pins => Pins,
        recovery_keys => Keys,
        sign => Sign,
        server => S
    }),
    {ok, W, R} = Connections(),
    true = is_pid(W) andalso is_pid(R) andalso W =/= R,
    Bound#{writer => W, reader => R, inventory_hash => Hash}.

%% Offline check uses only approved public material. The root must come from
%% trusted deployment configuration, never from the inventory being checked.
verify_inventory({{D, T, L}, <<Pub:32/binary>>} = Root, Pins, [_ | _] = Keys, <<Sig:64/binary>>) when
    map_size(Pins) =:= 3, is_list(Keys)
->
    try
        true = lists:all(fun(B) -> field(B) andalso byte_size(B) =< 128 end, [D, T, L]),
        3 = length(lists:usort([N || {S, N} <- maps:keys(Pins), is_atom(S), is_atom(N)])),
        4 = length(lists:usort([Pub | [V || <<_:256>> = V <- maps:values(Pins)]])),
        true = length(Keys) =:= length(lists:usort(Keys)),
        true = lists:all(
            fun
                ({C, P}) -> field(C) andalso field(P);
                (_) -> false
            end,
            Keys
        ),
        Bytes = term_to_binary({imboy_inventory_v1, Root, Pins, Keys}, [deterministic]),
        true = crypto:verify(eddsa, none, Bytes, Sig, [Pub, ed25519]),
        {ok, crypto:hash(sha256, Bytes)}
    catch
        error:_ -> {error, invalid_inventory}
    end;
verify_inventory(_, _, _, _) ->
    {error, invalid_inventory}.

field(B) ->
    is_binary(B) andalso byte_size(B) > 0 andalso byte_size(B) =< 256 andalso
        binary:match(B, <<0>>) =:= nomatch.
