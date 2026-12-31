%% Trusted deployment controller only. The controller escrows each plan
%% before installation. This process caches no authority across restarts.
-module(msg_journal_grant_coordinator).
-behaviour(gen_server).
-export([start_link/0, install/4, grant/3, renew/3]).
-export([init/1, handle_call/3, handle_info/2, handle_cast/2, format_status/1]).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, bootstrap, []).

%% A timeout leaves the outcome unknown. Reconcile using the exact same
%% escrowed plan. Never manufacture another identity on lost replies.
install({C, _} = K, Previous, #{instance := I} = Next, TTL) ->
    %% Resolve status in the controller process. The coordinator must remain
    %% free to answer a concurrent grant request from this very projector.
    try
        Pid = whereis(msg_journal_projector),
        case gen_server:call(Pid, status) of
            #{
                managed := true,
                callback_is_owned := true,
                halted := false,
                instance := I,
                consumer_id := C
            } ->
                Plan = Next#{projector_pid => Pid},
                gen_server:call(?MODULE, {install, K, Previous, Plan, TTL}, 60000);
            _ ->
                {error, projector_identity_mismatch}
        end
    catch
        exit:_ -> {error, installation_unknown}
    end;
install(_, _, _, _) ->
    {error, invalid_installation}.

%% The installing controller must present the exact escrowed plan. A
%% delayed timer must never renew whatever generation now occupies K.
renew(K, Auth, TTL) when is_integer(TTL), TTL > 0, TTL =< 3600000 ->
    gen_server:call(?MODULE, {renew, K, Auth, TTL}, 60000);
renew(_, _, _) ->
    {error, invalid_renewal}.

grant(Root, K, Instance) ->
    gen_server:call(?MODULE, {grant, Root, K, Instance}).

%% Only a preconfigured local controller may supply connections and the
%% signing operation. Never put a capability in child specs or crash reports.
init(bootstrap) ->
    try
        {ok, ?MODULE} = application:get_env(imboy, projection_grant_provider),
        {ok, Name} = application:get_env(imboy, projection_controller),
        Parent = whereis(Name),
        true = is_pid(Parent) andalso Parent =/= self(),
        {ok, {_, <<Pub:32/binary>>} = Root} = application:get_env(
            imboy_journal, projection_authority
        ),
        {ok, Server} = msg_journal_projection_remote:server(),
        Pid = whereis(msg_journal_projector),
        #{managed := true, callback_is_owned := true, halted := false, instance := I} =
            gen_server:call(Pid, status),
        {ok, #{authority := Root, server := Server, writer := W, reader := R, sign := Sign} = Ctx} =
            gen_server:call(Parent, {projection_context, Root, Pid, I}, 5000),
        true = W =/= R andalso is_pid(W) andalso is_pid(R),
        ok = check_roles(W, R),
        Challenge = <<"imboy_projection_boot_v1", (crypto:strong_rand_bytes(32))/binary>>,
        true = crypto:verify(eddsa, none, Challenge, Sign(Challenge), [Pub, ed25519]),
        [monitor(process, P) || P <- [Parent, Pid, W, R]],
        Bound = msg_journal_member_receipt:bind(Ctx),
        case Bound of
            #{member_pins := _} -> schedule_recovery(0, 250);
            _ -> ok
        end,
        {ok, {Parent, Bound, #{}}}
    catch
        _:_ -> {stop, projection_bootstrap_unconfirmed}
    end.

check_roles(W, R) ->
    Sql =
        "SELECT current_user::text, current_setting('transaction_read_only'), "
        "current_setting('track_commit_timestamp'), pg_is_in_recovery(), current_database()::text,"
        " inet_server_addr()::text, inet_server_port(), pg_postmaster_start_time()::text,"
        " has_table_privilege(current_user,'public.msg_journal_projector_checkpoint','UPDATE')",
    {ok, _, [
        {<<"imboy_journal_decision_coordinator">>, <<"off">>, <<"on">>, false, Db, Host, Port,
            Started, false}
    ]} =
        epgsql:equery(W, Sql, []),
    {ok, _, [
        {<<"imboy_journal_decision_reader">>, <<"on">>, <<"on">>, false, Db, Host, Port, Started,
            false}
    ]} =
        epgsql:equery(R, Sql, []),
    ok.

handle_call({witness_step, K, Auth}, {Caller, _}, {_, #{member_pins := _} = Ctx, Grants} = State) ->
    Result =
        case
            {whereis(msg_journal_owned_lane), whereis(msg_journal_projector), maps:find(K, Grants)}
        of
            {Caller, Pid, {ok, #{projector_pid := Pid} = Auth}} when is_pid(Pid) ->
                msg_journal_decision_relay:step_owned(Ctx, K, Auth);
            _ ->
                {error, unauthorized}
        end,
    {reply, Result, State};
handle_call({renew, K, Auth, TTL}, {Parent, _}, {Parent, Ctx, Grants} = State) ->
    Pid = whereis(msg_journal_projector),
    Reply =
        case maps:find(K, Grants) of
            {ok, #{projector_pid := Pid} = Current} when is_pid(Pid) ->
                case maps:remove(projector_pid, Current) =:= Auth of
                    true -> msg_journal_decision_relay:transition(Ctx, K, renew, Current, TTL);
                    false -> {error, stale_renewal}
                end;
            _ ->
                {error, stale_renewal}
        end,
    {reply, Reply, State};
handle_call({install, K, Prev, Next, TTL}, {Parent, _}, {Parent, Ctx, Grants}) ->
    case maps:find(K, Grants) of
        {ok, Current} when
            Current =/= Next,
            map_get(epoch, Next) =< map_get(epoch, Current)
        ->
            {reply, {error, stale_installation}, {Parent, Ctx, Grants}};
        _ ->
            apply_plan(K, Prev, Next, TTL, {Parent, Ctx, Grants})
    end;
handle_call(
    {grant, Root, K, Instance}, {Caller, _}, {_, #{authority := Root} = Ctx, Grants} = State
) ->
    Reply =
        case
            {whereis(msg_journal_owned_lane), whereis(msg_journal_projector), maps:find(K, Grants)}
        of
            {Caller, Pid, {ok, #{instance := Instance, projector_pid := Pid} = Auth}} when
                is_pid(Pid)
            ->
                Grant =
                    case Ctx of
                        #{member_pins := _} ->
                            (maps:with([authority, server, reader], Ctx))#{witness_owner => self()};
                        _ ->
                            maps:with([authority, server, reader, sign], Ctx)
                    end,
                {ok, Grant, Auth};
            _ ->
                {error, grant_unavailable}
        end,
    {reply, Reply, State};
handle_call(_, _, State) ->
    {reply, {error, unauthorized}, State}.

apply_plan(K, Prev, Next, TTL, {Parent, Ctx, Grants}) ->
    case reconcile(Ctx, K, Prev, Next, TTL) of
        ok -> {reply, ok, {Parent, Ctx, Grants#{K => Next}}};
        {error, invalid_installation} = Error -> {reply, Error, {Parent, Ctx, Grants}};
        Error -> {reply, Error, {Parent, Ctx, maps:remove(K, Grants)}}
    end.

reconcile(
    #{authority := Root, server := Server} = Ctx,
    K,
    Prev,
    #{authority := Root, instance := I, epoch := E, handoff := H, capability := Cap} = Next,
    TTL
) when
    is_integer(TTL),
    TTL > 0,
    TTL =< 3600000,
    is_binary(I),
    byte_size(I) > 0,
    byte_size(I) =< 128,
    is_binary(H),
    byte_size(H) > 0,
    byte_size(H) =< 128,
    is_binary(Cap),
    byte_size(Cap) >= 32,
    is_integer(E),
    E > 0
->
    try
        Pid = maps:get(projector_pid, Next),
        true = is_pid(Pid) andalso Pid =:= whereis(msg_journal_projector),
        {ok, {Root, Owner, _, _, _}, _} = msg_journal_decision_relay:progress(Server, K),
        Id = {I, E, H},
        case Owner of
            {active, Id, _} ->
                ok;
            {installed, Id, _} ->
                ok;
            _ ->
                ok = drain(Ctx, K, Owner, Prev, Next, TTL),
                ok = msg_journal_decision_relay:transition(Ctx, K, reserve, Next, TTL)
        end,
        %% PG rechecks the capability even on an already-active retry.
        ok = msg_journal_decision_relay:transition(Ctx, K, activate, Next, TTL)
    catch
        _:_ -> {error, installation_requires_reconciliation}
    end;
reconcile(_, _, _, _, _) ->
    {error, invalid_installation}.

drain(_, _, none, none, #{epoch := 1}, _) ->
    ok;
drain(_, _, {frozen, {_, Old, _}, _}, none, #{epoch := E}, _) when E =:= Old + 1 -> ok;
%% The previous freeze is already durable. PG may even have reserved
%% the next generation while Ra is still frozen. Retry reserve directly.
drain(
    #{authority := Root},
    _,
    {frozen, {I, Old, H}, _},
    #{authority := Root, instance := I, epoch := Old, handoff := H},
    #{epoch := E},
    _
) when E =:= Old + 1 ->
    ok;
drain(
    #{authority := Root} = Ctx,
    K,
    {Phase, {I, Old, H}, _},
    #{authority := Root, instance := I, epoch := Old, handoff := H, capability := Cap} = Prev,
    #{epoch := E, handoff := NewH, capability := NewCap},
    TTL
) when
    (Phase =:= active orelse Phase =:= installed) andalso
        E =:= Old + 1 andalso H =/= NewH andalso Cap =/= NewCap
->
    msg_journal_decision_relay:transition(Ctx, K, freeze, Prev, TTL).

schedule_recovery(N, Delay) ->
    put(recovery_timer, erlang:start_timer(Delay, self(), {recover_publication, N})).

handle_info(
    {timeout, Ref, {recover_publication, N}}, {_, #{member_pins := _} = Ctx, _} = State
) when
    is_reference(Ref), is_integer(N), N >= 0
->
    case get(recovery_timer) of
        Ref ->
            _ = msg_journal_member_receipt:tick(Ctx, N),
            schedule_recovery(N + 1, 1000);
        _ ->
            ok
    end,
    {noreply, State};
handle_info({'DOWN', _, process, _, _}, State) ->
    {stop, normal, State};
handle_info(_, State) ->
    {noreply, State}.
handle_cast(_, State) -> {noreply, State}.
format_status(_) -> #{}.
