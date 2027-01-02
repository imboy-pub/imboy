-module(wal_eunit_support).

-export([
    install/1,
    cleanup/1,
    with_wal_setup/2,
    scoped_setup/3,
    scoped_cleanup/2,
    send_c2c/5,
    send_c2c/6,
    send_c2g/5,
    send_c2g/6,
    c2c_data/4,
    c2g_data/4,
    flush_acks/0,
    wait_c2c/1,
    wait_c2g/1,
    prepare_group/1,
    write_c2c/4,
    write_c2c_reply/7,
    write_c2g/4
]).

-define(TENANT, <<"eunit-wal">>).
-define(WAIT_ATTEMPTS, 400).

-ifdef(TEST).
-export([install_with/4, cleanup_with/2, after_install/3, scoped_cleanup_with/3,
    retry_attach_with/2, retry_attach_with/3, diagnostic_result/1, diagnostic_start/2]).
-endif.

%% Install a real Journal WAL session/lease context for synthetic users.
install(Users) when is_list(Users) ->
    install_with(Users, fun add_device/1, fun attach/2, fun delete_device/1).

install_with(Users, Add, Attach, Delete) ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    ok = application:set_env(imboy, journal_lease_tenant, {dedicated, ?TENANT}),
    case install_users(Users, Add, Attach, #{}, []) of
        {ok, Auths, Devices} ->
            #{previous_tenant => PreviousTenant, auths => Auths, devices => Devices};
        {failed, {Class, Reason, Stack}, Owned} ->
            case release(PreviousTenant, Owned, Delete) of
                [] ->
                    erlang:raise(Class, Reason, Stack);
                Failures ->
                    erlang:raise(
                        Class, {wal_fixture_setup_and_cleanup_failed, Reason, Failures}, Stack
                    )
            end
    end.

install_users([], _Add, _Attach, Auths, Devices) ->
    {ok, Auths, Devices};
install_users([Uid | Rest], Add, Attach, Auths, Devices) ->
    case capture(fun() -> Add(Uid) end) of
        {ok, Device} ->
            %% INSERT succeeded: own this exact device even if attach fails.
            Owned = [Device | Devices],
            case capture(fun() -> require_lease(Uid, Attach(Uid, Device)) end) of
                {ok, Auth} -> install_users(Rest, Add, Attach, Auths#{Uid => Auth}, Owned);
                {failed, Failure} -> {failed, Failure, Owned}
            end;
        {failed, Failure} ->
            {failed, Failure, Devices}
    end.

cleanup(State) ->
    cleanup_with(State, fun delete_device/1).

%% Protect setup steps after a complete install: EUnit does not run teardown when
%% its setup callback itself fails.
with_wal_setup(Users, Setup) ->
    Wal = install(Users),
    after_install(Wal, Setup, fun cleanup/1).

after_install(Wal, Setup, Delete) ->
    case capture(fun() -> Setup(Wal) end) of
        {ok, Context} ->
            Context;
        {failed, {Class, Reason, Stack}} ->
            case capture(fun() -> Delete(Wal) end) of
                {ok, ok} ->
                    erlang:raise(Class, Reason, Stack);
                {failed, {CleanupClass, CleanupReason, _}} ->
                    erlang:raise(
                        Class,
                        {wal_fixture_setup_and_cleanup_failed, Reason,
                            {CleanupClass, CleanupReason}},
                        Stack
                    );
                {ok, Other} ->
                    erlang:raise(
                        Class, {wal_fixture_setup_and_cleanup_failed, Reason, Other}, Stack
                    )
            end
    end.

%% Sequential fixture overrides: restore both undefined and explicitly set values.
scoped_setup(Module, Overrides, Setup) ->
    PreviousEnv = [{Key, application:get_env(imboy, Key)} || {Key, _} <- Overrides],
    try
        lists:foreach(
            fun({Key, Value}) -> ok = application:set_env(imboy, Key, Value) end, Overrides
        ),
        Context = (Setup())#{wal_fixture_previous_env => PreviousEnv},
        persistent_term:put({Module, test_context}, Context),
        Context
    catch
        Class:Reason:Stack ->
            close_scope(Module, PreviousEnv),
            erlang:raise(Class, Reason, Stack)
    end.

scoped_cleanup(Module, Context) ->
    scoped_cleanup_with(Module, Context, fun cleanup/1).

scoped_cleanup_with(Module, #{wal_fixture_previous_env := PreviousEnv, wal := Wal}, Delete) ->
    try
        ok = Delete(Wal)
    after
        close_scope(Module, PreviousEnv)
    end.

close_scope(Module, PreviousEnv) ->
    try
        lists:foreach(fun({Key, Previous}) -> ok = restore_env(Key, Previous) end, PreviousEnv)
    after
        persistent_term:erase({Module, test_context})
    end.

cleanup_with(#{previous_tenant := PreviousTenant, devices := Devices}, Delete) ->
    case release(PreviousTenant, Devices, Delete) of
        [] -> ok;
        Failures -> error({wal_fixture_cleanup_failed, Failures})
    end.

release(PreviousTenant, Devices, Delete) ->
    try
        lists:filtermap(
            fun(Device) ->
                case capture(fun() -> Delete(Device) end) of
                    {ok, {ok, N}} when N =:= 0; N =:= 1 -> false;
                    {ok, Result} -> {true, {Device, Result}};
                    {failed, {Class, Reason, _}} -> {true, {Device, {Class, Reason}}}
                end
            end,
            Devices
        )
    after
        ok = restore_tenant(PreviousTenant)
    end.

capture(Fun) ->
    try
        {ok, Fun()}
    catch
        Class:Reason:Stack -> {failed, {Class, Reason, Stack}}
    end.

add_device(Uid) ->
    %% Fresh test-only DID keeps old rows or Journal device state from aliasing a retry.
    Nonce = binary:encode_hex(crypto:strong_rand_bytes(12), lowercase),
    Did = <<"wal-eunit-", Nonce/binary>>,
    DeviceId = elib_tsid:generate(user_device),
    {ok, 1} = elib_pg:execute(
        <<
            "INSERT INTO public.user_device (id,user_id,device_type,device_id,status) "
            "VALUES ($1,$2,'phone',$3,1)"
        >>,
        [DeviceId, Uid, Did]
    ),
    #{id => DeviceId, uid => Uid, did => Did}.

delete_device(#{id := DeviceId, uid := Uid, did := <<"wal-eunit-", _:24/binary>> = Did}) ->
    elib_pg:execute(
        <<"DELETE FROM public.user_device WHERE id=$1 AND user_id=$2 AND device_id=$3">>,
        [DeviceId, Uid, Did]
    ).

%% 联合全量 VM 中场景套件按设计注入连接失败/终止写，Journal 租约机器会
%% 出现瞬态降级窗口（757301a58 run 实证：add_device 的 PG 写成功后 attach
%% 立即 {error, unavailable}，三个压力/性能套件连续 11 例取消，~15s 后自愈）。
%% 默认附加器对 unavailable 在截止时限内退避重试并每次重建全新 session id；
%% 生命周期测试经 install_with 注入的 Attach 不走本默认器，快败语义不变；
%% 持续故障仍以原 {error, unavailable} 失败，fail-closed 语义不变。
-define(ATTACH_RETRY_DEADLINE_MS, 10000).
-define(ATTACH_RETRY_INTERVAL_MS, 250).

attach(Uid, #{did := Did}) ->
    Deadline = erlang:monotonic_time(millisecond) + ?ATTACH_RETRY_DEADLINE_MS,
    attach_until(Uid, Did, Deadline, 1).

attach_until(Uid, Did, Deadline, Attempt) ->
    State = #{
        current_uid => Uid,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
        token_expire_at => erlang:system_time(second) + 3600
    },
    case retry_attach_with(Attempt, fun() -> msg_journal_ws_session:attach(State) end) of
        {ok, _} = Ok ->
            Ok;
        {error, unavailable} ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true ->
                    logger:warning(
                        "wal_eunit_support attach retry ~p uid=~p (transient journal lease unavailability)",
                        [Attempt, Uid]
                    ),
                    timer:sleep(?ATTACH_RETRY_INTERVAL_MS),
                    attach_until(Uid, Did, Deadline, Attempt + 1);
                false ->
                    {error, unavailable}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% The ordinary successful first attach is not traced. Only the second existing
%% attempt (after the first real unavailable and original 250ms backoff) gets
%% one private trace session. No additional lease/proof/version call or deadline
%% extension. A diagnostic failure cannot replace the business result.
retry_attach_with(2, Attach) ->
    retry_attach_with(2, Attach, undefined);
retry_attach_with(_, Attach) ->
    Attach().

%% Observer is used only by the isolated lifecycle test. The normal caller
%% never receives a trace message or waits for the diagnostic consumer.
retry_attach_with(2, Attach, Observer) ->
    Caller = self(),
    Ticket = make_ref(),
    Tracer = spawn(fun() ->
        diagnostic_loop(Caller, erlang:monitor(process, Caller), Ticket, Observer, [], absent)
    end),
    case diagnostic_start(Caller, Tracer) of
        {ok, Session} ->
            diagnostic_notify(Observer, {wal_diag_tracer, Tracer}),
            try
                Result = Attach(),
                diagnostic_complete(Tracer, Ticket, Result),
                Result
            after
                Destroyed = diagnostic_destroy(Session),
                Tracer ! {session_destroyed, Ticket, Destroyed}
            end;
        {error, Class} ->
            exit(Tracer, kill),
            logger:warning("WAL_FIXTURE_LEASE_DIAG unavailable start_class=~p", [Class]),
            Attach()
    end;
retry_attach_with(_, Attach, _) ->
    Attach().

diagnostic_notify(Observer, Message) when is_pid(Observer) -> Observer ! Message, ok;
diagnostic_notify(undefined, _) -> ok.

diagnostic_complete(Tracer, Ticket, Result) ->
    try
        %% Snapshot only closed shape booleans while the fixture still owns
        %% its temporary tenant. Neither raw Result nor env values are sent.
        Tracer ! {complete, Ticket, diagnostic_result(Result), diagnostic_env_shape()}
    catch
        Class:_ -> Tracer ! {complete, Ticket, diagnostic_unavailable, #{reason => Class}}
    end,
    ok.

diagnostic_mfas() ->
    [
        {msg_journal_auth_lease, issue, 4},
        {msg_journal_auth_lease, with_lease, 2},
        {msg_journal_auth_lease, versions, 3},
        {msg_journal_auth_lease, sign_lease, 3},
        {msg_journal_auth_lease, active, 2},
        {msg_journal_lease_repo, read, 5},
        {msg_journal_route_ops, ensure_lease_versions, 3},
        {msg_journal_route_ops, check_session_lease, 2}
    ].

diagnostic_start(Caller, Tracer) ->
    try
        Session = trace:session_create(wal_fixture_retry_diagnostic, Tracer, []),
        try
            lists:foreach(fun({M, _, _} = MFA) ->
                {module, M} = code:ensure_loaded(M),
                1 = trace:function(Session, MFA, [{'_', [], [{exception_trace}]}], [local])
            end, diagnostic_mfas()),
            1 = trace:process(Session, Caller, true, [call, arity]),
            {ok, Session}
        catch
            Class:_ ->
                diagnostic_destroy(Session),
                {error, Class}
        end
    catch
        Class0:_ -> {error, Class0}
    end.

diagnostic_loop(Caller, Monitor, Ticket, Observer, Events, Outcome) ->
    receive
        {trace, Caller, return_from, MFA, Value} ->
            diagnostic_loop(Caller, Monitor, Ticket, Observer,
                diagnostic_event(MFA, returned, Value, Events), Outcome);
        {trace, Caller, exception_from, MFA, {Class, Reason}} ->
            diagnostic_loop(Caller, Monitor, Ticket, Observer,
                diagnostic_event(MFA, diagnostic_atom(Class), Reason, Events), Outcome);
        {complete, Ticket, Category, Shape} ->
            diagnostic_loop(Caller, Monitor, Ticket, Observer, Events, {Category, Shape});
        {session_destroyed, Ticket, Destroyed} ->
            %% We cannot claim a trace:delivered barrier without waiting on
            %% the retry caller. Drain independently for at most 400ms, then
            %% label capture incomplete/unverified rather than inventing it.
            Deadline = erlang:monotonic_time(millisecond) + 400,
            diagnostic_drain(Caller, Monitor, Observer, Events, Outcome, Destroyed, Deadline);
        {'DOWN', Monitor, process, Caller, _} ->
            diagnostic_emit(Observer, Events, Outcome, caller_down);
        _ -> diagnostic_loop(Caller, Monitor, Ticket, Observer, Events, Outcome)
    after 60000 ->
        diagnostic_emit(Observer, Events, Outcome, caller_timeout)
    end.

diagnostic_drain(Caller, Monitor, Observer, Events, Outcome, Destroyed, Deadline) ->
    Remaining = Deadline - erlang:monotonic_time(millisecond),
    case Remaining > 0 of
        false -> diagnostic_emit(Observer, Events, Outcome, Destroyed);
        true ->
            receive
                {trace, Caller, return_from, MFA, Value} ->
                    diagnostic_drain(Caller, Monitor, Observer,
                        diagnostic_event(MFA, returned, Value, Events), Outcome, Destroyed, Deadline);
                {trace, Caller, exception_from, MFA, {Class, Reason}} ->
                    diagnostic_drain(Caller, Monitor, Observer,
                        diagnostic_event(MFA, diagnostic_atom(Class), Reason, Events),
                        Outcome, Destroyed, Deadline);
                _ -> diagnostic_drain(Caller, Monitor, Observer, Events, Outcome, Destroyed, Deadline)
            after Remaining ->
                diagnostic_emit(Observer, Events, Outcome, Destroyed)
            end
    end.

diagnostic_emit(Observer, Events, Outcome, Destroyed) ->
    Safe = lists:reverse(Events),
    ObservedIssue = lists:any(fun
        ({{msg_journal_auth_lease, issue, 4}, returned, _}) -> true;
        (_) -> false
    end, Safe),
    Summary = #{outcome => Outcome, stages => Safe, issue_return_seen => ObservedIssue,
        delivery => unverified, session_cleanup => Destroyed},
    logger:warning("WAL_FIXTURE_LEASE_DIAG async capture=~p", [Summary]),
    diagnostic_notify(Observer, {wal_diag_done, self(), Summary}),
    ok.

diagnostic_destroy(Session) ->
    try trace:session_destroy(Session) of
        true -> destroyed;
        _ -> destroy_unconfirmed
    catch
        Class:_ ->
            logger:warning("WAL_FIXTURE_LEASE_DIAG unavailable destroy_class=~p", [Class]),
            destroy_unconfirmed
    end.

%% Only public shape booleans; no configured values, identifiers, or digests.
diagnostic_env_shape() ->
    #{
        expected_tenant => application:get_env(imboy, journal_lease_tenant)
            =:= {ok, {dedicated, ?TENANT}},
        signing_key_valid_shape => case application:get_env(imboy, jwt_key) of
            {ok, Key} when is_binary(Key), byte_size(Key) >= 32 -> true;
            _ -> false
        end,
        ttl_valid_shape => case application:get_env(imboy, journal_lease_ttl_seconds, 2040) of
            Ttl when is_integer(Ttl), Ttl > 0, Ttl =< 36000 -> true;
            _ -> false
        end,
        journal_sup_registered => is_pid(whereis(imboy_journal_sup)),
        pg_pool_registered => is_pid(whereis(pgsql)),
        route => diagnostic_atom(persistent_term:get({msg_journal_route, mode}, local))
    }.

diagnostic_event(_MFA, _Class, _Value, Events) when length(Events) >= 24 -> Events;
diagnostic_event(MFA, Class, Value, Events) ->
    case lists:member(MFA, diagnostic_mfas()) of
        true -> [{MFA, Class, diagnostic_result(Value)} | Events];
        false -> Events
    end.

%% Deliberately shallow and closed: never print an unknown atom or value.
diagnostic_result({ok, {error, Reason}, _}) -> {remote_error, diagnostic_atom(Reason)};
diagnostic_result({ok, {ok, _}, _}) -> remote_ok;
diagnostic_result({ok, ok, _}) -> remote_ok;
diagnostic_result({ok, _, _}) -> remote_other;
diagnostic_result({error, {deny, Reason}}) -> {error, deny, diagnostic_atom(Reason)};
diagnostic_result({error, Reason}) -> {error, diagnostic_atom(Reason)};
diagnostic_result({deny, Reason}) -> {deny, diagnostic_atom(Reason)};
diagnostic_result({ok, _}) -> ok;
diagnostic_result({timeout, _}) -> timeout;
diagnostic_result(V) when is_atom(V) -> diagnostic_atom(V);
diagnostic_result(V) when is_map(V) -> map;
diagnostic_result(_) -> other.

diagnostic_atom(A) ->
    case lists:member(A, [ok, undefined, local, remote, embedded, error, exit, throw,
        timeout, unavailable, no_leader, member_not_ready, denied, expired,
        fence_rejected, lease_storage_unavailable, clock_uncertain,
        invalid_request, invalid_session, tenant_unavailable, invalid_versions,
        signing_key_unavailable, invalid_lease_binding, lease_tenant_mismatch,
        lease_capacity_exceeded, invalid_lease_fence, stale_lease_fence,
        invalid_lease_proof, lease_time_unavailable, lease_not_yet_valid,
        lease_expired, lease_fence_mismatch, lease_fence_version_exhausted,
        invalid_lease_identity, not_found, noproc, undef, badarg,
        function_clause, badmap, badkey, authorization_required]) of
        true -> A;
        false -> other
    end.

require_lease(_Uid, {ok, #{journal_session_lease := _} = Auth}) ->
    Auth;
require_lease(Uid, {ok, _}) ->
    error({wal_fixture_attach_missing_lease, Uid});
require_lease(Uid, {error, Reason}) ->
    error({wal_fixture_attach_failed, Uid, Reason}).

restore_tenant(Previous) ->
    restore_env(journal_lease_tenant, Previous).

restore_env(Key, undefined) ->
    application:unset_env(imboy, Key);
restore_env(Key, {ok, Value}) ->
    application:set_env(imboy, Key, Value).

send_c2c(MsgId, From, To, Payload, State) ->
    send_c2c(MsgId, From, To, Payload, State, #{}).

send_c2c(MsgId, From, To, Payload, State, Extra) when is_map(Extra) ->
    Data = maps:merge(c2c_data(From, To, Payload, State), Extra),
    case msg_c2c_logic:c2c(MsgId, From, Data) of
        ok ->
            drain_journal_ack(MsgId),
            ok;
        Other ->
            Other
    end.

send_c2g(MsgId, From, Gid, Payload, State) ->
    send_c2g(MsgId, From, Gid, Payload, State, #{}).

send_c2g(MsgId, From, Gid, Payload, State, Extra) when is_map(Extra) ->
    ok = prepare_group(Gid),
    Data = maps:merge(c2g_data(From, Gid, Payload, State), Extra),
    case msg_c2g_logic:c2g(MsgId, From, Data) of
        ok ->
            drain_journal_ack(MsgId),
            ok;
        Other ->
            Other
    end.

c2c_data(From, To, Payload, State) ->
    Auth = auth(State, From),
    #{
        <<"to">> => integer_to_binary(To),
        <<"payload">> => payload_map(Payload),
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"created_at">> => elib_dt:millisecond(),
        <<"sender_did">> => maps:get(auth_did, Auth),
        <<"sender_dtype">> => <<"phone">>,
        journal_auth_context => Auth
    }.

c2g_data(From, Gid, Payload, State) ->
    Auth = auth(State, From),
    #{
        <<"to">> => integer_to_binary(Gid),
        <<"payload">> => payload_map(Payload),
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"created_at">> => elib_dt:millisecond(),
        journal_auth_context => Auth
    }.

flush_acks() ->
    receive
        {journal_commit_ack, _} -> flush_acks()
    after 0 -> ok
    end.

auth(#{auths := Auths}, Uid) ->
    maps:get(Uid, Auths).

payload_map(Payload) when is_map(Payload) ->
    Payload;
payload_map(Payload) when is_binary(Payload) ->
    #{<<"text">> => Payload}.

drain_journal_ack(MsgId) ->
    receive
        {journal_commit_ack, Ack} ->
            case maps:get(<<"id">>, Ack, maps:get(<<"in_reply_to">>, Ack, undefined)) of
                MsgId -> ok;
                _ -> drain_journal_ack(MsgId)
            end
    after 2000 ->
        ok
    end.

prepare_group(Gid) ->
    Key = {?MODULE, group_cutover, Gid},
    case persistent_term:get(Key, undefined) of
        ready ->
            ok;
        undefined ->
            {ok, #{<<"cutover_epoch">> := Epoch}} =
                msg_journal_c2g_cutover_repo:prepare(Gid),
            {ok, _} = msg_journal_c2g_cutover_logic:activate(Gid, Epoch, 15000),
            persistent_term:put(Key, ready),
            ok
    end.

wait_c2c(MsgId) ->
    wait_c2c(MsgId, ?WAIT_ATTEMPTS).

wait_c2c(_MsgId, 0) ->
    error(c2c_message_not_ready);
wait_c2c(MsgId, AttemptsLeft) ->
    case msg_c2c_repo:find_msg_by_id(MsgId) of
        {ok, _Msg} ->
            ok;
        _ ->
            _ = (catch msg_store_ds:enqueue(<<"c2c">>, MsgId, #{})),
            timer:sleep(50),
            wait_c2c(MsgId, AttemptsLeft - 1)
    end.

wait_c2g(MsgId) ->
    wait_c2g(MsgId, ?WAIT_ATTEMPTS).

wait_c2g(_MsgId, 0) ->
    error(c2g_message_not_ready);
wait_c2g(MsgId, AttemptsLeft) ->
    case msg_c2g_repo:find_msg_by_id(MsgId) of
        {ok, _Msg} ->
            ok;
        _ ->
            _ = (catch msg_store_ds:enqueue(<<"c2g">>, MsgId, #{})),
            timer:sleep(50),
            wait_c2g(MsgId, AttemptsLeft - 1)
    end.

write_c2c(MsgId, From, To, Payload) ->
    Now = elib_dt:now(),
    PayloadBin = payload_binary(Payload),
    ok = msg_c2c_repo:write_msg(
        Now, MsgId, PayloadBin, From, To, Now, <<"text">>, null
    ).

write_c2c_reply(MsgId, From, To, Payload, ReplyToMsgId, ReplyToFromId, ReplySnippet) ->
    Now = elib_dt:now(),
    PayloadBin = payload_binary(Payload),
    msg_c2c_repo:write_msg_with_reply(
        Now,
        MsgId,
        PayloadBin,
        From,
        To,
        Now,
        <<"text">>,
        null,
        ReplyToMsgId,
        ReplyToFromId,
        ReplySnippet
    ).

write_c2g(MsgId, From, Gid, Payload) ->
    Now = elib_dt:now(),
    PayloadBin = payload_binary(Payload),
    {ok, Members} = elib_pg:with_tx(fun(Conn) -> group_member_ds:member_uids_tx(Conn, Gid) end),
    ToUids = lists:usort([From | Members]),
    ok = msg_c2g_repo:write_msg(
        Now, MsgId, PayloadBin, From, ToUids, Gid, <<"text">>, null
    ).

payload_binary(Payload) when is_binary(Payload) ->
    Payload;
payload_binary(Payload) when is_map(Payload) ->
    jsone:encode(Payload, [native_utf8]).
