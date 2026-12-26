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
-export([install_with/4, cleanup_with/2, after_install/3, scoped_cleanup_with/3]).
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
    case msg_journal_ws_session:attach(State) of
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
