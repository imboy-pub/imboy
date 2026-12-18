-module(wal_eunit_support).

-export([
    install/1,
    cleanup/1,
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

%% Install a real Journal WAL session/lease context for synthetic users.
install(Users) when is_list(Users) ->
    PreviousTenant = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, ?TENANT}),
    try
        {Auths, Devices} = lists:foldl(
            fun(Uid, {AuthAcc, DeviceAcc}) ->
                Device = add_device(Uid),
                Auth = attach(Uid, Device),
                {AuthAcc#{Uid => Auth}, [Device | DeviceAcc]}
            end,
            {#{}, []},
            Users
        ),
        #{previous_tenant => PreviousTenant, auths => Auths, devices => Devices}
    catch
        Class:Reason:Stack ->
            restore_tenant(PreviousTenant),
            erlang:raise(Class, Reason, Stack)
    end.

cleanup(#{previous_tenant := PreviousTenant, devices := Devices}) ->
    lists:foreach(fun delete_device/1, Devices),
    restore_tenant(PreviousTenant),
    ok.

add_device(Uid) ->
    Did = <<"wal-eunit-", (integer_to_binary(Uid))/binary>>,
    DeviceId = elib_tsid:generate(user_device),
    {ok, 1} = elib_pg:execute(
        <<
            "INSERT INTO public.user_device (id,user_id,device_type,device_id,status) "
            "VALUES ($1,$2,'phone',$3,1)"
        >>,
        [DeviceId, Uid, Did]
    ),
    #{id => DeviceId, uid => Uid, did => Did}.

delete_device(#{id := DeviceId, uid := Uid, did := Did}) ->
    _ = elib_pg:execute(
        <<"DELETE FROM public.user_device WHERE id=$1 AND user_id=$2 AND device_id=$3">>,
        [DeviceId, Uid, Did]
    ),
    ok.

attach(Uid, #{did := Did}) ->
    State = #{
        current_uid => Uid,
        auth_did => Did,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
        token_expire_at => erlang:system_time(second) + 3600
    },
    {ok, Auth} = msg_journal_ws_session:attach(State),
    Auth.

restore_tenant(undefined) ->
    application:unset_env(imboy, journal_lease_tenant);
restore_tenant({ok, Value}) ->
    application:set_env(imboy, journal_lease_tenant, Value).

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
