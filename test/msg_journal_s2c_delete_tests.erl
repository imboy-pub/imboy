-module(msg_journal_s2c_delete_tests).

-moduledoc """
S2C delete WAL entry-chain and projection EUnit suite.

Runs without PostgreSQL and without a booted Ra. The Journal wire is mocked so
the assertions pin the frozen shapes: the intent handed to the machine, the
receipt and refusal envelopes, the terminal-versus-retryable split, the wire
frame that replaces the staged notice, and the identity the projection insists on
before deleting a row.

The projection cases drive the callback through a mocked connection, so they also
pin which table each delete action touches.
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 93001).
-define(PEER, 93002).
-define(GID, 21).
-define(DID, <<"s2c-del-device">>).
-define(LEADER, {imboy_journal@localhost, node()}).
-define(TENANT, <<"t">>).

setup() ->
    application:set_env(imboy, env, test),
    %% EUnit may re-enter a context without a matching cleanup after a failed
    %% instantiation; make the fixture idempotent instead of depending on that.
    unload_if_mocked(msg_journal_c2c_lease_cache),
    unload_if_mocked(msg_journal_ws_session),
    unload_if_mocked(imboy_journal),
    meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    meck:new(msg_journal_ws_session, [non_strict, no_link, passthrough]),
    meck:new(msg_journal_c2c_lease_cache, [non_strict, no_link, passthrough]),
    meck:expect(imboy_journal, partition_cutover, 2, fun(_P, _T) ->
        {ok, {ok, #{cutover_epoch => 4}}, ?LEADER}
    end),
    meck:expect(imboy_journal, get_event, 2, fun(_Id, _T) -> {error, not_found} end),
    SessionProof =
        #{actor => ?UID, tenant => ?TENANT, device => ?DID, session => <<"s">>, aud => session},
    meck:expect(msg_journal_ws_session, proof, 1, fun(_) -> {ok, SessionProof} end),
    meck:expect(msg_journal_ws_session, send_proof, 1, fun(_) -> {ok, SessionProof} end),
    meck:expect(msg_journal_c2c_lease_cache, get, 3, fun(_, Peer, _) ->
        {ok, lease, #{
            actor => ?UID,
            tenant => ?TENANT,
            device => ?DID,
            session => <<"s">>,
            aud => c2c_send,
            subject => Peer
        }}
    end),
    ok.

cleanup(_) ->
    unload_if_mocked(msg_journal_c2c_lease_cache),
    unload_if_mocked(msg_journal_ws_session),
    unload_if_mocked(imboy_journal),
    ok.

auth() ->
    #{current_uid => ?UID, auth_did => ?DID}.

frame(Action, To, Target) ->
    #{
        <<"id">> => <<"m-1">>,
        <<"type">> => <<"S2C">>,
        <<"to">> => integer_to_binary(To),
        <<"action">> => Action,
        <<"payload">> => #{<<"old_msg_id">> => Target}
    }.

with_auth(Data) ->
    Data#{journal_auth_context => auth()}.

missing_auth_context_is_transient_test() ->
    with_mocks(fun() -> missing_auth_context_is_transient_test_body() end).

missing_auth_context_is_transient_test_body() ->
    {reply, Reply} =
        msg_journal_s2c_delete:handle(
            <<"C2G_DEL_EVERYONE">>, <<"m-1">>, ?UID, frame(<<"C2G_DEL_EVERYONE">>, ?GID, <<"x">>)
        ),
    ?assertEqual(<<"missing_auth_context">>, rejection(Reply)),
    ?assertEqual(true, maps:get(<<"retryable">>, Reply)).

mismatched_auth_context_is_transient_test() ->
    with_mocks(fun() -> mismatched_auth_context_is_transient_test_body() end).

mismatched_auth_context_is_transient_test_body() ->
    Data = frame(<<"C2G_DEL_EVERYONE">>, ?GID, <<"x">>),
    Context = #{current_uid => ?UID + 1, auth_did => ?DID},
    {reply, Reply} = msg_journal_s2c_delete:handle(
        <<"C2G_DEL_EVERYONE">>, <<"m-1">>, ?UID, Data#{journal_auth_context => Context}
    ),
    ?assertEqual(<<"auth_context_mismatch">>, rejection(Reply)).

unsupported_action_is_invalid_test() ->
    with_mocks(fun() -> unsupported_action_is_invalid_test_body() end).

unsupported_action_is_invalid_test_body() ->
    {reply, Reply} = msg_journal_s2c_delete:handle(
        <<"e2ee_key_changed_ack">>,
        <<"m-1">>,
        ?UID,
        with_auth(frame(<<"e2ee_key_changed_ack">>, ?GID, <<"x">>))
    ),
    ?assertEqual(<<"unsupported_action">>, rejection(Reply)),
    ?assertEqual(false, maps:get(<<"retryable">>, Reply)).

missing_target_is_invalid_test() ->
    with_mocks(fun() -> missing_target_is_invalid_test_body() end).

missing_target_is_invalid_test_body() ->
    Data = (frame(<<"C2G_DEL_EVERYONE">>, ?GID, <<>>)),
    {reply, Reply} =
        msg_journal_s2c_delete:handle(<<"C2G_DEL_EVERYONE">>, <<"m-1">>, ?UID, with_auth(Data)),
    ?assertEqual(<<"invalid_frame">>, rejection(Reply)).

e2ee_frame_is_refused_test() ->
    with_mocks(fun() -> e2ee_frame_is_refused_test_body() end).

e2ee_frame_is_refused_test_body() ->
    Data = (frame(<<"C2G_DEL_EVERYONE">>, ?GID, <<"x">>))#{<<"e2ee">> => #{<<"v">> => 2}},
    {reply, Reply} =
        msg_journal_s2c_delete:handle(<<"C2G_DEL_EVERYONE">>, <<"m-1">>, ?UID, with_auth(Data)),
    ?assertEqual(<<"invalid_frame">>, rejection(Reply)).

c2g_delete_commits_and_returns_event_id_test() ->
    with_mocks(fun() -> c2g_delete_commits_and_returns_event_id_test_body() end).

c2g_delete_commits_and_returns_event_id_test_body() ->
    meck:expect(imboy_journal, append_s2c_delete, 6, fun(Action, Scope, Target, Epoch, Proof, _) ->
        ?assertEqual(<<"C2G_DEL_EVERYONE">>, Action),
        ?assertEqual(?GID, Scope),
        ?assertEqual(<<"src">>, Target),
        ?assertEqual(4, Epoch),
        ?assertEqual(session, maps:get(aud, Proof)),
        {ok, {ok, committed, <<"s2cdel:abc">>, <<"s2cdel:c2g:21">>, 1}, ?LEADER}
    end),
    {reply, Reply} = msg_journal_s2c_delete:handle(
        <<"C2G_DEL_EVERYONE">>,
        <<"m-1">>,
        ?UID,
        with_auth(frame(<<"C2G_DEL_EVERYONE">>, ?GID, <<"src">>))
    ),
    ?assertEqual(<<"C2G_DEL_EVERYONE">>, maps:get(<<"action">>, Reply)),
    ?assertEqual(<<"accepted">>, maps:get(<<"status">>, Reply)),
    ?assertEqual(<<"s2cdel:abc">>, maps:get(<<"journal_event_id">>, Reply)),
    ?assertEqual(<<"s2cdel:c2g:21">>, maps:get(<<"partition_key">>, Reply)),
    %% A group delete is a send: it takes the proof that may renew an expired
    %% lease, never the receive-side one that re-verifies a stored lease.
    ?assertEqual(1, meck:num_calls(msg_journal_ws_session, send_proof, [auth()])),
    ?assertEqual(0, meck:num_calls(msg_journal_ws_session, proof, '_')).

for_me_delete_only_notifies_other_actor_devices_test() ->
    with_mocks(fun() ->
        Owner = self(),
        OtherDevice = spawn(fun() ->
            receive
                Frame -> Owner ! {other_device, Frame}
            end
        end),
        meck:new(elib_async, [non_strict, no_link]),
        meck:new(imboy_syn, [non_strict, no_link]),
        try
            meck:expect(elib_async, async, fun(Work) -> Work() end),
            meck:expect(imboy_syn, list_by_uid, fun(?UID) ->
                [{Owner, undefined}, {OtherDevice, undefined}]
            end),
            Body = (body())#{action => <<"C2G_DEL_FOR_ME">>, recipients => [?UID]},
            Event = (event())#{payload => term_to_binary(Body), partition_seq => 1},
            meck:expect(imboy_journal, get_event, 2, fun(<<"s2cdel:me">>, _) ->
                {ok, {ok, Event}, ?LEADER}
            end),
            meck:expect(imboy_journal, append_s2c_delete, 6, fun(_, _, _, _, _, _) ->
                {ok, {ok, committed, <<"s2cdel:me">>, <<"s2cdel:c2g:21">>, 1}, ?LEADER}
            end),
            {reply, Reply} = msg_journal_s2c_delete:handle(
                <<"C2G_DEL_FOR_ME">>,
                <<"m-1">>,
                ?UID,
                with_auth(frame(<<"C2G_DEL_FOR_ME">>, ?GID, <<"src">>))
            ),
            ?assertEqual(<<"C2G_DEL_FOR_ME">>, maps:get(<<"action">>, Reply)),
            receive
                {other_device, {journal_s2c_delete, ?UID, Delivery}} ->
                    ?assertEqual(<<"s2cdel:me">>, maps:get(event_id, Delivery))
            after 1000 -> ?assert(false)
            end,
            receive
                {journal_s2c_delete, _, _} -> ?assert(false)
            after 0 -> ok
            end,
            ?assertEqual(
                [
                    {Owner, {imboy_syn, list_by_uid, [?UID]}, [
                        {Owner, undefined}, {OtherDevice, undefined}
                    ]}
                ],
                meck:history(imboy_syn)
            )
        after
            meck:unload(imboy_syn),
            meck:unload(elib_async),
            exit(OtherDevice, kill)
        end
    end).

witness_unavailable_is_terminal_test() ->
    with_mocks(fun() -> witness_unavailable_is_terminal_test_body() end).

witness_unavailable_is_terminal_test_body() ->
    meck:expect(imboy_journal, append_s2c_delete, 6, fun(_, _, _, _, _, _) ->
        {ok, {error, delete_source_witness_unavailable}, ?LEADER}
    end),
    {reply, Reply} = msg_journal_s2c_delete:handle(
        <<"C2G_DEL_EVERYONE">>,
        <<"m-1">>,
        ?UID,
        with_auth(frame(<<"C2G_DEL_EVERYONE">>, ?GID, <<"old">>))
    ),
    ?assertEqual(<<"not_deletable">>, rejection(Reply)),
    ?assertEqual(false, maps:get(<<"retryable">>, Reply)).

unavailable_dependency_is_retryable_test() ->
    with_mocks(fun() -> unavailable_dependency_is_retryable_test_body() end).

unavailable_dependency_is_retryable_test_body() ->
    meck:expect(imboy_journal, partition_cutover, 2, fun(_, _) -> {error, no_leader} end),
    {reply, Reply} = msg_journal_s2c_delete:handle(
        <<"C2G_DEL_EVERYONE">>,
        <<"m-1">>,
        ?UID,
        with_auth(frame(<<"C2G_DEL_EVERYONE">>, ?GID, <<"src">>))
    ),
    ?assertEqual(<<"conversation_unavailable">>, rejection(Reply)),
    ?assertEqual(true, maps:get(<<"retryable">>, Reply)).

rejection(Reply) ->
    maps:get(<<"reason">>, Reply).

%% Each case reprograms part of the Journal wire, so it gets a fresh mock set.
with_mocks(Fun) ->
    Prior = application:get_env(imboy, env),
    try
        setup(),
        Fun()
    after
        cleanup(ok),
        case Prior of
            undefined -> application:unset_env(imboy, env);
            {ok, Value} -> application:set_env(imboy, env, Value)
        end
    end.

%% ===================================================================
%% Committed event
%% ===================================================================

body() ->
    #{
        action => <<"C2G_DEL_EVERYONE">>,
        actor => ?UID,
        scope => ?GID,
        target => <<"src">>,
        recipients => [?UID, ?PEER],
        source_partition => <<"c2g:21">>,
        source_seq => 7,
        source_epoch => 4,
        source_index => 70,
        tenant => ?TENANT
    }.

event() ->
    #{
        event_type => <<"message.s2c.delete.v1">>,
        payload => term_to_binary(body(), [deterministic, {minor_version, 2}])
    }.

decode_event_roundtrip_test() ->
    {ok, Decoded} = msg_journal_s2c_delete:decode_event(3, event()),
    ?assertEqual(<<"C2G_DEL_EVERYONE">>, maps:get(action, Decoded)),
    ?assertEqual([?UID, ?PEER], maps:get(recipients, Decoded)),
    ?assertEqual(7, maps:get(source_seq, Decoded)),
    ?assertEqual(3, maps:get(partition_seq, Decoded)).

decode_event_rejects_foreign_type_test() ->
    ?assertEqual(
        {error, invalid_event},
        msg_journal_s2c_delete:decode_event(1, (event())#{event_type => <<"other">>})
    ).

envelope_keeps_legacy_shape_test() ->
    {ok, Decoded} = msg_journal_s2c_delete:decode_event(3, event()),
    Frame = msg_journal_s2c_delete:envelope(?PEER, Decoded#{event_id => <<"s2cdel:abc">>}),
    ?assertEqual(<<"S2C">>, maps:get(<<"type">>, Frame)),
    ?assertEqual(<<"C2G_DEL_EVERYONE">>, maps:get(<<"action">>, Frame)),
    ?assertEqual(?PEER, maps:get(<<"to">>, Frame)),
    ?assertEqual(?UID, maps:get(<<"from">>, Frame)),
    ?assertEqual(
        #{<<"old_msg_id">> => <<"src">>, <<"gid">> => integer_to_binary(?GID)},
        maps:get(<<"payload">>, Frame)
    ),
    ?assertEqual(<<"s2cdel:abc">>, maps:get(<<"journal_event_id">>, Frame)),
    ?assertEqual(3, maps:get(<<"s2c_seq">>, Frame)).

frame_requires_the_owning_socket_test() ->
    with_mocks(fun frame_requires_the_owning_socket_test_body/0).

frame_requires_the_owning_socket_test_body() ->
    meck:expect(msg_journal_ws_session, proof, 1, fun(_) -> {error, unavailable} end),
    {ok, Decoded} = msg_journal_s2c_delete:decode_event(3, event()),
    ?assertEqual(
        {error, unavailable},
        msg_journal_s2c_delete:frame(?PEER, Decoded, #{current_uid => ?PEER})
    ).

group_delete_frame_checks_recipient_generation_test() ->
    with_mocks(fun() ->
        {ok, Body} = msg_journal_s2c_delete:decode_event(3, event()),
        State = #{current_uid => ?UID},
        meck:expect(imboy_journal, check_s2c_group_recipient, fun(?GID, 4, 70, _, _) ->
            {ok, {error, group_delivery_denied}, ?LEADER}
        end),
        ?assertEqual({error, unavailable}, msg_journal_s2c_delete:frame(?UID, Body, State)),
        meck:expect(imboy_journal, check_s2c_group_recipient, fun(?GID, 4, 70, _, _) ->
            {ok, ok, ?LEADER}
        end),
        ?assertMatch({ok, _}, msg_journal_s2c_delete:frame(?UID, Body, State))
    end).

%% ===================================================================
%% Projection
%% ===================================================================

with_projection(Fun) ->
    setup_projection(),
    try
        Fun()
    after
        cleanup_projection(ok)
    end.

setup_projection() ->
    meck:new(elib_pg, [non_strict, no_link, passthrough]),
    ok.

cleanup_projection(_) ->
    unload_if_mocked(elib_pg),
    ok.

delete_event(Action, Scope, Target) ->
    Body = #{
        action => Action,
        actor => ?UID,
        scope => Scope,
        target => Target,
        recipients => [?UID],
        source_partition => <<"c2g:21">>,
        source_seq => 7,
        source_epoch => 1,
        tenant => ?TENANT
    },
    Id = expected(?TENANT, 1, Action, ?UID, Scope, Target),
    #{
        event_type => <<"message.s2c.delete.v1">>,
        schema_version => 1,
        event_id => Id,
        idempotency_key => Id,
        partition_key => <<"s2cdel:c2g:21">>,
        payload => term_to_binary(Body, [deterministic, {minor_version, 2}])
    }.

expected(Tenant, Epoch, Action, Actor, Scope, Target) ->
    Hash = crypto:hash(
        sha256,
        term_to_binary(
            {Tenant, Epoch, Action, Actor, Scope, Target},
            [deterministic, {minor_version, 2}]
        )
    ),
    <<"s2cdel:", (binary:encode_hex(Hash))/binary>>.

expect_delete(Fun) ->
    meck:expect(elib_pg, execute, 3, fun(conn, Sql, Params) ->
        Fun(Sql, Params),
        {ok, 1}
    end).

projection_deletes_c2c_row_test() ->
    with_projection(fun projection_deletes_c2c_row_test_body/0).

projection_deletes_c2c_row_test_body() ->
    expect_delete(fun(Sql, Params) ->
        ?assert(binary:match(Sql, <<"msg_c2c">>) =/= nomatch),
        ?assert(binary:match(Sql, <<"msg_id = $1 AND from_id = $2">>) =/= nomatch),
        ?assertEqual([<<"src">>, ?UID], Params)
    end),
    ok = msg_journal_s2c_delete_projection:project(
        conn, <<"s2cdel:c2g:21">>, 1, delete_event(<<"C2C_DEL_EVERYONE">>, ?PEER, <<"src">>)
    ).

projection_deletes_c2g_row_test() ->
    with_projection(fun projection_deletes_c2g_row_test_body/0).

projection_deletes_c2g_row_test_body() ->
    expect_delete(fun(Sql, Params) ->
        ?assert(binary:match(Sql, <<"msg_c2g ">>) =/= nomatch),
        ?assertEqual([<<"src">>, ?UID], Params)
    end),
    ok = msg_journal_s2c_delete_projection:project(
        conn, <<"s2cdel:c2g:21">>, 1, delete_event(<<"C2G_DEL_EVERYONE">>, ?GID, <<"src">>)
    ).

projection_deletes_only_own_timeline_test() ->
    with_projection(fun projection_deletes_only_own_timeline_test_body/0).

projection_deletes_only_own_timeline_test_body() ->
    expect_delete(fun(Sql, Params) ->
        ?assert(binary:match(Sql, <<"msg_c2g_timeline">>) =/= nomatch),
        ?assertEqual([?UID, <<"src">>], Params)
    end),
    ok = msg_journal_s2c_delete_projection:project(
        conn, <<"s2cdel:c2g:21">>, 1, delete_event(<<"C2G_DEL_FOR_ME">>, ?GID, <<"src">>)
    ).

projection_rejects_rewritten_scope_test() ->
    with_projection(fun projection_rejects_rewritten_scope_test_body/0).

projection_rejects_rewritten_scope_test_body() ->
    Event = delete_event(<<"C2G_DEL_EVERYONE">>, ?GID, <<"src">>),
    Body = #{
        action => <<"C2G_DEL_EVERYONE">>,
        actor => ?UID,
        scope => ?GID + 1,
        target => <<"src">>,
        recipients => [?UID],
        source_partition => <<"c2g:21">>,
        source_seq => 7,
        source_epoch => 1,
        tenant => ?TENANT
    },
    Tampered = Event#{
        payload => term_to_binary(Body, [deterministic, {minor_version, 2}])
    },
    ?assertThrow(
        {rollback, invalid_s2c_delete_event},
        msg_journal_s2c_delete_projection:project(conn, <<"s2cdel:c2g:21">>, 1, Tampered)
    ).

projection_rejects_foreign_partition_test() ->
    with_projection(fun projection_rejects_foreign_partition_test_body/0).

projection_rejects_foreign_partition_test_body() ->
    Event = delete_event(<<"C2G_DEL_EVERYONE">>, ?GID, <<"src">>),
    ?assertThrow(
        {rollback, invalid_s2c_delete_event},
        msg_journal_s2c_delete_projection:project(conn, <<"s2cdel:c2g:99">>, 1, Event)
    ).

s2c_device_receipt_projects_verified_event_in_checkpoint_tx_test() ->
    with_mocks(fun() ->
        meck:new(msg_delivery_repo, [non_strict, no_link]),
        meck:new(elib_pg, [non_strict, no_link]),
        try
            Target = <<"s2cdel:target">>,
            Partition = <<"s2cack:0">>,
            Event = #{
                partition_key => Partition,
                partition_seq => 1,
                event_type => <<"sync.s2c_device_ack.v1">>,
                schema_version => 1,
                payload => term_to_binary({?TENANT, ?UID, ?DID, Target})
            },
            MsgId = msg_s2c_ds:deterministic_msg_id(Target, ?UID),
            meck:expect(elib_pg, abort, fun(Reason) -> throw(Reason) end),
            meck:expect(
                msg_delivery_repo,
                mark_acked_batch_tx,
                fun(conn, <<"s2c">>, [ProjectedId], ?UID, ?DID) ->
                    ?assertEqual(MsgId, ProjectedId),
                    {ok, 1}
                end
            ),
            meck:expect(imboy_journal, verify_s2c_device_ack, fun(_, _) ->
                {ok, {error, untrusted_s2c_receipt}, ?LEADER}
            end),
            ?assertThrow(
                {rollback, {s2c_device_receipt_not_verified, _}},
                msg_journal_s2c_device_receipt:project(conn, Partition, 1, Event)
            ),
            ?assertEqual(0, meck:num_calls(msg_delivery_repo, mark_acked_batch_tx, 5)),
            meck:expect(imboy_journal, verify_s2c_device_ack, fun(_, _) -> {ok, ok, ?LEADER} end),
            ?assertEqual(ok, msg_journal_s2c_device_receipt:project(conn, Partition, 1, Event)),
            ?assertEqual(1, meck:num_calls(msg_delivery_repo, mark_acked_batch_tx, 5))
        after
            meck:unload(elib_pg),
            meck:unload(msg_delivery_repo)
        end
    end).

offline_delete_page_skips_acknowledged_and_keeps_scan_cursor_test() ->
    with_mocks(fun() ->
        Auth = #{current_uid => ?UID, auth_did => ?DID},
        Partition = <<"s2cdel:c2g:21">>,
        Id = <<"s2cdel:new">>,
        Dropped = #{acknowledged => true, event_id => <<"s2cdel:done">>},
        Pending = #{
            acknowledged => false, event_id => Id, partition_key => Partition, partition_seq => 2
        },
        Stored = (event())#{event_id => Id, partition_key => Partition, partition_seq => 2},
        meck:expect(imboy_journal, s2c_replay_refs, fun(_, After, 64, _) ->
            case After of
                0 -> {ok, {ok, [Dropped], 10, true}, ?LEADER};
                10 -> {ok, {ok, [Pending], 20, false}, ?LEADER}
            end
        end),
        meck:expect(imboy_journal, get_event, fun(IdArg, _) ->
            ?assertEqual(Id, IdArg),
            {ok, {ok, Stored}, ?LEADER}
        end),
        meck:expect(imboy_journal, check_session_lease, fun(_, _) -> {ok, ok, ?LEADER} end),
        meck:expect(imboy_journal, check_s2c_group_recipient, fun(?GID, 4, 70, _, _) ->
            {ok, ok, ?LEADER}
        end),
        ?assertMatch(
            {ok, #{<<"list">> := [], <<"has_more">> := true, <<"next_cursor">> := <<"wal:10">>}},
            msg_journal_s2c_delete_offline:page(Auth, <<"wal:start">>, 100)
        ),
        ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
        ?assertMatch(
            {ok, #{
                <<"list">> := [#{<<"msg_id">> := Id, <<"payload">> := #{<<"gid">> := <<"21">>}}],
                <<"has_more">> := false,
                <<"next_cursor">> := <<"wal:start">>
            }},
            msg_journal_s2c_delete_offline:page(Auth, <<"wal:10">>, 100)
        ),
        meck:expect(imboy_journal, check_s2c_group_recipient, fun(?GID, 4, 70, _, _) ->
            {ok, {error, group_delivery_denied}, ?LEADER}
        end),
        ?assertEqual(
            {error, unavailable}, msg_journal_s2c_delete_offline:page(Auth, <<"wal:10">>, 100)
        ),
        ?assertEqual(
            {error, invalid_cursor}, msg_journal_s2c_delete_offline:page(Auth, <<"bad">>, 100)
        )
    end).

offline_wal_page_includes_verified_recipient_notice_test() ->
    with_mocks(fun() ->
        Auth = #{current_uid => ?UID, auth_did => ?DID},
        Id = <<"s2cnotice:fixture">>,
        Partition = <<"s2cnotice:00">>,
        Ref = #{
            acknowledged => false, event_id => Id, partition_key => Partition, partition_seq => 1
        },
        Event = Ref#{
            payload => iolist_to_binary(
                json:encode(#{
                    <<"from_id">> => 0, <<"action">> => <<"schedule_remind">>, <<"payload">> => #{}
                })
            )
        },
        MomentId = <<"s2cnotice:moment">>,
        MomentRef = Ref#{event_id := MomentId, partition_seq := 2},
        MomentEvent = MomentRef#{
            payload => iolist_to_binary(
                json:encode(#{
                    <<"from_id">> => 0,
                    <<"action">> => <<"moment_at">>,
                    <<"payload">> => #{<<"moment_id">> => 4, <<"author_uid">> => 8}
                })
            )
        },
        LaterMoment = <<"s2cnotice:later-moment">>,
        LaterRef = MomentRef#{event_id := LaterMoment, partition_seq := 3},
        meck:new(moment_post_repo, [passthrough, no_link]),
        try
            meck:expect(moment_post_repo, mention_visible, fun(4, 8, ?UID) ->
                {error, unavailable}
            end),
            meck:expect(imboy_journal, s2c_replay_refs, fun(_, 0, 64, _) ->
                {ok, {ok, [MomentRef, LaterRef, Ref], 3, false}, ?LEADER}
            end),
            meck:expect(imboy_journal, get_event, fun
                (Key, _) when Key =:= MomentId -> {ok, {ok, MomentEvent}, ?LEADER};
                (Key, _) when Key =:= LaterMoment ->
                    {ok, {ok, MomentEvent#{event_id := LaterMoment, partition_seq := 3}}, ?LEADER};
                (_, _) ->
                    {ok, {ok, Event}, ?LEADER}
            end),
            meck:expect(imboy_journal, check_session_lease, fun(_, _) -> {ok, ok, ?LEADER} end),
            meck:expect(imboy_journal, verify_recipient, fun(_, _) ->
                {ok, {ok, {?TENANT, ?UID}}, ?LEADER}
            end),
            ?assertMatch(
                {ok, #{
                    <<"list">> := [#{<<"msg_id">> := Id, <<"action">> := <<"schedule_remind">>}],
                    <<"retry_required">> := true
                }},
                msg_journal_s2c_delete_offline:page(Auth, <<"wal:start">>, 100)
            ),
            ?assertEqual(1, meck:num_calls(moment_post_repo, mention_visible, 3)),
            meck:expect(imboy_journal, verify_recipient, fun(_, _) ->
                {ok, {ok, {?TENANT, ?PEER}}, ?LEADER}
            end),
            ?assertEqual(
                {error, unavailable},
                msg_journal_s2c_delete_offline:page(Auth, <<"wal:start">>, 100)
            )
        after
            meck:unload(moment_post_repo)
        end
    end).

offline_pg_down_deferred_edit_preserves_other_notices_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun offline_pg_down_deferred_edit_preserves_other_notices/0)
    end}.

offline_pg_down_deferred_edit_preserves_other_notices() ->
    with_mocks(fun() ->
        Auth = #{current_uid => ?UID, auth_did => ?DID},
        Id = <<"s2cnotice:personal-group">>,
        Reminder = <<"s2cnotice:reminder">>,
        Edit = <<"s2cnotice:deferred-group-edit">>,
        Partition = <<"s2cnotice:00">>,
        Ref = #{
            acknowledged => false, event_id => Id, partition_key => Partition, partition_seq => 1
        },
        ReminderRef = Ref#{event_id := Reminder, partition_seq := 2},
        EditRef = Ref#{event_id := Edit, partition_seq := 1},
        GroupRef = Ref#{partition_seq := 2},
        LaterReminder = ReminderRef#{partition_seq := 3},
        Group = #{
            <<"gid">> => 12,
            <<"notice_member_generation">> => 1,
            <<"notice_personal_epoch">> => 3,
            <<"notice_id">> => 44,
            <<"publisher_id">> => 8,
            <<"body">> => <<"old">>
        },
        Encode = fun(Action, Payload) ->
            iolist_to_binary(
                json:encode(#{
                    <<"from_id">> => 0, <<"action">> => Action, <<"payload">> => Payload
                })
            )
        end,
        GroupEvent = GroupRef#{payload => Encode(<<"group_notice_published">>, Group)},
        ReminderEvent = LaterReminder#{payload => Encode(<<"schedule_remind">>, #{})},
        EditEvent = EditRef#{
            payload => Encode(<<"group_edit">>, #{
                <<"gid">> => 12,
                <<"notice_member_generation">> => 1,
                <<"group_edit_epoch">> => 3,
                <<"group_edit_member_version">> => 1,
                <<"group_edit_revision">> => <<"8">>,
                <<"title">> => <<"private">>
            })
        },
        pure_mock_fixture:with_mocks(
            [
                {group_history_access_repo, [
                    {authorize_strict, 2, fun(_, _) -> error(unexpected_pg_read) end}
                ]},
                {msg_journal_c2g_cutover_repo, [
                    {current_member, 3, fun(12, ?UID, 3) -> ok end},
                    {current_member, 4, fun(_, _, _, _) -> error(unexpected_group_edit_lookup) end}
                ]}
            ],
            fun() ->
                meck:expect(imboy_journal, s2c_replay_refs, fun(_, 0, 64, _) ->
                    {ok, {ok, [EditRef, GroupRef, LaterReminder], 3, false}, ?LEADER}
                end),
                meck:expect(imboy_journal, get_event, fun
                    (Key, _) when Key =:= Id -> {ok, {ok, GroupEvent}, ?LEADER};
                    (Key, _) when Key =:= Reminder -> {ok, {ok, ReminderEvent}, ?LEADER};
                    (Key, _) when Key =:= Edit -> {ok, {ok, EditEvent}, ?LEADER}
                end),
                meck:expect(imboy_journal, check_session_lease, fun(_, _) -> {ok, ok, ?LEADER} end),
                meck:expect(imboy_journal, verify_recipient, fun(_, _) ->
                    {ok, {ok, {?TENANT, ?UID}}, ?LEADER}
                end),
                {ok, #{
                    <<"list">> := [
                        #{<<"msg_id">> := Id, <<"payload">> := Refresh},
                        #{<<"msg_id">> := Reminder}
                    ],
                    <<"next_cursor">> := <<"wal:start">>,
                    <<"retry_required">> := true
                }} =
                    msg_journal_s2c_delete_offline:page(Auth, <<"wal:start">>, 100, false),
                ?assertNot(maps:is_key(<<"body">>, Refresh)),
                ?assertEqual(0, meck:num_calls(msg_journal_c2g_cutover_repo, current_member, 4)),
                ?assertEqual(0, meck:num_calls(group_history_access_repo, authorize_strict, 2))
            end
        )
    end).

offline_group_edit_requires_scope_and_exact_member_test_() ->
    {timeout, 35, fun() ->
        pure_mock_fixture:run(fun offline_group_edit_requires_scope_and_exact_member/0)
    end}.

offline_group_edit_requires_scope_and_exact_member() ->
    with_mocks(fun() ->
        Original = application:get_env(imboy, journal_lease_tenant),
        application:set_env(imboy, journal_lease_tenant, {dedicated, ?TENANT}),
        Edit = #{
            <<"gid">> => 12,
            <<"group_edit_epoch">> => 3,
            <<"group_edit_member_version">> => 7,
            <<"group_edit_revision">> => <<"8">>,
            <<"group_edit_standalone">> => true,
            <<"title">> => <<"private">>
        },
        try
            pure_mock_fixture:with_mocks(
                [
                    {msg_journal_c2g_cutover_repo, [
                        {current_member, 4, fun
                            (12, ?UID, 3, 7) -> ok;
                            (12, ?UID, 3, 6) -> {error, denied}
                        end}
                    ]}
                ],
                fun() ->
                    meck:expect(imboy_journal, personal_group_scope_ready, fun(?TENANT, 12, 3, _) ->
                        {ok, {ok, true}, ?LEADER}
                    end),
                    {error, deferred} = msg_journal_s2c_notice:group_edit_offline_payload(
                        Edit#{<<"group_edit_standalone">> := false}, ?UID
                    ),
                    ?assertEqual(0, meck:num_calls(imboy_journal, personal_group_scope_ready, 4)),
                    {ok, false} = msg_journal_s2c_notice:group_edit_offline_payload(
                        Edit#{<<"group_edit_member_version">> := 6}, ?UID
                    ),
                    {ok, #{<<"gid">> := <<"12">>, <<"title">> := <<"private">>} = Public} =
                        msg_journal_s2c_notice:group_edit_offline_payload(Edit, ?UID),
                    ?assertNot(maps:is_key(<<"group_edit_standalone">>, Public)),
                    meck:expect(imboy_journal, personal_group_scope_ready, fun(_, _, _, _) ->
                        erlang:error(undef)
                    end),
                    ?assertEqual(
                        {error, group_edit_scope_unavailable},
                        msg_journal_s2c_notice:group_edit_offline_payload(Edit, ?UID)
                    )
                end
            )
        after
            case Original of
                {ok, Value} -> application:set_env(imboy, journal_lease_tenant, Value);
                undefined -> application:unset_env(imboy, journal_lease_tenant)
            end
        end
    end).

delete_projection_never_redelivers_pg_copy_test() ->
    Modules = [msg_store_repo, msg_store_ds, elib_pg, message_ds],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    try
        meck:expect(msg_store_repo, stage_s2c_tx, 7, {ok, 1}),
        meck:expect(msg_store_ds, enqueue, 3, ok),
        meck:expect(elib_pg, after_commit, fun(_, _, F) -> F() end),
        meck:expect(message_ds, assemble_msg, 8, #{}),
        meck:expect(message_ds, send_next, 4, ok),
        Key = <<"s2cdel:", (binary:copy(<<"A">>, 64))/binary>>,
        Action = <<"C2G_DEL_EVERYONE">>,
        ok = msg_s2c_ds:send_tx(self(), 1, [2], Action, #{}, Key),
        ?assertEqual(1, meck:num_calls(msg_store_repo, stage_s2c_tx, '_')),
        ?assertEqual(1, meck:num_calls(msg_store_ds, enqueue, '_')),
        ?assertEqual(0, meck:num_calls(message_ds, send_next, '_')),
        ok = msg_s2c_ds:send_tx(self(), 1, [2], Action, #{}, <<"other-effect">>),
        ?assertEqual(1, meck:num_calls(message_ds, send_next, '_'))
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

unload_if_mocked(Module) ->
    try
        meck:unload(Module)
    catch
        error:{not_mocked, Module} -> ok
    end.
