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
    _ = (catch meck:unload(msg_journal_c2c_lease_cache)),
    _ = (catch meck:unload(msg_journal_ws_session)),
    _ = (catch meck:unload(imboy_journal)),
    meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    meck:new(msg_journal_ws_session, [non_strict, no_link, passthrough]),
    meck:new(msg_journal_c2c_lease_cache, [non_strict, no_link, passthrough]),
    meck:expect(imboy_journal, partition_cutover, 2, fun(_P, _T) ->
        {ok, {ok, #{cutover_epoch => 4}}, ?LEADER}
    end),
    meck:expect(imboy_journal, get_event, 2, fun(_Id, _T) -> {error, not_found} end),
    meck:expect(msg_journal_ws_session, proof, 1, fun(_) ->
        {ok, #{
            actor => ?UID, tenant => ?TENANT, device => ?DID, session => <<"s">>, aud => session
        }}
    end),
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
    _ = (catch meck:unload(msg_journal_c2c_lease_cache)),
    _ = (catch meck:unload(msg_journal_ws_session)),
    _ = (catch meck:unload(imboy_journal)),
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
    ?assertEqual(<<"s2cdel:c2g:21">>, maps:get(<<"partition_key">>, Reply)).

for_me_delete_does_not_fan_out_test() ->
    with_mocks(fun() -> for_me_delete_does_not_fan_out_test_body() end).

for_me_delete_does_not_fan_out_test_body() ->
    Self = self(),
    meck:expect(imboy_journal, get_event, 2, fun(_, _) ->
        Self ! fanned_out,
        {error, not_found}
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
        fanned_out -> ?assert(false)
    after 100 -> ok
    end.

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
    setup(),
    try
        Fun()
    after
        cleanup(ok)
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
    ?assertEqual(#{<<"old_msg_id">> => <<"src">>}, maps:get(<<"payload">>, Frame)),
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
    _ = (catch meck:unload(elib_pg)),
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
