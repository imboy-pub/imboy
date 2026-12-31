-module(organization_direct_conversation_message_tests).
-moduledoc """
Unit tests for organization direct conversation message admission.

The organization row lookup, membership gate, lease and Journal writer are
mocked at their boundaries; the plaintext context builder, event encoder,
sequence mapping and S2C reply assembly run the real code.
""".

-include_lib("eunit/include/eunit.hrl").

-define(KIND, <<"organization_direct">>).
-define(ORG, 9001).
-define(CONV, 424242).
-define(SENDER, 101).
-define(PEER, 202).

-define(LOGIC, organization_direct_conversation_message_logic).

plaintext_default_build_is_accepted_with_conversation_keys_test() ->
    with_mocks(fun() ->
        put(configured_required, {ok, false}),
        Data = base_data(),
        ?assertEqual(
            ok, ?LOGIC:send(<<"org-msg-1">>, ?SENDER, <<"202">>, ?PEER, Data)
        ),
        Context = get(captured_context),
        ?assertEqual(?KIND, maps:get(conversation_kind, Context)),
        ?assertEqual(?CONV, maps:get(conversation_id, Context)),
        ?assertEqual(null, maps:get(e2ee, Context)),
        ?assertEqual(<<"text">>, maps:get(msg_type, Context)),
        ?assertEqual(?SENDER, maps:get(from_id, Context)),
        ?assertEqual(?PEER, maps:get(to_id, Context)),
        ?assertEqual(
            true,
            is_binary(maps:get(payload_json, Context)) andalso
                byte_size(maps:get(payload_json, Context)) > 0
        ),
        ?assertEqual(
            1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
        ),
        assert_ack(<<"org-msg-1">>)
    end).

encrypted_deployment_accepts_e2ee_envelope_test() ->
    with_mocks(fun() ->
        put(configured_required, {ok, true}),
        Data = encrypted_data(),
        ?assertEqual(
            ok, ?LOGIC:send(<<"org-enc-1">>, ?SENDER, <<"202">>, ?PEER, Data)
        ),
        assert_ack(<<"org-enc-1">>),
        Context = get(captured_context),
        ?assertEqual(?KIND, maps:get(conversation_kind, Context)),
        ?assertEqual(?CONV, maps:get(conversation_id, Context)),
        ?assertEqual(maps:get(<<"e2ee">>, Data), maps:get(e2ee, Context)),
        ?assertEqual(<<>>, maps:get(payload_json, Context)),
        ?assertEqual(
            1, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
        )
    end).

encrypted_attachments_are_admitted_without_an_outer_payload_test() ->
    %% The two independent cases exercise identical mocked boundaries. Install
    %% them once under the unchanged EUnit timer, and reset per-case state.
    with_mocks(fun() ->
        lists:foreach(
            fun(Type) ->
                put_defaults(),
                MsgId = <<"org-attachment-", Type/binary>>,
                Data = attachment_data(Type),
                ?assertEqual(ok, ?LOGIC:send(MsgId, ?SENDER, <<"202">>, ?PEER, Data)),
                assert_ack(MsgId),
                Context = get(captured_context),
                ?assertEqual(Type, maps:get(msg_type, Context)),
                ?assertEqual(<<>>, maps:get(payload_json, Context)),
                ?assertEqual(?CONV, maps:get(conversation_id, Context)),
                ?assertEqual(maps:get(<<"e2ee">>, Data), maps:get(e2ee, Context))
            end,
            [<<"file">>, <<"image">>]
        ),
        ?assertEqual(2, meck:num_calls(msg_journal_writer, append_context_with_lease, 4))
    end).

attachments_with_visible_payload_are_rejected_test() ->
    with_mocks(fun() ->
        Data = (attachment_data(<<"file">>))#{<<"payload">> => <<"plain">>},
        {reply, Reply} = ?LOGIC:send(<<"org-attachment">>, ?SENDER, <<"202">>, ?PEER, Data),
        ?assertEqual(<<"policy_violation">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(undefined, get(captured_context))
    end).

attachment_data(Type) ->
    Base = encrypted_data(),
    Envelope = maps:get(<<"e2ee">>, Base),
    Base#{
        <<"msg_type">> => Type,
        <<"e2ee">> => Envelope#{<<"meta_version">> => 3}
    }.

encrypted_deployment_rejects_plaintext_test() ->
    with_mocks(fun() ->
        put(configured_required, {ok, true}),
        Data = base_data(),
        {reply, Reply} = ?LOGIC:send(<<"org-plain-1">>, ?SENDER, <<"202">>, ?PEER, Data),
        ?assertEqual(<<"policy_violation">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(
            <<"encrypted_message_required">>,
            maps:get(<<"reason">>, maps:get(<<"payload">>, Reply))
        ),
        ?assertEqual(undefined, get(captured_context)),
        ?assertEqual(
            0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
        )
    end).

disabled_feature_with_forced_policy_never_downgrades_test() ->
    with_mocks(fun() ->
        put(encrypted_allowed, false),
        put(configured_required, {ok, true}),
        {reply, Plain} = ?LOGIC:send(<<"forced-plain">>, ?SENDER, <<"202">>, ?PEER, base_data()),
        ?assertEqual(
            <<"encrypted_message_required">>, maps:get(<<"reason">>, maps:get(<<"payload">>, Plain))
        ),
        {reply, Enc} = ?LOGIC:send(
            <<"forced-encrypted">>, ?SENDER, <<"202">>, ?PEER, encrypted_data()
        ),
        ?assertEqual(<<"e2ee_disabled">>, maps:get(<<"reason">>, maps:get(<<"payload">>, Enc))),
        ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4))
    end).

unavailable_raw_policy_fails_closed_test() ->
    with_mocks(fun() ->
        put(configured_required, {error, policy_snapshot_unavailable}),
        {reply, Reply} = ?LOGIC:send(
            <<"org-unknown-policy">>, ?SENDER, <<"202">>, ?PEER, base_data()
        ),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4))
    end).

plain_org_attachments_use_confirmed_organization_scope_and_canonical_event_test() ->
    with_mocks(fun() ->
        put(encrypted_allowed, false),
        lists:foreach(
            fun(Type) ->
                Id = <<"org-plain-", Type/binary>>,
                Data = (base_data())#{
                    <<"msg_type">> => Type,
                    <<"payload">> => #{<<"uri">> => <<"u101/org_dm/fake.bin">>, <<"size">> => 42}
                },
                ?assertEqual(ok, ?LOGIC:send(Id, ?SENDER, <<"202">>, ?PEER, Data)),
                assert_ack(Id),
                Context = get(captured_context),
                ?assertEqual(?KIND, maps:get(conversation_kind, Context)),
                ?assertEqual(?CONV, maps:get(conversation_id, Context)),
                ?assertEqual(Type, maps:get(msg_type, Context)),
                ?assertEqual(null, maps:get(e2ee, Context))
            end,
            [<<"image">>, <<"file">>]
        ),
        ?assertEqual(
            2, meck:num_calls(organization_direct_conversation_attachment_logic, admit, 5)
        ),
        ?assertEqual(
            2, meck:num_calls(msg_journal_writer, append_context_with_lease_and_revisions, 5)
        ),
        put(attachment_admit, false),
        Bad = (base_data())#{
            <<"msg_type">> => <<"file">>,
            <<"payload">> => #{<<"uri">> => <<"u101/c2c/wrong.bin">>, <<"size">> => 42}
        },
        {reply, Reply} = ?LOGIC:send(<<"org-unconfirmed">>, ?SENDER, <<"202">>, ?PEER, Bad),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(
            2, meck:num_calls(msg_journal_writer, append_context_with_lease_and_revisions, 5)
        )
    end).

same_org_attachment_retry_does_not_redeliver_and_revoked_reference_cannot_reauthorise_test() ->
    with_mocks(fun() ->
        put(encrypted_allowed, false),
        put(run_async, true),
        Data = (base_data())#{
            <<"msg_type">> => <<"file">>,
            <<"payload">> => #{<<"uri">> => <<"u101/org_dm/confirmed.bin">>, <<"size">> => 42}
        },
        Id = <<"org-stable-invite-file">>,
        ?assertEqual(ok, ?LOGIC:send(Id, ?SENDER, <<"202">>, ?PEER, Data)),
        assert_ack(Id),
        ?assertEqual(1, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
        [{_, {msg_journal_c2c_delivery, after_append, [_, DeliveredEvent, _]}, _}] =
            meck:history(msg_journal_c2c_delivery),
        Guards = attachment_guards(),
        ?assertEqual(true, maps:get(revision_preconditions_required, DeliveredEvent)),
        ?assertEqual(
            crypto:hash(
                sha256,
                term_to_binary(lists:sort(Guards), [deterministic, {minor_version, 2}])
            ),
            maps:get(revision_precondition_digest, DeliveredEvent)
        ),
        put(append_result, {ok, duplicate, partition(), 105}),
        ?assertEqual(ok, ?LOGIC:send(Id, ?SENDER, <<"202">>, ?PEER, Data)),
        assert_ack(Id),
        ?assertEqual(1, meck:num_calls(msg_journal_c2c_delivery, after_append, 3)),
        put(attachment_admit, false),
        {reply, Reply} = ?LOGIC:send(Id, ?SENDER, <<"202">>, ?PEER, Data),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(
            2, meck:num_calls(msg_journal_writer, append_context_with_lease_and_revisions, 5)
        ),
        ?assertEqual(1, meck:num_calls(msg_journal_c2c_delivery, after_append, 3))
    end).

attachment_guard_rejection_never_falls_back_to_old_append_test() ->
    with_mocks(fun() ->
        put(encrypted_allowed, false),
        Data = (base_data())#{
            <<"msg_type">> => <<"file">>,
            <<"payload">> => #{<<"uri">> => <<"u101/org_dm/confirmed.bin">>, <<"size">> => 42}
        },
        %% The caller obtained the old membership guard, then a mutation won the
        %% Ra order before the guarded append. No old writer retry is permitted.
        put(append_result, {error, revision_precondition_failed}),
        {reply, Reply} = ?LOGIC:send(<<"org-interposed">>, ?SENDER, <<"202">>, ?PEER, Data),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(attachment_guards(), get(captured_guards)),
        ?assertEqual(0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)),
        ?assertEqual(
            1, meck:num_calls(msg_journal_writer, append_context_with_lease_and_revisions, 5)
        ),
        ?assertEqual(0, meck:num_calls(msg_journal_c2c_delivery, after_append, 3))
    end).

malformed_selection_never_downgrades_to_personal_test() ->
    with_mocks(fun() ->
        NoKind = maps:remove(<<"conversation_kind">>, base_data()),
        {reply, Reply1} = ?LOGIC:send(<<"org-bad-1">>, ?SENDER, <<"202">>, ?PEER, NoKind),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply1)),
        NoId = maps:remove(<<"conversation_id">>, base_data()),
        {reply, Reply2} = ?LOGIC:send(<<"org-bad-2">>, ?SENDER, <<"202">>, ?PEER, NoId),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply2)),
        BadKind = (base_data())#{<<"conversation_kind">> => <<"personal">>},
        {reply, Reply3} = ?LOGIC:send(<<"org-bad-3">>, ?SENDER, <<"202">>, ?PEER, BadKind),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply3)),
        ?assertEqual(undefined, get(captured_context))
    end).

revoked_member_is_denied_test() ->
    with_mocks(fun() ->
        put(admit_result, {error, revoked}),
        {reply, Reply} = ?LOGIC:send(<<"org-denied-1">>, ?SENDER, <<"202">>, ?PEER, base_data()),
        ?assertEqual(<<"organization_boundary_violation">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(undefined, get(captured_context)),
        ?assertEqual(
            0, meck:num_calls(msg_journal_writer, append_context_with_lease, 4)
        )
    end).

conversation_pair_mismatch_is_denied_test() ->
    with_mocks(fun() ->
        put(pair_org, not_found),
        {reply, Reply} = ?LOGIC:send(<<"org-denied-2">>, ?SENDER, <<"202">>, ?PEER, base_data()),
        ?assertEqual(<<"organization_boundary_violation">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(undefined, get(captured_context))
    end).

pair_lookup_failure_is_unavailable_test() ->
    with_mocks(fun() ->
        put(pair_org, {error, unavailable}),
        {reply, Reply} = ?LOGIC:send(<<"org-unavail-1">>, ?SENDER, <<"202">>, ?PEER, base_data()),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(undefined, get(captured_context))
    end).

lease_fence_mismatch_clears_only_this_conversation_test() ->
    with_mocks(fun() ->
        put(append_result, {error, lease_fence_mismatch}),
        {reply, Reply} = ?LOGIC:send(<<"org-fence-1">>, ?SENDER, <<"202">>, ?PEER, base_data()),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"action">>, Reply)),
        ?assertEqual(1, get(captured_clear)),
        ?assertEqual(1, meck:num_calls(organization_direct_conversation_lease_ds, clear, 3))
    end).

new_commit_records_body_free_send_audit_test() ->
    with_mocks(fun() ->
        put(run_async, true),
        ?assertEqual(
            ok, ?LOGIC:send(<<"org-audit-1">>, ?SENDER, <<"202">>, ?PEER, base_data())
        ),
        assert_ack(<<"org-audit-1">>),
        ?assertEqual(
            {
                ?ORG,
                ?CONV,
                <<"message.send">>,
                ?SENDER,
                ?PEER,
                accepted,
                null,
                #{<<"msg_id">> => <<"org-audit-1">>}
            },
            get(captured_audit)
        ),
        {_, _, _, _, _, _, _, Extra} = get(captured_audit),
        ?assertEqual(false, maps:is_key(<<"text">>, Extra)),
        ?assertEqual(false, maps:is_key(<<"payload">>, Extra)),
        ?assertEqual(false, maps:is_key(<<"e2ee">>, Extra))
    end).

new_commit_schedules_constant_body_push_once_test() ->
    with_mocks(fun() ->
        put(run_async, true),
        ?assertEqual(
            ok, ?LOGIC:send(<<"org-push-1">>, ?SENDER, <<"202">>, ?PEER, base_data())
        ),
        assert_ack(<<"org-push-1">>),
        ?assertEqual(
            {?PEER, ?ORG, ?CONV, <<"org-push-1">>},
            get(captured_push)
        ),
        ?assertEqual(1, meck:num_calls(push_notification_logic, notify_organization_direct, 6))
    end).

%%%===================================================================
%%% Helpers
%%%===================================================================

assert_ack(MsgId) ->
    receive
        {journal_commit_ack, Ack} ->
            ?assertEqual(MsgId, maps:get(<<"id">>, Ack)),
            ?assertEqual(55, maps:get(<<"conv_seq">>, Ack))
    after 100 ->
        error(missing_journal_commit_ack)
    end.

with_mocks(Fun) ->
    Mods = [
        {organization_direct_conversation_repo, [non_strict, no_link]},
        {organization_direct_conversation_access_ds, [non_strict, no_link]},
        {organization_direct_conversation_attachment_logic, [non_strict, no_link]},
        {organization_direct_conversation_lease_ds, [non_strict, no_link]},
        {msg_journal_writer, [passthrough, no_link]},
        {msg_c2c_logic, [passthrough, no_link]},
        {imboy_policy, [passthrough, no_link]},
        {elib_async, [non_strict, no_link]},
        {billing_meter, [non_strict, no_link]},
        {push_notification_logic, [non_strict, no_link]},
        {msg_journal_c2c_delivery, [non_strict, no_link]},
        {organization_direct_conversation_audit, [non_strict, no_link]}
    ],
    lists:foreach(fun({Mod, _}) -> _ = code:ensure_loaded(Mod) end, Mods),
    lists:foreach(fun({Mod, Opts}) -> meck:new(Mod, Opts) end, Mods),
    try
        put_defaults(),
        expect_all(),
        Fun()
    after
        lists:foreach(fun({Mod, _}) -> catch meck:unload(Mod) end, Mods),
        lists:foreach(
            fun(Key) -> erase(Key) end,
            [
                configured_required,
                encrypted_allowed,
                attachment_admit,
                pair_org,
                admit_result,
                cutover_result,
                lease_result,
                append_result,
                captured_context,
                captured_guards,
                captured_clear,
                run_async,
                captured_push,
                captured_audit
            ]
        )
    end.

put_defaults() ->
    put(configured_required, {ok, false}),
    put(encrypted_allowed, true),
    put(attachment_admit, {ok, attachment_guards()}),
    put(pair_org, {ok, ?ORG}),
    put(admit_result, {ok, #{sender => #{}, peer => #{}}}),
    put(cutover_result, {journal, mapping()}),
    put(lease_result, {ok, {#{proof => #{}}, <<0:256>>}, proof()}),
    put(append_result, {ok, new, partition(), 105}),
    put(captured_context, undefined),
    put(captured_guards, undefined),
    put(captured_clear, 0),
    put(run_async, false),
    put(captured_push, undefined),
    put(captured_audit, undefined).

expect_all() ->
    meck:expect(organization_direct_conversation_repo, pair_organization, fun(_, _, _) ->
        get(pair_org)
    end),
    meck:expect(organization_direct_conversation_access_ds, conversation_org, fun(_, _, _) ->
        get(pair_org)
    end),
    meck:expect(organization_direct_conversation_access_ds, admit, fun(_, _, _) ->
        get(admit_result)
    end),
    meck:expect(organization_direct_conversation_lease_ds, get, fun(_, _, _, _) ->
        get(lease_result)
    end),
    meck:expect(organization_direct_conversation_lease_ds, clear, fun(_, _, _) ->
        put(captured_clear, get(captured_clear) + 1),
        ok
    end),
    meck:expect(msg_c2c_logic, journal_cutover_route, fun(_, _) ->
        get(cutover_result)
    end),
    meck:expect(msg_journal_writer, append_context_with_lease, fun(
        Context, _Epoch, _Proof, _Timeout
    ) ->
        put(captured_context, Context),
        get(append_result)
    end),
    meck:expect(msg_journal_writer, append_context_with_lease_and_revisions, fun(
        Context, _Epoch, _Proof, Guards, _Timeout
    ) ->
        put(captured_context, Context),
        put(captured_guards, Guards),
        get(append_result)
    end),
    meck:expect(imboy_policy, cached_configured_encryption_required, fun() ->
        get(configured_required)
    end),
    meck:expect(imboy_policy, validate_e2ee_frame, fun(Type, Action, E2EE) ->
        case
            get(encrypted_allowed) orelse
                (Type =/= <<"e2ee">> andalso Type =/= <<"e2ee_room_key">> andalso
                    Action =/= <<"e2ee_room_key">> andalso E2EE =:= null)
        of
            true -> ok;
            false -> {error, <<"e2ee_disabled">>}
        end
    end),
    meck:expect(organization_direct_conversation_attachment_logic, admit, fun(
        ?ORG, ?CONV, ?SENDER, ?PEER, _
    ) ->
        get(attachment_admit)
    end),
    meck:expect(elib_async, async, fun(Fun) ->
        case get(run_async) of
            true -> Fun();
            _ -> ok
        end
    end),
    meck:expect(billing_meter, meter, fun(_, _) -> ok end),
    meck:expect(push_notification_logic, notify_organization_direct, fun(
        User, Org, Conv, MsgId, _Sender, AcceptedAtMs
    ) ->
        ?assert(is_integer(AcceptedAtMs) andalso AcceptedAtMs > 0),
        put(captured_push, {User, Org, Conv, MsgId}),
        ok
    end),
    meck:expect(msg_journal_c2c_delivery, after_append, fun(_, _, _) -> ok end),
    meck:expect(organization_direct_conversation_audit, record, fun(
        Org, Conv, Action, Actor, Peer, Result, Reason, Extra
    ) ->
        put(captured_audit, {Org, Conv, Action, Actor, Peer, Result, Reason, Extra}),
        ok
    end).

mapping() ->
    #{
        <<"partition_key">> => partition(),
        cutover_epoch => 7,
        journal_start_seq => 100,
        conv_start_seq => 50
    }.

partition() ->
    <<"c2c:101:202">>.

attachment_guards() ->
    [
        {<<"organization-member:9001:101">>, 7, <<"member">>},
        {<<"organization-member:9001:202">>, 8, <<"member">>},
        {<<"organization-lifecycle:9001">>, 9, <<"active">>}
    ].

proof() ->
    #{actor => ?SENDER, subject => ?PEER, aud => c2c_send}.

base_data() ->
    #{
        <<"to">> => integer_to_binary(?PEER),
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"payload">> => #{
            <<"text">> => <<"hello org">>,
            <<"peer_id">> => integer_to_binary(?PEER),
            <<"sender_did">> => <<"did-sender">>,
            <<"sender_dtype">> => <<"ios">>
        },
        <<"created_at">> => 1733000000000,
        <<"sender_did">> => <<"did-sender">>,
        <<"conversation_kind">> => ?KIND,
        <<"conversation_id">> => integer_to_binary(?CONV),
        journal_auth_context => auth_context()
    }.

encrypted_data() ->
    (base_data())#{
        <<"payload">> => <<>>,
        <<"e2ee">> => #{
            <<"e2ee">> => true,
            <<"e2ee_ver">> => 3,
            <<"devices">> => #{
                <<"device-peer">> => #{
                    <<"ciphertext">> => <<"c2VjcmV0">>,
                    <<"header_hash">> => <<"hash">>
                }
            }
        }
    }.

auth_context() ->
    #{
        current_uid => ?SENDER,
        auth_did => <<"did-sender">>,
        token_type => <<"tk">>,
        session_epoch => 1,
        journal_session_id => binary:copy(<<"s">>, 64),
        token_expire_at => erlang:system_time(second) + 3600
    }.
