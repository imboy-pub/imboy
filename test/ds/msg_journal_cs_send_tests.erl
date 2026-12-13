-module(msg_journal_cs_send_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SCOPE, {11, 22, 33}).
-define(KEY, <<"cs-conversation:11:22:33">>).
-define(OWNER, <<"cs-conversation-owner:11:22:33">>).
-define(ADMISSION, <<"cs-conversation-admission:11:22:33">>).
-define(LEASE, #{aud => session, actor => 44, tenant => <<"tenant">>, issued_at_ms => 999000}).
-define(AUTH, #{validated_state => fixture}).
-define(CONVERSATION, {?KEY, 1, <<1, 1, 44:64, 55:64>>}).
-define(SEAT, {<<"cs-seat:11:55">>, 4, <<1, 1, 44:64>>}).
-define(RETENTION, {<<"cs-retention:11:22">>, 8, <<1, 77:64, 2:32, 60:32>>}).
-define(STATUS, {<<"cs-workspace:11:22">>, 9, <<"active">>}).
-define(ORGANIZATION, {<<"organization-lifecycle:11">>, 5, <<"active">>}).
-define(MEMBER, {<<"organization-member:11:44">>, 6, <<"member">>}).
-define(WORKSPACE, {<<"workspace-member:22:44">>, 7, <<1>>}).
input() -> #{client_msg_id => <<"fixture-request">>, body => <<"fixture-body">>}.

receipt_recovered_without_regenerating_material_test() ->
    run(caught_up, fun() ->
        {ok, Receipt} = send(input(), fun material/5),
        ?assertMatch(#{message_id := 99, partition_seq := 8, accepted_at_ms := 1000000}, Receipt),
        ?assertEqual({ok, Receipt}, send((input())#{asset_ids => []}, fun no_material/5)),
        ?assertEqual(
            {error, idempotency_conflict},
            send((input())#{body := <<"changed">>}, fun no_material/5)
        ),
        ?assertEqual(1, meck:num_calls(imboy_journal, append_fenced_event, 3)),
        ?assertEqual(4, meck:num_calls(imboy_journal, fenced_event_receipt, 3))
    end).

claimed_identity_checked_by_receipt_authority_test() ->
    run(caught_up, fun() ->
        ?assertEqual(
            {error, cs_conversation_seat_mismatch},
            msg_journal_cs_send:send(?SCOPE, ?AUTH, input(), 999, fun no_material/5, 1200)
        ),
        ?assertEqual(0, meck:num_calls(imboy_journal, fenced_event_receipt, 3)),
        {ok, Receipt} = send(input(), fun material/5),
        ?assertMatch(#{actor := _, identity := _}, Receipt),
        ?assertEqual(
            {ok, Receipt},
            msg_journal_cs_send:send(
                ?SCOPE,
                ?AUTH,
                input(),
                maps:get(identity, Receipt),
                fun no_material/5,
                1200
            )
        )
    end).

missing_admission_blocks_receipts_and_append_test() ->
    run(no_admission, fun() ->
        ?assertEqual({error, cs_send_authority_unavailable}, send(input(), fun no_material/5)),
        ?assertEqual(0, meck:num_calls(imboy_journal, fenced_event_receipt, 3)),
        ?assertEqual(0, meck:num_calls(imboy_journal, append_fenced_event, 3))
    end).

material_policy_mismatch_blocks_append_test() ->
    run(caught_up, fun() ->
        Bad = fun(Scope, Actor, Admission, Input, Head) ->
            {ok, Message, Effects} = material(Scope, Actor, Admission, Input, Head),
            {ok, Message#{policy_version := 3}, Effects}
        end,
        ?assertEqual({error, invalid_cs_material}, send(input(), Bad)),
        ?assertEqual(0, meck:num_calls(imboy_journal, append_fenced_event, 3))
    end).

wrong_aad_scope_blocks_append_test() ->
    run(caught_up, fun() ->
        WrongScope = fun(Scope, Actor, Admission, Input, Head) ->
            {ok, Message, Effects} = material(Scope, Actor, Admission, Input, Head),
            {ok, WrongHash} = eb_managed_crypto:aad_hash(#{
                organization_id => 11,
                workspace_id => 22,
                conversation_id => 34,
                message_id => 99
            }),
            {ok, Message#{aad_hash := WrongHash}, Effects}
        end,
        ?assertEqual({error, invalid_cs_material}, send(input(), WrongScope)),
        ?assertEqual(0, meck:num_calls(imboy_journal, append_fenced_event, 3))
    end).

first_response_after_proof_issue_uses_atomic_journal_floor_test() ->
    run(awaiting_first, fun() ->
        Materialize = fun(Scope, Actor, Admission, Input, Head) ->
            {ok, Message, Effects} = material(Scope, Actor, Admission, Input, Head),
            {ok, Message, Effects#{response_effect := {first_human, 88, 1000}}}
        end,
        ?assertMatch({ok, #{message_id := 99}}, send(input(), Materialize)),
        ?assertEqual(1, meck:num_calls(imboy_journal, append_fenced_event, 3))
    end).

second_distinct_no_visitor_send_uses_advanced_head_test() ->
    run(caught_up, fun() ->
        ?assertMatch({ok, #{partition_seq := 8, message_id := 99}}, send(input(), fun material/5)),
        Second = (input())#{client_msg_id := <<"second-client">>},
        ?assertMatch({ok, #{partition_seq := 9, message_id := 100}}, send(Second, fun material/5)),
        ?assertEqual(2, meck:num_calls(imboy_journal, cs_conversation_response, 3)),
        ?assertEqual([7, 8], lists:reverse(get(captured_heads)))
    end).

completed_response_does_not_read_reclaimed_payload_test() ->
    run(completed_no_history, fun() ->
        ?assertMatch({ok, #{partition_seq := 1000}}, send(input(), fun material/5)),
        ?assertEqual([none], get(captured_effects))
    end).

unavailable_or_wrong_session_response_blocks_append_test_() ->
    [
        ?_test(
            run(Mode, fun() ->
                ?assertEqual({error, Reason}, send(input(), fun no_material/5)),
                ?assertEqual(0, meck:num_calls(imboy_journal, append_fenced_event, 3))
            end)
        )
     || {Mode, Reason} <- [
            {wrong_response_session, cs_journal_unavailable},
            {response_not_seeded, cs_response_state_unavailable}
        ]
    ].

revoked_seat_blocks_receipts_and_append_test() ->
    run(revoked_seat, fun() ->
        ?assertEqual({error, cs_seat_inactive}, send(input(), fun no_material/5)),
        ?assertEqual(0, meck:num_calls(imboy_journal, fenced_event_receipt, 3)),
        ?assertEqual(0, meck:num_calls(imboy_journal, append_fenced_event, 3))
    end).

archived_workspace_blocks_receipts_and_append_test() ->
    run(archived_workspace, fun() ->
        ?assertEqual({error, cs_workspace_archived}, send(input(), fun no_material/5)),
        ?assertEqual(0, meck:num_calls(imboy_journal, fenced_event_receipt, 3)),
        ?assertEqual(0, meck:num_calls(imboy_journal, append_fenced_event, 3))
    end).

caller_authority_and_unreserved_assets_rejected_test() ->
    run(caught_up, fun() ->
        ?assertEqual({error, invalid_cs_send}, send((input())#{identity => 55}, fun no_material/5)),
        ?assertEqual(
            {error, cs_journal_asset_reservation_unavailable},
            send((input())#{asset_ids => [77]}, fun no_material/5)
        ),
        ?assertEqual(0, meck:num_calls(msg_journal_ws_session, proof, 1))
    end).

run(Mode, Check) ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_ws_session, [
                    {proof, 1, fun(Auth) when Auth =:= ?AUTH -> {ok, ?LEASE} end}
                ]},
                {journal_revision_guard, [{read_states, 1, fun(Keys) -> states(Keys, Mode) end}]},
                {msg_journal_organization_member_revision, [
                    {workspace_preconditions, 3, fun(11, 22, 44) ->
                        {ok, [?ORGANIZATION, ?MEMBER, ?WORKSPACE]}
                    end}
                ]},
                {imboy_journal, [
                    {fenced_event_partition, 2, fun fenced_partition/2},
                    {fenced_event_id_for_request, 2, fun fenced_id/2},
                    {cs_conversation_response, 3, fun(Query, Proof, Time) ->
                        response(Query, Proof, Time, Mode)
                    end},
                    {fenced_event_receipt, 3, fun receipt/3},
                    {append_fenced_event, 3, fun append/3}
                ]}
            ],
            fun() ->
                ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
                put(
                    head,
                    case Mode of
                        completed_no_history -> 999;
                        _ -> 7
                    end
                ),
                put(captured_heads, []),
                put(captured_effects, []),
                put(receipts, #{}),
                Check()
            end
        )
    end).

send(Input, Materialize) -> msg_journal_cs_send:send(?SCOPE, ?AUTH, Input, Materialize, 1200).

states([?KEY, ?OWNER, ?ADMISSION], Mode) ->
    {ok, Admission} = msg_journal_cs_send_authority:admission_value(#{
        session_id => 66,
        policy_id => 77,
        policy_version => 1,
        retention_days => 90,
        key_version => 4,
        consent_at => 999,
        consent_sha256 => <<0:256>>
    }),
    {Key, Rev, Value} = ?CONVERSATION,
    AdmissionState =
        case Mode of
            no_admission -> missing;
            _ -> {resolved, 3, Admission}
        end,
    {ok, #{
        Key => {resolved, Rev, Value},
        ?OWNER => {resolved, 2, <<"owned">>},
        ?ADMISSION => AdmissionState
    }};
states([<<"cs-seat:11:55">> = Key], revoked_seat) ->
    {ok, #{Key => {resolved, 5, <<1, 0>>}}};
states([<<"cs-seat:11:55">>], _) ->
    {Key, Rev, Value} = ?SEAT,
    {ok, #{Key => {resolved, Rev, Value}}};
states([<<"cs-retention:11:22">>], _) ->
    {Key, Rev, Value} = ?RETENTION,
    {ok, #{Key => {resolved, Rev, Value}}};
states([<<"cs-workspace:11:22">> = Key], Mode) ->
    Status =
        case Mode of
            archived_workspace -> <<"archived">>;
            _ -> <<"active">>
        end,
    {ok, #{Key => {resolved, 9, Status}}}.

no_material(_, _, _, _, _) -> error(materialized_duplicate).

material(
    ?SCOPE,
    44,
    #{
        identity := 55,
        session_id := 66,
        policy_version := 2,
        retention_days := 60,
        response_state := #{session_id := 66, head := Head, state := State}
    },
    #{client_msg_id := Client} = Input,
    Head
) ->
    put(current_input, Input),
    Cipher = <<1, 2, 3>>,
    MessageId = 99 + map_size(get(receipts)),
    {ok, AadHash} = eb_managed_crypto:aad_hash(#{
        organization_id => 11,
        workspace_id => 22,
        conversation_id => 33,
        message_id => MessageId
    }),
    Message = #{
        id => MessageId,
        conversation_id => 33,
        sender_type => business_identity,
        sender_contact_id => undefined,
        sender_business_identity_id => 55,
        actor_user_id => 44,
        client_msg_id => Client,
        body_cipher => Cipher,
        key_version => 4,
        aad_hash => AadHash,
        content_hash => binary:encode_hex(crypto:hash(sha256, Cipher), lowercase),
        policy_id => 77,
        policy_version => 2,
        retention_days => 60
    },
    Effect =
        case State of
            {awaiting_first_human, Visitor, At} -> {first_human, Visitor, At};
            _ -> none
        end,
    Effects = #{
        session_id => 66,
        event_id => 100,
        audit_id => 101,
        asset_ids => [],
        response_effect => Effect
    },
    {ok, Message, Effects}.

fenced_partition(Tenant, Key) -> imboy_journal_fenced_append:partition(Tenant, Key).

fenced_id(Request, Proof) ->
    {ok, #{event_id := Id}} = imboy_journal_fenced_append:cs_event(
        Request#{payload => <<0>>}, Proof
    ),
    {ok, Id}.

receipt(#{session_id := 66, request_id := Request, request_sha256 := Digest}, Proof, _) when
    Proof =:= ?LEASE
->
    Reply =
        case maps:get(Request, get(receipts), undefined) of
            undefined -> missing;
            #{request_sha256 := Digest} = Stored -> {ok, Stored};
            _ -> {error, idempotency_conflict}
        end,
    {ok, Reply, leader}.

response(
    #{scope := ?KEY, session_id := 66, expected_revisions := Revisions}, Proof, Timeout, Mode
) when
    Proof =:= ?LEASE, Timeout > 0
->
    ?assertMatch(
        [
            ?SEAT,
            ?RETENTION,
            ?STATUS,
            ?CONVERSATION,
            {?OWNER, 2, <<"owned">>},
            {?ADMISSION, 3, _},
            ?ORGANIZATION,
            ?MEMBER,
            ?WORKSPACE
        ],
        Revisions
    ),
    put(response_revisions, Revisions),
    Reply =
        case Mode of
            awaiting_first ->
                {ok, #{
                    head => get(head), session_id => 66, state => {awaiting_first_human, 88, 1000}
                }};
            completed_no_history ->
                {ok, #{head => get(head), session_id => 66, state => completed}};
            wrong_response_session ->
                {ok, #{head => get(head), session_id => 67, state => no_visitor}};
            response_not_seeded ->
                {error, cs_response_state_unavailable};
            _ ->
                {ok, #{head => get(head), session_id => 66, state => no_visitor}}
        end,
    {ok, Reply, leader}.

append(
    #{
        idempotency_profile := cs_conversation_v1,
        scope := ?KEY,
        session_id := 66,
        expected_head := Head,
        expected_revisions := Revisions,
        receipt := #{request_sha256 := Digest, value := <<1, MessageId:64>>} = Receipt,
        request_sha256 := Digest,
        payload := Payload,
        minimum_accepted_at_ms := Minimum
    } = Request,
    Proof,
    _
) when Proof =:= ?LEASE ->
    ?assertEqual(get(head), Head),
    ?assertEqual(get(response_revisions), Revisions),
    {ok, #{
        scope := ?SCOPE,
        material := #{message := #{client_msg_id := Client, id := MessageId}},
        cs := #{response_effect := Effect}
    }} =
        msg_journal_cs_accepted_event:decode(Payload, 1000),
    ?assertEqual(
        case Effect of
            none -> 0;
            {first_human, _, At} -> At * 1000
        end,
        Minimum
    ),
    ?assertEqual(msg_journal_cs_accepted_event:request_key(Client), maps:get(request_id, Request)),
    {ok, Id} = fenced_id(Request, ?LEASE),
    Partition = fenced_partition(<<"tenant">>, ?KEY),
    ExpectedDigest = crypto:hash(
        sha256,
        term_to_binary(
            {cs_send_v1, ?SCOPE, 44, 55, 66, get(current_input)},
            [deterministic, {minor_version, 2}]
        )
    ),
    ?assertEqual(ExpectedDigest, Digest),
    Seq = Head + 1,
    Stored = Receipt#{
        event_id => Id, partition_key => Partition, partition_seq => Seq, accepted_at_ms => 1000000
    },
    put(receipts, (get(receipts))#{maps:get(request_id, Request) => Stored}),
    put(captured_heads, [Head | get(captured_heads)]),
    put(captured_effects, [Effect | get(captured_effects)]),
    put(head, Seq),
    {ok, {ok, committed, Id, Partition, Seq}, leader}.
