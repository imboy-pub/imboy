-module(msg_journal_channel_feed_writer_tests).
-include_lib("eunit/include/eunit.hrl").

bound_writer_test() ->
    pure_mock_fixture:run(fun check_bound_writer/0).

check_bound_writer() ->
    Previous = application:get_env(imboy, journal_lease_tenant),
    application:set_env(imboy, journal_lease_tenant, {dedicated, <<"tenant">>}),
    try
        Ownership = {<<"channel-feed-owner:11">>, 7, <<"owned">>},
        Authority = [{<<"lifecycle">>, 9, <<1>>}],
        Audience = {<<"channel-feed-audience:11">>, 6, <<0:256>>},
        Recipient = #{
            <<"user_id">> => 42, <<"activation_version">> => 2, <<"valid_until_ms">> => null
        },
        Active = {<<"channel-feed-status:11">>, 8, <<"active">>},
        Organization =
            {<<"channel-feed-status:11">>, 9, <<"active:workspace:organization:", 51:64, 52:64>>},
        Parent = [
            {<<"organization-lifecycle:51">>, 2, <<"active">>},
            {<<"organization-member:51:17">>, 3, <<"member">>},
            {<<"workspace-member:52:17">>, 4, <<1>>}
        ],
        PostingRole = {<<"channel-admin:11:17">>, 10, <<2>>},
        Proof = #{tenant => <<"tenant">>, actor => 17},
        Body = #{
            <<"actor_id">> => 17,
            <<"message_id">> => 51,
            <<"kind">> => <<"delete">>,
            <<"channel_id">> => 999,
            <<"recipients">> => []
        },
        pure_mock_fixture:with_mocks(
            [
                {msg_journal_channel_message_origin, [
                    {current, 4, fun(_, 51, 2, _) ->
                        State =
                            case get(origin_state) of
                                undefined -> active;
                                S -> S
                            end,
                        Author =
                            case get(origin_author) of
                                undefined -> 17;
                                A -> A
                            end,
                        Created =
                            case get(origin_created) of
                                undefined -> 1;
                                Ms -> Ms
                            end,
                        {ok, #{author => Author, state => State, created_at_ms => Created}}
                    end}
                ]},
                {msg_journal_channel_cutover, [
                    {ownership_precondition, 1, fun
                        (11) -> {ok, Ownership};
                        (12) -> {error, channel_feed_not_owned};
                        (13) -> {ok, Ownership}
                    end},
                    {publish_parent_preconditions, 2, fun
                        (S, 17) when S =:= Active -> {ok, []};
                        (S, 17) when S =:= Organization ->
                            case get(parent_status) of
                                revoked -> {error, workspace_membership_revoked};
                                _ -> {ok, Parent}
                            end
                    end},
                    {status_precondition, 1, fun
                        (11) ->
                            case get(channel_scope) of
                                organization -> {ok, Organization};
                                _ -> {ok, Active}
                            end;
                        (13) ->
                            {error, channel_feed_inactive}
                    end},
                    {publish_moderation_precondition, 1, fun(11) -> {ok, false, Organization} end},
                    {audience_for_write, 1, fun(11) -> {ok, Audience, [Recipient]} end}
                ]},
                {channel_admin_revision, [
                    {posting_precondition, 2, fun
                        (11, 17) -> {ok, PostingRole};
                        (12, 17) -> {error, channel_publish_forbidden}
                    end}
                ]},
                {imboy_journal, [
                    {append_fenced_event, 3, fun(
                        #{
                            scope := <<"channel:11">>,
                            request_id := <<"op">>,
                            expected_head := 2,
                            expected_revisions := [Recipients, Owner, Status | Fences],
                            payload := Payload
                        } = Request,
                        P,
                        Time
                    ) when
                        Recipients =:= Audience, Owner =:= Ownership, P =:= Proof, Time > 0
                    ->
                        #{
                            <<"channel_id">> := 11,
                            <<"actor_id">> := 17,
                            <<"domain">> := <<"channel_feed">>,
                            <<"kind">> := Kind,
                            <<"recipients">> := [Recipient]
                        } = json:decode(Payload),
                        Expected =
                            case {Kind, Status} of
                                {<<"publish">>, Organization} ->
                                    Parent ++ [PostingRole | Authority];
                                {<<"publish">>, Active} ->
                                    [PostingRole | Authority];
                                {_, Active} ->
                                    Authority
                            end,
                        ?assertEqual(Expected, Fences),
                        case json:decode(Payload) of
                            #{<<"kind">> := <<"publish">>, <<"client_request_id">> := _} = Human ->
                                check_human_append(Request, Human);
                            _ ->
                                ?assertNot(maps:is_key(receipt, Request)),
                                case Kind of
                                    <<"delete">> ->
                                        put(removal_payload, Payload),
                                        {ok, {ok, committed, <<"event">>, <<"partition">>, 3},
                                            leader};
                                    _ ->
                                        {ok, committed}
                                end
                        end
                    end},
                    {fenced_event_receipt, 3, fun(
                        #{
                            scope := <<"channel:11">>,
                            request_id := <<"op">>,
                            expected_revisions := Revisions
                        },
                        P,
                        Time
                    ) when P =:= Proof, Time > 0 ->
                        ?assertEqual([Ownership, Organization, PostingRole | Parent], Revisions),
                        {ok, missing, leader}
                    end},
                    {get_event, 2, fun
                        (<<"event">>, _) ->
                            {ok,
                                {ok, #{
                                    event_id => <<"event">>,
                                    partition_key => <<"partition">>,
                                    partition_seq => 3,
                                    event_type => <<"event.fenced.v1">>,
                                    schema_version => 1,
                                    producer_id => <<"17">>,
                                    accepted_at_ms => 500000,
                                    payload => get(removal_payload)
                                }},
                                leader};
                        (<<"unknown">>, _) ->
                            {ok, {error, not_found}, leader}
                    end},
                    {fenced_event_id, 4, fun
                        (<<"tenant">>, <<"channel:11">>, 17, <<"op-retry">>) -> {ok, <<"event">>};
                        (_, _, _, _) -> {ok, <<"unknown">>}
                    end},
                    {check_session_lease, 2, fun(_, _) ->
                        case get(lease_revoked) of
                            true -> {ok, {error, revoked}, leader};
                            _ -> {ok, ok, leader}
                        end
                    end},
                    {partition_head, 2, fun(<<"partition">>, 1000) ->
                        {ok, {{50, 1}, 2}, leader}
                    end},
                    {verify_fenced_event, 2, fun(_, _) -> {ok, ok, leader} end},
                    {fenced_event_partition, 2, fun(<<"tenant">>, <<"channel:11">>) ->
                        <<"partition">>
                    end}
                ]},
                {msg_journal_s2c_notice, [
                    {append_staged, 2, fun(
                        #{
                            <<"to_id">> := 42,
                            <<"from_id">> := 0,
                            <<"action">> := <<"channel_message_deleted">>,
                            <<"payload">> := #{
                                <<"channel_id">> := 11,
                                <<"message_id">> := 51,
                                <<"channel_delete_recipient">> := 42
                            }
                        },
                        Time
                    ) when Time > 0 ->
                        {ok, <<"recipient-event">>}
                    end}
                ]}
            ],
            fun() ->
                Append = fun(Channel, Mutation, Lease) ->
                    msg_journal_channel_feed_writer:append_authorized(
                        Channel,
                        <<"op">>,
                        Mutation,
                        2,
                        Authority,
                        Lease,
                        1000
                    )
                end,
                ?assertEqual(
                    {ok, {ok, committed, <<"event">>, <<"partition">>, 3}, leader},
                    Append(11, Body, Proof)
                ),
                ?assertEqual(1, meck:num_calls(msg_journal_s2c_notice, append_staged, 2)),
                meck:expect(msg_journal_s2c_notice, append_staged, fun(_, _) ->
                    {error, unavailable}
                end),
                ?assertEqual(
                    {ok, {ok, committed, <<"event">>, <<"partition">>, 3}, leader},
                    Append(11, Body, Proof)
                ),
                ?assertEqual(2, meck:num_calls(msg_journal_s2c_notice, append_staged, 2)),
                ?assertEqual({error, channel_feed_not_owned}, Append(12, Body, Proof)),
                ?assertEqual({error, channel_feed_inactive}, Append(13, Body, Proof)),
                ?assertEqual(
                    {error, invalid_channel_feed_request}, Append(11, Body, Proof#{actor := 18})
                ),
                ?assertEqual(
                    {error, journal_channel_tenant_mismatch},
                    Append(11, Body, Proof#{tenant := <<"other">>})
                ),
                ?assertEqual(
                    {error, invalid_channel_feed_operation},
                    Append(11, Body#{<<"kind">> := <<"edit">>}, Proof)
                ),
                Publish = Body#{
                    <<"kind">> := <<"publish">>,
                    <<"content">> => <<"test">>,
                    <<"msg_type">> => <<"text">>,
                    <<"message_payload">> => #{},
                    <<"author_name">> => <<"QA">>,
                    <<"author_avatar">> => <<>>
                },
                RolesBefore = meck:num_calls(channel_admin_revision, posting_precondition, 2),
                {ok, #{
                    scope := <<"channel:11">>,
                    expected_head := 2,
                    payload := EnterprisePayload,
                    expected_revisions := [Audience, Ownership, Active]
                }} =
                    msg_journal_channel_feed_writer:enterprise_publish_request(
                        11, <<"op">>, Publish, Proof, 1000
                    ),
                ?assertMatch(
                    #{<<"channel_id">> := 11, <<"recipients">> := [Recipient]},
                    json:decode(EnterprisePayload)
                ),
                ?assertEqual(
                    RolesBefore, meck:num_calls(channel_admin_revision, posting_precondition, 2)
                ),
                ?assertEqual(
                    {error, journal_channel_tenant_mismatch},
                    msg_journal_channel_feed_writer:enterprise_publish_request(
                        11, <<"op">>, Publish, Proof#{tenant := <<"other">>}, 1000
                    )
                ),
                ?assertEqual({ok, committed}, Append(11, Publish, Proof)),
                ?assertEqual({error, channel_publish_forbidden}, Append(12, Publish, Proof)),
                ?assertEqual(
                    {ok, committed},
                    msg_journal_channel_feed_writer:append_authorized(
                        11, <<"op">>, Publish, Authority, Proof, 1000
                    )
                ),
                put(channel_scope, organization),
                Human = Publish#{<<"client_request_id">> => <<"h">>, <<"author_name">> => <<>>},
                ?assertEqual({ok, committed}, Append(11, Human, Proof)),
                ?assertEqual(
                    {ok, missing, leader},
                    msg_journal_channel_feed_writer:publish_receipt(11, <<"op">>, Proof, 1000)
                ),
                AppendsBefore = meck:num_calls(imboy_journal, append_fenced_event, 3),
                put(parent_status, revoked),
                ?assertEqual({error, workspace_membership_revoked}, Append(11, Publish, Proof)),
                ?assertEqual(AppendsBefore, meck:num_calls(imboy_journal, append_fenced_event, 3)),
                ?assertEqual(
                    {error, workspace_membership_revoked},
                    msg_journal_channel_feed_writer:publish_receipt(11, <<"op">>, Proof, 1000)
                ),
                ?assertEqual(1, meck:num_calls(imboy_journal, fenced_event_receipt, 3)),
                erase(parent_status),
                erase(channel_scope),
                put(origin_state, deleted),
                ?assertEqual({error, channel_feed_already_deleted}, Append(11, Body, Proof)),
                Retry = fun(Mutation) ->
                    msg_journal_channel_feed_writer:append_authorized(
                        11,
                        <<"op-retry">>,
                        Mutation,
                        2,
                        Authority,
                        Proof,
                        1000
                    )
                end,
                ?assertEqual(
                    {ok, {ok, duplicate, <<"event">>, <<"partition">>, 3}, leader}, Retry(Body)
                ),
                ?assertEqual(
                    {error, idempotency_conflict}, Retry(Body#{<<"content">> => <<"changed">>})
                ),
                put(lease_revoked, true),
                ?assertEqual({error, journal_channel_lease_unavailable}, Retry(Body)),
                erase(lease_revoked),
                put(origin_state, active),
                put(origin_created, elib_dt:millisecond() - 3600000),
                Edit = Body#{
                    <<"kind">> := <<"edit">>,
                    <<"content">> => <<"updated">>,
                    <<"revision">> => binary:copy(<<"a">>, 32)
                },
                ?assertEqual({ok, committed}, Append(11, Edit, Proof)),
                ?assertEqual(
                    {error, channel_feed_window_expired},
                    Append(11, Body#{<<"kind">> := <<"revoke">>}, Proof)
                ),
                put(origin_author, 88),
                ?assertEqual({error, channel_feed_edit_forbidden}, Append(11, Edit, Proof)),
                ?assertEqual({error, channel_feed_mutation_forbidden}, Append(12, Body, Proof)),
                ?assertEqual(2, meck:num_calls(imboy_journal, partition_head, 2)),
                ?assertEqual(6, meck:num_calls(imboy_journal, append_fenced_event, 3)),
                put(channel_scope, organization),
                put(compact_append_state, older_leader),
                ?assertEqual({ok, committed}, Append(11, Human, Proof)),
                ?assertEqual(8, meck:num_calls(imboy_journal, append_fenced_event, 3)),
                put(compact_append_state, timeout),
                ?assertEqual({timeout, leader}, Append(11, Human, Proof)),
                ?assertEqual(9, meck:num_calls(imboy_journal, append_fenced_event, 3))
            end
        )
    after
        case Previous of
            {ok, Saved} -> application:set_env(imboy, journal_lease_tenant, Saved);
            undefined -> application:unset_env(imboy, journal_lease_tenant)
        end
    end.

check_human_append(Request, Human) ->
    case {get(compact_append_state), maps:find(receipt, Request)} of
        {older_leader, error} ->
            ?assertEqual(get(older_leader_request), Request),
            {ok, committed};
        {State, {ok, Receipt}} ->
            ?assertEqual(
                #{
                    request_sha256 => msg_journal_channel_feed_writer:publish_request_sha256(Human),
                    value => <<51:64>>
                },
                Receipt
            ),
            case State of
                older_leader ->
                    put(older_leader_request, maps:remove(receipt, Request)),
                    {ok, {error, unsupported_command}, leader};
                timeout ->
                    {timeout, leader};
                undefined ->
                    {ok, committed}
            end
    end.
