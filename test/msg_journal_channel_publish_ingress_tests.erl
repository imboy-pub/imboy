-module(msg_journal_channel_publish_ingress_tests).
-include_lib("eunit/include/eunit.hrl").

compact_receipt_after_reclaim_test() ->
    pure_mock_fixture:run(fun check_compact_receipt_after_reclaim/0).

check_compact_receipt_after_reclaim() ->
    Proof = #{actor => 17, tenant => <<"tenant">>},
    RequestId = <<"stable-id">>,
    Post = #{<<"request_id">> => RequestId, <<"content">> => <<"original">>},
    Digest = msg_journal_channel_feed_writer:publish_request_sha256(#{
        <<"client_request_id">> => RequestId,
        <<"content">> => <<"original">>,
        <<"msg_type">> => <<"text">>,
        <<"message_payload">> => #{}
    }),
    Accepted = 1_767_225_600_000,
    Stored = #{
        <<"client_request_id">> => RequestId,
        <<"content">> => <<"original">>,
        <<"msg_type">> => <<"text">>,
        <<"message_payload">> => #{},
        <<"message_id">> => 51,
        <<"actor_id">> => 17,
        <<"channel_id">> => 11,
        <<"domain">> => <<"channel_feed">>,
        <<"kind">> => <<"publish">>,
        <<"author_name">> => <<>>,
        <<"author_avatar">> => <<>>
    },
    pure_mock_fixture:with_mocks(
        [
            {msg_journal_ws_session, [{proof, 1, fun(_) -> {ok, Proof} end}]},
            {imboy_journal, [
                {fenced_event_id, 4, fun(_, <<"channel:11">>, 17, _) -> {ok, <<"event">>} end},
                {get_event, 2, fun(<<"event">>, _) ->
                    case get(receipt_state) of
                        older_leader ->
                            {ok,
                                {ok, #{
                                    payload => iolist_to_binary(json:encode(Stored)),
                                    accepted_at_ms => Accepted
                                }},
                                leader};
                        _ ->
                            {ok, {error, not_found}, leader}
                    end
                end},
                {check_session_lease, 2, fun(P, _) when P =:= Proof -> {ok, ok, leader} end},
                {verify_fenced_event, 2, fun(_, _) -> {ok, ok, leader} end}
            ]},
            {msg_journal_channel_cutover, [
                {verify_publish_receipt, 2, fun(11, 17) ->
                    case get(posting_revoked) of
                        true -> {error, channel_publish_forbidden};
                        _ -> ok
                    end
                end}
            ]},
            {msg_journal_channel_feed_writer, [
                {publish_receipt, 4, fun(11, <<"publish:", _/binary>>, P, _) when
                    P =:= Proof
                ->
                    Reply =
                        case get(receipt_state) of
                            revoked ->
                                {error, workspace_membership_revoked};
                            legacy ->
                                {error, receipt_unavailable};
                            older_leader ->
                                {error, unsupported_command};
                            _ ->
                                {ok, #{
                                    request_sha256 => Digest,
                                    value => <<51:64>>,
                                    event_id => <<"event">>,
                                    accepted_at_ms => Accepted,
                                    partition_key => <<"partition">>,
                                    partition_seq => 3
                                }}
                        end,
                    {ok, Reply, leader}
                end},
                {publish_request_sha256, 1, fun(Expected) -> meck:passthrough([Expected]) end}
            ]}
        ],
        fun() ->
            Publish = fun(Input) -> msg_journal_channel_publish_ingress:publish(11, Input, #{}) end,
            {ok,
                #{<<"id">> := 51, <<"author_id">> := 17, <<"content">> := <<"original">>} = Receipt} = Publish(
                Post
            ),
            ?assertEqual(
                {error, {409, <<"channel_publish_idempotency_conflict">>}},
                Publish(Post#{<<"content">> := <<"changed">>})
            ),
            put(receipt_state, revoked),
            ?assertEqual({error, {403, <<"channel_publish_forbidden">>}}, Publish(Post)),
            ?assertEqual(0, meck:num_calls(imboy_journal, get_event, 2)),
            put(receipt_state, legacy),
            ?assertEqual({error, {409, <<"channel_publish_receipt_unavailable">>}}, Publish(Post)),
            put(receipt_state, older_leader),
            ?assertEqual({ok, Receipt}, Publish(Post)),
            ?assertEqual(
                {error, {409, <<"channel_publish_idempotency_conflict">>}},
                Publish(Post#{<<"content">> := <<"changed">>})
            ),
            put(posting_revoked, true),
            ?assertEqual({error, {403, <<"channel_publish_forbidden">>}}, Publish(Post))
        end
    ).
