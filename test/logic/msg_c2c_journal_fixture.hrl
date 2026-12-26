%% Shared Journal WAL-only C2C test fixture (extracted from
%% msg_c2c_logic_tests so the card admission suite (#325) and the main
%% admission suite share one harness). Include AFTER
%% -include_lib("eunit/include/eunit.hrl") and -include("eunit_setup.hrl").
%%
%% Shared Journal WAL-only C2C mocks. Overrides:
%%   lease_result => {ok, Lease, Proof} | {error, Reason}
%%   append_result => {ok, new | duplicate, Partition, Seq} | {error, Reason}
%%   mapping => map() (default epoch 7 / start 1 / conv_start 91)
%%   partition_cutover => raw imboy_journal:partition_cutover/2 return
%%   peer_checks => [] to omit friend_ds/ai_agent_ds mocks
%%   agent_reply => false to omit the ai_agent_reply mock
c2c_journal_mecks(Opts) ->
    Mapping = maps:get(mapping, Opts, c2c_wal_mapping()),
    Cutover = maps:get(
        partition_cutover, Opts, {ok, {ok, Mapping}, c2c_test_leader}
    ),
    LeaseResult = maps:get(lease_result, Opts, c2c_wal_lease_result()),
    AppendResult = maps:get(
        append_result, Opts, {ok, new, c2c_wal_partition(), 1}
    ),
    PeerChecks =
        case maps:get(peer_checks, Opts, default) of
            default ->
                [
                    {friend_ds, [
                        {'check_relationship_result', 2, fun(_, _) ->
                            {true, false}
                        end}
                    ]},
                    {ai_agent_ds, [
                        {'is_agent', 1, fun(_) -> false end}
                    ]}
                ];
            Checks ->
                Checks
        end,
    AgentReplyMocks =
        case maps:get(agent_reply, Opts, true) of
            true ->
                [{ai_agent_reply, [{'maybe_dispatch', 3, fun(_, _, _) -> ok end}]}];
            false ->
                []
        end,
    [
        {msg_journal_writer, [
            {'append_context_with_lease', 4, fun(
                _Context, _Epoch, _Proof, _Timeout
            ) ->
                AppendResult
            end}
        ]},
        {imboy_journal, [
            {'partition_cutover', 2, fun(_Partition, _Timeout) -> Cutover end}
        ]},
        {msg_journal_c2c_lease_cache, [
            {'get', 3, fun(_Auth, _Peer, _Timeout) -> LeaseResult end},
            {'clear', 2, fun(_Auth, _Peer) -> ok end}
        ]},
        {elib_async, [
            {'async', 1, fun(Fun) ->
                Fun(),
                self()
            end}
        ]},
        {billing_meter, [{'meter', 2, fun(_, _) -> ok end}]},
        {msg_journal_c2c_delivery, [{'after_append', 3, fun(_, _, _) -> ok end}]},
        {msg_c2c_repo, [{'find_msg_by_id', 1, fun(_) -> {error, not_found} end}]},
        {push_notification_logic, [
            {'maybe_push_for_c2c', 4, fun(_, _, _, _) -> ok end}
        ]},
        %% Legacy modules are not on the WAL path; expectations fail loudly
        %% if they are ever called and let tests assert zero calls.
        {msg_store_ds, [
            {'stage_with_sequence', 13, fun(
                _, _, _, _, _, _, _, _, _, _, _, _, _
            ) ->
                error(legacy_stage_called)
            end},
            {'enqueue', 3, fun(_, _, _) -> error(legacy_enqueue_called) end}
        ]},
        {imboy_message_helper, [
            {'encode_and_send', 4, fun(_, _, _, _) ->
                error(legacy_encode_and_send_called)
            end}
        ]}
    ] ++ PeerChecks ++ AgentReplyMocks.

c2c_wal_mapping() ->
    #{
        cutover_epoch => 7,
        journal_start_seq => 1,
        conv_start_seq => 91
    }.

c2c_wal_partition() ->
    <<"c2c:123:456">>.

c2c_wal_auth() ->
    #{current_uid => 123}.

c2c_wal_proof() ->
    #{actor => 123, subject => 456, device => <<"server-device">>}.

c2c_wal_lease_result() ->
    {ok, test_lease, c2c_wal_proof()}.

c2c_wal_data() ->
    #{
        <<"to">> => <<"456">>,
        <<"payload">> => #{<<"content">> => <<"hello">>},
        <<"created_at">> => 1708768700000,
        <<"msg_type">> => <<"text">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        journal_auth_context => c2c_wal_auth()
    }.

%% #325 面聊记录卡片帧：与客户端 talk_record_card_sender.dart 逐键一致
%% （无 peer_id/sender_did/sender_dtype 回声——基础键走受理面默认值）。
c2c_wal_card_data() ->
    #{
        <<"to">> => <<"456">>,
        <<"payload">> => #{
            <<"content">> => <<"面聊记录"/utf8>>,
            <<"title">> => <<"面聊记录"/utf8>>,
            <<"record_id">> => <<"9007199254740993">>
        },
        <<"created_at">> => 1708768700000,
        <<"msg_type">> => <<"talk_record_card">>,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        journal_auth_context => c2c_wal_auth()
    }.

c2c_wal_stamped() ->
    message_ds:stamp_sender_device(
        c2c_wal_data(), #{did => <<"server-device">>, dtype => <<"android">>}
    ).

receive_journal_ack(MsgId) ->
    receive
        {journal_commit_ack, Ack} ->
            ?assertEqual(MsgId, maps:get(<<"id">>, Ack)),
            ?assertEqual(<<"C2C_SERVER_ACK">>, maps:get(<<"type">>, Ack)),
            ?assertEqual(MsgId, maps:get(<<"in_reply_to">>, Ack)),
            ?assertEqual(91, maps:get(<<"conv_seq">>, Ack)),
            Ack
    after 1000 ->
        error({missing_journal_commit_ack, MsgId})
    end.

assert_no_journal_ack() ->
    receive
        {journal_commit_ack, Ack} ->
            error({unexpected_journal_commit_ack, Ack})
    after 0 ->
        ok
    end.

assert_lease_checked() ->
    ?assertEqual(1, meck:num_calls(msg_journal_c2c_lease_cache, get, 3)).

assert_service_unavailable(MsgId, Result) ->
    ?assertMatch(
        {reply, #{
            <<"id">> := MsgId,
            <<"type">> := <<"S2C">>,
            <<"action">> := <<"service_unavailable">>
        }},
        Result
    ),
    assert_no_journal_ack().
