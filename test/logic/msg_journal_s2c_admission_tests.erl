-module(msg_journal_s2c_admission_tests).

-moduledoc """
Terminal S2C deletes are admitted only through the ordered Journal.

The router hands the three delete actions to msg_journal_s2c_delete, so these
cases pin the admission contract of that entry: a C2C delete is authorised by
the per-peer lease rather than the plain session proof, a replay returns the
receipt of the already committed event, a refusal from the machine is final
while an unreachable Journal is retryable, and none of it deletes through
PostgreSQL.
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 93011).
-define(PEER, 93012).
-define(DID, <<"s2c-admission-device">>).
-define(LEADER, {imboy_journal@localhost, node()}).
-define(EPOCH, 5).

restricted_routes_only_registered_deletes_test() ->
    lists:foreach(
        fun(A) -> ?assert(message_router_logic:journal_allowed_action(<<"s2c">>, A)) end,
        [<<"C2C_DEL_EVERYONE">>, <<"C2G_DEL_EVERYONE">>, <<"C2G_DEL_FOR_ME">>]
    ),
    ?assertNot(message_router_logic:journal_allowed_action(<<"s2c">>, <<"e2ee_key_changed_ack">>)),
    ?assertNot(message_router_logic:journal_allowed_action(<<"c2c">>, <<"C2C_DEL_EVERYONE">>)).

restricted_lease_quorum_and_duplicate_test() ->
    with_mocks(fun() ->
        meck:expect(
            imboy_journal,
            append_s2c_delete,
            6,
            fun(<<"C2C_DEL_EVERYONE">>, ?PEER, <<"old">>, ?EPOCH, Proof, Timeout) when
                Timeout > 0
            ->
                ?assertEqual(
                    #{actor => ?UID, subject => ?PEER, aud => c2c_send},
                    maps:with([actor, subject, aud], Proof)
                ),
                Outcome =
                    case get(admission_attempt) of
                        undefined ->
                            put(admission_attempt, 1),
                            committed;
                        _ ->
                            duplicate
                    end,
                {ok, {ok, Outcome, <<"wal-id">>, <<"s2cdel:c2c:93011:93012">>, 4}, ?LEADER}
            end
        ),
        %% The second request replays the first one; the Journal reports the
        %% duplicate and the caller gets the receipt of the committed event.
        Receipts =
            [
                begin
                    {reply, Reply} = msg_journal_s2c_delete:handle(
                        <<"C2C_DEL_EVERYONE">>, Id, ?UID, with_auth(frame(?PEER, <<"old">>))
                    ),
                    ?assertEqual(<<"accepted">>, maps:get(<<"status">>, Reply)),
                    maps:with([<<"journal_event_id">>, <<"s2c_seq">>, <<"partition_key">>], Reply)
                end
             || Id <- [<<"attempt-one">>, <<"attempt-two">>]
            ],
        [Same, Same] = Receipts,
        ?assertEqual(
            #{
                <<"journal_event_id">> => <<"wal-id">>,
                <<"s2c_seq">> => 4,
                <<"partition_key">> => <<"s2cdel:c2c:93011:93012">>
            },
            Same
        ),
        %% The peer lease authorises the intent; the plain session proof is
        %% never consulted for a C2C delete.
        ?assertEqual(0, meck:num_calls(msg_journal_ws_session, proof, 1)),
        ?assertEqual([], meck:history(msg_operation_ds))
    end).

refusal_is_final_and_outage_is_retryable_test() ->
    with_mocks(fun() ->
        Stage = fun(Reply) ->
            meck:expect(imboy_journal, append_s2c_delete, 6, fun(_, _, _, _, _, _) -> Reply end)
        end,
        Stage({ok, {error, delete_unauthorized}, ?LEADER}),
        {reply, Denied} = request(frame(?PEER, <<"old">>)),
        ?assertEqual(<<"rejected">>, maps:get(<<"status">>, Denied)),
        ?assertEqual(<<"permission_denied">>, maps:get(<<"reason">>, Denied)),
        ?assertEqual(false, maps:get(<<"retryable">>, Denied)),
        Stage({timeout, ?LEADER}),
        {reply, Outage} = request(frame(?PEER, <<"old">>)),
        ?assertEqual(<<"rejected">>, maps:get(<<"status">>, Outage)),
        ?assertEqual(<<"service_unavailable">>, maps:get(<<"reason">>, Outage)),
        ?assertEqual(true, maps:get(<<"retryable">>, Outage)),
        ?assertEqual(2, meck:num_calls(imboy_journal, append_s2c_delete, 6)),
        ?assertEqual([], meck:history(msg_operation_ds))
    end).

frame(To, Target) ->
    #{
        <<"id">> => <<"m-1">>,
        <<"type">> => <<"S2C">>,
        <<"to">> => integer_to_binary(To),
        <<"action">> => <<"C2C_DEL_EVERYONE">>,
        <<"payload">> => #{<<"old_msg_id">> => Target}
    }.

with_auth(Data) ->
    Data#{journal_auth_context => #{current_uid => ?UID, auth_did => ?DID}}.

request(Data) ->
    msg_journal_s2c_delete:handle(<<"C2C_DEL_EVERYONE">>, <<"request">>, ?UID, with_auth(Data)).

%% The Journal wire, the lease cache and the PostgreSQL delete path are mocked
%% without expectations unless a case programs them: any other call is undef and
%% a PostgreSQL delete shows up in the history assertions.
with_mocks(Fun) ->
    Mods = [imboy_journal, msg_journal_c2c_lease_cache, msg_journal_ws_session, msg_operation_ds],
    [meck:new(M, [non_strict, no_link]) || M <- Mods],
    try
        meck:expect(imboy_journal, partition_cutover, 2, fun(<<"c2c:93011:93012">>, _) ->
            {ok, {ok, #{cutover_epoch => ?EPOCH}}, ?LEADER}
        end),
        meck:expect(imboy_journal, get_event, 2, fun(_Id, _Timeout) -> {error, not_found} end),
        meck:expect(msg_journal_c2c_lease_cache, get, 3, fun(#{current_uid := ?UID}, ?PEER, _) ->
            {ok, signed, #{
                actor => ?UID,
                tenant => <<"t">>,
                device => ?DID,
                session => <<"s">>,
                aud => c2c_send,
                subject => ?PEER
            }}
        end),
        Fun()
    after
        [meck:unload(M) || M <- Mods]
    end.
