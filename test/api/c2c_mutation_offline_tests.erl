-module(c2c_mutation_offline_tests).
-include_lib("eunit/include/eunit.hrl").

mutation_page_and_device_ack_test() ->
    Modules = [imboy_journal, msg_journal_ws_session],
    lists:foreach(fun(M) -> meck:new(M, [non_strict, no_link]) end, Modules),
    Uid = 12,
    Did = <<"phone">>,
    Auth = #{current_uid => Uid, auth_did => Did},
    Proof = #{tenant => <<"t">>, actor => Uid, device => Did},
    Id = <<"c2cmut:", (binary:encode_hex(<<1:256>>))/binary>>,
    Partition = <<"c2cmut:11:12">>,
    Ref = #{event_id => Id, partition_key => Partition, partition_seq => 2, acknowledged => false},
    Body = term_to_binary({{<<"t">>, 1, 11, 12, edit, <<"target">>, <<"request">>}, <<"new">>}),
    Event = (maps:remove(acknowledged, Ref))#{payload => Body, accepted_at_ms => 1234},
    try
        ok = meck:expect(msg_journal_ws_session, proof, fun(A) when A =:= Auth -> {ok, Proof} end),
        ok = meck:expect(msg_journal_ws_session, same_authority, fun(A, B) -> A =:= B end),
        ok = meck:expect(imboy_journal, check_session_lease, fun(P, _) when P =:= Proof ->
            {ok, ok, leader}
        end),
        ok = meck:expect(imboy_journal, c2c_mutation_replay_refs, fun
            (P, 0, 1, _) when P =:= Proof -> {ok, {ok, [], 20, true}, leader};
            (P, 20, 1, _) when P =:= Proof -> {ok, {ok, [Ref], 21, false}, leader}
        end),
        ok = meck:expect(imboy_journal, get_event, fun(Key, _) when Key =:= Id ->
            {ok, {ok, Event}, leader}
        end),
        ok = meck:expect(imboy_journal, verify_c2c_mutation, fun(E, _) when E =:= Event ->
            {ok, ok, leader}
        end),
        ?assertMatch(
            {ok, #{<<"list">> := [], <<"has_more">> := true, <<"next_cursor">> := <<"wal:20">>}},
            msg_journal_s2c_delete_offline:c2c_mutations(Auth, <<"wal:start">>, 1)
        ),
        ?assertMatch(
            {ok, #{
                <<"list">> := [
                    #{
                        <<"msg_id">> := Id,
                        <<"action">> := <<"c2c_mutation_committed">>,
                        <<"payload">> := #{
                            <<"original_msg_id">> := <<"target">>, <<"accepted_at_ms">> := 1234
                        }
                    }
                ],
                <<"has_more">> := false
            }},
            msg_journal_s2c_delete_offline:c2c_mutations(Auth, <<"wal:20">>, 1)
        ),
        ReadBody = term_to_binary({
            {<<"t">>, 1, 11, 12, read, [<<"target">>], <<"request">>}, <<"private-device">>
        }),
        ReadEvent = Event#{payload => ReadBody},
        ok = meck:expect(imboy_journal, get_event, fun(_, _) -> {ok, {ok, ReadEvent}, leader} end),
        ok = meck:expect(imboy_journal, verify_c2c_mutation, fun(_, _) -> {ok, ok, leader} end),
        %% The peer's replay hydrates the read sources from the WAL; none are
        %% retained here, so the page carries the cursor only.
        ok = meck:expect(imboy_journal, c2c_read_source_positions, fun(E, _) when E =:= ReadEvent ->
            {ok, {ok, Partition, []}, leader}
        end),
        ok = meck:expect(imboy_journal, partition_cutover, fun(P, _) when P =:= Partition ->
            {ok, {ok, #{journal_start_seq => 1, conv_start_seq => 1}}, leader}
        end),
        {ok, #{<<"list">> := [#{<<"payload">> := ReadPayload}]}} =
            msg_journal_s2c_delete_offline:c2c_mutations(Auth, <<"wal:20">>, 1),
        ?assertMatch(#{<<"kind">> := <<"read">>, <<"msg_ids">> := [<<"target">>]}, ReadPayload),
        ?assertEqual([], maps:get(<<"source_messages">>, ReadPayload)),
        ?assertEqual(
            nomatch, binary:match(iolist_to_binary(json:encode(ReadPayload)), <<"private-device">>)
        ),
        check_reclaimed_source(Auth, ReadEvent, Partition, ReadPayload),
        ok = meck:expect(imboy_journal, append_s2c_device_ack, fun(Key, P, _) when
            Key =:= Id, P =:= Proof
        ->
            {ok, {ok, duplicate, <<"ack">>, <<"p">>, 1}, leader}
        end),
        ?assert(msg_journal_s2c_device_ack:reserved(Id)),
        ?assertEqual({ok, 1}, msg_journal_s2c_device_ack:batch_ack([Id, Id], Auth)),
        ?assertEqual(1, meck:num_calls(imboy_journal, append_s2c_device_ack, 3))
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

check_reclaimed_source(Auth, ReadEvent, Partition, Expected) ->
    ok = meck:expect(imboy_journal, c2c_read_source_positions, fun(E, _) when E =:= ReadEvent ->
        {ok, {ok, Partition, [{<<"target">>, 7}]}, leader}
    end),
    Page = fun(Reason) ->
        ok = meck:expect(imboy_journal, read_partition_page, fun(P, 7, 1, _) when P =:= Partition ->
            {ok, {error, Reason}, leader}
        end),
        msg_journal_s2c_delete_offline:c2c_mutations(Auth, <<"wal:20">>, 1)
    end,
    ?assertEqual({error, unavailable}, Page(timeout)),
    ?assertEqual({error, unavailable}, Page({sequence_reclaimed, 6})),
    ?assertEqual({error, unavailable}, Page({sequence_reclaimed, undefined})),
    ?assertMatch({ok, #{<<"list">> := [#{<<"payload">> := Expected}]}},
        Page({sequence_reclaimed, 7})).
