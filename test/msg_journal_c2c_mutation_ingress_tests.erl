-module(msg_journal_c2c_mutation_ingress_tests).
-include_lib("eunit/include/eunit.hrl").

guarded_edit_ingress_test() ->
    Mods = [msg_c2c_logic, msg_journal_c2c_lease_cache, imboy_journal, imboy_syn],
    lists:foreach(fun(Mod) -> meck:new(Mod, [non_strict, no_link]) end, Mods),
    Auth = #{current_uid => 11, auth_did => <<"d">>},
    Frame = #{
        <<"to">> => <<"12">>,
        journal_auth_context => Auth,
        <<"payload">> => #{<<"original_msg_id">> => <<"target">>, <<"content">> => <<"new">>}
    },
    try
        ok = meck:expect(msg_c2c_logic, journal_cutover_route, fun(11, 12) -> unowned end),
        %% PG30-XIAOMI-READ-REJECTION-01: a pair without a WAL generation can never
        %% verify this mutation, so the answer is final. A retryable answer here
        %% made the client resend every pending read on each 5 s flush, forever.
        {reply, #{
            <<"status">> := <<"rejected">>,
            <<"reason">> := <<"c2c_mutation_unowned">>,
            <<"retryable">> := false
        }} =
            msg_journal_c2c_mutation_ingress:edit(<<"edit">>, 11, Frame),
        ReadFrame = #{
            <<"to">> => <<"12">>,
            journal_auth_context => Auth,
            <<"payload">> => #{<<"msg_ids">> => [<<"target">>]}
        },
        {reply, #{
            <<"status">> := <<"rejected">>,
            <<"action_kind">> := <<"read">>,
            <<"reason">> := <<"c2c_mutation_unowned">>,
            <<"retryable">> := false
        }} =
            msg_journal_c2c_mutation_ingress:read(<<"read">>, 11, ReadFrame),
        RevokeFrame = Frame#{<<"payload">> => #{<<"original_msg_id">> => <<"target">>}},
        {reply, #{
            <<"status">> := <<"rejected">>,
            <<"reason">> := <<"c2c_mutation_unowned">>,
            <<"retryable">> := false
        }} =
            msg_journal_c2c_mutation_ingress:revoke(<<"revoke">>, 11, RevokeFrame),
        %% An owner that cannot be determined is still transient.
        ok = meck:expect(msg_c2c_logic, journal_cutover_route, fun(11, 12) -> unavailable end),
        {reply, #{
            <<"status">> := <<"rejected">>,
            <<"reason">> := <<"journal_unavailable">>,
            <<"retryable">> := true
        }} =
            msg_journal_c2c_mutation_ingress:read(<<"read">>, 11, ReadFrame),
        ?assertEqual(0, meck:num_calls(msg_journal_c2c_lease_cache, get, 3)),
        ?assertEqual(0, meck:num_calls(imboy_journal, append_c2c_mutation, 4)),
        ok = meck:expect(msg_c2c_logic, journal_cutover_route, fun(11, 12) ->
            {journal, #{cutover_epoch => 1}}
        end),
        Proof = #{actor => 11, subject => 12},
        ok = meck:expect(msg_journal_c2c_lease_cache, get, fun(Context, 12, _) when
            Context =:= Auth
        ->
            {ok, lease, Proof}
        end),
        ok = meck:expect(imboy_syn, notify_offline_pull, fun(_, notify_wal_offline_pull) -> ok end),
        Id = <<"c2cmut:stable">>,
        ok = meck:expect(imboy_journal, append_c2c_mutation, fun(
            1,
            #{kind := edit, request_id := <<"edit">>, target := <<"target">>, content := <<"new">>},
            P,
            _
        ) when
            P =:= Proof
        ->
            {ok, {ok, duplicate, Id, <<"c2cmut:11:12">>, 2}, leader}
        end),
        ok = meck:expect(imboy_journal, c2c_mutation_accepted_at, fun(EventId, _) when
            EventId =:= Id
        ->
            {ok, {ok, 1000}, leader}
        end),
        {reply, #{
            <<"id">> := <<"edit">>,
            <<"message_type">> := <<"C2C">>,
            <<"status">> := <<"accepted">>,
            <<"judged_at">> := 1000,
            <<"correlation">> := Id,
            <<"partition_seq">> := 2
        }} =
            msg_journal_c2c_mutation_ingress:edit(<<"edit">>, 11, Frame),
        {reply, #{<<"status">> := <<"rejected">>, <<"retryable">> := false}} =
            msg_journal_c2c_mutation_ingress:edit(<<"edit">>, 13, Frame),
        ?assertEqual(1, meck:num_calls(imboy_journal, append_c2c_mutation, 4)),
        ?assertEqual(2, meck:num_calls(imboy_syn, notify_offline_pull, 2)),
        ?assert(meck:called(imboy_syn, notify_offline_pull, [11, notify_wal_offline_pull])),
        ?assert(meck:called(imboy_syn, notify_offline_pull, [12, notify_wal_offline_pull]))
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.
