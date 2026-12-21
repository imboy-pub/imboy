-module(msg_journal_writer_tests).
-include_lib("eunit/include/eunit.hrl").
-export([exercise_wal_retry/1]).

c2c_partition_key_is_symmetric_test() ->
    ?assertEqual(
        msg_journal_writer:c2c_partition_key(10, 20),
        msg_journal_writer:c2c_partition_key(20, 10)
    ).

c2c_idempotency_key_is_stable_and_device_scoped_test() ->
    Key = msg_journal_writer:c2c_idempotency_key(10, <<"device-a">>, <<"msg-1">>),
    ?assertEqual(Key, msg_journal_writer:c2c_idempotency_key(10, <<"device-a">>, <<"msg-1">>)),
    ?assertNotEqual(Key, msg_journal_writer:c2c_idempotency_key(10, <<"device-b">>, <<"msg-1">>)).

invalid_event_is_rejected_without_journal_call_test() ->
    ?assertEqual({error, invalid_c2c_journal_event}, msg_journal_writer:append(#{})).

committed_event_returns_partition_sequence_test() ->
    with_journal_mock(
        {ok, {ok, committed, <<"m-1">>, <<"c2c:10:20">>, 7}, node_a},
        fun() ->
            ?assertEqual(
                {ok, new, <<"c2c:10:20">>, 7},
                msg_journal_writer:append(valid_event())
            )
        end
    ).

duplicate_event_returns_original_partition_sequence_test() ->
    with_journal_mock(
        {ok, {ok, duplicate, <<"m-1">>, <<"c2c:10:20">>, 7}, node_a},
        fun() ->
            ?assertEqual(
                {ok, duplicate, <<"c2c:10:20">>, 7},
                msg_journal_writer:append(valid_event())
            )
        end
    ).

unknown_outcome_must_not_be_reported_as_rejection_test() ->
    with_journal_mock(
        {timeout, {imboy_journal, node_a}},
        fun() ->
            ?assertEqual({error, outcome_unknown}, msg_journal_writer:append(valid_event()))
        end
    ).

with_journal_mock(Result, Fun) ->
    meck:new(imboy_journal, [non_strict]),
    meck:expect(imboy_journal, append, fun(_Event, _Timeout) -> Result end),
    try
        Fun()
    after
        meck:unload(imboy_journal)
    end.

valid_event() ->
    #{
        event_id => <<"m-1">>,
        idempotency_key => <<"sender-10:device-a:m-1">>,
        partition_key => <<"c2c:10:20">>,
        payload => <<"{\"msg_type\":\"text\",\"payload\":\"ciphertext\"}">>,
        producer_id => <<"10">>,
        schema_version => 1
    }.

append_context_encodes_v1_before_journal_append_test() ->
    meck:new(imboy_journal, [non_strict]),
    meck:expect(imboy_journal, append, fun(Event, _Timeout) ->
        ?assertMatch(<<"c2c:10:", _/binary>>, maps:get(event_id, Event)),
        ?assertEqual(1, maps:get(schema_version, Event)),
        {ok, {ok, committed, maps:get(event_id, Event), maps:get(partition_key, Event), 3}, node_a}
    end),
    try
        ?assertMatch(
            {ok, new, _Partition, 3},
            msg_journal_writer:append_context(valid_context())
        )
    after
        meck:unload(imboy_journal)
    end.

enterprise_c2c_uses_guarded_command_without_retry_fallback_test() ->
    Lease = #{tenant => <<"tenant">>},
    Authority = #{nonce_epoch => 4},
    Context = valid_context(),
    {ok, Encoded} = msg_journal_c2c_event:encode(Context),
    Event = Encoded#{event_type => <<"message.c2c.accepted">>},
    Response = #{response_code => 200, response_body => <<"response">>, resource_id => null},
    Position = {maps:get(event_id, Event), maps:get(partition_key, Event), 8},
    meck:new(imboy_journal, [non_strict]),
    try
        meck:expect(
            imboy_journal,
            append_enterprise_c2c,
            [Event, 9, Lease, Authority, 5000],
            meck:seq([
                {ok, {ok, committed, Response, Position}, node_a},
                {ok, {ok, duplicate, Response}, node_a},
                {ok, {error, enterprise_authority_stale}, node_a},
                {ok, {error, idempotency_conflict}, node_a}
            ])
        ),
        ?assertEqual(
            {ok, new, Response, Position},
            msg_journal_writer:append_enterprise_c2c(Context, 9, Lease, Authority, 5000)
        ),
        ?assertEqual(
            {ok, duplicate, Response},
            msg_journal_writer:append_enterprise_c2c(Context, 9, Lease, Authority, 5000)
        ),
        ?assertEqual(
            {error, enterprise_authority_stale},
            msg_journal_writer:append_enterprise_c2c(Context, 9, Lease, Authority, 5000)
        ),
        ?assertEqual(
            {error, idempotency_conflict},
            msg_journal_writer:append_enterprise_c2c(Context, 9, Lease, Authority, 5000)
        ),
        ?assertEqual(4, length(meck:history(imboy_journal)))
    after
        meck:unload(imboy_journal)
    end.

append_context_rejects_missing_trusted_timestamp_test() ->
    ?assertEqual(
        {error, missing_c2c_event_field},
        msg_journal_writer:append_context(maps:remove(accepted_at, valid_context()))
    ).

lost_ack_retry_returns_original_sequence_only_for_same_message_test() ->
    First = (valid_context())#{expire_at => <<"2026-12-04T10:05:00.100Z">>},
    Retry = First#{
        server_ts => <<"2026-12-04T10:00:30.000Z">>,
        accepted_at => <<"2026-12-04T10:00:30.000Z">>,
        expire_at => <<"2026-12-04T10:05:30.000Z">>
    },
    {ok, Encoded} = msg_journal_c2c_event:encode(First),
    Stored = Encoded#{event_type => <<"message.c2c.accepted">>, partition_seq => 7},
    with_journal_mock({ok, {error, idempotency_conflict}, node_a}, fun() ->
        Id = maps:get(event_id, Stored),
        meck:expect(imboy_journal, get_event, fun(FetchedId, Time) ->
            ?assertEqual(Id, FetchedId),
            ?assert(Time > 0),
            {ok, {ok, Stored}, node_a}
        end),
        ?assertEqual(
            {ok, duplicate, maps:get(partition_key, Stored), 7},
            msg_journal_writer:append_context(Retry)
        ),
        lists:foreach(
            fun(Change) ->
                ?assertEqual(
                    {error, idempotency_conflict},
                    msg_journal_writer:append_context(maps:merge(Retry, Change))
                )
            end,
            [
                #{payload_json => <<"{}">>},
                #{to_id => 21},
                #{expire_at => null},
                #{expire_at => <<"2026-12-04T10:05:31.000Z">>},
                #{expire_at => <<"bad">>},
                #{reply_to_msg_id => <<"different">>},
                #{e2ee => #{<<"version">> => 3}}
            ]
        ),
        meck:expect(imboy_journal, get_event, fun(_, _) ->
            {ok, {ok, Stored#{event_id => <<"wrong">>}}, node_a}
        end),
        ?assertEqual({error, idempotency_conflict}, msg_journal_writer:append_context(Retry)),
        lists:foreach(
            fun(LookupResult) ->
                meck:expect(imboy_journal, get_event, fun(_, _) -> LookupResult end),
                ?assertEqual({error, outcome_unknown}, msg_journal_writer:append_context(Retry))
            end,
            [
                {ok, {error, not_found}, node_a},
                {timeout, node_a},
                {ok, {ok, Stored#{partition_seq => 0}}, node_a}
            ]
        )
    end).

retained_retry_against_real_wal_test_() ->
    {timeout, 45, fun() ->
        %% Isolate the Ra application, registered processes and data from other
        %% EUnit suites, including suites which mock the Journal public API.
        Paths = [filename:absname(P) || P <- code:get_path(), filelib:is_dir(P)],
        Opts = #{connection => standard_io, args => ["+S", "2", "-pa" | lists:reverse(Paths)]},
        Name =
            "imboy-c2c-wal-" ++ os:getpid() ++ "-" ++
                integer_to_list(erlang:unique_integer([positive])),
        Dir = filename:join(imboy_eunit_tmp:root(), Name),
        ok = file:make_dir(Dir),
        try
            {ok, Peer, _Node} = peer:start_link(Opts),
            try
                ok = peer:call(Peer, ?MODULE, exercise_wal_retry, [Dir], 30000)
            after
                peer:stop(Peer)
            end
        after
            ok = file:del_dir_r(Dir)
        end
    end}.

exercise_wal_retry(Dir) ->
    ok = file:set_cwd(Dir),
    ok = application:load(imboy_journal),
    ok = application:set_env(imboy_journal, data_dir, filename:join(Dir, "journal")),
    {ok, _Apps} = application:ensure_all_started(imboy_journal),
    Context = (valid_context())#{expire_at => <<"2026-12-04T10:05:00.100Z">>},
    {ok, new, Partition, 1} = msg_journal_writer:append_context(Context),
    Retry = Context#{
        server_ts => <<"2026-12-04T10:01:01.000Z">>,
        accepted_at => <<"2026-12-04T10:01:01.000Z">>,
        expire_at => <<"2026-12-04T10:06:01.000Z">>
    },
    {ok, duplicate, Partition, 1} = msg_journal_writer:append_context(Retry),
    {error, idempotency_conflict} = msg_journal_writer:append_context(Retry#{e2ee => #{}}),
    {ok, {ok, [Stored]}, _} = imboy_journal:read_partition_page(Partition, 1, 10, 5000),
    {ok, Event} = msg_journal_c2c_event:encode(Context),
    ?assertEqual(Event#{event_type => <<"message.c2c.accepted">>, partition_seq => 1}, Stored),
    {ok, {ok, checkpointed, 1}, _} = imboy_journal:checkpoint(<<"pg_projector">>, Partition, 1),
    %% 2026-12-10 起（pin c1f0d9b，machine replay window）：C2C 保留窗锚定在
    %% Ra admission 墙钟（accepted + 60m），与客户端时间戳无关；checkpoint 只
    %% 修剪「保留窗已关闭」的前缀。本用例刚 append 的事件必然仍在保留窗内，
    %% checkpoint 后重试因此仍能由保留事件证实 duplicate（而 reclaim 后的
    %% outcome_unknown 路径由上方 mock 用例覆盖）。
    {ok, duplicate, Partition, 1} = msg_journal_writer:append_context(Retry),
    {ok, duplicate, Partition, 1} = msg_journal_writer:append_context(Context),
    ok.

valid_context() ->
    #{
        msg_id => <<"client-msg-1">>,
        from_id => 10,
        to_id => 20,
        msg_type => <<"text">>,
        action => <<"message">>,
        e2ee => null,
        payload_json => <<"{\"ciphertext\":\"opaque\"}">>,
        sender_did => <<"device-a">>,
        created_at => <<"2026-12-04T10:00:00.000Z">>,
        server_ts => <<"2026-12-04T10:00:00.100Z">>,
        accepted_at => <<"2026-12-04T10:00:00.100Z">>,
        expire_at => null,
        reply_to_msg_id => null,
        reply_to_from_id => null,
        reply_snippet => null
    }.
