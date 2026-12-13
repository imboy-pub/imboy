-module(msg_journal_c2c_action_revoke_edit_tests).

-moduledoc """
PG30-ACTIONS-24H T-C handler suite (freeze v1, devack-isomorphic EUnit style).

Runs without PG and without a booted Ra: `imboy_journal` is mocked at the exact
wire the handler uses (append/2 plus the birth-scan reads list_partitions/0 and
read_partition_page/4), so every assertion pins the frozen shapes — the
acceptance-time window judgment three states (pass / expired /
missing-target_created_at fail-closed), the admission-time journal birth scan
(verdict faces: verified-young / forged-claim-rejected-at-admission /
verified-old / read-failure rejects without append / partition-absent), the
deterministic event identity (`act:{uid}:{peer}:{action}:{target}`), the
`{accepted, judged_at}` WAL receipt, the fail-closed transient branches, and
the auth stamping rule (frame uid values never trusted).
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 93001).
-define(DID, <<"revoke-edit-test-device">>).
-define(PEER, 93002).
-define(PEER_BIN, <<"93002">>).
-define(LEADER, {imboy_journal@localhost, node()}).
-define(REVOKE_WINDOW_MS, 120000).
-define(EDIT_WINDOW_MS, 86400000).

%% ===================================================================
%% Fixture
%% ===================================================================

window_suite_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun window_cases/1}.

wire_suite_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun wire_cases/1}.

reject_suite_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun reject_cases/1}.

identity_suite_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun identity_cases/1}.

scan_suite_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun scan_cases/1}.

setup() ->
    application:set_env(imboy, env, test),
    meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    Partition = msg_journal_writer:c2c_partition_key(?UID, ?PEER),
    meck:expect(imboy_journal, list_partitions, 0, fun() ->
        {ok, {{1, 1}, [{Partition, 1}]}, leader}
    end),
    meck:expect(imboy_journal, read_partition_page, 4, fun(_, _, _, _) ->
        {ok, {ok, [source_event(<<"m-target-1">>, ?UID, ?PEER, elib_dt:millisecond() - 1000)]},
            leader}
    end),
    ok.

cleanup(_) ->
    _ =
        try
            meck:unload(imboy_journal)
        catch
            _:_ -> ok
        end,
    ok.

%% ===================================================================
%% Window judgment (acceptance-time, server clock)
%% ===================================================================

window_cases(_Setup) ->
    Now = elib_dt:millisecond(),
    [
        %% Pure decision core: boundary semantics mirror
        %% msg_c2c_logic:trusted_window_decision (> expires, == stays inside).
        ?_assertEqual(
            ok,
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"revoke">>, Now, Now - 60000
            )
        ),
        ?_assertEqual(
            ok,
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"revoke">>, Now, Now - ?REVOKE_WINDOW_MS
            )
        ),
        ?_assertMatch(
            {expired, _},
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"revoke">>, Now, Now - ?REVOKE_WINDOW_MS - 1
            )
        ),
        ?_assertEqual(
            ok,
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"edit">>, Now, Now - 86400000 + 60000
            )
        ),
        ?_assertEqual(
            ok,
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"edit">>, Now, Now - ?EDIT_WINDOW_MS
            )
        ),
        ?_assertMatch(
            {expired, _},
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"edit">>, Now, Now - ?EDIT_WINDOW_MS - 1
            )
        ),
        %% Fail-closed on a missing/garbage claim (never silently allow).
        ?_assertMatch(
            {error, invalid_created_at},
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"revoke">>, Now, 0
            )
        ),
        ?_assertMatch(
            {error, invalid_created_at},
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"revoke">>, Now, undefined
            )
        ),
        %% A future-dated claim passes the provisional gate (negative delta is
        %% on the safe side) — the projector's authoritative created_at
        %% re-check with the frozen judged_at is the anti-forgery backstop.
        ?_assertEqual(
            ok,
            msg_journal_c2c_action_revoke_edit:window_decision(
                <<"edit">>, Now, Now + 1000000000000
            )
        )
    ].

%% ===================================================================
%% Wire: accepted receipt + journal event shape
%% ===================================================================

wire_cases(_Setup) ->
    [
        {"revoke accepted: {accepted, judged_at} receipt + frozen event", fun() ->
            Judged0 = elib_dt:millisecond(),
            ok = expect_committed_append(),
            Reply = revoke_frame(<<"m-rev-1">>, target_created_at(Judged0, 60000), <<>>),
            #{
                <<"status">> := <<"accepted">>,
                <<"judged_at">> := JudgedAt,
                <<"action">> := <<"journal_action_accepted">>,
                <<"action_kind">> := <<"revoke">>,
                <<"target_msg_id">> := <<"m-target-1">>,
                <<"correlation">> := <<"act:93001:93002:revoke:m-target-1">>
            } = Reply,
            ?assert(is_integer(JudgedAt) andalso JudgedAt >= Judged0),
            ?assertEqual(<<"act:93001:93002">>, maps:get(<<"partition_key">>, Reply)),
            #{event_id := EventId, partition_key := Partition, payload := PayloadBin} =
                captured_event(),
            ?assertEqual(<<"act:93001:93002:revoke:m-target-1">>, EventId),
            ?assertEqual(Partition, maps:get(<<"partition_key">>, Reply)),
            Payload = jsone:decode(PayloadBin, [{object_format, map}]),
            ?assertEqual(<<"revoke">>, maps:get(<<"action">>, Payload)),
            ?assertEqual(?UID, maps:get(<<"uid">>, Payload)),
            ?assertEqual(?PEER, maps:get(<<"peer">>, Payload)),
            ?assertEqual(?DID, maps:get(<<"did">>, Payload)),
            ?assertEqual(<<"m-target-1">>, maps:get(<<"target_msg_id">>, Payload)),
            %% The client frame id is the PG receipt request_id (contract §7
            %% wire-shape reuse); the deterministic event id is Journal-only.
            ?assertEqual(<<"m-rev-1">>, maps:get(<<"request_msg_id">>, Payload)),
            ?assertEqual(
                target_created_at(Judged0, 60000), maps:get(<<"target_created_at">>, Payload)
            ),
            ?assertEqual(maps:get(<<"judged_at">>, Reply), maps:get(<<"judged_at">>, Payload)),
            ?assertEqual(<<>>, maps:get(<<"content">>, Payload)),
            ?assertEqual(
                <<"message.c2c.action.v1">>, maps:get(event_type, captured_event())
            ),
            %% deterministic id == idempotency_key (machine dedupe, freeze §1)
            ?assertEqual(EventId, maps:get(idempotency_key, captured_event()))
        end},
        {"edit accepted: content carried, 24h window basis", fun() ->
            Judged0 = elib_dt:millisecond(),
            ok = expect_committed_append(),
            Reply = edit_frame(
                <<"m-edit-1">>, target_created_at(Judged0, 3600000), <<"edited text">>
            ),
            ?assertMatch(
                #{
                    <<"status">> := <<"accepted">>,
                    <<"action">> := <<"journal_action_accepted">>,
                    <<"action_kind">> := <<"edit">>
                },
                Reply
            ),
            Payload = jsone:decode(maps:get(payload, captured_event()), [{object_format, map}]),
            ?assertEqual(<<"edited text">>, maps:get(<<"content">>, Payload)),
            ?assertEqual(
                <<"act:93001:93002:edit:m-target-1">>, maps:get(event_id, captured_event())
            )
        end},
        {"decimal-string target_created_at (64-bit-safe wire form) accepted", fun() ->
            Judged0 = elib_dt:millisecond(),
            ok = expect_committed_append(),
            Reply = revoke_frame(
                <<"m-rev-2">>, integer_to_binary(target_created_at(Judged0, 30000)), <<>>
            ),
            ?assertMatch(#{<<"status">> := <<"accepted">>}, Reply)
        end},
        {"duplicate append outcome still answers accepted (idempotent retry)", fun() ->
            Judged0 = elib_dt:millisecond(),
            meck:expect(imboy_journal, append, 2, fun(_Event, _Timeout) ->
                EventId = maps:get(event_id, _Event),
                {ok, {ok, duplicate, EventId, maps:get(partition_key, _Event), 1}, ?LEADER}
            end),
            Reply = revoke_frame(<<"m-rev-3">>, target_created_at(Judged0, 60000), <<>>),
            ?assertMatch(
                #{
                    <<"status">> := <<"accepted">>,
                    <<"correlation">> := <<"act:93001:93002:revoke:m-target-1">>
                },
                Reply
            )
        end},
        {"builtin registry wiring (route fallback without a booted registry)", fun() ->
            ?assertEqual(
                {ok, {msg_journal_c2c_mutation_ingress, revoke}},
                imboy_ws_action_registry:builtin_lookup(
                    <<"c2c">>, <<"journal_message_revoke">>
                )
            ),
            ?assertEqual(
                {ok, {msg_journal_c2c_mutation_ingress, edit}},
                imboy_ws_action_registry:builtin_lookup(
                    <<"c2c">>, <<"journal_message_edit">>
                )
            )
        end},
        {"event payload decode roundtrip (projection-side contract)", fun() ->
            JudgedAt = elib_dt:millisecond(),
            Ok = jsone:encode(
                #{
                    <<"env">> => <<"pro">>,
                    <<"uid">> => ?UID,
                    <<"did">> => ?DID,
                    <<"peer">> => ?PEER,
                    <<"action">> => <<"revoke">>,
                    <<"target_msg_id">> => <<"m-t">>,
                    <<"request_msg_id">> => <<"m-req">>,
                    <<"target_created_at">> => JudgedAt - 1000,
                    <<"content">> => <<>>,
                    <<"judged_at">> => JudgedAt,
                    <<"protocol_version">> => 1
                }
            ),
            ?assertMatch({ok, _}, msg_journal_c2c_action_revoke_edit:decode_event(Ok)),
            %% An edit without content and a revoke with content both breach
            %% the frozen payload shape.
            BadEdit = jsone:decode(Ok, [{object_format, map}]),
            ?assertMatch(
                {error, invalid_action_event_payload},
                msg_journal_c2c_action_revoke_edit:decode_event(
                    jsone:encode(BadEdit#{<<"action">> => <<"edit">>})
                )
            ),
            ?assertMatch(
                {error, invalid_action_event_payload},
                msg_journal_c2c_action_revoke_edit:decode_event(
                    jsone:encode(BadEdit#{<<"content">> => <<"no revoke content">>})
                )
            ),
            ?assertMatch(
                {error, invalid_action_event_payload},
                msg_journal_c2c_action_revoke_edit:decode_event(<<"{not json">>)
            ),
            %% A payload without the receipt request id breaches the shape.
            NoRequest = jsone:decode(Ok, [{object_format, map}]),
            ?assertMatch(
                {error, invalid_action_event_payload},
                msg_journal_c2c_action_revoke_edit:decode_event(
                    jsone:encode(maps:without([<<"request_msg_id">>], NoRequest))
                )
            )
        end}
    ].

%% ===================================================================
%% Rejections (fail-closed; the journal must never see a refused action)
%% ===================================================================

reject_cases(_Setup) ->
    [
        {"revoke beyond the 2min window is rejected, nothing appended", fun() ->
            Judged0 = elib_dt:millisecond(),
            Old = source_event(<<"m-target-1">>, ?UID, ?PEER, Judged0 - 121000),
            meck:expect(imboy_journal, read_partition_page, 4, fun(_, _, _, _) ->
                {ok, {ok, [Old]}, leader}
            end),
            Before = append_calls(),
            Reply = revoke_frame(<<"m-rev-x">>, target_created_at(Judged0, 121000), <<>>),
            ?assertMatch(
                #{
                    <<"status">> := <<"rejected">>,
                    <<"reason">> := <<"window_expired">>,
                    <<"action">> := <<"journal_action_rejected">>,
                    <<"action_kind">> := <<"revoke">>
                },
                Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"edit beyond the 24h window is rejected, nothing appended", fun() ->
            Judged0 = elib_dt:millisecond(),
            Old = source_event(<<"m-target-1">>, ?UID, ?PEER, Judged0 - 86400001),
            meck:expect(imboy_journal, read_partition_page, 4, fun(_, _, _, _) ->
                {ok, {ok, [Old]}, leader}
            end),
            Before = append_calls(),
            Reply = edit_frame(
                <<"m-edit-x">>, target_created_at(Judged0, 86400001), <<"late">>
            ),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"window_expired">>}, Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"missing target_created_at fails closed", fun() ->
            Before = append_calls(),
            Data = frame_data(#{<<"original_msg_id">> => <<"m-target-1">>}),
            {reply, Reply} = msg_journal_c2c_action_revoke_edit:revoke(<<"m-rev-n">>, ?UID, Data),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"missing_target_created_at">>},
                Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"garbage target_created_at fails closed", fun() ->
            Before = append_calls(),
            Data = frame_data(
                #{<<"original_msg_id">> => <<"m-target-1">>, <<"target_created_at">> => <<"soon">>}
            ),
            {reply, Reply} = msg_journal_c2c_action_revoke_edit:revoke(<<"m-rev-g">>, ?UID, Data),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"missing_target_created_at">>},
                Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"e2ee frames are out of scope (owner-marked TODO) and rejected", fun() ->
            Before = append_calls(),
            Data = frame_data(#{
                <<"original_msg_id">> => <<"m-target-1">>,
                <<"target_created_at">> => elib_dt:millisecond() - 1000,
                <<"e2ee">> => #{<<"v3">> => true}
            }),
            {reply, Reply} = msg_journal_c2c_action_revoke_edit:revoke(<<"m-rev-e">>, ?UID, Data),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"invalid_frame">>}, Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"edit without content rejected", fun() ->
            Before = append_calls(),
            Data = frame_data(
                #{
                    <<"original_msg_id">> => <<"m-target-1">>,
                    <<"target_created_at">> => elib_dt:millisecond() - 1000,
                    <<"content">> => <<>>
                }
            ),
            {reply, Reply} = msg_journal_c2c_action_revoke_edit:edit(<<"m-edit-e">>, ?UID, Data),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"invalid_frame">>}, Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"journal timeout fails closed with a transient reason (client backs off)", fun() ->
            Judged0 = elib_dt:millisecond(),
            Source = source_event(<<"m-target-1">>, ?UID, ?PEER, Judged0 - 1000),
            meck:expect(imboy_journal, read_partition_page, 4, fun(_, _, _, _) ->
                {ok, {ok, [Source]}, leader}
            end),
            meck:expect(imboy_journal, append, 2, fun(_Event, _Timeout) ->
                {timeout, server}
            end),
            Reply = revoke_frame(<<"m-rev-t">>, target_created_at(Judged0, 60000), <<>>),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"action_journal_transient">>},
                Reply
            )
        end},
        {"frame uid is never trusted (auth context stamping rules)", fun() ->
            Before = append_calls(),
            %% missing stamped context
            Missing = #{<<"payload">> => minimal_payload(1000), <<"to">> => ?PEER_BIN},
            {reply, Reply1} = msg_journal_c2c_action_revoke_edit:revoke(<<"m-a1">>, ?UID, Missing),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"auth_context_invalid">>},
                Reply1
            ),
            %% stamped uid disagreeing with the routed uid
            SpoofedBase = frame_data(minimal_payload(1000)),
            Spoofed = SpoofedBase#{journal_auth_context => auth_context(93009)},
            {reply, Reply2} = msg_journal_c2c_action_revoke_edit:revoke(<<"m-a2">>, ?UID, Spoofed),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"auth_context_invalid">>},
                Reply2
            ),
            ?assertEqual(Before, append_calls())
        end}
    ].

%% ===================================================================
%% Deterministic identity (freeze v1 §1)
%% ===================================================================

%% ===================================================================
%% Admission-time journal birth scan (wedge-fix round 2)
%% ===================================================================

scan_cases(_Setup) ->
    C2cPartition = msg_journal_writer:c2c_partition_key(?UID, ?PEER),
    Now = elib_dt:millisecond(),
    MsgEvent = fun(Target, BirthMs, Seq) ->
        (source_event(Target, ?UID, ?PEER, BirthMs))#{
            partition_key => C2cPartition, partition_seq => Seq
        }
    end,
    [
        {"journal birth verified young: judged on the journal server timestamp", fun() ->
            meck:expect(imboy_journal, list_partitions, 0, fun() ->
                {ok, {{1875, 3}, [{C2cPartition, 3}]}, leader}
            end),
            meck:expect(imboy_journal, read_partition_page, 4, fun(_P, _From, _Lim, _T) ->
                {ok, {ok, [MsgEvent(<<"m-target-1">>, Now - 60000, 3)]}, leader}
            end),
            ok = expect_committed_append(),
            Reply = revoke_frame(<<"m-scan-1">>, target_created_at(Now, 1000), <<>>),
            ?assertMatch(#{<<"status">> := <<"accepted">>}, Reply),
            Payload = jsone:decode(maps:get(payload, captured_event()), [{object_format, map}]),
            ?assertEqual(<<"journal">>, maps:get(<<"birth_source">>, Payload)),
            ?assertEqual(Now - 60000, maps:get(<<"birth_ms">>, Payload))
        end},
        {
            "forged fresh claim dies at admission: scan covers the window bound "
            "without the target → target_not_found, nothing appended",
            fun() ->
                meck:expect(imboy_journal, list_partitions, 0, fun() ->
                    {ok, {{1875, 3}, [{C2cPartition, 3}]}, leader}
                end),
                meck:expect(imboy_journal, read_partition_page, 4, fun(_P, _From, _Lim, _T) ->
                    %% Only an old message (1h) inside the scanned range: page
                    %% min birth < the 120s bound → definitive not-found.
                    {ok, {ok, [MsgEvent(<<"m-old-1">>, Now - 3600000, 3)]}, leader}
                end),
                ok = expect_committed_append(),
                Before = append_calls(),
                Reply = revoke_frame(<<"m-scan-2">>, target_created_at(Now, 1000), <<>>),
                ?assertMatch(
                    #{<<"status">> := <<"rejected">>, <<"reason">> := <<"target_not_found">>},
                    Reply
                ),
                ?assertEqual(Before, append_calls())
            end
        },
        {"journal birth verified old: match beats the page bound → window_expired", fun() ->
            meck:expect(imboy_journal, list_partitions, 0, fun() ->
                {ok, {{1875, 3}, [{C2cPartition, 3}]}, leader}
            end),
            meck:expect(imboy_journal, read_partition_page, 4, fun(_P, _From, _Lim, _T) ->
                {ok, {ok, [MsgEvent(<<"m-target-1">>, Now - 3600000, 3)]}, leader}
            end),
            Before = append_calls(),
            Reply = revoke_frame(<<"m-scan-3">>, target_created_at(Now, 1000), <<>>),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"window_expired">>},
                Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"journal read failure rejects without append", fun() ->
            meck:expect(imboy_journal, read_partition_page, 4, fun(_, _, _, _) ->
                {error, journal_read_failed}
            end),
            Before = append_calls(),
            Reply = revoke_frame(<<"m-scan-4">>, target_created_at(Now, 60000), <<>>),
            ?assertMatch(
                #{
                    <<"status">> := <<"rejected">>,
                    <<"reason">> := <<"action_journal_transient">>
                },
                Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"recipient cannot revoke the peer's message", fun() ->
            meck:expect(imboy_journal, list_partitions, 0, fun() ->
                {ok, {{1, 1}, [{C2cPartition, 1}]}, leader}
            end),
            meck:expect(imboy_journal, read_partition_page, 4, fun(_, _, _, _) ->
                {ok, {ok, [source_event(<<"m-target-1">>, ?PEER, ?UID, Now - 1000)]}, leader}
            end),
            Before = append_calls(),
            Reply = revoke_frame(<<"m-scan-peer">>, target_created_at(Now, 1000), <<>>),
            ?assertMatch(
                #{
                    <<"status">> := <<"rejected">>,
                    <<"reason">> := <<"target_not_found">>
                },
                Reply
            ),
            ?assertEqual(Before, append_calls())
        end},
        {"partition absent from the journal listing → definitive not-found", fun() ->
            meck:expect(imboy_journal, list_partitions, 0, fun() ->
                {ok, {{1875, 3}, [{<<"c2g:90001">>, 9}]}, leader}
            end),
            Before = append_calls(),
            Reply = revoke_frame(<<"m-scan-5">>, target_created_at(Now, 1000), <<>>),
            ?assertMatch(
                #{<<"status">> := <<"rejected">>, <<"reason">> := <<"target_not_found">>},
                Reply
            ),
            ?assertEqual(Before, append_calls())
        end}
    ].

source_event(Target, Author, Recipient, BirthMs) ->
    #{
        event_type => <<"message.c2c.accepted">>,
        payload => jsone:encode(#{
            <<"msg_id">> => Target,
            <<"from_id">> => Author,
            <<"to_id">> => Recipient,
            <<"accepted_at">> => elib_dt:to_rfc3339(BirthMs)
        })
    }.

identity_cases(_Setup) ->
    [
        ?_assertEqual(
            <<"act:93001:93002">>,
            msg_journal_c2c_action_revoke_edit:partition_key(?UID, ?PEER)
        ),
        ?_assertEqual(
            <<"act:93001:93002:revoke:m-target-1">>,
            msg_journal_c2c_action_revoke_edit:event_id(?UID, ?PEER, <<"revoke">>, <<"m-target-1">>)
        ),
        ?_assertEqual(
            <<"act:93001:93002:edit:m-target-1">>,
            msg_journal_c2c_action_revoke_edit:event_id(?UID, ?PEER, <<"edit">>, <<"m-target-1">>)
        ),
        ?_assertEqual(
            msg_journal_c2c_action_revoke_edit:event_id(?UID, ?PEER, <<"revoke">>, <<"m-1">>),
            msg_journal_c2c_action_revoke_edit:event_id(?UID, ?PEER, <<"revoke">>, <<"m-1">>)
        ),
        %% Window durations (freeze v1 §3).
        ?_assertEqual(
            ?REVOKE_WINDOW_MS, msg_journal_c2c_action_revoke_edit:window_ms(<<"revoke">>)
        ),
        ?_assertEqual(?EDIT_WINDOW_MS, msg_journal_c2c_action_revoke_edit:window_ms(<<"edit">>))
    ].

%% ===================================================================
%% Helpers
%% ===================================================================

expect_committed_append() ->
    meck:expect(imboy_journal, append, 2, fun(Event, _Timeout) ->
        put(captured_event, Event),
        {ok, {ok, committed, maps:get(event_id, Event), maps:get(partition_key, Event), 1}, ?LEADER}
    end).

%% meck call counts are cumulative per suite: assert deltas, not absolutes.
append_calls() ->
    meck:num_calls(imboy_journal, append, 2).

captured_event() ->
    get(captured_event).

%% Frame helpers unwrap the {reply, Map} envelope: every branch of the
%% handler answers with a reply map (ok is never returned on this channel).
revoke_frame(MsgId, CreatedAt, _Extra) ->
    {reply, Reply} = msg_journal_c2c_action_revoke_edit:revoke(
        MsgId,
        ?UID,
        frame_data(#{
            <<"original_msg_id">> => <<"m-target-1">>, <<"target_created_at">> => CreatedAt
        })
    ),
    Reply.

edit_frame(MsgId, CreatedAt, Content) ->
    {reply, Reply} = msg_journal_c2c_action_revoke_edit:edit(
        MsgId,
        ?UID,
        frame_data(#{
            <<"original_msg_id">> => <<"m-target-1">>,
            <<"target_created_at">> => CreatedAt,
            <<"content">> => Content
        })
    ),
    Reply.

frame_data(Payload) ->
    #{
        <<"payload">> => maps:merge(minimal_payload(60000), Payload),
        <<"to">> => ?PEER_BIN,
        journal_auth_context => auth_context(?UID)
    }.

minimal_payload(_ClaimedDelta) ->
    #{<<"original_msg_id">> => <<"m-target-1">>}.

target_created_at(NowMs, DeltaMs) ->
    NowMs - DeltaMs.

auth_context(Uid) ->
    #{
        current_uid => Uid,
        auth_did => ?DID,
        token_type => <<"app">>,
        surface => native
    }.
