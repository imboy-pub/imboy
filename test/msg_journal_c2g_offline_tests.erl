-module(msg_journal_c2g_offline_tests).

-moduledoc """
Offline C2G replay page over the two WAL lanes.

The message log and the action log are separate partitions, so one cursor cannot
encode both by position alone. These tests pin the contract: a group with no
pending messages still returns its retained actions, the token moves into the
action lane, an acknowledged action is not resent, and an action page that ran out
of budget resumes at its own position.
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 94001).
-define(GROUP, 61).
-define(EPOCH, 3).
-define(LEADER, {imboy_journal@localhost, node()}).

setup() ->
    meck:new(imboy_journal, [non_strict, no_link, passthrough]),
    meck:new(msg_journal_ws_session, [non_strict, no_link, passthrough]),
    ok.

cleanup(_) ->
    _ =
        (try
            meck:unload(msg_journal_ws_session)
        catch
            _:_ -> ok
        end),
    _ =
        (try
            meck:unload(imboy_journal)
        catch
            _:_ -> ok
        end),
    ok.

auth() ->
    #{current_uid => ?UID, auth_did => <<"dev-1">>, journal_auth_context => #{}}.

expect_proof() ->
    meck:expect(msg_journal_ws_session, proof, 1, fun(_) ->
        {ok, #{expires_at_ms => erlang:system_time(millisecond) + 30000}}
    end).

expect_lease() ->
    meck:expect(imboy_journal, check_session_lease, 2, fun(_P, _T) -> {ok, ok, ?LEADER} end).

expect_no_messages() ->
    meck:expect(imboy_journal, group_replay_ranges, 2, fun(_P, _T) ->
        {ok, {ok, []}, ?LEADER}
    end).

expect_action_ranges(Ranges) ->
    meck:expect(imboy_journal, group_action_replay_ranges, 2, fun(_P, _T) ->
        {ok, {ok, Ranges}, ?LEADER}
    end).

request(Kind, Content) ->
    #{
        kind => Kind,
        id => <<"req-r">>,
        target => <<"c2g:abc">>,
        target_msg_id => <<"m-77">>,
        content => Content,
        window_ms =>
            case Kind of
                read -> 0;
                revoke -> 120000;
                edit -> 86400000
            end
    }.

action_event(Kind, Content, Seq) ->
    #{
        event_id => <<"group-action:x">>,
        event_type => <<"message.c2g.action.v1">>,
        partition_key => <<"c2gact:61">>,
        schema_version => 1,
        payload => term_to_binary({?GROUP, ?EPOCH, ?UID, request(Kind, Content)}),
        partition_seq => Seq,
        accepted_at_ms => 1000
    }.

expect_events(Events) ->
    meck:expect(imboy_journal, read_partition_page, 4, fun(_P, _From, _Count, _T) ->
        {ok, {ok, Events}, ?LEADER}
    end).

expect_action_gate(Status) ->
    meck:expect(imboy_journal, check_group_action_replay, 5, fun(_G, _E, Event, _P, _T) ->
        {ok, {ok, Status, maps:get(partition_seq, Event)}, ?LEADER}
    end).

a_group_without_messages_still_replays_its_actions_test() ->
    setup(),
    expect_proof(),
    expect_lease(),
    expect_no_messages(),
    expect_action_ranges([{?GROUP, ?EPOCH, 1, 1}]),
    expect_events([action_event(read, <<>>, 1)]),
    expect_action_gate(pending),
    {ok, Page} = msg_journal_c2g_offline:page(auth(), <<"wal:0:0">>, 10),
    [Row] = maps:get(<<"list">>, Page),
    ?assertEqual(<<"message_read_sync">>, maps:get(<<"action">>, Row)),
    ?assertEqual(<<"c2g">>, maps:get(<<"conversation_type">>, maps:get(<<"payload">>, Row))),
    ?assertEqual([<<"m-77">>], maps:get(<<"msg_ids">>, maps:get(<<"payload">>, Row))),
    ?assertEqual(<<"group-action:x">>, maps:get(<<"journal_event_id">>, Row)),
    %% The lane is part of the token: a `c2gact:` position must never be replayed
    %% as a `c2g:` position.
    ?assertEqual(<<"walact:0:0">>, maps:get(<<"next_cursor">>, Page)),
    ?assertEqual(false, maps:get(<<"has_more">>, Page)),
    cleanup(ok).

an_acknowledged_action_is_not_resent_test() ->
    setup(),
    expect_proof(),
    expect_lease(),
    expect_no_messages(),
    expect_action_ranges([{?GROUP, ?EPOCH, 1, 1}]),
    expect_events([action_event(edit, <<"new">>, 1)]),
    expect_action_gate(acknowledged),
    {ok, Page} = msg_journal_c2g_offline:page(auth(), <<"wal:0:0">>, 10),
    ?assertEqual([], maps:get(<<"list">>, Page)),
    ?assertEqual(<<"walact:0:0">>, maps:get(<<"next_cursor">>, Page)),
    cleanup(ok).

an_action_page_resumes_at_its_own_position_test() ->
    setup(),
    expect_proof(),
    expect_lease(),
    expect_no_messages(),
    expect_action_ranges([{?GROUP, ?EPOCH, 2, 5}]),
    expect_events([action_event(revoke, <<>>, 2)]),
    expect_action_gate(pending),
    {ok, Page} = msg_journal_c2g_offline:page(auth(), <<"walact:61:2">>, 1),
    ?assertEqual(1, maps:get(<<"total">>, Page)),
    [Row] = maps:get(<<"list">>, Page),
    ?assertEqual(<<"message_revoke">>, maps:get(<<"action">>, Row)),
    ?assertEqual(<<"walact:61:3">>, maps:get(<<"next_cursor">>, Page)),
    ?assertEqual(true, maps:get(<<"has_more">>, Page)),
    cleanup(ok).

an_exhausted_budget_still_points_at_the_action_lane_test() ->
    setup(),
    expect_proof(),
    expect_lease(),
    expect_no_messages(),
    expect_action_ranges([]),
    expect_events([]),
    {ok, Page} = msg_journal_c2g_offline:page(auth(), <<"wal:0:0">>, 10),
    %% Nothing to send anywhere, but the next poll must still be able to look at
    %% the action log rather than silently declaring the replay complete.
    ?assertEqual([], maps:get(<<"list">>, Page)),
    ?assertEqual(<<"walact:0:0">>, maps:get(<<"next_cursor">>, Page)),
    ?assertEqual(false, maps:get(<<"has_more">>, Page)),
    cleanup(ok).

an_invalid_cursor_is_rejected_test() ->
    setup(),
    ?assertEqual({error, invalid_cursor}, msg_journal_c2g_offline:page(auth(), <<"nope">>, 10)),
    ?assertEqual(
        {error, invalid_cursor}, msg_journal_c2g_offline:page(auth(), <<"walact:x:1">>, 10)
    ),
    cleanup(ok).
