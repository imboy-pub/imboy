-module(msg_journal_c2g_offline).
-moduledoc """
Read a bounded device-scoped page of retained C2G WAL events.

Two lanes are served by one cursor: the message log first (`c2g:`), then the
action log (`c2gact:`) for whatever budget is left. The cursor token names the
lane, so a page resumed mid-action cannot be mistaken for a message position —
the two partitions are different counters.
""".

-export([page/3]).

-define(SCAN_LIMIT, 64).
-define(RESET_CURSOR, <<"wal:0:0">>).
-define(ACTION_START_CURSOR, <<"walact:start">>).

-spec page(map(), binary(), pos_integer()) ->
    {ok, map()} | {error, invalid_cursor | unavailable}.
page(Auth, Token, Limit) ->
    case cursor(Token) of
        {ok, {messages, Mark}} ->
            try
                Deadline = deadline(),
                {Rows, Next} = message_rows(Auth, Mark, Limit, Deadline),
                finish_page(Auth, Rows, Next, Limit, Deadline)
            catch
                _:_ -> {error, unavailable}
            end;
        {ok, {actions, Mark}} ->
            try
                Deadline = deadline(),
                {Rows, Next} = action_rows(Auth, Mark, Limit, Deadline),
                {ok, ok, _} = check_lease(Auth, Deadline),
                {ok, body(Rows, Next)}
            catch
                _:_ -> {error, unavailable}
            end;
        error ->
            {error, invalid_cursor}
    end.

%% The message log is exhausted in this response, so continue with the action log
%% using the remaining budget. When the budget is already spent the next cursor
%% simply points at the action lane; a wasted empty poll is cheaper than dropping
%% a committed action from the replay.
finish_page(Auth, Rows, ?RESET_CURSOR, Limit, Deadline) ->
    case Limit - length(Rows) of
        Budget when Budget =< 0 ->
            {ok, ok, _} = check_lease(Auth, Deadline),
            {ok, body(Rows, ?ACTION_START_CURSOR)};
        Budget ->
            {ActionRows, Next} = action_rows(Auth, {0, 0}, Budget, Deadline),
            {ok, ok, _} = check_lease(Auth, Deadline),
            {ok, body(Rows ++ ActionRows, Next)}
    end;
finish_page(Auth, Rows, Next, _Limit, Deadline) ->
    {ok, ok, _} = check_lease(Auth, Deadline),
    {ok, body(Rows, Next)}.

body(Candidates, Next) ->
    %% A message can expire while later rows or the final lease are checked.
    Now = erlang:system_time(millisecond),
    Rows = [Row || Row <- Candidates, msg_journal_c2g_delivery:unexpired(Row, Now)],
    #{
        <<"list">> => Rows,
        <<"total">> => length(Rows),
        <<"has_more">> => Next =/= ?RESET_CURSOR,
        <<"next_cursor">> => Next
    }.

message_rows(Auth, Mark, Limit, Deadline) ->
    {ok, Proof} = msg_journal_ws_session:proof(Auth),
    {ok, {ok, Ranges}, _} = msg_journal_route_group_read:group_replay_ranges(
        Proof, remaining(Deadline)
    ),
    scan(seek(Ranges, Mark), min(Limit, ?SCAN_LIMIT), ?SCAN_LIMIT, Auth, Deadline, []).

action_rows(Auth, Mark, Limit, Deadline) ->
    {ok, Proof} = msg_journal_ws_session:proof(Auth),
    {ok, {ok, Ranges}, _} = msg_journal_route_group_read:group_action_replay_ranges(
        Proof, remaining(Deadline)
    ),
    scan_actions(seek(Ranges, Mark), min(Limit, ?SCAN_LIMIT), ?SCAN_LIMIT, Auth, Deadline, []).

deadline() ->
    erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms().

check_lease(Auth, Deadline) ->
    {ok, Proof} = msg_journal_ws_session:proof(Auth),
    msg_journal_route_ops:check_session_lease(Proof, remaining(Deadline)).

%% Old clients may have persisted the previous terminal action cursor.
cursor(<<"walact:0:0">>) ->
    {ok, {messages, {0, 0}}};
cursor(?ACTION_START_CURSOR) ->
    {ok, {actions, {0, 0}}};
cursor(<<"walact:", Rest/binary>>) when byte_size(Rest) =< 41 ->
    tag(actions, Rest);
cursor(<<"wal:", Rest/binary>>) when byte_size(Rest) =< 41 ->
    tag(messages, Rest);
cursor(Token) ->
    case msg_offline_cursor:decode(Token) of
        {ok, _} -> {ok, {messages, {0, 0}}};
        _ -> error
    end.

tag(Lane, Rest) ->
    case mark(Rest) of
        {ok, Mark} -> {ok, {Lane, Mark}};
        error -> error
    end.

mark(Rest) ->
    try
        [G, S] = binary:split(Rest, <<":">>, [global]),
        Group = binary_to_integer(G),
        Seq = binary_to_integer(S),
        true = Group >= 0 andalso Seq >= 0,
        {ok, {Group, Seq}}
    catch
        _:_ -> error
    end.

seek([], _) ->
    [];
seek([{Group, _, _, _} | Rest], {AfterGroup, _} = Mark) when Group < AfterGroup ->
    seek(Rest, Mark);
seek([{Group, Epoch, First, Last} | Rest], {Group, Seq}) when Seq =< Last ->
    [{Group, Epoch, max(First, Seq), Last} | Rest];
seek([{Group, _, _, _} | Rest], {Group, _}) ->
    Rest;
seek(Ranges, _) ->
    Ranges.

scan([], _Limit, _Budget, _Auth, _Deadline, Rows) ->
    {lists:reverse(Rows), ?RESET_CURSOR};
scan([{Group, _, First, _} | _], Limit, Budget, _Auth, _Deadline, Rows) when
    Limit =:= 0; Budget =:= 0
->
    {
        lists:reverse(Rows),
        <<"wal:", (integer_to_binary(Group))/binary, ":", (integer_to_binary(First))/binary>>
    };
scan([{Group, Epoch, First, Last} | Rest], Limit, Budget, Auth, Deadline, Rows) ->
    Count = min(min(Limit, Budget), Last - First + 1),
    Partition = <<"c2g:", (integer_to_binary(Group))/binary>>,
    {ok, {ok, Events}, _} = msg_journal_route_ops:read_partition_page(
        Partition, First, Count, remaining(Deadline)
    ),
    true = length(Events) =:= Count,
    Page = lists:filtermap(fun(Event) -> replay(Group, Epoch, Event, Auth, Deadline) end, Events),
    Next = First + Count,
    Ranges =
        case Next =< Last of
            true -> [{Group, Epoch, Next, Last} | Rest];
            false -> Rest
        end,
    scan(Ranges, Limit - length(Page), Budget - Count, Auth, Deadline, lists:reverse(Page, Rows)).

replay(Group, Epoch, Event, Auth, Deadline) ->
    {ok, Proof} = msg_journal_ws_session:proof(Auth),
    case
        msg_journal_route_group_read:check_group_replay_tenure(
            Group, Epoch, Event, Proof, remaining(Deadline)
        )
    of
        {ok, {ok, pending, Seq, MemberVersion}, _} ->
            #{
                accepted_at_ms := Accepted,
                event_id := EventId
            } = Event,
            {ok, Body} = msg_journal_c2g_event:decode_event(Event),
            Frame = msg_journal_c2g_delivery:envelope(
                Group, Seq, Accepted, EventId, Body, {Epoch, MemberVersion}
            ),
            case msg_journal_c2g_delivery:unexpired(Frame, erlang:system_time(millisecond)) of
                true -> {true, Frame};
                false -> false
            end;
        {ok, {ok, acknowledged, _}, _} ->
            false;
        {ok, {error, group_delivery_denied}, _} ->
            false;
        _ ->
            error(replay_authority_unavailable)
    end.

remaining(Deadline) ->
    Time = Deadline - erlang:monotonic_time(millisecond),
    true = Time > 0,
    Time.

%% The action lane mirrors the message scan but keeps its own cursor prefix, and
%% gates every event through the action replay authority instead of the message
%% delivery one.
scan_actions([], _Limit, _Budget, _Auth, _Deadline, Rows) ->
    {lists:reverse(Rows), ?RESET_CURSOR};
scan_actions([{Group, _, First, _} | _], Limit, Budget, _Auth, _Deadline, Rows) when
    Limit =:= 0; Budget =:= 0
->
    {
        lists:reverse(Rows),
        <<"walact:", (integer_to_binary(Group))/binary, ":", (integer_to_binary(First))/binary>>
    };
scan_actions([{Group, Epoch, First, Last} | Rest], Limit, Budget, Auth, Deadline, Rows) ->
    Count = min(min(Limit, Budget), Last - First + 1),
    Partition = <<"c2gact:", (integer_to_binary(Group))/binary>>,
    {ok, {ok, Events}, _} = msg_journal_route_ops:read_partition_page(
        Partition, First, Count, remaining(Deadline)
    ),
    true = length(Events) =:= Count,
    Page = lists:filtermap(
        fun(Event) -> replay_action(Group, Epoch, Event, Auth, Deadline) end, Events
    ),
    Next = First + Count,
    Ranges =
        case Next =< Last of
            true -> [{Group, Epoch, Next, Last} | Rest];
            false -> Rest
        end,
    scan_actions(
        Ranges, Limit - length(Page), Budget - Count, Auth, Deadline, lists:reverse(Page, Rows)
    ).

replay_action(Group, Epoch, Event, Auth, Deadline) ->
    {ok, Proof} = msg_journal_ws_session:proof(Auth),
    case
        msg_journal_route_group_read:check_group_action_replay(
            Group, Epoch, Event, Proof, remaining(Deadline)
        )
    of
        {ok, {ok, pending, Seq}, _} ->
            #{payload := Payload} = Event,
            {ok, Frame} = msg_journal_c2g_action:decode_event(Seq, Payload),
            {true, msg_journal_c2g_delivery:offline_action_envelope(Event, Frame)};
        {ok, {ok, acknowledged, _}, _} ->
            false;
        {ok, {error, group_delivery_denied}, _} ->
            false;
        _ ->
            error(replay_action_authority_unavailable)
    end.
