-module(msg_journal_c2g_offline).
-moduledoc "Read a bounded device-scoped page of retained C2G WAL events.".

-export([page/3]).

-define(SCAN_LIMIT, 64).
-define(RESET_CURSOR, <<"wal:0:0">>).

-spec page(map(), binary(), pos_integer()) ->
    {ok, map()} | {error, invalid_cursor | unavailable}.
page(Auth, Token, Limit) ->
    case cursor(Token) of
        {ok, Mark} ->
            try
                Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
                {ok, Proof} = msg_journal_ws_session:proof(Auth),
                {ok, {ok, Ranges}, _} = imboy_journal:group_replay_ranges(
                    Proof, remaining(Deadline)
                ),
                {Rows, Next} = scan(
                    seek(Ranges, Mark),
                    min(Limit, ?SCAN_LIMIT),
                    ?SCAN_LIMIT,
                    Auth,
                    Deadline,
                    []
                ),
                {ok, FinalProof} = msg_journal_ws_session:proof(Auth),
                {ok, ok, _} = imboy_journal:check_session_lease(FinalProof, remaining(Deadline)),
                {ok, #{
                    <<"list">> => Rows,
                    <<"total">> => length(Rows),
                    <<"has_more">> => Next =/= ?RESET_CURSOR,
                    <<"next_cursor">> => Next
                }}
            catch
                _:_ -> {error, unavailable}
            end;
        error ->
            {error, invalid_cursor}
    end.

cursor(<<"wal:", Rest/binary>>) when byte_size(Rest) =< 41 ->
    try
        [G, S] = binary:split(Rest, <<":">>, [global]),
        Group = binary_to_integer(G),
        Seq = binary_to_integer(S),
        true = Group >= 0 andalso Seq >= 0,
        {ok, {Group, Seq}}
    catch
        _:_ -> error
    end;
cursor(Token) ->
    case msg_offline_cursor:decode(Token) of
        {ok, _} -> {ok, {0, 0}};
        _ -> error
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
    {ok, {ok, Events}, _} = imboy_journal:read_partition_page(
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
    case imboy_journal:check_group_replay(Group, Epoch, Event, Proof, remaining(Deadline)) of
        {ok, {ok, pending, Seq}, _} ->
            #{
                schema_version := Version,
                payload := Payload,
                accepted_at_ms := Accepted,
                event_id := EventId
            } = Event,
            {ok, Body} = msg_journal_c2g_event:decode(Version, Payload),
            {true, msg_journal_c2g_delivery:envelope(Group, Seq, Accepted, EventId, Body)};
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
