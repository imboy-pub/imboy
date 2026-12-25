-module(msg_journal_channel_feed_replay).
-moduledoc "Release retained channel content only with current Journal authority.".
-export([edit_payload/2, moderation_input/5]).

-spec edit_payload(map(), pos_integer()) -> {ok, map() | false} | {error, term()}.
edit_payload(
    #{
        <<"channel_id">> := Channel,
        <<"message_id">> := Message,
        <<"channel_edit_recipient">> := Recipient,
        <<"channel_edit_generation">> := Generation,
        <<"channel_edit_revision">> := Revision,
        <<"content">> := Content,
        <<"edited_at">> := EditedAt
    } = Notice,
    User
) when
    is_integer(Channel),
    Channel > 0,
    is_integer(Message),
    Message > 0,
    is_integer(Recipient),
    Recipient > 0,
    Recipient =:= User,
    is_integer(Generation),
    Generation >= 0,
    is_binary(Revision),
    byte_size(Revision) =:= 32,
    is_binary(Content),
    is_binary(EditedAt)
->
    replay(Channel, Message, User, Generation, fun(State, _, _) ->
        case latest_edit(State, Revision, Content, EditedAt) of
            {ok, true} ->
                {ok,
                    maps:with(
                        [<<"channel_id">>, <<"message_id">>, <<"content">>, <<"edited_at">>], Notice
                    )};
            Other ->
                Other
        end
    end);
edit_payload(#{<<"channel_edit_recipient">> := Recipient}, User) when Recipient =/= User ->
    {ok, false};
edit_payload(_, _) ->
    {error, invalid_channel_edit_notice}.

replay(Channel, Message, User, Generation, Render) ->
    try
        {ok, _} = msg_journal_channel_cutover:ownership_precondition(Channel),
        {ok, Status} = msg_journal_channel_cutover:replay_status_precondition(Channel),
        {ok, Audience, Rows} = msg_journal_channel_cutover:audience_for_write(Channel),
        case entitled(User, Generation, Rows) of
            false ->
                {ok, false};
            true ->
                replay_entitled(Channel, Message, User, Generation, Status, Audience, Rows, Render)
        end
    catch
        _:_ -> {error, channel_feed_authority_unavailable}
    end.

replay_entitled(Channel, Message, User, Generation, Status, Audience, Rows, Render) ->
    {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
    Scope = <<"channel:", (integer_to_binary(Channel))/binary>>,
    Partition = imboy_journal:fenced_event_partition(Tenant, Scope),
    Timeout = msg_journal_projector:timeout_ms(),
    {ok, {{_, _}, Head}, _} = msg_journal_route_lease:partition_head(Partition, Timeout),
    {ok, State} = msg_journal_channel_message_origin:current(Channel, Message, Head, Timeout),
    case Render(State, Partition, Timeout) of
        {ok, Body} when is_map(Body) ->
            {ok, Status} = msg_journal_channel_cutover:replay_status_precondition(Channel),
            {ok, Audience} = msg_journal_channel_cutover:audience_precondition(Channel, Rows),
            {ok, {{_, _}, Head}, _} = msg_journal_route_lease:partition_head(Partition, Timeout),
            case entitled(User, Generation, Rows) of
                true -> {ok, Body};
                false -> {ok, false}
            end;
        Result ->
            Result
    end.

%% Edit moderation needs the original type and attachment metadata, never a client guess.
moderation_input(Channel, Message, #{publish_seq := Seq, author := Actor}, Partition, Timeout) ->
    #{
        <<"kind">> := <<"publish">>,
        <<"actor_id">> := Actor,
        <<"msg_type">> := Type,
        <<"message_payload">> := Payload
    } =
        read_event(Channel, Message, Partition, Seq, Timeout),
    {Type, Payload}.

read_event(Channel, Message, Partition, Seq, Timeout) ->
    {ok, {ok, [#{partition_key := Partition, partition_seq := Seq, payload := Payload} = Event]}, _} =
        msg_journal_route_ops:read_partition_page(Partition, Seq, 1, Timeout),
    {ok, ok, _} = msg_journal_route_lease:verify_fenced_event(Event, Timeout),
    #{<<"domain">> := <<"channel_feed">>, <<"channel_id">> := Channel, <<"message_id">> := Message} =
        Body =
        json:decode(Payload),
    Body.

entitled(User, Generation, Rows) ->
    Now = erlang:system_time(millisecond),
    lists:any(
        fun
            (
                #{
                    <<"user_id">> := Uid,
                    <<"activation_version">> := Gen,
                    <<"valid_until_ms">> := Until
                }
            ) when
                Uid =:= User, Gen =:= Generation
            ->
                Until =:= null orelse (is_integer(Until) andalso Until > Now);
            (_) ->
                false
        end,
        Rows
    ).

latest_edit(#{state := State}, _, _, _) when State =:= revoked; State =:= deleted ->
    {ok, false};
latest_edit(
    #{state := active, last_edit := {Revision, Digest, Accepted, _}}, Revision, Content, EditedAt
) ->
    {ok, crypto:hash(sha256, Content) =:= Digest andalso elib_dt:to_rfc3339(Accepted) =:= EditedAt};
latest_edit(#{state := active, last_edit := _}, _, _, _) ->
    {ok, false};
latest_edit(_, _, _, _) ->
    {error, channel_edit_authority_unavailable}.
