-module(msg_journal_channel_message_origin).
-moduledoc "Read immutable channel message origin for Backend authorization.".
-export([get/2, current/4, delivery_message/4, delivery_message/5, remember_committed_publish/1]).

-spec delivery_message(pos_integer(), pos_integer(), pos_integer(), non_neg_integer()) ->
    {ok, map() | false} | {error, term()}.
delivery_message(Channel, Message, User, Generation) ->
    delivery_message(Channel, Message, User, Generation, true).

-spec delivery_message(pos_integer(), pos_integer(), pos_integer(), non_neg_integer(), boolean()) ->
    {ok, map() | false} | {error, term()}.
delivery_message(Channel, Message, User, Generation, PgAvailable) ->
    case msg_journal_channel_cutover:ownership_precondition(Channel) of
        {ok, Owner} ->
            deliver_owned(Channel, Message, User, Generation, Owner, PgAvailable);
        {error, channel_feed_not_owned} when PgAvailable ->
            channel_subscription_repo:publish_recipient_message(Channel, Message, User, Generation);
        {error, _} = Error ->
            Error
    end.

deliver_owned(Channel, Message, User, Generation, Owner, PgAvailable) ->
    case delivery_fences(Channel, User, Generation) of
        {ok, Fences} when is_list(Fences) ->
            deliver_body(Channel, Message, User, Generation, [Owner | Fences], PgAvailable);
        {error, channel_feed_inactive} ->
            {ok, false};
        {error, organization_membership_revoked} ->
            {ok, false};
        {error, workspace_membership_revoked} ->
            {ok, false};
        Other ->
            Other
    end.

delivery_fences(Channel, User, Generation) ->
    case msg_journal_channel_cutover:status_precondition(Channel) of
        {ok, {_, _, Status} = StatusFence} ->
            case msg_journal_channel_cutover:audience_for_write(Channel) of
                {ok, Audience, Rows} ->
                    Now = erlang:system_time(millisecond),
                    case
                        lists:any(
                            fun(Row) -> current_recipient(Row, User, Generation, Now) end, Rows
                        )
                    of
                        true ->
                            case parent_fences(Status, User) of
                                {ok, Parent} -> {ok, [StatusFence, Audience | Parent]};
                                {error, _} = Error -> Error
                            end;
                        false ->
                            {ok, false}
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

current_recipient(
    #{
        <<"user_id">> := User,
        <<"activation_version">> := Generation,
        <<"valid_until_ms">> := Until
    },
    User,
    Generation,
    Now
) ->
    Until =:= null orelse (is_integer(Until) andalso Until > Now);
current_recipient(_, _, _, _) ->
    false.

parent_fences(<<"active:workspace:organization:", Org:64/unsigned, Workspace:64/unsigned>>, User) ->
    msg_journal_organization_member_revision:workspace_preconditions(Org, Workspace, User);
parent_fences(<<"active:workspace:standalone:", Workspace:64/unsigned>>, User) ->
    case msg_journal_workspace_member_revision:precondition(Workspace, User) of
        {ok, Fence} -> {ok, [Fence]};
        {error, _} = Error -> Error
    end;
parent_fences(<<"active:workspace:standalone">>, _) ->
    {error, channel_parent_authority_required};
parent_fences(_, _) ->
    {ok, []}.

deliver_body(Channel, Message, User, Generation, Fences, PgAvailable) ->
    Timeout = msg_journal_projector:timeout_ms(),
    case partition(Channel) of
        {ok, Partition} ->
            case msg_journal_route_lease:partition_head(Partition, Timeout) of
                {ok, {{_, _}, Head}, _} ->
                    Result = current_message(
                        Channel, Message, User, Generation, Head, Timeout, PgAvailable
                    ),
                    confirm_delivery(
                        Result, Channel, User, Generation, Partition, Head, Fences, Timeout
                    );
                _ ->
                    {error, channel_feed_head_unavailable}
            end;
        {error, _} = Error ->
            Error
    end.

current_message(Channel, Message, User, Generation, Head, Timeout, PgAvailable) ->
    case delivery_origin(Channel, Message, Head, Timeout, PgAvailable) of
        {ok, #{state := State}} when State =/= active -> {ok, false};
        {ok, #{publish_seq := Seq} = Origin} ->
            case read_event(Channel, Message, Seq, <<"publish">>, Timeout) of
                {ok, Body} ->
                    case publication_recipient(Body, User, Generation) of
                        true ->
                            case wire_message(Body, Origin, Channel, Message, Timeout) of
                                {error, reclaimed} ->
                                    projected_message(
                                        Channel, Message, User, Generation, Origin, PgAvailable
                                    );
                                Result ->
                                    Result
                            end;
                        false ->
                            {ok, false}
                    end;
                {error, reclaimed} ->
                    projected_message(Channel, Message, User, Generation, Origin, PgAvailable);
                {error, _} = Error ->
                    Error
            end;
        {ok, Origin} ->
            projected_message(Channel, Message, User, Generation, Origin, PgAvailable);
        {error, _} = Error ->
            Error
    end.

delivery_origin(Channel, Message, Head, Timeout, true) ->
    current(Channel, Message, Head, Timeout);
delivery_origin(Channel, Message, Head, Timeout, false) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case partition(Channel) of
        {ok, Partition} ->
            Origin =
                case imboy_cache:get(key(Channel, Message)) of
                    {ok, Cached} -> Cached;
                    undefined -> #{position => 0}
                end,
            case scan(Partition, Channel, Message, Head, Origin, Deadline) of
                {ok, #{author := _} = Latest} ->
                    ok = remember(key(Channel, Message), Latest),
                    {ok, Latest};
                {ok, _} ->
                    {error, channel_feed_message_origin_missing};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

publication_recipient(
    #{<<"recipients">> := Rows, <<"accepted_at_ms">> := At}, User, Generation
) when
    is_list(Rows)
->
    lists:any(fun(Row) -> current_recipient(Row, User, Generation, At) end, Rows);
publication_recipient(_, _, _) ->
    false.

projected_message(_, _, _, _, _, false) ->
    {error, channel_feed_projection_pending};
projected_message(Channel, Message, User, Generation, Origin, true) ->
    case channel_subscription_repo:publish_recipient_message(Channel, Message, User, Generation) of
        {ok, #{<<"content">> := Content}} = Result ->
            case maps:get(last_edit, Origin, undefined) of
                {_, Hash, _, _} ->
                    case crypto:hash(sha256, Content) =:= Hash of
                        true -> Result;
                        false -> {error, channel_feed_projection_pending}
                    end;
                undefined ->
                    Result
            end;
        {ok, false} ->
            {error, channel_feed_projection_pending};
        {error, _} = Error ->
            Error
    end.

confirm_delivery(
    {ok, Body}, Channel, User, Generation, Partition, Head, [Owner | Fences], Timeout
) when
    is_map(Body)
->
    Keys = [Key || {Key, _, _} <- [Owner | Fences]],
    case journal_revision_guard:read_states(Keys) of
        {ok, States} ->
            Valid = lists:all(
                fun({Key, Rev, Value}) ->
                    maps:get(Key, States, undefined) =:= {resolved, Rev, Value}
                end,
                [Owner | Fences]
            ),
            case
                {Valid, delivery_fences(Channel, User, Generation),
                    msg_journal_route_lease:partition_head(Partition, Timeout)}
            of
                {true, {ok, Fences}, {ok, {{_, _}, Head}, _}} ->
                    case msg_journal_channel_cutover:publication_info(Channel) of
                        Info when map_size(Info) > 0 ->
                            {ok, Body#{<<"channel_publication_info">> => Info}};
                        _ ->
                            {ok, Body}
                    end;
                _ ->
                    {error, channel_feed_delivery_changed}
            end;
        {error, _} = Error ->
            Error
    end;
confirm_delivery(Result, _, _, _, _, _, _, _) ->
    Result.

wire_message(
    #{
        <<"actor_id">> := Actor,
        <<"accepted_at_ms">> := At,
        <<"content">> := Original,
        <<"msg_type">> := Type,
        <<"message_payload">> := Payload,
        <<"author_name">> := Name,
        <<"author_avatar">> := Avatar
    },
    Origin,
    Channel,
    Message,
    Timeout
) when
    is_binary(Original), is_binary(Type), is_map(Payload), is_binary(Name), is_binary(Avatar)
->
    case latest_content(Origin, Channel, Message, Original, Timeout) of
        {ok, Content} ->
            {ok, #{
                <<"id">> => Message,
                <<"channel_id">> => Channel,
                <<"author_id">> => Actor,
                <<"content">> => Content,
                <<"msg_type">> => Type,
                <<"payload">> => Payload,
                <<"author_name">> => Name,
                <<"author_avatar">> => Avatar,
                <<"created_at">> => At
            }};
        {error, _} = Error ->
            Error
    end;
wire_message(_, _, _, _, _) ->
    {error, invalid_channel_feed_publish}.

latest_content(#{last_edit := {Revision, Hash, At, Seq}}, Channel, Message, _, Timeout) ->
    case read_event(Channel, Message, Seq, <<"edit">>, Timeout) of
        {ok, #{<<"revision">> := Revision, <<"accepted_at_ms">> := At, <<"content">> := Content}} when
            is_binary(Content)
        ->
            case crypto:hash(sha256, Content) of
                Hash -> {ok, Content};
                _ -> {error, invalid_channel_feed_edit}
            end;
        {error, reclaimed} = Error ->
            Error;
        _ ->
            {error, channel_feed_edit_unavailable}
    end;
latest_content(_, _, _, Original, _) ->
    {ok, Original}.

read_event(Channel, Message, Seq, Kind, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case partition(Channel) of
        {ok, Partition} ->
            case msg_journal_route_ops:read_partition_page(Partition, Seq, 1, Timeout) of
                {ok, {ok, [#{partition_key := Partition, partition_seq := Seq} = Event]}, _} ->
                    verify_event(Event, Channel, Message, Kind, Deadline);
                {ok, {error, {sequence_reclaimed, _}}, _} ->
                    {error, reclaimed};
                {error, {sequence_reclaimed, _}} ->
                    {error, reclaimed};
                _ ->
                    {error, channel_feed_publish_unavailable}
            end;
        {error, _} = Error ->
            Error
    end.

verify_event(Event, Channel, Message, Kind, Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Time when Time > 0 ->
            case msg_journal_route_lease:verify_fenced_event(Event, Time) of
                {ok, ok, _} -> decode_event(Event, Channel, Message, Kind);
                {error, _} = Error -> Error;
                _ -> {error, invalid_channel_feed_publish}
            end;
        _ ->
            {error, channel_feed_state_timeout}
    end.

decode_event(
    #{
        payload := Payload,
        producer_id := Producer,
        accepted_at_ms := Accepted,
        schema_version := 1
    },
    Channel,
    Message,
    Kind
) when
    is_integer(Accepted), Accepted > 0
->
    try json:decode(Payload) of
        #{
            <<"domain">> := <<"channel_feed">>,
            <<"kind">> := Kind,
            <<"channel_id">> := Channel,
            <<"message_id">> := Message,
            <<"actor_id">> := Actor
        } = Body when is_integer(Actor), Actor > 0 ->
            case integer_to_binary(Actor) of
                Producer -> {ok, Body#{<<"accepted_at_ms">> => Accepted}};
                _ -> {error, invalid_channel_feed_producer}
            end;
        _ ->
            {error, invalid_channel_feed_publish}
    catch
        error:_ -> {error, invalid_channel_feed_publish}
    end;
decode_event(_, _, _, _) ->
    {error, invalid_channel_feed_publish}.

-spec get(pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
get(Channel, Message) when is_integer(Channel), Channel > 0, is_integer(Message), Message > 0 ->
    Key = key(Channel, Message),
    case imboy_cache:get(Key) of
        {ok, Origin} ->
            {ok, Origin};
        undefined ->
            case partition(Channel) of
                {ok, Partition} -> load(Channel, Message, Partition, Key);
                {error, _} = Error -> Error
            end
    end;
get(_, _) ->
    {error, invalid_channel_feed_message_origin}.

-spec current(pos_integer(), pos_integer(), non_neg_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
current(Channel, Message, Head, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Key = key(Channel, Message),
    case partition(Channel) of
        {ok, Partition} ->
            Current =
                case imboy_cache:get(Key) of
                    {ok, Origin} -> scan(Partition, Channel, Message, Head, Origin, Deadline);
                    undefined -> scan(Partition, Channel, Message, Head, #{position => 0}, Deadline)
                end,
            finish_current(Current, Partition, Channel, Message, Head, Key, Deadline);
        {error, _} = Error ->
            Error
    end.

finish_current({ok, #{author := _} = Latest}, _, _, _, _, Key, _) ->
    ok = remember(Key, Latest),
    {ok, Latest};
finish_current(Result, Partition, Channel, Message, Head, Key, Deadline) when
    element(1, Result) =:= ok; Result =:= {error, reclaimed}
->
    case load(Channel, Message, Partition, Key) of
        {ok, Fresh} -> scan(Partition, Channel, Message, Head, Fresh, Deadline);
        {error, _} = Error -> Error
    end;
finish_current({error, _} = Error, _, _, _, _, _, _) ->
    Error.

load(Channel, Message, Partition, Key) ->
    Consumer = application:get_env(imboy, projector_consumer_id, <<"postgres-projector-v1">>),
    case channel_message_repo:feed_message_origin(Channel, Message, Consumer, Partition) of
        {ok, Origin} ->
            ok = remember(Key, Origin),
            {ok, Origin};
        {error, _} = Error ->
            Error
    end.

partition(Channel) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            Scope = <<"channel:", (integer_to_binary(Channel))/binary>>,
            {ok, imboy_journal:fenced_event_partition(Tenant, Scope)};
        _ ->
            {error, journal_channel_tenant_unavailable}
    end.

scan(_, _, _, Head, #{position := Head} = Origin, _) ->
    {ok, Origin};
scan(Partition, Channel, Message, Head, #{position := Position} = Origin, Deadline) when
    Position < Head
->
    case Deadline - erlang:monotonic_time(millisecond) of
        Time when Time > 0 ->
            Size = min(
                Head - Position, application:get_env(imboy_journal, max_read_page_size, 1000)
            ),
            case msg_journal_route_ops:read_partition_page(Partition, Position + 1, Size, Time) of
                {ok, {ok, [_ | _] = Page}, _} ->
                    case apply_page(Page, Partition, Channel, Message, Origin) of
                        {ok, Next} -> scan(Partition, Channel, Message, Head, Next, Deadline);
                        {error, _} = Error -> Error
                    end;
                {ok, {error, {sequence_reclaimed, Through}}, _} ->
                    resume_after_reclaim(
                        Partition, Channel, Message, Head, Origin, Through, Deadline
                    );
                {error, {sequence_reclaimed, Through}} ->
                    resume_after_reclaim(
                        Partition, Channel, Message, Head, Origin, Through, Deadline
                    );
                _ ->
                    {error, channel_feed_state_unavailable}
            end;
        _ ->
            {error, channel_feed_state_timeout}
    end;
scan(_, _, _, _, _, _) ->
    {error, channel_feed_head_changed}.

resume_after_reclaim(
    Partition, Channel, Message, Head, #{position := Position} = Origin, Through, Deadline
) when
    not is_map_key(author, Origin), is_integer(Through), Through > Position, Through =< Head
->
    scan(Partition, Channel, Message, Head, Origin#{position := Through}, Deadline);
resume_after_reclaim(_, _, _, _, _, _, _) ->
    {error, reclaimed}.

apply_page([], _, _, _, Origin) ->
    {ok, Origin};
apply_page(
    [#{partition_key := Partition, partition_seq := Seq, payload := Binary} = Event | Rest],
    Partition,
    Channel,
    Message,
    #{position := Position} = Origin
) when Seq =:= Position + 1 ->
    try json:decode(Binary) of
        #{<<"domain">> := <<"channel_feed">>, <<"channel_id">> := Channel} = Body ->
            Next = feed_state(Body, Event, Message, Origin#{position := Seq}),
            apply_page(Rest, Partition, Channel, Message, Next);
        _ ->
            {error, invalid_channel_feed_state_event}
    catch
        error:_ -> {error, invalid_channel_feed_state_event}
    end;
apply_page(_, _, _, _, _) ->
    {error, invalid_channel_feed_state_page}.

feed_state(
    #{<<"message_id">> := Message, <<"kind">> := <<"delete">>}, _, Message, #{author := _} = Origin
) ->
    Origin#{state := deleted};
feed_state(
    #{<<"message_id">> := Message, <<"kind">> := <<"revoke">>},
    _,
    Message,
    #{state := active} = Origin
) ->
    Origin#{state := revoked};
feed_state(
    #{
        <<"message_id">> := Message,
        <<"kind">> := <<"edit">>,
        <<"revision">> := Revision,
        <<"content">> := Content
    },
    #{accepted_at_ms := Accepted, partition_seq := Seq},
    Message,
    #{state := active} = Origin
) when
    is_binary(Revision),
    byte_size(Revision) =:= 32,
    is_binary(Content),
    is_integer(Accepted),
    Accepted > 0
->
    Origin#{last_edit => {Revision, crypto:hash(sha256, Content), Accepted, Seq}};
feed_state(
    #{<<"message_id">> := Message, <<"kind">> := <<"publish">>, <<"actor_id">> := Actor},
    #{
        event_type := <<"event.fenced.v1">>,
        schema_version := 1,
        producer_id := Producer,
        accepted_at_ms := Accepted
    },
    Message,
    #{position := Seq} = Origin
) when
    not is_map_key(author, Origin), is_integer(Actor), Actor > 0, is_integer(Accepted), Accepted > 0
->
    case integer_to_binary(Actor) =:= Producer of
        true ->
            Origin#{
                author => Actor, created_at_ms => Accepted, state => active, publish_seq => Seq
            };
        false ->
            error(invalid_channel_feed_producer)
    end;
feed_state(_, _, _, Origin) ->
    Origin.

%% The caller supplies only the verified, persisted publish event.
-spec remember_committed_publish(map()) -> ok.
remember_committed_publish(#{accepted_at_ms := Accepted, partition_seq := Seq, payload := Data}) when
    is_integer(Accepted), Accepted > 0, is_integer(Seq), Seq > 0, is_binary(Data)
->
    case json:decode(Data) of
        #{
            <<"domain">> := <<"channel_feed">>,
            <<"kind">> := <<"publish">>,
            <<"channel_id">> := Channel,
            <<"message_id">> := Message,
            <<"actor_id">> := Actor
        } when
            is_integer(Channel),
            Channel > 0,
            is_integer(Message),
            Message > 0,
            is_integer(Actor),
            Actor > 0
        ->
            remember(key(Channel, Message), #{
                author => Actor,
                created_at_ms => Accepted,
                state => active,
                position => Seq,
                publish_seq => Seq
            });
        _ ->
            ok
    end;
remember_committed_publish(_) ->
    ok.

key(Channel, Message) ->
    {local_cache, journal_channel_message_origin, Channel, Message}.

remember(Key, Origin) ->
    imboy_cache:set(Key, Origin, application:get_env(imboy, journal_lease_ttl_seconds, 2040)).
