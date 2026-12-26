-module(msg_journal_channel_feed_writer).
-moduledoc "Append a Backend-authorized channel mutation to the fenced Journal partition.".
-export([append_authorized/6, append_authorized/7, enterprise_publish_request/5]).
-export([publish_receipt/4, publish_request_sha256/1]).

-spec publish_receipt(pos_integer(), binary(), map(), pos_integer()) -> term().
publish_receipt(Channel, RequestId, #{actor := Actor, tenant := Tenant} = Proof, Timeout) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            case publish_receipt_revisions(Channel, Actor) of
                {ok, Revisions} ->
                    Request = #{
                        scope => channel_scope(Channel),
                        request_id => RequestId,
                        expected_revisions => Revisions
                    },
                    msg_journal_route_lease:fenced_event_receipt(Request, Proof, Timeout);
                {error, _} = Error ->
                    Error
            end;
        _ ->
            {error, journal_channel_tenant_mismatch}
    end.

publish_receipt_revisions(Channel, Actor) ->
    case msg_journal_channel_cutover:ownership_precondition(Channel) of
        {ok, Owner} ->
            case msg_journal_channel_cutover:publish_moderation_precondition(Channel) of
                {ok, _, Status} -> publish_receipt_authority(Channel, Actor, Status, Owner);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

publish_receipt_authority(Channel, Actor, Status, Owner) ->
    case channel_admin_revision:posting_precondition(Channel, Actor) of
        {ok, Role} ->
            case msg_journal_channel_cutover:publish_parent_preconditions(Status, Actor) of
                {ok, Parent} -> {ok, [Owner, Status, Role | Parent]};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

-spec publish_request_sha256(map()) -> binary().
publish_request_sha256(#{
    <<"client_request_id">> := Request,
    <<"content">> := Content,
    <<"msg_type">> := Type,
    <<"message_payload">> := Payload
}) ->
    crypto:hash(
        sha256,
        term_to_binary({channel_publish_v1, Request, Content, Type, Payload}, [deterministic])
    ).

%% INT-50 Human publishing uses the verified audience rather than an admin role.
%% The enterprise append independently verifies the live fences in Ra.
-spec enterprise_publish_request(pos_integer(), binary(), map(), map(), pos_integer()) ->
    {ok, map()} | {error, term()}.
enterprise_publish_request(
    Channel,
    RequestId,
    #{<<"kind">> := <<"publish">>, <<"actor_id">> := Actor} = Body,
    #{tenant := Tenant, actor := Actor},
    Timeout
) when
    is_integer(Channel), Channel > 0, is_integer(Timeout), Timeout > 0
->
    case {valid_operation(<<"publish">>, Body), application:get_env(imboy, journal_lease_tenant)} of
        {true, {ok, {dedicated, Tenant}}} ->
            Partition = imboy_journal:fenced_event_partition(Tenant, channel_scope(Channel)),
            case msg_journal_route_lease:partition_head(Partition, Timeout) of
                {ok, {{_, _}, Head}, _} when is_integer(Head), Head >= 0 ->
                    case channel_snapshot(Channel) of
                        {ok, Revisions, Rows} ->
                            {ok,
                                feed_request(
                                    Channel,
                                    RequestId,
                                    Body#{<<"recipients">> => Rows},
                                    Head,
                                    Revisions
                                )};
                        Error ->
                            Error
                    end;
                {error, _} = Error ->
                    Error;
                _ ->
                    {error, journal_channel_head_unavailable}
            end;
        {false, _} ->
            {error, invalid_channel_feed_operation};
        _ ->
            {error, journal_channel_tenant_mismatch}
    end;
enterprise_publish_request(_, _, _, _, _) ->
    {error, invalid_channel_feed_request}.

-spec append_authorized(pos_integer(), binary(), map(), list(), map(), pos_integer()) -> term().
append_authorized(
    Channel,
    RequestId,
    #{<<"actor_id">> := Actor} = Body,
    Authority,
    #{actor := Actor, tenant := Tenant} = Proof,
    Timeout
) when
    is_integer(Channel), Channel > 0, is_integer(Timeout), Timeout > 0
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            append_after_head(Channel, RequestId, Body, Authority, Proof, Timeout);
        _ ->
            {error, journal_channel_tenant_mismatch}
    end;
append_authorized(_, _, _, _, _, _) ->
    {error, invalid_channel_feed_request}.

append_after_head(Channel, RequestId, Body, Authority, #{tenant := Tenant} = Proof, Timeout) ->
    Partition = imboy_journal:fenced_event_partition(Tenant, channel_scope(Channel)),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case msg_journal_route_lease:partition_head(Partition, Timeout) of
        {ok, {{_, _}, Head}, _} when is_integer(Head), Head >= 0 ->
            case remaining(Deadline) of
                0 ->
                    {error, journal_channel_head_timeout};
                Remaining ->
                    append_authorized(Channel, RequestId, Body, Head, Authority, Proof, Remaining)
            end;
        {error, _} = Error ->
            Error;
        _ ->
            {error, journal_channel_head_unavailable}
    end.

-spec append_authorized(
    pos_integer(), binary(), map(), non_neg_integer(), list(), map(), pos_integer()
) -> term().
append_authorized(
    Channel,
    RequestId,
    #{
        <<"actor_id">> := Actor,
        <<"message_id">> := Message,
        <<"kind">> := Kind
    } = Body,
    Head,
    [_ | _] = Authority,
    #{actor := Actor, tenant := Tenant} = Proof,
    Timeout
) when
    is_integer(Channel),
    Channel > 0,
    is_integer(Actor),
    Actor > 0,
    is_integer(Message),
    Message > 0,
    is_integer(Head),
    Head >= 0,
    is_binary(RequestId),
    byte_size(RequestId) > 0,
    byte_size(RequestId) =< 40,
    is_integer(Timeout),
    Timeout > 0,
    (Kind =:= <<"publish">> orelse Kind =:= <<"edit">> orelse
        Kind =:= <<"revoke">> orelse Kind =:= <<"delete">>)
->
    case {valid_operation(Kind, Body), application:get_env(imboy, journal_lease_tenant)} of
        {true, {ok, {dedicated, Tenant}}} ->
            Deadline = erlang:monotonic_time(millisecond) + Timeout,
            Reply = append_with_role(
                Kind, Channel, RequestId, Body, Head, Authority, Proof, Timeout
            ),
            recover_receipt(Reply, Channel, RequestId, Body, Proof, Deadline);
        {false, _} ->
            {error, invalid_channel_feed_operation};
        _ ->
            {error, journal_channel_tenant_mismatch}
    end;
append_authorized(_, _, _, _, _, _, _) ->
    {error, invalid_channel_feed_request}.

%% Human publish ingress resolves duplicates with the compact WAL receipt and
%% the original client request. A regenerated server message ID is not comparable.
recover_receipt(Reply, _, _, #{<<"kind">> := <<"publish">>, <<"client_request_id">> := _}, _, _) ->
    Reply;
recover_receipt(
    {ok, {error, idempotency_conflict}, _} = Reply, Channel, RequestId, Body, Proof, Deadline
) ->
    find_receipt(Reply, Channel, RequestId, Body, Proof, Deadline);
recover_receipt({error, Reason} = Reply, Channel, RequestId, Body, Proof, Deadline) when
    Reason =:= channel_feed_already_deleted;
    Reason =:= channel_feed_already_revoked;
    Reason =:= channel_feed_window_expired
->
    find_receipt(Reply, Channel, RequestId, Body, Proof, Deadline);
recover_receipt(Reply, _, _, _, _, _) ->
    Reply.

find_receipt(
    Original, Channel, RequestId, Body, #{tenant := Tenant, actor := Actor} = Proof, Deadline
) ->
    Scope = channel_scope(Channel),
    case {remaining(Deadline), imboy_journal:fenced_event_id(Tenant, Scope, Actor, RequestId)} of
        {Time, {ok, Id}} when Time > 0 ->
            Partition = imboy_journal:fenced_event_partition(Tenant, Scope),
            case msg_journal_route_ops:get_event(Id, Time) of
                {ok,
                    {ok,
                        #{
                            event_id := Id,
                            partition_key := Partition,
                            partition_seq := Seq,
                            payload := Stored
                        } = Event},
                    Leader} ->
                    Expected = maps:remove(<<"recipients">>, Body#{
                        <<"domain">> => <<"channel_feed">>,
                        <<"channel_id">> => Channel
                    }),
                    verify_receipt(
                        Stored,
                        Expected,
                        Event,
                        Proof,
                        Deadline,
                        {ok, {ok, duplicate, Id, Partition, Seq}, Leader}
                    );
                _ ->
                    Original
            end;
        _ ->
            Original
    end.

verify_receipt(Stored, Expected, Event, Proof, Deadline, Receipt) ->
    case remaining(Deadline) of
        0 ->
            {error, journal_channel_receipt_unavailable};
        LeaseTime ->
            case msg_journal_route_ops:check_session_lease(Proof, LeaseTime) of
                {ok, ok, _} ->
                    case verify_current_receipt_authority(Expected) of
                        ok -> verify_receipt_body(Stored, Expected, Event, Deadline, Receipt);
                        {error, _} = Error -> Error
                    end;
                _ ->
                    {error, journal_channel_lease_unavailable}
            end
    end.

verify_current_receipt_authority(#{
    <<"kind">> := <<"publish">>,
    <<"channel_id">> := Channel,
    <<"actor_id">> := Actor
}) ->
    msg_journal_channel_cutover:verify_publish_receipt(Channel, Actor);
verify_current_receipt_authority(_) ->
    ok.

verify_receipt_body(Stored, Expected, Event, Deadline, Receipt) ->
    case {remaining(Deadline), maps:remove(<<"recipients">>, json:decode(Stored)) =:= Expected} of
        {Time, true} when Time > 0 ->
            case msg_journal_route_lease:verify_fenced_event(Event, Time) of
                {ok, ok, _} -> Receipt;
                _ -> {error, journal_channel_receipt_unavailable}
            end;
        {_, false} ->
            {error, idempotency_conflict};
        _ ->
            {error, journal_channel_receipt_unavailable}
    end.

append_with_role(
    <<"publish">>, Channel, RequestId, Body, Head, Authority, #{actor := Actor} = Proof, Timeout
) ->
    case channel_admin_revision:posting_precondition(Channel, Actor) of
        {ok, Role} ->
            append_for_owner(Channel, RequestId, Body, Head, [Role | Authority], Proof, Timeout);
        {error, _} = Error ->
            Error
    end;
append_with_role(
    Kind,
    Channel,
    RequestId,
    #{<<"message_id">> := Message} = Body,
    Head,
    Authority,
    #{actor := Actor} = Proof,
    Timeout
) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case msg_journal_channel_message_origin:current(Channel, Message, Head, Timeout) of
        {ok, Origin} ->
            case mutation_preconditions(Kind, Channel, Actor, Origin, Authority) of
                {ok, Required} ->
                    case remaining(Deadline) of
                        0 ->
                            {error, channel_feed_state_timeout};
                        Left ->
                            append_for_owner(
                                Channel, RequestId, Body, Head, Required ++ Authority, Proof, Left
                            )
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

mutation_preconditions(_, _, _, #{state := deleted}, _) ->
    {error, channel_feed_already_deleted};
mutation_preconditions(<<"revoke">>, _, _, #{state := revoked}, _) ->
    {error, channel_feed_already_revoked};
mutation_preconditions(<<"edit">>, _, _, #{state := revoked}, _) ->
    {error, channel_feed_already_revoked};
mutation_preconditions(
    Kind, Channel, Actor, #{author := Author, created_at_ms := Created}, Authority
) ->
    case within_mutation_window(Kind, Created) of
        true -> mutation_role(Kind, Channel, Actor, Author, Authority);
        false -> {error, channel_feed_window_expired}
    end.

mutation_role(Kind, Channel, Actor, Actor, Authority) ->
    StatusKey = <<"channel-feed-status:", (integer_to_binary(Channel))/binary>>,
    case lists:keyfind(StatusKey, 1, Authority) of
        {StatusKey, _, <<"active:workspace:standalone:", Workspace:64/unsigned>>} ->
            workspace_author_membership(Kind, Workspace, Actor);
        {StatusKey, _, <<"active:workspace:standalone">>} ->
            workspace_author_role(Kind, Channel, Actor);
        _ ->
            {ok, []}
    end;
mutation_role(<<"edit">>, _, _, _, _) ->
    {error, channel_feed_edit_forbidden};
mutation_role(_, Channel, Actor, _, _) ->
    case channel_admin_revision:posting_precondition(Channel, Actor) of
        {ok, {_, _, <<Role>>} = Precondition} when Role >= 2 -> {ok, [Precondition]};
        {error, channel_publish_forbidden} -> {error, channel_feed_mutation_forbidden};
        {error, _} = Error -> Error;
        _ -> {error, channel_feed_mutation_forbidden}
    end.

workspace_author_role(Kind, Channel, Actor) ->
    case channel_admin_revision:posting_precondition(Channel, Actor) of
        {ok, Role} ->
            {ok, [Role]};
        {error, channel_publish_forbidden} when Kind =:= <<"edit">> ->
            {error, channel_feed_edit_forbidden};
        {error, channel_publish_forbidden} ->
            {error, channel_feed_mutation_forbidden};
        {error, _} = Error ->
            Error
    end.

workspace_author_membership(Kind, Workspace, Actor) ->
    case msg_journal_workspace_member_revision:precondition(Workspace, Actor) of
        {ok, Membership} ->
            {ok, [Membership]};
        {error, workspace_membership_revoked} when Kind =:= <<"edit">> ->
            {error, channel_feed_edit_forbidden};
        {error, workspace_membership_revoked} ->
            {error, channel_feed_mutation_forbidden};
        {error, _} = Error ->
            Error
    end.

within_mutation_window(<<"delete">>, _) ->
    true;
within_mutation_window(<<"edit">>, Created) ->
    within_window(Created, channel_logic_common:channel_edit_window_seconds());
within_mutation_window(<<"revoke">>, Created) ->
    within_window(Created, channel_logic_common:channel_revoke_window_seconds()).

within_window(_, Window) when Window =< 0 -> true;
within_window(Created, Window) when is_integer(Created), Created > 0 ->
    Age = elib_dt:millisecond() - Created,
    Age >= 0 andalso Age =< Window * 1000;
within_window(_, _) ->
    false.

append_for_owner(Channel, RequestId, Body, Head, Authority, Proof, Timeout) ->
    case channel_snapshot(Channel) of
        {ok, [_, _, Status] = Revisions, Rows} ->
            case parent_preconditions(Body, Status) of
                {ok, Parent} ->
                    append(
                        Channel,
                        RequestId,
                        Body#{<<"recipients">> => Rows},
                        Head,
                        Revisions ++ Parent ++ Authority,
                        Proof,
                        Timeout
                    );
                {error, _} = Error ->
                    Error
            end;
        Error ->
            Error
    end.

parent_preconditions(#{<<"kind">> := <<"publish">>, <<"actor_id">> := Actor}, Status) ->
    msg_journal_channel_cutover:publish_parent_preconditions(Status, Actor);
parent_preconditions(_, _) ->
    {ok, []}.

channel_snapshot(Channel) ->
    case msg_journal_channel_cutover:ownership_precondition(Channel) of
        {ok, Ownership} ->
            case msg_journal_channel_cutover:status_precondition(Channel) of
                {ok, Status} ->
                    case msg_journal_channel_cutover:audience_for_write(Channel) of
                        {ok, Audience, Rows} ->
                            {ok, [Audience, Ownership, Status], lists:sort(Rows)};
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

feed_request(Channel, RequestId, Body, Head, Revisions) ->
    Payload = Body#{<<"domain">> => <<"channel_feed">>, <<"channel_id">> => Channel},
    #{
        scope => channel_scope(Channel),
        request_id => RequestId,
        expected_head => Head,
        expected_revisions => Revisions,
        payload => jsone:encode(Payload)
    }.

append(Channel, RequestId, Body, Head, Revisions, Proof, Timeout) ->
    Request = with_publish_receipt(feed_request(Channel, RequestId, Body, Head, Revisions), Body),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Reply = append_with_receipt_compatibility(Request, Proof, Deadline, Timeout),
    try after_committed(Reply, Channel, Body, Deadline) of
        ok ->
            ok;
        {error, _Reason} ->
            logger:warning("Channel feed post-commit work deferred channel=~B", [Channel])
    catch
        Class:_Reason ->
            logger:warning("Channel feed post-commit work deferred channel=~B class=~p", [
                Channel, Class
            ])
    end,
    Reply.

%% An older Ra leader explicitly rejects the new command before committing.
%% Keep the same proof, request identity, head and revision fences on the old WAL command.
append_with_receipt_compatibility(Request, Proof, Deadline, Timeout) ->
    case msg_journal_route_lease:append_fenced_event(Request, Proof, Timeout) of
        {ok, {error, unsupported_command}, _} = Unsupported when is_map_key(receipt, Request) ->
            case remaining(Deadline) of
                0 ->
                    Unsupported;
                Left ->
                    msg_journal_route_lease:append_fenced_event(
                        maps:remove(receipt, Request), Proof, Left
                    )
            end;
        Reply ->
            Reply
    end.

with_publish_receipt(
    Request,
    #{
        <<"kind">> := <<"publish">>,
        <<"client_request_id">> := _,
        <<"message_id">> := Message,
        <<"author_name">> := <<>>,
        <<"author_avatar">> := <<>>
    } = Body
) ->
    Request#{
        receipt => #{
            request_sha256 => publish_request_sha256(Body), value => <<Message:64/unsigned>>
        }
    };
with_publish_receipt(Request, _) ->
    Request.

after_committed(
    {ok, {ok, Outcome, Id, Partition, Sequence}, _},
    Channel,
    #{<<"kind">> := <<"publish">>, <<"actor_id">> := Actor, <<"message_id">> := Message},
    Deadline
) when
    Outcome =:= committed; Outcome =:= duplicate
->
    case read_committed(Id, Partition, Sequence, Deadline) of
        {ok, #{producer_id := Producer, payload := Stored} = Event} ->
            ActorBin = integer_to_binary(Actor),
            case {Producer, json:decode(Stored)} of
                {ActorBin, #{
                    <<"domain">> := <<"channel_feed">>,
                    <<"kind">> := <<"publish">>,
                    <<"actor_id">> := Actor,
                    <<"channel_id">> := Channel,
                    <<"message_id">> := Message
                }} ->
                    ok = msg_journal_channel_message_origin:remember_committed_publish(Event),
                    msg_journal_channel_removal_relay:relay(Event, Deadline);
                _ ->
                    ok
            end;
        _ ->
            ok
    end;
after_committed(
    {ok, {ok, Outcome, Id, Partition, Sequence}, _},
    Channel,
    #{<<"kind">> := Kind, <<"message_id">> := Message},
    Deadline
) when
    (Outcome =:= committed orelse Outcome =:= duplicate),
    (Kind =:= <<"revoke">> orelse Kind =:= <<"delete">> orelse Kind =:= <<"edit">>)
->
    case read_committed(Id, Partition, Sequence, Deadline) of
        {ok, #{payload := Stored} = Event} ->
            case json:decode(Stored) of
                #{<<"kind">> := Kind, <<"channel_id">> := Channel, <<"message_id">> := Message} ->
                    msg_journal_channel_removal_relay:relay(Event, Deadline);
                _ ->
                    ok
            end;
        _ ->
            ok
    end;
after_committed(_, _, _, _) ->
    ok.

read_committed(Id, Partition, Sequence, Deadline) ->
    case remaining(Deadline) of
        0 ->
            {error, journal_channel_read_timeout};
        Time ->
            case msg_journal_route_ops:get_event(Id, Time) of
                {ok,
                    {ok,
                        #{event_id := Id, partition_key := Partition, partition_seq := Sequence} =
                            Event},
                    _} ->
                    {ok, Event};
                _ ->
                    {error, journal_channel_event_unavailable}
            end
    end.

channel_scope(Channel) -> <<"channel:", (integer_to_binary(Channel))/binary>>.

remaining(Deadline) ->
    max(0, Deadline - erlang:monotonic_time(millisecond)).

valid_operation(<<"publish">>, #{
    <<"content">> := Content,
    <<"msg_type">> := Type,
    <<"message_payload">> := Payload,
    <<"author_name">> := Name,
    <<"author_avatar">> := Avatar
}) ->
    is_binary(Content) andalso is_binary(Type) andalso is_map(Payload) andalso
        is_binary(Name) andalso is_binary(Avatar);
valid_operation(<<"edit">>, #{<<"content">> := Content, <<"revision">> := Revision}) ->
    is_binary(Content) andalso is_binary(Revision) andalso byte_size(Revision) =:= 32;
valid_operation(<<"revoke">>, _) ->
    true;
valid_operation(<<"delete">>, _) ->
    true;
valid_operation(_, _) ->
    false.
