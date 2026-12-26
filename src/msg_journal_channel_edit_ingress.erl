-module(msg_journal_channel_edit_ingress).
-moduledoc "Accept a signed channel edit against its exact WAL source and moderation scope.".
-export([edit/4]).

-spec edit(pos_integer(), pos_integer(), map(), map()) -> ok | {error, {integer(), binary()}}.
edit(Channel, Message, #{<<"content">> := Content, <<"request_id">> := Request}, Auth) when
    is_integer(Channel),
    Channel > 0,
    Channel =< 16#7fffffffffffffff,
    is_integer(Message),
    Message > 0,
    Message =< 16#7fffffffffffffff,
    is_binary(Request),
    byte_size(Request) > 0,
    byte_size(Request) =< 64,
    is_binary(Content),
    byte_size(Content) > 0
->
    try
        {ok, #{actor := Actor, tenant := Tenant} = Proof} = msg_journal_ws_session:proof(Auth),
        Scope = <<"channel:", (integer_to_binary(Channel))/binary>>,
        Key = <<"edit:", (digest({Message, Request}))/binary>>,
        Timeout = msg_journal_projector:timeout_ms(),
        case prior_edit(Tenant, Scope, Actor, Channel, Message, Key, Content, Proof, Timeout) of
            missing ->
                accept_edit(Tenant, Scope, Actor, Channel, Message, Key, Content, Proof, Timeout);
            Result ->
                Result
        end
    catch
        _:_ -> unavailable()
    end;
edit(_, _, _, _) ->
    {error, {400, <<"invalid_channel_edit_request">>}}.

prior_edit(Tenant, Scope, Actor, Channel, Message, Key, Content, Proof, Timeout) ->
    {ok, Id} = imboy_journal:fenced_event_id(Tenant, Scope, Actor, Key),
    case msg_journal_route_ops:get_event(Id, Timeout) of
        {ok, {ok, #{payload := Payload} = Event}, _} ->
            {ok, ok, _} = msg_journal_route_ops:check_session_lease(Proof, Timeout),
            {ok, ok, _} = msg_journal_route_lease:verify_fenced_event(Event, Timeout),
            case json:decode(Payload) of
                #{
                    <<"domain">> := <<"channel_feed">>,
                    <<"kind">> := <<"edit">>,
                    <<"actor_id">> := Actor,
                    <<"channel_id">> := Channel,
                    <<"message_id">> := Message,
                    <<"content">> := Content
                } ->
                    ok;
                _ ->
                    {error, {409, <<"channel_edit_idempotency_conflict">>}}
            end;
        {ok, {error, not_found}, _} ->
            missing;
        _ ->
            unavailable()
    end.

accept_edit(Tenant, Scope, Actor, Channel, Message, Key, Content, Proof, Timeout) ->
    Partition = imboy_journal:fenced_event_partition(Tenant, Scope),
    {ok, {{_, _}, Head}, _} = msg_journal_route_lease:partition_head(Partition, Timeout),
    {ok, State} = msg_journal_channel_message_origin:current(Channel, Message, Head, Timeout),
    case State of
        #{author := Actor, state := active} ->
            {ok, Public, Fence} = msg_journal_channel_cutover:publish_moderation_precondition(
                Channel
            ),
            {Type, Payload} = msg_journal_channel_feed_replay:moderation_input(
                Channel, Message, State, Partition, Timeout
            ),
            case moderation_business:inspect_channel_visibility(Public, Type, Content, Payload) of
                {blocked, _} ->
                    {error, {422, <<"channel_edit_moderation_blocked">>}};
                {error, _} ->
                    unavailable();
                Verdict ->
                    Revision = digest({Tenant, Scope, Actor, Key, Content}),
                    Body = #{
                        <<"kind">> => <<"edit">>,
                        <<"message_id">> => Message,
                        <<"actor_id">> => Actor,
                        <<"content">> => Content,
                        <<"revision">> => Revision,
                        <<"review_hits">> => hits(Verdict)
                    },
                    result(
                        msg_journal_channel_feed_writer:append_authorized(
                            Channel, Key, Body, Head, [Fence], Proof, Timeout
                        )
                    )
            end;
        #{author := Actor} ->
            {error, {409, <<"channel_edit_unavailable_for_removed_message">>}};
        _ ->
            {error, {403, <<"channel_edit_forbidden">>}}
    end.

hits(allow) -> [];
hits({queued, Hits}) when is_list(Hits), Hits =/= [] -> Hits.

digest(Term) ->
    <<Digest:16/binary, _/binary>> = crypto:hash(sha256, term_to_binary(Term, [deterministic])),
    binary:encode_hex(Digest, lowercase).

result({ok, {ok, Status, _, _, _}, _}) when Status =:= committed; Status =:= duplicate -> ok;
result({error, channel_feed_window_expired}) -> {error, {409, <<"channel_edit_window_expired">>}};
result({error, channel_feed_edit_forbidden}) -> {error, {403, <<"channel_edit_forbidden">>}};
result({error, idempotency_conflict}) -> {error, {409, <<"channel_edit_idempotency_conflict">>}};
result(_) -> unavailable().

unavailable() -> {error, {503, <<"channel_edit_unavailable">>}}.
