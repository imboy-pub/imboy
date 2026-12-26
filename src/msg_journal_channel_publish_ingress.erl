-module(msg_journal_channel_publish_ingress).
-moduledoc "Publish to an owned channel under the signed device lease.".
-export([publish/3]).

-spec publish(pos_integer(), map(), map()) -> {ok, map()} | {error, {integer(), binary()}}.
publish(Channel, #{<<"content">> := Content, <<"request_id">> := Request} = Post, Auth) when
    is_integer(Channel),
    Channel > 0,
    Channel =< 16#7fffffffffffffff,
    is_binary(Content),
    byte_size(Content) > 0,
    is_binary(Request),
    byte_size(Request) > 0,
    byte_size(Request) =< 64
->
    Type = maps:get(<<"msg_type">>, Post, <<"text">>),
    case
        {
            is_binary(Type),
            channel_message_tags:normalize_payload(maps:get(<<"payload">>, Post, #{}))
        }
    of
        {true, {ok, Payload}} ->
            Body = #{
                <<"content">> => Content,
                <<"msg_type">> => Type,
                <<"message_payload">> => Payload,
                <<"client_request_id">> => Request
            },
            publish_normalized(Channel, Body, Auth);
        _ ->
            {error, {400, <<"invalid_channel_publish_payload">>}}
    end;
publish(_, _, _) ->
    {error, {400, <<"invalid_channel_publish_request">>}}.

publish_normalized(Channel, #{<<"client_request_id">> := Request} = Body, Auth) ->
    try
        {ok, #{actor := Actor, tenant := Tenant} = Proof} = msg_journal_ws_session:proof(Auth),
        Scope = <<"channel:", (integer_to_binary(Channel))/binary>>,
        <<Digest:16/binary, _/binary>> = crypto:hash(sha256, Request),
        Key = <<"publish:", (binary:encode_hex(Digest, lowercase))/binary>>,
        {ok, Id} = imboy_journal:fenced_event_id(Tenant, Scope, Actor, Key),
        Timeout = msg_journal_projector:timeout_ms(),
        Expected = Body#{
            <<"actor_id">> => Actor,
            <<"channel_id">> => Channel,
            <<"domain">> => <<"channel_feed">>,
            <<"kind">> => <<"publish">>
        },
        case receipt(Key, Id, Expected, Proof, Timeout) of
            missing -> accept_publish(Channel, Actor, Key, Id, Expected, Proof, Timeout);
            Result -> Result
        end
    catch
        _:_ -> unavailable()
    end.

accept_publish(
    Channel,
    Actor,
    Key,
    Id,
    #{
        <<"content">> := Content, <<"msg_type">> := Type, <<"message_payload">> := Payload
    } = Expected,
    Proof,
    Timeout
) ->
    case channel_admin_revision:posting_precondition(Channel, Actor) of
        {ok, Role} ->
            {ok, Public, Fence} = msg_journal_channel_cutover:publish_moderation_precondition(
                Channel
            ),
            case channel_logic_message:validate_post_images(Channel, Payload) of
                ok ->
                    case
                        moderation_business:inspect_channel_visibility(
                            Public, Type, Content, Payload
                        )
                    of
                        {blocked, _} ->
                            {error, {422, <<"channel_publish_moderation_blocked">>}};
                        {error, _} ->
                            unavailable();
                        Verdict ->
                            append(
                                Channel, Key, Id, Expected, Proof, [Fence, Role], Verdict, Timeout
                            )
                    end;
                {error, Msg} ->
                    {error, {409, Msg}}
            end;
        {error, channel_publish_forbidden} ->
            {error, {403, <<"channel_publish_forbidden">>}};
        _ ->
            unavailable()
    end.

append(Channel, Key, Id, Expected, Proof, Authority, Verdict, Timeout) ->
    Message = elib_tsid:generate(channel_message),
    Payload = Expected#{
        <<"message_id">> => Message,
        <<"author_name">> => <<>>,
        <<"author_avatar">> => <<>>,
        <<"review_hits">> => hits(Verdict)
    },
    case
        msg_journal_channel_feed_writer:append_authorized(
            Channel, Key, Payload, Authority, Proof, Timeout
        )
    of
        {ok, {ok, _, _, _, _}, _} ->
            result(receipt(Key, Id, Expected, Proof, Timeout));
        {ok, {error, idempotency_conflict}, _} ->
            result(receipt(Key, Id, Expected, Proof, Timeout));
        {error, idempotency_conflict} ->
            result(receipt(Key, Id, Expected, Proof, Timeout));
        {ok, {error, Reason}, _} ->
            authority_error(Reason);
        {error, Reason} ->
            authority_error(Reason);
        _ ->
            unavailable()
    end.

receipt(Key, Id, #{<<"channel_id">> := Channel} = Expected, Proof, Timeout) ->
    case msg_journal_channel_feed_writer:publish_receipt(Channel, Key, Proof, Timeout) of
        {ok,
            {ok, #{
                request_sha256 := Digest,
                value := <<Message:64/unsigned>>,
                event_id := Id,
                accepted_at_ms := Accepted
            }},
            _} when Message > 0, is_integer(Accepted), Accepted > 0 ->
            compact_response(Digest, Message, Accepted, Expected);
        {ok, missing, _} ->
            missing;
        {ok, {error, unsupported_command}, _} ->
            legacy_receipt(Id, Expected, Proof, Timeout);
        {ok, {error, receipt_unavailable}, _} ->
            case legacy_receipt(Id, Expected, Proof, Timeout) of
                missing -> {error, {409, <<"channel_publish_receipt_unavailable">>}};
                Result -> Result
            end;
        {ok, {error, Reason}, _} ->
            authority_error(Reason);
        {error, Reason} ->
            authority_error(Reason);
        _ ->
            unavailable()
    end.

compact_response(Digest, Message, Accepted, Expected) ->
    case msg_journal_channel_feed_writer:publish_request_sha256(Expected) of
        Digest ->
            Stored = Expected#{
                <<"message_id">> => Message, <<"author_name">> => <<>>, <<"author_avatar">> => <<>>
            },
            {ok, response(Stored, Accepted)};
        _ ->
            {error, {409, <<"channel_publish_idempotency_conflict">>}}
    end.

legacy_receipt(
    Id, #{<<"channel_id">> := Channel, <<"actor_id">> := Actor} = Expected, Proof, Timeout
) ->
    case msg_journal_route_ops:get_event(Id, Timeout) of
        {ok, {ok, #{payload := Encoded, accepted_at_ms := Accepted} = Event}, _} ->
            {ok, ok, _} = msg_journal_route_ops:check_session_lease(Proof, Timeout),
            {ok, ok, _} = msg_journal_route_lease:verify_fenced_event(Event, Timeout),
            case msg_journal_channel_cutover:verify_publish_receipt(Channel, Actor) of
                ok ->
                    Stored = json:decode(Encoded),
                    case maps:with(maps:keys(Expected), Stored) =:= Expected of
                        true -> {ok, response(Stored, Accepted)};
                        false -> {error, {409, <<"channel_publish_idempotency_conflict">>}}
                    end;
                {error, Reason} ->
                    authority_error(Reason)
            end;
        {ok, {error, not_found}, _} ->
            missing;
        _ ->
            unavailable()
    end.

response(
    #{
        <<"message_id">> := Message,
        <<"channel_id">> := Channel,
        <<"actor_id">> := Actor,
        <<"content">> := Content,
        <<"msg_type">> := Type,
        <<"message_payload">> := Payload,
        <<"author_name">> := Name,
        <<"author_avatar">> := Avatar
    },
    Accepted
) ->
    #{
        <<"id">> => Message,
        <<"channel_id">> => Channel,
        <<"author_id">> => Actor,
        <<"content">> => Content,
        <<"msg_type">> => Type,
        <<"payload">> => Payload,
        <<"author_name">> => Name,
        <<"author_avatar">> => Avatar,
        <<"created_at">> => elib_dt:to_rfc3339(Accepted)
    }.

hits(allow) -> [];
hits({queued, Hits}) when is_list(Hits), Hits =/= [] -> Hits.

result(missing) -> unavailable();
result(Result) -> Result.

authority_error(Reason) when
    Reason =:= channel_publish_forbidden;
    Reason =:= organization_membership_revoked;
    Reason =:= workspace_membership_revoked
->
    {error, {403, <<"channel_publish_forbidden">>}};
authority_error(_) ->
    unavailable().

unavailable() -> {error, {503, <<"channel_publish_unavailable">>}}.
