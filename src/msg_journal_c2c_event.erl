-module(msg_journal_c2c_event).
-moduledoc "Versioned canonical C2C event encoder for the Journal acceptance boundary.".

-export([event_id/1, encode/1, decode/1, same_request/2]).

-define(SCHEMA_VERSION, 1).
-define(ORG_DIRECT, <<"organization_direct">>).

%% Input must be a server-validated context map. Never pass the raw client frame.
%% Payload bytes are preserved exactly; E2EE metadata is opaque and never decrypted.
encode(Context) when is_map(Context) ->
    case validate(Context) of
        ok ->
            Payload = #{
                <<"schema_version">> => ?SCHEMA_VERSION,
                <<"from_id">> => maps:get(from_id, Context),
                <<"to_id">> => maps:get(to_id, Context),
                <<"msg_id">> => maps:get(msg_id, Context),
                <<"msg_type">> => maps:get(msg_type, Context),
                <<"action">> => maps:get(action, Context),
                <<"e2ee">> => maps:get(e2ee, Context, null),
                <<"payload_json">> => maps:get(payload_json, Context),
                <<"sender_did">> => maps:get(sender_did, Context, <<>>),
                <<"created_at">> => maps:get(created_at, Context),
                <<"server_ts">> => maps:get(server_ts, Context),
                <<"accepted_at">> => maps:get(accepted_at, Context),
                <<"expire_at">> => maps:get(expire_at, Context, null),
                <<"reply_to_msg_id">> => maps:get(reply_to_msg_id, Context, null),
                <<"reply_to_from_id">> => maps:get(reply_to_from_id, Context, null),
                <<"reply_snippet">> => maps:get(reply_snippet, Context, null)
            },
            Payload1 =
                case maps:find(enterprise_attribution, Context) of
                    {ok, Attribution} -> Payload#{<<"enterprise_attribution">> => Attribution};
                    error -> Payload
                end,
            Envelope =
                case maps:find(conversation_kind, Context) of
                    {ok, Kind} ->
                        Payload1#{
                            <<"conversation_kind">> => Kind,
                            <<"conversation_id">> => maps:get(conversation_id, Context)
                        };
                    error ->
                        Payload1
                end,
            try jsone:encode(Envelope) of
                Encoded when is_binary(Encoded) ->
                    {ok, #{
                        event_id => event_id(Context),
                        idempotency_key => msg_journal_writer:c2c_idempotency_key(
                            maps:get(from_id, Context),
                            maps:get(sender_did, Context, <<>>),
                            maps:get(msg_id, Context)
                        ),
                        partition_key => msg_journal_writer:c2c_partition_key(
                            maps:get(from_id, Context), maps:get(to_id, Context)
                        ),
                        producer_id => integer_to_binary(maps:get(from_id, Context)),
                        schema_version => ?SCHEMA_VERSION,
                        payload => Encoded
                    }}
            catch
                Class:Reason -> {error, {event_encoding_failed, Class, Reason}}
            end;
        {error, _} = Error ->
            Error
    end;
encode(_) ->
    {error, invalid_c2c_event_context}.

decode(Binary) when is_binary(Binary) ->
    try jsone:decode(Binary, [{object_format, map}]) of
        #{<<"schema_version">> := ?SCHEMA_VERSION} = Payload ->
            case validate_decoded(Payload) of
                ok -> {ok, Payload};
                {error, _} = Error -> Error
            end;
        #{<<"schema_version">> := Version} ->
            {error, {unsupported_schema_version, Version}};
        _ ->
            {error, invalid_c2c_event_payload}
    catch
        Class:Reason -> {error, {event_decoding_failed, Class, Reason}}
    end;
decode(_) ->
    {error, invalid_c2c_event_payload}.

%% Compare a retransmission with the first committed v1 payload. Absolute
%% expiry belongs to the first acceptance; a change to the requested TTL is
%% still a different message. All remaining fields, including opaque payload
%% bytes, the sender device and the reply snapshot, must match exactly.
-spec same_request(binary(), binary()) -> boolean().
same_request(First, Second) ->
    case {request_fields(First), request_fields(Second)} of
        {{ok, Fields}, {ok, Fields}} -> true;
        _ -> false
    end.

request_fields(Binary) ->
    case decode(Binary) of
        {ok, Payload} ->
            Fields = maps:without([<<"server_ts">>, <<"accepted_at">>, <<"expire_at">>], Payload),
            case maps:get(<<"expire_at">>, Payload, null) of
                null ->
                    {ok, {Fields, null}};
                Expires ->
                    Start = elib_dt:rfc3339_to(maps:get(<<"accepted_at">>, Payload), nanosecond),
                    End = elib_dt:rfc3339_to(Expires, nanosecond),
                    case is_integer(Start) andalso is_integer(End) andalso End > Start of
                        true -> {ok, {Fields, End - Start}};
                        false -> error
                    end
            end;
        {error, _} ->
            error
    end.

validate_decoded(Payload) ->
    Required = [
        <<"from_id">>,
        <<"to_id">>,
        <<"msg_id">>,
        <<"msg_type">>,
        <<"action">>,
        <<"payload_json">>,
        <<"created_at">>,
        <<"server_ts">>,
        <<"accepted_at">>
    ],
    BinaryFields = Required -- [<<"from_id">>, <<"to_id">>],
    case validate_fields(Payload, Required, BinaryFields) of
        {error, missing} ->
            {error, missing_c2c_event_payload_field};
        {error, invalid_type} ->
            {error, invalid_c2c_event_payload};
        ok ->
            validate_attribution(
                maps:find(<<"enterprise_attribution">>, Payload),
                maps:get(<<"sender_did">>, Payload, <<>>),
                validate_payload_values(Payload)
            )
    end.

validate_payload_values(Payload) ->
    case
        validate_common(
            {
                maps:get(<<"from_id">>, Payload),
                maps:get(<<"to_id">>, Payload),
                maps:get(<<"msg_id">>, Payload),
                maps:get(<<"sender_did">>, Payload, <<>>),
                maps:get(<<"e2ee">>, Payload, null),
                maps:get(<<"expire_at">>, Payload, null),
                maps:get(<<"reply_to_msg_id">>, Payload, null),
                maps:get(<<"reply_to_from_id">>, Payload, null),
                maps:get(<<"reply_snippet">>, Payload, null)
            },
            invalid_c2c_event_payload
        )
    of
        ok ->
            validate_conversation(
                maps:find(<<"conversation_kind">>, Payload),
                maps:find(<<"conversation_id">>, Payload),
                invalid_c2c_event_payload
            );
        {error, _} = Error ->
            Error
    end.

validate_fields(Map, RequiredKeys, BinaryKeys) ->
    Missing = [
        Key
     || Key <- RequiredKeys,
        not maps:is_key(Key, Map)
    ],
    Invalid = [
        Key
     || Key <- BinaryKeys,
        not is_binary(maps:get(Key, Map, undefined))
    ],
    case {Missing, Invalid} of
        {[_ | _], _} -> {error, missing};
        {[], [_ | _]} -> {error, invalid_type};
        {[], []} -> ok
    end.

validate_common(
    {
        From, To, MsgId, SenderDid, E2EE, ExpireAt, ReplyMsgId, ReplyFromId, ReplySnippet
    },
    Error
) ->
    OptionalValid =
        is_binary(SenderDid) andalso
            (E2EE =:= null orelse is_map(E2EE)) andalso
            (ExpireAt =:= null orelse is_binary(ExpireAt)) andalso
            (ReplyMsgId =:= null orelse
                (is_binary(ReplyMsgId) andalso byte_size(ReplyMsgId) > 0)) andalso
            (ReplyFromId =:= null orelse
                (is_integer(ReplyFromId) andalso ReplyFromId > 0)) andalso
            (ReplySnippet =:= null orelse is_binary(ReplySnippet)),
    case
        is_integer(From) andalso From > 0 andalso
            is_integer(To) andalso To > 0 andalso From =/= To andalso
            is_binary(MsgId) andalso byte_size(MsgId) > 0 andalso OptionalValid
    of
        true -> ok;
        false -> {error, Error}
    end.

event_id(Context) ->
    From = integer_to_binary(maps:get(from_id, Context)),
    SenderDid = maps:get(sender_did, Context, <<>>),
    MsgId = maps:get(msg_id, Context),
    iolist_to_binary([
        <<"c2c:">>,
        From,
        <<":">>,
        integer_to_binary(byte_size(SenderDid)),
        <<":">>,
        SenderDid,
        <<":">>,
        integer_to_binary(byte_size(MsgId)),
        <<":">>,
        MsgId
    ]).

validate(Context) ->
    Required = [
        msg_id,
        from_id,
        to_id,
        msg_type,
        action,
        payload_json,
        created_at,
        server_ts,
        accepted_at
    ],
    BinaryFields = Required -- [from_id, to_id],
    case validate_fields(Context, Required, BinaryFields) of
        {error, missing} ->
            {error, missing_c2c_event_field};
        {error, invalid_type} ->
            {error, invalid_c2c_event_field};
        ok ->
            validate_attribution(
                maps:find(enterprise_attribution, Context),
                maps:get(sender_did, Context, <<>>),
                validate_values(Context)
            )
    end.

validate_attribution(_, _, {error, _} = Error) ->
    Error;
validate_attribution(error, _, ok) ->
    ok;
validate_attribution(
    {ok,
        #{
            <<"organization_id">> := Org,
            <<"source_kind">> := Domain,
            <<"source_id">> := Source,
            <<"sender_kind">> := Kind,
            <<"row_id">> := Row
        } = Attribution},
    <<>>,
    ok
) when
    map_size(Attribution) =:= 5,
    is_integer(Org),
    Org > 0,
    is_integer(Source),
    Source > 0,
    is_integer(Row),
    Row > 0,
    (Domain =:= <<"application">> andalso (Kind =:= <<"application">> orelse Kind =:= <<"human">>)) orelse
        (Domain =:= <<"integration_system">> andalso
            (Kind =:= <<"system">> orelse Kind =:= <<"human">>))
->
    ok;
validate_attribution(_, _, ok) ->
    {error, invalid_enterprise_attribution}.

validate_values(Context) ->
    case
        validate_common(
            {
                maps:get(from_id, Context),
                maps:get(to_id, Context),
                maps:get(msg_id, Context),
                maps:get(sender_did, Context, <<>>),
                maps:get(e2ee, Context, null),
                maps:get(expire_at, Context, null),
                maps:get(reply_to_msg_id, Context, null),
                maps:get(reply_to_from_id, Context, null),
                maps:get(reply_snippet, Context, null)
            },
            invalid_c2c_event_field
        )
    of
        ok ->
            validate_conversation(
                maps:find(conversation_kind, Context),
                maps:find(conversation_id, Context),
                invalid_c2c_event_field
            );
        {error, _} = Error ->
            Error
    end.

%% The conversation keys are optional and travel together. Personal events omit
%% both; an event carrying either one must carry both with a known kind and a
%% positive conversation id. An unknown kind is rejected, never downgraded.
validate_conversation(error, error, _Error) ->
    ok;
validate_conversation({ok, Kind}, {ok, Id}, _Error) when
    Kind =:= ?ORG_DIRECT, is_integer(Id), Id > 0
->
    ok;
validate_conversation(_, _, Error) ->
    {error, Error}.
