-module(msg_journal_c2c_event).
-moduledoc "Versioned canonical C2C event encoder for the Journal acceptance boundary.".

-export([encode/1, decode/1]).

-define(SCHEMA_VERSION, 1).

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
            try jsone:encode(Payload) of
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
        {error, _} = Error -> Error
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

validate_decoded(Payload) ->
    Required = [
        <<"from_id">>, <<"to_id">>, <<"msg_id">>, <<"msg_type">>,
        <<"action">>, <<"payload_json">>, <<"created_at">>,
        <<"server_ts">>, <<"accepted_at">>
    ],
    case lists:all(fun(Key) -> maps:is_key(Key, Payload) end, Required) of
        false ->
            {error, missing_c2c_event_payload_field};
        true ->
            From = maps:get(<<"from_id">>, Payload),
            To = maps:get(<<"to_id">>, Payload),
            MsgId = maps:get(<<"msg_id">>, Payload),
            BinaryFields = [
                <<"msg_id">>, <<"msg_type">>, <<"action">>, <<"payload_json">>,
                <<"created_at">>, <<"server_ts">>, <<"accepted_at">>
            ],
            BinariesValid = lists:all(
                fun(Key) -> is_binary(maps:get(Key, Payload)) end,
                BinaryFields
            ),
            SenderDid = maps:get(<<"sender_did">>, Payload, <<>>),
            OptionalValid =
                is_binary(SenderDid) andalso
                (maps:get(<<"e2ee">>, Payload, null) =:= null orelse
                    is_map(maps:get(<<"e2ee">>, Payload, null))) andalso
                (maps:get(<<"expire_at">>, Payload, null) =:= null orelse
                    is_binary(maps:get(<<"expire_at">>, Payload, null))) andalso
                (maps:get(<<"reply_to_msg_id">>, Payload, null) =:= null orelse
                    (is_binary(maps:get(<<"reply_to_msg_id">>, Payload)) andalso
                     byte_size(maps:get(<<"reply_to_msg_id">>, Payload)) > 0)) andalso
                (maps:get(<<"reply_to_from_id">>, Payload, null) =:= null orelse
                    (is_integer(maps:get(<<"reply_to_from_id">>, Payload)) andalso
                     maps:get(<<"reply_to_from_id">>, Payload) > 0)) andalso
                (maps:get(<<"reply_snippet">>, Payload, null) =:= null orelse
                    is_binary(maps:get(<<"reply_snippet">>, Payload, null))),
            case is_integer(From) andalso From > 0 andalso
                 is_integer(To) andalso To > 0 andalso From =/= To andalso
                 is_binary(MsgId) andalso byte_size(MsgId) > 0 andalso
                 BinariesValid andalso OptionalValid of
                true -> ok;
                false -> {error, invalid_c2c_event_payload}
            end
    end.

event_id(Context) ->
    From = integer_to_binary(maps:get(from_id, Context)),
    SenderDid = maps:get(sender_did, Context, <<>>),
    MsgId = maps:get(msg_id, Context),
    iolist_to_binary([
        <<"c2c:">>, From, <<":">>,
        integer_to_binary(byte_size(SenderDid)), <<":">>, SenderDid, <<":">>,
        integer_to_binary(byte_size(MsgId)), <<":">>, MsgId
    ]).

validate(Context) ->
    Required = [msg_id, from_id, to_id, msg_type, action, payload_json, created_at, server_ts, accepted_at],
    case lists:all(fun(Key) -> maps:is_key(Key, Context) end, Required) of
        false -> {error, missing_c2c_event_field};
        true -> validate_values(Context)
    end.

validate_values(Context) ->
    From = maps:get(from_id, Context),
    To = maps:get(to_id, Context),
    MsgId = maps:get(msg_id, Context),
    BinaryFields = [msg_type, action, payload_json, created_at, server_ts, accepted_at],
    BinariesValid = lists:all(
        fun(Key) -> is_binary(maps:get(Key, Context)) end,
        BinaryFields
    ),
    SenderDid = maps:get(sender_did, Context, <<>>),
    E2EE = maps:get(e2ee, Context, null),
    ExpireAt = maps:get(expire_at, Context, null),
    ReplyMsgId = maps:get(reply_to_msg_id, Context, null),
    ReplyFromId = maps:get(reply_to_from_id, Context, null),
    ReplySnippet = maps:get(reply_snippet, Context, null),
    OptionalValid =
        (E2EE =:= null orelse is_map(E2EE)) andalso
        (ExpireAt =:= null orelse is_binary(ExpireAt)) andalso
        (ReplyMsgId =:= null orelse (is_binary(ReplyMsgId) andalso byte_size(ReplyMsgId) > 0)) andalso
        (ReplyFromId =:= null orelse (is_integer(ReplyFromId) andalso ReplyFromId > 0)) andalso
        (ReplySnippet =:= null orelse is_binary(ReplySnippet)),
    case is_binary(MsgId) andalso byte_size(MsgId) > 0 andalso
         is_integer(From) andalso From > 0 andalso is_integer(To) andalso To > 0
         andalso From =/= To andalso BinariesValid andalso is_binary(SenderDid)
         andalso OptionalValid of
        true -> ok;
        false -> {error, invalid_c2c_event_field}
    end.