-module(msg_c2c_image_logic).
-export([admit/3, valid_body/5, valid_typed_body/5]).

%% Additional authorization for unencrypted personal attachments. The normal
%% device, peer, deployment policy and Journal append checks still apply.
admit(
    From,
    To,
    #{
        journal_auth_context := #{current_uid := From, auth_did := Did},
        <<"sender_did">> := Did,
        <<"msg_type">> := Type,
        <<"payload">> := #{<<"uri">> := Key, <<"size">> := Size} = Body
    } = Data
) when is_binary(Did), byte_size(Did) > 0 ->
    maps:get(<<"action">>, Data, <<>>) =:= <<>> andalso
        maps:get(<<"e2ee">>, Data, null) =:= null andalso
        lists:member(maps:get(<<"expire_secs">>, Data, undefined), [undefined, 0]) andalso
        maps:get(<<"reply_to">>, Data, undefined) =:= undefined andalso
        msg_c2c_journal_payload:conversation_context_keys(Data) =:= #{} andalso
        valid_body(Type, maps:remove(<<"client_send_ts">>, Body), From, To, Did) andalso
        attachment_ds:confirmed_chat_attachment(Key, From, To, Size, proof(Type, Body));
admit(_, _, _) ->
    false.

proof(<<"image">>, _) -> image;
proof(<<"file">>, Body) -> {file, maps:get(<<"file_hash256">>, Body)}.

valid_body(Type, #{<<"uri">> := Key, <<"size">> := Size} = Body, From, To, Did) when
    is_binary(Key), byte_size(Key) =< 1024, is_integer(Size), Size > 0, Size < 1 bsl 63
->
    elib_oss:owner_of_key(Key) =:= {ok, From} andalso
        maps:get(<<"sender_did">>, Body, Did) =:= Did andalso
        is_binary(maps:get(<<"sender_dtype">>, Body, <<>>)) andalso
        lists:member(maps:get(<<"peer_id">>, Body, To), [To, integer_to_binary(To)]) andalso
        fields(Type, maps:without([<<"peer_id">>, <<"sender_did">>, <<"sender_dtype">>], Body));
valid_body(_, _, _, _, _) ->
    false.

%% Group and organizational wire images preserve the plaintext SHA-256.
%% Keep the historical personal C2C validator unchanged. Callers must bind a
%% supplied digest to the actual confirmed object before Journal admission.
-spec valid_typed_body(binary(), map(), pos_integer(), pos_integer(), binary()) -> boolean().
valid_typed_body(<<"image">>, Body, From, To, Did) when is_map(Body) ->
    case maps:take(<<"file_hash256">>, Body) of
        {Sha, Basic} when is_binary(Sha), byte_size(Sha) =:= 64 ->
            re:run(Sha, <<"^[a-f0-9]{64}$">>, [{capture, none}]) =:= match andalso
                valid_body(<<"image">>, Basic, From, To, Did);
        error ->
            valid_body(<<"image">>, Body, From, To, Did);
        _ ->
            false
    end;
valid_typed_body(Type, Body, From, To, Did) ->
    valid_body(Type, Body, From, To, Did).

fields(<<"image">>, Body) ->
    maps:fold(fun(K, V, Valid) -> Valid andalso field(K, V) end, true, Body);
fields(<<"file">>, #{<<"name">> := Name, <<"file_hash256">> := Sha} = Body) when
    is_binary(Name),
    byte_size(Name) > 0,
    byte_size(Name) =< 255,
    is_binary(Sha),
    byte_size(Sha) =:= 64
->
    Mime = maps:get(<<"mime_type">>, Body, null),
    Name =/= <<".">> andalso Name =/= <<"..">> andalso
        re:run(Name, <<"[\\x00-\\x1f/\\\\]">>, [{capture, none}]) =:= nomatch andalso
        maps:get(<<"text">>, Body, Name) =:= Name andalso
        re:run(Sha, <<"^[a-f0-9]{64}$">>, [{capture, none}]) =:= match andalso
        valid_mime(Mime) andalso
        maps:without(
            [
                <<"name">>,
                <<"file_hash256">>,
                <<"uri">>,
                <<"size">>,
                <<"mime_type">>,
                <<"text">>
            ],
            Body
        ) =:= #{};
fields(_, _) ->
    false.

valid_mime(null) ->
    true;
valid_mime(Mime) when is_binary(Mime), byte_size(Mime) =< 255 ->
    re:run(Mime, <<"^[a-zA-Z0-9.+_-]+/[a-zA-Z0-9.+_-]+\\z">>, [{capture, none}]) =:= match;
valid_mime(_) ->
    false.

field(<<"uri">>, _) ->
    true;
field(<<"size">>, _) ->
    true;
field(K, V) when K =:= <<"width">>; K =:= <<"height">> ->
    V =:= null orelse (is_number(V) andalso V > 0 andalso V =< 65535);
field(K, V) when K =:= <<"text">>; K =:= <<"name">>; K =:= <<"thumbhash">> ->
    V =:= null orelse (is_binary(V) andalso byte_size(V) =< 1024);
field(_, _) ->
    false.
