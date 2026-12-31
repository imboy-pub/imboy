-module(msg_c2g_attachment_logic).
-moduledoc "Validate confirmed ordinary group attachment references before Journal acceptance.".
-export([admit/4, valid_body/5, request_hash/1]).

-spec admit(binary(), pos_integer(), pos_integer(), map()) ->
    {ok, map(), binary() | committed} | {error, term()}.
admit(
    Id,
    From,
    Group,
    #{
        journal_auth_context := #{current_uid := From, auth_did := Did},
        <<"sender_did">> := Did,
        <<"msg_type">> := Type,
        <<"payload">> := Payload,
        <<"created_at">> := Created
    } = Data
) when
    is_binary(Did),
    byte_size(Did) > 0,
    byte_size(Did) =< 256,
    is_binary(Id),
    byte_size(Id) > 0,
    byte_size(Id) =< 40,
    is_map(Payload)
->
    Body = maps:remove(<<"client_send_ts">>, Payload),
    Valid =
        maps:get(<<"action">>, Data, <<>>) =:= <<>> andalso
            maps:get(<<"e2ee">>, Data, null) =:= null andalso
            lists:member(maps:get(<<"expire_secs">>, Data, undefined), [undefined, 0]) andalso
            maps:get(<<"reply_to">>, Data, undefined) =:= undefined andalso
            not maps:is_key(<<"reply_to_msg_id">>, Data) andalso
            valid_body(Type, Body, From, Group, Did),
    case Valid andalso msg_journal_c2g_schema_gate:attachments_enabled() of
        true -> reserve_valid(Id, From, Group, Type, Body, Created, Did);
        false -> {error, invalid_group_attachment}
    end;
admit(_, _, _, _) ->
    {error, invalid_group_attachment}.

reserve_valid(Id, From, Group, Type, Body, Created, Did) ->
    %% Consult explicit group encryption before writing the reference reservation.
    %% The ordered Journal group proof remains the final authority at append.
    case msg_c2g_logic:group_e2ee_gate(Group, Type, <<>>, null, <<>>) of
        ok ->
            reserve_plain(Id, From, Group, Type, Body, Created, Did);
        {error, _} = Error ->
            Error
    end.

reserve_plain(Id, From, Group, Type, Body, Created, Did) ->
    try
        Timestamp = created_ms(Created),
        true = is_integer(Timestamp) andalso Timestamp > 0,
        Request = #{
            group_id => Group,
            from_id => From,
            sender_did => Did,
            msg_id => Id,
            created_at => Timestamp,
            msg_type => Type,
            payload => Body
        },
        case msg_c2g_attachment_repo:reserve(Id, From, Group, Type, Body, request_hash(Request)) of
            {ok, Token} ->
                {ok, Request, Token};
            _ ->
                {error, invalid_group_attachment}
        end
    catch
        _:_ -> {error, invalid_group_attachment}
    end.

-spec valid_body(binary(), map(), pos_integer(), pos_integer(), binary()) -> boolean().
valid_body(Type, Body, From, Group, Did) ->
    (Type =:= <<"file">> orelse Type =:= <<"image">>) andalso
        msg_c2c_image_logic:valid_typed_body(Type, Body, From, Group, Did).

created_ms(Created) when is_integer(Created) -> Created;
created_ms(Created) -> elib_dt:rfc3339_to(Created, millisecond).

%% Canonical immutable request identity (not server accepted-at or attempt token).
-spec request_hash(map()) -> binary().
request_hash(Request) ->
    binary:encode_hex(crypto:hash(sha256, term_to_binary(Request, [deterministic])), lowercase).
