-module(msg_journal_c2g_event).
-moduledoc "Decode WAL group message bodies for projection and socket delivery.".

-export([encrypted_text/3, decode/2, decode_event/1, normalize_history_text/1, attachment_request_hash/1]).

%% Canonical immutable attachment request identity used at admission and
%% projection. Preserve the deterministic ETF bytes and lowercase SHA256.
-spec attachment_request_hash(map()) -> binary().
attachment_request_hash(Request) ->
    binary:encode_hex(crypto:hash(sha256, term_to_binary(Request, [deterministic])), lowercase).

%% Older projected Journal rows can contain content without text. Adapt only
%% outgoing plaintext group messages, leaving their stored snapshots intact.
-spec normalize_history_text(map()) -> map().
normalize_history_text(#{<<"chat_type">> := Type} = Row) when Type =/= <<"c2g">> ->
    Row;
normalize_history_text(#{<<"status">> := Status} = Row) when
    is_integer(Status), Status >= 30, Status =< 39
->
    Row;
normalize_history_text(#{<<"msg_type">> := <<"text">>, <<"payload">> := Payload} = Row) when
    not is_map_key(<<"history_action">>, Row)
->
    case maps:get(<<"e2ee">>, Row, null) of
        Empty when Empty =:= null; Empty =:= undefined; Empty =:= <<>> ->
            case legacy_text_payload(Payload) of
                {ok, Projected} -> Row#{<<"payload">> := Projected};
                unchanged -> Row
            end;
        _ ->
            Row
    end;
normalize_history_text(Row) ->
    Row.

legacy_text_payload(#{<<"content">> := Content} = Payload) when
    is_binary(Content),
    byte_size(Content) > 0,
    not is_map_key(<<"text">>, Payload),
    not is_map_key(<<"action">>, Payload)
->
    {ok, Payload#{<<"text">> => Content}};
legacy_text_payload(Payload) when is_binary(Payload) ->
    case jsone:try_decode(Payload, [{object_format, map}]) of
        {ok, Map, <<>>} when is_map(Map) -> legacy_text_payload(Map);
        _ -> unchanged
    end;
legacy_text_payload(_) ->
    unchanged.

-spec decode(integer(), binary()) -> {ok, map()} | {error, invalid_c2g_journal_event}.
decode(Version, Payload) ->
    decode(Version, Payload, false).

-spec decode_event(map()) -> {ok, map()} | {error, invalid_c2g_journal_event}.
decode_event(#{schema_version := Version, payload := Payload} = Event) ->
    decode(Version, Payload, maps:get(enterprise_admitted, Event, false));
decode_event(_) ->
    {error, invalid_c2g_journal_event}.

%% The server transports the existing Megolm envelope without decrypting it.
-spec encrypted_text(pos_integer(), map(), term()) -> {ok, binary()} | invalid.
encrypted_text(
    Group,
    #{
        <<"e2ee_suite">> := <<"MEGOLM.V1">>,
        <<"session_id">> := Session
    } = Meta,
    Cipher
) when
    is_binary(Session),
    byte_size(Session) > 0,
    is_binary(Cipher),
    byte_size(Cipher) >= 64,
    byte_size(Cipher) =< 65536
->
    Gid = integer_to_binary(Group),
    Encoded = jsone:encode(Meta),
    case
        maps:get(<<"gid">>, Meta, Gid) =:= Gid andalso byte_size(Encoded) =< 256 andalso
            re:run(Cipher, <<"^[A-Za-z0-9+/]+={0,2}\\z">>, [{capture, none}]) =:= match
    of
        true -> {ok, Encoded};
        false -> invalid
    end;
encrypted_text(_, _, _) ->
    invalid.

decode(
    3,
    <<"C2GE", Group:64, Actor:64, S:16, Meta:S/binary, D:16, Device:D/binary, M:8, Id:M/binary,
        Created:64, 1:8, Cipher/binary>>,
    false
) when
    Group > 0, Actor > 0, D > 0, D =< 256, M > 0, M =< 40, Created > 0
->
    try
        E2EE = jsone:decode(Meta),
        {ok, _} = encrypted_text(Group, E2EE, Cipher),
        {ok, #{
            group_id => Group,
            from_id => Actor,
            msg_id => Id,
            created_at => Created,
            sender_did => Device,
            msg_type => <<"text">>,
            payload => Cipher,
            e2ee => E2EE
        }}
    catch
        error:_ -> {error, invalid_c2g_journal_event}
    end;
decode(3, _, _) ->
    {error, invalid_c2g_journal_event};
decode(Version, Payload, EnterpriseAdmitted) ->
    try jsone:decode(Payload) of
        #{
            <<"group_id">> := Group,
            <<"from_id">> := Sender,
            <<"msg_id">> := Id,
            <<"created_at">> := Created,
            <<"sender_did">> := Device
        } = Body when
            is_integer(Group),
            Group > 0,
            is_integer(Sender),
            Sender > 0,
            is_integer(Created),
            Created > 0,
            is_binary(Id),
            byte_size(Id) > 0,
            byte_size(Id) =< 40,
            is_binary(Device),
            byte_size(Device) > 0,
            byte_size(Device) =< 256
        ->
            case admitted_payload(Version, Group, Body, EnterpriseAdmitted) of
                {Type, Data} ->
                    %% PG30 quote/burn 白名单扩展：可选 burn/引用元数据透出
                    %% （additive keys；投影端消费，delivery 帧构建忽略未知键）。
                    %% 出现即须合法——非法形态按事件损坏 fail-closed。
                    case group_text_meta(Body) of
                        {ok, Meta} ->
                            {ok,
                                maps:merge(
                                    #{
                                        group_id => Group,
                                        from_id => Sender,
                                        msg_id => Id,
                                        created_at => Created,
                                        sender_did => Device,
                                        msg_type => Type,
                                        payload => Data
                                    },
                                    with_attribution(EnterpriseAdmitted, Body, Meta)
                                )};
                        {error, Reason} ->
                            {error, Reason}
                    end;
                invalid ->
                    {error, invalid_c2g_journal_event}
            end;
        _ ->
            {error, invalid_c2g_journal_event}
    catch
        error:_ -> {error, invalid_c2g_journal_event}
    end.

with_attribution(true, #{<<"enterprise_attribution">> := Attribution}, Meta) ->
    Meta#{enterprise_attribution => Attribution};
with_attribution(_, _, Meta) ->
    Meta.

%% 可选 burn/引用元数据：缺省 = 无（与既有解码结果逐位一致）；出现则校验
%% 形态——expire_secs 正整数，reply_to 含 1..50 字节 msg_id 与非负 from_id。
group_text_meta(Body) ->
    case
        {maps:get(<<"expire_secs">>, Body, undefined), maps:get(<<"reply_to">>, Body, undefined)}
    of
        {undefined, undefined} ->
            {ok, #{}};
        {Secs, undefined} when is_integer(Secs), Secs > 0 ->
            {ok, #{expire_secs => Secs}};
        {undefined, #{<<"msg_id">> := Id} = ReplyTo} when
            is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 50
        ->
            from_id_result(maps:get(<<"from_id">>, ReplyTo, 0), none, Id);
        {Secs, #{<<"msg_id">> := Id} = ReplyTo} when
            is_integer(Secs),
            Secs > 0,
            is_binary(Id),
            byte_size(Id) > 0,
            byte_size(Id) =< 50
        ->
            from_id_result(maps:get(<<"from_id">>, ReplyTo, 0), Secs, Id);
        _ ->
            {error, invalid_c2g_journal_event}
    end.

from_id_result(FromId, Secs, Id) when is_integer(FromId), FromId >= 0 ->
    Reply = #{msg_id => Id, from_id => FromId},
    case Secs of
        none -> {ok, #{reply_to => Reply}};
        _ -> {ok, #{expire_secs => Secs, reply_to => Reply}}
    end;
from_id_result(_, _, _) ->
    {error, invalid_c2g_journal_event}.

admitted_payload(
    1,
    Group,
    #{
        <<"enterprise_attribution">> := Attribution,
        <<"from_id">> := Sender,
        <<"sender_did">> := <<"enterprise-http:v1">>
    } = Body,
    true
) ->
    case {message_payload(1, Group, Body), human_origin(Attribution, Sender)} of
        {{<<"text">>, Data}, {ok, Origin}} ->
            {<<"text">>, Data#{<<"origin">> => Origin}};
        _ ->
            invalid
    end;
admitted_payload(
    5, Group,
    #{<<"enterprise_attribution">> := Attribution, <<"from_id">> := Sender,
      <<"sender_did">> := <<"enterprise-http:v1">>, <<"text">> := Text} = Body,
    true
) when map_size(Body) =:= 7, is_binary(Text), byte_size(Text) > 0, byte_size(Text) =< 4000 ->
    case {message_payload(1, Group, Body), system_origin(Attribution, Sender)} of
        {{<<"text">>, Data}, {ok, Origin}} -> {<<"text">>, Data#{<<"origin">> => Origin}};
        _ -> invalid
    end;
admitted_payload(_, _, #{<<"enterprise_attribution">> := _}, _) ->
    invalid;
admitted_payload(Version, Group, Body, false) ->
    message_payload(Version, Group, Body);
admitted_payload(_, _, _, _) ->
    invalid.

system_origin(
    #{<<"sender_kind">> := <<"system">>, <<"source_kind">> := <<"integration_system">>,
      <<"source_id">> := Source, <<"organization_id">> := Org, <<"row_id">> := Row,
      <<"display_name">> := Display, <<"correlation_id">> := Correlation} = Attribution, Sender
) when map_size(Attribution) =:= 7, is_integer(Source), Source > 0,
       is_integer(Org), Org > 0, is_integer(Row), Row > 0, is_integer(Sender), Sender > 0,
       is_binary(Display), byte_size(Display) > 0, byte_size(Display) =< 256 ->
    case enterprise_internal_idempotency:valid_key(Correlation) of
        true -> {ok, #{<<"kind">> => <<"integration_system">>, <<"integration_system_id">> => Source,
            <<"sender_kind">> => <<"system">>, <<"system_display_name">> => Display}};
        false -> invalid
    end;
system_origin(_,_) -> invalid.

human_origin(
    #{
        <<"sender_kind">> := <<"human">>,
        <<"source_id">> := Source,
        <<"organization_id">> := Org,
        <<"source_kind">> := Domain,
        <<"row_id">> := Row
    },
    Sender
) when
    is_integer(Source), Source > 0, is_integer(Org), Org > 0, is_integer(Row), Row > 0
->
    Base = #{<<"sender_kind">> => <<"human">>, <<"sender_user_id">> => Sender},
    case Domain of
        <<"application">> ->
            {ok, Base#{<<"kind">> => <<"enterprise_application">>, <<"application_id">> => Source}};
        <<"integration_system">> ->
            {ok, Base#{
                <<"kind">> => <<"integration_system">>, <<"integration_system_id">> => Source
            }};
        _ ->
            invalid
    end;
human_origin(_, _) ->
    invalid.

message_payload(
    4,
    Group,
    #{
        <<"msg_type">> := Type,
        <<"payload">> := Payload,
        <<"from_id">> := Actor,
        <<"sender_did">> := Device
    } = Body
) when map_size(Body) =:= 7, is_map(Payload) ->
    case msg_c2g_attachment_logic:valid_body(Type, Payload, Actor, Group, Device) of
        true -> {Type, Payload};
        false -> invalid
    end;
message_payload(1, _, #{<<"text">> := Text} = Body) when is_binary(Text), byte_size(Text) > 0 ->
    Data = #{<<"content">> => Text, <<"text">> => Text},
    {<<"text">>, maps:merge(Data, maps:with([<<"agent_task">>], Body))};
message_payload(2, Group, #{
    <<"msg_type">> := <<"groupNotice">>,
    <<"notice_id">> := NoticeId,
    <<"title">> := Title,
    <<"content">> := Content
}) when
    is_integer(NoticeId),
    NoticeId > 0,
    is_binary(Title),
    byte_size(Title) =< 800,
    is_binary(Content),
    byte_size(Content) =< 8000,
    byte_size(Title) + byte_size(Content) > 0
->
    {<<"groupNotice">>, #{
        <<"id">> => integer_to_binary(NoticeId),
        <<"group_id">> => integer_to_binary(Group),
        <<"title">> => Title,
        <<"content">> => Content
    }};
message_payload(_, _, _) ->
    invalid.
