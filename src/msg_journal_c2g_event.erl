-module(msg_journal_c2g_event).
-moduledoc "Decode WAL group message bodies for projection and socket delivery.".

-export([decode/2]).

-spec decode(integer(), binary()) -> {ok, map()} | {error, invalid_c2g_journal_event}.
decode(Version, Payload) ->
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
            case message_payload(Version, Group, Body) of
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
                                    Meta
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

message_payload(1, _, #{<<"text">> := Text}) when is_binary(Text), byte_size(Text) > 0 ->
    {<<"text">>, #{<<"content">> => Text}};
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
