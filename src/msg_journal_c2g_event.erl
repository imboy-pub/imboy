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
                    {ok, #{
                        group_id => Group,
                        from_id => Sender,
                        msg_id => Id,
                        created_at => Created,
                        sender_did => Device,
                        msg_type => Type,
                        payload => Data
                    }};
                invalid ->
                    {error, invalid_c2g_journal_event}
            end;
        _ ->
            {error, invalid_c2g_journal_event}
    catch
        error:_ -> {error, invalid_c2g_journal_event}
    end.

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
