-module(enterprise_organization_announcement_read).

-moduledoc "普通组织成员的全员公告列表和详情。".

-export([list/4, detail/3, mark_read/3]).

-define(CURSOR_OPTS, #{padding => false, mode => urlsafe}).

-spec list(pos_integer(), pos_integer(), 1..99, binary() | undefined) ->
    {ok, map()} | {error, term()}.
list(Org, User, Limit, Cursor) when is_integer(Limit), Limit >= 1, Limit =< 99 ->
    authorized(Org, User, fun(Conn) ->
        case position(Conn, Org, User, Cursor) of
            {ok, After} -> load_page(Conn, Org, User, Limit, After);
            {error, _} = Error -> Error
        end
    end);
list(_, _, _, _) ->
    {error, invalid_request}.

-spec detail(pos_integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
detail(Org, User, Id) ->
    authorized(Org, User, fun(Conn) ->
        case enterprise_organization_announcement_repo:find_tx(Conn, Org, User, Id) of
            {ok, Row} -> {ok, item(Row)};
            {error, _} = Error -> Error
        end
    end).

-spec mark_read(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
mark_read(Org, User, Id) ->
    authorized(Org, User, fun(Conn) ->
        case enterprise_organization_announcement_repo:find_tx(Conn, Org, User, Id) of
            {ok, _} ->
                case enterprise_announcement_delivery_state_repo:mark_read_tx(Conn, Id, User) of
                    ok -> {ok, #{<<"read">> => true}};
                    {error, _} = Error -> Error
                end;
            {error, _} = Error ->
                Error
        end
    end).

authorized(Org, User, Read) ->
    elib_pg:with_tx(fun(Conn) ->
        case enterprise_organization_announcement_access:authorize_tx(Conn, Org, User) of
            ok -> Read(Conn);
            {error, _} = Error -> Error
        end
    end).

position(_, _, _, undefined) ->
    {ok, first};
position(Conn, Org, User, Cursor) when byte_size(Cursor) =< 24 ->
    case cursor_id(Cursor) of
        {ok, Id} ->
            case enterprise_organization_announcement_repo:find_tx(Conn, Org, User, Id) of
                {ok, #{<<"delivered_at">> := DeliveredAt}} -> {ok, {DeliveredAt, Id}};
                {error, not_found} -> {error, invalid_request};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end;
position(_, _, _, _) ->
    {error, invalid_request}.

cursor_id(Cursor) ->
    try
        <<Id:64/unsigned-big>> = base64:decode(Cursor, ?CURSOR_OPTS),
        true = Id > 0 andalso Id =< 9223372036854775807,
        Cursor = base64:encode(<<Id:64/unsigned-big>>, ?CURSOR_OPTS),
        {ok, Id}
    catch
        error:_ -> {error, invalid_request}
    end.

load_page(Conn, Org, User, Limit, After) ->
    case enterprise_organization_announcement_repo:page_tx(Conn, Org, User, Limit + 1, After) of
        {ok, Rows} ->
            Visible = lists:sublist(Rows, Limit),
            {ok, #{
                <<"items">> => [item(Row) || Row <- Visible],
                <<"next_cursor">> => next_cursor(Rows, Visible)
            }};
        {error, _} = Error ->
            Error
    end.

next_cursor(Rows, Visible) when length(Rows) > length(Visible) ->
    #{<<"message_id">> := Id} = lists:last(Visible),
    base64:encode(<<Id:64/unsigned-big>>, ?CURSOR_OPTS);
next_cursor(_, _) ->
    null.

item(#{
    <<"message_id">> := Id,
    <<"announcement_id">> := Announcement,
    <<"delivered_at">> := DeliveredAt,
    <<"important">> := Important,
    <<"read">> := Read,
    <<"payload">> := Payload0
}) ->
    Payload =
        case Payload0 of
            Bin when is_binary(Bin) -> jsone:decode(Bin);
            Map when is_map(Map) -> Map
        end,
    #{<<"link_card">> := Card, <<"origin">> := Origin} = Payload,
    #{
        <<"message_id">> => integer_to_binary(Id),
        <<"announcement_id">> => Announcement,
        <<"title">> => maps:get(<<"title">>, Card),
        <<"body">> => maps:get(<<"description">>, Card, <<>>),
        <<"url">> => maps:get(<<"url">>, Card),
        <<"sender_display_name">> => maps:get(<<"system_display_name">>, Origin),
        <<"delivered_at">> => DeliveredAt,
        <<"important">> => Important,
        <<"read">> => Read
    }.
