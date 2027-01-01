-module(adm_enterprise_webhook_delivery_logic).

-export([list/1]).

-define(FAMILY, <<"webhook_deliveries">>).
-define(SURFACE, <<"admin">>).

-spec list(term()) -> {ok, map()} | {error, term()}.
list(Query) when is_list(Query) ->
    try
        Params = lists:foldl(fun param/2, #{}, Query),
        case
            is_map_key(<<"source_id">>, Params) andalso not is_map_key(<<"source_kind">>, Params)
        of
            true -> throw(invalid_request);
            false -> ok
        end,
        Size = maps:get(<<"page_size">>, Params, 10),
        Filter = maps:without([<<"cursor">>, <<"page_size">>], Params),
        After = resolve(maps:get(<<"cursor">>, Params, undefined), Filter),
        case enterprise_webhook_repo:page_deliveries_admin(Filter, After, Size + 1) of
            {ok, Rows} when length(Rows) > Size ->
                {[_ | _] = Items, _} = lists:split(Size, Rows),
                reply(Items, Size, cursor(lists:last(Items), Filter));
            {ok, Rows} when is_list(Rows) -> reply(Rows, Size, null);
            _ ->
                {error, internal_error}
        end
    catch
        throw:invalid_request -> {error, invalid_request};
        throw:key_unavailable -> {error, key_unavailable}
    end;
list(_) ->
    {error, invalid_request}.

param({K, V}, Acc) when is_binary(V), not is_map_key(K, Acc) ->
    Acc#{K => value(K, V)};
param(_, _) ->
    throw(invalid_request).

value(<<"page_size">>, V) ->
    positive(V, 50);
value(<<"source_id">>, V) ->
    positive(V, 9223372036854775807);
value(<<"organization_id">>, V) ->
    positive(V, 9223372036854775807);
value(<<"source_kind">>, V) when V =:= <<"application">>; V =:= <<"integration_system">> -> V;
value(<<"status">>, V) when
    V =:= <<"pending">>; V =:= <<"retry">>; V =:= <<"success">>; V =:= <<"dead">>
->
    V;
value(<<"cursor">>, V) when byte_size(V) > 0, byte_size(V) =< 4096 -> V;
value(<<"event_type">>, V) when byte_size(V) =< 128 ->
    case re:run(V, <<"^[a-zA-Z0-9_.-]+$">>, [dollar_endonly, {capture, none}]) of
        match -> V;
        nomatch -> throw(invalid_request)
    end;
value(_, _) ->
    throw(invalid_request).

positive(<<C, _/binary>> = V, Max) when C >= $1, C =< $9, byte_size(V) =< 19 ->
    try binary_to_integer(V) of
        N when N =< Max -> N;
        _ -> throw(invalid_request)
    catch
        error:badarg -> throw(invalid_request)
    end;
positive(_, _) ->
    throw(invalid_request).

%% Admin 与 INT-23 同排序族。独立 surface 和完整筛选条件随游标签名，
%% 不携带 internal 入口所需的 application_id / organization_id 绑定。
resolve(undefined, _) ->
    undefined;
resolve(Cursor, Filter) ->
    case enterprise_cursor_v2:verify(Cursor, signing_key()) of
        {ok, #{
            <<"family">> := ?FAMILY,
            <<"surface">> := ?SURFACE,
            <<"filter">> := Filter,
            <<"sort_tuple">> := [CreatedAt, Id]
        }} when is_binary(CreatedAt), is_binary(Id) ->
            {CreatedAt, Id};
        _ ->
            throw(invalid_request)
    end.

cursor(#{<<"created_at">> := CreatedAt, <<"delivery_id">> := Id}, Filter) ->
    Payload = #{
        <<"v">> => 2,
        <<"family">> => ?FAMILY,
        <<"surface">> => ?SURFACE,
        <<"filter">> => Filter,
        <<"sort_tuple">> => [CreatedAt, Id],
        <<"issued_at">> => os:system_time(second)
    },
    {ok, Cursor} = enterprise_cursor_v2:sign(Payload, signing_key()),
    Cursor.

signing_key() ->
    case enterprise_cursor_v2:signing_key() of
        {ok, Key} -> Key;
        {error, key_unavailable} -> throw(key_unavailable)
    end.

reply(Rows, Size, Cursor) ->
    {ok, #{
        <<"items">> => [item(Row) || Row <- Rows],
        <<"page_size">> => Size,
        <<"has_more">> => Cursor =/= null,
        <<"next_cursor">> => Cursor
    }}.

item(#{<<"source_kind">> := Kind, <<"source_id">> := Id} = Row) ->
    Display = <<Kind/binary, " #", (integer_to_binary(Id))/binary>>,
    Fields = maps:with(
        [
            <<"delivery_id">>,
            <<"event_type">>,
            <<"status">>,
            <<"attempt_count">>,
            <<"next_retry_at">>,
            <<"webhook_host">>,
            <<"endpoint_generation">>,
            <<"created_at">>,
            <<"replay_of">>
        ],
        Row
    ),
    Fields#{<<"source">> => #{<<"kind">> => Kind, <<"id">> => Id, <<"display">> => Display}}.
