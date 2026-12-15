-module(enterprise_announcement_targets_input).

-moduledoc "集成系统公告目标的管理端写入参数。".

-export([parse/2]).

-define(MAX_BIGINT, 9223372036854775807).
-define(MAX_TARGETS, 200).

-type target() :: {group | channel | organization, pos_integer()}.

-spec parse(pos_integer(), term()) ->
    {ok, pos_integer(), [target()]} | {error, invalid_request}.
parse(Organization, #{<<"expected_version">> := Version, <<"targets">> := Rows} = Body) when
    map_size(Body) =:= 2,
    is_integer(Organization),
    Organization > 0,
    Organization =< ?MAX_BIGINT,
    is_integer(Version),
    Version > 0,
    Version =< ?MAX_BIGINT,
    is_list(Rows),
    length(Rows) =< ?MAX_TARGETS
->
    case targets(Organization, Rows, #{}) of
        {ok, Parsed} -> {ok, Version, Parsed};
        {error, _} = Error -> Error
    end;
parse(_, _) ->
    {error, invalid_request}.

targets(_, [], Seen) ->
    {ok, lists:sort(maps:keys(Seen))};
targets(Org, [#{<<"type">> := Kind, <<"id">> := Value} = Row | Rest], Seen) when
    map_size(Row) =:= 2
->
    case target(Kind, id(Value), Org) of
        {ok, Target} ->
            case is_map_key(Target, Seen) of
                true -> {error, invalid_request};
                false -> targets(Org, Rest, Seen#{Target => true})
            end;
        {error, _} = Error ->
            Error
    end;
targets(_, _, _) ->
    {error, invalid_request}.

target(<<"group">>, Id, _) when is_integer(Id) -> {ok, {group, Id}};
target(<<"channel">>, Id, _) when is_integer(Id) -> {ok, {channel, Id}};
target(<<"organization">>, Org, Org) -> {ok, {organization, Org}};
target(_, _, _) -> {error, invalid_request}.

id(Value) when is_integer(Value), Value > 0, Value =< ?MAX_BIGINT ->
    Value;
id(Value) when is_binary(Value), byte_size(Value) > 0, byte_size(Value) =< 19 ->
    try
        id(binary_to_integer(Value))
    catch
        error:badarg -> invalid
    end;
id(_) ->
    invalid.
