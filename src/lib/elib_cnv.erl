-module(elib_cnv).

%%%
% cnv 是 convert 的缩写，概念上基础 ec_cnv 模块
% 如果 /deps/erlware_commons/src/ec_cnv.erl 模块有的方法就，使用它
%
% elib_cnv:json_maybe(12345).
% elib_cnv:json_maybe(<<"[1,2,3]">>).
%%%

-export([ascii_lower/1]).
-export([json_maybe/1]).

-export([implode/2]).
-export([remove_dups/1]).
-export([vsn_major/1]).
-export([map_to_query/1]).
-export([safe_to_binary/1]).
-export([safe_to_integer/1]).

% elib_cnv:convert_at_timestamps(List).
-export([convert_at_timestamps/1]).

%% @doc Lowercase only ASCII bytes; preserve UTF-8, opaque IDs and non-text bytes.
%% This deliberately does not implement Unicode case folding.
-spec ascii_lower(binary()) -> binary().
ascii_lower(Bytes) when is_binary(Bytes) ->
    elib_str:to_lower(Bytes).

%% @doc 将 map 转换为 URL 查询字符串
%% @param Map 键值对映射
%% @returns URL 查询字符串（如 <<"a=1&b=2">>）
-spec map_to_query(map()) -> binary().

%% @example
%% elib_cnv:map_to_query(#{d=>4, a => 1, b => 2, c => 3}).
map_to_query(Map) ->
    Pairs = [
        [ec_cnv:to_list(Key), "=", ec_cnv:to_list(Value)]
     || {Key, Value} <- maps:to_list(Map)
    ],
    iolist_to_binary(byte_chardata(lists:join("&", Pairs))).

%% @doc 如果是 JSON 类型的字符串则解码，否则保持原数据类型
%% @param B 输入数据（binary、list 或其他类型）
%% @returns 解码后的 map 或原始数据
-spec json_maybe(binary() | list() | term()) -> map() | binary() | list() | term().
json_maybe(B) when is_binary(B) ->
    case B of
        <<${, _/binary>> -> jsone:decode(B, [{object_format, map}]);
        <<$[, _/binary>> -> jsone:decode(B, [{object_format, map}]);
        _ -> B
    end;
json_maybe(S) when is_list(S) ->
    B = iolist_to_binary(byte_chardata(S)),
    case B of
        <<${, _/binary>> -> jsone:decode(B, [{object_format, map}]);
        <<$[, _/binary>> -> jsone:decode(B, [{object_format, map}]);
        _ -> S
    end;
json_maybe(Val) ->
    Val.

%% @doc 用字符串连接数组元素，类似 PHP 的 implode 函数
%% @param S 分隔符（支持 float、integer、binary）
%% @param Li 要连接的列表
%% @returns 连接后的二进制字符串
%% @example
%% elib_cnv:implode(",", [<<"a">>, "b"]).
%% elib_cnv:implode("','", [<<"a">>, "b"]).
%% elib_cnv:implode(",", [1,2,3.3]).  %% <<"1,2,3.3">>
-spec implode(binary() | iolist() | number(), list()) -> binary().
implode(S, Li) when is_float(S) ->
    implode(io_lib:format("~p", [S]), Li);
implode(S, Li) when is_integer(S) ->
    implode(integer_to_binary(S), Li);
implode(Separator, Li) ->
    Items = [cnv_binary(I) || I <- Li],
    Joined =
        case Items of
            [] ->
                <<>>;
            [_ | _] ->
                Prefix = byte_chardata(Separator),
                iolist_to_binary([[Prefix, I] || I <- Items])
        end,
    iolist_to_binary(string:replace(Joined, search_pattern(Separator), "")).

%% string:split/3 converts a non-empty search pattern to codepoints before
%% matching. Keep the separator's original bytes in the joined input.
-spec search_pattern(term()) -> binary() | string().
search_pattern(B) when is_binary(B) -> B;
search_pattern(S) when is_list(S) ->
    case unicode:characters_to_list(unicode_chardata(S)) of
        Cs when is_list(Cs) -> Cs;
        _ -> erlang:error(function_clause)
    end;
search_pattern(_) ->
    erlang:error(badarg).

%% @doc 从 list 中移除重复的元素
%% @param List 输入列表
%% @returns 去重后的列表
-spec remove_dups(list()) -> list().
remove_dups([]) ->
    [];
remove_dups([H | T]) ->
    [H | [X || X <- remove_dups(T), X /= H]].

%% @doc 从版本号中提取主版本号
%% @param Vsn 版本号（binary、integer 或 tuple 格式）
%% @returns 主版本号的二进制表示
-spec vsn_major(term()) -> binary().
vsn_major(Vsn) ->
    Major2 =
        case parse_version(Vsn) of
            {{Major, _, _, _}, _} ->
                Major;
            {{Major, _, _}, _} ->
                Major;
            {{Major, _}, _} ->
                Major;
            {Major, _} when is_integer(Major) ->
                Major;
            {Major, _} ->
                Major
        end,
    cnv_binary(Major2).

%% ec_semver:parse/1 treats non-string terms as already parsed input. For
%% list input ec_semver's fallback is the original byte sequence, not UTF-8
%% normalization of the list.
-spec parse_version(term()) -> term().
parse_version(Vsn) when is_binary(Vsn) -> ec_semver:parse(Vsn);
parse_version(Vsn) when is_list(Vsn) ->
    case ec_semver_parser:parse(Vsn) of
        {fail, _} -> {iolist_to_binary(byte_chardata(Vsn)), {[], []}};
        Good -> Good
    end;
parse_version(Vsn) ->
    Vsn.

%% @doc 递归处理数据结构，转换以_at结尾的字段时间格式
%% 支持处理Map、Proplist和嵌套结构
-spec convert_at_timestamps(any()) -> any().
convert_at_timestamps([]) ->
    [];
convert_at_timestamps(Map) when is_map(Map) andalso map_size(Map) == 0 ->
    #{};
convert_at_timestamps(Map) when is_map(Map) ->
    maps:fold(
        fun(K, V, Acc) ->
            Acc#{K => process_key_value(K, V)}
        end,
        #{},
        Map
    );
convert_at_timestamps([{_, _} | _] = Proplist) ->
    [{K, process_key_value(K, V)} || {K, V} <- Proplist];
convert_at_timestamps(List) when is_list(List) ->
    [process_item(Elem) || Elem <- List];
convert_at_timestamps(Value) ->
    Value.

%% @doc 处理列表中的单个元素
-spec process_item(any()) -> any().
process_item({K, V}) ->
    {K, process_key_value(K, V)};
process_item(Item) when is_map(Item); is_list(Item) ->
    convert_at_timestamps(Item);
process_item(Item) ->
    Item.

%% @doc 处理键值对
-spec process_key_value(any(), any()) -> any().
process_key_value(Key, Value) ->
    K = cnv_binary(Key),
    case elib_str:endswith(<<"_at">>, K) or elib_str:endswith(<<"_ts">>, K) of
        % 时间字段转换
        true -> datetime_value(Value);
        % 结构化数据处理
        false -> convert_structured(Value)
    end.

-spec datetime_value(term()) -> term().
datetime_value(V) when is_list(V); is_binary(V); is_integer(V); is_tuple(V); is_atom(V) ->
    elib_dt:rfc3339_to(V);
datetime_value(V) ->
    V.

%% @doc 处理结构化数据的递归转换
-spec convert_structured(any()) -> any().
convert_structured(V) when is_map(V); is_list(V) ->
    convert_at_timestamps(V);
convert_structured(V) ->
    V.

%% @doc 安全地将任意类型转换为二进制，支持复杂的错误结构
%% 优先使用 ec_cnv:to_binary 处理基本类型，遇到复杂结构时特殊处理
%% @param Term 任意类型的数据
%% @returns 二进制格式的错误消息
-spec safe_to_binary(any()) -> binary().
safe_to_binary(Term) ->
    try
        % 优先使用成熟的 ec_cnv:to_binary 处理基本类型
        cnv_binary(Term)
    catch
        error:function_clause ->
            % 直接将复杂结构转换为字符串表示，简洁实用
            erlang:iolist_to_binary(io_lib:format("~p", [Term]));
        error:badarg ->
            % 处理 iolist_to_binary 的 badarg 错误，使用兜底转换方案
            erlang:list_to_binary(lists:flatten(io_lib:format("~p", [Term])));
        Class:Reason:Stacktrace ->
            % 兜底处理其他所有异常情况
            error_logger:warning_msg(
                "safe_to_binary unexpected error: ~p:~p~nStacktrace: ~p~nInput: ~p~n",
                [Class, Reason, Stacktrace, Term]
            ),
            erlang:list_to_binary(lists:flatten(io_lib:format("~p", [Term])))
    end.

%% @doc 安全地将任意类型转换为 integer
%% 对非数字字符串（如 <<"g_101">>）不会抛出 badarg，而是返回 0
%% ec_cnv:to_integer 对非数字字符串会先尝试 list_to_integer 失败后
%% 尝试 list_to_float 也失败而抛出 badarg，此函数捕获该异常
%% @param Term 任意类型的数据
%% @returns integer 或 0（无法转换时）
-spec safe_to_integer(term()) -> integer().
safe_to_integer(Term) ->
    try
        cnv_integer(Term)
    catch
        error:badarg ->
            0;
        error:function_clause ->
            0
    end.

-spec cnv_binary(term()) -> binary().
cnv_binary(S) when is_list(S) -> iolist_to_binary(byte_chardata(S));
cnv_binary(V) when is_binary(V); is_atom(V); is_number(V) -> ec_cnv:to_binary(V);
cnv_binary(_) -> erlang:error(function_clause).

-spec cnv_integer(term()) -> integer().
cnv_integer(S) when is_list(S) -> ec_cnv:to_integer(flat_chars(S));
cnv_integer(V) when is_binary(V); is_number(V) -> ec_cnv:to_integer(V);
cnv_integer(_) -> erlang:error(function_clause).

-spec byte_chardata(term()) -> iodata().
byte_chardata(B) when is_binary(B) -> B;
byte_chardata(L) -> byte_iolist(L).

-spec byte_iolist(term()) -> iolist().
byte_iolist([]) -> [];
byte_iolist([H | T]) -> [byte_element(H), byte_chardata(T)];
byte_iolist(_) -> erlang:error(badarg).

-spec byte_element(term()) -> byte() | iodata().
byte_element(C) when is_integer(C), C >= 0, C =< 255 -> C;
byte_element(Term) -> byte_chardata(Term).

-spec unicode_chardata(term()) -> unicode:chardata().
unicode_chardata(B) when is_binary(B) -> B;
unicode_chardata([]) ->
    [];
unicode_chardata([H | T]) ->
    Chars =
        case H of
            C when is_integer(C), C >= 0, C =< 16#10FFFF -> C;
            C when is_integer(C) -> erlang:error(function_clause);
            _ -> unicode_chardata(H)
        end,
    [Chars, unicode_chardata(T)];
unicode_chardata(_) ->
    erlang:error(badarg).

-spec flat_chars(term()) -> string().
flat_chars([]) ->
    [];
flat_chars([C | T]) when is_integer(C), C >= 0, C =< 16#10FFFF ->
    [C | flat_chars(T)];
flat_chars(_) ->
    erlang:error(badarg).
