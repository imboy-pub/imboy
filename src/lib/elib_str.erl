-module(elib_str).

%%% @doc 字符串工具模块
%%% 提供字符串截断、替换、前缀/后缀检查等功能

-export([startswith/2]).
-export([endswith/2]).
-export([replace/3]).
-export([replace_single_quote/1]).
-export([trunc/2, trunc/3]).
-export([normalize_binary/1]).
-export([to_lower/1]).

%%====================================================================
%% @doc trunc/2
%% 使用默认后缀 "..." 截断
%% elib_str:trunc("12345678", 7).
%% <<"1234...">>
%%
%% elib_str:trunc(<<"12345678">>, 7, <<"**">>).
%% <<"12345**">>
%%
%% elib_str:trunc("123", 7).
%% "123"
%%
%% elib_str:trunc("12345678", 3).
%% <<"...">>
%%
%% elib_str:trunc(<<"123">>, 2, <<"abcdefgh">>).
%%====================================================================
-spec trunc(binary() | string(), non_neg_integer()) -> binary() | string().
trunc(Input, MaxLen) when is_list(Input) ->
    trunc(Input, MaxLen, "...");
trunc(Input, MaxLen) when is_binary(Input) ->
    trunc(Input, MaxLen, <<"...">>).

%%====================================================================
%% @doc trunc/3
%% 截断 Input 到 MaxLen，末尾加 Suffix，返回长度 <= MaxLen
%%====================================================================
-spec trunc(binary() | string(), non_neg_integer(), binary() | string()) -> binary() | string().

%% ---------- binary 版本 ----------
trunc(Input, MaxLen, Suffix) when is_binary(Input), is_binary(Suffix) ->
    InputLen = byte_size(Input),
    SuffixLen = byte_size(Suffix),
    case true of
        _ when InputLen =< MaxLen ->
            Input;
        _ when SuffixLen == 0 ->
            <<Head:MaxLen/binary, _/binary>> = Input,
            Head;
        _ when SuffixLen >= MaxLen ->
            %% 关键改动：保留 Input 前 MaxLen
            <<Head:MaxLen/binary, _/binary>> = Input,
            Head;
        _ ->
            Keep = MaxLen - SuffixLen,
            <<Head:Keep/binary, _/binary>> = Input,
            <<Head/binary, Suffix/binary>>
    end;
%% ---------- list 版本 ----------
trunc(Input, MaxLen, Suffix) when is_list(Input), is_list(Suffix) ->
    InputLen = length(Input),
    SuffixLen = length(Suffix),
    case true of
        _ when InputLen =< MaxLen ->
            Input;
        _ when SuffixLen == 0 ->
            lists:sublist(Input, MaxLen);
        _ when SuffixLen >= MaxLen ->
            %% 关键改动：不再返回 suffix，而是保留 input
            lists:sublist(Input, MaxLen);
        _ ->
            Trunc = lists:sublist(Input, MaxLen - SuffixLen),
            Trunc ++ Suffix
    end.

%% @doc 替换单引号为转义的单引号
%% @param Bin 输入字符串（binary 或 list）
%% @returns 替换后的字符串（所有 ' 替换为 \'）
%% @example
%% elib_str:replace_single_quote(<<"hello D'l">>).
-spec replace_single_quote(binary() | list()) -> binary().
replace_single_quote(Bin) when is_list(Bin) ->
    replace_single_quote(list_to_binary(Bin));
replace_single_quote(Bin) ->
    replace_single_quote(Bin, <<>>).

replace_single_quote(<<>>, Acc) ->
    Acc;
replace_single_quote(<<39, Rest/binary>>, Acc) ->
    % 39 is the ASCII code for the apostrophe (')
    % 92 is the ASCII code for the backslash (\)
    replace_single_quote(Rest, <<Acc/binary, 92, 39>>);
replace_single_quote(<<Byte, Rest/binary>>, Acc) ->
    replace_single_quote(Rest, <<Acc/binary, Byte>>).

%% @doc 替换字符串中的所有匹配项（全局替换）
%% @param Subject 输入字符串
%% @param Pattern 要匹配的模式（正则表达式）
%% @param Replacement 替换字符串
%% @returns 替换后的字符串
%% @example
%% elib_str:replace("Hello, old world!", "old", "new").
%%   %% <<"Hello, new world!">>
-spec replace(binary() | list(), binary() | list(), binary() | list()) -> binary().
replace(Subject, Pattern, Replacement) ->
    % 不区分大小写
    % Pattern2 = "(?i)" ++ Pattern,
    re:replace(Subject, Pattern, Replacement, [{return, binary}, global]).

%% @doc 检查字符串是否以指定前缀开头
%% @param Sub 前缀字符串
%% @param Bin 要检查的字符串
%% @returns true | false
%% @example
%% elib_str:startswith(<<"abc">>, <<"abcdef">>).
%%   %% true
-spec startswith(binary() | list(), binary() | list()) -> boolean().
startswith(Sub, Bin) when is_binary(Sub), is_binary(Bin) ->
    case binary:part(Bin, {0, byte_size(Sub)}) of
        Sub -> true;
        _ -> false
    end;
startswith(Sub, Str) when is_list(Sub), is_list(Str) ->
    startswith(list_to_binary(Sub), list_to_binary(Str)).

%% @doc 检查字符串是否以指定后缀结尾
%% @param Suffix 后缀字符串
%% @param Val 要检查的字符串
%% @returns true | false
%% @example
%% elib_str:endswith(<<"ary">>, <<"This is the end of the binary">>).
%%   %% true
-spec endswith(binary() | list(), binary() | list()) -> boolean().
endswith(Suffix, Val) when is_list(Suffix), is_list(Val) ->
    endswith(list_to_binary(Suffix), list_to_binary(Val));
endswith(Suffix, Val) when is_binary(Suffix), is_binary(Val) ->
    SuffixSize = byte_size(Suffix),
    ValSize = byte_size(Val),
    case ValSize >= SuffixSize of
        true ->
            BinaryPart = binary:part(Val, {ValSize - SuffixSize, SuffixSize}),
            Suffix =:= BinaryPart;
        false ->
            false
    end.

%% @doc 把入参规范成 UTF-8 binary，并裁剪首尾空白。
%%
%% ⚠️ 编码陷阱（ADM-NICKNAME-MOJIBAKE-001）：不要写成
%%     `unicode:characters_to_binary(string:trim(ec_cnv:to_list(Value)))`
%% —— `ec_cnv:to_list/1` 对 binary 走的是 `binary_to_list/1`（逐字节），
%% 随后 `characters_to_binary/1` 会把每个字节当成码点重新 UTF-8 编码，
%% 于是 `<<"系统管理员1">>` 落库成 `<<"ç³»ç»Ÿç®¡ç†å‘˜1">>`（双重编码乱码）。
%% binary 入参必须直接交给 string 模块按 UTF-8 解释。
%%
%% 非法 UTF-8 的 binary 原样返回：既不二次编码，也不抛异常（历史脏数据可能
%% 来自 GBK 等编码，替换字面值比让请求 500 更安全）。list 入参按码点处理。
-spec normalize_binary(term()) -> binary().
normalize_binary(Value) when is_binary(Value) ->
    try string:trim(Value) of
        Trimmed when is_binary(Trimmed) -> Trimmed;
        _ -> Value
    catch
        _:_ -> Value
    end;
normalize_binary(Value) when is_list(Value) ->
    try unicode:characters_to_binary(checked_chardata(Value)) of
        Bin when is_binary(Bin) -> normalize_binary(Bin);
        _ -> <<>>
    catch
        _:_ -> <<>>
    end;
normalize_binary(Value) when is_integer(Value) ->
    integer_to_binary(Value);
normalize_binary(_) ->
    <<>>.

%% Accept Unicode chardata without handing an arbitrary term list to unicode.
-spec checked_chardata(term()) -> unicode:chardata().
checked_chardata(Bin) when is_binary(Bin) ->
    Bin;
checked_chardata(List) ->
    checked_charlist(List).

-spec checked_charlist(term()) -> unicode:charlist().
checked_charlist(Bin) when is_binary(Bin) ->
    [Bin];
checked_charlist([]) ->
    [];
checked_charlist([Char | Rest]) when is_integer(Char), Char >= 0, Char =< 16#10FFFF ->
    [Char | checked_charlist(Rest)];
checked_charlist([Head | Rest]) ->
    [checked_chardata(Head) | checked_charlist(Rest)];
checked_charlist(_) ->
    error(badarg).

%% @doc ASCII lowercase for binary tokens (replacement for cowboy_bstr:to_lower/1,
%% removed in Cowboy 2.22). Keeps non-ASCII bytes untouched, matching the old
%% Cowboy helper's byte-wise behavior used by protocol type comparisons.
-spec to_lower(binary()) -> binary().
to_lower(Bin) when is_binary(Bin) ->
    <<<<(lower_byte(C))>> || <<C>> <= Bin>>.

lower_byte(C) when C >= $A, C =< $Z -> C + 32;
lower_byte(C) -> C.
