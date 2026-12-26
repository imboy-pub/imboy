-module(elib_str_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% elib_str 模块的 EUnit 测试
%%%
%%% 目标：验证字符串工具功能
%%% 覆盖：startswith, endswith, replace, replace_single_quote, trunc
%%% 注意：只测试源文件中实际存在的函数
%%%===================================================================

%% ===================================================================
%% startswith/2 测试
%% ===================================================================

%% @doc 测试二进制前缀匹配 - 匹配成功
startswith_binary_match_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:startswith(<<"abc">>, <<"abcdef">>),
        ?assertEqual(true, Result)
    end).

%% @doc 测试二进制前缀匹配 - 不匹配
startswith_binary_no_match_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:startswith(<<"xyz">>, <<"abcdef">>),
        ?assertEqual(false, Result)
    end).

%% @doc 测试字符串前缀匹配
startswith_string_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:startswith("abc", "abcdef"),
        ?assertEqual(true, Result)
    end).

%% @doc 测试空前缀
startswith_empty_prefix_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:startswith(<<>>, <<"anything">>),
        ?assertEqual(true, Result)
    end).

%% ===================================================================
%% endswith/2 测试
%% ===================================================================

%% @doc 测试二进制后缀匹配 - 匹配成功
endswith_binary_match_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:endswith(<<"ing">>, <<"This is the end of the binary">>),
        ?assertEqual(false, Result)
    end).

%% @doc 测试二进制后缀匹配 - 实际匹配
endswith_binary_actual_match_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:endswith(<<"binary">>, <<"This is the end of the binary">>),
        ?assertEqual(true, Result)
    end).

%% @doc 测试字符串后缀匹配
endswith_string_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:endswith("string", "This is the end of the string"),
        ?assertEqual(true, Result)
    end).

%% @doc 测试空后缀
endswith_empty_suffix_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:endswith(<<>>, <<"anything">>),
        ?assertEqual(true, Result)
    end).

%% @doc 测试后缀比输入长
endswith_suffix_longer_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:endswith(<<"long suffix">>, <<"short">>),
        ?assertEqual(false, Result)
    end).

%% ===================================================================
%% replace/3 测试
%% ===================================================================

%% @doc 测试正则替换 - 基本替换
replace_basic_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:replace(<<"Hello, old world!">>, <<"old">>, <<"new">>),
        ?assertEqual(<<"Hello, new world!">>, Result)
    end).

%% @doc 测试正则替换 - 全局替换
replace_global_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:replace(<<"a.b.c">>, <<"\\.">>, <<"/">>),
        ?assertEqual(<<"a/b/c">>, Result)
    end).

%% @doc 测试替换 - 不匹配
replace_no_match_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:replace(<<"Hello world">>, <<"xyz">>, <<"new">>),
        ?assertEqual(<<"Hello world">>, Result)
    end).

%% ===================================================================
%% replace_single_quote/1 测试
%% ===================================================================

%% @doc 测试替换单引号
replace_single_quote_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:replace_single_quote(<<"hello D'l">>),
        ?assertEqual(<<"hello D\\'l">>, Result)
    end).

%% @doc 测试多个单引号
replace_multiple_quotes_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:replace_single_quote(<<"'hello' 'world'">>),
        ?assertEqual(<<"\\'hello\\' \\'world\\'">>, Result)
    end).

%% @doc 测试无单引号
replace_no_quote_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:replace_single_quote(<<"hello world">>),
        ?assertEqual(<<"hello world">>, Result)
    end).

%% ===================================================================
%% trunc/2 测试
%% ===================================================================

%% @doc 测试截断 - 需要截断
trunc_binary_need_trunc_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc(<<"12345678">>, 7),
        ?assertEqual(<<"1234...">>, Result)
    end).

%% @doc 测试截断 - 不需要截断
trunc_binary_no_trunc_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc(<<"123">>, 7),
        ?assertEqual(<<"123">>, Result)
    end).

%% @doc 测试截断 - 只保留后缀
trunc_only_suffix_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc(<<"12345678">>, 3),
        ?assertEqual(<<"123">>, Result)
    end).

%% @doc 测试字符串截断
trunc_string_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc("12345678", 7),
        ?assertEqual("1234...", Result)
    end).

%% ===================================================================
%% trunc/3 测试
%% ===================================================================

%% @doc 测试自定义后缀截断
trunc_custom_suffix_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc(<<"12345678">>, 7, <<"**">>),
        ?assertEqual(<<"12345**">>, Result)
    end).

%% @doc 测试自定义后缀 - 二进制版本
trunc_custom_binary_suffix_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc(<<"12345678">>, 7, <<"---">>),
        ?assertEqual(<<"1234---">>, Result)
    end).

%% @doc 测试自定义后缀 - 字符串版本
trunc_custom_string_suffix_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc("12345678", 7, "**"),
        ?assertEqual("12345**", Result)
    end).

%% @doc 测试后缀超过最大长度
trunc_suffix_exceeds_max_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc(<<"12345678">>, 3, <<"---LONG---">>),
        ?assertEqual(<<"123">>, Result)
    end).

%% ===================================================================
%% 边界条件测试
%% ===================================================================

%% @doc 测试空字符串前缀匹配
startswith_empty_string_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:startswith(<<"">>, <<"anything">>),
        ?assertEqual(true, Result)
    end).

%% @doc 测试相同字符串前缀匹配
startswith_same_string_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:startswith(<<"same">>, <<"same">>),
        ?assertEqual(true, Result)
    end).

%% @doc 测试超长前缀
startswith_very_long_prefix_test_() ->
    ?TEST_SIMPLE(fun() ->
        LongPrefix = binary:copy(<<"a">>, 10000),
        ShortString = <<"short">>,
        ?assertError(badarg, elib_str:startswith(LongPrefix, ShortString))
    end).

%% @doc 测试空字符串后缀匹配
endswith_empty_string_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:endswith(<<"">>, <<"anything">>),
        ?assertEqual(true, Result)
    end).

%% @doc 测试相同字符串后缀匹配
endswith_same_string_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:endswith(<<"same">>, <<"same">>),
        ?assertEqual(true, Result)
    end).

%% @doc 测试替换特殊正则字符
replace_special_regex_chars_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:replace(<<"a.b.c">>, <<"\\.">>, <<"/">>),
        ?assertEqual(<<"a/b/c">>, Result)
    end).

%% @doc 测试替换空模式
replace_empty_pattern_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:replace(<<"abc">>, <<>>, <<"x">>),
        % 空模式应该在每个位置插入替换文本
        ?assertNotEqual(<<"abc">>, Result)
    end).

%% @doc 测试截断最大长度为0
trunc_zero_max_length_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc(<<"anything">>, 0),
        ?assertEqual(<<>>, Result)
    end).

%% @doc 测试截断空字符串
trunc_empty_string_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = elib_str:trunc(<<>>, 10),
        ?assertEqual(<<>>, Result)
    end).

%% ===================================================================
%% normalize_binary/1 测试（ADM-NICKNAME-MOJIBAKE-001）
%% ===================================================================

%% UTF-8 中文必须原样返回：旧实现会二次编码成 <<"ç³»ç»Ÿ...">>
normalize_binary_keeps_utf8_chinese_test_() ->
    ?TEST_SIMPLE(fun() ->
        Input = <<"系统管理员1"/utf8>>,
        ?assertEqual(Input, elib_str:normalize_binary(Input))
    end).

%% 首尾空白按 UTF-8 语义裁剪，中文字节不能被当码点重编码
normalize_binary_trims_utf8_padding_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            <<"运营新号"/utf8>>,
            elib_str:normalize_binary(<<"  运营新号  "/utf8>>)
        )
    end).

normalize_binary_ascii_trim_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(<<"admin1">>, elib_str:normalize_binary(<<"  admin1  ">>))
    end).

%% list 入参按码点处理（真实 charlist，不是 UTF-8 字节列表）
normalize_binary_charlist_test_() ->
    ?TEST_SIMPLE(fun() ->
        Chars = [31995, 32479, 31649, 29702, 21592, $1],
        ?assertEqual(
            unicode:characters_to_binary(Chars),
            elib_str:normalize_binary(Chars)
        )
    end).

normalize_binary_nested_chardata_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(
            <<"你好"/utf8>>, elib_str:normalize_binary([32, [<<"你"/utf8>>, $好], 32])
        ),
        ?assertEqual(
            <<"　你好"/utf8>>, elib_str:normalize_binary([16#3000, [<<"你"/utf8>>, $好], 32])
        ),
        ?assertEqual(<<>>, elib_str:normalize_binary([<<"ok">>, invalid_codepoint])),
        ?assertEqual(<<>>, elib_str:normalize_binary([<<"ok">>, <<255>>]))
    end).

normalize_binary_integer_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(<<"42">>, elib_str:normalize_binary(42))
    end).

normalize_binary_other_terms_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(<<>>, elib_str:normalize_binary(undefined)),
        ?assertEqual(<<>>, elib_str:normalize_binary(#{})),
        ?assertEqual(<<>>, elib_str:normalize_binary(atom_value))
    end).

%% 非法 UTF-8 原样返回：不二次编码、不抛异常（历史 GBK 等脏值兜底）
normalize_binary_invalid_utf8_passthrough_test_() ->
    ?TEST_SIMPLE(fun() ->
        Invalid = <<255, 254, 65>>,
        ?assertEqual(Invalid, elib_str:normalize_binary(Invalid))
    end).

%% 幂等：重复编辑/重复保存不得叠加编码（ADM-NICKNAME-MOJIBAKE-001）
normalize_binary_idempotent_test_() ->
    ?TEST_SIMPLE(fun() ->
        Once = elib_str:normalize_binary(<<"  系统管理员1  "/utf8>>),
        Twice = elib_str:normalize_binary(Once),
        Thrice = elib_str:normalize_binary(Twice),
        ?assertEqual(<<"系统管理员1"/utf8>>, Once),
        ?assertEqual(Once, Twice),
        ?assertEqual(Once, Thrice)
    end).

%% 显式钉住「不得等于旧实现产物」：旧实现把 UTF-8 字节当码点再编码一次
normalize_binary_not_double_encoded_test_() ->
    ?TEST_SIMPLE(fun() ->
        Input = <<"系统管理员1"/utf8>>,
        DoubleEncoded = unicode:characters_to_binary(binary_to_list(Input)),
        ?assertNotEqual(DoubleEncoded, elib_str:normalize_binary(Input))
    end).

%% Cowboy 2.22 removed cowboy_bstr:to_lower/1; keep exact ASCII byte-wise semantics.
to_lower_ascii_and_bytes_test_() ->
    ?TEST_SIMPLE(fun() ->
        ?assertEqual(<<"client_ack">>, elib_str:to_lower(<<"CLIENT_ACK">>)),
        ?assertEqual(<<"c2g">>, elib_str:to_lower(<<"C2G">>)),
        ?assertEqual(<<>>, elib_str:to_lower(<<>>)),
        Utf8 = <<"系统ABC"/utf8>>,
        ?assertEqual(<<"系统abc"/utf8>>, elib_str:to_lower(Utf8)),
        %% non-ASCII bytes stay untouched (byte-wise, not unicode case folding)
        ?assertEqual(<<255, 254, $a>>, elib_str:to_lower(<<255, 254, $A>>))
    end).
