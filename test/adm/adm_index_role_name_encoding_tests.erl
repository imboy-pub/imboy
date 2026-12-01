-module(adm_index_role_name_encoding_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc
%%% ADM-NICKNAME-MOJIBAKE-001 回归：config 里的中文角色名经 role_acl/1
%%% 读出时必须保持 UTF-8 原样，不能被 normalize_binary 二次编码。
%%%
%%% 乱码机理：旧实现把 binary 交给 ec_cnv:to_list/1（= binary_to_list/1），
%%% 再 characters_to_binary/1 按码点重编码 → 中文变成 "ç..." 开头的乱码。
%%% 写入侧 adm_role_handler 的 normalize_binary 是对的，所以脏值只出现在
%%% 读取侧；本套件锁死读取侧。
%%%===================================================================

role_name_from_config_keeps_utf8_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun
                    (<<"adm_role_names">>, _Default) ->
                        #{<<"7">> => <<"运营"/utf8>>};
                    (_Key, Default) ->
                        Default
                end}
            ]}
        ],
        fun() ->
            {Name, _Perms, _Paths} = adm_index_handler:role_acl(7),
            ?assertEqual(<<"运营"/utf8>>, Name)
        end
    ).

%% list 形态的 config 值（历史上 config 可能以 charlist 存储）同样不能乱码
role_name_from_config_charlist_value_test_() ->
    ?WITH_MECKS(
        [
            {config_ds, [
                {'get', 2, fun
                    (<<"adm_role_names">>, _Default) ->
                        #{7 => [36816, 33829]};
                    (_Key, Default) ->
                        Default
                end}
            ]}
        ],
        fun() ->
            {Name, _Perms, _Paths} = adm_index_handler:role_acl(7),
            ?assertEqual(<<"运营"/utf8>>, Name)
        end
    ).
