%%% @doc talk_record_grant_logic:parse_grants/1 纯函数解析回归测试（无需 DB）。
%%%
%%% 回归根因：valid_uid/1 放行十进制二进制 UID 字符串（兼容客户端字符串 ID），
%%% 但历史实现把原始二进制写回 grantee_user_id，导致下游目录 SQL int8 参数收到
%%% 二进制而 epgsql integer_overflow（PUT /grants 500），并因严格 =:= 比较让
%%% 字符串形式的 owner UID 绕过 owner_row_check、字符串/整数混传绕过重复检查。
-module(talk_record_grant_parse_pure_tests).

-include_lib("eunit/include/eunit.hrl").

-define(UID_INT, 130903041781270528).
-define(UID_BIN, <<"130903041781270528">>).

string_grantee_uid_normalized_to_integer_test() ->
    Body = #{
        <<"grants">> => [
            #{
                <<"grantee_user_id">> => ?UID_BIN,
                <<"role">> => <<"viewer">>,
                <<"allow_export">> => false
            }
        ]
    },
    ?assertEqual(
        {ok, [
            #{
                grantee_user_id => ?UID_INT,
                role => <<"viewer">>,
                allow_export => false,
                expires_at => null
            }
        ]},
        talk_record_grant_logic:parse_grants(Body)
    ).

integer_grantee_uid_keeps_integer_test() ->
    Body = #{
        <<"grants">> => [
            #{
                <<"grantee_user_id">> => ?UID_INT,
                <<"role">> => <<"editor">>,
                <<"allow_export">> => true
            }
        ]
    },
    ?assertEqual(
        {ok, [
            #{
                grantee_user_id => ?UID_INT,
                role => <<"editor">>,
                allow_export => true,
                expires_at => null
            }
        ]},
        talk_record_grant_logic:parse_grants(Body)
    ).

mixed_int_and_string_duplicate_rejected_test() ->
    lists:foreach(
        fun(Entries) ->
            ?assertEqual(
                {error, grant_duplicate},
                talk_record_grant_logic:parse_grants(#{<<"grants">> => Entries})
            )
        end,
        [
            [
                #{<<"grantee_user_id">> => ?UID_INT, <<"role">> => <<"viewer">>},
                #{<<"grantee_user_id">> => ?UID_BIN, <<"role">> => <<"viewer">>}
            ],
            [
                #{<<"grantee_user_id">> => ?UID_BIN, <<"role">> => <<"viewer">>},
                #{<<"grantee_user_id">> => ?UID_INT, <<"role">> => <<"editor">>}
            ]
        ]
    ).

invalid_string_uids_rejected_test() ->
    lists:foreach(
        fun(Bad) ->
            ?assertEqual(
                {error, invalid_grantee_user_id},
                talk_record_grant_logic:parse_grants(#{
                    <<"grants">> => [
                        #{<<"grantee_user_id">> => Bad, <<"role">> => <<"viewer">>}
                    ]
                })
            )
        end,
        [<<"0">>, <<"-5">>, <<"abc">>, <<>>, 0, -1]
    ).
