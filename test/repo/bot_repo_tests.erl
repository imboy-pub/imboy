-module(bot_repo_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%% ===================================================================
%% create
%% ===================================================================

create_inserts_bot_record_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, Params) ->
                    ?assert(is_binary(Sql)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"INSERT INTO">>)),
                    ?assertEqual(
                        1, proplists:get_value(1, lists:zip(lists:seq(1, length(Params)), Params))
                    ),
                    {ok, [#{<<"user_id">> => 1}]}
                end}
            ]}
        ],
        fun() ->
            {ok, Rows} = bot_repo:create(#{
                user_id => 1,
                name => <<"TestBot">>,
                username => <<"testbot">>,
                owner_uid => 100
            }),
            ?assertEqual(1, length(Rows))
        end
    ).

%% 退役的明文 token 列必须写 NULL：列上仍有 UNIQUE（bot_api_token_key），
%% 写常量 '' 时同一库的第二个 Bot 必然 23505。
create_writes_null_into_retired_plaintext_token_column_test_() ->
    %% 夹具在 instantiator 进程里生成，收件进程只能在 mock 被调用时取。
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, _Params) ->
                    self() ! {create_sql, Sql},
                    {ok, [#{<<"user_id">> => 1}]}
                end}
            ]}
        ],
        fun() ->
            {ok, _} =
                bot_repo:create(#{
                    user_id => 1,
                    name => <<"TestBot">>,
                    username => <<"testbot">>,
                    owner_uid => 100,
                    api_token_digest => <<"digest">>,
                    api_token_prefix => <<"prefix">>,
                    verify_token_enc => <<"enc">>
                }),
            receive
                {create_sql, Sql} ->
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"$7,NULL,'',$8,$9,$10,true">>)),
                    ?assertEqual(nomatch, binary:match(Sql, <<"$7,'','',$8">>))
            after 1000 ->
                error(create_sql_not_captured)
            end
        end
    ).

%% ===================================================================
%% find
%% ===================================================================

find_returns_bot_by_user_id_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, [1]) ->
                    ?assert(is_binary(Sql)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"WHERE user_id = $1">>)),
                    {ok, [#{<<"user_id">> => 1, <<"name">> => <<"TestBot">>}]}
                end}
            ]}
        ],
        fun() ->
            {ok, Bot} = bot_repo:find(1),
            ?assertEqual(<<"TestBot">>, maps:get(<<"name">>, Bot))
        end
    ).

find_returns_notfound_on_empty_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(_Sql, [999]) -> {ok, []} end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, notfound}, bot_repo:find(999))
        end
    ).

%% ===================================================================
%% find_by_username
%% ===================================================================

find_by_username_returns_bot_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, [<<"testbot">>]) ->
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"WHERE username = $1">>)),
                    {ok, [#{<<"user_id">> => 1, <<"username">> => <<"testbot">>}]}
                end}
            ]}
        ],
        fun() ->
            {ok, Bot} = bot_repo:find_by_username(<<"testbot">>),
            ?assertEqual(<<"testbot">>, maps:get(<<"username">>, Bot))
        end
    ).

find_by_username_returns_notfound_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(_Sql, [<<"nonexistent">>]) -> {ok, []} end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, notfound}, bot_repo:find_by_username(<<"nonexistent">>))
        end
    ).

%% ===================================================================
%% find_by_token
%% ===================================================================

find_by_token_returns_bot_test_() ->
    Token = <<"tok123">>,
    ExpectedDigest = binary:encode_hex(crypto:hash(sha256, Token), lowercase),
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, [ActualDigest]) ->
                    ?assertEqual(ExpectedDigest, ActualDigest),
                    ?assertNotEqual(
                        nomatch,
                        binary:match(Sql, <<"WHERE api_token_digest = $1">>)
                    ),
                    {ok, [#{<<"user_id">> => 1, <<"status">> => 1}]}
                end}
            ]}
        ],
        fun() ->
            {ok, Bot} = bot_repo:find_by_token(Token),
            ?assertEqual(1, maps:get(<<"user_id">>, Bot))
        end
    ).

find_by_token_returns_notfound_test_() ->
    Token = <<"bad">>,
    ExpectedDigest = binary:encode_hex(crypto:hash(sha256, Token), lowercase),
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, [ActualDigest]) ->
                    ?assertEqual(ExpectedDigest, ActualDigest),
                    ?assertNotEqual(
                        nomatch,
                        binary:match(Sql, <<"WHERE api_token_digest = $1">>)
                    ),
                    {ok, []}
                end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, notfound}, bot_repo:find_by_token(Token))
        end
    ).

%% ===================================================================
%% update
%% ===================================================================

update_partial_update_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, Params) ->
                    ?assert(is_binary(Sql)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"UPDATE">>)),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"SET">>)),
                    ?assertEqual(<<"NewName">>, hd(Params)),
                    {ok, [#{<<"user_id">> => 1}]}
                end}
            ]}
        ],
        fun() ->
            ?assertMatch({ok, _}, bot_repo:update(1, #{name => <<"NewName">>}))
        end
    ).

update_with_empty_data_returns_ok_test_() ->
    ?WITH_MECKS([], fun() ->
        ?assertMatch({ok, []}, bot_repo:update(1, #{}))
    end).

%% ===================================================================
%% set_status
%% ===================================================================

set_status_rotates_the_bot_fence_under_row_lock_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'with_tx', 1, fun(Run) -> Run(self()) end}
            ]},
            {epgsql, [
                {'equery', 3, fun
                    (Conn, <<"SELECT", _/binary>> = Sql, [Uid]) when Conn =:= self() ->
                        ?assertNotEqual(nomatch, binary:match(Sql, <<"FOR UPDATE">>)),
                        put(bot_status_test_stage, {locked, Uid}),
                        {ok, [], [{Uid}]};
                    (Conn, <<"UPDATE", _/binary>>, [Uid, 0, _]) when Conn =:= self() ->
                        ?assertEqual({rotated, Uid}, get(bot_status_test_stage)),
                        {ok, 1}
                end}
            ]},
            {msg_journal_bot_lease, [
                {'rotate_device', 2, fun
                    (1, _) ->
                        ?assertEqual({locked, 1}, get(bot_status_test_stage)),
                        put(bot_status_test_stage, {rotated, 1}),
                        ok;
                    (2, _) ->
                        ?assertEqual({locked, 2}, get(bot_status_test_stage)),
                        {error, unavailable}
                end}
            ]}
        ],
        fun() ->
            try
                ?assertEqual({ok, 1}, bot_repo:set_status(1, 0)),
                ?assertEqual({error, unavailable}, bot_repo:set_status(2, 0)),
                ?assertEqual({locked, 2}, get(bot_status_test_stage))
            after
                erase(bot_status_test_stage)
            end
        end
    ).

%% ===================================================================
%% page
%% ===================================================================

page_returns_paginated_results_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun
                    (<<"bot">>) -> <<"public.bot">>;
                    (<<"user">>) -> <<"public.user">>
                end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, _Params) ->
                    case binary:match(Sql, <<"count(*)">>) of
                        nomatch ->
                            {ok, [#{<<"user_id">> => 1, <<"name">> => <<"TestBot">>}]};
                        _ ->
                            {ok, [#{<<"total">> => 1}]}
                    end
                end}
            ]}
        ],
        fun() ->
            {ok, Result} = bot_repo:page(1, 20),
            ?assertEqual(1, maps:get(total, Result))
        end
    ).

page_returns_empty_on_zero_count_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun
                    (<<"bot">>) -> <<"public.bot">>;
                    (<<"user">>) -> <<"public.user">>
                end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, _Params) ->
                    case binary:match(Sql, <<"count(*)">>) of
                        nomatch -> {ok, []};
                        _ -> {ok, [#{<<"total">> => 0}]}
                    end
                end}
            ]}
        ],
        fun() ->
            {ok, Result} = bot_repo:page(1, 20),
            ?assertEqual(0, maps:get(total, Result)),
            ?assertEqual([], maps:get(list, Result))
        end
    ).

%% ===================================================================
%% page_by_owner
%% ===================================================================

page_by_owner_returns_owner_bots_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun
                    (<<"bot">>) -> <<"public.bot">>;
                    (<<"user">>) -> <<"public.user">>
                end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, Params) ->
                    case binary:match(Sql, <<"count(*)">>) of
                        nomatch ->
                            ?assertEqual([100], Params),
                            {ok, [#{<<"user_id">> => 1}]};
                        _ ->
                            ?assertEqual([100], Params),
                            {ok, [#{<<"total">> => 1}]}
                    end
                end}
            ]}
        ],
        fun() ->
            {ok, Result} = bot_repo:page_by_owner(1, 20, 100),
            ?assertEqual(1, maps:get(total, Result))
        end
    ).

%% ===================================================================
%% search
%% ===================================================================

search_returns_matching_bots_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun
                    (<<"bot">>) -> <<"public.bot">>;
                    (<<"user">>) -> <<"public.user">>
                end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, [Like]) ->
                    case binary:match(Sql, <<"count(*)">>) of
                        nomatch ->
                            ?assertNotEqual(nomatch, binary:match(Like, <<"test">>)),
                            {ok, [#{<<"user_id">> => 1}]};
                        _ ->
                            {ok, [#{<<"total">> => 1}]}
                    end
                end}
            ]}
        ],
        fun() ->
            {ok, Result} = bot_repo:search(<<"test">>, 1, 20),
            ?assertEqual(1, maps:get(total, Result))
        end
    ).

search_returns_empty_on_no_matches_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg_sql, [
                {'public_tablename', 1, fun
                    (<<"bot">>) -> <<"public.bot">>;
                    (<<"user">>) -> <<"public.user">>
                end}
            ]},
            {elib_pg, [
                {'query', 2, fun(Sql, _Params) ->
                    case binary:match(Sql, <<"count(*)">>) of
                        nomatch -> {ok, []};
                        _ -> {ok, [#{<<"total">> => 0}]}
                    end
                end}
            ]}
        ],
        fun() ->
            {ok, Result} = bot_repo:search(<<"nonexistent">>, 1, 20),
            ?assertEqual(0, maps:get(total, Result))
        end
    ).

%% ===================================================================
%% verify_token AEAD key rotation
%% ===================================================================

old_key_decrypt_reencrypts_with_current_key_test_() ->
    Plain = <<"verify-secret">>,
    Current = <<"current-postgre-aes-key">>,
    Previous = <<"previous-postgre-aes-key">>,
    CurrentDerived = crypto:hash(sha256, Current),
    PreviousDerived = crypto:hash(sha256, Previous),
    {ok, OldCipher} = elib_cipher:aes_gcm_encrypt(Plain, PreviousDerived),
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 2, fun
                    (postgre_aes_key, _) -> Current;
                    (postgre_aes_key_old, _) -> Previous;
                    (_, Default) -> Default
                end}
            ]},
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(_Sql, [7]) ->
                    {ok, [#{<<"verify_token_enc">> => OldCipher}]}
                end},
                {'execute', 2, fun(Sql, [7, NewCipher]) ->
                    ?assertEqual(nomatch, binary:match(Sql, Previous)),
                    {ok, Decrypted} = elib_cipher:aes_gcm_decrypt(NewCipher, CurrentDerived),
                    ?assertEqual(Plain, Decrypted),
                    {ok, 1}
                end}
            ]}
        ],
        fun() -> ?assertEqual({ok, Plain}, bot_repo:get_verify_token(7)) end
    ).

old_key_fallback_fails_closed_when_reencrypt_write_fails_test_() ->
    Plain = <<"verify-secret">>,
    Current = <<"current-postgre-aes-key">>,
    Previous = <<"previous-postgre-aes-key">>,
    {ok, OldCipher} =
        elib_cipher:aes_gcm_encrypt(Plain, crypto:hash(sha256, Previous)),
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 2, fun
                    (postgre_aes_key, _) -> Current;
                    (postgre_aes_key_old, _) -> Previous;
                    (_, Default) -> Default
                end}
            ]},
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(_Sql, [8]) ->
                    {ok, [#{<<"verify_token_enc">> => OldCipher}]}
                end},
                {'execute', 2, fun(_Sql, [8, _NewCipher]) -> {error, no_connection} end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {error, {reencrypt_failed, no_connection}},
                bot_repo:get_verify_token(8)
            )
        end
    ).

missing_old_key_fails_closed_without_reencrypt_write_test_() ->
    Current = <<"current-postgre-aes-key">>,
    Previous = <<"previous-postgre-aes-key">>,
    {ok, OldCipher} =
        elib_cipher:aes_gcm_encrypt(<<"verify-secret">>, crypto:hash(sha256, Previous)),
    ?WITH_MECKS(
        [
            {config_ds, [
                {'env', 2, fun
                    (postgre_aes_key, _) -> Current;
                    (postgre_aes_key_old, _) -> <<>>;
                    (_, Default) -> Default
                end}
            ]},
            {elib_pg_sql, [
                {'public_tablename', 1, fun(<<"bot">>) -> <<"public.bot">> end}
            ]},
            {elib_pg, [
                {'query', 2, fun(_Sql, [9]) ->
                    {ok, [#{<<"verify_token_enc">> => OldCipher}]}
                end},
                {'execute', 2, fun(_Sql, _Params) -> {error, unexpected_write} end}
            ]}
        ],
        fun() ->
            ?assertEqual({error, authentication_failed}, bot_repo:get_verify_token(9)),
            ?assertEqual(0, meck:num_calls(elib_pg, execute, 2))
        end
    ).
