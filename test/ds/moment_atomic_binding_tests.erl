-module(moment_atomic_binding_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

binding_failure_aborts_post_test_() ->
    binding_case({error, write_failed}, {error, write_failed}, 0).

missing_or_foreign_media_aborts_post_test_() ->
    binding_case({ok, 1}, {error, invalid_media_attachment}, 0).

all_media_bind_on_same_connection_before_timeline_test_() ->
    binding_case({ok, 2}, {ok, 555}, 1).

reference_tombstone_aborts_post_test_() ->
    binding_case(
        {error, tombstone},
        {ok, 2},
        {error, {reference_bind, <<"cover">>, tombstone}},
        0
    ).

binding_case(BindResult, Expected, Writes) ->
    binding_case(ok, BindResult, Expected, Writes).

binding_case(LockResult, BindResult, Expected, Writes) ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'query', 3, fun(owned_conn, <<"SELECT pg_advisory_xact_lock", _/binary>>, [Key]) ->
                    ?assert(lists:member(Key, [<<"cover">>, <<"image">>])),
                    case LockResult of
                        ok ->
                            {ok, [#{<<"lifecycle_state">> => <<"live">>}]};
                        {error, tombstone} ->
                            {ok, [#{<<"lifecycle_state">> => <<"delete_intent">>}]}
                    end
                end},
                {'after_commit', 3, fun(owned_conn, {moment_acl, 555}, _Action) -> ok end},
                {'with_tx', 1, fun(F) ->
                    try
                        F(owned_conn)
                    catch
                        throw:{abort_tx, R} -> {error, R}
                    end
                end},
                {'execute', 3, fun(owned_conn, Sql, [_Id, _Now, Keys, 1001]) ->
                    ?assertEqual([<<"cover">>, <<"image">>], Keys),
                    ?assertNotEqual(nomatch, binary:match(Sql, <<"creator_user_id = $4">>)),
                    BindResult
                end}
            ]},
            {elib_pg_sql, [{'public_tablename', 1, fun(_) -> <<"public.attachment">> end}]},
            {moment_post_repo, [{'add', 2, fun(owned_conn, _) -> {ok, 555} end}]},
            {moment_post_acl_repo, [
                {'replace_for_post', 4, fun(owned_conn, 555, [], []) -> ok end}
            ]},
            {moment_timeline_repo, [
                {'upsert_batch', 5, fun(owned_conn, [1001], 555, 1001, _) -> {ok, 1} end}
            ]},
            {msg_s2c_ds, [
                {send_tx, 6, fun(
                    owned_conn,
                    0,
                    [{1001, #{<<"visibility_witness">> := <<"self">>}}],
                    <<"moment_new">>,
                    #{<<"moment_id">> := 555},
                    <<"moment_new:555">>
                ) ->
                    ok
                end}
            ]},
            {friend_ds, [{'list_by_uid', 1, fun(1001) -> [] end}]},
            {user_denylist_repo, [{'in_denylist', 2, fun(_, _) -> 0 end}]}
        ],
        fun() ->
            Media = [
                #{<<"url">> => <<"image">>, <<"cover_url">> => <<"cover">>},
                #{<<"url">> => <<"image">>}
            ],
            ?assertEqual(
                Expected, moment_ds:create_post(1001, #{content => <<"post">>, media => Media})
            ),
            ExpectedLocks =
                case LockResult of
                    ok -> 2;
                    _ -> 1
                end,
            %% 同族：app-booted VM 后台 worker 污染全局计数——钉下界
            ?assert(meck:num_calls(elib_pg, query, '_') >= ExpectedLocks),
            ?assertEqual(
                1,
                meck:num_calls(
                    elib_pg,
                    query,
                    [owned_conn, '_', [<<"cover">>]]
                )
            ),
            ?assertEqual(
                ExpectedLocks - 1,
                meck:num_calls(
                    elib_pg,
                    query,
                    [owned_conn, '_', [<<"image">>]]
                )
            ),
            ?assertEqual(
                case LockResult of
                    ok -> 1;
                    _ -> 0
                end,
                meck:num_calls(elib_pg, execute, '_')
            ),
            ?assertEqual(Writes, meck:num_calls(moment_post_acl_repo, replace_for_post, '_')),
            ?assertEqual(Writes, meck:num_calls(moment_timeline_repo, upsert_batch, '_')),
            ?assertEqual(
                Writes,
                meck:num_calls(
                    msg_s2c_ds,
                    send_tx,
                    [owned_conn, 0, '_', <<"moment_new">>, '_', <<"moment_new:555">>]
                )
            )
        end
    ).

mention_staging_failure_aborts_creation_test_() ->
    ?WITH_MECKS(
        [
            {elib_pg, [
                {'with_tx', 1, fun(F) ->
                    try
                        F(owned_conn)
                    catch
                        throw:{abort_tx, Reason} -> {error, Reason}
                    end
                end}
            ]},
            {moment_post_repo, [{'add', 2, fun(owned_conn, _) -> {ok, 555} end}]},
            {moment_post_acl_repo, [
                {'replace_for_post', 4, fun(owned_conn, 555, [], []) -> ok end}
            ]},
            {moment_timeline_repo, [
                {'upsert_batch', 5, fun(owned_conn, [1001], 555, 1001, _) -> {ok, 1} end}
            ]},
            {friend_ds, [
                {'list_by_uid', 1, fun(1001) -> [] end},
                {'is_friend', 2, fun(1001, User) -> User =:= 2002 end}
            ]},
            {user_denylist_repo, [{'in_denylist', 2, fun(_, _) -> 0 end}]},
            {moment_notice_revision, [
                {certify_tx, 5, fun(owned_conn, 555, 1001, 2002, 1) ->
                    {ok, <<"friend:0">>}
                end}
            ]},
            {msg_s2c_ds, [
                {'send_tx', 6, fun(owned_conn, 0, Recipients, Action, Payload, Effect) ->
                    ?assertEqual([2002], Recipients),
                    ?assertEqual(<<"moment_at">>, Action),
                    ?assertEqual(
                        #{
                            <<"moment_id">> => 555,
                            <<"author_uid">> => 1001,
                            <<"visibility_witness">> => <<"friend:0">>
                        },
                        Payload
                    ),
                    ?assertEqual(<<"moment-at:555">>, Effect),
                    {error, mention_stage_failed}
                end}
            ]}
        ],
        fun() ->
            Data = #{content => <<"post">>, at_uids => [1001, 2002, 2003]},
            ?assertEqual({error, mention_stage_failed}, moment_ds:create_post(1001, Data))
        end
    ).

comment_notice_is_staged_in_source_transaction_test() ->
    pure_mock_fixture:run(fun() ->
        pure_mock_fixture:with_mocks(
            [
                {elib_pg, [
                    {with_tx, 1, fun(F) ->
                        try
                            F(owned_conn)
                        catch
                            throw:{abort_tx, Reason} -> {error, Reason}
                        end
                    end}
                ]},
                {moment_post_repo, [
                    {find_by_id, 1, fun(555) ->
                        #{
                            <<"id">> => 555,
                            <<"author_uid">> => 1001,
                            <<"visibility">> => 0,
                            <<"allow_comment">> => true,
                            <<"status">> => 1
                        }
                    end},
                    {increment_comment_count, 3, fun(owned_conn, 555, 1) -> {ok, 1} end}
                ]},
                {user_denylist_repo, [{in_denylist, 2, fun(_, _) -> 0 end}]},
                {moment_comment_repo, [{add, 2, fun(owned_conn, _) -> {ok, 444} end}]},
                {msg_s2c_ds, [
                    {send_tx, 6, fun(owned_conn, 0, [1001], <<"moment_comment">>, Payload, Source) ->
                        ?assertEqual(
                            #{
                                <<"moment_id">> => 555,
                                <<"comment_id">> => 444,
                                <<"from_uid">> => 2002,
                                <<"author_uid">> => 1001
                            },
                            Payload
                        ),
                        ?assertEqual(<<"moment-comment:444">>, Source),
                        {error, comment_notice_stage_failed}
                    end}
                ]}
            ],
            fun() ->
                ?assertEqual(
                    {error, comment_notice_stage_failed},
                    moment_ds:add_comment(2002, 555, <<"text">>, 0)
                ),
                ?assertEqual({ok, 444}, moment_ds:add_comment(1001, 555, <<"self">>, 0)),
                meck:expect(moment_post_repo, increment_comment_count, fun(_, _, _) -> {ok, 0} end),
                ?assertEqual(
                    {error, not_found}, moment_ds:add_comment(2002, 555, <<"racing delete">>, 0)
                ),
                ?assertEqual(1, meck:num_calls(msg_s2c_ds, send_tx, 6))
            end
        )
    end).
