-module(moment_notice_revision_tests).
-include_lib("eunit/include/eunit.hrl").

-define(BOUND, {ok, <<"fence">>}).

deletion_fence_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> deletion(Actor, Found, Expected, ?BOUND, 1) end))
     || {Actor, Found, Expected} <- [
            {19, true, ok},
            {admin, true, ok},
            {19, false, {abort_tx, no_permission}},
            {admin, false, {abort_tx, not_found}}
        ]
    ] ++
        [
            ?_test(pure_mock_fixture:run(fun() -> deletion(Actor, Found, ok, none, 0) end))
         || {Actor, Found} <- [{19, true}, {admin, true}]
        ].

deletion(Actor, Found, Expected, TenantOpt, ExpectedFenceCalls) ->
    pure_mock_fixture:with_mocks(
        [
            {moment_post_repo, [
                {lock_deletable_tx, 3, fun(tx, 11, SeenActor) when SeenActor =:= Actor ->
                    {ok, Found}
                end},
                {notice_live_tx, 2, fun(tx, 11) -> {ok, false} end}
            ]},
            {journal_revision_guard, [
                {tenant_opt, 0, fun() -> TenantOpt end},
                {prepare_tx, 3, fun(tx, <<"moment-post:11">>, Snapshot) ->
                    {ok, <<0>>} = Snapshot(tx),
                    12
                end}
            ]}
        ],
        fun() ->
            Actual =
                try
                    moment_notice_revision:prepare_delete_tx(tx, 11, Actor)
                catch
                    throw:{abort_tx, _} = Abort -> Abort
                end,
            ?assertEqual(Expected, Actual),
            ?assertEqual(
                case Found of
                    true -> ExpectedFenceCalls;
                    false -> 0
                end,
                meck:num_calls(journal_revision_guard, prepare_tx, 3)
            )
        end
    ).

%% #295 Route A：实例未绑定 journal_lease_tenant 时普通围栏整体跳过——
%% 写路径不再触碰围栏（幂等 ok），friendship_revision 恒 0，可见性复核
%% 直接以 PostgreSQL 快照裁决。企业切片的 fail-closed 契约不在本模块。
unbound_fence_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun unbound_skip_writes/0)),
        ?_test(pure_mock_fixture:run(fun unbound_friend_witness_zero/0)),
        ?_test(pure_mock_fixture:run(fun() -> unbound_visible(ok_facts(), {ok, true}) end)),
        ?_test(pure_mock_fixture:run(fun() -> unbound_visible(denied_facts(), {ok, false}) end)),
        ?_test(
            pure_mock_fixture:run(fun() ->
                unbound_visible(author_gone_facts(), {ok, false})
            end)
        ),
        ?_test(
            pure_mock_fixture:run(fun() ->
                unbound_visible(deleted_facts(), {ok, true})
            end)
        ),
        ?_test(
            pure_mock_fixture:run(fun() ->
                unbound_visible(pg_down_facts(), {error, pg_unavailable})
            end)
        )
    ].

%% 统一的无租户围栏 mock：tenant_opt→none；围栏操作若被调用即返回哨兵错误，
%% 让「围栏必须被跳过」成为断言而不是隐式前提。
unbound_guard_mock() ->
    {journal_revision_guard, [
        {tenant_opt, 0, fun() -> none end},
        {prepare_tx, 3, fun(tx, _, _) -> {error, fence_must_skip_when_unbound} end},
        {prepare_tx, 4, fun(_, _, _, _) -> {error, fence_must_skip_when_unbound} end},
        {read, 2, fun(_, _) -> {error, fence_must_skip_when_unbound} end},
        {read_many, 1, fun(_) -> {error, fence_must_skip_when_unbound} end},
        {read_states, 1, fun(_) -> {error, fence_must_skip_when_unbound} end}
    ]}.

unbound_skip_writes() ->
    pure_mock_fixture:with_mocks(
        [
            unbound_guard_mock(),
            {moment_post_repo, [
                {lock_deletable_tx, 3, fun(tx, 11, _) -> {ok, true} end},
                {author_has_posts_tx, 2, fun(tx, 19) -> {ok, true} end}
            ]}
        ],
        fun() ->
            ?assertEqual(ok, moment_notice_revision:prepare_delete_tx(tx, 11, 19)),
            ?assertEqual(ok, moment_notice_revision:prepare_deny_tx(tx, 19, 27)),
            ?assertEqual(ok, moment_notice_revision:prepare_unfriend_tx(tx, 19, 27)),
            ?assertEqual(ok, moment_notice_revision:prepare_author_delete_tx(tx, 19)),
            ?assertEqual(0, meck:num_calls(journal_revision_guard, prepare_tx, 3)),
            ?assertEqual(0, meck:num_calls(journal_revision_guard, prepare_tx, 4))
        end
    ).

%% friendship_revision/2 未导出：经 certify_tx/5 的好友见证路径验证
%% 无租户时见证退化为 friend:0（revision 0 契约）且不触碰围栏读。
unbound_friend_witness_zero() ->
    pure_mock_fixture:with_mocks(
        [
            unbound_guard_mock(),
            {moment_post_repo, [
                {mention_visible_tx, 4, fun(tx, 11, 19, 27) -> {ok, true} end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                {ok, <<"friend:0">>}, moment_notice_revision:certify_tx(tx, 11, 19, 27, 1)
            ),
            ?assertEqual(0, meck:num_calls(journal_revision_guard, read, 2))
        end
    ).

ok_facts() ->
    #{
        mocks =>
            [
                unbound_guard_mock(),
                {elib_pg, [{with_tx, 1, fun(F) -> F(tx) end}]},
                {moment_post_repo, [
                    {notice_live_tx, 2, fun(tx, 11) -> {ok, true} end},
                    {author_exists_tx, 2, fun(tx, 19) -> {ok, true} end}
                ]},
                {user_denylist_repo, [{pair_denied_tx, 3, fun(tx, _, _) -> {ok, false} end}]}
            ],
        witness => <<"friend:0">>
    }.

denied_facts() ->
    swap_repo_mock(ok_facts(), user_denylist_repo, [
        {pair_denied_tx, 3, fun(tx, _, _) -> {ok, true} end}
    ]).

author_gone_facts() ->
    swap_repo_mock(ok_facts(), moment_post_repo, [
        {notice_live_tx, 2, fun(tx, 11) -> {ok, true} end},
        {author_exists_tx, 2, fun(tx, 19) -> {ok, false} end}
    ]).

deleted_facts() ->
    Facts = swap_repo_mock(ok_facts(), moment_post_repo, [
        {notice_live_tx, 2, fun(tx, 11) -> {ok, false} end},
        {author_exists_tx, 2, fun(tx, 19) -> {ok, true} end}
    ]),
    %% 删除回放须走 timeline_visible 的 deleted 语义（直调 visible/4 默认
    %% mention 模式，self 见证在 mention 下恒 false——真实入口经
    %% msg_journal_s2c_notice:delivery_allowed 进入）。
    Facts#{witness => <<"self">>, viewer => 19, entry => deleted}.

pg_down_facts() ->
    swap_repo_mock(ok_facts(), elib_pg, [
        {with_tx, 1, fun(_) -> {error, pg_unavailable} end}
    ]).

swap_repo_mock(Facts, Module, Expectations) ->
    Replacement = {Module, Expectations},
    Others = [M || M = {N, _} <- maps:get(mocks, Facts), N =/= Module],
    Facts#{mocks => [Replacement | Others]}.

unbound_visible(Facts, Expected) ->
    pure_mock_fixture:with_mocks(
        maps:get(mocks, Facts),
        fun() ->
            Witness = maps:get(witness, Facts),
            Viewer = maps:get(viewer, Facts, 27),
            Actual =
                case maps:get(entry, Facts, mention) of
                    mention ->
                        moment_notice_revision:visible(11, 19, Viewer, Witness);
                    deleted ->
                        msg_journal_s2c_notice:delivery_allowed(
                            <<"moment_deleted">>,
                            #{
                                <<"moment_id">> => 11,
                                <<"author_uid">> => 19,
                                <<"timeline_recipient">> => 19,
                                <<"deleted_by">> => 19,
                                <<"visibility_witness">> => Witness
                            },
                            19
                        )
                end,
            ?assertEqual(Expected, Actual),
            ?assertEqual(0, meck:num_calls(journal_revision_guard, read_many, 1))
        end
    ).

replay_visibility_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> replay(Guard, Expected) end))
     || {Guard, Expected} <- [
            {none, {ok, true}},
            {author_deleted, {ok, false}},
            {post_deleted, {ok, false}},
            {blocked, {ok, false}},
            {pending, {error, revision_guard_pending}},
            {unfriended, {error, pg_unavailable}}
        ]
    ].

replay(Guard, Expected) ->
    pure_mock_fixture:with_mocks(
        [
            {journal_revision_guard, [
                {tenant_opt, 0, fun() -> ?BOUND end},
                {read_many, 1, fun(Facts) ->
                    case Guard of
                        pending ->
                            {error, revision_guard_pending};
                        _ ->
                            {ok,
                                maps:from_list([
                                    {Key, replay_guard(Guard, Key)}
                                 || {Key, _} <- Facts
                                ])}
                    end
                end}
            ]},
            {moment_post_repo, [
                {mention_visible, 3, fun(11, 19, 27) -> {error, pg_unavailable} end}
            ]}
        ],
        fun() ->
            Payload = #{
                <<"moment_id">> => 11,
                <<"author_uid">> => 19,
                <<"visibility_witness">> => <<"friend:0">>
            },
            ?assertEqual(
                Expected, msg_journal_s2c_notice:delivery_allowed(<<"moment_at">>, Payload, 27)
            ),
            ?assertEqual(
                case Guard of
                    unfriended -> 1;
                    _ -> 0
                end,
                meck:num_calls(moment_post_repo, mention_visible, 3)
            )
        end
    ).

replay_guard(author_deleted, <<"moment-author:19">>) -> {resolved, 1, <<0>>};
replay_guard(post_deleted, <<"moment-post:11">>) -> {resolved, 1, <<0>>};
replay_guard(blocked, <<"moment-deny:19:27">>) -> {resolved, 1, <<1>>};
replay_guard(unfriended, <<"moment-friend:19:27">>) -> {resolved, 1, <<>>};
replay_guard(_, _) -> missing.

timeline_replay_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> timeline_case(State, New, Deleted) end))
     || {State, New, Deleted} <- [
            {none, visible, unavailable},
            {post_deleted, hidden, visible},
            {blocked, hidden, hidden},
            {unfriended, hidden, hidden},
            {author_deleted, hidden, hidden},
            {pending, unavailable, unavailable}
        ]
    ].

timeline_case(State, New, Deleted) ->
    pure_mock_fixture:with_mocks(
        [
            {journal_revision_guard, [
                {tenant_opt, 0, fun() -> ?BOUND end},
                {read_many, 1, fun(Facts) ->
                    case State of
                        pending ->
                            {error, revision_guard_pending};
                        _ ->
                            {ok, maps:from_list([{K, timeline_guard(State, K)} || {K, _} <- Facts])}
                    end
                end}
            ]}
        ],
        fun() ->
            Base = #{
                <<"moment_id">> => 11,
                <<"author_uid">> => 19,
                <<"timeline_recipient">> => 27,
                <<"visibility_witness">> => <<"friend:0">>
            },
            Created = <<"moment_new">>,
            Removed = <<"moment_deleted">>,
            ?assert(msg_journal_s2c_notice:uses_wal(Created, Base)),
            ?assert(msg_journal_s2c_notice:uses_wal(Removed, Base)),
            ?assertEqual(New, outcome(Created, Base, 27, <<"author_uid">>, 19)),
            lists:foreach(
                fun(Actor) ->
                    ?assertEqual(
                        Deleted,
                        outcome(
                            Removed,
                            Base#{<<"deleted_by">> => Actor},
                            27,
                            <<"deleted_by">>,
                            Actor
                        )
                    )
                end,
                [0, 19, 88]
            ),
            ?assertMatch({error, _}, msg_journal_s2c_notice:delivery_payload(Removed, Base, 27)),
            ?assertMatch({error, _}, msg_journal_s2c_notice:delivery_payload(Created, Base, 28)),
            ?assertMatch(
                {error, _},
                msg_journal_s2c_notice:delivery_payload(
                    Removed,
                    Base#{<<"deleted_by">> => -1},
                    27
                )
            ),
            case State of
                none ->
                    Self = Base#{
                        <<"visibility_witness">> => <<"self">>, <<"timeline_recipient">> => 19
                    },
                    ?assertEqual(visible, outcome(Created, Self, 19, <<"author_uid">>, 19)),
                    ?assertEqual(
                        {ok, #{
                            <<"moment_id">> => <<"9007199254740993">>, <<"author_uid">> => <<"19">>
                        }},
                        msg_journal_s2c_notice:delivery_payload(
                            Created, Self#{<<"moment_id">> => 9007199254740993}, 19
                        )
                    );
                _ ->
                    ok
            end
        end
    ).

timeline_guard(none, _) -> missing;
timeline_guard(_, <<"moment-post:11">>) -> {resolved, 1, <<0>>};
timeline_guard(Guard, Key) -> replay_guard(Guard, Key).

outcome(Action, Payload, To, Key, Expected) ->
    case msg_journal_s2c_notice:delivery_payload(Action, Payload, To) of
        {ok, false} ->
            hidden;
        {ok, Map} ->
            ?assertEqual(#{<<"moment_id">> => <<"11">>, Key => integer_to_binary(Expected)}, Map),
            visible;
        {error, _} ->
            unavailable
    end.

timeline_deletion_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> deletion_case(Actor, Stage) end))
     || Actor <- [0, 19, 88], Stage <- [ok, {error, staging_failed}]
    ].

deletion_case(Actor, Stage) ->
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {with_tx, 1, fun(F) ->
                    try
                        F(tx)
                    catch
                        throw:{abort_tx, R} -> {error, R}
                    end
                end}
            ]},
            {moment_notice_revision, [
                {prepare_delete_tx, 3, fun(tx, 11, _) -> ok end},
                {certify_tx, 5, fun
                    (tx, 11, 19, 27, 1) -> {ok, <<"friend:0">>};
                    (tx, 11, 19, 28, 1) -> hidden
                end}
            ]},
            {moment_timeline_repo, [
                {deletion_audience_tx, 2, fun(tx, 11) -> {ok, 19, 1, [19, 27, 28]} end},
                {hide_by_post, 2, fun(tx, 11) -> {ok, 3} end}
            ]},
            {moment_post_repo, [
                {soft_delete, 3, fun(tx, 11, 19) -> {ok, 1} end},
                {soft_delete_by_admin, 2, fun(tx, 11) -> {ok, 1} end}
            ]},
            {msg_s2c_ds, [
                {send_tx, 6, fun(
                    tx,
                    0,
                    [{19, _}, {27, _}],
                    <<"moment_deleted">>,
                    #{<<"deleted_by">> := Seen},
                    <<"moment_deleted:11">>
                ) when Seen =:= Actor ->
                    Stage
                end}
            ]}
        ],
        fun() ->
            Result =
                case Actor of
                    0 -> moment_ds:delete_post_by_admin(11);
                    19 -> moment_ds:delete_post(19, 11);
                    88 -> moment_ds:delete_post_by_admin(11, 88)
                end,
            ?assertEqual(Stage, Result),
            ?assertEqual(1, meck:num_calls(msg_s2c_ds, send_tx, 6)),
            ?assertEqual(
                case Stage of
                    ok -> 1;
                    _ -> 0
                end,
                meck:num_calls(moment_timeline_repo, hide_by_post, 2)
            )
        end
    ).

timeline_creation_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> creation_case(Stage) end))
     || Stage <- [ok, {error, staging_failed}]
    ].

creation_case(Stage) ->
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {with_tx, 1, fun(F) ->
                    try
                        F(tx)
                    catch
                        throw:{abort_tx, R} -> {error, R}
                    end
                end},
                {after_commit, 3, fun(tx, {moment_acl, 11}, _) -> ok end}
            ]},
            {moment_post_repo, [{add, 2, fun(tx, _) -> {ok, 11} end}]},
            {attachment_ds, [{bind_moment_scope_ref, 4, fun(tx, 19, [], 11) -> ok end}]},
            {moment_post_acl_repo, [{replace_for_post, 4, fun(tx, 11, [], []) -> ok end}]},
            {friend_ds, [{list_by_uid, 1, fun(19) -> [27, 28] end}]},
            {user_denylist_repo, [{in_denylist, 2, fun(_, _) -> 0 end}]},
            {moment_timeline_repo, [
                {upsert_batch, 5, fun(tx, [19, 27, 28], 11, 19, _) -> {ok, 3} end}
            ]},
            {moment_notice_revision, [
                {certify_tx, 5, fun
                    (tx, 11, 19, 27, 1) -> {ok, <<"friend:0">>};
                    (tx, 11, 19, 28, 1) -> hidden
                end}
            ]},
            {msg_s2c_ds, [
                {send_tx, 6, fun(
                    tx,
                    0,
                    [
                        {19, #{<<"visibility_witness">> := <<"self">>}},
                        {27, #{
                            <<"timeline_recipient">> := 27,
                            <<"visibility_witness">> := <<"friend:0">>
                        }}
                    ],
                    <<"moment_new">>,
                    #{<<"moment_id">> := 11, <<"author_uid">> := 19},
                    <<"moment_new:11">>
                ) ->
                    Stage
                end}
            ]}
        ],
        fun() ->
            ?assertEqual(
                case Stage of
                    ok -> {ok, 11};
                    _ -> Stage
                end,
                moment_ds:create_post(19, #{})
            ),
            ?assertEqual(1, meck:num_calls(msg_s2c_ds, send_tx, 6))
        end
    ).
