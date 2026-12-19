-module(enterprise_directory_source_repo_tests).
-include_lib("eunit/include/eunit.hrl").

source_cannot_claim_local_member_test() ->
    with_pg(fun() ->
        meck:new(organization_member_repo, [non_strict, no_link]),
        try
            meck:expect(organization_member_repo, find_for_update_tx, fun(conn, 10, 42, _) ->
                {ok, #{<<"role">> => <<"admin">>, <<"status">> => <<"active">>}}
            end),
            ?assertEqual(
                {ok, false},
                enterprise_directory_source_repo:project_member_tx(
                    conn, 1, 10, 42, <<"active">>, false, #{}, <<"member">>
                )
            ),
            ?assertEqual(
                {error, local_membership_conflict},
                enterprise_directory_source_repo:project_member_tx(
                    conn, 1, 10, 42, <<"removed">>, false, #{}, <<"member">>
                )
            ),
            ?assertEqual(0, meck:num_calls(elib_pg, execute, '_'))
        after
            meck:unload(organization_member_repo)
        end
    end).

restore_changes_only_status_test() ->
    with_pg(fun() ->
        meck:new(organization_member_repo, [non_strict, no_link]),
        try
            meck:expect(organization_member_repo, find_for_update_tx, fun(conn, 10, 42, _) ->
                {ok, #{<<"role">> => <<"member">>, <<"status">> => <<"removed">>}}
            end),
            meck:expect(elib_pg, execute, fun(conn, Sql, [10, 42, <<"stamp">>, <<"member">>]) ->
                ?assertEqual(nomatch, binary:match(Sql, <<"SET role">>)),
                ?assertEqual(nomatch, binary:match(Sql, <<"suspended">>)),
                ?assertNotEqual(nomatch, binary:match(Sql, <<"updated_at=$3::timestamptz">>)),
                ?assertNotEqual(nomatch, binary:match(Sql, <<"role=$4">>)),
                ?assertNotEqual(nomatch, binary:match(Sql, <<"status='removed'">>)),
                {ok, 1}
            end),
            ?assertEqual(
                {ok, true},
                enterprise_directory_source_repo:project_member_tx(
                    conn,
                    1,
                    10,
                    42,
                    <<"active">>,
                    true,
                    #{
                        <<"status">> => <<"removed">>,
                        <<"offboarding_member_updated_at">> => <<"stamp">>
                    },
                    <<"member">>
                )
            )
        after
            meck:unload(organization_member_repo)
        end
    end).

local_suspension_and_removal_are_not_restored_test() ->
    with_pg(fun() ->
        meck:new(organization_member_repo, [non_strict, no_link]),
        try
            lists:foreach(
                fun({LocalStatus, Managed, PreviousStatus}) ->
                    meck:expect(organization_member_repo, find_for_update_tx, fun(conn, 10, 42, _) ->
                        {ok, #{<<"role">> => <<"member">>, <<"status">> => LocalStatus}}
                    end),
                    ?assertEqual(
                        {error, local_membership_conflict},
                        enterprise_directory_source_repo:project_member_tx(
                            conn,
                            1,
                            10,
                            42,
                            <<"active">>,
                            Managed,
                            #{<<"status">> => PreviousStatus},
                            <<"member">>
                        )
                    )
                end,
                [
                    {<<"suspended">>, true, <<"removed">>},
                    {<<"suspended">>, true, <<"active">>},
                    {<<"removed">>, true, <<"active">>},
                    {<<"removed">>, true, undefined},
                    {<<"removed">>, false, <<"removed">>},
                    {<<"removed">>, true, <<"removed">>}
                ]
            ),
            ?assertEqual(0, meck:num_calls(elib_pg, execute, '_')),
            ?assertEqual(0, meck:num_calls(organization_member_repo, upsert_active_tx, '_')),
            meck:expect(organization_member_repo, find_for_update_tx, fun(conn, 10, 42, _) ->
                {ok, #{<<"role">> => <<"member">>, <<"status">> => <<"suspended">>}}
            end),
            ?assertEqual(
                {error, local_membership_conflict},
                enterprise_directory_source_repo:project_member_tx(
                    conn,
                    1,
                    10,
                    42,
                    <<"removed">>,
                    true,
                    #{<<"status">> => <<"active">>},
                    <<"member">>
                )
            )
        after
            meck:unload(organization_member_repo)
        end
    end).

offboarding_evidence_must_match_member_revision_test() ->
    with_pg(fun() ->
        meck:new(organization_member_repo, [non_strict, no_link]),
        try
            meck:expect(organization_member_repo, find_for_update_tx, fun(conn, 10, 42, _) ->
                {ok, #{<<"role">> => <<"member">>, <<"status">> => <<"removed">>}}
            end),
            meck:expect(elib_pg, execute, fun(conn, Sql, [10, 42, <<"old-stamp">>, <<"member">>]) ->
                ?assertNotEqual(nomatch, binary:match(Sql, <<"updated_at=$3::timestamptz">>)),
                {ok, 0}
            end),
            ?assertEqual(
                {error, local_membership_conflict},
                enterprise_directory_source_repo:project_member_tx(
                    conn,
                    1,
                    10,
                    42,
                    <<"active">>,
                    true,
                    #{
                        <<"status">> => <<"removed">>,
                        <<"offboarding_member_updated_at">> => <<"old-stamp">>
                    },
                    <<"member">>
                )
            )
        after
            meck:unload(organization_member_repo)
        end
    end).

offboarding_stamp_is_bound_to_projected_member_test() ->
    with_pg(fun() ->
        %% BE16-c1：4 元参数序对齐（$1 source_id/$2 org/$3 ext/$4 source_kind）
        meck:expect(elib_pg, execute, fun(conn, Sql, [1, 10, <<"person">>, <<"application">>]) ->
            ?assertNotEqual(nomatch, binary:match(Sql, <<"m.user_id=s.projected_user_id">>)),
            ?assertNotEqual(nomatch, binary:match(Sql, <<"m.organization_id=s.organization_id">>)),
            ?assertNotEqual(nomatch, binary:match(Sql, <<"m.status='removed'">>)),
            {ok, 1}
        end),
        ?assertEqual(
            ok,
            enterprise_directory_source_repo:save_offboarding_tx(
                conn, 1, 10, <<"person">>, actual_removed
            )
        )
    end).

nonempty_department_is_not_cascaded_test() ->
    with_pg(fun() ->
        meck:expect(elib_pg, query, fun
            (conn, _, [10]) -> {ok, [#{<<"id">> => 20}]};
            (conn, _, [10, 20]) -> {ok, [#{<<"id">> => 21}]}
        end),
        ?assertEqual(
            {error, department_not_empty},
            enterprise_directory_source_repo:archive_department_tx(conn, 10, 20)
        ),
        ?assertEqual(0, meck:num_calls(elib_pg, execute, '_'))
    end).

source_department_admin_is_preserved_test() ->
    with_pg(fun() ->
        meck:new(organization_department_pg, [non_strict, no_link]),
        try
            %% BE16-c1：BE04 签名演进（Source→parts 取 Kind/SourceId）后
            %% SELECT 参数序=[$1 source_id, $2 org, $3 user, $4 source_kind]——
            %% stub 子句随 4 元对齐（application 语义经 parts/1 整数兼容不变）
            meck:expect(elib_pg, query, fun
                (conn, _, [1, 10, 42, <<"application">>]) ->
                    {ok, [#{<<"department_id">> => 20}]};
                (conn, _, [20, 42]) ->
                    {ok, [#{<<"user_id">> => 42}]}
            end),
            meck:expect(organization_department_pg, delete_member_tx, fun(conn, 20, 42, null) ->
                {ok, not_present}
            end),
            ?assertThrow(
                {abort_tx, local_department_admin_conflict},
                enterprise_directory_source_repo:department_members_tx(conn, 1, 10, 42, [])
            ),
            ?assertEqual(0, meck:num_calls(elib_pg, execute, '_'))
        after
            meck:unload(organization_department_pg)
        end
    end).

with_pg(Fun) ->
    meck:new(elib_pg, [non_strict, no_link]),
    %% P06 起 project_member_tx/8 同时收敛角色授予/撤销/重导出；本文件的
    %% 断言聚焦成员状态机与 SQL，role 侧效以 no-op 替身隔离。
    meck:new(organization_member_role_repo, [non_strict, no_link]),
    %% Journal 成员修订前置（PG30）同理：恢复成员前先登记 Ra 修订，守卫另有套件。
    meck:new(msg_journal_organization_member_revision, [non_strict, no_link]),
    try
        meck:expect(organization_member_role_repo, grant_tx, fun(_, _, _, _, _, _) ->
            {ok, noop}
        end),
        meck:expect(organization_member_role_repo, revoke_tx, fun(_, _, _, _, _, _) ->
            {ok, noop}
        end),
        meck:expect(organization_member_role_repo, rederive_tx, fun(_, _, _) -> {ok, noop} end),
        meck:expect(msg_journal_organization_member_revision, prepare_change_tx, fun(_, _, _) ->
            ok
        end),
        Fun()
    after
        meck:unload(msg_journal_organization_member_revision),
        meck:unload(organization_member_role_repo),
        meck:unload(elib_pg)
    end.
