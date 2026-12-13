-module(channel_admin_notice_tests).
-include_lib("eunit/include/eunit.hrl").

transactional_notice_test_() ->
    [
        ?_test(pure_mock_fixture:run(fun() -> check(Mode) end))
     || Mode <- [added, removed, updated, parent_denied, absent, staging_failed, delivery_deferred]
    ].

check(Mode) ->
    {Op, Action, Fields, Count} =
        case Mode of
            added ->
                {add, <<"channel_admin_added">>, #{<<"role">> => 2}, 71};
            updated ->
                {update_role_tx, <<"channel_admin_role_updated">>, #{<<"role">> => 2}, 1};
            parent_denied ->
                {update_role_tx, <<"channel_admin_role_updated">>, #{<<"role">> => 2}, 1};
            absent ->
                {delete_tx, <<"channel_admin_removed">>, #{}, 0};
            _ ->
                {delete_tx, <<"channel_admin_removed">>, #{}, 1}
        end,
    Payload = Fields#{<<"channel_id">> => 11, <<"role_revision">> => <<"9223372036854775806">>},
    Arity =
        case Op of
            add -> 2;
            update_role_tx -> 4;
            delete_tx -> 3
        end,
    Repo =
        case Op of
            add -> fun(tx, #{channel_id := 11, user_id := 17, role := 2}) -> {ok, Count} end;
            update_role_tx -> fun(tx, 11, 17, 2) -> {ok, Count} end;
            delete_tx -> fun(tx, 11, 17) -> {ok, Count} end
        end,
    pure_mock_fixture:with_mocks(
        [
            {workspace_guard, [{ensure_writable_tx, 2, fun(tx, {channel, 11}) -> ok end}]},
            {workspace_journal_lifecycle, [
                {change_channel, 4, fun(11, Key, {source_first, Guard}, Write) ->
                    ?assertEqual({admin_role, 17, Action, Fields}, Key),
                    ok = Guard(tx),
                    try Write(tx) of
                        Result when Mode =:= delivery_deferred ->
                            {error, {after_commit_failed, Result, [deferred]}};
                        Result ->
                            Result
                    catch
                        throw:{abort_tx, Reason} -> {error, Reason}
                    end
                end}
            ]},
            {channel_admin_repo, [
                {Op, Arity, Repo},
                {role_snapshot_tx, 3, fun(tx, 11, 17) ->
                    case Mode of
                        parent_denied -> {ok, 0};
                        _ -> {ok, 2}
                    end
                end}
            ]},
            {elib_pg, [
                {abort, 1, fun({abort_tx, channel_parent_authority_required} = Error) ->
                    throw(Error)
                end}
            ]},
            {channel_admin_revision, [
                {prepare_tx, 3, fun(tx, 11, 17) ->
                    9223372036854775806
                end}
            ]},
            {msg_s2c_ds, [
                {send_tx, 6, fun(tx, 0, [17], SeenAction, SeenPayload, Key) ->
                    ?assertEqual(Action, SeenAction),
                    ?assertEqual(Payload, SeenPayload),
                    ?assertEqual(<<"channel-admin:9223372036854775806">>, Key),
                    case Mode of
                        staging_failed -> {error, staging_unavailable};
                        _ -> ok
                    end
                end}
            ]}
        ],
        fun() ->
            Result =
                case Op of
                    add -> channel_admin_ds:add(#{channel_id => 11, user_id => 17, role => 2});
                    update_role_tx -> channel_admin_ds:update_role(11, 17, 2);
                    delete_tx -> channel_admin_ds:delete(11, 17)
                end,
            Expected =
                case Mode of
                    parent_denied -> {error, channel_parent_authority_required};
                    staging_failed -> {error, staging_unavailable};
                    _ -> {ok, Count}
                end,
            ?assertEqual(Expected, Result),
            ?assertEqual(
                case map_size(Fields) of
                    0 -> 0;
                    _ -> 1
                end,
                meck:num_calls(channel_admin_repo, role_snapshot_tx, 3)
            ),
            ?assertEqual(
                case Mode of
                    absent -> 0;
                    parent_denied -> 0;
                    _ -> 1
                end,
                meck:num_calls(msg_s2c_ds, send_tx, 6)
            )
        end
    ).
