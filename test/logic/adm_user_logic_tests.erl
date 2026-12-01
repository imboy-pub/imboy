-module(adm_user_logic_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").
-define(WITH_IDENTITY_MECKS(Configs, Fun),
    ?WITH_MECKS(identity_lookup_test_support:mocks(Configs), Fun)
).
-define(WITH_IDENTITY_MECK(Module, Expectations, Fun),
    ?WITH_IDENTITY_MECKS([{Module, Expectations}], Fun)
).

%%% @doc adm_user_logic 模块测试
save_success_test_() ->
    ?WITH_IDENTITY_MECKS(
        [
            {adm_user_ds, [
                {'find_by_account', 2, fun(_Account, _Column) -> #{} end},
                {'save', 1, fun(Data) -> {ok, maps:get(<<"account">>, Data)} end}
            ]},
            {elib_password, [
                {'generate', 1, fun(_Hash) -> <<"password_hash">> end}
            ]},
            {elib_hasher, [
                {'md5', 1, fun(_Pass) -> <<"md5_hash">> end}
            ]},
            {elib_dt, [
                {'now', 0, fun() -> <<"2023-01-01T00:00:00Z">> end}
            ]}
        ],
        fun() ->
            Result = adm_user_logic:save(#{
                <<"account">> => <<"admin">>, <<"password">> => <<"123456">>
            }),
            ?assertMatch({ok, _}, Result)
        end
    ).

save_duplicate_account_test_() ->
    ?WITH_IDENTITY_MECK(
        adm_user_ds,
        [
            {'find_by_account', 2, fun(_Account, _Column) ->
                #{<<"id">> => 1}
            end}
        ],
        fun() ->
            Result = adm_user_logic:save(#{
                <<"account">> => <<"admin">>, <<"password">> => <<"123456">>
            }),
            ?assertEqual({error, <<"账号已存在"/utf8>>}, Result)
        end
    ).

update_success_test_() ->
    ?WITH_IDENTITY_MECK(
        adm_user_ds,
        [
            {'find_by_account', 2, fun(_Account, _Column) -> #{<<"id">> => 1} end},
            {'update', 2, fun(_Id, _Data) -> {ok, 1} end}
        ],
        fun() ->
            Result = adm_user_logic:update(1, #{<<"nickname">> => <<"管理员"/utf8>>}),
            ?assertEqual({ok, 1}, Result)
        end
    ).

%% ADM-NICKNAME-MOJIBAKE-001：编辑链路必须按 UTF-8 原样落库，且重复保存幂等。
%% 旧 bug 的 normalize_binary 每保存一次就多叠加一层编码；修好后连续保存 N 次
%% 昵称都应保持同一份正确文本。
update_nickname_idempotent_test_() ->
    ?WITH_IDENTITY_MECK(
        adm_user_ds,
        [
            {'find_by_account', 2, fun(_Account, _Column) -> #{<<"id">> => 1} end},
            {'update', 2, fun(_Id, Data) ->
                put(update_payload, Data),
                {ok, 1}
            end}
        ],
        fun() ->
            Padded = <<"  运营新号  "/utf8>>,
            {ok, 1} = adm_user_logic:update(1, #{<<"nickname">> => Padded}),
            First = maps:get(<<"nickname">>, erase(update_payload)),
            ?assertEqual(<<"运营新号"/utf8>>, First),

            %% 把上次落库值原样再保存两次（模拟反复编辑）
            {ok, 1} = adm_user_logic:update(1, #{<<"nickname">> => First}),
            Second = maps:get(<<"nickname">>, erase(update_payload)),
            {ok, 1} = adm_user_logic:update(1, #{<<"nickname">> => Second}),
            Third = maps:get(<<"nickname">>, erase(update_payload)),

            ?assertEqual(<<"运营新号"/utf8>>, Second),
            ?assertEqual(<<"运营新号"/utf8>>, Third)
        end
    ).

delete_superuser_fails_test_() ->
    ?WITH_IDENTITY_MECK(
        adm_user_ds,
        [
            {'find_by_id', 2, fun(_Id, _Column) ->
                #{<<"role_id">> => [1, 2]}
            end}
        ],
        fun() ->
            Result = adm_user_logic:delete(1),
            ?assertEqual({error, <<"不能删除超级管理员"/utf8>>}, Result)
        end
    ).

assign_roles_success_test_() ->
    ?WITH_IDENTITY_MECK(
        adm_user_ds,
        [
            {'update', 2, fun(_Id, _Data) -> {ok, 1} end}
        ],
        fun() ->
            Result = adm_user_logic:assign_roles(1, [2, 3]),
            ?assertEqual(ok, Result)
        end
    ).

update_status_superuser_disabled_fails_test_() ->
    ?WITH_IDENTITY_MECK(
        adm_user_ds,
        [
            {'find_by_id', 2, fun(_Id, _Column) ->
                #{<<"role_id">> => [1]}
            end}
        ],
        fun() ->
            Result = adm_user_logic:update_status(1, 0),
            ?assertEqual({error, <<"不能禁用超级管理员"/utf8>>}, Result)
        end
    ).

reset_password_success_test_() ->
    ?WITH_IDENTITY_MECKS(
        [
            {elib_password, [
                {'generate', 1, fun(_Hash) -> <<"new_hash">> end}
            ]},
            {elib_hasher, [
                {'md5', 1, fun(_Pass) -> <<"md5_hash">> end}
            ]},
            {adm_user_ds, [
                {'update', 2, fun(_Id, _Data) -> {ok, 1} end}
            ]}
        ],
        fun() ->
            Result = adm_user_logic:reset_password(1, <<"newpass123">>),
            ?assertEqual(ok, Result)
        end
    ).

reset_password_empty_fails_test_() ->
    ?TEST_SIMPLE(fun() ->
        Result = adm_user_logic:reset_password(1, <<>>),
        ?assertEqual({error, <<"密码不能为空"/utf8>>}, Result)
    end).
