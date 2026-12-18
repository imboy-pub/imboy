%% 企业 identity / directory 层导出面机械断言。
%%
%% 从 enterprise_full_api_pg_tests 原样迁出（INT-BATCH-23；文件行数棘轮：既超限
%% 文件只许缩）：这几项断言只读模块属性、不需要数据库，本就不必占用真库套件。
-module(enterprise_directory_export_surface_tests).
-include_lib("eunit/include/eunit.hrl").

%% 导出面机械断言：identity/directory 层**没有**任何 list-all/export 形态。
dir_export_surface_test() ->
    assert_no_unbounded_exports(enterprise_identity_logic, [
        bind_mapping_tx, resolve_mappings_tx, revoke_mapping_tx
    ]),
    assert_no_unbounded_exports(enterprise_directory_logic, [
        page_mappings_tx, page_users_tx, max_page, default_page
    ]),
    %% T27 部门管理员：两处带 Limit 的分页查询导出（有界面，非 list-all）。
    assert_no_unbounded_exports(enterprise_directory_repo, [
        page_mappings_tx,
        page_members_tx,
        page_members_in_workspace_tx,
        page_members_system_tx,
        page_members_in_workspace_system_tx,
        page_department_admins_tx,
        page_department_admin_audit_tx,
        max_page
    ]),
    %% 每页上限两侧一致（logic 与 repo 同值）
    ?assertEqual(
        enterprise_directory_repo:max_page(),
        enterprise_directory_logic:max_page()
    ).

assert_no_unbounded_exports(Mod, Expected) ->
    Exports = lists:sort([F || {F, _} <- Mod:module_info(exports), F =/= module_info]),
    ?assertEqual(lists:sort(Expected), Exports),
    Bad = [
        F
     || {F, _} <- Mod:module_info(exports),
        binary:match(
            atom_to_binary(F, utf8),
            [<<"all">>, <<"export">>, <<"list">>, <<"dump">>, <<"scan">>]
        ) =/= nomatch
    ],
    ?assertEqual([], Bad).
