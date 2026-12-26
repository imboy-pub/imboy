-module(enterprise_internal_ops_tests).
-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% @doc
%%% R10（IMBOY_Internal_API_ROOT）静态契约：application 凭证签发/轮换/
%%% 吊销/列表/状态运维入口已从产品模块移除（契约 §5 删除项清单），只
%%% 保留 application 创建与启停（可选业务归属）。历史凭证行由迁移
%%% 00000393 统一退役；拒绝断言见
%%% enterprise_app_credential_lifecycle_http_pg_tests。
%%%===================================================================

removed_credential_lifecycle_exports_test() ->
    {module, enterprise_internal_ops} = code:ensure_loaded(enterprise_internal_ops),
    {module, enterprise_admin_governance_logic} =
        code:ensure_loaded(enterprise_admin_governance_logic),
    RemovedOps = [
        {list_credentials, 2},
        {list_credentials, 3},
        {issue_credential, 3},
        {issue_credential_tx, 4},
        {issue_credential_tx, 5},
        {rotate_credential, 2},
        {rotate_credential_tx, 3},
        {rotate_credential_tx, 4},
        {revoke_credential, 2},
        {revoke_credential_tx, 3},
        {application_status, 2},
        {application_status_tx, 3},
        {generate_secret, 0}
    ],
    [
        ?assertEqual(
            false,
            erlang:function_exported(enterprise_internal_ops, F, A),
            {unexpected_export, enterprise_internal_ops, F, A}
        )
     || {F, A} <- RemovedOps
    ],
    [
        ?assertEqual(
            false,
            erlang:function_exported(enterprise_admin_governance_logic, F, A),
            {unexpected_export, enterprise_admin_governance_logic, F, A}
        )
     || {F, A} <- [
            {list_credentials, 2},
            {issue_credential, 4},
            {rotate_credential, 4},
            {revoke_credential, 4}
        ]
    ],
    %% 保留的 application 归属治理仍可用
    ?assert(erlang:function_exported(enterprise_internal_ops, create_application_tx, 4)),
    ?assert(erlang:function_exported(enterprise_internal_ops, set_application_status_tx, 4)),
    ?assert(erlang:function_exported(enterprise_internal_ops, create_application, 3)),
    ?assert(erlang:function_exported(enterprise_internal_ops, set_application_status, 3)).
