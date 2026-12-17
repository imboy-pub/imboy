-module(enterprise_group_admission).
-moduledoc "企业群 T05 准入接线辅助（INT-04 建群 / INT-05 加人）。".

%% T05b：`group_member_admission_ds:admit_batch_tx/5` 在 enterprise_group_logic
%% 的接线面（独立成模块，避免已超限的 enterprise_group_logic.erl 继续变长，
%% 同 T06 enterprise_group_source_read_guard 的既有做法）。
%%
%% 覆盖两处：
%%   * INT-04 建群（Gid=undefined）：同事务补齐工作区成员后建群；
%%   * INT-05 加人（Gid=群ID）：容量/绑定锁序 + 工作区成员补齐，回执数来自
%%     BackfilledUids。
%% 拒绝映射：顶层 invalid_request + Detail 机器可读（batch_member_rejected /
%% group_capacity_reached）；其它 guard/归属错误映射为既有顶层码。

-export([create_admit_tx/4, add_admit_tx/5, opts/1, error_result/1]).

%% @doc INT-04 建群前准入：成功 `ok`；失败 `{error, {CodeBinary, Detail}}`。
-spec create_admit_tx(any(), pos_integer(), [integer()], integer() | {binary(), integer()}) ->
    ok | {error, {binary(), term()}}.
create_admit_tx(Conn, WsId, Uids, Scope) ->
    case group_member_admission_ds:admit_batch_tx(Conn, WsId, undefined, Uids, opts(Scope)) of
        {ok, _Admitted, _Backfilled} -> ok;
        {error, _} = Err -> error_result(Err)
    end.

%% @doc INT-05 加人前准入：成功返回本次补齐的工作区成员 UID 列表。
-spec add_admit_tx(
    any(), pos_integer(), pos_integer(), [integer()], integer() | {binary(), integer()}
) -> {ok, [integer()]} | {error, {binary(), term()}}.
add_admit_tx(Conn, WsId, Gid, Uids, Scope) ->
    case group_member_admission_ds:admit_batch_tx(Conn, WsId, Gid, Uids, opts(Scope)) of
        {ok, _Admitted, Backfilled} -> {ok, Backfilled};
        {error, _} = Err -> error_result(Err)
    end.

%% 准入 opts：历史 Application 域 scope=app_jwt；ibs_ 系统域 scope=internal。
%% restore_removed 不设置——建群/加人的自动补齐永不恢复 removed 行。
-spec opts(integer() | {binary(), integer()}) -> map().
opts(Scope) when is_integer(Scope) -> #{scope => app_jwt};
opts({<<"integration_system">>, _}) -> #{scope => internal}.

%% 准入拒绝 → 内部 API 稳定码错误（顶层 invalid_request，Detail 机器可读）。
-spec error_result({error, term()}) -> {error, {binary(), term()}}.
error_result({error, {batch_member_rejected, Rejected}}) ->
    {error, {<<"invalid_request">>, {batch_member_rejected, Rejected}}};
error_result({error, {group_capacity_reached, Uids}}) ->
    {error, {<<"invalid_request">>, {group_capacity_reached, Uids}}};
error_result({error, {workspace_archived, _WsId}}) ->
    {error, {<<"resource_not_found">>, workspace_not_active}};
error_result({error, {workspace_not_found, _WsId}}) ->
    {error, {<<"resource_not_found">>, workspace_not_found}};
error_result({error, {workspace_guard_failed, _WsId}}) ->
    {error, {<<"internal_error">>, workspace_guard_failed}};
error_result({error, {workspace_organization_changed, _WsId}}) ->
    {error, {<<"internal_error">>, workspace_organization_changed}};
error_result({error, Reason}) ->
    {error, {<<"internal_error">>, Reason}}.
