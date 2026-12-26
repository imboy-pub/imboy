-module(organization_first_entry_app).
-moduledoc """
同步人员首次进入企业 → 默认工作区成员（T03，认证写流程内补齐）。

`ensure_default_member_tx/3` 在 OA 登录 claim 投影的同一事务内被挂点调用
（enterprise_directory_sync_logic:claim_login_tx / claim_and_project_tx 的
源循环，project_claim 成功之后）。语义合同（C0 决策）：

  * 先确认 organization_member(OrgId, Uid) 在本事务内 status=active；
    不是 active → ok 跳过（绝不写）。上游投影刚写过该行，同事务可见。
  * 默认工作区缺失 → ok（不建库、不阻塞登录；禁止 GET 懒写）；
    默认行存在但目标 workspace 行非 active（历史脏数据）→ 视同无默认跳过。
  * workspace_member(默认工作区, Uid) 已有行（任意 status/role）→ ok 跳过：
    重复进入只一行；不复活 removed（主动暂停/离职者）；不降 owner；不动 guest。
  * 无行 → msg_journal_workspace_member_revision:upsert_active_tx
    （Journal 修订守卫 + ON CONFLICT 幂等，并发首次进入收敛一行，
    与 T01 认领模板 / organization_join_orchestrator 同一写法）写
    role=member、status=active、invited_by=null。
  * 不进 General 群、不订阅 Announcements 频道（与 join_tx 后两级刻意不同）；
    不写 organization_member（上游已写）。
  * 非预期错误 throw {abort_tx, Reason} → 由上层 elib_pg:with_tx 整体回滚
    （认证写原子：组织成员 + 工作区成员同生共死）。
""".

-export([ensure_default_member_tx/3]).

-include("log.hrl").

%% ===================================================================
%% 统一入口（事务体；Conn 为调用方登录/投影事务连接）
%% ===================================================================

-spec ensure_default_member_tx(any(), integer(), integer()) -> ok.
ensure_default_member_tx(Conn, OrgId, Uid) when
    is_integer(OrgId), OrgId > 0, is_integer(Uid), Uid > 0
->
    %% 0) 本事务内 org 成员必须 active（同步投影刚写入；非 active 一律跳过不写）
    case organization_member_repo:find_active_tx(Conn, OrgId, Uid, <<"user_id">>) of
        {ok, _} -> ensure_default_ws_tx(Conn, OrgId, Uid);
        {error, not_found} -> ok;
        {error, Reason} -> throw({abort_tx, {internal, {organization_member_lookup, Reason}}})
    end.

%% 1) 显式默认关系唯一真源（C05：不回落 min-ID 推导）；缺失跳过。
-spec ensure_default_ws_tx(any(), integer(), integer()) -> ok.
ensure_default_ws_tx(Conn, OrgId, Uid) ->
    case organization_default_workspace_pg:find_tx(Conn, OrgId) of
        {error, not_found} ->
            ok;
        {error, Reason} ->
            throw({abort_tx, {internal, {default_workspace_lookup, Reason}}});
        {ok, WsId} ->
            ensure_target_active_tx(Conn, OrgId, WsId, Uid)
    end.

%% 2) 目标 workspace 行必须 active 且属于本 org（复合 FK 正常时恒成立；
%%    历史脏数据 → 视同无默认跳过，不阻塞登录）。
-spec ensure_target_active_tx(any(), integer(), integer(), integer()) -> ok.
ensure_target_active_tx(Conn, OrgId, WsId, Uid) ->
    case organization_default_workspace_pg:target_row_tx(Conn, WsId) of
        {ok, #{<<"organization_id">> := OrgId, <<"status">> := <<"active">>}} ->
            ensure_ws_member_tx(Conn, WsId, Uid);
        {ok, _DirtyRow} ->
            ok;
        {error, not_found} ->
            ok;
        {error, Reason} ->
            throw({abort_tx, {internal, {default_workspace_target_lookup, Reason}}})
    end.

%% 3) 已有行（任意 status/role，FOR UPDATE 原始行读）→ 跳过；无行 → 补
%% member/active。find_raw_tx/4 为仓内既有原语（本卡补导出，行为零改动）：
%% 不带 live-access 谓词——removed/owner/guest 行对本卡调用者可见性是合同
%% 关键（removed 绝不复活）；并发「查后写」由 upsert 路径 Journal 守卫
%% （prepare_change_tx 先取 workspace 行 FOR UPDATE）+ ON CONFLICT 收敛。
-spec ensure_ws_member_tx(any(), integer(), integer()) -> ok.
ensure_ws_member_tx(Conn, WsId, Uid) ->
    case workspace_member_repo:find_raw_tx(Conn, WsId, Uid, <<"role,status">>) of
        #{<<"status">> := _ExistingStatus} ->
            %% removed 不复活、owner/guest 角色不动、重复进入只一行。
            ok;
        #{} ->
            write_default_member_tx(Conn, WsId, Uid)
    end.

-spec write_default_member_tx(any(), integer(), integer()) -> ok.
write_default_member_tx(Conn, WsId, Uid) ->
    case
        msg_journal_workspace_member_revision:upsert_active_tx(
            Conn, WsId, Uid, <<"member">>, null
        )
    of
        {ok, _Outcome, _} ->
            _ = ?INFO_LOG([organization_first_entry_member, WsId, Uid]),
            ok;
        {error, Reason} ->
            throw({abort_tx, {internal, {workspace_member_upsert, Reason}}})
    end.
