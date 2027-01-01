-module(group_create_logic).
%% 群创建逻辑：从 group_logic 抽出的 legacy add 家族与初始群名写入。
%% 对外 API 仍由 group_logic 薄委托暴露；本模块同时服务 receipt 创建事务，
%% 不直接暴露给 API 层。

-export([add/4, add/5, add/6]).
-export([join_initial_member/4, set_initial_title_tx/3, normalize_initial_title/1]).
-export([create_group_in_receipt_tx/7]).

-include("log.hrl").
-include("error_code.hrl").

%% @doc 创建群组（personal 路径）：空标题与既有 add/4 行为逐位一致。
%% @param Count 已创建的群组数量
%% @param Uid 创建者用户ID
%% @param Type 群组类型（1 公开 2 私有）
%% @param MemberUids 初始成员ID列表（整数）
%% @return {ok, Gid} | {error, Reason}
-spec add(non_neg_integer(), integer(), integer(), [binary() | integer()]) ->
    {ok, integer()} | {error, binary()}.
add(Count, Uid, Type, MemberUids) ->
    add_personal(Count, Uid, Type, MemberUids, <<>>).

%% @doc scope 感知的群创建（空标题），语义与既有 add/5 逐位一致。
-spec add(
    non_neg_integer(), integer(), integer(), [binary() | integer()], {binary(), integer()}
) ->
    {ok, integer()} | {error, binary()} | {error, {integer(), binary()}}.
add(Count, Uid, Type, MemberUids, ScopeCtx) ->
    add(Count, Uid, Type, MemberUids, ScopeCtx, <<>>).

%% @doc legacy 建群 + 初始群名（F2-C）。title 在创建事务内写入，校验口径与
%% receipt 路径一致：trim 后 <=200 字符，>200 返回同码同文案；空串保持 DDL
%% 默认 ''（不产生额外 UPDATE）。
-spec add(
    non_neg_integer(), integer(), integer(), [binary() | integer()], {binary(), integer()}, binary()
) ->
    {ok, integer()} | {error, binary()} | {error, {integer(), binary()}}.
add(_Count, _Uid, _Type, _MemberUids, {Scope, _WorkspaceId}, _Title) when
    Scope =/= <<"personal">>, Scope =/= <<"workspace">>
->
    {error, {400, <<"scope 仅支持 personal|workspace"/utf8>>}};
add(_Count, _Uid, _Type, _MemberUids, {<<"workspace">>, WorkspaceId}, _Title) when
    not is_integer(WorkspaceId); WorkspaceId =< 0
->
    {error, {400, <<"scope=workspace 时 workspace_id 必须"/utf8>>}};
add(Count, Uid, Type, MemberUids, ScopeCtx, Title) ->
    case normalize_initial_title(Title) of
        {ok, Title2} ->
            add_scoped(Count, Uid, Type, MemberUids, ScopeCtx, Title2);
        {error, _} = Error ->
            Error
    end.

%% @doc personal 建群事务体（add/4 与 add/6 共用）：Title 与群行同事务写入，
%% 空串由 set_initial_title_tx/3 短路，保持 DDL 默认 ''（既有行为零变化）。
-spec add_personal(non_neg_integer(), integer(), integer(), [binary() | integer()], binary()) ->
    {ok, integer()} | {error, binary()}.
add_personal(Count, _, _, _, _) when Count > 100 ->
    {error, <<"每人最多创建100个群"/utf8>>};
add_personal(_, Uid, Type, MemberUids, Title) ->
    Now = elib_dt:now(),
    MemberUids4 = initial_members(Uid, MemberUids),
    % P0 终局决策（真源 priv/migrations/00000079_user_id_sum_removal.up.sql）：
    % 同一成员集允许创建多个群（微信/Telegram 同款），不做创建幂等去重；
    % user_id_sum 签名链已随迁移 00000079 整体退役。
    % invite_[uid]_[nickname]
    UserTitle = user_ds:title(Uid),
    JoinMode = <<"invite_", (ec_cnv:to_binary(Uid))/binary, "_", UserTitle/binary>>,
    elib_pg:with_tx(fun(Conn) ->
        Gid = group_ds:create_group(Conn, 0, Uid, Now, Type, 1),
        %% F2-C：初始群名与群行同事务（复用 receipt 路径的写入函数）。
        ok = set_initial_title_tx(Conn, Gid, Title),
        %% 【原子性修复】批量添加成员并检查结果
        lists:foreach(
            fun(Uid2) -> join_initial_member(Conn, JoinMode, Uid2, Gid) end,
            MemberUids4
        ),
        ok = group_journal_activation:enqueue_tx(Conn, Gid),
        {ok, Gid}
    end).

%% 受理事务内的群创建（镜像 add/4 与 workspace_add_tx 的既有分工：
%% personal 预置 join_limit=1，workspace 走归档写守卫 + scoped 创建），
%% 外加初始名 title 与群行同事务（§6.4：群初始名称目标字段固定为 title）。
-spec create_group_in_receipt_tx(pid(), integer(), integer(), map(), binary(), integer(), binary()) ->
    pos_integer().
create_group_in_receipt_tx(Conn, Uid, Type, Norm, <<"personal">>, _WorkspaceId, Now) ->
    Gid = group_ds:create_group(Conn, 0, Uid, Now, Type, 1),
    ok = group_create_logic:set_initial_title_tx(Conn, Gid, maps:get(title, Norm)),
    Gid;
create_group_in_receipt_tx(Conn, Uid, Type, Norm, <<"workspace">>, WorkspaceId, Now) ->
    ok = workspace_guard:abort_on_error(
        workspace_guard:ensure_writable_tx(Conn, {workspace, WorkspaceId})
    ),
    Gid0 = elib_tsid:generate(group_info),
    Gid = group_ds:create_scoped_group(Conn, Gid0, Uid, Now, Type, <<"workspace">>, WorkspaceId),
    ok = group_create_logic:set_initial_title_tx(Conn, Gid, maps:get(title, Norm)),
    Gid.

%% @doc 初始成员归一化并剔除创建者（personal 与 workspace 建群共用）。
-spec initial_members(integer(), [binary() | integer()]) -> [integer()].
initial_members(Uid, MemberUids) ->
    lists:usort([U || U <- group_member_uids:normalize(MemberUids), U =/= Uid]).

%% @doc 初始成员入群（create tx 内共用）：失败即整体回滚。
-spec join_initial_member(pid(), binary(), integer(), integer()) -> ok.
join_initial_member(Conn, JoinMode, Uid, Gid) ->
    case group_member_logic:join_group(Conn, JoinMode, Uid, Gid, #{}) of
        {ok, _} -> ok;
        {error, JoinError} -> elib_pg:abort({abort_tx, JoinError})
    end.

%% @doc add/5、add/6 的 scope 分流（scope/workspace_id 已由 add/6 守卫校验）。
-spec add_scoped(
    non_neg_integer(), integer(), integer(), [binary() | integer()], {binary(), integer()}, binary()
) ->
    {ok, integer()} | {error, binary()} | {error, {integer(), binary()}}.
add_scoped(Count, Uid, Type, MemberUids, {<<"workspace">>, WorkspaceId}, Title) ->
    case workspace_logic:ensure_can_create_resource(WorkspaceId, Uid) of
        {error, {Code, Msg}} ->
            {error, {Code, Msg}};
        ok when Count > 100 ->
            {error, <<"每人最多创建100个群"/utf8>>};
        ok ->
            MemberUids4 = initial_members(Uid, MemberUids),
            workspace_add_tx(Uid, Type, MemberUids4, WorkspaceId, Title)
    end;
add_scoped(Count, Uid, Type, MemberUids, {<<"personal">>, _WorkspaceId}, Title) ->
    add_personal(Count, Uid, Type, MemberUids, Title).

%% @doc workspace 建群单事务：归档写守卫 + scoped 群行 + 初始名 + 初始成员。
%% T05（T05-contract v1_5）：组织归属工作区先走共享准入原语
%% group_member_admission_ds:admit_batch_tx/5（org FOR SHARE → ws FOR UPDATE
%% → 成员批行，同事务补齐缺失的工作区成员，归档守卫由该原语承担）；个人域
%% 工作区（organization_id 为空，chat 形态）保持既有路径逐字不变。
-spec workspace_add_tx(integer(), integer(), [integer()], integer(), binary()) ->
    {ok, integer()} | {error, binary() | pos_integer() | {pos_integer(), binary()}}.
workspace_add_tx(Uid, Type, MemberUids4, WorkspaceId, Title) ->
    Now = elib_dt:now(),
    case
        elib_pg:with_tx(fun(Conn) ->
            case workspace_organization_id_tx(Conn, WorkspaceId) of
                {ok, OrgId} when is_integer(OrgId) ->
                    case
                        group_member_admission_ds:admit_batch_tx(
                            Conn, WorkspaceId, undefined, MemberUids4, #{scope => app_jwt}
                        )
                    of
                        {ok, _Admitted, _Backfilled} ->
                            create_workspace_group_tx(
                                Conn, Uid, Type, MemberUids4, WorkspaceId, Title, Now
                            );
                        {error, Reason} ->
                            throw({abort_tx, {admission_failed, Reason}})
                    end;
                {ok, null} ->
                    %% 个人域工作区：保持既有行为（无组织可校验）
                    ok = workspace_guard:abort_on_error(
                        workspace_guard:ensure_writable_tx(Conn, {workspace, WorkspaceId})
                    ),
                    create_workspace_group_tx(
                        Conn, Uid, Type, MemberUids4, WorkspaceId, Title, Now
                    );
                {error, Reason} ->
                    throw({abort_tx, {workspace_read_failed, Reason}})
            end
        end)
    of
        {ok, Gid2} ->
            {ok, Gid2};
        {error, {admission_failed, {workspace_archived, _WsId}}} ->
            {error, ?ERR_WORKSPACE_ARCHIVED};
        {error, {admission_failed, {batch_member_rejected, Rejected}}} ->
            {error, {409, membership_rejected_message(Rejected)}};
        {error, {admission_failed, Reason}} ->
            ?ERROR_LOG([workspace_group_create_admission_failed, Uid, WorkspaceId, Reason]),
            {error, <<"群创建失败，请稍后重试"/utf8>>};
        {error, {?ERR_WORKSPACE_ARCHIVED, _Msg}} ->
            {error, ?ERR_WORKSPACE_ARCHIVED};
        {error, workspace_membership_required} ->
            {error, {409, <<"workspace_membership_required：初始成员必须先是该工作区的 active 工作区成员"/utf8>>}};
        {error, Reason} ->
            ?ERROR_LOG([workspace_group_create_failed, Uid, WorkspaceId, Reason]),
            {error, <<"群创建失败，请稍后重试"/utf8>>}
    end.

%% @doc 无锁读 workspace.organization_id（admit_batch_tx 必须是本事务首个
%% 取锁步骤，故不能先以 workspace_guard 取 workspace 行锁）。
-spec workspace_organization_id_tx(any(), integer()) -> {ok, integer() | null} | {error, term()}.
workspace_organization_id_tx(Conn, WorkspaceId) ->
    case
        elib_pg:query(Conn, <<"SELECT organization_id FROM workspace WHERE id = $1">>, [
            WorkspaceId
        ])
    of
        {ok, [#{<<"organization_id">> := OrgId}]} -> {ok, OrgId};
        {ok, []} -> {error, workspace_not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 建群本体（组织准入通过后或个人域工作区共用）：scoped 群行 + 初始名
%% + 初始成员入群（非 active workspace_member 仍由 DS 层 abort 整体回滚）。
-spec create_workspace_group_tx(
    any(), integer(), integer(), [integer()], integer(), binary(), binary()
) -> {ok, pos_integer()}.
create_workspace_group_tx(Conn, Uid, Type, MemberUids4, WorkspaceId, Title, Now) ->
    Gid = elib_tsid:generate(group_info),
    Gid2 = group_ds:create_scoped_group(
        Conn, Gid, Uid, Now, Type, <<"workspace">>, WorkspaceId
    ),
    %% F2-C：初始群名与群行同事务（复用 receipt 路径的写入函数）。
    ok = set_initial_title_tx(Conn, Gid2, Title),
    lists:foreach(
        fun(Uid2) ->
            join_initial_member(Conn, <<"workspace_group_create">>, Uid2, Gid2)
        end,
        MemberUids4
    ),
    ok = group_journal_activation:enqueue_tx(Conn, Gid2),
    {ok, Gid2}.

%% @doc App 建群混批拒绝文案（AC-G1-2：含可执行原因；取第一个被拒成员）。
-spec membership_rejected_message([{integer(), atom()}]) -> binary().
membership_rejected_message([{Uid, Reason} | _]) ->
    ReasonBin = atom_to_binary(Reason, utf8),
    <<"workspace_membership_required：成员 ", (integer_to_binary(Uid))/binary, " 不属于本企业或不可入群（",
        ReasonBin/binary, "）"/utf8>>;
membership_rejected_message(_) ->
    <<"workspace_membership_required：初始成员不属于本企业或不可入群"/utf8>>.

%% @doc 初始群名规范形式（legacy add/6 与 receipt 共用同一口径）：
%% Unicode 原值仅 trim（不大小写/NFKC）、长度 <=200 字符；空串由
%% set_initial_title_tx/3 短路，不产生额外 UPDATE。
-spec normalize_initial_title(binary()) -> {ok, binary()} | {error, {400, binary()}}.
normalize_initial_title(Title) ->
    Title2 = string:trim(Title),
    case string:length(Title2) =< 200 of
        false ->
            {error, {400, <<"群名称长度不能超过200个字符"/utf8>>}};
        true ->
            {ok, Title2}
    end.

%% @doc 初始群名：空标题保持既有默认 ''（与旧路径零差异），不产生额外 UPDATE。
-spec set_initial_title_tx(pid(), integer(), binary()) -> ok.
set_initial_title_tx(_Conn, _Gid, <<>>) ->
    ok;
set_initial_title_tx(Conn, Gid, Title) ->
    case group_repo:update_by_id_tx(Conn, Gid, #{<<"title">> => Title}) of
        {ok, 1} ->
            ok;
        Other ->
            elib_pg:abort({abort_tx, {initial_title_failed, Other}})
    end.
