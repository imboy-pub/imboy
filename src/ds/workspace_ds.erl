-module(workspace_ds).
-export([groups/2, groups/3, groups/4, member_groups/4, member_groups/5, member_groups/6]).
-export([mark_group_read/3]).
-compile([nowarn_deprecated_catch]).
%%%
% workspace_ds 是 workspace domain service 缩写
% 工作区领域服务（双体验 v2.5.2 WP3/T4）
%
% 核心职责：
%   1. Template 原子初始化（I13）：单事务创建 Workspace + Owner workspace_member
%      + 默认 Channel（Announcements，scope=workspace）+ 默认 Group（General，
%      scope=workspace）+ 创建者 Channel Admin/Subscriber + Group Member 关系，
%      任一步失败全部回滚。
%   2. request_id 幂等：workspace 表无 request_id 列（T3 迁移未提供），
%      采用任务卡允许的"先查后插于同事务"：
%        a) 语义键幂等：同 Owner + 同名 active 工作区 → 直接返回既有资源
%        b) request_id 幂等：request_id 写入 branding 的内部键 "_request_id"
%           （下划线前缀键不出现在 API 输出——branding 白名单只读
%           name/logo/primaryColor），同 Owner + 同 _request_id 命中 → 返回既有资源。
%      同 Owner 的创建在事务内串行锁定；配额与幂等查询使用同一 Conn，
%      不额外 checkout，不因并发重试生成同名双工作区。
%   3. branding 白名单键治理：仅 name/logo/primaryColor 可读写。
%%%

-export([create_template/4, create_template_tx/5]).
%% 建企路径专用（R3-3/F3）：建 Organization 时同事务创建默认 Workspace 模板。
%% 与 create_template/4 的差异：**不走 owner 工作区配额与语义幂等前置**——
%% 建企时该 Org 尚无任何工作区（本函数创建它），配额检查会按 owner 的
%% 全部工作区计数、误伤已有大量个人工作区的 Owner。
-export([create_default_template_tx/4]).
-export([find_by_id/1]).
-export([find_by_id/2]).
-export([page_by_member/3]).
-export([update_profile/3]).
-export([update_branding/3]).
-export([archive_tx/4, prepare_archive_tx/2]).
-export([read_branding/1]).
-export([overview/2]).
-export([ws_transfer_tx/3, remove_member_tx/3, ensure_removal_dependencies_tx/3, member_removed/1]).
-export([remove_organization_memberships_tx/3, ensure_organization_removal_dependencies_tx/3]).
-export([branding_public_view/1]).
-export([resource_counts/1]).
%% Admin 运营管理查询（双体验 v2.5.2 WP7/T11b；仅供 workspace_logic admin 函数调用）
-export([admin_page/4]).
-export([admin_page/5]).
-export([admin_batch_resource_counts/1]).
-export([admin_resource_list/3]).
-export([admin_workspace_ids_by_organization/1]).

-include("log.hrl").

%% Template 常量（计划 §1.4 Template 初始化）
-define(DEFAULT_CHANNEL_NAME, <<"Announcements">>).
-define(DEFAULT_GROUP_NAME, <<"General">>).
-define(DEFAULT_GROUP_TYPE, 2).
-define(MAX_WORKSPACES_PER_OWNER, 100).
-define(BRANDING_KEYS, [<<"name">>, <<"logo">>, <<"primaryColor">>]).
-define(MEMBER_PREVIEW_LIMIT, 20).

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc Template 原子初始化（I13）
%% 幂等命中时返回 {ok, Result, existing}；新建返回 {ok, Result, created}。
%% Result = #{workspace_id => Id, workspace => Row(public view),
%%            channel_id => CId, group_id => GId}
-spec create_template(integer(), integer() | undefined, binary(), binary() | undefined) ->
    {ok, map(), created | existing} | {error, term()}.
create_template(OwnerUid, OrgId, Name, RequestId) ->
    case
        cs_pg_journal_workspace:with_change_tx(fun(Conn) ->
            create_template_tx(Conn, OwnerUid, OrgId, Name, RequestId)
        end)
    of
        %% with_tx 成功契约返回裸值 R（非 {ok, R}）；{error, Reason} 仅来自
        %% throw({abort_tx, Reason}) 的回滚转换——成功分支必须匹配裸 map。
        Result when is_map(Result) -> {ok, Result, created};
        {error, {idempotent_hit, Result}} -> {ok, Result, existing};
        {error, Reason} -> {error, Reason}
    end.

create_template_tx(Conn, OwnerUid, OrgId, Name, RequestId) ->
    ok = ensure_organization_creator_tx(Conn, OrgId, OwnerUid),
    case elib_pg:query(Conn, <<"SELECT pg_advisory_xact_lock($1::bigint)">>, [OwnerUid]) of
        {ok, _} -> ok;
        {error, LockReason} -> throw({abort_tx, {owner_lock_failed, LockReason}})
    end,
    %% 幂等前置（同事务先查后插）：
    %% 1) request_id 精确命中（同 Owner）→ 返回既有
    case normalize_request_id(RequestId) of
        <<>> ->
            check_semantic_idempotent(Conn, OwnerUid, OrgId, Name);
        RequestId2 ->
            case workspace_repo:find_by_request_id(OrgId, OwnerUid, RequestId2, Conn) of
                WS when map_size(WS) > 0 ->
                    existing_workspace_result(Conn, WS);
                _ ->
                    check_semantic_idempotent(Conn, OwnerUid, OrgId, Name, RequestId2)
            end
    end.

%% 无 request_id：仅语义键幂等
check_semantic_idempotent(Conn, OwnerUid, OrgId, Name) ->
    check_semantic_idempotent(Conn, OwnerUid, OrgId, Name, <<>>).

check_semantic_idempotent(Conn, OwnerUid, OrgId, Name, RequestId) ->
    case workspace_repo:find_by_owner_and_name(OrgId, OwnerUid, Name, Conn) of
        WS when map_size(WS) > 0 -> existing_workspace_result(Conn, WS);
        _ -> create_with_quota(Conn, OwnerUid, OrgId, Name, RequestId)
    end.

create_with_quota(Conn, OwnerUid, OrgId, Name, RequestId) ->
    case workspace_repo:count_by_owner_tx(Conn, OwnerUid) of
        {ok, Count} when Count >= ?MAX_WORKSPACES_PER_OWNER ->
            throw({abort_tx, owner_workspace_limit});
        {ok, _} ->
            do_create_template(Conn, OwnerUid, OrgId, Name, RequestId);
        {error, Reason} ->
            throw({abort_tx, {owner_workspace_count_failed, Reason}})
    end.

ensure_organization_creator_tx(_Conn, undefined, _OwnerUid) ->
    ok;
ensure_organization_creator_tx(Conn, OrgId, OwnerUid) ->
    case
        organization_member_repo:find_organization_for_share_tx(
            Conn, OrgId, <<"id,status">>
        )
    of
        {ok, #{<<"status">> := <<"active">>}} -> ok;
        {ok, _} -> throw({abort_tx, organization_archived});
        {error, not_found} -> throw({abort_tx, organization_not_found});
        {error, Reason} -> throw({abort_tx, {organization_lookup_failed, Reason}})
    end,
    case organization_member_repo:find_active_for_share_tx(Conn, OrgId, OwnerUid, <<"role">>) of
        {ok, #{<<"role">> := Role}} when Role =:= <<"owner">>; Role =:= <<"admin">> -> ok;
        {ok, _} -> throw({abort_tx, organization_create_forbidden});
        {error, not_found} -> throw({abort_tx, organization_create_forbidden});
        {error, Reason2} -> throw({abort_tx, {organization_member_lookup_failed, Reason2}})
    end.

%% @doc 幂等命中：回读 Template 资源（默认 Channel/Group 缺失属历史数据异常，
%% 不在此补偿创建——Template 原子性由创建路径保证）。
existing_workspace_result(Conn, WS) ->
    WsId = maps:get(<<"id">>, WS),
    {ok, DefaultChannel} = default_channel_of(Conn, WsId),
    {ok, DefaultGroup} = default_group_of(Conn, WsId),
    throw(
        {abort_tx,
            {idempotent_hit, #{
                workspace_id => WsId,
                workspace => public_view(WS),
                channel_id => DefaultChannel,
                group_id => DefaultGroup
            }}}
    ).

%% @doc 建企路径专用入口（R3-3/F3）：在**调用方的事务**内创建默认 Workspace
%% 模板，返回与 create_template/4 同形状的 Result（含 channel_id / group_id）。
%% 语义与 do_create_template/5 完全一致——workspace 行 + Org 默认关系 +
%% owner workspace_member + 全员群（General，owner 为群主）+ 公告频道
%% （Announcements，owner 为 Admin 且已订阅）。任一步失败抛 abort_tx，
%% 由建企事务整体回滚（不留半初始化组织）。
%% `OrgId` 必须是本事务内已插入的 Organization（ensure_organization_creator_tx
%% 会在同事务内校验其 active 与调用者的 owner/admin 成员行）。
-spec create_default_template_tx(any(), integer(), integer(), binary()) -> {ok, map()}.
create_default_template_tx(Conn, OwnerUid, OrgId, Name) ->
    {ok, do_create_template(Conn, OwnerUid, OrgId, Name, <<>>)}.

%% @doc 真正的 Template 单事务创建
do_create_template(Conn, OwnerUid, OrgId, Name, RequestId) ->
    Now = elib_dt:now(),
    %% 1. workspace 行（branding 内嵌 _request_id 内部幂等标记 + name 品牌键）
    Branding0 = #{<<"name">> => Name},
    Branding =
        case RequestId of
            <<>> -> Branding0;
            _ -> Branding0#{<<"_request_id">> => RequestId}
        end,
    BrandingJson = jsone:encode(Branding, [native_utf8]),
    {ok, WsId} = workspace_repo:add(Conn, #{
        <<"name">> => Name,
        <<"owner_id">> => OwnerUid,
        <<"organization_id">> => organization_db_id(OrgId),
        <<"status">> => <<"active">>,
        <<"branding">> => BrandingJson,
        <<"created_at">> => Now,
        <<"updated_at">> => Now
    }),
    %% 1.5 Organization 默认工作区（C05/ORG-05）：首个 Org Workspace 创建时
    %% 同事务设默认（显式关系，取代 min-ID 推导）；个人域（OrgId=undefined）
    %% 与非首个（已有默认或已有其他工作区）均为不动作。
    ok = organization_default_workspace_app:ensure_first_workspace_tx(Conn, OrgId, WsId),
    %% 2. Owner workspace_member（创建者有且仅有一条 Owner 记录，§1.4.2 规则 1）
    ok = workspace_member_repo:insert_member_tx(Conn, WsId, #{
        <<"user_id">> => OwnerUid,
        <<"role">> => <<"owner">>,
        <<"joined_at">> => Now,
        <<"status">> => <<"active">>,
        <<"created_at">> => Now,
        <<"updated_at">> => Now
    }),
    %% 3. 默认 Group（General，scope=workspace；创建者为群主 role=4）
    Gid = elib_tsid:generate(group_info),
    GroupData = #{
        <<"id">> => Gid,
        <<"title">> => ?DEFAULT_GROUP_NAME,
        <<"type">> => ?DEFAULT_GROUP_TYPE,
        <<"owner_uid">> => OwnerUid,
        <<"creator_uid">> => OwnerUid,
        <<"scope">> => <<"workspace">>,
        <<"workspace_id">> => WsId,
        <<"created_at">> => Now,
        <<"updated_at">> => Now
    },
    {Sql, Params} = elib_pg_sql:insert(group_repo:tablename(), GroupData),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, 1} -> ok;
        {error, Reason} -> throw({abort_tx, {group_create_failed, Reason}})
    end,
    case group_member_ds:join_group(Conn, <<"workspace_template">>, OwnerUid, Gid, #{role => 4}) of
        {ok, _} -> ok;
        {error, JoinError} -> elib_pg:abort({abort_tx, JoinError})
    end,
    %% 4. 默认 Channel（Announcements，scope=workspace；创建者成为
    %%    Channel Admin（role 3，镜像 channel_ds:create_channel/3 的创建者写法）
    %%    + Channel Subscriber）
    CId = elib_tsid:generate(channel),
    ChannelData = #{
        <<"id">> => CId,
        <<"name">> => ?DEFAULT_CHANNEL_NAME,
        <<"creator_uid">> => OwnerUid,
        <<"scope">> => <<"workspace">>,
        <<"workspace_id">> => WsId,
        <<"created_at">> => Now,
        <<"updated_at">> => Now
    },
    {CSql, CParams} = elib_pg_sql:insert(channel_repo:tablename(), ChannelData),
    case elib_pg:execute(Conn, CSql, CParams) of
        {ok, 1} -> ok;
        {error, Reason3} -> throw({abort_tx, {channel_create_failed, Reason3}})
    end,
    AdminData = #{
        <<"channel_id">> => CId,
        <<"user_id">> => OwnerUid,
        <<"role">> => 3,
        <<"created_at">> => Now
    },
    case channel_admin_repo:add(Conn, AdminData) of
        {ok, _} -> ok;
        {error, Reason4} -> throw({abort_tx, {channel_admin_create_failed, Reason4}})
    end,
    case channel_subscription_repo:upsert_active(Conn, CId, OwnerUid) of
        {ok, _} -> ok;
        {error, Reason5} -> throw({abort_tx, {channel_subscribe_failed, Reason5}})
    end,
    %% 同事务回读：必须走本事务 Conn，否则读不到本事务未提交的行（拿回空 map）。
    {ok, [WS]} = elib_pg:query(
        Conn,
        <<"SELECT id, name, logo, owner_id, organization_id, status, branding, created_at",
            " FROM workspace WHERE id = $1">>,
        [WsId]
    ),
    #{
        workspace_id => WsId,
        workspace => public_view(WS),
        channel_id => CId,
        group_id => Gid
    }.

organization_db_id(undefined) -> null;
organization_db_id(OrgId) -> OrgId.

%% @doc 默认 Channel 查找（幂等命中路径回读）
default_channel_of(Conn, WsId) ->
    Sql =
        <<"SELECT id FROM channel WHERE workspace_id = $1 AND scope = 'workspace'",
            " AND status = 1 ORDER BY created_at ASC, id ASC LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [WsId]) of
        {ok, [#{<<"id">> := CId} | _]} -> {ok, CId};
        _ -> {ok, 0}
    end.

%% @doc 默认 Group 查找（幂等命中路径回读）
default_group_of(Conn, WsId) ->
    Sql =
        <<"SELECT id FROM \"group\" WHERE workspace_id = $1 AND scope = 'workspace'",
            " AND status = 1 ORDER BY created_at ASC, id ASC LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [WsId]) of
        {ok, [#{<<"id">> := GId} | _]} -> {ok, GId};
        _ -> {ok, 0}
    end.

%% @doc 工作区详情（公共视图）
-spec find_by_id(integer() | binary()) -> map() | {error, term()}.
find_by_id(WsId) ->
    workspace_repo:find_by_id(
        WsId, <<"id,name,logo,owner_id,organization_id,status,branding,created_at,updated_at">>
    ).

-spec find_by_id(integer() | binary(), binary()) -> map() | {error, term()}.
find_by_id(WsId, Column) ->
    workspace_repo:find_by_id(WsId, Column).

%% @doc 我的工作区列表（稳定排序 created_at DESC,id DESC；limit 上限 100）
-spec page_by_member(integer(), integer(), integer()) -> {ok, map()} | {error, term()}.
page_by_member(Uid, Page, Size0) ->
    Size = clamp(Size0, 1, 100),
    Page2 = max(Page, 1),
    case
        workspace_repo:page_by_member(
            Uid,
            Page2,
            Size,
            <<"w.id,w.name,w.logo,w.owner_id,w.organization_id,w.status,w.created_at">>
        )
    of
        {ok, Result} -> {ok, Result};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 改名/改 logo（白名单字段）
-spec update_profile(integer(), binary(), map()) -> {ok, map()} | {error, term()}.
update_profile(WsId, Name, Logo) ->
    Data =
        maps:merge(
            #{<<"updated_at">> => elib_dt:now()},
            whitelist_fields(#{<<"name">> => Name, <<"logo">> => Logo})
        ),
    case workspace_repo:update_by_id(WsId, Data) of
        {ok, _} -> {ok, find_by_id(WsId)};
        {error, Reason} -> {error, Reason}
    end.

-spec prepare_archive_tx(term(), integer()) -> ok.
prepare_archive_tx(Conn, WsId) ->
    ok = msg_journal_channel_cutover:prepare_workspace_status_tx(Conn, WsId),
    ok = cs_pg_journal_workspace:prepare_change_tx(Conn, WsId, <<"archived">>).

%% Trusted transaction core; callers authorize the operation and audit the actor.
%% A non-human actor is NULL in the human FK, never an application/admin ID.
-spec archive_tx(any(), integer(), integer() | null, integer() | undefined) -> {ok, map()}.
archive_tx(Conn, WsId, ActorUid, ReplacementWsId) ->
    ok = prepare_archive_tx(Conn, WsId),
    Now = elib_dt:now(),
    case workspace_repo:archive_tx(Conn, WsId, ActorUid, Now) of
        {ok, OrgDbId} ->
            OrgId =
                case OrgDbId of
                    null -> undefined;
                    N when is_integer(N), N > 0 -> N;
                    _ -> throw({abort_tx, invalid_organization_id})
                end,
            ok = organization_default_workspace_app:replace_on_archive_tx(
                Conn, OrgId, WsId, ReplacementWsId
            ),
            ok = group_schedule_ds:hold_workspace_reminders_tx(Conn, WsId),
            {ok, #{
                workspace_id => WsId,
                status => <<"archived">>,
                archived_by => ActorUid,
                archived_at => Now
            }};
        {error, Reason} ->
            throw({abort_tx, Reason})
    end.

%% @doc branding 白名单读（仅 name/logo/primaryColor）
-spec read_branding(integer()) -> {ok, map()} | {error, term()}.
read_branding(WsId) ->
    case find_by_id(WsId, <<"branding">>) of
        #{<<"branding">> := Branding} -> {ok, branding_public_view(Branding)};
        {error, Reason} -> {error, Reason}
    end.

%% @doc branding 白名单写（合并式：只更新提交的白名单键，其余保留）
-spec update_branding(integer(), map(), map()) -> {ok, map()} | {error, term()}.
update_branding(WsId, NewFields0, CurrentBrandings) ->
    NewFields = whitelist_fields(NewFields0),
    case map_size(NewFields) of
        0 ->
            {ok, branding_public_view(CurrentBrandings)};
        _ ->
            Merged = maps:merge(CurrentBrandings, NewFields),
            %% 保留内部键（_request_id 幂等标记）
            InternalKeys = maps:filter(
                fun
                    (<<"_", _/binary>>, _) -> true;
                    (_, _) -> false
                end,
                CurrentBrandings
            ),
            Merged2 = maps:merge(Merged, InternalKeys),
            Data = #{
                <<"branding">> => jsone:encode(Merged2, [native_utf8]),
                <<"updated_at">> => elib_dt:now()
            },
            case workspace_repo:update_by_id(WsId, Data) of
                {ok, _} -> {ok, branding_public_view(Merged2)};
                {error, Reason} -> {error, Reason}
            end
    end.

%% @doc branding 公共视图：剥内部键 + 仅白名单键
-spec branding_public_view(map() | binary()) -> map().
branding_public_view(Branding) when is_binary(Branding) ->
    try jsone:decode(Branding, [{object_format, map}]) of
        Map when is_map(Map) -> branding_public_view(Map);
        _ -> #{}
    catch
        _:_ -> #{}
    end;
branding_public_view(Branding) when is_map(Branding) ->
    maps:with(?BRANDING_KEYS, Branding).

%% @doc Overview：资源摘要（Projects/Groups/Channels 计数）+ 工作区成员预览
-spec overview(integer(), integer()) -> {ok, map()} | {error, term()}.
overview(WsId, PreviewLimit0) ->
    PreviewLimit = clamp(PreviewLimit0, 1, ?MEMBER_PREVIEW_LIMIT),
    Counts = resource_counts(WsId),
    case workspace_member_repo:list_by_workspace(WsId, PreviewLimit) of
        {ok, Members} ->
            {ok, Counts#{
                member_preview => Members
            }};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 资源计数（一次查询三条 COUNT 走各自索引，数量级恒小）
-spec resource_counts(integer()) -> map().
resource_counts(WsId) ->
    #{
        project_count => count_rows(<<"project">>, WsId, <<"status = 'active'">>),
        group_count => count_rows(<<"\"group\"">>, WsId, <<"scope = 'workspace' AND status = 1">>),
        channel_count => count_rows(<<"channel">>, WsId, <<"scope = 'workspace' AND status = 1">>)
    }.

count_rows(Tb, WsId, ExtraWhere) ->
    Sql =
        <<"SELECT COUNT(*) AS count FROM ", Tb/binary, " WHERE workspace_id = $1 AND ",
            ExtraWhere/binary>>,
    case elib_pg:one(Sql, [WsId]) of
        {ok, #{<<"count">> := Count}} -> Count;
        _ -> 0
    end.

%% @doc 事务内主 Owner 转移（workspace.owner_id + 双角色调整由调用方完成）
-spec ws_transfer_tx(any(), integer(), integer()) -> ok | {error, term()}.
ws_transfer_tx(Conn, WsId, NewOwnerUid) ->
    workspace_repo:update_owner_tx(Conn, WsId, NewOwnerUid).

%% ===================================================================
%% Admin 运营管理查询（双体验 v2.5.2 WP7/T11b）
%% ===================================================================

%% @doc Admin 工作区分页列表（含 owner 用户摘要；keyword 模糊匹配名称）
%% 排序 created_at DESC,id DESC（稳定排序）；Size 上限 100。
-spec admin_page(integer(), integer(), binary() | all, binary()) ->
    {ok, map()} | {error, term()}.
admin_page(Page0, Size0, Status, Keyword) ->
    admin_page(Page0, Size0, Status, Keyword, 0).

%% @doc Admin 工作区分页列表（OrgId > 0 时服务端强制 Organization 过滤；
%% 企业菜单入口的 workspace 列表按组织维度收窄，query 参数仅表达 UI 状态）。
-spec admin_page(integer(), integer(), binary() | all, binary(), non_neg_integer()) ->
    {ok, map()} | {error, term()}.
admin_page(Page0, Size0, Status, Keyword, OrgId) ->
    Page = max(Page0, 1),
    Size = clamp(Size0, 1, 100),
    WsTb = workspace_repo:tablename(),
    UTb = user_repo:tablename(),
    {WhereSql, Params} = admin_page_where(Status, Keyword, OrgId),
    CountSql =
        <<"SELECT COUNT(*) AS count FROM ", WsTb/binary, " w", WhereSql/binary>>,
    Total =
        case elib_pg:one(CountSql, Params) of
            {ok, #{<<"count">> := C}} -> C;
            _ -> 0
        end,
    Offset = (Page - 1) * Size,
    DataSql = [
        <<"SELECT w.id, w.name, w.logo, w.owner_id, w.organization_id, w.status, w.branding,",
            " w.archived_at, w.archived_by, w.created_at, w.updated_at,",
            " u.nickname AS owner_nickname, u.account AS owner_account", " FROM ", WsTb/binary,
            " w LEFT JOIN ", UTb/binary, " u ON u.id = w.owner_id">>,
        WhereSql,
        <<" ORDER BY w.created_at DESC, w.id DESC LIMIT $">>,
        integer_to_binary(length(Params) + 1),
        <<" OFFSET $">>,
        integer_to_binary(length(Params) + 2)
    ],
    case elib_pg:query(DataSql, Params ++ [Size, Offset]) of
        {ok, Items} ->
            TotalPage =
                case Total > 0 of
                    true -> ((Total - 1) div Size) + 1;
                    false -> 0
                end,
            {ok, #{
                list => Items,
                page => Page,
                size => Size,
                total => Total,
                total_page => TotalPage
            }};
        {error, Reason} ->
            {error, Reason}
    end.

%% status= all | <<"active">> | <<"archived">>；keyword 非空时 name ILIKE（防注入走参数）；
%% OrgId > 0 时恒以 w.organization_id = $N 服务端过滤（无条件叠加，不信任 UI 状态）
-spec admin_page_where(binary() | all, binary(), non_neg_integer()) -> {binary(), [term()]}.
admin_page_where(all, Keyword, OrgId) when OrgId > 0, byte_size(Keyword) > 0 ->
    {<<" WHERE w.organization_id = $1 AND w.name ILIKE $2">>, [
        OrgId, <<"%", Keyword/binary, "%">>
    ]};
admin_page_where(all, _Keyword, OrgId) when OrgId > 0 ->
    {<<" WHERE w.organization_id = $1">>, [OrgId]};
admin_page_where(all, Keyword, _OrgId) when byte_size(Keyword) > 0 ->
    {<<" WHERE w.name ILIKE $1">>, [<<"%", Keyword/binary, "%">>]};
admin_page_where(all, _Keyword, _OrgId) ->
    {<<>>, []};
admin_page_where(Status, Keyword, OrgId) when OrgId > 0, byte_size(Keyword) > 0 ->
    {<<" WHERE w.status = $1 AND w.name ILIKE $2 AND w.organization_id = $3">>, [
        Status, <<"%", Keyword/binary, "%">>, OrgId
    ]};
admin_page_where(Status, _Keyword, OrgId) when OrgId > 0 ->
    {<<" WHERE w.status = $1 AND w.organization_id = $2">>, [Status, OrgId]};
admin_page_where(Status, Keyword, _OrgId) when byte_size(Keyword) > 0 ->
    {<<" WHERE w.status = $1 AND w.name ILIKE $2">>, [Status, <<"%", Keyword/binary, "%">>]};
admin_page_where(Status, _Keyword, _OrgId) ->
    {<<" WHERE w.status = $1">>, [Status]}.

%% @doc Organization → workspace id 真源解析（Admin 企业入口 O 维度过滤）。
%% repo 查询失败时返回 {error, _}，由 adm_enterprise_filter fail-closed 为零可见。
-spec admin_workspace_ids_by_organization(integer()) -> {ok, [integer()]} | {error, term()}.
admin_workspace_ids_by_organization(OrgId) ->
    workspace_repo:ids_by_organization(OrgId).

%% @doc 批量资源计数（projects/groups/channels/members；每类一条 GROUP BY，
%% 与页大小无关——避免逐行 COUNT 的 N+1）
-spec admin_batch_resource_counts([integer()]) -> map().
admin_batch_resource_counts([]) ->
    #{};
admin_batch_resource_counts(WsIds) ->
    IdsSql = join_int_ids(WsIds),
    #{
        <<"project_count">> => group_count(<<"project">>, <<"status = 'active'">>, IdsSql),
        <<"group_count">> =>
            group_count(<<"\"group\"">>, <<"scope = 'workspace' AND status = 1">>, IdsSql),
        <<"channel_count">> =>
            group_count(<<"channel">>, <<"scope = 'workspace' AND status = 1">>, IdsSql),
        <<"member_count">> =>
            group_count(<<"workspace_member">>, <<"status = 'active'">>, IdsSql)
    }.

group_count(Tb, ExtraWhere, IdsSql) ->
    Sql = [
        <<"SELECT workspace_id AS ws_id, COUNT(*) AS count FROM ", Tb/binary,
            " WHERE workspace_id IN (", IdsSql/binary, ") AND ", ExtraWhere/binary,
            " GROUP BY workspace_id">>
    ],
    case elib_pg:query(Sql, []) of
        {ok, Rows} ->
            maps:from_list([
                {maps:get(<<"ws_id">>, Row, 0), maps:get(<<"count">>, Row, 0)}
             || Row <- Rows
            ]);
        _ ->
            #{}
    end.

%% @doc 工作区归属资源清单（详情页展示；每类前 Limit 行）
-spec admin_resource_list(project | group | channel, integer(), integer()) ->
    {ok, [map()]} | {error, term()}.
admin_resource_list(project, WsId, Limit) ->
    Tb = project_repo:tablename(),
    elib_pg:query(
        [
            <<"SELECT id, name, status, owner_id, created_at FROM ", Tb/binary,
                " WHERE workspace_id = $1 ORDER BY created_at DESC, id DESC LIMIT $2">>
        ],
        [WsId, Limit]
    );
admin_resource_list(group, WsId, Limit) ->
    Tb = group_repo:tablename(),
    elib_pg:query(
        [
            <<"SELECT id, title, status, owner_uid, member_count, created_at FROM ", Tb/binary,
                " WHERE workspace_id = $1 AND scope = 'workspace'",
                " ORDER BY created_at DESC, id DESC LIMIT $2">>
        ],
        [WsId, Limit]
    );
admin_resource_list(channel, WsId, Limit) ->
    Tb = channel_repo:tablename(),
    elib_pg:query(
        [
            <<"SELECT id, name, status, creator_uid, subscriber_count, created_at FROM ", Tb/binary,
                " WHERE workspace_id = $1 AND scope = 'workspace'",
                " ORDER BY created_at DESC, id DESC LIMIT $2">>
        ],
        [WsId, Limit]
    ).

-spec join_int_ids([integer()]) -> binary().
join_int_ids(WsIds) ->
    elib_cnv:implode(<<",">>, [integer_to_binary(Id) || Id <- WsIds]).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

-spec normalize_request_id(term()) -> binary().
normalize_request_id(RequestId) when is_binary(RequestId), RequestId =/= <<>> ->
    elib_str:trunc(RequestId, 64);
normalize_request_id(_) ->
    <<>>.

-spec whitelist_fields(map()) -> map().
whitelist_fields(Fields) ->
    maps:filter(
        fun(K, V) ->
            lists:member(K, ?BRANDING_KEYS) andalso is_binary(V)
        end,
        Fields
    ).

%% 工作区行公共视图：branding 解码为对象（剥内部键）
-spec public_view(map()) -> map().
public_view(WS) when is_map(WS) ->
    case maps:find(<<"branding">>, WS) of
        {ok, Branding} when is_binary(Branding) ->
            WS#{<<"branding">> => branding_public_view(Branding)};
        _ ->
            WS
    end.

-spec clamp(integer(), integer(), integer()) -> integer().
clamp(Value, Min, Max) ->
    max(Min, min(Max, Value)).

%% 同事务撤销下属群、频道及父成员资格，供工作区与组织退出共用。
-spec remove_member_tx(any(), integer(), integer()) -> map().
remove_member_tx(Conn, WsId, TargetUid) ->
    ensure_removal_dependencies_tx(Conn, WsId, TargetUid),
    ok = msg_journal_workspace_member_revision:prepare_change_tx(Conn, WsId, TargetUid),
    %% 无冲突：先禁用下属 workspace 群成员（同事务，满足移除保护触发器）
    {ok, Affected} = workspace_member_repo:list_active_workspace_groups_of_user(
        Conn, WsId, TargetUid
    ),
    disable_groups_tx(Conn, TargetUid, Affected),
    RoleRevisions = prepare_departure_channel_roles(Conn, WsId, TargetUid),
    ok = channel_subscription_ds:prepare_workspace_departure_tx(Conn, WsId, TargetUid),
    Channels =
        case workspace_member_repo:remove_channels_tx(Conn, WsId, TargetUid) of
            {ok, Rows} -> Rows;
            {error, ChannelReason} -> throw({abort_tx, ChannelReason})
        end,
    lists:foreach(
        fun(#{<<"channel_id">> := Cid}) ->
            case maps:find(Cid, RoleRevisions) of
                {ok, Revision} ->
                    ok = channel_admin_ds:stage_removal_tx(Conn, Cid, TargetUid, Revision);
                error ->
                    throw({abort_tx, unprepared_channel_role_removal})
            end
        end,
        [Row || #{<<"admin_removed">> := true} = Row <- Channels]
    ),
    %% 再 removed 父关系（触发器在 COMMIT 校验无残留 active 下级）
    case workspace_member_repo:remove_tx(Conn, WsId, TargetUid) of
        ok -> ok;
        {error, RemoveReason} -> throw({abort_tx, RemoveReason})
    end,
    AffectedOut = [#{group_id => G} || #{<<"group_id">> := G} <- Affected],
    #{
        workspace_id => WsId,
        user_id => TargetUid,
        status => <<"removed">>,
        affected_groups => AffectedOut,
        affected_channels => [#{channel_id => C} || #{<<"channel_id">> := C} <- Channels]
    }.

prepare_departure_channel_roles(Conn, WsId, Uid) ->
    case workspace_member_repo:lock_departure_channel_roles_tx(Conn, WsId, Uid) of
        {ok, Rows} ->
            maps:from_list([
                {Cid, channel_admin_revision:prepare_tx(Conn, Cid, Uid)}
             || #{<<"channel_id">> := Cid} <- Rows
            ]);
        {error, Reason} ->
            throw({abort_tx, Reason})
    end.

%% 只能在事务提交成功后调用；回滚不改变实时成员与投递缓存。
-spec member_removed(map()) -> ok.
member_removed(#{user_id := Uid} = Result) ->
    Groups = maps:get(affected_groups, Result, []),
    lists:foreach(fun(#{group_id := Gid}) -> group_ds:leave(Uid, Gid) end, Groups),
    lists:foreach(
        fun(#{channel_id := Cid}) ->
            ok = observe_removed_channel_cache({channel_subs, Cid}),
            observe_removed_channel_cache({channel, Cid})
        end,
        maps:get(affected_channels, Result, [])
    ),
    imboy_domain_event:publish([{member_removed, Gid, Uid} || #{group_id := Gid} <- Groups]),
    ok.

%% The departure already committed. Observe each unavailable cache sync
%% without changing the remaining invalidations or the domain event.
-spec observe_removed_channel_cache({channel_subs | channel, term()}) -> ok.
observe_removed_channel_cache({Namespace, _} = Key) ->
    case imboy_cache:invalidate(Key) of
        ok ->
            ok;
        {error, sync_unavailable} ->
            ?WARN_LOG({workspace_removed_channel_cache_invalidation_unavailable, Namespace})
    end.

disable_groups_tx(Conn, Uid, Groups) ->
    lists:foreach(
        fun(#{<<"gm_id">> := Id, <<"group_id">> := Gid}) ->
            case workspace_member_repo:disable_group_member_tx(Conn, Id) of
                ok -> ok;
                {error, Reason} -> throw({abort_tx, Reason})
            end,
            group_member_ds:close_history_generation(Conn, Gid, Uid, <<"workspace_remove">>)
        end,
        Groups
    ).

ensure_removal_dependencies_tx(Conn, WsId, TargetUid) ->
    %% 冲突检查（同事务，防检查-移除间竞态；fail-closed）
    case workspace_member_repo:owned_projects_of_user(Conn, WsId, TargetUid) of
        {ok, [_ | _] = Projects} ->
            throw({abort_tx, {membership_conflict, #{owned_projects => Projects}}});
        {ok, []} ->
            ok;
        {error, Reason} ->
            throw({abort_tx, Reason})
    end,
    case workspace_member_repo:unfinished_tasks_of_user(Conn, WsId, TargetUid) of
        {ok, [_ | _] = Tasks} ->
            throw({abort_tx, {membership_conflict, #{unfinished_tasks => Tasks}}});
        {ok, []} ->
            ok;
        {error, Reason2} ->
            throw({abort_tx, Reason2})
    end,
    case workspace_member_repo:owned_groups_of_user(Conn, WsId, TargetUid) of
        {ok, []} -> ok;
        {ok, Groups} -> throw({abort_tx, {membership_conflict, #{owned_groups => Groups}}});
        {error, GroupReason} -> throw({abort_tx, GroupReason})
    end.

-spec remove_organization_memberships_tx(any(), integer(), integer()) -> [map()].
remove_organization_memberships_tx(Conn, OrgId, Uid) ->
    [
        remove_member_tx(Conn, WsId, Uid)
     || WsId <- organization_removal_workspaces_tx(Conn, OrgId, Uid)
    ].

ensure_organization_removal_dependencies_tx(Conn, OrgId, Uid) ->
    lists:foreach(
        fun(WsId) -> ensure_removal_dependencies_tx(Conn, WsId, Uid) end,
        organization_removal_workspaces_tx(Conn, OrgId, Uid)
    ).

organization_removal_workspaces_tx(Conn, OrgId, Uid) ->
    Rows =
        case workspace_member_repo:lock_organization_memberships_tx(Conn, OrgId, Uid) of
            {ok, Workspaces} -> Workspaces;
            {error, Reason} -> throw({abort_tx, Reason})
        end,
    case lists:any(fun(#{<<"owner_id">> := Owner}) -> Owner =:= Uid end, Rows) of
        true -> throw({abort_tx, {409, <<"请先移交工作区负责人，再退出企业或移除成员"/utf8>>}});
        false -> [WsId || #{<<"workspace_id">> := WsId} <- Rows]
    end.

groups(WorkspaceId, Limit) -> groups(WorkspaceId, Limit, <<>>).

%% W07.a（C2 工作区目录）：可选服务端 q（目录授权内 title ILIKE）。
groups(WorkspaceId, Limit, Q) ->
    groups(WorkspaceId, Limit, Q, 0).

%% W07.b（C2 工作区目录 cursor 协议）：BeforeId>0 为 keyset 上界。
groups(WorkspaceId, Limit, Q, BeforeId) ->
    group_repo:workspace_groups(WorkspaceId, Limit, Q, BeforeId).

member_groups(WorkspaceId, Uid, AfterId, Limit) ->
    group_repo:member_workspace_groups(WorkspaceId, Uid, AfterId, Limit).

member_groups(WorkspaceId, Uid, AfterId, Limit, Preview) ->
    member_groups(WorkspaceId, Uid, AfterId, Limit, Preview, <<>>).

%% W07.a（C2 成员群子集）：可选服务端 q（资格 SQL 内 title ILIKE）。
member_groups(WorkspaceId, Uid, AfterId, Limit, Preview, Q) ->
    group_repo:member_workspace_groups(WorkspaceId, Uid, AfterId, Limit, Preview, Q).

mark_group_read(Uid, GroupId, MsgIds) ->
    elib_pg:with_tx(fun(Conn) ->
        group_repo:mark_workspace_group_read(Conn, Uid, GroupId, MsgIds)
    end).
