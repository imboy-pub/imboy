-module(organization_resource_access_repo).
-moduledoc "Live parent eligibility for Human workspace resources; no membership mutation or cached decisions.".
-export([
    workspace_predicate_sql/2,
    resource_predicate_sql/3,
    group_predicate_sql/2,
    workspace_parent_allowed/2,
    channel_predicate_sql/2,
    channel_allowed/2,
    channel_allowed_strict/2
]).

%% Expressions are fixed identifiers/placeholders from source, never user input.
%% Match the existing attachment policy: personal workspaces keep their own
%% membership model; organization resources require a live organization member.
%% Archived workspaces remain readable. Normal resource roles still apply.
workspace_predicate_sql(WorkspaceExpr, UidExpr) ->
    <<
        "EXISTS (SELECT 1 FROM public.workspace ra_ws "
        "LEFT JOIN public.organization ra_org ON ra_org.id=ra_ws.organization_id "
        "LEFT JOIN public.organization_member ra_om ON ra_om.organization_id=ra_org.id "
        "AND ra_om.user_id=",
        UidExpr/binary,
        " AND ra_om.status='active' "
        "WHERE ra_ws.id=",
        WorkspaceExpr/binary,
        " AND ra_ws.status IN ('active','archived') "
        %% D1（C11-03 回归）：pending 建企（GZAPP-08/09）与 live access 谓词
        %% （OA 停用强制）同事务冲突——APP 建企事务内 org 仍为 pending，owner
        %% 生成默认 Workspace 模板（建群→join_group→eligible_tx）被 'active'
        %% 硬要求整体回滚。放行分支=「pending 且 owner 本人」，且 ra_om join
        %% 条件已含 ra_om.status='active'——owner 被停用时 ra_om 不匹配、放行
        %% 不成立，OA 停用强制语义不回退；rejected/archived 不在放行分支。
        "AND (ra_ws.organization_id IS NULL OR ((ra_org.status='active' AND ra_om.user_id=",
        UidExpr/binary,
        ") OR (ra_org.status='pending' AND ra_org.owner_id=",
        UidExpr/binary,
        " AND ra_om.role='owner'))) AND (EXISTS (SELECT 1 FROM public.workspace_member ra_wm "
        "WHERE ra_wm.workspace_id=ra_ws.id AND ra_wm.user_id=",
        UidExpr/binary,
        " AND ra_wm.status='active') OR ra_om.role IN ('owner','admin')))"
    >>.

resource_predicate_sql(ScopeExpr, WorkspaceExpr, UidExpr) ->
    Workspace = workspace_predicate_sql(WorkspaceExpr, UidExpr),
    <<"((", ScopeExpr/binary, "='personal' AND ", WorkspaceExpr/binary, " IS NULL) OR (",
        ScopeExpr/binary, "='workspace' AND ", Workspace/binary, "))">>.

group_predicate_sql(GroupExpr, UidExpr) ->
    Resource = resource_predicate_sql(<<"ra_group.scope">>, <<"ra_group.workspace_id">>, UidExpr),
    <<"EXISTS (SELECT 1 FROM public.\"group\" ra_group WHERE ra_group.id=", GroupExpr/binary,
        " AND ", Resource/binary, ")">>.

%% Join codes may add workspace membership, so they check the parent without
%% requiring a pre-existing workspace role. Existing relations stay untouched.
workspace_parent_allowed(WsId, Uid) ->
    Sql = <<
        "SELECT EXISTS(SELECT 1 FROM public.workspace w "
        "LEFT JOIN public.organization o ON o.id=w.organization_id "
        "LEFT JOIN public.organization_member m ON m.organization_id=o.id "
        "AND m.user_id=$2 AND m.status='active' WHERE w.id=$1 "
        "AND (w.organization_id IS NULL OR (o.status='active' AND m.user_id=$2))) AS allowed"
    >>,
    case elib_pg:one(Sql, [WsId, Uid]) of
        {ok, #{<<"allowed">> := true}} -> true;
        _ -> false
    end.

channel_predicate_sql(ChannelExpr, UidExpr) ->
    Resource = resource_predicate_sql(
        <<"ra_channel.scope">>, <<"ra_channel.workspace_id">>, UidExpr
    ),
    <<"EXISTS (SELECT 1 FROM public.channel ra_channel WHERE ra_channel.id=", ChannelExpr/binary,
        " AND ", Resource/binary, ")">>.

channel_allowed(ChannelId, Uid) ->
    Predicate = channel_predicate_sql(<<"$1">>, <<"$2">>),
    case elib_pg:one(<<"SELECT ", Predicate/binary, " AS allowed">>, [ChannelId, Uid]) of
        {ok, #{<<"allowed">> := true}} -> true;
        _ -> false
    end.

%% @doc 与 channel_allowed/2 同谓词，但查询失败/行形态异常返回 {error, Reason}
%% 而非折叠成 false（调用方见 micro_community_access_ds 投递资格 strict 链；
%% 折叠会把存储抖动伪装成拒绝，配不可逆 ACK 标记会永久丢单设备投递）。
-spec channel_allowed_strict(integer(), integer()) -> {ok, boolean()} | {error, term()}.
channel_allowed_strict(ChannelId, Uid) ->
    Predicate = channel_predicate_sql(<<"$1">>, <<"$2">>),
    case elib_pg:one(<<"SELECT ", Predicate/binary, " AS allowed">>, [ChannelId, Uid]) of
        {ok, #{<<"allowed">> := Allowed}} when is_boolean(Allowed) -> {ok, Allowed};
        {ok, Other} -> {error, {unexpected_channel_allowed_row, Other}};
        {error, Reason} -> {error, Reason}
    end.
