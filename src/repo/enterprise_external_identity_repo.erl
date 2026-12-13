-module(enterprise_external_identity_repo).

-moduledoc "外部身份映射仓储层（迁移 00000136）。".
%%%
% enterprise_external_identity_repo 是外部身份映射仓储层（迁移 00000136，
% EPGZ-01 / plan-gz §5）。客户 OA 的 external_user_id <-> IMBoy active Human
% member 的唯一授权来源：sender_user_id 必须命中本表的 active 行。
%
% 表结构：enterprise_external_identity(id TSID PK, organization_id,
%   application_id, external_user_id, user_id, status active|removed, timestamps)；
%   双向唯一 (org, app, external_user_id) / (org, app, user_id)；
%   「active Human member」由复合 FK + trg_..._member_guard 触发器在 DB 层强制。
%%%

-export([
    tablename/0,
    next_id/0,
    list_tx/3,
    bind_tx/5,
    find_by_external_tx/4,
    resolve_tx/4,
    resolve_system_tx/4,
    active_human_snapshot_tx/5,
    prepare_user_deletion_tx/2,
    bind_system_tx/5,
    list_system_tx/3,
    unbind_tx/4,
    unbind_system_tx/4,
    unbind_user_tx/4,
    unbind_user_system_tx/4
]).

-include_lib("epgsql/include/epgsql.hrl").

-define(COLUMNS, <<
    "id, organization_id, application_id, external_user_id, user_id, status, "
    "created_at, updated_at"
>>).

%% ===================================================================
%% API functions
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"enterprise_external_identity">>).

-spec next_id() -> pos_integer().
next_id() ->
    elib_tsid:generate(enterprise_external_identity).

%% @doc 事务内绑定 external_user_id <-> user（INT-02）。
%% 同一身份只允许相同 user_id 幂等恢复；其他 user_id 返回 identity_already_mapped。
%% 目标不满足「同 Org active Human member」被触发器 23514 拒绝，
%% 归一 {error, invalid_member}；反向唯一 (org, app, user_id) 冲突（该 user 已绑
%% 到其他 external_user_id）归一 {error, user_already_mapped}。
-spec bind_tx(any(), integer(), integer(), binary(), integer()) ->
    {ok, map()} | {error, invalid_member | user_already_mapped | identity_already_mapped | term()}.
bind_tx(Conn, OrgId, AppId, ExternalUserId, UserId) when
    is_integer(OrgId), is_integer(AppId), is_binary(ExternalUserId), is_integer(UserId)
->
    ok = msg_journal_enterprise_identity_revision:prepare_change_tx(
        Conn, OrgId, application, AppId
    ),
    Tb = tablename(),
    Id = next_id(),
    Now = elib_dt:now(),
    Sql =
        <<"INSERT INTO ", Tb/binary, " AS existing",
            " (id, organization_id, application_id, external_user_id, user_id, status,",
            " created_at, updated_at)", " VALUES ($1, $2, $3, $4, $5, 'active', $6, $6)",
            " ON CONFLICT (organization_id, source_kind, source_id, external_user_id)",
            " DO UPDATE SET status = 'active', updated_at = EXCLUDED.updated_at",
            " WHERE existing.user_id = EXCLUDED.user_id", " RETURNING ", ?COLUMNS/binary>>,
    case elib_pg:query(Conn, Sql, [Id, OrgId, AppId, ExternalUserId, UserId, Now]) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, identity_already_mapped};
        {error, #error{code = <<"23514">>, extra = Extra}} ->
            case proplists:get_value(constraint_name, Extra) of
                <<"ck_eei_source_identity_conflict">> -> {error, identity_already_mapped};
                _ -> {error, invalid_member}
            end;
        {error, #error{code = <<"23505">>}} ->
            {error, user_already_mapped};
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 事务内按 external_user_id 取映射（任意状态；active 判定在调用方）。
-spec find_by_external_tx(any(), integer(), integer(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
find_by_external_tx(Conn, OrgId, AppId, ExternalUserId) when is_binary(ExternalUserId) ->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id = $1 AND application_id = $2",
            " AND external_user_id = $3 LIMIT 1">>,
    case elib_pg:query(Conn, Sql, [OrgId, AppId, ExternalUserId]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内批量按 external_user_id 列表解析 active 映射（INT-03）。
%% 只返回 active 行且仅在入参集合内（不支持全量导出）；SQL IN 占位符逐个参数化。
-spec resolve_tx(any(), integer(), integer(), [binary()]) ->
    {ok, [map()]} | {error, term()}.
resolve_tx(_Conn, _OrgId, _AppId, []) ->
    {ok, []};
resolve_tx(Conn, OrgId, AppId, ExternalUserIds) when is_list(ExternalUserIds) ->
    Placeholders = placeholders(ExternalUserIds, 3, <<>>),
    Params = [OrgId, AppId | ExternalUserIds],
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id = $1 AND application_id = $2 AND status = 'active'",
            " AND external_user_id IN (", Placeholders/binary, ")">>,
    elib_pg:query(Conn, Sql, Params).

%% BE08（F-6）：integration-system 作用域 resolve 读函数。BE04 只落 DB 层
%% （00000303/00000304 已加 integration_system_id 列与 source 唯一键），本卡
%% 补读路径。INT-09 system 态收件人解析作用域 =（organization_id,
%% integration_system_id）——仅本系统映射（contract draft OPEN-8 推荐：
%% 伪造他来源员工不可达，ADR-04 键含 source 维）。App 路径 resolve_tx/4 逐字不动。
-spec resolve_system_tx(any(), integer(), integer(), [binary()]) ->
    {ok, [map()]} | {error, term()}.
resolve_system_tx(_Conn, _OrgId, _SystemId, []) ->
    {ok, []};
resolve_system_tx(Conn, OrgId, SystemId, ExternalUserIds) when is_list(ExternalUserIds) ->
    Placeholders = placeholders(ExternalUserIds, 3, <<>>),
    Params = [OrgId, SystemId | ExternalUserIds],
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id = $1 AND integration_system_id = $2 AND status = 'active'",
            " AND external_user_id IN (", Placeholders/binary, ")">>,
    elib_pg:query(Conn, Sql, Params).

%% Account deletion removes mappings via the database's user DELETE trigger.
-spec prepare_user_deletion_tx(epgsql:connection(), pos_integer()) -> ok.
prepare_user_deletion_tx(Conn, User) ->
    Sql = <<
        "SELECT DISTINCT organization_id,source_kind,source_id"
        " FROM public.enterprise_external_identity WHERE user_id=$1 AND status='active'"
        " ORDER BY organization_id,source_kind,source_id"
    >>,
    case elib_pg:query(Conn, Sql, [User]) of
        {ok, Rows} -> lists:foreach(fun(Row) -> prepare_deletion_scope(Conn, Row) end, Rows);
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

prepare_deletion_scope(Conn, #{
    <<"organization_id">> := Org,
    <<"source_kind">> := <<"application">>,
    <<"source_id">> := Source
}) ->
    msg_journal_enterprise_identity_revision:prepare_change_tx(Conn, Org, application, Source);
prepare_deletion_scope(Conn, #{
    <<"organization_id">> := Org,
    <<"source_kind">> := <<"integration_system">>,
    <<"source_id">> := Source
}) ->
    msg_journal_enterprise_identity_revision:prepare_change_tx(
        Conn, Org, integration_system, Source
    ).

%% Read all recipient/delegated-sender facts in one PostgreSQL snapshot.
%% Scope includes the signed credential domain, even when numeric source IDs overlap.
-spec active_human_snapshot_tx(
    any(), pos_integer(), application | integration_system, pos_integer(), binary()
) ->
    {ok, pos_integer() | inactive} | {error, term()}.
active_human_snapshot_tx(Conn, Org, Domain, Source, External) when
    (Domain =:= application orelse Domain =:= integration_system),
    is_integer(Org),
    Org > 0,
    is_integer(Source),
    Source > 0,
    is_binary(External),
    byte_size(External) > 0
->
    Sql = <<
        "SELECT i.user_id FROM public.enterprise_external_identity i"
        " JOIN public.organization_member om ON om.organization_id = i.organization_id"
        " AND om.user_id = i.user_id"
        " JOIN public.\"user\" u ON u.id = i.user_id"
        " WHERE i.organization_id = $1 AND i.source_kind = $2 AND i.source_id = $3"
        " AND i.external_user_id = $4 AND i.status = 'active' AND om.status = 'active'"
        " AND u.account_type = 0 AND u.status = 1"
    >>,
    case elib_pg:query(Conn, Sql, [Org, atom_to_binary(Domain, utf8), Source, External]) of
        {ok, [#{<<"user_id">> := Uid}]} when is_integer(Uid), Uid > 0 -> {ok, Uid};
        {ok, []} -> {ok, inactive};
        {ok, _} -> {error, invalid_identity_snapshot};
        {error, _} = Error -> Error
    end;
active_human_snapshot_tx(_, _, _, _, _) ->
    {error, invalid_identity_scope}.

%% BE05（FP-05-4 对照表 INT-02 行）：ibs_ 域同构 bind——写 integration_system_id
%% FK（ck_eei_source_fk 恰一非空兜底），拒绝码与守卫与 App 同构（恢复原 user
%% 允许 / 换绑 identity_already_mapped / user 已绑他 ext 23505→
%% user_already_mapped；目标非 active Human member 触发器 23514→invalid_member，
%% ck_eei_source_identity_conflict 特例同 App）。ON CONFLICT 目标=source 唯一键
%% （BE04 已换键先例；source_kind/source_id GENERATED STORED 可用作冲突目标）。
%% 不借 App 行、不互读（uq_eei_source_org_ext 含 source 维，跨来源同 ext 为
%% 两行独立槽位=NEG-11 结构承载）。
-spec bind_system_tx(any(), integer(), integer(), binary(), integer()) ->
    {ok, map()} | {error, invalid_member | user_already_mapped | identity_already_mapped | term()}.
bind_system_tx(Conn, OrgId, SystemId, ExternalUserId, UserId) when
    is_integer(OrgId), is_integer(SystemId), is_binary(ExternalUserId), is_integer(UserId)
->
    ok = msg_journal_enterprise_identity_revision:prepare_change_tx(
        Conn, OrgId, integration_system, SystemId
    ),
    Tb = tablename(),
    Id = next_id(),
    Now = elib_dt:now(),
    Sql =
        <<"INSERT INTO ", Tb/binary, " AS existing",
            " (id, organization_id, integration_system_id, external_user_id, user_id,"
            " status, created_at, updated_at)", " VALUES ($1, $2, $3, $4, $5, 'active', $6, $6)",
            " ON CONFLICT (organization_id, source_kind, source_id, external_user_id)",
            " DO UPDATE SET status = 'active', updated_at = EXCLUDED.updated_at",
            " WHERE existing.user_id = EXCLUDED.user_id", " RETURNING ", ?COLUMNS/binary>>,
    case elib_pg:query(Conn, Sql, [Id, OrgId, SystemId, ExternalUserId, UserId, Now]) of
        {ok, [Row | _]} ->
            {ok, Row};
        {ok, []} ->
            {error, identity_already_mapped};
        {error, #error{code = <<"23514">>, extra = Extra}} ->
            case proplists:get_value(constraint_name, Extra) of
                <<"ck_eei_source_identity_conflict">> -> {error, identity_already_mapped};
                _ -> {error, invalid_member}
            end;
        {error, #error{code = <<"23505">>}} ->
            {error, user_already_mapped};
        {error, Reason} ->
            {error, Reason}
    end.

%% BE05（FP-05-4 INT-16 行）：ibs_ 域 list（含 removed 历史；Admin 治理面用）。
%% 上限 500 行同 App 口径。
-spec list_system_tx(any(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
list_system_tx(Conn, OrgId, SystemId) when is_integer(OrgId), is_integer(SystemId) ->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id = $1 AND integration_system_id = $2",
            " ORDER BY id LIMIT 500">>,
    elib_pg:query(Conn, Sql, [OrgId, SystemId]);
list_system_tx(_Conn, _OrgId, _SystemId) ->
    {error, badarg}.

%% BE05（FP-05-4 INT-15 行）：ibs_ 域同构 unbind（软删；恢复原 user 允许/
%% 换绑拒绝语义由 bind_system_tx 承接；removed 行保留历史；幂等 not_active）。
-spec unbind_system_tx(any(), integer(), integer(), binary()) ->
    ok | {error, not_found | not_active | term()}.
unbind_system_tx(Conn, OrgId, SystemId, ExternalUserId) when is_binary(ExternalUserId) ->
    ok = msg_journal_enterprise_identity_revision:prepare_change_tx(
        Conn, OrgId, integration_system, SystemId
    ),
    Now = elib_dt:now(),
    Sql =
        <<"UPDATE ", (tablename())/binary, " SET status = 'removed', updated_at = $1",
            " WHERE organization_id = $2 AND integration_system_id = $3",
            " AND external_user_id = $4 AND status = 'active'">>,
    case elib_pg:execute(Conn, Sql, [Now, OrgId, SystemId, ExternalUserId]) of
        {ok, 1} ->
            ok;
        {ok, 0} ->
            Sql2 =
                <<"SELECT 1 FROM ", (tablename())/binary,
                    " WHERE organization_id = $1 AND integration_system_id = $2",
                    " AND external_user_id = $3 LIMIT 1">>,
            case elib_pg:query(Conn, Sql2, [OrgId, SystemId, ExternalUserId]) of
                {ok, [_ | _]} -> {error, not_active};
                {ok, []} -> {error, not_found};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% BE05：ibs_ 域按 user_id 解除（成员离场路径同构；无 active 行返回 not_found）。
-spec unbind_user_system_tx(any(), integer(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
unbind_user_system_tx(Conn, OrgId, SystemId, UserId) when is_integer(UserId) ->
    ok = msg_journal_enterprise_identity_revision:prepare_change_tx(
        Conn, OrgId, integration_system, SystemId
    ),
    Now = elib_dt:now(),
    Sql =
        <<"UPDATE ", (tablename())/binary, " SET status = 'removed', updated_at = $1",
            " WHERE organization_id = $2 AND integration_system_id = $3",
            " AND user_id = $4 AND status = 'active'">>,
    case elib_pg:execute(Conn, Sql, [Now, OrgId, SystemId, UserId]) of
        {ok, Count} when is_integer(Count) -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 事务内列出某应用全部身份映射（含 removed 历史；Admin 治理面用）。
%% 上限 500 行防误拉全量；分页需求出现时再扩展。
-spec list_tx(any(), integer(), integer()) -> {ok, [map()]} | {error, term()}.
list_tx(Conn, OrgId, AppId) when is_integer(OrgId), is_integer(AppId) ->
    Sql =
        <<"SELECT ", ?COLUMNS/binary, " FROM ", (tablename())/binary,
            " WHERE organization_id = $1 AND application_id = $2", " ORDER BY id LIMIT 500">>,
    elib_pg:query(Conn, Sql, [OrgId, AppId]);
list_tx(_Conn, _OrgId, _AppId) ->
    {error, badarg}.

%% @doc 事务内解除映射（软删；幂等：非 active 返回 {error, not_active}）。
%% 解除后同一 external_user_id 只可经 bind_tx 恢复原用户；removed 行保留历史。
-spec unbind_tx(any(), integer(), integer(), binary()) ->
    ok | {error, not_found | not_active | term()}.
unbind_tx(Conn, OrgId, AppId, ExternalUserId) when is_binary(ExternalUserId) ->
    ok = msg_journal_enterprise_identity_revision:prepare_change_tx(
        Conn, OrgId, application, AppId
    ),
    Now = elib_dt:now(),
    Sql =
        <<"UPDATE ", (tablename())/binary, " SET status = 'removed', updated_at = $1",
            " WHERE organization_id = $2 AND application_id = $3",
            " AND external_user_id = $4 AND status = 'active'">>,
    case elib_pg:execute(Conn, Sql, [Now, OrgId, AppId, ExternalUserId]) of
        {ok, 1} ->
            ok;
        {ok, 0} ->
            case find_by_external_tx(Conn, OrgId, AppId, ExternalUserId) of
                {ok, _} -> {error, not_active};
                {error, not_found} -> {error, not_found};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 事务内按 user_id 解除映射（成员离场路径；幂等：无 active 行返回
%% {error, not_found}）。
-spec unbind_user_tx(any(), integer(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, term()}.
unbind_user_tx(Conn, OrgId, AppId, UserId) when is_integer(UserId) ->
    ok = msg_journal_enterprise_identity_revision:prepare_change_tx(
        Conn, OrgId, application, AppId
    ),
    Now = elib_dt:now(),
    Sql =
        <<"UPDATE ", (tablename())/binary, " SET status = 'removed', updated_at = $1",
            " WHERE organization_id = $2 AND application_id = $3",
            " AND user_id = $4 AND status = 'active'">>,
    case elib_pg:execute(Conn, Sql, [Now, OrgId, AppId, UserId]) of
        {ok, Count} when is_integer(Count) -> {ok, Count};
        {error, Reason} -> {error, Reason}
    end.

%% ===================================================================
%% Internal Functions
%% ===================================================================

%% @doc 生成 $3,$4,... 逐项占位符（$1/$2 是 org/app，external 从 $3 起）。
-spec placeholders([binary()], pos_integer(), binary()) -> binary().
placeholders([], _N, Acc) ->
    Acc;
placeholders([_ | Rest], N, <<>>) ->
    placeholders(Rest, N + 1, <<"$", (integer_to_binary(N))/binary>>);
placeholders([_ | Rest], N, Acc) when is_binary(Acc) ->
    Next = <<Acc/binary, ", $", (integer_to_binary(N))/binary>>,
    placeholders(Rest, N + 1, Next).
