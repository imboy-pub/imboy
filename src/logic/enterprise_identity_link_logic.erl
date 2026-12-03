-module(enterprise_identity_link_logic).

-moduledoc "跨来源可信关联确认流语义层（FP-05-2/FP-05-3；ADR-000-15 adm 聚合平面）。".
%%%
% 语义层职责（freeze FP-05-2 §冻结建议 #4：internal 语义层=schema/守卫/审计/负例；
% GI-29（申请态查询）/GI-30（adm 确认）★草案号 provisional，终号 INT01 冻结）：
%
% 红线（ADR-03 / ADR-000-15）：确认/撤销类权限写操作**只能**由 adm 会话面
% 触发——/api/internal HMAC 端点不得暴露或触发确认动作（本模块仅被 adm
% handler 调用；internal 侧零挂点）。
%
% 证据集（PRD/审计结构化字段，零迁移部分）：双侧映射行引用（system_id +
% external_user_id + eei 行 id——「现存映射行即控制权事实」freeze v0.9 口径）
% + confirmed_by_adm_user_id + 时间戳（审计 detail 与行列双落点）。
%
% 幂等/单向（FP-05-3）：
%   * 重复提交同对（confirmed 态）→ 幂等返回已有关联（零新审计行）；
%   * 撤销后同对不可原样重建 → one_way_non_rebuildable（重建须全新双端
%     确认+新审计=须先有新的双侧映射事实，本表 uq_esil_pair 永久占用对槽）；
%   * 不引入一次性凭证（确认权限来源=adm 会话）。
%
% 对规范化：left/right 按 (system_id) 严格升序规范化（ck_esil_canonical），
% (A,B) 与 (B,A) 同对；同系统对被 CHECK 结构性拒绝（跨来源限定）。
%
% 与映射链零耦合：本模块**不写** enterprise_external_identity/person 行、
% resolve/bind 永不读取本表（NEG-11 映射不合并；本表=治理/审计记录）。
%%%

-export([
    confirm_link_tx/7,
    revoke_link_tx/4,
    list_links_tx/2
]).

-define(MAX_EXTERNAL_ID_LEN, 256).

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc GI-30（provisional）：adm 确认跨来源关联。
%% 输入双侧 (system_id, external_user_id)；双侧映射行必须 active（控制权
%% 事实=现存映射行）。重复提交同对 confirmed → 幂等 {ok, Row, idempotent}；
%% 撤销后同对 → {error, one_way_non_rebuildable}。
-spec confirm_link_tx(any(), integer(), integer(), binary(), integer(), binary(), integer() | null) ->
    {ok, map(), created | idempotent}
    | {error, {binary(), term()} | one_way_non_rebuildable | term()}.
confirm_link_tx(Conn, OrgId, SysA, ExtA, SysB, ExtB, AdmUserId) when
    is_integer(OrgId),
    is_integer(SysA),
    is_integer(SysB),
    AdmUserId =:= null orelse is_integer(AdmUserId)
->
    case {validate_ext(ExtA), validate_ext(ExtB)} of
        {ok, ok} ->
            case SysA =/= SysB of
                false ->
                    {error, {<<"invalid_request">>, same_source_link_denied}};
                true ->
                    case
                        {
                            active_mapping(Conn, OrgId, SysA, ExtA),
                            active_mapping(Conn, OrgId, SysB, ExtB)
                        }
                    of
                        {{ok, MapA}, {ok, MapB}} ->
                            {LeftSys, LeftExt, LeftEei, RightSys, RightExt, RightEei} =
                                canonical(SysA, ExtA, eei_id(MapA), SysB, ExtB, eei_id(MapB)),
                            %% FP-05-2/3：预检既有对——confirmed=幂等返回已
                            %% 有关联；revoked=单向不可原样重建。主路径零预期
                            %% SQL 错误（同 tx 内错误会 abort 整个事务，破坏
                            %% 同刻其他腿）。
                            case
                                enterprise_source_identity_link_repo:find_pair_tx(
                                    Conn, OrgId, LeftSys, LeftExt, RightSys, RightExt
                                )
                            of
                                {ok, #{<<"status">> := <<"confirmed">>} = Row} ->
                                    {ok, Row, idempotent};
                                {ok, #{<<"status">> := <<"revoked">>}} ->
                                    {error, one_way_non_rebuildable};
                                {error, not_found} ->
                                    case
                                        enterprise_source_identity_link_repo:insert_confirmed_tx(
                                            Conn,
                                            OrgId,
                                            LeftSys,
                                            LeftExt,
                                            LeftEei,
                                            RightSys,
                                            RightExt,
                                            RightEei,
                                            AdmUserId
                                        )
                                    of
                                        {ok, Row} ->
                                            case
                                                audit_link(
                                                    Conn,
                                                    OrgId,
                                                    <<"identity.link.confirmed">>,
                                                    Row,
                                                    AdmUserId
                                                )
                                            of
                                                ok ->
                                                    {ok, Row, created};
                                                {error, AuditReason} ->
                                                    {error,
                                                        {<<"internal_error">>,
                                                            {audit, AuditReason}}}
                                            end;
                                        {error, pair_exists} ->
                                            %% 并发竞态（两 adm 同刻确认同对）：
                                            %% with_tx 回滚后 adm 重试即见幂等态
                                            {error, {<<"internal_error">>, pair_exists_race}}
                                    end;
                                {error, Reason} ->
                                    {error, {<<"internal_error">>, Reason}}
                            end;
                        {{error, not_found}, _} ->
                            {error, {<<"resource_not_found">>, {mapping_not_found, SysA, ExtA}}};
                        {_, {error, not_found}} ->
                            {error, {<<"resource_not_found">>, {mapping_not_found, SysB, ExtB}}};
                        {{error, Reason}, _} ->
                            {error, {<<"internal_error">>, Reason}};
                        {_, {error, Reason}} ->
                            {error, {<<"internal_error">>, Reason}}
                    end
            end;
        {{error, _} = E, _} ->
            {error, {<<"invalid_request">>, E}};
        {_, {error, _} = E} ->
            {error, {<<"invalid_request">>, E}}
    end;
confirm_link_tx(_Conn, _OrgId, _SysA, _ExtA, _SysB, _ExtB, _AdmUserId) ->
    {error, {<<"invalid_request">>, input_not_map}}.

%% @doc GI-30 撤销面（provisional，同族）：confirmed→revoked 单向；
%% 已 revoked → not_confirmed（幂等事实口径）。
-spec revoke_link_tx(any(), integer(), integer(), integer() | null) ->
    {ok, map()} | {error, {binary(), term()} | term()}.
revoke_link_tx(Conn, OrgId, LinkId, AdmUserId) when
    is_integer(OrgId), is_integer(LinkId)
->
    case enterprise_source_identity_link_repo:find_by_id_tx(Conn, LinkId) of
        {ok, #{<<"organization_id">> := OrgId}} ->
            case enterprise_source_identity_link_repo:revoke_tx(Conn, LinkId, AdmUserId) of
                {ok, Row} ->
                    case audit_link(Conn, OrgId, <<"identity.link.revoked">>, Row, AdmUserId) of
                        ok ->
                            {ok, Row};
                        {error, AuditReason} ->
                            {error, {<<"internal_error">>, {audit, AuditReason}}}
                    end;
                {error, not_confirmed} ->
                    {error, {<<"resource_conflict">>, link_not_confirmed}};
                {error, not_found} ->
                    {error, {<<"resource_not_found">>, link_not_found}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {ok, _OtherOrg} ->
            {error, {<<"organization_boundary_violation">>, link_not_found}};
        {error, not_found} ->
            {error, {<<"resource_not_found">>, link_not_found}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end;
revoke_link_tx(_Conn, _OrgId, _LinkId, _AdmUserId) ->
    {error, {<<"invalid_request">>, invalid_link_id}}.

%% @doc GI-29（provisional）：org 关联清单（confirmed/revoked 状态查询）。
-spec list_links_tx(any(), integer()) -> {ok, [map()]} | {error, {binary(), term()}}.
list_links_tx(Conn, OrgId) when is_integer(OrgId) ->
    enterprise_source_identity_link_repo:list_by_org_tx(Conn, OrgId);
list_links_tx(_Conn, _OrgId) ->
    {error, {<<"invalid_request">>, invalid_org_id}}.

%%%===================================================================
%%% Internal
%%%===================================================================

validate_ext(E) when is_binary(E), byte_size(E) > 0, byte_size(E) =< ?MAX_EXTERNAL_ID_LEN ->
    ok;
validate_ext(_) ->
    {error, invalid_external_id}.

%% 控制权事实=现存映射行（freeze v0.9 口径）：双侧映射 active 行引用即证据。
active_mapping(Conn, OrgId, SystemId, Ext) ->
    case enterprise_external_identity_repo:resolve_system_tx(Conn, OrgId, SystemId, [Ext]) of
        {ok, [Row | _]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

eei_id(MapRow) ->
    maps:get(<<"id">>, MapRow).

%% 对规范化：(system_id) 严格升序（ck_esil_canonical 同构）。
canonical(SysA, ExtA, EeiA, SysB, ExtB, EeiB) when SysA < SysB ->
    {SysA, ExtA, EeiA, SysB, ExtB, EeiB};
canonical(SysA, ExtA, EeiA, SysB, ExtB, EeiB) when SysA > SysB ->
    {SysB, ExtB, EeiB, SysA, ExtA, EeiA}.

%% adm 会话审计（镜像 enterprise_integration_admin_logic append_audit 形态：
%% adm_user 非租户 user → actor_user_id=null，归因靠 actor_role+detail）。
-spec audit_link(any(), integer(), binary(), map(), integer() | null) ->
    ok | {error, term()}.
audit_link(Conn, OrgId, Action, Row, AdmUserId) ->
    Detail =
        #{
            <<"link_id">> => maps:get(<<"id">>, Row, null),
            <<"left_integration_system_id">> =>
                maps:get(<<"left_integration_system_id">>, Row, null),
            <<"left_external_user_id">> => maps:get(<<"left_external_user_id">>, Row, null),
            <<"left_external_identity_id">> =>
                maps:get(<<"left_external_identity_id">>, Row, null),
            <<"right_integration_system_id">> =>
                maps:get(<<"right_integration_system_id">>, Row, null),
            <<"right_external_user_id">> => maps:get(<<"right_external_user_id">>, Row, null),
            <<"right_external_identity_id">> =>
                maps:get(<<"right_external_identity_id">>, Row, null),
            <<"status">> => maps:get(<<"status">>, Row, null),
            <<"adm_user_id">> =>
                case AdmUserId of
                    undefined -> null;
                    null -> null;
                    N when is_integer(N) -> N
                end,
            <<"correlation_id">> => null
        },
    enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
        resource_type => <<"enterprise_source_identity_link">>,
        resource_id => maps:get(<<"id">>, Row, null),
        action => Action,
        actor_user_id => null,
        actor_role => <<"platform_admin">>,
        detail => Detail
    }),
    ok.
