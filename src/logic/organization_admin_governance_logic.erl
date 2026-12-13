-module(organization_admin_governance_logic).

-moduledoc "平台 Admin 组织治理尾段：注册审核（approve / reject）、治理审计事务写入、组织存在门与统一 abort。".

%% 从 organization_admin_logic 归位（PG30 尺寸棘轮）；该模块单向依赖本模块，
%% admin_review 的对外入口仍经 organization_admin_logic:admin_review/4。
-export([admin_review/4, audit_governance_tx/6, org_exists/1, abort/2]).

-include("log.hrl").

%% ===================================================================
%% 写：注册审核 approve / reject（00000155；CAS 仅 pending 行生效——
%% 并发审核/重复点击幂等收敛，0 行归一 409「非待审核状态」）。
%% reject 的 reason 仅入审计 detail，不写组织行（状态机单真源）。
%% ===================================================================

-spec admin_review(integer(), integer(), approve | reject, map()) ->
    {ok, map()} | {error, {integer(), binary()}}.
admin_review(AdmUserId, OrgId, Action, AuditCtx) when
    is_integer(OrgId), OrgId > 0, Action =:= approve; Action =:= reject
->
    TargetStatus =
        case Action of
            approve -> <<"active">>;
            reject -> <<"rejected">>
        end,
    Tx = fun(Conn) ->
        case organization_lifecycle_pg:lock_organization_tx(Conn, OrgId) of
            {ok, #{<<"status">> := <<"pending">>}} ->
                ok;
            {ok, #{<<"status">> := <<"active">>}} ->
                abort(409, <<"Organization 已是审核通过状态"/utf8>>);
            {ok, #{<<"status">> := <<"rejected">>}} ->
                abort(409, <<"Organization 已被驳回（终态）"/utf8>>);
            {ok, #{<<"status">> := <<"archived">>}} ->
                abort(409, <<"Organization 已归档，无待审核事项"/utf8>>);
            {error, not_found} ->
                abort(404, <<"Organization 不存在"/utf8>>);
            {error, Reason1} ->
                throw({abort_tx, {internal, Reason1}})
        end,
        case organization_lifecycle_pg:set_review_status_tx(Conn, OrgId, TargetStatus) of
            {ok, 1} ->
                ok = audit_governance_tx(
                    Conn,
                    AdmUserId,
                    case Action of
                        approve -> <<"approve">>;
                        reject -> <<"reject">>
                    end,
                    OrgId,
                    review_detail(Action, AuditCtx),
                    AuditCtx
                ),
                {ok, changed};
            {ok, 0} ->
                %% 锁行后仍 0 行：理论不可达（防御），按并发已处理归一
                abort(409, <<"Organization 不在待审核状态"/utf8>>);
            {error, Reason2} ->
                throw({abort_tx, {internal, Reason2}})
        end
    end,
    case elib_pg:with_tx(Tx) of
        {ok, changed} ->
            _ = ?INFO_LOG([organization_admin_reviewed, Action, OrgId]),
            {ok, #{organization_id => OrgId, status => TargetStatus, changed => true}};
        {error, {Code, Msg}} when is_integer(Code), is_binary(Msg) ->
            {error, {Code, Msg}};
        {error, Reason} ->
            _ = ?ERROR_LOG([organization_admin_review_failed, Action, OrgId, Reason]),
            {error, {500, <<"审核操作失败，请稍后重试"/utf8>>}};
        {rollback, Reason} ->
            _ = ?ERROR_LOG([organization_admin_review_failed, Action, OrgId, Reason]),
            {error, {500, <<"审核操作失败，请稍后重试"/utf8>>}}
    end;
admin_review(_, _, _, _) ->
    {error, {400, <<"审核参数无效"/utf8>>}}.

%% reject 可带 reason（handler 从 body 提取放 AuditCtx.reason）；approve 无 extra。
review_detail(reject, AuditCtx) ->
    case maps:get(reason, AuditCtx, undefined) of
        Reason when is_binary(Reason), byte_size(Reason) > 0 ->
            #{<<"reason">> => Reason};
        _ ->
            #{}
    end;
review_detail(approve, _AuditCtx) ->
    #{}.

%% ===================================================================
%% 内部
%% ===================================================================

%% 平台治理审计（事务内；CP-ASSET-05）：与业务写共用同一 Conn 提交。
%% 审计能静默丢失等于「治理写做了却没人知道是谁做的」，属治理链路完整性要求，
%% 故这里不做任何错误吞没（镜像 EADM-01 audit_create_tx 范式）：
%% 写入失败 throw({abort_tx, {audit_failed, Reason}}) ⇒ elib_pg 回滚整个事务，
%% 业务写一并回滚（验收 CP-ASSET-A10）。
%%
%% action 传短名（如 <<"archive">>），DB action 列写 <<"organization_archive">>、
%% detail 基础键与迁移前 handler 弱审计完全一致（organization_id + action + Extra）。
-spec audit_governance_tx(term(), integer(), binary(), integer(), map(), map()) -> ok.
audit_governance_tx(Conn, AdmUserId, Action, OrgId, Extra, AuditCtx) ->
    Detail = maps:merge(
        #{
            <<"organization_id">> => OrgId,
            <<"action">> => Action
        },
        Extra
    ),
    case
        adm_operation_log_ds:insert_tx(
            Conn,
            AdmUserId,
            <<"organization_", Action/binary>>,
            OrgId,
            <<"organization">>,
            Detail,
            maps:get(ip, AuditCtx, undefined)
        )
    of
        ok -> ok;
        {error, Reason} -> throw({abort_tx, {audit_failed, Reason}})
    end.

-spec org_exists(integer()) -> boolean().
org_exists(OrgId) ->
    case elib_pg:one(<<"SELECT id FROM organization WHERE id = $1">>, [OrgId]) of
        {ok, #{<<"id">> := _}} ->
            true;
        _ ->
            false
    end.

-spec abort(integer(), binary()) -> no_return().
abort(Code, Msg) ->
    throw({abort_tx, {Code, Msg}}).
