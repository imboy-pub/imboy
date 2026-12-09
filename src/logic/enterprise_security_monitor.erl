%%% @doc 企业安全监控事件（SEC-13 / P10）：只产生结构化告警日志，不阻塞业务。
%%% 部署侧 Loki/Prometheus 规则按 `enterprise_security_alert` 聚合告警。
-module(enterprise_security_monitor).

-export([int02_mapped/4, existing_admin_granted/5, admin_approval_required/4]).

-include("log.hrl").

-define(BURST_WINDOW, <<"5 minutes">>).
-define(ESCALATION_WINDOW, <<"10 minutes">>).

%% @doc INT-02 映射成功后调用：同一 OA 5 分钟内映射量超过阈值即告警。
-spec int02_mapped(any(), term(), integer(), integer()) -> ok.
int02_mapped(Conn, {application, AppId}, OrgId, UserId) ->
    burst(Conn, <<"application_id">>, AppId, OrgId, UserId);
int02_mapped(Conn, {integration_system, SystemId}, OrgId, UserId) ->
    burst(Conn, <<"integration_system_id">>, SystemId, OrgId, UserId);
int02_mapped(_Conn, _Dims, _OrgId, _UserId) ->
    ok.

burst(Conn, Column, SourceId, OrgId, UserId) ->
    try
        Sql = iolist_to_binary([
            <<"SELECT count(*)::int AS n FROM enterprise_external_identity">>,
            <<" WHERE organization_id=$1 AND ">>,
            Column,
            <<"=$2 AND created_at > clock_timestamp() - interval '5 minutes'">>
        ]),
        case elib_pg:query(Conn, Sql, [OrgId, SourceId]) of
            {ok, [#{<<"n">> := N}]} when N >= 50 ->
                ?WARN_LOG(
                    {enterprise_security_alert, int02_mapping_burst, #{
                        organization_id => OrgId,
                        source_id => SourceId,
                        user_id => UserId,
                        window => ?BURST_WINDOW,
                        count => N
                    }}
                );
            _ ->
                ok
        end
    catch
        _:_ -> ok
    end.

%% @doc 存量账号被 OA 授予 admin：映射后 10 分钟内提权 → 更强告警。
-spec existing_admin_granted(any(), integer(), integer(), binary(), integer()) -> ok.
existing_admin_granted(Conn, OrgId, UserId, Kind, SourceId) ->
    try
        Sql = iolist_to_binary([
            <<"SELECT (max(created_at) IS NOT NULL AND max(created_at) > clock_timestamp()">>,
            <<" - interval '10 minutes') AS recent FROM enterprise_external_identity">>,
            <<" WHERE organization_id=$1 AND ">>,
            source_column(Kind),
            <<"=$2 AND user_id=$3 AND status='active'">>
        ]),
        Event =
            case elib_pg:query(Conn, Sql, [OrgId, SourceId, UserId]) of
                {ok, [#{<<"recent">> := true}]} -> mapping_then_escalation;
                _ -> existing_account_admin_granted
            end,
        ?WARN_LOG(
            {enterprise_security_alert, Event, #{
                organization_id => OrgId,
                user_id => UserId,
                source_kind => Kind,
                source_id => SourceId
            }}
        )
    catch
        _:_ -> ok
    end.

%% @doc 可选 C：存量账号 admin 授权被本地策略拦下，记录告警事件。
-spec admin_approval_required(integer(), integer(), binary(), integer()) -> ok.
admin_approval_required(OrgId, UserId, Kind, SourceId) ->
    ?WARN_LOG(
        {enterprise_security_alert, admin_approval_required, #{
            organization_id => OrgId,
            user_id => UserId,
            source_kind => Kind,
            source_id => SourceId
        }}
    ).

source_column(<<"application">>) -> <<"application_id">>;
source_column(_) -> <<"integration_system_id">>.
