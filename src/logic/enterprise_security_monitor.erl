%%% @doc 企业安全监控事件（SEC-13 / P10）：只产生结构化告警日志，不阻塞业务。
%%% 部署侧 Loki/Prometheus 规则按 `enterprise_security_alert` 聚合告警。
-module(enterprise_security_monitor).

-export([int02_mapped/4, existing_admin_granted/5, admin_approval_required/4]).

-include("log.hrl").

-define(BURST_WINDOW, <<"5 minutes">>).
-define(BURST_TAB, enterprise_security_monitor_burst).

%% @doc INT-02 映射成功后调用：同一 OA 5 分钟窗口映射量超过阈值即告警。
%% 使用本节点 ETS 计数，避免每次映射都扫描 identity 表；多节点各自计数。
-spec int02_mapped(any(), term(), integer(), integer()) -> ok.
int02_mapped(_Conn, {application, AppId}, OrgId, UserId) ->
    burst(<<"application">>, AppId, OrgId, UserId);
int02_mapped(_Conn, {integration_system, SystemId}, OrgId, UserId) ->
    burst(<<"integration_system">>, SystemId, OrgId, UserId);
int02_mapped(_Conn, _Dims, _OrgId, _UserId) ->
    ok.

burst(Kind, SourceId, OrgId, UserId) ->
    try
        ensure_burst_table(),
        Bucket = erlang:system_time(second) div 300,
        Key = {Kind, SourceId, Bucket},
        Count = ets:update_counter(?BURST_TAB, Key, {2, 1}, {Key, 0}),
        AlertKey = {alerted, Kind, SourceId, Bucket},
        case Count >= threshold() andalso ets:insert_new(?BURST_TAB, {AlertKey, true}) of
            true ->
                ?WARN_LOG(
                    {enterprise_security_alert, int02_mapping_burst, #{
                        organization_id => OrgId,
                        source_kind => Kind,
                        source_id => SourceId,
                        user_id => UserId,
                        window => ?BURST_WINDOW,
                        count => Count
                    }}
                );
            false ->
                ok
        end
    catch
        _Class:Reason ->
            ?WARN_LOG({enterprise_security_monitor_failed, int02_mapped, Reason}),
            ok
    end.

ensure_burst_table() ->
    case ets:whereis(?BURST_TAB) of
        undefined ->
            try
                _ = ets:new(?BURST_TAB, [named_table, public, set, {write_concurrency, true}]),
                ok
            catch
                error:badarg -> ok
            end;
        _ ->
            ok
    end.

threshold() ->
    case application:get_env(imboy, enterprise_int02_burst_threshold, 50) of
        N when is_integer(N), N > 0 -> N;
        _ -> 50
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
        _Class:Reason ->
            ?WARN_LOG({enterprise_security_monitor_failed, existing_admin_granted, Reason}),
            ok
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
