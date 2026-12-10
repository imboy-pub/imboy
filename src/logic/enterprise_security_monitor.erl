%%% @doc 企业安全监控事件（SEC-13 / P10 + Final-Closeout INT-57 探测防护）：
%%% 只产生结构化告警日志与 elib_metric 计数器，不阻塞业务。
%%% 部署侧 Loki 按 `enterprise_security_alert` 聚合；Prometheus 按
%%% `enterprise_alert_*_total` / `enterprise_int57_*_total` 序列配置规则。
-module(enterprise_security_monitor).

-export([int02_mapped/4, existing_admin_granted/5, admin_approval_required/4]).
-export([provision_outcomes/5, boot_install/0]).

-include("log.hrl").

-define(BURST_WINDOW, <<"5 minutes">>).
-define(BURST_TAB, enterprise_security_monitor_burst).
-define(PROBE_THRESHOLD_ENV, enterprise_int57_probe_threshold).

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
                note_alert(int02_mapping_burst),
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

%% @doc 启动期建表（imboy_app 装配）：named ETS 归属 boot 长命进程，计数才能
%% 跨请求累积。请求路径 ensure_burst_table 兜底保留，但短命请求进程建表会在
%% 进程退出时连带删表（PARAM-023 实证），boot 装配是正确归属。
-spec boot_install() -> ok.
boot_install() ->
    ensure_burst_table().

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
        note_alert(Event),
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
    try
        note_alert(admin_approval_required),
        ?WARN_LOG(
            {enterprise_security_alert, admin_approval_required, #{
                organization_id => OrgId,
                user_id => UserId,
                source_kind => Kind,
                source_id => SourceId
            }}
        )
    catch
        _Class:Reason ->
            ?WARN_LOG({enterprise_security_monitor_failed, admin_approval_required, Reason}),
            ok
    end.

%% @doc INT-57 逐批结局计数（SEC-10 手机号存在性探测防护，Final-Closeout）：
%% `link_required` 是「该手机号已有 IMBoy 账号」的存在性 oracle（SEC-10 属主
%% 决策保留 user_id，防护=配额+监控）；`mobile_ambiguous` 同样泄露同号多账号
%% 事实。对每个 (outcome, source, org) 做 5 分钟窗口计数，超阈值发
%% `int57_*_burst` 告警；同时递增 elib_metric 计数器供 Prometheus 规则
%% `increase()` 使用。节点本地计数（与 int02 同语义，多节点各自计数）。
%% 批内 TX 回滚会留下少量多计数——监控方向宁可误报不漏报，接受。
-spec provision_outcomes(binary(), integer(), integer(), non_neg_integer(), non_neg_integer()) ->
    ok.
provision_outcomes(Kind, SourceId, OrgId, LinkRequired, MobileAmbiguous) ->
    try
        %% 与 int02 burst/4 同款兜底：运行期表被删（热升级/异常）时原地重建，
        %% 正常路径 boot_install 已建表，此处 whereis 命中零开销。
        ensure_burst_table(),
        maybe_count(enterprise_int57_link_required_total, LinkRequired),
        maybe_count(enterprise_int57_mobile_ambiguous_total, MobileAmbiguous),
        Bucket = erlang:system_time(second) div 300,
        probe_burst(link_required, Kind, SourceId, OrgId, Bucket, LinkRequired),
        probe_burst(mobile_ambiguous, Kind, SourceId, OrgId, Bucket, MobileAmbiguous),
        ok
    catch
        _Class:Reason ->
            ?WARN_LOG({enterprise_security_monitor_failed, provision_outcomes, Reason}),
            ok
    end.

probe_burst(_Outcome, _Kind, _SourceId, _OrgId, _Bucket, 0) ->
    ok;
probe_burst(Outcome, Kind, SourceId, OrgId, Bucket, Count) ->
    Key = {int57, Outcome, SourceId, OrgId, Bucket},
    NewCount = ets:update_counter(?BURST_TAB, Key, {2, Count}, {Key, 0}),
    AlertKey = {alerted, int57, Outcome, SourceId, OrgId, Bucket},
    case NewCount >= probe_threshold() andalso ets:insert_new(?BURST_TAB, {AlertKey, true}) of
        true ->
            Event = probe_event(Outcome),
            note_alert(Event),
            ?WARN_LOG(
                {enterprise_security_alert, Event, #{
                    organization_id => OrgId,
                    source_kind => Kind,
                    source_id => SourceId,
                    outcome => Outcome,
                    window => ?BURST_WINDOW,
                    count => NewCount
                }}
            );
        false ->
            ok
    end.

probe_event(link_required) -> int57_link_required_burst;
probe_event(mobile_ambiguous) -> int57_mobile_ambiguous_burst.

maybe_count(_Name, 0) ->
    ok;
maybe_count(Name, Count) when is_integer(Count), Count > 0 ->
    %% increment/2 的 {error, invalid_delta} 分支在此不可达（guard 已保证 >0）；
    %% `_ =` 满足 unmatched_returns 门禁（与仓内 group_ds 同款）。
    _ = elib_metric:increment(Name, Count),
    ok.

%% @doc 每个告警事件同步递增一个无标签 Prometheus 计数器（/metrics 暴露）；
%% 部署侧规则按 `increase(<counter>[10m]) > 0` 告警（零基数风险）。
-spec note_alert(atom()) -> ok.
note_alert(Event) ->
    try
        _ = elib_metric:increment(alert_metric(Event), 1),
        ok
    catch
        _Class:_Reason -> ok
    end.

alert_metric(int02_mapping_burst) ->
    enterprise_alert_int02_mapping_burst_total;
alert_metric(existing_account_admin_granted) ->
    enterprise_alert_existing_account_admin_granted_total;
alert_metric(mapping_then_escalation) ->
    enterprise_alert_mapping_then_escalation_total;
alert_metric(admin_approval_required) ->
    enterprise_alert_admin_approval_required_total;
alert_metric(int57_link_required_burst) ->
    enterprise_alert_int57_link_required_burst_total;
alert_metric(int57_mobile_ambiguous_burst) ->
    enterprise_alert_int57_mobile_ambiguous_burst_total.

probe_threshold() ->
    case application:get_env(imboy, ?PROBE_THRESHOLD_ENV, 50) of
        N when is_integer(N), N > 0 -> N;
        _ -> 50
    end.

source_column(<<"application">>) -> <<"application_id">>;
source_column(_) -> <<"integration_system_id">>.
