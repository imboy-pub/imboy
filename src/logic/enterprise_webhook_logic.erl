-module(enterprise_webhook_logic).

%%%
% EPGZ-04 INT-12/13 企业 Webhook（配置/轮换/停用 + 事件入箱 + 投递执行）。
% FULL-03 扩展（Gate WEBHOOK_PASS，plan-full §3.1/§5/§7）：
%   * 投递账本：ownership（org/app 显式落行）、endpoint snapshot（url/host/pin
%     + 配置代际，DB 守卫强制不可变）、ledger_version（守卫独占写入的单调版本）、
%     claim（ewh_claimed_at + 租约）、terminal（success/dead 不可回退，重放走新行
%     + ewh_replay_of）。**不建第二套 outbox / worker**——全部是既有
%     bot_delivery + bot_delivery_worker 的扩展（plan-full §5）。
%   * 签名合同可验：verify/4（常量时间比较）与 verify_within/5（反重放时间窗），
%     头名由 signature_headers/0 单点声明（旋转后旧签名一律不通过）。
%   * 可观测：attempt/dead-letter/emit/replay 计数与投递延迟直方图全部进既有
%     elib_metric 通道（metrics 名见 metric_names/0）；只读统计/列表读面不含
%     secret、正文与签名 URL。
%   * 无正文/无 secret：envelope 键集封闭（envelope_keys/0）；投递行只存
%     信封（事件 id + 资源 id），不存消息正文；日志不落 secret/正文。
%
% 复用不建第二套（plan-gz §7.1）：
%   * durable outbox = bot_delivery / bot_delivery_attempt（迁移 92/104/141）；
%     worker = bot_webhook_delivery_worker（同一轮询/重试 [5,30,300]/死信/
%     attempt 审计）；企业行以 bot_id 命名空间 'eapp:<principal_uid>' 区分，
%     worker 在 execute/1 入口按前缀分派到本模块 execute_delivery/1
%     （A0 复核的最小 hook 点）。
%   * SSRF/DNS pin/redirect/timeout = bot_webhook_guard（HTTPS-only、私网/
%     loopback/link-local/保留段全拒、混合解析 fail-closed、V1 不跟随 3xx）；
%     sender = bot_webhook_delivery_sender（pin IP 连接 + 域名 SNI/Host）。
%   * 配置载体 = bot 行（user_id=principal_user_id；详见
%     enterprise_webhook_repo 模块头）。HMAC secret 以 AEAD 密文存储
%     （postgre_aes_key 派生，与 bot_repo 同源），明文只在配置/轮换响应
%     出现一次。
%
% 签名合同（plan-gz §7.1）：HMAC-SHA256(secret, timestamp "." raw_body)——
% 与 bot 域的 "\n" 分隔不同（两侧合同各自冻结），因此企业投递不走
% worker 的 bot 签名分支，而由本模块 execute_delivery 全程执行。
%%%

-export([
    events_whitelist/0,
    ping_event_type/0,
    envelope/3,
    envelope_v2/3,
    envelope_keys/0,
    envelope_keys/1,
    signature_base/2,
    signature_headers/0,
    sign/2,
    verify/4,
    verify_within/5,
    configure_tx/3,
    configure_system_tx/3,
    replay_tx/3,
    admin_replay_tx/2,
    %% BE11-c1：GI-17/18 adm webhook 配置/轮换（adm_enterprise_integration_handler
    %% 调用；BE11 落地时漏导出——dialyzer missing-or-unexported，运行时 undef）
    admin_create_webhook_tx/4,
    admin_rotate_webhook_tx/2,
    emit_event_tx/4,
    emit_event_failed/4,
    emit_ping_tx/2,
    emit_delivered_for/2,
    emit_read_for/1,
    stage_read_tx/5,
    stage_read_tx/6,
    stage_group_read_tx/6,
    emit_cs_session_changed/2,
    execute_delivery/1,
    deliveries_tx/4,
    deliveries_system_tx/4,
    delivery_stats_tx/2,
    purgeable_tx/3,
    retention_days/0,
    metric_names/0,
    with_principal_tx/2,
    delivery_ctx_tx/2
]).

-include("log.hrl").

-define(EVENTS_WHITELIST, [
    <<"message.enterprise.accepted">>,
    <<"message.enterprise.failed">>,
    %% V3-24 新增：收件端 ACK（企业托管行；Human 消息零外发）
    <<"message.enterprise.delivered">>,
    %% V3-24 新增：收件人已读（企业托管行）
    <<"message.enterprise.read">>,
    %% V3-24 补生产者（枚举此前已预留）
    <<"group.member.changed">>,
    %% V3-24 新增：bind/revoke + member active<->suspended
    <<"user.mapping.changed">>,
    %% V3-24 新增：CS 会话迁移/转接/评分（resource.type=cs_session 细分）
    <<"cs.session.changed">>,
    <<"file.confirmed">>
]).

%% INT-32 测试投递专用事件类型（v1.1.1 追加）：**不在** EVENTS_WHITELIST
%% （订阅面保持 4 值不变——configure 的 events 校验会拒绝订阅它）；仅由
%% emit_ping_tx 显式产生，INT-23 投递列表可见、INT-13 可重放。
-define(EVENT_PING, <<"webhook.ping">>).

-define(ENVELOPE_VERSION, 1).
-define(RETRY_SCHEDULE, [5, 30, 300]).

%% 信封键集封闭（plan-full §3.1「无正文/无 secret」）：envelope/3 只产出这些键，
%% 多一个键都是合同变更（套件按本清单逐键断言 == 集合相等）。
-define(ENVELOPE_KEYS, [
    <<"event_id">>,
    <<"delivery_id">>,
    <<"event_type">>,
    <<"version">>,
    <<"occurred_at">>,
    <<"organization_id">>,
    <<"application_id">>,
    <<"resource">>
]).
%% BE11（ADR-08 / PREP-25 §B-9 冻结）：信封 v2——v1 去 application_id（system
%% 来源无 App 语义，避免 null 键歧义）+ 新增 source{kind,id,display}。v1
%% 字节不动（App 投递链红线，ADR-10）；消费侧未知 version fail-closed 丢弃
%% + metric（ADR-05 Flutter 未知 origin 同范式）。
-define(ENVELOPE_V2_KEYS, [
    <<"event_id">>,
    <<"delivery_id">>,
    <<"event_type">>,
    <<"version">>,
    <<"occurred_at">>,
    <<"organization_id">>,
    <<"resource">>,
    <<"source">>
]).
-define(ENVELOPE_RESOURCE_KEYS, [<<"type">>, <<"id">>]).

%% 签名头名（冻结合同；rotation/重放两侧共用同一组名字）
-define(HDR_DELIVERY, <<"x-imboy-delivery">>).
-define(HDR_EVENT, <<"x-imboy-event">>).
-define(HDR_TIMESTAMP, <<"x-imboy-timestamp">>).
-define(HDR_SIGNATURE, <<"x-imboy-signature">>).
%% 验签时间窗（秒）：默认 300（与常见 webhook 反重放窗口同量级）
-define(DEFAULT_VERIFY_WINDOW_S, 300).

%% 指标名（复用 elib_metric；dead-letter/成功率/重试计数全部经既有通道）
-define(METRIC_ATTEMPT, enterprise_webhook_attempt_total).
-define(METRIC_DEAD, enterprise_webhook_dead_letter_total).
-define(METRIC_LATENCY, enterprise_webhook_delivery_latency_seconds).
-define(METRIC_EMIT, enterprise_webhook_emit_total).
-define(METRIC_REPLAY, enterprise_webhook_replay_total).

-define(DEFAULT_RETENTION_DAYS, 30).

%% CP-CON-02 / INT-23：CURSOR-V2 keyset 分页（DEC-INT23-COMPAT）。
%% 页族冻结 webhook_deliveries（§10.2 白名单）；页大小上限与 repo 读面
%% 硬上限一致（50）；旧 offset 参数 versioned 400 错误码。
-define(CURSOR_FAMILY, <<"webhook_deliveries">>).
-define(MAX_PAGE_SIZE, 50).
-define(CURSOR_REQUIRED_V1, <<"cursor_required_v1">>).

%%%===================================================================
%%% 纯合同（envelope / 签名）
%%%===================================================================

-spec events_whitelist() -> [binary()].
events_whitelist() ->
    ?EVENTS_WHITELIST.

%% @doc 信封键集（封闭；测试逐键断言）。BE11：版本化 envelope_keys(1)/(2)；
%% 无参形态保留（App 腿兼容=v1）。
-spec envelope_keys() -> {[binary()], [binary()]}.
envelope_keys() ->
    {?ENVELOPE_KEYS, ?ENVELOPE_RESOURCE_KEYS}.

-spec envelope_keys(1 | 2) -> {[binary()], [binary()]}.
envelope_keys(1) ->
    {?ENVELOPE_KEYS, ?ENVELOPE_RESOURCE_KEYS};
envelope_keys(2) ->
    {?ENVELOPE_V2_KEYS, ?ENVELOPE_RESOURCE_KEYS}.

%% @doc 投递头名合同（timestamp/signature/delivery/event 四头，名字稳定）。
-spec signature_headers() -> map().
signature_headers() ->
    #{
        delivery => ?HDR_DELIVERY,
        event => ?HDR_EVENT,
        timestamp => ?HDR_TIMESTAMP,
        signature => ?HDR_SIGNATURE
    }.

%% @doc 指标名（复用既有 elib_metric 通道，不新建通道）。
-spec metric_names() -> map().
metric_names() ->
    #{
        attempt => ?METRIC_ATTEMPT,
        dead_letter => ?METRIC_DEAD,
        latency => ?METRIC_LATENCY,
        emit => ?METRIC_EMIT,
        replay => ?METRIC_REPLAY
    }.

%% @doc 事件信封：event_id/delivery_id/event_type/version/occurred_at/
%% org/app/resource——无 secret、无正文、无签名 URL（plan-gz §7.1）。
%% occurred_at 为 ISO-8601 UTC 毫秒 Z。
-spec envelope(map(), binary(), map()) -> map().
envelope(Ctx, EventType, Resource) ->
    #{
        <<"event_id">> => maps:get(event_id, Resource),
        <<"delivery_id">> => maps:get(delivery_id, Resource),
        <<"event_type">> => EventType,
        <<"version">> => ?ENVELOPE_VERSION,
        <<"occurred_at">> => occurred_at(),
        <<"organization_id">> => maps:get(organization_id, Ctx),
        <<"application_id">> => maps:get(application_id, Ctx),
        <<"resource">> => #{
            <<"type">> => maps:get(resource_type, Resource),
            <<"id">> => maps:get(resource_id, Resource)
        }
    }.

%% @doc BE11 信封 v2（system 腿）：version=2，键集 = v1 去 application_id +
%% source{kind,id,display}（display=系统注册 display_name 快照——emit 时读
%% 系统行，调用方不可逐请求伪造，ADR-05 纪律）。签名合同零变化。
-spec envelope_v2(map(), binary(), map()) -> map().
envelope_v2(Ctx, EventType, Resource) ->
    #{
        <<"event_id">> => maps:get(event_id, Resource),
        <<"delivery_id">> => maps:get(delivery_id, Resource),
        <<"event_type">> => EventType,
        <<"version">> => 2,
        <<"occurred_at">> => occurred_at(),
        <<"organization_id">> => maps:get(organization_id, Ctx),
        <<"resource">> => #{
            <<"type">> => maps:get(resource_type, Resource),
            <<"id">> => maps:get(resource_id, Resource)
        },
        <<"source">> => #{
            <<"kind">> => <<"integration_system">>,
            <<"id">> => maps:get(integration_system_id, Ctx),
            <<"display">> => maps:get(source_display, Ctx, null)
        }
    }.

%% @doc 签名原文 = <timestamp> "." <raw body>（plan-gz §7.1 冻结）。
-spec signature_base(binary(), binary()) -> binary().
signature_base(Timestamp, RawBody) ->
    <<Timestamp/binary, ".", RawBody/binary>>.

%% @doc HMAC-SHA256 hex 签名（复用 bot_webhook_logic 同款 mac 原语）。
-spec sign(binary(), binary()) -> binary().
sign(Secret, SigBase) ->
    bot_webhook_logic:sign_payload(Secret, SigBase).

%% @doc 验签（接收侧合同实现；常量时间比较，大小写不敏感 hex）。
%% secret 轮换后：用旧 secret 算出的签名在新 secret 下**必然为 false**
%% （无「双密钥并行窗口」——旋转即失效，见 FULL-03 checkpoint §能力对照）。
-spec verify(binary(), binary(), binary(), binary()) -> boolean().
verify(Secret, Timestamp, RawBody, Signature) when
    is_binary(Secret), is_binary(Timestamp), is_binary(RawBody), is_binary(Signature)
->
    Expected = sign(Secret, signature_base(Timestamp, RawBody)),
    constant_time_eq(Expected, Signature);
verify(_, _, _, _) ->
    false.

%% @doc 带时间窗的验签（反重放）：|now - timestamp| =< WindowSec 才可能为 true。
-spec verify_within(binary(), binary(), binary(), binary(), non_neg_integer()) -> boolean().
verify_within(Secret, Timestamp, RawBody, Signature, WindowSec) when
    is_integer(WindowSec), WindowSec >= 0
->
    case timestamp_seconds(Timestamp) of
        {ok, Ts} ->
            case abs(os:system_time(second) - Ts) =< WindowSec of
                true -> verify(Secret, Timestamp, RawBody, Signature);
                false -> false
            end;
        error ->
            false
    end;
verify_within(_, _, _, _, _) ->
    false.

timestamp_seconds(Timestamp) when byte_size(Timestamp) > 0, byte_size(Timestamp) =< 20 ->
    try binary_to_integer(Timestamp) of
        Ts when Ts >= 0 -> {ok, Ts};
        _ -> error
    catch
        _:_ -> error
    end;
timestamp_seconds(_) ->
    error.

%% 常量时间 hex 比较：先规范化大小写与长度，再走 crypto:hash_equals/2
%% （长度不同直接 false——长度本身不是秘密，签名是固定 64 hex）。
constant_time_eq(A, B) when byte_size(A) =:= byte_size(B) ->
    crypto:hash_equals(lower_hex(A), lower_hex(B));
constant_time_eq(_, _) ->
    false.

lower_hex(Bin) ->
    list_to_binary(string:lowercase(binary_to_list(Bin))).

%%%===================================================================
%%% INT-12 配置 / 轮换 / 停用
%%%===================================================================

%% @doc 配置本 Application endpoint + 订阅（upsert）。
%% Input（atom 键）：
%%   url      必填 binary（生产 HTTPS；guard 仅在 local/dev/test 允许 HTTP loopback）
%%   events   必填 [binary]（⊆ 事件白名单；空列表 = 只停用订阅）
%%   status   可填 enabled | disabled（缺省 enabled）
%%   rotate   可填 boolean（true = 轮换 secret，响应返回新明文一次）
%% 返回 {ok, #{url, events, status, rotated, secret?}}。
-spec configure_tx(any(), map(), map()) -> {ok, map()} | {error, {binary(), term()}}.
configure_tx(Conn, Ctx, Input) when is_map(Input) ->
    Url = maps:get(url, Input, undefined),
    Events = maps:get(events, Input, undefined),
    Status = status_of(maps:get(status, Input, enabled)),
    Rotate = maps:get(rotate, Input, false) =:= true,
    case Status =/= invalid andalso valid_url(Url) andalso valid_events(Events) of
        true ->
            %% SSRF 守卫即时跑（DNS pin 结果不在此持久化——入箱时重新 pin
            %% 快照；此处只做拒绝性校验）。
            case bot_webhook_guard:validate_and_pin(Url) of
                {ok, _Pin} ->
                    %% INT-BE-03 冻结政策 INT-12=REQUIRED_AUDIT：配置审计与
                    %% upsert/secret/代际回填同事务（审计失败 → error → 调用方
                    %% 整体回滚，绝不出现「配置生效但无审计」）。
                    case configure_principal(Conn, Ctx, Url, Events, Status, Rotate) of
                        {ok, Result} ->
                            case audit_configure(Conn, Ctx, Url, Events, Status, Rotate) of
                                ok -> {ok, Result};
                                {error, Reason} -> {error, {<<"internal_error">>, {audit, Reason}}}
                            end;
                        {error, _} = Err ->
                            Err
                    end;
                {error, Reason} ->
                    {error, {<<"invalid_request">>, {ssrf_or_invalid_url, Reason}}}
            end;
        false ->
            {error, {<<"invalid_request">>, invalid_webhook_config}}
    end;
configure_tx(_Conn, _Ctx, _Input) ->
    {error, {<<"invalid_request">>, input_not_map}}.

configure_principal(Conn, Ctx, Url, Events, Status, Rotate) ->
    Principal = maps:get(principal_user_id, Ctx, undefined),
    case is_integer(Principal) andalso Principal > 0 of
        true ->
            case application_of(Conn, Ctx, Principal) of
                {ok, App} ->
                    Username = enterprise_webhook_repo:bot_username(
                        maps:get(<<"application_key">>, App)
                    ),
                    StatusInt =
                        case Status of
                            enabled -> 1;
                            disabled -> 0
                        end,
                    case
                        enterprise_webhook_repo:upsert_config_tx(
                            Conn,
                            Principal,
                            #{
                                name => maps:get(<<"name">>, App, <<"application">>),
                                username => Username,
                                webhook_url => Url
                            },
                            Events,
                            StatusInt
                        )
                    of
                        {ok, _} ->
                            maybe_rotate(Conn, Principal, Rotate, Url, Events, Status);
                        {error, Reason} ->
                            {error, {<<"internal_error">>, Reason}}
                    end;
                {error, not_found} ->
                    {error, {<<"invalid_request">>, application_principal_required}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        false ->
            {error, {<<"invalid_request">>, application_principal_required}}
    end.

maybe_rotate(Conn, Principal, Rotate, Url, Events, Status) ->
    NeedSecret = Rotate orelse first_time(Conn, Principal),
    case NeedSecret of
        true ->
            Secret = new_secret(),
            case enterprise_webhook_repo:set_secret_tx(Conn, Principal, Secret) of
                {ok, updated} ->
                    configured_reply(
                        Conn,
                        Principal,
                        result(Url, Events, Status, true, #{
                            <<"secret">> => Secret
                        })
                    );
                {error, no_key} ->
                    {error, {<<"security_gate_closed">>, webhook_secret_key_missing}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        false ->
            configured_reply(Conn, Principal, result(Url, Events, Status, false, #{}))
    end.

%% @doc 配置成功统一出口：endpoint_generation 回填成功 → {ok, Result}；
%% 代际持久化失败 → {error, internal_error}（§15.1：不得 2xx 缺字段返回成功，
%% 让整个配置事务回滚）。
configured_reply(Conn, Principal, Result) ->
    case enterprise_webhook_repo:bump_generation_tx(Conn, Principal) of
        {ok, Gen} -> {ok, Result#{<<"endpoint_generation">> => Gen}};
        {error, Reason} -> {error, {<<"internal_error">>, {generation_bump_failed, Reason}}}
    end.

first_time(Conn, Principal) ->
    case enterprise_webhook_repo:find_bot_config_tx(Conn, Principal) of
        {ok, Row} ->
            maps:get(<<"verify_token_enc">>, Row, <<>>) =:= <<>>;
        {error, not_found} ->
            true
    end.

result(Url, Events, Status, Rotated, Extra) ->
    maps:merge(
        #{
            <<"url">> => Url,
            <<"events">> => Events,
            <<"status">> => Status,
            <<"rotated">> => Rotated
        },
        Extra
    ).

%%%===================================================================
%%% 事件入箱（durable outbox）
%%%===================================================================

%% @doc 事件入箱（与业务写入同事务调用）。
%% 订阅判定（events 白名单 ∩ 本 App 订阅）+ 当前端点 SSRF pin 快照；
%% guard 拒绝/未订阅 → {ok, skipped}（事件是旁路，不阻断业务主链）。
%% 幂等键 evt-<event_id>（同事件不重复入箱；replay 走新行新键）。
-spec emit_event_tx(any(), map(), binary(), map()) ->
    {ok, emitted | skipped} | {error, term()}.
emit_event_tx(Conn, Ctx, EventType, Resource0) when is_binary(EventType) ->
    case lists:member(EventType, ?EVENTS_WHITELIST) of
        false ->
            {ok, skipped};
        true ->
            case is_system_ctx(Ctx) of
                true ->
                    %% BE11 system 腿（ADR-08）：配置查 enterprise_webhook_config
                    %% （status=1 门镜像 subscribed/3 的 bot 行 status=1）。
                    case subscribed_system(Conn, Ctx, EventType) of
                        true ->
                            do_emit_system(Conn, Ctx, EventType, Resource0);
                        false ->
                            {ok, skipped}
                    end;
                false ->
                    %% App 腿逐字不动（ewh_owner_application_id 链红线，ADR-10）。
                    Principal = maps:get(principal_user_id, Ctx, undefined),
                    case is_integer(Principal) andalso Principal > 0 of
                        false ->
                            {ok, skipped};
                        true ->
                            case subscribed(Conn, Principal, EventType) of
                                true ->
                                    do_emit(Conn, Ctx, EventType, Resource0);
                                false ->
                                    {ok, skipped}
                            end
                    end
            end
    end.

%% @doc BE11 来源 Ctx 判别：system Ctx 形态 #{source_kind => integration_system,
%% integration_system_id => Id}（origin_ctx B.3 / emit_cs 双轨 / ibs_ 认证域注入
%% 三处同形）。非该形态一律按 App 腿处理（向后兼容）。
-spec is_system_ctx(map()) -> boolean().
is_system_ctx(#{source_kind := integration_system, integration_system_id := Id}) when
    is_integer(Id)
->
    true;
is_system_ctx(_) ->
    false.

do_emit(Conn, Ctx, EventType, Resource0) ->
    Principal = maps:get(principal_user_id, Ctx, undefined),
    case bot_webhook_guard:validate_and_pin(current_url(Conn, Principal)) of
        {ok, Pin} ->
            EventId = maps:get(event_id, Resource0, new_event_id()),
            DeliveryId = new_delivery_id(),
            Resource = Resource0#{
                event_id => EventId,
                delivery_id => DeliveryId
            },
            Env = envelope(Ctx, EventType, Resource),
            Delivery = #{
                delivery_id => DeliveryId,
                bot_id => enterprise_webhook_repo:delivery_bot_id(Principal),
                event_type => EventType,
                payload => jsone:encode(Env),
                correlation_id => new_correlation_id(),
                idempotency_key => <<"evt-", EventId/binary>>,
                webhook_url => current_url(Conn, Principal),
                webhook_host => maps:get(host, Pin),
                pinned_ip => ip_to_binary(maps:get(ip, Pin)),
                %% FULL-03 账本：ownership + 端点配置代际（DB 守卫强制不可变）
                owner_organization_id => maps:get(organization_id, Ctx),
                owner_application_id => maps:get(application_id, Ctx),
                endpoint_generation => current_generation(Conn, Principal)
            },
            case enterprise_webhook_repo:insert_delivery_tx(Conn, Delivery) of
                {ok, inserted} ->
                    metric_emit(emitted),
                    {ok, emitted};
                {ok, duplicate} ->
                    metric_emit(duplicate),
                    {ok, skipped};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            %% SSRF/DNS 拒绝：跳过入箱并留痕（不阻断业务事务）。
            ?WARN_LOG("[EPGZ04] webhook emit guard rejected: ~p~n", [Reason]),
            metric_emit(skipped),
            {ok, skipped}
    end.

current_generation(Conn, Principal) ->
    case enterprise_webhook_repo:find_bot_config_tx(Conn, Principal) of
        {ok, Row} -> maps:get(<<"ewh_endpoint_generation">>, Row, 0);
        _ -> 0
    end.

%%%===================================================================
%%% BE11 system 腿（ADR-08）：emit 入箱 / 配置解析 / 订阅判定
%%%===================================================================

%% @doc system 腿入箱：与 do_emit 同 guard→pin→入箱管线（guard 拒 → skipped
%% 旁路不阻断主链，ACC-8.6.7 承载点逐字对等）；差异=信封 v2 + 'esys:' bot_id +
%% system ownership 列（ck_bwd_owner_exclusive 下 App 列恒 NULL）。
do_emit_system(Conn, Ctx, EventType, Resource0) ->
    case bot_webhook_guard:validate_and_pin(system_url(Conn, Ctx)) of
        {ok, Pin} ->
            EventId = maps:get(event_id, Resource0, new_event_id()),
            DeliveryId = new_delivery_id(),
            Resource = Resource0#{
                event_id => EventId,
                delivery_id => DeliveryId
            },
            Env = envelope_v2(Ctx, EventType, Resource),
            SysId = maps:get(integration_system_id, Ctx),
            Delivery = #{
                delivery_id => DeliveryId,
                bot_id => enterprise_webhook_repo:system_delivery_bot_id(SysId),
                event_type => EventType,
                payload => jsone:encode(Env),
                correlation_id => new_correlation_id(),
                %% 幂等键作用域镜像 ADR-08 幂等 PK 形（PREP-15 F-5(a) 采纳）：
                %% evt 键按 (org, system) 定域——system 行与 App 行物理分键
                %% （bot_id 前缀可分派），event_id 全局唯一碰撞可忽略与 App 同源。
                idempotency_key => <<"evt-", EventId/binary>>,
                webhook_url => system_url(Conn, Ctx),
                webhook_host => maps:get(host, Pin),
                pinned_ip => ip_to_binary(maps:get(ip, Pin)),
                owner_organization_id => maps:get(organization_id, Ctx),
                owner_integration_system_id => SysId,
                endpoint_generation => system_generation(Conn, Ctx)
            },
            case enterprise_webhook_repo:insert_system_delivery_tx(Conn, Delivery) of
                {ok, inserted} ->
                    metric_emit(emitted),
                    {ok, emitted};
                {ok, duplicate} ->
                    metric_emit(duplicate),
                    {ok, skipped};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            ?WARN_LOG("[BE11] webhook system emit guard rejected: ~p~n", [Reason]),
            metric_emit(skipped),
            {ok, skipped}
    end.

%% @doc system 腿订阅判定：(org, system) 活配置行 status=1 且 event ∈ events
%% （镜像 subscribed/3 bot 行 status=1 门；软删行不解析）。
subscribed_system(Conn, Ctx, EventType) ->
    case config_row(Conn, Ctx) of
        {ok, #{<<"status">> := 1, <<"events">> := EventsJson}} ->
            Events =
                try
                    jsone:decode(EventsJson)
                catch
                    _:_ -> []
                end,
            is_list(Events) andalso lists:member(EventType, Events);
        _ ->
            false
    end.

%% @doc system 腿端点解析：活配置 url（status=1 且非空；镜像 current_url/2）。
system_url(Conn, Ctx) ->
    case config_row(Conn, Ctx) of
        {ok, #{<<"status">> := 1, <<"url">> := Url}} when Url =/= <<>> ->
            Url;
        _ ->
            <<>>
    end.

%% @doc system 腿配置代际（镜像 current_generation/2 缺省 0）。
system_generation(Conn, Ctx) ->
    case config_row(Conn, Ctx) of
        {ok, #{<<"endpoint_generation">> := G}} when is_integer(G) -> G;
        _ -> 0
    end.

config_row(Conn, Ctx) ->
    enterprise_webhook_config_repo:find_live_tx(
        Conn, maps:get(organization_id, Ctx), maps:get(integration_system_id, Ctx)
    ).

%% @doc source.display 快照（信封 v2）：emit 时读系统注册 display_name——
%% 调用方不可逐请求伪造（ADR-05 纪律）。读不到 → null（不阻断旁路纪律）。
source_display_tx(Conn, SystemId) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT display_name FROM enterprise_integration_system WHERE id = $1">>,
            [SystemId]
        )
    of
        {ok, [#{<<"display_name">> := D} | _]} -> D;
        _ -> null
    end.

%% @doc message.enterprise.failed（业务 {error} 后由 handler 在 ROLLBACK 之后
%% 调用——独立小事务，不与已回滚的业务事务绑定）。
-spec emit_event_failed(map(), binary(), map(), binary()) -> ok.
emit_event_failed(Ctx, EventType, Resource, ReasonCode) ->
    Fun = fun(Conn) ->
        _ = emit_event_tx(
            Conn,
            Ctx,
            EventType,
            maps:merge(Resource, #{reason_code => ReasonCode})
        ),
        ok
    end,
    try
        ok = elib_pg:with_tx(Fun),
        ok
    catch
        Class:Reason ->
            ?ERROR_LOG("[EPGZ04] emit_event_failed crash ~p:~p~n", [Class, Reason]),
            ok
    end.

%% @doc INT-32 测试投递的事件类型常量（见 ?EVENT_PING 注释：不入订阅白名单）。
-spec ping_event_type() -> binary().
ping_event_type() ->
    ?EVENT_PING.

%% ===================================================================
%% V3-24 G-4：delivered / read 事件（企业托管行归属解析）
%% ===================================================================
%%
%% 挂点在 Human WS 路径（msg_ack_logic / msg_c2c_logic / msg_c2g_logic），
%% 调用栈无企业 Ctx——归属解析硬条件（SPEC P0-G4 / 不扩散边界 3）：
%%   * 以消息业务 ID 回查 enterprise_message_origin；**无 origin 行即
%%     非 Enterprise 托管行（Human/E2EE）→ skip，零外发**；
%%   * origin.application_id 恒非空（DB CHECK），重建 emit Ctx 后走
%%     emit_event_tx 常规链（订阅∩白名单→skipped / guard 拒→skipped）；
%%   * 独立小事务（emit_event_failed 同款），失败只留日志不阻断 ACK/已读主链；
%%   * accepted/delivered/read 三层语义不混淆（不扩散边界 2）。

%% @doc message.enterprise.delivered：收件端 ACK 后调用（MsgTable 为
%% msg_c2c | msg_c2g；s2c/c2s 等非业务表由调用方/本函数直接 skip——
%% 企业托管只写 c2c/c2g）。恒返回 ok。
-spec emit_delivered_for(binary(), binary()) -> ok.
emit_delivered_for(MsgTable, MsgId) when MsgTable =:= <<"msg_c2c">>; MsgTable =:= <<"msg_c2g">> ->
    Fun = fun(Conn) ->
        case enterprise_message_origin_repo:find_by_msg_id_tx(Conn, MsgId) of
            {ok, Origin} ->
                case origin_ctx(Conn, Origin) of
                    {ok, Ctx} ->
                        _ = emit_event_tx(
                            Conn,
                            Ctx,
                            <<"message.enterprise.delivered">>,
                            #{
                                resource_type => MsgTable,
                                resource_id => maps:get(<<"msg_row_id">>, Origin)
                            }
                        ),
                        ok;
                    error ->
                        ok
                end;
            {error, not_found} ->
                %% 非 Enterprise 托管行：Human 消息零外发（硬条件）。
                ok;
            {error, Reason} ->
                ?WARN_LOG("[V3-24] delivered origin lookup failed: ~p~n", [Reason]),
                ok
        end
    end,
    side_effect_tx(Fun, delivered);
emit_delivered_for(_OtherTable, _MsgId) ->
    ok.

%% @doc message.enterprise.read：已读上报成功后调用（MsgIds 为被读消息业务
%% ID 批量；逐条归属解析，非托管行静默跳过）。恒返回 ok。
-spec emit_read_for([binary()]) -> ok.
emit_read_for(MsgIds) when is_list(MsgIds) ->
    Fun = fun(Conn) ->
        lists:foreach(
            fun(MsgId) ->
                case
                    emit_read_target_tx(
                        Conn, enterprise_message_origin_repo:find_by_msg_id_tx(Conn, MsgId), #{}
                    )
                of
                    ok ->
                        ok;
                    {error, Reason} ->
                        ?WARN_LOG("[V3-24] read webhook staging failed: ~p~n", [Reason])
                end
            end,
            MsgIds
        )
    end,
    side_effect_tx(Fun, read);
emit_read_for(_) ->
    ok.

%% WAL projection already holds the transaction. Keep the webhook outbox
%% insert under the same checkpoint and use a stable ID for retry.
-spec stage_read_tx(pid(), binary(), [binary()], integer(), integer()) -> ok | {error, term()}.
stage_read_tx(Conn, WalId, Targets, Sender, Reader) ->
    stage_read_tx(Conn, WalId, Targets, Sender, Reader, fun(_) -> pending end).

-spec stage_read_tx(pid(), binary(), [binary()], integer(), integer(), fun(
    (binary()) -> drained | pending
)) ->
    ok | {error, term()}.
stage_read_tx(_Conn, _WalId, [], _Sender, _Reader, _Disposition) ->
    ok;
stage_read_tx(Conn, WalId, [MsgId | Rest], Sender, Reader, Disposition) ->
    EventId = read_outbox_id(WalId, MsgId),
    Lookup = fun() ->
        enterprise_message_origin_repo:find_direct_read_origin_tx(Conn, MsgId, Sender, Reader)
    end,
    Origin =
        case Lookup() of
            {error, read_target_not_projected} ->
                case Disposition(MsgId) of
                    drained ->
                        %% A target could have landed between the first lookup and
                        %% the checkpoint read. Classify it again after that proof.
                        case Lookup() of
                            {error, read_target_not_projected} -> {error, not_found};
                            Current -> Current
                        end;
                    pending ->
                        {error, read_target_not_projected}
                end;
            Current ->
                Current
        end,
    case emit_read_target_tx(Conn, Origin, #{event_id => EventId}) of
        ok -> stage_read_tx(Conn, WalId, Rest, Sender, Reader, Disposition);
        Error -> Error
    end.

%% Stage the exact targets authorized by Journal, in the checkpoint transaction.
-spec stage_group_read_tx(pid(), binary(), [binary()], integer(), integer(), pos_integer()) ->
    ok | {error, term()}.
stage_group_read_tx(_Conn, _WalId, [], _Group, _Reader, _Seq) ->
    ok;
stage_group_read_tx(Conn, WalId, [MsgId | Rest], Group, Reader, Seq) ->
    Target = enterprise_message_origin_repo:find_group_read_target_tx(
        Conn, MsgId, Group, Reader, Seq
    ),
    case emit_read_target_tx(Conn, Target, #{event_id => read_outbox_id(WalId, MsgId)}) of
        ok -> stage_group_read_tx(Conn, WalId, Rest, Group, Reader, Seq);
        Error -> Error
    end.

read_outbox_id(WalId, MsgId) ->
    <<Digest:16/binary, _/binary>> = crypto:hash(
        sha256, term_to_binary({WalId, MsgId}, [deterministic])
    ),
    <<"evt-rd-", (binary:encode_hex(Digest))/binary>>.

emit_read_target_tx(Conn, OriginResult, Extra) ->
    case OriginResult of
        {ok, Origin} ->
            case origin_ctx(Conn, Origin) of
                {ok, Ctx} ->
                    Resource = Extra#{
                        resource_type => origin_resource_type(Origin),
                        resource_id => maps:get(<<"msg_row_id">>, Origin)
                    },
                    case emit_event_tx(Conn, Ctx, <<"message.enterprise.read">>, Resource) of
                        {ok, _} -> ok;
                        {error, _} = Error -> Error
                    end;
                error ->
                    ok
            end;
        {error, not_found} ->
            ok;
        {error, _} = Error ->
            Error
    end.

%% origin 行 → emit Ctx（org/app/principal）。principal 缺失 → emit_event_tx
%% 会按 skipped 旁路（此处只组装，不做硬失败）。
%% BE11 B.3 必改（PREP-25 §C.2 差点 2 冻结）：ADR-05 后 system 来源消息的
%% origin 行 application_id 为 NULL、integration_system_id 非空——原硬门
%% is_integer(OrgId) andalso is_integer(AppId) 会把 system 消息的
%% delivered/read 全部静默 error。App 分支逐字保留；system 分支组装
%% is_system_ctx 形态 Ctx（with_principal_tx 对 system Ctx 原样返回——BE05
%% guard 先例，禁直调硬取 application_id 的 App 预取）。
origin_ctx(Conn, Origin) ->
    OrgId = maps:get(<<"organization_id">>, Origin, undefined),
    AppId = maps:get(<<"application_id">>, Origin, undefined),
    SysId = maps:get(<<"integration_system_id">>, Origin, undefined),
    case is_integer(OrgId) andalso is_integer(AppId) of
        true ->
            Ctx0 = #{organization_id => OrgId, application_id => AppId},
            {ok, with_principal_tx(Conn, Ctx0)};
        false when is_integer(OrgId), is_integer(SysId) ->
            Ctx = #{
                organization_id => OrgId,
                source_kind => integration_system,
                integration_system_id => SysId
            },
            {ok, Ctx#{source_display => source_display_tx(Conn, SysId)}};
        false ->
            error
    end.

%% conversation_kind → 信封 resource.type（与 accepted 同一 msg 表命名空间）。
origin_resource_type(Origin) ->
    case maps:get(<<"conversation_kind">>, Origin, <<"direct">>) of
        <<"group">> -> <<"msg_c2g">>;
        <<"channel">> -> <<"msg_channel">>;
        _ -> <<"msg_c2c">>
    end.

%% 独立小事务执行（fail-safe：crash 只留日志，不影响 ACK/已读主链）。
side_effect_tx(Fun, Kind) ->
    try
        ok = elib_pg:with_tx(Fun),
        ok
    catch
        Class:Reason ->
            ?ERROR_LOG("[V3-24] ~p webhook side-effect crash ~p:~p~n", [Kind, Class, Reason]),
            ok
    end.

%% ===================================================================
%% V3-24 G-5：客服事件（org 作用域归属决策）
%% ===================================================================
%%
%% 挂点 = cs_app_support:append_event 成功后（审计落行同事务处的后续动作）。
%% 归属决策（SPEC §5 最小实现）：org 下全部 active 且有 principal 的
%% Application 逐个走 emit_event_tx（该 principal bot 行的订阅判定）；
%% 无 active Application 即 skip。失败只留日志（旁路纪律不变）。

%% @doc cs.session.changed：OrgId 为会话归属组织，Event 为 CS 审计事件 map
%% （session_id/business_identity_id 等键）。恒返回 ok。
-spec emit_cs_session_changed(integer(), map()) -> ok.
emit_cs_session_changed(OrgId, Event) when is_integer(OrgId), is_map(Event) ->
    SessionId = maps:get(session_id, Event, maps:get(<<"session_id">>, Event, null)),
    Fun = fun(Conn) ->
        case active_apps_by_org_tx(Conn, OrgId) of
            {ok, Apps} ->
                lists:foreach(
                    fun(#{<<"id">> := AppId, <<"principal_user_id">> := P}) ->
                        Ctx = #{
                            organization_id => OrgId,
                            application_id => AppId,
                            principal_user_id => P
                        },
                        _ = emit_event_tx(
                            Conn,
                            Ctx,
                            <<"cs.session.changed">>,
                            #{resource_type => <<"cs_session">>, resource_id => SessionId}
                        ),
                        ok
                    end,
                    Apps
                ),
                ok;
            {error, Reason} ->
                ?WARN_LOG("[V3-24] cs session apps lookup failed: ~p~n", [Reason]),
                ok
        end,
        %% BE11 system 轨（ADR-08 emit 归属决策按来源遍历）：App 段逐字保留
        %% （回归锚），system 段新 Ctx 形态；两段各自独立 emit_event_tx、各自
        %% 独立 event_id——两来源两投递行的来源可辨性=ACC-8.6.5 断言。
        case active_systems_by_org_tx(Conn, OrgId) of
            {ok, Systems} ->
                lists:foreach(
                    fun(#{<<"id">> := SysId, <<"display_name">> := DisplayName}) ->
                        Ctx = #{
                            organization_id => OrgId,
                            source_kind => integration_system,
                            integration_system_id => SysId,
                            source_display => DisplayName
                        },
                        _ = emit_event_tx(
                            Conn,
                            Ctx,
                            <<"cs.session.changed">>,
                            #{resource_type => <<"cs_session">>, resource_id => SessionId}
                        ),
                        ok
                    end,
                    Systems
                ),
                ok;
            {error, ReasonSys} ->
                ?WARN_LOG("[BE11] cs session systems lookup failed: ~p~n", [ReasonSys]),
                ok
        end
    end,
    side_effect_tx(Fun, cs_session);
emit_cs_session_changed(_OrgId, _Event) ->
    ok.

%% org 下 active 且有 confirmed+enabled 绑定的 integration system 列表
%% （system 轨归属决策真源；镜像 active_apps_by_org_tx 的 App 轨语义——
%% PREP-15 §B.1 冻结 SQL）。App 轨 SQL 逐字不动（上一函数）。
active_systems_by_org_tx(Conn, OrgId) ->
    Sql =
        <<
            "SELECT s.id, s.display_name FROM enterprise_integration_system s"
            " JOIN enterprise_integration_org_binding b"
            "   ON b.system_id = s.id"
            " WHERE b.organization_id = $1 AND b.enabled = true"
            "   AND s.status = 'active'"
            "   AND (b.authorization_expires_at IS NULL"
            "        OR b.authorization_expires_at > now())"
        >>,
    elib_pg:query(Conn, Sql, [OrgId]).

%% org 下 active 且 principal 可用的 Application 列表（归属决策真源）。
active_apps_by_org_tx(Conn, OrgId) ->
    Sql =
        <<
            "SELECT id, principal_user_id FROM enterprise_application"
            " WHERE organization_id = $1 AND status = 'active'"
            " AND principal_user_id IS NOT NULL"
        >>,
    elib_pg:query(Conn, Sql, [OrgId]).

%% @doc INT-32 测试投递：向当前已配置且 enabled 的出站端点投递一条合成
%% webhook.ping 事件（v1.1.1 追加）。与 emit_event_tx 的三点差异构成独立
%% 路径（非旁路复用）：
%%   ① 不检查订阅列表（目的即验证链路本身；真实事件仍严格走订阅过滤）；
%%   ② 错误上抛 {error, {invalid_request, _}} 而非 {ok, skipped}——调用方
%%     必须明确知道端点未配置/disabled/被 SSRF guard 拒绝；
%%   ③ 成功返回 delivery_id（集成方接 INT-23 查询 / INT-13 重放闭环）。
%% 入箱管线与真实事件完全一致：SSRF guard 即时 pin、8 键信封、幂等键
%% evt-<event_id>（同 ping 不重复入箱；重放走新行新键）。
-spec emit_ping_tx(any(), map()) -> {ok, map()} | {error, {binary(), term()}}.
emit_ping_tx(Conn, Ctx) ->
    case is_system_ctx(Ctx) of
        true ->
            %% BE11 system 腿（PREP-15 §C.4）：principal 门 → source Ctx 门；
            %% endpoint_not_configured 语义两域对等（url 为空）。
            case system_url(Conn, Ctx) of
                <<>> ->
                    {error, {<<"invalid_request">>, endpoint_not_configured}};
                Url ->
                    ping_emit_system(Conn, Ctx, Url)
            end;
        false ->
            Principal = maps:get(principal_user_id, Ctx, undefined),
            case is_integer(Principal) andalso Principal > 0 of
                false ->
                    {error, {<<"invalid_request">>, no_principal}};
                true ->
                    case current_url(Conn, Principal) of
                        <<>> ->
                            {error, {<<"invalid_request">>, endpoint_not_configured}};
                        Url ->
                            ping_emit(Conn, Ctx, Principal, Url)
                    end
            end
    end.

%% @doc system 腿 ping 入箱：管线与 App ping_emit 同构（SSRF pin/信封 v2/
%% 幂等键/审计 REQUIRED_AUDIT 同事务），差异=esys: bot_id + system ownership。
ping_emit_system(Conn, Ctx, Url) ->
    case bot_webhook_guard:validate_and_pin(Url) of
        {ok, Pin} ->
            EventId = new_event_id(),
            DeliveryId = new_delivery_id(),
            Generation = system_generation(Conn, Ctx),
            Env = envelope_v2(Ctx, ?EVENT_PING, #{
                resource_type => <<"webhook">>,
                resource_id => Generation,
                event_id => EventId,
                delivery_id => DeliveryId
            }),
            Delivery = #{
                delivery_id => DeliveryId,
                bot_id =>
                    enterprise_webhook_repo:system_delivery_bot_id(
                        maps:get(integration_system_id, Ctx)
                    ),
                event_type => ?EVENT_PING,
                payload => jsone:encode(Env),
                correlation_id => new_correlation_id(),
                idempotency_key => <<"evt-", EventId/binary>>,
                webhook_url => Url,
                webhook_host => maps:get(host, Pin),
                pinned_ip => ip_to_binary(maps:get(ip, Pin)),
                owner_organization_id => maps:get(organization_id, Ctx),
                owner_integration_system_id => maps:get(integration_system_id, Ctx),
                endpoint_generation => Generation
            },
            case enterprise_webhook_repo:insert_system_delivery_tx(Conn, Delivery) of
                {ok, inserted} ->
                    metric_emit(emitted),
                    case audit_test_delivery(Conn, Ctx, DeliveryId, Generation) of
                        ok ->
                            {ok, #{
                                <<"delivery_id">> => DeliveryId,
                                <<"event_type">> => ?EVENT_PING,
                                <<"enqueued">> => true,
                                <<"endpoint_generation">> => Generation
                            }};
                        {error, Reason} ->
                            {error, {<<"internal_error">>, {audit, Reason}}}
                    end;
                {ok, duplicate} ->
                    metric_emit(duplicate),
                    {ok, #{
                        <<"delivery_id">> => DeliveryId,
                        <<"event_type">> => ?EVENT_PING,
                        <<"enqueued">> => false,
                        <<"endpoint_generation">> => Generation
                    }};
                {error, Reason} ->
                    {error, {<<"internal_error">>, {ping_insert, Reason}}}
            end;
        {error, Reason} ->
            {error, {<<"invalid_request">>, {ssrf_or_invalid_url, Reason}}}
    end.

-spec ping_emit(any(), map(), integer(), binary()) ->
    {ok, map()} | {error, {binary(), term()}}.
ping_emit(Conn, Ctx, Principal, Url) ->
    case bot_webhook_guard:validate_and_pin(Url) of
        {ok, Pin} ->
            EventId = new_event_id(),
            DeliveryId = new_delivery_id(),
            Generation = current_generation(Conn, Principal),
            Env = envelope(Ctx, ?EVENT_PING, #{
                resource_type => <<"webhook">>,
                resource_id => Generation,
                event_id => EventId,
                delivery_id => DeliveryId
            }),
            Delivery = #{
                delivery_id => DeliveryId,
                bot_id => enterprise_webhook_repo:delivery_bot_id(Principal),
                event_type => ?EVENT_PING,
                payload => jsone:encode(Env),
                correlation_id => new_correlation_id(),
                idempotency_key => <<"evt-", EventId/binary>>,
                webhook_url => Url,
                webhook_host => maps:get(host, Pin),
                pinned_ip => ip_to_binary(maps:get(ip, Pin)),
                owner_organization_id => maps:get(organization_id, Ctx),
                owner_application_id => maps:get(application_id, Ctx),
                endpoint_generation => Generation
            },
            case enterprise_webhook_repo:insert_delivery_tx(Conn, Delivery) of
                {ok, inserted} ->
                    metric_emit(emitted),
                    %% INT-BE-03 冻结政策 INT-32=REQUIRED_AUDIT：投递入箱与
                    %% 审计同事务（审计失败 → 整体回滚，不出现「已入箱无审计」）。
                    case audit_test_delivery(Conn, Ctx, DeliveryId, Generation) of
                        ok ->
                            {ok, #{
                                <<"delivery_id">> => DeliveryId,
                                <<"event_type">> => ?EVENT_PING,
                                <<"enqueued">> => true,
                                <<"endpoint_generation">> => Generation
                            }};
                        {error, Reason} ->
                            {error, {<<"internal_error">>, {audit, Reason}}}
                    end;
                {ok, duplicate} ->
                    %% evt-<event_id> 命中既有行（event_id 撞号，概率可忽略）：
                    %% 如实返回未入箱，不伪装成功
                    metric_emit(duplicate),
                    {ok, #{
                        <<"delivery_id">> => DeliveryId,
                        <<"event_type">> => ?EVENT_PING,
                        <<"enqueued">> => false,
                        <<"endpoint_generation">> => Generation
                    }};
                {error, Reason} ->
                    {error, {<<"internal_error">>, {ping_insert, Reason}}}
            end;
        {error, Reason} ->
            %% 与 emit 链同款留痕但不阻断（此处是显式测试动作，必须上抛）
            ?WARN_LOG("[INT32] webhook ping guard rejected: ~p~n", [Reason]),
            metric_emit(skipped),
            {error, {<<"invalid_request">>, {guard_rejected, Reason}}}
    end.

%%%===================================================================
%%% INT-13 replay
%%%===================================================================

%% @doc 重放本 Application delivery：新 delivery id、保留原 event id、
%% ewh_replay_of 指向原行。仅本 App 的行可重放（ownership 双证：行的
%% ewh_owner_* 列 + bot_id 前缀反查同 Org active Application；两者都过才放行）；
%% 仅已终结态（success/dead）可重放（在途 pending/retry → invalid_request 拒绝，
%% 避免并发重复投递）。DB 侧 uq_ewh_delivery_replay_inflight 保证同一原行
%% **同时最多一条在途重放**——并发重放第二次命中 23505 → idempotency_conflict。
-spec replay_tx(any(), map(), binary()) -> {ok, map()} | {error, {binary(), term()}}.
replay_tx(Conn, Ctx, DeliveryId) when is_binary(DeliveryId), DeliveryId =/= <<>> ->
    case enterprise_webhook_repo:find_delivery_tx(Conn, DeliveryId) of
        {ok, Delivery = #{<<"bot_id">> := BotId}} ->
            case replay_owner_ok(Conn, Ctx, Delivery) of
                true ->
                    replay_finalize(Conn, Ctx, Delivery, BotId);
                false ->
                    metric_replay(rejected),
                    {error, {<<"resource_not_found">>, delivery_not_found}}
            end;
        {ok, _} ->
            metric_replay(rejected),
            {error, {<<"resource_not_found">>, delivery_not_found}};
        {error, notfound} ->
            metric_replay(rejected),
            {error, {<<"resource_not_found">>, delivery_not_found}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end;
replay_tx(_Conn, _Ctx, _DeliveryId) ->
    {error, {<<"invalid_request">>, invalid_delivery_id}}.

%% Match both ledger attribution and the authenticated application. Shared bot
%% principals never authorize another application's delivery.
%% BE11 system 腿分支（ADR-08/PREP-25 §B-6 验证点 4）：双证=ownership 列
%% （ewh_owner_integration_system_id）+ 'esys:' 前缀反解同 Ctx.system_id
%% （镜像 App 双证注释纪律）；active 复核对等物=配置行 status=enabled。
%% 跨域冒充由「前缀物理可分派 + 恰一非空 CHECK」结构性封堵——system Ctx
%% 永无 application_id 键，不可能命中 App 三元组；反向亦然。
replay_owner_ok(
    Conn,
    #{organization_id := OrgId, source_kind := integration_system, integration_system_id := SysId},
    Delivery
) ->
    case
        {
            maps:get(<<"ewh_owner_organization_id">>, Delivery, undefined),
            maps:get(<<"ewh_owner_integration_system_id">>, Delivery, undefined),
            enterprise_webhook_repo:system_of_delivery(maps:get(<<"bot_id">>, Delivery))
        }
    of
        {OrgId, SysId, {ok, SysId}} ->
            case config_row(Conn, #{organization_id => OrgId, integration_system_id => SysId}) of
                {ok, #{<<"status">> := 1}} -> true;
                _ -> false
            end;
        _ ->
            false
    end;
replay_owner_ok(Conn, #{organization_id := OrgId, application_id := AppId}, Delivery) ->
    %% A principal may be shared by multiple applications. Never resolve the
    %% caller from that principal: match the authenticated app and delivery ledger.
    case
        {
            maps:get(<<"ewh_owner_organization_id">>, Delivery, undefined),
            maps:get(<<"ewh_owner_application_id">>, Delivery, undefined),
            enterprise_webhook_repo:principal_of_delivery(maps:get(<<"bot_id">>, Delivery))
        }
    of
        {OrgId, AppId, {ok, Principal}} ->
            case enterprise_application_repo:find_by_id_tx(Conn, AppId) of
                {ok, #{<<"principal_user_id">> := Principal, <<"status">> := <<"active">>}} -> true;
                _ -> false
            end;
        _ ->
            false
    end.

replay_finalize(Conn, Ctx, Delivery, BotId) ->
    case maps:get(<<"status">>, Delivery, <<>>) of
        Status when Status =:= <<"dead">>; Status =:= <<"success">> ->
            replay_insert(Conn, Ctx, Delivery, BotId);
        <<"pending">> ->
            metric_replay(rejected),
            {error, {<<"invalid_request">>, delivery_in_flight}};
        <<"retry">> ->
            metric_replay(rejected),
            {error, {<<"invalid_request">>, delivery_in_flight}};
        _ ->
            metric_replay(rejected),
            {error, {<<"invalid_request">>, delivery_not_replayable}}
    end.

replay_insert(Conn, Ctx, Delivery, BotId) ->
    %% BE11 来源分派：'esys:' 行走 system 腿（端点/代际从配置解析）；其余
    %% 前缀走 App 腿现行链逐字（principal_of_delivery 对 esys: 返回 error，
    %% 若不分派会 crash——PREP-25 §B.3 警告同源）。
    case enterprise_webhook_repo:system_of_delivery(BotId) of
        {ok, SysId} ->
            replay_insert_system(Conn, Ctx, Delivery, BotId, SysId);
        error ->
            replay_insert_app(Conn, Ctx, Delivery, BotId)
    end.

%% @doc system 腿重放入箱：信封沿用原 payload（改 delivery_id），url/代际
%% 从 (org, system) 活配置解析；ownership 沿用原行（同 system），代际取当前。
replay_insert_system(Conn, Ctx, Delivery, BotId, SysId) ->
    case bot_webhook_guard:validate_and_pin(system_url(Conn, Ctx)) of
        {ok, Pin} ->
            NewDeliveryId = new_delivery_id(),
            Env0 =
                try
                    jsone:decode(maps:get(<<"payload">>, Delivery, <<"{}">>))
                catch
                    _:_ -> #{}
                end,
            Env =
                case is_map(Env0) of
                    true -> Env0#{<<"delivery_id">> => NewDeliveryId};
                    false -> #{<<"delivery_id">> => NewDeliveryId}
                end,
            OriginalId = maps:get(<<"delivery_id">>, Delivery),
            Row = #{
                delivery_id => NewDeliveryId,
                bot_id => BotId,
                event_type => maps:get(<<"event_type">>, Delivery, <<"message">>),
                payload => jsone:encode(Env),
                correlation_id => new_correlation_id(),
                idempotency_key => <<"replay-", NewDeliveryId/binary>>,
                webhook_url => system_url(Conn, Ctx),
                webhook_host => maps:get(host, Pin),
                pinned_ip => ip_to_binary(maps:get(ip, Pin)),
                owner_organization_id => maps:get(
                    <<"ewh_owner_organization_id">>, Delivery, undefined
                ),
                owner_integration_system_id =>
                    maps:get(<<"ewh_owner_integration_system_id">>, Delivery, SysId),
                replay_of => OriginalId,
                endpoint_generation => system_generation(Conn, Ctx)
            },
            finish_replay_insert(Conn, Ctx, Delivery, Row);
        {error, Reason} ->
            {error, {<<"invalid_request">>, {ssrf_or_invalid_url, Reason}}}
    end.

%% @doc App 腿重放入箱：现行链逐字（PREP-25 §B-6 验证点 2/4 回归锚）。
replay_insert_app(Conn, Ctx, Delivery, BotId) ->
    Original = maps:get(<<"payload">>, Delivery, <<"{}">>),
    EventId =
        try jsone:decode(Original) of
            #{<<"event_id">> := Eid} -> Eid;
            _ -> new_event_id()
        catch
            _:_ -> new_event_id()
        end,
    {ok, Principal} = enterprise_webhook_repo:principal_of_delivery(BotId),
    case bot_webhook_guard:validate_and_pin(current_url(Conn, Principal)) of
        {ok, Pin} ->
            NewDeliveryId = new_delivery_id(),
            Env0 =
                try
                    jsone:decode(Original)
                catch
                    _:_ -> #{}
                end,
            Env =
                case is_map(Env0) of
                    true -> Env0#{<<"delivery_id">> => NewDeliveryId};
                    false -> #{<<"event_id">> => EventId, <<"delivery_id">> => NewDeliveryId}
                end,
            OriginalId = maps:get(<<"delivery_id">>, Delivery),
            Row = #{
                delivery_id => NewDeliveryId,
                bot_id => BotId,
                event_type => maps:get(<<"event_type">>, Delivery, <<"message">>),
                payload => jsone:encode(Env),
                correlation_id => new_correlation_id(),
                idempotency_key => <<"replay-", NewDeliveryId/binary>>,
                webhook_url => current_url(Conn, Principal),
                webhook_host => maps:get(host, Pin),
                pinned_ip => ip_to_binary(maps:get(ip, Pin)),
                %% 重放行的归属沿用原行（同 App），代际取**当前**配置代际
                %% （重放到当前端点，而不是已废弃的历史端点）
                owner_organization_id => maps:get(
                    <<"ewh_owner_organization_id">>, Delivery, undefined
                ),
                owner_application_id => maps:get(
                    <<"ewh_owner_application_id">>, Delivery, undefined
                ),
                replay_of => OriginalId,
                endpoint_generation => current_generation(Conn, Principal)
            },
            finish_replay_insert(Conn, Ctx, Delivery, Row, OriginalId);
        {error, Reason} ->
            metric_replay(rejected),
            {error, {<<"invalid_request">>, {ssrf_or_invalid_url, Reason}}}
    end.

%% @doc 重放共用收尾（两腿同形：入箱 → REQUIRED_AUDIT 同事务 → 冻结响应
%% {"replayed": true}；duplicate=在途唯一索引仲裁 → idempotency_conflict）。
%% BE11：5 元组=App 腿（insert_delivery_tx + audit_mutation）；4 元组=system
%% 腿（insert_system_delivery_tx + 同 audit_mutation——BE12 审计三件套已
%% source-aware，system Ctx 下 actor_role=enterprise_integration_system）。
finish_replay_insert(Conn, Ctx, Delivery, Row, OriginalId) ->
    case enterprise_webhook_repo:insert_delivery_tx(Conn, Row) of
        {ok, inserted} ->
            replay_audit(Conn, Ctx, OriginalId, Row, Delivery);
        {ok, duplicate} ->
            metric_replay(rejected),
            {error, {<<"idempotency_conflict">>, replay_already_queued}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

finish_replay_insert(Conn, Ctx, Delivery, Row) ->
    case enterprise_webhook_repo:insert_system_delivery_tx(Conn, Row) of
        {ok, inserted} ->
            replay_audit(Conn, Ctx, maps:get(<<"delivery_id">>, Delivery), Row, Delivery);
        {ok, duplicate} ->
            metric_replay(rejected),
            {error, {<<"idempotency_conflict">>, replay_already_queued}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

replay_audit(Conn, Ctx, OriginalId, Row, Delivery) ->
    case
        audit_mutation(
            Conn,
            Ctx,
            OriginalId,
            maps:get(delivery_id, Row),
            maps:get(<<"event_type">>, Delivery, <<"message">>)
        )
    of
        ok ->
            metric_replay(queued),
            {ok, #{<<"replayed">> => true}};
        {error, Reason} ->
            {error, {<<"internal_error">>, {audit, Reason}}}
    end.

%%%===================================================================
%%% 投递执行（bot_webhook_delivery_worker 企业分派目标）
%%%===================================================================

%% @doc 执行单条企业交付（worker execute/1 分派入口；与 bot 路径同一
%% outbox 行/重试表/死信语义）：guard 快照校验 -> secret 解密 ->
%% HMAC-SHA256(ts "." body) 签名 -> sender post -> 2xx 成功 /
%% 4xx 死信 / 5xx-超时 有界重试（[5,30,300] 秒，耗尽 dead）。
%% 每次 attempt 写 bot_delivery_attempt（class/status/latency，无 secret）。
-spec execute_delivery(map()) -> ok.
execute_delivery(Delivery) ->
    Did = maps:get(<<"delivery_id">>, Delivery),
    AttemptNo = maps:get(<<"attempt_count">>, Delivery, 0) + 1,
    try
        do_execute_delivery(Delivery, AttemptNo)
    catch
        Class:Reason ->
            ?ERROR_LOG("[EPGZ04] delivery ~ts crash ~p:~p~n", [Did, Class, Reason]),
            retry(Delivery, AttemptNo, <<"internal_error">>, null, 0, Reason),
            ok
    end.

do_execute_delivery(Delivery, AttemptNo) ->
    Url = maps:get(<<"webhook_url">>, Delivery, <<>>),
    PinnedIP = maps:get(<<"pinned_ip">>, Delivery, <<>>),
    case bot_webhook_guard:validate_pinned(Url, PinnedIP) of
        {ok, Pin} ->
            Host = maps:get(host, Pin),
            Port = maps:get(port, Pin),
            IP = maps:get(ip, Pin),
            PathQS = maps:get(path, Pin),
            IsTls = maps:get(tls, Pin, true),
            %% BE11（PREP-25 §B-6 验证点 2）：secret 解析按前缀分派——
            %% 'eapp:' 现行链逐字；'esys:' 按行内 ewh_owner_* 双列解
            %% enterprise_webhook_config AEAD secret。签名/头/重试/死信/
            %% attempt 审计全链共用（无第二 worker，ADR-08 对等承诺）。
            case resolve_delivery_secret(Delivery, maps:get(<<"bot_id">>, Delivery)) of
                {ok, Secret} ->
                    Body = maps:get(<<"payload">>, Delivery, <<"{}">>),
                    Ts = integer_to_binary(os:system_time(second)),
                    %% plan-gz §7.1 冻结：timestamp "." raw_body（企业合同，
                    %% 与 bot 域 "\n" 分隔各自冻结，互不改写）。
                    SigBase = signature_base(Ts, Body),
                    Sig = sign(Secret, SigBase),
                    Headers = [
                        {?HDR_DELIVERY, maps:get(<<"delivery_id">>, Delivery)},
                        {?HDR_EVENT, maps:get(<<"event_type">>, Delivery, <<"message">>)},
                        {?HDR_TIMESTAMP, Ts},
                        {?HDR_SIGNATURE, Sig}
                    ],
                    T0 = erlang:monotonic_time(millisecond),
                    Res = (sender_mod()):post(IP, Port, IsTls, PathQS, Host, Headers, Body),
                    Lat = erlang:monotonic_time(millisecond) - T0,
                    _ = settle(Delivery, AttemptNo, Res, Lat),
                    ok;
                {error, Reason} ->
                    retry(Delivery, AttemptNo, <<"credential_error">>, null, 0, Reason),
                    ok
            end;
        {error, Reason} ->
            dead(Delivery, AttemptNo, guard_class(Reason), null, 0, Reason),
            ok
    end.

%% 'eapp:' → get_secret(Principal)（现行链逐字）；'esys:' → (org, system)
%% 活配置行 signing_secret_enc 解密（池化连接——worker 无调用方事务，与
%% get_verify_token 同款 elib_pg 池化 query）；两前缀皆非（防御：理论上
%% 不可达——入箱侧前缀恒由本模块组装）→ credential_error 对等路径。
resolve_delivery_secret(Delivery, BotId) ->
    case enterprise_webhook_repo:principal_of_delivery(BotId) of
        {ok, Principal} ->
            enterprise_webhook_repo:get_secret(Principal);
        error ->
            case enterprise_webhook_repo:system_of_delivery(BotId) of
                {ok, SysId} ->
                    case
                        enterprise_webhook_config_repo:secret_enc_of(
                            maps:get(<<"ewh_owner_organization_id">>, Delivery), SysId
                        )
                    of
                        {ok, Enc} -> enterprise_webhook_config_repo:decrypt_secret(Enc);
                        {error, not_found} -> {error, config_missing};
                        {error, Reason} -> {error, Reason}
                    end;
                error ->
                    {error, unknown_delivery_namespace}
            end
    end.

settle(Delivery, AttemptNo, {ok, Code} = Res, Lat) ->
    Did = maps:get(<<"delivery_id">>, Delivery),
    Class = class_of(Code),
    metric_latency(Lat),
    case Class of
        <<"2xx">> ->
            ok = audit(Did, AttemptNo, Class, Code, Lat, <<>>),
            settle_write(success, Did, fun() ->
                bot_webhook_delivery_repo:mark_success(Did, AttemptNo)
            end),
            metric_attempt(success, Class);
        <<"4xx">> ->
            dead(Delivery, AttemptNo, Class, Code, Lat, <<>>);
        _ ->
            retry(Delivery, AttemptNo, Class, Code, Lat, <<>>)
    end,
    Res;
settle(Delivery, AttemptNo, {error, Reason}, Lat) ->
    metric_latency(Lat),
    retry(Delivery, AttemptNo, <<"error">>, null, Lat, Reason),
    {error, Reason}.

retry(Delivery, AttemptNo, Class, Code, Lat, Reason) ->
    Did = maps:get(<<"delivery_id">>, Delivery),
    ok = audit(Did, AttemptNo, Class, Code, Lat, Reason),
    case retries_left(AttemptNo) of
        [] ->
            settle_write(dead, Did, fun() ->
                bot_webhook_delivery_repo:mark_dead(Did, AttemptNo)
            end),
            metric_attempt(dead, Class),
            metric_dead(Class),
            ?WARN_LOG("[EPGZ04] delivery ~ts -> dead after ~p attempts~n", [Did, AttemptNo]),
            ok;
        [After | _] ->
            settle_write(retry, Did, fun() ->
                bot_webhook_delivery_repo:mark_retry(Did, After, AttemptNo, <<>>)
            end),
            metric_attempt(retry, Class),
            ok
    end.

retries_left(AttemptNo) ->
    case AttemptNo =< length(?RETRY_SCHEDULE) of
        true -> [lists:nth(AttemptNo, ?RETRY_SCHEDULE)];
        false -> []
    end.

dead(Delivery, AttemptNo, Class, Code, Lat, Reason) ->
    Did = maps:get(<<"delivery_id">>, Delivery),
    ok = audit(Did, AttemptNo, Class, Code, Lat, Reason),
    settle_write(dead, Did, fun() ->
        bot_webhook_delivery_repo:mark_dead(Did, AttemptNo)
    end),
    metric_attempt(dead, Class),
    metric_dead(Class).

%% 状态落账容错（FULL-03）：账本守卫把终态行冻结、并拒绝非法迁移——若本行已被
%% 另一个执行者终结（并发 worker / 重放竞争），mark_* 会拿到 {rollback, ...}
%% 或直接 raise。那不是投递失败，也不该炸掉 worker 批次：记 WARN 继续。
%% 任何情况下都不吞掉「成功」语义——成功路径的 mark_success 失败同样只留痕。
settle_write(Label, Did, Fun) ->
    try Fun() of
        {ok, _} ->
            ok;
        Other ->
            ?WARN_LOG("[FULL03] delivery ~ts settle ~p rejected: ~p~n", [Did, Label, Other]),
            ok
    catch
        Class:Reason ->
            ?WARN_LOG(
                "[FULL03] delivery ~ts settle ~p crash ~p:~p~n", [Did, Label, Class, Reason]
            ),
            ok
    end.

audit(Did, AttemptNo, Class, Code, Lat, Reason) ->
    Id = iolist_to_binary([
        "ewda-",
        integer_to_binary(erlang:unique_integer([positive])),
        "-",
        integer_to_binary(erlang:phash2({Did, AttemptNo}))
    ]),
    bot_webhook_delivery_repo:insert_attempt(Did, #{
        id => Id,
        attempt_no => AttemptNo,
        status_class => Class,
        http_status => Code,
        latency_ms => Lat,
        error_trunc => err_trunc(Reason)
    }).

err_trunc(Reason) when is_binary(Reason) ->
    case byte_size(Reason) > 200 of
        true -> binary:part(Reason, 0, 200);
        false -> Reason
    end;
err_trunc(Reason) ->
    iolist_to_binary(io_lib:format("~p", [Reason])).

class_of(Code) when Code >= 200, Code < 300 -> <<"2xx">>;
class_of(Code) when Code >= 300, Code < 400 -> <<"3xx">>;
class_of(Code) when Code >= 400, Code < 500 -> <<"4xx">>;
class_of(Code) when Code >= 500 -> <<"5xx">>;
class_of(_) -> <<"other">>.

guard_class(Reason) when is_atom(Reason) -> atom_to_binary(Reason).

sender_mod() ->
    case application:get_env(imboy, bot_webhook_sender_mod) of
        {ok, M} -> M;
        undefined -> bot_webhook_delivery_sender
    end.

%%%===================================================================
%%% FULL-03 可观测：指标（复用 elib_metric 通道）
%%%===================================================================

metric_attempt(Outcome, Class) ->
    _ = elib_metric:increment(?METRIC_ATTEMPT, 1, #{outcome => Outcome, class => Class}),
    ok.

metric_dead(Class) ->
    _ = elib_metric:increment(?METRIC_DEAD, 1, #{class => Class}),
    ok.

metric_latency(LatMs) when is_integer(LatMs), LatMs >= 0 ->
    elib_metric:record(?METRIC_LATENCY, LatMs / 1000);
metric_latency(_) ->
    ok.

metric_emit(Result) ->
    _ = elib_metric:increment(?METRIC_EMIT, 1, #{result => Result}),
    ok.

metric_replay(Result) ->
    _ = elib_metric:increment(?METRIC_REPLAY, 1, #{result => Result}),
    ok.

%%%===================================================================
%%% FULL-03 只读面：投递列表 / 统计 / 保留窗口
%%%===================================================================

%% @doc 本 Application 的投递列表一页 + 健康度摘要（CP-CON-02 / DEC-INT23-COMPAT：
%% CURSOR-V2 签名游标 keyset 分页，排序冻结 created_at DESC, delivery_id DESC）。
%% 响应**不含 payload**（无正文/无 secret/无签名 URL），只有元数据 + 计数。
%%
%% Params（atom 键）：
%%   cursor    :: binary() | undefined（上一页 next_cursor）
%%   page_size :: integer() | undefined（缺省 DefaultSize；[1,?MAX_PAGE_SIZE]，
%%                越界/非整数一律 400 invalid_request，拒绝不静默截断）
%%   status    :: binary() | undefined（参与 SQL 过滤与游标 filter 绑定）
%% 旧 offset 参数 page / size 任一出现 → {error, {cursor_required_v1, _}}
%% （versioned 400：DEC-INT23-COMPAT——不存在「带着 page 用游标」的过渡形态）。
%%
%% 游标为 CURSOR-V2 签名形态（§10.1；签名/验签本体在 src/lib/
%% enterprise_cursor_v2.erl）：malformed / tampered / foreign-family /
%% foreign 绑定（org/app/status filter）/ expired（>24h）一律 400
%% invalid_request（不回显原因）；签名密钥缺失/非法 → 503
%% security_gate_closed（has_more 页签不出下一页同样 503，绝不伪装成末页）。
%% 游标只含排序键（created_at/delivery_id），不含任何 PII/正文。
-spec deliveries_tx(any(), map(), map(), pos_integer()) ->
    {ok, map()} | {error, {binary(), term()}}.
deliveries_tx(Conn, Ctx, Params, DefaultSize) when is_map(Params) ->
    case legacy_offset_params(Params) of
        true ->
            {error, {?CURSOR_REQUIRED_V1, legacy_offset_params_removed}};
        false ->
            OrgId = maps:get(organization_id, Ctx),
            AppId = maps:get(application_id, Ctx),
            Status = status_filter(maps:get(status, Params, undefined)),
            case page_size_opts(Params, DefaultSize) of
                {ok, PageSize} ->
                    case resolve_cursor(maps:get(cursor, Params, undefined), Ctx, Status) of
                        {ok, After} ->
                            case
                                enterprise_webhook_repo:page_deliveries_tx(
                                    Conn, OrgId, AppId, Status, After, PageSize + 1
                                )
                            of
                                {ok, Rows} when length(Rows) > PageSize ->
                                    {Items, _Extra} = lists:split(PageSize, Rows),
                                    reply_deliveries_page(
                                        Conn, Ctx, Status, Items, PageSize, true
                                    );
                                {ok, Rows} ->
                                    reply_deliveries_page(
                                        Conn, Ctx, Status, Rows, PageSize, false
                                    );
                                {error, Reason} ->
                                    {error, {<<"internal_error">>, Reason}}
                            end;
                        {error, {<<"security_gate_closed">>, _}} = Gate ->
                            Gate;
                        {error, Detail} ->
                            {error, {<<"invalid_request">>, Detail}}
                    end;
                {error, Detail} ->
                    {error, {<<"invalid_request">>, Detail}}
            end
    end;
deliveries_tx(_Conn, _Ctx, _Params, _DefaultSize) ->
    {error, {<<"invalid_request">>, invalid_params}}.

%% 旧 offset 参数门（DEC-INT23-COMPAT）：page/size 任一出现即拒——
%% versioned 400 提示迁移到 cursor/page_size（handler 与 logic 双侧守门）。
-spec legacy_offset_params(map()) -> boolean().
legacy_offset_params(Params) ->
    maps:is_key(page, Params) orelse maps:is_key(size, Params).

%% @doc page_size 契约：缺省 DefaultSize；显式给出须为 [1, ?MAX_PAGE_SIZE]
%% 整数——越界/非整数一律拒绝（不静默截断，与 directory 读面同纪律）。
-spec page_size_opts(map(), pos_integer()) -> {ok, pos_integer()} | {error, term()}.
page_size_opts(Params, DefaultSize) ->
    case maps:get(page_size, Params, undefined) of
        undefined ->
            {ok, DefaultSize};
        N when is_integer(N), N >= 1, N =< ?MAX_PAGE_SIZE ->
            {ok, N};
        _ ->
            {error, {page_size_out_of_range, ?MAX_PAGE_SIZE}}
    end.

%% @doc 投递页组装：has_more 时先签下一页游标（密钥缺失 → 503，不伪装成
%% 末页），再取健康度摘要。Limit+1 的额外行只用于 has_more 判定，不进 items。
-spec reply_deliveries_page(
    any(), map(), undefined | binary(), [map()], pos_integer(), boolean()
) ->
    {ok, map()} | {error, {binary(), term()}}.
reply_deliveries_page(Conn, Ctx, Status, Items, PageSize, HasMore) ->
    Next =
        case HasMore of
            false -> null;
            true -> sign_page_cursor(Ctx, Status, sort_tuple(Items))
        end,
    case Next of
        {error, _} = Err ->
            Err;
        _ ->
            case delivery_stats_tx(Conn, Ctx) of
                {ok, Summary} ->
                    {ok, #{
                        <<"items">> => Items,
                        <<"page_size">> => PageSize,
                        <<"has_more">> => HasMore,
                        <<"next_cursor">> => Next,
                        <<"summary">> => Summary
                    }};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end
    end.

%% @doc 下一页 keyset sort_tuple（§10.2 页族 webhook_deliveries；只含排序键
%% 不含 PII）：[末行 created_at, 末行 delivery_id]——delivery_id 兜底保证
%% 重复 created_at 的稳定翻页（无重无漏）。
-spec sort_tuple([map()]) -> [binary(), ...].
sort_tuple(Items) ->
    Last = lists:last(Items),
    [maps:get(<<"created_at">>, Last), maps:get(<<"delivery_id">>, Last)].

%% ===================================================================
%% CURSOR-V2（§10.1）：验签 + 绑定 → keyset pivot；签发下一页游标
%% ===================================================================

%% @doc 游标求值：verify → family/org/app/filter(status) 逐字段绑定 →
%% sort_tuple 形状。无游标 → {ok, undefined}（首页）。
%% malformed / tampered / foreign-family / foreign 绑定 / expired → invalid；
%% 签名密钥缺失 → security_gate_closed（调用方 503）。
-spec resolve_cursor(undefined | binary(), map(), undefined | binary()) ->
    {ok, undefined | {binary(), binary()}} | {error, term()}.
resolve_cursor(undefined, _Ctx, _Status) ->
    {ok, undefined};
resolve_cursor(Cursor, Ctx, Status) when is_binary(Cursor) ->
    case enterprise_cursor_v2:signing_key() of
        {ok, Key} ->
            case enterprise_cursor_v2:verify(Cursor, Key) of
                {ok, Payload} ->
                    binds_current(Payload, Ctx, Status);
                {error, _InvalidOrExpired} ->
                    %% 不回显原因（§10.1）；expired 与 invalid 同为 400。
                    {error, invalid_cursor}
            end;
        {error, key_unavailable} ->
            {error, {<<"security_gate_closed">>, cursor_signing_key_unavailable}}
    end;
resolve_cursor(_Cursor, _Ctx, _Status) ->
    {error, invalid_cursor}.

%% 绑定比对（§10.1 handler 义务）：family / organization_id / application_id /
%% filter（status 整 map 相等——换 status 的旧游标不得翻新过滤行集）。
-spec binds_current(map(), map(), undefined | binary()) ->
    {ok, {binary(), binary()}} | {error, term()}.
binds_current(Payload, Ctx, Status) ->
    Filter = status_filter_map(Status),
    Binds =
        maps:get(<<"family">>, Payload, undefined) =:= ?CURSOR_FAMILY andalso
            maps:get(<<"organization_id">>, Payload, undefined) =:=
                maps:get(organization_id, Ctx, undefined) andalso
            maps:get(<<"application_id">>, Payload, undefined) =:=
                maps:get(application_id, Ctx, undefined) andalso
            maps:get(<<"filter">>, Payload, undefined) =:= Filter,
    case Binds of
        true ->
            pivot_of(maps:get(<<"sort_tuple">>, Payload, undefined));
        false ->
            {error, invalid_cursor}
    end.

%% sort_tuple 形状冻结：[created_at, delivery_id] 双 binary（RFC3339 时间串 +
%% delivery id）；形状不符（跨族形状/缺键/非 binary）一律拒。
-spec pivot_of(term()) -> {ok, {binary(), binary()}} | {error, term()}.
pivot_of([CreatedAt, DeliveryId]) when
    is_binary(CreatedAt),
    byte_size(CreatedAt) > 0,
    is_binary(DeliveryId),
    byte_size(DeliveryId) > 0
->
    {ok, {CreatedAt, DeliveryId}};
pivot_of(_SortTuple) ->
    {error, invalid_cursor}.

%% @doc 下一页游标签发（build_payload 规范形态）。密钥缺失 → 503
%% security_gate_closed（has_more 页不得伪装成末页）；payload 不可规范化 →
%% internal_error。
-spec sign_page_cursor(map(), undefined | binary(), [binary()]) ->
    binary() | {error, {binary(), term()}}.
sign_page_cursor(Ctx, Status, SortTuple) ->
    case enterprise_cursor_v2:signing_key() of
        {ok, Key} ->
            Payload = enterprise_cursor_v2:build_payload(
                ?CURSOR_FAMILY,
                maps:get(organization_id, Ctx, undefined),
                maps:get(application_id, Ctx, undefined),
                status_filter_map(Status),
                SortTuple,
                os:system_time(second)
            ),
            case enterprise_cursor_v2:sign(Payload, Key) of
                {ok, Cursor} when is_binary(Cursor) ->
                    Cursor;
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {error, key_unavailable} ->
            {error, {<<"security_gate_closed">>, cursor_signing_key_unavailable}}
    end.

%% 游标 filter 的冻结表示：无 status 过滤 → #{}；有 → 整值绑定（换 status
%% 的旧游标一律拒）。
-spec status_filter_map(undefined | binary()) -> map().
status_filter_map(undefined) ->
    #{};
status_filter_map(Status) when is_binary(Status) ->
    #{<<"status">> => Status}.

%% @doc 投递健康度：状态计数 + 尝试/重试次数 + 死信数 + 成功率。
%% 成功率口径：success / (success + dead)——**在途（pending/retry）不计入分母**，
%% 因此「成功率」不会因为刚入箱还没投递而虚低。
-spec delivery_stats_tx(any(), map()) -> {ok, map()} | {error, {binary(), term()}}.
delivery_stats_tx(Conn, Ctx) ->
    OrgId = maps:get(organization_id, Ctx),
    AppId = maps:get(application_id, Ctx),
    case enterprise_webhook_repo:delivery_stats_tx(Conn, OrgId, AppId) of
        {ok, Stats} ->
            Success = maps:get(<<"success">>, maps:get(<<"status_counts">>, Stats), 0),
            Dead = maps:get(<<"dead_letter_count">>, Stats, 0),
            Settled = Success + Dead,
            Rate =
                case Settled of
                    0 -> null;
                    _ -> Success / Settled
                end,
            {ok, Stats#{
                <<"success_count">> => Success,
                <<"success_rate">> => Rate,
                <<"in_flight_count">> =>
                    maps:get(<<"pending">>, maps:get(<<"status_counts">>, Stats), 0) +
                    maps:get(<<"retry">>, maps:get(<<"status_counts">>, Stats), 0)
            }};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%% @doc 保留窗口（天）：配置缺省 30；只读集合，不做物理删除。
-spec retention_days() -> pos_integer().
retention_days() ->
    case config_ds:env(enterprise_webhook_retention_days, ?DEFAULT_RETENTION_DAYS) of
        D when is_integer(D), D > 0 -> D;
        _ -> ?DEFAULT_RETENTION_DAYS
    end.

%% @doc 保留窗口只读集合：已终结 + 早于 cutoff 的企业投递（在途永不入选）。
-spec purgeable_tx(any(), map(), pos_integer()) ->
    {ok, [map()]} | {error, {binary(), term()}}.
purgeable_tx(Conn, Ctx, Days) ->
    OrgId = maps:get(organization_id, Ctx),
    AppId = maps:get(application_id, Ctx),
    case enterprise_webhook_repo:purgeable_tx(Conn, OrgId, AppId, Days) of
        {ok, Rows} -> {ok, Rows};
        {error, Reason} -> {error, {<<"internal_error">>, Reason}}
    end.

status_filter(undefined) ->
    undefined;
status_filter(Status) when is_binary(Status) ->
    case lists:member(Status, [<<"pending">>, <<"retry">>, <<"success">>, <<"dead">>]) of
        true -> Status;
        false -> undefined
    end;
status_filter(_) ->
    undefined.

%%%===================================================================
%%% Internal
%%%===================================================================

subscribed(Conn, Principal, EventType) ->
    case enterprise_webhook_repo:find_bot_config_tx(Conn, Principal) of
        {ok, #{<<"status">> := 1, <<"events">> := EventsJson}} ->
            Events =
                try
                    jsone:decode(EventsJson)
                catch
                    _:_ -> []
                end,
            is_list(Events) andalso lists:member(EventType, Events);
        _ ->
            false
    end.

current_url(Conn, Principal) ->
    case enterprise_webhook_repo:find_bot_config_tx(Conn, Principal) of
        {ok, #{<<"webhook_url">> := Url, <<"status">> := 1}} when Url =/= <<>> ->
            Url;
        _ ->
            <<>>
    end.

application_of(Conn, Ctx, Principal) ->
    enterprise_webhook_repo:find_application_by_principal_tx(
        Conn, maps:get(organization_id, Ctx), Principal
    ).

%% 协议、主机与 IP 统一交给 configure_tx 中的 SSRF guard；此处只限制输入大小。
valid_url(Url) when is_binary(Url) ->
    byte_size(Url) =< 2048;
valid_url(_) ->
    false.

valid_events(Events) when is_list(Events) ->
    length(Events) =< length(?EVENTS_WHITELIST) andalso
        lists:all(fun(E) -> lists:member(E, ?EVENTS_WHITELIST) end, Events);
valid_events(_) ->
    false.

status_of(enabled) -> enabled;
status_of(disabled) -> disabled;
status_of(_) -> invalid.

new_secret() ->
    %% 32B CSPRNG base64url（无 padding）——credential 同款熵。
    Base64 = base64url(crypto:strong_rand_bytes(32)),
    <<"whsec_", Base64/binary>>.

base64_url_encode(Bin) ->
    base64:encode(Bin, #{padding => false}).

base64url(Bin) ->
    Url = base64_url_encode(Bin),
    binary:replace(Url, <<"+">>, <<"-">>, [global]).

new_event_id() ->
    iolist_to_binary([
        "evt-",
        integer_to_binary(erlang:unique_integer([positive])),
        "-",
        binary:encode_hex(crypto:strong_rand_bytes(8))
    ]).

new_delivery_id() ->
    iolist_to_binary([
        "ewd-",
        integer_to_binary(erlang:unique_integer([positive])),
        "-",
        binary:encode_hex(crypto:strong_rand_bytes(8))
    ]).

new_correlation_id() ->
    binary:encode_hex(crypto:strong_rand_bytes(16)).

ip_to_binary(IP) when is_tuple(IP) ->
    iolist_to_binary(inet:ntoa(IP)).

occurred_at() ->
    elib_dt:to_rfc3339(erlang:system_time(millisecond), millisecond).

%% ===================================================================
%% INT-BE-03 冻结政策审计接线（REQUIRED_AUDIT 条目统一入口）
%% ===================================================================

%% @doc INT-12 配置审计（webhook.configured）：调用
%% enterprise_audit_event_repo:append_tx/3（append-only 真源的唯一 repo 入口）
%% 在调用方事务内落审计行；actor_role 恒为 enterprise_application；resource_id
%% 恒 null（配置锚在 principal bot 行，resource_id 用 detail.application_id）；
%% detail 只放结构化摘要，无 secret / 无 verify_token / 无 Authorization。
-spec audit_configure(any(), map(), binary(), term(), atom(), boolean()) ->
    ok | {error, term()}.
audit_configure(Conn, Ctx, Url, Events, Status, Rotate) ->
    Detail = #{
        <<"url">> => Url,
        <<"events">> => Events,
        <<"status">> => atom_to_binary(Status, utf8),
        <<"rotated">> => Rotate,
        <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
    },
    case
        enterprise_audit_event_repo:append_tx(Conn, maps:get(organization_id, Ctx), #{
            resource_type => <<"enterprise_webhook_config">>,
            resource_id => maps:get(application_id, Ctx, null),
            action => <<"webhook.configured">>,
            actor_user_id => maps:get(principal_user_id, Ctx, undefined),
            actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
            detail => maps:merge(Detail, enterprise_internal_auth:audit_detail(Ctx))
        })
    of
        {ok, _AuditId} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc INT-13 重放审计（webhook.delivery.replayed）：detail 放原投递
%% delivery_id / 新投递 delivery_id / event_type；resource_id 恒 null
%% （delivery_id 是 binary 出站 ID，非 bigint 资源）。
-spec audit_mutation(any(), map(), binary() | undefined, binary(), binary()) ->
    ok | {error, term()}.
audit_mutation(Conn, Ctx, OriginalId, NewDeliveryId, EventType) ->
    Detail = #{
        <<"original_delivery_id">> => OriginalId,
        <<"delivery_id">> => NewDeliveryId,
        <<"event_type">> => EventType,
        <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
    },
    case
        enterprise_audit_event_repo:append_tx(Conn, maps:get(organization_id, Ctx), #{
            resource_type => <<"bot_delivery">>,
            resource_id => null,
            action => <<"webhook.delivery.replayed">>,
            actor_user_id => maps:get(principal_user_id, Ctx, undefined),
            actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
            detail => maps:merge(Detail, enterprise_internal_auth:audit_detail(Ctx))
        })
    of
        {ok, _AuditId} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% @doc INT-32 测试投递审计（webhook.test_delivered）：detail 放
%% delivery_id / endpoint_generation / event_type；resource_id 恒 null
%% （delivery_id 是 binary 出站 ID，非 bigint 资源，与 INT-13 同口径）。
-spec audit_test_delivery(any(), map(), binary(), integer()) ->
    ok | {error, term()}.
audit_test_delivery(Conn, Ctx, DeliveryId, Generation) ->
    Detail = #{
        <<"delivery_id">> => DeliveryId,
        <<"event_type">> => ?EVENT_PING,
        <<"endpoint_generation">> => Generation,
        <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
    },
    case
        enterprise_audit_event_repo:append_tx(Conn, maps:get(organization_id, Ctx), #{
            resource_type => <<"bot_delivery">>,
            resource_id => null,
            action => <<"webhook.test_delivered">>,
            actor_user_id => maps:get(principal_user_id, Ctx, undefined),
            actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
            detail => maps:merge(Detail, enterprise_internal_auth:audit_detail(Ctx))
        })
    of
        {ok, _AuditId} -> ok;
        {error, Reason} -> {error, Reason}
    end.

%% principal 预取（webhook 配置归属判定在 handler 编排，此处只补 ctx；
%% 宽松降级：查不到不注入、不报错）。须在事务连接上调用（Conn 由调用方
%% 传入，不自建连接不开新事务）。
-spec with_principal_tx(any(), map()) -> map().
%% BE05（FP-05-4 emit 行）：ibs_ Ctx 禁预取 App principal（函数体硬取
%% application_id 会 badarg——BE08 F-2 message_logic 同款 guard 先例）；
%% system/ibs_ 侧 principal 语义缺省，Ctx 原样返回，emit 旁路判定照旧。
with_principal_tx(_Conn, #{source_kind := integration_system} = Ctx) ->
    Ctx;
with_principal_tx(Conn, Ctx) ->
    AppId = maps:get(application_id, Ctx),
    OrgId = maps:get(organization_id, Ctx),
    case enterprise_application_repo:find_tx(Conn, OrgId, AppId) of
        {ok, App} ->
            case maps:get(<<"principal_user_id">>, App, null) of
                P when is_integer(P), P > 0 -> Ctx#{principal_user_id => P};
                _ -> Ctx
            end;
        _ ->
            Ctx
    end.

%% @doc 读面 ctx：与 configure 同源的 principal 链路解析（无 principal →
%% 明确错误，不给存在性 oracle）。硬失败三元组：{ok, Ctx} |
%% {error, invalid_request | resource_not_found}。须在事务连接上调用。
-spec delivery_ctx_tx(any(), map()) ->
    {ok, map()} | {error, binary()}.
%% BE11 system 腿分支（PREP-15 §C.3）：ibs_ 认证域注入 Ctx（org+system）→
%% 以活配置行存在性解析；无行 → resource_not_found（与 App 腿同一「不给
%% 存在性 oracle」纪律——404 语义不区分未配置与越权）。
delivery_ctx_tx(Conn, #{source_kind := integration_system} = Ctx0) ->
    case
        config_row(
            Conn,
            #{
                organization_id => maps:get(organization_id, Ctx0),
                integration_system_id => maps:get(integration_system_id, Ctx0)
            }
        )
    of
        {ok, _} -> {ok, Ctx0};
        {error, not_found} -> {error, <<"resource_not_found">>};
        {error, _Reason} -> {error, <<"internal_error">>}
    end;
delivery_ctx_tx(Conn, Ctx0) ->
    AppId = maps:get(application_id, Ctx0, undefined),
    case is_integer(AppId) of
        true ->
            %% find_tx/3 以 (organization_id, id) 定位（Org 边界在 SQL 内强制，
            %% F2 修复：原 arity-2 调用运行时 undef → INT-23 真实 500）。
            case
                enterprise_application_repo:find_tx(
                    Conn, maps:get(organization_id, Ctx0), AppId
                )
            of
                {ok, App} ->
                    case maps:get(<<"principal_user_id">>, App, null) of
                        P when is_integer(P), P > 0 -> {ok, Ctx0#{principal_user_id => P}};
                        _ -> {error, <<"invalid_request">>}
                    end;
                _ ->
                    {error, <<"resource_not_found">>}
            end;
        false ->
            {error, <<"invalid_request">>}
    end.

%%%===================================================================
%%% BE11 来源维度配置面（INT-52 自服务 upsert / GI-23 admin 重放 /
%%% INT-53 system 投递列表）
%%%===================================================================

%% @doc INT-52（INT01-FROZEN）：system 腿自服务
%% webhook 配置（upsert 语义保留——INT-12 冻结合同镜像）。与 App configure_tx
%% 两点有意差异：(a) 首建/rotate 响应含 secret_once（App 域现行 `secret` 裸键
%% 逻辑不改——PRD §7 零回归）；(b) 无 App-principal 依赖（新配置表路径）。
%% Ctx = ibs_ 认证域注入 #{organization_id, source_kind => integration_system,
%% integration_system_id}（SD-01 X-Imboy-Organization 已解析内部 org）。
%% Input（atom 键，INT-12 同形）：url 必填 / events 必填非空 ⊆ 8 值白名单 /
%% status 可填 / rotate 可填 boolean。
-spec configure_system_tx(any(), map(), map()) -> {ok, map()} | {error, {binary(), term()}}.
configure_system_tx(Conn, Ctx, Input) when is_map(Input) ->
    Url = maps:get(url, Input, undefined),
    Events = maps:get(events, Input, undefined),
    Status = status_of(maps:get(status, Input, enabled)),
    Rotate = maps:get(rotate, Input, false) =:= true,
    OrgId = maps:get(organization_id, Ctx, undefined),
    SysId = maps:get(integration_system_id, Ctx, undefined),
    case is_integer(OrgId) andalso is_integer(SysId) of
        false ->
            {error, {<<"invalid_request">>, invalid_request}};
        true ->
            %% 来源维度订阅必须显式选事件（PREP-15 §A.1 GI-16 前置校验 4：
            %% 空列表非法——与 App INT-12「空列表=只停用」有意不同）。
            case
                Status =/= invalid andalso valid_url(Url) andalso
                    valid_events_system(Events)
            of
                false ->
                    {error, {<<"invalid_request">>, invalid_webhook_config}};
                true ->
                    case bot_webhook_guard:validate_and_pin(Url) of
                        {ok, _Pin} ->
                            configure_system_guarded(Conn, Ctx, Url, Events, Status, Rotate);
                        {error, Reason} ->
                            {error, {<<"invalid_request">>, {ssrf_or_invalid_url, Reason}}}
                    end
            end
    end;
configure_system_tx(_Conn, _Ctx, _Input) ->
    {error, {<<"invalid_request">>, input_not_map}}.

configure_system_guarded(Conn, Ctx, Url, Events, Status, Rotate) ->
    StatusInt = status_int(Status),
    case enterprise_webhook_config_repo:find_live_tx(Conn, org(Ctx), system_id(Ctx)) of
        {ok, Row} ->
            %% upsert 更新腿：rotate=true 时先换密钥（E-2 立即失效，无双
            %% 密钥并行窗），endpoint 更新随后（同事务）。
            SecretOnce =
                case Rotate of
                    true -> rotate_system_secret(Conn, Row);
                    false -> {ok, no_rotation}
                end,
            case SecretOnce of
                {ok, Secret0} ->
                    case
                        enterprise_webhook_config_repo:update_endpoint_tx(
                            Conn,
                            maps:get(<<"id">>, Row),
                            Url,
                            jsone:encode(Events),
                            StatusInt,
                            maps:get(<<"configuration_version">>, Row)
                        )
                    of
                        {ok, bumped} ->
                            finish_system_configure(
                                Conn, Ctx, Row, Url, Events, Status, Rotate, Secret0
                            );
                        {error, version_conflict} ->
                            %% 自服务 upsert 无 expected_version 入参——并发
                            %% 版本漂移按 409 语义外抛（提示重读后重试）。
                            {error, {<<"version_conflict">>, configuration_version_conflict}};
                        {error, Reason} ->
                            {error, {<<"internal_error">>, Reason}}
                    end;
                {error, {Code, _}} = Err when is_binary(Code) ->
                    Err;
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {error, not_found} ->
            %% 首建腿：new_secret() CSPRNG 独立生成（输入零依赖任何入站密钥
            %% ——ACC-8.6.4 生成侧证明点：本路径全程不经 bot_username/1）。
            Secret = new_secret(),
            case enterprise_webhook_config_repo:encrypt_secret(Secret) of
                {ok, Enc} ->
                    Row = #{
                        id => enterprise_webhook_config_repo:next_id(),
                        organization_id => org(Ctx),
                        integration_system_id => system_id(Ctx),
                        url => Url,
                        events_json => jsone:encode(Events),
                        status => StatusInt,
                        signing_secret_enc => Enc
                    },
                    case enterprise_webhook_config_repo:insert_tx(Conn, Row) of
                        {ok, Created} ->
                            case audit_system_configure(Conn, Ctx, Url, Events, Status, true) of
                                ok ->
                                    {ok,
                                        system_configure_result(
                                            Created, Events, Status, true, Secret
                                        )};
                                {error, Reason} ->
                                    {error, {<<"internal_error">>, {audit, Reason}}}
                            end;
                        {error, config_conflict} ->
                            {error, {<<"webhook_config_conflict">>, config_exists_use_rotate}};
                        {error, system_not_found} ->
                            {error, {<<"system_not_found">>, system_not_found}};
                        {error, Reason} ->
                            {error, {<<"internal_error">>, Reason}}
                    end;
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

rotate_system_secret(Conn, Row) ->
    Secret = new_secret(),
    case enterprise_webhook_config_repo:encrypt_secret(Secret) of
        {ok, Enc} ->
            case
                enterprise_webhook_config_repo:rotate_secret_tx(
                    Conn, maps:get(<<"id">>, Row), Enc
                )
            of
                {ok, bumped} -> {ok, Secret};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

finish_system_configure(Conn, Ctx, Row, Url, Events, Status, Rotate, Secret) ->
    case audit_system_configure(Conn, Ctx, Url, Events, Status, Rotate) of
        ok ->
            {ok, system_configure_result(Row, Events, Status, Rotate, Secret)};
        {error, Reason} ->
            {error, {<<"internal_error">>, {audit, Reason}}}
    end.

%% secret_once 外壳（PREP-15 §A.1.1）：明文仅首建/rotate 写响应出现一次；
%% rotate=false 的更新响应不携带 secret 键（App 域 `secret` 裸键合同不动）。
system_configure_result(Row, Events, Status, Rotated, Secret) ->
    Base = #{
        <<"url">> => maps:get(<<"url">>, Row, null),
        <<"events">> => Events,
        <<"status">> => atom_to_binary(Status, utf8),
        <<"rotated">> => Rotated,
        <<"endpoint_generation">> => maps:get(<<"endpoint_generation">>, Row, 0),
        <<"configuration_version">> => maps:get(<<"configuration_version">>, Row, 1)
    },
    case Rotated of
        true ->
            Base#{
                <<"secret_once">> => #{
                    <<"webhook_id">> => tsid_str(maps:get(<<"id">>, Row, null)),
                    <<"mode">> => <<"rotate">>,
                    <<"secret">> => Secret,
                    <<"generated_at">> => occurred_at()
                }
            };
        false ->
            Base
    end.

audit_system_configure(Conn, Ctx, Url, Events, Status, Rotated) ->
    Detail = #{
        <<"url">> => Url,
        <<"events">> => Events,
        <<"status">> => atom_to_binary(Status, utf8),
        <<"rotated">> => Rotated,
        <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
    },
    case
        enterprise_audit_event_repo:append_tx(Conn, maps:get(organization_id, Ctx), #{
            resource_type => <<"enterprise_webhook_config">>,
            resource_id => maps:get(integration_system_id, Ctx, null),
            action => <<"webhook.configured">>,
            actor_user_id => null,
            actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
            detail => maps:merge(Detail, enterprise_internal_auth:audit_detail(Ctx))
        })
    of
        {ok, _AuditId} -> ok;
        {error, Reason} -> {error, Reason}
    end.

valid_events_system(Events) when is_list(Events), Events =/= [] ->
    length(Events) =< length(?EVENTS_WHITELIST) andalso
        lists:all(fun(E) -> lists:member(E, ?EVENTS_WHITELIST) end, Events);
valid_events_system(_) ->
    false.

status_int(enabled) -> 1;
status_int(disabled) -> 0.

org(#{organization_id := O}) -> O.
system_id(#{integration_system_id := S}) -> S.

tsid_str(null) -> null;
tsid_str(Id) when is_integer(Id) -> integer_to_binary(Id);
tsid_str(Id) -> Id.

%% @doc GI-23（INT01-FROZEN）：Admin 人工重放（ACC-NEG-24 ⑤ 权限
%% 载体）。与 internal 重放共用同一 replay 核（终态判定 + uq_ewh_delivery_
%% replay_inflight 在途唯一共享——PREP-15 §F-8 采纳）；owner Ctx 从账本行
%% 重建（admin 不持 org/system 语境），actor 归 platform_admin（审计 actor_
%% role 由调用面 adm 中间件注入 detail）。权限门（enterprise_business:write
%% 仅 role_id=1）在路由 auth_context/required_permission 层执行（普通角色
%% 403 在到达本函数前被拒——NEG-24⑤ 断言载体）。
-spec admin_replay_tx(any(), binary()) -> {ok, map()} | {error, {binary(), term()}}.
admin_replay_tx(Conn, DeliveryId) when is_binary(DeliveryId), DeliveryId =/= <<>> ->
    case enterprise_webhook_repo:find_delivery_tx(Conn, DeliveryId) of
        {ok, Delivery = #{<<"bot_id">> := BotId}} ->
            case ledger_ctx_of(Delivery) of
                {ok, Ctx} ->
                    case replay_owner_ok(Conn, Ctx, Delivery) of
                        true ->
                            replay_finalize(Conn, Ctx, Delivery, BotId);
                        false ->
                            metric_replay(rejected),
                            {error, {<<"resource_not_found">>, delivery_not_found}}
                    end;
                {error, Detail} ->
                    {error, {<<"invalid_request">>, Detail}}
            end;
        {ok, _} ->
            metric_replay(rejected),
            {error, {<<"resource_not_found">>, delivery_not_found}};
        {error, notfound} ->
            metric_replay(rejected),
            {error, {<<"resource_not_found">>, delivery_not_found}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end;
admin_replay_tx(_Conn, _DeliveryId) ->
    {error, {<<"invalid_request">>, invalid_delivery_id}}.

%% 账本行 → owner Ctx（重放核复用的最小 Ctx；恰一 CHECK 保证恒一腿命中）。
ledger_ctx_of(#{<<"ewh_owner_organization_id">> := OrgId} = Delivery) when is_integer(OrgId) ->
    case maps:get(<<"ewh_owner_integration_system_id">>, Delivery, undefined) of
        SysId when is_integer(SysId) ->
            {ok, #{
                organization_id => OrgId,
                source_kind => integration_system,
                integration_system_id => SysId
            }};
        _ ->
            case maps:get(<<"ewh_owner_application_id">>, Delivery, undefined) of
                AppId when is_integer(AppId) ->
                    {ok, #{organization_id => OrgId, application_id => AppId}};
                _ ->
                    {error, unowned_delivery}
            end
    end;
ledger_ctx_of(_) ->
    {error, unowned_delivery}.

%% @doc INT-53（INT01-FROZEN）：system 腿投递列表（CURSOR-V2 keyset，
%% 新页族 webhook_deliveries_system——与 App 族物理分族防串页；绑定
%% family/org/system/filter 逐字段对照 App binds_current 同构）。
-spec deliveries_system_tx(any(), map(), map(), pos_integer()) ->
    {ok, map()} | {error, {binary(), term()}}.
deliveries_system_tx(Conn, Ctx, Params, DefaultSize) when is_map(Params) ->
    case legacy_offset_params(Params) of
        true ->
            {error, {?CURSOR_REQUIRED_V1, legacy_offset_params_removed}};
        false ->
            OrgId = maps:get(organization_id, Ctx),
            SysId = maps:get(integration_system_id, Ctx),
            Status = status_filter(maps:get(status, Params, undefined)),
            case page_size_opts(Params, DefaultSize) of
                {ok, PageSize} ->
                    case resolve_cursor_system(maps:get(cursor, Params, undefined), Ctx, Status) of
                        {ok, After} ->
                            case
                                enterprise_webhook_repo:page_deliveries_system_tx(
                                    Conn, OrgId, SysId, Status, After, PageSize + 1
                                )
                            of
                                {ok, Rows} when length(Rows) > PageSize ->
                                    {Items, _Extra} = lists:split(PageSize, Rows),
                                    reply_deliveries_system_page(
                                        Conn, Ctx, Status, Items, PageSize, true
                                    );
                                {ok, Rows} ->
                                    reply_deliveries_system_page(
                                        Conn, Ctx, Status, Rows, PageSize, false
                                    );
                                {error, Reason} ->
                                    {error, {<<"internal_error">>, Reason}}
                            end;
                        {error, {<<"security_gate_closed">>, _}} = Gate ->
                            Gate;
                        {error, Detail} ->
                            {error, {<<"invalid_request">>, Detail}}
                    end;
                {error, Detail} ->
                    {error, {<<"invalid_request">>, Detail}}
            end
    end;
deliveries_system_tx(_Conn, _Ctx, _Params, _DefaultSize) ->
    {error, {<<"invalid_request">>, invalid_params}}.

-define(CURSOR_FAMILY_SYSTEM, <<"webhook_deliveries_system">>).

resolve_cursor_system(undefined, _Ctx, _Status) ->
    {ok, undefined};
resolve_cursor_system(Cursor, Ctx, Status) when is_binary(Cursor) ->
    case enterprise_cursor_v2:signing_key() of
        {ok, Key} ->
            case enterprise_cursor_v2:verify(Cursor, Key) of
                {ok, Payload} -> binds_current_system(Payload, Ctx, Status);
                {error, _} -> {error, invalid_cursor}
            end;
        {error, key_unavailable} ->
            {error, {<<"security_gate_closed">>, cursor_signing_key_unavailable}}
    end;
resolve_cursor_system(_Cursor, _Ctx, _Status) ->
    {error, invalid_cursor}.

binds_current_system(Payload, Ctx, Status) ->
    Filter = status_filter_map(Status),
    Binds =
        maps:get(<<"family">>, Payload, undefined) =:= ?CURSOR_FAMILY_SYSTEM andalso
            maps:get(<<"organization_id">>, Payload, undefined) =:=
                maps:get(organization_id, Ctx, undefined) andalso
            maps:get(<<"application_id">>, Payload, undefined) =:=
                maps:get(integration_system_id, Ctx, undefined) andalso
            maps:get(<<"filter">>, Payload, undefined) =:= Filter,
    case Binds of
        true -> pivot_of(maps:get(<<"sort_tuple">>, Payload, undefined));
        false -> {error, invalid_cursor}
    end.

reply_deliveries_system_page(_Conn, Ctx, Status, Items, PageSize, HasMore) ->
    Next =
        case HasMore of
            false -> null;
            true -> sign_page_cursor_system(Ctx, Status, sort_tuple(Items))
        end,
    case Next of
        {error, _} = Err ->
            Err;
        _ ->
            {ok, #{
                <<"items">> => Items,
                <<"page_size">> => PageSize,
                <<"has_more">> => HasMore,
                <<"next_cursor">> => Next
            }}
    end.

sign_page_cursor_system(Ctx, Status, SortTuple) ->
    case enterprise_cursor_v2:signing_key() of
        {ok, Key} ->
            Payload = enterprise_cursor_v2:build_payload(
                ?CURSOR_FAMILY_SYSTEM,
                maps:get(organization_id, Ctx, undefined),
                maps:get(integration_system_id, Ctx, undefined),
                status_filter_map(Status),
                SortTuple,
                os:system_time(second)
            ),
            case enterprise_cursor_v2:sign(Payload, Key) of
                {ok, Cursor} when is_binary(Cursor) -> Cursor;
                {error, Reason} -> {error, {<<"internal_error">>, Reason}}
            end;
        {error, key_unavailable} ->
            {error, {<<"security_gate_closed">>, cursor_signing_key_unavailable}}
    end.

%%%===================================================================
%%% BE11 Admin 配置面（GI-16..21 INT01-FROZEN；GI-23 见 admin_replay_tx）
%%% ===================================================================

%% @doc GI-16 Admin 创建订阅（显式创建，不隐式 upsert——与 INT-52 自服务
%% 盲 upsert 有意不同）。前置校验（PREP-15 §A.1 顺序）：system active →
%% (system, org) 绑定 confirmed+enabled+未过期 → SSRF → events ⊆ 白名单
%% 非空。首建即签发独立签名密钥（secret_once）。
-spec admin_create_webhook_tx(any(), integer(), integer(), map()) ->
    {ok, map()} | {error, {binary(), term()}}.
admin_create_webhook_tx(Conn, SystemId, OrgId, Input) when is_map(Input) ->
    Url = maps:get(url, Input, undefined),
    Events = maps:get(events, Input, undefined),
    Status = status_of(maps:get(status, Input, enabled)),
    case
        is_integer(SystemId) andalso is_integer(OrgId) andalso
            Status =/= invalid andalso valid_url(Url) andalso valid_events_system(Events)
    of
        false ->
            {error, {<<"invalid_request">>, invalid_webhook_config}};
        true ->
            case source_binding_gate(Conn, SystemId, OrgId) of
                ok ->
                    case bot_webhook_guard:validate_and_pin(Url) of
                        {ok, _Pin} ->
                            admin_create_guarded(Conn, SystemId, OrgId, Url, Events, Status);
                        {error, Reason} ->
                            {error, {<<"invalid_request">>, {ssrf_or_invalid_url, Reason}}}
                    end;
                {error, Code} ->
                    {error, {Code, binding_gate_failed}}
            end
    end;
admin_create_webhook_tx(_Conn, _SystemId, _OrgId, _Input) ->
    {error, {<<"invalid_request">>, input_not_map}}.

admin_create_guarded(Conn, SystemId, OrgId, Url, Events, Status) ->
    case enterprise_webhook_config_repo:find_live_tx(Conn, OrgId, SystemId) of
        {ok, _} ->
            %% 同 (system, org) 已有配置行 → 409（提示走 GI-19/GI-20，
            %% 不隐式覆盖）。
            {error, {<<"webhook_config_conflict">>, config_exists_use_rotate}};
        {error, not_found} ->
            Secret = new_secret(),
            case enterprise_webhook_config_repo:encrypt_secret(Secret) of
                {ok, Enc} ->
                    Row = #{
                        id => enterprise_webhook_config_repo:next_id(),
                        organization_id => OrgId,
                        integration_system_id => SystemId,
                        url => Url,
                        events_json => jsone:encode(Events),
                        status => status_int(Status),
                        signing_secret_enc => Enc
                    },
                    case enterprise_webhook_config_repo:insert_tx(Conn, Row) of
                        {ok, Created} ->
                            case
                                audit_admin_webhook(
                                    Conn,
                                    OrgId,
                                    SystemId,
                                    <<"integration_webhook_config_created">>,
                                    #{
                                        <<"url">> => Url,
                                        <<"events">> => Events,
                                        <<"status">> => atom_to_binary(Status, utf8)
                                    }
                                )
                            of
                                ok ->
                                    {ok, #{
                                        <<"webhook">> => Created,
                                        <<"secret_once">> => #{
                                            <<"webhook_id">> => tsid_str(
                                                maps:get(<<"id">>, Created)
                                            ),
                                            <<"mode">> => <<"issue">>,
                                            <<"secret">> => Secret,
                                            <<"generated_at">> => occurred_at()
                                        }
                                    }};
                                {error, Reason} ->
                                    {error, {<<"internal_error">>, {audit, Reason}}}
                            end;
                        {error, config_conflict} ->
                            {error, {<<"webhook_config_conflict">>, config_exists_use_rotate}};
                        {error, system_not_found} ->
                            {error, {<<"system_not_found">>, system_not_found}};
                        {error, Reason} ->
                            {error, {<<"internal_error">>, Reason}}
                    end;
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%% GI-16 前置校验 1/2：system status=active + 绑定行 binding_state=confirmed
%% 且 enabled 且未过期（ADR-03 绑定挂 system 不挂 key）。
source_binding_gate(Conn, SystemId, OrgId) ->
    SysSql =
        <<"SELECT status FROM enterprise_integration_system WHERE id = $1 LIMIT 1">>,
    case elib_pg:query(Conn, SysSql, [SystemId]) of
        {ok, [#{<<"status">> := <<"active">>}]} ->
            %% binding_state 为 repo 层 CASE 派生（与
            %% enterprise_integration_org_binding_repo list SQL 同式）：
            %% confirmed_at NULL -> pending；NOT enabled -> disabled；否则
            %% confirmed。授权过期在 SQL 侧比较（expires > now()）——过滤后
            %% 无行再查无过期条件区分 binding_expired vs 未确认。
            BindSql =
                <<
                    "SELECT (CASE WHEN b.confirmed_at IS NULL THEN 'pending'"
                    " WHEN NOT b.enabled THEN 'disabled' ELSE 'confirmed' END) AS binding_state"
                    " FROM enterprise_integration_org_binding b"
                    " WHERE b.system_id = $1 AND b.organization_id = $2"
                    "   AND (b.authorization_expires_at IS NULL"
                    "        OR b.authorization_expires_at > now()) LIMIT 1"
                >>,
            case elib_pg:query(Conn, BindSql, [SystemId, OrgId]) of
                {ok, [#{<<"binding_state">> := <<"confirmed">>}]} ->
                    ok;
                {ok, [#{<<"binding_state">> := <<"disabled">>}]} ->
                    {error, <<"binding_disabled">>};
                {ok, [#{<<"binding_state">> := _Pending}]} ->
                    {error, <<"owner_confirmation_required">>};
                _ ->
                    ExistsSql =
                        <<
                            "SELECT 1 FROM enterprise_integration_org_binding b"
                            " WHERE b.system_id = $1 AND b.organization_id = $2"
                            "   AND b.authorization_expires_at IS NOT NULL"
                            "   AND b.authorization_expires_at <= now() LIMIT 1"
                        >>,
                    case elib_pg:query(Conn, ExistsSql, [SystemId, OrgId]) of
                        {ok, [_ | _]} -> {error, <<"binding_expired">>};
                        _ -> {error, <<"owner_confirmation_required">>}
                    end
            end;
        {ok, [#{<<"status">> := _}]} ->
            {error, <<"system_not_found">>};
        _ ->
            {error, <<"system_not_found">>}
    end.

%% @doc GI-19 Admin 轮换签名密钥（新 secret 原子失效旧密钥，E-2 无并行窗）。
-spec admin_rotate_webhook_tx(any(), integer()) -> {ok, map()} | {error, {binary(), term()}}.
admin_rotate_webhook_tx(Conn, WebhookId) when is_integer(WebhookId) ->
    case enterprise_webhook_config_repo:find_by_id_tx(Conn, WebhookId) of
        {error, not_found} ->
            {error, {<<"resource_not_found">>, webhook_config_not_found}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}};
        {ok, Row} ->
            Secret = new_secret(),
            case enterprise_webhook_config_repo:encrypt_secret(Secret) of
                {ok, Enc} ->
                    case enterprise_webhook_config_repo:rotate_secret_tx(Conn, WebhookId, Enc) of
                        {ok, bumped} ->
                            case
                                audit_admin_webhook(
                                    Conn,
                                    maps:get(<<"organization_id">>, Row),
                                    maps:get(<<"integration_system_id">>, Row),
                                    <<"integration_webhook_key_rotated">>,
                                    #{}
                                )
                            of
                                ok ->
                                    Fresh = maps:merge(Row, #{
                                        <<"endpoint_generation">> =>
                                            maps:get(<<"endpoint_generation">>, Row, 0) + 1
                                    }),
                                    {ok, #{
                                        <<"webhook">> => Fresh,
                                        <<"secret_once">> => #{
                                            <<"webhook_id">> =>
                                                tsid_str(maps:get(<<"id">>, Row)),
                                            <<"mode">> => <<"rotate">>,
                                            <<"secret">> => Secret,
                                            <<"generated_at">> => occurred_at()
                                        }
                                    }};
                                {error, Reason} ->
                                    {error, {<<"internal_error">>, {audit, Reason}}}
                            end;
                        {error, Reason} ->
                            {error, {<<"internal_error">>, Reason}}
                    end;
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end
    end.

audit_admin_webhook(Conn, OrgId, SystemId, Action, Extra) ->
    case
        enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
            resource_type => <<"enterprise_webhook_config">>,
            resource_id => SystemId,
            action => Action,
            actor_user_id => null,
            actor_role => <<"platform_admin">>,
            detail => maps:merge(
                #{<<"integration_system_id">> => SystemId}, Extra
            )
        })
    of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.
