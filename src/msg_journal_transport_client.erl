-module(msg_journal_transport_client).
-moduledoc """
独立 Journal 窄传输客户端（ADR-0001 §2.2 dedicated 模式的 Backend 一侧）。

一条经 mTLS 认证的持久连接，承载数十个并发调用方（WS 会话、发送逻辑、
projector、离线补拉）：连接进程只负责成帧、按请求 id 路由回复与在途超时，
不在连接进程里等待，所以慢调用不会阻塞其他调用。API 与 `imboy_journal`
facade 同签名，返回值由 `msg_journal_transport_codec` 还原成 facade 的原生
形状，调用方无需区分嵌入式与独立 Journal。

结果未知语义：wire 超时、断链、发送失败都返回 `{timeout, ServerId}`——请求
可能已被 Journal 提交，只是回复没回来。写路径据此按原幂等键重试（同
`msg_journal_writer` 的 `outcome_unknown`），读路径按不可用处理；永远不会把
未知结果当成"未提交"去创建新 ID。连接断开后按退避自动重连，在途请求一律
按未知结清；本进程不因 Journal 不可用而退出，Backend 其余功能照常运行。

Dedicated-Journal narrow transport client (Backend side of ADR-0001 §2.2).

One authenticated mTLS connection multiplexes many concurrent callers (WS
sessions, send logic, the projector, offline replay). The connection process
only frames, routes replies by request id and times out in-flight calls; it
never waits inside, so a slow call cannot block others. The API mirrors the
`imboy_journal` facade and the codec restores native shapes, so callers do
not distinguish embedded from dedicated Journal.

Unknown-outcome semantics: wire timeout, disconnect and send failure all
return `{timeout, ServerId}` — the request may already be committed with only
the reply lost. Writers retry with the original idempotency key (same as
`outcome_unknown` in `msg_journal_writer`); readers treat it as unavailable;
an unknown outcome is never mistaken for "not committed" to mint a new id.
The connection reconnects with backoff and settles in-flight calls as
unknown; this process does not exit when the Journal is unavailable.
""".

-behaviour(gen_server).

-export([start_link/0]).
-export([child_spec/1]).
-export([load_config/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).
-export([
    activate_group_baseline/6,
    activate_parent_group_baseline/7,
    admit_channel_group_member/8,
    append/2,
    append_authorized_group_mute/4,
    append_cs_device_ack/3,
    append_cs_widget_event/3,
    append_enterprise_c2c/5,
    append_enterprise_channel/4,
    append_enterprise_group/7,
    append_group_alias/6,
    append_group_mute/5,
    append_group_role_change/4,
    append_rtc_signal/4,
    c2c_mutation_replay_refs/4,
    c2c_read_source_positions/2,
    check_group_action_replay/5,
    check_group_alias_notice/8,
    check_group_mute_notice/8,
    check_group_parent_authority/5,
    check_group_replay_tenure/5,
    check_group_role_notice/5,
    check_rtc_delivery_leases/4,
    check_rtc_sender_at_head/3,
    check_rtc_sibling_leases/4,
    check_s2c_group_recipient/5,
    claim_external_enterprise_receipt/4,
    cs_conversation_replay/3,
    cs_conversation_response/3,
    cs_legacy_reservation/4,
    cs_widget_receipt/3,
    cs_widget_replay/3,
    cs_widget_response/3,
    dissolve_group/5,
    enable_group_encryption/5,
    enterprise_group_send_context/4,
    enterprise_nonce_cutover/3,
    enterprise_receipt_cutover/3,
    group_action_replay_ranges/2,
    group_alias_member_context/3,
    group_parent_departure_ready/5,
    group_parent_departure_snapshot/7,
    group_rejoin_context/5,
    group_replay_ranges/2,
    group_role_receipt/4,
    hold_group_parent_authority/6,
    leave_group/5,
    parent_group_moderation_roles_ready/5,
    peer_leave_status/8,
    personal_group_scope_ready/4,
    publish_enterprise_resource/3,
    publish_group_parent_authority/7,
    read_rtc_call/3,
    record_personal_group_scope/4,
    rejoin_group/9,
    reserve_enterprise_nonce/4,
    revision_fence/3,
    revoke_group_parent_member/8,
    s2c_group_recipient_status/6,
    s2c_replay_refs/4,
    set_group_member/6,
    settle_external_enterprise_receipt/4,
    supports_channel_admission/1,
    supports_read_only_group_parent/1,
    verify_cs_device_ack/2
]).
%% facade 同签名 API（msg_journal_route 逐 op 转发）。
-export([health/0, overview/0, list_partitions/0]).
-export([check_c2c_lease/2, check_session_lease/2]).
-export([current_lease_versions/3, ensure_lease_versions/3]).
-export([activate_partition_cutover/7, partition_cutover/2]).
-export([partition_head/2, read_partition_page/4]).
-export([checkpoint_position/2, checkpoint/4]).
-export([append_if_owner_and_lease/4, c2c_replay_refs/4]).
-export([confirmed_c2c_devices/5, append_c2c_message_ack/3]).
-export([append_device_ack/4]).
-export([append_recipient/5]).
-export([verify_recipient/2]).
-export([append_c2c_action/4]).
-export([append_c2c_mutation/4, c2c_mutation_accepted_at/2]).
-export([verify_c2c_mutation/2, c2c_projected_read_source_positions/2]).
-export([get_event/2]).
-export([
    due_recipient_hints/2,
    complete_recipient_hint/3,
    append_recipient_at/6,
    scheduled_recipient_mutation/6,
    scheduled_recipient_holds/4,
    group_member_status/5,
    append_group_action/5,
    group_action_recipients/4,
    set_lease_fence/4,
    partition_owner/2,
    expiring_grant/3,
    group_send_context/4,
    append_group_with_sequence/6,
    group_member_status_batch/4,
    append_group_device_ack/5,
    append_s2c_device_ack/3,
    verify_s2c_device_ack/2,
    append_s2c_delete/6,
    verify_s2c_delete/2,
    append_fenced_event/3,
    fenced_event_receipt/3,
    verify_fenced_event/2,
    channel_audience/3,
    fenced_partition_progress/3
]).

-export([lines_within_limit/3]).

-define(DEFAULT_MAX_RESPONSE_BYTES, 8388608).

-define(SERVER, ?MODULE).
-define(ENV_KEY, journal_transport_remote).
-define(CONFIG_KEYS, [host, port, server_name, cacertfile, certfile, keyfile]).
-define(CONNECT_TIMEOUT_MS, 3000).
-define(DEFAULT_TIMEOUT_MS, 5000).
%% 客户端等待 = 调用方 deadline + Journal 侧往返余量；再加 gen_server:call 余量。
-define(WIRE_GRACE_MS, 500).
-define(CALL_SLACK_MS, 1000).
-define(RECONNECT_MIN_MS, 200).
-define(RECONNECT_MAX_MS, 5000).

%% ===================================================================
%% API
%% ===================================================================

-spec start_link() -> {ok, pid()} | ignore | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

-spec child_spec(term()) -> supervisor:child_spec().
child_spec(_) ->
    #{
        id => ?MODULE,
        start => {?MODULE, start_link, []},
        restart => permanent,
        shutdown => 5000,
        type => worker,
        modules => [?MODULE]
    }.

health() -> call(health, [], ?DEFAULT_TIMEOUT_MS).
overview() -> call(overview, [], ?DEFAULT_TIMEOUT_MS).
list_partitions() -> call(list_partitions, [], ?DEFAULT_TIMEOUT_MS).
check_c2c_lease(Proof, Timeout) -> call(check_c2c_lease, [Proof, Timeout], Timeout).
check_session_lease(Proof, Timeout) -> call(check_session_lease, [Proof, Timeout], Timeout).
current_lease_versions(Aud, Identity, Timeout) ->
    call(current_lease_versions, [Aud, Identity, Timeout], Timeout).
ensure_lease_versions(Aud, Identity, Timeout) ->
    call(ensure_lease_versions, [Aud, Identity, Timeout], Timeout).
activate_partition_cutover(Partition, Tenant, Epoch, JStart, CStart, High, Timeout) ->
    call(
        activate_partition_cutover,
        [Partition, Tenant, Epoch, JStart, CStart, High, Timeout],
        Timeout
    ).
partition_cutover(Partition, Timeout) -> call(partition_cutover, [Partition, Timeout], Timeout).
partition_head(Partition, Timeout) -> call(partition_head, [Partition, Timeout], Timeout).
read_partition_page(Partition, From, Limit, Timeout) ->
    call(read_partition_page, [Partition, From, Limit, Timeout], Timeout).
checkpoint_position(Consumer, Partition) ->
    call(checkpoint_position, [Consumer, Partition], ?DEFAULT_TIMEOUT_MS).
checkpoint(Consumer, Partition, Through, Timeout) ->
    call(checkpoint, [Consumer, Partition, Through, Timeout], Timeout).
append_if_owner_and_lease(Event, Epoch, Proof, Timeout) ->
    call(append_if_owner_and_lease, [Event, Epoch, Proof, Timeout], Timeout).
c2c_replay_refs(Proof, After, Limit, Timeout) ->
    call(c2c_replay_refs, [Proof, After, Limit, Timeout], Timeout).
confirmed_c2c_devices(Target, Tenant, To, Devices, Timeout) ->
    call(confirmed_c2c_devices, [Target, Tenant, To, Devices, Timeout], Timeout).
append_c2c_message_ack(MsgId, Proof, Timeout) ->
    call(append_c2c_message_ack, [MsgId, Proof, Timeout], Timeout).
append_device_ack(Proof, _Event, _PayloadMap, _Timeout) when not is_map(Proof) ->
    %% local/remote 均走 append_if_session_lease，Proof 非 map 返回一致 fail-closed。
    {error, invalid_lease_proof};
append_device_ack(Proof, Event, PayloadMap, Timeout) ->
    call(append_device_ack, [Proof, Event, PayloadMap, Timeout], Timeout).
append_recipient(Tenant, Recipient, Source, Payload, Timeout) ->
    call(append_recipient, [Tenant, Recipient, Source, Payload, Timeout], Timeout).
verify_recipient(Event, Timeout) ->
    call(verify_recipient, [Event, Timeout], Timeout).
append_c2c_action(Proof, _Event, _PayloadMap, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
append_c2c_action(Proof, Event, PayloadMap, Timeout) ->
    call(append_c2c_action, [Proof, Event, PayloadMap, Timeout], Timeout).
%% c2c_mutation 是 proof-carrying 的型化 op：proof 非 map 时按 facade 的
%% invalid_lease_proof 语义本地 fail-closed，不发 wire。
%% c2c_mutation is a proof-carrying typed op: a non-map proof fails closed
%% locally with the facade's invalid_lease_proof semantics (no wire send).
append_c2c_mutation(_Epoch, _Request, Proof, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
append_c2c_mutation(Epoch, Request, Proof, Timeout) ->
    call(append_c2c_mutation, [Epoch, Request, Proof, Timeout], Timeout).
c2c_mutation_accepted_at(EventId, Timeout) ->
    call(c2c_mutation_accepted_at, [EventId, Timeout], Timeout).
verify_c2c_mutation(Event, Timeout) ->
    call(verify_c2c_mutation, [Event, Timeout], Timeout).
c2c_projected_read_source_positions(Event, Timeout) ->
    call(c2c_projected_read_source_positions, [Event, Timeout], Timeout).
get_event(EventId, Timeout) -> call(get_event, [EventId, Timeout], Timeout).
due_recipient_hints(Limit, Timeout) -> call(due_recipient_hints, [Limit, Timeout], Timeout).
complete_recipient_hint(Due, Id, Timeout) ->
    call(complete_recipient_hint, [Due, Id, Timeout], Timeout).
append_recipient_at(Tenant, Recipient, Source, Payload, Due, Timeout) ->
    call(append_recipient_at, [Tenant, Recipient, Source, Payload, Due, Timeout], Timeout).
scheduled_recipient_mutation(Tenant, Recipient, Source, Action, Token, Timeout) ->
    call(
        scheduled_recipient_mutation, [Tenant, Recipient, Source, Action, Token, Timeout], Timeout
    ).
scheduled_recipient_holds(Tenant, After, Limit, Timeout) ->
    call(scheduled_recipient_holds, [Tenant, After, Limit, Timeout], Timeout).
group_member_status(Group, Tenant, Epoch, Actor, Timeout) ->
    call(group_member_status, [Group, Tenant, Epoch, Actor, Timeout], Timeout).
append_group_action(_Group, _Epoch, _Request, Proof, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
append_group_action(Group, Epoch, Request, Proof, Timeout) ->
    call(append_group_action, [Group, Epoch, Request, Proof, Timeout], Timeout).
group_action_recipients(_Group, _Epoch, Proof, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
group_action_recipients(Group, Epoch, Proof, Timeout) ->
    call(group_action_recipients, [Group, Epoch, Proof, Timeout], Timeout).

%% 以下三个 API 的本地参数守卫与 facade 完全一致（非法 Key/Partition/Timeout
%% 不发 wire 直接返回同一 error），保证 local/remote 错误语义逐字对齐。
set_lease_fence(Key, Version, Status, Timeout) ->
    case imboy_journal_lease:valid_control(Key, Version, Status) of
        false ->
            {error, invalid_lease_fence};
        true ->
            case valid_wire_timeout(Timeout) of
                true -> call(set_lease_fence, [Key, Version, Status, Timeout], Timeout);
                false -> {error, invalid_timeout}
            end
    end.

partition_owner(Partition, Timeout) ->
    case
        is_binary(Partition) andalso byte_size(Partition) > 0 andalso byte_size(Partition) =< 256
    of
        false ->
            {error, invalid_partition_key};
        true ->
            case valid_wire_timeout(Timeout) of
                true -> call(partition_owner, [Partition, Timeout], Timeout);
                false -> {error, invalid_timeout}
            end
    end.

expiring_grant(Tenant, Operation, Timeout) ->
    case valid_wire_timeout(Timeout) of
        false ->
            {error, invalid_timeout};
        true ->
            case valid_expiring_operation_arg(Tenant, Operation) of
                true -> call(expiring_grant, [Tenant, Operation, Timeout], Timeout);
                false -> {ok, {error, invalid_expiring_grant}, known_server()}
            end
    end.

%% facade 对静态形状非法的 expiring_grant 由机器 apply 返回 {ok, {error,
%% invalid_expiring_grant}, Server}（不写坏状态）。此处静态形状连 wire
%% 都无法合法表达时直接返回同一形状，避免通用 bad_request 漂移。
%% window 9: C2G 群发送、群成员批量鉴权、群/S2C 设备 ACK 与 S2C 删除。
%% 静态可判定的守卫在本地按 facade 原样 fail-closed，其余领域校验交给
%% Journal 侧 facade 本体执行，保证 local/remote 领域错误码逐字一致。
group_send_context(_Group, _Epoch, Proof, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
group_send_context(Group, Epoch, Proof, Timeout) ->
    guarded_call(group_send_context, [Group, Epoch, Proof, Timeout], Timeout).

append_group_with_sequence(_Event, _Group, _Epoch, _MV, Proof, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
append_group_with_sequence(Event, Group, Epoch, MV, Proof, Timeout) ->
    guarded_call(append_group_with_sequence, [Event, Group, Epoch, MV, Proof, Timeout], Timeout).

group_member_status_batch(Tenant, Actor, Groups, Timeout) ->
    case is_list(Groups) andalso Groups =/= [] andalso length(Groups) =< 1000 of
        false -> {error, invalid_group_member_batch};
        true -> guarded_call(group_member_status_batch, [Tenant, Actor, Groups, Timeout], Timeout)
    end.

append_group_device_ack(_Group, _Epoch, _Target, Proof, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
append_group_device_ack(Group, Epoch, Target, Proof, Timeout) ->
    guarded_call(append_group_device_ack, [Group, Epoch, Target, Proof, Timeout], Timeout).

append_s2c_device_ack(_Target, Proof, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
append_s2c_device_ack(Target, Proof, Timeout) ->
    guarded_call(append_s2c_device_ack, [Target, Proof, Timeout], Timeout).

verify_s2c_device_ack(Event, _Timeout) when not is_map(Event) ->
    {error, invalid_s2c_device_ack};
verify_s2c_device_ack(Event, Timeout) ->
    guarded_call(verify_s2c_device_ack, [Event, Timeout], Timeout).

append_s2c_delete(Action, Scope, Target, Epoch, Proof, Timeout) ->
    case valid_wire_timeout(Timeout) of
        false ->
            {error, invalid_timeout};
        true ->
            ValidStatic =
                is_integer(Scope) andalso Scope > 0 andalso Scope =< 16#7fffffffffffffff andalso
                    is_integer(Epoch) andalso Epoch > 0 andalso Epoch =< 16#7fffffffffffffff andalso
                    is_binary(Target) andalso byte_size(Target) > 0 andalso byte_size(Target) =< 40 andalso
                    lists:member(
                        Action,
                        [<<"C2C_DEL_EVERYONE">>, <<"C2G_DEL_EVERYONE">>, <<"C2G_DEL_FOR_ME">>]
                    ),
            case ValidStatic of
                true ->
                    call(
                        append_s2c_delete,
                        [Action, Scope, Target, Epoch, Proof, Timeout],
                        Timeout
                    );
                false ->
                    {error, invalid_s2c_delete}
            end
    end.

verify_s2c_delete(Event, _Timeout) when not is_map(Event) ->
    {error, invalid_s2c_delete};
verify_s2c_delete(Event, Timeout) ->
    guarded_call(verify_s2c_delete, [Event, Timeout], Timeout).

%% window 10: 频道 fenced 写、回执、投影 verify、audience 与分区进度。
append_fenced_event(Request, Proof, Timeout) ->
    case fenced_static_profile_error(Request) of
        {error, _} = Err -> Err;
        ok when not is_map(Proof) -> {error, invalid_lease_proof};
        ok -> guarded_call(append_fenced_event, [Request, Proof, Timeout], Timeout)
    end.

fenced_event_receipt(Request, Proof, Timeout) ->
    case fenced_static_profile_error(Request) of
        {error, _} = Err -> Err;
        ok when not is_map(Proof) -> {error, invalid_lease_proof};
        ok -> guarded_call(fenced_event_receipt, [Request, Proof, Timeout], Timeout)
    end.

verify_fenced_event(Event, _Timeout) when not is_map(Event) ->
    {error, invalid_fenced_event};
verify_fenced_event(Event, Timeout) ->
    guarded_call(verify_fenced_event, [Event, Timeout], Timeout).

channel_audience(Tenant, _Operation, _Timeout) when not is_binary(Tenant) ->
    {error, invalid_channel_audience};
channel_audience(Tenant, Operation, Timeout) ->
    guarded_call(channel_audience, [Tenant, Operation, Timeout], Timeout).

fenced_partition_progress(Consumer, Partition, Timeout) ->
    ValidStatic =
        is_binary(Consumer) andalso byte_size(Consumer) > 0 andalso
            is_binary(Partition) andalso byte_size(Partition) =:= 71 andalso
            binary_part(Partition, 0, 7) =:= <<"fenced:">>,
    case ValidStatic andalso valid_wire_timeout(Timeout) of
        true -> call(fenced_partition_progress, [Consumer, Partition, Timeout], Timeout);
        false -> {error, invalid_fenced_partition_progress_request}
    end.

%% 与 facade 对 idempotency_profile / cs-conversation: scope 的优先级子句一致。
fenced_static_profile_error(Request) when is_map(Request) ->
    case maps:find(idempotency_profile, Request) of
        {ok, cs_conversation_v1} ->
            ok;
        {ok, _} ->
            {error, invalid_idempotency_profile};
        error ->
            case maps:get(scope, Request, undefined) of
                <<"cs-conversation:", _/binary>> -> {error, invalid_idempotency_profile};
                _ -> ok
            end
    end;
fenced_static_profile_error(_) ->
    {error, invalid_fenced_event_request}.

activate_group_baseline(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    guarded_call(activate_group_baseline, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6], Arg6).
activate_parent_group_baseline(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7) ->
    guarded_call(activate_parent_group_baseline, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7], Arg7).
admit_channel_group_member(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    guarded_call(
        admit_channel_group_member, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8], Arg8
    ).
append(Arg1, Arg2) ->
    guarded_call(append, [Arg1, Arg2], Arg2).
append_authorized_group_mute(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(append_authorized_group_mute, [Arg1, Arg2, Arg3, Arg4], Arg4).
append_cs_device_ack(Arg1, Arg2, Arg3) ->
    guarded_call(append_cs_device_ack, [Arg1, Arg2, Arg3], Arg3).
append_cs_widget_event(Arg1, Arg2, Arg3) ->
    guarded_call(append_cs_widget_event, [Arg1, Arg2, Arg3], Arg3).
append_enterprise_c2c(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(append_enterprise_c2c, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
append_enterprise_channel(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(append_enterprise_channel, [Arg1, Arg2, Arg3, Arg4], Arg4).
append_enterprise_group(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7) ->
    guarded_call(append_enterprise_group, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7], Arg7).
append_group_alias(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    guarded_call(append_group_alias, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6], Arg6).
append_group_mute(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(append_group_mute, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
append_group_role_change(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(append_group_role_change, [Arg1, Arg2, Arg3, Arg4], Arg4).
append_rtc_signal(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(append_rtc_signal, [Arg1, Arg2, Arg3, Arg4], Arg4).
c2c_mutation_replay_refs(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(c2c_mutation_replay_refs, [Arg1, Arg2, Arg3, Arg4], Arg4).
c2c_read_source_positions(Arg1, Arg2) ->
    guarded_call(c2c_read_source_positions, [Arg1, Arg2], Arg2).
check_group_action_replay(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(check_group_action_replay, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
check_group_alias_notice(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    guarded_call(check_group_alias_notice, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8], Arg8).
check_group_mute_notice(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    guarded_call(check_group_mute_notice, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8], Arg8).
check_group_parent_authority(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(check_group_parent_authority, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
check_group_replay_tenure(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(check_group_replay_tenure, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
check_group_role_notice(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(check_group_role_notice, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
check_rtc_delivery_leases(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(check_rtc_delivery_leases, [Arg1, Arg2, Arg3, Arg4], Arg4).
check_rtc_sender_at_head(Arg1, Arg2, Arg3) ->
    guarded_call(check_rtc_sender_at_head, [Arg1, Arg2, Arg3], Arg3).
check_rtc_sibling_leases(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(check_rtc_sibling_leases, [Arg1, Arg2, Arg3, Arg4], Arg4).
check_s2c_group_recipient(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(check_s2c_group_recipient, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
claim_external_enterprise_receipt(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(claim_external_enterprise_receipt, [Arg1, Arg2, Arg3, Arg4], Arg4).
cs_conversation_replay(Arg1, Arg2, Arg3) ->
    guarded_call(cs_conversation_replay, [Arg1, Arg2, Arg3], Arg3).
cs_conversation_response(Arg1, Arg2, Arg3) ->
    guarded_call(cs_conversation_response, [Arg1, Arg2, Arg3], Arg3).
cs_legacy_reservation(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(cs_legacy_reservation, [Arg1, Arg2, Arg3, Arg4], Arg4).
cs_widget_receipt(Arg1, Arg2, Arg3) ->
    guarded_call(cs_widget_receipt, [Arg1, Arg2, Arg3], Arg3).
cs_widget_replay(Arg1, Arg2, Arg3) ->
    guarded_call(cs_widget_replay, [Arg1, Arg2, Arg3], Arg3).
cs_widget_response(Arg1, Arg2, Arg3) ->
    guarded_call(cs_widget_response, [Arg1, Arg2, Arg3], Arg3).
dissolve_group(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(dissolve_group, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
enable_group_encryption(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(enable_group_encryption, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
enterprise_group_send_context(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(enterprise_group_send_context, [Arg1, Arg2, Arg3, Arg4], Arg4).
enterprise_nonce_cutover(Arg1, Arg2, Arg3) ->
    guarded_call(enterprise_nonce_cutover, [Arg1, Arg2, Arg3], Arg3).
enterprise_receipt_cutover(Arg1, Arg2, Arg3) ->
    guarded_call(enterprise_receipt_cutover, [Arg1, Arg2, Arg3], Arg3).
group_action_replay_ranges(Arg1, Arg2) ->
    guarded_call(group_action_replay_ranges, [Arg1, Arg2], Arg2).
group_alias_member_context(Arg1, Arg2, Arg3) ->
    guarded_call(group_alias_member_context, [Arg1, Arg2, Arg3], Arg3).
group_parent_departure_ready(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(group_parent_departure_ready, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
group_parent_departure_snapshot(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7) ->
    guarded_call(group_parent_departure_snapshot, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7], Arg7).
group_rejoin_context(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(group_rejoin_context, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
group_replay_ranges(Arg1, Arg2) ->
    guarded_call(group_replay_ranges, [Arg1, Arg2], Arg2).
group_role_receipt(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(group_role_receipt, [Arg1, Arg2, Arg3, Arg4], Arg4).
hold_group_parent_authority(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    guarded_call(hold_group_parent_authority, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6], Arg6).
leave_group(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(leave_group, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
parent_group_moderation_roles_ready(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    guarded_call(parent_group_moderation_roles_ready, [Arg1, Arg2, Arg3, Arg4, Arg5], Arg5).
peer_leave_status(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    guarded_call(peer_leave_status, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8], Arg8).
personal_group_scope_ready(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(personal_group_scope_ready, [Arg1, Arg2, Arg3, Arg4], Arg4).
publish_enterprise_resource(Arg1, Arg2, Arg3) ->
    guarded_call(publish_enterprise_resource, [Arg1, Arg2, Arg3], Arg3).
publish_group_parent_authority(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7) ->
    guarded_call(publish_group_parent_authority, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7], Arg7).
read_rtc_call(Arg1, Arg2, Arg3) ->
    guarded_call(read_rtc_call, [Arg1, Arg2, Arg3], Arg3).
record_personal_group_scope(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(record_personal_group_scope, [Arg1, Arg2, Arg3, Arg4], Arg4).
rejoin_group(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8, Arg9) ->
    guarded_call(rejoin_group, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8, Arg9], Arg9).
reserve_enterprise_nonce(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(reserve_enterprise_nonce, [Arg1, Arg2, Arg3, Arg4], Arg4).
revision_fence(Arg1, Arg2, Arg3) ->
    guarded_call(revision_fence, [Arg1, Arg2, Arg3], Arg3).
revoke_group_parent_member(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    guarded_call(
        revoke_group_parent_member, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8], Arg8
    ).
s2c_group_recipient_status(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    guarded_call(s2c_group_recipient_status, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6], Arg6).
s2c_replay_refs(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(s2c_replay_refs, [Arg1, Arg2, Arg3, Arg4], Arg4).
set_group_member(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    guarded_call(set_group_member, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6], Arg6).
settle_external_enterprise_receipt(Arg1, Arg2, Arg3, Arg4) ->
    guarded_call(settle_external_enterprise_receipt, [Arg1, Arg2, Arg3, Arg4], Arg4).
supports_channel_admission(Arg1) ->
    guarded_call(supports_channel_admission, [Arg1], Arg1).
supports_read_only_group_parent(Arg1) ->
    guarded_call(supports_read_only_group_parent, [Arg1], Arg1).
verify_cs_device_ack(Arg1, Arg2) ->
    guarded_call(verify_cs_device_ack, [Arg1, Arg2], Arg2).
guarded_call(Op, Args, Timeout) ->
    case valid_wire_timeout(Timeout) of
        true -> call(Op, Args, Timeout);
        false -> {error, invalid_timeout}
    end.

valid_expiring_operation_arg(Tenant, {read, Key}) ->
    is_binary(Tenant) andalso byte_size(Tenant) > 0 andalso byte_size(Tenant) =< 128 andalso
        is_binary(Key) andalso byte_size(Key) > 0 andalso byte_size(Key) =< 256;
valid_expiring_operation_arg(Tenant, {put, Key, Expected, Expires, Value}) ->
    is_binary(Tenant) andalso byte_size(Tenant) > 0 andalso byte_size(Tenant) =< 128 andalso
        is_binary(Key) andalso byte_size(Key) > 0 andalso byte_size(Key) =< 256 andalso
        valid_expected_arg(Expected) andalso
        is_integer(Expires) andalso Expires > 0 andalso Expires < (1 bsl 63) andalso
        is_binary(Value) andalso byte_size(Value) > 0 andalso byte_size(Value) =< 256;
valid_expiring_operation_arg(_, _) ->
    false.

valid_expected_arg(missing) ->
    true;
valid_expected_arg({grant, Exp, V}) ->
    is_integer(Exp) andalso Exp > 0 andalso Exp < (1 bsl 63) andalso
        is_binary(V) andalso byte_size(V) > 0 andalso byte_size(V) =< 256;
valid_expected_arg(_) ->
    false.

valid_wire_timeout(infinity) -> true;
valid_wire_timeout(T) -> is_integer(T) andalso T > 0.

lines_within_limit(Lines, Rest, MaxBytes) ->
    is_integer(MaxBytes) andalso MaxBytes > 0 andalso byte_size(Rest) =< MaxBytes andalso
        lists:all(fun(L) -> byte_size(L) =< MaxBytes end, Lines).

%% facade 允许 infinity；wire 侧落到 Journal 的 deadline 上限。
wait(infinity) -> ?DEFAULT_TIMEOUT_MS;
wait(Timeout) when is_integer(Timeout), Timeout > 0 -> Timeout.

%% 与 facade 一致：超时返回 {timeout, ServerId}，不向调用方抛 exit。
call(Op, Args, Timeout) ->
    Wait = wait(Timeout),
    Result =
        try
            gen_server:call(?SERVER, {call, Op, Args, Wait}, Wait + ?WIRE_GRACE_MS + ?CALL_SLACK_MS)
        catch
            exit:{timeout, _} -> {timeout, known_server()};
            exit:{noproc, _} -> {error, {journal_unavailable, client_not_started}};
            exit:{normal, _} -> {error, {journal_unavailable, client_stopping}};
            exit:{{shutdown, _}, _} -> {error, {journal_unavailable, client_stopping}}
        end,
    settle(Result).

settle({timeout, undefined}) -> {timeout, known_server()};
settle(Result) -> Result.

%% 最近一次见到的 leader：调用方的 catch 路径拿不到进程内状态，用它补齐。
known_server() ->
    persistent_term:get({?MODULE, server_id}, undefined).

%% ===================================================================
%% gen_server
%% ===================================================================

init([]) ->
    process_flag(trap_exit, true),
    Config = load_config(),
    self() ! connect,
    {ok, #{
        config => Config,
        sock => undefined,
        buf => <<>>,
        pending => #{},
        retries => 0,
        epoch => new_epoch()
    }}.

handle_call({call, _Op, _Args, _Timeout}, _From, #{sock := undefined} = State) ->
    {reply, {error, {journal_unavailable, disconnected}}, State};
handle_call({call, Op, Args, Timeout}, From, #{sock := Sock} = State) ->
    #{pending := Pending, epoch := Epoch} = State,
    ReqId = <<Epoch/binary, "-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    TRef = erlang:send_after(Timeout + ?WIRE_GRACE_MS, self(), {wire_timeout, ReqId}),
    Line = msg_journal_transport_codec:request(ReqId, Op, Args),
    case ssl:send(Sock, Line) of
        ok ->
            {noreply, State#{pending => Pending#{ReqId => {From, Op, TRef}}}};
        {error, Reason} ->
            _ = erlang:cancel_timer(TRef),
            logger:warning("journal transport send failed op=~p reason=~p", [Op, Reason]),
            %% 无法得知请求是否已部分到达：按未知结果交还。
            {reply, {timeout, known_server()}, State}
    end;
handle_call(_Request, _From, State) ->
    {reply, {error, bad_call}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({ssl, Sock, Data}, #{sock := Sock} = State) ->
    #{buf := Buf, config := Config} = State,
    MaxLine = erlang:max(
        1024, maps:get(max_response_bytes, Config, ?DEFAULT_MAX_RESPONSE_BYTES)
    ),
    {Lines, Rest} = split_lines(<<Buf/binary, Data/binary>>),
    case lines_within_limit(Lines, Rest, MaxLine) of
        true ->
            State1 = lists:foldl(fun deliver/2, State#{buf => Rest}, Lines),
            case maps:get(sock, State1) of
                Sock ->
                    _ = ssl:setopts(Sock, [{active, once}]),
                    {noreply, State1};
                _ ->
                    {noreply, State1}
            end;
        false ->
            %% 响应行超过硬上限：不能再安全解析后续帧，关连并按未知结果结清在途。
            logger:warning("journal transport response line exceeds limit (~p), closing", [MaxLine]),
            _ = ssl:close(Sock),
            Clean = State#{sock => undefined, buf => <<>>},
            {noreply, schedule_reconnect(fail_pending(Clean))}
    end;
handle_info({ssl_closed, Sock}, #{sock := Sock} = State) ->
    logger:warning("journal transport connection closed; in-flight calls settle as unknown", []),
    {noreply, schedule_reconnect(fail_pending(State#{sock => undefined}))};
handle_info({ssl_closed, _OldSock}, State) ->
    {noreply, State};
handle_info({ssl_error, Sock, Reason}, #{sock := Sock} = State) ->
    logger:warning("journal transport socket error reason=~p", [Reason]),
    {noreply, State};
handle_info({ssl_error, _OldSock, _Reason}, State) ->
    {noreply, State};
handle_info({wire_timeout, ReqId}, #{pending := Pending} = State) ->
    case maps:take(ReqId, Pending) of
        error ->
            {noreply, State};
        {{From, _Op, TRef}, Pending1} ->
            _ = erlang:cancel_timer(TRef),
            %% 请求可能已提交、只是回复未归：UNKNOWN，而非"未提交"。
            gen_server:reply(From, {timeout, known_server()}),
            {noreply, State#{pending => Pending1}}
    end;
handle_info(connect, #{sock := undefined} = State) ->
    connect(State);
handle_info(connect, State) ->
    {noreply, State};
handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, #{sock := Sock}) when Sock =/= undefined ->
    _ =
        try
            ssl:close(Sock)
        catch
            _:_ -> ok
        end,
    ok;
terminate(_Reason, _State) ->
    ok.

%% ===================================================================
%% 回复路由
%% ===================================================================

split_lines(Bin) ->
    split_lines(Bin, []).

split_lines(Bin, Acc) ->
    case binary:split(Bin, <<"\n">>) of
        [Line, Rest] -> split_lines(Rest, [Line | Acc]);
        [Tail] -> {lists:reverse(Acc), Tail}
    end.

deliver(Line, #{pending := Pending} = State) ->
    Resolve = fun(ReqId) ->
        case maps:find(ReqId, Pending) of
            {ok, {_From, Op, _TRef}} -> Op;
            error -> unknown
        end
    end,
    case msg_journal_transport_codec:decode(Line, Resolve) of
        {ReqId, Result} when is_binary(ReqId) ->
            case maps:take(ReqId, Pending) of
                error ->
                    %% 已超时结清后晚到的回复：调用方已按未知处理并重试。
                    logger:warning("journal transport late reply dropped req=~s", [ReqId]),
                    State;
                {{From, _Op, TRef}, Pending1} ->
                    _ = erlang:cancel_timer(TRef),
                    Final = settle(Result),
                    gen_server:reply(From, Final),
                    remember_server(Final),
                    State#{pending => Pending1}
            end;
        {undefined, {error, {journal_transport_bad_reply, Tag}} = Bad} ->
            logger:warning("journal transport undecodable reply reason=~p bytes=~p", [
                Tag, byte_size(Line)
            ]),
            fail_pending(State#{last_error => Bad});
        {undefined, {error, _} = Bad} ->
            logger:warning("journal transport rejected reply reason=~p", [Bad]),
            State
    end.

%% 在途调用一律按未知结果结清（断链 / 不可解码的回复流）。
fail_pending(#{pending := Pending} = State) ->
    maps:fold(
        fun(_ReqId, {From, _Op, TRef}, _Acc) ->
            _ = erlang:cancel_timer(TRef),
            gen_server:reply(From, {timeout, known_server()})
        end,
        ok,
        Pending
    ),
    State#{pending => #{}}.

remember_server(Result) ->
    case server_of(Result) of
        undefined ->
            ok;
        Server ->
            case known_server() of
                Server -> ok;
                _ -> persistent_term:put({?MODULE, server_id}, Server)
            end
    end.

server_of({ok, _, Server}) -> Server;
server_of({timeout, Server}) -> Server;
server_of(_) -> undefined.

%% ===================================================================
%% 连接管理
%% ===================================================================

%% remote 模式下配置缺失是部署错误：启动即失败（fail-fast），不降级。
load_config() ->
    case application:get_env(imboy, ?ENV_KEY, undefined) of
        Config when is_map(Config) ->
            Missing = [K || K <- ?CONFIG_KEYS, not maps:is_key(K, Config)],
            case Missing of
                [] -> Config;
                _ -> erlang:error({invalid_config, ?ENV_KEY, {missing_keys, Missing}})
            end;
        Other ->
            erlang:error({invalid_config, ?ENV_KEY, Other})
    end.

connect(#{config := Config} = State) ->
    logger:info("journal transport connecting ~ts:~p", [
        maps:get(host, Config), maps:get(port, Config)
    ]),
    case
        ssl:connect(
            maps:get(host, Config), maps:get(port, Config), ssl_opts(Config), ?CONNECT_TIMEOUT_MS
        )
    of
        {ok, Sock} ->
            _ = ssl:setopts(Sock, [{active, once}]),
            {noreply, State#{sock => Sock, buf => <<>>, retries => 0, epoch => new_epoch()}};
        {error, Reason} ->
            logger:warning("journal transport connect failed reason=~p", [Reason]),
            {noreply, schedule_reconnect(State)}
    end.

schedule_reconnect(#{retries := N} = State) ->
    Retries = N + 1,
    Delay = erlang:min(?RECONNECT_MAX_MS, ?RECONNECT_MIN_MS * (1 bsl erlang:min(Retries - 1, 5))),
    _ = erlang:send_after(Delay, self(), connect),
    State#{sock => undefined, retries => Retries}.

ssl_opts(Config) ->
    [
        {verify, verify_peer},
        {versions, ['tlsv1.3', 'tlsv1.2']},
        {cacertfile, maps:get(cacertfile, Config)},
        {certfile, maps:get(certfile, Config)},
        {keyfile, maps:get(keyfile, Config)},
        %% SNI + 服务端证书主机名校验：没有它 verify_peer 不校验对端身份。
        {server_name_indication, unicode:characters_to_list(maps:get(server_name, Config))},
        {active, false},
        %% raw 块配合 handle_info 中 Buf/split_lines 自行分帧并施加响应行硬上限。
        {packet, raw},
        {mode, binary},
        {nodelay, true},
        {keepalive, true}
    ].

new_epoch() ->
    binary:encode_hex(crypto:strong_rand_bytes(4), lowercase).
