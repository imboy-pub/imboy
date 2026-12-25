-module(msg_journal_route).
-moduledoc """
Journal 调用分流：嵌入式还是独立 Journal。

Backend 的 Journal 读写都经这里，按 `mode/0` 分发——`local`（缺省）直通本节
点的 `imboy_journal` facade，行为与引入本模块之前逐字一致；`remote` 走
`msg_journal_transport_client`，经 mTLS 窄传输到独立 Journal。两个被分发模块
的函数同名同 arity，返回值同形，调用方不需要知道自己连的是哪一种。

只导出窄传输白名单内的 op。白名单外的 `imboy_journal` 调用（群组、频道、
fenced 追加等）不经本模块：`remote` 模式下嵌入式 Journal 未启动，它们按
既有语义返回错误（fail-closed），在 A2 的调用面盘点里逐项接入。

Routes Journal calls to the embedded or the dedicated Journal.

Every Backend Journal read/write on the whitelisted surface goes through
here and is dispatched by `mode/0`: `local` (the default) calls the
in-node `imboy_journal` facade exactly as before; `remote` goes through
`msg_journal_transport_client` over the mTLS narrow transport. Both
targets expose the same names and arities and return the same shapes, so
callers do not know which one they are talking to.

Only whitelisted ops are exported. `imboy_journal` calls outside the
allowlist (groups, channels, fenced appends) do not pass through here:
in `remote` mode the embedded Journal is not started, so they fail with
their existing error semantics (fail-closed) until A2's call-site
inventory wires each of them.
""".

-export([mode/0]).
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

-define(MODE_KEY, {?MODULE, mode}).

-type mode() :: local | remote.

-spec mode() -> mode().
mode() ->
    persistent_term:get(?MODE_KEY, local).

health() -> dispatch(health, []).
overview() -> dispatch(overview, []).
list_partitions() -> dispatch(list_partitions, []).
check_c2c_lease(Proof, Timeout) -> dispatch(check_c2c_lease, [Proof, Timeout]).
check_session_lease(Proof, Timeout) -> dispatch(check_session_lease, [Proof, Timeout]).
current_lease_versions(Aud, Identity, Timeout) ->
    dispatch(current_lease_versions, [Aud, Identity, Timeout]).
ensure_lease_versions(Aud, Identity, Timeout) ->
    dispatch(ensure_lease_versions, [Aud, Identity, Timeout]).
activate_partition_cutover(Partition, Tenant, Epoch, JStart, CStart, High, Timeout) ->
    dispatch(activate_partition_cutover, [Partition, Tenant, Epoch, JStart, CStart, High, Timeout]).
partition_cutover(Partition, Timeout) -> dispatch(partition_cutover, [Partition, Timeout]).
partition_head(Partition, Timeout) -> dispatch(partition_head, [Partition, Timeout]).
read_partition_page(Partition, From, Limit, Timeout) ->
    dispatch(read_partition_page, [Partition, From, Limit, Timeout]).
checkpoint_position(Consumer, Partition) -> dispatch(checkpoint_position, [Consumer, Partition]).
checkpoint(Consumer, Partition, Through, Timeout) ->
    dispatch(checkpoint, [Consumer, Partition, Through, Timeout]).
append_if_owner_and_lease(Event, Epoch, Proof, Timeout) ->
    dispatch(append_if_owner_and_lease, [Event, Epoch, Proof, Timeout]).
c2c_replay_refs(Proof, After, Limit, Timeout) ->
    dispatch(c2c_replay_refs, [Proof, After, Limit, Timeout]).
confirmed_c2c_devices(Target, Tenant, To, Devices, Timeout) ->
    dispatch(confirmed_c2c_devices, [Target, Tenant, To, Devices, Timeout]).
append_c2c_message_ack(MsgId, Proof, Timeout) ->
    dispatch(append_c2c_message_ack, [MsgId, Proof, Timeout]).
%% 设备 ACK 的类型受限追加（A2 租约收紧）：local 与 remote 均落机器端原子
%% append_if_session_lease（校验会话租约 fence/时效 + proof 身份分区绑定 +
%% 幂等追加）；local 忽略 PayloadMap，与 remote 上 wire 重建事件语义一致。
append_device_ack(Proof, Event, PayloadMap, Timeout) ->
    case mode() of
        local -> imboy_journal:append_if_session_lease(Proof, Event, Timeout);
        remote -> msg_journal_transport_client:append_device_ack(Proof, Event, PayloadMap, Timeout)
    end.
%% S2C 收件人通知（系统侧写入）：facade 同名同 arity，local 直通、remote 走
%% wire（授权=backend 证书角色 + 服务端事件派生）。
%% S2C recipient notice (system-side write): same facade name and arity, so
%% local dispatches straight through and remote goes on the wire
%% (authorization = backend cert role + server-side event derivation).
append_recipient(Tenant, Recipient, Source, Payload, Timeout) ->
    dispatch(append_recipient, [Tenant, Recipient, Source, Payload, Timeout]).
%% 投影前的收件人事件校验（机器一致查询）：facade 同名同 arity，local 直通、
%% remote 走 wire。
%% Pre-projection recipient event verification (machine consistent query):
%% same facade name and arity, so local dispatches straight through and
%% remote goes on the wire.
verify_recipient(Event, Timeout) ->
    dispatch(verify_recipient, [Event, Timeout]).
%% C2C read/ack 动作（act: 通道）的类型受限追加（A2 租约收紧）：local 与
%% remote 均落机器端原子 append_if_session_lease；local 忽略 PayloadMap。
append_c2c_action(Proof, Event, PayloadMap, Timeout) ->
    case mode() of
        local -> imboy_journal:append_if_session_lease(Proof, Event, Timeout);
        remote -> msg_journal_transport_client:append_c2c_action(Proof, Event, PayloadMap, Timeout)
    end.
%% C2C 撤回/编辑/已读耐久通道（c2cmut:）：facade 同名同 arity，local 直通、
%% remote 走 wire。写、回执 accepted_at、投影 verify 与源位置读四件套齐全。
%% C2C durable revoke/edit/read channel (c2cmut:): same facade names and
%% arities, so local dispatches straight through and remote goes over the
%% wire. Write, receipt accepted_at, projection verify and source-position
%% lookups are all covered.
append_c2c_mutation(Epoch, Request, Proof, Timeout) ->
    dispatch(append_c2c_mutation, [Epoch, Request, Proof, Timeout]).
c2c_mutation_accepted_at(EventId, Timeout) ->
    dispatch(c2c_mutation_accepted_at, [EventId, Timeout]).
verify_c2c_mutation(Event, Timeout) ->
    dispatch(verify_c2c_mutation, [Event, Timeout]).
c2c_projected_read_source_positions(Event, Timeout) ->
    dispatch(c2c_projected_read_source_positions, [Event, Timeout]).
get_event(EventId, Timeout) -> dispatch(get_event, [EventId, Timeout]).
due_recipient_hints(Limit, Timeout) -> dispatch(due_recipient_hints, [Limit, Timeout]).
complete_recipient_hint(Due, Id, Timeout) -> dispatch(complete_recipient_hint, [Due, Id, Timeout]).
append_recipient_at(Tenant, Recipient, Source, Payload, Due, Timeout) ->
    dispatch(append_recipient_at, [Tenant, Recipient, Source, Payload, Due, Timeout]).
scheduled_recipient_mutation(Tenant, Recipient, Source, Action, Token, Timeout) ->
    dispatch(scheduled_recipient_mutation, [Tenant, Recipient, Source, Action, Token, Timeout]).
scheduled_recipient_holds(Tenant, After, Limit, Timeout) ->
    dispatch(scheduled_recipient_holds, [Tenant, After, Limit, Timeout]).
group_member_status(Group, Tenant, Epoch, Actor, Timeout) ->
    dispatch(group_member_status, [Group, Tenant, Epoch, Actor, Timeout]).
append_group_action(Group, Epoch, Request, Proof, Timeout) ->
    dispatch(append_group_action, [Group, Epoch, Request, Proof, Timeout]).
group_action_recipients(Group, Epoch, Proof, Timeout) ->
    dispatch(group_action_recipients, [Group, Epoch, Proof, Timeout]).
set_lease_fence(Key, Version, Status, Timeout) ->
    dispatch(set_lease_fence, [Key, Version, Status, Timeout]).
partition_owner(Partition, Timeout) ->
    dispatch(partition_owner, [Partition, Timeout]).
expiring_grant(Tenant, Operation, Timeout) ->
    dispatch(expiring_grant, [Tenant, Operation, Timeout]).
group_send_context(Group, Epoch, Proof, Timeout) ->
    dispatch(group_send_context, [Group, Epoch, Proof, Timeout]).
append_group_with_sequence(Event, Group, Epoch, MV, Proof, Timeout) ->
    dispatch(append_group_with_sequence, [Event, Group, Epoch, MV, Proof, Timeout]).
group_member_status_batch(Tenant, Actor, Groups, Timeout) ->
    dispatch(group_member_status_batch, [Tenant, Actor, Groups, Timeout]).
append_group_device_ack(Group, Epoch, Target, Proof, Timeout) ->
    dispatch(append_group_device_ack, [Group, Epoch, Target, Proof, Timeout]).
append_s2c_device_ack(Target, Proof, Timeout) ->
    dispatch(append_s2c_device_ack, [Target, Proof, Timeout]).
verify_s2c_device_ack(Event, Timeout) ->
    dispatch(verify_s2c_device_ack, [Event, Timeout]).
append_s2c_delete(Action, Scope, Target, Epoch, Proof, Timeout) ->
    dispatch(append_s2c_delete, [Action, Scope, Target, Epoch, Proof, Timeout]).
verify_s2c_delete(Event, Timeout) ->
    dispatch(verify_s2c_delete, [Event, Timeout]).
append_fenced_event(Request, Proof, Timeout) ->
    dispatch(append_fenced_event, [Request, Proof, Timeout]).
fenced_event_receipt(Request, Proof, Timeout) ->
    dispatch(fenced_event_receipt, [Request, Proof, Timeout]).
verify_fenced_event(Event, Timeout) ->
    dispatch(verify_fenced_event, [Event, Timeout]).
channel_audience(Tenant, Operation, Timeout) ->
    dispatch(channel_audience, [Tenant, Operation, Timeout]).
fenced_partition_progress(Consumer, Partition, Timeout) ->
    dispatch(fenced_partition_progress, [Consumer, Partition, Timeout]).

-spec dispatch(atom(), [term()]) -> term().
activate_group_baseline(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    dispatch(activate_group_baseline, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6]).
activate_parent_group_baseline(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7) ->
    dispatch(activate_parent_group_baseline, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7]).
admit_channel_group_member(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    dispatch(admit_channel_group_member, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8]).
append(Arg1, Arg2) ->
    dispatch(append, [Arg1, Arg2]).
append_authorized_group_mute(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(append_authorized_group_mute, [Arg1, Arg2, Arg3, Arg4]).
append_cs_device_ack(Arg1, Arg2, Arg3) ->
    dispatch(append_cs_device_ack, [Arg1, Arg2, Arg3]).
append_cs_widget_event(Arg1, Arg2, Arg3) ->
    dispatch(append_cs_widget_event, [Arg1, Arg2, Arg3]).
append_enterprise_c2c(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(append_enterprise_c2c, [Arg1, Arg2, Arg3, Arg4, Arg5]).
append_enterprise_channel(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(append_enterprise_channel, [Arg1, Arg2, Arg3, Arg4]).
append_enterprise_group(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7) ->
    dispatch(append_enterprise_group, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7]).
append_group_alias(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    dispatch(append_group_alias, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6]).
append_group_mute(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(append_group_mute, [Arg1, Arg2, Arg3, Arg4, Arg5]).
append_group_role_change(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(append_group_role_change, [Arg1, Arg2, Arg3, Arg4]).
append_rtc_signal(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(append_rtc_signal, [Arg1, Arg2, Arg3, Arg4]).
c2c_mutation_replay_refs(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(c2c_mutation_replay_refs, [Arg1, Arg2, Arg3, Arg4]).
c2c_read_source_positions(Arg1, Arg2) ->
    dispatch(c2c_read_source_positions, [Arg1, Arg2]).
check_group_action_replay(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(check_group_action_replay, [Arg1, Arg2, Arg3, Arg4, Arg5]).
check_group_alias_notice(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    dispatch(check_group_alias_notice, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8]).
check_group_mute_notice(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    dispatch(check_group_mute_notice, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8]).
check_group_parent_authority(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(check_group_parent_authority, [Arg1, Arg2, Arg3, Arg4, Arg5]).
check_group_replay_tenure(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(check_group_replay_tenure, [Arg1, Arg2, Arg3, Arg4, Arg5]).
check_group_role_notice(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(check_group_role_notice, [Arg1, Arg2, Arg3, Arg4, Arg5]).
check_rtc_delivery_leases(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(check_rtc_delivery_leases, [Arg1, Arg2, Arg3, Arg4]).
check_rtc_sender_at_head(Arg1, Arg2, Arg3) ->
    dispatch(check_rtc_sender_at_head, [Arg1, Arg2, Arg3]).
check_rtc_sibling_leases(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(check_rtc_sibling_leases, [Arg1, Arg2, Arg3, Arg4]).
check_s2c_group_recipient(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(check_s2c_group_recipient, [Arg1, Arg2, Arg3, Arg4, Arg5]).
claim_external_enterprise_receipt(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(claim_external_enterprise_receipt, [Arg1, Arg2, Arg3, Arg4]).
cs_conversation_replay(Arg1, Arg2, Arg3) ->
    dispatch(cs_conversation_replay, [Arg1, Arg2, Arg3]).
cs_conversation_response(Arg1, Arg2, Arg3) ->
    dispatch(cs_conversation_response, [Arg1, Arg2, Arg3]).
cs_legacy_reservation(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(cs_legacy_reservation, [Arg1, Arg2, Arg3, Arg4]).
cs_widget_receipt(Arg1, Arg2, Arg3) ->
    dispatch(cs_widget_receipt, [Arg1, Arg2, Arg3]).
cs_widget_replay(Arg1, Arg2, Arg3) ->
    dispatch(cs_widget_replay, [Arg1, Arg2, Arg3]).
cs_widget_response(Arg1, Arg2, Arg3) ->
    dispatch(cs_widget_response, [Arg1, Arg2, Arg3]).
dissolve_group(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(dissolve_group, [Arg1, Arg2, Arg3, Arg4, Arg5]).
enable_group_encryption(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(enable_group_encryption, [Arg1, Arg2, Arg3, Arg4, Arg5]).
enterprise_group_send_context(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(enterprise_group_send_context, [Arg1, Arg2, Arg3, Arg4]).
enterprise_nonce_cutover(Arg1, Arg2, Arg3) ->
    dispatch(enterprise_nonce_cutover, [Arg1, Arg2, Arg3]).
enterprise_receipt_cutover(Arg1, Arg2, Arg3) ->
    dispatch(enterprise_receipt_cutover, [Arg1, Arg2, Arg3]).
group_action_replay_ranges(Arg1, Arg2) ->
    dispatch(group_action_replay_ranges, [Arg1, Arg2]).
group_alias_member_context(Arg1, Arg2, Arg3) ->
    dispatch(group_alias_member_context, [Arg1, Arg2, Arg3]).
group_parent_departure_ready(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(group_parent_departure_ready, [Arg1, Arg2, Arg3, Arg4, Arg5]).
group_parent_departure_snapshot(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7) ->
    dispatch(group_parent_departure_snapshot, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7]).
group_rejoin_context(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(group_rejoin_context, [Arg1, Arg2, Arg3, Arg4, Arg5]).
group_replay_ranges(Arg1, Arg2) ->
    dispatch(group_replay_ranges, [Arg1, Arg2]).
group_role_receipt(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(group_role_receipt, [Arg1, Arg2, Arg3, Arg4]).
hold_group_parent_authority(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    dispatch(hold_group_parent_authority, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6]).
leave_group(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(leave_group, [Arg1, Arg2, Arg3, Arg4, Arg5]).
parent_group_moderation_roles_ready(Arg1, Arg2, Arg3, Arg4, Arg5) ->
    dispatch(parent_group_moderation_roles_ready, [Arg1, Arg2, Arg3, Arg4, Arg5]).
peer_leave_status(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    dispatch(peer_leave_status, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8]).
personal_group_scope_ready(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(personal_group_scope_ready, [Arg1, Arg2, Arg3, Arg4]).
publish_enterprise_resource(Arg1, Arg2, Arg3) ->
    dispatch(publish_enterprise_resource, [Arg1, Arg2, Arg3]).
publish_group_parent_authority(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7) ->
    dispatch(publish_group_parent_authority, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7]).
read_rtc_call(Arg1, Arg2, Arg3) ->
    dispatch(read_rtc_call, [Arg1, Arg2, Arg3]).
record_personal_group_scope(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(record_personal_group_scope, [Arg1, Arg2, Arg3, Arg4]).
rejoin_group(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8, Arg9) ->
    dispatch(rejoin_group, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8, Arg9]).
reserve_enterprise_nonce(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(reserve_enterprise_nonce, [Arg1, Arg2, Arg3, Arg4]).
revision_fence(Arg1, Arg2, Arg3) ->
    dispatch(revision_fence, [Arg1, Arg2, Arg3]).
revoke_group_parent_member(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8) ->
    dispatch(revoke_group_parent_member, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8]).
s2c_group_recipient_status(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    dispatch(s2c_group_recipient_status, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6]).
s2c_replay_refs(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(s2c_replay_refs, [Arg1, Arg2, Arg3, Arg4]).
set_group_member(Arg1, Arg2, Arg3, Arg4, Arg5, Arg6) ->
    dispatch(set_group_member, [Arg1, Arg2, Arg3, Arg4, Arg5, Arg6]).
settle_external_enterprise_receipt(Arg1, Arg2, Arg3, Arg4) ->
    dispatch(settle_external_enterprise_receipt, [Arg1, Arg2, Arg3, Arg4]).
supports_channel_admission(Arg1) ->
    dispatch(supports_channel_admission, [Arg1]).
supports_read_only_group_parent(Arg1) ->
    dispatch(supports_read_only_group_parent, [Arg1]).
verify_cs_device_ack(Arg1, Arg2) ->
    dispatch(verify_cs_device_ack, [Arg1, Arg2]).
dispatch(Op, Args) ->
    case mode() of
        local -> apply(imboy_journal, Op, Args);
        remote -> apply(msg_journal_transport_client, Op, Args)
    end.
