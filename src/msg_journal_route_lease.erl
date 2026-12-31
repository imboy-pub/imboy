-module(msg_journal_route_lease).

%%%
% 租约/分区/cutover/checkpoint/fenced 白名单镜像族。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    activate_partition_cutover/7,
    append_fenced_event/3,
    append_if_owner_and_lease/4,
    append_if_owner_and_revisions/5,
    checkpoint/4,
    checkpoint_position/2,
    expiring_grant/3,
    fenced_event_receipt/3,
    fenced_partition_progress/3,
    partition_cutover/2,
    partition_head/2,
    partition_owner/2,
    set_lease_fence/4,
    verify_fenced_event/2
]).

?MIRROR7(activate_partition_cutover, Partition, Tenant, Epoch, JStart, CStart, High, Timeout).
?MIRROR3(append_fenced_event, Request, Proof, Timeout).
append_if_owner_and_lease(Event, _, _, _) when
    is_map_key(revision_preconditions_required, Event);
    is_map_key(revision_precondition_digest, Event)
->
    {error, revision_precondition_required};
append_if_owner_and_lease(Event, Epoch, Proof, Timeout) ->
    msg_journal_route_dispatch:dispatch(append_if_owner_and_lease, [Event, Epoch, Proof, Timeout]).
?MIRROR5(append_if_owner_and_revisions, Event, Epoch, Proof, Expected, Timeout).
?MIRROR4(checkpoint, Consumer, Partition, Through, Timeout).
?MIRROR2(checkpoint_position, Consumer, Partition).
?MIRROR3(expiring_grant, Tenant, Operation, Timeout).
?MIRROR3(fenced_event_receipt, Request, Proof, Timeout).
?MIRROR3(fenced_partition_progress, Consumer, Partition, Timeout).
?MIRROR2(partition_cutover, Partition, Timeout).
?MIRROR2(partition_head, Partition, Timeout).
?MIRROR2(partition_owner, Partition, Timeout).
?MIRROR4(set_lease_fence, Key, Version, Status, Timeout).
?MIRROR2(verify_fenced_event, Event, Timeout).
