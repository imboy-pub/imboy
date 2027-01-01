-module(msg_journal_route_ops).

%%%
% 其余白名单 op（append/get_event/health/overview 等）的镜像族。
%% 自 msg_journal_route 按域拆族（行为逐字保留）：调用方静态调用本族 op，
%% 经 msg_journal_route_dispatch:dispatch/2 按 mode 分流到嵌入式 facade
%% 或独立 Journal 窄传输。

-include("msg_journal_route_mirror.hrl").

-export([
    append/2,
    channel_audience/3,
    check_c2c_lease/2,
    check_session_lease/2,
    confirmed_c2c_devices/5,
    current_lease_versions/3,
    ensure_enterprise_lease_versions_at/3,
    ensure_lease_versions/3,
    get_event/2,
    health/0,
    list_partitions/0,
    overview/0,
    peer_leave_status/8,
    read_partition_page/4,
    revision_fence/3,
    supports_channel_admission/1,
    verify_c2c_mutation/2
]).

?MIRROR2(append, Arg1, Arg2).
?MIRROR3(channel_audience, Tenant, Operation, Timeout).
?MIRROR2(check_c2c_lease, Proof, Timeout).
?MIRROR2(check_session_lease, Proof, Timeout).
?MIRROR5(confirmed_c2c_devices, Target, Tenant, To, Devices, Timeout).
?MIRROR3(current_lease_versions, Aud, Identity, Timeout).
?MIRROR3(ensure_enterprise_lease_versions_at, Aud, Identity, Timeout).
?MIRROR3(ensure_lease_versions, Aud, Identity, Timeout).
?MIRROR2(get_event, EventId, Timeout).
?MIRROR0(health).
?MIRROR0(list_partitions).
?MIRROR0(overview).
?MIRROR8(peer_leave_status, Arg1, Arg2, Arg3, Arg4, Arg5, Arg6, Arg7, Arg8).
?MIRROR4(read_partition_page, Partition, From, Limit, Timeout).
?MIRROR3(revision_fence, Arg1, Arg2, Arg3).
?MIRROR1(supports_channel_admission, Arg1).
?MIRROR2(verify_c2c_mutation, Event, Timeout).
