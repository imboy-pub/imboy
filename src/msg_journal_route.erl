-module(msg_journal_route).
-moduledoc """
按持久化模式路由白名单操作。设备 ACK 和 C2C action 在本地共用会话租约入口。
Route only registered operations, preserving local lease checks and remote payloads.
""".
-export([mode/0, request/1, request/2]).
-export([
    group_parent_departure_ready/5,
    read_partition_page/4,
    check_rtc_sibling_leases/4,
    s2c_replay_refs/4,
    enterprise_receipt_cutover/3
]).
-export_type([mode/0]).
-export([
    health/0,
    overview/0,
    list_partitions/0,
    checkpoint/4,
    checkpoint_position/2,
    partition_head/2,
    partition_cutover/2,
    check_session_lease/2,
    check_c2c_lease/2,
    ensure_lease_versions/3,
    group_member_status/5,
    expiring_grant/3,
    set_lease_fence/4,
    verify_fenced_event/2,
    append_fenced_event/3,
    get_event/2
]).
-define(MODE_KEY, {?MODULE, mode}).

-type mode() :: local | remote.

-spec mode() -> mode().
mode() ->
    persistent_term:get(?MODE_KEY, local).

health() -> request(health, []).
overview() -> request(overview, []).
list_partitions() -> request(list_partitions, []).
checkpoint(Consumer, Partition, Through, Timeout) ->
    request(checkpoint, [Consumer, Partition, Through, Timeout]).
checkpoint_position(Consumer, Partition) -> request(checkpoint_position, [Consumer, Partition]).
partition_head(Partition, Timeout) -> request(partition_head, [Partition, Timeout]).
partition_cutover(Partition, Timeout) -> request(partition_cutover, [Partition, Timeout]).
check_session_lease(Proof, Timeout) -> request(check_session_lease, [Proof, Timeout]).
check_c2c_lease(Proof, Timeout) -> request(check_c2c_lease, [Proof, Timeout]).
ensure_lease_versions(Aud, Identity, Timeout) ->
    request(ensure_lease_versions, [Aud, Identity, Timeout]).
group_member_status(Group, Tenant, Epoch, Actor, Timeout) ->
    request(group_member_status, [Group, Tenant, Epoch, Actor, Timeout]).
expiring_grant(Tenant, Operation, Timeout) -> request(expiring_grant, [Tenant, Operation, Timeout]).
set_lease_fence(Key, Version, Status, Timeout) ->
    request(set_lease_fence, [Key, Version, Status, Timeout]).
verify_fenced_event(Event, Timeout) -> request(verify_fenced_event, [Event, Timeout]).
append_fenced_event(Request, Proof, Timeout) ->
    request(append_fenced_event, [Request, Proof, Timeout]).
get_event(EventId, Timeout) -> request(get_event, [EventId, Timeout]).

%% Group operations also use the tagged command shape accepted by the Journal.
request(Command) when is_tuple(Command), tuple_size(Command) > 0 ->
    [Op | Args] = tuple_to_list(Command),
    request(Op, Args).

request(Op, Args) ->
    case msg_journal_operations:policy(Op, length(Args)) of
        invalid -> {error, invalid_operation};
        _ -> dispatch(mode(), Op, Args)
    end.

dispatch(local, Op, [Proof, Event, _PayloadMap, Timeout]) when
    Op =:= append_device_ack orelse Op =:= append_c2c_action
->
    imboy_journal:append_if_session_lease(Proof, Event, Timeout);
dispatch(local, Op, Args) ->
    apply(imboy_journal, Op, Args);
dispatch(remote, Op, Args) ->
    msg_journal_transport_client:request(Op, Args).

read_partition_page(Partition, From, Limit, Timeout) ->
    request(read_partition_page, [Partition, From, Limit, Timeout]).

check_rtc_sibling_leases(Winner, Sibling, Head, Timeout) ->
    request(check_rtc_sibling_leases, [Winner, Sibling, Head, Timeout]).

s2c_replay_refs(Proof, After, Limit, Timeout) ->
    request(s2c_replay_refs, [Proof, After, Limit, Timeout]).

enterprise_receipt_cutover(Tenant, Operation, Timeout) ->
    request(enterprise_receipt_cutover, [Tenant, Operation, Timeout]).

group_parent_departure_ready(Tenant, Group, Epoch, Token, Timeout) ->
    request({group_parent_departure_ready, Tenant, Group, Epoch, Token, Timeout}).
