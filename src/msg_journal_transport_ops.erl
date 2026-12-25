-module(msg_journal_transport_ops).

%%%
%% Journal 窄传输 client 的型化 op（本地守卫/静态校验/默认超时）：
%% 自 msg_journal_transport_client 移入，函数体逐字保留——client 收缩为
%% call_op/2 单入口 + gen_server 机制，型化守卫集中于此。

-define(DEFAULT_TIMEOUT_MS, 5000).

%% ===================================================================
%% proof-guard 委托宏（单一真源）：facade 对齐的本地 fail-closed 守卫
%% （proof 非 map 即 invalid_lease_proof，不发 wire）+ 原风格委托。
%% 宏体不携带子句终止句点，由调用处 `.` 提供。
%% ===================================================================

-define(PROOF4P1C(Name, P, A2, A3, T),
    Name(P, _A2, _A3, _T) when not is_map(P) -> {error, invalid_lease_proof};
    Name(P, A2, A3, T) ->
        msg_journal_transport_client:call(Name, [P, A2, A3, T], T)
).
-define(PROOF4P3C(Name, A1, A2, P, T),
    Name(_A1, _A2, P, _T) when not is_map(P) -> {error, invalid_lease_proof};
    Name(A1, A2, P, T) ->
        msg_journal_transport_client:call(Name, [A1, A2, P, T], T)
).
-define(PROOF4P3G(Name, A1, A2, P, T),
    Name(_A1, _A2, P, _T) when not is_map(P) -> {error, invalid_lease_proof};
    Name(A1, A2, P, T) ->
        msg_journal_transport_client:guarded_call(Name, [A1, A2, P, T], T)
).
-define(PROOF5P4C(Name, A1, A2, A3, P, T),
    Name(_A1, _A2, _A3, P, _T) when not is_map(P) -> {error, invalid_lease_proof};
    Name(A1, A2, A3, P, T) ->
        msg_journal_transport_client:call(Name, [A1, A2, A3, P, T], T)
).
-define(PROOF5P4G(Name, A1, A2, A3, P, T),
    Name(_A1, _A2, _A3, P, _T) when not is_map(P) -> {error, invalid_lease_proof};
    Name(A1, A2, A3, P, T) ->
        msg_journal_transport_client:guarded_call(Name, [A1, A2, A3, P, T], T)
).
-define(PROOF6P5G(Name, A1, A2, A3, A4, P, T),
    Name(_A1, _A2, _A3, _A4, P, _T) when not is_map(P) -> {error, invalid_lease_proof};
    Name(A1, A2, A3, A4, P, T) ->
        msg_journal_transport_client:guarded_call(Name, [A1, A2, A3, A4, P, T], T)
).

-export([
    append_c2c_action/4,
    append_c2c_mutation/4,
    append_device_ack/4,
    append_fenced_event/3,
    append_group_action/5,
    append_group_device_ack/5,
    append_group_with_sequence/6,
    append_s2c_delete/6,
    append_s2c_device_ack/3,
    channel_audience/3,
    expiring_grant/3,
    fenced_event_receipt/3,
    fenced_partition_progress/3,
    group_action_recipients/4,
    group_member_status_batch/4,
    group_send_context/4,
    partition_owner/2,
    set_lease_fence/4,
    verify_fenced_event/2,
    verify_s2c_delete/2,
    verify_s2c_device_ack/2
]).

?PROOF4P1C(append_c2c_action, Proof, Event, PayloadMap, Timeout).
%% c2c_mutation 是 proof-carrying 的型化 op：proof 非 map 时按 facade 的
%% invalid_lease_proof 语义本地 fail-closed，不发 wire。
%% c2c_mutation is a proof-carrying typed op: a non-map proof fails closed
%% locally with the facade's invalid_lease_proof semantics (no wire send).

?PROOF4P3C(append_c2c_mutation, Epoch, Request, Proof, Timeout).

?PROOF4P1C(append_device_ack, Proof, Event, PayloadMap, Timeout).

append_fenced_event(Request, Proof, Timeout) ->
    case fenced_static_profile_error(Request) of
        {error, _} = Err ->
            Err;
        ok when not is_map(Proof) -> {error, invalid_lease_proof};
        ok ->
            msg_journal_transport_client:guarded_call(
                append_fenced_event, [Request, Proof, Timeout], Timeout
            )
    end.

?PROOF5P4C(append_group_action, Group, Epoch, Request, Proof, Timeout).

?PROOF5P4G(append_group_device_ack, Group, Epoch, Target, Proof, Timeout).

?PROOF6P5G(append_group_with_sequence, Event, Group, Epoch, MV, Proof, Timeout).

append_s2c_delete(Action, Scope, Target, Epoch, Proof, Timeout) ->
    case msg_journal_transport_client:valid_wire_timeout(Timeout) of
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
                    msg_journal_transport_client:call(
                        append_s2c_delete,
                        [Action, Scope, Target, Epoch, Proof, Timeout],
                        Timeout
                    );
                false ->
                    {error, invalid_s2c_delete}
            end
    end.

append_s2c_device_ack(_Target, Proof, _Timeout) when not is_map(Proof) ->
    {error, invalid_lease_proof};
append_s2c_device_ack(Target, Proof, Timeout) ->
    msg_journal_transport_client:guarded_call(
        append_s2c_device_ack, [Target, Proof, Timeout], Timeout
    ).

channel_audience(Tenant, _Operation, _Timeout) when not is_binary(Tenant) ->
    {error, invalid_channel_audience};
channel_audience(Tenant, Operation, Timeout) ->
    msg_journal_transport_client:guarded_call(
        channel_audience, [Tenant, Operation, Timeout], Timeout
    ).

expiring_grant(Tenant, Operation, Timeout) ->
    case msg_journal_transport_client:valid_wire_timeout(Timeout) of
        false ->
            {error, invalid_timeout};
        true ->
            case valid_expiring_operation_arg(Tenant, Operation) of
                true ->
                    msg_journal_transport_client:call(
                        expiring_grant, [Tenant, Operation, Timeout], Timeout
                    );
                false ->
                    {ok, {error, invalid_expiring_grant},
                        msg_journal_transport_client:known_server()}
            end
    end.

%% facade 对静态形状非法的 expiring_grant 由机器 apply 返回 {ok, {error,
%% invalid_expiring_grant}, Server}（不写坏状态）。此处静态形状连 wire
%% 都无法合法表达时直接返回同一形状，避免通用 bad_request 漂移。
%% window 9: C2G 群发送、群成员批量鉴权、群/S2C 设备 ACK 与 S2C 删除。
%% 静态可判定的守卫在本地按 facade 原样 fail-closed，其余领域校验交给
%% Journal 侧 facade 本体执行，保证 local/remote 领域错误码逐字一致。

fenced_event_receipt(Request, Proof, Timeout) ->
    case fenced_static_profile_error(Request) of
        {error, _} = Err ->
            Err;
        ok when not is_map(Proof) -> {error, invalid_lease_proof};
        ok ->
            msg_journal_transport_client:guarded_call(
                fenced_event_receipt, [Request, Proof, Timeout], Timeout
            )
    end.

fenced_partition_progress(Consumer, Partition, Timeout) ->
    ValidStatic =
        is_binary(Consumer) andalso byte_size(Consumer) > 0 andalso
            is_binary(Partition) andalso byte_size(Partition) =:= 71 andalso
            binary_part(Partition, 0, 7) =:= <<"fenced:">>,
    case ValidStatic andalso msg_journal_transport_client:valid_wire_timeout(Timeout) of
        true ->
            msg_journal_transport_client:call(
                fenced_partition_progress, [Consumer, Partition, Timeout], Timeout
            );
        false ->
            {error, invalid_fenced_partition_progress_request}
    end.

%% 与 facade 对 idempotency_profile / cs-conversation: scope 的优先级子句一致。

?PROOF4P3C(group_action_recipients, Group, Epoch, Proof, Timeout).

%% 以下三个 API 的本地参数守卫与 facade 完全一致（非法 Key/Partition/Timeout
%% 不发 wire 直接返回同一 error），保证 local/remote 错误语义逐字对齐。

group_member_status_batch(Tenant, Actor, Groups, Timeout) ->
    case is_list(Groups) andalso Groups =/= [] andalso length(Groups) =< 1000 of
        false ->
            {error, invalid_group_member_batch};
        true ->
            msg_journal_transport_client:guarded_call(
                group_member_status_batch, [Tenant, Actor, Groups, Timeout], Timeout
            )
    end.

?PROOF4P3G(group_send_context, Group, Epoch, Proof, Timeout).

partition_owner(Partition, Timeout) ->
    case valid_bounded_binary(Partition, 256) of
        false ->
            {error, invalid_partition_key};
        true ->
            case msg_journal_transport_client:valid_wire_timeout(Timeout) of
                true ->
                    msg_journal_transport_client:call(
                        partition_owner, [Partition, Timeout], Timeout
                    );
                false ->
                    {error, invalid_timeout}
            end
    end.

set_lease_fence(Key, Version, Status, Timeout) ->
    case imboy_journal_lease:valid_control(Key, Version, Status) of
        false ->
            {error, invalid_lease_fence};
        true ->
            case msg_journal_transport_client:valid_wire_timeout(Timeout) of
                true ->
                    msg_journal_transport_client:call(
                        set_lease_fence, [Key, Version, Status, Timeout], Timeout
                    );
                false ->
                    {error, invalid_timeout}
            end
    end.

verify_fenced_event(Event, _Timeout) when not is_map(Event) ->
    {error, invalid_fenced_event};
verify_fenced_event(Event, Timeout) ->
    msg_journal_transport_client:guarded_call(verify_fenced_event, [Event, Timeout], Timeout).

verify_s2c_delete(Event, _Timeout) when not is_map(Event) ->
    {error, invalid_s2c_delete};
verify_s2c_delete(Event, Timeout) ->
    msg_journal_transport_client:guarded_call(verify_s2c_delete, [Event, Timeout], Timeout).

%% window 10: 频道 fenced 写、回执、投影 verify、audience 与分区进度。

verify_s2c_device_ack(Event, _Timeout) when not is_map(Event) ->
    {error, invalid_s2c_device_ack};
verify_s2c_device_ack(Event, Timeout) ->
    msg_journal_transport_client:guarded_call(verify_s2c_device_ack, [Event, Timeout], Timeout).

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

valid_expiring_operation_arg(Tenant, {read, Key}) ->
    valid_bounded_binary(Tenant, 128) andalso valid_bounded_binary(Key, 256);
valid_expiring_operation_arg(Tenant, {put, Key, Expected, Expires, Value}) ->
    valid_bounded_binary(Tenant, 128) andalso valid_bounded_binary(Key, 256) andalso
        valid_expected_arg(Expected) andalso valid_expiry_ms(Expires) andalso
        valid_value_arg(Value);
valid_expiring_operation_arg(_, _) ->
    false.

valid_expected_arg(missing) ->
    true;
valid_expected_arg({grant, Exp, V}) ->
    valid_expiry_ms(Exp) andalso valid_value_arg(V);
valid_expected_arg(_) ->
    false.

%% expiring_grant 的 Value 与 expected {grant, _, V} 共用的 value 校验
%% （原同构 andalso 链抽取，语义逐字保留）。
valid_value_arg(V) ->
    valid_bounded_binary(V, 256).

%% 有界非空 binary 校验（partition_owner / expiring key/value / tenant 共用，
%% 原四处同构 andalso 链抽取，语义逐字保留）。
valid_bounded_binary(B, Max) ->
    is_binary(B) andalso byte_size(B) > 0 andalso byte_size(B) =< Max.

%% Journal 有效期（毫秒）上界校验（Expires 与 expected Exp 共用，原两处
%% 同构链抽取，语义逐字保留）。
valid_expiry_ms(Ms) ->
    is_integer(Ms) andalso Ms > 0 andalso Ms < (1 bsl 63).
