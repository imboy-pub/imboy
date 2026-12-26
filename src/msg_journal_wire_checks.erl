-module(msg_journal_wire_checks).
-moduledoc """
Validate operation-specific arguments before sending a request.
""".
-export([validate/2, check_timeout/1]).
%% 以下三个 API 的本地参数守卫与 facade 完全一致（非法 Key/Partition/Timeout
%% 不发 wire 直接返回同一 error），保证 local/remote 错误语义逐字对齐。
validate(set_lease_fence, [Key, Version, Status, Timeout]) ->
    case imboy_journal_lease:valid_control(Key, Version, Status) of
        false ->
            {error, invalid_lease_fence};
        true ->
            check_timeout(Timeout)
    end;
validate(partition_owner, [Partition, Timeout]) ->
    case bounded_binary(Partition, 256) of
        false ->
            {error, invalid_partition_key};
        true ->
            check_timeout(Timeout)
    end;
validate(expiring_grant, [Tenant, Operation, Timeout]) ->
    case valid_wire_timeout(Timeout) of
        false ->
            {error, invalid_timeout};
        true ->
            case valid_expiring_operation_arg(Tenant, Operation) of
                true ->
                    ok;
                false ->
                    {ok, {error, invalid_expiring_grant},
                        persistent_term:get({msg_journal_transport_client, server_id}, undefined)}
            end
    end;
%% facade 对静态形状非法的 expiring_grant 由机器 apply 返回 {ok, {error,
%% invalid_expiring_grant}, Server}（不写坏状态）。此处静态形状连 wire
%% 都无法合法表达时直接返回同一形状，避免通用 bad_request 漂移。
%% window 9: C2G 群发送、群成员批量鉴权、群/S2C 设备 ACK 与 S2C 删除。
%% 静态可判定的守卫在本地按 facade 原样 fail-closed，其余领域校验交给
%% Journal 侧 facade 本体执行，保证 local/remote 领域错误码逐字一致。
validate(group_send_context, [_Group, _Epoch, Proof, _Timeout]) when not is_map(Proof) ->
    {error, invalid_lease_proof};
validate(group_send_context, [_Group, _Epoch, _Proof, Timeout]) ->
    check_timeout(Timeout);
validate(append_group_with_sequence, [_Event, _Group, _Epoch, _MV, Proof, _Timeout]) when
    not is_map(Proof)
->
    {error, invalid_lease_proof};
validate(append_group_with_sequence, [_Event, _Group, _Epoch, _MV, _Proof, Timeout]) ->
    check_timeout(Timeout);
validate(group_member_status_batch, [_Tenant, _Actor, Groups, Timeout]) ->
    case is_list(Groups) andalso Groups =/= [] andalso length(Groups) =< 1000 of
        false -> {error, invalid_group_member_batch};
        true -> check_timeout(Timeout)
    end;
validate(append_group_device_ack, [_Group, _Epoch, _Target, Proof, _Timeout]) when
    not is_map(Proof)
->
    {error, invalid_lease_proof};
validate(append_group_device_ack, [_Group, _Epoch, _Target, _Proof, Timeout]) ->
    check_timeout(Timeout);
validate(append_s2c_device_ack, [_Target, Proof, _Timeout]) when not is_map(Proof) ->
    {error, invalid_lease_proof};
validate(append_s2c_device_ack, [_Target, _Proof, Timeout]) ->
    check_timeout(Timeout);
validate(verify_s2c_device_ack, [Event, _Timeout]) when not is_map(Event) ->
    {error, invalid_s2c_device_ack};
validate(verify_s2c_device_ack, [_Event, Timeout]) ->
    check_timeout(Timeout);
validate(append_s2c_delete, [Action, Scope, Target, Epoch, _Proof, Timeout]) ->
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
                    ok;
                false ->
                    {error, invalid_s2c_delete}
            end
    end;
validate(verify_s2c_delete, [Event, _Timeout]) when not is_map(Event) ->
    {error, invalid_s2c_delete};
validate(verify_s2c_delete, [_Event, Timeout]) ->
    check_timeout(Timeout);
%% window 10: 频道 fenced 写、回执、投影 verify、audience 与分区进度。
validate(Op, [Request, Proof, Timeout]) when
    Op =:= append_fenced_event orelse Op =:= fenced_event_receipt
->
    case fenced_static_profile_error(Request) of
        {error, _} = Err -> Err;
        ok when not is_map(Proof) -> {error, invalid_lease_proof};
        ok -> check_timeout(Timeout)
    end;
validate(verify_fenced_event, [Event, _Timeout]) when not is_map(Event) ->
    {error, invalid_fenced_event};
validate(verify_fenced_event, [_Event, Timeout]) ->
    check_timeout(Timeout);
validate(channel_audience, [Tenant, _Operation, _Timeout]) when not is_binary(Tenant) ->
    {error, invalid_channel_audience};
validate(channel_audience, [_Tenant, _Operation, Timeout]) ->
    check_timeout(Timeout);
validate(fenced_partition_progress, [Consumer, Partition, Timeout]) ->
    ValidStatic =
        is_binary(Consumer) andalso byte_size(Consumer) > 0 andalso
            is_binary(Partition) andalso byte_size(Partition) =:= 71 andalso
            binary_part(Partition, 0, 7) =:= <<"fenced:">>,
    case ValidStatic andalso valid_wire_timeout(Timeout) of
        true -> ok;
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

check_timeout(T) ->
    case valid_wire_timeout(T) of
        true -> ok;
        false -> {error, invalid_timeout}
    end.
valid_expiring_operation_arg(Tenant, {read, Key}) ->
    bounded_binary(Tenant, 128) andalso
        bounded_binary(Key, 256);
valid_expiring_operation_arg(Tenant, {put, Key, Expected, Expires, Value}) ->
    bounded_binary(Tenant, 128) andalso
        bounded_binary(Key, 256) andalso
        valid_expected_arg(Expected) andalso
        valid_grant(Expires, Value);
valid_expiring_operation_arg(_, _) ->
    false.

valid_expected_arg(missing) ->
    true;
valid_expected_arg({grant, Exp, V}) ->
    valid_grant(Exp, V);
valid_expected_arg(_) ->
    false.

valid_wire_timeout(infinity) -> true;
valid_wire_timeout(T) -> is_integer(T) andalso T > 0.

valid_grant(Expires, Value) ->
    is_integer(Expires) andalso Expires > 0 andalso Expires < (1 bsl 63) andalso
        bounded_binary(Value, 256).

bounded_binary(Bin, Max) -> is_binary(Bin) andalso byte_size(Bin) > 0 andalso byte_size(Bin) =< Max.
