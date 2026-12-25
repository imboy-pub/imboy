-module(message_e2ee_envelope).

%%%
% message_e2ee_envelope 是外层 E2EE 信封形态校验的 domain service。
%
% E2EE-060 / ADR 15 §10：服务端**不解密、不解析** protected_header 内容，
% 只做三件事：外层尺寸上界、meta_version>=3 时必填字段形态校验、通过后
% 原样透传（不重建、不裁剪任何字段，含未知扩展字段）。
%
% 挂点：message_ds 的消息校验链（validate_message_by_type /
% validate_content_message / validate_msg_type_payload）在 staging 落库与
% 广播之前调用本模块；device_ack 游标控制帧的信封校验由
% msg_journal_device_ack:validate_envelope/1 走同一入口。
%
% 本模块自 message_ds 纯移动而来（E2EE 信封族整体外移，逻辑逐字保留，
% 行为零变化）——message_ds 超限文件行数棘轮要求收缩（limit 1200，
% oversized files may only shrink）。
%
% 校验发生在 staging 落库与广播之前，因此超限/畸形信封得到的是稳定的
% 业务错误码，而不是 cowboy 层 max_frame_size 触发的连接断开。

-export([
    validate_e2ee_envelope/1,
    is_v3_e2ee_envelope/1
]).

%% @doc e2ee map 是否为形状合法的 v3 信封：meta_version>=3 且
%% validate_v3_envelope_shape/1 通过（与 validate_e2ee_envelope/1 的 v3
%% 判定同口径）。尺寸上界不在此列——超大 v3 信封仍由调用方按
%% e2ee_envelope_too_large 拒绝，对真 v3 E2EE bundle 行为零变化。
%% 定义域仅 map()：唯一调用侧已用 is_map 守卫，非 map 非 null/<<>>
%% 形态在 validate_msg_type_payload 处按既有行为交由调用方以
%% e2ee_envelope_invalid 拒绝，不进入本判定。
-spec is_v3_e2ee_envelope(map()) -> boolean().
is_v3_e2ee_envelope(E2EE) when is_map(E2EE) ->
    case maps:get(<<"meta_version">>, E2EE, 0) of
        V when is_integer(V), V >= 3 ->
            validate_v3_envelope_shape(E2EE) =:= ok;
        _ ->
            false
    end.

%% @doc 外层 E2EE 信封校验（E2EE-060 / ADR 15 §10）
%%
%% 服务端**不解密、不解析** protected_header 内容，只做三件事：
%%   1. 外层尺寸上界，避免未授权大分配；
%%   2. meta_version >= 3 时必填字段存在且类型正确；
%%   3. 通过后原样透传，不重建、不裁剪任何字段（含未知扩展字段）。
%%
%% 校验发生在 staging 落库与广播之前，因此超限/畸形信封得到的是稳定的
%% 业务错误码，而不是 cowboy 层 max_frame_size 触发的连接断开。
-spec validate_e2ee_envelope(term()) -> ok | {error, binary()}.
validate_e2ee_envelope(null) ->
    ok;
%% 未加密占位：契约（docs/reference/websocket-api-2.md）允许未加密消息
%% e2ee 字段为不存在或空字符串 ""，客户端 action 帧（message_revoke 等）
%% 按契约发 ""；空串等价于 null，不得按畸形信封拒绝（BUG#141）。
validate_e2ee_envelope(<<>>) ->
    ok;
validate_e2ee_envelope(E2EE) when is_map(E2EE) ->
    case e2ee_envelope_within_limit(E2EE) of
        false ->
            {error, <<"e2ee_envelope_too_large">>};
        true ->
            case maps:get(<<"meta_version">>, E2EE, 0) of
                V when is_integer(V), V >= 3 -> validate_v3_envelope_shape(E2EE);
                _ -> ok
            end
    end;
validate_e2ee_envelope(_) ->
    {error, <<"e2ee_envelope_invalid">>}.

%% @private
%% @doc v3 信封形态：ADR 15 §3.3 单信封，或 E2EE-029 per-device fan-out
-spec validate_v3_envelope_shape(map()) -> ok | {error, binary()}.
validate_v3_envelope_shape(E2EE) ->
    case maps:get(<<"devices">>, E2EE, undefined) of
        undefined ->
            require_envelope_fields(E2EE);
        Devices when is_map(Devices), map_size(Devices) > 0 ->
            case lists:all(fun(D) -> require_envelope_fields(D) =:= ok end, maps:values(Devices)) of
                true -> ok;
                false -> {error, <<"e2ee_envelope_invalid">>}
            end;
        _ ->
            {error, <<"e2ee_envelope_invalid">>}
    end.

%% @private
%% @doc 必填外层字段：存在且为非空 binary（不校验内容语义）
-spec require_envelope_fields(term()) -> ok | {error, binary()}.
require_envelope_fields(M) when is_map(M) ->
    Required = [<<"protected_header">>, <<"header_hash">>, <<"ciphertext">>],
    case lists:all(fun(K) -> is_non_empty_binary(maps:get(K, M, undefined)) end, Required) of
        true -> ok;
        false -> {error, <<"e2ee_envelope_invalid">>}
    end;
require_envelope_fields(_) ->
    {error, <<"e2ee_envelope_invalid">>}.

%% @private
%% @doc 外层信封尺寸上界
%%
%% 默认 1 MiB：远大于任何合法信封（PFv3 header 客户端上限 8 KiB，
%% C2C fan-out 只针对对端少数几台设备），又低于 cowboy 的
%% max_frame_size（2 MiB），保证超限时先返回稳定业务错误而不是断连。
%% ponytail: 这里为取尺寸多做一次 jsone:encode；正常信封只有几 KB，
%% 相对"投递不可解密消息"的代价可以忽略。若成为热点再换增量计数。
-spec e2ee_envelope_within_limit(map()) -> boolean().
e2ee_envelope_within_limit(E2EE) ->
    Max = application:get_env(imboy, e2ee_envelope_max_bytes, 1048576),
    try
        byte_size(jsone:encode(E2EE, [native_utf8])) =< Max
    catch
        _:_ -> false
    end.

%% @private
%% @doc 非空 binary 判定（语义自 message_ds 原样保留：存在且为 binary，
%% 长度 > 0）
-spec is_non_empty_binary(term()) -> boolean().
is_non_empty_binary(Bin) when is_binary(Bin), byte_size(Bin) > 0 ->
    true;
is_non_empty_binary(_) ->
    false.
