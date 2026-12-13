-module(msg_s2c_ds).
%%%
% msg_s2c_ds 是 msg_s2c domain service 缩写
%%%

-include("chat.hrl").
-include("log.hrl").

-export([write_msg/6]).
-export([write_msg/9, write_msg/10]).
-export([read_msg/2]).
-export([read_msg/3]).
-export([read_msg_for_device/4, read_offline_page/4]).
-export([delete_msg/1]).
-export([send/7]).
-export([stage_schedule_remind_tx/4]).
%% W04.b（channel-group-ux v2.2 §6.4）：受理事务内持久入队 + 提交后投递。
-export([send_tx/6, send_tx/7]).
%% T04：事务内通知的幂等效果身份派生。调用方（stage_tx 链）与持久化
%% 验收（真实 PG helper 重放核对）需要跨模块复算同一 MsgId；不导出时
%% 外部调用在运行时即 undef。
-export([deterministic_msg_id/2]).
-export([delete_by_msg_ids_and_to_id/2]).
-export([count_since/2, count_since/3, count_offline_pending/3]).

%% @doc 发送服务端到客户端的消息（v2.0 格式，完整参数）
%%
%% 向指定用户列表发送消息，支持实时发送和先存储再发送两种模式
%% v2.0: S2C 消息使用 action 字段，与 assemble_msg/8 保持一致
%%
%% @param FromId 发送方用户ID（整数、二进制或列表）
%% @param ToUids 接收消息的用户ID列表
%% @param Action S2C 消息操作类型（binary）
%% @param MsgType 消息类型（S2C消息通常为空）
%% @param E2EE 端到端加密信息（S2C消息通常为空）
%% @param Payload 消息负载内容
%% @param Save 发送模式，save表示先存储再发送，其他表示直接发送
%% @returns ok 表示操作成功
-spec send(integer() | binary() | list(), list(), binary(), binary(), map() | null, map(), atom()) ->
    ok | {error, term()}.
send(_, [], _, _, _, _, _) ->
    ok;
send(FromId, [ToUid | Tail], Action, MsgType, E2EE, Payload, Save) ->
    MsgId = elib_id:gen("s2c"),
    Msg = message_ds:assemble_msg(
        <<"S2C">>,
        FromId,
        ToUid,
        Payload,
        MsgId,
        % S2C 消息通常为空
        MsgType,
        % S2C 消息的 action 字段
        Action,
        % S2C 消息通常为空
        E2EE
    ),
    EncodedMsg = jsone:encode(Msg, [native_utf8]),
    Result =
        case Save of
            save ->
                CreatedAt = elib_dt:now(),
                case
                    msg_store_ds:stage(
                        <<"s2c">>,
                        MsgId,
                        MsgType,
                        Action,
                        E2EE,
                        jsone:encode(Payload, [native_utf8]),
                        FromId,
                        ToUid,
                        CreatedAt,
                        CreatedAt
                    )
                of
                    {ok, _} ->
                        ok = msg_store_ds:enqueue(<<"s2c">>, MsgId, #{}),
                        message_ds:send_next(ToUid, MsgId, EncodedMsg, [0, 1_000_000, 1_000_000]);
                    {error, _} = Error ->
                        Error;
                    error ->
                        {error, staging_failed}
                end;
            _ ->
                imboy_syn:publish(ToUid, EncodedMsg)
        end,
    case Result of
        ok -> send(FromId, Tail, Action, MsgType, E2EE, Payload, Save);
        {ok, _} -> send(FromId, Tail, Action, MsgType, E2EE, Payload, Save);
        {error, _} = SendError -> SendError
    end.

%% Called inside the reminder transaction; no externally visible delivery before commit.
-spec stage_schedule_remind_tx(epgsql:connection() | pid(), pos_integer(), pos_integer(), map()) ->
    ok | {error, term()}.
stage_schedule_remind_tx(Conn, RemindId, ToUid, Payload) ->
    Effect = <<"schedule-remind:", (integer_to_binary(RemindId))/binary>>,
    MsgId = deterministic_msg_id(Effect, ToUid),
    CreatedAt = elib_dt:now(),
    case
        msg_store_remind_staging_repo:stage_schedule_remind_tx(
            Conn, MsgId, ToUid, Payload, CreatedAt
        )
    of
        {ok, _} ->
            elib_pg:after_commit(Conn, {schedule_remind, MsgId}, fun() ->
                msg_store_ds:enqueue(<<"s2c">>, MsgId, #{})
            end);
        {error, _} = Error ->
            Error
    end.

%% @doc 创建受理与群成员变更共用的事务内持久通知。
%%
%% 与 send/7 的 save 模式分工：这里把 staging 行写入**调用方受理事务**的
%% Conn（提交前无任何对外可见投递），提交后经 after_commit kick worker
%% drain staging 并走既有 send_next 在线通道——镜像 stage_schedule_remind_tx
%% 的链路，不建通用任务/Outbox 平台。
%%
%% MsgId 由调用方的 EffectKey 与收件人固定派生；创建回执、成员删除身份
%% 或转让审计身份负责各自的效果身份与重放闸门。staging UNIQUE(type,msg_id)
%% 对意外重复入队兜底中止，网络重投仍沿用相同 MsgId。
-spec send_tx(pid(), integer(), [integer() | {integer(), map()}], binary(), map(), binary()) ->
    ok | {error, term()}.
send_tx(Conn, FromId, Recipients, Action, Payload, EffectKey) ->
    send_tx(Conn, FromId, Recipients, Action, Payload, EffectKey, [0, 1_000_000, 1_000_000]).

send_tx(_Conn, _FromId, [], _Action, _Payload, _EffectKey, _Intervals) ->
    ok;
send_tx(Conn, FromId, Recipients, Action, Payload, EffectKey, Intervals) ->
    case stage_recipients(Conn, FromId, Recipients, Action, Payload, EffectKey, []) of
        {ok, [{_, FirstMsgId, _} | _] = Messages} ->
            %% One action owns the complete fanout; large groups must not exhaust the 2048-action cap.
            elib_pg:after_commit(Conn, {create_receipt_notify, FirstMsgId}, fun() ->
                ok = msg_store_ds:enqueue(<<"s2c">>, FirstMsgId, #{}),
                case wal_delivers(EffectKey, Action) of
                    true -> ok;
                    false -> deliver_recipients(Messages, Intervals)
                end
            end);
        {error, _} = Error ->
            Error
    end.

%% WAL deletes already fan out at commit. Keep the durable projection for
%% history and late devices, but never send a second frame under its PG id.
wal_delivers(<<"s2cdel:", _:64/binary>>, _) -> true;
wal_delivers(_, Action) -> msg_journal_s2c_notice:uses_wal(Action).

stage_recipients(_Conn, _FromId, [], _Action, _Payload, _EffectKey, Acc) ->
    {ok, lists:reverse(Acc)};
stage_recipients(Conn, FromId, [Recipient | Tail], Action, Payload, EffectKey, Acc) ->
    {ToUid, RecipientPayload} =
        case Recipient of
            {Uid, RecipientFields} -> {Uid, maps:merge(Payload, RecipientFields)};
            Uid -> {Uid, Payload}
        end,
    MsgId = deterministic_msg_id(EffectKey, ToUid),
    CreatedAt = elib_dt:now(),
    case
        msg_store_repo:stage_s2c_tx(Conn, MsgId, Action, RecipientPayload, FromId, ToUid, CreatedAt)
    of
        {ok, _} ->
            Msg = message_ds:assemble_msg(
                <<"S2C">>, FromId, ToUid, RecipientPayload, MsgId, <<>>, Action, null
            ),
            Encoded = jsone:encode(Msg, [native_utf8]),
            stage_recipients(
                Conn,
                FromId,
                Tail,
                Action,
                Payload,
                EffectKey,
                [{ToUid, MsgId, Encoded} | Acc]
            );
        {error, _} = Error ->
            Error
    end.

deliver_recipients(Messages, Intervals) ->
    Failures = lists:foldl(
        fun({ToUid, MsgId, Encoded}, Acc) ->
            Result =
                try
                    message_ds:send_next(ToUid, MsgId, Encoded, Intervals)
                catch
                    Class:Reason -> {error, {Class, Reason}}
                end,
            case Result of
                ok -> Acc;
                Other -> [{MsgId, Other} | Acc]
            end
        end,
        [],
        Messages
    ),
    case Failures of
        [] -> ok;
        _ -> {error, {online_delivery_failed, lists:reverse(Failures)}}
    end.

%% 逻辑效果身份 → 稳定 MsgId：sha256 前 16 字节的小写 hex（32 字符）。
-spec deterministic_msg_id(binary(), integer()) -> binary().
deterministic_msg_id(EffectKey, ToUid) when is_binary(EffectKey), is_integer(ToUid) ->
    ToBin = integer_to_binary(ToUid),
    <<Head:16/binary, _/binary>> = crypto:hash(sha256, <<EffectKey/binary, $|, ToBin/binary>>),
    <<"s2c-", (string:lowercase(binary:encode_hex(Head)))/binary>>.

%% @doc 存储服务端到客户端的消息
%%
%% 将消息存储到数据库中，支持列表格式的自动JSON编码，如果存储的消息数量超过限制，会自动删除旧消息
%%
%% @param CreatedAt 消息创建时间戳
%% @param Id 消息ID
%% @param Payload 消息内容，可以是JSON格式的列表或二进制数据
%% @param From 发送方用户ID
%% @param To 接收方用户ID
%% @param ServerTS 服务器时间戳
%% @returns any() 数据库操作结果
-spec write_msg(binary(), binary(), binary() | map() | list(), integer(), integer(), binary()) ->
    any().
write_msg(CreatedAt, Id, Payload, From, To, ServerTS) when is_map(Payload); is_list(Payload) ->
    write_msg(CreatedAt, Id, jsone:encode(Payload, [native_utf8]), From, To, ServerTS);
write_msg(CreatedAt, Id, Payload, From, To, ServerTS) ->
    %% 从 Payload 中提取 action 和 msg_type 字段
    PayloadMap =
        try jsone:decode(Payload) of
            Map when is_map(Map) ->
                Map;
            _ ->
                #{}
        catch
            Class:Reason ->
                ok = ?ERROR_LOG([msg_s2c_write_payload_decode_failed, Id, Class, Reason]),
                #{}
        end,

    %% S2C 消息必须有 action 字段
    Action = maps:get(<<"action">>, PayloadMap, <<>>),
    MsgType = maps:get(<<"msg_type">>, PayloadMap, <<>>),

    reserve_message_capacity(To),
    msg_s2c_repo:write_msg(CreatedAt, Id, Payload, From, To, ServerTS, Action, MsgType, null).

%% @doc 存储服务端到客户端的消息（v2.0 格式，支持 action 和 msg_type）
%%
%% 将消息存储到数据库中，包含 action 和 msg_type
%%
%% @param CreatedAt 消息创建时间戳
%% @param Id 消息ID
%% @param Payload 消息内容，可以是JSON格式的列表或二进制数据
%% @param From 发送方用户ID
%% @param To 接收方用户ID
%% @param ServerTS 服务器时间戳
%% @param Action S2C消息指令
%% @param MsgType 消息类型（可选）
%% @param E2EE 端到端加密信息（S2C 消息通常为 null）
%% @returns any() 数据库操作结果
-spec write_msg(
    binary(),
    binary(),
    binary() | map() | list(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    binary() | null
) ->
    any().
write_msg(CreatedAt, Id, Payload, From, To, ServerTS, Action, MsgType, E2EE) when
    is_map(Payload); is_list(Payload)
->
    write_msg(
        CreatedAt,
        Id,
        jsone:encode(Payload, [native_utf8]),
        From,
        To,
        ServerTS,
        Action,
        MsgType,
        E2EE
    );
write_msg(CreatedAt, Id, Payload, From, To, ServerTS, Action, MsgType, E2EE) ->
    reserve_message_capacity(To),
    msg_s2c_repo:write_msg(CreatedAt, Id, Payload, From, To, ServerTS, Action, MsgType, E2EE).

%% worker 固定存储主键：重放已有行不再次预留容量，保留原有离线容量策略。
-spec write_msg(
    integer(),
    binary(),
    binary(),
    binary(),
    integer(),
    integer(),
    binary(),
    binary(),
    binary(),
    map() | binary() | null
) ->
    {ok, integer()} | {error, term()}.
write_msg(StorageId, CreatedAt, Id, Payload, From, To, ServerTS, Action, MsgType, E2EE) ->
    case
        msg_s2c_repo:read_msg(
            <<"WHERE id=$1 AND created_at=$2">>,
            [StorageId, CreatedAt],
            <<"id">>,
            1
        )
    of
        {ok, Rows} ->
            case Rows of
                [] -> reserve_message_capacity(To);
                [_] -> ok
            end,
            msg_s2c_repo:write_msg(
                StorageId, CreatedAt, Id, Payload, From, To, ServerTS, Action, MsgType, E2EE
            );
        {error, _} = Error ->
            Error
    end.

reserve_message_capacity(To) ->
    Count = msg_s2c_repo:count_by_to_id(To),
    case Count >= ?SAVE_MSG_LIMIT of
        true ->
            Limit = Count - ?SAVE_MSG_LIMIT + 1,
            elib_async:async_retry(fun() ->
                ok = msg_s2c_repo:delete_overflow_msg(To, Limit),
                ok
            end),
            ok;
        false ->
            ok
    end.

%% @doc 读取服务端到客户端的消息
%%
%% 从数据库中读取指定用户的消息，默认从最早的消息开始读取
%%
%% @param ToUid 接收方用户ID
%% @param Limit 读取消息数量限制
%% @returns list() 消息列表，每条消息包含完整信息
-spec read_msg(any(), integer()) -> [map()].
read_msg(ToUid, Limit) ->
    read_msg(ToUid, Limit, undefined).

%% @doc 读取服务端到客户端的消息（带时间戳参数）
%%
%% 从数据库中读取指定用户的未读消息，支持按时间戳过滤
%%
%% @param ToUid 接收方用户ID
%% @param Limit 读取消息数量限制
%% @param Ts 时间戳参数，undefined表示读取所有消息，整数或二进制表示指定时间之后的消息
%% @returns list() 消息列表，每条消息包含完整信息
-spec read_msg(any(), integer(), undefined | integer() | binary()) -> [map()].
read_msg(ToUid, Limit, undefined) ->
    Column = <<
        "id, payload, from_id, to_id,\n"
        "        created_at, server_ts, msg_id, msg_type, action, e2ee"
    >>,
    Where = <<"WHERE to_id = $1">>,
    Vals = [ToUid],
    read_msg(Where, Vals, Column, Limit);
read_msg(ToUid, Limit, Ts) ->
    % 使用 elib_dt:to_rfc3339/1 统一转换时间戳为 RFC3339 格式
    FixedTs = elib_dt:to_rfc3339(Ts),
    Column = <<
        "id, payload, from_id, to_id,\n"
        "        created_at, server_ts, msg_id, msg_type, action, e2ee"
    >>,
    Where = <<"WHERE to_id = $1 AND created_at >= $2">>,
    Vals = [ToUid, FixedTs],
    read_msg(Where, Vals, Column, Limit).

%% @doc 读取指定设备尚未确认的 S2C 消息（T03/P0-1 按设备送达）
%% DID 为空时退回 read_msg/3 的按 uid 语义。
%% 本设备已无权接收的行在读取时按 (uid, did) 标记已确认（见 read_msg_for_device_rows/7）。
-spec read_msg_for_device(any(), binary(), integer(), undefined | integer() | binary()) -> [map()].
read_msg_for_device(ToUid, DID, Limit, Ts) ->
    read_msg_for_device(ToUid, DID, Limit, Ts, false).

-spec read_offline_page(integer(), binary(), pos_integer(), undefined | binary()) -> [map()].
read_offline_page(ToUid, DID, Limit, Ts) ->
    read_msg_for_device(ToUid, DID, Limit, Ts, true).

read_msg_for_device(ToUid, DID, Limit, Ts, Strict) ->
    Column =
        <<"id, payload, from_id, to_id, created_at, server_ts, msg_id, msg_type, action, e2ee">>,
    Since =
        case Ts of
            undefined -> undefined;
            _ -> elib_dt:to_rfc3339(Ts)
        end,
    {Where, Vals} = pending_query(ToUid, Since, DID),
    case is_binary(DID) andalso DID =/= <<>> of
        true ->
            read_msg_for_device_rows(Where, Vals, Column, Limit, ToUid, DID, Strict);
        false ->
            {Msgs, _} = read_msg_split(Where, Vals, Column, Limit, Strict),
            Msgs
    end.

pending_query(ToUid, Since, DID) ->
    {Base, Args} =
        case Since of
            undefined ->
                {<<"WHERE to_id = $1 AND msg_id NOT LIKE 's2cw-%'">>, [ToUid]};
            _ ->
                {<<"WHERE to_id = $1 AND created_at >= $2 AND msg_id NOT LIKE 's2cw-%'">>, [
                    ToUid, Since
                ]}
        end,
    case is_binary(DID) andalso DID =/= <<>> of
        true ->
            Filter = msg_delivery_repo:pending_filter(<<"s2c">>, 1, length(Args) + 1),
            {<<Base/binary, Filter/binary>>, Args ++ [DID]};
        false ->
            {Base, Args}
    end.

%% @doc 删除指定的服务端到客户端的消息
%%
%% 根据消息ID从数据库中删除消息
%%
%% @param Id 消息ID
%% @returns any() 数据库删除操作结果
-spec delete_msg(any()) -> any().
delete_msg(Id) ->
    msg_s2c_repo:delete_msg(Id).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 内部函数：根据查询条件过滤和读取消息
%%
%% 执行数据库查询并处理返回的消息数据，包括解码JSON格式的payload
%%
%% @param Where SQL查询条件
%% @param Vals SQL查询参数列表
%% @param Column 查询列名
%% @param Limit 查询结果数量限制
%% @returns list() 处理后的消息列表（map 格式）
-spec read_msg(binary(), list(), binary(), integer()) -> [map()].
read_msg(Where, Vals, Column, Limit) ->
    {Msgs, _UndeliverableIds} = read_msg_split(Where, Vals, Column, Limit, false),
    Msgs.

%% @private 按设备读取：delivery_allowed 在 LIMIT 之后才滤行，被拒的行（如退群后的
%% 群通知）既不下发、客户端也永远不会 ACK。若不处理，它们会永久留在 per-device
%% pending 集里——count 数得到、list 读不出，has_more 被钉成 true，还会挡住排在
%% 其后的可投递行。故按 (uid, did) 标记已确认（同 C2C filter_c2c_for_device 先例），
%% pending_filter/count 随即排除。
%% 语义边界（与 C2C 先例的实质差异，产品语义呈属主）：C2C 的不可投递是信封层
%% 永久事实（本设备密钥不在信封里，永远不可能变为可投递），标记零损失；S2C 的
%% 不可投递是可逆的成员策略——重新获得访问后，缺访问窗口内的通知**不会**向做过
%% 按设备拉取的该设备重放（其他设备与无 DID 旧客户端仍会收到）。若产品要求重放，
%% 需另立卡（重入群时清 (uid,did) 群消息标记或引入宽限窗）。
%% 只对「确定性拒绝」标记：资格判定遇存储故障/求值异常（{error, _}）仅丢弃不标记，
%% 行留待下次拉取重判——存储抖动不得被放大成永久丢单设备投递（SYNC-01 同类教训）。
%% 上线补发保留其他可投递消息。REST 标记失败返回可重试错误，避免空页假完成。
-spec read_msg_for_device_rows(
    binary(), list(), binary(), integer(), integer(), binary(), boolean()
) ->
    [map()].
read_msg_for_device_rows(Where, Vals, Column, Limit, ToUid, DID, Strict) ->
    read_msg_for_device_rows(Where, Vals, Column, Limit, ToUid, DID, Strict, 3).

read_msg_for_device_rows(Where, Vals, Column, Limit, ToUid, DID, Strict, Advances) ->
    {Msgs, DropIds} = read_msg_split(Where, Vals, Column, Limit, Strict),
    case DropIds of
        [] ->
            ok;
        _ ->
            case msg_delivery_repo:mark_acked_batch(<<"s2c">>, DropIds, ToUid, DID) of
                {ok, _} ->
                    ok = ?INFO_LOG([s2c_undeliverable_marked, ToUid, DID, length(DropIds)]);
                {error, _} when Strict ->
                    error({offline_read_failed, s2c_delivery_marker});
                {error, MarkReason} ->
                    ok =
                        ?ERROR_LOG([
                            s2c_undeliverable_mark_failed,
                            ToUid,
                            DID,
                            length(DropIds),
                            MarkReason
                        ])
            end
    end,
    %% A fully rejected page can hide deliverable rows behind it. Only REST
    %% advances here, after the device markers have been persisted.
    case {Strict, Msgs, DropIds, Advances} of
        {true, [], [_ | _], 0} ->
            error({offline_read_failed, s2c_filtered_page_limit});
        {true, [], [_ | _], _} ->
            read_msg_for_device_rows(Where, Vals, Column, Limit, ToUid, DID, Strict, Advances - 1);
        _ ->
            Msgs
    end.

%% @private 读取并按投递资格拆分；第二个元素为「确定性拒绝」行的 msg_id
%% （无法定位 msg_id 的被拒行只丢弃——无处标记；资格判定 {error, _} 的行
%% 同样只丢弃——不标记，见 read_msg_for_device_rows/7 注释）
-spec read_msg_split(binary(), list(), binary(), integer(), boolean()) -> {[map()], [binary()]}.
%% @private Keep authorization, deterministic-deny marking, and uncertain errors
%% as separate outcomes without nesting the per-row accumulator logic.
classify_s2c_delivery(Uid, Msg, {KeepAcc, DropAcc, ErrAcc}) ->
    case
        micro_community_access_ds:delivery_allowed_strict(
            Uid, Msg#{<<"type">> => <<"S2C">>}
        )
    of
        {ok, true} ->
            {[Msg | KeepAcc], DropAcc, ErrAcc};
        {ok, false} ->
            classify_undeliverable_s2c(Msg, KeepAcc, DropAcc, ErrAcc);
        {error, Reason} ->
            {KeepAcc, DropAcc, [Reason | ErrAcc]}
    end.

classify_undeliverable_s2c(Msg, KeepAcc, DropAcc, ErrAcc) ->
    case maps:get(<<"id">>, Msg, <<>>) of
        <<>> ->
            {KeepAcc, DropAcc, ErrAcc};
        MsgId ->
            {KeepAcc, [MsgId | DropAcc], ErrAcc}
    end.

read_msg_split(Where, Vals, Column, Limit, Strict) ->
    Res = msg_s2c_repo:read_msg(Where, Vals, Column, Limit),
    % ?DEBUG_LOG([Res]),
    case Res of
        {ok, Rows} ->
            Uid = hd(Vals),
            Messages = [process_s2c_row(Row) || Row <- Rows],
            {Keep, Drop, CheckErrors} =
                lists:foldl(
                    fun(Msg, Acc) -> classify_s2c_delivery(Uid, Msg, Acc) end,
                    {[], [], []},
                    Messages
                ),
            case CheckErrors of
                [] ->
                    ok;
                [_ | _] when Strict ->
                    error({offline_read_failed, s2c_delivery_authority});
                _ ->
                    ok =
                        ?ERROR_LOG([
                            s2c_delivery_check_failed,
                            Uid,
                            length(CheckErrors),
                            hd(CheckErrors)
                        ])
            end,
            {lists:reverse(Keep), Drop};
        _ when Strict ->
            error({offline_read_failed, s2c_query});
        _ ->
            {[], []}
    end.

%% @doc 处理 S2C 消息行数据
%%
%% 1. 解码 payload 字段
%% 2. 用 msg_id 替换 id 字段（前端期望 id 是消息 ID，而不是数据库自增 ID）
%% 3. 处理旧数据的嵌套 payload 格式
%%
%% @param Row 数据库返回的行数据
%% @returns map() 处理后的消息数据
-spec process_s2c_row(map()) -> map().
process_s2c_row(Row) ->
    % 解码 payload 字段，同时反序列化 e2ee 列（写入时为 JSON 字符串）
    Row1 = elib_response:json_decode_field(
        elib_response:json_decode_field(Row, <<"payload">>), <<"e2ee">>
    ),
    Payload = maps:get(<<"payload">>, Row1, #{}),

    % 用 msg_id 替换 id 字段
    MsgId = maps:get(<<"msg_id">>, Row1, <<>>),
    Row2 = Row1#{<<"id">> => MsgId},

    % 移除 msg_id 字段（已经替换到 id）
    Row3 = maps:remove(<<"msg_id">>, Row2),

    % TSID 大整数超过 JS 安全范围，ID 字段转为 binary 字符串
    Row3b =
        case maps:find(<<"from_id">>, Row3) of
            {ok, FId} -> Row3#{<<"from_id">> => FId};
            error -> Row3
        end,
    Row3c =
        case maps:find(<<"to_id">>, Row3b) of
            {ok, TId} -> Row3b#{<<"to_id">> => TId};
            error -> Row3b
        end,

    % 处理旧数据的嵌套 payload 格式
    % 旧数据: payload 是完整消息对象，包含嵌套的 payload 子字段
    % 新数据: payload 只包含实际数据
    case is_map(Payload) andalso maps:is_key(<<"payload">>, Payload) of
        true ->
            % 旧数据格式：提取嵌套的 payload
            ActualPayload = maps:get(<<"payload">>, Payload, #{}),
            Row3c#{<<"payload">> => ActualPayload};
        false ->
            % 新数据格式：直接使用
            Row3c
    end.

%% G3: messaging_logic 不应直调 msg_s2c_repo
-spec delete_by_msg_ids_and_to_id(list(binary()), integer()) -> {ok, integer()} | {error, any()}.
delete_by_msg_ids_and_to_id(MsgIds, Uid) ->
    msg_s2c_repo:delete_by_msg_ids_and_to_id(MsgIds, Uid).

%% G3: messaging_logic 不应直调 msg_s2c_repo:tablename()
-spec count_since(integer(), binary() | undefined) -> non_neg_integer().
count_since(ToId, Since) ->
    count_since(ToId, Since, <<>>).

%% Existing consumers retain the best-effort count contract.
-spec count_since(integer(), binary() | undefined, binary()) -> non_neg_integer().
count_since(ToId, Since, DID) ->
    case count_pending_result(ToId, Since, DID) of
        {ok, Count} -> Count;
        {error, _} -> 0
    end.

-spec count_offline_pending(integer(), undefined | binary(), binary()) -> non_neg_integer().
count_offline_pending(ToId, Since, DID) ->
    case count_pending_result(ToId, Since, DID) of
        {ok, Count} -> Count;
        {error, Reason} -> error({offline_count_failed, Reason})
    end.

count_pending_result(ToId, Since, DID) ->
    Table = msg_s2c_repo:tablename(),
    {Where, Params} = pending_query(ToId, Since, DID),
    Sql = <<"SELECT count(*) as count FROM ", Table/binary, " ", Where/binary>>,
    case elib_pg:query(Sql, Params) of
        {ok, [#{<<"count">> := Count}]} -> {ok, Count};
        _ -> {error, s2c_count}
    end.
