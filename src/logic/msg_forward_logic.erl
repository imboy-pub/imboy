-module(msg_forward_logic).
-moduledoc "消息转发业务逻辑模块 / message forwarding logic。".
%%%
% msg_forward_logic 消息转发业务逻辑模块
%%%

-include("chat.hrl").
-include("log.hrl").
-include("error_code.hrl").

-export([forward/4, forward/5, forward_http/5]).

-export_type([forward_result/0]).

%% 批量转发结果：全成功 / 部分成功（按条区分）/ 全失败
-type forward_result() ::
    {ok, [binary()]}
    | {partial, [binary()], [{binary(), term()}]}
    | {error, term()}.

% 最大批量转发数量
-define(MAX_FORWARD_BATCH, 10).

%% ===================================================================
%% API
%% ===================================================================

%% @doc 转发消息
%% @param MsgIds 要转发的消息ID列表
%% @param CurrentUid 当前用户ID
%% @param ToId 目标会话ID（单聊用户ID或群聊群ID）
%% @param ToType 目标类型（c2c/c2g）
%% @return {ok, ForwardMsgIds} 全部成功
%%       | {partial, ForwardMsgIds, [{MsgId, Reason}]} 部分成功（批量转发按条区分成败）
%%       | {error, Reason} 全部失败
-spec forward([binary()], integer(), integer(), binary()) -> forward_result().
forward(MsgIds, CurrentUid, ToId, ToType) ->
    forward_http(MsgIds, CurrentUid, ToId, ToType, #{}).

-spec forward_http([binary()], integer(), integer(), binary(), map()) -> forward_result().
forward_http(MsgIds, CurrentUid, ToId, ToType, Auth) when is_list(MsgIds), length(MsgIds) > 0 ->
    % 参数验证
    case validate_params(MsgIds, CurrentUid, ToId, ToType) of
        ok ->
            do_forward(MsgIds, CurrentUid, ToId, ToType, Auth);
        {error, Reason} ->
            {error, Reason}
    end;
forward_http(_MsgIds, _CurrentUid, _ToId, _ToType, _Auth) ->
    {error, {invalid_param, <<"消息ID列表不能为空"/utf8>>}}.

%% Retrying callers reuse the same request token and the original ordered batch.
-spec forward([binary()], integer(), integer(), binary(), binary()) -> forward_result().
forward(MsgIds, Uid, ToId, ToType, Token) ->
    case valid_request(MsgIds, Uid, ToId, Token) of
        true ->
            case validate_params(MsgIds, Uid, ToId, ToType) of
                ok -> do_forward_batch(MsgIds, Uid, ToId, ToType, Token);
                {error, _} = Error -> Error
            end;
        false ->
            {error, {invalid_param, <<"无效的转发请求参数"/utf8>>}}
    end.

valid_request(MsgIds, Uid, ToId, Token) when
    is_list(MsgIds),
    MsgIds =/= [],
    length(MsgIds) =< ?MAX_FORWARD_BATCH,
    is_integer(Uid),
    Uid > 0,
    is_integer(ToId),
    ToId > 0,
    is_binary(Token),
    byte_size(Token) >= 16,
    byte_size(Token) =< 64
->
    re:run(Token, <<"^[A-Za-z0-9_-]+$">>, [{capture, none}, dollar_endonly]) =:= match andalso
        lists:all(
            fun(Id) -> is_binary(Id) andalso byte_size(Id) >= 1 andalso byte_size(Id) =< 40 end,
            MsgIds
        );
valid_request(_, _, _, _) ->
    false.

do_forward_batch(MsgIds, Uid, ToId, ToType, Token) ->
    case validate_target_permission(Uid, ToId, ToType) of
        ok ->
            case msg_forward_repo:bind_batch(Uid, Token, ToType, ToId, MsgIds) of
                ok ->
                    Items = lists:enumerate(MsgIds),
                    forward_messages(
                        Items,
                        fun({Position, Id}) ->
                            forward_batch_item(Id, Uid, ToId, ToType, Token, Position)
                        end,
                        [],
                        []
                    );
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

forward_batch_item(Id, Uid, ToId, ToType, Token, Position) ->
    case msg_forward_repo:batch_result(Uid, Token, Position) of
        {error, not_found} ->
            Batch = #{token => Token, ordinal => Position},
            case forward_single_message(Id, Uid, ToId, ToType, Batch, #{}) of
                {ok, _} = Accepted ->
                    Accepted;
                {error, forward_request_conflict} = Conflict ->
                    Conflict;
                {error, _} = Error ->
                    recover_batch_result(Uid, ToId, ToType, Token, Position, Error)
            end;
        Result ->
            Result
    end.

recover_batch_result(Uid, ToId, ToType, Token, Position, Error) ->
    case validate_target_permission(Uid, ToId, ToType) of
        ok ->
            case msg_forward_repo:batch_result(Uid, Token, Position) of
                {error, not_found} -> Error;
                Result -> Result
            end;
        {error, _} = AccessError ->
            AccessError
    end.

%% ===================================================================
%% Internal Functions
%% ===================================================================

%% @doc 验证参数
-spec validate_params([binary()], integer(), integer(), binary()) -> ok | {error, term()}.
validate_params(MsgIds, _CurrentUid, _ToId, ToType) ->
    case length(MsgIds) > ?MAX_FORWARD_BATCH of
        true ->
            {error,
                {invalid_param, <<"单次最多转发"/utf8>>, integer_to_binary(?MAX_FORWARD_BATCH),
                    <<"条消息"/utf8>>}};
        false ->
            case ToType of
                <<"c2c">> -> ok;
                <<"c2g">> -> ok;
                _ -> {error, {invalid_param, <<"无效的目标类型"/utf8>>}}
            end
    end.

%% @doc 执行转发
-spec do_forward([binary()], integer(), integer(), binary(), map()) -> forward_result().
do_forward(MsgIds, CurrentUid, ToId, ToType, Auth) ->
    % 验证目标权限
    case validate_target_permission(CurrentUid, ToId, ToType) of
        ok ->
            forward_messages(
                [{undefined, Id} || Id <- MsgIds],
                fun({_Position, Id}) ->
                    forward_single_message(Id, CurrentUid, ToId, ToType, undefined, Auth)
                end,
                [],
                []
            );
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 验证目标权限
-spec validate_target_permission(integer(), integer(), binary()) -> ok | {error, term()}.
validate_target_permission(CurrentUid, ToId, <<"c2c">>) ->
    % 检查是否是好友
    % 注：此处 check_relationship 返回 boolean InDenylist，不能委托
    % message_policy:send_decision（其 `InDenylist > 0` quirk 对 boolean false
    % 误判为 in_denylist，见 T1.1 语义留痕）。待 quirk 修复后评审收敛（T4.1 记录）。
    {IsFriend, InDenylist} = friend_ds:check_relationship(ToId, CurrentUid),
    case {IsFriend, InDenylist} of
        {true, false} -> ok;
        {_, true} -> {error, {in_denylist, <<"对方在黑名单中"/utf8>>}};
        {false, _} -> {error, {not_friends, <<"还不是好友"/utf8>>}}
    end;
validate_target_permission(CurrentUid, ToId, <<"c2g">>) ->
    % 检查是否是群成员
    case group_ds:is_member(CurrentUid, ToId) of
        true -> ok;
        false -> {error, {not_group_member, <<"不是群组成员"/utf8>>}}
    end.

%% @doc 转发消息列表：逐条转发，成败分别累积，结果按条可区分
forward_messages([], _Forward, Acc, Failed) ->
    build_result(lists:reverse(Acc), lists:reverse(Failed));
forward_messages([{_Position, MsgId} = Item | Rest], Forward, Acc, Failed) ->
    case Forward(Item) of
        {ok, ForwardMsgId} ->
            forward_messages(Rest, Forward, [ForwardMsgId | Acc], Failed);
        {error, Reason} ->
            forward_messages(Rest, Forward, Acc, [{MsgId, Reason} | Failed])
    end.

%% @doc 汇总批量转发结果
-spec build_result([binary()], [{binary(), term()}]) -> forward_result().
build_result([], [{_MsgId, Reason} | _] = Failed) ->
    case lists:keymember(forward_request_conflict, 2, Failed) of
        true -> {error, forward_request_conflict};
        false -> {error, Reason}
    end;
build_result(Acc, []) ->
    {ok, Acc};
build_result(Acc, Failed) ->
    {partial, Acc, Failed}.

%% @doc 转发单条消息
-spec forward_single_message(binary(), integer(), integer(), binary(), map() | undefined, map()) ->
    {ok, binary()} | {error, term()}.
forward_single_message(MsgId, CurrentUid, ToId, ToType, Batch, Auth) ->
    % 获取原始消息
    case get_original_message(MsgId) of
        {ok, OriginalMsg, OriginalType} ->
            % 验证权限
            case validate_forward_permission(OriginalMsg, MsgId, CurrentUid) of
                ok ->
                    % 创建转发消息
                    create_forward_message(
                        OriginalMsg, OriginalType, MsgId, CurrentUid, ToId, ToType, Batch, Auth
                    );
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 获取原始消息
-spec get_original_message(binary()) -> {ok, map(), binary()} | {error, term()}.
get_original_message(MsgId) ->
    % 先尝试从 C2C 消息表查找
    case msg_c2c_ds:find_msg_by_id(MsgId) of
        {ok, Msg} ->
            {ok, Msg, <<"c2c">>};
        {error, not_found} ->
            % 从 C2G 消息表查找：需要本体（msg_type/payload/e2ee）才能复刻内容，
            % 故走 timeline_find_body_by_msg_id 而不是只取 to_gid 的那条查询。
            case msg_c2g_ds:timeline_find_body_by_msg_id(MsgId) of
                {ok, [Msg]} ->
                    {ok, Msg, <<"c2g">>};
                {ok, []} ->
                    {error, {msg_not_found, <<"消息不存在"/utf8>>}};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 验证转发权限
-spec validate_forward_permission(map(), binary(), integer()) -> ok | {error, term()}.
validate_forward_permission(Msg, MsgId, CurrentUid) ->
    case maps:get(<<"conversation_kind">>, Msg, null) of
        null ->
            validate_forward_permission_personal(Msg, MsgId, CurrentUid);
        _ ->
            {error, {permission_denied, <<"企业单聊消息不可转发"/utf8>>}}
    end.

validate_forward_permission_personal(Msg, MsgId, CurrentUid) ->
    % 检查用户是否是消息的发送者或接收者
    FromId = maps:get(<<"from_id">>, Msg, undefined),
    ToId = maps:get(<<"to_id">>, Msg, undefined),
    ToGid = maps:get(<<"to_gid">>, Msg, undefined),

    case {FromId, ToId, ToGid} of
        {_, _, GroupId} when is_integer(GroupId), GroupId > 0 ->
            % 原发送者退出群后同样不能转发群消息。
            case msg_forward_ds:source_group_visible(MsgId, GroupId, CurrentUid) of
                true -> ok;
                false -> {error, {permission_denied, <<"无权限转发该消息"/utf8>>}}
            end;
        {CurrentUid, _, _} ->
            ok;
        {_, CurrentUid, _} ->
            ok;
        _ ->
            {error, {permission_denied, <<"无权限转发该消息"/utf8>>}}
    end.

%% @doc 创建转发消息
%%
%% 转发语义 = **把原消息的内容复刻到目标会话**。历史实现只发
%% `msg_type=forward` + `{original_msg_id, original_type}`：
%%   1) 客户端从未注册 `forward` 渲染器 —— 收端只能看到
%%      「不支持的消息类型 (forward)」；
%%   2) payload 里没有任何正文/媒体引用 —— 即便认识类型也无内容可显示；
%%   3) 额外写了 `action=forward`，客户端 action 分发走 default 分支后
%%      整条消息被静默丢弃（不落库、不渲染），连「不支持」都看不到。
%% 现在改为保留原 `msg_type` 与 `payload`，仅附加 `forwarded` 标记；不再写
%% `action`（转发是内容消息，不是控制帧）。
%%
%% 加密消息（E2EE）不在此复刻：密文只对原会话密钥有效，复制给第三方等于
%% 投递一条永远解不开的消息，因此按参数错误拒收，由发送方给出明确提示。
-spec create_forward_message(
    map(), binary(), binary(), integer(), integer(), binary(), map() | undefined, map()
) ->
    {ok, binary()} | {error, term()}.
create_forward_message(
    OriginalMsg, OriginalType, OriginalMsgId, CurrentUid, ToId, ToType, Batch, Auth
) ->
    NowMs = elib_dt:millisecond(),
    case build_forward_content(OriginalMsg) of
        {ok, MsgType, OriginalPayload, Keys} ->
            % 构建转发消息数据（复用现有 c2c/c2g 的输入结构）
            To = ToId,
            ForwardData = #{
                <<"to">> => To,
                <<"payload">> => OriginalPayload#{
                    <<"forwarded">> => true,
                    <<"original_msg_id">> => OriginalMsgId,
                    <<"original_type">> => OriginalType
                },
                <<"msg_type">> => MsgType,
                <<"e2ee">> => null,
                <<"created_at">> => NowMs
            },
            OriginalFromId = maps:get(<<"from_id">>, OriginalMsg, 0),
            OriginalToId = resolve_original_to_id(OriginalMsg),

            % 先发送，成功后才落转发记录：避免"库里有记录但根本没进投递管道"。
            % 新转发消息使用独立 UUIDv7；原消息 ID 只作引用，不能重用为新消息 ID。
            % A forwarded message gets a new UUIDv7; retain the source ID only as a reference.
            Send = fun() -> send_forward_message(ToType, CurrentUid, ForwardData) end,
            Result =
                case {Keys, Batch} of
                    {[], undefined} ->
                        send_text_or_original(ToType, CurrentUid, ForwardData, Auth);
                    _ ->
                        Context = #{
                            source_type => OriginalType,
                            source_id => OriginalMsgId,
                            source_from => OriginalFromId,
                            source_target => OriginalToId,
                            source_msg_type => maps:get(<<"msg_type">>, OriginalMsg, <<>>),
                            source_payload => maps:get(<<"payload">>, OriginalMsg, #{}),
                            target_type => ToType,
                            target_id => ToId,
                            sender => CurrentUid,
                            keys => Keys
                        },
                        forward_attachment_repo:with_context(batch_context(Context, Batch), Send)
                end,
            case Result of
                {ok, ForwardMsgId} ->
                    case {Keys, Batch} of
                        {[], undefined} ->
                            ok = msg_forward_ds:save_forward_record(
                                OriginalMsgId,
                                OriginalFromId,
                                OriginalToId,
                                OriginalType,
                                ForwardMsgId,
                                CurrentUid,
                                ToId,
                                ToType
                            );
                        _ ->
                            ok
                    end,
                    {ok, ForwardMsgId};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%% Only plain personal text without a batch or attachment may use this route.
%% Never copy a source device, recipient, or system origin into the target.
send_text_or_original(
    <<"c2c">>,
    Uid,
    #{<<"msg_type">> := <<"text">>, <<"payload">> := Payload} = Data,
    #{current_uid := Uid, auth_did := Did} = Auth
) ->
    Body0 = maps:without(
        [<<"peer_id">>, <<"sender_did">>, <<"sender_dtype">>, <<"origin">>], Payload
    ),
    Body =
        case Body0 of
            #{<<"text">> := Text, <<"content">> := Text} -> maps:remove(<<"content">>, Body0);
            _ -> Body0
        end,
    send_forward_message(<<"c2c">>, Uid, Data#{
        journal_auth_context => Auth,
        <<"sender_did">> => Did,
        <<"payload">> => Body,
        server_forward => true
    });
send_text_or_original(Type, Uid, Data, _) ->
    send_forward_message(Type, Uid, Data).

batch_context(Context, undefined) ->
    Context;
batch_context(
    #{source_type := Type, source_msg_type := MsgType, source_payload := Payload} = Context, Batch
) ->
    Fingerprint = term_to_binary({forward_content_v1, Type, MsgType, Payload}, [deterministic]),
    Hash = binary:encode_hex(crypto:hash(sha256, Fingerprint), lowercase),
    Context#{batch => Batch#{content_sha256 => Hash}}.

%% @doc 提取可复刻的消息类型与内容
-spec build_forward_content(map()) -> {ok, binary(), map(), [binary()]} | {error, term()}.
build_forward_content(OriginalMsg) ->
    case is_encrypted_message(OriginalMsg) of
        true ->
            {error, {invalid_param, <<"加密消息暂不支持转发"/utf8>>}};
        false ->
            RawType = maps:get(<<"msg_type">>, OriginalMsg, <<>>),
            case RawType of
                <<"forward">> ->
                    %% 历史实现写下的自指类型：payload 只有 original_msg_id/
                    %% original_type，没有正文，复刻出来就是一个空气泡。直接拒绝，
                    %% 让发送方去转发真正的原消息。
                    {error, {invalid_param, <<"历史转发消息缺少原内容，无法再次转发"/utf8>>}};
                <<"e2ee_room_key">> ->
                    %% Megolm 群会话密钥分发帧：不是用户内容，且密钥材料不应跨会话
                    %% 搬运（服务端库里确有该类行，见 msg_c2g e2ee_room_key）。
                    {error, {invalid_param, <<"群会话密钥帧不可转发"/utf8>>}};
                <<"chat_history_bundle">> ->
                    %% 合同 §1：bundle 由发送端按目标会话逐目标构建（快照 + 附件
                    %% 按目标重传），服务端"整体复刻"语义未定义；且转发标记会把
                    %% §4 禁止字段族（original_msg_id）注入 bundle 顶层，恰
                    %% 256KiB 边界的 bundle 附加标记后实际出网即超限
                    %% （S2 安全审查 2026-11-12）。加密 bundle 已被上方
                    %% is_encrypted_message 拒绝，此处拦的是明文 bundle 的
                    %% 服务端转发路径。
                    {error, {invalid_param, <<"聊天记录打包不可整体转发，请在会话内重新合并转发"/utf8>>}};
                _ ->
                    MsgType = forwardable_msg_type(RawType),
                    Payload = decode_forward_payload(maps:get(<<"payload">>, OriginalMsg, #{})),
                    case attachment_keys(Payload) of
                        {ok, []} ->
                            case forwardable_assets(MsgType, Payload) of
                                true -> {ok, MsgType, Payload, []};
                                false -> {error, {invalid_param, <<"附件引用不完整"/utf8>>}}
                            end;
                        {ok, Keys} ->
                            case asset_msg_type(MsgType) of
                                true -> {ok, MsgType, Payload, Keys};
                                false -> {error, {invalid_param, <<"未知附件消息类型"/utf8>>}}
                            end;
                        error ->
                            {error, {invalid_param, <<"附件引用无效"/utf8>>}}
                    end
            end
    end.

%% @doc 该消息是否只依赖「内容自包含」的信息（不含对象存储引用）
%%
%% 附件读取授权绑在**原会话**上：`attach_logic:authorize/3` 对 scope=c2c 判
%% `Uid ∈ c2c_members(scope_ref)`、对 scope=group 判 `attachment_ds:authorize_group_access/2`。
%% 转发复刻的是 payload 里的 object_key（image 的 uri、location 的 thumb、
%% expression 的 url 等），新接收方既不在原会话里，也拿不到 `view_url` 的签发
%% —— 结果是「消息看起来正常、点开图片/附件一律打不开」，比原来的空壳更难排查。
%% 因此带对象引用的消息直接拒绝，由调用方给出可读原因；
%% 要放开必须先给附件授权模型加「跨会话共享」能力（或转发时复制对象并重建归属），
%% 不能只改这条判断。
-spec forwardable_assets(binary(), map()) -> boolean().
forwardable_assets(MsgType, Payload) ->
    not has_object_reference(MsgType, Payload).

%% Reject ambiguous reference shapes; the authoritative source is rechecked in the transaction.
attachment_keys(Payload) ->
    case collect_attachment_keys(Payload, []) of
        {ok, Keys} when length(Keys) =< 50 -> {ok, lists:usort(Keys)};
        _ -> error
    end.

collect_attachment_keys(Map, Acc) when is_map(Map) ->
    maps:fold(
        fun(Key, Value, Result) ->
            case Result of
                error ->
                    error;
                {ok, Items} ->
                    case {Key, Value} of
                        {<<"thumb">>, Thumb} when is_map(Thumb) ->
                            collect_attachment_keys(Thumb, Items);
                        _ ->
                            case lists:member(Key, [<<"uri">>, <<"thumb">>, <<"url">>]) of
                                true -> collect_reference(Value, Items);
                                false -> collect_attachment_keys(Value, Items)
                            end
                    end
            end
        end,
        {ok, Acc},
        Map
    );
collect_attachment_keys(List, Acc) when is_list(List) ->
    lists:foldl(
        fun(Value, Result) ->
            case Result of
                error -> error;
                {ok, Items} -> collect_attachment_keys(Value, Items)
            end
        end,
        {ok, Acc},
        List
    );
collect_attachment_keys(_, Acc) ->
    {ok, Acc}.

collect_reference(<<"http://", _/binary>>, Acc) -> {ok, Acc};
collect_reference(<<"https://", _/binary>>, Acc) -> {ok, Acc};
collect_reference(<<>>, Acc) -> {ok, Acc};
collect_reference(null, Acc) -> {ok, Acc};
collect_reference(Key, Acc) when is_binary(Key), byte_size(Key) =< 512 -> {ok, [Key | Acc]};
collect_reference(_, _) -> error.

%% 媒体/附件类消息类型（即使 payload 暂时缺 uri 也不能当作纯文本转发）
-spec asset_msg_type(binary()) -> boolean().
asset_msg_type(<<"image">>) -> true;
asset_msg_type(<<"imageMulti">>) -> true;
asset_msg_type(<<"video">>) -> true;
asset_msg_type(<<"voice">>) -> true;
asset_msg_type(<<"audio">>) -> true;
asset_msg_type(<<"file">>) -> true;
asset_msg_type(<<"location">>) -> true;
asset_msg_type(<<"expression">>) -> true;
asset_msg_type(_) -> false.

%% payload 里出现对象引用键（uri/thumb/url）即视为依赖受控附件
%%
%% 绝对 http(s) 地址不算——那是公开外链（贴纸/外链缩略图），换个会话照样能打开；
%% 只有形如 `u4/c2c/...` 的 object_key 才依赖原会话的读取授权。
-spec has_object_reference(binary(), map()) -> boolean().
has_object_reference(MsgType, Payload) ->
    asset_msg_type(MsgType) orelse contains_object_reference(Payload).

contains_object_reference(Value) when is_map(Value) ->
    maps:fold(
        fun(Key, Child, Found) ->
            Found orelse
                (lists:member(Key, [<<"uri">>, <<"thumb">>, <<"url">>]) andalso
                    is_object_key_ref(Child)) orelse contains_object_reference(Child)
        end,
        false,
        Value
    );
contains_object_reference(Value) when is_list(Value) ->
    lists:any(fun contains_object_reference/1, Value);
contains_object_reference(_) ->
    false.

-spec is_object_key_ref(term()) -> boolean().
is_object_key_ref(<<"http://", _/binary>>) -> false;
is_object_key_ref(<<"https://", _/binary>>) -> false;
is_object_key_ref(<<>>) -> false;
is_object_key_ref(null) -> false;
is_object_key_ref(undefined) -> false;
is_object_key_ref(_) -> true.

%% @doc 原消息是否带 E2EE 元数据（密文无法跨会话解密，不能原样转发）
-spec is_encrypted_message(map()) -> boolean().
is_encrypted_message(OriginalMsg) ->
    case maps:get(<<"e2ee">>, OriginalMsg, null) of
        null -> false;
        undefined -> false;
        E2EE when is_map(E2EE) -> map_size(E2EE) > 0;
        E2EE when is_binary(E2EE) -> E2EE =/= <<>>;
        _ -> false
    end.

%% @doc 转发时沿用的消息类型
%%
%% 空值回落 `text`：无从判断类型时至少保证内容可见（`forward` 已在
%% build_forward_content/1 里直接拒绝，不会走到这里）。
-spec forwardable_msg_type(binary()) -> binary().
forwardable_msg_type(<<>>) -> <<"text">>;
forwardable_msg_type(MsgType) when is_binary(MsgType) -> MsgType;
forwardable_msg_type(_) -> <<"text">>.

%% @doc 还原原消息 payload
%%
%% epgsql 读 jsonb 得到的是原文 binary，历史脏数据还可能是裸文本（既非对象
%% 也非合法 JSON）——统一收敛成 map，裸文本按正文包装，保证内容不丢。
-spec decode_forward_payload(term()) -> map().
decode_forward_payload(Payload) when is_map(Payload) ->
    unwrap_message_envelope(Payload);
decode_forward_payload(Payload) when is_binary(Payload), Payload =/= <<>> ->
    try jsone:decode(Payload, [{object_format, map}]) of
        Decoded when is_map(Decoded) -> unwrap_message_envelope(Decoded);
        _ -> #{<<"text">> => Payload}
    catch
        _:_ -> #{<<"text">> => Payload}
    end;
decode_forward_payload(_Payload) ->
    #{}.

%% @doc 旧转发/部分链路把整帧（含 msg_type、payload）写进了 payload 列，
%% 解包一层取出真正的消息体，避免转发时把信封当正文再套一层。
-spec unwrap_message_envelope(map()) -> map().
unwrap_message_envelope(#{<<"msg_type">> := _Type, <<"payload">> := Inner}) when is_map(Inner) ->
    Inner;
unwrap_message_envelope(Envelope) ->
    Envelope.

%% @doc 发送转发消息并归一化返回值
%%
%% c2c/3、c2g/3 有两种失败表达，且都不是错误返回值：
%%   1) 返回 {reply, ErrFrame}（c2c 限流/黑名单/非好友）
%%   2) 带外 `self() ! {reply, ErrFrame}`（c2g 限流/禁言/非群成员/引用消息不存在）
%% WS 路径下 self() 是 WS 进程，两种都会真的发回客户端，是既有正常机制，不能改。
%% 转发只经 REST 入口（/api/v1/msg/forward → msg_handler:forward/2），self() 是 HTTP
%% 请求进程，带外帧无人消费 → 调用方零反馈。这里把两种表达统一收敛成返回值。
%%
%% ponytail: ok 的语义是"已通过校验并进入投递管道（staging + enqueue）"，不是"已送达"
%% ceiling: 投递本身是异步的（msg_store_ds:enqueue → worker 扇出），worker 之后的失败
%%   不在本函数可见范围内；这与转发无关，是全局投递可靠性问题，不在本次修复范围
%% upgrade: 真要"已送达"语义，得等 CLIENT_ACK/msg_delivery 落地后回查，属另一条链路
-spec send_forward_message(binary(), integer(), map()) ->
    {ok, binary()} | {error, {forward_rejected, binary()}}.
send_forward_message(<<"c2c">>, CurrentUid, ForwardData) ->
    send_forward(msg_c2c, CurrentUid, ForwardData);
send_forward_message(<<"c2g">>, CurrentUid, ForwardData) ->
    send_forward(msg_c2g, CurrentUid, ForwardData).

send_forward(Type, CurrentUid, ForwardData) ->
    MsgId = elib_uuid:gen_v7(),
    case normalize_send_result(MsgId, send_msg(Type, MsgId, CurrentUid, ForwardData)) of
        ok -> {ok, MsgId};
        {error, _} = Err -> Err
    end.

send_msg(msg_c2c, MsgId, CurrentUid, ForwardData) ->
    msg_c2c_logic:c2c(MsgId, CurrentUid, ForwardData);
send_msg(msg_c2g, MsgId, CurrentUid, ForwardData) ->
    msg_c2g_logic:c2g(MsgId, CurrentUid, ForwardData).

%% @doc 归一化：返回值里的 reply 帧 + 自身邮箱里带外投递的 reply 帧，只要有非 ACK 帧即为失败
-spec normalize_send_result(binary(), ok | {reply, map()}) ->
    ok | {error, {forward_rejected, binary()}}.
normalize_send_result(MsgId, Ret) ->
    RetFrames =
        case Ret of
            {reply, Frame} when is_map(Frame) -> [Frame];
            _ -> []
        end,
    case [F || F <- drain_reply_frames(MsgId, RetFrames), not is_ack_frame(F)] of
        [] -> ok;
        [ErrFrame | _] -> {error, {forward_rejected, frame_reason(ErrFrame)}}
    end.

%% @doc 取走本次转发在自身邮箱里留下的 {reply, Frame}
%% 按 MsgId 精确匹配，不会误吃其他消息；REST 路径下这些帧本就无人消费。
-spec drain_reply_frames(binary(), [map()]) -> [map()].
drain_reply_frames(MsgId, Acc) ->
    receive
        {reply, Frame} when is_map(Frame), map_get(<<"id">>, Frame) =:= MsgId ->
            drain_reply_frames(MsgId, [Frame | Acc])
    after 0 ->
        Acc
    end.

%% @doc SERVER_ACK 是成功帧，其余（S2C 拒绝、C2G_ERROR 等）一律视为失败
-spec is_ack_frame(map()) -> boolean().
is_ack_frame(Frame) ->
    case maps:get(<<"type">>, Frame, <<>>) of
        <<"C2C_SERVER_ACK">> -> true;
        <<"C2G_SERVER_ACK">> -> true;
        _ -> false
    end.

%% @doc 从错误帧里取可读原因
-spec frame_reason(map()) -> binary().
frame_reason(#{<<"error">> := Err}) when is_binary(Err), Err =/= <<>> ->
    Err;
frame_reason(#{<<"action">> := Action}) when is_binary(Action), Action =/= <<>> ->
    Action;
frame_reason(#{<<"type">> := Type}) when is_binary(Type), Type =/= <<>> ->
    Type;
frame_reason(_Frame) ->
    <<"send_failed">>.

%% @doc 获取原消息接收方ID
-spec resolve_original_to_id(map()) -> integer().
resolve_original_to_id(OriginalMsg) ->
    case maps:find(<<"to_id">>, OriginalMsg) of
        {ok, ToId} when is_integer(ToId) -> ToId;
        _ ->
            case maps:find(<<"to_gid">>, OriginalMsg) of
                {ok, ToGid} when is_integer(ToGid) -> ToGid;
                _ -> 0
            end
    end.
