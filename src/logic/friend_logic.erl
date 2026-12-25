-module(friend_logic).
%%%
%  friend 业务逻辑模块
%%%
-export([add_friend/4]).
-export([add_friend/5]).
-export([confirm_friend/4]).
-export([confirm_friend_resp/2]).
-export([reject_friend/2]).
-export([delete_friend/2]).
-export([move_to_category/3]).
-export([information/2]).
-export([is_friend/3]).
-export([list_by_uid/1]).
-export([get_friend_information/2]).
-export([change_remark/3]).

-include("log.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 添加好友
%% 发送好友请求，存储消息并通知对方
%% @param CurrentUid 当前用户ID
%% @param To 对方用户ID（整数）
%% @param Payload 消息内容映射
%% @param CreatedAt 创建时间（RFC3339格式或时间戳）
%% @return ok | {error, ErrorCode, ErrorMsg}
-spec add_friend(
    integer(),
    binary() | undefined,
    binary() | map() | undefined,
    binary() | integer() | undefined
) -> ok | {error, binary(), binary()}.
add_friend(_, undefined, _, _) ->
    {error, <<"Parameter error">>, <<"to">>};
add_friend(_, _, undefined, _) ->
    {error, <<"Parameter error">>, <<"payload">>};
add_friend(_, _, _, undefined) ->
    {error, <<"Parameter error">>, <<"created_at">>};
add_friend(CurrentUid, To, Payload, CreatedAt) ->
    %% 统一转换 To 为 binary（JSON 解析可能返回 integer）
    ToBin = ec_cnv:to_binary(To),
    %% 统一转换时间戳为 RFC3339 binary 格式
    CreatedAt2 = elib_dt:to_rfc3339(CreatedAt),
    do_add_friend(CurrentUid, ToBin, Payload, CreatedAt2).

%% @doc 兼容旧入口：保留旧 MsgId 参数但复用当前实现
-spec add_friend(binary(), integer(), binary(), binary(), binary() | integer()) ->
    ok | {error, binary(), binary()}.
add_friend(_MsgId, CurrentUid, To, Payload, CreatedAt) ->
    add_friend(CurrentUid, To, Payload, CreatedAt).

%% @doc 内部函数：实际执行添加好友操作
%%
%% T3.4（含余项 pending-store）：委托 friend_agg 守护好友申请状态机不变量。
%% friend_ds:pending_status/2 派生 none|pending|friends|blocked（拉黑>好友>申请中）。
%% 接线后拒绝「对方已是好友」「您已拉黑对方」「已发送过申请」的重复申请；
%% ok 路径持久化 pending 行（status=0）供后续 accept/reject gating。
-spec do_add_friend(integer(), binary(), binary(), binary()) ->
    ok | {error, binary(), binary()}.
do_add_friend(CurrentUid, To, Payload, CreatedAt) ->
    ToId = ec_cnv:to_integer(To),
    %% BE08（R1-b-C 四约束②）：影子服务账号（account_type=3）不可作为
    %% 好友申请目标——复用「用户不存在」既有形态（不新增 oracle）。
    %% find_by_uid 返回 {ok, Map} | {error, term()}（i152 核实：旧裸 map
    %% 模式永不匹配，守卫失效——影子账号申请被放行直落 gate）。
    case user_repo:find_by_uid(ToId) of
        {ok, #{<<"account_type">> := 3}} ->
            {error, <<"user_not_exist">>, <<"用户不存在"/utf8>>};
        _ ->
            do_add_friend_gate(CurrentUid, To, ToId, Payload, CreatedAt)
    end.

do_add_friend_gate(CurrentUid, To, ToId, Payload, CreatedAt) ->
    case check_add_way_allowed(ToId, Payload) of
        ok ->
            do_add_friend_checked(CurrentUid, To, ToId, Payload, CreatedAt);
        {error, Code, Msg} ->
            {error, Code, Msg}
    end.

%% @doc 读侧强制目标用户的加友方式隐私开关（QA #19）：
%% 申请 payload 的 from.source 标识加友途径（mobile/qrcode/...），
%% 目标用户关闭对应开关时拒绝申请。开关缺省 = 允许。
-spec check_add_way_allowed(integer(), binary() | map()) ->
    ok | {error, binary(), binary()}.
check_add_way_allowed(ToId, Payload) ->
    PayloadMap =
        case true of
            _ when is_map(Payload) -> Payload;
            _ -> jsone:decode(Payload, [{object_format, map}])
        end,
    FromSetting = maps:get(<<"from">>, PayloadMap, #{}),
    %% 仅 mobile/qrcode 两个受控途径才查设置，其余途径零开销放行
    case maps:get(<<"source">>, FromSetting, <<>>) of
        <<"mobile">> ->
            check_setting_allows(
                ToId, <<"allow_add_by_phone">>, <<"对方已关闭通过手机号添加好友"/utf8>>
            );
        <<"qrcode">> ->
            check_setting_allows(
                ToId, <<"allow_add_by_qr">>, <<"对方已关闭通过二维码添加好友"/utf8>>
            );
        _ ->
            ok
    end.

-spec check_setting_allows(integer(), binary(), binary()) ->
    ok | {error, binary(), binary()}.
check_setting_allows(ToId, Key, DeniedMsg) ->
    case maps:get(Key, user_setting_ds:find_by_uid(ToId), true) of
        false -> {error, <<"add_way_disabled">>, DeniedMsg};
        _ -> ok
    end.

-spec do_add_friend_checked(integer(), binary(), integer(), binary(), binary()) ->
    ok | {error, binary(), binary()}.
do_add_friend_checked(CurrentUid, To, ToId, Payload, CreatedAt) ->
    PayloadMap =
        case is_map(Payload) of
            true -> Payload;
            false -> jsone:decode(Payload, [{object_format, map}])
        end,
    Notice = maps:without([<<"action">>, <<"friend_notice_recipient">>], PayloadMap),
    Result = elib_pg:with_tx(fun(Conn) ->
        add_pending_tx(Conn, CurrentUid, To, ToId, Notice, CreatedAt)
    end),
    case Result of
        ok ->
            _ = friend_ds:invalidate_cache(CurrentUid, ToId),
            ok;
        {rollback, {friend_request_rejected, Reason}} ->
            friend_request_error(Reason);
        _ ->
            friend_request_error(service_unavailable)
    end.

add_pending_tx(Conn, From, ToBin, To, Notice, CreatedAt) ->
    case friend_ds:pending_status_tx(Conn, From, To) of
        {error, _} ->
            throw({rollback, {friend_request_rejected, service_unavailable}});
        Status ->
            Friendship = friend_agg:rehydrate(#{
                <<"from_user_id">> => integer_to_binary(From),
                <<"to_user_id">> => ToBin,
                <<"status">> => Status
            }),
            case friend_agg:request(Friendship) of
                {error, Reason} ->
                    throw({rollback, {friend_request_rejected, Reason}});
                {ok, _, _} ->
                    case friend_ds:insert_pending_notice_tx(Conn, From, To, Notice, CreatedAt) of
                        ok ->
                            ok;
                        {error, already_requested} ->
                            throw({rollback, {friend_request_rejected, already_requested}});
                        {error, _} ->
                            throw({rollback, {friend_request_rejected, service_unavailable}})
                    end
            end
    end.

friend_request_error(already_requested) ->
    {error, <<"already_requested">>, <<"您已发送过好友申请，请等待对方确认"/utf8>>};
friend_request_error(already_friends) ->
    {error, <<"already_friends">>, <<"对方已是您的好友"/utf8>>};
friend_request_error(blocked) ->
    {error, <<"blocked">>, <<"您已拉黑对方，无法发起好友申请"/utf8>>};
friend_request_error(_) ->
    {error, <<"service_unavailable">>, <<"服务暂不可用，请稍后重试"/utf8>>}.

%% @doc 确认好友请求
%% 接受好友请求，建立双向好友关系
%% @param CurrentUid 当前用户ID
%% @param From 发起方用户ID（整数）
%% @param To 接收方用户ID（整数）
%% @param Payload 包含好友设置信息的映射
%% @return {ok, FromID, Remark2, Source} | {error, ErrorCode, ErrorMsg}
-spec confirm_friend(integer(), binary() | undefined, binary() | undefined, binary() | undefined) ->
    {ok, integer(), binary(), binary()} | {error, binary(), binary()}.
confirm_friend(_, undefined, _, _) ->
    {error, <<"Parameter error">>, <<"from">>};
confirm_friend(_, _, undefined, _) ->
    {error, <<"Parameter error">>, <<"to">>};
confirm_friend(_, _, _, undefined) ->
    {error, <<"Parameter error">>, <<"payload">>};
confirm_friend(MsgId, CurrentUid, From, Payload) when
    is_binary(MsgId), is_integer(CurrentUid), is_binary(From), is_binary(Payload)
->
    confirm_friend(CurrentUid, From, integer_to_binary(CurrentUid), Payload);
confirm_friend(CurrentUid, From, To, Payload) ->
    case {confirm_id(From), confirm_id(To)} of
        %% 第二元以已绑定的 CurrentUid 做相等匹配：To 规范化后须等于确认人本人，
        %% 否则落入下方 to 参数错误分支（确认人只能确认发给自己的申请）。
        {{ok, FromID}, {ok, CurrentUid}} when is_integer(CurrentUid), CurrentUid > 0 ->
            confirm_friend_do(FromID, CurrentUid, Payload);
        {{error, _}, _} ->
            {error, <<"Parameter error">>, <<"from">>};
        _ ->
            {error, <<"Parameter error">>, <<"to">>}
    end.

confirm_id(Id) when is_integer(Id), Id > 0, Id =< 9223372036854775807 ->
    {ok, Id};
confirm_id(Id) when is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 19 ->
    case lists:all(fun(D) -> D >= $0 andalso D =< $9 end, binary_to_list(Id)) of
        true -> confirm_id(binary_to_integer(Id));
        false -> {error, invalid_id}
    end;
confirm_id(_) ->
    {error, invalid_id}.

confirm_friend_do(From, To, Payload) ->
    Data =
        case is_map(Payload) of
            true -> Payload;
            false -> jsone:decode(Payload, [{object_format, map}])
        end,
    FromSetting = maps:get(<<"from">>, Data, #{}),
    ToSetting = maps:get(<<"to">>, Data, #{}),
    Source = maps:get(<<"source">>, FromSetting, <<>>),
    Forward = friend_fields(FromSetting#{<<"is_from">> => 1}),
    Reverse = friend_fields(ToSetting#{<<"source">> => Source}),
    Notice = Data#{<<"is_from">> => 1, <<"source">> => Source},
    Result = elib_pg:with_tx(fun(Conn) ->
        case friend_ds:confirm_friend_notice_tx(Conn, From, To, Forward, Reverse, Notice) of
            ok -> ok;
            {error, Reason} -> throw({rollback, {friend_confirm_rejected, Reason}})
        end
    end),
    case Result of
        ok ->
            _ = friend_ds:invalidate_cache(From, To),
            ok = invalidate_legacy_friend_cache(From, To),
            add_friend_tags(From, To, maps:get(tag, Forward)),
            add_friend_tags(To, From, maps:get(tag, Reverse)),
            {ok, From, maps:get(remark, Reverse), Source};
        {rollback, {friend_confirm_rejected, no_pending_request}} ->
            {error, <<"no_pending_request">>, <<"无待确认的好友申请"/utf8>>};
        _ ->
            friend_request_error(service_unavailable)
    end.

friend_fields(Setting) ->
    #{
        remark => maps:get(<<"remark">>, Setting, <<>>),
        tag => maps:get(<<"tag">>, Setting, <<>>),
        setting => Setting
    }.

add_friend_tags(_, _, <<>>) ->
    ok;
add_friend_tags(From, To, Raw) ->
    Tags = [Tag || Tag <- binary:split(Raw, <<",">>, [global]), Tag =/= <<>>],
    _ = user_tag_relation_logic:add(From, 2, To, Tags),
    ok.

%% @doc 生成确认好友响应
%%
%% 历史问题：旧实现只返回 user 表基础列，缺少 is_friend / last_seen_at，
%% 且 `status` 是 user 表的静态列而非实时在线状态。前端 accept 流程
%% （confirm_new_friend_provider._storeContactInfo）依赖这些字段落库，
%% 字段缺失会导致 contact.is_friend 不被置 1 → 通讯录查不到新好友。
%%
%% 现补充：
%%   - is_friend = 1（accept 语义即已是好友，省去前端推断）
%%   - peerId = Uid（兼容前端 ContactModel.fromMap 同时支持 id/peer_id）
%%   - last_seen_at 由 batch_online_state 兜底为 <<>>（user 表无此列，
%%     该列属 user_friend；勿在 Column 中引用，SQL 会报错被吞成空 map 致崩溃）
%%   - status 经 batch_online_state 计算为实时 online/offline
-spec confirm_friend_resp(integer(), binary()) -> map().
confirm_friend_resp(Uid, Remark) ->
    Column = <<"id,account,nickname,avatar,gender,sign,region">>,
    User0 = user_logic:find_by_id(Uid, Column),
    %% 防御：find_by_id 在用户不存在/SQL 报错时经 value_or_empty 返回 #{}。
    %% batch_online_state 已对空 map 跳过不崩，这里再降级：空用户只回必需字段，
    %% 保证前端 _storeContactInfo 仍能落库（is_friend=1）；同时记 warning，
    %% 便于排查刚写完好友关系却查不到 user 行这类数据缺失异常。
    User1 =
        case is_map_key(<<"id">>, User0) of
            false ->
                ?WARN_LOG("confirm_friend_resp user ~p not found; returning degraded map", [Uid]),
                #{
                    <<"id">> => Uid,
                    <<"account">> => <<>>,
                    <<"nickname">> => <<>>,
                    <<"avatar">> => <<>>,
                    <<"gender">> => 0,
                    <<"sign">> => <<>>,
                    <<"region">> => <<>>,
                    <<"status">> => offline,
                    <<"last_seen_at">> => <<>>
                };
            true ->
                [U] = user_ds:batch_online_state([User0]),
                U
        end,
    User1#{
        <<"id">> => Uid,
        <<"peerId">> => Uid,
        <<"remark">> => Remark,
        <<"is_friend">> => 1
    }.

%% @doc 拒绝好友申请（T3.4 余项）：仅当存在 From→CurrentUid 的 pending(status=0)
%% 申请时可拒绝，删除该 pending 行；否则拒 no_pending_request。
%% From 为申请发起方，CurrentUid 为接收方（拒绝者）。
-spec reject_friend(integer(), binary() | integer()) -> ok | {error, binary(), binary()}.
reject_friend(CurrentUid, From) ->
    FromID = ec_cnv:to_integer(From),
    Pending = friend_agg:rehydrate(#{
        <<"from_user_id">> => ec_cnv:to_binary(FromID),
        <<"to_user_id">> => ec_cnv:to_binary(CurrentUid),
        <<"status">> => friend_ds:pending_status(FromID, CurrentUid)
    }),
    case friend_agg:reject(Pending) of
        {error, no_pending_request} ->
            {error, <<"no_pending_request">>, <<"无待拒绝的好友申请"/utf8>>};
        {ok, _F, _Ev} ->
            friend_ds:delete_pending(FromID, CurrentUid)
    end.

%% @doc 删除好友
%% 删除好友关系，清理相关缓存
%% 删除在拒绝围栏事务内执行；围栏权威不可用时事务回滚、关系未变，
%% 此时必须回业务错误，不能回成功（#295）
%% @param CurrentUid 当前用户ID
%% @param Uid 要删除的好友用户ID（整数）
%% @return ok | {error, Msg, Field}
-spec delete_friend(integer(), binary() | integer()) -> ok | {error, binary(), binary()}.
delete_friend(CurrentUid, Uid) when is_binary(Uid) ->
    Uid2 = ec_cnv:to_integer(Uid),
    delete_friend(CurrentUid, Uid2);
delete_friend(CurrentUid, Uid) ->
    case friend_ds:delete(CurrentUid, Uid) of
        ok ->
            % 为了简单，删除好友关系清理两个缓存
            ok = invalidate_legacy_friend_cache(CurrentUid, Uid),
            ok;
        {error, _} ->
            friend_request_error(delete_refused)
    end.

%% The authoritative write already returned success; keep both broadcasts
%% in order and observe a cache-only failure without changing the write result.
-spec invalidate_legacy_friend_cache(integer(), integer()) -> ok.
invalidate_legacy_friend_cache(From, To) ->
    Forward = imboy_cache:invalidate({is_friend, From, To}),
    Reverse = imboy_cache:invalidate({is_friend, To, From}),
    case lists:member({error, sync_unavailable}, [Forward, Reverse]) of
        true -> elib_metric:increment(friend_legacy_cache_invalidate_unavailable_total);
        false -> ok
    end.

%% @doc 移动好友到分组
-spec move_to_category(integer(), binary() | integer(), integer()) -> ok.
move_to_category(CurrentUid, Uid, CategoryId) when is_binary(Uid) ->
    Uid2 = ec_cnv:to_integer(Uid),
    move_to_category(CurrentUid, Uid2, CategoryId);
move_to_category(CurrentUid, Uid, CategoryId) ->
    _ = friend_ds:move_to_category(CurrentUid, Uid, CategoryId),
    ok.

%% @doc 获取好友详细信息
%% @param CurrentUid 当前用户ID
%% @param Uid 好友用户ID
%% @return map() 好友详细信息，包含 is_friend 字段
-spec information(integer(), integer()) -> map().
information(CurrentUid, Uid) ->
    % 使用 DS 层接口检查是否是好友关系
    case friend_ds:is_friend_fields(CurrentUid, Uid, [<<"id">>]) of
        {true, _} ->
            % 获取用户详细信息
            case user_logic:find_by_id(Uid) of
                UserMap when map_size(UserMap) > 0 ->
                    % 过滤敏感信息，只返回好友可见的字段
                    UserMap#{
                        <<"is_friend">> => true
                    };
                _ ->
                    % 用户不存在
                    #{}
            end;
        {false, _} ->
            % 不是好友关系
            #{}
    end.

%% @doc 查询好友关系及指定字段
%% Handler 层通过此接口查询好友状态，不直接访问 friend_ds
%% @param FromUid 发起方用户ID
%% @param ToUid 目标用户ID
%% @param Field 需要查询的字段（如 <<"remark">>）
%% @return {boolean(), binary()}
-spec is_friend(integer(), integer(), binary()) -> {boolean(), binary()}.
is_friend(FromUid, ToUid, Field) ->
    friend_ds:is_friend(FromUid, ToUid, Field).

%% @doc 查询当前用户的好友列表（分页）
-spec list_by_uid(integer()) -> [map()].
list_by_uid(Uid) ->
    friend_ds:page_by_uid(Uid).

%% @doc 获取目标用户的设置信息，用于好友详情页展示
%% CurrentUid 为当前用户ID（保留供后续权限校验扩展），Uid 为目标好友ID
-spec get_friend_information(integer(), binary() | integer()) -> map().
get_friend_information(_CurrentUid, Uid) ->
    user_setting_ds:find_by_uid(Uid).

%% @doc 修改当前用户对指定好友的备注名
-spec change_remark(integer(), integer(), binary()) -> {ok, integer()} | {error, any()}.
change_remark(FromUid, ToUid, Remark) ->
    friend_ds:change_remark(FromUid, ToUid, Remark).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================
