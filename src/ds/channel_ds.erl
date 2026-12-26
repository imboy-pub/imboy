-module(channel_ds).
%%%
% channel_ds 是 channel domain service 缩写
% 频道领域服务层，提供缓存和复杂业务操作
%%%

-export([create_channel/3, create_channel_tx/4]).
-export([find_by_id_tx/3, archive_with_authz/2, restore_with_authz/2]).
-export([is_subscribed/2]).
-export([subscriber_uids/1]).
-export([stage_deleted_tx/2]).
-export([subscribe/2]).
-export([unsubscribe/2, lock_discussion_tx/2, revoke_discussion_tx/3, flush_subscription_cache/1]).
-export([remove_subscription/3]).
-export([publish_message/5]).
-export([publish_message/6]).
-export([list_by_ids_since/2, list_by_ids_since/3]).
%% G3 thin wrappers for channel_logic_*
-export([find_by_id/2]).
-export([find_ids_by_avatar/1]).
-export([find_by_id_with_price/1]).
-export([list_managed/1, list_managed/2, list_managed_keyset/4]).
%% T5（双体验 v2.5.2）：工作区频道列表（scope 分区）
-export([list_workspace_channels/2]).
-export([list_workspace_channels/3, workspace_channel_page/4, workspace_channel_page/5]).
-export([find_by_custom_id/1]).
-export([update/2]).
-export([delete/1]).
%% GZAPP-02/G4：频道归档/恢复（status 0↔1，workspace_guard 同事务）
-export([archive/1]).
-export([restore/1]).
-export([search/3]).
-export([list_discover/2]).
-export([list_subscribed/2, list_subscribed/3, list_subscribed_keyset/4]).
-export([increment_subscribers/3]).
-export([get_reaction_count/1]).
-export([has_viewed_message/2]).
-export([insert_message_view/4]).
-export([insert_reaction/5]).
-export([delete_reaction/4]).
-export([list_user_reactions/2]).
-export([get_daily_stats/2]).
-export([page/5]).

-include("cache.hrl").
-include("log.hrl").

-define(CHANNEL_CACHE_KEY(ChannelId), {channel, ChannelId}).
-define(CHANNEL_SUBS_KEY(ChannelId), {channel_subs, ChannelId}).

%% ===================================================================
%% API
%% ===================================================================

%% @doc 创建频道（事务）
%% @param Uid 创建者用户ID
%% @param Name 频道名称
%% @param Opts 其他选项（description, avatar, custom_id, tags, visibility, access_type, join_policy）
-spec create_channel(integer(), binary(), map()) -> {ok, integer()} | {error, any()}.
create_channel(Uid, Name, Opts) ->
    case elib_pg:with_tx(fun(Conn) -> create_channel_tx(Conn, Uid, Name, Opts) end) of
        {error, channel_creation_limit} ->
            {error, <<"已达频道创建上限"/utf8>>};
        {error, {Code, Msg}} when is_integer(Code) ->
            {error, {Code, Msg}};
        {error, Reason} ->
            {error, normalize_error(Reason)};
        Result ->
            Result
    end.

%% @doc 调用方持有事务；频道、创建者订阅及管理员身份与上层审计一起提交。
%% 本函数不负责成员资格或应用 Grant，授权必须由入口完成。
-spec create_channel_tx(epgsql:connection(), integer(), binary(), map()) -> {ok, integer()}.
create_channel_tx(Conn, Uid, Name, Opts) ->
    Now = elib_dt:now(),
    Data = add_optional_fields(
        #{
            name => Name,
            visibility => maps:get(visibility, Opts, 0),
            access_type => maps:get(access_type, Opts, 0),
            join_policy => maps:get(join_policy, Opts, 0),
            creator_uid => Uid,
            created_at => Now,
            updated_at => Now
        },
        Opts
    ),
    case maps:get(workspace_id, Data, undefined) of
        WsId when is_integer(WsId), WsId > 0 ->
            ok = workspace_guard:abort_on_error(
                workspace_guard:ensure_writable_tx(Conn, {workspace, WsId})
            );
        _ ->
            ok
    end,
    ensure_creation_quota_tx(Conn, Uid, maps:get(max_channels, Opts, 20)),
    case channel_repo:add(Conn, Data) of
        {ok, ChannelId} ->
            add_creator_tx(Conn, ChannelId, Uid, Now),
            {ok, ChannelId};
        {error, Reason} ->
            throw({abort_tx, Reason})
    end.

ensure_creation_quota_tx(Conn, Uid, Limit) when is_integer(Limit), Limit > 0 ->
    %% Negative user IDs separate this lock from the workspace owner's positive ID lock.
    case elib_pg:query(Conn, <<"SELECT pg_advisory_xact_lock(-$1::bigint)">>, [Uid]) of
        {ok, _} -> ok;
        {error, LockReason} -> throw({abort_tx, {channel_quota_lock_failed, LockReason}})
    end,
    case channel_repo:count_managed_tx(Conn, Uid) of
        {ok, N} when N < Limit -> ok;
        {ok, _} -> throw({abort_tx, channel_creation_limit});
        {error, Reason} -> throw({abort_tx, {channel_quota_count_failed, Reason}})
    end;
ensure_creation_quota_tx(_Conn, _Uid, _Limit) ->
    throw({abort_tx, invalid_channel_limit}).

add_creator_tx(Conn, ChannelId, Uid, Now) ->
    case channel_subscription_repo:upsert_active(Conn, ChannelId, Uid) of
        {ok, _} -> ok;
        {error, SubReason} -> throw({abort_tx, SubReason})
    end,
    case channel_repo:increment_subscribers(Conn, ChannelId, 1) of
        {ok, _} -> ok;
        {error, CountReason} -> throw({abort_tx, CountReason})
    end,
    case
        channel_admin_repo:add(Conn, #{
            channel_id => ChannelId, user_id => Uid, role => 3, created_at => Now
        })
    of
        {ok, _} -> ok;
        {error, AdminReason} -> throw({abort_tx, AdminReason})
    end.

%% @doc 添加可选字段
add_optional_fields(Data, Opts) ->
    %% T5（双体验 v2.5.2）：scope/workspace_id 仅在 workspace 创建路径由
    %% channel_logic:create_channel/5 注入 Opts；personal 路径不含这两个键，
    %% 落 DB 默认值 'personal'/NULL——既有行为零变化。
    Fields = [description, avatar, custom_id, tags, scope, workspace_id],
    lists:foldl(
        fun(Field, Acc) ->
            case maps:get(Field, Opts, undefined) of
                undefined -> Acc;
                % ponytail: [] → DB default '[]'::jsonb
                %   上限：仅在 INSERT 路径成立，依赖迁移 00000003 的
                %   `tags jsonb DEFAULT '[]'::jsonb NOT NULL`。
                %   升级触发：本函数被复用到 UPDATE 路径时（届时跳过字段 = 保持原值，
                %   而非清空），或该列 DEFAULT 被移除，必须显式写入 '[]'。
                [] when Field =:= tags -> Acc;
                Val when Field =:= tags -> Acc#{Field => jsone:encode(Val, [native_utf8])};
                Val -> Acc#{Field => Val}
            end
        end,
        Data,
        Fields
    ).

%% @doc 检查用户是否已订阅频道（委托到 channel_subscription_ds 统一路径）
-spec is_subscribed(integer(), integer()) -> boolean().
is_subscribed(ChannelId, Uid) ->
    channel_subscription_ds:is_subscribed(ChannelId, Uid).

%% @doc 获取频道订阅者用户ID列表（带缓存）
-spec subscriber_uids(integer()) -> [integer()].
subscriber_uids(ChannelId) ->
    CacheKey = ?CHANNEL_SUBS_KEY(ChannelId),
    Fun = fun() ->
        case channel_subscription_repo:list_by_channel(ChannelId) of
            {ok, Rows} when is_list(Rows) ->
                [maps:get(<<"user_id">>, R) || R <- Rows];
            _ ->
                imboy_cache:uncached([])
        end
    end,
    imboy_cache:memo(Fun, CacheKey, ?HOUR).

%% @doc 订阅频道（归档守卫、订阅关系与计数同一事务提交）
-spec subscribe(integer(), integer()) -> ok | {error, any()}.
subscribe(ChannelId, Uid) ->
    StartMs = elib_dt:millisecond(),
    % P0：所有调用方（含支付/邀请旁路）统一在事务内锁定 Workspace，
    % 避免 logic 层前置检查与订阅写入之间留下归档竞态窗口。
    Preflight = fun(Conn) -> workspace_guard:ensure_writable_tx(Conn, {channel, ChannelId}) end,
    Result = workspace_journal_lifecycle:change_channel(
        ChannelId, {subscribe, Uid}, {source_first, Preflight}, fun(Conn) ->
            Change =
                case channel_subscription_ds:activate_tx(Conn, ChannelId, Uid) of
                    {ok, true} ->
                        % 仅在真实状态变更时增加计数
                        case channel_repo:increment_subscribers(Conn, ChannelId, 1) of
                            {ok, _} -> changed;
                            {error, Reason} -> throw({abort_tx, Reason})
                        end;
                    {ok, false} ->
                        % 幂等订阅：原本已订阅
                        noop;
                    {error, Reason} ->
                        throw({abort_tx, Reason})
                end,
            ok = defer_subscription_cache(Conn, ChannelId),
            Change
        end
    ),
    case Result of
        changed ->
            % 清除订阅者缓存
            log_subscription_action(Uid, ChannelId, <<"subscribe">>, <<"changed">>, StartMs),
            ok;
        noop ->
            log_subscription_action(Uid, ChannelId, <<"subscribe">>, <<"noop">>, StartMs),
            ok;
        {error, {Code, _} = Coded} when is_integer(Code) ->
            %% 归档守卫（980）等稳定错误码原样透传，与 create_channel 同款，不 flatten
            log_subscription_action(Uid, ChannelId, <<"subscribe">>, <<"error">>, StartMs),
            {error, Coded};
        {error, workspace_journal_lifecycle_pending} ->
            {error, {503, <<"频道授权同步中，请稍后重试"/utf8>>}};
        {error, Reason} ->
            log_subscription_action(Uid, ChannelId, <<"subscribe">>, <<"error">>, StartMs),
            {error, normalize_error(Reason)}
    end.

%% @doc 取消订阅频道（归档守卫、订阅关系与计数同一事务提交）
-spec unsubscribe(integer(), integer()) -> ok | {error, any()}.
unsubscribe(ChannelId, Uid) ->
    StartMs = elib_dt:millisecond(),
    % 与 subscribe/2 保持同一归档线性化语义，不能让支付/邀请等调用方绕过。
    Validate = fun(Conn) ->
        workspace_guard:abort_on_error(
            workspace_guard:ensure_writable_tx(Conn, {channel, ChannelId})
        )
    end,
    Result = remove_subscription(ChannelId, Uid, Validate),
    case Result of
        changed ->
            % 清除缓存
            log_subscription_action(Uid, ChannelId, <<"unsubscribe">>, <<"changed">>, StartMs),
            ok;
        noop ->
            log_subscription_action(Uid, ChannelId, <<"unsubscribe">>, <<"noop">>, StartMs),
            ok;
        {error, {Code, _} = Coded} when is_integer(Code) ->
            %% 归档守卫（980）等稳定错误码原样透传，与 create_channel 同款，不 flatten
            log_subscription_action(Uid, ChannelId, <<"unsubscribe">>, <<"error">>, StartMs),
            {error, Coded};
        {error, channel_journal_departure_pending} ->
            {error, {503, <<"频道讨论群撤权正在同步，请稍后重试"/utf8>>}};
        {error, Reason} ->
            log_subscription_action(Uid, ChannelId, <<"unsubscribe">>, <<"error">>, StartMs),
            {error, normalize_error(Reason)}
    end.

remove_subscription(Channel, Uid, Validate) ->
    channel_journal_departure_logic:change(Channel, Uid, Validate, fun(Conn, Mode) ->
        case channel_subscription_ds:delete(Conn, Channel, Uid) of
            {ok, Affected} ->
                case Mode of
                    legacy -> ok = micro_community_access_ds:revoke_channel_tx(Conn, Channel, Uid);
                    preserve -> ok
                end,
                Change = decrement_subscription_count(Conn, Channel, Affected),
                ok = defer_subscription_cache(Conn, Channel),
                Change;
            {error, Reason} ->
                throw({abort_tx, Reason})
        end
    end).

decrement_subscription_count(_, _, 0) ->
    noop;
decrement_subscription_count(Conn, Channel, _) ->
    case channel_repo:increment_subscribers(Conn, Channel, -1) of
        {ok, _} -> changed;
        {error, Reason} -> throw({abort_tx, Reason})
    end.

%% @doc 发布频道消息
-spec publish_message(integer(), integer(), binary(), binary(), map()) ->
    {ok, integer()} | {error, any()}.
publish_message(ChannelId, AuthorId, Content, MsgType, Payload) ->
    case publish_message(ChannelId, AuthorId, Content, MsgType, Payload, <<>>) of
        {ok, MessageId, _Status} -> {ok, MessageId};
        Error -> Error
    end.

%% @doc 发布频道消息，支持客户端 request_id 幂等重试。
-spec publish_message(integer(), integer(), binary(), binary(), map(), binary()) ->
    {ok, integer(), inserted | duplicate} | {error, any()}.
publish_message(ChannelId, AuthorId, Content, MsgType, Payload, RequestId) ->
    % 获取作者信息
    User = user_repo:find_by_id(AuthorId, <<"nickname,avatar">>),
    AuthorName = maps:get(<<"nickname">>, User, <<>>),
    AuthorAvatar = maps:get(<<"avatar">>, User, <<>>),

    % 消息JSON编码
    PayloadJson =
        case jsone_encode:encode(Payload, [native_utf8]) of
            {ok, Json} -> Json;
            _ -> <<"{}">>
        end,

    Now = elib_dt:now(),

    %% T7 归档写守卫（R3 #6/#7）：发帖主链路事务化——守卫（channel→workspace
    %% 行锁）+ 消息插入 + 未读计数同一事务提交，消除"检查-写窗口"；
    %% 免 JWT 的 webhook incoming（#7）复用本函数，行级条件按
    %% channel.scope + workspace.status 判定（无用户上下文）；
    %% personal 频道由 resolver 直通，零行为变化。
    %%
    %% W08（§6.8 C4/D3）：发布单调序列同事务分配——发帖与序列分配、
    %% 计数/水位变更必须同事务。插入成功才消耗序号（幂等重放 duplicate
    %% 不写新行，可能留下序号空洞；序列只承诺单调不承诺连续）。
    %% 作者自己的新发布不计其未查看（沿既有通知口径）：同事务将其
    %% 激活订阅的 view_seq 推进到新序号（GREATEST，不倒退）。
    Keys = channel_attachment_keys(Payload),
    Tx = fun(Conn) ->
        Guard =
            case Keys of
                [] -> workspace_guard:ensure_writable_tx(Conn, {channel, ChannelId});
                _ -> workspace_guard:ensure_writable_tx_retryable(Conn, {channel, ChannelId})
            end,
        ok = workspace_guard:abort_on_error(Guard),
        ok = workspace_guard:abort_on_error(
            bind_channel_images_tx(Conn, ChannelId, AuthorId, Keys)
        ),
        case channel_message_repo:allocate_update_seq_tx(Conn, ChannelId) of
            {ok, UpdateSeq} ->
                Data = #{
                    channel_id => ChannelId,
                    author_id => AuthorId,
                    author_name => AuthorName,
                    author_avatar => AuthorAvatar,
                    content => Content,
                    msg_type => MsgType,
                    payload => PayloadJson,
                    update_seq => UpdateSeq,
                    created_at => Now
                },
                insert_publish_tx(Conn, RequestId, Data, UpdateSeq, AuthorId);
            {error, Reason} ->
                {error, normalize_error(Reason)}
        end
    end,
    Result =
        case Keys of
            [] -> elib_pg:with_tx(Tx);
            _ -> elib_pg:with_deadlock_retry_tx(Tx)
        end,
    case Result of
        {error, {after_commit_failed, {ok, MessageId, inserted} = Written, Failures}} ->
            ?WARN_LOG({channel_publication_notification_deferred, MessageId, Failures}),
            Written;
        Other ->
            Other
    end.

%% Local logical keys are locked in stable order before the message is inserted.
channel_attachment_keys(Payload) ->
    Images = maps:get(<<"images">>, Payload, []),
    ImageUris =
        case is_list(Images) of
            true -> [maps:get(<<"uri">>, Image, undefined) || Image <- Images, is_map(Image)];
            false -> []
        end,
    Thumb = maps:get(<<"thumb">>, Payload, #{}),
    ThumbUri =
        case is_map(Thumb) of
            true -> maps:get(<<"uri">>, Thumb, undefined);
            false -> undefined
        end,
    lists:usort([
        Uri
     || Uri <- [maps:get(<<"uri">>, Payload, undefined), ThumbUri | ImageUris],
        is_binary(Uri),
        Uri =/= <<>>,
        is_local_image_key(Uri)
    ]).

is_local_image_key(Key) ->
    case elib_oss:owner_of_key(Key) of
        {ok, _} -> true;
        {error, invalid_key} -> false
    end.

bind_channel_images_tx(_Conn, _ChannelId, _AuthorId, []) ->
    ok;
bind_channel_images_tx(Conn, ChannelId, AuthorId, Keys) ->
    ok = workspace_guard:abort_on_error(lock_channel_author_tx(Conn, ChannelId, AuthorId)),
    ok = workspace_guard:abort_on_error(
        attachment_repo:lock_upload_organization_tx(Conn, {channel, ChannelId}, AuthorId)
    ),
    case attachment_repo:authorize_upload_scope_tx_retryable(Conn, channel, ChannelId, AuthorId) of
        true -> ok;
        false -> throw({abort_tx, forbidden});
        {error, Reason} -> throw({abort_tx, Reason})
    end,
    lists:foreach(
        fun(Key) ->
            ok = workspace_guard:abort_on_error(attachment_repo:bind_reference_lock_tx(Conn, Key)),
            ok = workspace_guard:abort_on_error(attachment_repo:verify_direct_winner_tx(Conn, Key)),
            ok = workspace_guard:abort_on_error(channel_image_scope_tx(Conn, Key, ChannelId))
        end,
        Keys
    ),
    ok.

lock_channel_author_tx(Conn, ChannelId, AuthorId) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT creator_uid FROM channel WHERE id=$1 AND status=1 FOR UPDATE">>,
            [ChannelId]
        )
    of
        {ok, [#{<<"creator_uid">> := AuthorId}]} ->
            ok;
        {ok, [_]} ->
            case
                elib_pg:query(
                    Conn,
                    <<"SELECT role FROM channel_admin WHERE channel_id=$1 AND user_id=$2 FOR SHARE">>,
                    [ChannelId, AuthorId]
                )
            of
                {ok, [#{<<"role">> := Role}]} when Role > 0 -> ok;
                {ok, _} -> {error, forbidden};
                {error, _} = Error -> Error
            end;
        {ok, []} ->
            {error, channel_not_found};
        {error, _} = Error ->
            Error
    end.

channel_image_scope_tx(Conn, Key, ChannelId) ->
    case attachment_repo:find_by_path_for_update_tx(Conn, Key) of
        {ok, #{
            <<"status">> := 1,
            <<"lifecycle_state">> := <<"live">>,
            <<"scope">> := <<"public">>
        }} ->
            ok;
        {ok, #{
            <<"status">> := 1,
            <<"lifecycle_state">> := <<"live">>,
            <<"scope">> := <<"channel">>,
            <<"scope_ref">> := Ref
        }} ->
            case elib_cnv:safe_to_integer(Ref) =:= ChannelId of
                true -> ok;
                false -> {error, scope_mismatch}
            end;
        {ok, _} ->
            {error, scope_mismatch};
        {error, _} = Error ->
            Error
    end.

%% 事务内插入（legacy 与 request_id 幂等两分支），inserted 时同事务完成
%% 订阅者未读累加与作者查看边界推进。
insert_publish_tx(Conn, <<>>, Data, UpdateSeq, AuthorId) ->
    ChannelId = maps:get(channel_id, Data),
    case channel_message_repo:add(Conn, Data) of
        {ok, NewMessageId} ->
            ok = channel_message_repo:increment_all_unread_tx(Conn, ChannelId, AuthorId),
            ok = channel_message_repo:advance_author_view_tx(Conn, ChannelId, AuthorId, UpdateSeq),
            ok = channel_message_ds:stage_publish_notice(Conn, ChannelId, NewMessageId),
            {ok, NewMessageId, inserted};
        {error, Reason} ->
            {error, normalize_error(Reason)}
    end;
insert_publish_tx(Conn, RequestId, Data, UpdateSeq, AuthorId) ->
    ChannelId = maps:get(channel_id, Data),
    case channel_message_repo:add_with_request_id(Conn, Data, RequestId) of
        {ok, NewMessageId, inserted} ->
            ok = channel_message_repo:increment_all_unread_tx(Conn, ChannelId, AuthorId),
            ok = channel_message_repo:advance_author_view_tx(Conn, ChannelId, AuthorId, UpdateSeq),
            ok = channel_message_ds:stage_publish_notice(Conn, ChannelId, NewMessageId),
            {ok, NewMessageId, inserted};
        {ok, NewMessageId, duplicate} ->
            {ok, NewMessageId, duplicate};
        {error, Reason} ->
            {error, normalize_error(Reason)}
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

-spec log_subscription_action(integer(), integer(), binary(), binary(), integer()) -> ok.
log_subscription_action(Uid, ChannelId, Action, Result, StartMs) ->
    CostMs = erlang:max(0, elib_dt:millisecond() - StartMs),
    ?INFO_LOG([
        channel_subscription_action,
        {uid, Uid},
        {channel_id, ChannelId},
        {action, Action},
        {result, Result},
        {cost_ms, CostMs}
    ]),
    ok.

-spec normalize_error(term()) -> binary().
normalize_error(Reason) when is_binary(Reason) ->
    Reason;
normalize_error(Reason) ->
    elib_cnv:safe_to_binary(Reason).

%% G3: channel_logic_sync 不应直调 channel_repo
-spec list_by_ids_since(list(integer()), integer() | binary()) ->
    {ok, list(map())} | {error, any()}.
list_by_ids_since(ChannelIds, Since) -> channel_repo:list_by_ids_since(ChannelIds, Since).
list_by_ids_since(ChannelIds, Since, Uid) -> channel_repo:list_by_ids_since(ChannelIds, Since, Uid).

%% G3 thin wrappers: channel_logic_* 不应直调 channel_repo
-spec find_by_id(integer(), binary()) -> map() | {error, any()}.
find_by_id(ChannelId, Column) -> channel_repo:find_by_id(ChannelId, Column).

%% @doc 事务内按 id 读频道（R3-5：供授权判定在写事务内复用）。
-spec find_by_id_tx(any(), integer() | binary(), binary()) -> map() | {error, any()}.
find_by_id_tx(Conn, ChannelId, Column) ->
    channel_repo:find_by_id_tx(Conn, ChannelId, Column).

%% @doc 查找频道详情并包含 price/currency（付费频道展示用）
-spec find_by_id_with_price(integer() | binary()) -> map() | {error, any()}.
find_by_id_with_price(ChannelId) -> channel_repo:find_by_id_with_price(ChannelId).

-spec list_managed(integer()) -> {ok, list(map())} | {error, any()}.
list_managed(Uid) -> list_managed(Uid, <<>>).

%% W07.a（C2 我管理频道）：可选服务端 q（管理交集内 name ILIKE）。
-spec list_managed(integer(), binary()) -> {ok, list(map())} | {error, any()}.
list_managed(Uid, Q) -> channel_repo:list_managed(Uid, Q).

%% W07.b（C2 我管理频道 cursor 协议）：c.id DESC keyset，行含 cursor_id。
-spec list_managed_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
list_managed_keyset(Uid, BeforeId, Limit, Q) ->
    channel_repo:list_managed_keyset(Uid, BeforeId, Limit, Q).

%% T5（双体验 v2.5.2）：工作区频道列表（仅 scope='workspace'，personal 零影响）
-spec list_workspace_channels(integer(), integer()) -> {ok, list(map())} | {error, any()}.
list_workspace_channels(WorkspaceId, Limit) ->
    channel_repo:list_workspace_channels(WorkspaceId, Limit).

%% GZAPP-05：带归档可见性过滤（active 默认 / archived / all），治理面枚举入口。
-spec list_workspace_channels(integer(), integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
list_workspace_channels(WorkspaceId, Limit, Status) ->
    channel_repo:list_workspace_channels(WorkspaceId, Limit, Status).

workspace_channel_page(WsId, Cursor, Limit, Status) ->
    workspace_channel_page(WsId, Cursor, Limit, Status, <<>>).

%% W07.a（C2 工作区频道目录）：可选服务端 q（目录授权内 name ILIKE）。
workspace_channel_page(WsId, Cursor, Limit, Status, Q) ->
    channel_repo:workspace_channel_page(WsId, Cursor, Limit, Status, Q).

-spec find_by_custom_id(binary()) -> map() | {error, any()}.
find_by_custom_id(CustomId) -> channel_repo:find_by_custom_id(CustomId).

-spec find_ids_by_avatar(binary()) -> {ok, list(integer())} | {error, any()}.
find_ids_by_avatar(AvatarPath) -> channel_repo:find_ids_by_avatar(AvatarPath).

-spec update(integer(), map()) -> {ok, integer()} | {error, any()}.
update(ChannelId, Data) ->
    %% T7 归档写守卫（P0 收口）：频道设置更新与守卫同事务（原自动提交写）。
    change_channel_authority(ChannelId, {settings, Data}, fun(Conn) ->
        case maps:is_key(name, Data) orelse maps:is_key(<<"name">>, Data) of
            true -> ok = msg_journal_channel_cutover:prepare_publication_info_tx(Conn, ChannelId);
            false -> ok
        end,
        AccessTouched = maps:is_key(access_type, Data) orelse maps:is_key(<<"access_type">>, Data),
        case AccessTouched of
            true -> ok = msg_journal_channel_cutover:prepare_audience_change_tx(Conn, ChannelId);
            false -> ok
        end,
        case
            AccessTouched orelse maps:is_key(visibility, Data) orelse
                maps:is_key(<<"visibility">>, Data)
        of
            true -> ok = msg_journal_channel_cutover:prepare_status_change_tx(Conn, ChannelId);
            false -> ok
        end,
        channel_repo:update_tx(Conn, ChannelId, encode_update_fields(Data))
    end).

%% @doc update 路径对 jsonb 字段做与 create 路径一致的编码（对齐 add_optional_fields）。
%% channel 表仅 tags 为 jsonb 列；空列表编码为 <<"[]">>（清空标签），
%% 其余字段（name/description/avatar 等 text/varchar）原样透传。
-spec encode_update_fields(map()) -> map().
encode_update_fields(Data) ->
    maps:fold(
        fun
            (Key, Val, Acc) when (Key =:= tags orelse Key =:= <<"tags">>), is_list(Val) ->
                Acc#{Key => jsone:encode(Val, [native_utf8])};
            (Key, Val, Acc) ->
                Acc#{Key => Val}
        end,
        #{},
        Data
    ).

-spec delete(integer()) -> {ok, integer()} | {error, any()}.
delete(ChannelId) ->
    %% T7 归档写守卫（P0 收口）：频道软删与守卫同事务（原自动提交写）。
    Result = change_channel_authority(ChannelId, delete, fun(Conn) ->
        ok = msg_journal_channel_cutover:prepare_status_change_tx(Conn, ChannelId),
        ok = channel_admin_revision:prepare_channel_delete_tx(Conn, ChannelId),
        case channel_repo:delete_tx(Conn, ChannelId) of
            {ok, Count} = Ok when Count > 0 ->
                ok = stage_deleted_tx(Conn, ChannelId),
                %% W04.c（channel-group-ux v2.2 §6.4/J24.b）：同事务置位创建
                %% 回执删除标识——同键重放不泄露内容、不复活对象；receipt
                %% 保留已受理事实。无回执行时为合法 no-op。
                ok = mark_create_receipts_deleted(Conn, ChannelId),
                Ok;
            Error ->
                Error
        end
    end),
    case Result of
        {error, {after_commit_failed, Written, Failures}} ->
            ?WARN_LOG({channel_delete_delivery_deferred, ChannelId, Failures}),
            Written;
        Other ->
            Other
    end.

-spec stage_deleted_tx(pid(), pos_integer()) -> ok.
stage_deleted_tx(Conn, ChannelId) ->
    case channel_subscription_repo:list_by_channel_tx(Conn, ChannelId) of
        {ok, Rows} ->
            Uids = lists:usort([Uid || #{<<"user_id">> := Uid} <- Rows, is_integer(Uid), Uid > 0]),
            Key = <<"channel_deleted:", (integer_to_binary(ChannelId))/binary>>,
            case
                msg_s2c_ds:send_tx(
                    Conn, 0, Uids, <<"channel_deleted">>, #{<<"channel_id">> => ChannelId}, Key
                )
            of
                ok -> ok;
                {error, StageError} -> throw({abort_tx, StageError})
            end;
        {error, QueryError} ->
            throw({abort_tx, QueryError})
    end.

%% W04.c：删除事务内标记该频道的创建受理回执（resource_create_receipt）。
%% 失败即中止事务；mark_deleted_by_resource_tx 对无回执行的旧频道天然
%% 0 行更新，恒 ok。
-spec mark_create_receipts_deleted(pid(), integer()) -> ok.
mark_create_receipts_deleted(Conn, ChannelId) ->
    case
        resource_create_receipt_repo:mark_deleted_by_resource_tx(
            Conn, <<"create_channel">>, ChannelId
        )
    of
        ok ->
            ok;
        {error, Reason} ->
            ?ERROR_LOG([channel_delete_receipt_mark_failed, ChannelId, Reason]),
            throw({abort_tx, {receipt_mark_deleted_failed, ChannelId, Reason}})
    end.

%% @doc 归档频道（GZAPP-02/G4：status 1→0，复用既有列语义、无 DDL）；
%% 与 workspace_guard 同事务——ws 频道所属工作区已归档时稳定 980 拒绝。
-spec archive(integer()) -> {ok, non_neg_integer()} | {error, any()}.
archive(ChannelId) ->
    archive_with_authz(ChannelId, fun(_Conn) -> ok end).

%% @doc 归档 + **事务内授权判定**（R3-5）。Authz 在同一个写事务里、且在归档
%% UPDATE 之前执行，判定依据是本事务快照——撤权与归档无法交错，「先判定、
%% 后写入」的角色变更窗口关闭。
%% Authz 返回 ok 继续；{error, Msg}（Msg 为既有稳定拒绝文案，裸 binary，与
%% 原事务外判定同形）→ 以 abort_tx 回滚整个归档并以 {channel_authz_denied, Msg}
%% 上抛，由调用方映射回既有对外形状。
-spec archive_with_authz(integer(), fun((any()) -> ok | {error, binary()})) ->
    {ok, non_neg_integer()} | {error, term()}.
archive_with_authz(ChannelId, Authz) ->
    change_channel_authority(ChannelId, archive, fun(Conn) ->
        ok = abort_on_denied(Authz(Conn)),
        ok = msg_journal_channel_cutover:prepare_status_change_tx(Conn, ChannelId),
        channel_repo:archive_tx(Conn, ChannelId, elib_dt:now())
    end).

%% @doc 恢复 + 事务内授权判定（同 archive_with_authz/2）。
-spec restore_with_authz(integer(), fun((any()) -> ok | {error, binary()})) ->
    {ok, non_neg_integer()} | {error, term()}.
restore_with_authz(ChannelId, Authz) ->
    change_channel_authority(ChannelId, restore, fun(Conn) ->
        ok = abort_on_denied(Authz(Conn)),
        ok = msg_journal_channel_cutover:prepare_status_change_tx(Conn, ChannelId),
        channel_repo:restore_tx(Conn, ChannelId, elib_dt:now())
    end).

change_channel_authority(ChannelId, Key, Mutate) ->
    Preflight = fun(Conn) -> workspace_guard:ensure_writable_tx(Conn, {channel, ChannelId}) end,
    workspace_journal_lifecycle:change_channel(ChannelId, Key, {source_first, Preflight}, Mutate).

%% 授权失败 → abort_tx（回滚归档/恢复），并保留「被拒」与「DB 异常」的区别：
%% 前者是稳定业务拒绝，后者交给 with_tx 归一后由调用方的兜底臂处理。
-spec abort_on_denied(ok | {error, binary()}) -> ok.
abort_on_denied(ok) ->
    ok;
abort_on_denied({error, Msg}) when is_binary(Msg) ->
    throw({abort_tx, {channel_authz_denied, Msg}}).

%% @doc 恢复频道（GZAPP-02/G4：status 0→1；已删除（-1）不可恢复）；
%% 与 workspace_guard 同事务（同 archive）。
-spec restore(integer()) -> {ok, non_neg_integer()} | {error, any()}.
restore(ChannelId) ->
    restore_with_authz(ChannelId, fun(_Conn) -> ok end).

-spec search(binary(), integer(), binary()) -> {ok, list(map())} | {error, any()}.
search(Keyword, Limit, Column) -> channel_repo:search(Keyword, Limit, Column).

-spec list_discover(integer(), binary()) -> {ok, list(map())} | {error, any()}.
list_discover(Limit, Column) -> channel_repo:list_discover(Limit, Column).

-spec list_subscribed(integer(), binary()) -> {ok, list(map())} | {error, any()}.
list_subscribed(Uid, Column) -> list_subscribed(Uid, Column, <<>>).

%% W07.a（C2 已订阅频道）：可选服务端 q（订阅交集内 name ILIKE）。
-spec list_subscribed(integer(), binary(), binary()) ->
    {ok, list(map())} | {error, any()}.
list_subscribed(Uid, Column, Q) -> channel_repo:list_subscribed(Uid, Column, Q).

%% W07.b（C2 已订阅频道 cursor 协议）：s.id DESC keyset，行含 cursor_id。
-spec list_subscribed_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
list_subscribed_keyset(Uid, BeforeId, Limit, Q) ->
    channel_repo:list_subscribed_keyset(Uid, BeforeId, Limit, Q).

-spec increment_subscribers(epgsql:connection(), integer(), integer()) ->
    {ok, integer()} | {error, any()}.
increment_subscribers(Conn, ChannelId, Delta) ->
    channel_repo:increment_subscribers(Conn, ChannelId, Delta).

-spec get_reaction_count(integer()) -> {ok, integer()}.
get_reaction_count(ChannelId) -> channel_repo:get_reaction_count(ChannelId).

-spec has_viewed_message(integer(), integer()) -> boolean().
has_viewed_message(MessageId, UserId) -> channel_repo:has_viewed_message(MessageId, UserId).

-spec insert_message_view(integer(), integer(), integer(), binary()) ->
    {ok, integer()} | {error, term()}.
insert_message_view(ChannelId, MessageId, UserId, ViewedAt) ->
    %% T7 派生读写（R3 #12 同族）：浏览计数归档时跳过（读取不受影响），
    %% active/personal 正常落库；守卫与插入同事务。
    case
        workspace_guard:write_tx_or_skip({channel, ChannelId}, fun(Conn) ->
            channel_repo:insert_message_view_tx(Conn, ChannelId, MessageId, UserId, ViewedAt)
        end)
    of
        {written, Ret} -> Ret;
        skipped -> {ok, 0}
    end.

-spec insert_reaction(integer(), integer(), integer(), binary(), binary()) ->
    {ok, integer()} | {error, term()}.
insert_reaction(ChannelId, MessageId, UserId, ReactionType, CreatedAt) ->
    %% T7 归档写守卫（R3 #10 收口）：反应插入与守卫同事务（原自动提交写）。
    retry_reaction_write(fun() ->
        workspace_guard:write_tx({channel, ChannelId}, fun(Conn) ->
            channel_repo:insert_reaction_tx(
                Conn, ChannelId, MessageId, UserId, ReactionType, CreatedAt
            )
        end)
    end).

-spec delete_reaction(integer(), integer(), integer(), binary()) ->
    {ok, non_neg_integer()} | {error, any()}.
delete_reaction(ChannelId, MessageId, UserId, ReactionType) ->
    %% T7 归档写守卫（R3 #10 收口）：反应删除与守卫同事务（原自动提交写）。
    retry_reaction_write(fun() ->
        workspace_guard:write_tx({channel, ChannelId}, fun(Conn) ->
            channel_repo:delete_reaction_tx(Conn, ChannelId, MessageId, UserId, ReactionType)
        end)
    end).

%% 反应写有唯一键/DELETE 幂等保证；断连时仅重试一次，提交结果未知也不会重复计数。
retry_reaction_write(Write) ->
    case Write() of
        {error, dead_connection} -> Write();
        {error, no_connection} -> Write();
        Result -> Result
    end.

-spec list_user_reactions(integer(), [integer()]) -> {ok, [map()]} | {error, term()}.
list_user_reactions(UserId, MessageIds) ->
    channel_repo:list_user_reactions(UserId, MessageIds).

-spec get_daily_stats(integer(), integer()) -> {ok, list(map())} | {error, any()}.
get_daily_stats(ChannelId, Days) -> channel_repo:get_daily_stats(ChannelId, Days).

-spec page(binary(), map(), binary(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
page(Column, Where, Order, Page, Size) ->
    Tb = channel_repo:tablename(),
    elib_pg:page_with_total(Tb, Column, Where, Order, Page, Size).

lock_discussion_tx(Conn, Cid) -> micro_community_access_repo:lock_channel_tx(Conn, Cid).
revoke_discussion_tx(Conn, Cid, Uid) -> micro_community_access_ds:revoke_channel_tx(Conn, Cid, Uid).

-spec flush_subscription_cache(integer()) -> ok.
flush_subscription_cache(Cid) ->
    %% Entitlement reads recheck SQL. Cache failure must not turn a committed
    %% refund into a client-visible retry of the financial operation.
    try
        Subscribers = imboy_cache:invalidate(?CHANNEL_SUBS_KEY(Cid)),
        Channel = imboy_cache:invalidate(?CHANNEL_CACHE_KEY(Cid)),
        case {Subscribers, Channel} of
            {ok, ok} ->
                ok;
            _ ->
                ?WARN_LOG(refund_subscription_cache_sync_unavailable),
                ok
        end
    catch
        Class:_ ->
            ?ERROR_LOG({refund_subscription_cache_flush_failed, Class}),
            ok
    end.

%% 仅真实 COMMIT 后失效，连接归还后动作不得使用事务 Conn。
%% 缓存失效尽力而为：sync 不可用时 invalidate 返回 {error,_}，
%% 不得判为提交后失败（否则订阅写入成功却向调用方报错）。
defer_subscription_cache(Conn, Cid) ->
    elib_pg:after_commit(Conn, {channel_subscribers, Cid}, fun() ->
        _ = imboy_cache:invalidate(?CHANNEL_SUBS_KEY(Cid)),
        _ = imboy_cache:invalidate(?CHANNEL_CACHE_KEY(Cid)),
        ok
    end).
