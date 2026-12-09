-module(rtc_room_logic).

%%%
% RTC 房间业务逻辑（LiveKit SFU）
% RTC room business logic (LiveKit SFU)
%
% 职责：成员资格校验 + 房间命名 + 签发 LiveKit 接入 JWT。
% 媒体面完全由 LiveKit 承载，本模块不接触任何媒体数据。
%%%

-export([join/4, join_journal_call/4]).
-export([room_name/2]).

%% LiveKit 接入 token 有效期（秒）：房间入场券语义，短时有效
-define(TOKEN_TTL_SECONDS, 600).
-define(ANSWER_POLL_MS, 50).

%% ===================================================================
%% API
%% ===================================================================

%% @doc 加入 RTC 房间：校验资格并签发 LiveKit token
%% Join an RTC room: verify membership and issue a LiveKit access token
%% Kind: <<"group">> | <<"c2c">>
%% @returns {ok, #{ws_url, token, room_name}} | {error, binary() | feature_disabled | service_unavailable}
-spec join(integer(), binary(), binary(), integer()) ->
    {ok, map()} | {error, binary() | feature_disabled | service_unavailable}.
join(Uid, Did, <<"group">> = Kind, Gid) ->
    %% 群通话须单独编入并启用 rtc_group，同时受 RTC 总开关约束。
    %% 在成员查询与 token 签发前拒绝，避免仅隐藏客户端入口。
    case imboy_feature:enabled(rtc) andalso imboy_feature:enabled(rtc_group) of
        true ->
            case group_member_ds:is_member(Gid, Uid) of
                true ->
                    build_grant(Uid, Did, room_name(Kind, Gid), interactive_perms());
                false ->
                    {error, <<"不是群成员，无权加入群通话"/utf8>>}
            end;
        false ->
            {error, feature_disabled}
    end;
join(Uid, Did, <<"c2c">> = Kind, PeerUid) ->
    case imboy_feature:enabled(rtc) of
        true ->
            case authorize_pair(Uid, PeerUid) of
                ok -> build_grant(Uid, Did, room_name(Kind, {Uid, PeerUid}), interactive_perms());
                {error, _} = Error -> Error
            end;
        false ->
            {error, feature_disabled}
    end;
join(_Uid, _Did, _Kind, _TargetId) ->
    {error, <<"不支持的房间类型"/utf8>>}.

%% The session states and signed leases must come from authenticated server connections.
-spec join_journal_call(binary(), {map(), term()}, {map(), term()}, pos_integer()) ->
    {ok, map()} | {error, binary() | service_unavailable}.
join_journal_call(
    CallId,
    {#{current_uid := Uid, auth_did := Did} = State, Lease},
    {#{current_uid := Peer} = PeerState, PeerLease},
    Timeout
) when
    is_integer(Timeout), Timeout > 0
->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Purpose = {webrtc, Peer, CallId},
    PeerPurpose = {webrtc, Uid, CallId},
    try
        {Tenant, SenderExpiry, Sender} = verified_room_lease(Lease, State, Purpose),
        {Tenant, PeerExpiry, Recipient} = verified_room_lease(PeerLease, PeerState, PeerPurpose),
        #{call_key := CallKey} =
            Cursor = webrtc_journal_transition:cursor(Tenant, Uid, Peer, CallId),
        LeaseExpiry = min(SenderExpiry, PeerExpiry),
        AdmitDeadline = min(
            Deadline,
            erlang:monotonic_time(millisecond) +
                LeaseExpiry - erlang:system_time(millisecond)
        ),
        {ok, CallExpiry} = admit_call(Cursor, Sender, Recipient, AdmitDeadline),
        {ok, _} = msg_journal_auth_lease:verify(Lease, State, Purpose),
        {ok, _} = msg_journal_auth_lease:verify(PeerLease, PeerState, PeerPurpose),
        _ = remaining(AdmitDeadline),
        Expiry = min(LeaseExpiry, CallExpiry) div 1000,
        Room = <<"rtc_call_", CallKey/binary>>,
        build_grant(Uid, Did, Room, interactive_perms(), integer_to_binary(Uid), Expiry)
    catch
        _:_ -> {error, service_unavailable}
    end;
join_journal_call(_, _, _, _) ->
    {error, service_unavailable}.

verified_room_lease(Lease, State, Purpose) ->
    {ok, #{tenant := Tenant, expires_at_ms := Expiry} = Proof} =
        msg_journal_auth_lease:verify(Lease, State, Purpose),
    {Tenant, Expiry, Proof}.

%% Flutter starts the room request as soon as it sends ANSWER. Re-read this
%% call while the offer is ringing, using the request's original deadline.
admit_call(Cursor, Sender, Recipient, Deadline) ->
    case webrtc_journal_transition:restore_call(Cursor, remaining(Deadline)) of
        {ok, #{
            sequence := Head,
            call := #{phase := active, expires_at := Expiry},
            rtc_connections := Bindings
        }} ->
            true =
                active_connection(Sender, Bindings) andalso active_connection(Recipient, Bindings),
            case
                imboy_journal:check_rtc_delivery_leases(
                    Sender, Recipient, Head, remaining(Deadline)
                )
            of
                {ok, ok, _} ->
                    {ok, Expiry};
                {ok, {error, partition_sequence_mismatch}, _} ->
                    admit_call(Cursor, Sender, Recipient, Deadline);
                _ ->
                    {error, service_unavailable}
            end;
        {ok, #{call := #{phase := ringing, expires_at := Expiry}}} ->
            WaitUntil = min(
                Deadline,
                erlang:monotonic_time(millisecond) +
                    Expiry - erlang:system_time(millisecond)
            ),
            timer:sleep(min(?ANSWER_POLL_MS, remaining(WaitUntil))),
            admit_call(Cursor, Sender, Recipient, WaitUntil);
        _ ->
            {error, service_unavailable}
    end.

active_connection(#{actor := Actor} = Proof, Bindings) ->
    maps:get(Actor, Bindings, undefined) =:= imboy_journal:rtc_connection_key(Proof).

remaining(Deadline) ->
    Ms = Deadline - erlang:monotonic_time(millisecond),
    true = Ms > 0,
    Ms.

authorize_pair(Uid, Peer) ->
    case friend_ds:check_rtc_pair(Uid, Peer) of
        allowed -> ok;
        unavailable -> {error, service_unavailable};
        denied -> {error, <<"无权加入该通话"/utf8>>}
    end.

%% @doc 房间命名：c2c 用双方 uid 排序保证两端得到同一房间名
%% Room naming: c2c sorts both uids so both sides derive the same room
-spec room_name(binary(), integer() | {integer(), integer()}) -> binary().
room_name(<<"group">>, Gid) ->
    <<"rtc_group_", (integer_to_binary(Gid))/binary>>;
room_name(<<"c2c">>, {Uid1, Uid2}) ->
    [Lo, Hi] = lists:sort([Uid1, Uid2]),
    <<"rtc_c2c_", (integer_to_binary(Lo))/binary, "_", (integer_to_binary(Hi))/binary>>.

%% ===================================================================
%% Internal
%% ===================================================================

%% @doc 互动通话权限：可发布音视频与数据（群通话/1:1 双方均需互发流）
%% 安全：权限显式参数化，未来若复用到"频道直播/大会观众"等只订阅场景，
%%       须显式传只订阅权限，避免继承此处的可发布默认值。
-spec interactive_perms() -> map().
interactive_perms() ->
    #{can_publish => true, can_subscribe => true, can_publish_data => true}.

%% @doc 组装返回体：签发 LiveKit JWT（HS256，claims 结构见 LiveKit 认证文档）
%% LiveKit 配置缺失/不完整时返回受控业务错误（handler 层转 4xx 响应），
%% 不让 badmatch 崩成 500。
-spec build_grant(integer(), binary(), binary(), map()) ->
    {ok, map()} | {error, binary() | service_unavailable}.
build_grant(Uid, Did, RoomName, Perms) ->
    Now = erlang:system_time(second),
    build_grant(Uid, Did, RoomName, Perms, display_name(Uid), Now + ?TOKEN_TTL_SECONDS).

build_grant(Uid, Did, RoomName, Perms, Name, ExpiresAt) ->
    Now = erlang:system_time(second),
    Expiry = min(ExpiresAt, Now + ?TOKEN_TTL_SECONDS),
    case {Expiry > Now, livekit_config()} of
        {true, {ok, WsUrl, ApiKey, ApiSecret}} ->
            %% identity 带设备后缀，避免同账号多设备入同房被互踢
            Identity = <<(integer_to_binary(Uid))/binary, "_", Did/binary>>,
            %% claims 用 binary key（jose JSON 层原生形态，见 imboy_jwt）
            Claims = #{
                <<"iss">> => ApiKey,
                <<"sub">> => Identity,
                %% name claim：参与者的展示名。LiveKit 客户端的 Participant.name
                %% 直接取此值；不签发时客户端只能回退显示 identity（形如
                %% “1024_abc123”的技术标识）。查不到昵称时回退 uid。
                <<"name">> => Name,
                <<"nbf">> => Now - 10,
                <<"exp">> => Expiry,
                <<"video">> => #{
                    <<"room">> => RoomName,
                    <<"roomJoin">> => true,
                    <<"canPublish">> => maps:get(can_publish, Perms, false),
                    <<"canSubscribe">> => maps:get(can_subscribe, Perms, true),
                    <<"canPublishData">> => maps:get(can_publish_data, Perms, false)
                }
            },
            Token = imboy_jwt:sign(Claims, ApiSecret),
            {ok, #{
                <<"ws_url">> => WsUrl,
                <<"token">> => Token,
                <<"room_name">> => RoomName
            }};
        {false, _} ->
            {error, service_unavailable};
        {true, {error, Reason}} ->
            {error, Reason}
    end.

%% @doc 读取并校验 LiveKit 配置：ws_url / api_key / api_secret 三键齐全且非空
%% 缺任一键（或整个 {livekit, _} 段未配置）→ 受控错误，不崩调用方。
-spec livekit_config() -> {ok, binary(), binary(), binary()} | {error, binary()}.
livekit_config() ->
    Cfg = config_ds:env(livekit, #{}),
    case Cfg of
        #{
            ws_url := WsUrl,
            api_key := ApiKey,
            api_secret := ApiSecret
        } when
            is_binary(WsUrl),
            WsUrl =/= <<>>,
            is_binary(ApiKey),
            ApiKey =/= <<>>,
            is_binary(ApiSecret),
            ApiSecret =/= <<>>
        ->
            {ok, WsUrl, ApiKey, ApiSecret};
        _ ->
            {error, <<"livekit_not_configured">>}
    end.

%% @doc 参与者展示名：优先用户昵称，异常/缺失时回退 uid 字符串
-spec display_name(integer()) -> binary().
display_name(Uid) ->
    try user_ds:find_by_id(Uid, <<"nickname">>) of
        #{<<"nickname">> := Nickname} when is_binary(Nickname), Nickname =/= <<>> ->
            Nickname;
        _ ->
            integer_to_binary(Uid)
    catch
        _:_ ->
            integer_to_binary(Uid)
    end.
