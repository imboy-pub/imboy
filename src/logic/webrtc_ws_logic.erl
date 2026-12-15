-module(webrtc_ws_logic).
-moduledoc "webrtc_ws 业务逻辑模块 / business logic module。".
%%%
% webrtc_ws 业务逻辑模块
% webrtc_ws business logic module
%%%

%% @doc WebRTC 事件处理
%% 处理 WebRTC 相关的 WebSocket 消息，检查好友关系和黑名单
%% @param CurrentUid 当前用户ID
%% @param ToUid 目标用户ID
%% @param MsgId 消息ID
%% @param Msg 消息内容（JSON 格式）
%% @returns ok | {reply, map()}
-export([
    event/4,
    journal_event/4,
    journal_enabled/1,
    prepare_offer/3,
    offer_prepared/4,
    install_call_lease/3
]).
-export_type([offer_result/0]).
-define(MAX_CALL_LEASES, 32).

-include_lib("eunit/include/eunit.hrl").
-include("chat.hrl").
-include("common.hrl").
-include_lib("kernel/include/logger.hrl").

%% ===================================================================
%% API
%% ===================================================================

% for webrtc
-spec event(integer(), integer(), binary(), binary()) -> ok | {reply, map()}.
%% ⚠️ 错误回执必须返回 map（不预编码）：websocket_handler 的 JSON 路径
%% 会对返回值再做一次 jsone:encode（binary 会被二次编码成 JSON 字符串
%% 标量，客户端 jsonDecode 后无法当对象解析）；protobuf 路径 reply_frame/2
%% 只有 is_map 子句，binary 触发 function_clause 被 catch 吞成 invalid_protobuf。
%% 两条协议路径都在调用方统一编码。
event(CurrentUid, ToUid, MsgId, Msg) when
    is_integer(CurrentUid),
    CurrentUid > 0,
    is_integer(ToUid),
    ToUid > 0,
    is_binary(MsgId),
    is_binary(Msg)
->
    case friend_ds:check_directional_relationship_result(ToUid, CurrentUid) of
        {true, false} ->
            case is_webrtc_offer(Msg) andalso imboy_syn:list_by_uid(ToUid) =:= [] of
                true ->
                    %% 对端无任何在线设备：offer 若照常 send_next 会因无在线
                    %% 订阅者被静默丢弃，主叫只能空等 60s 超时并误显示
                    %% “对方无应答”。直接回 S2C peer_offline 让主叫快速失败。
                    MsgMap = message_ds:assemble_s2c(MsgId, <<"peer_offline">>, ToUid),
                    {reply, MsgMap};
                false ->
                    do_send_next(ToUid, MsgId, Msg),
                    %% D2=B（W7_DECISIONS_20261110.md 属主拍板）：同账号多设备
                    %% 「多设备同响、先接先赢」。answer 到达即本设备已接听——向
                    %% 被叫(CurrentUid)的其他在线设备投递合成 WEBRTC_BYE（同
                    %% msgId、from=主叫），客户端既有终态收敛逻辑
                    %% （message_webrtc.dart BUSY/BYE 分支）会关闭来电页并停止
                    %% 响铃，无双房间、无误踢。仅后端改动：复用现有信令类型，
                    %% 零前端改动。
                    case is_webrtc_answer(Msg) of
                        true -> notify_answered_elsewhere(CurrentUid, ToUid, MsgId);
                        false -> ok
                    end
            end;
        {_, true} ->
            MsgMap = message_ds:assemble_s2c(MsgId, <<"in_denylist">>, ToUid),
            {reply, MsgMap};
        {false, false} ->
            {reply, message_ds:assemble_s2c(MsgId, <<"not_a_friend">>, ToUid)};
        unavailable ->
            {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, ToUid)}
    end.

%% Existing prepared calls continue to use their signed lease when PG is unavailable.
-spec journal_enabled(map()) -> boolean().
journal_enabled(State) ->
    not maps:get(journal_restricted, State, false).

-spec journal_event(binary(), binary(), map(), map()) ->
    ok | {reply, map()} | {journal_rtc_state, map()}.
journal_event(Id, Type, Data, State) ->
    Peer = ec_cnv:to_integer(maps:get(<<"to">>, Data, 0)),
    Key = {Peer, Id},
    Pending = maps:get(journal_rtc_pending, State, #{}),
    case maps:find(Key, Pending) of
        {ok, #{timer := Timer}} when Type =:= <<"webrtc_bye">> ->
            _ = erlang:cancel_timer(Timer),
            Leases = maps:get(journal_rtc_leases, State),
            journal_ack(Id),
            {journal_rtc_state, State#{
                journal_rtc_pending := maps:remove(Key, Pending),
                journal_rtc_leases := maps:remove(Key, Leases)
            }};
        {ok, #{data := Data}} when Type =:= <<"webrtc_offer">> ->
            ok;
        {ok, _} ->
            unavailable(Id);
        error ->
            journal_event_ready(Key, Type, Data, State)
    end.

journal_event_ready({Peer, Id} = Key, <<"webrtc_offer">>, Data, State) ->
    case offer_submitted(Key, State) of
        true ->
            submit_prepared(Key, Data, State);
        false ->
            case journal_enabled(State) of
                true ->
                    self() ! {journal_rtc_prepare_offer, Id, Data},
                    ok;
                false ->
                    confirm_recovered_offer(Id, Peer, Data, State)
            end
    end;
journal_event_ready(Key, _, Data, State) ->
    submit_prepared(Key, Data, State).

confirm_recovered_offer(Id, Peer, Data, State) ->
    case msg_journal_c2c_lease_cache:recover_rtc(State, Peer, Id) of
        {ok, Lease} ->
            case
                webrtc_journal_transition:confirm_recovered_offer(
                    Lease, State, Peer, Data, journal_timeout()
                )
            of
                ok -> journal_ack(Id);
                {error, _} -> unavailable(Id)
            end;
        {error, _} ->
            unavailable(Id)
    end.

offer_submitted(Key, State) ->
    maps:is_key(Key, maps:get(journal_rtc_offers, State, #{})) andalso
        maps:is_key(Key, maps:get(journal_rtc_leases, State, #{})).

submit_prepared({Peer, Id} = Key, Data, State) ->
    case maps:find(Key, maps:get(journal_rtc_leases, State, #{})) of
        {ok, Lease} ->
            submit_signal(Id, Peer, Data, State, Lease, imboy_syn:list_by_uid(Peer));
        error ->
            case msg_journal_c2c_lease_cache:recover_rtc(State, Peer, Id) of
                {ok, Lease} ->
                    submit_signal(Id, Peer, Data, State, Lease, imboy_syn:list_by_uid(Peer));
                {error, _} ->
                    unavailable(Id)
            end
    end.

-type offer_result() :: {ok, map()} | {reply, map(), map()}.

-spec prepare_offer(binary(), map(), map()) -> offer_result().
prepare_offer(Id, Data, #{current_uid := Uid} = State) ->
    Peer = ec_cnv:to_integer(maps:get(<<"to">>, Data, 0)),
    Key = {Peer, Id},
    Pending = maps:get(journal_rtc_pending, State, #{}),
    case maps:is_key(Key, Pending) of
        true ->
            {ok, State};
        false ->
            case offer_submitted(Key, State) of
                true -> with_state(submit_prepared(Key, Data, State), State);
                false -> start_offer(Uid, Key, Data, State, Pending)
            end
    end.

start_offer(Uid, {Peer, Id} = Key, Data, State, Pending) ->
    Members = imboy_syn:list_by_uid(Peer),
    case {Members, webrtc_signal:normalize(Uid, Peer, Data, erlang:system_time(millisecond))} of
        {[], {ok, #{action := offer}}} ->
            {reply, message_ds:assemble_s2c(Id, <<"peer_offline">>, Peer), State};
        {_, {ok, #{action := offer}}} when map_size(Pending) < ?MAX_CALL_LEASES ->
            case install_call_lease(Peer, Id, State) of
                {ok, Next} ->
                    Ref = make_ref(),
                    Timer = erlang:send_after(
                        journal_timeout(), self(), {journal_rtc_prepared, Key, Ref, timeout}
                    ),
                    Waiting = maps:from_list(Members),
                    Install = {journal_rtc_install, Uid, Id, self(), Key, Ref},
                    lists:foreach(fun(Pid) -> Pid ! Install end, maps:keys(Waiting)),
                    Entry = #{
                        ref => Ref, timer => Timer, data => Data, waiting => Waiting, ready => []
                    },
                    {ok, Next#{journal_rtc_pending => Pending#{Key => Entry}}};
                {error, _} ->
                    with_state(unavailable(Id), State)
            end;
        _ ->
            with_state(unavailable(Id), State)
    end.

%% Collect readiness without blocking either Cowboy process on the other.
-spec offer_prepared({pos_integer(), binary()}, reference(), timeout | {pid(), boolean()}, map()) ->
    offer_result().
offer_prepared(Key, Ref, Result, State) ->
    Pending = maps:get(journal_rtc_pending, State, #{}),
    case maps:find(Key, Pending) of
        {ok, #{ref := Ref} = Entry} ->
            case track_preparation(Result, Entry) of
                {wait, Updated} ->
                    {ok, State#{journal_rtc_pending := Pending#{Key := Updated}}};
                {finish, Ready} ->
                    _ = erlang:cancel_timer(maps:get(timer, Entry)),
                    Next = State#{journal_rtc_pending := maps:remove(Key, Pending)},
                    finish_offer(Key, maps:get(data, Entry), Ready, Next)
            end;
        _ ->
            {ok, State}
    end.

track_preparation(timeout, #{ready := Ready}) ->
    {finish, Ready};
track_preparation({Pid, Installed}, #{waiting := Waiting, ready := Ready} = Entry) ->
    case maps:take(Pid, Waiting) of
        {Member, Left} ->
            InstalledMembers =
                case Installed of
                    true -> [{Pid, Member} | Ready];
                    false -> Ready
                end,
            case map_size(Left) of
                0 -> {finish, InstalledMembers};
                _ -> {wait, Entry#{waiting := Left, ready := InstalledMembers}}
            end;
        error ->
            {wait, Entry}
    end.

finish_offer({_Peer, Id} = Key, _Data, [], #{journal_rtc_leases := Leases} = State) ->
    with_state(unavailable(Id), State#{journal_rtc_leases := maps:remove(Key, Leases)});
finish_offer({Peer, Id} = Key, Data, Ready, #{journal_rtc_leases := Leases} = State) ->
    case maps:find(Key, Leases) of
        {ok, Lease} ->
            case submit_signal(Id, Peer, Data, State, Lease, Ready) of
                ok ->
                    Offers = maps:get(journal_rtc_offers, State, #{}),
                    {ok, State#{journal_rtc_offers => Offers#{Key => true}}};
                {reply, _} = Error ->
                    with_state(Error, State)
            end;
        error ->
            with_state(unavailable(Id), State)
    end.

with_state(ok, State) -> {ok, State};
with_state({reply, Msg}, State) -> {reply, Msg, State}.

-spec install_call_lease(pos_integer(), binary(), map()) -> {ok, map()} | {error, unavailable}.
install_call_lease(Peer, Id, State) ->
    Existing = maps:get(journal_rtc_leases, State, #{}),
    Valid = maps:filter(
        fun({Other, Call}, Lease) ->
            case msg_journal_auth_lease:verify(Lease, State, {webrtc, Other, Call}) of
                {ok, _} -> true;
                _ -> false
            end
        end,
        Existing
    ),
    Key = {Peer, Id},
    Offers = maps:with(maps:keys(Valid), maps:get(journal_rtc_offers, State, #{})),
    Next = State#{journal_rtc_leases => Valid, journal_rtc_offers => Offers},
    case maps:is_key(Key, Valid) of
        true ->
            {ok, Next};
        false ->
            case journal_enabled(State) andalso map_size(Valid) < ?MAX_CALL_LEASES of
                true ->
                    TTL = application:get_env(imboy, journal_lease_ttl_seconds, 2040),
                    case
                        msg_journal_auth_lease:issue(
                            State, {webrtc, Peer, Id}, TTL, journal_timeout()
                        )
                    of
                        {ok, Lease} ->
                            ok = msg_journal_c2c_lease_cache:remember_rtc(
                                State, Peer, Id, Lease, TTL
                            ),
                            {ok, Next#{journal_rtc_leases := Valid#{Key => Lease}}};
                        _ ->
                            {error, unavailable}
                    end;
                false ->
                    {error, unavailable}
            end
    end.

submit_signal(Id, Peer, Data, State, Lease, Members) ->
    Frame = maps:with([<<"id">>, <<"type">>, <<"ts">>, <<"created_at">>, <<"payload">>], Data),
    case webrtc_journal_transition:submit(Lease, State, Peer, Frame, journal_timeout()) of
        {ok, EventId, _, Proof} ->
            offer_delivery(Members, EventId, Frame, Proof),
            notify_journal_siblings(EventId, Frame, Proof),
            journal_ack(Id);
        {duplicate, EventId, Proof} ->
            offer_delivery(Members, EventId, Frame, Proof),
            notify_journal_siblings(EventId, Frame, Proof),
            journal_ack(Id);
        {error, _} ->
            unavailable(Id)
    end.

%% The original payload is still on the retry frame. Each receiving connection
%% deduplicates the committed event after checking its current call authorization.
offer_delivery(Members, EventId, Frame, Proof) ->
    lists:foreach(
        fun({Pid, _}) -> Pid ! {journal_rtc_delivery, EventId, Frame, Proof} end, Members
    ).

notify_journal_siblings(
    EventId, #{<<"type">> := Type} = Frame, #{actor := Callee, device := Winner} = Proof
) ->
    case cowboy_bstr:to_lower(Type) of
        <<"webrtc_answer">> ->
            lists:foreach(
                fun
                    ({Pid, {_DeviceType, Did}}) when Did =/= Winner ->
                        Pid ! {journal_rtc_answered_elsewhere, EventId, Frame, Proof};
                    (_) ->
                        ok
                end,
                imboy_syn:list_by_uid(Callee)
            );
        _ ->
            ok
    end.

journal_timeout() ->
    application:get_env(imboy_journal, default_timeout, 5000).

unavailable(Id) ->
    {reply, message_ds:assemble_s2c(Id, <<"service_unavailable">>, <<>>)}.

journal_ack(Id) ->
    Ack = #{
        <<"id">> => Id,
        <<"type">> => <<"WEBRTC_SERVER_ACK">>,
        <<"in_reply_to">> => Id,
        <<"server_ts">> => elib_dt:millisecond()
    },
    self() ! {journal_rtc_ack, jsone:encode(Ack, [native_utf8])},
    ok.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 好友/黑名单校验通过后的常规转发 + SERVER_ACK 回执
do_send_next(ToUid, MsgId, Msg) ->
    %% MsLi: 消息状态列表，[0] 表示未读
    MsLi = [0],
    message_ds:send_next(ToUid, MsgId, Msg, MsLi),
    %% 回执 WEBRTC_SERVER_ACK：发送方确知服务端已收，
    %% 否则客户端机制A（_pendingMessages）对每条 webrtc 信令必报确认超时。
    %% 必须走 JSON 预编码投递路径（websocket_info 的 binary 分支，
    %% v2 连接包 MSG_S2C 帧且 payload 恒为 JSON）；不能 {reply, Map}——
    %% 该路径对 protobuf 客户端走枚举编码，MsgDirection 无 WEBRTC_SERVER_ACK 会丢 type。
    Ack = #{
        <<"id">> => MsgId,
        <<"type">> => <<"WEBRTC_SERVER_ACK">>,
        <<"in_reply_to">> => MsgId,
        <<"server_ts">> => elib_dt:millisecond()
    },
    self() ! {reply, jsone:encode(Ack, [native_utf8])},
    ok.

%% @doc 判断信令是否为呼叫邀请（offer）。
%% webrtc_* 信令是整包透传 JSON，此处只做类型识别，不改写内容。
is_webrtc_offer(Msg) when is_binary(Msg) ->
    try jsone:decode(Msg) of
        #{<<"type">> := Type} when is_binary(Type) ->
            cowboy_bstr:to_lower(Type) =:= <<"webrtc_offer">>;
        _ ->
            false
    catch
        _:_ ->
            false
    end.

%% @doc 判断信令是否为接听应答（answer）。
is_webrtc_answer(Msg) when is_binary(Msg) ->
    try jsone:decode(Msg) of
        #{<<"type">> := Type} when is_binary(Type) ->
            cowboy_bstr:to_lower(Type) =:= <<"webrtc_answer">>;
        _ ->
            false
    catch
        _:_ ->
            false
    end.

%% @doc 一台设备接听后，通知被叫同账号的其他设备停止响铃（D2=B 先接先赢）。
%% 合成 WEBRTC_BYE（from=主叫 ToUid、同 msgId）复用客户端既有终态收敛逻辑；
%% DID 黑名单排除接听设备自身，避免误杀本机进行中的通话。
%% 本机不在注册表（竞态/刚下线）时跳过：宁可不收敛，不误伤。
notify_answered_elsewhere(CurrentUid, ToUid, MsgId) ->
    Members = imboy_syn:list_by_uid(CurrentUid),
    case lists:keyfind(self(), 1, Members) of
        {_Pid, {_DType, MyDID}} ->
            Bye = #{
                <<"id">> => MsgId,
                <<"type">> => <<"WEBRTC_BYE">>,
                <<"from">> => ToUid,
                <<"to">> => CurrentUid,
                <<"payload">> => #{<<"reason">> => <<"answered_elsewhere">>},
                <<"server_ts">> => elib_dt:millisecond()
            },
            message_ds:send_next(
                CurrentUid, MsgId, jsone:encode(Bye, [native_utf8]), [0], [MyDID], false
            );
        false ->
            ok
    end.

%% ===================================================================
%% EUnit tests.
%% ===================================================================
