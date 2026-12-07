-module(rtc_room_handler).

-moduledoc "RTC 房间 HTTP 入口（LiveKit SFU）。".
%%%
% RTC 房间 HTTP 入口（LiveKit SFU）
% RTC room HTTP entry (LiveKit SFU)
%
% 薄适配层：解析请求参数后转 rtc_room_logic。
%%%

-behaviour(cowboy_rest).

-include("error_code.hrl").

-export([init/2]).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0, false),
    State = maps:remove(action, State0),
    Req1 =
        case Action of
            join ->
                join(cowboy_req:method(Req0), Req0, State);
            false ->
                Req0
        end,
    {ok, Req1, State}.

%% ===================================================================
%% Internal
%% ===================================================================

%% @doc 加入 RTC 房间，返回 LiveKit 接入凭证
%% POST /api/v1/rtc/room/join  {kind, target_id, did?}
-spec join(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
join(<<"POST">>, Req0, State) ->
    PostVals = elib_req:post_params(Req0),
    Kind = maps:get(<<"kind">>, PostVals, <<>>),
    TargetId0 = maps:get(<<"target_id">>, PostVals, 0),
    Did = maps:get(<<"did">>, PostVals, <<"default">>),
    TargetId = ec_cnv:to_integer(TargetId0),
    case true of
        _ when TargetId =< 0 ->
            elib_response:error(Req0, "target_id 无效");
        _ ->
            case join_room(Req0, State, Did, Kind, TargetId) of
                {ok, Grant} ->
                    elib_response:success(Req0, Grant, "success.");
                {error, feature_disabled} ->
                    elib_response:error(
                        Req0,
                        imboy_error:error_msg(?ERR_FEATURE_DISABLED),
                        ?ERR_FEATURE_DISABLED
                    );
                {error, Code, AuthMsg} ->
                    elib_response:error_with_status(Req0, 401, AuthMsg, Code);
                {error, service_unavailable} ->
                    elib_response:error(Req0, <<"服务暂不可用，请稍后再试"/utf8>>, ?ERR_SERVICE_UNAVAILABLE);
                {error, Msg} ->
                    elib_response:error(Req0, Msg)
            end
    end;
join(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

join_room(_Req, #{rtc_journal_identity := Identity}, _BodyDid, <<"c2c">>, Peer) ->
    Timeout = application:get_env(imboy_journal, default_timeout, 5000),
    case webrtc_room_session:join(Identity, Peer, Timeout) of
        {error, unavailable} -> {error, service_unavailable};
        Result -> Result
    end;
join_room(Req, #{rtc_journal_identity := #{current_uid := Uid}}, _BodyDid, Kind, TargetId) ->
    %% The RTC-specific local identity never authorizes a PostgreSQL room.
    case auth_ds:verify_token(cowboy_req:header(<<"authorization">>, Req)) of
        {ok, Uid, AuthDid} -> rtc_room_logic:join(Uid, AuthDid, Kind, TargetId);
        {error, _, _} = Error -> Error
    end;
join_room(_Req, #{current_uid := Uid}, Did, Kind, TargetId) ->
    rtc_room_logic:join(Uid, Did, Kind, TargetId).
