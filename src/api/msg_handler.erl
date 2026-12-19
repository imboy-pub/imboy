-module(msg_handler).

-behaviour(cowboy_rest).

-dialyzer([
    {nowarn_function, offline/2},
    {nowarn_function, offline_ack/2},
    {nowarn_function, forward/2},
    {nowarn_function, reaction_add/2},
    {nowarn_function, reaction_remove/2},
    {nowarn_function, reaction_list/2}
]).

-export([
    init/2,
    offline/2,
    offline_ack/2,
    read_stats/2,
    history/2,
    history_backfill/2,
    message_result/2,
    pin/2,
    forward/2,
    reaction_add/2,
    reaction_remove/2,
    reaction_list/2
]).

-include("log.hrl").
-include("error_code.hrl").
-include("chat.hrl").

%% ===================================================================
%% API
%% ===================================================================

%% @doc 初始化消息处理器
%% 根据请求中的 action 参数调用相应的处理函数
%%
%% @param Req0 Cowboy请求对象
%% @param State0 状态映射，包含 action 和 current_uid 等信息
%% @return {ok, Req1, State} 处理后的请求对象和状态
%% @end
-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    % ?DEBUG_LOG(State0),
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Req1 = dispatch_rest_action(Action, Req0, State),
    {ok, Req1, State}.

%% @private ARCH-01：REST action 路由属 handler 职责，此前误放在
%% messaging_logic:handle_rest_action/3，现收归本模块。
-spec dispatch_rest_action(atom() | false, cowboy_req:req(), map()) -> cowboy_req:req().
dispatch_rest_action(Action, Req, #{surface := web_human} = State) when
    Action =:= offline; Action =:= offline_ack
->
    case Action of
        offline -> offline(Req, State#{action => offline});
        offline_ack -> offline_ack(Req, State#{action => offline_ack})
    end;
dispatch_rest_action(offline, Req0, State) ->
    offline(Req0, State);
dispatch_rest_action(offline_ack, Req0, State) ->
    offline_ack(Req0, State);
dispatch_rest_action(read_stats, Req0, State) ->
    read_stats(Req0, State);
dispatch_rest_action(pin, Req0, State) ->
    pin(Req0, State);
dispatch_rest_action(forward, Req0, State) ->
    forward(Req0, State);
dispatch_rest_action(reaction_add, Req0, State) ->
    reaction_add(Req0, State);
dispatch_rest_action(reaction_remove, Req0, State) ->
    reaction_remove(Req0, State);
dispatch_rest_action(reaction_list, Req0, State) ->
    reaction_list(Req0, State);
dispatch_rest_action(history, Req0, State) ->
    history(Req0, State);
dispatch_rest_action(history_backfill, Req0, State) ->
    case proplists:get_all_values(<<"action">>, cowboy_req:parse_qs(Req0)) of
        [<<"history_actions">>] ->
            history_actions(Req0, State);
        Actions ->
            case lists:member(<<"history_actions">>, Actions) of
                true ->
                    elib_response:error_with_status(
                        Req0, 400, <<"Invalid action">>, ?ERR_BAD_REQUEST
                    );
                false ->
                    history_backfill(Req0, State)
            end
    end;
dispatch_rest_action(message_result, Req0, State) ->
    message_result(Req0, State);
dispatch_rest_action(false, Req0, _State) ->
    Req0.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 处理离线消息请求
%% 获取用户的离线消息，包括C2C、C2G和S2C类型的消息
%%
%% @param Req0 Cowboy请求对象，包含分页参数
%% @param State 状态映射，包含 current_uid
%% @return 返回包含各种类型离线消息的响应
%% @end
-spec offline(cowboy_req:req(), map()) -> cowboy_req:req().
offline(Req, #{surface := web_human, journal_restricted := true, current_uid := Uid} = Auth) ->
    Query = cowboy_req:parse_qs(Req),
    case pull_device(proplists:get_value(<<"did">>, Query), Auth) of
        {ok, Did} ->
            web_journal_offline(Req, Auth, Query, Uid, Did);
        error ->
            elib_response:error_with_status(
                Req, 400, <<"Invalid message device">>, ?ERR_BAD_REQUEST
            )
    end;
offline(Req0, #{journal_http_auth := #{auth_did := Bound} = Auth} = State) ->
    case proplists:get_value(<<"did">>, cowboy_req:parse_qs(Req0), Bound) of
        Bound ->
            journal_offline(Req0, State, Auth, Bound);
        _ ->
            elib_response:error_with_status(
                Req0, 400, <<"Invalid message device">>, ?ERR_BAD_REQUEST
            )
    end;
offline(Req0, #{current_uid := _} = State) ->
    ClientDid = proplists:get_value(<<"did">>, cowboy_req:parse_qs(Req0), undefined),
    case pull_device(ClientDid, State) of
        {ok, Did} ->
            offline_for_device(Req0, State, Did);
        error ->
            elib_response:error_with_status(
                Req0, 400, <<"Invalid message device">>, ?ERR_BAD_REQUEST
            )
    end;
offline(Req0, _State) ->
    elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED).

web_journal_offline(Req, Auth, Query, Uid, Did) ->
    {ok, RequestedLimit} = elib_param:int(limit, Req, 1000),
    Limit = max(1, min(RequestedLimit, 1000)),
    Cursor = proplists:get_value(<<"c2c_cursor">>, Query),
    case msg_journal_c2c_offline:page(Auth, Cursor, Limit) of
        {ok, Page} ->
            Pages = #{<<"c2c">> => Page, <<"unavailable_types">> => [<<"s2c">>]},
            case web_group_page(Auth, Query, Limit, Pages) of
                {ok, WithGroup} ->
                    DeleteCursor = proplists:get_value(<<"s2c_delete_cursor">>, Query),
                    MutationCursor = proplists:get_value(<<"c2c_mutation_cursor">>, Query),
                    web_wal_response(
                        Req,
                        journal_optional_pages(
                            Auth, DeleteCursor, MutationCursor, Limit, WithGroup, false
                        )
                    );
                {error, invalid_cursor} = Error ->
                    web_wal_response(Req, Error)
            end;
        {error, invalid_cursor} = Error ->
            web_wal_response(Req, Error);
        {error, unavailable} ->
            offline_unavailable(Req, Uid, Did, Auth)
    end.

web_group_page(Auth, Query, Limit, Pages) ->
    Cursor = proplists:get_value(<<"c2g_cursor">>, Query, <<>>),
    case msg_journal_c2g_offline:page(Auth, Cursor, Limit) of
        {ok, Page} -> {ok, Pages#{<<"c2g">> => Page}};
        {error, unavailable} -> {ok, unavailable_section(<<"c2g">>, Pages)};
        {error, invalid_cursor} = Error -> Error
    end.

web_wal_response(Req, {ok, Pages}) ->
    elib_response:success(Req, Pages);
web_wal_response(Req, {error, invalid_cursor}) ->
    elib_response:error(Req, <<"invalid_offline_cursor">>, ?ERR_BAD_REQUEST).

journal_offline(Req, #{current_uid := Uid} = State, Auth, Did) ->
    {ok, RequestedLimit} = elib_param:int(limit, Req, 1000),
    Limit = max(1, min(RequestedLimit, 1000)),
    Query = cowboy_req:parse_qs(Req),
    C2cCursor = proplists:get_value(<<"c2c_cursor">>, Query),
    C2gCursor = proplists:get_value(<<"c2g_cursor">>, Query, <<>>),
    case journal_message_pages(Auth, C2cCursor, C2gCursor, Limit) of
        {ok, Pages} ->
            S2cCursor = proplists:get_value(<<"s2c_delete_cursor">>, Query),
            PgAvailable = healthz_handler:probe_db(#{
                take_conn_timeout_ms => 100, query_timeout_ms => 100
            }),
            MutationCursor = proplists:get_value(<<"c2c_mutation_cursor">>, Query),
            case
                journal_optional_pages(Auth, S2cCursor, MutationCursor, Limit, Pages, PgAvailable)
            of
                {ok, WithDeletes} ->
                    elib_response:success(
                        Req,
                        journal_offline_response(Req, Uid, Did, Limit, WithDeletes, PgAvailable)
                    );
                {error, invalid_cursor} ->
                    elib_response:error(Req, <<"invalid_offline_cursor">>, ?ERR_BAD_REQUEST)
            end;
        {error, invalid_cursor} ->
            elib_response:error(Req, <<"invalid_offline_cursor">>, ?ERR_BAD_REQUEST);
        {error, unavailable} ->
            offline_unavailable(Req, Uid, Did, State)
    end.

journal_message_pages(Auth, C2cCursor, C2gCursor, Limit) ->
    case msg_journal_c2c_offline:page(Auth, C2cCursor, Limit) of
        {ok, C2c} ->
            case msg_journal_c2g_offline:page(Auth, C2gCursor, Limit) of
                {ok, C2g} -> {ok, #{<<"c2c">> => C2c, <<"c2g">> => C2g}};
                Error -> Error
            end;
        Error ->
            Error
    end.

journal_optional_pages(Auth, S2cCursor, MutationCursor, Limit, Pages, PgAvailable) ->
    case journal_delete_page(Auth, S2cCursor, Limit, Pages, PgAvailable) of
        {ok, WithDeletes} -> journal_mutation_page(Auth, MutationCursor, Limit, WithDeletes);
        Error -> Error
    end.

journal_mutation_page(_Auth, undefined, _Limit, Pages) ->
    {ok, Pages};
journal_mutation_page(Auth, Cursor, Limit, Pages) ->
    case msg_journal_s2c_delete_offline:c2c_mutations(Auth, Cursor, Limit) of
        {ok, Page} -> {ok, Pages#{<<"c2c_mutation">> => Page}};
        {error, unavailable} -> {ok, unavailable_section(<<"c2c_mutation">>, Pages)};
        Error -> Error
    end.

journal_delete_page(_Auth, undefined, _Limit, Pages, _) ->
    {ok, Pages};
journal_delete_page(Auth, Cursor, Limit, Pages, PgAvailable) ->
    case msg_journal_s2c_delete_offline:page(Auth, Cursor, Limit, PgAvailable) of
        {ok, Page} -> {ok, Pages#{<<"s2c_delete">> => Page}};
        {error, unavailable} -> {ok, unavailable_section(<<"s2c_delete">>, Pages)};
        Error -> Error
    end.

unavailable_section(Type, Pages) ->
    Existing = maps:get(<<"unavailable_types">>, Pages, []),
    Pages#{<<"unavailable_types">> => [Type | Existing]}.

journal_offline_response(Req, Uid, Did, Limit, Pages, PgAvailable) ->
    case PgAvailable of
        true ->
            {ok, LastAt} = elib_param:int(s2c_last_msg_at, Req, 0),
            try messaging_logic:offline_s2c_section(Uid, Did, Limit, LastAt) of
                Page -> Pages#{<<"s2c">> => Page}
            catch
                error:{offline_read_failed, _} -> unavailable_section(<<"s2c">>, Pages);
                error:{offline_count_failed, _} -> unavailable_section(<<"s2c">>, Pages)
            end;
        false ->
            unavailable_section(<<"s2c">>, Pages)
    end.

%% Old native tokens without a device can still read their uid-level page.
%% A device-filtered read can record a denied row, so bind every named DID.
pull_device(ClientDid, #{jwt_purpose := web_human} = State) ->
    bound_device(ClientDid, State);
pull_device(ClientDid, #{current_did := Did} = State) when is_binary(Did), Did =/= <<>> ->
    bound_device(ClientDid, State);
pull_device(ClientDid, _) when ClientDid =:= undefined; ClientDid =:= <<>> ->
    {ok, <<>>};
pull_device(_, _) ->
    error.

offline_for_device(Req0, State, DID) ->
    case maps:get(current_uid, State, undefined) of
        undefined ->
            elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
        CurrentUid ->
            {ok, Limit0} = elib_param:int(limit, Req0, 1000),
            %% Q06（AC12-R3）：单页上限 1000（与 App 离线拉取合同一致，
            %% 对齐 history 的 min 100 夹紧范式），下限 1 防 0/负数空扫描
            Limit = erlang:max(1, erlang:min(Limit0, 1000)),
            {ok, C2CLastMsgAtInt} = elib_param:int(c2c_last_msg_at, Req0, 0),
            {ok, C2GLastMsgAtInt} = elib_param:int(c2g_last_msg_at, Req0, 0),
            {ok, S2CLastMsgAtInt} = elib_param:int(s2c_last_msg_at, Req0, 0),
            Token = proplists:get_value(<<"c2g_cursor">>, cowboy_req:parse_qs(Req0), <<>>),
            case msg_offline_cursor:decode(Token) of
                {ok, Cursor} ->
                    try
                        messaging_logic:offline(
                            CurrentUid,
                            Limit,
                            C2CLastMsgAtInt,
                            C2GLastMsgAtInt,
                            S2CLastMsgAtInt,
                            DID,
                            Cursor
                        )
                    of
                        Payload -> elib_response:success(Req0, Payload)
                    catch
                        throw:c2g_page_authority_unavailable ->
                            offline_unavailable(Req0, CurrentUid, DID, State);
                        error:{c2g_offline_page_failed, _} ->
                            offline_unavailable(Req0, CurrentUid, DID, State);
                        error:{offline_read_failed, _} ->
                            offline_unavailable(Req0, CurrentUid, DID, State);
                        error:{offline_count_failed, _} ->
                            offline_unavailable(Req0, CurrentUid, DID, State)
                    end;
                {error, _} ->
                    elib_response:error(Req0, <<"invalid_offline_cursor">>, ?ERR_BAD_REQUEST)
            end
    end.

offline_unavailable(Req, Uid, Did, #{current_did := Did}) when
    is_binary(Did), Did =/= <<>>
->
    _ = [
        Pid ! {schedule_offline_pull_retry, Uid, Did}
     || {Pid, {_, Device}} <- imboy_syn:list_by_uid(Uid), Device =:= Did
    ],
    elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503);
offline_unavailable(Req, _Uid, _Did, _State) ->
    elib_response:error_with_status(Req, 503, <<"service_unavailable">>, 503).

%% @doc 处理离线消息确认
%% 处理客户端确认已接收的离线消息
%%
%% @param Req0 Cowboy请求对象，包含消息类型和ID列表
%% @param State 状态映射，包含 current_uid
%% @return 返回处理结果响应
%% @end
-spec offline_ack(cowboy_req:req(), map()) -> cowboy_req:req().
offline_ack(Req0, State) ->
    CurrentUid = auth_ds:current_uid(State),
    PostVals = elib_param:post(Req0),
    Type = string:lowercase(maps:get(<<"type">>, PostVals, <<>>)),
    MsgIds = maps:get(<<"msg_ids">>, PostVals, []),
    ClientDid = maps:get(<<"did">>, PostVals, undefined),
    Device =
        case Type of
            <<"s2c">> -> bound_device(ClientDid, State);
            _ -> message_device(ClientDid, State)
        end,
    case Device of
        {ok, Did} when
            map_get(surface, State) =:= web_human,
            map_get(journal_restricted, State) =:= true,
            Type =/= <<"c2c">>,
            Type =/= <<"c2g">>,
            Type =/= <<"s2c">>
        ->
            offline_unavailable(Req0, CurrentUid, Did, State);
        {ok, Did} when Type =:= <<"s2c">>, is_list(MsgIds) ->
            offline_s2c_ack(Req0, State, CurrentUid, MsgIds, Did);
        {ok, _} when map_get(surface, State) =:= web_human, Type =:= <<"s2c">> ->
            wal_offline_ack(Req0, <<"s2c">>, [], {error, invalid_batch});
        {ok, Did} ->
            offline_ack_for_device(Req0, State, CurrentUid, Type, MsgIds, Did);
        error ->
            elib_response:error_with_status(
                Req0, 400, <<"Invalid message device">>, ?ERR_BAD_REQUEST
            )
    end.

offline_s2c_ack(
    Req, #{surface := web_human, current_did := Did, auth_did := Did} = State, Uid, MsgIds, Did
) ->
    case lists:partition(fun msg_journal_s2c_device_ack:reserved/1, MsgIds) of
        {[_ | _] = Wal, []} ->
            Result = web_wal_ack(<<"s2c">>, Wal, State),
            wal_offline_ack(Req, <<"s2c">>, MsgIds, Result);
        {[], _} when not is_map_key(journal_restricted, State) ->
            offline_ack_for_device(Req, State, Uid, <<"s2c">>, MsgIds, Did);
        _ ->
            offline_unavailable(Req, Uid, Did, State)
    end;
offline_s2c_ack(Req, #{surface := web_human, journal_restricted := true} = State, Uid, _, Did) ->
    offline_unavailable(Req, Uid, Did, State);
offline_s2c_ack(Req, State, Uid, MsgIds, Did) ->
    case lists:partition(fun msg_journal_s2c_device_ack:reserved/1, MsgIds) of
        {[], _} ->
            offline_ack_for_device(Req, State, Uid, <<"s2c">>, MsgIds, Did);
        {Wal, Other} when length(MsgIds) =< 200 ->
            Auth = maps:get(journal_http_auth, State, #{}),
            case Auth of
                #{current_uid := Uid, auth_did := Did} ->
                    Result = msg_journal_s2c_device_ack:batch_ack(Wal, Auth),
                    finish_s2c_ack(Req, State, Uid, Did, MsgIds, Other, Result);
                _ ->
                    offline_unavailable(Req, Uid, Did, State)
            end;
        _ ->
            wal_offline_ack(Req, <<"s2c">>, MsgIds, {error, invalid_batch})
    end.

finish_s2c_ack(Req, _State, _Uid, _Did, MsgIds, [], {ok, _} = Result) ->
    wal_offline_ack(Req, <<"s2c">>, MsgIds, Result);
finish_s2c_ack(Req, State, Uid, Did, MsgIds, Other, {ok, Count}) ->
    case auth_ds:verify_token(cowboy_req:header(<<"authorization">>, Req)) of
        {ok, Uid, _} ->
            case messaging_logic:offline_ack(Uid, <<"s2c">>, Other, Did) of
                {ok, #{<<"processed_count">> := LegacyCount}} ->
                    wal_offline_ack(Req, <<"s2c">>, MsgIds, {ok, Count + LegacyCount});
                _ ->
                    offline_unavailable(Req, Uid, Did, State)
            end;
        {error, ?ERR_SERVICE_UNAVAILABLE, _} ->
            offline_unavailable(Req, Uid, Did, State);
        {error, Code, Msg} ->
            elib_response:error_with_status(Req, 401, Msg, Code)
    end;
finish_s2c_ack(Req, State, Uid, Did, _MsgIds, _Other, {error, unavailable}) ->
    offline_unavailable(Req, Uid, Did, State);
finish_s2c_ack(Req, _State, _Uid, _Did, MsgIds, _Other, Result) ->
    wal_offline_ack(Req, <<"s2c">>, MsgIds, Result).

offline_ack_for_device(
    Req,
    #{surface := web_human, current_did := Did, auth_did := Did} = Identity,
    _Uid,
    Type,
    MsgIds,
    ClientDid
) when
    is_binary(Did),
    Did =/= <<>>,
    (ClientDid =:= Did orelse ClientDid =:= <<>>),
    (Type =:= <<"c2c">> orelse Type =:= <<"c2g">>)
->
    wal_offline_ack(Req, Type, MsgIds, web_wal_ack(Type, MsgIds, Identity));
offline_ack_for_device(Req, #{surface := web_human}, _Uid, Type, _MsgIds, _Did) when
    Type =:= <<"c2c">>; Type =:= <<"c2g">>
->
    elib_response:error_with_status(Req, 400, <<"Invalid message device">>, ?ERR_BAD_REQUEST);
offline_ack_for_device(
    Req0,
    #{current_did := Bound, journal_http_auth := Auth},
    Uid,
    <<"c2c">>,
    MsgIds,
    Did
) when
    is_binary(Bound),
    Bound =/= <<>>,
    (Did =:= Bound orelse Did =:= <<>>),
    is_map(Auth),
    map_get(current_uid, Auth) =:= Uid,
    map_get(auth_did, Auth) =:= Bound
->
    wal_offline_ack(Req0, <<"c2c">>, MsgIds, msg_journal_c2c_device_ack:batch_ack(MsgIds, Auth));
offline_ack_for_device(Req0, #{journal_http_auth := _}, _Uid, <<"c2c">>, _MsgIds, _Did) ->
    elib_response:error_with_status(
        Req0, 400, <<"Invalid message device">>, ?ERR_BAD_REQUEST
    );
offline_ack_for_device(Req0, #{current_did := Bound} = State, Uid, <<"c2g">>, MsgIds, Did) when
    is_binary(Bound), Bound =/= <<>>, (Did =:= Bound orelse Did =:= <<>>)
->
    case maps:get(journal_http_auth, State, undefined) of
        #{current_uid := Uid, auth_did := Bound} = Identity ->
            wal_offline_ack(
                Req0, <<"c2g">>, MsgIds, msg_journal_c2g_device_ack:batch_ack(MsgIds, Identity)
            );
        _ ->
            cowboy_req:reply(503, Req0)
    end;
offline_ack_for_device(Req0, _State, _Uid, <<"c2g">>, _MsgIds, _Did) ->
    elib_response:error_with_status(Req0, 400, <<"Invalid message device">>, ?ERR_BAD_REQUEST);
offline_ack_for_device(Req0, #{journal_http_auth := _} = State, Uid, Type, MsgIds, Did) ->
    case auth_ds:verify_token(cowboy_req:header(<<"authorization">>, Req0)) of
        {ok, Uid, _} ->
            offline_ack_for_device(
                Req0, maps:remove(journal_http_auth, State), Uid, Type, MsgIds, Did
            );
        {error, ?ERR_SERVICE_UNAVAILABLE, Msg} ->
            elib_response:error_with_status(Req0, 503, Msg, ?ERR_SERVICE_UNAVAILABLE);
        {error, Code, Msg} ->
            elib_response:error_with_status(Req0, 401, Msg, Code)
    end;
offline_ack_for_device(Req0, State, CurrentUid, Type, MsgIds, Did) ->
    case messaging_logic:offline_ack(CurrentUid, Type, MsgIds, Did) of
        {ok, Payload} ->
            elib_response:success(Req0, Payload);
        {error, <<"ack_persistence_failed">>} when Type =:= <<"s2c">> ->
            offline_unavailable(Req0, CurrentUid, Did, State);
        {error, Reason} ->
            elib_response:error(Req0, Reason)
    end.

web_wal_ack(Type, MsgIds, #{journal_restricted := true} = Identity) ->
    web_batch_ack(Type, MsgIds, Identity);
web_wal_ack(Type, MsgIds, Identity) ->
    case msg_journal_ws_session:authorize_http(Identity) of
        {ok, Auth} -> web_batch_ack(Type, MsgIds, Auth);
        {error, revoked} -> {error, denied};
        {error, unavailable} -> {error, unavailable}
    end.

web_batch_ack(<<"c2c">>, MsgIds, Auth) ->
    msg_journal_c2c_device_ack:batch_ack(MsgIds, Auth);
web_batch_ack(<<"c2g">>, MsgIds, Auth) ->
    msg_journal_c2g_device_ack:batch_ack(MsgIds, Auth);
web_batch_ack(<<"s2c">>, MsgIds, Auth) ->
    msg_journal_s2c_device_ack:batch_ack(MsgIds, Auth).

wal_offline_ack(Req, Type, MsgIds, {ok, Count}) ->
    elib_response:success(Req, #{
        <<"msg">> => <<"offline_messages_acknowledged">>,
        <<"type">> => Type,
        <<"processed_count">> => Count,
        <<"msg_ids_count">> => length(MsgIds)
    });
wal_offline_ack(Req, _Type, _MsgIds, {error, invalid_batch}) ->
    elib_response:error_with_status(Req, 400, <<"invalid_ack_batch">>, ?ERR_BAD_REQUEST);
wal_offline_ack(Req, _Type, _MsgIds, {error, denied}) ->
    elib_response:error_with_status(Req, 403, <<"ack_not_authorized">>, 403);
wal_offline_ack(Req, _Type, _MsgIds, {error, unavailable}) ->
    cowboy_req:reply(503, Req).

%% Web 不可省略设备退化为按 UID ACK，也不可自报其它设备。
message_device(ClientDid, #{jwt_purpose := web_human} = State) ->
    bound_device(ClientDid, State);
message_device(undefined, _) ->
    {ok, <<>>};
message_device(Did, _) ->
    {ok, Did}.

%% auth_ds supplies current_did from the authenticated token on both surfaces.
bound_device(ClientDid, #{current_did := Did}) when
    is_binary(Did), byte_size(Did) > 0, ClientDid =:= undefined;
    is_binary(Did), byte_size(Did) > 0, ClientDid =:= Did
->
    {ok, Did};
bound_device(_, _) ->
    error.

%% @doc 处理群消息已读统计请求
%% 获取指定群消息的已读人数和总人数
%%
%% @param Req0 Cowboy请求对象，包含 msg_id 参数
%% @param State 状态映射，包含 current_uid
%% @return 返回已读统计信息
%% @end
-spec read_stats(cowboy_req:req(), map()) -> cowboy_req:req().
read_stats(Req0, State) ->
    MsgId = proplists:get_value(<<"msg_id">>, cowboy_req:parse_qs(Req0), undefined),
    case MsgId of
        undefined ->
            elib_response:error(Req0, <<"缺少 msg_id 参数"/utf8>>, ?ERR_BAD_REQUEST);
        _ ->
            case maps:get(current_uid, State, undefined) of
                undefined ->
                    elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
                CurrentUid ->
                    case messaging_logic:read_stats(MsgId, CurrentUid) of
                        {ok, Payload} ->
                            elib_response:success(Req0, Payload);
                        {error, Reason, Code} ->
                            elib_response:error(Req0, Reason, Code)
                    end
            end
    end.

%% @doc 查询消息历史（conv_seq 游标分页）
%%
%% GET /v1/msg/history?chat_type=c2c&peer_id=xxx&after_seq=0&limit=50
%%
%% @param Req0 Cowboy 请求对象
%% @param State 包含 current_uid 的状态
%% @end
-spec history(cowboy_req:req(), map()) -> cowboy_req:req().
history(Req0, State) ->
    case maps:get(current_uid, State, undefined) of
        undefined ->
            elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
        CurrentUid ->
            Qs = cowboy_req:parse_qs(Req0),
            case proplists:get_all_values(<<"target_msg_id">>, Qs) of
                [] -> history_incremental(Req0, CurrentUid, Qs);
                Targets -> history_context_request(Req0, CurrentUid, Qs, Targets)
            end
    end.

history_incremental(Req0, CurrentUid, Qs) ->
    ChatType = proplists:get_value(<<"chat_type">>, Qs, <<>>),
    PeerIdEnc = proplists:get_value(<<"peer_id">>, Qs, <<>>),
    {ok, AfterSeq} = elib_param:int(after_seq, Req0, 0),
    {ok, Limit0} = elib_param:int(limit, Req0, 50),
    %% 单页夹紧为 1..100，避免零条空扫描及负数 sublist 参数。
    Limit = erlang:max(1, erlang:min(Limit0, 100)),
    %% 可选 did（发生率压降路径2）：携带时 per_device fan-out 信封
    %% 不含本机的收件消息不再下发；缺省保持旧语义 fail-open
    DID = proplists:get_value(<<"did">>, Qs, <<>>),
    case messaging_logic:history(CurrentUid, ChatType, PeerIdEnc, AfterSeq, Limit, DID) of
        {ok, Payload} ->
            history_success(Req0, Payload);
        {error, Reason, Code} ->
            elib_response:error(Req0, Reason, Code)
    end.

history_context_request(Req, Uid, Qs, [Target]) ->
    case history_context_limit(proplists:get_all_values(<<"limit">>, Qs)) of
        {ok, Limit} ->
            case
                messaging_logic:history_context(
                    Uid,
                    proplists:get_value(<<"chat_type">>, Qs, <<>>),
                    proplists:get_value(<<"peer_id">>, Qs, <<>>),
                    Target,
                    Limit,
                    proplists:get_value(<<"did">>, Qs, <<>>)
                )
            of
                {ok, Payload} -> history_success(Req, Payload);
                {error, Reason, Code} -> elib_response:error(Req, Reason, Code)
            end;
        error ->
            elib_response:error(Req, <<"limit 必须为整数"/utf8>>, ?ERR_BAD_REQUEST)
    end;
history_context_request(Req, _Uid, _Qs, _Targets) ->
    elib_response:error(Req, <<"target_msg_id 只能提供一次"/utf8>>, ?ERR_BAD_REQUEST).

history_context_limit([]) ->
    {ok, 50};
history_context_limit([Value]) when is_binary(Value) ->
    try binary_to_integer(Value) of
        Limit -> {ok, Limit}
    catch
        error:badarg -> error
    end;
history_context_limit(_) ->
    error.

%% @doc R02/D05 晚到补齐：对过冲 next_seq 的有界范围补扫
%%
%% GET /v1/msg?...&action=history_backfill&chat_type=c2c&peer_id=xxx&after_seq=0&limit=50
%%
%% 扫描 (after_seq, safe_head] 内已归档行（晚到低序号在其中），终点=safe_head、
%% 批次=limit、恢复位置=响应 next_seq；每次扫描窗口受服务端 range_limit 约束。
-spec history_backfill(cowboy_req:req(), map()) -> cowboy_req:req().
history_backfill(Req0, State) ->
    case maps:get(current_uid, State, undefined) of
        undefined ->
            elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
        CurrentUid ->
            Qs = cowboy_req:parse_qs(Req0),
            ChatType = proplists:get_value(<<"chat_type">>, Qs, <<>>),
            PeerIdEnc = proplists:get_value(<<"peer_id">>, Qs, <<>>),
            {ok, AfterSeq} = elib_param:int(after_seq, Req0, 0),
            %% P3（审查发现修复轮）：负游标入口早失败（400，与既有参数校验
            %% 风格一致）。history 主路径不动——负值由 logic 层
            %% max(AfterSeq, MinSeq-1) 钳到授权下界（既有安全语义）；
            %% backfill 的补扫窗口 (AfterSeq, SafeHead] 直接消费 AfterSeq，
            %% 负值会无谓扩大 range_limit 判定跨度，故入口拒绝。
            case AfterSeq < 0 of
                true ->
                    elib_response:error(Req0, <<"after_seq 参数非法"/utf8>>, ?ERR_BAD_REQUEST);
                false ->
                    history_backfill_do(
                        Req0, CurrentUid, Qs, ChatType, PeerIdEnc, AfterSeq
                    )
            end
    end.

history_backfill_do(Req0, CurrentUid, Qs, ChatType, PeerIdEnc, AfterSeq) ->
    {ok, Limit0} = elib_param:int(limit, Req0, 50),
    %% 单页夹紧为 1..100（与 history 同范式）。
    Limit = erlang:max(1, erlang:min(Limit0, 100)),
    DID = proplists:get_value(<<"did">>, Qs, <<>>),
    case
        messaging_logic:history_backfill(
            CurrentUid, ChatType, PeerIdEnc, AfterSeq, Limit, DID
        )
    of
        {ok, Payload} ->
            history_success(Req0, Payload);
        {error, Reason, Code} ->
            elib_response:error(Req0, Reason, Code)
    end.

history_success(Req, #{<<"messages">> := Messages} = Payload) ->
    WireMessages = [wire_history_message(Message) || Message <- Messages],
    elib_response:success_rfc3339(Req, Payload#{<<"messages">> => WireMessages}).

wire_history_message(Message) ->
    (elib_cnv:convert_at_timestamps(maps:remove(<<"accepted_at">>, Message)))#{
        <<"accepted_at">> =>
            case maps:get(<<"accepted_at">>, Message, null) of
                null -> null;
                AcceptedAt -> elib_dt:rfc3339_to(AcceptedAt)
            end
    }.

history_actions(Req, State) ->
    case {cowboy_req:method(Req), maps:get(current_uid, State, undefined)} of
        {<<"GET">>, Uid} when is_integer(Uid), Uid > 0 ->
            history_actions_get(Req, Uid);
        {<<"GET">>, _} ->
            elib_response:error_with_status(Req, 401, <<"Unauthorized">>, ?ERR_UNAUTHORIZED);
        _ ->
            Req405 = cowboy_req:set_resp_header(<<"allow">>, <<"GET">>, Req),
            elib_response:error_with_status(Req405, 405, <<"Method Not Allowed">>, ?ERR_BAD_REQUEST)
    end.

history_actions_get(Req, Uid) ->
    Qs = cowboy_req:parse_qs(Req),
    case
        {action_page_param(<<"after_action_seq">>, Qs, 0), action_page_param(<<"limit">>, Qs, 50)}
    of
        {{ok, After}, {ok, Limit}} when Limit >= 1, Limit =< 100 ->
            case messaging_logic:history_actions(Uid, After, Limit) of
                {ok, #{<<"actions">> := Actions} = Payload} ->
                    Wire = [wire_history_action(Action) || Action <- Actions],
                    elib_response:success_rfc3339(Req, Payload#{<<"actions">> => Wire});
                {error, Reason, Code} ->
                    elib_response:error_with_status(Req, 503, Reason, Code)
            end;
        _ ->
            elib_response:error_with_status(
                Req, 400, <<"Invalid history action cursor or limit">>, ?ERR_BAD_REQUEST
            )
    end.

wire_history_action(#{<<"message">> := Message} = Action) when is_map(Message) ->
    Action#{<<"message">> => wire_history_message(Message)};
wire_history_action(Action) ->
    Action.

action_page_param(Key, Qs, Default) ->
    case proplists:get_all_values(Key, Qs) of
        [] ->
            {ok, Default};
        [Raw] when is_binary(Raw), byte_size(Raw) >= 1, byte_size(Raw) =< 19 ->
            case lists:all(fun(Byte) -> Byte >= $0 andalso Byte =< $9 end, binary_to_list(Raw)) of
                true ->
                    Value = binary_to_integer(Raw),
                    case Value =< 9223372036854775807 of
                        true -> {ok, Value};
                        false -> error
                    end;
                false ->
                    error
            end;
        _ ->
            error
    end.

%% Read only an original sender's persisted acceptance result.
message_result(Req0, State) ->
    case maps:get(current_uid, State, undefined) of
        undefined ->
            elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
        Uid ->
            Qs = cowboy_req:parse_qs(Req0),
            Type = proplists:get_value(<<"chat_type">>, Qs, <<>>),
            Peer = proplists:get_value(<<"peer_id">>, Qs, <<>>),
            Id = proplists:get_value(<<"message_id">>, Qs, <<>>),
            case messaging_logic:message_result(Uid, Type, Peer, Id) of
                {ok, Payload} -> elib_response:success(Req0, Payload);
                {error, Reason, Code} -> elib_response:error(Req0, Reason, Code)
            end
    end.

%% @doc 处理消息置顶请求
%% 设置消息的置顶状态
%%
%% @param Req0 Cowboy请求对象，包含消息ID和置顶状态
%% @param State 状态映射，包含 current_uid
%% @return 返回处理结果响应
%% @end
-spec pin(cowboy_req:req(), map()) -> cowboy_req:req().
pin(Req0, State) ->
    case maps:get(current_uid, State, undefined) of
        undefined ->
            elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
        CurrentUid ->
            % 获取请求参数
            {ok, Body, _Req1} = elib_req:body(Req0, []),
            MsgId = maps:get(<<"msg_id">>, Body, undefined),
            Pinned = maps:get(<<"pinned">>, Body, undefined),

            % 参数验证
            case {MsgId, Pinned} of
                {undefined, _} ->
                    elib_response:error(Req0, <<"缺少消息ID参数"/utf8>>, ?ERR_BAD_REQUEST);
                {_, undefined} ->
                    elib_response:error(Req0, <<"缺少置顶状态参数"/utf8>>, ?ERR_BAD_REQUEST);
                _ ->
                    % 调用逻辑层处理置顶操作
                    case Pinned of
                        true ->
                            case msg_pinned_logic:pin(MsgId, CurrentUid) of
                                ok ->
                                    Payload = #{
                                        <<"msg_id">> => MsgId,
                                        <<"pinned">> => true
                                    },
                                    elib_response:success(Req0, Payload, <<"置顶成功"/utf8>>);
                                {error, not_found} ->
                                    elib_response:error(Req0, <<"消息不存在"/utf8>>, ?ERR_NOT_FOUND);
                                {error, permission_denied} ->
                                    elib_response:error(
                                        Req0, <<"无权限操作该消息"/utf8>>, ?ERR_FORBIDDEN
                                    );
                                {error, Reason} ->
                                    ?ERROR_LOG([<<"msg_handler pin failed">>, MsgId, Reason]),
                                    elib_response:error(
                                        Req0,
                                        <<"操作失败，请稍后重试"/utf8>>,
                                        ?ERR_INTERNAL_SERVER_ERROR
                                    )
                            end;
                        false ->
                            case msg_pinned_logic:unpin(MsgId, CurrentUid) of
                                ok ->
                                    Payload = #{
                                        <<"msg_id">> => MsgId,
                                        <<"pinned">> => false
                                    },
                                    elib_response:success(Req0, Payload, <<"取消置顶成功"/utf8>>);
                                {error, not_found} ->
                                    elib_response:error(Req0, <<"消息不存在"/utf8>>, ?ERR_NOT_FOUND);
                                {error, permission_denied} ->
                                    elib_response:error(
                                        Req0, <<"无权限操作该消息"/utf8>>, ?ERR_FORBIDDEN
                                    );
                                {error, Reason} ->
                                    ?ERROR_LOG([<<"msg_handler unpin failed">>, MsgId, Reason]),
                                    elib_response:error(
                                        Req0,
                                        <<"操作失败，请稍后重试"/utf8>>,
                                        ?ERR_INTERNAL_SERVER_ERROR
                                    )
                            end
                    end
            end
    end.

%% @doc 处理消息转发请求
%% 转发一条或多条消息到指定会话
%%
%% @param Req0 Cowboy请求对象，包含消息ID列表和目标会话信息
%% @param State 状态映射，包含 current_uid
%% @return 返回处理结果响应
%% @end
-spec forward(cowboy_req:req(), map()) -> cowboy_req:req().
forward(Req0, State) ->
    case maps:get(current_uid, State, undefined) of
        undefined ->
            elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
        CurrentUid ->
            % 获取请求参数
            {ok, Body, _Req1} = elib_req:body(Req0, []),
            MsgIds = maps:get(<<"msg_ids">>, Body, []),
            To = maps:get(<<"to">>, Body, undefined),
            ToType = maps:get(<<"to_type">>, Body, undefined),

            % 参数验证
            case {MsgIds, To, ToType} of
                {[], _, _} ->
                    elib_response:error(Req0, <<"缺少消息ID列表参数"/utf8>>, ?ERR_BAD_REQUEST);
                {_, undefined, _} ->
                    elib_response:error(Req0, <<"缺少目标会话ID参数"/utf8>>, ?ERR_BAD_REQUEST);
                {_, _, undefined} ->
                    elib_response:error(Req0, <<"缺少目标类型参数"/utf8>>, ?ERR_BAD_REQUEST);
                _ ->
                    % 解码目标ID
                    ToId = ec_cnv:to_integer(To),

                    % 调用逻辑层处理转发
                    Result =
                        case maps:find(<<"request_id">>, Body) of
                            error ->
                                msg_forward_logic:forward_http(
                                    MsgIds,
                                    CurrentUid,
                                    ToId,
                                    ToType,
                                    maps:get(journal_http_auth, State, #{})
                                );
                            {ok, Token} ->
                                msg_forward_logic:forward(MsgIds, CurrentUid, ToId, ToType, Token)
                        end,
                    case Result of
                        {error, forward_request_rate_limited} ->
                            elib_response:error_with_status(
                                Req0, 429, <<"转发请求过于频繁"/utf8>>, ?ERR_TOO_MANY_REQUESTS
                            );
                        {error, forward_request_conflict} ->
                            elib_response:error_with_status(
                                Req0, 409, <<"转发请求与已绑定内容冲突"/utf8>>, ?ERR_CONFLICT
                            );
                        {ok, ForwardMsgIds} ->
                            elib_response:success(
                                Req0,
                                forward_payload(ForwardMsgIds, []),
                                <<"转发成功"/utf8>>
                            );
                        {partial, ForwardMsgIds, Failed} ->
                            % 批量转发部分失败：按条返回失败原因，不谎报全部成功
                            elib_response:success(
                                Req0,
                                forward_payload(ForwardMsgIds, Failed),
                                <<"部分消息转发失败"/utf8>>
                            );
                        {error, {invalid_param, Msg}} ->
                            elib_response:error(Req0, Msg, ?ERR_BAD_REQUEST);
                        {error, {not_friends, Msg}} ->
                            elib_response:error(Req0, Msg, ?ERR_NOT_FRIENDS);
                        {error, {not_group_member, Msg}} ->
                            elib_response:error(Req0, Msg, ?ERR_NOT_GROUP_MEMBER);
                        {error, {in_denylist, Msg}} ->
                            elib_response:error(Req0, Msg, ?ERR_FORBIDDEN);
                        {error, {permission_denied, Msg}} ->
                            elib_response:error(Req0, Msg, ?ERR_ACCESS_DENIED);
                        {error, {msg_not_found, Msg}} ->
                            elib_response:error(Req0, Msg, ?ERR_MESSAGE_NOT_FOUND);
                        {error, {forward_rejected, Msg}} ->
                            elib_response:error(Req0, Msg, ?ERR_FORBIDDEN);
                        {error, _Reason} ->
                            elib_response:error(
                                Req0, <<"转发失败，请稍后重试"/utf8>>, ?ERR_INTERNAL_SERVER_ERROR
                            )
                    end
            end
    end.

%% @doc 组装转发响应体（成功列表 + 按条失败明细）
-spec forward_payload([binary()], [{binary(), term()}]) -> map().
forward_payload(ForwardMsgIds, Failed) ->
    #{
        <<"msg">> => <<"messages_forwarded">>,
        <<"forward_msg_ids">> => ForwardMsgIds,
        <<"forward_count">> => length(ForwardMsgIds),
        <<"failed">> => [
            #{<<"msg_id">> => MsgId, <<"reason">> => forward_fail_reason(Reason)}
         || {MsgId, Reason} <- Failed
        ],
        <<"failed_count">> => length(Failed)
    }.

%% @doc 失败原因转可读文案
-spec forward_fail_reason(term()) -> binary().
forward_fail_reason({_Tag, Msg}) when is_binary(Msg) -> Msg;
forward_fail_reason(Reason) when is_binary(Reason) -> Reason;
forward_fail_reason(Reason) when is_atom(Reason) -> atom_to_binary(Reason, utf8);
forward_fail_reason(_Reason) -> <<"转发失败"/utf8>>.

%% @doc 处理添加表情回应请求
%% 添加表情到指定消息
%%
%% @param Req0 Cowboy请求对象，包含消息ID和emoji
%% @param State 状态映射，包含 current_uid
%% @return 返回处理结果响应
%% @end
-spec reaction_add(cowboy_req:req(), map()) -> cowboy_req:req().
reaction_add(Req0, State) ->
    case maps:get(current_uid, State, undefined) of
        undefined ->
            elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
        CurrentUid ->
            {ok, Body, _Req1} = elib_req:body(Req0, []),
            MsgId = maps:get(<<"msg_id">>, Body, undefined),
            MsgType = maps:get(<<"msg_type">>, Body, <<"c2c">>),
            Emoji = maps:get(<<"emoji">>, Body, undefined),
            case messaging_logic:reaction_add(CurrentUid, MsgId, MsgType, Emoji) of
                {ok, Payload, Msg} ->
                    elib_response:success(Req0, Payload, Msg);
                {error, Reason, Code} ->
                    elib_response:error(Req0, Reason, Code)
            end
    end.

%% @doc 处理移除表情回应请求
%% 从指定消息移除表情
%%
%% @param Req0 Cowboy请求对象，包含消息ID和emoji
%% @param State 状态映射，包含 current_uid
%% @return 返回处理结果响应
%% @end
-spec reaction_remove(cowboy_req:req(), map()) -> cowboy_req:req().
reaction_remove(Req0, State) ->
    case maps:get(current_uid, State, undefined) of
        undefined ->
            elib_response:error(Req0, <<"未授权"/utf8>>, ?ERR_UNAUTHORIZED);
        CurrentUid ->
            {ok, Body, _Req1} = elib_req:body(Req0, []),
            MsgId = maps:get(<<"msg_id">>, Body, undefined),
            MsgType = maps:get(<<"msg_type">>, Body, <<"c2c">>),
            Emoji = maps:get(<<"emoji">>, Body, undefined),
            case messaging_logic:reaction_remove(CurrentUid, MsgId, MsgType, Emoji) of
                {ok, Payload, Msg} ->
                    elib_response:success(Req0, Payload, Msg);
                {error, Reason, Code} ->
                    elib_response:error(Req0, Reason, Code)
            end
    end.

%% @doc 处理查询表情列表请求
%% 查询指定消息的所有表情
%%
%% @param Req0 Cowboy请求对象，包含消息ID
%% @param State 状态映射，包含 current_uid
%% @return 返回处理结果响应
%% @end
-spec reaction_list(cowboy_req:req(), map()) -> cowboy_req:req().
reaction_list(Req0, _State) ->
    Qs = cowboy_req:parse_qs(Req0),
    MsgId = proplists:get_value(<<"msg_id">>, Qs, undefined),
    MsgType = proplists:get_value(<<"msg_type">>, Qs, <<"c2c">>),
    case messaging_logic:reaction_list(MsgId, MsgType) of
        {ok, Result} ->
            elib_response:success(Req0, Result);
        {error, Reason, Code} ->
            elib_response:error(Req0, Reason, Code)
    end.
