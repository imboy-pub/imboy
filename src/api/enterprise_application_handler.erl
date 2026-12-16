-module(enterprise_application_handler).

-moduledoc "INT-01 自检端点壳（EPGZ-08 W4；R04 重锚 IMBOY_Internal_API_ROOT）——\n"
"R01 冻结契约：internal 面 ibs_-only，本端点业务目标 = 调用系统自检\n"
"（integration system 元数据 + 绑定组织 + 认证方式）。路径保持冻结\n"
"（GET /api/internal/v1/application），响应不再携带 application 凭证面。".

-behaviour(cowboy_rest).

-export([init/2]).

-include("log.hrl").

%% ===================================================================
%% API
%% ===================================================================

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Method = cowboy_req:method(Req0),
    Req1 =
        case Action of
            self_info -> self_info(Method, Req0, State);
            _ -> Req0
        end,
    {ok, Req1, State}.

%% ===================================================================
%% Internal
%% ===================================================================

-spec self_info(binary(), cowboy_req:req(), map()) -> cowboy_req:req().
self_info(<<"GET">>, Req0, State) ->
    Ctx = maps:get(enterprise_internal, State, #{}),
    OrgId = maps:get(organization_id, Ctx, undefined),
    SystemId = maps:get(integration_system_id, Ctx, undefined),
    case {is_integer(OrgId) orelse OrgId =:= undefined, is_integer(SystemId)} of
        {true, true} ->
            case enterprise_integration_ops:system_status(SystemId) of
                {ok, System} ->
                    reply_json(Req0, 200, self_payload(System, Ctx));
                {error, Reason} ->
                    ?ERROR_LOG("enterprise_application_handler system_status error: ~p~n", [
                        Reason
                    ]),
                    enterprise_internal_error:reply(Req0, <<"internal_error">>)
            end;
        _ ->
            %% 缺认证产物 = 中间件未注入（fail-closed）
            enterprise_internal_error:reply(Req0, <<"internal_error">>)
    end;
self_info(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

%% @doc 自检载荷：integration system 元数据 + 绑定组织 + 认证方式。
%% 密钥元数据不出自检面（GI-05 属 /api/adm 治理面）。
-spec self_payload(map(), map()) -> map().
self_payload(System, Ctx) ->
    #{
        <<"integration_system_id">> => maps:get(source_id, Ctx, null),
        <<"organization_id">> => maps:get(organization_id, Ctx, null),
        <<"credential_id">> => maps:get(credential_id, Ctx, null),
        <<"authentication">> => <<"hmac">>,
        <<"integration_system">> => atom_map_to_bin(System)
    }.

%% @doc ops 返回 atom 键 map（repo 行），internal 面响应统一 binary 键 JSON。
-spec atom_map_to_bin(map()) -> map().
atom_map_to_bin(Map) ->
    maps:fold(
        fun
            (K, V, Acc) when is_atom(K) -> Acc#{atom_to_binary(K, utf8) => V};
            (K, V, Acc) -> Acc#{K => V}
        end,
        #{},
        Map
    ).

-spec reply_json(cowboy_req:req(), non_neg_integer(), map()) -> cowboy_req:req().
reply_json(Req0, Status, Map) ->
    Body = jsone:encode(Map),
    cowboy_req:reply(Status, #{<<"content-type">> => <<"application/json">>}, Body, Req0).
