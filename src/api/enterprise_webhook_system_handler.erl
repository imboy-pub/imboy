-module(enterprise_webhook_system_handler).

%% BE11（ADR-08 / PREP-15 §A.0 F-4 新路径族）：integration_system 腿 Webhook
%% 自服务端点（INT-52..55 INT01-FROZEN，终号 INT01 冻结）。
%%   PUT  /api/internal/v1/integration/webhook                           -> configure
%%   GET  /api/internal/v1/integration/webhook/deliveries                -> deliveries
%%   POST /api/internal/v1/integration/webhook/deliveries/:id/replay     -> replay
%%   POST /api/internal/v1/integration/webhook/test-delivery             -> test_delivery
%% —— 与 App 域 INT-12/13/23/32 同 path 形态不同族（manifest actor 单值语义
%% 不破、确定性路由、App 旧路由零改写）；同理由不经 feature 门，ctx 由
%% enterprise_internal_middleware 注入（ibs_ HMAC 域，domain=integration_system）。
%% App handler（enterprise_webhook_handler）零触碰——App 投递链红线（ADR-10）。
%%
%% 错误信封：新码（webhook_config_conflict / system_not_found /
%% version_conflict）不在 enterprise_internal_error:?STABLE_CODES——本地直构
%% 同形态信封（BE10-b 先例；BE15 错误码总表归一）。幂等：BE12 source-aware
%% idempotency（PK (org, source_kind, source_id, key)）直接复用——system Ctx
%% 下键域自动按 integration_system 分域。

-behaviour(cowboy_rest).

-export([init/2]).

-include("log.hrl").

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Method = cowboy_req:method(Req0),
    Req1 =
        case Action of
            configure -> configure(Method, Req0, State);
            replay -> replay(Method, Req0, State);
            deliveries -> deliveries(Method, Req0, State);
            test_delivery -> test_delivery(Method, Req0, State);
            _ -> Req0
        end,
    {ok, Req1, State}.

%% ===================================================================
%% INT-52 configure（PUT，upsert）
%% ===================================================================

configure(<<"PUT">>, Req0, State) ->
    Ctx0 = maps:get(enterprise_internal, State, #{}),
    Params = enterprise_internal_request:params(Req0),
    IdemKey = idempotency_key(Req0),
    case
        enterprise_internal_idempotency:request_digest(
            <<"PUT">>, cowboy_req:path(Req0), Params
        )
    of
        {ok, Digest} -> configure_tx(Req0, Ctx0, IdemKey, Digest, Params);
        {error, non_canonical} -> reply_error(Req0, <<"invalid_request">>)
    end;
configure(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

configure_tx(Req0, Ctx0, IdemKey, Digest, Params) ->
    TxResult =
        elib_pg:with_tx(fun(Conn) ->
            case
                enterprise_internal_idempotency:begin_tx(
                    Conn, Ctx0, <<"enterprise_webhook_config">>, IdemKey, Digest
                )
            of
                {ok, inserted} ->
                    case
                        enterprise_webhook_logic:configure_system_tx(
                            Conn, Ctx0, params_to_input(Params)
                        )
                    of
                        {ok, Result} ->
                            Body = jsone:encode(Result),
                            ok = enterprise_internal_idempotency:must_complete_tx(
                                Conn,
                                Ctx0,
                                <<"enterprise_webhook_config">>,
                                IdemKey,
                                null,
                                200,
                                Body
                            ),
                            {tx_ok, Body};
                        {error, {Code, _Detail}} ->
                            throw({rollback, {business_error, Code}})
                    end;
                Other ->
                    Other
            end
        end),
    case TxResult of
        {tx_ok, Body} ->
            reply_json_body(Req0, 200, Body);
        {rollback, {business_error, Code}} ->
            reply_error(Req0, Code);
        {rollback, Reason} ->
            ?ERROR_LOG("ewh system configure rollback: ~p~n", [Reason]),
            reply_error(Req0, <<"internal_error">>);
        {ok, replay, #{response_code := Code, response_body := Body}} ->
            replay_json_body(Req0, Code, Body);
        {ok, pending} ->
            reply_error(Req0, <<"idempotency_conflict">>);
        {error, digest_conflict} ->
            reply_error(Req0, enterprise_internal_idempotency:conflict_code());
        {error, Reason} ->
            ?ERROR_LOG("ewh system configure error: ~p~n", [Reason]),
            reply_error(Req0, <<"internal_error">>)
    end.

%% ===================================================================
%% INT-54 replay
%% ===================================================================

replay(<<"POST">>, Req0, State) ->
    Ctx0 = maps:get(enterprise_internal, State, #{}),
    DeliveryId = maps:get(delivery_id, State, undefined),
    IdemKey = idempotency_key(Req0),
    case
        enterprise_internal_idempotency:request_digest(
            <<"POST">>, cowboy_req:path(Req0), #{}
        )
    of
        {ok, Digest} -> replay_tx(Req0, Ctx0, DeliveryId, IdemKey, Digest);
        {error, non_canonical} -> reply_error(Req0, <<"invalid_request">>)
    end;
replay(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

replay_tx(Req0, Ctx0, DeliveryId, IdemKey, Digest) ->
    TxResult =
        elib_pg:with_tx(fun(Conn) ->
            case
                enterprise_internal_idempotency:begin_tx(
                    Conn, Ctx0, <<"enterprise_webhook_replay">>, IdemKey, Digest
                )
            of
                {ok, inserted} ->
                    case
                        enterprise_webhook_logic:replay_tx(
                            Conn, Ctx0, to_bin(DeliveryId)
                        )
                    of
                        {ok, Result} ->
                            Body = jsone:encode(Result),
                            ok = enterprise_internal_idempotency:must_complete_tx(
                                Conn,
                                Ctx0,
                                <<"enterprise_webhook_replay">>,
                                IdemKey,
                                null,
                                200,
                                Body
                            ),
                            {tx_ok, Body};
                        {error, {Code, _Detail}} ->
                            throw({rollback, {business_error, Code}})
                    end;
                Other ->
                    Other
            end
        end),
    case TxResult of
        {tx_ok, Body} ->
            reply_json_body(Req0, 200, Body);
        {rollback, {business_error, Code}} ->
            reply_error(Req0, Code);
        {rollback, Reason} ->
            ?ERROR_LOG("ewh system replay rollback: ~p~n", [Reason]),
            reply_error(Req0, <<"internal_error">>);
        {ok, replay, #{response_code := Code, response_body := Body}} ->
            replay_json_body(Req0, Code, Body);
        {ok, pending} ->
            reply_error(Req0, <<"idempotency_conflict">>);
        {error, digest_conflict} ->
            reply_error(Req0, enterprise_internal_idempotency:conflict_code());
        {error, Reason} ->
            ?ERROR_LOG("ewh system replay error: ~p~n", [Reason]),
            reply_error(Req0, <<"internal_error">>)
    end.

%% ===================================================================
%% INT-55 test-delivery
%% ===================================================================

test_delivery(<<"POST">>, Req0, State) ->
    Ctx0 = maps:get(enterprise_internal, State, #{}),
    IdemKey = idempotency_key(Req0),
    case
        enterprise_internal_idempotency:request_digest(
            <<"POST">>, cowboy_req:path(Req0), #{}
        )
    of
        {ok, Digest} -> test_delivery_tx(Req0, Ctx0, IdemKey, Digest);
        {error, non_canonical} -> reply_error(Req0, <<"invalid_request">>)
    end;
test_delivery(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

test_delivery_tx(Req0, Ctx0, IdemKey, Digest) ->
    TxResult =
        elib_pg:with_tx(fun(Conn) ->
            case
                enterprise_internal_idempotency:begin_tx(
                    Conn, Ctx0, <<"enterprise_webhook_ping">>, IdemKey, Digest
                )
            of
                {ok, inserted} ->
                    case enterprise_webhook_logic:emit_ping_tx(Conn, Ctx0) of
                        {ok, Result} ->
                            Body = jsone:encode(Result),
                            ok = enterprise_internal_idempotency:must_complete_tx(
                                Conn,
                                Ctx0,
                                <<"enterprise_webhook_ping">>,
                                IdemKey,
                                null,
                                200,
                                Body
                            ),
                            {tx_ok, Body};
                        {error, {Code, _Detail}} ->
                            throw({rollback, {business_error, Code}})
                    end;
                Other ->
                    Other
            end
        end),
    case TxResult of
        {tx_ok, Body} ->
            reply_json_body(Req0, 200, Body);
        {rollback, {business_error, Code}} ->
            reply_error(Req0, Code);
        {rollback, Reason} ->
            ?ERROR_LOG("ewh system test_delivery rollback: ~p~n", [Reason]),
            reply_error(Req0, <<"internal_error">>);
        {ok, replay, #{response_code := Code, response_body := Body}} ->
            replay_json_body(Req0, Code, Body);
        {ok, pending} ->
            reply_error(Req0, <<"idempotency_conflict">>);
        {error, digest_conflict} ->
            reply_error(Req0, enterprise_internal_idempotency:conflict_code());
        {error, Reason} ->
            ?ERROR_LOG("ewh system test_delivery error: ~p~n", [Reason]),
            reply_error(Req0, <<"internal_error">>)
    end.

%% ===================================================================
%% INT-53 deliveries（CURSOR-V2；system 族）
%% ===================================================================

deliveries(<<"GET">>, Req0, State) ->
    Ctx0 = maps:get(enterprise_internal, State, #{}),
    Qs = maps:from_list(cowboy_req:parse_qs(Req0)),
    %% R09（IMBOY_Internal_API_ROOT）：重复语义清理——两路径族共用同一
    %% handler，旧 offset 参数门（page/size 任一出现 → versioned 400
    %% cursor_required_v1）在两族一致生效（DEC-INT23-COMPAT）。
    case legacy_offset_qs(Qs) of
        true ->
            reply_versioned_400(Req0);
        false ->
            deliveries_page(Req0, Ctx0, Qs)
    end;
deliveries(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

deliveries_page(Req0, Ctx0, Qs) ->
    Params = #{
        cursor => maps:get(<<"cursor">>, Qs, undefined),
        page_size => page_size_of(Qs, 20),
        status => maps:get(<<"status">>, Qs, undefined)
    },
    TxResult =
        elib_pg:with_tx(fun(Conn) ->
            case enterprise_webhook_logic:delivery_ctx_tx(Conn, Ctx0) of
                {ok, Ctx} ->
                    case enterprise_webhook_logic:deliveries_system_tx(Conn, Ctx, Params, 20) of
                        {ok, Result} -> {tx_ok, Result};
                        {error, {Code, _Detail}} -> throw({rollback, {business_error, Code}})
                    end;
                {error, Code} ->
                    throw({rollback, {business_error, Code}})
            end
        end),
    case TxResult of
        {tx_ok, Result} ->
            reply_json(Req0, 200, Result);
        {rollback, {business_error, Code}} ->
            reply_error(Req0, Code);
        {rollback, Reason} ->
            ?ERROR_LOG("ewh system deliveries rollback: ~p~n", [Reason]),
            reply_error(Req0, <<"internal_error">>);
        {error, Reason} ->
            ?ERROR_LOG("ewh system deliveries error: ~p~n", [Reason]),
            reply_error(Req0, <<"internal_error">>)
    end.

%% ===================================================================
%% Internal
%% ===================================================================

%% 新码本地信封直构（BE10-b 先例）：resource_not_found/invalid_request/
%% idempotency_conflict 等既有 stable 码语义不变，新码（webhook_config_
%% conflict / system_not_found / version_conflict）不在 ?STABLE_CODES——
%% 统一直构，BE15 错误码总表归一后切 enterprise_internal_error。
-spec reply_error(cowboy_req:req(), binary()) -> cowboy_req:req().
reply_error(Req0, <<"cursor_required_v1">>) ->
    reply_versioned_400(Req0);
reply_error(Req0, Code) ->
    Body =
        jsone:encode(#{
            <<"error">> =>
                #{
                    <<"code">> => Code,
                    <<"message">> => error_message(Code)
                }
        }),
    cowboy_req:reply(
        error_status(Code), #{<<"content-type">> => <<"application/json">>}, Body, Req0
    ).

error_status(<<"invalid_request">>) -> 400;
error_status(<<"endpoint_not_configured">>) -> 400;
error_status(<<"security_gate_closed">>) -> 503;
error_status(<<"version_conflict">>) -> 409;
error_status(<<"idempotency_conflict">>) -> 409;
error_status(<<"webhook_config_conflict">>) -> 409;
error_status(<<"system_not_found">>) -> 404;
error_status(<<"resource_not_found">>) -> 404;
error_status(<<"delivery_in_flight">>) -> 400;
error_status(<<"delivery_not_replayable">>) -> 400;
error_status(_) -> 500.

error_message(<<"invalid_request">>) ->
    <<"invalid request">>;
error_message(<<"security_gate_closed">>) ->
    <<"security gate closed">>;
error_message(<<"endpoint_not_configured">>) ->
    <<"webhook endpoint not configured">>;
error_message(<<"version_conflict">>) ->
    <<"configuration version conflict">>;
error_message(<<"idempotency_conflict">>) ->
    <<"idempotency key conflict">>;
error_message(<<"webhook_config_conflict">>) ->
    <<"webhook configuration already exists; use rotate instead">>;
error_message(<<"system_not_found">>) ->
    <<"integration system not found">>;
error_message(<<"resource_not_found">>) ->
    <<"resource not found">>;
error_message(<<"delivery_in_flight">>) ->
    <<"delivery still in flight">>;
error_message(<<"delivery_not_replayable">>) ->
    <<"delivery not replayable">>;
error_message(_) ->
    <<"internal error">>.

ok_code(Code) when is_integer(Code), Code >= 200, Code < 300 -> Code;
ok_code(_) -> 200.

to_bin(B) when is_binary(B) -> B;
to_bin(I) when is_integer(I) -> integer_to_binary(I);
to_bin(_) -> <<>>.

-spec reply_json(cowboy_req:req(), non_neg_integer(), map()) -> cowboy_req:req().
reply_json(Req0, Status, Map) ->
    Body = jsone:encode(Map),
    cowboy_req:reply(Status, #{<<"content-type">> => <<"application/json">>}, Body, Req0).

-spec reply_json_body(cowboy_req:req(), non_neg_integer(), binary()) -> cowboy_req:req().
reply_json_body(Req0, Status, Body) ->
    cowboy_req:reply(
        Status, #{<<"content-type">> => <<"application/json">>}, Body, Req0
    ).

-spec replay_json_body(cowboy_req:req(), non_neg_integer(), binary() | null) ->
    cowboy_req:req().
replay_json_body(Req0, Code, Body) ->
    BodyBin =
        case Body of
            B when is_binary(B), B =/= <<>> -> B;
            _ -> <<"{}">>
        end,
    Headers = maps:from_list([enterprise_internal_idempotency:replay_header()]),
    cowboy_req:reply(
        ok_code(Code),
        Headers#{<<"content-type">> => <<"application/json">>},
        BodyBin,
        Req0
    ).

idempotency_key(Req0) ->
    case cowboy_req:header(<<"idempotency-key">>, Req0) of
        K when is_binary(K), K =/= <<>> -> K;
        _ -> undefined
    end.

%% 旧 offset 参数门（DEC-INT23-COMPAT）：page/size 任一出现即 versioned 400；
%% 与 legacy handler 同码同文案（R09 双路径族统一语义）。
legacy_offset_qs(Qs) ->
    maps:is_key(<<"page">>, Qs) orelse maps:is_key(<<"size">>, Qs).

%% versioned 400（DEC-INT23-COMPAT）：与 internal 错误信封同形态，code 为
%% 读面专属迁移码 cursor_required_v1——不进 enterprise_internal_error 的 13
%% 个 stable 码。
-spec reply_versioned_400(cowboy_req:req()) -> cowboy_req:req().
reply_versioned_400(Req0) ->
    ?WARN_LOG([
        enterprise_webhook_pagination_migrated,
        #{
            code => <<"cursor_required_v1">>,
            method => cowboy_req:method(Req0),
            path => cowboy_req:path(Req0)
        }
    ]),
    Body = jsone:encode(#{
        <<"error">> => #{
            <<"code">> => <<"cursor_required_v1">>,
            <<"message">> =>
                <<"pagination migrated to signed cursor; use page_size and next_cursor">>
        }
    }),
    cowboy_req:reply(
        400, #{<<"content-type">> => <<"application/json">>}, Body, Req0
    ).

page_size_of(Qs, Default) ->
    case maps:get(<<"page_size">>, Qs, undefined) of
        undefined ->
            Default;
        Bin when is_binary(Bin) ->
            try
                binary_to_integer(Bin)
            catch
                _:_ -> Bin
            end;
        Other ->
            Other
    end.

params_to_input(Params) when is_map(Params) ->
    maps:fold(
        fun(K, V, Acc) ->
            Acc#{binary_to_atom(K, utf8) => V}
        end,
        #{},
        Params
    ).
