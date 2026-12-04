-module(enterprise_notification_handler).

-moduledoc "BE14 INT-56（INT01-FROZEN）：System 自动\n"
"通知 CS 会话入口骨架（SD-04 O-03：conversation_id 在路径 + sender_mode\n"
"不设——发送者身份由 BE03 认证 Ctx 承载，请求面零身份字段；display 族/\n"
"sender_user_id/as_user_id/actor_user_id 出现即 422，INV-5 fail-loud）。\n"
"\n"
"ADR-07 强不变量：门=本入口 System 投递入 CS 域**唯一**合法路径——\n"
"  * 同事务首条只读谓词 `status <> 'closed'`（与 uq_csss_org_conv_open\n"
"    逐字一致，R1 §7 语义裂缝防护；queued/active 均算开放）；\n"
"  * 无开放会话 → 409 档 `cs_session_required` 零副作用（E2E06 五表\n"
"    Oracle：session/contact/conversation/message/delivery 全零增量）；\n"
"  * 已关闭会话=视为无（不隐式重开，E2E07/ACC-8.5.10）；\n"
"  * O-01 抑制：门拒**不发** message.enterprise.failed webhook（零事件行）；\n"
"  * O-07：conversation 不存在/跨 org → 404 resource_not_found 同码同档；\n"
"  * O-08：幂等 replay 直接返回存证响应，**不再过门**（幂等语义=首次\n"
"    受理结果——受理后 session 被关闭，重放仍 200）；\n"
"  * O-10：拒绝路径零审计行（仅结构化日志）。\n"
"端点为骨架：受理（门过）后的通知载荷持久化映射（msg_type 白名单交集/\n"
"PRD §10.10 矩阵）归 INT01 O-06——受理回执即本骨架合同面。".

-behaviour(cowboy_rest).

-export([init/2]).

-include("log.hrl").

%% 请求体字段黑名单（INV-5 fail-loud：字段不存在强于被忽略；PREP-18 §C.1）。
-define(FORBIDDEN_BODY_KEYS, [
    <<"sender_mode">>,
    <<"sender_user_id">>,
    <<"sender_display_name">>,
    <<"sender_name">>,
    <<"system_name">>,
    <<"display_name">>,
    <<"system_display_name">>,
    <<"as_user_id">>,
    <<"actor_user_id">>,
    <<"application_id">>,
    <<"contact_id">>,
    <<"organization_id">>,
    <<"workspace_id">>
]).

-spec init(cowboy_req:req(), map()) -> {ok, cowboy_req:req(), map()}.
init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Method = cowboy_req:method(Req0),
    Req1 =
        case Action of
            notifications -> notifications(Method, Req0, State);
            _ -> Req0
        end,
    {ok, Req1, State}.

%% ===================================================================
%% INT-56
%% ===================================================================

notifications(<<"POST">>, Req0, State) ->
    Ctx0 = maps:get(enterprise_internal, State, #{}),
    ConversationId = conversation_id(State),
    Params = enterprise_internal_request:params(Req0),
    case forbidden_fields(Params) of
        [] ->
            IdemKey = idempotency_key(Req0),
            case
                enterprise_internal_idempotency:request_digest(
                    <<"POST">>, notification_path(ConversationId), Params
                )
            of
                {ok, Digest} ->
                    with_idempotency(Req0, Ctx0, ConversationId, IdemKey, Digest);
                {error, non_canonical} ->
                    enterprise_internal_error:reply(Req0, <<"invalid_request">>)
            end;
        Forbidden ->
            %% INV-5 fail-loud（字段不存在强于被忽略）；detail 仅结构化日志
            ?WARN_LOG([be14_forbidden_fields, #{fields => Forbidden}]),
            enterprise_internal_error:reply(Req0, <<"invalid_request">>)
    end;
notifications(_, Req0, _State) ->
    cowboy_req:reply(405, #{}, <<"Method Not Allowed">>, Req0).

with_idempotency(Req0, Ctx0, ConversationId, IdemKey, Digest) ->
    TxResult =
        elib_pg:with_tx(fun(Conn) ->
            case
                enterprise_internal_idempotency:begin_tx(
                    Conn, Ctx0, <<"enterprise_notification">>, IdemKey, Digest
                )
            of
                {ok, inserted} ->
                    %% ADR-07：门=同事务首条只读 SELECT、任何写之前（拒绝路径
                    %% 天然零插入）；O-01：门拒零 webhook failed 事件；
                    %% O-10：门拒零审计行（仅上方 ERROR_LOG 由调用面负责）。
                    case
                        enterprise_notification_gate:assert_tx(
                            Conn, maps:get(organization_id, Ctx0), ConversationId
                        )
                    of
                        ok ->
                            %% 受理（骨架）：门过即受理回执；载荷持久化映射
                            %% （msg_type 白名单交集/PRD §10.10）归 INT01 O-06。
                            Result = #{
                                <<"accepted">> => true,
                                <<"conversation_id">> => ConversationId,
                                <<"notification">> => <<"accepted">>
                            },
                            Body = jsone:encode(Result),
                            ok = enterprise_internal_idempotency:must_complete_tx(
                                Conn,
                                Ctx0,
                                <<"enterprise_notification">>,
                                IdemKey,
                                null,
                                200,
                                Body
                            ),
                            {tx_ok, Body};
                        {error, {Code, _Detail}} ->
                            throw({rollback, {business_error, Code}});
                        {error, Code} when is_binary(Code) ->
                            throw({rollback, {business_error, Code}});
                        %% 门 repo 原子码族（cs_session_required 等——
                        %% enterprise_notification_gate:assert_tx 返回原子；
                        %% 归一为 binary 走统一业务错误信封，E2E06 腿实测
                        %% 原 case_clause 崩溃 → 500 违反 E6-2 冻结 409 档）
                        {error, Code} when is_atom(Code) ->
                            throw({rollback, {business_error, atom_to_binary(Code)}})
                    end;
                Other ->
                    Other
            end
        end),
    case TxResult of
        {tx_ok, Body} ->
            reply_json_body(Req0, 200, Body);
        {rollback, {business_error, Code}} ->
            %% O-01（抑制：零 failed webhook）+ O-10（零审计行）——仅错误回包。
            enterprise_internal_error:reply(Req0, Code);
        {rollback, Reason} ->
            ?ERROR_LOG("[BE14] notification tx rollback: ~p~n", [Reason]),
            enterprise_internal_error:reply(Req0, <<"internal_error">>);
        {ok, replay, #{response_code := Code, response_body := Body}} ->
            %% O-08：replay 直接返回存证响应——不再过门（session 此后关闭
            %% 亦不影响；幂等语义=首次受理结果）。
            replay_json_body(Req0, Code, Body);
        {ok, pending} ->
            enterprise_internal_error:reply(Req0, <<"idempotency_conflict">>);
        {error, digest_conflict} ->
            enterprise_internal_error:reply(Req0, enterprise_internal_idempotency:conflict_code());
        {error, Reason} ->
            ?ERROR_LOG("[BE14] notification idempotency error: ~p~n", [Reason]),
            enterprise_internal_error:reply(Req0, <<"internal_error">>)
    end.

%% ===================================================================
%% Internal
%% ===================================================================

conversation_id(State) ->
    case maps:get(conversation_id, State, undefined) of
        Id when is_integer(Id), Id > 0 -> Id;
        Bin when is_binary(Bin) ->
            try
                binary_to_integer(Bin)
            catch
                _:_ -> 0
            end;
        _ ->
            0
    end.

%% INV-5 fail-loud（PREP-18 §C.1 禁字段族 + 零身份字段先例）：黑名单键出现
%% 即 422 形状拒（detail 原子族 forbidden_field；O-04 档位归 INT01 冻结）。
forbidden_fields(Params) when is_map(Params) ->
    lists:sort([K || K <- maps:keys(Params), lists:member(K, ?FORBIDDEN_BODY_KEYS)]);
forbidden_fields(_) ->
    [].

notification_path(ConversationId) when is_integer(ConversationId) ->
    <<"/api/internal/v1/conversations/", (integer_to_binary(ConversationId))/binary,
        "/notifications">>;
notification_path(_) ->
    <<"/api/internal/v1/conversations/{conversation_id}/notifications">>.

idempotency_key(Req0) ->
    case cowboy_req:header(<<"idempotency-key">>, Req0) of
        K when is_binary(K), K =/= <<>> -> K;
        _ -> undefined
    end.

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

ok_code(Code) when is_integer(Code), Code >= 200, Code < 300 -> Code;
ok_code(_) -> 200.
