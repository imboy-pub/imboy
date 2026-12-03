-module(enterprise_sso_issue_handler).

-moduledoc "BE10-A SSO 登录 ticket 签发端点（GI-31 ★provisional，终号 INT01 冻结）——\n"
"内部 ibs_ 域 HMAC 认证链（enterprise_internal_middleware），持钥系统后端提交\n"
"身份断言换一次性 ticket。错误信封=仓内现行 internal 统一信封\n"
"{\"error\":{\"code\",\"message\"}}；新码 HTTP 档位随 BE15 错误码总表并入.".

-export([init/2]).

-define(TICKET_PATH, <<"/api/internal/v1/sso/login/tickets">>).

init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Method = cowboy_req:method(Req0),
    Req1 =
        case Action of
            issue -> issue(Method, Req0, State);
            _ -> Req0
        end,
    {ok, Req1, State}.

issue(<<"POST">>, Req0, State) ->
    Ctx = maps:get(enterprise_internal, State, #{}),
    Params = enterprise_internal_request:params(Req0),
    Assertion = maps:get(<<"assertion">>, Params, undefined),
    AssertionSig = maps:get(<<"assertion_signature">>, Params, undefined),
    CodeChallenge = maps:get(<<"code_challenge">>, Params, undefined),
    CCM = maps:get(<<"code_challenge_method">>, Params, undefined),
    case
        {
            is_binary(Assertion),
            is_binary(AssertionSig),
            is_binary(CodeChallenge),
            byte_size(CodeChallenge) =:= 43,
            CCM =:= <<"S256">>
        }
    of
        {true, true, true, true, true} ->
            Res =
                elib_pg:with_tx(fun(Conn) ->
                    enterprise_sso_logic:issue_ticket_tx(
                        Conn, Ctx, Assertion, AssertionSig, CodeChallenge, <<"S256">>
                    )
                end),
            case Res of
                {ok, Ticket, ExpiresIn} ->
                    Body = jsone:encode(#{
                        <<"ticket">> => Ticket,
                        <<"expires_in">> => ExpiresIn
                    }),
                    cowboy_req:reply(
                        200,
                        #{<<"content-type">> => <<"application/json">>},
                        Body,
                        Req0
                    );
                {error, {Code, Status}} ->
                    reply_error(Req0, Code, Status);
                {error, Reason} ->
                    reply_error(Req0, <<"internal_error">>, Reason)
            end;
        _ ->
            reply_error(Req0, <<"assertion_format_invalid">>, <<"400">>)
    end;
issue(_, Req0, _State) ->
    reply_error(Req0, <<"method_not_allowed">>, <<"405">>).

%% 统一信封 {"error":{"code","message"}}——message 恒=code（静态生成，
%% 不掺请求内容；真实文案随 BE15 错误码总表 i18n）。
reply_error(Req0, Code, Status) ->
    Body =
        jsone:encode(#{
            <<"error">> => #{
                <<"code">> => Code,
                <<"message">> => Code
            }
        }),
    cowboy_req:reply(
        binary_to_integer(Status),
        #{<<"content-type">> => <<"application/json">>},
        Body,
        Req0
    ).
