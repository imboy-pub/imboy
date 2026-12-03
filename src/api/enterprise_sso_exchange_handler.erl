-module(enterprise_sso_exchange_handler).

-moduledoc "BE10-B SSO 登录交换端点（GI-32 ★provisional，终号 INT01 冻结）——\n"
"公开匿名（passport 家族同机制：根命名空间挂载，不经 auth_middleware JWT 门）。\n"
"持一次性 ticket + code_verifier + did 换短期 Human 会话（token 零第三方中转）.\n"
"错误信封=标准 transformer 形态 {\"error\":{\"code\"}}（oa_login_handler 母版）.".

-export([init/2]).

init(Req0, State0) ->
    Action = maps:get(action, State0),
    State = maps:remove(action, State0),
    Method = cowboy_req:method(Req0),
    Req1 =
        case Action of
            exchange -> exchange(Method, Req0, State);
            _ -> Req0
        end,
    {ok, Req1, State}.

exchange(<<"POST">>, Req0, _State) ->
    Params = enterprise_internal_request:params(Req0),
    Ticket = maps:get(<<"ticket">>, Params, undefined),
    CodeVerifier = maps:get(<<"code_verifier">>, Params, undefined),
    Did = maps:get(<<"did">>, Params, undefined),
    Res =
        elib_pg:with_tx(fun(Conn) ->
            enterprise_sso_logic:exchange_tx(Conn, Ticket, CodeVerifier, Did)
        end),
    case Res of
        {ok, Session} ->
            Body = jsone:encode(Session),
            cowboy_req:reply(
                200,
                #{<<"content-type">> => <<"application/json">>},
                Body,
                Req0
            );
        {error, {Code, Status}} ->
            reply_error(Req0, Code, Status)
    end;
exchange(_, Req0, _State) ->
    reply_error(Req0, <<"method_not_allowed">>, <<"405">>).

reply_error(Req0, Code, Status) ->
    Body =
        jsone:encode(#{
            <<"error">> => #{<<"code">> => Code}
        }),
    cowboy_req:reply(
        binary_to_integer(Status),
        #{<<"content-type">> => <<"application/json">>},
        Body,
        Req0
    ).
