-module(enterprise_announcement_delivery_handler).

-moduledoc "集成系统公告逐目标受理与结果查询。".

-export([init/2]).

init(Req, #{enterprise_internal := Ctx} = State) ->
    Announcement = cowboy_req:binding(announcement_id, Req),
    Response = dispatch(cowboy_req:method(Req), Req, Ctx, Announcement),
    {ok, Response, State};
init(Req, State) ->
    {ok, enterprise_internal_error:reply(Req, <<"unauthorized">>), State}.

dispatch(<<"POST">>, Req, Ctx, Announcement) ->
    case enterprise_internal_idempotency:valid_key(cowboy_req:header(<<"idempotency-key">>, Req)) of
        true ->
            case enterprise_internal_request:read_body(Req, #{length => 65536}) of
                {ok, Raw, Req1} when byte_size(Raw) =< 65536 ->
                    Result = enterprise_announcement_delivery:submit(
                        Ctx, Announcement, decode(Raw)
                    ),
                    reply(Req1, Result);
                {_, _, Req1} ->
                    enterprise_internal_error:reply(Req1, <<"invalid_request">>)
            end;
        false ->
            enterprise_internal_error:reply(Req, <<"invalid_request">>)
    end;
dispatch(<<"GET">>, Req, Ctx, Announcement) ->
    reply(Req, enterprise_announcement_delivery:status(Ctx, Announcement));
dispatch(_, Req, _, _) ->
    cowboy_req:reply(405, #{<<"allow">> => <<"GET, POST">>}, Req).

decode(Raw) ->
    try
        jsone:decode(Raw)
    catch
        error:_ -> invalid
    end.

reply(Req, {ok, Map}) ->
    cowboy_req:reply(
        200, #{<<"content-type">> => <<"application/json; charset=utf-8">>}, jsone:encode(Map), Req
    );
reply(Req, {error, Code}) ->
    enterprise_internal_error:reply(Req, Code);
reply(Req, _) ->
    enterprise_internal_error:reply(Req, <<"internal_error">>).
