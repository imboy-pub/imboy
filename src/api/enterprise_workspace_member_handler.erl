-module(enterprise_workspace_member_handler).
-moduledoc "INT-65 企业工作区成员治理 HTTP 入口。".
-export([init/2]).

init(#{method := <<"POST">>} = Req, #{enterprise_internal := Ctx} = State) ->
    Response =
        case workspace_id(cowboy_req:binding(workspace_id, Req)) of
            {ok, Id} ->
                enterprise_internal_write_handler:write(
                    Req, Ctx, governance, Id, {coordinated, enterprise_workspace_member_command}
                );
            error ->
                enterprise_internal_error:reply(Req, <<"invalid_request">>)
        end,
    {ok, Response, State};
init(Req, State) ->
    {ok, enterprise_internal_error:reply(Req, <<"invalid_request">>), State}.

workspace_id(Id) when is_integer(Id), Id > 0, Id =< 9223372036854775807 -> {ok, Id};
workspace_id(Value) when is_binary(Value) ->
    case elib_tsid:from_binary(Value) of
        {ok, Id} -> workspace_id(Id);
        error -> error
    end;
workspace_id(_) ->
    error.
